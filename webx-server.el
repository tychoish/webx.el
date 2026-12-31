;;; webx-server.el --- Hardened web-server.el router and WS hub -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Wraps `web-server.el' with:
;;
;; - Exact `Content-Length' multi-chunk POST body buffering up to
;;   `webx-max-body-bytes' (returning 413 when exceeded).
;; - Middleware chaining, `webx-request'/`webx-response' conversion,
;;   and `:async' handler completion via `webx-respond'.
;; - Traversal-safe static file serving built on `ws-in-directory-p'
;;   and `file-truename'.
;; - A streaming RFC6455 WebSocket hub with topic pub/sub, PING/PONG,
;;   split/coalesced frame handling, and dead-socket pruning.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'logx)
(require 'map)
(require 'mm-encode)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'uuidgen)
(require 'web-server)
(require 'webx)

(defcustom webx-server-log-enabled t
  "When non-nil, emit structured `logx' events for HTTP requests."
  :type 'boolean
  :group 'webx)

(defcustom webx-server-log-completed t
  "When non-nil, log happy-path HTTP completions at INFO level.
When nil, suppress non-error completion messages (status < 400) while
continuing to log 4xx client errors, 5xx failures, and errors, and
continuing to run `webx-server-request-hook'."
  :type 'boolean
  :group 'webx)

(defvar webx-server-request-hook nil
  "Functions called with a telemetry plist when an HTTP request finishes.
Plist keys: `:request-id', `:method', `:path', `:prefix', `:route',
`:status', `:outcome', `:duration-ms', and optional `:route-name',
`:user', and `:error'.")

(defun webx-server--generate-request-id ()
  "Return a lowercase RFC 4122 UUID v4 string for request correlation.
Uses `uuidgen-4' temporarily until replaced by Emacs's bundled uuid
library (note: `uuidgen' is deprecated upstream)."
  (downcase (uuidgen-4)))

(defun webx-server--format-target (prefix route path)
  "Return the display target for PREFIX, matched ROUTE, and PATH."
  (let ((base (or (and (stringp route) (not (string-empty-p route)) route)
                  path
                  "/")))
    (if (and (stringp prefix)
             (not (string-empty-p prefix))
             (not (string-prefix-p prefix base)))
        (concat (string-remove-suffix "/" prefix) base)
      base)))

(defun webx-server--finish-telemetry (request response &optional err-msg)
  "Emit `logx' event and run `webx-server-request-hook' for REQUEST.
RESPONSE is the normalized `webx-response'.  ERR-MSG records any error."
  (let* ((state (webx-request-state request))
         (req-id (plist-get state :request-id))
         (route (plist-get state :route))
         (route-name (plist-get state :route-name))
         (suppress-log (plist-get state :suppress-log))
         (user (or (plist-get (plist-get state :tailnet-user) :login)
                   (webx-request-user-login request)))
         (duration-ms (or (webx-request-duration-ms request) 0.0))
         (method (webx-request-method request))
         (path (webx-request-path request))
         (prefix (webx-request-prefix request))
         (effective-prefix (if (and (stringp prefix) (not (string-empty-p prefix)))
                               prefix
                             (plist-get state :route-prefix)))
         (target (webx-server--format-target effective-prefix route path))
         (status (if (webx-response-p response)
                     (webx-response-status response)
                   500))
         (outcome (cond
                   ((or err-msg (>= status 500)) "error")
                   ((>= status 400) "client-error")
                   (t "ok")))
         (event (append
                 (list :request-id req-id
                       :method method
                       :path path
                       :prefix (or effective-prefix prefix)
                       :route route
                       :status status
                       :outcome outcome
                       :duration-ms duration-ms
                       :error err-msg)
                 (when route-name (list :route-name route-name))
                 (when user (list :user user)))))
    (when (and webx-server-log-enabled (fboundp 'logx--emit-event))
      (let* ((meta (format "(dur:%.2fms%s)"
                           duration-ms
                           (if user (format " user:%s" user) "")))
             (lvl (cond
                   ((or err-msg (>= status 500)) 'error)
                   ((>= status 400) 'warn)
                   ((and webx-server-log-completed (not suppress-log)) 'info)
                   (t nil))))
        (when (and lvl (logx--level-enabled-p lvl 'webx))
          (let ((msg (pcase lvl
                       ('error (format "HTTP request failed: %s %s -> %d %s %s%s"
                                       method target status outcome meta
                                       (if err-msg (format ": %s" err-msg) "")))
                       ('warn (format "HTTP client error: %s %s -> %d %s %s"
                                      method target status outcome meta))
                       ('info (format "HTTP request completed: %s %s -> %d %s %s"
                                      method target status outcome meta))))
                (data (append
                       (list :request-id req-id
                             :method method
                             :path path
                             :route route
                             :status status
                             :outcome outcome
                             :duration_ms duration-ms)
                       (when effective-prefix (list :prefix effective-prefix))
                       (when route-name (list :route-name route-name))
                       (when user (list :user user))
                       (when (and (eq lvl 'error) err-msg)
                         (list :error err-msg)))))
            (logx--emit-event lvl 'webx msg
                              (list :fn 'webx-server--finish-telemetry)
                              data)))))
    (when webx-server-request-hook
      (run-hook-with-args 'webx-server-request-hook event))))

(defconst webx-server--http-methods
  '((:GET . GET)
    (:HEAD . HEAD)
    (:POST . POST)
    (:PUT . PUT)
    (:PATCH . PATCH)
    (:DELETE . DELETE)
    (:TRACE . TRACE)
    (:OPTIONS . OPTIONS))
  "Mapping from `web-server' method keywords to symbols.")

(defconst webx-server--mime-types
  '(("mjs" . "text/javascript; charset=utf-8")
    ("js" . "text/javascript; charset=utf-8")
    ("css" . "text/css; charset=utf-8")
    ("html" . "text/html; charset=utf-8")
    ("htm" . "text/html; charset=utf-8")
    ("json" . "application/json")
    ("map" . "application/json")
    ("svg" . "image/svg+xml")
    ("png" . "image/png")
    ("jpg" . "image/jpeg")
    ("jpeg" . "image/jpeg")
    ("webp" . "image/webp")
    ("ico" . "image/x-icon")
    ("woff2" . "font/woff2")
    ("txt" . "text/plain; charset=utf-8"))
  "MIME type overrides for static web assets.")

;;; WebSocket hub

(cl-defstruct (webx-ws-client
               (:constructor webx-ws-client--create))
  "State for one connected WebSocket client."
  (process nil :documentation "Client network process.")
  (id "" :documentation "Unique client identifier string.")
  (topics nil :documentation "List of subscribed topic strings.")
  (state nil :documentation "Plist of caller-owned client metadata.")
  (pending "" :documentation "Unibyte buffer of incomplete frame bytes."))

(cl-defstruct (webx-ws-hub
               (:constructor webx-ws-hub--create))
  "Pub/sub hub tracking live WebSocket clients and topic memberships."
  (clients (make-hash-table :test #'equal)
           :documentation "Map from client ID string to `webx-ws-client'.")
  (topics (make-hash-table :test #'equal)
          :documentation "Map from topic string to list of client IDs.")
  (on-message nil :documentation "Callback (CLIENT MESSAGE HUB) for frames.")
  (on-close nil :documentation "Callback (CLIENT HUB) when closed.")
  (next-id 0 :documentation "Monotonic client ID counter."))

(cl-defun webx-ws-hub-create (&key on-message on-close)
  "Create a new `webx-ws-hub' with optional ON-MESSAGE and ON-CLOSE."
  (webx-ws-hub--create :on-message on-message :on-close on-close))

(defun webx-ws-client-count (hub)
  "Return the number of active clients registered in HUB."
  (hash-table-count (webx-ws-hub-clients hub)))

(defun webx-ws-subscribe (hub client topic)
  "Subscribe CLIENT to TOPIC string in HUB."
  (let* ((id (webx-ws-client-id client))
         (topics (webx-ws-hub-topics hub))
         (members (map-elt topics topic)))
    (unless (member topic (webx-ws-client-topics client))
      (push topic (webx-ws-client-topics client)))
    (unless (member id members)
      (setf (map-elt topics topic) (cons id members)))))

(defun webx-ws-unsubscribe (hub client topic)
  "Unsubscribe CLIENT from TOPIC string in HUB."
  (let* ((id (webx-ws-client-id client))
         (topics (webx-ws-hub-topics hub))
         (remaining (seq-remove (lambda (cid) (equal cid id))
                                (map-elt topics topic))))
    (setf (webx-ws-client-topics client)
          (seq-remove (lambda (tp) (equal tp topic))
                      (webx-ws-client-topics client)))
    (if remaining
        (setf (map-elt topics topic) remaining)
      (map-delete topics topic))))

(defun webx-ws-prune-client (hub client)
  "Remove CLIENT from HUB and all of its subscribed topics."
  (let ((id (webx-ws-client-id client))
        (clients (webx-ws-hub-clients hub)))
    (when (map-elt clients id)
      (seq-do (lambda (topic) (webx-ws-unsubscribe hub client topic))
              (copy-sequence (webx-ws-client-topics client)))
      (map-delete clients id)
      (when-let* ((on-close (webx-ws-hub-on-close hub)))
        (ignore-errors (funcall on-close client hub))))))

(defun webx-ws--encode-frame (payload &optional opcode)
  "Encode PAYLOAD as an unmasked server RFC6455 frame with OPCODE.
OPCODE defaults to `:TEXT'; `:BINARY', `:CLOSE', and `:PONG' are
also supported."
  (let* ((bytes (if (multibyte-string-p payload)
                    (encode-coding-string payload 'utf-8)
                  (encode-coding-string payload 'no-conversion)))
         (op (or opcode :TEXT)))
    (pcase op
      (:CLOSE (concat (unibyte-string #x88 (length bytes)) bytes))
      (:PONG (concat (unibyte-string #x8a (length bytes)) bytes))
      (_ (ws-web-socket-frame bytes op)))))

(defun webx-ws-send (hub client payload &optional opcode)
  "Send PAYLOAD to CLIENT in HUB, pruning CLIENT if the write fails.
If PAYLOAD is a list (plist/alist), serialize it as JSON.  Return
non-nil on success."
  (let ((proc (webx-ws-client-process client))
        (data (if (stringp payload)
                  payload
                (json-serialize payload :null-object nil :false-object :false))))
    (if (not (and (processp proc) (process-live-p proc)))
        (progn (webx-ws-prune-client hub client) nil)
      (condition-case nil
          (progn
            (process-send-string proc (webx-ws--encode-frame data opcode))
            t)
        (error
         (webx-ws-prune-client hub client)
         nil)))))

(defun webx-ws-broadcast (hub topic payload)
  "Send PAYLOAD to every client subscribed to TOPIC in HUB.
Returns the number of clients that received the frame."
  (let* ((ids (copy-sequence (map-elt (webx-ws-hub-topics hub) topic)))
         (clients (webx-ws-hub-clients hub))
         (sent 0))
    (seq-do (lambda (id)
              (when-let* ((client (map-elt clients id)))
                (when (webx-ws-send hub client payload)
                  (setq sent (1+ sent)))))
            ids)
    sent))

(defun webx-ws--read-uint (bytes offset count)
  "Read COUNT big-endian bytes from unibyte BYTES starting at OFFSET."
  (let ((value 0)
        (idx 0))
    (while (< idx count)
      (setq value (+ (ash value 8) (aref bytes (+ offset idx))))
      (setq idx (1+ idx)))
    value))

(defun webx-ws--unmask (mask data)
  "Unmask unibyte DATA using 4-byte MASK."
  (let* ((len (length data))
         (out (make-string len 0))
         (idx 0))
    (while (< idx len)
      (aset out idx (logxor (aref data idx) (aref mask (mod idx 4))))
      (setq idx (1+ idx)))
    out))

(defun webx-ws--parse-one-frame (bytes)
  "Parse one RFC6455 frame from unibyte BYTES.
Return nil if incomplete, `:protocol-error' if unmasked, or a plist
with `:opcode', `:payload', and `:rest'."
  (let ((total (length bytes)))
    (cl-block nil
      (when (< total 2) (cl-return nil))
      (let* ((b0 (aref bytes 0))
             (b1 (aref bytes 1))
             (opcode (logand b0 #x0f))
             (masked (not (zerop (logand b1 #x80))))
             (len7 (logand b1 #x7f))
             (offset 2)
             (plen len7))
        (unless masked (cl-return :protocol-error))
        (cond
         ((= len7 126)
          (when (< total 4) (cl-return nil))
          (setq plen (webx-ws--read-uint bytes 2 2))
          (setq offset 4))
         ((= len7 127)
          (when (< total 10) (cl-return nil))
          (setq plen (webx-ws--read-uint bytes 2 8))
          (setq offset 10)))
        (when (< total (+ offset 4 plen)) (cl-return nil))
        (let* ((mask (substring bytes offset (+ offset 4)))
               (raw (substring bytes (+ offset 4) (+ offset 4 plen)))
               (payload (webx-ws--unmask mask raw))
               (rest (substring bytes (+ offset 4 plen))))
          (list :opcode opcode :payload payload :rest rest))))))

(defun webx-ws--handle-text (hub client text)
  "Handle a decoded UTF-8 TEXT frame from CLIENT in HUB."
  (let ((msg (ignore-errors
               (json-parse-string text
                                  :object-type 'plist
                                  :array-type 'list
                                  :null-object nil
                                  :false-object :false))))
    (pcase (and (plist-member msg :type) (plist-get msg :type))
      ("ping"
       (webx-ws-send hub client (list :type "pong")))
      ("subscribe"
       (when-let* ((topic (plist-get msg :topic)))
         (webx-ws-subscribe hub client topic)
         (webx-ws-send hub client (list :type "subscribed" :topic topic))))
      ("unsubscribe"
       (when-let* ((topic (plist-get msg :topic)))
         (webx-ws-unsubscribe hub client topic)
         (webx-ws-send hub client (list :type "unsubscribed" :topic topic))))
      (_
       (when-let* ((on-message (webx-ws-hub-on-message hub)))
         (funcall on-message client text hub))))))

(defun webx-ws--dispatch-frame (hub client frame)
  "Dispatch one parsed FRAME plist for CLIENT in HUB."
  (let ((proc (webx-ws-client-process client))
        (opcode (plist-get frame :opcode))
        (payload (plist-get frame :payload)))
    (pcase opcode
      (1 (webx-ws--handle-text hub client (decode-coding-string payload 'utf-8)))
      (2 (when-let* ((on-message (webx-ws-hub-on-message hub)))
           (funcall on-message client payload hub)))
      (8
       (when (process-live-p proc)
         (ignore-errors (process-send-string proc (webx-ws--encode-frame "" :CLOSE)))
         (delete-process proc))
       (webx-ws-prune-client hub client))
      (9
       (when (process-live-p proc)
         (ignore-errors (process-send-string proc (webx-ws--encode-frame payload :PONG)))))
      (_ nil))))

(defun webx-ws--filter (proc chunk)
  "Process filter parsing streaming RFC6455 frames for PROC and CHUNK."
  (let* ((plist (process-plist proc))
         (hub (plist-get plist :webx-ws-hub))
         (client (plist-get plist :webx-ws-client)))
    (when (and hub client)
      (setf (webx-ws-client-pending client)
            (encode-coding-string
             (concat (webx-ws-client-pending client) chunk)
             'no-conversion))
      (cl-block nil
        (while t
          (let ((frame (webx-ws--parse-one-frame (webx-ws-client-pending client))))
            (cond
             ((null frame) (cl-return nil))
             ((eq frame :protocol-error)
              (when (process-live-p proc)
                (ignore-errors
                  (process-send-string proc (webx-ws--encode-frame "" :CLOSE)))
                (delete-process proc))
              (webx-ws-prune-client hub client)
              (cl-return nil))
             (t
              (setf (webx-ws-client-pending client) (plist-get frame :rest))
              (webx-ws--dispatch-frame hub client frame)))))))))

(defun webx-ws--sentinel (proc _event)
  "Prune the WebSocket client for PROC when the connection closes."
  (when (memq (process-status proc) '(closed exit signal failed))
    (let* ((plist (process-plist proc))
           (hub (plist-get plist :webx-ws-hub))
           (client (plist-get plist :webx-ws-client)))
      (when (and hub client)
        (webx-ws-prune-client hub client)))))

;;; Server

(cl-defstruct (webx-server
               (:constructor webx-server--create))
  "Running HTTP and WebSocket server backed by `web-server.el'."
  (ws-server nil :documentation "Underlying `ws-server' instance.")
  (host "127.0.0.1" :documentation "Bound interface address.")
  (port 0 :documentation "Actual bound TCP port.")
  (routes nil :documentation "List of `webx-route' objects.")
  (handler nil :documentation "Optional top-level handler replacing routes.")
  (middleware nil :documentation "List of middleware functions.")
  (ws-hub nil :documentation "`webx-ws-hub' instance.")
  (ws-path "/ws" :documentation "WebSocket upgrade path.")
  (ws-auth-fn nil :documentation "Optional predicate (REQUEST) for WS upgrade.")
  (max-body-bytes webx-max-body-bytes :documentation "Maximum body size.")
  (log-buffer nil :documentation "Optional log buffer name."))

(defun webx-server--remove-ws-request (server ws-req)
  "Remove WS-REQ from SERVER's underlying `web-server' instance."
  (when-let* ((ws (webx-server-ws-server server)))
    (setf (ws-requests ws) (delq ws-req (ws-requests ws)))))

(defun webx-server--mime-for-path (path)
  "Return the MIME type string for static file PATH."
  (let ((ext (downcase (or (file-name-extension path) ""))))
    (or (alist-get ext webx-server--mime-types nil nil #'equal)
        (mm-default-file-type path)
        "application/octet-stream")))

(defun webx-server--response-bytes (response)
  "Return unibyte body bytes for `webx-response' RESPONSE."
  (if-let* ((file (webx-response-file response)))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file)
        (buffer-string))
    (let ((raw (or (webx-response-body response) "")))
      (if (multibyte-string-p raw)
          (encode-coding-string raw 'utf-8)
        raw))))

(defun webx-server-send-response (proc response &optional method)
  "Write `webx-response' RESPONSE to network process PROC.
Suppresses `Content-Length' and body bytes for 204/304 responses.
For `HEAD' requests, preserves `Content-Length' while omitting body bytes."
  (when (and (processp proc) (process-live-p proc))
    (let* ((status (webx-response-status response))
           (no-content (memq status '(204 304)))
           (head-only (eq method 'HEAD))
           (headers (webx-response-headers response))
           (file (webx-response-file response))
           (body (if no-content "" (webx-server--response-bytes response)))
           (final-headers
            (append headers
                    (when (and file (not no-content)
                               (not (assoc "Content-Type" headers)))
                      (list (cons "Content-Type" (webx-server--mime-for-path file))))
                    (unless no-content
                      (list (cons "Content-Length"
                                  (number-to-string (string-bytes body)))))
                    (list (cons "Connection" "close")))))
      (apply #'ws-response-header proc status final-headers)
      (unless (or no-content head-only (string-empty-p body))
        (process-send-string proc body)))))

(defun webx-server--async-respond (server ws-req request response &optional err-msg completed)
  "Deliver async RESPONSE for WS-REQ and REQUEST on SERVER and close.
Optional ERR-MSG is forwarded to request telemetry.  COMPLETED is a
single-element list used to enforce exactly-once completion."
  (cl-block nil
    (when completed
      (if (car completed)
          (progn
            (message "webx: ignoring duplicate async completion for %s"
                     (or (plist-get (webx-request-state request) :request-id) "unknown"))
            (cl-return nil))
        (setcar completed t)))
    (let ((proc (webx-request-process request))
          (norm (webx-response-normalize response)))
      (when (and (processp proc) (process-live-p proc))
        (ignore-errors
          (webx-server-send-response proc norm (webx-request-method request))))
      (webx-server--finish-telemetry request norm err-msg)
      (webx-server--remove-ws-request server ws-req)
      (when (and (processp proc) (process-live-p proc))
        (delete-process proc)))))

(defun webx-server--async-sentinel (proc _event)
  "Clean up pending async request state when PROC disconnects early."
  (when-let* ((state (plist-get (process-plist proc) :webx-async-state))
              ((memq (process-status proc) '(closed exit signal failed))))
    (let ((completed (plist-get state :completed)))
      (unless (car completed)
        (setcar completed t)
        (webx-server--remove-ws-request (plist-get state :server)
                                        (plist-get state :ws-req))))
    (set-process-plist proc (plist-put (process-plist proc) :webx-async-state nil))))

(defun webx-server--convert-request (ws-req)
  "Convert `web-server' request object WS-REQ into a `webx-request'."
  (let ((method 'GET)
        (path "/")
        (query nil)
        (headers nil))
    (seq-do (lambda (pair)
              (cond
               ((not (consp pair)) nil)
               ((alist-get (car pair) webx-server--http-methods)
                (setq method (alist-get (car pair) webx-server--http-methods))
                (setq path (cdr pair)))
               ((stringp (car pair))
                (push pair query))
               ((keywordp (car pair))
                (push pair headers))))
            (ws-headers ws-req))
    (webx-request-create
     :method method
     :path path
     :query (nreverse query)
     :headers (nreverse headers)
     :body (encode-coding-string (or (ws-body ws-req) "") 'no-conversion)
     :process (ws-process ws-req))))

(defun webx-server--apply-middleware (middleware handler request)
  "Wrap HANDLER with MIDDLEWARE list and invoke it on REQUEST."
  (let ((chain (seq-reduce (lambda (next mw)
                             (lambda (req) (funcall mw req next)))
                           (reverse middleware)
                           handler)))
    (funcall chain request)))

(defun webx-server--upgrade-ws (server ws-req request)
  "Upgrade WS-REQ and REQUEST to a WebSocket client on SERVER."
  (let* ((proc (ws-process ws-req))
         (auth-fn (webx-server-ws-auth-fn server))
         (key (webx-request-header request "Sec-WebSocket-Key"))
         (hub (webx-server-ws-hub server)))
    (cond
     ((not key)
      (webx-server-send-response proc (webx-error 400 "Missing Sec-WebSocket-Key"))
      nil)
     ((and auth-fn (not (funcall auth-fn request)))
      (webx-server-send-response proc (webx-error 403 "WebSocket forbidden"))
      nil)
     (t
      (let* ((id (format "ws-%d" (cl-incf (webx-ws-hub-next-id hub))))
             (client (webx-ws-client--create
                      :process proc
                      :id id
                      :state (copy-sequence (webx-request-state request)))))
        (ws-response-header
         proc 101
         (cons "Upgrade" "websocket")
         (cons "Connection" "upgrade")
         (cons "Sec-WebSocket-Accept" (ws-web-socket-handshake key)))
        (set-process-coding-system proc 'binary 'binary)
        (setf (map-elt (webx-ws-hub-clients hub) id) client)
        (set-process-plist proc (list :webx-ws-hub hub :webx-ws-client client))
        (set-process-filter proc #'webx-ws--filter)
        (set-process-sentinel proc #'webx-ws--sentinel)
        (webx-server--remove-ws-request server ws-req)
        :keep-alive)))))

(defun webx-server--dispatch-request (server ws-req)
  "Dispatch a complete WS-REQ through SERVER's middleware and handler."
  (let* ((proc (ws-process ws-req))
         (request (webx-server--convert-request ws-req))
         (ws-path (webx-server-ws-path server)))
    (if (and ws-path
             (string= (webx-request-path request) ws-path)
             (webx-request-header request "Sec-WebSocket-Key"))
        (webx-server--upgrade-ws server ws-req request)
      (let* ((base-handler (or (webx-server-handler server)
                               (lambda (req)
                                 (webx-dispatch (webx-server-routes server) req))))
             (completed (list nil))
             (respond-fn (lambda (req resp)
                           (webx-server--async-respond
                            server ws-req req resp nil completed)))
             (req-id (webx-server--generate-request-id))
             (webx-respond-function respond-fn)
             (err-msg nil))
        (setf (webx-request-state request)
              (thread-first (webx-request-state request)
                (plist-put :webx-respond respond-fn)
                (plist-put :request-id req-id)
                (plist-put :request-start (float-time))))
        (let ((result (condition-case err
                          (webx-response-normalize
                           (webx-server--apply-middleware
                            (webx-server-middleware server) base-handler request))
                        (error
                         (setq err-msg (error-message-string err))
                         (webx-error 500 err-msg)))))
          (if (eq result :async)
              (progn
                (set-process-plist
                 proc
                 (thread-first (process-plist proc)
                   (plist-put :webx-async-server server)
                   (plist-put :webx-async-state
                              (list :server server
                                    :ws-req ws-req
                                    :completed completed))))
                (set-process-sentinel proc #'webx-server--async-sentinel)
                :keep-alive)
            (condition-case err
                (webx-server-send-response proc result (webx-request-method request))
              (error (setq err-msg (error-message-string err))))
            (webx-server--finish-telemetry request result err-msg)
            nil))))))

(defun webx-server--body-filter (proc chunk)
  "Accumulate CHUNK bytes until `Content-Length' bytes arrive on PROC."
  (when-let* ((state (plist-get (process-plist proc) :webx-body-state)))
    (let* ((server (plist-get state :server))
           (ws-req (plist-get state :ws-req))
           (expected (plist-get state :expected))
           (buf (encode-coding-string
                 (concat (plist-get state :buffer) chunk)
                 'no-conversion)))
      (plist-put state :buffer buf)
      (when (>= (string-bytes buf) expected)
        (setf (ws-body ws-req) (substring buf 0 expected))
        (set-process-plist proc (plist-put (process-plist proc) :webx-body-state nil))
        (let ((keep (webx-server--dispatch-request server ws-req)))
          (unless (eq keep :keep-alive)
            (webx-server--remove-ws-request server ws-req)
            (when (process-live-p proc)
              (delete-process proc))))))))

(defun webx-server--body-sentinel (proc _event)
  "Clean up buffered request state when PROC disconnects early."
  (when-let* ((state (plist-get (process-plist proc) :webx-body-state))
              ((memq (process-status proc) '(closed exit signal failed))))
    (webx-server--remove-ws-request (plist-get state :server)
                                    (plist-get state :ws-req))
    (set-process-plist proc (plist-put (process-plist proc) :webx-body-state nil))))

(defun webx-server--entry (server ws-req)
  "Entry handler passed to `ws-start' for SERVER and WS-REQ."
  (let* ((proc (ws-process ws-req))
         (cl-header (cdr (assoc :CONTENT-LENGTH (ws-headers ws-req))))
         (body (encode-coding-string (or (ws-body ws-req) "") 'no-conversion))
         (max-bytes (webx-server-max-body-bytes server)))
    (cl-block nil
      (when cl-header
        (let ((cl-str (string-trim cl-header)))
          (unless (string-match-p "\\`[0-9]+\\'" cl-str)
            (webx-server-send-response proc (webx-error 400 "Invalid Content-Length"))
            (cl-return nil))
          (let ((expected (string-to-number cl-str)))
            (when (> expected max-bytes)
              (webx-server-send-response proc (webx-error 413 "Payload too large"))
              (cl-return nil))
            (when (< (string-bytes body) expected)
              (set-process-plist
               proc
               (plist-put (process-plist proc) :webx-body-state
                          (list :server server
                                :ws-req ws-req
                                :expected expected
                                :buffer body)))
              (set-process-filter proc #'webx-server--body-filter)
              (set-process-sentinel proc #'webx-server--body-sentinel)
              (cl-return :keep-alive))
            (setf (ws-body ws-req) (substring body 0 expected)))))
      (webx-server--dispatch-request server ws-req))))

;;; Static files

(defun webx-static--safe-file-p (root-dir candidate)
  "Return non-nil when CANDIDATE is a regular file inside ROOT-DIR."
  (and candidate
       (string-prefix-p root-dir candidate)
       (file-exists-p candidate)
       (not (file-directory-p candidate))
       (string-prefix-p root-dir (file-truename candidate))))

(defun webx-static--etag-for-file (file)
  "Return a deterministic ETag string for FILE using size and mtime."
  (let* ((attrs (file-attributes file))
         (size (or (file-attribute-size attrs) 0))
         (mtime (file-attribute-modification-time attrs))
         (ticks (if mtime (time-convert mtime t) '(0 . 1))))
    (format "\"%d-%d-%d\"" size (car ticks) (cdr ticks))))

(cl-defun webx-static-handler (root &key (cache-control "no-cache"))
  "Return a handler serving files under ROOT safely with ETag validation.
Uses `ws-in-directory-p' and `file-truename' to block path traversal
and symlink escapes.  Responds with 304 Not Modified when `If-None-Match'
matches the file's ETag.  CACHE-CONTROL defaults to \"no-cache\" so
browsers revalidate updated assets against the ETag."
  (let ((root-dir (file-name-as-directory (file-truename (expand-file-name root)))))
    (lambda (request)
      (let* ((rel (or (webx-request-param request "path")
                      (string-remove-prefix "/" (webx-request-path request))))
             (segments (split-string rel "/" t)))
        (cond
         ((or (string-empty-p rel)
              (string-match-p "\0" rel)
              (string-prefix-p "/" rel)
              (member ".." segments))
          (webx-error 403 "Forbidden"))
         (t
          (let ((candidate (ws-in-directory-p root-dir rel)))
            (if (webx-static--safe-file-p root-dir candidate)
                (let* ((etag (webx-static--etag-for-file candidate))
                       (inm (webx-request-header request "If-None-Match"))
                       (cc-headers (when cache-control
                                     (list (cons "Cache-Control" cache-control)))))
                  (if (webx-etag-matches-p inm etag)
                      (webx-response-create
                       :status 304
                       :headers (cons (cons "ETag" etag) cc-headers)
                       :body "")
                    (webx-response-create
                     :status 200
                     :headers (append
                               (list (cons "Content-Type"
                                           (webx-server--mime-for-path candidate))
                                     (cons "ETag" etag))
                               cc-headers)
                     :file candidate)))
              (webx-error 404 "Not found")))))))))

;;; Lifecycle

(cl-defun webx-server-start (&key (host webx-host) (port webx-port)
                                  routes handler middleware ws-hub
                                  (ws-path "/ws") ws-auth-fn
                                  (max-body-bytes webx-max-body-bytes)
                                  log-buffer)
  "Start a `webx-server' on HOST and PORT and return it.
PORT 0 selects an ephemeral port, stored on the returned struct.
ROUTES is a list of `webx-route' objects; HANDLER overrides route
dispatch when non-nil.  MIDDLEWARE is a list of (REQUEST NEXT)
functions.  WS-HUB handles WebSocket upgrades at WS-PATH (default
\"/ws\"), gated by optional WS-AUTH-FN.  MAX-BODY-BYTES caps POST
body buffering.  LOG-BUFFER names an optional `web-server' log."
  (let* ((server (webx-server--create
                  :host host
                  :port port
                  :routes routes
                  :handler handler
                  :middleware middleware
                  :ws-hub (or ws-hub (webx-ws-hub-create))
                  :ws-path ws-path
                  :ws-auth-fn ws-auth-fn
                  :max-body-bytes max-body-bytes
                  :log-buffer log-buffer))
         (ws (ws-start
              (lambda (ws-req) (webx-server--entry server ws-req))
              port
              log-buffer
              :host host))
         (actual-port (process-contact (ws-process ws) :service)))
    (setf (webx-server-ws-server server) ws)
    (setf (webx-server-port server) actual-port)
    server))

(defun webx-server-stop (server)
  "Stop SERVER and close all active HTTP and WebSocket connections."
  (when-let* ((hub (webx-server-ws-hub server)))
    (seq-do (lambda (client)
              (let ((proc (webx-ws-client-process client)))
                (webx-ws-prune-client hub client)
                (when (and (processp proc) (process-live-p proc))
                  (delete-process proc))))
            (map-values (webx-ws-hub-clients hub))))
  (when-let* ((ws (webx-server-ws-server server)))
    (ws-stop ws)
    (setf (webx-server-ws-server server) nil)))

(provide 'webx-server)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-server.el ends here
