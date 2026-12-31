;;; test-webx-server.el --- Tests for webx-server and WS hub -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Integration tests over real loopback TCP sockets verifying routing,
;; multi-chunk >64 KiB POST buffering, 413 limits, traversal-safe
;; static files, :async responses, and RFC6455 WebSocket pub/sub.

;;; Code:

(require 'ert)
(require 'json)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path
             (expand-file-name
              ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'test-helper)
(require 'webx-server)

(defun test-webx--raw-http (port chunks &optional timeout)
  "Send raw CHUNKS sequentially to 127.0.0.1:PORT and return response."
  (let* ((buf "")
         (done nil)
         (proc (make-network-process
                :name "test-webx-http"
                :host "127.0.0.1"
                :service port
                :coding 'binary
                :filter (lambda (_p s)
                          (setq buf (concat buf (string-as-unibyte s))))
                :sentinel (lambda (_p _e) (setq done t)))))
    (unwind-protect
        (progn
          (seq-do (lambda (chunk)
                    (process-send-string proc chunk)
                    (accept-process-output proc 0.02))
                  chunks)
          (let ((deadline (+ (float-time) (or timeout 3.0))))
            (while (and (not done) (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (decode-coding-string buf 'utf-8))
      (when (process-live-p proc)
        (delete-process proc)))))

(defun test-webx--http-request (port method path &optional body headers)
  "Send an HTTP request to 127.0.0.1:PORT and return the raw response."
  (let* ((payload (if body (encode-coding-string body 'utf-8) ""))
         (hdrs (concat (format "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\n"
                               method path port)
                       (mapconcat (lambda (h) (format "%s: %s\r\n" (car h) (cdr h)))
                                  headers "")
                       (when body
                         (format "Content-Length: %d\r\n" (string-bytes payload)))
                       "Connection: close\r\n\r\n")))
    (test-webx--raw-http port (list (concat hdrs payload)))))

(defun test-webx--ws-mask-frame (text &optional opcode)
  "Build a masked client RFC6455 frame containing TEXT and OPCODE."
  (let* ((payload (encode-coding-string text 'utf-8))
         (len (length payload))
         (op (or opcode 1))
         (mask (unibyte-string #x12 #x34 #x56 #x78))
         (masked (make-string len 0))
         (idx 0))
    (while (< idx len)
      (aset masked idx (logxor (aref payload idx) (aref mask (mod idx 4))))
      (setq idx (1+ idx)))
    (concat
     (cond
      ((< len 126) (unibyte-string (logior #x80 op) (logior #x80 len)))
      (t (unibyte-string (logior #x80 op) (logior #x80 126)
                         (logand (ash len -8) #xff)
                         (logand len #xff))))
     mask
     masked)))

(defun test-webx--ws-read-frame (buf)
  "Parse one unmasked server RFC6455 frame from unibyte BUF."
  (when (>= (length buf) 2)
    (let* ((op (logand (aref buf 0) #x0f))
           (len7 (logand (aref buf 1) #x7f))
           (offset 2)
           (plen len7))
      (when (= len7 126)
        (when (< (length buf) 4) (setq plen nil))
        (when plen
          (setq plen (webx-ws--read-uint buf 2 2))
          (setq offset 4)))
      (when (and plen (>= (length buf) (+ offset plen)))
        (list :opcode op
              :payload (substring buf offset (+ offset plen))
              :rest (substring buf (+ offset plen)))))))

(ert-deftest test-webx-server-routing-and-async ()
  "Verify route params, query strings, errors, and :async responses."
  (let ((server
         (webx-server-start
          :port 0
          :routes
          (list
           (webx-route 'GET "/hello/:name"
                       (lambda (req)
                         (webx-json
                          (list :name (webx-request-param req "name")
                                :q (webx-request-query-param req "q")))))
           (webx-route 'GET "/later"
                       (lambda (req)
                         (run-at-time 0.02 nil #'webx-respond req
                                      (webx-text "async-ok"))
                         :async))))))
    (unwind-protect
        (let* ((port (webx-server-port server))
               (resp (test-webx--http-request port "GET" "/hello/ada?q=1"))
               (async-resp (test-webx--http-request port "GET" "/later"))
               (missing (test-webx--http-request port "GET" "/nope")))
          (should (string-match-p "HTTP/1.1 200 " resp))
          (should (string-match-p "\"name\":\"ada\"" resp))
          (should (string-match-p "\"q\":\"1\"" resp))
          (should (string-match-p "HTTP/1.1 200 " async-resp))
          (should (string-match-p "async-ok" async-resp))
          (should (string-match-p "HTTP/1.1 404 " missing)))
      (webx-server-stop server))))

(ert-deftest test-webx-server-multichunk-post-and-413 ()
  "Buffer >64 KiB chunked POST bodies intact and reject oversized ones."
  (let* ((received nil)
         (server
          (webx-server-start
           :port 0
           :max-body-bytes (* 128 1024)
           :routes
           (list (webx-route 'POST "/echo"
                             (lambda (req)
                               (setq received (webx-request-body req))
                               (webx-text (number-to-string
                                           (string-bytes received)))))))))
    (unwind-protect
        (let* ((port (webx-server-port server))
               (big (make-string (* 96 1024) ?X))
               (head (format
                      "POST /echo HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Length: %d\r\nConnection: close\r\n\r\n"
                      port (string-bytes big)))
               (chunks (list (concat head (substring big 0 10000))
                             (substring big 10000 50000)
                             (substring big 50000 80000)
                             (substring big 80000)))
               (resp (test-webx--raw-http port chunks))
               (too-big (test-webx--http-request
                         port "POST" "/echo" (make-string (* 140 1024) ?Z))))
          (should (string-match-p "HTTP/1.1 200 " resp))
          (should (= (string-bytes big) (string-bytes received)))
          (should (string= big received))
          (should (string-match-p "HTTP/1.1 413 " too-big)))
      (webx-server-stop server))))

(ert-deftest test-webx-server-static-traversal-and-mime ()
  "Serve .mjs with JS MIME type and reject traversal and symlink escapes."
  (let* ((tmp (make-temp-file "webx-static-" t))
         (outside (make-temp-file "webx-outside-"))
         (sibling (concat tmp "-evil"))
         (server nil))
    (unwind-protect
        (progn
          (make-directory sibling t)
          (make-directory (expand-file-name "runtime" tmp) t)
          (with-temp-file (expand-file-name "app.mjs" tmp)
            (insert "export const x = 1;\n"))
          (with-temp-file (expand-file-name "runtime/prelude.mjs" tmp)
            (insert "export const rt = 2;\n"))
          (with-temp-file (expand-file-name "secret.txt" sibling)
            (insert "nope"))
          (with-temp-file outside (insert "secret"))
          (make-symbolic-link outside (expand-file-name "link.txt" tmp))
          (setq server
                (webx-server-start
                 :port 0
                 :routes (list (webx-route 'GET "/static/*path"
                                           (webx-static-handler tmp)))))
          (let* ((port (webx-server-port server))
                 (ok (test-webx--http-request port "GET" "/static/app.mjs"))
                 (etag (when (string-match "ETag: \\(\"[^\"]+\"\\)" ok)
                         (match-string 1 ok)))
                 (not-mod (test-webx--raw-http
                           port
                           (list (format "GET /static/app.mjs HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nIf-None-Match: %s\r\nConnection: close\r\n\r\n"
                                         port etag))))
                 (weak-not-mod (test-webx--raw-http
                                port
                                (list (format "GET /static/app.mjs HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nIf-None-Match: W/%s\r\nConnection: close\r\n\r\n"
                                              port etag))))
                 (stale-tag (test-webx--raw-http
                             port
                             (list (format "GET /static/app.mjs HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nIf-None-Match: \"old\"\r\nConnection: close\r\n\r\n"
                                           port))))
                 (rt (test-webx--http-request port "GET" "/static/runtime/prelude.mjs"))
                 (rt-trav (test-webx--http-request port "GET" "/static/runtime/../../etc/passwd"))
                 (trav (test-webx--http-request port "GET" "/static/../etc/passwd"))
                 (sym (test-webx--http-request port "GET" "/static/link.txt")))
            (should (string-match-p "HTTP/1.1 200 " ok))
            (should (string-match-p "text/javascript" ok))
            (should (string-match-p "Cache-Control: no-cache" ok))
            (should etag)
            (should (string-match-p "export const x = 1;" ok))
            (should (string-match-p "HTTP/1.1 304 " not-mod))
            (should-not (string-match-p "Content-Length:" not-mod))
            (should-not (string-match-p "export const x = 1;" not-mod))
            (should (string-match-p "HTTP/1.1 304 " weak-not-mod))
            (should (string-match-p "HTTP/1.1 200 " stale-tag))
            (should (string-match-p "export const x = 1;" stale-tag))
            (should (string-match-p "HTTP/1.1 200 " rt))
            (should (string-match-p "text/javascript" rt))
            (should (string-match-p "export const rt = 2;" rt))
            (should (string-match-p "HTTP/1.1 403 " rt-trav))
            (should (string-match-p "HTTP/1.1 403 " trav))
            (should (string-match-p "HTTP/1.1 404 " sym))))
      (when server (webx-server-stop server))
      (delete-directory tmp t)
      (delete-directory sibling t)
      (delete-file outside))))

(ert-deftest test-webx-server-websocket-pubsub-and-prune ()
  "Test RFC6455 upgrade, split frames, PING/PONG, pub/sub, and pruning."
  (let* ((seen nil)
         (hub (webx-ws-hub-create
               :on-message (lambda (client msg h)
                             (push msg seen)
                             (webx-ws-send h client (concat "echo:" msg)))))
         (server (webx-server-start :port 0 :ws-hub hub :ws-path "/ws"))
         (buf "")
         (proc nil))
    (unwind-protect
        (let* ((port (webx-server-port server))
               (key "dGhlIHNhbXBsZSBub25jZQ=="))
          (setq proc (make-network-process
                      :name "test-webx-ws"
                      :host "127.0.0.1"
                      :service port
                      :coding 'binary
                      :filter (lambda (_p s)
                                (setq buf (concat buf (string-as-unibyte s))))))
          (process-send-string
           proc
           (format "GET /ws HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: %s\r\nSec-WebSocket-Version: 13\r\n\r\n"
                   port key))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (not (string-match-p "\r\n\r\n" buf))
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (should (string-match-p "HTTP/1.1 101 " buf))
          (setq buf "")
          (should (= 1 (webx-ws-client-count hub)))
          ;; Split a masked subscribe frame across two TCP writes.
          (let ((sub-frame (test-webx--ws-mask-frame
                            "{\"type\":\"subscribe\",\"topic\":\"news\"}")))
            (process-send-string proc (substring sub-frame 0 5))
            (accept-process-output proc 0.02)
            (process-send-string proc (substring sub-frame 5)))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (not (test-webx--ws-read-frame buf))
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (let ((f1 (test-webx--ws-read-frame buf)))
            (should f1)
            (should (string-match-p "subscribed" (plist-get f1 :payload)))
            (setq buf (plist-get f1 :rest)))
          ;; Broadcast over topic.
          (should (= 1 (webx-ws-broadcast hub "news" '(:type "msg" :text "hi"))))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (not (test-webx--ws-read-frame buf))
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (let ((f2 (test-webx--ws-read-frame buf)))
            (should f2)
            (should (string-match-p "\"hi\"" (plist-get f2 :payload)))
            (setq buf (plist-get f2 :rest)))
          ;; Echo and PING->PONG.
          (process-send-string proc (test-webx--ws-mask-frame "hello"))
          (process-send-string proc (test-webx--ws-mask-frame "pk" 9))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (not (and (string-match-p "echo:hello" buf)
                                  (string-match-p "pk" buf)))
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (should (string-match-p "echo:hello" buf))
          (should (string-match-p "pk" buf))
          (should (equal '("hello") seen))
          ;; Dead socket pruning.
          (delete-process proc)
          (setq proc nil)
          (accept-process-output nil 0.05)
          (should (= 0 (webx-ws-broadcast hub "news" '(:type "msg" :text "gone"))))
          (should (= 0 (webx-ws-client-count hub))))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (webx-server-stop server))))

(ert-deftest test-webx-server-204-304-head-and-once-async ()
  "Suppress Content-Length/body on 204/304, omit HEAD body, finish async once."
  (let* ((async-calls 0)
         (server
          (webx-server-start
           :port 0
           :routes
           (list
            (webx-route 'GET "/empty"
                        (lambda (_req) (webx-response-create :status 204 :body "ignored")))
            (webx-route 'GET "/not-mod"
                        (lambda (_req)
                          (webx-response-create
                           :status 304
                           :headers '(("ETag" . "\"abc\""))
                           :body "ignored")))
            (webx-route 'GET "/doc"
                        (lambda (_req) (webx-text "hello-world")))
            (webx-route 'HEAD "/doc"
                        (lambda (_req)
                          (webx-text "head-custom"
                                     :headers '(("X-Head-Route" . "explicit")))))
            (webx-route 'GET "/get-only"
                        (lambda (_req) (webx-text "12345")))
            (webx-route 'GET "/once"
                        (lambda (req)
                          (run-at-time 0.02 nil
                                       (lambda ()
                                         (cl-incf async-calls)
                                         (webx-respond req (webx-text "first"))
                                         (webx-respond req (webx-text "second"))))
                          :async))))))
    (unwind-protect
        (let* ((port (webx-server-port server))
               (r204 (test-webx--http-request port "GET" "/empty"))
               (r304 (test-webx--http-request port "GET" "/not-mod"))
               (rhead-exp (test-webx--http-request port "HEAD" "/doc"))
               (rhead-fb (test-webx--http-request port "HEAD" "/get-only"))
               (ronce (test-webx--http-request port "GET" "/once")))
          (should (string-match-p "HTTP/1.1 204 " r204))
          (should-not (string-match-p "Content-Length:" r204))
          (should-not (string-match-p "ignored" r204))
          (should (string-match-p "HTTP/1.1 304 " r304))
          (should-not (string-match-p "Content-Length:" r304))
          (should (string-match-p "ETag: \"abc\"" r304))
          (should-not (string-match-p "ignored" r304))
          (should (string-match-p "HTTP/1.1 200 " rhead-exp))
          (should (string-match-p "X-Head-Route: explicit" rhead-exp))
          (should (string-match-p "Content-Length: 11" rhead-exp))
          (should-not (string-match-p "head-custom" rhead-exp))
          (should (string-match-p "HTTP/1.1 200 " rhead-fb))
          (should (string-match-p "Content-Length: 5" rhead-fb))
          (should-not (string-match-p "12345" rhead-fb))
          (should (string-match-p "HTTP/1.1 200 " ronce))
          (should (string-match-p "first" ronce))
          (should-not (string-match-p "second" ronce))
          (should (= 1 async-calls)))
      (webx-server-stop server))))

(provide 'test-webx-server)
;;; test-webx-server.el ends here
