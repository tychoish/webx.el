;;; webx.el --- Lisp-first web application framework -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (web-server "0.1.2") (modus-themes "4.0.0") (annotated-completing-read "0.1") (logx "0.2.0") (uuidgen "1.2") (clix "0.1.0"))
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; webx is a small framework for building interactive web applications
;; inside Emacs.  HTML is written as `dom.el' sexps, CSS as alists
;; (`webx-css'), and handlers are plain Emacs Lisp functions served by
;; `web-server.el' (`webx-server').
;;
;; This file holds the transport-independent core shared by every other
;; module:
;;
;; - `webx-request': the request object handed to every handler.
;; - `webx-response': the value handlers return (or pass to
;;   `webx-respond' when they answer asynchronously).
;; - Route patterns, `webx-route-match', `webx-dispatch' and the
;;   `webx-defroute' macro that defines a handler and adds it to a route
;;   table.
;; - `webx-defwidget', which defines a `dom' component together with the
;;   CSS rules it needs.
;;
;; A route table is a list of `webx-route' objects.  Handlers take one
;; argument, a `webx-request', and return a `webx-response', a string
;; (sent as HTML), or the keyword `:async'.  An `:async' handler must
;; later call `webx-respond' exactly once.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(defgroup webx nil
  "Lisp-first web application framework."
  :group 'comm
  :prefix "webx-")

(defcustom webx-host "127.0.0.1"
  "Default interface address that webx servers bind to."
  :type 'string
  :group 'webx)

(defcustom webx-port 8787
  "Default TCP port that webx servers listen on."
  :type 'natnum
  :group 'webx)

(defcustom webx-max-body-bytes (* 4 1024 1024)
  "Largest request body, in bytes, that webx servers accept.
Larger requests receive a 413 Payload Too Large response."
  :type 'natnum
  :group 'webx)

;;; Requests

(cl-defstruct (webx-request
               (:constructor webx-request-create)
               (:copier webx-request-copy))
  "An HTTP request as seen by a webx handler."
  (method nil :documentation "Upper-case method symbol, e.g. `GET'.")
  (path "/" :documentation "Path relative to the mount prefix.")
  (prefix "" :documentation "Mount prefix stripped from the path.")
  (query nil :documentation "Alist of (NAME . VALUE) query strings.")
  (headers nil :documentation "Alist of (KEYWORD . VALUE) headers.")
  (body "" :documentation "Raw request body as a unibyte string.")
  (params nil :documentation "Alist of (NAME . VALUE) path params.")
  (process nil :documentation "Network process of the connection.")
  (state nil :documentation "Plist for middleware and app data."))

(defun webx-request-header (request name)
  "Return the value of header NAME in REQUEST, or nil.
NAME is a string or keyword and matches case-insensitively."
  (let ((key (upcase (string-remove-prefix
                      ":" (if (keywordp name) (symbol-name name) name)))))
    (cdr (seq-find (lambda (pair)
                     (string= key (upcase (string-remove-prefix
                                           ":" (format "%s" (car pair))))))
                   (webx-request-headers request)))))

(defun webx-request-param (request name)
  "Return path parameter NAME (a string) captured for REQUEST."
  (alist-get name (webx-request-params request) nil nil #'equal))

(defun webx-request-query-param (request name)
  "Return query parameter NAME (a string) of REQUEST."
  (alist-get name (webx-request-query request) nil nil #'equal))

(defun webx-request-url (request)
  "Return the full path of REQUEST, including its mount prefix."
  (concat (string-remove-suffix "/" (webx-request-prefix request))
          (webx-request-path request)))

(defun webx-request-json (request &optional array-type)
  "Parse the body of REQUEST as JSON and return a plist.
Return nil when the body is empty.  Signal `json-error' when the body
is not valid JSON.  ARRAY-TYPE is `list' (the compatibility default) or
`array' for vectors.  Prefer `array' for JSON round trips: vectors
preserve empty arrays and are accepted by `webx-json'."
  (let ((body (webx-request-body request)))
    (unless (string-empty-p body)
      (json-parse-string (decode-coding-string body 'utf-8)
                         :object-type 'plist
                         :array-type (or array-type 'list)
                         :null-object nil
                         :false-object :false))))

(defun webx-request-mutating-p (request)
  "Return non-nil when REQUEST uses a state-changing HTTP method."
  (memq (webx-request-method request) '(POST PUT PATCH DELETE)))

(defun webx-request-user-login (request)
  "Return the trimmed `Tailscale-User-Login' header of REQUEST, or nil."
  (when-let* ((val (webx-request-header request "Tailscale-User-Login"))
              (trimmed (string-trim val))
              ((not (string-empty-p trimmed))))
    trimmed))

(defun webx-request-suppress-log (request)
  "Suppress happy-path completion logging for REQUEST.
Sets `:suppress-log' to t in REQUEST's state plist so the transport
skips its default INFO completion message while still logging warnings
and errors and running telemetry hooks."
  (setf (webx-request-state request)
        (plist-put (webx-request-state request) :suppress-log t)))

(defun webx-request-duration-ms (request)
  "Return elapsed duration in milliseconds for REQUEST, or nil.
Computes the elapsed time from `:request-start' in REQUEST's state
plist when present."
  (when-let* ((started (plist-get (webx-request-state request) :request-start)))
    (* 1000.0 (- (float-time) started))))

;;; Responses

(cl-defstruct (webx-response
               (:constructor webx-response-create))
  "An HTTP response produced by a webx handler."
  (status 200 :documentation "Integer HTTP status code.")
  (headers nil :documentation "Alist of (NAME . VALUE) strings.")
  (body "" :documentation "Body string; multibyte text is UTF-8 encoded.")
  (file nil :documentation "Absolute path of a file to send instead."))

(cl-defun webx-html (body &key (status 200) headers)
  "Return a `webx-response' with HTML BODY.
BODY is a string or a `dom' node, which is printed with `dom-print'.
STATUS and HEADERS default to 200 and no extra headers."
  (webx-response-create
   :status status
   :headers (cons '("Content-Type" . "text/html; charset=utf-8") headers)
   :body (if (stringp body) body (webx-dom-to-string body))))

(cl-defun webx-json (value &key (status 200) headers)
  "Return a `webx-response' whose body is VALUE encoded as JSON.
VALUE uses `json-serialize' conventions: plists or alists for objects,
vectors for arrays.  STATUS and HEADERS are as in `webx-html'."
  (webx-response-create
   :status status
   :headers (cons '("Content-Type" . "application/json") headers)
   :body (json-serialize value :null-object nil :false-object :false)))

(cl-defun webx-text (body &key (status 200) headers)
  "Return a plain text `webx-response' with BODY, STATUS and HEADERS."
  (webx-response-create
   :status status
   :headers (cons '("Content-Type" . "text/plain; charset=utf-8") headers)
   :body body))

(defun webx-redirect (location &optional status)
  "Return a redirect response to LOCATION with STATUS (default 302)."
  (webx-response-create :status (or status 302)
                        :headers `(("Location" . ,location))))

(defun webx-error (status &optional message)
  "Return a JSON error response with STATUS and MESSAGE."
  (webx-json (list :error (or message (format "HTTP %d" status)))
             :status status))

(defconst webx--dom-print-escapes-p
  (and (string-match-p
        "&lt;"
        (with-temp-buffer (dom-print '(p nil "<")) (buffer-string)))
       t)
  "Non-nil when `dom-print' escapes HTML entities in text nodes.")

(defun webx--dom-escape-node (node)
  "Return a copy of `dom' NODE with text nodes entity-escaped.
Used on Emacs 29 where `dom-print' prints raw text nodes."
  (cond
   ((stringp node) (url-insert-entities-in-string node))
   ((consp node)
    (cons (car node)
          (cons (cadr node)
                (seq-map #'webx--dom-escape-node (cddr node)))))
   (t node)))

(defun webx--dom-raw-text (node source replacements)
  "Copy NODE, storing raw text in REPLACEMENTS for printing.
SOURCE is the printed original tree, used to exclude token collisions.
REPLACEMENTS is a symbol holding an alist of placeholder/text pairs.
Reject enclosing end tags and script HTML comment transitions.
Elements tagged `webx--raw-html' substitute their trusted HTML string
verbatim (used only by explicit `webx-trusted-html' boundaries)."
  (cond
   ((not (consp node)) node)
   ((eq (car node) 'webx--raw-html)
    (let ((html (mapconcat #'identity (cddr node) ""))
          (token (make-temp-name "webx-raw-")))
      (while (or (string-search token source)
                 (assoc token (symbol-value replacements)))
        (setq token (make-temp-name "webx-raw-")))
      (set replacements (cons (cons token html) (symbol-value replacements)))
      (list 'webx--raw-html nil token)))
   ((memq (car node) '(style script))
    (let ((text (mapconcat #'identity (cddr node) ""))
          (token (make-temp-name "webx-raw-")))
      (while (or (string-search token source)
                 (assoc token (symbol-value replacements)))
        (setq token (make-temp-name "webx-raw-")))
      (when (or (let ((case-fold-search t))
                  (string-match-p
                   (concat "</" (symbol-name (car node)) "[ \t\r\n\f/>]")
                   text))
                (and (eq (car node) 'script)
                     (string-match-p "<!--" text)))
        (user-error "Unsafe HTML delimiter in raw style/script text"))
      (set replacements (cons (cons token text) (symbol-value replacements)))
      (list (car node) (cadr node) token)))
   (t
    (cons (car node)
          (cons (cadr node)
                (seq-map (lambda (child)
                           (webx--dom-raw-text child source replacements))
                         (cddr node)))))))

(defvar webx--dom-raw-replacements nil
  "Dynamically bound raw text substitutions during DOM rendering.")

(defun webx-dom-to-string (node)
  "Return `dom' NODE printed as an HTML5 document or fragment string.
An `html' root element is preceded by a doctype.  Style and script text
is preserved verbatim; enclosing end tags and script HTML comments
are rejected.  Explicit `webx--raw-html' nodes are replaced verbatim."
  (let* ((webx--dom-raw-replacements nil)
         (prepared (webx--dom-raw-text node (prin1-to-string node)
                                       'webx--dom-raw-replacements)))
    (with-temp-buffer
      (when (eq (car-safe node) 'html)
        (insert "<!DOCTYPE html>\n"))
      (dom-print (if webx--dom-print-escapes-p
                     prepared
                   (webx--dom-escape-node prepared)))
      (let ((case-fold-search nil))
        (dolist (pair webx--dom-raw-replacements)
          (goto-char (point-min))
          (let ((wrapper (concat "<webx--raw-html>" (car pair) "</webx--raw-html>")))
            (cond
             ((search-forward wrapper nil t)
              (replace-match (cdr pair) t t))
             ((search-forward (car pair) nil t)
              (replace-match (cdr pair) t t))))))
      (buffer-string))))

(defun webx-response-normalize (value)
  "Coerce handler return VALUE into a `webx-response'.
Strings and `dom' nodes become HTML responses.  `:async' passes through
unchanged.  nil becomes a 404 response."
  (cond
   ((webx-response-p value) value)
   ((eq value :async) value)
   ((null value) (webx-error 404 "Not found"))
   ((stringp value) (webx-html value))
   ((and (consp value) (symbolp (car value))) (webx-html value))
   (t (error "Unsupported webx handler result: %S" value))))

(defvar webx-respond-function nil
  "Function the transport uses to deliver asynchronous responses.
Called with a `webx-request' and a `webx-response'.  `webx-server' sets
this; tests may bind it.")

(declare-function webx-http-dispatch-operation "webx-http" (operation request))
(declare-function webx-http-validate-response "webx-http" (operation request response))

(defun webx-respond (request response)
  "Send RESPONSE for REQUEST from an asynchronous handler.
RESPONSE may be anything `webx-response-normalize' accepts.
When REQUEST carries an `:http-operation', validate RESPONSE against
its contract before delivery."
  (let* ((state (webx-request-state request))
         (fn (or (plist-get state :webx-respond)
                 webx-respond-function)))
    (unless fn
      (error "No webx transport is installed"))
    (let* ((norm (webx-response-normalize response))
           (op (plist-get state :http-operation))
           (checked (if (and op (fboundp 'webx-http-validate-response))
                        (webx-http-validate-response op request norm)
                      norm)))
      (funcall fn request checked))))

;;; Subsystem response aliases

(defalias 'webx-response-html #'webx-html)
(defalias 'webx-response-json #'webx-json)
(defalias 'webx-response-text #'webx-text)
(defalias 'webx-response-redirect #'webx-redirect)
(defalias 'webx-response-error #'webx-error)

;;; Routes

(cl-defstruct (webx-route
               (:constructor webx-route--create)
               (:copier webx-route--copy))
  "A route: METHOD and PATTERN mapped to HANDLER."
  (name nil :documentation "Symbol naming the route, or nil.")
  (method nil :documentation "Method symbol, or t for any method.")
  (pattern "/" :documentation "Path pattern string.")
  (segments nil :documentation "Parsed pattern segments.")
  (handler nil :documentation "Function of one `webx-request'.")
  (openapi nil :documentation "Optional OpenAPI operation metadata plist.")
  (operation nil :documentation "Optional `webx-http-operation' descriptor."))

(defun webx--split-path (path)
  "Return the non-empty, URL-decoded segments of PATH."
  (seq-map (lambda (segment) (decode-coding-string
                              (url-unhex-string segment) 'utf-8))
           (split-string path "/" t)))

(defun webx--parse-pattern (pattern)
  "Parse route PATTERN into a list of segment matchers.
Each matcher is a literal string, (param . NAME) for \":NAME\", or
\(rest . NAME) for a trailing \"*NAME\" (or bare \"*\")."
  (seq-map (lambda (segment)
             (pcase segment
               ((rx bos ":" (let name (+ anychar)) eos) (cons 'param name))
               ((rx bos "*" (let name (* anychar)) eos)
                (cons 'rest (if (string-empty-p name) "*" name)))
               (_ segment)))
           (split-string pattern "/" t)))

(defun webx-route (method pattern handler &optional name openapi operation)
  "Return a `webx-route' for METHOD, PATTERN and HANDLER.
METHOD is a method symbol such as `GET', or t to match any method.
PATTERN is a path such as \"/n/:id\" or \"/static/*path\".  HANDLER
is called with a `webx-request'.  NAME optionally names the route.
OPENAPI is an optional plist of OpenAPI operation metadata.
OPERATION is an optional `webx-http-operation' contract descriptor."
  (webx-route--create :name name :method method :pattern pattern
                      :segments (webx--parse-pattern pattern)
                      :handler handler :openapi openapi
                      :operation operation))

(defun webx--merge-plist (base extra)
  "Return a new plist merging EXTRA entries onto BASE."
  (let ((out (copy-sequence base))
        (rest extra))
    (while rest
      (let ((k (pop rest))
            (v (pop rest)))
        (setq out (plist-put out k v))))
    out))

(defun webx--plist-p (value)
  "Return non-nil when VALUE is nil or an even-length list."
  (and (listp value) (cl-evenp (length value))))

(defun webx-route-with-openapi (route metadata)
  "Return a copy of ROUTE with OpenAPI plist METADATA merged in.
Does not mutate ROUTE.  METADATA must be a plist or nil."
  (unless (webx-route-p route)
    (user-error "Expected a webx-route, got: %S" route))
  (when (and metadata (not (webx--plist-p metadata)))
    (user-error "OpenAPI route metadata must be a plist: %S" metadata))
  (let ((copy (webx-route--copy route)))
    (setf (webx-route-openapi copy)
          (webx--merge-plist (webx-route-openapi route) metadata))
    copy))

(defun webx-route-with-operation (route operation)
  "Return a copy of ROUTE with `webx-http-operation' OPERATION attached."
  (unless (webx-route-p route)
    (user-error "Expected a webx-route, got: %S" route))
  (let ((copy (webx-route--copy route)))
    (setf (webx-route-operation copy) operation)
    copy))

(defun webx--match-segments (matchers segments)
  "Match MATCHERS against path SEGMENTS.
Return an alist of captured params (possibly empty) wrapped in a list,
or nil when they do not match."
  (cl-block nil
    (let ((params nil))
      (while matchers
        (let ((matcher (pop matchers)))
          (pcase matcher
            (`(rest . ,name)
             (push (cons name (string-join segments "/")) params)
             (cl-return (list (nreverse params))))
            ((guard (null segments)) (cl-return nil))
            (`(param . ,name) (push (cons name (pop segments)) params))
            ((pred (equal (car segments))) (pop segments))
            (_ (cl-return nil)))))
      (when (null segments)
        (list (nreverse params))))))

(defun webx-route-match (route method path)
  "Return captured params when ROUTE matches METHOD and PATH.
The return value is a list whose car is the params alist, so a match
without params is (nil) rather than nil.  HEAD matches GET routes."
  (when (or (eq (webx-route-method route) t)
            (eq (webx-route-method route) method)
            (and (eq method 'HEAD) (eq (webx-route-method route) 'GET)))
    (webx--match-segments (webx-route-segments route)
                          (webx--split-path path))))

(defun webx-find-route (routes method path)
  "Return (ROUTE . PARAMS) for the first of ROUTES matching METHOD PATH.
For `HEAD' requests, prefer an explicit `HEAD' route over a `GET'
fallback match."
  (let ((head-fallback nil))
    (cl-block nil
      (dolist (route routes)
        (when-let* ((match (webx-route-match route method path)))
          (if (and (eq method 'HEAD)
                   (eq (webx-route-method route) 'GET))
              (unless head-fallback
                (setq head-fallback (cons route (car match))))
            (cl-return (cons route (car match))))))
      head-fallback)))

(defun webx--allowed-methods (routes path)
  "Return distinct HTTP methods from ROUTES matching PATH.
Include HEAD when a GET route is available."
  (delete-dups
   (seq-mapcat
    (lambda (route)
      (when (webx--match-segments (webx-route-segments route)
                                  (webx--split-path path))
        (if (eq (webx-route-method route) 'GET)
            '(GET HEAD)
          (list (webx-route-method route)))))
    routes)))

(defun webx-dispatch (routes request)
  "Dispatch REQUEST to the first matching route in ROUTES.
Return a `webx-response' or `:async'.  Unmatched paths yield 404 and
paths that match only another method yield 405 with an Allow header.
User input and JSON parsing errors yield 400; other handler errors
yield a 500 response instead of propagating."
  (let ((method (webx-request-method request))
        (path (webx-request-path request)))
    (if-let* ((found (webx-find-route routes method path)))
        (let* ((route (car found))
               (prefix (webx-request-prefix request))
               (state (plist-put (webx-request-state request)
                                 :route (webx-route-pattern route))))
          (if (and (stringp prefix) (not (string-empty-p prefix)))
              (setq state (plist-put state :route-prefix prefix))
            (when (plist-member state :route-prefix)
              (setq state (plist-put state :route-prefix nil))))
          (when-let* ((name (webx-route-name route)))
            (setq state (plist-put state :route-name name)))
          (let ((op (webx-route-operation route)))
            (when op
              (setq state (plist-put state :http-operation op)))
            (setf (webx-request-state request) state)
            (setf (webx-request-params request) (cdr found))
            (condition-case err
                (if (and op (fboundp 'webx-http-dispatch-operation))
                    (webx-http-dispatch-operation op request)
                  (webx-response-normalize
                   (funcall (webx-route-handler route) request)))
              (user-error (webx-error 400 (error-message-string err)))
              (json-error (webx-error 400 "Invalid JSON request body"))
              (error
               (message "webx handler error: %s" (error-message-string err))
               (webx-error 500 "Internal server error")))))
      (if-let* ((methods (webx--allowed-methods routes path)))
          (let ((response (webx-error 405 "Method not allowed")))
            (push (cons "Allow" (mapconcat #'symbol-name methods ", "))
                  (webx-response-headers response))
            response)
        (webx-error 404 "Not found")))))

(defmacro webx-defroutes (table &optional docstring)
  "Define TABLE as an empty route table variable with DOCSTRING.
Routes are added to it with `webx-defroute'."
  (declare (indent 1) (doc-string 2))
  `(defvar ,table nil ,(or docstring "Route table for webx.")))

(defmacro webx-defroute (table name spec arglist &rest body)
  "Define handler NAME and register it in route TABLE.
SPEC is (METHOD PATTERN), e.g. (GET \"/n/:id\").  ARGLIST is a list of
one symbol bound to the `webx-request'.  BODY may start with a
docstring.  Redefining NAME replaces its earlier route in TABLE, so
re-evaluating a definition is safe.

  (webx-defroute my-app-routes my-app-note (GET \"/n/:id\") (req)
    \"Render a note.\"
    (webx-html (format \"note %s\" (webx-request-param req \"id\"))))"
  (declare (indent 4) (doc-string 5))
  (pcase-let ((`(,method ,pattern) spec))
    `(progn
       (defun ,name ,arglist ,@body)
       (setq ,table (webx--add-route
                     ,table (webx-route ',method ,pattern #',name ',name)))
       ',name)))

(defun webx--add-route (table route)
  "Return TABLE with ROUTE appended, replacing a route of the same name."
  (append (seq-remove (lambda (existing)
                        (and (webx-route-name route)
                             (eq (webx-route-name existing)
                                 (webx-route-name route))))
                      table)
          (list route)))

;;; Widgets

(defvar webx-widget-styles nil
  "Alist mapping widget name symbols to their `webx-css' rules.")

(defmacro webx-defwidget (name arglist &rest body)
  "Define NAME as a widget: a function of ARGLIST returning a `dom' node.
BODY may start with a docstring followed by a `:css' keyword whose
value is a form evaluating to `webx-css' rules the widget needs; those
rules are recorded in `webx-widget-styles' and collected by
`webx-widget-stylesheet'.

  (webx-defwidget my-badge (label)
    \"Return a badge showing LABEL.\"
    :css \\='((\".badge\" (padding . \"2px 6px\")))
    `(span ((class . \"badge\")) ,label))"
  (declare (indent 2) (doc-string 3))
  (let* ((doc (when (stringp (car body)) (list (pop body))))
         (css (when (eq (car body) :css) (pop body) (pop body))))
    `(progn
       (setf (alist-get ',name webx-widget-styles) ,css)
       (defun ,name ,arglist ,@doc ,@body))))

(defun webx-widget-stylesheet (&optional widgets)
  "Return the concatenated CSS rules of WIDGETS.
WIDGETS is a list of widget name symbols; nil means every widget."
  (thread-last (or widgets (reverse (map-keys webx-widget-styles)))
               (seq-mapcat (lambda (widget)
                             (alist-get widget webx-widget-styles)))))

(defun webx--strip-weak-etag (tag)
  "Strip optional weak prefix `W/' and whitespace from ETag TAG."
  (let ((trimmed (string-trim (or tag ""))))
    (if (string-prefix-p "W/" trimmed)
        (string-trim (substring trimmed 2))
      trimmed)))

(defun webx-etag-matches-p (if-none-match etag)
  "Return non-nil when IF-NONE-MATCH header matches ETAG (RFC 9110 weak)."
  (when (and (stringp if-none-match) (not (string-empty-p if-none-match)))
    (let ((target (webx--strip-weak-etag etag))
          (candidates (split-string if-none-match "," t)))
      (seq-some (lambda (cand)
                  (let ((clean (webx--strip-weak-etag cand)))
                    (or (string= clean "*")
                        (string= clean target))))
                candidates))))

(provide 'webx)
;;; webx.el ends here
