;;; test-webx-apps.el --- Tests for webx-apps registry and launcher -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Unit and live ephemeral-port integration tests for `webx-apps.el'.

;;; Code:

(require 'cl-lib)
(require 'ert)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path
             (expand-file-name
              ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'test-helper)
(require 'webx-apps)

(defun test-webx-apps--http-get (port path)
  "Perform a raw HTTP GET for PATH on 127.0.0.1:PORT."
  (let* ((buf "")
         (done nil)
         (proc (make-network-process
                :name "test-webx-apps-http"
                :host "127.0.0.1"
                :service port
                :coding 'binary
                :filter (lambda (_p s)
                          (setq buf (concat buf (encode-coding-string s 'no-conversion))))
                :sentinel (lambda (_p _e) (setq done t)))))
    (unwind-protect
        (progn
          (process-send-string
           proc
           (format "GET %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n\r\n"
                   path port))
          (let ((deadline (+ (float-time) 3.0)))
            (while (and (not done) (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (decode-coding-string buf 'utf-8))
      (when (process-live-p proc)
        (delete-process proc)))))

(defun test-webx-apps--mask-frame (text)
  "Build a masked client RFC6455 text frame for TEXT."
  (let* ((payload (encode-coding-string text 'utf-8))
         (len (length payload))
         (mask (unibyte-string #x11 #x22 #x33 #x44))
         (masked (make-string len 0))
         (idx 0))
    (while (< idx len)
      (aset masked idx (logxor (aref payload idx) (aref mask (mod idx 4))))
      (setq idx (1+ idx)))
    (concat (unibyte-string #x81 (logior #x80 len)) mask masked)))

(ert-deftest test-webx-apps-registry-and-collisions ()
  "Reject reserved and duplicate prefixes; allow replacing same app."
  (let ((webx-apps-registry (make-hash-table :test #'eq)))
    (should-error (webx-apps-register 'bad :prefix "/") :type 'user-error)
    (should-error (webx-apps-register 'bad :prefix "/_webx") :type 'user-error)
    (webx-apps-register 'alpha :title "Alpha" :prefix "/alpha/")
    (should (equal "/alpha" (webx-app-prefix (webx-apps-get 'alpha))))
    (should-error (webx-apps-register 'beta :prefix "/alpha") :type 'user-error)
    (webx-apps-register 'alpha :title "Alpha 2" :prefix "/alpha")
    (should (equal "Alpha 2" (webx-app-title (webx-apps-get 'alpha))))
    (webx-apps-unregister 'alpha)
    (should-not (webx-apps-get 'alpha))))

(ert-deftest test-webx-apps-longest-prefix-and-boundary ()
  "Match longest prefix on segment boundaries only."
  (let ((webx-apps-registry (make-hash-table :test #'eq)))
    (webx-apps-register 'denote :prefix "/denote")
    (webx-apps-register 'sub :prefix "/denote/sub")
    (let ((m1 (webx-apps-match "/denote"))
          (m2 (webx-apps-match "/denote/n/123"))
          (m3 (webx-apps-match "/denote/sub/x"))
          (m4 (webx-apps-match "/denote-extra")))
      (should (eq 'denote (webx-app-name (car m1))))
      (should (equal "/" (cdr m1)))
      (should (eq 'denote (webx-app-name (car m2))))
      (should (equal "/n/123" (cdr m2)))
      (should (eq 'sub (webx-app-name (car m3))))
      (should (equal "/x" (cdr m3)))
      (should-not m4))))

(ert-deftest test-webx-apps-launcher-and-select ()
  "Render launcher DOM and select/open apps via ACR."
  (let ((webx-apps-registry (make-hash-table :test #'eq))
        (webx-apps--server nil)
        (opened nil)
        (started nil))
    (webx-apps-register 'alpha :title "Alpha" :prefix "/alpha"
                        :description "First app")
    (let ((html (webx-apps-launcher-html)))
      (should (string-match-p "viewport-fit=cover" html))
      (should (string-match-p "webx-main--full-bleed" html))
      (should (string-match-p "class=\"webx-brand\"" html))
      (should (string-match-p "margin-top:auto" html))
      (should (string-match-p "margin-inline:auto" html))
      (should (string-match-p "justify-content:center" html))
      (should (string-match-p "Alpha" html))
      (should (string-match-p "href=\"/alpha/\"" html))
      (should (string-match-p "@media (prefers-color-scheme: dark)" html)))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (table &rest _args)
                 (should (assoc "alpha" table))
                 "alpha"))
              ((symbol-function 'webx-apps-start)
               (lambda (&rest _) (setq started t)))
              ((symbol-function 'browse-url)
               (lambda (url) (setq opened url))))
      (should (eq 'alpha (webx-apps-select)))
      (should started)
      (should (string-suffix-p "/alpha/" opened)))))

(ert-deftest test-webx-apps-dispatch-telemetry-target ()
  "Mounted app dispatch propagates route context into finish telemetry."
  (let ((webx-apps-registry (make-hash-table :test #'eq))
        (logx-events nil)
        (hook-events nil))
    (webx-apps-register
     'denote
     :title "Denote"
     :prefix "/denote"
     :routes (list (webx-route 'GET "/n/:id"
                               (lambda (_req) (webx-text "note-ok"))
                               'denote-note-route)))
    (let ((req (webx-request-create
                :method 'GET
                :path "/denote/n/20261228"
                :prefix ""
                :state (list :request-id "req-mounted-1"
                             :request-start (float-time)))))
      (cl-letf (((symbol-function 'logx--emit-event)
                 (lambda (level cat msg _src data)
                   (push (list :level level :cat cat :msg msg :data data)
                         logx-events)))
                ((symbol-function 'logx--level-enabled-p)
                 (lambda (_lvl _cat) t)))
        (let ((webx-server-log-enabled t)
              (webx-server-log-completed t)
              (webx-server-request-hook (list (lambda (ev) (push ev hook-events))))
              (resp (webx-apps--dispatch req)))
          (should (= 200 (webx-response-status resp)))
          (webx-server--finish-telemetry req resp)
          (should (= 1 (length logx-events)))
          (should (= 1 (length hook-events)))
          (let ((log (car logx-events))
                (ev (car hook-events)))
            (should (eq 'info (plist-get log :level)))
            (should (string-match-p
                     "HTTP request completed: GET /denote/n/:id -> 200 ok "
                     (plist-get log :msg)))
            (should (equal "req-mounted-1" (plist-get ev :request-id)))
            (should (equal "/denote" (plist-get ev :prefix)))
            (should (equal "/denote" (plist-get (plist-get log :data) :prefix)))
            (should (equal "/n/:id" (plist-get (plist-get log :data) :route)))
            (should (eq 'denote-note-route
                        (plist-get (plist-get log :data) :route-name)))))))))

(ert-deftest test-webx-apps-end-to-end-server ()
  "Serve two mounted apps, launcher, runtime asset, and WS echo."
  (let ((webx-apps-registry (make-hash-table :test #'eq))
        (webx-apps--server nil)
        (proc nil)
        (buf ""))
    (webx-apps-register
     'alpha
     :title "Alpha App"
     :prefix "/alpha"
     :description "Alpha service"
     :routes (list (webx-route 'GET "/info"
                               (lambda (req)
                                 (webx-json
                                  (list :app "alpha"
                                        :prefix (webx-request-prefix req)
                                        :path (webx-request-path req))))))
     :ws-handler (lambda (client text hub)
                   (when (string-prefix-p "ping:" text)
                     (webx-ws-send hub client (concat "pong:" text))
                     t)))
    (webx-apps-register
     'beta
     :title "Beta App"
     :prefix "/beta"
     :description "Beta service"
     :routes (list (webx-route 'GET "/info"
                               (lambda (_req) (webx-text "beta-ok")))))
    (unwind-protect
        (let* ((server (webx-apps-start :port 0 :mode 'local-only))
               (port (webx-server-port server))
               (root (test-webx-apps--http-get port "/"))
               (a-resp (test-webx-apps--http-get port "/alpha/info"))
               (b-resp (test-webx-apps--http-get port "/beta/info"))
               (asset (test-webx-apps--http-get port "/_webx/assets/ws.mjs")))
          (should (string-match-p "HTTP/1.1 200 " root))
          (should (string-match-p "Alpha App" root))
          (should (string-match-p "Beta App" root))
          (should (string-match-p "100dvh" root))
          (should (string-match-p "HTTP/1.1 200 " a-resp))
          (should (string-match-p "\"prefix\":\"/alpha\"" a-resp))
          (should (string-match-p "\"path\":\"/info\"" a-resp))
          (should (string-match-p "HTTP/1.1 200 " b-resp))
          (should (string-match-p "beta-ok" b-resp))
          (should (string-match-p "HTTP/1.1 200 " asset))
          (should (string-match-p "text/javascript" asset))
          ;; Live WebSocket echo via app ws-handler.
          (setq proc (make-network-process
                      :name "test-webx-apps-ws"
                      :host "127.0.0.1"
                      :service port
                      :coding 'binary
                      :filter (lambda (_p s)
                                (setq buf (concat buf (encode-coding-string s 'no-conversion))))))
          (process-send-string
           proc
           (format "GET /ws HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n"
                   port))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (not (string-match-p "\r\n\r\n" buf))
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (should (string-match-p "HTTP/1.1 101 " buf))
          (setq buf "")
          (process-send-string proc (test-webx-apps--mask-frame "ping:hi"))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (not (string-match-p "pong:ping:hi" buf))
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (should (string-match-p "pong:ping:hi" buf)))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (webx-apps-stop))))

(ert-deftest test-webx-apps-hub-accessor-and-broadcast ()
  "Return nil/0 when stopped and broadcast to subscribed clients when running."
  (let ((webx-apps-registry (make-hash-table :test #'eq))
        (webx-apps--server nil)
        (proc nil)
        (buf ""))
    (should-not (webx-apps-ws-hub))
    (should (= 0 (webx-apps-broadcast "news" '(:type "update"))))
    (unwind-protect
        (let* ((server (webx-apps-start :port 0 :mode 'local-only))
               (port (webx-server-port server)))
          (should (webx-ws-hub-p (webx-apps-ws-hub)))
          (should (eq (webx-server-ws-hub server) (webx-apps-ws-hub)))
          (should (= 0 (webx-apps-broadcast "empty" '(:type "noop"))))
          (setq proc (make-network-process
                      :name "test-webx-apps-broadcast-ws"
                      :host "127.0.0.1"
                      :service port
                      :coding 'binary
                      :filter (lambda (_p s)
                                (setq buf (concat buf (encode-coding-string s 'no-conversion))))))
          (process-send-string
           proc
           (format "GET /ws HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n"
                   port))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (not (string-match-p "\r\n\r\n" buf))
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (should (string-match-p "HTTP/1.1 101 " buf))
          (setq buf "")
          (process-send-string
           proc
           (test-webx-apps--mask-frame "{\"type\":\"subscribe\",\"topic\":\"news\"}"))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (not (string-match-p "subscribed" buf))
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (should (string-match-p "subscribed" buf))
          (setq buf "")
          (should (= 1 (webx-apps-broadcast "news" '(:type "ping" :msg "hello"))))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (not (string-match-p "hello" buf))
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (should (string-match-p "hello" buf))
          (should (= 0 (webx-apps-broadcast "other" '(:type "skip")))))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (webx-apps-stop))))

(ert-deftest test-webx-apps-lifecycle-callbacks ()
  "Run :on-start/:on-stop via webx-apps-start, stop, start-app, and unregister."
  (let ((webx-apps-registry (make-hash-table :test #'eq))
        (webx-apps--server nil)
        (events nil)
        (allow-b nil))
    (webx-apps-register
     'a :prefix "/a"
     :on-start (lambda (hub) (push (list :start 'a hub) events))
     :on-stop (lambda () (push (list :stop 'a) events)))
    (webx-apps-register
     'b :prefix "/b"
     :enabled-predicate (lambda () allow-b)
     :on-start (lambda (_hub) (push (list :start 'b) events))
     :on-stop (lambda () (push (list :stop 'b) events)))
    (unwind-protect
        (let* ((server (webx-apps-start :port 0 :mode 'local-only))
               (hub (webx-server-ws-hub server)))
          (should (equal events (list (list :start 'a hub))))
          (should (webx-app-started-p (webx-apps-get 'a)))
          (should-not (webx-app-started-p (webx-apps-get 'b)))
          ;; Explicit start-app overrides enabled-predicate
          (webx-apps-start-app 'b)
          (should (webx-app-started-p (webx-apps-get 'b)))
          ;; Unregistering a started app runs its :on-stop
          (webx-apps-unregister 'b)
          (should (equal (car events) (list :stop 'b)))
          ;; Stopping server stops remaining active apps
          (webx-apps-stop)
          (should (equal (car events) (list :stop 'a)))
          (should-not (webx-app-started-p (webx-apps-get 'a))))
      (webx-apps-stop))))

(defun test-webx-apps--http-get-headers (port path &optional headers)
  "Perform a raw HTTP GET for PATH with optional HEADERS on 127.0.0.1:PORT."
  (let* ((buf "")
         (done nil)
         (proc (make-network-process
                :name "test-webx-apps-http-hdr"
                :host "127.0.0.1"
                :service port
                :coding 'binary
                :filter (lambda (_p s)
                          (setq buf (concat buf (encode-coding-string s 'no-conversion))))
                :sentinel (lambda (_p _e) (setq done t)))))
    (unwind-protect
        (progn
          (process-send-string
           proc
           (concat
            (format "GET %s HTTP/1.1\r\nHost: evil.example.com\r\n" path)
            (mapconcat (lambda (h) (format "%s: %s\r\n" (car h) (cdr h))) headers "")
            "Connection: close\r\n\r\n"))
          (let ((deadline (+ (float-time) 3.0)))
            (while (and (not done) (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (decode-coding-string buf 'utf-8))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest test-webx-apps-openapi-generation-and-endpoints ()
  "Test generation bumps, per-app/aggregate specs, ETag 304, and isolation."
    (let ((webx-apps-registry (make-hash-table :test #'eq))
          (webx-apps--server nil)
          (webx-apps--openapi-options nil)
          (webx-apps-openapi-enabled-p t)
          (webx-openapi--cache (make-hash-table :test #'equal))
          (webx-openapi--cache-order nil)
          (g0 (webx-apps-generation)))
      (webx-apps-register
       'notes
       :title "Notes"
       :prefix "/notes"
       :openapi '(:enabled t :aggregate t :visibility public
                  :schemas (("Note" . (:type "object" :properties (:id (:type "string"))))))
       :routes (list (webx-route 'GET "/items/:id"
                                 (lambda (_r) (webx-json '(:id "1")))
                                 'note-show
                                 '(:summary "Show note"
                                   :responses (("200" . (:description "OK"
                                                         :content (("application/json" .
                                                                    (:schema (:$ref "#/components/schemas/Note")))))))))))
      (webx-apps-register
       'secret
       :title "Secret"
       :prefix "/secret"
       :routes (list (webx-route 'GET "/admin" (lambda (_r) (webx-text "no")))))
      (should (> (webx-apps-generation) g0))
      (unwind-protect
          (let* ((server (webx-apps-start :port 0 :mode 'local-only))
                 (port (webx-server-port server))
                 (app-resp (test-webx-apps--http-get-headers port "/notes/openapi.json"))
                 (app-yaml (test-webx-apps--http-get-headers port "/notes/openapi.yaml"))
                 (root-resp (test-webx-apps--http-get-headers port "/openapi.json"))
                 (root-yaml (test-webx-apps--http-get-headers port "/openapi.yaml"))
                 (agg-resp (test-webx-apps--http-get-headers port "/_webx/openapi.json"))
                 (etag (when (string-match "ETag: \\(\"[^\"]+\"\\)" root-resp)
                         (match-string 1 root-resp))))
            (should (string-match-p "HTTP/1.1 200 " app-resp))
            (should (string-match-p "HTTP/1.1 200 " app-yaml))
            (should (string-match-p "application/yaml" app-yaml))
            (should (string-match-p "\"/items/{id}\"" app-resp))
            (should-not (string-match-p "evil.example.com" app-resp))
            (should (string-match-p "HTTP/1.1 200 " root-resp))
            (should (string-match-p "HTTP/1.1 200 " root-yaml))
            (should (string-match-p "application/yaml" root-yaml))
            (should (string-match-p "HTTP/1.1 200 " agg-resp))
            (should (string-match-p "\"/notes/items/{id}\"" root-resp))
            (should (string-match-p "notes\\.Note" root-resp))
            (should (string-match-p "\"notes-note-show\"" root-resp))
            (should-not (string-match-p "/secret" root-resp))
            (should-not (string-match-p "evil.example.com" root-resp))
            (should etag)
            ;; Conditional GET -> 304 without Content-Length.
            (let ((nm (test-webx-apps--http-get-headers
                       port "/openapi.json"
                       (list (cons "If-None-Match" etag)))))
              (should (string-match-p "HTTP/1.1 304 " nm))
              (should-not (string-match-p "Content-Length:" nm)))
            ;; webx-openapi-attach attaches to a registered app and bumps generation.
            (let ((g-att (webx-apps-generation)))
              (webx-openapi-attach 'secret "/api-spec.json" :title "Secret")
              (should (> (webx-apps-generation) g-att))
              (should (seq-some (lambda (r) (string= "/api-spec.json" (webx-route-pattern r)))
                                (webx-app-routes (webx-apps-get 'secret)))))
            ;; Unregistering bumps generation and removes app from aggregate spec.
            (let ((g1 (webx-apps-generation)))
              (webx-apps-unregister 'notes)
              (should (> (webx-apps-generation) g1))
              (let ((agg2 (test-webx-apps--http-get-headers port "/openapi.json")))
                (should-not (string-match-p "/notes/items" agg2)))))
        (webx-apps-stop))
      ;; Explicit :openapi nil disables root /openapi.json even when default is t.
      (unwind-protect
          (let* ((server (webx-apps-start :port 0 :mode 'local-only :openapi nil))
                 (port (webx-server-port server))
                 (resp (test-webx-apps--http-get-headers port "/openapi.json")))
            (should (string-match-p "HTTP/1.1 404 " resp)))
        (webx-apps-stop))))

(ert-deftest test-webx-apps-stale-assets-policy ()
  "Test `webx-apps-stale-assets-policy' warns or rebuilds stale apps."
  (let* ((tmp (make-temp-file "webx-apps-stale-" t))
         (fe (expand-file-name "frontend" tmp))
         (dist (expand-file-name "assets/dist" tmp))
         (stamps (expand-file-name "stamps" tmp))
         (webx-apps-registry (make-hash-table :test #'eq))
         (webx-build-stamp-directory stamps)
         (warnings nil)
         (rebuilt nil))
    (unwind-protect
        (progn
          (make-directory fe t)
          (with-temp-file (expand-file-name "eliscript.json" tmp)
            (insert "{\"sourceRoot\":\"frontend\",\"entries\":[\"app.eli\"]}"))
          (with-temp-file (expand-file-name "app.eli" fe)
            (insert "(export 1)\n"))
          (webx-apps-register 'demo-app :prefix "/demo" :static-dir dist)
          ;; Warn policy emits warning without rebuilding.
          (let ((webx-apps-stale-assets-policy 'warn))
            (cl-letf (((symbol-function 'display-warning)
                       (lambda (_type msg &rest _) (push msg warnings)))
                      ((symbol-function 'webx-build-frontend)
                       (lambda (dir) (push dir rebuilt))))
              (webx-apps--run-on-start (webx-apps-get 'demo-app) nil t)
              (should (= (length warnings) 1))
              (should (string-match-p "Stale frontend assets for demo-app" (car warnings)))
              (should-not rebuilt)))
          ;; Rebuild policy invokes webx-build-frontend.
          (setf (webx-app-started-p (webx-apps-get 'demo-app)) nil)
          (setq warnings nil rebuilt nil)
          (let ((webx-apps-stale-assets-policy 'rebuild))
            (cl-letf (((symbol-function 'display-warning)
                       (lambda (_type msg &rest _) (push msg warnings)))
                      ((symbol-function 'webx-build-frontend)
                       (lambda (dir) (push dir rebuilt))))
              (webx-apps--run-on-start (webx-apps-get 'demo-app) nil t)
              (should (= (length rebuilt) 1))
              (should-not warnings)))
          ;; Ignore policy skips check entirely.
          (setf (webx-app-started-p (webx-apps-get 'demo-app)) nil)
          (setq warnings nil rebuilt nil)
          (let ((webx-apps-stale-assets-policy 'ignore))
            (cl-letf (((symbol-function 'display-warning)
                       (lambda (_type msg &rest _) (push msg warnings)))
                      ((symbol-function 'webx-build-frontend)
                       (lambda (dir) (push dir rebuilt))))
              (webx-apps--run-on-start (webx-apps-get 'demo-app) nil t)
              (should-not warnings)
              (should-not rebuilt))))
      (delete-directory tmp t))))

(ert-deftest test-webx-apps-rebuild-and-restart-deduplicates-roots ()
  "Test `webx-apps-rebuild-and-restart' rebuilds shared project roots once."
  (let* ((tmp (make-temp-file "webx-apps-rebuild-" t))
         (fe (expand-file-name "frontend" tmp))
         (dist (expand-file-name "assets/dist" tmp))
         (stamps (expand-file-name "stamps" tmp))
         (webx-apps-registry (make-hash-table :test #'eq))
         (webx-apps--server nil)
         (webx-build-stamp-directory stamps)
         (rebuilt nil)
         (started nil))
    (unwind-protect
        (progn
          (make-directory fe t)
          (make-directory dist t)
          (with-temp-file (expand-file-name "eliscript.json" tmp)
            (insert "{\"sourceRoot\":\"frontend\",\"entries\":[\"app.eli\"]}"))
          (with-temp-file (expand-file-name "app.eli" fe)
            (insert "(export 1)\n"))
          (webx-apps-register 'app-one :prefix "/one" :static-dir dist)
          (webx-apps-register 'app-two :prefix "/two" :static-dir dist)
          (cl-letf (((symbol-function 'webx-build-frontend)
                     (lambda (dir) (push dir rebuilt) t))
                    ((symbol-function 'webx-apps-start)
                     (lambda (&rest _) (setq started t) 'fake-server))
                    ((symbol-function 'webx-apps-stop)
                     (lambda () nil)))
            ;; Default checks staleness and deduplicates shared root.
            (should (eq (webx-apps-rebuild-and-restart) 'fake-server))
            (should (= (length rebuilt) 1))
            (should started)
            ;; :force rebuilds even when fresh, still deduplicating root.
            (setq rebuilt nil started nil)
            (cl-letf (((symbol-function 'webx-build-ensure-fresh)
                       (lambda (&rest _) (error "Should not check freshness with :force"))))
              (should (eq (webx-apps-rebuild-and-restart :force t) 'fake-server))
              (should (= (length rebuilt) 1))
              (should started))))
      (delete-directory tmp t))))

(provide 'test-webx-apps)
;;; test-webx-apps.el ends here
