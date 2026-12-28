;;; test-webx-stats.el --- Tests for webx-stats and logx telemetry -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Verifies request telemetry accumulation, tabulated list buffers,
;; service lifecycle actions, and structured `logx' hook gating.

;;; Code:

(require 'cl-lib)
(require 'ert)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path
             (expand-file-name
              ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'test-helper)
(require 'webx-stats)

(ert-deftest test-webx-stats-records-and-clears ()
  (let ((webx-stats--table (make-hash-table :test #'equal)))
    (webx-stats-record '(:prefix "/denote" :method GET :path "/n/1"
                         :status 200 :duration-ms 12.5))
    (webx-stats-record '(:prefix "/denote" :method GET :path "/n/1"
                         :status 500 :duration-ms 7.5 :error "boom"))
    (let ((rec (map-elt webx-stats--table '("/denote" GET "/n/1"))))
      (should rec)
      (should (= 2 (webx-stats-record-calls rec)))
      (should (= 1 (webx-stats-record-success rec)))
      (should (= 1 (webx-stats-record-errors rec)))
      (should (= 20.0 (webx-stats-record-total-ms rec)))
      (should (equal "boom" (webx-stats-record-last-error rec)))
      (should (equal '(2 . 1) (webx-stats--app-totals "/denote"))))
    (webx-stats-clear t)
    (should (= 0 (map-length webx-stats--table)))))

(ert-deftest test-webx-list-services-and-stats-buffers ()
  (let ((webx-apps-registry (make-hash-table :test #'eq))
        (webx-stats--table (make-hash-table :test #'equal))
        (webx-apps--server nil)
        (started 0)
        (stopped 0))
    (webx-apps-register 'demo :title "Demo" :prefix "/demo"
                        :description "Demo service"
                        :routes (list (webx-route 'GET "/ok"
                                                  (lambda (_r) (webx-text "ok")))))
    (webx-stats-record '(:prefix "/demo" :method GET :path "/ok"
                         :status 200 :duration-ms 5.0))
    (let ((svc-buf (save-window-excursion (webx-list-services)))
          (stats-buf (save-window-excursion (webx-stats))))
      (unwind-protect
          (progn
            (with-current-buffer svc-buf
              (should (derived-mode-p 'webx-service-list-mode))
              (should (string-search "demo" (buffer-string)))
              (should (string-search "stopped" (buffer-string)))
              (cl-letf (((symbol-function 'webx-apps-start)
                         (lambda (&rest _) (cl-incf started)))
                        ((symbol-function 'webx-apps-stop)
                         (lambda (&rest _) (cl-incf stopped))))
                (webx-service-list-start)
                (webx-service-list-stop)
                (webx-service-list-restart))
              (should (= 2 started))
              (should (= 2 stopped)))
            (with-current-buffer stats-buf
              (should (derived-mode-p 'webx-stats-mode))
              (should (string-search "/demo" (buffer-string)))
              (should (string-search "/ok" (buffer-string)))
              (should (string-search "5.00" (buffer-string)))))
        (when (buffer-live-p svc-buf) (kill-buffer svc-buf))
        (when (buffer-live-p stats-buf) (kill-buffer stats-buf))))))

(ert-deftest test-webx-server-generate-request-id-uuid-v4 ()
  (let ((re "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'")
        (id1 (webx-server--generate-request-id))
        (id2 (webx-server--generate-request-id)))
    (should (string-match-p re id1))
    (should (string-match-p re id2))
    (should-not (equal id1 id2)))
  ;; Exercise the pure-Elisp fallback when /dev/urandom is unavailable.
  (cl-letf (((symbol-function 'file-readable-p) (lambda (_path) nil)))
    (let ((fallback (webx-server--generate-request-id)))
      (should (string-match-p
               "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'"
               fallback)))))

(ert-deftest test-webx-server-telemetry-and-logx-toggle ()
  (let ((captured nil)
        (logx-events nil)
        (webx-server-request-hook nil)
        (req (webx-request-create :method 'GET :path "/hello/world" :prefix "/app"
                                  :state (list :request-id "req-9"
                                               :request-start (float-time)
                                               :route "/hello/:name"
                                               :route-name 'app-hello))))
    (cl-letf (((symbol-function 'logx--emit-event)
               (lambda (level cat msg _src data)
                 (push (list :level level :cat cat :msg msg :data data)
                       logx-events))))
      ;; Happy path emits rich INFO message and hook event with route/outcome.
      (let ((webx-server-request-hook (list (lambda (ev) (push ev captured))))
            (webx-server-log-enabled t)
            (webx-server-log-completed t))
        (webx-server--finish-telemetry req (webx-text "hi"))
        (should (= 1 (length captured)))
        (let ((ev (car captured))
              (log (car logx-events)))
          (should (equal "req-9" (plist-get ev :request-id)))
          (should (= 200 (plist-get ev :status)))
          (should (equal "/hello/:name" (plist-get ev :route)))
          (should (eq 'app-hello (plist-get ev :route-name)))
          (should (equal "ok" (plist-get ev :outcome)))
          (should (= 1 (length logx-events)))
          (should (eq 'info (plist-get log :level)))
          (should (string-match-p
                   "HTTP request completed: GET /app/hello/:name -> 200 ok (dur:[0-9]+\\.[0-9]\\{2\\}ms)"
                   (plist-get log :msg)))
          (should (equal "/hello/:name" (plist-get (plist-get log :data) :route)))
          (should (eq 'app-hello (plist-get (plist-get log :data) :route-name)))
          (should (equal "ok" (plist-get (plist-get log :data) :outcome)))))
      ;; Master toggle disables all logx emission while hook still runs.
      (let ((webx-server-request-hook (list (lambda (ev) (push ev captured))))
            (webx-server-log-enabled nil))
        (webx-server--finish-telemetry req (webx-error 500 "err") "err")
        (should (= 2 (length captured)))
        (should (= 500 (plist-get (car captured) :status)))
        (should (equal "error" (plist-get (car captured) :outcome)))
        (should (= 1 (length logx-events))))
      ;; webx-server-log-completed nil suppresses happy-path INFO only.
      (let ((webx-server-request-hook (list (lambda (ev) (push ev captured))))
            (webx-server-log-enabled t)
            (webx-server-log-completed nil))
        (webx-server--finish-telemetry req (webx-text "ok"))
        (should (= 3 (length captured)))
        (should (= 1 (length logx-events)))
        (webx-server--finish-telemetry req (webx-error 404 "missing"))
        (should (= 2 (length logx-events)))
        (should (eq 'warn (plist-get (car logx-events) :level)))
        (should (equal "client-error"
                       (plist-get (plist-get (car logx-events) :data) :outcome)))
        (should (string-match-p
                 "HTTP client error: GET /app/hello/:name -> 404 client-error (dur:[0-9]+\\.[0-9]\\{2\\}ms)"
                 (plist-get (car logx-events) :msg)))
        (webx-server--finish-telemetry req (webx-error 500 "boom") "boom")
        (should (= 3 (length logx-events)))
        (should (eq 'error (plist-get (car logx-events) :level)))
        (should (string-match-p
                 "HTTP request failed: GET /app/hello/:name -> 500 error (dur:[0-9]+\\.[0-9]\\{2\\}ms): boom"
                 (plist-get (car logx-events) :msg))))
      ;; webx-request-suppress-log suppresses happy-path INFO, not errors or hooks.
      (let ((webx-server-request-hook (list (lambda (ev) (push ev captured))))
            (webx-server-log-enabled t)
            (webx-server-log-completed t)
            (suppressed-req (webx-request-create :method 'GET :path "/note/1"
                                                 :state (list :request-id "req-10"
                                                              :request-start (float-time)
                                                              :route "/note/:id"))))
        (webx-request-suppress-log suppressed-req)
        (webx-server--finish-telemetry suppressed-req (webx-text "ok"))
        (should (= 6 (length captured)))
        (should (= 3 (length logx-events)))
        (should-not (plist-member (car captured) :route-name))
        (webx-server--finish-telemetry suppressed-req (webx-error 400 "bad"))
        (should (= 4 (length logx-events)))
        (should (eq 'warn (plist-get (car logx-events) :level)))
        (should-not (plist-member (plist-get (car logx-events) :data) :route-name))
        (webx-server--finish-telemetry suppressed-req (webx-error 500 "fail") "fail")
        (should (= 5 (length logx-events)))
        (should (eq 'error (plist-get (car logx-events) :level))))
      ;; Mounted apps preserve :route-prefix for log target when outer prefix is "".
      (let ((webx-server-request-hook nil)
            (webx-server-log-enabled t)
            (webx-server-log-completed t)
            (mounted-req (webx-request-create :method 'GET :path "/denote/n/1" :prefix ""
                                              :state (list :request-id "req-11"
                                                           :request-start (float-time)
                                                           :route "/n/:id"
                                                           :route-prefix "/denote"))))
        (webx-server--finish-telemetry mounted-req (webx-text "ok"))
        (should (= 6 (length logx-events)))
        (should (equal "/denote" (plist-get (plist-get (car logx-events) :data) :prefix)))
        (should (string-match-p
                 "HTTP request completed: GET /denote/n/:id -> 200 ok (dur:[0-9]+\\.[0-9]\\{2\\}ms)"
                 (plist-get (car logx-events) :msg))))
      ;; User identity from :tailnet-user state or Tailscale-User-Login header.
      (let ((webx-server-request-hook (list (lambda (ev) (push ev captured))))
            (webx-server-log-enabled t)
            (webx-server-log-completed t)
            (state-user-req (webx-request-create
                             :method 'GET :path "/whoami"
                             :state (list :request-id "req-12"
                                          :request-start (float-time)
                                          :tailnet-user '(:login "alice@example.com"))))
            (hdr-user-req (webx-request-create
                           :method 'GET :path "/whoami"
                           :headers '((:TAILSCALE-USER-LOGIN . "  bob@example.com  "))
                           :state (list :request-id "req-13"
                                        :request-start (float-time)))))
        (webx-server--finish-telemetry state-user-req (webx-text "ok"))
        (should (equal "alice@example.com" (plist-get (car captured) :user)))
        (should (equal "alice@example.com"
                       (plist-get (plist-get (car logx-events) :data) :user)))
        (should (string-match-p "user:alice@example\\.com)"
                                (plist-get (car logx-events) :msg)))
        (webx-server--finish-telemetry hdr-user-req (webx-text "ok"))
        (should (equal "bob@example.com" (plist-get (car captured) :user)))
        (should (equal "bob@example.com"
                       (plist-get (plist-get (car logx-events) :data) :user)))
        (should (string-match-p "user:bob@example\\.com)"
                                (plist-get (car logx-events) :msg)))))))

(ert-deftest test-webx-server-dispatch-request-propagates-uuid-v4 ()
  "Dispatch generates a UUID v4 :request-id and forwards it to handler and telemetry."
  (let* ((uuid-re "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'")
         (seen-id nil)
         (logx-events nil)
         (hook-events nil)
         (server (webx-server--create
                  :routes (list (webx-route 'GET "/id-check"
                                            (lambda (req)
                                              (setq seen-id
                                                    (plist-get (webx-request-state req)
                                                               :request-id))
                                              (webx-text seen-id))))))
         (ws-req (make-instance 'ws-request
                                :process nil
                                :headers '((:GET . "/id-check")))))
    (cl-letf (((symbol-function 'webx-server-send-response) (lambda (_p _r) nil))
              ((symbol-function 'logx--level-enabled-p) (lambda (_lvl _cat) t))
              ((symbol-function 'logx--emit-event)
               (lambda (level cat msg _src data)
                 (push (list :level level :cat cat :msg msg :data data)
                       logx-events))))
      (let ((webx-server-log-enabled t)
            (webx-server-log-completed t)
            (webx-server-request-hook (list (lambda (ev) (push ev hook-events)))))
        (webx-server--dispatch-request server ws-req)
        (should (stringp seen-id))
        (should (string-match-p uuid-re seen-id))
        (should (= 1 (length hook-events)))
        (should (= 1 (length logx-events)))
        (should (equal seen-id (plist-get (car hook-events) :request-id)))
        (should (equal seen-id (plist-get (plist-get (car logx-events) :data)
                                          :request-id)))))))

(ert-deftest test-webx-server-telemetry-omits-nil-error-and-respects-logx-level ()
  "Omit :error on 500 without err-msg and skip logx emission when level disabled."
  (let ((logx-events nil)
        (hook-events nil)
        (req (webx-request-create :method 'GET :path "/fail" :prefix "/svc"
                                  :state (list :request-id "req-500"
                                               :request-start (float-time)
                                               :route "/fail"))))
    (cl-letf (((symbol-function 'logx--emit-event)
               (lambda (level cat msg _src data)
                 (push (list :level level :cat cat :msg msg :data data)
                       logx-events)))
              ((symbol-function 'logx--level-enabled-p)
               (lambda (_lvl _cat) t)))
      (let ((webx-server-log-enabled t)
            (webx-server-log-completed t)
            (webx-server-request-hook (list (lambda (ev) (push ev hook-events)))))
        (webx-server--finish-telemetry req (webx-error 500 "Internal server error"))
        (should (= 1 (length hook-events)))
        (should (= 1 (length logx-events)))
        (let ((log (car logx-events))
              (ev (car hook-events)))
          (should (eq 'error (plist-get log :level)))
          (should (= 500 (plist-get ev :status)))
          (should (equal "error" (plist-get ev :outcome)))
          (should (equal "/svc" (plist-get ev :prefix)))
          (should (equal "/svc" (plist-get (plist-get log :data) :prefix)))
          (should-not (plist-member (plist-get log :data) :error)))))
    ;; When logx--level-enabled-p returns nil, skip logx--emit-event while running hooks.
    (cl-letf (((symbol-function 'logx--emit-event)
               (lambda (&rest _)
                 (ert-fail "logx--emit-event should not be called when level is disabled")))
              ((symbol-function 'logx--level-enabled-p)
               (lambda (_lvl _cat) nil)))
      (let ((webx-server-log-enabled t)
            (webx-server-log-completed t)
            (webx-server-request-hook (list (lambda (ev) (push ev hook-events)))))
        (webx-server--finish-telemetry req (webx-text "ok"))
        (should (= 2 (length hook-events)))
        (should (= 200 (plist-get (car hook-events) :status)))))))

(provide 'test-webx-stats)
;;; test-webx-stats.el ends here
