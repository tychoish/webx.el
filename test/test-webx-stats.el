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

(ert-deftest test-webx-server-telemetry-and-logx-toggle ()
  (let ((captured nil)
        (logx-calls 0)
        (webx-server-request-hook nil)
        (req (webx-request-create :method 'GET :path "/hello" :prefix "/app"
                                  :state '(:request-id "req-9" :request-start 0.0))))
    (cl-letf (((symbol-function 'logx--emit-event)
               (lambda (&rest _args) (cl-incf logx-calls))))
      (let ((webx-server-request-hook (list (lambda (ev) (push ev captured))))
            (webx-server-log-enabled t))
        (webx-server--finish-telemetry req (webx-text "hi"))
        (should (= 1 (length captured)))
        (should (equal "req-9" (plist-get (car captured) :request-id)))
        (should (= 200 (plist-get (car captured) :status)))
        (should (= 1 logx-calls)))
      (let ((webx-server-request-hook (list (lambda (ev) (push ev captured))))
            (webx-server-log-enabled nil))
        (webx-server--finish-telemetry req (webx-error 500 "err") "err")
        (should (= 2 (length captured)))
        (should (= 500 (plist-get (car captured) :status)))
        (should (= 1 logx-calls))))))

(provide 'test-webx-stats)
;;; test-webx-stats.el ends here
