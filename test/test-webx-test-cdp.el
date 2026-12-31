;;; test-webx-test-cdp.el --- Unit tests for webx-test-cdp -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Smoke tests for `webx-test-cdp' helpers without launching Chromium.

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'seq)
(require 'webx-test-cdp)

(ert-deftest test-webx-test-cdp-sigpipe-check ()
  (should (booleanp (not (not (webx-test-cdp-sigpipe-ignored-p))))))

(ert-deftest test-webx-test-cdp-fixture-load-path-args ()
  (let ((args (webx-test-cdp--fixture-load-path-args "/tmp/example-app")))
    (should (member "-L" args))
    (should (member "/tmp/example-app" args))
    (should (seq-every-p #'stringp args))
    (should (zerop (% (length args) 2)))))

(ert-deftest test-webx-test-cdp-run-cases-reports-failures ()
  (let ((ran nil))
    (webx-test-cdp-run-cases
     "ok-suite"
     (list (list "one" (lambda (x) (push x ran)))
           (list "two" (lambda (x) (push (* 2 x) ran))))
     3)
    (should (equal ran '(6 3))))
  (should-error
   (webx-test-cdp-run-cases
    "fail-suite"
    (list (list "pass" (lambda () nil))
          (list "boom" (lambda () (error "expected failure")))))
   :type 'ert-test-failed))

(provide 'test-webx-test-cdp)
;;; test-webx-test-cdp.el ends here
