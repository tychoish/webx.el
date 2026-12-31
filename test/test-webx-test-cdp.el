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

(ert-deftest test-webx-test-cdp-fixture-run-bootstraps-and-validates ()
  (let ((seen-dir nil)
        (served-prefix nil)
        (asserted-path nil)
        (process-environment
         (cons "WTEST_DIRECTORY=/tmp/fixture-dir"
               (seq-remove (lambda (e) (string-prefix-p "WTEST_" e))
                           process-environment)))
        (package--initialized t))
    (cl-letf (((symbol-function 'webx-test-cdp-assert-sigpipe-ignored)
               (lambda (&optional path) (setq asserted-path path)))
              ((symbol-function 'webx-test-cdp-fixture-serve)
               (lambda (&optional prefix) (setq served-prefix prefix))))
      (webx-test-cdp-fixture-run
       (lambda (dir) (setq seen-dir dir))
       :env-prefix "WTEST"
       :fixture-path "test/example-cdp.el"
       :requires '(seq))
      (should (equal asserted-path "test/example-cdp.el"))
      (should (equal seen-dir "/tmp/fixture-dir"))
      (should (equal served-prefix "WTEST"))))
  (let ((process-environment
         (seq-remove (lambda (e) (string-prefix-p "WTEST_" e))
                     process-environment))
        (package--initialized t))
    (cl-letf (((symbol-function 'webx-test-cdp-assert-sigpipe-ignored) #'ignore)
              ((symbol-function 'webx-test-cdp-fixture-serve) #'ignore))
      (should-error
       (webx-test-cdp-fixture-run #'ignore :env-prefix "WTEST")
       :type 'error))))

(ert-deftest test-webx-test-cdp-fixture-daemon-spec ()
  (pcase-let ((`(,script ,libs ,args)
               (webx-test-cdp--fixture-daemon-spec
                "/tmp/app" "test/browser-cdp/test-app-cdp.el"
                'my-setup '(my-app) "WEBX_TEST")))
    (should (equal script "test/browser-cdp/test-app-cdp.el"))
    (should (equal libs '("cdp" "websocket")))
    (should (equal (car args) "--eval")))
  (pcase-let ((`(,script ,libs ,args)
               (webx-test-cdp--fixture-daemon-spec
                "/tmp/app" "test/browser-cdp/custom-fixture.el" nil nil "WEBX_TEST")))
    (should (equal script "test/browser-cdp/custom-fixture.el"))
    (should-not libs)
    (should (equal args '("-l" "test/browser-cdp/custom-fixture.el"))))
  (should-error
   (webx-test-cdp--fixture-daemon-spec "/tmp/app" nil nil nil "WEBX_TEST")
   :type 'error))

(ert-deftest test-webx-test-cdp-fixture-run-loads-file-before-setup ()
  (let* ((tmp (make-temp-file "webx-test-cdp-load-" nil ".el"))
         (process-environment
          (cons "WTEST_DIRECTORY=/tmp/fixture-dir"
                (seq-remove (lambda (e) (string-prefix-p "WTEST_" e))
                            process-environment)))
         (package--initialized t)
         (served nil))
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert "(defun webx-test-cdp--tmp-setup (dir) (defvar webx-test-cdp--tmp-seen) (setq webx-test-cdp--tmp-seen dir))\n"))
          (cl-letf (((symbol-function 'webx-test-cdp-assert-sigpipe-ignored) #'ignore)
                    ((symbol-function 'webx-test-cdp-fixture-serve)
                     (lambda (&optional prefix) (setq served prefix))))
            (webx-test-cdp-fixture-run
             'webx-test-cdp--tmp-setup
             :env-prefix "WTEST"
             :load-file tmp)
            (should (equal (symbol-value 'webx-test-cdp--tmp-seen) "/tmp/fixture-dir"))
            (should (equal served "WTEST"))))
      (ignore-errors (delete-file tmp))
      (makunbound 'webx-test-cdp--tmp-seen)
      (fmakunbound 'webx-test-cdp--tmp-setup))))

(provide 'test-webx-test-cdp)
;;; test-webx-test-cdp.el ends here
