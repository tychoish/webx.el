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

(ert-deftest test-webx-test-require-browser-caches-and-closes ()
  (let* ((adm-dir (make-temp-file "webx-adm-test-" t))
         (launches 0)
         (closed nil)
         (alive t)
         (fake-tr 'fake-transport)
         (webx-test-cdp-admission-dir adm-dir)
         (webx-test--browser-transport nil)
         (webx-test--browser-error nil)
         (webx-test--browser-admission-slot nil)
         (webx-test--held-admission-tokens nil)
         (webx-test--browser-cleanup-registered nil)
         (kill-emacs-hook nil))
    (unwind-protect
        (cl-letf (((symbol-function 'require)
                   (lambda (feat &rest _args) feat))
                  ((symbol-function 'cdp-launch)
                   (lambda (&rest _args)
                     (setq launches (1+ launches))
                     fake-tr))
                  ((symbol-function 'cdp-transport--alive-p)
                   (lambda (tr) (and alive (eq tr fake-tr))))
                  ((symbol-function 'cdp-close)
                   (lambda (tr) (push tr closed) '(:ok t))))
          (should (eq (webx-test-require-browser) fake-tr))
          (should (eq (webx-test-require-browser) fake-tr))
          (should (= launches 1))
          (should (memq #'webx-test-close-browser kill-emacs-hook))
          (webx-test-close-browser)
          (should (equal closed '(fake-transport)))
          (should-not webx-test--browser-transport)
          (should-not webx-test--held-admission-tokens)
          ;; Relaunches when closed or dead
          (should (eq (webx-test-require-browser) fake-tr))
          (should (= launches 2))
          (setq alive nil)
          (should (eq (webx-test-require-browser) fake-tr))
          (should (= launches 3))
          (webx-test-close-browser))
      (ignore-errors (delete-directory adm-dir t)))))

(ert-deftest test-webx-test-require-browser-closes-stale-owner-before-relaunch ()
  (let* ((adm-dir (make-temp-file "webx-adm-test-" t))
         (events nil)
         (alive t)
         (counter 0)
         (webx-test-cdp-admission-dir adm-dir)
         (webx-test--browser-transport nil)
         (webx-test--browser-error nil)
         (webx-test--browser-admission-slot nil)
         (webx-test--held-admission-tokens nil)
         (webx-test--browser-cleanup-registered t))
    (unwind-protect
        (cl-letf (((symbol-function 'require)
                   (lambda (feat &rest _args) feat))
                  ((symbol-function 'cdp-launch)
                   (lambda (&rest _args)
                     (setq counter (1+ counter))
                     (let ((tr (intern (format "tr-%d" counter))))
                       (push (list 'launch tr) events)
                       tr)))
                  ((symbol-function 'cdp-transport--alive-p)
                   (lambda (_tr) alive))
                  ((symbol-function 'cdp-close)
                   (lambda (tr)
                     (push (list 'close tr) events)
                     '(:ok t))))
          (should (eq (webx-test-require-browser) 'tr-1))
          ;; Healthy reuse keeps the same transport without closing.
          (should (eq (webx-test-require-browser) 'tr-1))
          (should (equal (nreverse (copy-sequence events)) '((launch tr-1))))
          ;; Dead transport is closed before replacement launches.
          (setq alive nil)
          (should (eq (webx-test-require-browser) 'tr-2))
          (should (equal (nreverse (copy-sequence events))
                         '((launch tr-1) (close tr-1) (launch tr-2))))
          (webx-test-close-browser))
      (ignore-errors (delete-directory adm-dir t)))))

(ert-deftest test-webx-test-require-browser-closes-stale-owner-on-failed-relaunch ()
  (let* ((adm-dir (make-temp-file "webx-adm-test-" t))
         (events nil)
         (alive t)
         (counter 0)
         (webx-test-cdp-admission-dir adm-dir)
         (webx-test--browser-transport nil)
         (webx-test--browser-error nil)
         (webx-test--browser-admission-slot nil)
         (webx-test--held-admission-tokens nil)
         (webx-test--browser-cleanup-registered t))
    (unwind-protect
        (cl-letf (((symbol-function 'require)
                   (lambda (feat &rest _args) feat))
                  ((symbol-function 'cdp-launch)
                   (lambda (&rest _args)
                     (setq counter (1+ counter))
                     (if (= counter 1)
                         (progn
                           (push '(launch tr-1) events)
                           'tr-1)
                       (push '(launch-fail) events)
                       (error "relaunch failed"))))
                  ((symbol-function 'cdp-transport--alive-p)
                   (lambda (_tr) alive))
                  ((symbol-function 'cdp-close)
                   (lambda (tr)
                     (push (list 'close tr) events)
                     '(:ok t))))
          (should (eq (webx-test-require-browser) 'tr-1))
          (setq alive nil)
          (should-error (webx-test-require-browser) :type 'error)
          (should-not webx-test--browser-transport)
          (should webx-test--browser-error)
          (should-not webx-test--held-admission-tokens)
          (should (equal (nreverse (copy-sequence events))
                         '((launch tr-1) (close tr-1) (launch-fail))))
          ;; Closing resets cached error.
          (webx-test-close-browser)
          (should-not webx-test--browser-error))
      (ignore-errors (delete-directory adm-dir t)))))

(ert-deftest test-webx-test-require-browser-caches-startup-error ()
  (let* ((adm-dir (make-temp-file "webx-adm-test-" t))
         (launches 0)
         (webx-test-cdp-admission-dir adm-dir)
         (webx-test--browser-transport nil)
         (webx-test--browser-error nil)
         (webx-test--browser-admission-slot nil)
         (webx-test--held-admission-tokens nil)
         (webx-test--browser-cleanup-registered t))
    (unwind-protect
        (cl-letf (((symbol-function 'require)
                   (lambda (feat &rest _args) feat))
                  ((symbol-function 'cdp-launch)
                   (lambda (&rest _args)
                     (setq launches (1+ launches))
                     (error "no chrome"))))
          (should-error (webx-test-require-browser) :type 'error)
          (should-error (webx-test-require-browser) :type 'error)
          (should (= launches 1))
          (should-not webx-test--held-admission-tokens)
          (webx-test-close-browser)
          (should-not webx-test--browser-error))
      (ignore-errors (delete-directory adm-dir t)))))

(ert-deftest test-webx-test-admission-self-quarantine-and-recovery ()
  (let* ((adm-dir (make-temp-file "webx-adm-test-" t))
         (lock-dir (expand-file-name "slot-0.lock" adm-dir))
         (webx-test-cdp-admission-dir adm-dir)
         (webx-test-cdp-admission-timeout 0.15)
         (webx-test-cdp-owner-init-grace 0.05)
         (webx-test--browser-transport nil)
         (webx-test--browser-error nil)
         (webx-test--browser-admission-slot nil)
         (webx-test--held-admission-tokens nil))
    (unwind-protect
        (progn
          ;; 1. Self-held slot fails fast without waiting/deadlocking.
          (let ((lease (webx-test-cdp--acquire-admission 1.0)))
            (should-error (webx-test-cdp--acquire-admission 1.0) :type 'error)
            (webx-test-cdp--release-admission lease)
            (should-not (file-directory-p lock-dir)))
          ;; 2. Incomplete cdp-close quarantines slot and blocks next caller.
          (cl-letf (((symbol-function 'require) (lambda (f &rest _) f))
                    ((symbol-function 'cdp-launch) (lambda (&rest _args) 'tr-bad))
                    ((symbol-function 'cdp-transport--alive-p) (lambda (_tr) t))
                    ((symbol-function 'cdp-close)
                     (lambda (_tr) '(:ok nil :process-alive t))))
            (should (eq (webx-test-require-browser) 'tr-bad))
            (should-not (webx-test-close-browser))
            (should (file-directory-p lock-dir))
            (should (eq (plist-get (webx-test-cdp--read-owner-metadata lock-dir) :state)
                        'quarantined))
            (should-error (webx-test-cdp--acquire-admission 0.2) :type 'error)
            (delete-directory lock-dir t))
          ;; 3. Missing owner metadata past grace period refuses bypass.
          (make-directory lock-dir nil)
          (sleep-for 0.08)
          (should-error (webx-test-cdp--acquire-admission 0.2) :type 'error)
          (delete-directory lock-dir t)
          ;; 4. Dead owner with dead browser PID is reclaimed.
          (make-directory lock-dir nil)
          (webx-test-cdp--write-owner-metadata
           lock-dir (list :pid 99999999 :start-time nil
                          :browser-pid 99999998 :browser-start-time nil
                          :state 'ready))
          (let ((lease (webx-test-cdp--acquire-admission 0.5)))
            (should lease)
            (webx-test-cdp--release-admission lease))
          ;; 5. Dead owner with live orphan browser PID is quarantined, not recycled.
          (let* ((orphan (make-process :name "webx-orphan-test"
                                       :command '("sleep" "30")
                                       :buffer nil
                                       :connection-type 'pipe
                                       :noquery t))
                 (opid (process-id orphan))
                 (ostart (webx-test-cdp--pid-start-time opid)))
            (unwind-protect
                (progn
                  (make-directory lock-dir nil)
                  (webx-test-cdp--write-owner-metadata
                   lock-dir (list :pid 99999999 :start-time nil
                                  :browser-pid opid :browser-start-time ostart
                                  :state 'ready))
                  (should-error (webx-test-cdp--acquire-admission 0.2) :type 'error)
                  (should (eq (plist-get (webx-test-cdp--read-owner-metadata lock-dir) :state)
                              'quarantined)))
              (when (process-live-p orphan) (delete-process orphan))
              (ignore-errors (delete-directory lock-dir t)))))
      (ignore-errors (delete-directory adm-dir t)))))

(ert-deftest test-webx-test-admission-cross-process-serializes ()
  (let* ((adm-dir (make-temp-file "webx-adm-xproc-" t))
         (events-file (expand-file-name "events.log" adm-dir))
         (root (file-name-directory (locate-library "webx-test-cdp")))
         (worker-el
          (prin1-to-string
           `(progn
              (setq webx-test-cdp-admission-dir ,adm-dir
                    webx-test-cdp-admission-timeout 10.0)
              (let ((lease (webx-test-cdp--acquire-admission 10.0)))
                (unwind-protect
                    (progn
                      (write-region (format "enter %d %.3f\n" (emacs-pid) (float-time))
                                    nil ,events-file t 'silent)
                      (sleep-for 0.25)
                      (write-region (format "exit %d %.3f\n" (emacs-pid) (float-time))
                                    nil ,events-file t 'silent))
                  (webx-test-cdp--release-admission lease)))))))
    (unwind-protect
        (let* ((p1 (make-process :name "adm-w1"
                                 :command (list (expand-file-name invocation-name invocation-directory)
                                                "-Q" "--batch" "-L" root
                                                "-l" "webx-test-cdp"
                                                "--eval" worker-el)
                                 :buffer nil :connection-type 'pipe :noquery t))
               (p2 (make-process :name "adm-w2"
                                 :command (list (expand-file-name invocation-name invocation-directory)
                                                "-Q" "--batch" "-L" root
                                                "-l" "webx-test-cdp"
                                                "--eval" worker-el)
                                 :buffer nil :connection-type 'pipe :noquery t))
               (dl (+ (float-time) 10.0)))
          (while (and (or (process-live-p p1) (process-live-p p2))
                      (< (float-time) dl))
            (accept-process-output nil 0.05))
          (should-not (process-live-p p1))
          (should-not (process-live-p p2))
          (should (= (process-exit-status p1) 0))
          (should (= (process-exit-status p2) 0))
          (let ((lines (with-temp-buffer
                         (insert-file-contents events-file)
                         (split-string (buffer-string) "\n" t))))
            (should (= (length lines) 4))
            ;; Strictly serialized: enter A, exit A, enter B, exit B.
            (let ((e1 (split-string (nth 0 lines)))
                  (x1 (split-string (nth 1 lines)))
                  (e2 (split-string (nth 2 lines)))
                  (x2 (split-string (nth 3 lines))))
              (should (equal (car e1) "enter"))
              (should (equal (car x1) "exit"))
              (should (equal (nth 1 e1) (nth 1 x1)))
              (should (equal (car e2) "enter"))
              (should (equal (car x2) "exit"))
              (should (equal (nth 1 e2) (nth 1 x2)))
              (should-not (equal (nth 1 e1) (nth 1 e2))))))
      (ignore-errors (delete-directory adm-dir t)))))

(ert-deftest test-webx-test-call-with-fixture-uses-admission ()
  (let* ((adm-dir (make-temp-file "webx-adm-fix-" t))
         (lock-dir (expand-file-name "slot-0.lock" adm-dir))
         (seen-args nil)
         (held-inside nil)
         (webx-test-cdp-admission-dir adm-dir)
         (webx-test--held-admission-tokens nil))
    (unwind-protect
        (cl-letf (((symbol-function 'require) (lambda (f &rest _) f))
                  ((symbol-function 'webx-test-cdp--start-fixture)
                   (lambda (&rest _args)
                     (should (file-directory-p lock-dir))
                     '(:base "http://127.0.0.1:9999" :origin "http://127.0.0.1:9999")))
                  ((symbol-function 'webx-test-cdp--stop-fixture) #'ignore)
                  ((symbol-function 'cdp-launch)
                   (lambda (&rest args)
                     (setq seen-args args)
                     'fixture-tr))
                  ((symbol-function 'cdp-close)
                   (lambda (_tr) '(:ok t))))
          (webx-test-cdp-call-with-fixture
           (lambda (tr _base _origin)
             (should (eq tr 'fixture-tr))
             (setq held-inside (file-directory-p lock-dir)))
           :fixture "dummy.el")
          (should held-inside)
          (should (equal (plist-get seen-args :max-contexts)
                         webx-test-cdp-max-contexts))
          (should-not (file-directory-p lock-dir))
          (should-not webx-test--held-admission-tokens))
      (ignore-errors (delete-directory adm-dir t)))))

(defvar webx-test-cdp--sample-order nil
  "Scratch list for `test-webx-test-define-e2e-suite-zero-pads-and-orders'.")

(defvar webx-test-cdp--sample-resets 0
  "Scratch counter for `test-webx-test-define-e2e-suite-zero-pads-and-orders'.")

(ert-deftest test-webx-test-define-e2e-suite-zero-pads-and-orders ()
  (let ((prefix 'webx-test-cdp--sample-suite)
        (webx-test-cdp--sample-order nil)
        (webx-test-cdp--sample-resets 0)
        (fixture-starts 0))
    (eval
     `(webx-test-define-e2e-suite ,prefix
        :root "/tmp"
        :fixture "dummy.el"
        :reset-fn (lambda (_tr _base _origin)
                    (setq webx-test-cdp--sample-resets
                          (1+ webx-test-cdp--sample-resets)))
        :cases ',(cl-loop for i from 1 to 11
                          collect (list (format "case-%d" i)
                                        `(lambda (_tr _base _origin)
                                           (push ,i webx-test-cdp--sample-order)))))
     t)
    (let* ((names (sort (mapcar #'ert-test-name
                                (ert-select-tests
                                 "^webx-test-cdp--sample-suite-[0-9]+" t))
                        #'string<))
           (expected-first 'webx-test-cdp--sample-suite-01-case-1)
           (expected-second 'webx-test-cdp--sample-suite-02-case-2)
           (expected-tenth 'webx-test-cdp--sample-suite-10-case-10)
           (expected-eleventh 'webx-test-cdp--sample-suite-11-case-11))
      (should (= (length names) 11))
      (should (eq (nth 0 names) expected-first))
      (should (eq (nth 1 names) expected-second))
      (should (eq (nth 9 names) expected-tenth))
      (should (eq (nth 10 names) expected-eleventh))
      (unwind-protect
          (cl-letf (((symbol-function 'webx-test-cdp-chrome-available-p)
                     (lambda () t))
                    ((symbol-function 'webx-test-require-browser)
                     (lambda () 'fake-tr))
                    ((symbol-function 'webx-test-cdp--start-fixture)
                     (lambda (&rest _args)
                       (setq fixture-starts (1+ fixture-starts))
                       (list :proc (current-buffer)
                             :base "http://127.0.0.1:9999/app"
                             :origin "http://127.0.0.1:9999")))
                    ((symbol-function 'process-live-p) (lambda (_p) t))
                    ((symbol-function 'webx-test-cdp--stop-fixture) #'ignore))
            (let ((stats (ert-run-tests-batch
                          "^webx-test-cdp--sample-suite-[0-9]+")))
              (should (= (ert-stats-completed-expected stats) 11))
              (should (= fixture-starts 1))
              (should (= webx-test-cdp--sample-resets 11))
              (should (equal (nreverse webx-test-cdp--sample-order)
                             (number-sequence 1 11)))))
        (dolist (sym names)
          (ert-delete-test sym))
        (fmakunbound 'webx-test-cdp--sample-suite--fixture-cleanup)
        (fmakunbound 'webx-test-cdp--sample-suite--ensure-fixture)
        (makunbound 'webx-test-cdp--sample-suite--fixture-state)
        (remove-hook 'kill-emacs-hook
                     #'webx-test-cdp--sample-suite--fixture-cleanup)))))

(ert-deftest test-webx-test-reset-browser-state-clears-and-navigates ()
  (let ((calls nil))
    (cl-letf (((symbol-function 'require) (lambda (f &rest _) f))
              ((symbol-function 'cdp-page-clear-errors)
               (lambda (p) (push (list 'clear p) calls)))
              ((symbol-function 'cdp-page-goto)
               (lambda (p url) (push (list 'goto p url) calls))))
      (webx-test-reset-browser-state 'fake-page)
      (webx-test-reset-browser-state 'fake-page "http://127.0.0.1:8080/")
      (should (equal (nreverse calls)
                     '((clear fake-page)
                       (goto fake-page "about:blank")
                       (clear fake-page)
                       (goto fake-page "http://127.0.0.1:8080/")))))))

(ert-deftest test-webx-test-define-e2e-suite-rejects-bad-cases ()
  (should-error
   (macroexpand-1 '(webx-test-define-e2e-suite bad-suite :cases nil))
   :type 'error))

(ert-deftest test-webx-test-cdp-default-url-map-and-coverage-hook ()
  (let* ((tmp (make-temp-file "webx-cdp-cov-" t))
         (dist (expand-file-name "assets/dist" tmp))
         (seen nil))
    (unwind-protect
        (progn
          (make-directory dist t)
          (let ((umap (webx-test-cdp-default-url-map tmp)))
            (should (assoc "/assets/dist/" umap))
            (should (assoc "/static/" umap)))
          (let ((process-environment (copy-sequence process-environment)))
            (setenv "WEBX_TEST_COVERAGE_FILE" "/tmp/cov.info")
            (should (equal (webx-test-cdp--env-coverage-file) "/tmp/cov.info"))
            (setenv "WEBX_TEST_COVERAGE_FILE" "")
            (should-not (webx-test-cdp--env-coverage-file)))
          (cl-letf (((symbol-function 'require) (lambda (f &rest _) f))
                    ((symbol-function 'webx-test-cdp--flush-coverage)
                     (lambda (scripts root cov-file &rest _args)
                       (setq seen (list scripts root cov-file)))))
            (should (eq 'ok
                        (webx-test-cdp-call-with-coverage
                         (lambda ()
                           (funcall cdp-browser-coverage-callback '((:url "a")))
                           (funcall cdp-browser-coverage-callback '((:url "b")))
                           'ok)
                         :root tmp
                         :coverage-file "/tmp/out.info")))
            (should (equal seen (list '((:url "a") (:url "b")) tmp "/tmp/out.info")))))
      (delete-directory tmp t))))

(provide 'test-webx-test-cdp)
;;; test-webx-test-cdp.el ends here
