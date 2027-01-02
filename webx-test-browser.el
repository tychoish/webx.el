;;; webx-test-browser.el --- Headless Chromium unit test runner -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, tools, testing
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Zero-Node, zero-Playwright headless Chromium unit test runner for
;; `webx.el' and consumer projects.  Compiles Eliscript browser test shims
;; (`testing/*.eli') on demand, rewrites staged test copies to point
;; `node:test' and `node:assert/strict' at the shims (preserving line
;; counts and leaving `assets/test-dist/' untouched for `node --test'),
;; serves everything from an ephemeral static loopback `webx-server', and
;; drives execution via `cdp.el' (loaded lazily at test time, never at
;; package load time).

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'webx)
(require 'webx-build)
(require 'webx-server)
(require 'webx-test-cdp)
(require 'webx-test-coverage)

(declare-function cdp-browser-close-page "cdp" (page))
(declare-function cdp-browser-open-page "cdp" (transport &rest args))
(declare-function cdp-page-clear-errors "cdp" (page))
(declare-function cdp-page-errors "cdp" (page))
(declare-function cdp-page-eval "cdp" (page expression &rest args))
(declare-function cdp-page-start-coverage "cdp" (page &rest args))
(declare-function cdp-page-stop-coverage "cdp" (page))
(declare-function cdp-page-take-coverage "cdp" (page))
(declare-function cdp-page-wait-until "cdp" (page predicate &rest args))

(defgroup webx-test-browser nil
  "Headless Chromium unit test runner for webx frontends."
  :group 'webx
  :prefix "webx-test-browser-")

(defcustom webx-test-browser-timeout 30
  "Default timeout in seconds for headless Chromium unit test runs."
  :type 'natnum
  :group 'webx-test-browser)

(defun webx-test-browser--runner-html ()
  "Return the minimal HTML document that boots the CDP test harness.
The harness exposes `globalThis.__webxTest' for direct CDP driving."
  (concat
   "<!doctype html>\n"
   "<html lang=\"en\"><head><meta charset=\"utf-8\">\n"
   "<title>webx frontend tests</title>\n"
   "</head><body>\n"
   "<script type=\"module\" src=\"/__webx_test/test-harness.mjs\"></script>\n"
   "</body></html>\n"))

(defun webx-test-browser--make-static-routes (config)
  "Build static-only `webx-server' routes for browser test CONFIG.
CONFIG is a plist with `:modules', `:shim-dir', `:dist-dir',
`:test-dist-dir', and `:test-mjs-dir'."
  (let ((modules (plist-get config :modules))
        (shim-dir (plist-get config :shim-dir))
        (dist-dir (plist-get config :dist-dir))
        (test-dist-dir (plist-get config :test-dist-dir))
        (test-mjs-dir (plist-get config :test-mjs-dir)))
    (append
     (list
      (webx-route 'GET "/"
                  (lambda (_req)
                    (webx-html (webx-test-browser--runner-html))))
      (webx-route 'GET "/__webx_test/manifest.json"
                  (lambda (_req)
                    (webx-json (list :modules (vconcat modules)))))
      (webx-route 'GET "/__webx_test/*path"
                  (webx-static-handler shim-dir :cache-control "no-store")))
     (when (and dist-dir (file-directory-p dist-dir))
       (list (webx-route 'GET "/assets/dist/*path"
                         (webx-static-handler dist-dir
                                              :cache-control "no-store"))))
     (when (and test-dist-dir (file-directory-p test-dist-dir))
       (list (webx-route 'GET "/assets/test-dist/*path"
                         (webx-static-handler test-dist-dir
                                              :cache-control "no-store"))))
     (when (and test-mjs-dir (file-directory-p test-mjs-dir))
       (list (webx-route 'GET "/test/frontend/*path"
                         (webx-static-handler test-mjs-dir
                                              :cache-control "no-store")))))))

(defun webx-test-browser--format-report (result)
  "Format RESULT plist from `/__webx_test/done' into human-readable output."
  (let* ((total (or (plist-get result :total) 0))
         (passed (or (plist-get result :passed) 0))
         (failed (or (plist-get result :failed) 0))
         (skipped (or (plist-get result :skipped) 0))
         (duration (or (plist-get result :durationMs) 0))
         (suites (plist-get result :suites))
         (failures (plist-get result :failures))
         (lines nil))
    (dolist (suite suites)
      (push (format "  %s: %d passed, %d failed%s"
                    (or (plist-get suite :name) "(suite)")
                    (or (plist-get suite :passed) 0)
                    (or (plist-get suite :failed) 0)
                    (let ((sk (or (plist-get suite :skipped) 0)))
                      (if (> sk 0) (format ", %d skipped" sk) "")))
            lines))
    (when failures
      (push "" lines)
      (push "Failures:" lines)
      (dolist (f failures)
        (let ((suite (or (plist-get f :suite) ""))
              (name (or (plist-get f :name) "(unnamed)"))
              (msg (or (plist-get f :message) "Assertion failed"))
              (stack (or (plist-get f :stack) "")))
          (push (format "  FAIL %s%s: %s"
                        (if (string-empty-p suite) "" (concat suite " > "))
                        name msg)
                lines)
          (unless (string-empty-p stack)
            (dolist (sline (seq-take (split-string stack "\n" t) 6))
              (push (concat "    " (string-trim sline)) lines))))))
    (push (format "webx-test-browser: %d/%d passed, %d failed, %d skipped (%dms)"
                  passed total failed skipped duration)
          lines)
    (string-join (nreverse lines) "\n")))

(defun webx-test-browser--format-fatal (payload)
  "Format fatal error PAYLOAD plist from `/__webx_test/error'."
  (let ((phase (or (plist-get payload :phase) "runtime"))
        (mod (or (plist-get payload :module) ""))
        (msg (or (plist-get payload :message) "Unknown browser error"))
        (stack (or (plist-get payload :stack) "")))
    (string-trim
     (concat (format "Browser test error (%s%s): %s"
                     phase
                     (if (string-empty-p mod) "" (concat " " mod))
                     msg)
             (if (string-empty-p stack) "" (concat "\n" stack))))))

(defun webx-test-browser--remove-dir (dir)
  "Delete DIR recursively, retrying briefly for Chromium lockfile cleanup."
  (when (and dir (file-exists-p dir))
    (let ((tries 0)
          (removed nil))
      (while (and (not removed) (< tries 10))
        (condition-case nil
            (progn
              (delete-directory dir t)
              (setq removed t))
          (file-error
           (setq tries (1+ tries))
           (sleep-for 0.05)))))))

(defun webx-test-browser--display-report (report)
  "Display REPORT in `*webx-test-browser*' buffer when run interactively."
  (let ((buf (get-buffer-create "*webx-test-browser*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert report "\n")
        (goto-char (point-min))))
    (display-buffer buf)))

(defun webx-test-browser--write-coverage (scripts dist-dir root cov-file &optional merge)
  "Map SCRIPTS for DIST-DIR under ROOT and write LCOV to COV-FILE.
Merges into existing COV-FILE when MERGE is non-nil.  Returns summary."
  (let* ((url-map (when (and dist-dir (file-directory-p dist-dir))
                    (list (cons "/assets/dist/" dist-dir))))
         (table (webx-test-coverage-process-scripts scripts url-map root)))
    (when cov-file
      (webx-test-coverage-write-lcov table cov-file :merge merge))
    (webx-test-coverage-summary table)))

(defun webx-test-browser--run-cdp-session (config timeout-seconds)
  "Run one browser test session in CONFIG over the shared CDP transport.
TIMEOUT-SECONDS bounds harness readiness and per-test execution.
Returns a plist `(:status done|error :payload VAL :stderr STR)' with
optional `:coverage-scripts' when `:coverage' is non-nil in CONFIG."
  (require 'cdp)
  (let* ((routes (webx-test-browser--make-static-routes config))
         (modules (plist-get config :modules))
         (collect-cov (plist-get config :coverage))
         (cov-scripts nil)
         (server nil)
         (leased-tr nil)
         (page nil))
    (unwind-protect
        (condition-case err
            (progn
              (setq server (webx-server-start :host "127.0.0.1"
                                              :port 0
                                              :routes routes))
              (let* ((port (webx-server-port server))
                     (url (format "http://127.0.0.1:%d/" port))
                     (tr (webx-test-browser-acquire))
                     (timeout-ms (round (* (max 1.0 (float timeout-seconds))
                                           1000.0))))
                (setq leased-tr tr)
                (setq page (cdp-browser-open-page tr :url url))
                (cdp-page-wait-until
                 page
                 (lambda ()
                   (eq (cdp-page-eval page "Boolean(globalThis.__webxTest)") t))
                 :timeout timeout-seconds)
                (when collect-cov
                  (cdp-page-start-coverage page))
                (cdp-page-eval
                 page
                 (format "globalThis.__webxTest.loadModules(%s)"
                         (json-encode (vconcat modules)))
                 :await-promise t)
                (let ((result
                       (cdp-page-eval
                        page
                        (format "globalThis.__webxTest.runAllSuites({timeoutMs:%d})"
                                timeout-ms)
                        :await-promise t)))
                  (when collect-cov
                    (setq cov-scripts
                          (ignore-errors (cdp-page-take-coverage page)))
                    (ignore-errors (cdp-page-stop-coverage page)))
                  (append (list :status 'done
                                :payload result
                                :stderr (string-join (cdp-page-errors page) "\n"))
                          (when collect-cov
                            (list :coverage-scripts cov-scripts))))))
          (error
           (list :status 'error
                 :payload (list :phase "cdp"
                                :module ""
                                :message (error-message-string err)
                                :stack "")
                 :stderr (if page
                             (string-join (cdp-page-errors page) "\n")
                           ""))))
      (when page
        (when collect-cov
          (ignore-errors (cdp-page-stop-coverage page)))
        (ignore-errors (cdp-browser-close-page page)))
      (when leased-tr
        (webx-test-browser-release leased-tr))
      (when server
        (ignore-errors (webx-server-stop server))))))

(defun webx-test-browser--scan-form (form suite-path mod-url)
  "Walk one Eliscript FORM under SUITE-PATH for MOD-URL and return specs."
  (when (consp form)
    (pcase (car form)
      ('module
       (webx-test-browser--scan-forms (cddr form) suite-path mod-url))
      ('describe
       (let* ((raw-suite (cadr form))
              (next-suite (cond
                           ((not (stringp raw-suite)) suite-path)
                           ((string-empty-p suite-path) raw-suite)
                           (t (concat suite-path " > " raw-suite)))))
         (cl-mapcan
          (lambda (sub)
            (when (consp sub)
              (let ((body (if (eq (car sub) 'lambda) (cddr sub) (list sub))))
                (webx-test-browser--scan-forms body next-suite mod-url))))
          (cddr form))))
      ('test
       (when (stringp (cadr form))
         (let ((raw-name (cadr form)))
           (list (list :id (concat mod-url "::" suite-path "::" raw-name)
                       :module mod-url
                       :suite suite-path
                       :name raw-name))))))))

(defun webx-test-browser--scan-forms (forms suite-path mod-url)
  "Walk Eliscript FORMS under SUITE-PATH for MOD-URL and return test specs."
  (cl-mapcan (lambda (form)
               (webx-test-browser--scan-form form suite-path mod-url))
             forms))

(defun webx-test-browser-scan-eli-tests (file)
  "Statically scan Eliscript test FILE for literal `(test \"...\")' entries.
Uses `read' without evaluating FILE or launching Chromium.  Returns a
list of plists `(:id :module :suite :name)'."
  (let* ((base (file-name-nondirectory file))
         (stem (replace-regexp-in-string "\\.eli\\'" "" base))
         (mod-url (concat "/assets/test-dist/" stem ".mjs"))
         (forms nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file nil)))
    (webx-test-browser--scan-forms (nreverse forms) "" mod-url)))

(defun webx-test-browser--stop-cdp-env (env)
  "Tear down a persistent CDP unit-test environment plist ENV.
When `:coverage-file' is recorded in ENV, collects and writes LCOV."
  (when env
    (let ((page (plist-get env :page))
          (browser-tr (plist-get env :browser-tr))
          (server (plist-get env :server))
          (stage-dir (plist-get env :stage-dir))
          (shim-dir (plist-get env :shim-dir))
          (cov-file (plist-get env :coverage-file)))
      (when (and page cov-file (not (string-empty-p cov-file)))
        (let ((scripts (ignore-errors (cdp-page-take-coverage page))))
          (ignore-errors (cdp-page-stop-coverage page))
          (when scripts
            (ignore-errors
              (webx-test-browser--write-coverage
               scripts
               (plist-get env :dist-dir)
               (plist-get env :root)
               cov-file
               t)))))
      (when page
        (ignore-errors (cdp-browser-close-page page)))
      (when browser-tr
        (webx-test-browser-release browser-tr))
      (when server
        (ignore-errors (webx-server-stop server)))
      (webx-test-browser--remove-dir stage-dir)
      (webx-test-browser--remove-dir shim-dir))))

(defun webx-test-browser--start-cdp-env (directory &optional skip-build timeout)
  "Start a shared static server and CDP page loaded with tests in DIRECTORY.
Builds `assets/dist/' and `assets/test-dist/' unless SKIP-BUILD is non-nil
and staged outputs already exist.  TIMEOUT defaults to
`webx-test-browser-timeout'.  When `WEBX_TEST_COVERAGE_FILE' is set,
enables CDP precise coverage before loading modules.  Returns a plist
for `webx-test-browser--run-single-cdp-test' and
`webx-test-browser--stop-cdp-env'."
  (require 'cdp)
  (let* ((root (expand-file-name (or directory default-directory)))
         (secs (or timeout webx-test-browser-timeout))
         (cov-file (webx-test-cdp--env-coverage-file))
         (shim-dir (make-temp-file "webx-test-shims-" t))
         (stage-dir (make-temp-file "webx-test-stage-" t))
         (env (list :shim-dir shim-dir
                    :stage-dir stage-dir
                    :root root
                    :coverage-file cov-file)))
    (condition-case err
        (let* ((staged (webx-build-stage-browser-tests root stage-dir skip-build))
               (modules (plist-get staged :modules))
               (dist-dir (plist-get staged :dist-dir)))
          (unless modules
            (error "No browser test modules staged for %s" root))
          (setq env (plist-put env :dist-dir dist-dir))
          (webx-build-browser-test-shims shim-dir)
          (let* ((routes (webx-test-browser--make-static-routes
                          (list :modules modules
                                :shim-dir shim-dir
                                :dist-dir dist-dir
                                :test-dist-dir (plist-get staged :test-dist-dir)
                                :test-mjs-dir (plist-get staged :test-mjs-dir))))
                 (server (webx-server-start :host "127.0.0.1"
                                            :port 0
                                            :routes routes))
                 (url (format "http://127.0.0.1:%d/" (webx-server-port server)))
                 (tr (webx-test-browser-acquire))
                 (page nil))
            (setq env (plist-put env :browser-tr tr))
            (setq env (plist-put env :server server))
            (setq page (cdp-browser-open-page tr :url url))
            (setq env (plist-put env :page page))
            (cdp-page-wait-until
             page
             (lambda ()
               (eq (cdp-page-eval page "Boolean(globalThis.__webxTest)") t))
             :timeout secs)
            (when cov-file
              (cdp-page-start-coverage page))
            (cdp-page-eval
             page
             (format "globalThis.__webxTest.loadModules(%s)"
                     (json-encode (vconcat modules)))
             :await-promise t)
            (plist-put env :timeout secs)))
      (error
       (webx-test-browser--stop-cdp-env env)
       (signal (car err) (cdr err))))))

(defun webx-test-browser--run-single-cdp-test (env test-id)
  "Run TEST-ID in CDP unit-test ENV and report outcome to ERT."
  (require 'cdp)
  (let* ((page (plist-get env :page))
         (timeout-ms (round (* (max 1.0 (float (or (plist-get env :timeout)
                                                   webx-test-browser-timeout)))
                               1000.0)))
         (_ (cdp-page-clear-errors page))
         (res (cdp-page-eval
               page
               (format "globalThis.__webxTest.runTestById(%s,{timeoutMs:%d})"
                       (json-encode test-id) timeout-ms)
               :await-promise t))
         (status (plist-get res :status))
         (errs (cdp-page-errors page)))
    (cond
     ((equal status "passed")
      (when errs
        (ert-fail (format "Uncaught browser errors: %s"
                          (string-join errs "\n"))))
      t)
     ((equal status "skipped")
      (ert-skip (let ((reason (plist-get res :skipReason)))
                  (if (and (stringp reason) (not (string-empty-p reason)))
                      reason
                    "Skipped in browser test"))))
     (t
      (let ((type (or (plist-get res :type) "Error"))
            (msg (or (plist-get res :message) "Test failed"))
            (stack (or (plist-get res :stack) "")))
        (ert-fail (string-trim
                   (format "%s: %s%s%s"
                           type msg
                           (if (string-empty-p stack) "" (concat "\n" stack))
                           (if errs
                               (concat "\nUncaught errors:\n"
                                       (string-join errs "\n"))
                             "")))))))))

;;;###autoload
(defmacro webx-test-define-frontend-suite (suite-name &rest args)
  "Register one `ert-deftest' per literal `(test \"...\")' in `.test.eli'.
SUITE-NAME is a symbol prefix for generated tests and helpers.  ARGS
accepts `:root' (default `default-directory'), `:skip-build', and
`:timeout-seconds'.  Tests are discovered statically at load time via
`webx-test-browser-scan-eli-tests' without launching Chromium; the
shared CDP session starts lazily when the first test executes."
  (declare (indent 1))
  (let* ((root-form (or (plist-get args :root) 'default-directory))
         (skip-build (plist-get args :skip-build))
         (timeout (plist-get args :timeout-seconds))
         (root-val (expand-file-name (eval root-form t)))
         (test-dir (expand-file-name "test/frontend" root-val))
         (eli-files (and (file-directory-p test-dir)
                         (sort (directory-files test-dir t "\\.test\\.eli\\'")
                               #'string<)))
         (prefix (symbol-name suite-name))
         (env-var (intern (format "%s--cdp-env" prefix)))
         (cleanup-fn (intern (format "%s--cdp-cleanup" prefix)))
         (ensure-fn (intern (format "%s--ensure-cdp" prefix)))
         (forms nil))
    (dolist (file eli-files)
      (let* ((mod-slug (webx-test-cdp--slugify-case-name
                        (replace-regexp-in-string
                         "\\.test\\.eli\\'" ""
                         (file-name-nondirectory file))))
             (specs (webx-test-browser-scan-eli-tests file))
             (width (max 2 (length (number-to-string (length specs)))))
             (idx-fmt (format "%%0%dd" width))
             (idx 0))
        (dolist (spec specs)
          (setq idx (1+ idx))
          (let* ((test-id (plist-get spec :id))
                 (t-name (plist-get spec :name))
                 (t-slug (webx-test-cdp--slugify-case-name t-name))
                 (test-sym (intern (format "%s-%s-%s-%s"
                                           prefix mod-slug
                                           (format idx-fmt idx) t-slug)))
                 (doc (format "Run %s (%s): %s."
                              prefix mod-slug t-name)))
            (push
             `(ert-deftest ,test-sym ()
                ,doc
                (skip-unless (webx-test-cdp-chrome-available-p))
                (let ((env (,ensure-fn)))
                  (webx-test-browser--run-single-cdp-test env ,test-id)))
             forms)))))
    `(progn
       (defvar ,env-var nil
         ,(format "Shared CDP unit-test environment for `%s'." prefix))
       (defun ,cleanup-fn ()
         ,(format "Tear down CDP unit-test environment for `%s'." prefix)
         (let ((env ,env-var))
           (setq ,env-var nil)
           (when (plist-get env :server)
             (webx-test-browser--stop-cdp-env env))))
       (defun ,ensure-fn ()
         ,(format "Lazily start and return CDP unit-test env for `%s'." prefix)
         (add-hook 'kill-emacs-hook #',cleanup-fn)
         (when-let* ((err (plist-get ,env-var :error)))
           (signal (car err) (cdr err)))
         (if (plist-get ,env-var :page)
             ,env-var
           (condition-case err
               (setq ,env-var
                     (webx-test-browser--start-cdp-env
                      ,root-val ,skip-build ,timeout))
             (error
              (setq ,env-var (list :error err))
              (signal (car err) (cdr err))))))
       ,@(nreverse forms))))

(defun webx-test-browser--handle-outcome (outcome interactive-p)
  "Format and return report for OUTCOME, or signal an error on failure.
When INTERACTIVE-P is non-nil, displays the report buffer."
  (let ((status (plist-get outcome :status))
        (payload (plist-get outcome :payload))
        (stderr (string-trim (or (plist-get outcome :stderr) ""))))
    (pcase status
      ('done
       (let ((report (webx-test-browser--format-report payload))
             (total (or (plist-get payload :total) 0))
             (failed (or (plist-get payload :failed) 0))
             (ok (eq (plist-get payload :ok) t)))
         (when interactive-p
           (webx-test-browser--display-report report)
           (message "%s" (car (last (split-string report "\n")))))
         (when (<= total 0)
           (error "Browser test run collected zero tests\n%s" report))
         (when (or (not ok) (> failed 0))
           (error "%s" report))
         report))
      ('error
       (let ((msg (webx-test-browser--format-fatal payload)))
         (when interactive-p
           (webx-test-browser--display-report msg))
         (error "%s%s" msg
                (if (string-empty-p stderr) "" (concat "\n" stderr)))))
      (_
       (error "Unexpected browser test outcome: %S" outcome)))))

;;;###autoload
(cl-defun webx-test-frontend-browser
    (&optional directory &key timeout-seconds skip-build
               coverage coverage-file coverage-merge)
  "Run frontend unit tests in DIRECTORY inside headless Chromium via CDP.
Compiles browser test shims on demand, stages browser-rewritten test copies
without mutating `assets/test-dist/', serves them via an ephemeral loopback
`webx-server', and reports results.  TIMEOUT-SECONDS defaults to
`webx-test-browser-timeout'.  Skips rebuilding `assets/dist/' when
SKIP-BUILD is non-nil.  When COVERAGE or COVERAGE-FILE is non-nil,
collects V8 precise coverage via CDP `Profiler' and writes LCOV to
COVERAGE-FILE (merging when COVERAGE-MERGE is non-nil)."
  (interactive (list (read-directory-name "Frontend project directory: ")
                     :skip-build current-prefix-arg))
  (unless (webx-test-cdp-chrome-available-p)
    (user-error "Frontend browser tests require `cdp' and a Chromium executable"))
  (let* ((root (expand-file-name (or directory default-directory)))
         (timeout (or timeout-seconds webx-test-browser-timeout))
         (want-cov (or coverage (and coverage-file t)))
         (shim-dir (make-temp-file "webx-test-shims-" t))
         (stage-dir (make-temp-file "webx-test-stage-" t)))
    (unwind-protect
        (let* ((staged (webx-build-stage-browser-tests root stage-dir skip-build))
               (modules (plist-get staged :modules))
               (dist-dir (plist-get staged :dist-dir)))
          (unless modules
            (error "No browser test modules staged for %s" root))
          (webx-build-browser-test-shims shim-dir)
          (let* ((config (list :modules modules
                               :shim-dir shim-dir
                               :dist-dir dist-dir
                               :test-dist-dir (plist-get staged :test-dist-dir)
                               :test-mjs-dir (plist-get staged :test-mjs-dir)
                               :coverage want-cov))
                 (outcome (webx-test-browser--run-cdp-session config timeout)))
            (when (and want-cov (plist-get outcome :coverage-scripts))
              (webx-test-browser--write-coverage
               (plist-get outcome :coverage-scripts)
               dist-dir root coverage-file coverage-merge))
            (webx-test-browser--handle-outcome
             outcome (called-interactively-p 'interactive))))
      (webx-test-browser--remove-dir stage-dir)
      (webx-test-browser--remove-dir shim-dir))))

(provide 'webx-test-browser)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-test-browser.el ends here
