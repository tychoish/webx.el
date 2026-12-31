;;; webx-test-cdp.el --- Shared CDP E2E fixture harness for webx apps -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, tools, testing
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Reusable fixture-daemon launcher, SIGPIPE guard, and ERT case runner for
;; pure-Elisp `cdp.el' end-to-end suites across `webx' applications.  Loads
;; `cdp' only when executing a fixture session so ordinary `webx' consumers
;; do not require it at load time.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'package)
(require 'seq)
(require 'subr-x)

(declare-function cdp-close "cdp")
(declare-function cdp-find-chrome-executable "cdp")
(declare-function cdp-launch "cdp")
(declare-function cdp-page-clear-errors "cdp")
(declare-function cdp-page-goto "cdp")
(declare-function cdp-transport--alive-p "cdp")
(declare-function webx-apps-start "webx-apps" (&rest args))
(declare-function webx-server-port "webx-server" (server))
(declare-function webx-test-coverage-process-scripts "webx-test-coverage" (scripts url-map project-root &rest args))
(declare-function webx-test-coverage-summary "webx-test-coverage" (table))
(declare-function webx-test-coverage-write-lcov "webx-test-coverage" (table path &rest args))
(defvar cdp-browser-coverage-callback)
(defvar webx-apps--server)

(defvar webx-test--browser-transport nil
  "Shared global `cdp-transport' used by `webx-test-require-browser'.")

(defvar webx-test--browser-error nil
  "Cached startup error `(SYMBOL . DATA)' from a failed `cdp-launch'.")

(defvar webx-test--browser-cleanup-registered nil
  "Non-nil once `webx-test-close-browser' is added to `kill-emacs-hook'.")

(defun webx-test-close-browser ()
  "Close the shared global CDP browser transport and clear cached state.
Safe to call repeatedly or from `kill-emacs-hook'."
  (let ((tr webx-test--browser-transport))
    (setq webx-test--browser-transport nil
          webx-test--browser-error nil)
    (when (and tr (fboundp 'cdp-close))
      (ignore-errors (cdp-close tr)))))

(defun webx-test-reset-browser-state (page &optional base-url)
  "Reset PAGE between tests by clearing errors and navigating to BASE-URL.
BASE-URL defaults to \"about:blank\"."
  (when page
    (require 'cdp)
    (cdp-page-clear-errors page)
    (cdp-page-goto page (or base-url "about:blank"))))

(defun webx-test-require-browser (&rest launch-args)
  "Return the shared global CDP browser transport, launching it lazily.
Loads `cdp' only on demand so runtime consumers remain free of it.
Registers `webx-test-close-browser' on `kill-emacs-hook' and caches any
startup error so later tests fail fast.  LAUNCH-ARGS pass to `cdp-launch'."
  (require 'cdp)
  (unless webx-test--browser-cleanup-registered
    (add-hook 'kill-emacs-hook #'webx-test-close-browser)
    (setq webx-test--browser-cleanup-registered t))
  (when webx-test--browser-error
    (signal (car webx-test--browser-error) (cdr webx-test--browser-error)))
  (if (and webx-test--browser-transport
           (cdp-transport--alive-p webx-test--browser-transport))
      webx-test--browser-transport
    (condition-case err
        (setq webx-test--browser-transport
              (apply #'cdp-launch launch-args))
      (error
       (setq webx-test--browser-error err)
       (signal (car err) (cdr err))))))

(defun webx-test-cdp-default-url-map (project-root)
  "Return default coverage URL-map alist for PROJECT-ROOT's `assets/dist/'."
  (let ((dist (expand-file-name "assets/dist" project-root)))
    (when (file-directory-p dist)
      (list (cons "/assets/dist/" dist)
            (cons "/static/" dist)
            (cons (cons :regexp "\\`/[^/]+/static/\\(.+\\)\\'") dist)))))

(defun webx-test-cdp--env-coverage-file ()
  "Return non-empty `WEBX_TEST_COVERAGE_FILE' env var, or nil."
  (let ((val (getenv "WEBX_TEST_COVERAGE_FILE")))
    (and val (not (string-empty-p val)) val)))

(defun webx-test-cdp--flush-coverage (scripts root cov-file &optional url-map merge)
  "Process SCRIPTS under ROOT and write LCOV to COV-FILE.
Uses URL-MAP or `webx-test-cdp-default-url-map'.  Merges when MERGE is
non-nil.  Returns coverage summary plist."
  (when scripts
    (require 'webx-test-coverage)
    (let* ((project-root (expand-file-name (or root default-directory)))
           (effective-map (or url-map
                              (webx-test-cdp-default-url-map project-root)))
           (table (webx-test-coverage-process-scripts
                   scripts effective-map project-root)))
      (when cov-file
        (webx-test-coverage-write-lcov table cov-file :merge merge))
      (webx-test-coverage-summary table))))

(cl-defun webx-test-cdp-call-with-coverage
    (body-fn &key root coverage-file url-map (merge t))
  "Call BODY-FN while collecting coverage from all `cdp-with-context' pages.
Maps collected V8 `ScriptCoverage' scripts under ROOT using URL-MAP
\(defaulting to `webx-test-cdp-default-url-map') and writes LCOV to
COVERAGE-FILE (merging when MERGE is non-nil).  Returns BODY-FN's value."
  (require 'cdp)
  (let ((batches nil))
    (unwind-protect
        (let ((cdp-browser-coverage-callback
               (lambda (scripts)
                 (push scripts batches))))
          (funcall body-fn))
      (when (and batches coverage-file)
        (webx-test-cdp--flush-coverage
         (apply #'append (nreverse batches))
         root coverage-file url-map merge)))))

(defun webx-test-cdp--run-case (fn tr base origin collect-fn)
  "Invoke E2E case FN with TR, BASE, and ORIGIN.
When COLLECT-FN is non-nil, binds `cdp-browser-coverage-callback' to
COLLECT-FN for the duration of the call."
  (if collect-fn
      (let ((cdp-browser-coverage-callback collect-fn))
        (funcall fn tr base origin))
    (funcall fn tr base origin)))

(defmacro webx-test-cdp-with-coverage (args &rest body)
  "Run BODY collecting CDP coverage across `cdp-with-context' pages.
ARGS is a plist forwarded to `webx-test-cdp-call-with-coverage'
\(`:root', `:coverage-file', `:url-map', `:merge')."
  (declare (indent 1) (debug (sexp body)))
  `(webx-test-cdp-call-with-coverage (lambda () ,@body) ,@args))

(defun webx-test-cdp-sigpipe-ignored-p ()
  "Return non-nil when SIGPIPE is ignored in the current process."
  (or (daemonp)
      (not (file-readable-p "/proc/self/status"))
      (with-temp-buffer
        (insert-file-contents "/proc/self/status")
        (when (re-search-forward "^SigIgn:[ \t]+\\([0-9a-fA-F]+\\)" nil t)
          (not (zerop (logand (string-to-number (match-string 1) 16) #x1000)))))))

(defun webx-test-cdp-assert-sigpipe-ignored (&optional fixture-path)
  "Signal an error unless SIGPIPE is ignored in batch mode.
FIXTURE-PATH names the caller in the diagnostic message."
  (when (and noninteractive (not (webx-test-cdp-sigpipe-ignored-p)))
    (if fixture-path
        (error "%s requires SIGPIPE ignored; launch with `emacs -Q --fg-daemon=<name> -l %s'"
               fixture-path fixture-path)
      (error "CDP fixture requires SIGPIPE ignored; launch with `emacs -Q --fg-daemon=<name>'"))))

(defun webx-test-cdp-chrome-available-p ()
  "Return non-nil when `cdp' is loadable and Chromium is executable."
  (when (locate-library "cdp")
    (require 'cdp)
    (condition-case nil
        (cdp-find-chrome-executable)
      (error nil))))

(defun webx-test-cdp-fixture-serve (&optional env-prefix)
  "Start `webx-apps' on a local fixture port, signal readiness, and wait.
ENV-PREFIX defaults to \"WEBX_TEST\" and names `<PREFIX>_PORT' and
`<PREFIX>_READY' environment variables."
  (require 'webx-apps)
  (let* ((prefix (or env-prefix "WEBX_TEST"))
         (port (string-to-number (or (getenv (concat prefix "_PORT")) "0")))
         (ready (getenv (concat prefix "_READY"))))
    (webx-apps-start :host "127.0.0.1" :port port :mode 'local-only)
    (when ready
      (write-region (number-to-string (webx-server-port webx-apps--server))
                    nil ready nil 'silent))
    (unless (daemonp)
      (while t
        (accept-process-output nil 0.05)))))

(cl-defun webx-test-cdp-fixture-run
    (setup-fn &key (env-prefix "WEBX_TEST") fixture-path root load-file requires)
  "Bootstrap an isolated fixture daemon, call SETUP-FN, and serve HTTP.
Initializes packages from `<ENV-PREFIX>_PACKAGE_DIRECTORY' when set (or
when packages are not yet initialized), adds ROOT to `load-path' if not
already present, asserts SIGPIPE is ignored in batch mode, optionally
loads LOAD-FILE, requires each feature in REQUIRES, validates
`<ENV-PREFIX>_DIRECTORY' is non-empty, calls SETUP-FN with that
directory, and invokes `webx-test-cdp-fixture-serve'.  FIXTURE-PATH
names the caller in diagnostics (defaulting to LOAD-FILE)."
  (let* ((pkg-dir (getenv (concat env-prefix "_PACKAGE_DIRECTORY")))
         (custom-pkg-dir-p (and pkg-dir (not (string-empty-p pkg-dir)))))
    (when custom-pkg-dir-p
      (setq package-user-dir pkg-dir))
    (when (or custom-pkg-dir-p (not package--initialized))
      (package-initialize)))
  (when root
    (let ((dir (directory-file-name (expand-file-name root))))
      (unless (member dir load-path)
        (add-to-list 'load-path dir))))
  (webx-test-cdp-assert-sigpipe-ignored (or fixture-path load-file))
  (when load-file
    (load (expand-file-name load-file) nil t))
  (dolist (feature requires)
    (require feature))
  (let ((directory (getenv (concat env-prefix "_DIRECTORY"))))
    (unless (and directory (not (string-empty-p directory)))
      (error "%s_DIRECTORY must be set" env-prefix))
    (funcall setup-fn directory)
    (webx-test-cdp-fixture-serve env-prefix)))

(defun webx-test-cdp--fixture-load-path-args (project-root &optional extra-libs)
  "Return `-L' CLI arguments for the fixture daemon serving PROJECT-ROOT.
Forwards the directory containing `webx-test-cdp' and any libraries in
EXTRA-LIBS so consumer fixture suites do not hardcode checkout paths."
  (let ((dirs (list project-root)))
    (dolist (name (cons "webx-test-cdp" extra-libs))
      (when-let* ((lib (locate-library name)))
        (push (file-name-directory lib) dirs)))
    (seq-mapcat (lambda (d) (list "-L" (directory-file-name d)))
                (seq-uniq (delq nil dirs)))))

(defun webx-test-cdp--fixture-daemon-spec (project-root fixture setup-fn requires env-prefix)
  "Resolve `(SCRIPT EXTRA-LIBS DAEMON-ARGS)' for a fixture daemon.
PROJECT-ROOT is the app root passed to `webx-test-cdp-fixture-run'.
When SETUP-FN is a symbol, resolves SCRIPT from FIXTURE or `symbol-file'
and passes an `--eval' invocation requiring REQUIRES with ENV-PREFIX."
  (when (and setup-fn (not (symbolp setup-fn)))
    (error "SETUP-FN must be a symbol: %S" setup-fn))
  (let ((fixture-script
         (cond
          (fixture fixture)
          (setup-fn (or (symbol-file setup-fn 'defun)
                        (error "Cannot locate source file for :setup-fn %S" setup-fn)))
          (t (error "Either :setup-fn or :fixture must be provided")))))
    (if setup-fn
        (list fixture-script
              '("cdp" "websocket")
              (list "--eval"
                    (prin1-to-string
                     `(progn
                        (require 'webx-test-cdp)
                        (webx-test-cdp-fixture-run
                         ',setup-fn
                         :env-prefix ,env-prefix
                         :fixture-path ,fixture-script
                         :root ,project-root
                         :load-file ,(expand-file-name fixture-script project-root)
                         :requires ',requires)))))
      (list fixture-script nil (list "-l" fixture-script)))))

(defun webx-test-cdp--stop-fixture (state)
  "Stop the fixture daemon and clean temporary files described by STATE."
  (when state
    (let ((proc (plist-get state :proc))
          (stderr-buf (plist-get state :stderr-buf))
          (ready (plist-get state :ready))
          (dir (plist-get state :dir)))
      (when (and proc (process-live-p proc))
        (ignore-errors (signal-process proc 'SIGTERM))
        (let ((dl (+ (float-time) 2.0)))
          (while (and (process-live-p proc) (< (float-time) dl))
            (accept-process-output proc 0.05)))
        (when (process-live-p proc)
          (ignore-errors (delete-process proc))))
      (when (buffer-live-p stderr-buf)
        (kill-buffer stderr-buf))
      (when (and ready (file-exists-p ready))
        (ignore-errors (delete-file ready)))
      (when (and dir (file-directory-p dir))
        (ignore-errors (delete-directory dir t))))))

(cl-defun webx-test-cdp--start-fixture
    (&key root fixture setup-fn requires (prefix "")
          (env-prefix "WEBX_TEST") (daemon-prefix "webx-cdp") (timeout 15.0))
  "Start an owned `--fg-daemon' fixture server and wait until ready.
ROOT, FIXTURE, SETUP-FN, REQUIRES, PREFIX, ENV-PREFIX, DAEMON-PREFIX,
and TIMEOUT configure the fixture daemon and readiness wait.
Returns a plist with `:proc', `:stderr-buf', `:dir', `:ready', `:base',
and `:origin'."
  (pcase-let* ((project-root (expand-file-name (or root default-directory)))
               (`(,_fixture-script ,extra-libs ,daemon-args)
                (webx-test-cdp--fixture-daemon-spec
                 project-root fixture setup-fn requires env-prefix))
               (dir (make-temp-file (concat daemon-prefix "-") t))
               (ready (concat dir "-ready"))
               (daemon-name (format "%s-%d-%d"
                                    daemon-prefix (emacs-pid) (random 1000000)))
               (stderr-buf (generate-new-buffer (format " *%s-srv*" daemon-prefix)))
               (default-directory project-root)
               (process-environment
                (append (list (format "%s_DIRECTORY=%s" env-prefix dir)
                              (format "%s_READY=%s" env-prefix ready)
                              (concat "XDG_RUNTIME_DIR=" dir))
                        process-environment))
               (proc (make-process
                      :name (concat daemon-prefix "-fixture")
                      :command (append (list "emacs" "-Q"
                                             (concat "--fg-daemon=" daemon-name))
                                       (webx-test-cdp--fixture-load-path-args
                                        project-root extra-libs)
                                       daemon-args)
                      :buffer nil
                      :stderr stderr-buf
                      :connection-type 'pipe
                      :noquery t))
               (state (list :proc proc
                            :stderr-buf stderr-buf
                            :dir dir
                            :ready ready)))
    (condition-case err
        (progn
          (let ((deadline (+ (float-time) timeout)))
            (while (and (not (file-exists-p ready))
                        (process-live-p proc)
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (unless (file-exists-p ready)
            (error "Fixture server did not become ready: %s"
                   (with-current-buffer stderr-buf (buffer-string))))
          (let* ((port (string-trim (with-temp-buffer
                                      (insert-file-contents ready)
                                      (buffer-string))))
                 (origin (concat "http://127.0.0.1:" port))
                 (base (concat origin prefix)))
            (plist-put (plist-put state :base base) :origin origin)))
      (error
       (webx-test-cdp--stop-fixture state)
       (signal (car err) (cdr err))))))

(cl-defun webx-test-cdp-call-with-fixture
    (body-fn &key root fixture setup-fn requires (prefix "")
             (env-prefix "WEBX_TEST") (daemon-prefix "webx-cdp") (timeout 15.0))
  "Start an owned `--fg-daemon' fixture server, launch CDP, and call BODY-FN.
BODY-FN receives `(TR BASE ORIGIN)'.  ROOT defaults to `default-directory'.
When SETUP-FN is a symbol, the fixture daemon loads FIXTURE (defaulting
to `(symbol-file SETUP-FN \\='defun)'), requires REQUIRES, calls SETUP-FN
with `<ENV-PREFIX>_DIRECTORY', and serves HTTP via
`webx-test-cdp-fixture-run'.  Otherwise FIXTURE must be provided and is
loaded directly with `-l'.
ENV-PREFIX names `<PREFIX>_DIRECTORY' and `<PREFIX>_READY' environment
variables passed to the fixture daemon.  BASE concatenates ORIGIN and
PREFIX.  TIMEOUT bounds readiness waiting in seconds."
  (require 'cdp)
  (let ((state nil)
        (tr nil))
    (unwind-protect
        (progn
          (setq state (webx-test-cdp--start-fixture
                       :root root
                       :fixture fixture
                       :setup-fn setup-fn
                       :requires requires
                       :prefix prefix
                       :env-prefix env-prefix
                       :daemon-prefix daemon-prefix
                       :timeout timeout))
          (setq tr (cdp-launch))
          (funcall body-fn tr (plist-get state :base) (plist-get state :origin)))
      (when tr
        (ignore-errors (cdp-close tr)))
      (webx-test-cdp--stop-fixture state))))

(defmacro webx-test-cdp-with-fixture (spec &rest body)
  "Run BODY against an owned fixture daemon and CDP browser session.
SPEC has the form `((TR BASE ORIGIN) [KEY VALUE]...)'; remaining keywords
are forwarded to `webx-test-cdp-call-with-fixture'."
  (declare (indent 1) (debug (sexp body)))
  (let ((vars (car spec))
        (args (cdr spec)))
    `(webx-test-cdp-call-with-fixture
      (lambda ,vars ,@body)
      ,@args)))

(defun webx-test-cdp--slugify-case-name (name)
  "Convert case NAME string into a lowercase hyphenated symbol slug."
  (let* ((lower (downcase (if (symbolp name) (symbol-name name) name)))
         (slug (replace-regexp-in-string "[^a-z0-9]+" "-" lower)))
    (replace-regexp-in-string "\\`-\\|-\\'" "" slug)))

(defun webx-test-cdp--normalize-suite-cases (cases-form)
  "Return literal `(NAME FN)' entries from macro argument CASES-FORM."
  (let ((cases (if (eq (car-safe cases-form) 'quote)
                   (cadr cases-form)
                 cases-form)))
    (unless (and (listp cases) cases)
      (error "Expected non-empty list of (NAME FN) pairs for :cases, got %S"
             cases-form))
    cases))

;;;###autoload
(defmacro webx-test-define-e2e-suite (suite-name &rest args)
  "Define one zero-padded `ert-deftest' per case over a shared CDP fixture.
SUITE-NAME is a symbol prefix for generated test and helper names.
ARGS accepts `:cases' (literal or quoted list of `(NAME FN)'), optional
`:reset-fn' called before each case with `(TR BASE ORIGIN)', and fixture
keywords forwarded to `webx-test-cdp--start-fixture' (`:root', `:fixture',
`:setup-fn', `:requires', `:prefix', `:env-prefix', `:daemon-prefix',
`:timeout').

Indices are zero-padded so ERT's lexicographic test execution preserves
the declared case order for stateful suites.  Both the `--fg-daemon'
fixture and global browser transport start lazily on the first test
executed and shut down via `kill-emacs-hook'."
  (declare (indent 1))
  (let* ((cases-form (plist-get args :cases))
         (reset-fn (plist-get args :reset-fn))
         (fixture-args (copy-sequence args)))
    (cl-remf fixture-args :cases)
    (cl-remf fixture-args :reset-fn)
    (let* ((cases (webx-test-cdp--normalize-suite-cases cases-form))
           (width (max 2 (length (number-to-string (length cases)))))
           (idx-fmt (format "%%0%dd" width))
           (prefix (symbol-name suite-name))
           (root-form (plist-get fixture-args :root))
           (state-var (intern (format "%s--fixture-state" prefix)))
           (cov-var (intern (format "%s--coverage-scripts" prefix)))
           (cleanup-fn (intern (format "%s--fixture-cleanup" prefix)))
           (ensure-fn (intern (format "%s--ensure-fixture" prefix)))
           (idx 0)
           (test-forms nil))
      (dolist (entry cases)
        (setq idx (1+ idx))
        (let* ((label (car entry))
               (fn (cadr entry))
               (slug (webx-test-cdp--slugify-case-name label))
               (test-sym (intern (format "%s-%s-%s"
                                         prefix (format idx-fmt idx) slug)))
               (doc (format "Run %s E2E case: %s." prefix label)))
          (push
           `(ert-deftest ,test-sym ()
              ,doc
              (skip-unless (webx-test-cdp-chrome-available-p))
              (let* ((tr (webx-test-require-browser))
                     (fix (,ensure-fn))
                     (cov-file (webx-test-cdp--env-coverage-file)))
                ,@(when reset-fn
                    `((funcall ,reset-fn
                               tr (plist-get fix :base)
                               (plist-get fix :origin))))
                (webx-test-cdp--run-case
                 #',fn tr (plist-get fix :base) (plist-get fix :origin)
                 (when cov-file
                   (lambda (scripts)
                     (push scripts ,cov-var))))))
           test-forms)))
      `(progn
         (defvar ,state-var nil
           ,(format "Shared fixture state for `%s' E2E suite." prefix))
         (defvar ,cov-var nil
           ,(format "Collected CDP coverage batches for `%s' E2E suite." prefix))
         (defun ,cleanup-fn ()
           ,(format "Stop the shared fixture daemon for `%s'." prefix)
           (let ((cov-file (webx-test-cdp--env-coverage-file))
                 (batches ,cov-var))
             (setq ,cov-var nil)
             (when (and cov-file batches)
               (ignore-errors
                 (webx-test-cdp--flush-coverage
                  (apply #'append (nreverse batches))
                  ,root-form cov-file nil t))))
           (let ((st ,state-var))
             (setq ,state-var nil)
             (when (plist-get st :proc)
               (webx-test-cdp--stop-fixture st))))
         (defun ,ensure-fn ()
           ,(format "Lazily start and return the shared fixture for `%s'."
                    prefix)
           (add-hook 'kill-emacs-hook #',cleanup-fn)
           (when-let* ((err (plist-get ,state-var :error)))
             (signal (car err) (cdr err)))
           (let ((proc (plist-get ,state-var :proc)))
             (if (and proc (process-live-p proc))
                 ,state-var
               (condition-case err
                   (setq ,state-var
                         (webx-test-cdp--start-fixture ,@fixture-args))
                 (error
                  (setq ,state-var (list :error err))
                  (signal (car err) (cdr err)))))))
         ,@(nreverse test-forms)))))

(defun webx-test-cdp-run-cases (label cases &rest args)
  "Run CASES against ARGS, calling `ert-fail' if any case signals an error.
LABEL identifies the suite in failure diagnostics.  Each entry in CASES is
`(NAME FN)' where FN is invoked with ARGS."
  (let ((failures nil))
    (dolist (entry cases)
      (condition-case err
          (progn
            (apply (cadr entry) args)
            (message "PASS %s" (car entry)))
        (error
         (message "FAIL %s: %S" (car entry) err)
         (push (cons (car entry) err) failures))))
    (when failures
      (ert-fail (format "%d/%d %s tests failed: %S"
                        (length failures) (length cases)
                        label (nreverse failures))))))

(provide 'webx-test-cdp)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-test-cdp.el ends here
