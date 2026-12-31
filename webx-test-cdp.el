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
(declare-function webx-apps-start "webx-apps" (&rest args))
(declare-function webx-server-port "webx-server" (server))
(defvar webx-apps--server)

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
When SETUP-FN is a symbol, resolves SCRIPT from FIXTURE or `symbol-file'
and passes an `--eval' invocation of `webx-test-cdp-fixture-run'."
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
  (pcase-let* ((project-root (expand-file-name (or root default-directory)))
               (`(,_fixture-script ,extra-libs ,daemon-args)
                (webx-test-cdp--fixture-daemon-spec
                 project-root fixture setup-fn requires env-prefix))
               (dir (make-temp-file (concat daemon-prefix "-") t))
               (ready (concat dir "-ready"))
               (daemon-name (format "%s-%d-%d" daemon-prefix (emacs-pid) (random 1000000)))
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
               (tr nil))
    (unwind-protect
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
            (setq tr (cdp-launch))
            (funcall body-fn tr base origin)))
      (when tr
        (ignore-errors (cdp-close tr)))
      (when (process-live-p proc)
        (ignore-errors (signal-process proc 'SIGTERM))
        (let ((dl (+ (float-time) 2.0)))
          (while (and (process-live-p proc) (< (float-time) dl))
            (accept-process-output proc 0.05)))
        (when (process-live-p proc)
          (ignore-errors (delete-process proc))))
      (when (buffer-live-p stderr-buf)
        (kill-buffer stderr-buf))
      (when (file-exists-p ready)
        (ignore-errors (delete-file ready)))
      (when (file-directory-p dir)
        (ignore-errors (delete-directory dir t))))))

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
