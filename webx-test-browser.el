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
;; serves everything from an ephemeral loopback `webx-server', launches
;; headless Chromium via `make-process', and collects structured JSON
;; results over token-authenticated HTTP POST.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'webx)
(require 'webx-build)
(require 'webx-server)

(defgroup webx-test-browser nil
  "Headless Chromium unit test runner for webx frontends."
  :group 'webx
  :prefix "webx-test-browser-")

(defcustom webx-test-browser-chrome-executable nil
  "Explicit path or name of a Chromium/Chrome executable.
When nil, searches PATH for `chromium', `chromium-browser', and
`google-chrome'."
  :type '(choice (const :tag "Auto-detect" nil)
                 (string :tag "Executable path or name"))
  :group 'webx-test-browser)

(defcustom webx-test-browser-chrome-flags
  '("--headless=new"
    "--disable-gpu"
    "--no-first-run"
    "--disable-background-networking"
    "--disable-component-update"
    "--disable-dev-shm-usage")
  "Base command-line flags passed to headless Chromium.
`--no-sandbox' is appended automatically when running as uid 0."
  :type '(repeat string)
  :group 'webx-test-browser)

(defcustom webx-test-browser-timeout 30
  "Default timeout in seconds for headless Chromium unit test runs."
  :type 'natnum
  :group 'webx-test-browser)

(defun webx-test-browser--find-chrome ()
  "Return the path to a Chromium executable, or signal `user-error'."
  (or (and webx-test-browser-chrome-executable
           (or (and (file-executable-p webx-test-browser-chrome-executable)
                    webx-test-browser-chrome-executable)
               (executable-find webx-test-browser-chrome-executable)))
      (executable-find "chromium")
      (executable-find "chromium-browser")
      (executable-find "google-chrome")
      (user-error
       "Cannot find Chromium executable (set `webx-test-browser-chrome-executable')")))

(defun webx-test-browser--generate-token ()
  "Return a per-run random hex token for authenticating POST callbacks."
  (secure-hash 'sha256
               (format "%d-%s-%d-%d"
                       (emacs-pid) (float-time) (random) (random))))

(defun webx-test-browser--chrome-args (profile-dir url)
  "Build Chromium command-line argument list for PROFILE-DIR and URL."
  (let ((flags (copy-sequence webx-test-browser-chrome-flags)))
    (when (and (zerop (user-uid))
               (not (member "--no-sandbox" flags)))
      (setq flags (append flags '("--no-sandbox"))))
    (append flags
            (list (concat "--user-data-dir=" (expand-file-name profile-dir))
                  url))))

(defun webx-test-browser--html-escape (str)
  "Escape STR for safe insertion in an HTML attribute value."
  (let ((out (or str "")))
    (setq out (replace-regexp-in-string "&" "&amp;" out t t))
    (setq out (replace-regexp-in-string "\"" "&quot;" out t t))
    (setq out (replace-regexp-in-string "<" "&lt;" out t t))
    (replace-regexp-in-string ">" "&gt;" out t t)))

(defun webx-test-browser--runner-html (token)
  "Return the minimal HTML document that boots the browser test harness.
Embeds TOKEN in a meta tag read by `test-harness.mjs'."
  (concat
   "<!doctype html>\n"
   "<html lang=\"en\"><head><meta charset=\"utf-8\">\n"
   "<meta name=\"webx-test-token\" content=\""
   (webx-test-browser--html-escape token)
   "\">\n"
   "<title>webx frontend tests</title>\n"
   "</head><body>\n"
   "<script type=\"module\" src=\"/__webx_test/test-harness.mjs\"></script>\n"
   "</body></html>\n"))

(defun webx-test-browser--valid-token-p (request expected)
  "Return non-nil when REQUEST supplies the EXPECTED test token header."
  (let ((actual (webx-request-header request "X-Webx-Test-Token")))
    (and (stringp expected)
         (not (string-empty-p expected))
         (stringp actual)
         (string= actual expected))))

(defun webx-test-browser--parse-json-body (request)
  "Parse the JSON body of REQUEST as a plist, or signal an error."
  (let* ((raw (or (webx-request-body request) ""))
         (text (if (multibyte-string-p raw)
                   raw
                 (decode-coding-string raw 'utf-8))))
    (when (string-empty-p (string-trim text))
      (error "Empty JSON request body"))
    (json-parse-string text
                       :object-type 'plist
                       :array-type 'list
                       :null-object nil
                       :false-object :json-false)))

(defun webx-test-browser--make-post-handler (token callback)
  "Return a POST handler validating TOKEN before calling CALLBACK."
  (lambda (request)
    (if (not (webx-test-browser--valid-token-p request token))
        (webx-error 403 "Invalid or missing X-Webx-Test-Token")
      (condition-case err
          (let ((payload (webx-test-browser--parse-json-body request)))
            (funcall callback payload)
            (webx-json '(:received t)))
        (error
         (webx-error 400 (error-message-string err)))))))

(defun webx-test-browser--make-routes (config)
  "Build `webx-server' route table for browser unit test runner CONFIG.
CONFIG is a plist with `:token', `:modules', `:shim-dir', `:dist-dir',
`:test-dist-dir', `:test-mjs-dir', `:on-done', and `:on-error'."
  (let ((token (plist-get config :token))
        (modules (plist-get config :modules))
        (shim-dir (plist-get config :shim-dir))
        (dist-dir (plist-get config :dist-dir))
        (test-dist-dir (plist-get config :test-dist-dir))
        (test-mjs-dir (plist-get config :test-mjs-dir))
        (on-done (plist-get config :on-done))
        (on-error (plist-get config :on-error)))
    (append
     (list
      (webx-route 'GET "/"
                  (lambda (_req)
                    (webx-html (webx-test-browser--runner-html token))))
      (webx-route 'GET "/__webx_test/manifest.json"
                  (lambda (_req)
                    (webx-json (list :modules (vconcat modules)))))
      (webx-route 'POST "/__webx_test/done"
                  (webx-test-browser--make-post-handler token on-done))
      (webx-route 'POST "/__webx_test/error"
                  (webx-test-browser--make-post-handler token on-error))
      (webx-route 'GET "/__webx_test/*path"
                  (webx-static-handler shim-dir :cache-control "no-store")))
     (when (and dist-dir (file-directory-p dist-dir))
       (list (webx-route 'GET "/assets/dist/*path"
                         (webx-static-handler dist-dir :cache-control "no-store"))))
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

(defun webx-test-browser--stop-process (proc)
  "Terminate Chromium process PROC cleanly, escalating to SIGKILL if needed."
  (when (and (processp proc) (process-live-p proc))
    (ignore-errors (signal-process proc 'SIGTERM))
    (let ((deadline (+ (float-time) 2.0)))
      (while (and (process-live-p proc) (< (float-time) deadline))
        (accept-process-output proc 0.05)))
    (when (process-live-p proc)
      (ignore-errors (signal-process proc 'SIGKILL))
      (ignore-errors (delete-process proc)))))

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

(defun webx-test-browser--run-session (config timeout-seconds chrome)
  "Run one browser test session with CONFIG, TIMEOUT-SECONDS, and CHROME.
Returns a plist `(:status done|error|exit|timeout :payload VAL :stderr STR)'."
  (let* ((profile-dir (make-temp-file "webx-test-profile-" t))
         (stderr-buf (generate-new-buffer " *webx-test-chrome*"))
         (state nil)
         (payload nil)
         (server nil)
         (proc nil)
         (routes (webx-test-browser--make-routes
                  (append
                   config
                   (list :on-done (lambda (data)
                                    (unless state
                                      (setq state 'done payload data)))
                         :on-error (lambda (data)
                                     (unless state
                                       (setq state 'error payload data))))))))
    (unwind-protect
        (progn
          (setq server (webx-server-start :host "127.0.0.1"
                                          :port 0
                                          :routes routes))
          (let* ((port (webx-server-port server))
                 (url (format "http://127.0.0.1:%d/" port))
                 (args (webx-test-browser--chrome-args profile-dir url))
                 (deadline (+ (float-time) timeout-seconds)))
            (setq proc (make-process
                        :name "webx-test-chromium"
                        :command (cons chrome args)
                        :buffer nil
                        :stderr stderr-buf
                        :connection-type 'pipe
                        :noquery t))
            (while (and (not state)
                        (process-live-p proc)
                        (< (float-time) deadline))
              (accept-process-output nil 0.05))
            (cond
             (state
              (list :status state
                    :payload payload
                    :stderr (with-current-buffer stderr-buf (buffer-string))))
             ((not (process-live-p proc))
              (list :status 'exit
                    :payload (process-exit-status proc)
                    :stderr (with-current-buffer stderr-buf (buffer-string))))
             (t
              (list :status 'timeout
                    :payload timeout-seconds
                    :stderr (with-current-buffer stderr-buf (buffer-string)))))))
      (webx-test-browser--stop-process proc)
      (when server
        (ignore-errors (webx-server-stop server)))
      (when (buffer-live-p stderr-buf)
        (kill-buffer stderr-buf))
      (webx-test-browser--remove-dir profile-dir))))

(defun webx-test-browser--display-report (report)
  "Display REPORT in `*webx-test-browser*' buffer when run interactively."
  (let ((buf (get-buffer-create "*webx-test-browser*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert report "\n")
        (goto-char (point-min))))
    (display-buffer buf)))

;;;###autoload
(defun webx-test-frontend-browser (&optional directory timeout-seconds skip-build)
  "Run frontend unit tests in DIRECTORY inside headless Chromium.
Compiles browser test shims on demand, stages browser-rewritten test copies
without mutating `assets/test-dist/', serves them via an ephemeral loopback
`webx-server', and reports results.  Requires only Emacs and Chromium (no
Node.js or Playwright).  TIMEOUT-SECONDS defaults to
`webx-test-browser-timeout'.  Skips rebuilding `assets/dist/' when
SKIP-BUILD is non-nil."
  (interactive (list (read-directory-name "Frontend project directory: ")
                     nil
                     current-prefix-arg))
  (let* ((root (expand-file-name (or directory default-directory)))
         (timeout (or timeout-seconds webx-test-browser-timeout))
         (chrome (webx-test-browser--find-chrome))
         (shim-dir (make-temp-file "webx-test-shims-" t))
         (stage-dir (make-temp-file "webx-test-stage-" t))
         (token (webx-test-browser--generate-token)))
    (unwind-protect
        (let* ((staged (webx-build-stage-browser-tests root stage-dir skip-build))
               (modules (plist-get staged :modules)))
          (unless modules
            (error "No browser test modules staged for %s" root))
          (webx-build-browser-test-shims shim-dir)
          (let* ((outcome (webx-test-browser--run-session
                           (list :token token
                                 :modules modules
                                 :shim-dir shim-dir
                                 :dist-dir (plist-get staged :dist-dir)
                                 :test-dist-dir (plist-get staged :test-dist-dir)
                                 :test-mjs-dir (plist-get staged :test-mjs-dir))
                           timeout chrome))
                 (status (plist-get outcome :status))
                 (payload (plist-get outcome :payload))
                 (stderr (string-trim (or (plist-get outcome :stderr) ""))))
            (pcase status
              ('done
               (let ((report (webx-test-browser--format-report payload))
                     (total (or (plist-get payload :total) 0))
                     (failed (or (plist-get payload :failed) 0))
                     (ok (eq (plist-get payload :ok) t)))
                 (when (called-interactively-p 'interactive)
                   (webx-test-browser--display-report report)
                   (message "%s" (car (last (split-string report "\n")))))
                 (when (<= total 0)
                   (error "Browser test run collected zero tests\n%s" report))
                 (when (or (not ok) (> failed 0))
                   (error "%s" report))
                 report))
              ('error
               (let ((msg (webx-test-browser--format-fatal payload)))
                 (when (called-interactively-p 'interactive)
                   (webx-test-browser--display-report msg))
                 (error "%s" msg)))
              ('exit
               (error "Chromium exited unexpectedly (%s) before reporting results%s"
                      payload
                      (if (string-empty-p stderr) "" (concat "\n" stderr))))
              ('timeout
               (error "Browser tests timed out after %ss%s"
                      payload
                      (if (string-empty-p stderr) "" (concat "\n" stderr))))
              (_
               (error "Unexpected browser test outcome: %S" outcome)))))
      (webx-test-browser--remove-dir stage-dir)
      (webx-test-browser--remove-dir shim-dir))))

(provide 'webx-test-browser)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-test-browser.el ends here
