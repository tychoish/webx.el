;;; webx-build.el --- Elisp frontend build orchestration -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; This file is not part of GNU Emacs.

;;; Commentary:
;; Centralized Eliscript toolchain and bundle helpers owned by webx.
;; Consumers keep only `eliscript.json' and their `frontend/*.eli' sources;
;; prebuilt `assets/dist/' artifacts stay committed so runtime serving and
;; package installation never require Node or Bun.

;;; Code:

(require 'json)
(require 'subr-x)

(defconst webx-build--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing `webx-build.el' and shared frontend tooling.")

(defgroup webx-build nil
  "Elisp frontend build and bootstrap helpers for webx."
  :group 'webx)

(defcustom webx-build-bun-executable "bun"
  "Executable name or path for Bun, used only to rebuild Eliscript assets."
  :type 'string)

(defun webx-build--bun ()
  "Return the resolved Bun executable path, or signal a `user-error'."
  (or (executable-find webx-build-bun-executable)
      (user-error "Cannot find %S on PATH (needed only to rebuild .eli sources)"
                  webx-build-bun-executable)))

(defun webx-build--tool-path (name)
  "Return the path to shared CLI tool NAME under webx's `node_modules/.bin'."
  (expand-file-name (concat "node_modules/.bin/" name) webx-build--directory))

(defun webx-build--host-script (name)
  "Return the Eliscript host script NAME under `webx-build--directory'.
Invoking host scripts directly via Bun avoids the `#!/usr/bin/env node'
shebang on `.bin' wrappers in containers without Node.js."
  (expand-file-name (concat "node_modules/eliscript/bootstrap/host/" name)
                    webx-build--directory))

(defun webx-build--bundle-script ()
  "Return the path to webx's shared `scripts/bundle-dist.mjs'."
  (expand-file-name "scripts/bundle-dist.mjs" webx-build--directory))

(defun webx-build--run (directory program &rest args)
  "Run PROGRAM with ARGS in DIRECTORY, signaling an error on non-zero exit."
  (let* ((default-directory (file-name-as-directory (expand-file-name directory)))
         (buffer (generate-new-buffer " *webx-build*")))
    (unwind-protect
        (let ((exit (apply #'call-process program nil buffer nil args)))
          (unless (eql exit 0)
            (error "Command failed (%s): %s %s\n%s"
                   exit program (string-join args " ")
                   (with-current-buffer buffer (string-trim (buffer-string)))))
          (with-current-buffer buffer (buffer-string)))
      (kill-buffer buffer))))

(defun webx-build--ensure-config (directory)
  "Return the expanded `eliscript.json' path in DIRECTORY.
When absent and `frontend/*.eli' exists, synthesize a temporary config."
  (let ((config (expand-file-name "eliscript.json" directory)))
    (if (file-readable-p config)
        config
      (let* ((frontend-dir (expand-file-name "frontend" directory))
             (entries (and (file-directory-p frontend-dir)
                           (directory-files frontend-dir nil "\\.eli\\'"))))
        (unless entries
          (user-error "Missing Eliscript config and frontend/*.eli in: %s" directory))
        (let ((tmp (expand-file-name "eliscript-auto.json"
                                     (expand-file-name "assets/raw" directory))))
          (make-directory (file-name-directory tmp) t)
          (with-temp-file tmp
            (insert (json-encode
                     `((sourceRoot . "frontend")
                       (entries . ,(vconcat entries))
                       (outDir . "assets/raw")
                       (portableEntries . [])
                       (cache . :json-false)))))
          tmp)))))

;;;###autoload
(defun webx-build-bootstrap ()
  "Ensure webx's shared Eliscript toolchain is installed."
  (interactive)
  (let ((bun (webx-build--bun))
        (build-bin (webx-build--tool-path "eliscript-build"))
        (check-bin (webx-build--tool-path "eliscript-check")))
    (unless (and (file-executable-p build-bin)
                 (file-executable-p check-bin))
      (message "webx-build: installing shared Eliscript toolchain in %s"
               webx-build--directory)
      (webx-build--run webx-build--directory bun "install" "--frozen-lockfile"))
    t))

;;;###autoload
(defun webx-check-frontend (&optional directory)
  "Typecheck/lint Eliscript sources in DIRECTORY (default `default-directory')."
  (interactive "DFrontend project directory: ")
  (let* ((root (expand-file-name (or directory default-directory)))
         (config (webx-build--ensure-config root)))
    (webx-build-bootstrap)
    (let ((output (webx-build--run root (webx-build--bun)
                                   (webx-build--host-script "check-cli.mjs")
                                   "--config" config)))
      (when (called-interactively-p 'interactive)
        (message "%s" (string-trim output)))
      output)))

;;;###autoload
(defun webx-build-frontend (&optional directory)
  "Compile and bundle Eliscript sources in DIRECTORY into `assets/dist/'."
  (interactive "DFrontend project directory: ")
  (let* ((root (expand-file-name (or directory default-directory)))
         (config (webx-build--ensure-config root))
         (raw-dir (expand-file-name "assets/raw" root))
         (dist-dir (expand-file-name "assets/dist" root)))
    (webx-build-bootstrap)
    (webx-build--run root (webx-build--bun)
                     (webx-build--host-script "project-cli.mjs")
                     "--config" config)
    (let ((output (webx-build--run root (webx-build--bun)
                                   (webx-build--bundle-script)
                                   raw-dir dist-dir)))
      (when (called-interactively-p 'interactive)
        (message "%s" (string-trim output)))
      dist-dir)))

;;;###autoload
(defun webx-test-frontend (&optional directory)
  "Build and run Bun frontend unit tests in DIRECTORY."
  (interactive "DFrontend project directory: ")
  (let* ((root (expand-file-name (or directory default-directory)))
         (test-dir (expand-file-name "test/frontend" root)))
    (unless (file-directory-p test-dir)
      (user-error "Missing frontend test directory: %s" test-dir))
    (webx-build-frontend root)
    (let ((output (webx-build--run root (webx-build--bun) "test" "test/frontend")))
      (when (called-interactively-p 'interactive)
        (message "%s" (string-trim output)))
      output)))

(provide 'webx-build)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-build.el ends here