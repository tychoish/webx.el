;;; webx-build.el --- Pure-Elisp frontend build orchestration -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; This file is not part of GNU Emacs.

;;; Commentary:
;; Centralized Eliscript toolchain and browser-ESM staging owned by webx.
;; Consumers keep only `eliscript.json' and their `frontend/*.eli' sources.
;; Building and core static checking run entirely in Emacs Lisp via
;; Eliscript's seed compiler and `webx-build--stage-dist', requiring neither
;; Bun nor Node.js.  External validation (optional `.eli' lint rules,
;; `node --test' frontend unit tests, and Playwright E2E) lives in separate
;; helpers invoked explicitly.

;;; Code:

(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)

(defconst webx-build--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing `webx-build.el' and shared frontend tooling.")

(defgroup webx-build nil
  "Pure-Elisp frontend build and bootstrap helpers for webx."
  :group 'webx)

(defcustom webx-build-backend 'seed
  "Compiler backend used by `webx-build-frontend' and `webx-check-frontend'.
`seed' uses Eliscript's pure-Emacs compiler (`eliscript-project-cli.el').
`node' is an optional fallback that invokes Stage 3 host CLIs via Node.js."
  :type '(choice (const :tag "Pure-Emacs seed compiler" seed)
                 (const :tag "Optional Node.js Stage 3 CLI" node)))

(defcustom webx-build-node-executable "node"
  "Executable name or path for Node.js, used only by optional test/lint tasks."
  :type 'string)

(defcustom webx-build-eliscript-version "0.1.6"
  "Pinned Eliscript version used when bootstrapping the cached compiler."
  :type 'string)

(defcustom webx-build-eliscript-directory nil
  "Optional explicit path to an Eliscript checkout containing `compiler/'."
  :type '(choice (const :tag "Auto-detect" nil)
                 (directory :tag "Eliscript directory")))

(defcustom webx-build-cache-directory
  (expand-file-name "webx-eliscript"
                    (or (getenv "XDG_CACHE_HOME")
                        (expand-file-name ".cache" (or (getenv "HOME") "~"))))
  "Directory where bootstrapped Eliscript compiler/runtime archives are cached."
  :type 'directory)

(defcustom webx-build-stamp-directory nil
  "Optional directory storing frontend build stamp files.
Injected by instance state managers such as `sprite-state-mappings'.
When nil, defaults to a `stamps/' subdirectory of `webx-build-cache-directory'."
  :type '(choice (const :tag "Cache directory stamps/" nil)
                 (directory :tag "Stamp directory")))

(defcustom webx-build-eliscript-tarball-url
  "https://registry.npmjs.org/eliscript/-/eliscript-0.1.6.tgz"
  "URL for the pinned Eliscript release tarball used by `webx-build-bootstrap'."
  :type 'string)

(defcustom webx-build-eliscript-tarball-integrity
  "sha512-pOuA5bhvpyHOBdEAsWU68GczwXHZBnT/mJEJUHqkQgUXPTtxmf0T8iap/7acTEgFs1zyrBzQ0DvO69Kc1cCd8A=="
  "Expected digest for `webx-build-eliscript-tarball-url'.
Accepts an npm SRI string (\"sha512-<base64>\" or \"sha256-<base64>\")
or a hex-encoded SHA-256 string."
  :type 'string)

(defconst webx-build--bare-runtime-regexp
  "\\([\"']\\)eliscript/runtime/\\([^\"']+\\)\\1"
  "Regexp matching bare `eliscript/runtime/...' ESM specifiers.")

(defconst webx-build--any-bare-eliscript-regexp
  "\\(?:\\b\\(?:import\\|export\\)\\b[^;\"']*?\\bfrom\\s-+\\|\\bimport\\s-*(\\|\\bimport\\s-+\\)\\([\"']eliscript/[^\"']+[\"']\\)"
  "Regexp matching any remaining bare `eliscript/...' ESM import specifier.")

(defconst webx-build--relative-import-regexp
  "\\(?:\\b\\(?:import\\|export\\)\\b[^;\"']*?\\bfrom\\s-+\\|\\bimport\\s-*(\\|\\bimport\\s-+\\)[\"']\\(\\.[^\"']+\\)[\"']"
  "Regexp matching relative ESM import/re-export specifiers.")

(defconst webx-build--node-specifier-regexp
  "\\(\\(?:\\bfrom\\s-+\\|\\bimport\\s-*(\\s-*\\|\\bimport\\s-+\\)\\([\"']\\)\\)\\(node:test\\|node:assert/strict\\|webx:test-helper\\)\\2"
  "Regexp matching `node:test', `node:assert/strict', and `webx:test-helper'.")

(defun webx-build--emacs-executable ()
  "Return the path to the running Emacs binary."
  (expand-file-name invocation-name invocation-directory))

(defun webx-build--node ()
  "Return the resolved Node.js executable path, or signal a `user-error'."
  (or (executable-find webx-build-node-executable)
      (user-error "Cannot find %S on PATH (needed only for external test/lint tasks)"
                  webx-build-node-executable)))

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

(defun webx-build--eliscript-root-p (dir)
  "Return non-nil when DIR holds Eliscript's seed compiler CLI."
  (and dir
       (file-readable-p
        (expand-file-name "compiler/eliscript-project-cli.el" dir))))

(defun webx-build--cached-eliscript-directory ()
  "Return the versioned cache directory for `webx-build-eliscript-version'."
  (expand-file-name webx-build-eliscript-version webx-build-cache-directory))

(defun webx-build--locate-on-load-path ()
  "Locate an Eliscript compiler root from `load-path', or return nil."
  (when-let* ((cli (locate-library "eliscript-project-cli")))
    (let* ((compiler-dir (directory-file-name (file-name-directory cli)))
           (parent (directory-file-name (file-name-directory compiler-dir))))
      (cond
       ((webx-build--eliscript-root-p parent) parent)
       ((webx-build--eliscript-root-p compiler-dir) compiler-dir)))))

(defun webx-build--eliscript-root ()
  "Return the resolved Eliscript toolchain directory, or nil if unavailable."
  (let ((candidates
         (list webx-build-eliscript-directory
               (webx-build--locate-on-load-path)
               (expand-file-name "node_modules/eliscript" webx-build--directory)
               (webx-build--cached-eliscript-directory))))
    (seq-find #'webx-build--eliscript-root-p candidates)))

(defun webx-build--compute-digest (raw-bytes expected)
  "Compute digest of unibyte RAW-BYTES matching EXPECTED's format."
  (cond
   ((string-prefix-p "sha512-" expected)
    (concat "sha512-"
            (base64-encode-string
             (secure-hash 'sha512 raw-bytes nil nil t) t)))
   ((string-prefix-p "sha256-" expected)
    (concat "sha256-"
            (base64-encode-string
             (secure-hash 'sha256 raw-bytes nil nil t) t)))
   (t (secure-hash 'sha256 raw-bytes))))

(defun webx-build--verify-digest (file expected)
  "Signal an error unless FILE matches digest string EXPECTED."
  (unless (and expected (not (string-empty-p expected)))
    (error "Refusing to extract unverified Eliscript archive: missing integrity digest"))
  (let* ((raw-bytes
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            (buffer-string)))
         (actual (webx-build--compute-digest raw-bytes expected)))
    (unless (string= actual expected)
      (error "Eliscript archive integrity mismatch: expected %s, got %s"
             expected actual))))

(defun webx-build--extract-archive (archive target-dir)
  "Extract compiler, runtime, and license files from ARCHIVE into TARGET-DIR."
  (let* ((parent (file-name-directory (directory-file-name target-dir)))
         (staging (make-temp-file "webx-eliscript-stage-" t))
         (tar (or (executable-find "tar")
                  (user-error "Cannot find `tar' on PATH to extract Eliscript archive"))))
    (unwind-protect
        (progn
          (webx-build--run staging tar "-xzf" archive "--strip-components=1"
                           "package/compiler"
                           "package/runtime"
                           "package/COPYING.RUNTIME"
                           "package/LICENSE")
          (unless (webx-build--eliscript-root-p staging)
            (error "Extracted Eliscript archive lacks compiler/eliscript-project-cli.el"))
          (make-directory parent t)
          (when (file-exists-p target-dir)
            (delete-directory target-dir t))
          (rename-file staging target-dir))
      (when (file-exists-p staging)
        (delete-directory staging t)))))

;;;###autoload
(defun webx-build-bootstrap (&optional force)
  "Ensure Eliscript's seed compiler and runtime are available locally.
Returns the resolved Eliscript root directory.  When FORCE is non-nil or no
local checkout is found, download and verify the pinned archive into
`webx-build-cache-directory'."
  (interactive "P")
  (or (and (not force) (webx-build--eliscript-root))
      (let* ((url webx-build-eliscript-tarball-url)
             (integrity webx-build-eliscript-tarball-integrity)
             (target (webx-build--cached-eliscript-directory))
             (archive (make-temp-file "webx-eliscript-" nil ".tgz")))
        (unless (and url (not (string-empty-p url)))
          (user-error "Eliscript compiler not found; set `webx-build-eliscript-directory' or install `eliscript-compiler'"))
        (unwind-protect
            (progn
              (message "webx-build: downloading Eliscript %s to %s"
                       webx-build-eliscript-version target)
              (url-copy-file url archive t)
              (webx-build--verify-digest archive integrity)
              (webx-build--extract-archive archive target)
              target)
          (when (file-exists-p archive)
            (delete-file archive))))))

(defun webx-build--host-script (name)
  "Return the Eliscript Node host script NAME under the resolved root."
  (let ((root (or (webx-build--eliscript-root)
                  (user-error "Cannot locate Eliscript host script %s" name))))
    (expand-file-name (concat "bootstrap/host/" name) root)))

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

(defun webx-build--normalize-rel (rel)
  "Validate relative path REL does not escape its root directory."
  (when (file-name-absolute-p rel)
    (error "Refusing absolute runtime import: %s" rel))
  (let ((parts nil))
    (dolist (segment (split-string rel "/" t))
      (cond
       ((string= segment "."))
       ((string= segment "..")
        (unless parts
          (error "Runtime import escapes runtime directory: %s" rel))
        (pop parts))
       (t (push segment parts))))
    (string-join (nreverse parts) "/")))

(defun webx-build--relative-specifier (from-rel to-rel prefix)
  "Return a relative ESM specifier from FROM-REL to TO-REL under PREFIX.
FROM-REL is nil for top-level entry modules in `dist-dir'; otherwise it is a
path relative to `dist-dir/runtime/'."
  (if (null from-rel)
      (concat prefix to-rel)
    (let* ((from-dir (or (file-name-directory from-rel) ""))
           (rel (file-relative-name to-rel (if (string-empty-p from-dir) "." from-dir))))
      (if (or (string-prefix-p "./" rel) (string-prefix-p "../" rel))
          rel
        (concat "./" rel)))))

(defun webx-build--rewrite-and-collect (file from-rel)
  "Rewrite bare `eliscript/runtime/' imports in FILE and return referenced deps.
FROM-REL is nil for entry modules in `dist-dir', or the runtime-relative path
for modules under `dist-dir/runtime/'.  Preserves line counts for source maps."
  (let ((deps nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (re-search-forward webx-build--bare-runtime-regexp nil t)
        (let* ((quote-ch (match-string 1))
               (raw-dep (match-string 2))
               (dep (webx-build--normalize-rel raw-dep))
               (spec (webx-build--relative-specifier from-rel dep "./runtime/")))
          (replace-match (concat quote-ch spec quote-ch) t t)
          (push dep deps)))
      (when from-rel
        (goto-char (point-min))
        (while (re-search-forward webx-build--relative-import-regexp nil t)
          (let* ((raw-rel (match-string 1))
                 (base-dir (or (file-name-directory from-rel) ""))
                 (joined (concat base-dir raw-rel))
                 (dep (webx-build--normalize-rel joined)))
            (push dep deps))))
      (goto-char (point-min))
      (when (re-search-forward webx-build--any-bare-eliscript-regexp nil t)
        (error "Unresolved bare Eliscript specifier %s in %s"
               (match-string 1) file))
      (write-region (point-min) (point-max) file nil 'silent))
    (nreverse deps)))

(defun webx-build--compile-seed-eval (root eliscript-root form)
  "Run Eliscript seed compiler FORM in a clean batch Emacs subprocess.
ROOT is the working directory and ELISCRIPT-ROOT holds `compiler/'."
  (let ((compiler-dir (expand-file-name "compiler" eliscript-root)))
    (webx-build--run root (webx-build--emacs-executable)
                     "--batch" "-Q" "-L" compiler-dir
                     "--eval" "(setq load-prefer-newer t)"
                     "--eval" (prin1-to-string form))))

(defun webx-build--ensure-runtime-file (rel runtime-dir eliscript-root)
  "Return the path to runtime module REL under RUNTIME-DIR.
If the `.mjs' file is absent and its `.eli' source exists in ELISCRIPT-ROOT,
compile it with the seed compiler."
  (let ((src (expand-file-name rel runtime-dir)))
    (cond
     ((file-readable-p src) src)
     ((and eliscript-root (string-suffix-p ".mjs" rel))
      (let* ((eli-rel (concat (string-remove-suffix ".mjs" rel) ".eli"))
             (eli-src (expand-file-name eli-rel runtime-dir)))
        (unless (file-readable-p eli-src)
          (error "Missing Eliscript runtime module %s (checked %s)" rel runtime-dir))
        (webx-build--compile-seed-eval
         eliscript-root eliscript-root
         `(progn
            (require 'eliscript-project)
            (eliscript-project-execute
             (eliscript-project-request-create
              :entries (list ,eli-src)
              :root ,runtime-dir
              :out-dir ,runtime-dir
              :use-cache nil))))
        (unless (file-readable-p src)
          (error "Seed compiler did not produce expected runtime module %s" src))
        src))
     (t (error "Missing Eliscript runtime module %s (checked %s)" rel runtime-dir)))))

(defun webx-build--stage-dist (raw-dir dist-dir runtime-dir &optional eliscript-root)
  "Stage compiled ESM modules from RAW-DIR into DIST-DIR.
Rewrites bare `eliscript/runtime/' imports to relative specifiers in place
\(preserving line counts for Source Map v3) and copies each transitively
referenced runtime module from RUNTIME-DIR once into DIST-DIR/runtime/.
Copies COPYING.RUNTIME from ELISCRIPT-ROOT when present."
  (let* ((raw (expand-file-name raw-dir))
         (dist (expand-file-name dist-dir))
         (rt-src (expand-file-name runtime-dir))
         (rt-dist (expand-file-name "runtime" dist)))
    (unless (file-directory-p raw)
      (error "Missing Eliscript output directory: %s" raw))
    (let ((entries (directory-files raw nil "\\.mjs\\'")))
      (unless entries
        (error "No .mjs entrypoints found in %s" raw))
      (make-directory dist t)
      (when (file-exists-p rt-dist)
        (delete-directory rt-dist t))
      (let ((queue nil)
            (visited (make-hash-table :test #'equal))
            (runtime-count 0))
        (dolist (name entries)
          (let ((src (expand-file-name name raw))
                (dst (expand-file-name name dist))
                (map-src (expand-file-name (concat name ".map") raw))
                (map-dst (expand-file-name (concat name ".map") dist)))
            (copy-file src dst t)
            (when (file-readable-p map-src)
              (copy-file map-src map-dst t))
            (dolist (dep (webx-build--rewrite-and-collect dst nil))
              (unless (map-elt visited dep)
                (setq queue (nconc queue (list dep)))))))
        (while queue
          (let ((rel (pop queue)))
            (unless (map-elt visited rel)
              (setf (map-elt visited rel) t)
              (let* ((src (webx-build--ensure-runtime-file rel rt-src eliscript-root))
                     (dst (expand-file-name rel rt-dist))
                     (map-src (concat src ".map"))
                     (map-dst (concat dst ".map")))
                (make-directory (file-name-directory dst) t)
                (copy-file src dst t)
                (when (file-readable-p map-src)
                  (copy-file map-src map-dst t))
                (setq runtime-count (1+ runtime-count))
                (dolist (dep (webx-build--rewrite-and-collect dst rel))
                  (unless (map-elt visited dep)
                    (setq queue (nconc queue (list dep)))))))))
        (when (and eliscript-root (> runtime-count 0))
          (let ((copying (expand-file-name "COPYING.RUNTIME" eliscript-root)))
            (when (file-readable-p copying)
              (make-directory rt-dist t)
              (copy-file copying (expand-file-name "COPYING.RUNTIME" rt-dist) t))))
        (list :modules (length entries)
              :runtime-files runtime-count
              :dist-dir dist)))))

(defun webx-build--compile-seed (root config out-dir eliscript-root)
  "Compile project CONFIG in ROOT into OUT-DIR using Eliscript's seed compiler."
  (webx-build--compile-seed-eval
   root eliscript-root
   `(progn
      (require 'eliscript-project)
      (let ((request (eliscript-project-read-configuration ,config)))
        (setf (eliscript-project-request-out-dir request) ,out-dir)
        (setf (eliscript-project-request-use-cache request) nil)
        (let ((result (eliscript-project-execute request)))
          (princ (mapconcat #'identity
                            (eliscript-project-build-result-entry-outputs result)
                            "\n"))
          (princ "\n"))))))

(defun webx-build--compile-node (root config out-dir)
  "Compile project CONFIG in ROOT into OUT-DIR using the optional Node CLI."
  (webx-build--run root (webx-build--node)
                   (webx-build--host-script "project-cli.mjs")
                   "--config" config
                   "--out-dir" out-dir
                   "--no-cache"))

(defun webx-build--check-with-backend (root config eli-root)
  "Run core static checks for CONFIG in ROOT using `webx-build-backend'."
  (pcase webx-build-backend
    ('seed
     (let ((tmp (make-temp-file "webx-check-" t)))
       (unwind-protect
           (webx-build--compile-seed root config tmp eli-root)
         (when (file-exists-p tmp)
           (delete-directory tmp t)))))
    ('node
     (webx-build--run root (webx-build--node)
                      (webx-build--host-script "check-cli.mjs")
                      "--config" config))
    (_ (user-error "Unsupported `webx-build-backend': %S"
                   webx-build-backend))))

;;;###autoload
(defun webx-check-frontend (&optional directory)
  "Run Eliscript core static analysis in DIRECTORY (default `default-directory').
Uses the pure-Emacs seed compiler into a temporary directory unless
`webx-build-backend' is `node'.  Does not require JS linting."
  (interactive "DFrontend project directory: ")
  (let* ((root (expand-file-name (or directory default-directory)))
         (config (webx-build--ensure-config root))
         (eli-root (webx-build-bootstrap))
         (output (webx-build--check-with-backend root config eli-root)))
    (when (called-interactively-p 'interactive)
      (message "%s" (string-trim output)))
    output))

(defun webx-build--lint-seed (root config eli-root strict)
  "Lint project CONFIG in ROOT using `eliscript-analyzer' via ELI-ROOT.
When STRICT is non-nil, exit non-zero on any lint diagnostic."
  (webx-build--compile-seed-eval
   root eli-root
   `(progn
      (require 'eliscript-project)
      (require 'eliscript-reader)
      (require 'eliscript-expander)
      (require 'eliscript-analyzer)
      (require 'eliscript-diagnostic)
      (let* ((request (eliscript-project-read-configuration ,config))
             (entries (eliscript-project-request-entries request))
             (total 0))
        (dolist (entry entries)
          (let* ((forms (eliscript-read-located-file entry))
                 (expanded (eliscript-expand-module forms entry))
                 (diags (eliscript-lint-module expanded entry)))
            (dolist (diag diags)
              (setq total (1+ total))
              (princ (format "%s [%s %s]\n"
                             (eliscript-diagnostic-render diag)
                             (eliscript-diagnostic-severity diag)
                             (eliscript-diagnostic-code diag))))))
        (princ (format "Linted %d module(s) (%d diagnostic(s)).\n"
                       (length entries) total))
        (when (and ,strict (> total 0))
          (kill-emacs 1))))))

;;;###autoload
(defun webx-lint-frontend (&optional directory strict)
  "Run Eliscript `.eli' lint rules in DIRECTORY via `eliscript-analyzer'.
Runs purely in Emacs Lisp using the bootstrapped seed compiler (no Node.js
or `node_modules' required).  When STRICT is non-nil, signal an error if any
lint diagnostic is reported."
  (interactive (list (read-directory-name "Frontend project directory: ")
                     current-prefix-arg))
  (let* ((root (expand-file-name (or directory default-directory)))
         (config (webx-build--ensure-config root))
         (eli-root (webx-build-bootstrap))
         (output (webx-build--lint-seed root config eli-root strict)))
    (when (called-interactively-p 'interactive)
      (message "%s" (string-trim output)))
    output))

(defun webx-build--stamp-directory ()
  "Return the directory used to store `.build-stamp' files.
Uses `webx-build-stamp-directory' when configured, otherwise `stamps/'
under `webx-build-cache-directory'."
  (if webx-build-stamp-directory
      (expand-file-name webx-build-stamp-directory)
    (expand-file-name "stamps" webx-build-cache-directory)))

(defun webx-build--canonical-root (directory)
  "Return canonical, slash-free absolute path for DIRECTORY."
  (directory-file-name (file-truename (expand-file-name directory))))

(defun webx-build-stamp-file (&optional directory)
  "Return the build stamp file path for DIRECTORY (default `default-directory').
Stamps live outside `assets/dist/' (in `webx-build-stamp-directory' or
`webx-build-cache-directory') so packaged or read-only ELPA directories
are never written to."
  (let* ((canonical (webx-build--canonical-root (or directory default-directory)))
         (raw-name (or (file-name-nondirectory canonical) "app"))
         (slug (replace-regexp-in-string "[^A-Za-z0-9._-]+" "-" raw-name))
         (hash (substring (secure-hash 'sha256 canonical) 0 12)))
    (expand-file-name (format "%s-%s.build-stamp" slug hash)
                      (webx-build--stamp-directory))))

(defun webx-build--read-config (root)
  "Read `eliscript.json' in ROOT as an alist, or return nil if absent."
  (let ((config (expand-file-name "eliscript.json" root)))
    (when (file-readable-p config)
      (with-temp-buffer
        (insert-file-contents config)
        (json-parse-string (buffer-string)
                           :object-type 'alist
                           :array-type 'list
                           :null-object nil
                           :false-object nil)))))

(defun webx-build--expected-outputs (config dist-dir)
  "Return expected output `.mjs' paths in DIST-DIR for project CONFIG."
  (let ((entries (alist-get 'entries config)))
    (seq-map (lambda (entry)
               (let ((base (if (string-suffix-p ".eli" entry)
                               (concat (string-remove-suffix ".eli" entry) ".mjs")
                             entry)))
                 (expand-file-name base dist-dir)))
             entries)))

(defun webx-build--source-files (root config)
  "Return sorted list of source files affecting the build in ROOT for CONFIG."
  (let* ((config-file (expand-file-name "eliscript.json" root))
         (src-rel (or (alist-get 'sourceRoot config) "frontend"))
         (src-dir (expand-file-name src-rel root))
         (eli-files (when (file-directory-p src-dir)
                      (directory-files-recursively src-dir "\\.eli\\'")))
         (all (if (file-readable-p config-file)
                  (cons config-file eli-files)
                eli-files)))
    (seq-sort-by (lambda (f) (file-relative-name f root)) #'string< all)))

(defun webx-build--fingerprint (root config)
  "Compute deterministic build fingerprint plist for ROOT and CONFIG."
  (let* ((canonical (webx-build--canonical-root root))
         (sources (webx-build--source-files root config))
         (entries (alist-get 'entries config))
         (manifest
          (mapconcat
           (lambda (file)
             (let* ((rel (file-relative-name file root))
                    (bytes (with-temp-buffer
                             (set-buffer-multibyte nil)
                             (insert-file-contents-literally file)
                             (buffer-string)))
                    (hash (secure-hash 'sha256 bytes)))
               (format "%s\0%s\n" rel hash)))
           sources
           ""))
         (payload (format "v1\neliscript=%s\nbackend=%s\n%s"
                          webx-build-eliscript-version
                          webx-build-backend
                          manifest)))
    (list :version 1
          :root canonical
          :eliscript-version webx-build-eliscript-version
          :backend webx-build-backend
          :entries entries
          :digest (secure-hash 'sha256 payload)
          :built-at (format-time-string "%Y-%m-%dT%H:%M:%SZ" nil t))))

(defun webx-build--write-stamp (root)
  "Write the build stamp for ROOT into `webx-build-stamp-file' and return it."
  (let* ((config (webx-build--read-config root))
         (stamp-file (webx-build-stamp-file root)))
    (when config
      (let ((fp (webx-build--fingerprint root config)))
        (make-directory (file-name-directory stamp-file) t)
        (with-temp-file stamp-file
          (prin1 fp (current-buffer))
          (insert "\n"))
        stamp-file))))

(defun webx-build--read-stamp (root)
  "Read build stamp plist for ROOT, or return nil if missing or malformed."
  (let ((stamp-file (webx-build-stamp-file root)))
    (when (file-readable-p stamp-file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents stamp-file)
            (let ((data (read (current-buffer))))
              (when (and (listp data) (plist-get data :digest))
                data)))
        (error nil)))))

(defun webx-build--oldest-mtime (files)
  "Return the oldest modification time among FILES, or nil if empty."
  (let ((oldest nil))
    (dolist (file files oldest)
      (let ((mtime (file-attribute-modification-time (file-attributes file))))
        (when (or (null oldest) (time-less-p mtime oldest))
          (setq oldest mtime))))))

(defun webx-build--newest-source (files)
  "Return (FILE . MTIME) for the newest file among FILES, or nil if empty."
  (let ((best nil))
    (dolist (file files best)
      (let ((mtime (file-attribute-modification-time (file-attributes file))))
        (when (or (null best) (time-less-p (cdr best) mtime))
          (setq best (cons file mtime)))))))

;;;###autoload
(defun webx-build-check-staleness (&optional directory dist-dir)
  "Return a plist describing stale frontend assets in DIRECTORY, or nil.
DIST-DIR defaults to `assets/dist/' under DIRECTORY.  Returns nil when
DIRECTORY has no `eliscript.json' (such as a pre-built ELPA package with
no frontend sources) or when built outputs match the current state stamp
or source timestamps.  Otherwise returns a plist with `:reason'
\(`missing-output', `stamp-mismatch', or `source-newer'), `:detail',
`:root', `:dist-dir', and `:stamp-file'."
  (let* ((root (expand-file-name (or directory default-directory)))
         (dist (expand-file-name (or dist-dir (expand-file-name "assets/dist" root))))
         (config (webx-build--read-config root))
         (stamp-file (webx-build-stamp-file root)))
    (when config
      (let* ((outputs (webx-build--expected-outputs config dist))
             (missing (seq-filter (lambda (f) (not (file-readable-p f))) outputs))
             (result (lambda (reason detail)
                       (list :reason reason
                             :detail detail
                             :root root
                             :dist-dir dist
                             :stamp-file stamp-file))))
        (cond
         ((not (file-directory-p dist))
          (funcall result 'missing-output
                   (format "Missing dist directory %s" dist)))
         (missing
          (funcall result 'missing-output
                   (format "Missing built module(s): %s"
                           (mapconcat (lambda (f) (file-name-nondirectory f))
                                      missing ", "))))
         (t
          (let ((stamp (webx-build--read-stamp root)))
            (if stamp
                (let ((current (webx-build--fingerprint root config)))
                  (cond
                   ((not (equal (plist-get stamp :eliscript-version)
                                (plist-get current :eliscript-version)))
                    (funcall result 'stamp-mismatch
                             (format "Eliscript version changed (%s -> %s)"
                                     (plist-get stamp :eliscript-version)
                                     (plist-get current :eliscript-version))))
                   ((not (eq (plist-get stamp :backend)
                             (plist-get current :backend)))
                    (funcall result 'stamp-mismatch
                             (format "Build backend changed (%s -> %s)"
                                     (plist-get stamp :backend)
                                     (plist-get current :backend))))
                   ((not (equal (plist-get stamp :digest)
                                (plist-get current :digest)))
                    (funcall result 'stamp-mismatch
                             "Frontend sources or eliscript.json changed since last build"))))
              (let* ((sources (webx-build--source-files root config))
                     (oldest-out (webx-build--oldest-mtime outputs))
                     (newest-src (webx-build--newest-source sources)))
                (when (and oldest-out newest-src
                           (time-less-p oldest-out (cdr newest-src)))
                  (funcall result 'source-newer
                           (format "%s is newer than built assets"
                                   (file-relative-name (car newest-src) root)))))))))))))

;;;###autoload
(defun webx-build-ensure-fresh (&optional directory dist-dir)
  "Rebuild frontend assets in DIRECTORY if `webx-build-check-staleness' flags them.
Returns the stale-reason plist when a rebuild ran, or nil when already fresh."
  (interactive "DFrontend project directory: ")
  (let* ((root (expand-file-name (or directory default-directory)))
         (stale (webx-build-check-staleness root dist-dir)))
    (when stale
      (webx-build-frontend root)
      stale)))

;;;###autoload
(defun webx-build-frontend (&optional directory)
  "Compile and stage Eliscript sources in DIRECTORY into `assets/dist/'.
Runs purely in Emacs Lisp when `webx-build-backend' is `seed' and records
a build stamp via `webx-build-stamp-file'."
  (interactive "DFrontend project directory: ")
  (let* ((root (expand-file-name (or directory default-directory)))
         (config (webx-build--ensure-config root))
         (raw-dir (expand-file-name "assets/raw" root))
         (dist-dir (expand-file-name "assets/dist" root))
         (eli-root (webx-build-bootstrap))
         (runtime-dir (expand-file-name "runtime" eli-root)))
    (pcase webx-build-backend
      ('seed (webx-build--compile-seed root config raw-dir eli-root))
      ('node (webx-build--compile-node root config raw-dir))
      (_ (user-error "Unsupported `webx-build-backend': %S"
                     webx-build-backend)))
    (let ((stats (webx-build--stage-dist raw-dir dist-dir runtime-dir eli-root)))
      (webx-build--write-stamp root)
      (when (called-interactively-p 'interactive)
        (message "Staged %d module(s) and %d runtime file(s) into %s"
                 (plist-get stats :modules)
                 (plist-get stats :runtime-files)
                 dist-dir))
      dist-dir)))

(defun webx-build--stage-assert-helpers (raw-dir eli-root)
  "Compile `testing/assert-helpers.eli' into RAW-DIR when present."
  (let ((helper-src (expand-file-name "testing/assert-helpers.eli"
                                      webx-build--directory)))
    (when (file-readable-p helper-src)
      (webx-build--compile-seed-eval
       webx-build--directory eli-root
       `(progn
          (require 'eliscript-project)
          (eliscript-project-execute
           (eliscript-project-request-create
            :entries (list ,helper-src)
            :root ,(file-name-directory helper-src)
            :out-dir ,raw-dir
            :use-cache nil)))))))

(defun webx-build--rewrite-helper-imports (dir target-url)
  "Rewrite exact `webx:test-helper' imports in DIR's `.mjs' files to TARGET-URL."
  (dolist (file (directory-files dir t "\\.mjs\\'"))
    (let ((changed nil))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward
                "\\(\\(?:\\bfrom\\s-+\\|\\bimport\\s-*(\\s-*\\|\\bimport\\s-+\\)\\([\"']\\)\\)webx:test-helper\\2"
                nil t)
          (replace-match (concat (match-string 1) target-url (match-string 2)) t t)
          (setq changed t))
        (when changed
          (write-region (point-min) (point-max) file nil 'silent))))))

;;;###autoload
(defun webx-build-frontend-tests (&optional directory)
  "Compile and stage `test/frontend/*.test.eli' in DIRECTORY.
Outputs into `assets/test-dist/' (matching the depth of `test/frontend/' so
relative `../../assets/dist/' imports resolve identically).  Compiles shared
`testing/assert-helpers.eli' when present so `webx:test-helper' resolves
under both `node --test' and headless Chromium.  Returns the list of staged
`*.test.mjs' paths, or nil when no `.test.eli' suites exist."
  (interactive "DFrontend project directory: ")
  (let* ((root (expand-file-name (or directory default-directory)))
         (test-dir (expand-file-name "test/frontend" root))
         (eli-files (and (file-directory-p test-dir)
                         (directory-files test-dir t "\\.test\\.eli\\'"))))
    (when eli-files
      (let* ((eli-root (webx-build-bootstrap))
             (raw-dir (expand-file-name "assets/test-raw" root))
             (dist-dir (expand-file-name "assets/test-dist" root))
             (runtime-dir (expand-file-name "runtime" eli-root)))
        (webx-build--compile-seed-eval
         root eli-root
         `(progn
            (require 'eliscript-project)
            (eliscript-project-execute
             (eliscript-project-request-create
              :entries ',eli-files
              :root ,test-dir
              :out-dir ,raw-dir
              :use-cache nil))))
        (webx-build--stage-assert-helpers raw-dir eli-root)
        (webx-build--stage-dist raw-dir dist-dir runtime-dir eli-root)
        (webx-build--rewrite-helper-imports dist-dir "./assert-helpers.mjs")
        (directory-files dist-dir t "\\.test\\.mjs\\'")))))

(defun webx-build--rewrite-node-imports (file &optional test-shim-url assert-shim-url helper-shim-url)
  "Rewrite `node:test', `node:assert/strict', and `webx:test-helper' in FILE.
TEST-SHIM-URL defaults to \"/__webx_test/test-shim.mjs\", ASSERT-SHIM-URL
defaults to \"/__webx_test/assert-shim.mjs\", and HELPER-SHIM-URL defaults
to \"/__webx_test/assert-helpers.mjs\".  Preserves line counts for Source
Map v3 and leaves other files untouched."
  (let ((test-url (or test-shim-url "/__webx_test/test-shim.mjs"))
        (assert-url (or assert-shim-url "/__webx_test/assert-shim.mjs"))
        (helper-url (or helper-shim-url "/__webx_test/assert-helpers.mjs"))
        (changed nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (re-search-forward webx-build--node-specifier-regexp nil t)
        (let* ((prefix (match-string 1))
               (quote-ch (match-string 2))
               (spec (match-string 3))
               (target (pcase spec
                         ("node:test" test-url)
                         ("node:assert/strict" assert-url)
                         ("webx:test-helper" helper-url))))
          (replace-match (concat prefix target quote-ch) t t)
          (setq changed t)))
      (when changed
        (write-region (point-min) (point-max) file nil 'silent)))
    changed))

(defun webx-build--copy-and-rewrite-tree (src-dir dst-dir &optional skip-subdirs)
  "Copy files from SRC-DIR to DST-DIR and rewrite `node:*' imports in `.mjs'.
Subdirectories listed in SKIP-SUBDIRS are copied verbatim without rewriting."
  (let ((src (file-name-as-directory (expand-file-name src-dir)))
        (dst (file-name-as-directory (expand-file-name dst-dir))))
    (make-directory dst t)
    (dolist (entry (directory-files src nil "\\`[^.]"))
      (let ((src-path (expand-file-name entry src))
            (dst-path (expand-file-name entry dst)))
        (if (file-directory-p src-path)
            (if (member entry skip-subdirs)
                (copy-directory src-path dst-path t t t)
              (webx-build--copy-and-rewrite-tree src-path dst-path skip-subdirs))
          (copy-file src-path dst-path t)
          (when (string-suffix-p ".mjs" entry)
            (webx-build--rewrite-node-imports dst-path)))))))

;;;###autoload
(defun webx-build-browser-test-shims (out-dir)
  "Compile and stage browser test runtime shims on demand into OUT-DIR.
Compiles `testing/*.eli' from `webx.el' via the seed compiler without
modifying `assets/dist/' or `eliscript.json'.  Returns OUT-DIR."
  (let* ((testing-dir (expand-file-name "testing" webx-build--directory))
         (eli-files (and (file-directory-p testing-dir)
                         (directory-files testing-dir t "\\.eli\\'"))))
    (unless eli-files
      (error "Missing browser test shim sources in %s" testing-dir))
    (let ((eli-root (webx-build-bootstrap))
          (raw-dir (make-temp-file "webx-test-shims-raw-" t))
          (target (expand-file-name out-dir)))
      (unwind-protect
          (progn
            (webx-build--compile-seed-eval
             webx-build--directory eli-root
             `(progn
                (require 'eliscript-project)
                (eliscript-project-execute
                 (eliscript-project-request-create
                  :entries ',eli-files
                  :root ,testing-dir
                  :out-dir ,raw-dir
                  :use-cache nil))))
            (webx-build--stage-dist raw-dir target
                                    (expand-file-name "runtime" eli-root)
                                    eli-root)
            target)
        (when (file-exists-p raw-dir)
          (delete-directory raw-dir t))))))

;;;###autoload
(defun webx-build-stage-browser-tests (directory stage-dir &optional skip-build)
  "Stage browser-compatible unit tests for DIRECTORY under STAGE-DIR.
Compiles `assets/dist/' and `assets/test-dist/' unless SKIP-BUILD is non-nil
and built outputs already exist.  Copies compiled `assets/test-dist/' and any
`test/frontend/*.mjs' suites into STAGE-DIR and rewrites exact `node:test' /
`node:assert/strict' imports in the copies so `assets/test-dist/' and
`test/frontend/' remain untouched for `node --test'.
Returns a plist with `:modules', `:dist-dir', `:test-dist-dir', and
`:test-mjs-dir'."
  (let* ((root (expand-file-name (or directory default-directory)))
         (test-dir (expand-file-name "test/frontend" root))
         (dist-dir (expand-file-name "assets/dist" root))
         (stage (expand-file-name stage-dir))
         (stage-test-dist (expand-file-name "test-dist" stage))
         (stage-test-mjs (expand-file-name "test-mjs" stage))
         (modules nil))
    (unless (file-directory-p test-dir)
      (user-error "Missing frontend test directory: %s" test-dir))
    (let ((eli-files (directory-files test-dir t "\\.test\\.eli\\'"))
          (mjs-files (directory-files test-dir t "\\.test\\.mjs\\'")))
      (unless (or eli-files mjs-files)
        (user-error "No *.test.eli or *.test.mjs files found in %s" test-dir))
      (unless skip-build
        (webx-build-frontend root))
      (when eli-files
        (let ((src-test-dist (expand-file-name "assets/test-dist" root)))
          (unless (and skip-build
                       (file-directory-p src-test-dist)
                       (directory-files src-test-dist nil "\\.test\\.mjs\\'"))
            (webx-build-frontend-tests root))
          (webx-build--copy-and-rewrite-tree src-test-dist stage-test-dist
                                             '("runtime"))
          (dolist (file (sort (directory-files stage-test-dist nil "\\.test\\.mjs\\'")
                              #'string<))
            (push (concat "/assets/test-dist/" file) modules))))
      (when mjs-files
        (make-directory stage-test-mjs t)
        (dolist (entry (directory-files test-dir nil "\\.mjs\\'"))
          (let ((src (expand-file-name entry test-dir))
                (dst (expand-file-name entry stage-test-mjs)))
            (copy-file src dst t)
            (webx-build--rewrite-node-imports dst)))
        (dolist (file (sort (directory-files stage-test-mjs nil "\\.test\\.mjs\\'")
                            #'string<))
          (push (concat "/test/frontend/" file) modules)))
      (list :modules (nreverse modules)
            :dist-dir dist-dir
            :test-dist-dir (and eli-files stage-test-dist)
            :test-mjs-dir (and mjs-files stage-test-mjs)))))

;;;###autoload
(defun webx-test-frontend (&optional directory skip-build)
  "Run frontend unit tests in DIRECTORY via `node --test'.
Compiles and stages `test/frontend/*.test.eli' suites (and runs any
`test/frontend/*.test.mjs' files).  Builds `assets/dist/' first unless
SKIP-BUILD is non-nil."
  (interactive (list (read-directory-name "Frontend project directory: ")
                     current-prefix-arg))
  (let* ((root (expand-file-name (or directory default-directory)))
         (test-dir (expand-file-name "test/frontend" root)))
    (unless (file-directory-p test-dir)
      (user-error "Missing frontend test directory: %s" test-dir))
    (let ((eli-files (directory-files test-dir t "\\.test\\.eli\\'"))
          (mjs-files (directory-files test-dir t "\\.test\\.mjs\\'")))
      (unless (or eli-files mjs-files)
        (user-error "No *.test.eli or *.test.mjs files found in %s" test-dir))
      (unless skip-build
        (webx-build-frontend root))
      (let* ((staged (and eli-files (webx-build-frontend-tests root)))
             (files (append staged mjs-files))
             (output (apply #'webx-build--run root (webx-build--node)
                            "--test" files)))
        (when (called-interactively-p 'interactive)
          (message "%s" (string-trim output)))
        output))))

;;;###autoload
(defun webx-test-browser (&optional directory)
  "Run Playwright browser tests in DIRECTORY."
  (interactive "DFrontend project directory: ")
  (let* ((root (expand-file-name (or directory default-directory)))
         (config (expand-file-name "playwright.config.mjs" root))
         (local-bin (expand-file-name "node_modules/.bin/playwright" root))
         (playwright (or (and (file-executable-p local-bin) local-bin)
                         (executable-find "playwright")
                         (user-error "Cannot find Playwright executable for %s" root)))
         (process-environment
          (if (getenv "CHROMIUM_PATH")
              process-environment
            (if-let* ((chromium (or (executable-find "chromium")
                                    (executable-find "chromium-browser"))))
                (cons (concat "CHROMIUM_PATH=" chromium) process-environment)
              process-environment))))
    (unless (file-readable-p config)
      (user-error "Missing playwright.config.mjs in: %s" root))
    (let ((output (webx-build--run root playwright "test")))
      (when (called-interactively-p 'interactive)
        (message "%s" (string-trim output)))
      output)))

(provide 'webx-build)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-build.el ends here
