;;; test-webx-build.el --- Tests for webx-build -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Verifies pure-Elisp asset staging, compiler discovery, digest verification,
;; and error handling in `webx-build'.

;;; Code:

(require 'ert)
(require 'webx-build)

(defun test-webx-build--count-lines (file)
  "Return the number of newline-separated lines in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (count-lines (point-min) (point-max))))

(ert-deftest webx-build-missing-config-signals-user-error ()
  (let ((dir (make-temp-file "webx-build-empty-" t)))
    (unwind-protect
        (should-error (webx-build--ensure-config dir) :type 'user-error)
      (delete-directory dir t))))

(ert-deftest webx-build-missing-test-dir-signals-user-error ()
  (let ((dir (make-temp-file "webx-build-notest-" t)))
    (unwind-protect
        (should-error (webx-test-frontend dir) :type 'user-error)
      (delete-directory dir t))))

(ert-deftest webx-build-stage-dist-single-and-transitive-runtime ()
  (let* ((tmp (make-temp-file "webx-stage-" t))
         (raw (expand-file-name "raw" tmp))
         (dist (expand-file-name "dist" tmp))
         (rt (expand-file-name "runtime" tmp))
         (eli (expand-file-name "eli" tmp)))
    (unwind-protect
        (progn
          (make-directory raw t)
          (make-directory (expand-file-name "core" rt) t)
          (make-directory eli t)
          (with-temp-file (expand-file-name "COPYING.RUNTIME" eli)
            (insert "GPL runtime exception\n"))
          (with-temp-file (expand-file-name "app.mjs" raw)
            (insert "// header\n"
                    "import { a } from \"eliscript/runtime/prelude.mjs\";\n"
                    "export const x = a;\n"
                    "//# sourceMappingURL=app.mjs.map\n"))
          (with-temp-file (expand-file-name "app.mjs.map" raw)
            (insert "{\"version\":3}\n"))
          (with-temp-file (expand-file-name "prelude.mjs" rt)
            (insert "export { a } from './core/helper.mjs';\n"))
          (with-temp-file (expand-file-name "core/helper.mjs" rt)
            (insert "import { err } from \"eliscript/runtime/errors.mjs\";\n"
                    "export const a = err;\n"))
          (with-temp-file (expand-file-name "errors.mjs" rt)
            (insert "import { tdz } from \"eliscript/runtime/errors.mjs\";\n"
                    "export const err = tdz;\n"
                    "export const tdz = () => {};\n"))
          (let* ((orig-lines (test-webx-build--count-lines
                              (expand-file-name "app.mjs" raw)))
                 (stats (webx-build--stage-dist raw dist rt eli))
                 (staged-app (expand-file-name "app.mjs" dist))
                 (staged-helper (expand-file-name "runtime/core/helper.mjs" dist))
                 (staged-errors (expand-file-name "runtime/errors.mjs" dist)))
            (should (equal (plist-get stats :modules) 1))
            (should (equal (plist-get stats :runtime-files) 3))
            (should (equal (test-webx-build--count-lines staged-app) orig-lines))
            (should (file-readable-p (expand-file-name "app.mjs.map" dist)))
            (should (file-readable-p (expand-file-name "runtime/prelude.mjs" dist)))
            (should (file-readable-p (expand-file-name "runtime/COPYING.RUNTIME" dist)))
            (with-temp-buffer
              (insert-file-contents staged-app)
              (should (string-match-p "\"\\./runtime/prelude\\.mjs\"" (buffer-string)))
              (should-not (string-match-p "eliscript/runtime/" (buffer-string))))
            (with-temp-buffer
              (insert-file-contents staged-helper)
              (should (string-match-p "\"\\.\\./errors\\.mjs\"" (buffer-string))))
            (with-temp-buffer
              (insert-file-contents staged-errors)
              (should (string-match-p "\"\\./errors\\.mjs\"" (buffer-string))))))
      (delete-directory tmp t))))

(ert-deftest webx-build-stage-dist-rejects-unresolved-and-traversal ()
  (let* ((tmp (make-temp-file "webx-stage-bad-" t))
         (raw (expand-file-name "raw" tmp))
         (dist (expand-file-name "dist" tmp))
         (rt (expand-file-name "runtime" tmp)))
    (unwind-protect
        (progn
          (make-directory raw t)
          (make-directory rt t)
          (with-temp-file (expand-file-name "bad.mjs" raw)
            (insert "import \"eliscript/platform/fs.mjs\";\n"))
          (should-error (webx-build--stage-dist raw dist rt))
          (with-temp-file (expand-file-name "bad.mjs" raw)
            (insert "import \"eliscript/runtime/../secret.mjs\";\n"))
          (should-error (webx-build--stage-dist raw dist rt)))
      (delete-directory tmp t))))

(ert-deftest webx-build-verify-digest-checks-sri-and-sha256 ()
  (let ((file (make-temp-file "webx-digest-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "hello"))
          (let ((sri512 (concat "sha512-"
                                (base64-encode-string
                                 (secure-hash 'sha512 "hello" nil nil t) t)))
                (hex256 (secure-hash 'sha256 "hello")))
            (webx-build--verify-digest file sri512)
            (webx-build--verify-digest file hex256)
            (should-error (webx-build--verify-digest file "sha512-wrong"))
            (should-error (webx-build--verify-digest file ""))))
      (delete-file file))))

(defun test-webx-build--write-compiler-cli (root)
  "Create a minimal `compiler/eliscript-project-cli.el' stub under ROOT."
  (let ((compiler-dir (expand-file-name "compiler" root)))
    (make-directory compiler-dir t)
    (with-temp-file (expand-file-name "eliscript-project-cli.el" compiler-dir)
      (insert ";;; eliscript-project-cli.el --- stub -*- lexical-binding: t; -*-\n"))
    root))

(ert-deftest webx-build-eliscript-root-resolution ()
  (let* ((tmp (make-temp-file "webx-eli-roots-" t))
         (explicit (test-webx-build--write-compiler-cli
                    (expand-file-name "explicit" tmp)))
         (on-path (test-webx-build--write-compiler-cli
                   (expand-file-name "on-path" tmp)))
         (cache-base (expand-file-name "cache" tmp))
         (cached (test-webx-build--write-compiler-cli
                  (expand-file-name "9.9.9" cache-base)))
         (fake-dir (expand-file-name "webx-dir" tmp)))
    (unwind-protect
        (let ((webx-build--directory fake-dir)
              (webx-build-eliscript-version "9.9.9")
              (webx-build-cache-directory cache-base))
          ;; Explicit directory wins over load-path and cache.
          (let ((webx-build-eliscript-directory explicit)
                (load-path (list (expand-file-name "compiler" on-path))))
            (should (equal (webx-build--eliscript-root) explicit))
            (should (webx-build--eliscript-root-p explicit)))
          ;; Falls back to load-path when explicit directory is unset.
          (let ((webx-build-eliscript-directory nil)
                (load-path (list (expand-file-name "compiler" on-path))))
            (should (equal (webx-build--eliscript-root) on-path)))
          ;; Falls back to versioned cache directory when not on load-path.
          (let ((webx-build-eliscript-directory nil)
                (load-path nil))
            (should (equal (webx-build--eliscript-root) cached)))
          ;; Returns nil when no candidate directory has the compiler CLI.
          (let ((webx-build-eliscript-directory nil)
                (webx-build-eliscript-version "0.0.0-missing")
                (load-path nil))
            (should-not (webx-build--eliscript-root))))
      (delete-directory tmp t))))

(ert-deftest webx-build-frontend-tests-returns-nil-when-no-eli-suites ()
  (let ((dir (make-temp-file "webx-build-noeli-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "test/frontend" dir) t)
          (should-not (webx-build-frontend-tests dir)))
      (delete-directory dir t))))

(defun test-webx-build--write-project (root &optional src-content)
  "Create a minimal Eliscript project under ROOT with SRC-CONTENT."
  (let ((fe (expand-file-name "frontend" root))
        (dist (expand-file-name "assets/dist" root)))
    (make-directory fe t)
    (make-directory dist t)
    (with-temp-file (expand-file-name "eliscript.json" root)
      (insert (json-encode '((sourceRoot . "frontend")
                             (entries . ["app.eli"])
                             (outDir . "assets/raw")))))
    (with-temp-file (expand-file-name "app.eli" fe)
      (insert (or src-content "(export 1)\n")))
    (with-temp-file (expand-file-name "app.mjs" dist)
      (insert "export default 1;\n"))
    root))

(ert-deftest webx-build-stamp-file-uses-override-or-cache ()
  (let* ((tmp (make-temp-file "webx-stamp-loc-" t))
         (proj-a (expand-file-name "app-a" tmp))
         (proj-b (expand-file-name "app-b" tmp))
         (cache-dir (expand-file-name "cache" tmp))
         (override-dir (expand-file-name "override" tmp)))
    (unwind-protect
        (progn
          (make-directory proj-a t)
          (make-directory proj-b t)
          ;; Explicit override (e.g. injected via sprite-state-mappings) wins.
          (let ((webx-build-stamp-directory override-dir))
            (should (string-prefix-p (file-name-as-directory override-dir)
                                     (webx-build-stamp-file proj-a)))
            (should-not (equal (webx-build-stamp-file proj-a)
                               (webx-build-stamp-file proj-b))))
          ;; Falls back to cache dir when unset.
          (let ((webx-build-stamp-directory nil)
                (webx-build-cache-directory cache-dir))
            (should (string-prefix-p (file-name-as-directory
                                      (expand-file-name "stamps" cache-dir))
                                     (webx-build-stamp-file proj-a)))))
      (delete-directory tmp t))))

(ert-deftest webx-build-stamp-and-staleness-detection ()
  (let* ((tmp (make-temp-file "webx-stale-" t))
         (proj (test-webx-build--write-project (expand-file-name "proj" tmp)))
         (elpa (expand-file-name "elpa-pkg" tmp))
         (stamps (expand-file-name "stamps" tmp))
         (dist (expand-file-name "assets/dist" proj))
         (app-eli (expand-file-name "frontend/app.eli" proj))
         (app-mjs (expand-file-name "assets/dist/app.mjs" proj)))
    (unwind-protect
        (let ((webx-build-stamp-directory stamps)
              (webx-build-eliscript-version "0.1.6")
              (webx-build-backend 'seed))
          ;; Pre-built ELPA dir without eliscript.json is never stale.
          (make-directory (expand-file-name "assets/dist" elpa) t)
          (should-not (webx-build-check-staleness elpa))
          ;; Stamp written into stamp dir (never inside assets/dist/).
          (let ((stamp-file (webx-build--write-stamp proj)))
            (should (file-readable-p stamp-file))
            (should (string-prefix-p (file-name-as-directory stamps) stamp-file))
            (should-not (file-exists-p (expand-file-name ".build-stamp" dist)))
            (should (equal (plist-get (webx-build--read-stamp proj) :eliscript-version)
                           "0.1.6"))
            ;; Matching stamp and output -> fresh.
            (should-not (webx-build-check-staleness proj)))
          ;; Version change -> stamp-mismatch.
          (let ((webx-build-eliscript-version "0.2.0"))
            (should (eq (plist-get (webx-build-check-staleness proj) :reason)
                        'stamp-mismatch)))
          ;; Content change (even with preserved mtime) -> stamp-mismatch.
          (let ((orig-mtime (file-attribute-modification-time (file-attributes app-eli))))
            (with-temp-file app-eli
              (insert "(export 2)\n"))
            (set-file-times app-eli orig-mtime)
            (should (eq (plist-get (webx-build-check-staleness proj) :reason)
                        'stamp-mismatch)))
          ;; Missing output -> missing-output even when stamp exists.
          (delete-file app-mjs)
          (should (eq (plist-get (webx-build-check-staleness proj) :reason)
                      'missing-output))
          ;; Without stamp: mtime comparison detects newer source and fresh output.
          (delete-file (webx-build-stamp-file proj))
          (with-temp-file app-mjs
            (insert "export default 2;\n"))
          (let ((old-time (time-subtract (current-time) 60))
                (new-time (current-time)))
            (set-file-times app-eli old-time)
            (set-file-times app-mjs new-time)
            (should-not (webx-build-check-staleness proj))
            (set-file-times app-eli new-time)
            (set-file-times app-mjs old-time)
            (should (eq (plist-get (webx-build-check-staleness proj) :reason)
                        'source-newer))))
      (delete-directory tmp t))))

(provide 'test-webx-build)
;;; test-webx-build.el ends here
