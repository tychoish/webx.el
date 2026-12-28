;;; test-webx-build.el --- Tests for webx-build -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Verifies config validation and shared toolchain path resolution.

;;; Code:

(require 'ert)
(require 'webx-build)

(ert-deftest webx-build-tool-paths-point-inside-webx ()
  (let ((build-bin (webx-build--tool-path "eliscript-build"))
        (host-build (webx-build--host-script "project-cli.mjs"))
        (host-check (webx-build--host-script "check-cli.mjs"))
        (bundle (webx-build--bundle-script)))
    (should (string-prefix-p (expand-file-name webx-build--directory) build-bin))
    (should (string-suffix-p "node_modules/.bin/eliscript-build" build-bin))
    (should (string-suffix-p "node_modules/eliscript/bootstrap/host/project-cli.mjs" host-build))
    (should (string-suffix-p "node_modules/eliscript/bootstrap/host/check-cli.mjs" host-check))
    (should (file-readable-p bundle))))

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

(provide 'test-webx-build)
;;; test-webx-build.el ends here