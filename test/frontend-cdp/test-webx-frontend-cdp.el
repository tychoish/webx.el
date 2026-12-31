;;; test-webx-frontend-cdp.el --- ERT frontend CDP suite for webx.el -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Registers one `ert-deftest' per literal `(test "...")' in
;; `test/frontend/*.test.eli' without launching Chromium at load time.

;;; Code:

(require 'webx-test-browser)

(defconst test-webx-frontend-cdp--root
  (expand-file-name "../.." (file-name-directory (or load-file-name buffer-file-name)))
  "Root directory of the `webx.el' repository.")

(webx-test-define-frontend-suite webx-frontend-cdp
  :root test-webx-frontend-cdp--root
  :skip-build t)

(provide 'test-webx-frontend-cdp)
;;; test-webx-frontend-cdp.el ends here
