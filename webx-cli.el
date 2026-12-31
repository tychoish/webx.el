;;; webx-cli.el --- Command-line entry points for webx-build -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; This file is not part of GNU Emacs.

;;; Commentary:
;; `clix' command-line flags for building, checking, and testing webx
;; frontends without a Makefile or Node/Bun package scripts.
;;
;; Kept separate from `webx-build.el' so pure batch builds in downstream
;; CI (`emacs -Q --batch -L .ci-webx') stay free of external packages.

;;; Code:

(require 'clix)
(require 'webx-build)
(require 'webx-test-browser)

;;;###autoload
(register-clix-flag webx-build
  :flag "--webx-build"
  :doc "Build and stage Eliscript frontend assets in DIR."
  :action (progn
            (princ (webx-build-frontend clix-arg-webx-build))
            (terpri))
  :final t)

;;;###autoload
(register-clix-flag webx-check
  :flag "--webx-check"
  :doc "Run Eliscript core static checks in DIR."
  :action (princ (webx-check-frontend clix-arg-webx-check))
  :final t)

;;;###autoload
(register-clix-flag webx-build-tests
  :flag "--webx-build-tests"
  :doc "Compile and stage Eliscript frontend unit tests in DIR."
  :action (progn
            (princ (string-join (or (webx-build-frontend-tests clix-arg-webx-build-tests) '()) "\n"))
            (terpri))
  :final t)

;;;###autoload
(register-clix-flag webx-test-frontend
  :flag "--webx-test-frontend"
  :doc "Build and run frontend unit tests in DIR via node --test."
  :action (princ (webx-test-frontend clix-arg-webx-test-frontend))
  :final t)

;;;###autoload
(register-clix-flag webx-lint-frontend
  :flag "--webx-lint-frontend"
  :doc "Run optional Eliscript .eli lint rules in DIR."
  :action (princ (webx-lint-frontend clix-arg-webx-lint-frontend))
  :final t)

;;;###autoload
(register-clix-flag webx-test-frontend-browser
  :flag "--webx-test-frontend-browser"
  :doc "Build and run frontend unit tests in DIR inside headless Chromium."
  :action (progn
            (princ (webx-test-frontend-browser clix-arg-webx-test-frontend-browser))
            (terpri))
  :final t)

;;;###autoload
(register-clix-flag webx-test-browser
  :flag "--webx-test-browser"
  :doc "Run Playwright browser tests in DIR."
  :action (princ (webx-test-browser clix-arg-webx-test-browser))
  :final t)

(provide 'webx-cli)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-cli.el ends here
