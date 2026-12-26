;;; test-webx-catalog.el --- Regression tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Isolated regression coverage for Webx rendering and examples.
;;; Code:
(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx-dom)

(ert-deftest webx-components-catalog ()
  (load (expand-file-name "../examples/webx-catalog.el"
                          (file-name-directory (locate-library "test-webx-components"))))
  (let* ((routes (webx-catalog-routes))
         (response (webx-dispatch
                    routes (webx-request-create :method 'GET :path "/"
                                                :query '(("q" . "Second"))))))
    (should (string-search "Second note" (webx-response-body response)))
    (should-not (string-search "First note" (webx-response-body response)))
    (should (= 404 (webx-response-status
                    (webx-dispatch routes (webx-request-create
                                          :method 'GET :path "/api/items/missing")))))
    (should-not (dom-by-tag (webx-catalog-page) 'form))))

(provide 'test-webx-catalog)
;;; test-webx-catalog.el ends here
