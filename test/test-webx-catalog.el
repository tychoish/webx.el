;;; test-webx-catalog.el --- Regression tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Isolated regression coverage for Webx semantic catalog and OpenAPI.
;;; Code:
(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx-dom)
(require 'webx-openapi)

(ert-deftest webx-components-catalog ()
  (load (expand-file-name "../examples/webx-catalog.el"
                          (file-name-directory (locate-library "test-webx-components"))))
  (let* ((routes (webx-catalog-routes))
         (response (webx-dispatch
                    routes (webx-request-create :method 'GET :path "/"
                                                :query '(("q" . "Second")))))
         (spec-resp (webx-dispatch
                     routes (webx-request-create :method 'GET
                                                 :path "/openapi.json")))
         (yaml-resp (webx-dispatch
                     routes (webx-request-create :method 'GET
                                                 :path "/openapi.yaml")))
         (doc (webx-schema-decode (decode-coding-string
                                   (webx-response-body spec-resp) 'utf-8))))
    (should (string-search "Second note" (webx-response-body response)))
    (should-not (string-search "First note" (webx-response-body response)))
    (should (= 404 (webx-response-status
                    (webx-dispatch routes (webx-request-create
                                          :method 'GET :path "/api/items/missing")))))
    (should-not (dom-by-tag (webx-catalog-page) 'form))
    ;; Strict OpenAPI 3.1.2 spec served at /openapi.json and /openapi.yaml.
    ;; HTML route "/" and spec routes are excluded from API paths.
    (should (= 200 (webx-response-status spec-resp)))
    (should (= 200 (webx-response-status yaml-resp)))
    (should (equal "3.1.2" (map-elt doc "openapi")))
    (should-not (map-elt (map-elt doc "paths") "/"))
    (should (map-elt (map-elt doc "paths") "/api/items"))
    (should (map-elt (map-elt doc "paths") "/api/items/{id}"))
    (should-not (map-elt (map-elt doc "paths") "/openapi.json"))
    (should-not (map-elt (map-elt doc "paths") "/openapi.yaml"))
    (should-not (map-elt doc "x-webx-partial"))
    ;; Conditional 304 via ETag.
    (let* ((etag (cdr (assoc "ETag" (webx-response-headers spec-resp))))
           (nm (webx-dispatch routes (webx-request-create
                                      :method 'GET :path "/openapi.json"
                                      :headers `(("If-None-Match" . ,etag))))))
      (should etag)
      (should (= 304 (webx-response-status nm))))))

(provide 'test-webx-catalog)
;;; test-webx-catalog.el ends here