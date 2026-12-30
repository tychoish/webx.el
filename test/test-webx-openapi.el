;;; test-webx-openapi.el --- Tests for webx-openapi -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Tests deterministic OpenAPI 3.1.2 projection, empty-object/array
;; encoding, strict/permissive modes, aggregate qualification and `$ref'
;; rewriting, generation/TTL/cap caching, conditional 304 GETs,
;; authorization before ETag checks, and atomic file export.

;;; Code:

(require 'cl-lib)
(require 'ert)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx-openapi)

(ert-deftest test-webx-openapi-empty-and-determinism ()
  "Empty routes serialize paths:{}; shuffled routes produce identical JSON/ETag."
  (let* ((empty (webx-openapi-json nil :title "Empty" :version "1.0.0" :cache nil))
         (empty-json (decode-coding-string (plist-get empty :json) 'utf-8)))
    (should (string-search "\"openapi\":\"3.1.2\"" empty-json))
    (should (string-search "\"paths\":{}" empty-json))
    (should-not (string-search "\"paths\":null" empty-json)))
  (let* ((r1 (webx-route 'POST "/items" #'ignore 'items-create
                         '(:summary "Create" :tags ("items")
                           :responses (("201" . (:description "Created"))))))
         (r2 (webx-route 'GET "/items/:id" #'ignore 'items-get
                         '(:summary "Get" :tags ("items")
                           :responses (("200" . (:description "OK"))))))
         (j1 (webx-openapi-json (list r1 r2) :title "T" :version "0.1" :cache nil))
         (j2 (webx-openapi-json (list r2 r1) :title "T" :version "0.1" :cache nil)))
    (should (equal (plist-get j1 :json) (plist-get j2 :json)))
    (should (equal (plist-get j1 :etag) (plist-get j2 :etag)))
    (let ((parsed (webx-schema-decode
                   (decode-coding-string (plist-get j1 :json) 'utf-8))))
      (should (equal "3.1.2" (map-elt parsed "openapi")))
      (let* ((item (map-elt (map-elt parsed "paths") "/items/{id}"))
             (get-op (map-elt item "get"))
             (param (aref (map-elt get-op "parameters") 0)))
        (should (equal "id" (map-elt param "name")))
        (should (equal "path" (map-elt param "in")))
        (should (eq t (map-elt param "required")))))))

(ert-deftest test-webx-openapi-wildcards-collisions-and-strict ()
  "Handle wildcards, HTML/asset exclusion, method t, and strict default."
  (let* ((static (webx-route 'GET "/static/*path" #'ignore))
         (html-page (webx-route 'GET "/page" #'ignore 'html-page
                                '(:responses (("200" . (:description "HTML"
                                                        :content (("text/html" . nil))))))))
         (any (webx-route t "/any" #'ignore))
         (any-exp (webx-route t "/multi" #'ignore nil '(:methods (GET POST))))
         (plain (webx-route 'GET "/raw" #'ignore))
         (dup1 (webx-route 'GET "/x/:a" #'ignore 'x-a '(:responses (("200" . (:description "A"))))))
         (dup2 (webx-route 'GET "/x/:b" #'ignore 'x-b '(:responses (("200" . (:description "B"))))))
         (built (webx-openapi-build (list static html-page any any-exp plain dup1 dup2) :mode 'all))
         (doc (plist-get built :document))
         (diags (plist-get built :diagnostics))
         (paths (map-elt doc "paths")))
    (should (eq t (map-elt doc "x-webx-partial")))
    (should-not (map-elt paths "/static/{path}"))
    (should-not (map-elt paths "/page"))
    (should-not (map-elt paths "/any"))
    (should (map-elt (map-elt paths "/multi") "get"))
    (should (map-elt (map-elt paths "/multi") "post"))
    (should-not (map-elt (map-elt paths "/raw") "head"))
    (should (eq t (map-elt (map-elt (map-elt paths "/raw") "get") "x-webx-undescribed")))
    ;; Static asset route and HTML-only route are excluded, not omitted.
    (should (= 2 (length (plist-get diags :excluded))))
    (should (= 1 (length (plist-get diags :omitted))))
    (should (= 1 (length (plist-get diags :undescribed))))
    (should (= 1 (length (plist-get diags :collisions))))
    ;; Default mode is strict: rejects undescribed, collisions, and method t.
    (should-error (webx-openapi-build (list plain)) :type 'user-error)
    (should-error (webx-openapi-build (list dup1 dup2)) :type 'user-error)
    (should-error (webx-openapi-build (list any)) :type 'user-error)
    ;; Strict mode succeeds when only API + auto-excluded asset/HTML routes exist.
    (let ((strict-doc (webx-openapi-document (list static html-page dup1))))
      (should-not (map-elt (map-elt strict-doc "paths") "/page"))
      (should (map-elt (map-elt strict-doc "paths") "/x/{a}")))
    ;; Documented-only omits plain undescribed route.
    (let ((doc-only (webx-openapi-document (list plain dup1) :mode 'documented-only)))
      (should-not (map-elt (map-elt doc-only "paths") "/raw"))
      (should (map-elt (map-elt doc-only "paths") "/x/{a}")))))

(ert-deftest test-webx-openapi-yaml-and-attach ()
  "Render deterministic YAML, serve via handler, and attach idempotently."
  (let* ((base (list (webx-route 'GET "/items/:id" #'ignore 'items-get
                                 '(:summary "Get: item"
                                   :tags ("items")
                                   :responses (("200" . (:description "OK"
                                                         :content (("application/json" .
                                                                    (:schema (:type "object"
                                                                              :properties (:flag (:type "boolean")
                                                                                           :empty (:type "object")))))))))))))
         (attached (webx-openapi-attach base "/api/spec.json" :title "YAML Test" :version "1.0.0"))
         (attached2 (webx-openapi-attach attached "/api/spec.json" :title "YAML Test" :version "1.0.0"))
         (yaml-res (webx-openapi-yaml base :title "YAML Test" :version "1.0.0" :cache nil))
         (yaml-str (decode-coding-string (plist-get yaml-res :yaml) 'utf-8)))
    ;; Idempotent attachment adds both .json and sibling .yaml.
    (should (= 3 (length attached)))
    (should (= 3 (length attached2)))
    (should (string-search "openapi: 3.1.2" yaml-str))
    (should (string-search "summary: \"Get: item\"" yaml-str))
    (should (string-search "/items/{id}:" yaml-str))
    ;; Serving .yaml route returns application/yaml; Accept negotiates YAML.
    (let ((json-r (webx-dispatch attached (webx-request-create :method 'GET :path "/api/spec.json")))
          (yaml-r (webx-dispatch attached (webx-request-create :method 'GET :path "/api/spec.yaml"))))
      (should (= 200 (webx-response-status json-r)))
      (should (string-prefix-p "application/json"
                               (cdr (assoc "Content-Type" (webx-response-headers json-r)))))
      (should (= 200 (webx-response-status yaml-r)))
      (should (string-prefix-p "application/yaml"
                               (cdr (assoc "Content-Type" (webx-response-headers yaml-r))))))))

(ert-deftest test-webx-openapi-from-http-operation ()
  "Project authoritative webx-http-operation descriptors with effective outcomes."
  (let* ((op (webx-http-operation-create
              :id 'notes-show
              :method 'GET
              :path "/notes/:id"
              :summary "Fetch note"
              :tags '("notes")
              :schemas '(("Note" . (:type "object"
                                    :required ("id")
                                    :properties (:id (:type "string")))))
              :authorize (lambda (_r) t)
              :responses '(("200" . (:description "OK"
                                     :content (("application/json" .
                                                (:schema (:$ref "#/components/schemas/Note")))))))))
         (routes (webx-http-compile-operations (list op)))
         (doc (webx-openapi-document routes :mode 'strict))
         (get-op (map-elt (map-elt (map-elt doc "paths") "/notes/{id}") "get"))
         (resps (map-elt get-op "responses")))
    (should (equal "notes-show" (map-elt get-op "operationId")))
    (should (map-elt resps "200"))
    (should (map-elt resps "400"))
    (should (map-elt resps "403"))
    (should (map-elt resps "500"))
    (should (map-elt (map-elt (map-elt doc "components") "schemas") "Note"))
    (should-not (map-elt doc "x-webx-partial"))))

(ert-deftest test-webx-openapi-cache-etag-and-auth ()
  "Cache hits skip rebuilding; ETag 304 and :authorize 403 behave per RFC."
  (let ((webx-openapi--cache (make-hash-table :test #'equal))
        (webx-openapi--cache-order nil)
        (webx-openapi-cache-max-entries 2)
        (builds 0)
        (routes (list (webx-route 'GET "/ping" #'ignore 'ping
                                  '(:responses (("200" . (:description "pong"))))))))
    (cl-letf (((symbol-function 'webx-openapi-build)
               (let ((orig (symbol-function 'webx-openapi-build)))
                 (lambda (&rest args)
                   (cl-incf builds)
                   (apply orig args)))))
      (let* ((r1 (webx-openapi-json routes :scope 'test-s))
             (r2 (webx-openapi-json routes :scope 'test-s))
             (etag (plist-get r1 :etag)))
        (should-not (plist-get r1 :cache-hit))
        (should (plist-get r2 :cache-hit))
        (should (= 1 builds))
        (webx-openapi-invalidate 'test-s)
        (should-not (plist-get (webx-openapi-json routes :scope 'test-s) :cache-hit))
        (should (= 2 builds))
        ;; Handler conditional GET + auth before cache/ETag check.
        (let ((handler (webx-openapi-handler
                        routes :scope 'auth-s
                        :authorize (lambda (req)
                                     (webx-request-header req "X-OK")))))
          (should (= 403 (webx-response-status
                          (funcall handler (webx-request-create
                                            :method 'GET :path "/openapi.json"
                                            :headers `(("If-None-Match" . ,etag)))))))
          (let ((ok (funcall handler (webx-request-create
                                      :method 'GET :path "/openapi.json"
                                      :headers '(("X-OK" . "1"))))))
            (should (= 200 (webx-response-status ok)))
            (should (equal "private, no-cache"
                           (cdr (assoc "Cache-Control" (webx-response-headers ok))))))
          (let ((nm (funcall handler (webx-request-create
                                      :method 'GET :path "/openapi.json"
                                      :headers `(("X-OK" . "1")
                                                 ("If-None-Match" . ,(concat "W/" etag)))))))
            (should (= 304 (webx-response-status nm)))
            (should (equal "" (webx-response-body nm)))))
        ;; Cache cap eviction.
        (webx-openapi-json routes :scope 'cap-1)
        (webx-openapi-json routes :scope 'cap-2)
        (webx-openapi-json routes :scope 'cap-3)
        (should (<= (hash-table-count webx-openapi--cache) 2))))))

(ert-deftest test-webx-openapi-export-matches-wire-bytes ()
  "Exported file bytes match webx-openapi-json byte-for-byte."
  (let* ((tmp (make-temp-file "webx-oa-" nil ".json"))
         (routes (list (webx-route 'GET "/utf8" #'ignore 'utf8
                                   '(:summary "Café notes"
                                     :responses (("200" . (:description "OK"))))))))
    (unwind-protect
        (progn
          (webx-openapi-export tmp routes :title "Café" :version "1.0.0")
          (let ((file-bytes (with-temp-buffer
                              (set-buffer-multibyte nil)
                              (insert-file-contents-literally tmp)
                              (buffer-string)))
                (mem-bytes (plist-get (webx-openapi-json routes
                                                         :title "Café"
                                                         :version "1.0.0"
                                                         :cache nil)
                                      :json)))
            (should (equal file-bytes mem-bytes))))
      (when (file-exists-p tmp) (delete-file tmp)))))

(provide 'test-webx-openapi)
;;; test-webx-openapi.el ends here
