;;; webx-catalog.el --- Hosted and static catalog example -*- lexical-binding: t; -*-
;;; Commentary:
;; Pure semantic page rendering shared by a hosted HTML route, REST
;; resource endpoints, an opt-in OpenAPI 3.1.2 spec route, and static
;; HTML export.  Uses only plain `webx-*' authoring functions with zero
;; raw DOM sexps or attribute alists.
;;; Code:
(require 'webx-http)
(require 'webx-openapi)
(require 'webx-resource)
(require 'webx-view)

(defconst webx-catalog-items
  '((:id "one" :title "First note" :href "#one" :description "A small example.")
    (:id "two" :title "Second note" :href "#two" :description "Readable in EWW."))
  "Example resource data, in stable display order.")

(defconst webx-catalog-item-schema
  '(:type "object"
    :required ("id" "title")
    :properties (:id (:type "string")
                 :title (:type "string")
                 :href (:type "string")
                 :description (:type "string")))
  "JSON Schema describing one catalog item.")

(defun webx-catalog--search-operation ()
  "Return the catalog search `webx-http-operation' descriptor."
  (webx-http-operation-create
   :id 'catalog-index
   :method 'GET
   :path "/"
   :summary "Browse catalog"
   :tags '("catalog")
   :parameters '((:name "q" :in query :schema (:type "string")
                  :description "Literal substring filter."))
   :responses '(("200" . (:description "Catalog HTML page"
                          :content (("text/html" . nil)))))
   :validate-runtime nil
   :handler (lambda (request)
              (let ((q (webx-request-query-param request "q")))
                (webx-html (webx-catalog-page q "/"))))))

(defun webx-catalog-page (&optional query action)
  "Return a catalog page filtered by literal QUERY.
When ACTION is present, include a native GET search form.  Omit ACTION
for a static snapshot without server-dependent controls."
  (let* ((query (or query ""))
         (items (seq-filter
                 (lambda (item)
                   (string-search (downcase query)
                                  (downcase (plist-get item :title))))
                 webx-catalog-items))
         (search-op (when action (webx-catalog--search-operation))))
    (webx-page
     :title "Catalog"
     :header (webx-section-header :title "Catalog" :level 1)
     :children
     (list
      (when action
        (webx-form
         :key 'catalog-search
         :operation search-op
         :role "search"
         :children
         (list
          (webx-field 'q :label "Search" :type 'search :value query)
          (webx-action "Search" :submit t))))
      (webx-section
       :id "catalog-list"
       :title "Items"
       :count (length items)
       :children
       (list
        (webx-collection
         :items items
         :key (lambda (item) (plist-get item :id))
         :title (lambda (item) (plist-get item :title))
         :description (lambda (item) (plist-get item :description))
         :href (lambda (item) (plist-get item :href))
         :empty-message "No results.")))))))

(defun webx-catalog-routes ()
  "Return HTML, read-only resource, and OpenAPI routes for the example."
  (let ((core-routes
         (append
          (list (webx-http-compile-route (webx-catalog--search-operation)))
          (webx-resource-routes
           "/api/items"
           :name 'catalog-items
           :list (lambda (_request) (vconcat webx-catalog-items))
           :get (lambda (request)
                  (seq-find (lambda (item)
                              (equal (plist-get item :id)
                                     (webx-request-param request "id")))
                            webx-catalog-items))
           :openapi `(:tags ("catalog")
                      :summary-prefix "catalog items"
                      :item-schema ,webx-catalog-item-schema)))))
    (webx-openapi-attach
     core-routes "/openapi.json"
     :scope 'webx-catalog
     :title "Webx Catalog API"
     :version "0.1.0")))

(provide 'webx-catalog)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-catalog.el ends here