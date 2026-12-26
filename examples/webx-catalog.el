;;; webx-catalog.el --- Hosted and static catalog example -*- lexical-binding: t; -*-
;;; Commentary:
;; Pure page rendering shared by a hosted HTML route and static export.
;; Start a webx server explicitly with `webx-catalog-routes'.
;;; Code:
(require 'webx-dom)
(require 'webx-resource)

(defconst webx-catalog-items
  '((:id "one" :title "First note" :href "#one" :description "A small example.")
    (:id "two" :title "Second note" :href "#two" :description "Readable in EWW."))
  "Example resource data, in stable display order.")

(defun webx-catalog-page (&optional query action)
  "Return a catalog page filtered by literal QUERY.
When ACTION is present, include a native GET search form.  Omit ACTION
for a static snapshot without server-dependent controls."
  (let* ((query (or query ""))
         (items (seq-filter
                 (lambda (item)
                   (string-search (downcase query)
                                  (downcase (plist-get item :title))))
                 webx-catalog-items)))
    (webx-dom-page
     :title "Catalog" :header (webx-dom-header "Catalog")
     :body (append
            (when action (list (webx-dom-search action :query query)))
            (list (webx-dom-results items))
            (mapcar (lambda (item)
                      `(section ((id . ,(plist-get item :id)))
                                (h2 nil ,(plist-get item :title))
                                (p nil ,(plist-get item :description)))) items)))))

(defun webx-catalog-routes ()
  "Return HTML and read-only resource routes for the example."
  (append
   (list (webx-route 'GET "/"
                     (lambda (request)
                       (webx-html (webx-catalog-page
                                   (webx-request-query-param request "q") "/")))))
   (webx-resource-routes
    "/api/items" :list (lambda (_request) (vconcat webx-catalog-items))
    :get (lambda (request)
           (seq-find (lambda (item)
                       (equal (plist-get item :id)
                              (webx-request-param request "id")))
                     webx-catalog-items)))))

(provide 'webx-catalog)
;;; webx-catalog.el ends here
