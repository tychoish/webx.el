;;; webx-resource.el --- Transport-independent REST resources -*- lexical-binding: t; -*-
;;; Commentary:
;; Generate ordinary webx routes for resource collections and members.
;; Storage, query interpretation and identity remain application concerns.
;;; Code:
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'webx)

(defun webx-resource--response (operation value)
  "Convert OPERATION callback VALUE into an HTTP response."
  (cond
   ((or (webx-response-p value) (eq value :async)) value)
   ((and (eq operation :get) (null value)) (webx-error 404 "Not found"))
   ((eq operation :delete) (webx-response-create :status 204))
   (t (webx-json value :status (if (eq operation :create) 201 200)))))

(cl-defun webx-resource-routes (path &key list get create replace update delete
                                   authorize)
  "Return resource routes rooted at collection PATH.
LIST and CREATE handle GET and POST on PATH.  GET, REPLACE, UPDATE and
DELETE handle GET, PUT, PATCH and DELETE on PATH/:id.  Every callback
receives a `webx-request'; member identity is its parameter named id.
Only supplied callbacks produce routes.  Callbacks return JSON data,
a `webx-response' for custom errors/headers, or :async.  GET returning
nil means 404; CREATE defaults to 201; DELETE defaults to empty 204.
AUTHORIZE, when supplied, receives every request before its callback;
nil denies access with 403.  Writes require AUTHORIZE.  Applications
must enforce authentication, resource permissions and CSRF there.
LIST owns filtering, stable ordering and bounded pagination using the
request query; no storage or in-memory scan is imposed by this helper."
  (unless (and (stringp path)
               (string-match-p "\\`/[^:*?#[:space:]]+\\'" path)
               (not (string-suffix-p "/" path)))
    (user-error "Resource path must be an absolute literal without trailing slash"))
  (when (and (or create replace update delete) (not (functionp authorize)))
    (user-error "Resource writes require an authorization function"))
  (when (and authorize (not (functionp authorize)))
    (user-error "Resource authorization must be a function"))
  (delq nil
        (mapcar
         (lambda (spec)
           (pcase-let ((`(,operation ,method ,member ,callback) spec))
             (when callback
               (unless (functionp callback)
                 (user-error "Resource callback %s must be a function" operation))
               (webx-route
                method (if member (concat path "/:id") path)
                (lambda (request)
                  (if (and authorize (not (funcall authorize request)))
                      (webx-error 403 "Forbidden")
                    (webx-resource--response
                     operation (funcall callback request))))))))
         `((:list GET nil ,list) (:create POST nil ,create)
           (:get GET t ,get) (:replace PUT t ,replace)
           (:update PATCH t ,update) (:delete DELETE t ,delete)))))

(provide 'webx-resource)
;;; webx-resource.el ends here
