;;; webx-resource.el --- Transport-independent REST resources -*- lexical-binding: t; -*-
;;; Commentary:
;; Generate ordinary webx routes for resource collections and members,
;; optionally retaining `webx-http-operation' contracts and OpenAPI
;; metadata.  Storage, query interpretation and identity remain
;; application concerns.
;;; Code:
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'webx)
(require 'webx-http)

(defun webx-resource--response (operation value)
  "Convert OPERATION callback VALUE into an HTTP response."
  (cond
   ((or (webx-response-p value) (eq value :async)) value)
   ((and (eq operation :get) (null value)) (webx-error 404 "Not found"))
   ((eq operation :delete) (webx-response-create :status 204))
   (t (webx-json value :status (if (eq operation :create) 201 200)))))

(defun webx-resource--default-summary (operation prefix)
  "Build a concise summary string for CRUD OPERATION and PREFIX."
  (let ((label (or prefix "resource")))
    (pcase operation
      (:list (format "List %s" label))
      (:create (format "Create %s" label))
      (:get (format "Get %s" label))
      (:replace (format "Replace %s" label))
      (:update (format "Update %s" label))
      (:delete (format "Delete %s" label)))))

(defun webx-resource--op-name (base-name operation)
  "Return route name symbol for BASE-NAME and CRUD OPERATION, or nil."
  (when base-name
    (intern (format "%s-%s"
                    (if (symbolp base-name) (symbol-name base-name) base-name)
                    (substring (symbol-name operation) 1)))))

(defun webx-resource--base-responses (operation item-schema list-schema)
  "Return default OpenAPI response alist for CRUD OPERATION."
  (pcase operation
    (:list
     `(("200" . (:description "OK"
                 ,@(when list-schema
                     `(:content (("application/json" .
                                  (:schema ,list-schema)))))))))
    (:create
     `(("201" . (:description "Created"
                 ,@(when item-schema
                     `(:content (("application/json" .
                                  (:schema ,item-schema)))))))))
    (:delete
     '(("204" . (:description "No Content"))
       ("404" . (:description "Not Found"))))
    ((or :get :replace :update)
     `(("200" . (:description "OK"
                 ,@(when item-schema
                     `(:content (("application/json" .
                                  (:schema ,item-schema)))))))
       ("404" . (:description "Not Found"))))))

(defun webx-resource--build-responses (operation oa authorize)
  "Build OpenAPI response alist for CRUD OPERATION from OA options."
  (let* ((item-schema (plist-get oa :item-schema))
         (list-schema (or (plist-get oa :list-schema)
                          (when item-schema
                            `(:type "array" :items ,item-schema))))
         (errors (plist-get oa :errors))
         (base (webx-resource--base-responses operation item-schema list-schema)))
    (when authorize
      (unless (assoc "403" base)
        (setq base (append base '(("403" . (:description "Forbidden"
                                            :content (("application/json" .
                                                       (:schema (:type "object"
                                                                 :required ("error")
                                                                 :properties (:error (:type "string")))))))))))))
    (dolist (err errors)
      (unless (assoc (car err) base)
        (setq base (append base (list err)))))
    base))

(defun webx-resource--request-schema (operation oa)
  "Return the request-body schema for CRUD OPERATION in OA, or nil."
  (pcase operation
    (:create (plist-get oa :create-schema))
    ((or :replace :update) (plist-get oa :update-schema))
    (_ nil)))

(defun webx-resource--build-openapi-meta (operation method path member oa authorize op-name)
  "Return OpenAPI metadata plist for one generated resource route."
  (let* ((id-param (or (plist-get oa :id-parameter)
                       '(:name "id" :in path :required t
                         :schema (:type "string"))))
         (params (append (when member (list id-param))
                         (when (eq operation :list)
                           (plist-get oa :list-parameters))))
         (req-schema (webx-resource--request-schema operation oa))
         (rb (when req-schema
               `(:required t
                 :content (("application/json" . (:schema ,req-schema))))))
         (responses (webx-resource--build-responses operation oa authorize))
         (meta (list :operation-id (or op-name
                                       (format "%s-%s"
                                               (downcase (symbol-name method))
                                               (string-trim
                                                (replace-regexp-in-string
                                                 "[^a-zA-Z0-9]+" "-" path)
                                                "-+")))
                     :summary (webx-resource--default-summary
                               operation (plist-get oa :summary-prefix))
                     :responses responses)))
    (when-let* ((tags (plist-get oa :tags)))
      (setq meta (plist-put meta :tags tags)))
    (when params
      (setq meta (plist-put meta :parameters params)))
    (when rb
      (setq meta (plist-put meta :request-body rb)))
    (when-let* ((sec (plist-get oa :security)))
      (setq meta (plist-put meta :security sec)))
    (when (plist-get oa :exclude)
      (setq meta (plist-put meta :exclude t)))
    (when-let* ((schemas (plist-get oa :schemas)))
      (setq meta (plist-put meta :schemas schemas)))
    meta))

(defun webx-resource--compile-one
    (operation method path member callback authorize oa base-name)
  "Compile a single CRUD route and optional contract descriptor."
  (let* ((route-path (if member (concat path "/:id") path))
         (handler (lambda (request)
                    (if (and authorize (not (funcall authorize request)))
                        (webx-error 403 "Forbidden")
                      (webx-resource--response
                       operation (funcall callback request)))))
         (op-name (webx-resource--op-name base-name operation)))
    (if (not oa)
        (webx-route method route-path handler op-name)
      (let* ((meta (webx-resource--build-openapi-meta
                    operation method route-path member oa authorize op-name))
             (validate-p (and (plist-get oa :validate-contracts) t))
             (op (webx-http-operation-create
                  :id (plist-get meta :operation-id)
                  :method method
                  :path route-path
                  :handler handler
                  :summary (plist-get meta :summary)
                  :tags (plist-get meta :tags)
                  :parameters (plist-get meta :parameters)
                  :request-body (plist-get meta :request-body)
                  :responses (plist-get meta :responses)
                  :security (plist-get meta :security)
                  :authorize authorize
                  :schemas (plist-get meta :schemas)
                  :coverage (if (plist-get oa :exclude) 'excluded 'complete)
                  :validate-runtime validate-p)))
        (webx-route method route-path handler
                    (or op-name (intern (plist-get meta :operation-id)))
                    meta op)))))

(cl-defun webx-resource-routes (path &key list get create replace update delete
                                     authorize name openapi)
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
request query; no storage or in-memory scan is imposed by this helper.
NAME optionally supplies a base prefix for route and operation IDs.
OPENAPI optionally attaches a plist of OpenAPI metadata and retains a
`webx-http-operation' descriptor on each generated route."
  (unless (and (stringp path)
               (string-match-p "\\`/[^:*?#[:space:]]+\\'" path)
               (not (string-suffix-p "/" path)))
    (user-error "Resource path must be an absolute literal without trailing slash"))
  (when (and (or create replace update delete) (not (functionp authorize)))
    (user-error "Resource writes require an authorization function"))
  (when (and authorize (not (functionp authorize)))
    (user-error "Resource authorization must be a function"))
  (when (and openapi (not (webx--plist-p openapi)))
    (user-error "Resource :openapi option must be a plist"))
  (let ((base-name (or name (plist-get openapi :operation-prefix))))
    (delq nil
          (mapcar
           (lambda (spec)
             (pcase-let ((`(,operation ,method ,member ,callback) spec))
               (when callback
                 (unless (functionp callback)
                   (user-error "Resource callback %s must be a function"
                               operation))
                 (webx-resource--compile-one
                  operation method path member callback authorize
                  openapi base-name))))
           `((:list GET nil ,list) (:create POST nil ,create)
             (:get GET t ,get) (:replace PUT t ,replace)
             (:update PATCH t ,update) (:delete DELETE t ,delete))))))

(provide 'webx-resource)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-resource.el ends here
