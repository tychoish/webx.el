;;; test-webx-http.el --- Tests for webx-http operations and codecs -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Tests operation registration validation, effective framework outcomes,
;; request codecs (path/query/header/JSON/form parity), 400/415/403
;; enforcement, response contract validation, and form binding specs.

;;; Code:

(require 'ert)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx-http)

(ert-deftest test-webx-http-registration-validation ()
  "Reject duplicate IDs, ambiguous paths, bad path params, and conflicts."
  (let ((op1 (webx-http-operation-create
              :id 'items-get
              :method 'GET
              :path "/items/:id"
              :handler (lambda (_r) (webx-json '(:id "1"))))))
    (should (equal "items-get" (webx-http-operation-id op1)))
    (should (assoc "400" (webx-http-operation-effective-responses op1)))
    (should (assoc "500" (webx-http-operation-effective-responses op1)))
    ;; Duplicate ID rejected.
    (should-error
     (webx-http-compile-operations
      (list op1
            (webx-http-operation-create :id 'items-get :method 'GET :path "/other"
                                        :handler #'ignore)))
     :type 'user-error)
    ;; Ambiguous normalized method/path rejected.
    (should-error
     (webx-http-compile-operations
      (list op1
            (webx-http-operation-create :id 'items-get-alt :method 'GET :path "/items/:other"
                                        :handler #'ignore)))
     :type 'user-error)
    ;; Declared path parameter missing from pattern rejected.
    (should-error
     (webx-http-operation-create
      :id 'bad-param :method 'GET :path "/items"
      :parameters '((:name "id" :in path)))
     :type 'user-error)
    ;; Framework JSON error contract conflict rejected.
    (should-error
     (webx-http-operation-create
      :id 'conflict :method 'GET :path "/items/:id"
      :responses '(("400" . (:content (("text/html" . nil))))))
     :type 'user-error)
    ;; Unsupported query style rejected.
    (should-error
     (webx-http-operation-create
      :id 'bad-style :method 'GET :path "/search"
      :parameters '((:name "q" :in query :style "pipeDelimited")))
     :type 'user-error)))

(ert-deftest test-webx-http-query-and-body-codec-parity ()
  "Decode repeated query keys and achieve JSON vs form-urlencoded parity."
  (let* ((item-schema '(:type "object"
                        :required ("title" "count")
                        :properties (:title (:type "string" :minLength 1)
                                     :count (:type "integer" :minimum 1)
                                     :active (:type "boolean")
                                     :tags (:type "array" :items (:type "string")))))
         (search-op (webx-http-operation-create
                     :id 'notes-search :method 'GET :path "/notes"
                     :parameters '((:name "tag" :in query :explode t
                                    :schema (:type "array" :items (:type "string")))
                                   (:name "limit" :in query :default 10
                                    :schema (:type "integer" :minimum 1 :maximum 50)))
                     :responses `(("200" . (:content (("application/json" . (:schema (:type "object")))))))
                     :handler (lambda (req)
                                (let ((in (webx-http-input req)))
                                  (webx-response-create
                                   :status 200
                                   :headers '(("Content-Type" . "application/json"))
                                   :body (webx-schema-encode (plist-get in :query)))))))
         (create-op (webx-http-operation-create
                     :id 'notes-create :method 'POST :path "/notes"
                     :request-body `(:required t
                                     :content (("application/json" . (:schema ,item-schema))
                                               ("application/x-www-form-urlencoded" . (:schema ,item-schema))))
                     :responses `(("201" . (:content (("application/json" . (:schema ,item-schema))))))
                     :handler (lambda (req)
                                (webx-response-create
                                 :status 201
                                 :headers '(("Content-Type" . "application/json"))
                                 :body (webx-schema-encode
                                        (plist-get (webx-http-input req) :body))))))
         (routes (webx-http-compile-operations (list search-op create-op))))
    ;; Repeated query keys + default limit.
    (let ((r (webx-dispatch routes (webx-request-create
                                    :method 'GET :path "/notes"
                                    :query '(("tag" . "emacs") ("tag" . "webx"))))))
      (should (= 200 (webx-response-status r)))
      (let ((data (webx-schema-decode (webx-response-body r))))
        (should (equal ["emacs" "webx"] (map-elt data "tag")))
        (should (= 10 (map-elt data "limit")))))
    ;; JSON and form-urlencoded decode to identical domain objects.
    (let ((r-json (webx-dispatch
                   routes
                   (webx-request-create
                    :method 'POST :path "/notes"
                    :headers '(("Content-Type" . "application/json"))
                    :body "{\"title\":\"Hello\",\"count\":2,\"active\":true,\"tags\":[\"a\",\"b\"]}")))
          (r-form (webx-dispatch
                   routes
                   (webx-request-create
                    :method 'POST :path "/notes"
                    :headers '(("Content-Type" . "application/x-www-form-urlencoded"))
                    :body "title=Hello&count=2&active=true&tags=a&tags=b"))))
      (should (= 201 (webx-response-status r-json)))
      (should (= 201 (webx-response-status r-form)))
      (should (webx-schema-json-equal-p
               (webx-schema-decode (webx-response-body r-json))
               (webx-schema-decode (webx-response-body r-form)))))
    ;; Unsupported media type -> 415.
    (let ((r-415 (webx-dispatch
                  routes
                  (webx-request-create
                   :method 'POST :path "/notes"
                   :headers '(("Content-Type" . "text/plain"))
                   :body "hello"))))
      (should (= 415 (webx-response-status r-415))))
    ;; Invalid input -> 400 JSON error envelope with details.
    (let ((r-400 (webx-dispatch
                  routes
                  (webx-request-create
                   :method 'POST :path "/notes"
                   :headers '(("Content-Type" . "application/json"))
                   :body "{\"title\":\"\",\"count\":0}"))))
      (should (= 400 (webx-response-status r-400)))
      (let ((body (webx-schema-decode (webx-response-body r-400))))
        (should (stringp (map-elt body "error")))
        (should (> (length (map-elt body "details")) 0))))))

(ert-deftest test-webx-http-output-contract-and-auth ()
  "Enforce authorization 403 and reject invalid handler output with 500."
  (let* ((op-bad-out (webx-http-operation-create
                      :id 'bad-out :method 'GET :path "/bad"
                      :responses '(("200" . (:content (("application/json" .
                                                        (:schema (:type "object" :required ("ok"))))))))
                      :handler (lambda (_r) (webx-json '(:wrong 1)))))
         (op-auth (webx-http-operation-create
                   :id 'secret :method 'POST :path "/secret"
                   :authorize (lambda (r) (webx-request-header r "X-Auth"))
                   :responses '(("200" . (:content (("application/json" . (:schema (:type "object")))))))
                   :handler (lambda (_r) (webx-json '(:ok t)))))
         (routes (webx-http-compile-operations (list op-bad-out op-auth))))
    (let ((r (webx-dispatch routes (webx-request-create :method 'GET :path "/bad"))))
      (should (= 500 (webx-response-status r)))
      (should-not (string-search "wrong" (webx-response-body r))))
    (should (= 403 (webx-response-status
                    (webx-dispatch routes (webx-request-create :method 'POST :path "/secret")))))
    (should (= 200 (webx-response-status
                    (webx-dispatch routes (webx-request-create
                                           :method 'POST :path "/secret"
                                           :headers '(("X-Auth" . "yes")))))))))

(ert-deftest test-webx-http-form-spec ()
  "Derive GET/POST form specs and reject PUT/PATCH/DELETE."
  (let ((get-op (webx-http-operation-create :id 'search :method 'GET :path "/notes"))
        (post-op (webx-http-operation-create
                  :id 'create :method 'POST :path "/notes/:bucket"
                  :request-body '(:content (("application/x-www-form-urlencoded" .
                                             (:schema (:type "object")))))))
        (del-op (webx-http-operation-create :id 'delete :method 'DELETE :path "/notes/:id")))
    (should (equal "get" (plist-get (webx-http-form-spec get-op) :method)))
    (should (equal "/notes/work" (plist-get (webx-http-form-spec post-op '(:bucket "work")) :action)))
    (should (equal "application/x-www-form-urlencoded"
                   (plist-get (webx-http-form-spec post-op '(:bucket "work")) :enctype)))
    (should-error (webx-http-form-spec del-op '(:id "1")) :type 'user-error)))

(provide 'test-webx-http)
;;; test-webx-http.el ends here
