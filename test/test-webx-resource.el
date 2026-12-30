;;; test-webx-resource.el --- Resource route contracts -*- lexical-binding: t; -*-
;;; Commentary:
;; Exercise generated routes through the ordinary dispatcher.
;;; Code:
(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx-resource)

(ert-deftest webx-resource-read-and-errors ()
  (let ((routes (webx-resource-routes
                 "/api/notes"
                 :list (lambda (_req) [])
                 :get (lambda (req)
                        (when (equal (webx-request-param req "id") "1")
                          '(:id "1" :title "Note"))))))
    (dolist (case '((GET "/api/notes" 200 "[]")
                    (GET "/api/notes/1" 200 "Note")
                    (GET "/api/notes/missing" 404 "Not found")
                    (DELETE "/api/notes/1" 405 "Method not allowed")
                    (GET "/elsewhere" 404 "Not found")))
      (let ((response (webx-dispatch
                       routes (webx-request-create :method (nth 0 case)
                                                  :path (nth 1 case)))))
        (should (= (nth 2 case) (webx-response-status response)))
        (should (string-search (nth 3 case) (webx-response-body response)))))))

(ert-deftest webx-resource-write-and-authorization ()
  (let* ((called nil)
         (routes (webx-resource-routes
                  "/api/notes" :authorize (lambda (req)
                                            (webx-request-header req "X-Test"))
                  :create (lambda (_req) (setq called t) '(:id "1"))
                  :replace (lambda (_req) '(:id "1" :title "Replaced"))
                  :update (lambda (_req) '(:id "1" :title "Updated"))
                  :delete (lambda (_req) nil))))
    (should (= 403 (webx-response-status
                    (webx-dispatch routes (webx-request-create
                                          :method 'POST :path "/api/notes")))))
    (should-not called)
    (dolist (case '((POST "/api/notes" 201) (PUT "/api/notes/1" 200)
                    (PATCH "/api/notes/1" 200) (DELETE "/api/notes/1" 204)))
      (let ((response (webx-dispatch
                       routes (webx-request-create
                               :method (nth 0 case) :path (nth 1 case)
                               :headers '(("X-Test" . "yes"))))))
        (should (= (nth 2 case) (webx-response-status response)))
        (when (= 204 (webx-response-status response))
          (should (equal "" (webx-response-body response))))))))

(ert-deftest webx-resource-validates-boundary ()
  (should-error (webx-resource-routes "relative" :list #'ignore)
                :type 'user-error)
  (should-error (webx-resource-routes "/notes" :create #'ignore)
                :type 'user-error)
  (let* ((routes (webx-resource-routes
                  "/notes" :get (lambda (_req) (webx-error 410 "Gone")))))
    (should (= 410 (webx-response-status
                    (webx-dispatch routes (webx-request-create
                                          :method 'GET :path "/notes/1")))))))

(ert-deftest webx-resource-openapi-metadata-and-contracts ()
  (let* ((item-schema '(:type "object" :required ("id") :properties (:id (:type "string"))))
         (routes (webx-resource-routes
                  "/api/widgets"
                  :name 'widgets
                  :authorize (lambda (r) (webx-request-header r "X-Auth"))
                  :list (lambda (_r) [])
                  :create (lambda (_r) '(:id "w1"))
                  :get (lambda (_r) '(:id "w1"))
                  :delete (lambda (_r) nil)
                  :openapi `(:tags ("widgets")
                             :summary-prefix "widgets"
                             :item-schema ,item-schema
                             :create-schema ,item-schema))))
    (should (= 4 (length routes)))
    (let ((list-r (seq-find (lambda (r) (eq (webx-route-name r) 'widgets-list)) routes))
          (get-r (seq-find (lambda (r) (eq (webx-route-name r) 'widgets-get)) routes))
          (del-r (seq-find (lambda (r) (eq (webx-route-name r) 'widgets-delete)) routes)))
      (should list-r)
      (should get-r)
      (should del-r)
      (should (webx-http-operation-p (webx-route-operation get-r)))
      (should (equal '("widgets") (plist-get (webx-route-openapi list-r) :tags)))
      (should (assoc "403" (plist-get (webx-route-openapi get-r) :responses)))
      (should (assoc "404" (plist-get (webx-route-openapi get-r) :responses)))
      (should (assoc "204" (plist-get (webx-route-openapi del-r) :responses))))
    ;; Default routes without :openapi keep nil metadata and operation.
    (let ((plain (car (webx-resource-routes "/plain" :list (lambda (_r) [])))))
      (should-not (webx-route-openapi plain))
      (should-not (webx-route-operation plain)))))

(provide 'test-webx-resource)
;;; test-webx-resource.el ends here
