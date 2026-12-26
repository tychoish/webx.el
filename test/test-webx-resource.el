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

(provide 'test-webx-resource)
;;; test-webx-resource.el ends here
