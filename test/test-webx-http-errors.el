;;; test-webx-http-errors.el --- HTTP error contracts -*- lexical-binding: t; -*-
;;; Commentary:
;; Client input failures and method discovery through the dispatcher.
;;; Code:
(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx)

(ert-deftest webx-http-client-errors ()
  (dolist (handler (list (lambda (_req) (user-error "Invalid filter"))
                         (lambda (req) (webx-request-json req))))
    (let ((response (webx-dispatch
                     (list (webx-route 'POST "/" handler))
                     (webx-request-create :method 'POST :body "{"))))
      (should (= 400 (webx-response-status response))))))

(ert-deftest webx-http-allow-header ()
  (let ((routes (list (webx-route 'GET "/items/:id" #'ignore)
                      (webx-route 'PATCH "/items/:id" #'ignore)
                      (webx-route 'GET "/items/:id" #'ignore)
                      (webx-route 'DELETE "/other" #'ignore))))
    (let ((response (webx-dispatch routes (webx-request-create
                                          :method 'PUT :path "/items/1"))))
      (should (= 405 (webx-response-status response)))
      (should (equal "GET, HEAD, PATCH"
                     (cdr (assoc "Allow" (webx-response-headers response))))))))

(ert-deftest webx-http-json-array-roundtrip ()
  (let* ((body "{\"tags\":[\"a\",\"b\"],\"empty\":[]}")
         (parsed (webx-request-json (webx-request-create :body body) 'array))
         (response (webx-json parsed)))
    (should (equal ["a" "b"] (plist-get parsed :tags)))
    (should (equal [] (plist-get parsed :empty)))
    (should (equal parsed (json-parse-string (webx-response-body response)
                                            :object-type 'plist)))))

(provide 'test-webx-http-errors)
;;; test-webx-http-errors.el ends here
