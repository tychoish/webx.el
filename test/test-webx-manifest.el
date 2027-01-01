;;; test-webx-manifest.el --- Tests for web app manifests -*- lexical-binding: t; -*-

;;; Commentary:
;; Verify mount-relative manifests and icon responses.

;;; Code:

(require 'ert)
(require 'json)
(require 'webx-manifest)

(ert-deftest webx-manifest-routes-use-request-prefix ()
  (let* ((file (make-temp-file "webx-icon"))
         (routes (webx-manifest-routes
                  :name "Example App" :short-name "Example"
                  :icons (list (list :path "/icon.png" :file file
                                     :sizes "192x192" :type "image/png")))))
    (unwind-protect
        (let* ((req (webx-request-create :method 'GET :path "/manifest.webmanifest"
                                         :prefix "/nested/app"))
               (response (webx-dispatch routes req))
               (manifest (json-parse-string (webx-response-body response)
                                            :object-type 'plist :array-type 'array))
               (icon (webx-dispatch routes
                                    (webx-request-create :method 'GET :path "/icon.png"))))
          (should (equal (plist-get manifest :scope) "/nested/app/"))
          (should (equal (plist-get manifest :start_url) "/nested/app/"))
          (should (equal (plist-get (aref (plist-get manifest :icons) 0) :src)
                         "/nested/app/icon.png"))
          (should (equal (webx-response-file icon) file))
          (should (equal (cdr (assoc "Content-Type" (webx-response-headers response)))
                         "application/manifest+json"))
          (should (string-search "/nested/app/manifest.webmanifest"
                                 (webx-dom-to-string (car (webx-manifest-head "/nested/app"))))))
      (delete-file file))))

(provide 'test-webx-manifest)
;;; test-webx-manifest.el ends here
