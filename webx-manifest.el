;;; webx-manifest.el --- Installable web app manifests -*- lexical-binding: t; -*-

;;; Commentary:
;; Manifest links and mount-relative routes for installable webx apps.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'webx)

(defun webx-manifest-head (prefix)
  "Return a manifest link for mount PREFIX."
  `((link ((rel . "manifest")
           (href . ,(concat (string-remove-suffix "/" prefix)
                            "/manifest.webmanifest"))))))

(cl-defun webx-manifest-routes (&key name short-name icons
                                     (display "standalone")
                                     theme-color background-color)
  "Return install manifest and icon routes for an app.
NAME and SHORT-NAME identify the app.  ICONS is a list of plists
with :path (mount-relative URL beginning with slash), :file (absolute
file path), :sizes, :type, and optional :purpose.  DISPLAY defaults to
standalone.  THEME-COLOR and BACKGROUND-COLOR are optional CSS colors.
The request's mount prefix determines the manifest scope and start URL."
  (unless (and (stringp name) (stringp short-name) icons)
    (error "Manifest needs a name, short name, and icons"))
  (dolist (icon icons)
    (unless (and (stringp (plist-get icon :path))
                 (string-prefix-p "/" (plist-get icon :path))
                 (file-name-absolute-p (plist-get icon :file))
                 (stringp (plist-get icon :sizes))
                 (stringp (plist-get icon :type)))
      (error "Invalid manifest icon: %S" icon)))
  (cons
   (webx-route
    'GET "/manifest.webmanifest"
    (lambda (request)
      (let* ((base (string-remove-suffix "/" (webx-request-prefix request)))
             (root (concat base "/"))
             (entries (mapcar
                       (lambda (icon)
                         (let ((entry (list :src (concat base (plist-get icon :path))
                                            :sizes (plist-get icon :sizes)
                                            :type (plist-get icon :type))))
                           (when (plist-get icon :purpose)
                             (setq entry (append entry (list :purpose (plist-get icon :purpose)))))
                           entry))
                       icons))
             (manifest (list :id root :name name :short_name short-name
                             :start_url root :scope root :display display
                             :icons (vconcat entries))))
        (when theme-color (setq manifest (append manifest (list :theme_color theme-color))))
        (when background-color
          (setq manifest (append manifest (list :background_color background-color))))
        (webx-response-create
         :headers '(("Content-Type" . "application/manifest+json"))
         :body (json-serialize manifest))))
    'webx-manifest)
   (mapcar (lambda (icon)
             (let ((file (plist-get icon :file))
                   (type (plist-get icon :type)))
               (webx-route 'GET (plist-get icon :path)
                           (lambda (_request)
                             (webx-response-create
                              :headers (list (cons "Content-Type" type)) :file file)))))
           icons)))

(provide 'webx-manifest)
;;; webx-manifest.el ends here
