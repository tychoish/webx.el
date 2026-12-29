;;; webx-apps.el --- Central app registry, prefix router, and launcher -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Hosts multiple Emacs web applications on a single shared
;; `webx-server' instance routed by mount prefix (for example `/denote'
;; and `/capture').  Serves a mobile-ready launcher page at `/', static
;; Eliscript runtime assets under `/_webx/assets/', and provides an
;; `annotated-completing-read' selector (`webx-apps-select') to start
;; and open registered applications.

;;; Code:

(require 'annotated-completing-read)
(require 'browse-url)
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'webx)
(require 'webx-css)
(require 'webx-dom)
(require 'webx-server)
(require 'webx-tailnet)
(require 'webx-view)

(defconst webx-apps--reserved-prefixes '("" "/" "/_webx")
  "Mount prefixes reserved by `webx-apps' itself.")

(cl-defstruct (webx-app
               (:constructor webx-app--create))
  "Descriptor for an application mounted in `webx-apps-registry'."
  (name nil :documentation "Symbol naming the application.")
  (title "" :documentation "Display title for launcher cards.")
  (prefix "" :documentation "Normalized mount prefix, e.g. \"/denote\".")
  (description "" :documentation "Short summary shown in UI and ACR.")
  (routes nil :documentation "List of `webx-route' objects.")
  (ws-topics nil :documentation "Optional list of WebSocket topic names.")
  (ws-handler nil :documentation "Optional (CLIENT TEXT HUB) WS callback.")
  (stylesheet nil :documentation "Optional `webx-css' rule list.")
  (static-dir nil :documentation "Optional directory for `/static/*' assets.")
  (enabled-p t :documentation "Non-nil when app is active for dispatch.")
  (enabled-predicate nil :documentation "Optional zero-arg predicate for automatic startup.")
  (on-start nil :documentation "Optional callback (HUB) invoked when the app starts.")
  (on-stop nil :documentation "Optional zero-arg callback invoked when the app stops.")
  (started-p nil :documentation "Non-nil while the app's `:on-start' lifecycle is active."))

(defcustom webx-service-modules nil
  "List of webx application modules to require via `webx-apps-load-all'.
External packages register themselves with `webx-apps-register' when loaded."
  :type '(repeat symbol)
  :group 'webx)

(defvar webx-apps-registry (make-hash-table :test #'eq)
  "Hash table mapping app name symbols to `webx-app' structs.")

(defvar webx-apps--server nil
  "Active shared `webx-server' instance managed by `webx-apps'.")

(defun webx-apps--normalize-prefix (prefix)
  "Normalize mount PREFIX and reject reserved values."
  (let* ((trimmed (string-trim (or prefix "")))
         (with-slash (if (string-prefix-p "/" trimmed)
                         trimmed
                       (concat "/" trimmed)))
         (clean (string-remove-suffix "/" with-slash)))
    (when (or (member clean webx-apps--reserved-prefixes)
              (string-prefix-p "/_webx/" clean))
      (user-error "Reserved webx mount prefix: %S" prefix))
    clean))

(defun webx-apps--prefix-owner (prefix)
  "Return the app symbol owning PREFIX in `webx-apps-registry', or nil."
  (when-let* ((app (seq-find (lambda (entry)
                               (string= (webx-app-prefix entry) prefix))
                             (map-values webx-apps-registry))))
    (webx-app-name app)))

;;;###autoload
(cl-defun webx-apps-register (name &key title prefix description routes
                                   ws-topics ws-handler stylesheet
                                   static-dir (enabled-p t)
                                   enabled-predicate on-start on-stop)
  "Register application NAME in `webx-apps-registry' and return it.
PREFIX defaults to \"/NAME\".  Rejects reserved prefixes and
prefixes already owned by another app with `user-error'.
Re-registering NAME replaces its existing entry.  Loading a package
and calling this function never starts the shared server or runs
ON-START.

TITLE, DESCRIPTION, ROUTES, WS-TOPICS, WS-HANDLER, STYLESHEET,
STATIC-DIR, ENABLED-P, ENABLED-PREDICATE, ON-START, and ON-STOP
configure the `webx-app' descriptor."
  (let* ((norm-prefix (webx-apps--normalize-prefix
                       (or prefix (format "/%s" name))))
         (owner (webx-apps--prefix-owner norm-prefix)))
    (when (and owner (not (eq owner name)))
      (user-error "Prefix %s is already registered by %s" norm-prefix owner))
    (let* ((existing (map-elt webx-apps-registry name))
           (app (webx-app--create
                 :name name
                 :title (or title (symbol-name name))
                 :prefix norm-prefix
                 :description (or description "")
                 :routes routes
                 :ws-topics ws-topics
                 :ws-handler ws-handler
                 :stylesheet stylesheet
                 :static-dir static-dir
                 :enabled-p enabled-p
                 :enabled-predicate enabled-predicate
                 :on-start on-start
                 :on-stop on-stop
                 :started-p (and existing (webx-app-started-p existing)))))
      (setf (map-elt webx-apps-registry name) app)
      app)))

(defun webx-apps--run-on-start (app hub &optional force)
  "Run APP's `:on-start' callback with HUB when not already started.
When FORCE is nil, skip disabled apps or apps whose
`:enabled-predicate' returns nil."
  (let ((pred (webx-app-enabled-predicate app)))
    (when (and (not (webx-app-started-p app))
               (or force
                   (and (webx-app-enabled-p app)
                        (or (null pred) (funcall pred)))))
      (condition-case err
          (progn
            (when-let* ((fn (webx-app-on-start app)))
              (funcall fn hub))
            (setf (webx-app-started-p app) t))
        (error
         (display-warning
          'webx
          (format "Failed to start webx app %s: %s"
                  (webx-app-name app) (error-message-string err))
          :warning))))))

(defun webx-apps--run-on-stop (app)
  "Run APP's `:on-stop' callback when APP is currently started."
  (when (webx-app-started-p app)
    (condition-case err
        (when-let* ((fn (webx-app-on-stop app)))
          (funcall fn))
      (error
       (display-warning
        'webx
        (format "Failed to stop webx app %s: %s"
                (webx-app-name app) (error-message-string err))
        :warning)))
    (setf (webx-app-started-p app) nil)))

(defun webx-apps--resolve (name-or-app)
  "Resolve NAME-OR-APP symbol or struct to a registered `webx-app'."
  (cond
   ((webx-app-p name-or-app) name-or-app)
   ((symbolp name-or-app) (webx-apps-get name-or-app))
   ((stringp name-or-app) (webx-apps-get (intern name-or-app)))))

(defun webx-apps-unregister (name)
  "Stop APP if active and remove app NAME from `webx-apps-registry'."
  (when-let* ((app (map-elt webx-apps-registry name)))
    (webx-apps--run-on-stop app))
  (map-delete webx-apps-registry name))

(defun webx-apps-get (name)
  "Return the `webx-app' registered under symbol NAME, or nil."
  (map-elt webx-apps-registry name))

(defun webx-apps-list ()
  "Return all registered `webx-app' structs sorted by name."
  (seq-sort-by (lambda (app) (symbol-name (webx-app-name app)))
               #'string<
               (map-values webx-apps-registry)))

(defun webx-apps-match (path)
  "Return (APP . RELATIVE-PATH) for the longest enabled match of PATH.
Requires an exact prefix match or a `/' segment boundary so
`/denote' does not match `/denote-extra'."
  (let ((candidates
         (seq-sort-by (lambda (app) (length (webx-app-prefix app)))
                      #'>
                      (seq-filter #'webx-app-enabled-p
                                  (map-values webx-apps-registry)))))
    (seq-some
     (lambda (app)
       (let ((prefix (webx-app-prefix app)))
         (cond
          ((string= path prefix)
           (cons app "/"))
          ((string-prefix-p (concat prefix "/") path)
           (cons app (substring path (length prefix)))))))
     candidates)))

(defun webx-apps--assets-dir ()
  "Return the path to `webx's committed `assets/dist' directory."
  (let ((base (file-name-directory
               (or (locate-library "webx")
                   load-file-name
                   default-directory))))
    (expand-file-name "assets/dist" base)))

(defun webx-apps-launcher-html ()
  "Render the root `/' app launcher page as an HTML5 string."
  (let* ((apps (seq-filter #'webx-app-enabled-p (webx-apps-list)))
         (cards (if apps
                    (seq-map (lambda (app)
                               (webx-dom-card
                                (webx-app-title app)
                                (webx-app-description app)
                                :href (concat (webx-app-prefix app) "/")
                                :action-label (format "Open %s"
                                                      (webx-app-title app))))
                             apps)
                  (list (webx-dom-card "No apps registered"
                                       "Register an app with webx-apps-register.")))))
    (webx-dom-render
     (webx-dom-page
      :title "webx apps"
      :head-extra (webx-view-font-head)
      :styles (list
               (webx-view-stylesheet)
               '(("body" (font-family . "var(--font-serif)")
                  (background . "var(--bg-main)") (color . "var(--fg-main)"))
                 (".webx-header" (height . "56px") (display . "flex") (align-items . "center")
                  (justify-content . "flex-start") (gap . "12px") (padding . "0 20px")
                  (background . "var(--bg-panel)")
                  (border-bottom . "1px solid var(--border)"))
                 (".webx-header-subtitle" (font-size . "13px") (color . "var(--fg-muted)")
                  (margin . "0"))
                 (".webx-main" (padding . "20px 24px"))
                 (".webx-grid" (display . "grid") (gap . "16px")
                  (grid-template-columns . "repeat(auto-fill,minmax(260px,1fr))"))
                 (".webx-card" (display . "flex") (flex-direction . "column")
                  (align-items . "center") (text-align . "center") (gap . "8px")
                  (padding . "16px 18px") (border . "1px solid var(--border)")
                  (border-radius . "var(--radius)") (background . "var(--bg-panel)")
                  (box-shadow . "0 1px 2px rgba(0,0,0,0.04)"))
                 (".webx-card h2,.webx-card h3" (margin . "0") (font-size . "20px"))
                 (".webx-card h2 a,.webx-card h3 a" (color . "inherit")
                  (text-decoration . "none"))
                 (".webx-card h2 a:hover,.webx-card h3 a:hover"
                  (text-decoration . "underline"))
                 (".webx-card p" (margin . "0 0 4px") (color . "var(--fg-muted)")
                  (line-height . "1.45"))
                 (".webx-card .webx-btn" (display . "inline-flex") (align-items . "center")
                  (justify-content . "center") (min-height . "var(--tap-min)")
                  (padding . "8px 18px") (border-radius . "6px")
                  (border . "1px solid var(--accent)")
                  (background . "var(--bg-button)") (color . "var(--fg-button)")
                  (font-size . "14px") (font-weight . "600")
                  (text-decoration . "none") (margin-top . "4px"))
                 (".webx-card .webx-btn:hover,.webx-card .webx-btn:focus-visible"
                  (background . "var(--accent-strong)")
                  (border-color . "var(--accent-strong)"))))
      :header `(header ((class . "webx-header"))
                       (a ((class . "webx-brand") (href . "/"))
                          (span ((class . "webx-logo-mark") (aria-hidden . "true")) "w.")
                          (span ((class . "webx-wordmark")) "webx"))
                       (p ((class . "webx-header-subtitle")) "Registered Emacs web applications"))
      :body `(section ((class . "webx-grid")) ,@cards)))))

(defun webx-apps--dispatch-app (app rel-path request)
  "Dispatch REQUEST with stripped REL-PATH to matched APP."
  ;; Invariant: `webx-request-copy' is shallow, so `sub-req' shares
  ;; REQUEST's non-nil state plist; mutations in `webx-dispatch' or
  ;; handlers propagate `:route', `:route-name', `:route-prefix', and
  ;; `:suppress-log' back to `webx-server--finish-telemetry'.
  (let ((sub-req (webx-request-copy request)))
    (setf (webx-request-prefix sub-req) (webx-app-prefix app))
    (setf (webx-request-path sub-req) rel-path)
    (if (and (webx-app-static-dir app)
             (string-prefix-p "/static/" rel-path))
        (progn
          (setf (webx-request-params sub-req)
                (list (cons "path" (string-remove-prefix "/static/" rel-path))))
          (funcall (webx-static-handler (webx-app-static-dir app)) sub-req))
      (webx-dispatch (webx-app-routes app) sub-req))))

(defun webx-apps--dispatch (request)
  "Route REQUEST to `/', `/_webx/assets/*', or a registered app."
  (let ((path (webx-request-path request)))
    (cond
     ((or (string= path "/") (string= path "/index.html"))
      (webx-html (webx-apps-launcher-html)))
     ((string-prefix-p "/_webx/assets/" path)
      (let ((asset-req (webx-request-copy request)))
        (setf (webx-request-params asset-req)
              (list (cons "path" (string-remove-prefix "/_webx/assets/" path))))
        (funcall (webx-static-handler (webx-apps--assets-dir)) asset-req)))
     ((when-let* ((matched (webx-apps-match path)))
        (webx-apps--dispatch-app (car matched) (cdr matched) request)))
     (t (webx-error 404 "Not found")))))

(defun webx-apps--hub-on-message (client text hub)
  "Dispatch WebSocket TEXT frame from CLIENT in HUB to registered apps."
  (seq-some (lambda (app)
              (when-let* ((handler (and (webx-app-enabled-p app)
                                        (webx-app-ws-handler app))))
                (funcall handler client text hub)))
            (webx-apps-list)))

;;;###autoload
(cl-defun webx-apps-load-all (&optional (modules webx-service-modules modules-p))
  "Load webx app MODULES so they register in `webx-apps-registry'.
MODULES defaults to `webx-service-modules'.  Reports missing or
failing modules via `display-warning' instead of silently ignoring them."
  (interactive)
  (let ((mods (if modules-p modules webx-service-modules)))
    (dolist (mod mods)
      (condition-case err
          (require mod)
        (error
         (display-warning
          'webx
          (format "Could not load webx service module %s: %s"
                  mod (error-message-string err))
          :warning)))))
  (mapcar #'webx-app-name (webx-apps-list)))

;;;###autoload
(cl-defun webx-apps-start (&key host port mode allowed-origins (ws-path "/ws"))
  "Start the shared `webx-apps' server and active registered apps.
HOST defaults to `(webx-tailnet-bind-host MODE)'.  PORT defaults
to `webx-port' (pass 0 for an ephemeral port).  ALLOWED-ORIGINS
and WS-PATH configure CSRF and WebSocket upgrades."
  (when webx-apps--server
    (webx-apps-stop))
  (let* ((bind-host (or host (webx-tailnet-bind-host mode)))
         (bind-port (or port webx-port))
         (hub (webx-ws-hub-create :on-message #'webx-apps--hub-on-message))
         (mw (webx-tailnet-middleware :mode mode
                                      :allowed-origins allowed-origins))
         (ws-auth (lambda (req)
                    (webx-tailnet-ws-origin-allowed-p req allowed-origins)))
         (server (webx-server-start
                  :host bind-host
                  :port bind-port
                  :handler #'webx-apps--dispatch
                  :middleware (list mw)
                  :ws-hub hub
                  :ws-path ws-path
                  :ws-auth-fn ws-auth)))
    (setq webx-apps--server server)
    (dolist (app (webx-apps-list))
      (webx-apps--run-on-start app hub))
    server))

;;;###autoload
(cl-defun webx-apps-start-all (&key (modules webx-service-modules modules-p)
                                    host port mode allowed-origins (ws-path "/ws"))
  "Load MODULES and start the shared `webx-apps' server and enabled apps."
  (interactive)
  (if modules-p
      (webx-apps-load-all modules)
    (when (null (webx-apps-list))
      (webx-apps-load-all)))
  (webx-apps-start :host host :port port :mode mode
                   :allowed-origins allowed-origins :ws-path ws-path))

;;;###autoload
(cl-defun webx-apps-restart-all (&key (modules webx-service-modules modules-p)
                                      host port mode allowed-origins (ws-path "/ws"))
  "Stop and restart the shared `webx-apps' server and registered apps."
  (interactive)
  (webx-apps-stop)
  (if modules-p
      (webx-apps-start-all :modules modules :host host :port port :mode mode
                           :allowed-origins allowed-origins :ws-path ws-path)
    (webx-apps-start-all :host host :port port :mode mode
                         :allowed-origins allowed-origins :ws-path ws-path)))

;;;###autoload
(defun webx-apps-start-app (name-or-app)
  "Enable NAME-OR-APP, ensure the shared server is running, and start it."
  (interactive
   (list (intern (completing-read "Start webx app: "
                                  (mapcar (lambda (app)
                                            (symbol-name (webx-app-name app)))
                                          (webx-apps-list))
                                  nil t))))
  (let ((app (or (webx-apps--resolve name-or-app)
                 (user-error "Unknown webx app: %S" name-or-app))))
    (setf (webx-app-enabled-p app) t)
    (unless webx-apps--server
      (webx-apps-start))
    (webx-apps--run-on-start app (webx-apps-ws-hub) t)
    app))

;;;###autoload
(defun webx-apps-stop-app (name-or-app)
  "Run `:on-stop' for active NAME-OR-APP without stopping the shared server."
  (interactive
   (list (intern (completing-read "Stop webx app: "
                                  (mapcar (lambda (app)
                                            (symbol-name (webx-app-name app)))
                                          (webx-apps-list))
                                  nil t))))
  (let ((app (or (webx-apps--resolve name-or-app)
                 (user-error "Unknown webx app: %S" name-or-app))))
    (webx-apps--run-on-stop app)
    app))

(defun webx-apps-ws-hub ()
  "Return the active shared `webx-ws-hub' instance, or nil when stopped."
  (and webx-apps--server (webx-server-ws-hub webx-apps--server)))

(defun webx-apps-broadcast (topic payload)
  "Broadcast PAYLOAD on TOPIC via the active shared WebSocket hub.
Returns the number of clients that received the frame, or 0 when
the shared server is not running."
  (if-let* ((hub (webx-apps-ws-hub)))
      (webx-ws-broadcast hub topic payload)
    0))

;;;###autoload
(defun webx-apps-stop ()
  "Stop all active registered apps and the shared `webx-apps' server."
  (interactive)
  (dolist (app (webx-apps-list))
    (webx-apps--run-on-stop app))
  (when webx-apps--server
    (webx-server-stop webx-apps--server)
    (setq webx-apps--server nil)))

(defun webx-apps-url (&optional app-name)
  "Return the URL for the shared server or registered APP-NAME."
  (let* ((port (if webx-apps--server
                   (webx-server-port webx-apps--server)
                 webx-port))
         (base (string-remove-suffix "/" (webx-tailnet-public-url port)))
         (app (when app-name (webx-apps-get app-name))))
    (if app
        (concat base (webx-app-prefix app) "/")
      (concat base "/"))))

;;;###autoload
(defun webx-apps-open (&optional app-name)
  "Open APP-NAME (or the root launcher) in the default browser."
  (interactive)
  (browse-url (webx-apps-url app-name)))

;;;###autoload
(defun webx-apps-select ()
  "Select a registered webx app with completion and open it.
Starts the shared server if it is not already running."
  (interactive)
  (let ((apps (webx-apps-list)))
    (unless apps
      (user-error "No webx applications are registered"))
    (let* ((status (if webx-apps--server "running" "stopped"))
           (table (seq-map
                   (lambda (app)
                     (cons (symbol-name (webx-app-name app))
                           (format "%-16s  [%s]  %s"
                                   (webx-app-prefix app)
                                   status
                                   (webx-app-description app))))
                   apps))
           (choice (annotated-completing-read
                    table
                    :prompt "Webx app: "
                    :require-match t
                    :category 'webx-app
                    :or-nil t)))
      (when choice
        (let ((app-name (intern choice)))
          (unless webx-apps--server
            (webx-apps-start))
          (when-let* ((app (webx-apps-get app-name)))
            (webx-apps--run-on-start app (webx-apps-ws-hub) t))
          (webx-apps-open app-name)
          app-name)))))

(provide 'webx-apps)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-apps.el ends here
