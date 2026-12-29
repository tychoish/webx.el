;;; webx-stats.el --- Service list and request stats views -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Emacs-side `tabulated-list-mode' views modeled after `mcpkit-list-services'
;; and `mcpkit-stats':
;;
;; - `webx-list-services': registered apps, status, prefix, port, routes,
;;   request/error counts, and interactive start/stop/restart/open controls.
;; - `webx-stats': per-endpoint request counts, error rate, average latency,
;;   last run timestamp, and detail inspection.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'webx-apps)
(require 'webx-server)

(cl-defstruct (webx-stats-record
               (:constructor webx-stats-record--create))
  "Aggregated telemetry for one `(APP-PREFIX METHOD PATH)' endpoint."
  (app "" :documentation "App mount prefix or \"/\".")
  (method 'GET :documentation "HTTP method symbol.")
  (path "/" :documentation "Request path string.")
  (calls 0 :documentation "Total request count.")
  (success 0 :documentation "Responses with status < 400.")
  (errors 0 :documentation "Responses with status >= 400.")
  (total-ms 0.0 :documentation "Cumulative duration in milliseconds.")
  (last-status nil :documentation "Most recent HTTP status code.")
  (last-error nil :documentation "Most recent error message, if any.")
  (last-run nil :documentation "ISO-8601 timestamp of most recent call."))

(defcustom webx-stats-max-entries 500
  "Maximum distinct endpoint keys retained in `webx-stats--table'."
  :type 'natnum
  :group 'webx)

(defvar webx-stats--table (make-hash-table :test #'equal)
  "Map from `(APP METHOD PATH)' key to `webx-stats-record'.")

(defun webx-stats--app-prefix (path prefix)
  "Resolve the app prefix string for request PATH and optional PREFIX."
  (cond
   ((and (stringp prefix) (not (string-empty-p prefix))) prefix)
   ((when-let* ((matched (webx-apps-match (or path "/"))))
      (webx-app-prefix (car matched))))
   (t "/")))

(defun webx-stats-record (event)
  "Accumulate telemetry EVENT plist into `webx-stats--table'."
  (let* ((method (or (plist-get event :method) 'GET))
         (path (or (plist-get event :path) "/"))
         (app (webx-stats--app-prefix path (plist-get event :prefix)))
         (status (or (plist-get event :status) 0))
         (dur (or (plist-get event :duration-ms) 0.0))
         (err (plist-get event :error))
         (key (list app method path))
         (existing (map-elt webx-stats--table key))
         (rec (or existing
                  (when (>= (map-length webx-stats--table) webx-stats-max-entries)
                    (setq key (list app method "*other*"))
                    (map-elt webx-stats--table key))
                  (let ((fresh (webx-stats-record--create
                                :app app :method method :path (nth 2 key))))
                    (setf (map-elt webx-stats--table key) fresh)
                    fresh))))
    (cl-incf (webx-stats-record-calls rec))
    (if (or err (<= status 0) (>= status 400))
        (cl-incf (webx-stats-record-errors rec))
      (cl-incf (webx-stats-record-success rec)))
    (cl-incf (webx-stats-record-total-ms rec) (float dur))
    (setf (webx-stats-record-last-status rec) status)
    (when err (setf (webx-stats-record-last-error rec) err))
    (setf (webx-stats-record-last-run rec)
          (format-time-string "%Y-%m-%d %H:%M:%S"))
    rec))

;;;###autoload
(defun webx-stats-install ()
  "Subscribe `webx-stats-record' to `webx-server-request-hook'."
  (add-hook 'webx-server-request-hook #'webx-stats-record))

;;;###autoload
(defun webx-stats-uninstall ()
  "Unsubscribe `webx-stats-record' from `webx-server-request-hook'."
  (remove-hook 'webx-server-request-hook #'webx-stats-record))

;;;###autoload
(defun webx-stats-clear (&optional no-confirm)
  "Clear collected request metrics in `webx-stats--table'.
Skip confirmation when NO-CONFIRM is non-nil or called non-interactively."
  (interactive "P")
  (when (or no-confirm
            (not (called-interactively-p 'interactive))
            (y-or-n-p "Clear all webx request statistics? "))
    (clrhash webx-stats--table)
    (when-let* ((buf (get-buffer "*webx-stats*")))
      (with-current-buffer buf
        (when (derived-mode-p 'webx-stats-mode)
          (webx-stats-refresh))))
    t))

(defun webx-stats--app-totals (prefix)
  "Return (CALLS . ERRORS) aggregated across stats rows for app PREFIX."
  (let ((calls 0)
        (errors 0))
    (map-do (lambda (_key rec)
              (when (equal (webx-stats-record-app rec) prefix)
                (setq calls (+ calls (webx-stats-record-calls rec)))
                (setq errors (+ errors (webx-stats-record-errors rec)))))
            webx-stats--table)
    (cons calls errors)))

(defun webx-stats--service-entries ()
  "Build `tabulated-list-entries' for `webx-service-list-mode'."
  (let ((server-up (and webx-apps--server t))
        (port (if webx-apps--server
                  (number-to-string (webx-server-port webx-apps--server))
                "-")))
    (seq-map
     (lambda (app)
       (let* ((name (webx-app-name app))
              (prefix (webx-app-prefix app))
              (enabled (webx-app-enabled-p app))
              (status (cond
                       ((not enabled) "disabled")
                       (server-up "running")
                       (t "stopped")))
              (routes (number-to-string (length (webx-app-routes app))))
              (totals (webx-stats--app-totals prefix)))
         (list name
               (vector (symbol-name name)
                       status
                       prefix
                       (if (and server-up enabled) port "-")
                       routes
                       (number-to-string (car totals))
                       (number-to-string (cdr totals))
                       (or (webx-app-description app) "")))))
     (webx-apps-list))))

(defun webx-stats--endpoint-entries ()
  "Build `tabulated-list-entries' for `webx-stats-mode'."
  (let (entries)
    (map-do
     (lambda (key rec)
       (let* ((calls (webx-stats-record-calls rec))
              (errs (webx-stats-record-errors rec))
              (err-pct (if (> calls 0) (* 100.0 (/ (float errs) calls)) 0.0))
              (avg-ms (if (> calls 0)
                          (/ (webx-stats-record-total-ms rec) calls)
                        0.0)))
         (push (list key
                     (vector (webx-stats-record-app rec)
                             (symbol-name (webx-stats-record-method rec))
                             (webx-stats-record-path rec)
                             (number-to-string calls)
                             (number-to-string (webx-stats-record-success rec))
                             (number-to-string errs)
                             (format "%.1f%%" err-pct)
                             (format "%.2f" avg-ms)
                             (or (webx-stats-record-last-run rec) "never")))
               entries)))
     webx-stats--table)
    (nreverse entries)))

(defvar-keymap webx-service-list-mode-map
  :doc "Keymap for `webx-service-list-mode'."
  :parent tabulated-list-mode-map
  "g" #'webx-service-list-refresh
  "s" #'webx-service-list-start
  "k" #'webx-service-list-stop
  "r" #'webx-service-list-restart
  "o" #'webx-service-list-open-at-point
  "RET" #'webx-service-list-open-at-point
  "S" #'webx-stats)

;;;###autoload
(define-derived-mode webx-service-list-mode tabulated-list-mode "Webx-Services"
  "Major mode for browsing and controlling registered webx services.

\\{webx-service-list-mode-map}"
  (setq tabulated-list-format
        [("App" 16 t)
         ("Status" 10 t)
         ("Prefix" 14 t)
         ("Port" 7 (lambda (a b)
                     (< (string-to-number (aref (cadr a) 3))
                        (string-to-number (aref (cadr b) 3)))))
         ("Routes" 7 (lambda (a b)
                       (< (string-to-number (aref (cadr a) 4))
                          (string-to-number (aref (cadr b) 4)))))
         ("Calls" 7 (lambda (a b)
                      (< (string-to-number (aref (cadr a) 5))
                         (string-to-number (aref (cadr b) 5)))))
         ("Errors" 7 (lambda (a b)
                       (< (string-to-number (aref (cadr a) 6))
                          (string-to-number (aref (cadr b) 6)))))
         ("Description" 32 t)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key '("App" . nil))
  (add-hook 'tabulated-list-revert-hook #'webx-service-list-refresh nil t)
  (tabulated-list-init-header))

(defun webx-service-list-refresh ()
  "Refresh the `*webx-services*' buffer."
  (interactive)
  (when (derived-mode-p 'webx-service-list-mode)
    (setq tabulated-list-entries (webx-stats--service-entries))
    (tabulated-list-print t)))

(defun webx-service-list-start ()
  "Enable the app at point (if any) and start the shared webx server."
  (interactive)
  (let ((name (tabulated-list-get-id)))
    (when-let* ((app (and name (webx-apps-get name))))
      (setf (webx-app-enabled-p app) t))
    (if webx-apps--server
        (when name (webx-apps-start-app name))
      (webx-apps-start)))
  (webx-service-list-refresh))

(defun webx-service-list-stop ()
  "Stop the shared webx server."
  (interactive)
  (webx-apps-stop)
  (webx-service-list-refresh))

(defun webx-service-list-restart ()
  "Restart the shared webx server."
  (interactive)
  (webx-apps-stop)
  (webx-apps-start)
  (webx-service-list-refresh))

(defun webx-service-list-open-at-point ()
  "Open the app at point in the default browser."
  (interactive)
  (when-let* ((name (tabulated-list-get-id)))
    (webx-apps-open name)))

;;;###autoload
(defun webx-list-services ()
  "Display a tabulated list of registered webx services and controls."
  (interactive)
  (let ((buf (get-buffer-create "*webx-services*")))
    (with-current-buffer buf
      (webx-service-list-mode)
      (webx-service-list-refresh))
    (display-buffer buf)
    buf))

(defvar-keymap webx-stats-mode-map
  :doc "Keymap for `webx-stats-mode'."
  :parent tabulated-list-mode-map
  "g" #'webx-stats-refresh
  "c" #'webx-stats-clear
  "v" #'webx-stats-inspect-at-point
  "RET" #'webx-stats-inspect-at-point
  "L" #'webx-list-services)

;;;###autoload
(define-derived-mode webx-stats-mode tabulated-list-mode "Webx-Stats"
  "Major mode for inspecting per-endpoint webx request statistics.

\\{webx-stats-mode-map}"
  (setq tabulated-list-format
        [("App" 12 t)
         ("Method" 7 t)
         ("Path" 28 t)
         ("Calls" 7 (lambda (a b)
                      (< (string-to-number (aref (cadr a) 3))
                         (string-to-number (aref (cadr b) 3)))))
         ("Success" 8 (lambda (a b)
                        (< (string-to-number (aref (cadr a) 4))
                           (string-to-number (aref (cadr b) 4)))))
         ("Errors" 7 (lambda (a b)
                       (< (string-to-number (aref (cadr a) 5))
                          (string-to-number (aref (cadr b) 5)))))
         ("Err %" 7 (lambda (a b)
                      (< (string-to-number (aref (cadr a) 6))
                         (string-to-number (aref (cadr b) 6)))))
         ("Avg (ms)" 9 (lambda (a b)
                         (< (string-to-number (aref (cadr a) 7))
                            (string-to-number (aref (cadr b) 7)))))
         ("Last Run" 19 t)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key '("Calls" . t))
  (add-hook 'tabulated-list-revert-hook #'webx-stats-refresh nil t)
  (tabulated-list-init-header))

(defun webx-stats-refresh ()
  "Refresh the `*webx-stats*' buffer."
  (interactive)
  (when (derived-mode-p 'webx-stats-mode)
    (setq tabulated-list-entries (webx-stats--endpoint-entries))
    (tabulated-list-print t)))

(defun webx-stats-inspect-at-point ()
  "Display details for the endpoint stats record at point."
  (interactive)
  (when-let* ((key (tabulated-list-get-id))
              (rec (map-elt webx-stats--table key)))
    (let ((buf (get-buffer-create "*webx-stats-detail*")))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "App:         %s\n" (webx-stats-record-app rec))
                  (format "Endpoint:    %s %s\n"
                          (webx-stats-record-method rec)
                          (webx-stats-record-path rec))
                  (format "Calls:       %d\n" (webx-stats-record-calls rec))
                  (format "Success:     %d\n" (webx-stats-record-success rec))
                  (format "Errors:      %d\n" (webx-stats-record-errors rec))
                  (format "Total (ms):  %.2f\n" (webx-stats-record-total-ms rec))
                  (format "Last status: %s\n" (or (webx-stats-record-last-status rec) "-"))
                  (format "Last run:    %s\n" (or (webx-stats-record-last-run rec) "never"))
                  (format "Last error:  %s\n" (or (webx-stats-record-last-error rec) "none"))))
        (special-mode))
      (display-buffer buf)
      buf)))

;;;###autoload
(defun webx-stats ()
  "Display a tabulated list of per-endpoint webx request statistics."
  (interactive)
  (let ((buf (get-buffer-create "*webx-stats*")))
    (with-current-buffer buf
      (webx-stats-mode)
      (webx-stats-refresh))
    (display-buffer buf)
    buf))

(provide 'webx-stats)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-stats.el ends here
