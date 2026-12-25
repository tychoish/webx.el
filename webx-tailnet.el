;;; webx-tailnet.el --- Tailnet exposure, identity, and CSRF guard -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, network, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Provides Tailnet binding modes, peer CIDR verification, Tailscale
;; identity header parsing, and Origin/Referer/Sec-Fetch-Site CSRF
;; protection for `webx' servers.
;;
;; Integration with `tailscale.el' is optional: every call into
;; `tailscale-*' is guarded by `fboundp' so `webx' runs without a hard
;; dependency on `tailscale'.  In `'tailscale-serve' mode, the Emacs
;; server binds loopback only; `tailscale serve' is managed strictly by
;; the explicit interactive commands below.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'webx)

(declare-function tailscale-self-ipv4 "tailscale" ())
(declare-function tailscale-magicdns-name "tailscale" ())
(declare-function tailscale-cgnat-address-p "tailscale" (addr))
(declare-function tailscale-serve-start "tailscale" (port &optional path))
(declare-function tailscale-serve-reset "tailscale" ())
(declare-function tailscale-serve-status "tailscale" ())

(defcustom webx-tailnet-mode 'tailscale-serve
  "Exposure mode used by `webx-tailnet-bind-host' and middleware.
- `tailscale-serve': bind 127.0.0.1 and accept loopback peers
  behind `tailscale serve'.
- `tailnet-ip': bind the local node's Tailscale IPv4 address and
  accept loopback or 100.64.0.0/10 peers.
- `local-only': bind 127.0.0.1 and accept loopback peers only."
  :type '(choice (const :tag "Tailscale serve (loopback)" tailscale-serve)
                 (const :tag "Direct Tailnet IPv4" tailnet-ip)
                 (const :tag "Local loopback only" local-only))
  :group 'webx)

(defcustom webx-tailnet-allowed-origins nil
  "Optional list of extra Origin URLs allowed by CSRF checks."
  :type '(repeat string)
  :group 'webx)

(defun webx-tailnet--octet-p (value)
  "Return non-nil when VALUE is an integer octet in 0-255."
  (and (natnump value) (<= value 255)))

(defun webx-tailnet--ipv4-octets (addr)
  "Extract the four IPv4 octets of ADDR (string or vector), or nil."
  (cond
   ((stringp addr)
    (when-let* ((parts (split-string addr "\\."))
                ((= (length parts) 4))
                ((seq-every-p (lambda (part)
                                (string-match-p "\\`[0-9]\\{1,3\\}\\'" part))
                              parts))
                (octets (seq-map #'string-to-number parts))
                ((seq-every-p #'webx-tailnet--octet-p octets)))
      octets))
   ((and (vectorp addr) (memq (length addr) '(4 5)))
    (when-let* ((octets (append (seq-take addr 4) nil))
                ((seq-every-p #'webx-tailnet--octet-p octets)))
      octets))))

(defun webx-tailnet-cgnat-p (addr)
  "Return non-nil when ADDR is in 100.64.0.0/10.
Delegates to `tailscale-cgnat-address-p' when loaded; otherwise
uses an equivalent pure check so peer guards fail closed."
  (if (fboundp 'tailscale-cgnat-address-p)
      (tailscale-cgnat-address-p addr)
    (pcase (webx-tailnet--ipv4-octets addr)
      (`(100 ,second ,_ ,_) (<= 64 second 127)))))

(defun webx-tailnet-loopback-p (addr)
  "Return non-nil when ADDR is a loopback IPv4 or IPv6 address."
  (cond
   ((null addr) nil)
   ((stringp addr)
    (or (equal addr "localhost")
        (equal addr "::1")
        (eq 127 (car (webx-tailnet--ipv4-octets addr)))))
   ((and (vectorp addr) (memq (length addr) '(8 9)))
    (equal (append (seq-take addr 8) nil) '(0 0 0 0 0 0 0 1)))
   (t (eq 127 (car (webx-tailnet--ipv4-octets addr))))))

(defun webx-tailnet-bind-host (&optional mode)
  "Return the interface address to bind for MODE.
MODE defaults to `webx-tailnet-mode'.  In `tailnet-ip' mode,
signals `user-error' when `tailscale' or a Tailscale IPv4 address
is unavailable."
  (pcase (or mode webx-tailnet-mode)
    ((or 'tailscale-serve 'local-only) "127.0.0.1")
    ('tailnet-ip
     (unless (fboundp 'tailscale-self-ipv4)
       (user-error "Package `tailscale' is not loaded; cannot bind tailnet-ip"))
     (or (tailscale-self-ipv4)
         (user-error "No local Tailscale IPv4 address found")))
    (other (user-error "Unknown webx-tailnet-mode: %S" other))))

(defun webx-tailnet-peer-allowed-p (peer-addr &optional mode)
  "Return non-nil when PEER-ADDR is permitted under MODE.
MODE defaults to `webx-tailnet-mode'."
  (pcase (or mode webx-tailnet-mode)
    ((or 'tailscale-serve 'local-only) (webx-tailnet-loopback-p peer-addr))
    ('tailnet-ip
     (or (webx-tailnet-loopback-p peer-addr)
         (webx-tailnet-cgnat-p peer-addr)))
    (_ nil)))

(defun webx-tailnet-user-login (request)
  "Return the `Tailscale-User-Login' header of REQUEST, or nil."
  (when-let* ((val (webx-request-header request "Tailscale-User-Login"))
              (trimmed (string-trim val))
              ((not (string-empty-p trimmed))))
    trimmed))

(defun webx-tailnet-user-info (request)
  "Return a plist describing Tailscale identity headers on REQUEST.
Returns nil when `Tailscale-User-Login' is absent."
  (when-let* ((login (webx-tailnet-user-login request)))
    (list :login login
          :name (webx-request-header request "Tailscale-User-Name")
          :profile-pic (webx-request-header request "Tailscale-User-Profile-Pic"))))

(defun webx-tailnet--non-default-port-p (scheme port)
  "Return non-nil when PORT is non-default for URL SCHEME."
  (and port
       (not (and (string= scheme "http") (= port 80)))
       (not (and (string= scheme "https") (= port 443)))))

(defun webx-tailnet--origin-authority (url-string)
  "Return lowercase HOST[:PORT] (default ports omitted) from URL-STRING."
  (when-let* (((stringp url-string))
              (parsed (ignore-errors (url-generic-parse-url url-string)))
              (host (url-host parsed))
              ((not (string-empty-p host))))
    (let* ((scheme (downcase (or (url-type parsed) "")))
           (port (url-port-if-non-default parsed))
           (norm-host (downcase host)))
      (if (webx-tailnet--non-default-port-p scheme port)
          (format "%s:%d" norm-host port)
        norm-host))))

(defun webx-tailnet--origin-allowed-p (request origin-str &optional allowed-origins)
  "Return non-nil when ORIGIN-STR matches REQUEST's Host or ALLOWED-ORIGINS."
  (when-let* (((stringp origin-str))
              (trimmed (string-trim origin-str))
              ((not (or (string-empty-p trimmed)
                        (string= (downcase trimmed) "null")))))
    (let ((allowlist (or allowed-origins webx-tailnet-allowed-origins))
          (origin-auth (webx-tailnet--origin-authority trimmed))
          (req-host (or (webx-request-header request "X-Forwarded-Host")
                        (webx-request-header request "Host"))))
      (cond
       ((seq-some (lambda (allowed)
                    (string= (downcase (string-remove-suffix "/" trimmed))
                             (downcase (string-remove-suffix "/" allowed))))
                  allowlist)
        t)
       ((and origin-auth req-host)
        (let ((host-auth (webx-tailnet--origin-authority
                          (concat "https://" (string-trim req-host)))))
          (and host-auth (string= origin-auth host-auth))))
       (t nil)))))

(defun webx-tailnet-csrf-valid-p (request &optional allowed-origins)
  "Return non-nil when REQUEST passes CSRF checks.
Non-mutating methods are always allowed.  On mutating methods,
`Sec-Fetch-Site: cross-site' is rejected, and any `Origin' or
`Referer' header must match the request host or ALLOWED-ORIGINS."
  (cl-block nil
    (unless (webx-request-mutating-p request)
      (cl-return t))
    (when-let* ((fetch-site (webx-request-header request "Sec-Fetch-Site"))
                ((string= (downcase (string-trim fetch-site)) "cross-site")))
      (cl-return nil))
    (if-let* ((origin (webx-request-header request "Origin")))
        (webx-tailnet--origin-allowed-p request origin allowed-origins)
      (if-let* ((referer (webx-request-header request "Referer")))
          (webx-tailnet--origin-allowed-p request referer allowed-origins)
        t))))

(defun webx-tailnet-ws-origin-allowed-p (request &optional allowed-origins)
  "Return non-nil when WebSocket upgrade REQUEST has an allowed Origin.
Missing Origin headers (non-browser clients) are permitted; present
Origin headers must match the request host or ALLOWED-ORIGINS."
  (if-let* ((origin (webx-request-header request "Origin")))
      (webx-tailnet--origin-allowed-p request origin allowed-origins)
    t))

(cl-defun webx-tailnet-middleware (&key mode allowed-origins)
  "Return middleware enforcing Tailnet peer and CSRF guards.
MODE defaults to `webx-tailnet-mode' and ALLOWED-ORIGINS defaults
to `webx-tailnet-allowed-origins'.  Attaches `:tailnet-user' to
`webx-request-state' when `Tailscale-User-Login' is present."
  (lambda (request next)
    (let* ((proc (webx-request-process request))
           (peer (when (and (processp proc) (process-live-p proc))
                   (ignore-errors (process-contact proc :remote)))))
      (cond
       ((and peer (not (webx-tailnet-peer-allowed-p peer mode)))
        (webx-error 403 "Peer address not allowed"))
       ((not (webx-tailnet-csrf-valid-p request allowed-origins))
        (webx-error 403 "CSRF check failed"))
       (t
        (when-let* ((user (webx-tailnet-user-info request)))
          (setf (webx-request-state request)
                (plist-put (webx-request-state request) :tailnet-user user)))
        (funcall next request))))))

(defun webx-tailnet-public-url (&optional port mode)
  "Return the browser URL for a server listening on PORT under MODE."
  (let ((effective-port (or port webx-port))
        (effective-mode (or mode webx-tailnet-mode)))
    (pcase effective-mode
      ('tailscale-serve
       (if-let* (((fboundp 'tailscale-magicdns-name))
                 (dns (tailscale-magicdns-name)))
           (format "https://%s" dns)
         (format "http://127.0.0.1:%d" effective-port)))
      ('tailnet-ip
       (format "http://%s:%d"
               (webx-tailnet-bind-host effective-mode)
               effective-port))
      (_ (format "http://127.0.0.1:%d" effective-port)))))

;;;###autoload
(defun webx-tailnet-serve-enable (&optional port path)
  "Expose local PORT via `tailscale serve' at optional PATH.
Delegates to `tailscale-serve-start' when `tailscale' is loaded."
  (interactive
   (list (read-number "Local webx port: " webx-port)
         (let ((p (read-string "Mount path (empty for /): ")))
           (unless (string-empty-p p) p))))
  (let ((target-port (or port webx-port)))
    (unless (fboundp 'tailscale-serve-start)
      (user-error "Load `tailscale' or run: tailscale serve --bg http://127.0.0.1:%d"
                  target-port))
    (tailscale-serve-start target-port path)))

;;;###autoload
(defun webx-tailnet-serve-reset ()
  "Reset `tailscale serve' rules via `tailscale-serve-reset'."
  (interactive)
  (unless (fboundp 'tailscale-serve-reset)
    (user-error "Load `tailscale' or run: tailscale serve reset"))
  (tailscale-serve-reset))

;;;###autoload
(defun webx-tailnet-serve-status ()
  "Return `tailscale serve' status via `tailscale-serve-status'."
  (interactive)
  (unless (fboundp 'tailscale-serve-status)
    (user-error "Load `tailscale' or run: tailscale serve status"))
  (if (called-interactively-p 'interactive)
      (call-interactively #'tailscale-serve-status)
    (tailscale-serve-status)))

(provide 'webx-tailnet)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-tailnet.el ends here
