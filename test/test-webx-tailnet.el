;;; test-webx-tailnet.el --- Tests for webx-tailnet -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; ERT tests for CIDR guards, bind-host modes, CSRF enforcement,
;; Tailscale identity headers, middleware, and serve command hooks.

;;; Code:

(require 'cl-lib)
(require 'ert)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path
             (expand-file-name
              ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'test-helper)
(require 'webx-tailnet)

(ert-deftest test-webx-tailnet-cgnat-and-loopback ()
  "Verify CGNAT 100.64.0.0/10 and loopback classification."
  (should (webx-tailnet-cgnat-p "100.64.0.0"))
  (should (webx-tailnet-cgnat-p "100.127.255.255"))
  (should (webx-tailnet-cgnat-p [100 80 1 2 9000]))
  (should-not (webx-tailnet-cgnat-p "100.63.255.255"))
  (should-not (webx-tailnet-cgnat-p "100.128.0.0"))
  (should-not (webx-tailnet-cgnat-p "192.168.1.1"))
  (should-not (webx-tailnet-cgnat-p "not-an-ip"))
  (should (webx-tailnet-loopback-p "127.0.0.1"))
  (should (webx-tailnet-loopback-p [127 0 0 1 4321]))
  (should (webx-tailnet-loopback-p "::1"))
  (should (webx-tailnet-loopback-p [0 0 0 0 0 0 0 1 80]))
  (should-not (webx-tailnet-loopback-p "100.80.1.2")))

(ert-deftest test-webx-tailnet-bind-and-peers ()
  "Verify bind host and peer checks across all exposure modes."
  (should (equal "127.0.0.1" (webx-tailnet-bind-host 'tailscale-serve)))
  (should (equal "127.0.0.1" (webx-tailnet-bind-host 'local-only)))
  (should (webx-tailnet-peer-allowed-p [127 0 0 1 5555] 'tailscale-serve))
  (should-not (webx-tailnet-peer-allowed-p [100 80 1 2 5555] 'tailscale-serve))
  (should (webx-tailnet-peer-allowed-p [100 80 1 2 5555] 'tailnet-ip))
  (should-not (webx-tailnet-peer-allowed-p [10 0 0 1 5555] 'tailnet-ip))
  (cl-letf (((symbol-function 'tailscale-self-ipv4)
             (lambda () "100.93.226.33")))
    (should (equal "100.93.226.33" (webx-tailnet-bind-host 'tailnet-ip)))))

(ert-deftest test-webx-tailnet-bind-without-tailscale ()
  "Signal clear user-error when tailnet-ip lacks `tailscale' loaded."
  (let ((orig-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (sym)
                 (if (eq sym 'tailscale-self-ipv4)
                     nil
                   (funcall orig-fboundp sym)))))
      (should-error (webx-tailnet-bind-host 'tailnet-ip) :type 'user-error))))

(ert-deftest test-webx-tailnet-csrf-and-ws-origin ()
  "Reject cross-site and mismatched Origin/Referer on mutating requests."
  (let ((get-req (webx-request-create
                  :method 'GET
                  :headers '((:HOST . "box.ts.net")
                             (:ORIGIN . "https://evil.example"))))
        (ok-post (webx-request-create
                  :method 'POST
                  :headers '((:HOST . "box.ts.net")
                             (:ORIGIN . "https://box.ts.net")
                             (:SEC-FETCH-SITE . "same-origin"))))
        (evil-origin (webx-request-create
                      :method 'POST
                      :headers '((:HOST . "box.ts.net")
                                 (:ORIGIN . "https://evil.example"))))
        (cross-site (webx-request-create
                     :method 'POST
                     :headers '((:HOST . "box.ts.net")
                                (:SEC-FETCH-SITE . "cross-site"))))
        (evil-referer (webx-request-create
                       :method 'POST
                       :headers '((:HOST . "box.ts.net")
                                  (:REFERER . "https://evil.example/form"))))
        (null-origin (webx-request-create
                      :method 'POST
                      :headers '((:HOST . "box.ts.net")
                                 (:ORIGIN . "null"))))
        (allow-post (webx-request-create
                     :method 'POST
                     :headers '((:HOST . "box.ts.net")
                                (:ORIGIN . "https://trusted.example")))))
    (should (webx-tailnet-csrf-valid-p get-req))
    (should (webx-tailnet-csrf-valid-p ok-post))
    (should-not (webx-tailnet-csrf-valid-p evil-origin))
    (should-not (webx-tailnet-csrf-valid-p cross-site))
    (should-not (webx-tailnet-csrf-valid-p evil-referer))
    (should-not (webx-tailnet-csrf-valid-p null-origin))
    (should (webx-tailnet-csrf-valid-p allow-post '("https://trusted.example")))
    (should (webx-tailnet-ws-origin-allowed-p ok-post))
    (should-not (webx-tailnet-ws-origin-allowed-p evil-origin))
    (should (webx-tailnet-ws-origin-allowed-p
             (webx-request-create :method 'GET :headers '((:HOST . "box.ts.net")))))))

(ert-deftest test-webx-tailnet-identity-and-middleware ()
  "Extract Tailscale-User-Login and enforce CSRF in middleware."
  (let* ((mw (webx-tailnet-middleware :mode 'tailscale-serve))
         (next (lambda (req)
                 (webx-json (plist-get (webx-request-state req) :tailnet-user))))
         (ok-req (webx-request-create
                  :method 'POST
                  :headers '((:HOST . "box.ts.net")
                             (:ORIGIN . "https://box.ts.net")
                             ("Tailscale-User-Login" . "ada@example.com")
                             ("Tailscale-User-Name" . "Ada"))))
         (bad-req (webx-request-create
                   :method 'POST
                   :headers '((:HOST . "box.ts.net")
                              (:ORIGIN . "https://evil.example"))))
         (ok-resp (funcall mw ok-req next))
         (bad-resp (funcall mw bad-req next)))
    (should (= 200 (webx-response-status ok-resp)))
    (should (string-match-p "ada@example.com" (webx-response-body ok-resp)))
    (should (= 403 (webx-response-status bad-resp)))))

(ert-deftest test-webx-tailnet-serve-delegation ()
  "Delegate serve enable/reset/status commands to `tailscale' when loaded."
  (let (called)
    (cl-letf (((symbol-function 'tailscale-serve-start)
               (lambda (port &optional path)
                 (setq called (list 'start port path))
                 "ok"))
              ((symbol-function 'tailscale-serve-reset)
               (lambda ()
                 (setq called (list 'reset))
                 "reset"))
              ((symbol-function 'tailscale-serve-status)
               (lambda ()
                 (setq called (list 'status))
                 '((Web . nil))))
              ((symbol-function 'tailscale-magicdns-name)
               (lambda () "box.tuna.ts.net")))
      (should (equal "ok" (webx-tailnet-serve-enable 8787 "/app")))
      (should (equal '(start 8787 "/app") called))
      (should (equal "reset" (webx-tailnet-serve-reset)))
      (should (equal '(reset) called))
      (should (equal '((Web . nil)) (webx-tailnet-serve-status)))
      (should (equal "https://box.tuna.ts.net"
                     (webx-tailnet-public-url 8787 'tailscale-serve))))))

(provide 'test-webx-tailnet)
;;; test-webx-tailnet.el ends here
