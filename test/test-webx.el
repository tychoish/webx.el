;;; test-webx.el --- Tests for webx core -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; ERT tests for requests, responses, route matching, dispatch, and
;; widget macros in `webx.el'.

;;; Code:

(require 'ert)
(require 'json)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path
             (expand-file-name
              ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'test-helper)
(require 'webx)

(ert-deftest test-webx-request-accessors ()
  "Test header, param, query, URL, JSON, and method helpers."
  (let ((req (webx-request-create
              :method 'POST
              :prefix "/denote"
              :path "/n/123"
              :headers '((:HOST . "localhost:8787")
                         (:CONTENT-TYPE . "application/json")
                         ("X-Custom" . "val"))
              :params '(("id" . "123"))
              :query '(("view" . "tree"))
              :body (encode-coding-string "{\"name\":\"héllo\",\"ok\":false}" 'utf-8))))
    (should (equal "localhost:8787" (webx-request-header req "host")))
    (should (equal "localhost:8787" (webx-request-header req :HOST)))
    (should (equal "val" (webx-request-header req "x-custom")))
    (should-not (webx-request-header req "missing"))
    (should (equal "123" (webx-request-param req "id")))
    (should (equal "tree" (webx-request-query-param req "view")))
    (should (equal "/denote/n/123" (webx-request-url req)))
    (should (webx-request-mutating-p req))
    (let ((parsed (webx-request-json req)))
      (should (equal "héllo" (plist-get parsed :name)))
      (should (eq :false (plist-get parsed :ok))))))

(ert-deftest test-webx-request-json-empty-and-invalid ()
  "Empty JSON body yields nil; malformed JSON signals an error."
  (should-not (webx-request-json (webx-request-create :body "")))
  (should-error (webx-request-json (webx-request-create :body "{bad"))
                :type 'json-parse-error))

(ert-deftest test-webx-responses-and-dom ()
  "Test HTML, JSON, text, redirect, error, and DOM helpers."
  (let ((html-resp (webx-html '(html nil (body nil (p nil "<safe>"))))))
    (should (= 200 (webx-response-status html-resp)))
    (should (string-prefix-p "<!DOCTYPE html>\n" (webx-response-body html-resp)))
    (should (string-match-p "&lt;safe&gt;" (webx-response-body html-resp))))
  (let ((json-resp (webx-json '(:ok t :n 3) :status 201)))
    (should (= 201 (webx-response-status json-resp)))
    (should (equal "application/json"
                   (cdr (assoc "Content-Type" (webx-response-headers json-resp)))))
    (should (equal "{\"ok\":true,\"n\":3}" (webx-response-body json-resp))))
  (let ((txt-resp (webx-text "hi" :status 202)))
    (should (= 202 (webx-response-status txt-resp)))
    (should (equal "hi" (webx-response-body txt-resp))))
  (let ((redir (webx-redirect "/next")))
    (should (= 302 (webx-response-status redir)))
    (should (equal "/next" (cdr (assoc "Location" (webx-response-headers redir))))))
  (let ((err (webx-error 413 "too large")))
    (should (= 413 (webx-response-status err)))
    (should (string-match-p "too large" (webx-response-body err)))))

(ert-deftest test-webx-response-normalize-and-async ()
  "Test response normalization and `webx-respond' callback delivery."
  (should (eq :async (webx-response-normalize :async)))
  (should (= 404 (webx-response-status (webx-response-normalize nil))))
  (should (= 200 (webx-response-status (webx-response-normalize "ok"))))
  (should (= 200 (webx-response-status (webx-response-normalize '(div nil "x")))))
  (should-error (webx-response-normalize 42))
  (let (delivered
        (req (webx-request-create :method 'GET :path "/async")))
    (let ((webx-respond-function (lambda (r resp) (setq delivered (cons r resp)))))
      (webx-respond req "done"))
    (should (eq req (car delivered)))
    (should (equal "done" (webx-response-body (cdr delivered))))))

(ert-deftest test-webx-route-matching ()
  "Test literal, :param, *rest, URL decoding, and HEAD->GET matching."
  (let ((literal (webx-route 'GET "/about" #'ignore))
        (param (webx-route 'GET "/n/:id/edit" #'ignore))
        (rest (webx-route 'GET "/static/*path" #'ignore))
        (any (webx-route t "/any" #'ignore)))
    (should (equal '(nil) (webx-route-match literal 'GET "/about")))
    (should (equal '(nil) (webx-route-match literal 'HEAD "/about")))
    (should-not (webx-route-match literal 'POST "/about"))
    (should (equal '((("id" . "a b")))
                   (webx-route-match param 'GET "/n/a%20b/edit")))
    (should-not (webx-route-match param 'GET "/n/123"))
    (should (equal '((("path" . "js/app.mjs")))
                   (webx-route-match rest 'GET "/static/js/app.mjs")))
    (should (equal '(nil) (webx-route-match any 'DELETE "/any")))))

(ert-deftest test-webx-dispatch-status-codes ()
  "Test 200, 404, 405, 500, and :async dispatch outcomes."
  (let ((routes (list (webx-route 'GET "/item/:id"
                                  (lambda (req)
                                    (webx-text (webx-request-param req "id"))))
                      (webx-route 'POST "/boom"
                                  (lambda (_req) (error "kaboom")))
                      (webx-route 'GET "/wait"
                                  (lambda (_req) :async)))))
    (let ((ok (webx-dispatch routes (webx-request-create :method 'GET :path "/item/42"))))
      (should (= 200 (webx-response-status ok)))
      (should (equal "42" (webx-response-body ok))))
    (should (= 404 (webx-response-status
                    (webx-dispatch routes (webx-request-create :method 'GET :path "/nope")))))
    (should (= 405 (webx-response-status
                    (webx-dispatch routes (webx-request-create :method 'POST :path "/item/42")))))
    (let ((err (webx-dispatch routes (webx-request-create :method 'POST :path "/boom"))))
      (should (= 500 (webx-response-status err)))
      (should-not (string-match-p "kaboom" (webx-response-body err)))
      (should (string-match-p "Internal server error" (webx-response-body err))))
    (should (eq :async
                (webx-dispatch routes (webx-request-create :method 'GET :path "/wait"))))))

(ert-deftest test-webx-dispatch-route-context-and-helpers ()
  "Verify :route, :route-name, suppress-log, and duration helpers."
  (let* ((named (webx-route 'GET "/note/:id"
                            (lambda (req)
                              (webx-request-suppress-log req)
                              (webx-text "ok"))
                            'my-note-route))
         (unnamed (webx-route 'GET "/ping"
                              (lambda (_req) (webx-text "pong"))))
         (routes (list named unnamed))
         (req1 (webx-request-create :method 'GET :path "/note/abc"
                                    :state (list :request-id "id-1"
                                                 :request-start (- (float-time) 0.05))))
         (req2 (webx-request-create :method 'GET :path "/ping")))
    (webx-dispatch routes req1)
    (should (equal "id-1" (plist-get (webx-request-state req1) :request-id)))
    (should (equal "/note/:id" (plist-get (webx-request-state req1) :route)))
    (should (eq 'my-note-route (plist-get (webx-request-state req1) :route-name)))
    (should (eq t (plist-get (webx-request-state req1) :suppress-log)))
    (let ((dur (webx-request-duration-ms req1)))
      (should (floatp dur))
      (should (>= dur 0.0)))
    (webx-dispatch routes req2)
    (should (equal "/ping" (plist-get (webx-request-state req2) :route)))
    (should-not (plist-member (webx-request-state req2) :route-name))
    (should-not (plist-member (webx-request-state req2) :route-prefix))
    (should-not (webx-request-duration-ms req2))
    ;; Re-dispatching with an empty prefix clears any stale :route-prefix.
    (let ((reused (webx-request-create :method 'GET :path "/ping" :prefix ""
                                        :state (list :request-id "id-2"
                                                     :route-prefix "/stale"))))
      (webx-dispatch routes reused)
      (should-not (plist-get (webx-request-state reused) :route-prefix)))
    ;; Trimming helper for Tailscale-User-Login.
    (should (equal "ada@example.com"
                   (webx-request-user-login
                    (webx-request-create
                     :headers '((:TAILSCALE-USER-LOGIN . "  ada@example.com  "))))))
    (should-not (webx-request-user-login
                 (webx-request-create
                  :headers '((:TAILSCALE-USER-LOGIN . "   ")))))
    (should-not (webx-request-user-login (webx-request-create)))))

(webx-defroutes test-webx--sample-routes "Sample route table.")

(ert-deftest test-webx-defroute-replaces-by-name ()
  "Redefining a named route replaces it instead of duplicating."
  (let ((test-webx--sample-routes nil))
    (eval '(webx-defroute test-webx--sample-routes test-webx--r1 (GET "/a") (_req)
             "First."
             (webx-text "v1")))
    (eval '(webx-defroute test-webx--sample-routes test-webx--r1 (GET "/a") (_req)
             "Second."
             (webx-text "v2")))
    (should (= 1 (length test-webx--sample-routes)))
    (let ((resp (webx-dispatch test-webx--sample-routes
                               (webx-request-create :method 'GET :path "/a"))))
      (should (equal "v2" (webx-response-body resp))))))

(ert-deftest test-webx-defwidget-and-stylesheet ()
  "Widgets return DOM nodes and register collectable CSS rules."
  (let ((webx-widget-styles nil))
    (eval '(webx-defwidget test-webx--badge (label)
             "Badge widget."
             :css '((".test-badge" (padding . "2px 6px")))
             `(span ((class . "test-badge")) ,label)))
    (should (equal '(span ((class . "test-badge")) "hi")
                   (test-webx--badge "hi")))
    (should (equal '((".test-badge" (padding . "2px 6px")))
                   (webx-widget-stylesheet '(test-webx--badge))))
    (should (equal '((".test-badge" (padding . "2px 6px")))
                   (webx-widget-stylesheet)))))

(provide 'test-webx)
;;; test-webx.el ends here
