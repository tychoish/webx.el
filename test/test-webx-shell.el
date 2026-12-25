;;; test-webx-shell.el --- Tests for webx-shell protocol -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; ERT tests for session lifecycle, transcript ring buffer capping,
;; submit/output streaming, completions, and error isolation.

;;; Code:

(require 'ert)
(require 'json)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path
             (expand-file-name
              ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'test-helper)
(require 'webx-shell)

(ert-deftest test-webx-shell-sessions-and-transcript-cap ()
  "Create/switch sessions and cap transcripts at `webx-shell-transcript-limit'."
  (let* ((webx-shell-transcript-limit 3)
         (switched nil)
         (shell (webx-shell-create
                 :on-switch (lambda (sess _sh)
                              (setq switched (webx-shell-session-id sess)))))
         (s1 (webx-shell-create-session shell :id "a" :title "Alpha"))
         (s2 (webx-shell-create-session shell :id "b" :title "Beta")))
    (should (equal "a" (webx-shell-active-session-id shell)))
    (should (= 2 (length (webx-shell-list-sessions shell))))
    (webx-shell-switch-session shell "b")
    (should (equal "b" switched))
    (should (equal "b" (webx-shell-active-session-id shell)))
    (should-error (webx-shell-switch-session shell "missing") :type 'user-error)
    (webx-shell-append-output shell (webx-shell-session-id s1) "one")
    (webx-shell-append-output shell (webx-shell-session-id s1) "two")
    (webx-shell-append-output shell (webx-shell-session-id s1) "three")
    (webx-shell-append-output shell (webx-shell-session-id s1) "four")
    (should (= 3 (length (webx-shell-session-transcript s1))))
    (should (equal "two" (plist-get (car (webx-shell-session-transcript s1)) :text)))
    (should (equal "four" (plist-get (nth 2 (webx-shell-session-transcript s1)) :text)))
    (should (equal "Beta" (webx-shell-session-title s2)))))

(ert-deftest test-webx-shell-handle-submit-complete-and-errors ()
  "Dispatch submit, complete, sessions, switch, and isolate handler errors."
  (let* ((sent nil)
         (hub (webx-ws-hub-create))
         (client (webx-ws-client--create :id "c1" :process nil))
         (shell (webx-shell-create
                 :hub hub
                 :on-submit (lambda (_sess input _sh)
                              (if (string= input "fail")
                                  (error "boom")
                                (concat "ran:" input)))
                 :on-complete (lambda (_sess prefix _sh)
                                (seq-filter (lambda (c) (string-prefix-p prefix c))
                                            '("/target" "/template" "/undo"))))))
    (webx-shell-create-session shell :id "main" :title "Main")
    (setf (map-elt (webx-ws-hub-clients hub) "c1") client)
    (cl-letf (((symbol-function 'webx-ws-send)
               (lambda (_h _c payload) (push payload sent) t)))
      (should (webx-shell-handle-message
               shell client
               (json-serialize '(:type "shell:switch" :session "main")) hub))
      (should (equal "shell:switched" (plist-get (car sent) :type)))
      (should (webx-shell-handle-message
               shell client
               (json-serialize '(:type "shell:submit" :session "main" :input "hi")) hub))
      (should (seq-some (lambda (m) (equal "ran:hi" (plist-get m :text))) sent))
      (should (webx-shell-handle-message
               shell client
               (json-serialize '(:type "shell:submit" :session "main" :input "fail")) hub))
      (should (seq-some (lambda (m)
                          (and (equal "error" (plist-get m :kind))
                               (equal "boom" (plist-get m :text))))
                        sent))
      (should (webx-shell-handle-message
               shell client
               (json-serialize '(:type "shell:complete" :id 7 :session "main" :prefix "/t"))
               hub))
      (should (equal ["/target" "/template"] (plist-get (car sent) :candidates)))
      (should (webx-shell-handle-message
               shell client
               (json-serialize '(:type "shell:sessions")) hub))
      (should (equal "shell:sessions" (plist-get (car sent) :type)))
      (should-not (webx-shell-handle-message shell client "{\"type\":\"other\"}" hub)))))

(provide 'test-webx-shell)
;;; test-webx-shell.el ends here
