;;; test-webx-view.el --- Semantic authoring contracts -*- lexical-binding: t; -*-
;;; Commentary:
;; Verify readable native HTML and component identity/accessibility.
;;; Code:
(require 'ert)
(require 'dom)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx-view)

(ert-deftest webx-view-metadata-preserves-values-and-escapes ()
  (let* ((node (webx-metadata '(("Count" . 0) ("Enabled" . :json-false)
                              ("Missing" . nil) ("Title" . "<script>"))))
         (values (mapcar #'dom-text (dom-by-tag node 'dd))))
    (should (equal values '("0" "false" "—" "<script>")))
    (should (string-search "&lt;script&gt;" (webx-dom-render node)))
    (should (eq 'dl (dom-tag node))))
  (should-not (webx-metadata nil))
  (should (eq 'details (dom-tag (webx-metadata '(("x" . "y"))
                                              :summary "Details")))))

(ert-deftest webx-view-breadcrumbs-retain-native-navigation ()
  (let* ((node (webx-breadcrumbs '((:label "Library" :href "/notes")
                                  (:label "A <note>" :identifier "7a" :current t))))
         (links (dom-by-tag node 'a))
         (current (car (dom-by-class node "webx-breadcrumb-current"))))
    (should (equal (dom-attr (car links) 'href) "/notes"))
    (should (equal (dom-attr current 'aria-current) "page"))
    (should (string-search "A &lt;note&gt;" (webx-dom-render node))))
  (should-not (webx-breadcrumbs nil)))

(ert-deftest webx-view-workspace-has-readable-unenhanced-panes ()
  (let* ((node (webx-workspace :id "notes" :navigation "Library content"
                               :content "Note body" :inspector "Metadata"))
         (buttons (dom-by-tag node 'button)))
    (should (= 2 (length buttons)))
    (dolist (button buttons)
      (should (dom-by-id node (dom-attr button 'aria-controls)))
      (should (equal "true" (dom-attr button 'aria-expanded))))
    (should (string-search "Note body" (webx-dom-render node)))
    (should-not (dom-by-tag node 'script)))
  (should-not (dom-by-tag (webx-workspace :content "Only content") 'button))
  (should-error (webx-workspace :id "" :content "x") :type 'user-error))

(ert-deftest webx-view-command-menu-labels-and-independent-identities ()
  (let* ((node (webx-command-menu :id "find" :title "Find a record"))
         (input (car (dom-by-tag node 'input)))
         (results (car (dom-by-class node "webx-command-results"))))
    (should (equal (dom-attr input 'role) "combobox"))
    (should (equal (dom-attr input 'aria-controls) (dom-attr results 'id)))
    (should (equal (dom-attr node 'aria-label) "Find a record"))
    (should (equal (dom-attr input 'aria-expanded) "false"))
    (should (equal (dom-attr results 'role) "listbox")))
  (should-error (webx-command-menu :id "bad id") :type 'user-error))

(ert-deftest webx-view-prose-uses-text-and-optional-heading ()
  (let ((node (webx-prose '("First <line>" "Second paragraph") :title "Reading")))
    (should (equal (dom-text (car (dom-by-tag node 'h2))) "Reading"))
    (should (= 2 (length (dom-by-tag node 'p))))
    (should (string-search "&lt;line&gt;" (webx-dom-render node))))
  (should-error (webx-prose '((script nil "unsafe"))) :type 'user-error))

(ert-deftest webx-view-conditional-children-are-omitted ()
  (let* ((node (webx-workspace :content
                               (list nil (webx-prose "Visible") nil)))
         (html (webx-dom-render node)))
    (should (= 1 (length (dom-by-tag node 'article))))
    (should (string-search "Visible" html))
    (should-not (string-search "<nil" html))))

(ert-deftest webx-view-popup-menu-native-disclosure-and-options ()
  (let* ((node (webx-popup-menu
                :id "theme-select"
                :label "Theme"
                :menu-label "Choose theme"
                :trigger-class "custom-trigger"
                :align 'right
                :items '((:label "Light" :value "light" :href "/?theme=light"
                                 :current t :description "Day palette")
                         (:label "Dark <beta>" :value "dark"))))
         (summary (car (dom-by-tag node 'summary)))
         (menu (car (dom-by-tag node 'ul)))
         (items (dom-by-class node "webx-popup-menu-item"))
         (link (car (dom-by-tag node 'a)))
         (button (car (dom-by-tag node 'button)))
         (html (webx-dom-render node)))
    (should (eq 'details (dom-tag node)))
    (should (equal (dom-attr node 'id) "theme-select"))
    (should (string-search "webx-popup-menu--right" (dom-attr node 'class)))
    (should (string-search "custom-trigger" (dom-attr summary 'class)))
    (should (equal (dom-text summary) "Theme"))
    (should (equal (dom-attr menu 'role) "menu"))
    (should (equal (dom-attr menu 'aria-label) "Choose theme"))
    (should (= 2 (length items)))
    (should (equal (dom-attr link 'href) "/?theme=light"))
    (should (equal (dom-attr link 'data-value) "light"))
    (should (equal (dom-attr link 'aria-current) "true"))
    (should (equal (dom-attr link 'role) "menuitem"))
    (should (equal (dom-attr button 'type) "button"))
    (should (equal (dom-attr button 'data-value) "dark"))
    (should-not (dom-attr button 'aria-current))
    (should (string-search "Day palette" html))
    (should (string-search "Dark &lt;beta&gt;" html))
    (should-not (dom-by-tag node 'script)))
  (should-not (webx-popup-menu :id "empty" :label "Empty" :items nil))
  (should-error (webx-popup-menu :id "bad id" :label "Bad" :items '((:label "x")))
                :type 'user-error)
  (should-error (webx-popup-menu :id "bad-align" :label "Bad" :align 'center
                                 :items '((:label "x")))
                :type 'user-error))

(ert-deftest webx-view-stylesheet-includes-popup-menu-tokens ()
  (let* ((sheet (webx-view-stylesheet))
         (flat (format "%S" sheet)))
    (should (string-search ".webx-popup-menu" flat))
    (should (string-search "var(--bg-dim)" flat))
    (should (string-search "var(--bg-main)" flat))
    (should (string-search "var(--fg-main)" flat))
    (should (string-search "var(--border)" flat))
    (should (string-search "var(--accent)" flat))))

(provide 'test-webx-view)
;;; test-webx-view.el ends here
