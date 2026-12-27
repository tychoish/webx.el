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

(provide 'test-webx-view)
;;; test-webx-view.el ends here
