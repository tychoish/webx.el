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
    (should (equal (dom-attr results 'role) "listbox"))
    (should-not (dom-by-class node "webx-command-preview"))
    (let ((close (car (dom-by-tag node 'button))))
      (should (equal (dom-text close) "×"))
      (should (equal (dom-attr close 'aria-label) "Close"))
      (should (string-search "Ctrl-g" (dom-attr close 'title)))))
  (let* ((preview-node (webx-command-menu :id "cmd" :title "Commander" :preview t))
         (preview (car (dom-by-class preview-node "webx-command-preview"))))
    (should preview)
    (should (equal (dom-attr preview 'id) "cmd-preview"))
    (should (string-search "webx-command-menu--with-preview"
                           (dom-attr preview-node 'class))))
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
    (should (string-search "var(--accent)" flat))
    (should (string-search ".tok-kw" flat))
    (should (string-search "data-controls-display=icons" flat))))

(ert-deftest webx-view-brand-header-and-syntax-tokens ()
  (let* ((hdr (webx-brand-header :logo "d." :wordmark "Denote"
                                 :href "/denote/browse"
                                 :controls '((button ((type . "button")) "Filter"))))
         (html (webx-dom-render hdr))
         (syntax-css (webx-css-render (webx-syntax-stylesheet ".denote-prose")))
         (controls-css (webx-css-render (webx-controls-display-stylesheet))))
    (should (string-search "class=\"webx-logo-mark\"" html))
    (should (string-search "d." html))
    (should (string-search "Denote" html))
    (should (string-search "Filter" html))
    (should (string-search ".denote-prose .tok-fn" syntax-css))
    (should (string-search "[data-theme=dark] .denote-prose .tok-kw" syntax-css))
    (should (string-search "[data-controls-display=icons] .webx-btn-label" controls-css))
    (should-not (string-search ".denote-btn-label" controls-css))))

(ert-deftest webx-view-stylesheet-includes-brand-and-header-controls ()
  (let ((css (webx-css-render (webx-view-stylesheet))))
    (dolist (sel '(".webx-brand" ".webx-logo-mark" ".webx-wordmark"
                   ".webx-header-controls"))
      (should (string-search sel css)))
    (should (string-search "var(--font-serif)" css))))

(ert-deftest webx-view-font-head-default-and-mono-only ()
  (let* ((both (webx-view-font-head))
         (mono (webx-view-font-head :mono-only t))
         (both-html (mapconcat #'webx-dom-render both ""))
         (mono-html (mapconcat #'webx-dom-render mono "")))
    (should (= 3 (length both)))
    (should (= 3 (length mono)))
    (should (string-search "Source+Code+Pro" both-html))
    (should (string-search "Source+Sans+3" both-html))
    (should (string-search "Source+Serif+4" both-html))
    (should (string-search "Source+Code+Pro" mono-html))
    (should-not (string-search "Source+Serif+4" mono-html))
    (should-not (string-search "Source+Sans+3" mono-html))))

(ert-deftest webx-view-display-menu-and-controls ()
  (let* ((menu (webx-display-menu :id "prefs" :controls-display "icons" :font "sans"))
         (html (webx-dom-render menu))
         (css (webx-css-render (webx-view-stylesheet))))
    (should (string-search "id=\"prefs\"" html))
    (should (string-search "data-webx-theme-choice=\"dark\"" html))
    (should (string-search "data-webx-font-choice=\"sans\"" html))
    (should (string-search "data-webx-controls-choice=\"icons\"" html))
    (should (string-search ".webx-display-popover" css))
    (should (string-search "webx-icon" (webx-dom-render (car (webx-control-content "◐" "Display")))))))

(ert-deftest webx-view-tab-bar-link-and-button-modes ()
  (let* ((links (webx-tab-bar
                 :id "agenda-tabs"
                 :label "Agenda views"
                 :position 'bottom
                 :items '((:id "a" :label "Agenda" :href "/agenda/v/a" :count 0 :active t)
                          (:id "t" :label "TODO <all>" :href "/agenda/v/t" :count 3))))
         (link-html (webx-dom-render links))
         (buttons (webx-tab-bar
                   :id "mode-tabs"
                   :label "Modes"
                   :items '((:id "list" :label "List" :active t)
                            (:id "grid" :label "Grid"))))
         (btn-html (webx-dom-render buttons)))
    (should (eq 'nav (dom-tag links)))
    (should (string-search "webx-tab-bar--bottom" (dom-attr links 'class)))
    (should (string-search "webx-tab-bar--scroll" (dom-attr links 'class)))
    (should (string-search "aria-current=\"page\"" link-html))
    (should (string-search "TODO &lt;all&gt;" link-html))
    (should (string-search ">0<" link-html))
    (should (string-search "data-webx-tab=\"a\"" link-html))
    (should (eq 'div (dom-tag buttons)))
    (should (equal (dom-attr buttons 'role) "tablist"))
    (should (string-search "role=\"tab\"" btn-html))
    (should (string-search "aria-selected=\"true\"" btn-html))
    (should (string-search "aria-selected=\"false\"" btn-html)))
  (should-not (webx-tab-bar :id "empty" :items nil))
  (should-error (webx-tab-bar :id "bad" :position 'left :items '((:id "a" :label "A")))
                :type 'user-error))

(ert-deftest webx-view-chip-group-empty-state-and-section-header ()
  (let* ((chips (webx-chip-group
                 :id "filters"
                 :label "Status"
                 :active "open"
                 :items '((:value "all" :label "All" :count 10)
                          (:value "open" :label "Open")
                          (:value "done" :label "Done" :href "/?state=done" :active t))))
         (chips-html (webx-dom-render chips))
         (empty (webx-empty-state
                 :title "Nothing here"
                 :message "Try another <filter>."
                 :action '(a ((href . "/")) "Reset")))
         (empty-html (webx-dom-render empty))
         (hdr (webx-section-header
               :id "sec-today"
               :title "Today"
               :count 0
               :level 3
               :subtitle "Scheduled items"
               :actions '(a ((href . "/?date=next")) "Next")))
         (hdr-html (webx-dom-render hdr))
         (css (webx-css-render (webx-view-stylesheet)))
         (base-css (webx-css-render (webx-css-base-stylesheet))))
    (should (string-search "aria-pressed=\"true\"" chips-html))
    (should (string-search "aria-current=\"true\"" chips-html))
    (should (string-search "data-value=\"all\"" chips-html))
    (should (string-search ">10<" chips-html))
    (should-not (webx-chip-group :items nil))
    (should (string-search "role=\"status\"" empty-html))
    (should (string-search "Nothing here" empty-html))
    (should (string-search "Try another &lt;filter&gt;." empty-html))
    (should (string-search "Reset" empty-html))
    (should (string-search "<h3" hdr-html))
    (should (string-search ">0<" hdr-html))
    (should (string-search "Scheduled items" hdr-html))
    (should (string-search "Next" hdr-html))
    (should-error (webx-section-header :title "Bad" :level 7) :type 'user-error)
    (should (string-search "--warning:" base-css))
    (should (string-search ".webx-chip{" base-css))
    (should (string-match-p "\\.webx-chip{[^}]*border-radius:var(--radius-control, 6px)" base-css))
    (should-not (string-match-p "\\.webx-chip{[^}]*border-radius:999px" base-css))
    (should (string-search ".webx-tab-bar" css))
    (should (string-search ".webx-tab-bar--bottom" css))
    (should (string-search "safe-area-inset-bottom" css))
    (should (string-search ".webx-empty-state" css))
    (should (string-search ".webx-section-header" css))
    (should (string-search ".webx-toast-region" css))
    (should (string-search ".webx-display-toggle" css))
    (let ((menu-html (webx-dom-render
                      (webx-display-menu
                       :id "disp"
                       :extra '(label ((class . "webx-display-toggle"))
                                      (input ((type . "checkbox")))
                                      "Show details")))))
      (should (string-search "Show details" menu-html))
      (should (string-search "webx-display-toggle" menu-html)))))

(ert-deftest test-webx-view-semantic-authoring-and-forms ()
  "Cover webx-page, section, collection, yaml metadata, trusted-html, and forms."
  (let* ((search-op (webx-http-operation-create
                     :id 'notes-search :method 'GET :path "/notes"))
         (show-op (webx-http-operation-create
                   :id 'notes-show :method 'GET :path "/notes/:id"))
         (del-op (webx-http-operation-create
                  :id 'notes-delete :method 'DELETE :path "/notes/:id"))
         (notes '((:id "1" :title "Alpha" :seq "1a" :desc "First")
                  (:id "2" :title "Beta" :seq "1b" :desc "Second")))
         (page (webx-page
                :title "Notes"
                :children
                (list
                 (webx-form
                  :key 'note-search
                  :operation search-op
                  :role "search"
                  :field-errors '((q . "Too short"))
                  :children
                  (list
                   (webx-field 'q :label "Find notes" :type 'search
                               :value "a<b" :description "Literal match")
                   nil
                   (webx-action "Search" :submit t)))
                 (webx-section
                  :id "results"
                  :title "Results"
                  :identifier "1"
                  :children
                  (list
                   (webx-collection
                    :items notes
                    :key (lambda (n) (plist-get n :id))
                    :title (lambda (n) (plist-get n :title))
                    :identifier (lambda (n) (plist-get n :seq))
                    :description (lambda (n) (plist-get n :desc))
                    :operation show-op
                    :params (lambda (n) (list :id (plist-get n :id))))))
                 (webx-metadata '(("id" . "1") ("draft" . :false) ("count" . 0))
                                :presentation 'yaml :summary "Front matter")
                 (webx-prose (webx-trusted-html "<p><em>Imported</em> prose</p>"
                                                :origin "org-export")))))
         (html (webx-dom-render page)))
    (should (string-search "id=\"note-search\"" html))
    (should (string-search "action=\"/notes\"" html))
    (should (string-search "method=\"get\"" html))
    (should (string-search "for=\"note-search-q\"" html))
    (should (string-search "id=\"note-search-q\"" html))
    (should (string-search "value=\"a&lt;b\"" html))
    (should (string-search "aria-invalid=\"true\"" html))
    (should (string-search "Too short" html))
    (should (string-search "href=\"/notes/1\"" html))
    (should (string-search "webx-metadata--yaml" html))
    (should (string-search "draft: false" html))
    (should (string-search "count: 0" html))
    (should (string-search "<em>Imported</em> prose" html))
    (should (string-search "data-webx-origin=\"org-export\"" html))
    ;; Reject untagged raw DOM passed as prose.
    (should-error (webx-prose '(p nil "nope")) :type 'user-error)
    ;; Reject duplicate field names in one form.
    (should-error
     (webx-form :key 'dup :children (list (webx-field 'q) (webx-field 'q)))
     :type 'user-error)
    ;; Reject duplicate form keys in one page.
    (should-error
     (webx-page :title "Dup"
                :children (list (webx-form :key 'same)
                                (webx-form :key 'same)))
     :type 'user-error)
    ;; Reject browser-incompatible operation method on form.
    (should-error (webx-form :key 'del :operation del-op) :type 'user-error)
    ;; Standalone field without form or :form-key errors when rendered.
    (should-error (webx-view--render-field (webx-field 'q) nil nil) :type 'user-error)))

(provide 'test-webx-view)
;;; test-webx-view.el ends here
