;;; webx-view.el --- Semantic reading and workspace components -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; This file is not part of GNU Emacs.

;;; Commentary:
;; Public authoring functions use plain webx-* names.  Native markup and
;; enhancement identities live here; callers supply content and records.
;; These pure functions currently return DOM-compatible views.  Treat that
;; representation as internal and render through `webx-dom-render'.
;; Imported HTML, authorization, note identity and parsing belong to callers.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'webx-dom)
(require 'webx-http)

(cl-defstruct (webx-view--trusted-html
               (:constructor webx-view--trusted-html-create))
  "Explicit trust boundary wrapping pre-sanitized imported HTML."
  (html "" :documentation "Trusted HTML fragment string.")
  (origin nil :documentation "Optional origin label for diagnostics."))

(cl-defun webx-trusted-html (html &key origin)
  "Wrap pre-sanitized imported HTML as an explicit trust boundary.
This function does NOT sanitize arbitrary input; callers importing HTML
own sanitization and authorization.  ORIGIN optionally labels the source."
  (unless (stringp html)
    (user-error "Trusted HTML content must be a string"))
  (webx-view--trusted-html-create :html html :origin origin))

(defun webx-view--resolve-operation (operation &optional registry)
  "Resolve OPERATION (struct or symbol/string ID) via REGISTRY."
  (cond
   ((null operation) nil)
   ((webx-http-operation-p operation) operation)
   ((or (symbolp operation) (stringp operation))
    (let* ((key (if (symbolp operation) (symbol-name operation) operation))
           (table (or registry webx-http-operations))
           (found (and (hash-table-p table) (map-elt table key))))
      (unless found
        (user-error "Unknown HTTP operation: %s" key))
      found))
   (t (user-error "Invalid operation reference: %S" operation))))

(defun webx-view--format-scalar (value)
  "Format scalar metadata VALUE for plain-text display."
  (cond ((null value) "—")
        ((eq value :json-false) "false")
        ((eq value :false) "false")
        ((eq value :null) "null")
        (t (format "%s" value))))

(defun webx-view--identity (id)
  "Validate component ID as a nonempty HTML identity and return it."
  (unless (and (stringp id)
               (string-match-p "\\`[[:alnum:]_-]+\\'" id))
    (user-error "Component identity must contain letters, digits, _ or -"))
  id)

(defun webx-view--children (content)
  "Normalize composable CONTENT into a list of non-nil children."
  (cond ((null content) nil)
        ((or (stringp content)
             (and (car-safe content) (symbolp (car content))))
         (list content))
        (t (delq nil (copy-sequence content)))))

(defun webx-view--metadata-body (fields presentation)
  "Render metadata FIELDS in PRESENTATION (`definition-list' or `yaml')."
  (pcase presentation
    ('yaml
     `(pre ((class . "webx-metadata webx-metadata--yaml"))
           ,(mapconcat
             (lambda (field)
               (format "%s: %s"
                       (car field)
                       (cond
                        ((null (cdr field)) "null")
                        ((or (eq (cdr field) :json-false)
                             (eq (cdr field) :false)) "false")
                        ((eq (cdr field) :null) "null")
                        (t (format "%s" (cdr field))))))
             fields "\n")))
    ('definition-list
     `(dl ((class . "webx-metadata"))
          ,@(mapcan
             (lambda (field)
               `((dt nil ,(format "%s" (car field)))
                 (dd nil ,(webx-view--format-scalar (cdr field)))))
             fields)))
    (_ (user-error "Unsupported metadata presentation: %S" presentation))))

(cl-defun webx-metadata (fields &key summary (open t) (presentation 'definition-list))
  "Present ordered FIELDS as labeled metadata, omitting an empty group.
FIELDS is an alist of display names and scalar values.  Strings are text,
not HTML.  Zero and `:json-false'/`:false' retain their values; nil
becomes an em dash.  PRESENTATION is `definition-list' (default) or
`yaml' for escaped plain-text frontmatter rendering.
SUMMARY adds a native disclosure, initially expanded when OPEN is non-nil.
Keep domain extraction and formatting outside this component."
  (when fields
    (let ((body (webx-view--metadata-body fields presentation)))
      (if summary
          `(details ,(when open '((open . "open")))
                    (summary nil ,summary) ,body)
        body))))

(cl-defun webx-breadcrumbs (items &key (label "Location"))
  "Present ordered breadcrumb ITEMS as native links and current text.
Each item has :label, optional :identifier, :href and :current.  Current
items carry aria-current and are plain text.  Empty ITEMS produce nil.
LABEL names the navigation landmark.  No client script is required."
  (when items
    `(nav ((class . "webx-breadcrumbs") (aria-label . ,label))
          (ol nil
              ,@(seq-map
                 (lambda (item)
                   (let* ((current (plist-get item :current))
                          (href (and (not current) (plist-get item :href)))
                          (identifier (plist-get item :identifier))
                          (attributes
                           (append (when href `((href . ,href)))
                                   (when current
                                     '((class . "webx-breadcrumb-current")
                                       (aria-current . "page"))))))
                     `(li nil
                          (,(if href 'a 'span) ,attributes
                           ,@(when identifier
                               `((span ((class . "webx-identifier"))
                                       ,identifier) " "))
                           ,(plist-get item :label)))))
                 items)))))

(cl-defun webx-prose (content &key title)
  "Present plain-text paragraphs or `webx-trusted-html' CONTENT.
A single string is one escaped paragraph; a list of strings renders
multiple paragraphs.  Raw DOM or untagged HTML strings are never
interpreted as markup; wrap pre-sanitized imported HTML explicitly with
`webx-trusted-html'.  Font-family choices remain application policy."
  (cond
   ((webx-view--trusted-html-p content)
    (let ((origin (webx-view--trusted-html-origin content)))
      `(article ,(delq nil (list '(class . "webx-prose webx-prose--imported")
                                 (when origin
                                   (cons 'data-webx-origin origin))))
                ,@(when title `((h2 nil ,title)))
                (webx--raw-html nil ,(webx-view--trusted-html-html content)))))
   (t
    (let ((texts (if (stringp content) (list content) content)))
      (unless (and (listp texts) (seq-every-p #'stringp texts))
        (user-error
         "Prose must be plain text, a string list, or webx-trusted-html"))
      `(article ((class . "webx-prose"))
                ,@(when title `((h2 nil ,title)))
                ,@(seq-map (lambda (text) `(p nil ,text)) texts))))))

;;; Semantic authoring primitives & operation-bound forms

(defvar webx-view--form-keys nil
  "Optional hash table tracking form keys rendered inside `webx-page'.")

(cl-defstruct (webx-view--field
               (:constructor webx-view--field-create))
  "Deferred field descriptor resolved against its enclosing `webx-form' key."
  (name nil)
  (label nil)
  (type 'text)
  (value nil)
  (placeholder nil)
  (required nil)
  (disabled nil)
  (readonly nil)
  (hidden nil)
  (errors nil)
  (description nil)
  (options nil)
  (autocomplete nil)
  (form-key nil)
  (class nil))

(defun webx-view--key-string (key)
  "Validate and convert component KEY symbol/string to an HTML ID token."
  (let ((str (webx-http--symbol-or-string-name key)))
    (unless str
      (user-error "Component key must be a string or symbol: %S" key))
    (webx-view--identity str)))

(defun webx-view--resolve-link-target (href operation params query registry)
  "Return raw URL string from HREF or OPERATION/PARAMS/QUERY."
  (cond
   (operation
    (webx-http-operation-url
     (webx-view--resolve-operation operation registry) params query))
   (href href)
   (t (user-error "Expected :href or :operation"))))

(defun webx-view--normalize-url (href operation params query prefix registry)
  "Compute target URL from HREF or OPERATION/PARAMS/QUERY."
  (let ((base (webx-view--resolve-link-target
               href operation params query registry)))
    (if (and prefix (string-prefix-p "/" base) (not (string-prefix-p prefix base)))
        (concat (string-remove-suffix "/" prefix) base)
      base)))

(cl-defun webx-link (label &key href operation params query prefix registry
                           class current aria-label title)
  "Render a semantic link labeled LABEL targeting HREF or OPERATION."
  (let* ((url (webx-view--normalize-url href operation params query prefix registry))
         (classes (if class (concat "webx-link " class) "webx-link"))
         (attrs (delq nil
                      (list (cons 'href url)
                            (cons 'class classes)
                            (when current '(aria-current . "page"))
                            (when aria-label (cons 'aria-label aria-label))
                            (when title (cons 'title title))))))
    `(a ,attrs ,label)))

(cl-defun webx-action (label &key href operation params query prefix registry
                             submit (type "button") name value disabled
                             class aria-label title)
  "Render a semantic action control (link when HREF/OPERATION, else button).
When SUBMIT is non-nil, render a submit button inside the enclosing form."
  (if (and (not submit) (or href operation))
      (webx-link label :href href :operation operation :params params
                 :query query :prefix prefix :registry registry
                 :class (if class (concat "webx-btn webx-action " class)
                          "webx-btn webx-action")
                 :aria-label aria-label :title title)
    (let* ((btn-type (if submit "submit" type))
           (classes (if class (concat "webx-btn webx-action " class)
                      "webx-btn webx-action"))
           (attrs (delq nil
                        (list (cons 'type btn-type)
                              (cons 'class classes)
                              (when name (cons 'name (webx-view--key-string name)))
                              (when value (cons 'value (format "%s" value)))
                              (when disabled '(disabled . "disabled"))
                              (when aria-label (cons 'aria-label aria-label))
                              (when title (cons 'title title))))))
      `(button ,attrs ,label))))

(defun webx-view--field-errors-list (field name form-errors)
  "Return merged list of error strings for FIELD NAME."
  (let* ((direct (webx-view--field-errors field))
         (mapped (cdr (seq-find (lambda (p)
                                  (equal (webx-view--key-string (car p)) name))
                                form-errors)))
         (direct-list (if (listp direct) direct (list direct))))
    (delq nil (append direct-list (when mapped (list mapped))))))

(defun webx-view--field-input-attrs (field id name type-str val-str describedby all-errs)
  "Build HTML attribute alist for FIELD control."
  (delq nil
        (list (cons 'id id)
              (cons 'name name)
              (unless (string= type-str "textarea") (cons 'type type-str))
              (unless (string= type-str "textarea") (cons 'value val-str))
              (when-let* ((ph (webx-view--field-placeholder field)))
                (cons 'placeholder ph))
              (when-let* ((ac (webx-view--field-autocomplete field)))
                (cons 'autocomplete ac))
              (when (webx-view--field-required field) '(required . "required"))
              (when (webx-view--field-disabled field) '(disabled . "disabled"))
              (when (webx-view--field-readonly field) '(readonly . "readonly"))
              (when describedby
                (cons 'aria-describedby (string-join describedby " ")))
              (when all-errs '(aria-invalid . "true")))))

(defun webx-view--render-field-control (type-str input-attrs val-str options)
  "Render textarea, select, or input control for TYPE-STR."
  (cond
   ((string= type-str "textarea") `(textarea ,input-attrs ,val-str))
   ((string= type-str "select")
    `(select ,(seq-remove (lambda (a) (memq (car a) '(type value))) input-attrs)
             ,@(seq-map (lambda (opt)
                          (let ((oval (format "%s" (car opt))))
                            `(option ,(delq nil
                                            (list (cons 'value oval)
                                                  (when (equal oval val-str)
                                                    '(selected . "selected"))))
                                     ,(format "%s" (cdr opt)))))
                        options)))
   (t `(input ,input-attrs))))

(defun webx-view--render-field (field form-key form-errors)
  "Render deferred FIELD descriptor scoped under FORM-KEY with FORM-ERRORS."
  (let* ((name (webx-view--field-name field))
         (effective-key (or (webx-view--field-form-key field) form-key))
         (id (if effective-key
                 (concat effective-key "-" name)
               (user-error "Field %s requires enclosing webx-form or :form-key"
                           name)))
         (type (webx-view--field-type field))
         (type-str (if (symbolp type) (symbol-name type) type))
         (val (webx-view--field-value field))
         (val-str (if (null val) "" (format "%s" val)))
         (desc (webx-view--field-description field))
         (all-errs (webx-view--field-errors-list field name form-errors))
         (desc-id (when desc (concat id "-desc")))
         (err-id (when all-errs (concat id "-err")))
         (describedby (delq nil (list desc-id err-id)))
         (input-attrs (webx-view--field-input-attrs
                       field id name type-str val-str describedby all-errs)))
    (if (or (webx-view--field-hidden field) (string= type-str "hidden"))
        `(input ((type . "hidden") (id . ,id) (name . ,name) (value . ,val-str)))
      (let ((classes (if (webx-view--field-class field)
                         (concat "webx-field " (webx-view--field-class field))
                       "webx-field"))
            (label (webx-view--field-label field))
            (control (webx-view--render-field-control
                      type-str input-attrs val-str
                      (webx-view--field-options field))))
        `(div ((class . ,classes))
              ,@(when label `((label ((for . ,id)) ,label)))
              ,control
              ,@(when desc
                  `((p ((id . ,desc-id) (class . "webx-field-desc")) ,desc)))
              ,@(when all-errs
                  `((p ((id . ,err-id) (class . "webx-field-error") (role . "alert"))
                       ,(string-join all-errs "; ")))))))))

(cl-defun webx-field (name &key label (type 'text) value placeholder required
                           disabled readonly hidden errors description options
                           autocomplete form-key class)
  "Declare a labeled form field NAME.
Inside `webx-form', its HTML id is derived from the form's `:key' and
NAME.  Pass `:form-key' explicitly to render standalone."
  (let* ((field-name (webx-view--key-string name))
         (norm-key (when form-key (webx-view--key-string form-key)))
         (spec (webx-view--field-create
                :name field-name :label label :type type :value value
                :placeholder placeholder :required required :disabled disabled
                :readonly readonly :hidden hidden :errors errors
                :description description :options options
                :autocomplete autocomplete :form-key norm-key :class class)))
    (if norm-key
        (webx-view--render-field spec norm-key nil)
      spec)))

(defun webx-view--resolve-form-children (children form-key form-errors seen-fields)
  "Resolve deferred `webx-view--field' entries in CHILDREN under FORM-KEY."
  (let (out)
    (dolist (child (webx-view--children children))
      (cond
       ((webx-view--field-p child)
        (let ((fname (webx-view--field-name child)))
          (when (map-elt seen-fields fname)
            (user-error "Duplicate field %s in form %s" fname form-key))
          (setf (map-elt seen-fields fname) t)
          (push (webx-view--render-field child form-key form-errors) out)))
       (t (push child out))))
    (nreverse out)))

(defun webx-view--form-action (spec action prefix)
  "Compute form action attribute from SPEC, ACTION, and optional PREFIX."
  (let ((raw (or (plist-get spec :action) action "")))
    (if (and prefix (string-prefix-p "/" raw) (not (string-prefix-p prefix raw)))
        (concat (string-remove-suffix "/" prefix) raw)
      raw)))

(defun webx-view--form-method (spec method)
  "Compute validated lowercase form method from SPEC or METHOD."
  (let ((eff (or (plist-get spec :method)
                 (if method (downcase (format "%s" method)) "get"))))
    (unless (member eff '("get" "post"))
      (user-error "Native HTML forms support only GET and POST, got: %s" eff))
    eff))

(cl-defun webx-form (&key key operation params prefix registry action method
                          enctype label role errors field-errors children
                          class)
  "Build a semantic native HTML form with stable explicit KEY.
When OPERATION is supplied, derives `action', `method', and `enctype'
from the operation descriptor and rejects browser-incompatible methods
\(PUT/PATCH/DELETE) with `user-error'.  Duplicate field names within KEY
fail validation."
  (unless key
    (user-error "webx-form requires an explicit :key"))
  (let* ((form-key (webx-view--key-string key))
         (op (when operation (webx-view--resolve-operation operation registry)))
         (spec (when op (webx-http-form-spec op params)))
         (eff-action (webx-view--form-action spec action prefix))
         (eff-method (webx-view--form-method spec method))
         (eff-enctype (or (plist-get spec :enctype) enctype))
         (resolved (webx-view--resolve-form-children
                    children form-key field-errors
                    (make-hash-table :test #'equal)))
         (form-errs (when errors (if (listp errors) errors (list errors))))
         (classes (if class (concat "webx-form " class) "webx-form"))
         (attrs (delq nil
                      (list (cons 'id form-key)
                            (cons 'class classes)
                            (cons 'action eff-action)
                            (cons 'method eff-method)
                            (when eff-enctype (cons 'enctype eff-enctype))
                            (when label (cons 'aria-label label))
                            (when role (cons 'role role))))))
    `(form ,attrs
           ,@(when form-errs
               `((div ((class . "webx-form-errors") (role . "alert"))
                      (ul nil ,@(seq-map (lambda (e) `(li nil ,e)) form-errs)))))
           ,@resolved)))

(defun webx-view--section-heading-p (title identifier subtitle actions count)
  "Return non-nil when any section heading field is present."
  (or title identifier subtitle actions (not (null count))))

(cl-defun webx-section (&key id title identifier count (level 2) subtitle actions
                             body children class)
  "Render a semantic `<section>' with separate TITLE, IDENTIFIER, and COUNT."
  (when id (webx-view--identity id))
  (let* ((classes (if class (concat "webx-section " class) "webx-section"))
         (attrs (delq nil (list (when id (cons 'id id))
                                (cons 'class classes))))
         (content (webx-view--children (or children body)))
         (tag (intern (format "h%d" (max 1 (min 6 level)))))
         (heading (when (webx-view--section-heading-p
                         title identifier subtitle actions count)
                    `(div ((class . "webx-section-header"))
                          (div ((class . "webx-section-heading"))
                               (,tag ((class . "webx-section-title"))
                                     ,@(when identifier
                                         `((span ((class . "webx-identifier"))
                                                 ,identifier) " "))
                                     ,(or title ""))
                               ,@(when (not (null count))
                                   `((span ((class . "webx-badge webx-section-count"))
                                           ,(format "%s" count))))
                               ,@(when subtitle
                                   `((p ((class . "webx-section-subtitle"))
                                        ,subtitle))))
                          ,@(when actions
                              `((div ((class . "webx-section-actions"))
                                     ,@(webx-view--children actions))))))))
    `(section ,attrs
              ,@(when heading (list heading))
              ,@content)))

(defun webx-view--collection-item
    (item key title identifier description href operation params query prefix registry)
  "Render a single collection list item for ITEM."
  (let* ((item-id (when key (funcall key item)))
         (item-title (if title (funcall title item) (format "%s" item)))
         (item-ident (when identifier (funcall identifier item)))
         (item-desc (when description (funcall description item)))
         (item-href (when href (funcall href item)))
         (item-params (when params (funcall params item)))
         (item-query (when query (funcall query item)))
         (url (when (or operation item-href)
                (webx-view--normalize-url
                 item-href operation item-params item-query prefix registry)))
         (li-attrs (when item-id `((id . ,(format "%s" item-id))))))
    `(li ,li-attrs
         ,@(when item-ident
             `((span ((class . "webx-identifier")) ,item-ident) " "))
         ,(if url `(a ((href . ,url)) ,item-title) `(span nil ,item-title))
         ,@(when item-desc
             `((p ((class . "webx-collection-desc")) ,item-desc))))))

(cl-defun webx-collection (&key id items key title identifier description href
                                operation params query prefix registry
                                (empty-message "No items.") class)
  "Render a semantic linked list for ITEMS.
KEY, TITLE, IDENTIFIER, DESCRIPTION, HREF, PARAMS, and QUERY are
optional functions taking one item.  When OPERATION is supplied, each
item's URL is derived from the operation descriptor and PARAMS."
  (when id (webx-view--identity id))
  (if (seq-empty-p items)
      (webx-empty-state :message empty-message)
    (let* ((classes (if class (concat "webx-collection " class) "webx-collection"))
           (attrs (delq nil (list (when id (cons 'id id))
                                  (cons 'class classes)))))
      `(ul ,attrs
           ,@(seq-map (lambda (item)
                        (webx-view--collection-item
                         item key title identifier description href
                         operation params query prefix registry))
                      items)))))

(defun webx-view--check-unique-form-ids (node seen)
  "Signal `user-error' if DOM NODE contains duplicate form IDs in SEEN."
  (when (consp node)
    (when (eq (car node) 'form)
      (when-let* ((fid (alist-get 'id (cadr node))))
        (when (map-elt seen fid)
          (user-error "Duplicate form key in page: %s" fid))
        (setf (map-elt seen fid) t)))
    (dolist (child (cddr node))
      (webx-view--check-unique-form-ids child seen))))

(cl-defun webx-page (&key title header nav footer body children styles
                          extra-css scripts head-extra body-attrs full-bleed
                          (include-base-css t) (lang "en"))
  "Build a complete semantic page automatically including `webx-view-stylesheet'.
Validates unique form keys across rendered content."
  (let* ((all-styles (if include-base-css
                         (cons (webx-view-stylesheet) styles)
                       styles))
         (content (webx-view--children (or children body)))
         (page (webx-dom-page
                :title title
                :header header
                :nav nav
                :footer footer
                :body content
                :styles all-styles
                :extra-css extra-css
                :scripts scripts
                :head-extra head-extra
                :body-attrs body-attrs
                :full-bleed full-bleed
                :include-base-css include-base-css
                :lang lang)))
    (webx-view--check-unique-form-ids page (make-hash-table :test #'equal))
    page))

(cl-defun webx-workspace (&key (id "webx-workspace") navigation content
                              inspector (navigation-label "Navigation")
                              (inspector-label "Details"))
  "Compose CONTENT with optional NAVIGATION and INSPECTOR panes.
ID scopes all component identities and must be unique within the page.
Labels name both pane landmarks and their toggle buttons.  Content accepts
text or existing component views.  Native HTML exposes every supplied pane;
`createWorkspace' adds responsive defaults and explicit-choice persistence.
Include `webx-view-stylesheet' in the page's styles."
  (webx-view--identity id)
  (let ((panes (delq nil
                     (list (when navigation
                             (list :name "navigation" :label navigation-label
                                   :content navigation))
                           (when inspector
                             (list :name "inspector" :label inspector-label
                                   :content inspector))))))
    `(div ((id . ,id) (class . "webx-workspace"))
          ,@(when panes
              `((div ((class . "webx-workspace-controls"))
                     ,@(seq-map
                        (lambda (pane)
                          (let ((name (plist-get pane :name)))
                            `(button ((id . ,(concat id "-toggle-" name))
                                      (type . "button")
                                      (aria-expanded . "true")
                                      (aria-controls . ,(concat id "-" name)))
                                     ,(plist-get pane :label))))
                        panes))))
          (div ((class . "webx-workspace-body"))
               ,@(when navigation
                   `((aside ((id . ,(concat id "-navigation"))
                             (class . "webx-workspace-navigation")
                             (aria-label . ,navigation-label))
                            ,@(webx-view--children navigation))))
               (section ((id . ,(concat id "-content"))
                         (class . "webx-workspace-content")
                         (aria-label . "Content"))
                        ,@(webx-view--children content))
               ,@(when inspector
                   `((aside ((id . ,(concat id "-inspector"))
                             (class . "webx-workspace-inspector")
                             (aria-label . ,inspector-label))
                            ,@(webx-view--children inspector))))))))

(cl-defun webx-command-menu (&key (id "webx-command-menu")
                                 (title "Find a command") search-label preview)
  "Build an optional search dialog identified by ID and named TITLE.
SEARCH-LABEL names its combobox, defaulting to TITLE.  When PREVIEW
is non-nil, add a side-by-side preview inset (`#<ID>-preview').
The shared `createCommandMenu' enhancement supplies results,
selection, preview rendering and focus.  ID scopes child identities.
Keep essential navigation available as ordinary links outside this
optional dialog."
  (webx-view--identity id)
  (let ((results `(div ((id . ,(concat id "-results"))
                        (class . "webx-command-results") (role . "listbox")
                        (aria-label . ,title)) " "))
        (dialog-class (if preview
                          "webx-command-menu webx-command-menu--with-preview"
                        "webx-command-menu")))
    `(dialog ((id . ,id) (class . ,dialog-class) (aria-label . ,title))
             (div ((class . "webx-command-input"))
                  (input ((id . ,(concat id "-query")) (type . "search")
                          (aria-label . ,(or search-label title))
                          (role . "combobox")
                          (aria-controls . ,(concat id "-results"))
                          (aria-expanded . "false") (aria-autocomplete . "list")
                          (placeholder . ,title) (autocomplete . "off")))
                  (button ((id . ,(concat id "-close")) (type . "button")
                           (class . "webx-command-close")
                           (aria-label . "Close")
                           (title . "Close (Esc / Ctrl-g)"))
                          "×"))
             ,(if preview
                  `(div ((class . "webx-command-body"))
                        ,results
                        (aside ((id . ,(concat id "-preview"))
                                (class . "webx-command-preview")
                                (aria-label . "Preview"))
                               " "))
                results))))

(cl-defun webx-popup-menu (&key (id "webx-popup-menu") label items
                                trigger-class menu-label (align 'left) class)
  "Build a native disclosure popup menu selector identified by ID.
LABEL names the trigger button.  ITEMS is a list of plists, each with
:label and optional :value, :href, :current and :description.
TRIGGER-CLASS appends extra classes to the trigger summary element.
CLASS appends extra classes to the outer `<details>' element.
MENU-LABEL sets the menu aria-label, defaulting to LABEL.
ALIGN is either `left' (default) or `right'.
Returns nil when ITEMS is empty.  Works without JavaScript or CSS;
`createPopupMenu' enhances keyboard navigation, Escape and click-outside."
  (webx-view--identity id)
  (unless (memq align '(left right))
    (user-error "Popup menu align must be left or right"))
  (when items
    (let* ((base-class (if (eq align 'right)
                           "webx-popup-menu webx-popup-menu--right"
                         "webx-popup-menu"))
           (menu-class (if class (concat base-class " " class) base-class))
           (summary-class (if trigger-class
                              (concat "webx-popup-menu-trigger " trigger-class)
                            "webx-popup-menu-trigger")))
      `(details ((id . ,id) (class . ,menu-class))
                (summary ((class . ,summary-class)) ,label)
                (ul ((id . ,(concat id "-menu"))
                     (class . "webx-popup-menu-list")
                     (role . "menu")
                     (aria-label . ,(or menu-label label)))
                    ,@(seq-map
                       (lambda (item)
                         (let* ((item-label (plist-get item :label))
                                (value (plist-get item :value))
                                (href (plist-get item :href))
                                (current (plist-get item :current))
                                (description (plist-get item :description))
                                (item-class (if current
                                                "webx-popup-menu-item webx-popup-menu-item-current"
                                              "webx-popup-menu-item"))
                                (attrs (append
                                        `((class . ,item-class)
                                          (role . "menuitem"))
                                        (if href
                                            `((href . ,href))
                                          '((type . "button")))
                                        (when value
                                          `((data-value . ,(format "%s" value))))
                                        (when current
                                          '((aria-current . "true"))))))
                           `(li ((role . "none") (class . "webx-popup-menu-entry"))
                                (,(if href 'a 'button) ,attrs
                                 (span ((class . "webx-popup-menu-label"))
                                       ,item-label)
                                 ,@(when description
                                     `((span ((class . "webx-popup-menu-desc"))
                                             ,description)))))))
                       items))))))

(defun webx-view--tab-item (item)
  "Build one link- or button-backed tab node from ITEM plist."
  (let* ((item-id (format "%s" (or (plist-get item :id) "")))
         (href (plist-get item :href))
         (count (plist-get item :count))
         (active (or (plist-get item :active) (plist-get item :current)))
         (aria-label (plist-get item :aria-label))
         (el-class (if active "webx-tab webx-tab--active" "webx-tab"))
         (state-attr (if href
                         (when active '(aria-current . "page"))
                       (cons 'aria-selected (if active "true" "false"))))
         (attrs (append
                 (delq nil
                       (list (cons 'class el-class)
                             (unless (string-empty-p item-id)
                               (cons 'data-webx-tab item-id))
                             (if href (cons 'href href) '(type . "button"))
                             (unless href '(role . "tab"))
                             state-attr
                             (when aria-label (cons 'aria-label aria-label))))
                 (plist-get item :attrs))))
    `(,(if href 'a 'button) ,attrs
      (span ((class . "webx-tab-label")) ,(plist-get item :label))
      ,@(when (not (null count))
          `((span ((class . "webx-tab-count")) ,(format "%s" count)))))))

(cl-defun webx-tab-bar (&key id (label "Views") items (position 'top)
                             (scrollable t) class tabs-root)
  "Render a link- or button-backed tab strip for ITEMS.
Each item plist takes :id, :label, and optional :href, :count, :active,
:current, :aria-label, and :attrs.  When any item supplies :href, render
a `<nav>' landmark with `aria-current=\"page\"' links; otherwise render
a `role=\"tablist\"' container with `role=\"tab\"' buttons carrying
`aria-selected'.  POSITION is `top' or `bottom'; SCROLLABLE enables
horizontal scroll-snap.  Returns nil when ITEMS is empty."
  (when id (webx-view--identity id))
  (unless (memq position '(top bottom))
    (user-error "Tab bar position must be top or bottom"))
  (when items
    (let* ((has-links (seq-some (lambda (item) (plist-get item :href)) items))
           (bar-classes
            (string-join
             (delq nil
                   (list "webx-tab-bar"
                         (if (eq position 'bottom)
                             "webx-tab-bar--bottom"
                           "webx-tab-bar--top")
                         (when scrollable "webx-tab-bar--scroll")
                         class))
             " "))
           (root-attrs
            (delq nil
                  (list (when id (cons 'id id))
                        (cons 'class bar-classes)
                        (cons 'aria-label label)
                        (unless has-links '(role . "tablist"))
                        (when tabs-root '(data-webx-tabs . "true"))))))
      `(,(if has-links 'nav 'div) ,root-attrs
        ,@(seq-map #'webx-view--tab-item items)))))

(defun webx-view--chip-item (item active)
  "Build one link- or button-backed filter chip node from ITEM plist."
  (let* ((val (or (plist-get item :value) (plist-get item :id)))
         (val-str (unless (null val) (format "%s" val)))
         (href (plist-get item :href))
         (count (plist-get item :count))
         (is-active
          (cond
           ((plist-member item :pressed) (plist-get item :pressed))
           ((plist-member item :active) (plist-get item :active))
           ((not (null active)) (equal (format "%s" active) val-str))))
         (state-attr (if href
                         (when is-active '(aria-current . "true"))
                       (cons 'aria-pressed (if is-active "true" "false"))))
         (el-attrs (delq nil
                         (list '(class . "webx-chip")
                               (if href (cons 'href href) '(type . "button"))
                               (when val-str (cons 'data-value val-str))
                               state-attr))))
    `(,(if href 'a 'button) ,el-attrs
      ,(plist-get item :label)
      ,@(when (not (null count))
          `((span ((class . "webx-chip-count")) ,(format "%s" count)))))))

(cl-defun webx-chip-group (&key id (label "Filters") items active class)
  "Render a horizontal row of filter chips for ITEMS.
Each item plist accepts :label, :value (or :id), and optional :href,
:count, :pressed, and :active.  ACTIVE matches an item's :value or :id
when :pressed is omitted.  Returns nil when ITEMS is empty."
  (when id (webx-view--identity id))
  (when items
    (let* ((classes (if class (concat "webx-chips " class) "webx-chips"))
           (attrs (delq nil
                        (list (when id (cons 'id id))
                              (cons 'class classes)
                              '(role . "group")
                              (cons 'aria-label label)))))
      `(div ,attrs
            ,@(seq-map (lambda (item) (webx-view--chip-item item active))
                       items)))))

(cl-defun webx-empty-state (&key title message action class)
  "Render a quiet status block for empty views or search results.
TITLE and MESSAGE are plain text; ACTION accepts optional view nodes."
  (let ((classes (if class (concat "webx-empty-state " class) "webx-empty-state")))
    `(div ((class . ,classes) (role . "status"))
          ,@(when title
              `((p ((class . "webx-empty-state-title")) ,title)))
          ,@(when message
              `((p ((class . "webx-empty-state-message")) ,message)))
          ,@(when action
              `((div ((class . "webx-empty-state-action"))
                     ,@(webx-view--children action)))))))

(cl-defun webx-section-header (&key id title count (level 2) subtitle actions class)
  "Render a semantic section heading with optional COUNT, SUBTITLE, and ACTIONS.
LEVEL selects `h1' through `h6' (default 2)."
  (when id (webx-view--identity id))
  (unless (and (integerp level) (<= 1 level) (<= level 6))
    (user-error "Section header level must be an integer between 1 and 6"))
  (let ((tag (intern (format "h%d" level)))
        (classes (if class (concat "webx-section-header " class) "webx-section-header")))
    `(div ,(delq nil (list (when id (cons 'id id))
                           (cons 'class classes)))
          (div ((class . "webx-section-heading"))
               (,tag ((class . "webx-section-title")) ,title)
               ,@(when (not (null count))
                   `((span ((class . "webx-badge webx-section-count"))
                           ,(format "%s" count))))
               ,@(when subtitle
                   `((p ((class . "webx-section-subtitle")) ,subtitle))))
          ,@(when actions
              `((div ((class . "webx-section-actions"))
                     ,@(webx-view--children actions)))))))

(cl-defun webx-brand-header (&key (logo "w.") (wordmark "webx")
                                  (href "/") title controls)
  "Render a unified brand header bar with LOGO, WORDMARK, and CONTROLS.
HREF sets the brand link target; TITLE sets its tooltip."
  (let ((link-attrs (delq nil (list '(class . "webx-brand")
                                    (cons 'href href)
                                    (when title (cons 'title title))))))
    `(header ((class . "webx-header"))
             (a ,link-attrs
                (span ((class . "webx-logo-mark") (aria-hidden . "true")) ,logo)
                (span ((class . "webx-wordmark")) ,wordmark))
             ,@(when controls
                 `((div ((class . "webx-header-controls"))
                        ,@(webx-view--children controls)))))))

(defun webx-control-content (icon label)
  "Return DOM children for a header or action button with ICON and LABEL."
  `((span ((class . "webx-icon") (aria-hidden . "true")) ,icon)
    (span ((class . "webx-btn-label")) ,label)))

(cl-defun webx-display-menu (&key (id "webx-display") (label "Display")
                                (icon "◐") (controls-display "both")
                                (theme "light") (font "serif")
                                (theme-group t) (font-group t)
                                (controls-group t) extra)
  "Render a native `<details>' display-settings popover identified by ID.
Exposes Theme (Light/Dark), Font (Serif/Sans), and Controls
\(Icons/Labels/Both) radio groups styled by `webx-view-stylesheet'.
EXTRA appends optional app-specific toggle groups or controls."
  (webx-view--identity id)
  (let ((btn-checked (lambda (a b) (if (string= a b) "true" "false"))))
    `(details ((id . ,id) (class . "webx-display-menu"))
              (summary ((id . ,(concat id "-trigger"))
                        (class . "webx-display-trigger")
                        (aria-label . ,(concat label " settings"))
                        (title . ,(concat label " settings")))
                       ,@(webx-control-content icon label))
              (div ((class . "webx-display-popover") (role . "menu")
                    (aria-label . ,(concat label " settings")))
                   ,@(when theme-group
                       `((div ((class . "webx-display-group") (role . "group")
                               (aria-label . "Theme"))
                              (span ((class . "webx-display-heading")) "Theme")
                              (div ((class . "webx-display-options"))
                                   (button ((type . "button") (role . "menuitemradio")
                                            (data-webx-theme-choice . "light")
                                            (aria-checked . ,(funcall btn-checked theme "light"))
                                            (aria-pressed . ,(funcall btn-checked theme "light")))
                                           "Light")
                                   (button ((type . "button") (role . "menuitemradio")
                                            (data-webx-theme-choice . "dark")
                                            (aria-checked . ,(funcall btn-checked theme "dark"))
                                            (aria-pressed . ,(funcall btn-checked theme "dark")))
                                           "Dark")))))
                   ,@(when font-group
                       `((div ((class . "webx-display-group") (role . "group")
                               (aria-label . "Font"))
                              (span ((class . "webx-display-heading")) "Font")
                              (div ((class . "webx-display-options"))
                                   (button ((type . "button") (role . "menuitemradio")
                                            (data-webx-font-choice . "serif")
                                            (aria-checked . ,(funcall btn-checked font "serif"))
                                            (aria-pressed . ,(funcall btn-checked font "serif")))
                                           "Serif")
                                   (button ((type . "button") (role . "menuitemradio")
                                            (data-webx-font-choice . "sans")
                                            (aria-checked . ,(funcall btn-checked font "sans"))
                                            (aria-pressed . ,(funcall btn-checked font "sans")))
                                           "Sans")))))
                   ,@(when controls-group
                       `((div ((class . "webx-display-group") (role . "group")
                               (aria-label . "Controls"))
                              (span ((class . "webx-display-heading")) "Controls")
                              (div ((class . "webx-display-options webx-display-options--three"))
                                   (button ((type . "button") (role . "menuitemradio")
                                            (data-webx-controls-choice . "icons")
                                            (aria-checked . ,(funcall btn-checked controls-display "icons"))
                                            (aria-pressed . ,(funcall btn-checked controls-display "icons")))
                                           "Icons")
                                   (button ((type . "button") (role . "menuitemradio")
                                            (data-webx-controls-choice . "labels")
                                            (aria-checked . ,(funcall btn-checked controls-display "labels"))
                                            (aria-pressed . ,(funcall btn-checked controls-display "labels")))
                                           "Labels")
                                   (button ((type . "button") (role . "menuitemradio")
                                            (data-webx-controls-choice . "both")
                                            (aria-checked . ,(funcall btn-checked controls-display "both"))
                                            (aria-pressed . ,(funcall btn-checked controls-display "both")))
                                           "Both")))))
                   ,@(webx-view--children extra)))))

(cl-defun webx-view-font-head (&key mono-only)
  "Return Google Fonts `<link>' dom nodes suitable for `:head-extra'.
When MONO-ONLY is non-nil, include only Source Code Pro; otherwise
include Source Code Pro, Source Sans 3, and Source Serif 4."
  (let ((href (if mono-only
                  "https://fonts.googleapis.com/css2?family=Source+Code+Pro:wght@400;500&display=swap"
                "https://fonts.googleapis.com/css2?family=Source+Code+Pro:wght@400;500;600&family=Source+Sans+3:ital,wght@0,400;0,500;0,600;0,700;1,400&family=Source+Serif+4:ital,wght@0,400;0,500;0,600;0,700;1,400&display=swap")))
    `((link ((rel . "preconnect") (href . "https://fonts.googleapis.com")))
      (link ((rel . "preconnect") (href . "https://fonts.gstatic.com")
             (crossorigin . "anonymous")))
      (link ((rel . "stylesheet") (href . ,href))))))

(defun webx-controls-display-stylesheet ()
  "Return shared CSS rules for icons/labels/both header control display modes."
  '(("[data-controls-display=icons] .webx-btn-label"
     (position . "absolute") (width . "1px") (height . "1px")
     (padding . "0") (margin . "-1px") (overflow . "hidden")
     (clip . "rect(0,0,0,0)") (white-space . "nowrap") (border . "0"))
    ("[data-controls-display=labels] .webx-icon"
     (display . "none"))))

(defun webx-syntax-stylesheet (&optional scope-prefix)
  "Return light/dark syntax-token CSS rules for `.tok-*' classes.
Optional SCOPE-PREFIX restricts selectors (e.g. \".denote-prose\")."
  (let* ((pfx (if (and scope-prefix (not (string-empty-p scope-prefix)))
                  (concat scope-prefix " ")
                ""))
         (dark (lambda (sel) (concat "[data-theme=dark] " pfx sel)))
         (sel (lambda (name) (concat pfx name))))
    `((,(funcall sel ".tok-kw") (color . "#7c3aed"))
      (,(funcall sel ".tok-str") (color . "#1e6f43"))
      (,(funcall sel ".tok-cmt") (color . "#64748b") (font-style . "italic"))
      (,(funcall sel ".tok-fn") (color . "#2648b8"))
      (,(funcall sel ".tok-var") (color . "#8a4b08"))
      (,(funcall sel ".tok-type") (color . "#0f6f7f"))
      (,(funcall sel ".tok-const") (color . "#9a2c4f"))
      (,(funcall sel ".tok-num") (color . "#9a2c4f"))
      (,(funcall sel ".tok-builtin") (color . "#5b3fa0"))
      (,(funcall sel ".tok-preproc") (color . "#8f3b26"))
      (,(funcall dark ".tok-kw") (color . "#c4a5ff"))
      (,(funcall dark ".tok-str") (color . "#7fd39e"))
      (,(funcall dark ".tok-cmt") (color . "#94a3b8"))
      (,(funcall dark ".tok-fn") (color . "#8fb4ff"))
      (,(funcall dark ".tok-var") (color . "#f0b875"))
      (,(funcall dark ".tok-type") (color . "#7ad7e6"))
      (,(funcall dark ".tok-const") (color . "#f497b6"))
      (,(funcall dark ".tok-num") (color . "#f497b6"))
      (,(funcall dark ".tok-builtin") (color . "#b9a8ff"))
      (,(funcall dark ".tok-preproc") (color . "#f2a089")))))

(defun webx-view-stylesheet ()
  "Return optional semantic component styles using Webx theme tokens.
No font-family or application-specific pane width is imposed.  Panes stay
readable without JavaScript; client controllers explicitly hide them."
  (append
   (webx-controls-display-stylesheet)
   (webx-syntax-stylesheet)
   '((".webx-brand"
      (display . "inline-flex") (align-items . "center") (gap . "9px")
      (text-decoration . "none") (color . "var(--fg-main)")
      (font-size . "18px") (font-weight . "700")
      (letter-spacing . "-0.02em") (flex . "0 0 auto"))
     (".webx-brand:hover" (text-decoration . "none"))
     (".webx-logo-mark"
      (display . "grid") (place-items . "center")
      (width . "30px") (height . "30px") (border-radius . "7px")
      (background . "var(--fg-main)") (color . "var(--bg-main)")
      (font-family . "var(--font-serif)") (font-style . "italic")
      (font-size . "17px") (font-weight . "600") (line-height . "1")
      (flex . "0 0 auto"))
     (".webx-wordmark" (letter-spacing . "-0.01em"))
     (".webx-header-subtitle"
      (margin . "0") (font-size . "13px") (color . "var(--fg-muted)"))
     (".webx-header-controls"
      (display . "inline-flex") (align-items . "center")
      (gap . "8px") (margin-inline-start . "auto"))
     (".webx-icon" (font-size . "15px") (line-height . "1") (flex . "0 0 auto"))
     (".webx-keyboard-hint"
      (font-family . "var(--font-mono)") (font-size . "11px")
      (color . "var(--fg-muted)") (background . "var(--bg-panel)")
      (border . "1px solid var(--border)") (border-radius . "4px")
      (padding . "1px 5px") (margin-inline-start . "2px"))
     (".webx-header .webx-btn,.webx-header-link,.webx-display-trigger"
      (display . "inline-flex") (align-items . "center") (gap . "6px")
      (white-space . "nowrap") (font-family . "var(--font-ui)")
      (font-size . "14px") (font-weight . "500") (padding . "6px 10px")
      (color . "var(--fg-main)") (background . "var(--bg-main)")
      (border . "1px solid var(--border)") (border-radius . "var(--radius-control, 6px)")
      (min-height . "36px") (min-width . "36px") (cursor . "pointer")
      (list-style . "none") (text-decoration . "none")
      (transition . "background-color 120ms ease,border-color 120ms ease,color 120ms ease,box-shadow 120ms ease"))
     (".webx-header .webx-btn:hover:not(:disabled),.webx-header-link:hover,.webx-display-trigger:hover"
      (background . "var(--bg-panel)") (border-color . "var(--border-strong)")
      (color . "var(--fg-main)") (text-decoration . "none"))
     (".webx-header .webx-btn[aria-expanded=true],.webx-header .webx-btn[aria-pressed=true],.webx-header .webx-btn[aria-selected=true]"
      (background . "var(--bg-tint)") (border-color . "var(--accent)")
      (color . "var(--accent)"))
     (".webx-display-trigger::-webkit-details-marker" (display . "none"))
     (".webx-display-menu" (position . "relative") (display . "inline-block"))
     (".webx-display-menu[open] > .webx-display-trigger"
      (background . "var(--bg-tint)") (border-color . "var(--accent)")
      (color . "var(--accent)"))
     (".webx-display-popover"
      (position . "absolute") (top . "calc(100% + 6px)") (right . "0")
      (z-index . "60") (min-width . "200px") (padding . "12px")
      (background . "var(--bg-main)") (color . "var(--fg-main)")
      (border . "1px solid var(--border)") (border-radius . "8px")
      (box-shadow . "0 8px 24px rgba(0,0,0,0.14)")
      (display . "flex") (flex-direction . "column") (gap . "12px"))
     (".webx-display-group"
      (display . "flex") (flex-direction . "column") (gap . "6px"))
     (".webx-display-heading"
      (font-size . "12px") (font-weight . "600") (color . "var(--fg-muted)")
      (text-transform . "uppercase") (letter-spacing . "0.04em"))
     (".webx-display-options"
      (display . "grid") (grid-template-columns . "1fr 1fr") (gap . "6px"))
     (".webx-display-options--three"
      (grid-template-columns . "repeat(3,minmax(0,1fr))"))
     (".webx-display-options button"
      (display . "inline-flex") (align-items . "center") (justify-content . "center")
      (min-height . "36px") (font-family . "var(--font-ui)") (font-size . "13px")
      (padding . "5px 8px") (border . "1px solid var(--border)")
      (border-radius . "var(--radius-control, 6px)")
      (background . "var(--bg-main)") (color . "var(--fg-main)")
      (cursor . "pointer"))
     (".webx-display-options button:hover:not(:disabled)"
      (background . "var(--bg-panel)") (border-color . "var(--border-strong)"))
     (".webx-display-options button[aria-checked=true]"
      (background . "var(--bg-tint)") (border-color . "var(--accent)")
      (color . "var(--accent)") (font-weight . "600"))
     (".webx-display-toggle"
      (display . "flex") (align-items . "center") (gap . "8px")
      (font-size . "13px") (color . "var(--fg-main)")
      (cursor . "pointer") (padding . "4px 2px") (min-height . "32px"))
     (".webx-display-toggle input[type=checkbox]"
      (min-height . "auto") (width . "16px") (height . "16px") (margin . "0"))
     (".webx-toast-region"
      (position . "fixed") (right . "16px") (bottom . "16px")
      (z-index . "90") (display . "flex") (flex-direction . "column")
      (gap . "8px") (max-width . "min(400px, calc(100vw - 32px))")
      (pointer-events . "none"))
     (".webx-toast"
      (pointer-events . "auto") (display . "flex") (align-items . "flex-start")
      (justify-content . "space-between") (gap . "10px")
      (padding . "10px 14px") (border-radius . "8px")
      (border . "1px solid var(--border)")
      (background . "var(--bg-main)") (color . "var(--fg-main)")
      (box-shadow . "0 8px 24px rgba(0,0,0,0.18)")
      (font-size . "14px") (line-height . "1.4"))
     (".webx-toast[data-kind=error]"
      (border-color . "var(--danger)") (border-inline-start-width . "4px"))
     (".webx-toast[data-kind=warning]"
      (border-color . "var(--warning)") (border-inline-start-width . "4px"))
     (".webx-toast[data-kind=success]"
      (border-color . "var(--success)") (border-inline-start-width . "4px"))
     (".webx-toast[data-kind=info]"
      (border-color . "var(--accent)") (border-inline-start-width . "4px"))
     (".webx-toast-dismiss"
      (flex . "0 0 auto") (min-width . "28px") (min-height . "28px")
      (padding . "0") (border . "0") (background . "transparent")
      (color . "var(--fg-muted)") (font-size . "18px") (line-height . "1")
      (cursor . "pointer"))
     (".webx-toast-dismiss:hover" (color . "var(--fg-main)"))
     (".webx-metadata" (display . "grid")
     (grid-template-columns . "minmax(6rem, max-content) minmax(0, 1fr)")
     (gap . ".4rem 1rem") (padding . "1rem")
     (background . "var(--bg-dim)") (border . "1px solid var(--border)"))
    (".webx-metadata dt" (font-weight . "600"))
    (".webx-metadata dd" (margin . "0") (overflow-wrap . "anywhere"))
    (".webx-metadata--yaml" (display . "block") (font-family . "var(--font-mono, monospace)")
     (white-space . "pre-wrap") (overflow-wrap . "anywhere"))
    (".webx-form" (display . "flex") (flex-direction . "column") (gap . ".75rem"))
    (".webx-field" (display . "flex") (flex-direction . "column") (gap . ".25rem"))
    (".webx-field label" (font-weight . "600"))
    (".webx-field-desc" (margin . "0") (font-size . ".875rem") (color . "var(--fg-muted)"))
    (".webx-field-error,.webx-form-errors" (margin . "0") (color . "var(--danger)"))
    (".webx-collection" (list-style . "none") (padding . "0") (margin . "0"))
    (".webx-collection li" (padding . ".5rem 0") (border-bottom . "1px solid var(--border)"))
    (".webx-collection-desc" (margin . ".25rem 0 0") (color . "var(--fg-muted)"))
    (".webx-breadcrumbs ol" (display . "flex") (flex-wrap . "wrap")
     (gap . ".4rem") (list-style . "none") (padding . "0"))
    (".webx-breadcrumbs li+li::before" (content . "'/'")
     (margin-inline-end . ".4rem"))
    (".webx-identifier" (font-family . "monospace")
     (margin-inline-end . ".4rem"))
    (".webx-prose" (max-width . "75ch") (line-height . "1.65")
     (overflow-wrap . "anywhere"))
    (".webx-workspace-controls" (display . "flex")
     (flex-wrap . "wrap") (gap . ".75rem"))
    (".webx-command-input" (display . "flex") (align-items . "center")
     (flex-wrap . "nowrap") (gap . ".5rem"))
    (".webx-command-input input" (flex . "1 1 auto") (min-width . "0"))
    (".webx-command-close" (flex . "0 0 auto") (display . "grid")
     (place-items . "center") (min-width . "var(--tap-min, 44px)")
     (min-height . "var(--tap-min, 44px)") (padding . "0")
     (border . "1px solid var(--border)")
     (border-radius . "var(--radius, 8px)")
     (background . "transparent") (color . "var(--fg-dim)")
     (font-size . "1.25rem") (line-height . "1") (cursor . "pointer"))
    (".webx-command-close:hover,.webx-command-close:focus-visible"
     (background . "var(--bg-dim)") (color . "var(--fg-main)")
     (border-color . "var(--accent)"))
    (".webx-workspace-body" (display . "flex") (gap . "1rem"))
    (".webx-workspace-content" (flex . "1 1 0") (min-width . "0"))
    (".webx-workspace-navigation,.webx-workspace-inspector"
     (flex . "0 1 18rem") (min-width . "0") (overflow-wrap . "anywhere"))
    (".webx-workspace[data-navigation-collapsed=true] > .webx-workspace-body > .webx-workspace-navigation,.webx-workspace[data-inspector-collapsed=true] > .webx-workspace-body > .webx-workspace-inspector"
     (display . "none"))
    (".webx-command-menu"
     (width . "min(40rem, 92vw)") (padding . "0")
     (max-height . "85dvh") (overflow . "hidden")
     (border . "1px solid var(--border)") (border-radius . "10px")
     (background . "var(--bg-main)") (color . "var(--fg-main)")
     (box-shadow . "0 18px 48px rgba(0, 0, 0, 0.22)"))
    (".webx-command-menu::backdrop" (background . "rgba(17, 24, 39, 0.45)"))
    (".webx-command-menu > .webx-command-input"
     (padding . "12px 14px") (border-bottom . "1px solid var(--border)"))
    (".webx-command-menu--with-preview" (width . "min(56rem, 94vw)"))
    (".webx-command-body"
     (display . "grid") (grid-template-columns . "minmax(16rem, 1fr) minmax(16rem, 1.1fr)")
     (max-height . "min(65dvh, 32rem)") (min-height . "0"))
    (".webx-command-results"
     (max-height . "min(65dvh, 32rem)") (overflow-y . "auto")
     (padding . "6px"))
    (".webx-command-results [aria-selected=true]"
     (background . "var(--bg-tint)") (border-color . "var(--accent)")
     (color . "var(--accent)"))
    (".webx-command-preview"
     (border-inline-start . "1px solid var(--border)")
     (background . "var(--bg-panel)") (color . "var(--fg-main)")
     (padding . "14px 16px") (overflow-y . "auto")
     (max-height . "min(65dvh, 32rem)") (font-size . "14px")
     (line-height . "1.5") (overflow-wrap . "anywhere"))
    (".webx-popup-menu" (position . "relative") (display . "inline-block"))
    (".webx-popup-menu-trigger"
     (display . "inline-flex") (align-items . "center") (gap . ".4rem")
     (min-height . "var(--tap-min, 44px)") (padding . ".5rem .75rem")
     (background . "var(--bg-dim)") (color . "var(--fg-main)")
     (border . "1px solid var(--border)")
     (border-radius . "var(--radius, 8px)")
     (cursor . "pointer") (font-weight . "600") (list-style . "none"))
    (".webx-popup-menu-trigger::-webkit-details-marker" (display . "none"))
    (".webx-popup-menu-trigger::after" (content . "'▾'") (font-size . ".85em"))
    (".webx-popup-menu[open] > .webx-popup-menu-trigger"
     (border-color . "var(--accent)"))
    (".webx-popup-menu-trigger:focus-visible"
     (outline . "2px solid var(--accent)") (outline-offset . "2px"))
    (".webx-popup-menu-list"
     (position . "absolute") (top . "calc(100% + .25rem)") (left . "0")
     (z-index . "30") (min-width . "12rem")
     (max-width . "min(20rem, calc(100vw - 1rem))")
     (margin . "0") (padding . ".25rem") (list-style . "none")
     (background . "var(--bg-main)") (color . "var(--fg-main)")
     (border . "1px solid var(--border)")
     (border-radius . "var(--radius, 8px)")
     (box-shadow . "0 4px 12px rgba(0, 0, 0, .15)"))
    (".webx-popup-menu--right > .webx-popup-menu-list"
     (left . "auto") (right . "0"))
    (".webx-popup-menu-item"
     (display . "flex") (flex-direction . "column") (justify-content . "center")
     (width . "100%") (min-height . "var(--tap-min, 44px)")
     (padding . ".5rem .75rem") (border . "0")
     (border-radius . "calc(var(--radius, 8px) - 2px)")
     (background . "transparent") (color . "var(--fg-main)")
     (text-align . "left") (text-decoration . "none")
     (font . "inherit") (cursor . "pointer") (overflow-wrap . "anywhere"))
    (".webx-popup-menu-item:hover,.webx-popup-menu-item:focus-visible"
     (background . "var(--bg-dim)")
     (outline . "2px solid var(--accent)") (outline-offset . "-2px"))
    (".webx-popup-menu-item[aria-current=\"true\"]"
     (background . "var(--bg-dim)") (font-weight . "600")
     (border-inline-start . "3px solid var(--accent)"))
    (".webx-popup-menu-desc"
     (font-size . ".85rem") (color . "var(--fg-dim)") (font-weight . "400"))
    (".webx-tab-bar"
     (display . "flex") (align-items . "stretch") (gap . "4px")
     (padding . "4px 8px") (background . "var(--bg-dim)")
     (border-bottom . "1px solid var(--border)")
     (min-width . "0") (max-width . "100%"))
    (".webx-tab-bar--scroll"
     (overflow-x . "auto") (overflow-y . "hidden")
     (scroll-snap-type . "x proximity")
     ("-webkit-overflow-scrolling" . "touch")
     (scrollbar-width . "thin"))
    (".webx-tab-bar--bottom"
     (position . "sticky") (bottom . "0") (z-index . "20")
     (border-bottom . "0") (border-top . "1px solid var(--border)")
     (padding-bottom . "calc(4px + env(safe-area-inset-bottom))"))
    (".webx-tab"
     (flex . "0 0 auto") (display . "inline-flex") (align-items . "center")
     (justify-content . "center") (gap . "6px")
     (min-height . "var(--tap-min, 44px)") (min-width . "var(--tap-min, 44px)")
     (padding . "0 12px") (scroll-snap-align . "start")
     (border . "1px solid transparent")
     (border-bottom . "2px solid transparent")
     (border-radius . "var(--radius-control, 6px) var(--radius-control, 6px) 0 0")
     (background . "transparent") (color . "var(--fg-main)")
     (font-family . "var(--font-ui)") (font-size . "0.95rem")
     (font-weight . "500") (white-space . "nowrap")
     (text-decoration . "none") (cursor . "pointer"))
    (".webx-tab:hover"
     (background . "var(--bg-soft)") (color . "var(--fg-main)")
     (text-decoration . "none"))
    (".webx-tab:focus-visible"
     (outline . "2px solid var(--accent)") (outline-offset . "-2px"))
    (".webx-tab[aria-current=\"page\"],.webx-tab[aria-selected=\"true\"],.webx-tab--active"
     (color . "var(--accent)") (border-bottom-color . "var(--accent)")
     (background . "var(--bg-tint)") (font-weight . "600"))
    (".webx-tab-count"
     (font-size . "0.75rem") (font-weight . "600") (color . "var(--fg-muted)")
     (background . "var(--bg-soft)") (border-radius . "999px")
     (padding . "1px 6px") (line-height . "1.3"))
    (".webx-chips"
     (scroll-snap-type . "x proximity")
     ("-webkit-overflow-scrolling" . "touch")
     (scrollbar-width . "thin"))
    (".webx-chip"
     (flex . "0 0 auto") (gap . "6px") (scroll-snap-align . "start")
     (text-decoration . "none"))
    (".webx-chip[aria-current=\"true\"]"
     (background . "var(--bg-tint)") (border-color . "var(--accent)")
     (color . "var(--accent)") (font-weight . "600"))
    (".webx-chip-count"
     (font-size . "0.75rem") (color . "var(--fg-muted)"))
    (".webx-empty-state"
     (display . "flex") (flex-direction . "column") (align-items . "center")
     (justify-content . "center") (gap . "8px") (text-align . "center")
     (padding . "24px 16px") (border . "1px dashed var(--border)")
     (border-radius . "var(--radius, 8px)") (background . "var(--bg-dim)")
     (color . "var(--fg-muted)"))
    (".webx-empty-state-title"
     (margin . "0") (font-size . "1rem") (font-weight . "600")
     (color . "var(--fg-main)"))
    (".webx-empty-state-message"
     (margin . "0") (font-size . "0.95rem") (max-width . "48ch"))
    (".webx-empty-state-action" (margin-top . "4px"))
    (".webx-section-header"
     (display . "flex") (align-items . "center") (justify-content . "space-between")
     (flex-wrap . "wrap") (gap . "8px") (margin . "0 0 8px 0"))
    (".webx-section-heading"
     (display . "flex") (align-items . "center") (flex-wrap . "wrap")
     (gap . "8px") (min-width . "0"))
    (".webx-section-title"
     (margin . "0") (font-size . "1.05rem") (font-weight . "700")
     (color . "var(--fg-main)"))
    (".webx-section-subtitle"
     (margin . "0") (flex-basis . "100%") (font-size . "0.875rem")
     (color . "var(--fg-muted)"))
    (".webx-section-actions"
     (display . "flex") (align-items . "center") (gap . "6px"))
    ("@media (max-width: 767px),(hover:none) and (pointer:coarse)"
     (".webx-workspace-body" (flex-direction . "column"))
     (".webx-workspace-navigation,.webx-workspace-inspector" (flex . "auto"))
     (".webx-metadata" (grid-template-columns . "minmax(0, 1fr)"))
     (".webx-command-body" (grid-template-columns . "minmax(0, 1fr)"))
     (".webx-command-results" (max-height . "40dvh"))
     (".webx-command-preview"
      (border-inline-start . "0") (border-top . "1px solid var(--border)")
      (max-height . "28dvh"))
     (".webx-header" (gap . "8px") (padding . "8px 10px") (flex-wrap . "nowrap"))
     (".webx-wordmark,.webx-header .webx-btn-label"
      (position . "absolute") (width . "1px") (height . "1px")
      (padding . "0") (margin . "-1px") (overflow . "hidden")
      (clip . "rect(0,0,0,0)") (white-space . "nowrap") (border . "0"))
     (".webx-keyboard-hint" (display . "none"))
     (".webx-header .webx-btn,.webx-header button,.webx-display-trigger,.webx-header-link"
      (padding . "6px 10px") (min-width . "var(--tap-min, 44px)")
      (min-height . "var(--tap-min, 44px)")
      (justify-content . "center"))
     (".webx-popup-menu" (display . "block") (max-width . "100%"))
     (".webx-popup-menu-list"
      (position . "static") (width . "100%") (max-width . "100%")
      (margin-top . ".25rem") (box-shadow . "none"))))))

(provide 'webx-view)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-view.el ends here
