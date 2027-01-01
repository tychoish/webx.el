;;; webx-dom.el --- Mobile-ready dom.el page shell and widgets -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Provides `dom.el' sexp builders for HTML5 pages and mobile-first UI
;; primitives (header, bottom/tab nav, disclosures, trees, drawers,
;; modals, cards, and sticky shell composers).

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'seq)
(require 'webx)
(require 'webx-css)

(defun webx-dom-render (node)
  "Render `dom' NODE to an HTML5 string."
  (webx-dom-to-string node))

(defun webx-dom--script-node (spec)
  "Convert script SPEC (string URL or plist) into a `<script>' dom node."
  (if (stringp spec)
      `(script ((type . "module") (src . ,spec)) "")
    (let* ((src (plist-get spec :src))
           (type (plist-get spec :type))
           (inline (plist-get spec :inline))
           (attrs (delq nil
                        (list (when type (cons 'type type))
                              (when src (cons 'src src))
                              (when (plist-get spec :defer) (cons 'defer "defer"))
                              (when (plist-get spec :async) (cons 'async "async"))))))
      `(script ,attrs ,(or inline "")))))

(cl-defun webx-dom-page (&key title body styles extra-css scripts head-extra
                              header nav footer body-attrs full-bleed interactive-widget
                              (include-base-css t) (lang "en"))
  "Build an HTML5 page `dom' node with mobile viewport defaults.
TITLE sets `<title>'.  BODY is a `dom' node or list of nodes placed
inside `<main>'.  STYLES is a list of `webx-css' rule lists;
EXTRA-CSS is a raw CSS string appended after them.  SCRIPTS is a list
of module URL strings or plists accepted by `webx-dom--script-node'.
HEAD-EXTRA is appended inside `<head>'.  HEADER, NAV, and FOOTER are
optional `dom' nodes.  BODY-ATTRS is an alist of attributes for
`<body>'.  When FULL-BLEED is non-nil, add `webx-main--full-bleed' to
`<main>'.  When INCLUDE-BASE-CSS is non-nil (default), prepend
`webx-css-base-stylesheet'.  LANG sets `<html lang=...>'.
INTERACTIVE-WIDGET sets the viewport keyboard resize behavior when non-nil."
  (let* ((rules (append (when include-base-css (webx-css-base-stylesheet))
                        (apply #'append styles)))
         (css (concat (webx-css-render rules) (or extra-css "")))
         (body-nodes (if (and (consp body) (symbolp (car body)))
                         (list body)
                       body))
         (main-class (mapconcat
                      #'identity
                      (delq nil
                            (list "webx-main"
                                  (when nav "webx-main--has-bottom-nav")
                                  (when full-bleed "webx-main--full-bleed")))
                      " ")))
    `(html ((lang . ,lang))
           (head nil
                 (meta ((charset . "utf-8")))
                 (meta ((name . "viewport")
                        (content . ,(concat "width=device-width, initial-scale=1, viewport-fit=cover"
                                           (if interactive-widget
                                               (concat ", interactive-widget=" interactive-widget)
                                             "")))))
                 (title nil ,(or title "webx"))
                 (style nil ,css)
                 ,@head-extra)
           (body ,body-attrs
                 (div ((class . "webx-shell"))
                      ,@(when header (list header))
                      (main ((class . ,main-class)) ,@body-nodes)
                      ,@(when footer (list footer))
                      ,@(when nav (list nav)))
                 ,@(seq-map #'webx-dom--script-node scripts)))))

(cl-defun webx-dom-header (title &key subtitle actions)
  "Return a `<header>' `dom' node with TITLE, SUBTITLE, and ACTIONS."
  `(header ((class . "webx-header"))
           (div ((class . "webx-header-heading"))
                (h1 ((class . "webx-header-title")) ,title)
                ,@(when subtitle
                    `((p ((class . "webx-header-subtitle")) ,subtitle))))
           ,@(when actions
               `((div ((class . "webx-header-actions")) ,@actions)))))

(cl-defun webx-dom-nav (items &key active (bottom t) (label "Primary"))
  "Return a `<nav>' `dom' node for ITEMS.
Each item is a plist with `:id', `:label', and optional `:href'.
ACTIVE matches an item's `:id' and sets `aria-current=\"page\"'.
When BOTTOM is non-nil (default), add the `webx-bottom-nav' class.
LABEL sets `aria-label'."
  (let ((cls (if bottom "webx-nav webx-bottom-nav" "webx-nav")))
    `(nav ((class . ,cls) (aria-label . ,label))
          ,@(seq-map
             (lambda (item)
               (let* ((id (plist-get item :id))
                      (text (plist-get item :label))
                      (href (plist-get item :href))
                      (current (and active (equal id active)))
                      (attrs (delq nil
                                   (list (cons 'class "webx-nav-item")
                                         (when id (cons 'data-webx-tab (format "%s" id)))
                                         (when current (cons 'aria-current "page"))
                                         (when href (cons 'href href))
                                         (unless href (cons 'type "button"))))))
                 `(,(if href 'a 'button) ,attrs ,text)))
             items))))

(cl-defun webx-dom-disclosure (summary content &key id open)
  "Return a collapsible `<details>' `dom' node.
SUMMARY is the `<summary>' label string or `dom' node.  CONTENT is a
`dom' node or list of nodes.  ID sets `data-webx-collapse-id'.  OPEN
adds the HTML `open' attribute when non-nil."
  (let ((attrs (delq nil
                     (list (cons 'class "webx-disclosure")
                           (when id (cons 'data-webx-collapse-id id))
                           (when open (cons 'open "open")))))
        (children (if (and (consp content) (symbolp (car content)))
                      (list content)
                    content)))
    `(details ,attrs
              (summary nil ,summary)
              (div ((class . "webx-disclosure-body")) ,@children))))

(defun webx-dom-tree (nodes &optional depth)
  "Return a nested `<ul class=\"webx-tree\">' `dom' node for NODES.
Each node is a plist with `:id', `:label', optional `:content',
`:open', and `:children'.  DEPTH defaults to 0."
  (let ((lvl (or depth 0)))
    `(ul ((class . "webx-tree") (data-webx-depth . ,(number-to-string lvl)))
         ,@(seq-map
            (lambda (node)
              (let* ((id (plist-get node :id))
                     (label (plist-get node :label))
                     (content (plist-get node :content))
                     (children (plist-get node :children))
                     (open (plist-get node :open))
                     (body (append (when content (list content))
                                   (when children
                                     (list (webx-dom-tree children (1+ lvl)))))))
                `(li ((class . "webx-tree-item")
                      (data-webx-node-id . ,(or id "")))
                     ,(if body
                          (webx-dom-disclosure label body :id id :open open)
                        label))))
            nodes))))

(cl-defun webx-dom-drawer (id content &key open title)
  "Return an off-canvas drawer `dom' node identified by ID.
CONTENT is a `dom' node or list of nodes.  OPEN sets initial
`data-open'.  TITLE adds a heading when non-nil."
  (let ((children (if (and (consp content) (symbolp (car content)))
                      (list content)
                    content)))
    `(aside ((id . ,id)
             (class . "webx-drawer")
             (data-webx-drawer . ,id)
             (data-open . ,(if open "true" "false")))
            ,@(when title `((h2 nil ,title)))
            ,@children)))

(cl-defun webx-dom-modal (id title content &key actions)
  "Return a `<dialog>' modal `dom' node with ID, TITLE, and CONTENT.
ACTIONS is an optional list of button `dom' nodes."
  (let ((children (if (and (consp content) (symbolp (car content)))
                      (list content)
                    content)))
    `(dialog ((id . ,id) (class . "webx-modal") (data-webx-modal . ,id))
             (h2 nil ,title)
             (div ((class . "webx-modal-body")) ,@children)
             ,@(when actions
                 `((div ((class . "webx-modal-actions")) ,@actions))))))

(cl-defun webx-dom-card (title body &key href action-label)
  "Return a card `dom' node with TITLE and BODY.
When HREF is non-nil, include a link button labeled ACTION-LABEL
\(default \"Open\")."
  `(article ((class . "webx-card"))
            (h2 nil ,(if href `(a ((href . ,href)) ,title) title))
            ,(if (stringp body) `(p nil ,body) body)
            ,@(when href
                `((a ((class . "webx-btn") (href . ,href))
                     ,(or action-label "Open"))))))

(cl-defun webx-dom-composer (&key (id "webx-composer") (placeholder "Type a command...")
                                  chips (submit-label "Send"))
  "Return a sticky mobile shell composer `dom' node.
ID prefixes element IDs.  PLACEHOLDER configures the text input.
CHIPS is a list of quick-command strings.  SUBMIT-LABEL names the
submit button."
  `(form ((id . ,id) (class . "webx-shell-composer") (data-webx-composer . ,id))
         ,@(when chips
             `((div ((class . "webx-chips"))
                    ,@(seq-map
                       (lambda (chip)
                         `(button ((type . "button")
                                   (class . "webx-chip")
                                   (data-webx-chip . ,chip))
                                  ,chip))
                       chips))))
         (div ((class . "webx-composer-row"))
              (input ((type . "text")
                      (id . ,(concat id "-input"))
                      (class . "webx-composer-input")
                      (placeholder . ,placeholder)
                      (autocomplete . "off")))
              (button ((type . "submit") (class . "webx-btn"))
                      ,submit-label))))

(cl-defun webx-dom-search (action &key (query "") (name "q")
                                (label "Search") (id "webx-search"))
  "Build a labeled GET search form targeting ACTION.
QUERY is the current value of parameter NAME.  LABEL names the input
and submit button.  ID must be unique within the containing page."
  `(form ((action . ,action) (method . "get") (role . "search"))
         (label ((for . ,id)) ,label)
         (input ((id . ,id) (type . "search") (name . ,name)
                 (value . ,query)))
         (button ((type . "submit")) ,label)))

(cl-defun webx-dom-results (items &key (empty-message "No results."))
  "Build a semantic linked result list from ITEMS.
Each item has :title and :href, with optional plain text :description.
Render EMPTY-MESSAGE instead of an empty list when ITEMS is nil."
  (if (seq-empty-p items)
      `(p ((class . "webx-empty") (role . "status")) ,empty-message)
    `(ul ((class . "webx-results"))
         ,@(seq-map
            (lambda (item)
              `(li nil
                   (a ((href . ,(plist-get item :href)))
                      ,(plist-get item :title))
                   ,@(when (plist-get item :description)
                       `((p nil ,(plist-get item :description))))))
            items))))

(defun webx-dom-export (page file)
  "Write PAGE as standalone UTF-8 HTML to FILE and return its path.
PAGE should be built with `webx-dom-page'.  Styles are embedded by that
builder.  This exports the supplied DOM without fetching data, copying
assets, or rewriting URLs; callers must supply portable links and omit
scripts that depend on a running server."
  (let ((coding-system-for-write 'utf-8-unix)
        (path (expand-file-name file)))
    (with-temp-file path
      (insert (webx-dom-render page)))
    path))

(provide 'webx-dom)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-dom.el ends here
