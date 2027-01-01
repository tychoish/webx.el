;;; test-webx-render.el --- Tests for webx-css and webx-dom -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; ERT tests for CSS-as-sexp rendering, Modus theme variables,
;; nested `@media' rules, mobile viewport defaults, and DOM widgets.

;;; Code:

(require 'cl-lib)
(require 'ert)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path
             (expand-file-name
              ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'test-helper)
(require 'webx-css)
(require 'webx-dom)

(ert-deftest test-webx-css-render-nested-media ()
  "Render flat declarations, nested @media rules, and skip nil values."
  (let ((css (webx-css-render
              `((":root" ("--bg" . "#ffffff") ("--empty" . nil))
                (body (margin . "0") (color . "var(--fg)"))
                ("@media (prefers-color-scheme: dark)"
                 (":root" ("--bg" . "#000000")))
                ("@media (max-width: 768px)"
                 (".composer" (position . "sticky") (bottom . "0")))))))
    (should (string-match-p ":root{--bg:#ffffff;}" css))
    (should-not (string-match-p "--empty" css))
    (should (string-match-p "body{margin:0;color:var(--fg);}" css))
    (should (string-match-p
             "@media (prefers-color-scheme: dark){:root{--bg:#000000;}}" css))
    (should (string-match-p
             "@media (max-width: 768px){.composer{position:sticky;bottom:0;}}" css))))

(ert-deftest test-webx-css-color-and-fallback ()
  "Resolve Modus hex tokens and fall back cleanly when unspecified."
  (should (string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'"
                          (webx-css-color 'bg-main 'modus-operandi)))
  (should (string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'"
                          (webx-css-color 'bg-main 'modus-vivendi)))
  (should-not (equal (webx-css-color 'bg-main 'modus-operandi)
                     (webx-css-color 'bg-main 'modus-vivendi)))
  (let (warned)
    (cl-letf (((symbol-function 'modus-themes-get-color-value)
               (lambda (&rest _) "unspecified"))
              ((symbol-function 'display-warning)
               (lambda (&rest _) (setq warned t))))
      (should (equal "#ffffff" (webx-css-color 'bg-main 'modus-operandi)))
      (should warned)))
  (should-error (webx-css-color 'definitely-no-such-color 'modus-operandi)))

(ert-deftest test-webx-css-base-stylesheet-mobile-and-dark ()
  "Base stylesheet includes Modus dark mode and mobile touch invariants."
  (let ((css (webx-css-render (webx-css-base-stylesheet))))
    (should (string-match-p "--bg-main:" css))
    (should (string-match-p "@media (prefers-color-scheme: dark)" css))
    (should (string-match-p "\\[data-theme=\"dark\"\\]" css))
    (should (string-match-p "100dvh" css))
    (should (string-match-p "env(safe-area-inset-bottom)" css))
    (should (string-match-p "--tap-min:44px;" css))
    (should (string-match-p "font-size:16px;" css))
    (should (string-match-p "@media (max-width: 768px)" css))))

(ert-deftest test-webx-dom-page-and-escaping ()
  "Render a complete HTML5 page with escaped text and ESM scripts."
  (let* ((doc (webx-dom-page
               :title "Demo <App>"
               :header (webx-dom-header "Demo <App>" :subtitle "Notes")
               :body '(p nil "5 < 6 & \"ok\"")
               :nav (webx-dom-nav '((:id "a" :label "A")
                                    (:id "b" :label "B" :href "/b"))
                                  :active "a")
               :scripts '("/_webx/assets/ws.mjs"
                          (:src "/app.mjs" :type "module" :defer t))
               :styles '(((".extra" (color . "red"))))))
         (html (webx-dom-render doc)))
    (should (string-prefix-p "<!DOCTYPE html>\n" html))
    (should (string-match-p "viewport-fit=cover" html))
    (should (string-match-p "Demo &lt;App&gt;" html))
    (should (string-match-p "5 &lt; 6 &amp;" html))
    (should (string-match-p "\\.extra{color:red;}" html))
    (should (string-match-p "src=\"/_webx/assets/ws\\.mjs\"" html))
    (should (string-match-p "aria-current=\"page\"" html))
    (should (string-match-p "webx-main--has-bottom-nav" html))))

(ert-deftest test-webx-dom-page-keyboard-resize ()
  "Viewport keyboard resizing is an explicit opt-in."
  (let ((default (webx-dom-render (webx-dom-page :title "Default")))
        (resized (webx-dom-render
                  (webx-dom-page :title "Capture" :interactive-widget "resizes-content"))))
    (should-not (string-search "interactive-widget=" default))
    (should (string-search "interactive-widget=resizes-content" resized))))

(ert-deftest test-webx-dom-widgets ()
  "Render disclosure, tree, drawer, modal, card, and composer widgets."
  (let ((tree (webx-dom-render
               (webx-dom-tree
                '((:id "root" :label "Root" :open t
                   :children ((:id "leaf" :label "Leaf")))))))
        (drawer (webx-dom-render
                 (webx-dom-drawer "nav-drawer" '(p nil "Menu") :title "Menu")))
        (modal (webx-dom-render
                (webx-dom-modal "confirm" "Confirm?" '(p nil "Sure?"))))
        (card (webx-dom-render
               (webx-dom-card "Denote" "Browse notes" :href "/denote")))
        (composer (webx-dom-render
                   (webx-dom-composer :chips '("/target" "/undo")))))
    (should (string-match-p "data-webx-collapse-id=\"root\"" tree))
    (should (string-match-p "data-webx-depth=\"1\"" tree))
    (should (string-match-p "data-open=\"false\"" drawer))
    (should (string-match-p "<dialog" modal))
    (should (string-match-p "href=\"/denote\"" card))
    (should (string-match-p "data-webx-chip=\"/target\"" composer))))

(ert-deftest test-webx-css-surface-tokens-and-badges ()
  "Base stylesheet includes surface tokens, serif font, badges, pills, and full-bleed."
  (let ((css (webx-css-render (webx-css-base-stylesheet))))
    (should (string-search "Source Serif 4" webx-css-font-serif))
    (dolist (token '("--bg-panel:" "--bg-soft:" "--bg-tint:" "--fg-muted:"
                     "--border-strong:" "--warn:" "--font-serif:"))
      (should (string-search token css)))
    (dolist (sel '(".webx-btn--secondary" ".webx-chip[aria-pressed=true]"
                   ".webx-badge" ".webx-badge[data-state=open]"
                   ".webx-badge[data-state=ok]" ".webx-badge[data-state=warn]"
                   ".webx-badge[data-state=error]" ".webx-badge[data-state=closed]"
                   ".webx-pill" ".webx-main--full-bleed" ".webx-sr-only"))
      (should (string-search sel css))))
  (cl-letf (((symbol-function 'modus-themes-get-color-value)
             (lambda (&rest _) "unspecified"))
            ((symbol-function 'display-warning) #'ignore))
    (should (equal "#edf0ff" (webx-css-color 'bg-blue-nuanced 'modus-operandi)))
    (should (equal "#252e4b" (webx-css-color 'bg-blue-nuanced 'modus-vivendi)))
    (should (equal "#aeb9c9" (webx-css-color 'border-mode-line-active 'modus-operandi)))
    (should (equal "#54657d" (webx-css-color 'border-mode-line-active 'modus-vivendi)))
    (should (equal "#8a5300" (webx-css-color 'yellow 'modus-operandi)))
    (should (equal "#d0bc00" (webx-css-color 'yellow 'modus-vivendi)))))

(ert-deftest test-webx-dom-page-full-bleed ()
  "Setting :full-bleed adds webx-main--full-bleed to <main>."
  (let ((html (webx-dom-render
               (webx-dom-page :title "Full" :body '(p nil "Hi") :full-bleed t)))
        (nav-html (webx-dom-render
                   (webx-dom-page :title "Full"
                                  :body '(p nil "Hi")
                                  :nav (webx-dom-nav '((:id "a" :label "A")))
                                  :full-bleed t))))
    (should (string-search "class=\"webx-main webx-main--full-bleed\"" html))
    (should (string-search "class=\"webx-main webx-main--has-bottom-nav webx-main--full-bleed\"" nav-html))))

(provide 'test-webx-render)
;;; test-webx-render.el ends here
