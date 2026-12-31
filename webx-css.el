;;; webx-css.el --- CSS-as-sexp engine with Modus palettes -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Represents CSS stylesheets as Lisp data mirroring `elpaish-css.el':
;;
;;   ((body (margin . "0") (background . "var(--bg-main)"))
;;    (".card" (padding . "16px"))
;;    ("@media (max-width: 768px)"
;;     (".card" (padding . "12px"))))
;;
;; Rules whose selector starts with "@" are nested stylesheets (for
;; `@media', `@supports', `@layer', etc.) and render recursively.
;; Color tokens are resolved from `modus-themes' with a static fallback
;; table when a palette entry is unavailable.

;;; Code:

(require 'map)
(require 'modus-themes)
(require 'seq)
(require 'subr-x)
(require 'webx)

(defcustom webx-css-light-theme 'modus-operandi
  "Light Modus theme used for default `:root' CSS custom properties."
  :type '(choice (const :tag "Modus Operandi" modus-operandi)
                 (symbol :tag "Other Modus theme"))
  :group 'webx)

(defcustom webx-css-dark-theme 'modus-vivendi
  "Dark Modus theme used for dark-mode CSS custom properties."
  :type '(choice (const :tag "Modus Vivendi" modus-vivendi)
                 (symbol :tag "Other Modus theme"))
  :group 'webx)

(defconst webx-css-font-sans
  "'Source Sans 3',-apple-system,BlinkMacSystemFont,'Segoe UI',Roboto,Helvetica,Arial,sans-serif"
  "Default sans-serif font stack for webx pages.")

(defconst webx-css-font-mono
  "'Source Code Pro',ui-monospace,SFMono-Regular,Menlo,Monaco,Consolas,monospace"
  "Default monospace font stack for webx pages.")

(defconst webx-css-font-serif
  "'Source Serif 4',Georgia,'Times New Roman',serif"
  "Default serif font stack for webx pages.")

(defconst webx-css--fallback-palettes
  '((modus-operandi
     (bg-main . "#ffffff")
     (fg-main . "#000000")
     (bg-dim . "#f2f2f2")
     (fg-dim . "#595959")
     (bg-inactive . "#e0e0e0")
     (bg-blue-nuanced . "#edf0ff")
     (border . "#9f9f9f")
     (border-mode-line-active . "#aeb9c9")
     (fg-link . "#3548cf")
     (blue-warmer . "#3548cf")
     (blue-intense . "#0000ff")
     (red-warmer . "#9d1f1f")
     (green-warmer . "#006800")
     (yellow . "#8a5300")
     (yellow-warmer . "#884900")
     (magenta . "#721045")
     (magenta-cooler . "#531ab6"))
    (modus-vivendi
     (bg-main . "#000000")
     (fg-main . "#ffffff")
     (bg-dim . "#1e1e1e")
     (fg-dim . "#989898")
     (bg-inactive . "#303030")
     (bg-blue-nuanced . "#252e4b")
     (border . "#646464")
     (border-mode-line-active . "#54657d")
     (fg-link . "#79a8ff")
     (blue-warmer . "#79a8ff")
     (blue-intense . "#338fff")
     (red-warmer . "#ff7f86")
     (green-warmer . "#44bc44")
     (yellow . "#d0bc00")
     (yellow-warmer . "#fec43f")
     (magenta . "#feacd0")
     (magenta-cooler . "#b6a0ff")))
  "Static fallback hex colors for core Modus palette tokens.")

(defun webx-css--hex-color-p (value)
  "Return non-nil when VALUE is a 6-digit hex color string."
  (and (stringp value)
       (string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'" value)))

(defun webx-css-color (key &optional theme)
  "Return the hex color string for KEY from Modus THEME.
THEME defaults to `webx-css-light-theme'.  Falls back to
`webx-css--fallback-palettes' with a warning when `modus-themes'
cannot supply KEY, and signals an error if KEY is unknown."
  (let* ((th (or theme webx-css-light-theme 'modus-operandi))
         (val (when (fboundp 'modus-themes-get-color-value)
                (condition-case nil
                    (modus-themes-get-color-value key nil th)
                  (error nil)))))
    (cond
     ((webx-css--hex-color-p val) val)
     ((when-let* ((fallback (alist-get key (alist-get th webx-css--fallback-palettes))))
        (display-warning
         'webx
         (format "Using fallback hex %s for %S in %S" fallback key th)
         :warning)
        fallback))
     (t (error "Color %S not found in Modus theme %S" key th)))))

(defun webx-css--render-declarations (declarations)
  "Render DECLARATIONS alist of (PROPERTY . VALUE) cons cells to CSS."
  (mapconcat
   (lambda (decl)
     (when (and (consp decl) (cdr decl))
       (format "%s:%s;" (car decl) (cdr decl))))
   declarations
   ""))

(defun webx-css--render-rule (rule)
  "Render a single CSS RULE or nested at-rule to a string."
  (let* ((raw-sel (car rule))
         (selector (if (symbolp raw-sel) (symbol-name raw-sel) raw-sel))
         (body (cdr rule)))
    (cond
     ((null rule) "")
     ((string-prefix-p "@" selector)
      (format "%s{%s}" selector (webx-css-render body)))
     (t
      (format "%s{%s}" selector (webx-css--render-declarations body))))))

(defun webx-css-render (stylesheet)
  "Render STYLESHEET sexps to a minified CSS string.
Each rule is either (SELECTOR . DECLARATIONS) where DECLARATIONS is
an alist of (PROPERTY . VALUE), or (AT-RULE . RULES) when AT-RULE
begins with \"@\" (such as \"@media (prefers-color-scheme: dark)\")."
  (mapconcat #'webx-css--render-rule (seq-filter #'consp stylesheet) ""))

(defun webx-css--palette-vars (theme)
  "Return CSS custom property declarations for Modus THEME."
  `(("--bg-main" . ,(webx-css-color 'bg-main theme))
    ("--fg-main" . ,(webx-css-color 'fg-main theme))
    ("--bg-dim" . ,(webx-css-color 'bg-dim theme))
    ("--bg-panel" . ,(webx-css-color 'bg-dim theme))
    ("--bg-soft" . ,(webx-css-color 'bg-inactive theme))
    ("--bg-tint" . ,(webx-css-color 'bg-blue-nuanced theme))
    ("--fg-dim" . ,(webx-css-color 'fg-dim theme))
    ("--fg-muted" . ,(webx-css-color 'fg-dim theme))
    ("--bg-inactive" . ,(webx-css-color 'bg-inactive theme))
    ("--border" . ,(webx-css-color 'border theme))
    ("--border-strong" . ,(webx-css-color 'border-mode-line-active theme))
    ("--fg-link" . ,(webx-css-color 'fg-link theme))
    ("--accent" . ,(webx-css-color 'blue-warmer theme))
    ("--accent-strong" . ,(webx-css-color 'blue-intense theme))
    ("--bg-button" . ,(webx-css-color 'blue-warmer theme))
    ("--fg-button" . ,(webx-css-color 'bg-main theme))
    ("--danger" . ,(webx-css-color 'red-warmer theme))
    ("--success" . ,(webx-css-color 'green-warmer theme))
    ("--warn" . ,(webx-css-color 'yellow theme))
    ("--warning" . ,(webx-css-color
                     (if (eq theme webx-css-dark-theme) 'yellow-warmer 'yellow)
                     theme))))

(defun webx-css-theme-rules (&optional light-theme dark-theme)
  "Return `:root' variable rules for LIGHT-THEME and DARK-THEME.
Emits defaults from LIGHT-THEME (default `webx-css-light-theme'),
prefers-color-scheme dark overrides from DARK-THEME (default
`webx-css-dark-theme'), and explicit `data-theme' overrides."
  (let* ((light (or light-theme webx-css-light-theme))
         (dark (or dark-theme webx-css-dark-theme))
         (light-vars (webx-css--palette-vars light))
         (dark-vars (webx-css--palette-vars dark)))
    `((":root"
       ,@light-vars
       ("--font-sans" . ,webx-css-font-sans)
       ("--font-mono" . ,webx-css-font-mono)
       ("--font-serif" . ,webx-css-font-serif)
       ("--font-ui" . "var(--font-serif)")
       ("--tap-min" . "44px")
       ("--nav-height" . "56px")
       ("--radius" . "8px")
       ("--radius-control" . "6px")
       ("--webx-kb-inset" . "0px"))
      ("[data-font=\"serif\"]" ("--font-ui" . "var(--font-serif)"))
      ("[data-font=\"sans\"]" ("--font-ui" . "var(--font-sans)"))
      ("@media (prefers-color-scheme: dark)"
       (":root" ,@dark-vars))
      ("[data-theme=\"dark\"]" ,@dark-vars)
      ("[data-theme=\"light\"]" ,@light-vars))))

(defun webx-css-base-stylesheet ()
  "Return mobile-first base CSS rules for webx pages."
  (append
   (webx-css-theme-rules)
   '(("*,*::before,*::after" (box-sizing . "border-box"))
     (html
      (font-family . "var(--font-ui)")
      (color . "var(--fg-main)")
      (background . "var(--bg-main)")
      (line-height . "1.5")
      ("-webkit-text-size-adjust" . "100%")
      (overflow-x . "hidden"))
     (body
      (margin . "0")
      (min-height . "100dvh")
      (overflow-x . "hidden")
      (background . "var(--bg-main)")
      (color . "var(--fg-main)"))
     (a (color . "var(--fg-link)") (text-decoration . "underline"))
     (":focus-visible"
      (outline . "2px solid var(--accent)") (outline-offset . "3px"))
     ("a:hover" (text-decoration . "underline"))
     ("code,pre" (font-family . "var(--font-mono)"))
     (code
      (background . "var(--bg-dim)")
      (padding . "2px 5px")
      (border-radius . "4px")
      (font-size . "0.92em"))
     (pre
      (background . "var(--bg-dim)")
      (border . "1px solid var(--border)")
      (border-radius . "var(--radius)")
      (padding . "12px")
      (overflow-x . "auto"))
     ("button,input,textarea,select"
      (font-family . "var(--font-ui)"))
     ("input,textarea,select"
      (font-size . "16px")
      (color . "var(--fg-main)")
      (background . "var(--bg-main)")
      (border . "1px solid var(--border)")
      (border-radius . "var(--radius-control, 6px)")
      (padding . "8px 12px")
      (min-height . "var(--tap-min)")
      (transition . "border-color 120ms ease,box-shadow 120ms ease,background-color 120ms ease"))
     ("input:hover:not(:disabled),textarea:hover:not(:disabled),select:hover:not(:disabled)"
      (border-color . "var(--border-strong)"))
     ("button:disabled,input:disabled,textarea:disabled,select:disabled"
      (opacity . "0.55")
      (cursor . "not-allowed"))
     (".webx-shell"
      (display . "flex")
      (flex-direction . "column")
      (min-height . "100dvh")
      (max-width . "100vw")
      (overflow-x . "hidden"))
     (".webx-header"
      (display . "flex")
      (align-items . "center")
      (justify-content . "space-between")
      (gap . "12px")
      (min-height . "56px")
      (padding . "8px 16px")
      (border-bottom . "1px solid var(--border)")
      (background . "var(--bg-main)"))
     (".webx-header-title" (margin . "0") (font-size . "1.25rem") (font-weight . "700"))
     (".webx-main"
      (flex . "1 1 auto")
      (width . "100%")
      (max-width . "1120px")
      (margin . "0 auto")
      (padding . "16px"))
     (".webx-main--full-bleed"
      (max-width . "none")
      (padding . "0")
      (margin . "0"))
     (".webx-grid"
      (display . "grid")
      (grid-template-columns . "repeat(auto-fit,minmax(280px,1fr))")
      (gap . "16px"))
     (".webx-card"
      (background . "var(--bg-dim)")
      (border . "1px solid var(--border)")
      (border-radius . "var(--radius)")
      (padding . "16px"))
     (".webx-btn"
      (display . "inline-flex")
      (align-items . "center")
      (justify-content . "center")
      (gap . "6px")
      (min-height . "var(--tap-min)")
      (min-width . "var(--tap-min)")
      (padding . "0 14px")
      (border-radius . "var(--radius-control, 6px)")
      (border . "1px solid var(--accent)")
      (background . "var(--bg-button)")
      (color . "var(--fg-button)")
      (font-family . "var(--font-ui)")
      (font-size . "15px")
      (font-weight . "600")
      (cursor . "pointer")
      (text-decoration . "none")
      (transition . "background-color 120ms ease,border-color 120ms ease,color 120ms ease,box-shadow 120ms ease"))
     (".webx-btn:hover:not(:disabled)"
      (background . "var(--accent-strong)")
      (text-decoration . "none"))
     (".webx-btn:active:not(:disabled)"
      (box-shadow . "inset 0 1px 2px rgba(0,0,0,0.16)"))
     (".webx-btn--secondary"
      (background . "var(--bg-main)")
      (color . "var(--fg-main)")
      (border-color . "var(--border)"))
     (".webx-btn--secondary:hover:not(:disabled)"
      (background . "var(--bg-panel)")
      (border-color . "var(--border-strong)"))
     (".webx-btn--secondary:active:not(:disabled)"
      (background . "var(--bg-soft)")
      (border-color . "var(--border-strong)")
      (box-shadow . "inset 0 1px 2px rgba(0,0,0,0.12)"))
     (".webx-btn--secondary[aria-expanded=true],.webx-btn--secondary[aria-pressed=true],.webx-btn--secondary[aria-selected=true]"
      (background . "var(--bg-tint)")
      (border-color . "var(--accent)")
      (color . "var(--accent)"))
     (".webx-badge"
      (display . "inline-flex")
      (align-items . "center")
      (gap . "4px")
      (padding . "2px 8px")
      (border-radius . "999px")
      (border . "1px solid var(--border)")
      (background . "var(--bg-soft)")
      (color . "var(--fg-muted)")
      (font-size . "0.75rem")
      (font-weight . "600")
      (line-height . "1.3")
      (white-space . "nowrap"))
     (".webx-badge[data-state=open]"
      (border-color . "var(--accent)")
      (color . "var(--accent)")
      (background . "var(--bg-tint)"))
     (".webx-badge[data-state=ok]"
      (border-color . "var(--success)")
      (color . "var(--success)"))
     (".webx-badge[data-state=warn]"
      (border-color . "var(--warn)")
      (color . "var(--warn)"))
     (".webx-badge[data-state=error]"
      (border-color . "var(--danger)")
      (color . "var(--danger)"))
     (".webx-badge[data-state=closed]"
      (border-color . "var(--border)")
      (color . "var(--fg-muted)")
      (background . "var(--bg-soft)"))
     (".webx-pill"
      (display . "inline-flex")
      (align-items . "center")
      (gap . "4px")
      (padding . "2px 10px")
      (border-radius . "999px")
      (border . "1px solid var(--border)")
      (background . "var(--bg-panel)")
      (color . "var(--fg-main)")
      (font-size . "0.8rem")
      (line-height . "1.3")
      (white-space . "nowrap"))
     (".webx-nav"
      (display . "flex")
      (align-items . "stretch")
      (gap . "4px")
      (border-top . "1px solid var(--border)")
      (background . "var(--bg-dim)")
      (padding . "4px 8px"))
     (".webx-nav-item"
      (flex . "1 1 0")
      (display . "inline-flex")
      (align-items . "center")
      (justify-content . "center")
      (min-height . "var(--tap-min)")
      (padding . "0 10px")
      (border-radius . "var(--radius)")
      (color . "var(--fg-main)")
      (font-weight . "600"))
     (".webx-nav-item[aria-current=\"page\"]"
      (background . "var(--bg-inactive)")
      (color . "var(--fg-link)"))
     (".webx-bottom-nav"
      (position . "sticky")
      (bottom . "0")
      (z-index . "20")
      (padding-bottom . "env(safe-area-inset-bottom)"))
     (".webx-disclosure"
      (border . "1px solid var(--border)")
      (border-radius . "var(--radius)")
      (background . "var(--bg-main)")
      (margin-bottom . "8px"))
     (".webx-disclosure > summary"
      (display . "flex")
      (align-items . "center")
      (min-height . "var(--tap-min)")
      (padding . "0 12px")
      (cursor . "pointer")
      (font-weight . "600")
      (list-style . "none"))
     (".webx-disclosure-body" (padding . "8px 12px 12px 12px"))
     (".webx-tree" (list-style . "none") (margin . "0") (padding . "0"))
     (".webx-tree .webx-tree" (padding-left . "16px"))
     (".webx-tree-item" (margin . "4px 0"))
     (".webx-drawer"
      (position . "fixed")
      (top . "0")
      (bottom . "0")
      (left . "0")
      (width . "min(320px,85vw)")
      (background . "var(--bg-dim)")
      (border-right . "1px solid var(--border)")
      (transform . "translateX(-100%)")
      (transition . "transform 0.2s ease")
      (z-index . "40")
      (overflow-y . "auto")
      (padding . "16px"))
     (".webx-drawer[data-open=\"true\"]" (transform . "translateX(0)"))
     (".webx-modal"
      (max-width . "min(560px,92vw)")
      (width . "100%")
      (border . "1px solid var(--border)")
      (border-radius . "var(--radius)")
      (background . "var(--bg-main)")
      (color . "var(--fg-main)")
      (padding . "16px"))
     (".webx-shell-composer"
      (position . "sticky")
      (bottom . "var(--webx-kb-inset)")
      (display . "flex")
      (flex-direction . "column")
      (gap . "8px")
      (padding . "8px 12px calc(8px + env(safe-area-inset-bottom)) 12px")
      (background . "var(--bg-dim)")
      (border-top . "1px solid var(--border)")
      (z-index . "15"))
     (".webx-composer-row" (display . "flex") (gap . "8px") (align-items . "stretch"))
     (".webx-composer-input" (flex . "1 1 auto") (min-width . "0"))
     (".webx-chips" (display . "flex") (gap . "6px") (overflow-x . "auto"))
     (".webx-chip"
      (display . "inline-flex")
      (align-items . "center")
      (min-height . "var(--tap-min)")
      (padding . "0 12px")
      (border-radius . "var(--radius-control, 6px)")
      (border . "1px solid var(--border)")
      (background . "var(--bg-main)")
      (color . "var(--fg-main)")
      (white-space . "nowrap")
      (cursor . "pointer"))
     (".webx-chip[aria-pressed=true]"
      (background . "var(--bg-tint)")
      (border-color . "var(--accent)")
      (color . "var(--accent)")
      (font-weight . "600"))
     (".webx-footer"
      (padding . "12px 16px")
      (border-top . "1px solid var(--border)")
      (color . "var(--fg-dim)")
      (font-size . "0.9rem"))
     (".webx-sr-only"
      (position . "absolute")
      (width . "1px")
      (height . "1px")
      (padding . "0")
      (margin . "-1px")
      (overflow . "hidden")
      (clip . "rect(0,0,0,0)")
      (white-space . "nowrap")
      (border . "0"))
     ("@media (max-width: 768px)"
      (".webx-main" (padding . "12px"))
      (".webx-grid" (grid-template-columns . "1fr"))
      (".webx-main--has-bottom-nav"
       (padding-bottom . "calc(var(--nav-height) + env(safe-area-inset-bottom) + 16px)")))
     ("@media (min-width: 769px)"
      (".webx-bottom-nav"
       (position . "static")
       (border-top . "none")
       (border-bottom . "1px solid var(--border)")
       (padding-bottom . "4px"))))))

(provide 'webx-css)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-css.el ends here
