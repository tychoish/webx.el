;;; test-webx-raw.el --- Regression tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Isolated regression coverage for Webx rendering and examples.
;;; Code:
(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx)

(ert-deftest webx-components-raw-style ()
  (should (equal (webx-dom-render '(style nil "a>b{color:red}"))
                 "<style>a>b{color:red}</style>"))
  (should-error (webx-dom-render '(style nil "</style><p>unsafe"))
                :type 'user-error))

(ert-deftest webx-components-raw-script ()
  (let ((html (webx-dom-render
               '(div nil (script nil "a < b && c > d; const x = '</div>';" )
                     (style nil "a>b{color:red}") (p nil "<safe>")))))
    (should (string-match-p "a < b && c > d" html))
    (should (string-match-p "a>b{color:red}" html))
    (should (string-match-p "&lt;safe&gt;" html)))
  (should (equal (webx-dom-render '(script ((src . "app.mjs")) ""))
                 "<script src=\"app.mjs\"></script>"))
  (should-error (webx-dom-render '(script nil "</ScRiPt >"))
                :type 'user-error)
  (should-error (webx-dom-render '(script nil "<!--<script>"))
                :type 'user-error))

(ert-deftest webx-components-raw-form-feed ()
  (dolist (tag '(style script))
    (should-error
     (webx-dom-render (list tag nil (format "</%s\f><p>unsafe" tag)))
     :type 'user-error)))

(ert-deftest webx-components-raw-token-case ()
  (cl-letf (((symbol-function 'make-temp-name)
             (lambda (_prefix) "webx-raw-abc")))
    (let ((case-fold-search t))
      (should (equal
               (webx-dom-render
                '(div nil (p nil "WEBX-RAW-ABC") (style nil "p{color:red}")))
               "<div><p>WEBX-RAW-ABC</p><style>p{color:red}</style></div>")))))

(provide 'test-webx-raw)
;;; test-webx-raw.el ends here
