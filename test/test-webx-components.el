;;; test-webx-components.el --- Portable component tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Search, results and static export contracts.

;;; Code:
(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx-dom)

(ert-deftest webx-components-search ()
  (let* ((node (webx-dom-search "/notes" :query "a&b" :id "notes-q"))
         (input (car (dom-by-tag node 'input))))
    (should (equal (dom-attr node 'method) "get"))
    (should (equal (dom-attr node 'action) "/notes"))
    (should (equal (dom-attr input 'name) "q"))
    (should (equal (dom-attr input 'value) "a&b"))
    (should (equal (dom-attr (car (dom-by-tag node 'label)) 'for)
                   (dom-attr input 'id)))
    (should (string-match-p "a&amp;b" (webx-dom-render node)))))

(ert-deftest webx-components-results ()
  (let ((node (webx-dom-results
               '((:title "<Note>" :href "/notes/1" :description "Body")))))
    (should (eq (dom-tag node) 'ul))
    (should (equal (dom-attr (car (dom-by-tag node 'a)) 'href) "/notes/1"))
    (should (string-match-p "&lt;Note&gt;" (webx-dom-render node)))
    (should (equal (dom-text (car (dom-by-tag node 'p))) "Body")))
  (should (equal (dom-text (webx-dom-results nil)) "No results."))
  (should (equal (dom-text (webx-dom-results [])) "No results.")))

(ert-deftest webx-components-export ()
  (let ((file (make-temp-file "webx-export-" nil ".html")))
    (unwind-protect
        (let ((page (webx-dom-page :title "Portable" :body '(p nil "Café"))))
          (should (equal (webx-dom-export page file) file))
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal (buffer-string) (webx-dom-render page)))
            (should (search-forward "Café" nil t))))
      (delete-file file))))





(ert-deftest webx-components-focus-and-links ()
  (let ((css (webx-css-render (webx-css-base-stylesheet))))
    (should (string-search "a{color:var(--fg-link);text-decoration:underline;}" css))
    (should (string-search ":focus-visible{outline:2px solid var(--accent);" css))))


(provide 'test-webx-components)
;;; test-webx-components.el ends here
