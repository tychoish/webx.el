;;; test-helper.el --- Shared ERT test helpers for webx -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Adds the repository root and test directory to `load-path' so every
;; test file runs cleanly in `emacs -Q --batch'.

;;; Code:

(require 'ert)

(let* ((test-dir (file-name-directory (or load-file-name buffer-file-name)))
       (root-dir (expand-file-name ".." test-dir)))
  (add-to-list 'load-path root-dir)
  (add-to-list 'load-path test-dir))

(provide 'test-helper)
;;; test-helper.el ends here
