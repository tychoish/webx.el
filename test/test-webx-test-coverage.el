;;; test-webx-test-coverage.el --- Tests for webx-test-coverage -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Deterministic unit tests for VLQ decoding, Source Map v3 parsing,
;; UTF-16 offset conversion, nested V8 range resolution, URL filtering,
;; multi-segment line aggregation, LCOV round-tripping, and merging.

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'map)
(require 'webx-test-coverage)

(ert-deftest webx-test-coverage-decode-vlq ()
  (should (equal (webx-test-coverage--decode-vlq-segment "AAAA")
                 '(0 0 0 0)))
  (should (equal (webx-test-coverage--decode-vlq-segment "gB")
                 '(16)))
  (should (equal (webx-test-coverage--decode-vlq-segment "hB")
                 '(-16)))
  (should (equal (webx-test-coverage--decode-vlq-segment "IAAC")
                 '(4 0 0 1)))
  (should-error (webx-test-coverage--decode-vlq-segment "g"))
  (should-error (webx-test-coverage--decode-vlq-segment "!")))

(ert-deftest webx-test-coverage-parse-source-map-relative-deltas ()
  (let* ((json (concat "{\"version\":3,\"file\":\"a.mjs\","
                       "\"sources\":[\"../../frontend/a.eli\"],"
                       "\"mappings\":\"AAAA,IACD;EAAA\"}"))
         (parsed (webx-test-coverage-parse-source-map json))
         (lines (plist-get parsed :lines)))
    (should (= (plist-get parsed :version) 3))
    (should (equal (plist-get parsed :sources) '("../../frontend/a.eli")))
    (should (= (length lines) 2))
    (should (equal (aref lines 0) '((0 0 0 0) (4 0 1 -1))))
    (should (equal (aref lines 1) '((2 0 1 -1))))))

(ert-deftest webx-test-coverage-utf16-offsets-with-non-bmp ()
  ;; Line 0: "const s = \"😀\";\n" (1 non-BMP char = 2 UTF-16 units)
  ;; Line 1: "x();"
  (let* ((text (concat "const s = \"" (string #x1f600) "\";\nx();"))
         (starts (webx-test-coverage--line-starts text)))
    ;; Length in UTF-16: 11 + 2 + 2 + 1 = 16 before line 1
    (should (equal starts [0 16]))
    (should (equal (webx-test-coverage--offset-to-line-col starts 13) '(0 . 13)))
    (should (equal (webx-test-coverage--offset-to-line-col starts 16) '(1 . 0)))
    (should (equal (webx-test-coverage--offset-to-line-col starts 18) '(1 . 2)))))

(ert-deftest webx-test-coverage-nested-v8-ranges-inner-wins ()
  (let* ((functions
          (list
           (list :functionName ""
                 :ranges (list '(:startOffset 0 :endOffset 100 :count 1)))
           (list :functionName "dead"
                 :ranges (list '(:startOffset 20 :endOffset 50 :count 0)))
           (list :functionName "hot"
                 :ranges (list '(:startOffset 60 :endOffset 80 :count 5)
                               '(:startOffset 65 :endOffset 70 :count 0)))))
         (flat (webx-test-coverage--resolve-ranges functions)))
    (should (equal flat
                   '((0 20 1)
                     (20 50 0)
                     (50 60 1)
                     (60 65 5)
                     (65 70 0)
                     (70 80 5)
                     (80 100 1))))))

(ert-deftest webx-test-coverage-multi-segment-line-uses-max ()
  (let* ((table (make-hash-table :test #'equal))
         (js "a(); b();\nc();\n")
         ;; line 0 col 0 -> orig line 0 col 0 (hit 1)
         ;; line 0 col 5 -> orig line 0 col 4 (hit 7)
         ;; line 1 col 0 -> orig line 1 col 0 (hit 0)
         (smap (list :version 3
                     :sources '("../../frontend/mod.eli")
                     :lines (vector '((0 0 0 0) (5 0 0 4))
                                    '((0 0 1 0)))))
         (fns (list (list :functionName "root"
                          :ranges (list '(:startOffset 0 :endOffset 15 :count 1)
                                        '(:startOffset 5 :endOffset 9 :count 7)
                                        '(:startOffset 10 :endOffset 14 :count 0))))))
    (webx-test-coverage--map-script
     table js smap "/proj/assets/dist/" fns "/proj" t)
    (let ((lines (map-elt table "frontend/mod.eli")))
      (should lines)
      (should (= (map-elt lines 1) 7))
      (should (= (map-elt lines 2) 0)))))

(ert-deftest webx-test-coverage-url-filter-and-disk-resolution ()
  (let* ((tmp (make-temp-file "webx-cov-url-" t))
         (dist (expand-file-name "assets/dist" tmp))
         (rt (expand-file-name "assets/dist/runtime" tmp))
         (url-map (list (cons "/assets/dist/" dist)
                        (cons (cons :regexp "\\`/[^/]+/static/\\(.+\\)\\'") dist))))
    (unwind-protect
        (progn
          (make-directory rt t)
          (with-temp-file (expand-file-name "app.mjs" dist) (insert "x\n"))
          (with-temp-file (expand-file-name "app.mjs.map" dist) (insert "{}\n"))
          (with-temp-file (expand-file-name "rt.mjs" rt) (insert "x\n"))
          (with-temp-file (expand-file-name "rt.mjs.map" rt) (insert "{}\n"))
          (should (equal (webx-test-coverage-resolve-url
                          "http://127.0.0.1:4321/assets/dist/app.mjs?v=1"
                          url-map)
                         (expand-file-name "app.mjs" dist)))
          (should (equal (webx-test-coverage-resolve-url
                          "http://127.0.0.1:4321/app/static/app.mjs"
                          url-map)
                         (expand-file-name "app.mjs" dist)))
          (should (equal (webx-test-coverage-resolve-url
                          "http://127.0.0.1:4321/agenda/static/app.mjs"
                          url-map)
                         (expand-file-name "app.mjs" dist)))
          (should-not (webx-test-coverage-resolve-url
                       "http://127.0.0.1:4321/assets/dist/runtime/rt.mjs"
                       url-map))
          (should-not (webx-test-coverage-resolve-url
                       "http://127.0.0.1:4321/__webx_test/test-shim.mjs"
                       url-map))
          (should-not (webx-test-coverage-resolve-url
                       "http://127.0.0.1:4321/assets/test-dist/a.test.mjs"
                       url-map))
          (should-not (webx-test-coverage-resolve-url
                       "https://example.com/assets/dist/app.mjs"
                       url-map)))
      (delete-directory tmp t))))

(ert-deftest webx-test-coverage-merge-and-lcov-roundtrip ()
  (let* ((tmp (make-temp-file "webx-cov-lcov-" t))
         (out (expand-file-name "sub/lcov.info" tmp))
         (t1 (make-hash-table :test #'equal))
         (t2 (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (webx-test-coverage--record-hit t1 "frontend/b.eli" 2 1)
          (webx-test-coverage--record-hit t1 "frontend/a.eli" 1 0)
          (webx-test-coverage--record-hit t2 "frontend/a.eli" 1 3)
          (webx-test-coverage--record-hit t2 "frontend/a.eli" 5 0)
          (webx-test-coverage-write-lcov t1 out)
          (webx-test-coverage-write-lcov t2 out :merge t)
          (let* ((text (with-temp-buffer
                         (insert-file-contents out)
                         (buffer-string)))
                 (summary (webx-test-coverage-summary
                           (webx-test-coverage-parse-lcov text))))
            (should (equal text
                           (concat "TN:\nSF:frontend/a.eli\nDA:1,3\nDA:5,0\n"
                                   "LF:2\nLH:1\nend_of_record\n"
                                   "TN:\nSF:frontend/b.eli\nDA:2,1\n"
                                   "LF:1\nLH:1\nend_of_record\n")))
            (should (equal summary '(:files 2 :lines-found 3 :lines-hit 2)))))
      (delete-directory tmp t))))

(ert-deftest webx-test-coverage-load-purity ()
  (should-not (string-match-p "(require 'cdp)"
                              (with-temp-buffer
                                (insert-file-contents
                                 (locate-library "webx-test-coverage"))
                                (buffer-string)))))

(provide 'test-webx-test-coverage)
;;; test-webx-test-coverage.el ends here