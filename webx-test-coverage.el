;;; webx-test-coverage.el --- CDP V8 coverage and Source Map v3 to LCOV -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, tools, testing
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Pure-Elisp Eliscript test coverage mapper.  Decodes Source Map v3 VLQ
;; mappings emitted by Eliscript, flattens nested V8 `ScriptCoverage'
;; ranges using exact innermost-wins semantics with UTF-16 code-unit
;; offsets, maps hit counts back to `frontend/*.eli' source lines, merges
;; multiple coverage tables, and reads/writes standard LCOV reports.
;;
;; This module has zero dependency on `cdp' or Node.js.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)

(defconst webx-test-coverage--b64-table
  (let ((tbl (make-vector 128 -1))
        (alphabet
         "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
        (idx 0))
    (while (< idx (length alphabet))
      (aset tbl (aref alphabet idx) idx)
      (setq idx (1+ idx)))
    tbl)
  "Lookup vector mapping ASCII Base64 characters to 6-bit integers.")

(defconst webx-test-coverage--excluded-segments
  '("/runtime/" "/__webx_test/" "/assets/test-dist/" "/test/frontend/")
  "URL path substrings excluded from application coverage collection.")

(defun webx-test-coverage--decode-vlq-segment (segment)
  "Decode a single Base64 VLQ SEGMENT string into signed integers."
  (let ((len (length segment))
        (idx 0)
        (values nil))
    (while (< idx len)
      (let ((result 0)
            (shift 0)
            (cont t))
        (while cont
          (when (>= idx len)
            (error "Truncated VLQ sequence in source map segment %S" segment))
          (let* ((ch (aref segment idx))
                 (digit (and (< ch 128) (aref webx-test-coverage--b64-table ch))))
            (unless (and digit (>= digit 0))
              (error "Invalid Base64 VLQ character %c in %S" ch segment))
            (setq idx (1+ idx))
            (setq result (logior result (ash (logand digit 31) shift)))
            (setq shift (+ shift 5))
            (setq cont (not (zerop (logand digit 32))))))
        (let ((signed (if (zerop (logand result 1))
                          (ash result -1)
                        (- (ash result -1)))))
          (push signed values))))
    (nreverse values)))

(defun webx-test-coverage--apply-mapping-segment (seg-str gen-col state)
  "Decode SEG-STR, update GEN-COL and STATE, and return segment or nil.
Returns `(NEW-GEN-COL . DECODED-SEGMENT-OR-NIL)'."
  (if-let* ((fields (and (not (string-empty-p seg-str))
                         (webx-test-coverage--decode-vlq-segment seg-str))))
      (let ((next-col (+ gen-col (car fields))))
        (if (< (length fields) 4)
            (cons next-col nil)
          (pcase-let ((`(,_ ,dsrc ,dline ,dcol) fields))
            (aset state 0 (+ (aref state 0) dsrc))
            (aset state 1 (+ (aref state 1) dline))
            (aset state 2 (+ (aref state 2) dcol))
            (cons next-col
                  (list next-col (aref state 0) (aref state 1) (aref state 2))))))
    (cons gen-col nil)))

(defun webx-test-coverage--decode-mapping-line (line-str state)
  "Decode one Source Map v3 LINE-STR using running STATE vector.
STATE is `[SRC-IDX ORIG-LINE ORIG-COL]'; mutated in place across lines.
Returns segments sorted by generated column."
  (let ((gen-col 0)
        (segs nil))
    (unless (string-empty-p line-str)
      (dolist (seg-str (split-string line-str ","))
        (pcase-let ((`(,next-col . ,seg)
                     (webx-test-coverage--apply-mapping-segment
                      seg-str gen-col state)))
          (setq gen-col next-col)
          (when seg
            (push seg segs)))))
    (sort segs (lambda (a b) (< (car a) (car b))))))

(defun webx-test-coverage-parse-source-map (source-map)
  "Parse Source Map v3 SOURCE-MAP (JSON string or plist).
Returns a plist with `:version', `:file', `:sources', `:sources-content',
and `:lines' (a vector indexed by 0-based generated line containing lists
of `(GEN-COL SRC-IDX ORIG-LINE ORIG-COL)')."
  (let* ((raw (if (stringp source-map)
                  (json-parse-string source-map
                                     :object-type 'plist
                                     :array-type 'list
                                     :null-object nil
                                     :false-object :json-false)
                source-map))
         (mappings (or (plist-get raw :mappings) ""))
         (line-strs (if (string-empty-p mappings)
                        nil
                      (split-string mappings ";")))
         (state (vector 0 0 0))
         (decoded-lines (seq-map (lambda (line-str)
                                   (webx-test-coverage--decode-mapping-line
                                    line-str state))
                                 line-strs)))
    (list :version (or (plist-get raw :version) 3)
          :file (plist-get raw :file)
          :sources (plist-get raw :sources)
          :sources-content (plist-get raw :sourcesContent)
          :lines (vconcat decoded-lines))))

(defun webx-test-coverage--line-starts (text)
  "Return a vector of UTF-16 code-unit start offsets for lines in TEXT."
  (let ((len (length text))
        (i 0)
        (utf16 0)
        (starts (list 0)))
    (while (< i len)
      (let ((ch (aref text i)))
        (setq utf16 (+ utf16 (if (> ch #xffff) 2 1)))
        (when (= ch ?\n)
          (push utf16 starts))
        (setq i (1+ i))))
    (vconcat (nreverse starts))))

(defun webx-test-coverage--offset-to-line-col (line-starts offset)
  "Convert UTF-16 OFFSET to `(LINE . COL)' using LINE-STARTS vector.
LINE and COL are 0-based; COL is counted in UTF-16 code units."
  (let ((lo 0)
        (hi (1- (length line-starts))))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi 1) 2)))
        (if (<= (aref line-starts mid) offset)
            (setq lo mid)
          (setq hi (1- mid)))))
    (cons lo (- offset (aref line-starts lo)))))

(defun webx-test-coverage--collect-ranges (functions)
  "Collect `(START END COUNT LEN)' tuples from V8 FUNCTIONS coverage list."
  (let ((out nil))
    (dolist (fn functions out)
      (dolist (r (plist-get fn :ranges))
        (let ((start (or (plist-get r :startOffset) 0))
              (end (or (plist-get r :endOffset) 0))
              (count (or (plist-get r :count) 0)))
          (when (> end start)
            (push (list start end count (- end start)) out)))))))

(defun webx-test-coverage--resolve-ranges (functions)
  "Flatten nested V8 FUNCTIONS ranges into disjoint `(START END COUNT)' items.
Per V8 `ScriptCoverage' semantics, the innermost range covering a UTF-16
offset determines its hit count."
  (let ((sorted (sort (webx-test-coverage--collect-ranges functions)
                      (lambda (a b)
                        (pcase-let ((`(,sa ,_ea ,_ca ,la) a)
                                    (`(,sb ,_eb ,_cb ,lb) b))
                          (if (= sa sb) (> la lb) (< sa sb))))))
        (stack nil)
        (pos 0)
        (out nil))
    (dolist (rng sorted)
      (pcase-let ((`(,s ,e ,c ,_len) rng))
        (while (and stack (<= (caar stack) s))
          (let ((top (pop stack)))
            (when (> (car top) pos)
              (push (list pos (car top) (cdr top)) out)
              (setq pos (car top)))))
        (when (and stack (< pos s))
          (push (list pos s (cdar stack)) out))
        (when stack
          (setq e (min e (caar stack))))
        (when (< pos s)
          (setq pos s))
        (when (> e s)
          (push (cons e c) stack))))
    (while stack
      (let ((top (pop stack)))
        (when (> (car top) pos)
          (push (list pos (car top) (cdr top)) out)
          (setq pos (car top)))))
    (nreverse out)))

(defun webx-test-coverage--strip-url-query (url)
  "Remove query string and fragment from URL."
  (let ((q (string-match "[?#]" url)))
    (if q (substring url 0 q) url)))

(defun webx-test-coverage--excluded-url-path-p (path)
  "Return non-nil when URL PATH should be excluded from coverage."
  (seq-some (lambda (seg) (string-match-p (regexp-quote seg) path))
            webx-test-coverage--excluded-segments))

(defun webx-test-coverage--match-url-entry (path key)
  "Return relative path suffix when URL PATH matches URL-map KEY."
  (cond
   ((and (consp key) (eq (car key) :regexp))
    (when (string-match (cdr key) path)
      (match-string 1 path)))
   ((and (stringp key) (string-prefix-p key path))
    (string-remove-prefix key path))))

(defun webx-test-coverage--lookup-url-disk-path (path url-map)
  "Return readable `.mjs' path for URL PATH under URL-MAP if `.map' exists.
Each entry in URL-MAP is `(PREFIX . DIR)' where PREFIX is a literal path
prefix string or `(:regexp . REGEXP)' capturing the relative path in
group 1."
  (seq-some (lambda (entry)
              (when-let* ((dir (cdr entry))
                          (rel (webx-test-coverage--match-url-entry
                                path (car entry)))
                          (mjs (expand-file-name rel dir)))
                (and (file-readable-p mjs)
                     (file-readable-p (concat mjs ".map"))
                     mjs)))
            url-map))

(defun webx-test-coverage-resolve-url (url url-map)
  "Resolve local HTTP script URL to a disk `.mjs' path using URL-MAP.
URL-MAP is an alist of `(URL-PREFIX . DISK-DIR)'.  Returns the absolute
`.mjs' path when URL is a loopback `.mjs' script not matching excluded
segments and its `.mjs.map' file exists; otherwise returns nil."
  (when (and (stringp url)
             (string-match "\\`http://\\(?:127\\.0\\.0\\.1\\|localhost\\):[0-9]+\\(/.*\\)\\'"
                           url))
    (let ((path (webx-test-coverage--strip-url-query (match-string 1 url))))
      (when (and (string-suffix-p ".mjs" path)
                 (not (webx-test-coverage--excluded-url-path-p path)))
        (webx-test-coverage--lookup-url-disk-path path url-map)))))

(defun webx-test-coverage--frontend-source-p (rel)
  "Return non-nil when relative path REL names a `frontend/*.eli' file."
  (and (string-prefix-p "frontend/" rel)
       (string-suffix-p ".eli" rel)
       (not (string-prefix-p "../" rel))))

(defun webx-test-coverage--normalize-source-path
    (source map-dir project-root only-frontend)
  "Normalize Source Map SOURCE entry relative to PROJECT-ROOT.
SOURCE is resolved against MAP-DIR.  When ONLY-FRONTEND is non-nil,
returns nil unless the normalized path is under `frontend/' and ends
with `.eli'."
  (when (and (stringp source) (not (string-empty-p source)))
    (let* ((abs (expand-file-name source map-dir))
           (root (file-name-as-directory (expand-file-name project-root)))
           (rel (file-relative-name abs root)))
      (when (or (not only-frontend)
                (webx-test-coverage--frontend-source-p rel))
        rel))))

(defun webx-test-coverage--record-hit (table file line count &optional mode)
  "Record COUNT for FILE and 1-based LINE in coverage TABLE.
MODE is `max' (default) to keep the highest hit count, or `sum' to add."
  (let ((lines (map-elt table file)))
    (unless lines
      (setq lines (make-hash-table :test #'eql))
      (setf (map-elt table file) lines))
    (let ((prev (map-elt lines line)))
      (setf (map-elt lines line)
            (cond
             ((null prev) count)
             ((eq mode 'sum) (+ prev count))
             (t (max prev count)))))))

(defun webx-test-coverage--lookup-interval (flat offset)
  "Advance sorted interval list FLAT to OFFSET and return `(REST . COUNT)'."
  (while (and flat (<= (cadr (car flat)) offset))
    (setq flat (cdr flat)))
  (let ((count (if flat
                   (pcase-let ((`(,s ,e ,c) (car flat)))
                     (if (and (<= s offset) (< offset e)) c 0))
                 0)))
    (cons flat count)))

(defun webx-test-coverage--map-script
    (table js-text source-map map-dir functions project-root only-frontend)
  "Map V8 FUNCTIONS coverage for JS-TEXT via SOURCE-MAP into TABLE.
Resolves source paths against MAP-DIR and PROJECT-ROOT, filtering to
`frontend/*.eli' when ONLY-FRONTEND is non-nil."
  (let* ((line-starts (webx-test-coverage--line-starts js-text))
         (parsed (if (and (listp source-map) (plist-member source-map :lines))
                     source-map
                   (webx-test-coverage-parse-source-map source-map)))
         (sources (plist-get parsed :sources))
         (lines (plist-get parsed :lines))
         (flat (webx-test-coverage--resolve-ranges functions))
         (norm-sources
          (vconcat (seq-map (lambda (src)
                              (webx-test-coverage--normalize-source-path
                               src map-dir project-root only-frontend))
                            sources)))
         (gen-line-count (min (length lines) (length line-starts)))
         (gen-line 0))
    (while (< gen-line gen-line-count)
      (let ((base-off (aref line-starts gen-line)))
        (dolist (seg (aref lines gen-line))
          (pcase-let* ((`(,gen-col ,src-idx ,orig-line ,_orig-col) seg)
                       (rel-file (and (>= src-idx 0)
                                      (< src-idx (length norm-sources))
                                      (aref norm-sources src-idx))))
            (when rel-file
              (pcase-let ((`(,rest . ,count)
                           (webx-test-coverage--lookup-interval
                            flat (+ base-off gen-col))))
                (setq flat rest)
                (webx-test-coverage--record-hit
                 table rel-file (1+ orig-line) count 'max))))))
      (setq gen-line (1+ gen-line)))
    table))

(cl-defun webx-test-coverage-process-scripts
    (scripts url-map project-root &key (only-frontend t))
  "Map V8 `ScriptCoverage' SCRIPTS into a coverage table.
URL-MAP maps local URL prefixes to disk directories.  Source paths are
normalized relative to PROJECT-ROOT.  When ONLY-FRONTEND is non-nil
\(default), only `frontend/*.eli' files inside PROJECT-ROOT are kept."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (script scripts table)
      (let* ((url (plist-get script :url))
             (mjs (webx-test-coverage-resolve-url url url-map)))
        (when mjs
          (let* ((map-file (concat mjs ".map"))
                 (js-text (with-temp-buffer
                            (insert-file-contents mjs)
                            (buffer-string)))
                 (map-text (with-temp-buffer
                             (insert-file-contents map-file)
                             (buffer-string))))
            (webx-test-coverage--map-script
             table js-text map-text (file-name-directory map-file)
             (plist-get script :functions) project-root only-frontend)))))))

(defun webx-test-coverage-merge (&rest tables)
  "Merge coverage TABLES by summing hit counts per `(FILE, LINE)'."
  (let ((merged (make-hash-table :test #'equal)))
    (dolist (tbl tables merged)
      (when tbl
        (map-do (lambda (file lines)
                  (map-do (lambda (line count)
                            (webx-test-coverage--record-hit
                             merged file line count 'sum))
                          lines))
                tbl)))))

(defun webx-test-coverage-format-lcov (table)
  "Format coverage TABLE as a standard sorted LCOV report string."
  (let ((files (sort (map-keys table) #'string<))
        (chunks nil))
    (dolist (file files)
      (let* ((lines-tbl (map-elt table file))
             (line-nums (sort (map-keys lines-tbl) #'<))
             (lf (length line-nums))
             (lh 0))
        (push (format "TN:\nSF:%s\n" file) chunks)
        (dolist (ln line-nums)
          (let ((hits (map-elt lines-tbl ln)))
            (when (> hits 0)
              (setq lh (1+ lh)))
            (push (format "DA:%d,%d\n" ln hits) chunks)))
        (push (format "LF:%d\nLH:%d\nend_of_record\n" lf lh) chunks)))
    (apply #'concat (nreverse chunks))))

(defun webx-test-coverage-parse-lcov (text)
  "Parse LCOV TEXT into a coverage hash table."
  (let ((table (make-hash-table :test #'equal))
        (current-file nil))
    (dolist (line (split-string (or text "") "\n" t) table)
      (cond
       ((string-prefix-p "SF:" line)
        (setq current-file (substring line 3)))
       ((and current-file (string-prefix-p "DA:" line))
        (pcase-let* ((`(,ln-str ,hits-str) (split-string (substring line 3) ","))
                     (ln (string-to-number (or ln-str "0")))
                     (hits (string-to-number (or hits-str "0"))))
          (when (> ln 0)
            (webx-test-coverage--record-hit
             table current-file ln hits 'sum))))
       ((string= line "end_of_record")
        (setq current-file nil))))))

(cl-defun webx-test-coverage-write-lcov (table path &key merge)
  "Write coverage TABLE as LCOV to PATH, creating parent directories.
When MERGE is non-nil and PATH already exists, merges TABLE into the
existing LCOV records before writing.  Returns PATH."
  (let* ((target (expand-file-name path))
         (final (if (and merge (file-readable-p target))
                    (let ((existing (with-temp-buffer
                                      (insert-file-contents target)
                                      (buffer-string))))
                      (webx-test-coverage-merge
                       (webx-test-coverage-parse-lcov existing)
                       table))
                  table)))
    (make-directory (file-name-directory target) t)
    (with-temp-file target
      (insert (webx-test-coverage-format-lcov final)))
    target))

(defun webx-test-coverage-summary (table)
  "Return summary plist `(:files N :lines-found LF :lines-hit LH)' for TABLE."
  (let ((files 0)
        (lf 0)
        (lh 0))
    (map-do (lambda (_file lines)
              (setq files (1+ files))
              (map-do (lambda (_ln hits)
                        (setq lf (1+ lf))
                        (when (> hits 0)
                          (setq lh (1+ lh))))
                      lines))
            table)
    (list :files files :lines-found lf :lines-hit lh)))

(provide 'webx-test-coverage)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-test-coverage.el ends here