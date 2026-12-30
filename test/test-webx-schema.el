;;; test-webx-schema.el --- Tests for webx-schema -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Unit tests covering schema normalization, unsupported keyword
;; rejection, local `$ref' resolution/rewriting, distinct JSON values,
;; and depth/node/error bounds.

;;; Code:

(require 'ert)

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'webx-schema)

(ert-deftest test-webx-schema-rejects-unsupported-keywords ()
  "Reject pattern, patternProperties, remote refs, and unknown keywords."
  (should-error (webx-schema-normalize '(:type "string" :pattern "^[a-z]+$"))
                :type 'user-error)
  (should-error (webx-schema-normalize '(:type "object" :patternProperties (:a (:type "string"))))
                :type 'user-error)
  (should-error (webx-schema-normalize '(:$ref "https://example.com/schema.json"))
                :type 'user-error)
  (should-error (webx-schema-normalize '(:type "string" :unknownKeyword t))
                :type 'user-error))

(ert-deftest test-webx-schema-round-trip-distinct-values ()
  "Distinguish empty object/array, null, false, true, and absent keys."
  (let* ((schema (webx-schema-normalize
                  `(:type "object"
                    :required ("flag" "maybe")
                    :additionalProperties :false
                    :properties (:flag (:type "boolean")
                                 :maybe (:type ["string" "null"])
                                 :opt (:type "string")
                                 :items (:type "array" :items (:type "integer"))
                                 :meta (:type "object")))))
         (decoded (webx-schema-decode
                   "{\"flag\":false,\"maybe\":null,\"items\":[],\"meta\":{}}")))
    (should (webx-schema-valid-p schema decoded))
    (should (equal "{\"flag\":false,\"maybe\":null,\"items\":[],\"meta\":{}}"
                   (webx-schema-encode decoded)))
    ;; Absent required key fails even though sibling is :null.
    (let ((missing (webx-schema-decode "{\"flag\":false}")))
      (should-not (webx-schema-valid-p schema missing))
      (should (equal "required"
                     (plist-get (car (webx-schema-validate schema missing))
                                :keyword))))
    ;; Explicit :null for non-nullable optional string fails.
    (let ((bad-null (webx-schema-decode "{\"flag\":false,\"maybe\":null,\"opt\":null}")))
      (should-not (webx-schema-valid-p schema bad-null)))
    ;; Additional property fails.
    (let ((extra (webx-schema-decode "{\"flag\":false,\"maybe\":null,\"extra\":1}")))
      (should-not (webx-schema-valid-p schema extra)))))

(ert-deftest test-webx-schema-refs-and-rewriting ()
  "Resolve local refs and rewrite them recursively without mutation."
  (let* ((reg (make-hash-table :test #'equal))
         (tag-schema (webx-schema-register "Tag" '(:type "string" :minLength 1) reg))
         (item-schema (webx-schema-normalize
                       '(:type "object"
                         :properties (:tags (:type "array" :items (:$ref "#/components/schemas/Tag"))))
                       reg)))
    (should (hash-table-p tag-schema))
    (should (webx-schema-valid-p item-schema
                                 (webx-schema-decode "{\"tags\":[\"emacs\"]}")
                                 reg))
    (should-not (webx-schema-valid-p item-schema
                                     (webx-schema-decode "{\"tags\":[\"\"]}")
                                     reg))
    ;; Unresolved ref fails normalization when registry supplied.
    (should-error
     (webx-schema-normalize '(:$ref "#/components/schemas/Missing") reg)
     :type 'user-error)
    ;; Recursive ref rewriting produces qualified copy.
    (let ((rewritten (webx-schema-rewrite-refs
                      item-schema (lambda (name) (concat "notes." name)))))
      (should (equal "#/components/schemas/Tag"
                     (map-elt (map-elt (map-elt (map-elt item-schema "properties") "tags") "items") "$ref")))
      (should (equal "#/components/schemas/notes.Tag"
                     (map-elt (map-elt (map-elt (map-elt rewritten "properties") "tags") "items") "$ref"))))))

(ert-deftest test-webx-schema-bounds-and-limits ()
  "Enforce numeric, string, array, combinator, depth, node, and error limits."
  (let ((schema (webx-schema-normalize
                 '(:type "number" :minimum 0 :maximum 10 :exclusiveMaximum 10))))
    (should (webx-schema-valid-p schema 0))
    (should-not (webx-schema-valid-p schema 10))
    (should-not (webx-schema-valid-p schema -1)))
  (let ((one-of (webx-schema-normalize
                 '(:oneOf [(:const "a") (:const "b")]))))
    (should (webx-schema-valid-p one-of "a"))
    (should-not (webx-schema-valid-p one-of "c")))
  (let ((enum-schema (webx-schema-normalize '(:enum [1 :false :null]))))
    (should (webx-schema-valid-p enum-schema 1))
    (should (webx-schema-valid-p enum-schema 1.0))
    (should (webx-schema-valid-p enum-schema :false))
    (should (webx-schema-valid-p enum-schema :null))
    (should-not (webx-schema-valid-p enum-schema t)))
  ;; Depth limit on validation and normalization.
  (let ((deep-val (webx-schema-decode "[[[1]]]"))
        (deep-schema (webx-schema-normalize
                      '(:type "array" :items (:type "array" :items (:type "array" :items (:type "integer")))))))
    (let ((webx-schema-max-depth 2))
      (should-not (webx-schema-valid-p deep-schema deep-val))
      (should-error
       (webx-schema-normalize
        '(:type "array" :items (:type "array" :items (:type "array" :items (:type "integer")))))
       :type 'user-error)))
  ;; Error cap.
  (let* ((webx-schema-max-errors 2)
         (arr-schema (webx-schema-normalize '(:type "array" :items (:type "integer"))))
         (errs (webx-schema-validate arr-schema ["a" "b" "c" "d"])))
    (should (= 2 (length errs))))
  ;; Node limit.
  (let* ((webx-schema-max-nodes 2)
         (arr-schema (webx-schema-normalize '(:type "array" :items (:type "integer"))))
         (errs (webx-schema-validate arr-schema [1 2 3 4])))
    (should (seq-some (lambda (e) (equal "limit" (plist-get e :keyword))) errs))))

(provide 'test-webx-schema)
;;; test-webx-schema.el ends here
