;;; webx-schema.el --- JSON Schema 2020-12 subset and validator -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Provides schema normalization, local `$ref' management, and bounded
;; validation for an explicit subset of JSON Schema 2020-12 (the dialect
;; targeted by OpenAPI 3.1.2).
;;
;; Validator evaluation note:
;; No standalone Emacs Lisp JSON Schema 2020-12 validator satisfies
;; `webx.el's zero-new-runtime-dependency and Emacs 29.1+ constraints.
;; This module therefore implements only the explicitly listed keyword
;; subset and rejects unsupported keywords at registration/normalization
;; time so exported OpenAPI documents never claim enforcement of ignored
;; assertions.
;;
;; Excluded intentionally:
;; - `pattern' and `patternProperties': Emacs regexps do not implement
;;   ECMAScript regular expressions.
;; - Remote `$ref' resolution: only local `#/components/schemas/<name>'
;;   references are permitted.
;; - `format' is annotation-only (see `webx-schema-format-behavior').
;;
;; JSON representation invariant:
;; - Objects are string-keyed hash tables (preferred), alists, or plists.
;; - Arrays are vectors (empty array is `[]').
;; - Booleans are `t' (true) and `:false' (false).
;; - Explicit JSON null is `:null'; absent map keys are distinct from
;;   explicit `:null'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(defconst webx-schema-ref-prefix "#/components/schemas/"
  "Required prefix for supported local component schema references.")

(defconst webx-schema-format-behavior 'annotation
  "Explicit `format' keyword behavior (`annotation' means non-validating).")

(defconst webx-schema-supported-keywords
  '("$ref" "type" "properties" "required" "additionalProperties"
    "items" "minItems" "maxItems" "minLength" "maxLength"
    "minimum" "maximum" "exclusiveMinimum" "exclusiveMaximum"
    "enum" "const" "oneOf" "anyOf" "allOf"
    "title" "description" "default" "format" "example" "examples"
    "deprecated" "readOnly" "writeOnly")
  "JSON Schema 2020-12 keywords supported by `webx-schema'.")

(defconst webx-schema-supported-types
  '("null" "boolean" "integer" "number" "string" "array" "object")
  "JSON Schema primitive type names accepted by `webx-schema'.")

(defcustom webx-schema-max-depth 64
  "Maximum nesting depth allowed for schemas and validated values."
  :type 'natnum
  :group 'webx)

(defcustom webx-schema-max-nodes 10000
  "Maximum number of JSON value nodes inspected during validation."
  :type 'natnum
  :group 'webx)

(defcustom webx-schema-max-errors 100
  "Maximum number of validation error records returned per call."
  :type 'natnum
  :group 'webx)

(defvar webx-schema-registry (make-hash-table :test #'equal)
  "Default registry mapping component schema names to normalized tables.")

;;; JSON encoding/decoding helpers

(defun webx-schema-decode (json-string)
  "Decode JSON-STRING preserving objects, arrays, `:null', and `:false'.
Objects decode to equal-tested hash tables and arrays to vectors."
  (json-parse-string json-string
                     :object-type 'hash-table
                     :array-type 'array
                     :null-object :null
                     :false-object :false))

(defun webx-schema-encode (value)
  "Encode VALUE as deterministic JSON preserving `:null' and `:false'.
Empty hash tables serialize as `{}' and empty vectors as `[]'."
  (json-serialize value :null-object :null :false-object :false))

;;; Value classification & conversion

(defun webx-schema--key-string (key)
  "Convert map KEY (string, symbol, or keyword) into a string."
  (cond
   ((stringp key) key)
   ((keywordp key) (substring (symbol-name key) 1))
   ((symbolp key) (symbol-name key))
   (t (user-error "Schema map key must be a string or symbol: %S" key))))

(defun webx-schema--plist-p (value)
  "Return non-nil when VALUE is a non-empty keyword-keyed property list."
  (and (consp value)
       (keywordp (car value))
       (cl-evenp (length value))))

(defun webx-schema--alist-p (value)
  "Return non-nil when VALUE is a non-empty alist of cons pairs."
  (and (consp value)
       (consp (car value))
       (let ((k (caar value)))
         (or (stringp k) (symbolp k)))))

(defun webx-schema--object-p (value)
  "Return non-nil when VALUE represents a JSON object."
  (or (hash-table-p value)
      (webx-schema--plist-p value)
      (webx-schema--alist-p value)))

(defun webx-schema--object-entries (obj)
  "Return an alist of (STRING-KEY . VALUE) entries for object OBJ."
  (cond
   ((hash-table-p obj)
    (let (pairs)
      (map-do (lambda (k v)
                (push (cons (webx-schema--key-string k) v) pairs))
              obj)
      (nreverse pairs)))
   ((webx-schema--plist-p obj)
    (let ((rest obj) pairs)
      (while rest
        (push (cons (webx-schema--key-string (pop rest)) (pop rest)) pairs))
      (nreverse pairs)))
   ((webx-schema--alist-p obj)
    (seq-map (lambda (pair)
               (cons (webx-schema--key-string (car pair)) (cdr pair)))
             obj))
   (t nil)))

(defun webx-schema--empty-object ()
  "Return a new empty string-keyed JSON object hash table."
  (make-hash-table :test #'equal))

(defun webx-schema--json-type (value)
  "Return the JSON type name string for decoded VALUE, or nil."
  (cond
   ((eq value :null) "null")
   ((or (eq value t) (eq value :false)) "boolean")
   ((integerp value) "integer")
   ((floatp value) "number")
   ((stringp value) "string")
   ((vectorp value) "array")
   ((webx-schema--object-p value) "object")
   (t nil)))

(defun webx-schema-json-equal-p (left right)
  "Return non-nil when JSON values LEFT and RIGHT are equal.
Distinguishes objects, arrays, `:null', `:false', `t', strings, and
numbers (with numeric equality between integers and floats)."
  (let ((lt (webx-schema--json-type left))
        (rt (webx-schema--json-type right)))
    (cond
     ((and (member lt '("integer" "number"))
           (member rt '("integer" "number")))
      (= left right))
     ((not (equal lt rt)) nil)
     ((member lt '("null" "boolean")) (eq left right))
     ((equal lt "string") (string= left right))
     ((equal lt "array")
      (and (= (length left) (length right))
           (let ((ok t) (idx 0) (len (length left)))
             (while (and ok (< idx len))
               (unless (webx-schema-json-equal-p (aref left idx)
                                                 (aref right idx))
                 (setq ok nil))
               (setq idx (1+ idx)))
             ok)))
     ((equal lt "object")
      (let* ((lmap (webx-schema--to-hash-table left))
             (rmap (webx-schema--to-hash-table right)))
        (and (= (hash-table-count lmap) (hash-table-count rmap))
             (let ((ok t))
               (map-do (lambda (k v)
                         (when ok
                           (if (not (map-contains-key rmap k))
                               (setq ok nil)
                             (unless (webx-schema-json-equal-p v (map-elt rmap k))
                               (setq ok nil)))))
                       lmap)
               ok))))
     (t nil))))

(defun webx-schema--to-hash-table (obj)
  "Return a string-keyed hash table containing OBJ's direct entries."
  (let ((tbl (webx-schema--empty-object)))
    (dolist (pair (webx-schema--object-entries obj))
      (setf (map-elt tbl (car pair)) (cdr pair)))
    tbl))

(defun webx-schema--scalar-p (value)
  "Return non-nil when VALUE is a JSON scalar (`:null', bool, num, str)."
  (or (eq value :null) (eq value :false) (eq value t)
      (numberp value) (stringp value)))

(defun webx-schema--normalize-value (value depth)
  "Recursively normalize arbitrary JSON VALUE up to DEPTH."
  (when (> depth webx-schema-max-depth)
    (user-error "JSON value exceeds max depth %d" webx-schema-max-depth))
  (cond
   ((webx-schema--scalar-p value) value)
   ((null value) :null)
   ((vectorp value)
    (vconcat (seq-map (lambda (el)
                        (webx-schema--normalize-value el (1+ depth)))
                      value)))
   ((webx-schema--object-p value)
    (let ((tbl (webx-schema--empty-object)))
      (dolist (pair (webx-schema--object-entries value))
        (setf (map-elt tbl (car pair))
              (webx-schema--normalize-value (cdr pair) (1+ depth))))
      tbl))
   ((listp value)
    (vconcat (seq-map (lambda (el)
                        (webx-schema--normalize-value el (1+ depth)))
                      value)))
   ((symbolp value) (symbol-name value))
   (t (user-error "Unsupported JSON value in schema: %S" value))))

(defun webx-schema--normalize-type-spec (val)
  "Validate and normalize a schema `type' keyword value VAL."
  (cond
   ((or (stringp val) (symbolp val))
    (let ((name (webx-schema--key-string val)))
      (unless (member name webx-schema-supported-types)
        (user-error "Unsupported JSON Schema type: %S" val))
      name))
   ((or (vectorp val) (listp val))
    (let ((names (seq-map #'webx-schema--key-string val)))
      (when (null names)
        (user-error "Schema type array must not be empty"))
      (dolist (name names)
        (unless (member name webx-schema-supported-types)
          (user-error "Unsupported JSON Schema type: %S" name)))
      (vconcat names)))
   (t (user-error "Schema type must be a string or array: %S" val))))

(defun webx-schema--normalize-ref (ref)
  "Validate local `$ref' string REF and return it."
  (unless (and (stringp ref)
               (string-prefix-p webx-schema-ref-prefix ref)
               (> (length ref) (length webx-schema-ref-prefix)))
    (user-error "Only local %s refs are supported, got: %S"
                webx-schema-ref-prefix ref))
  ref)

(defun webx-schema--normalize-props (val depth)
  "Normalize object `properties' map VAL at DEPTH."
  (when (and val (not (webx-schema--object-p val)))
    (user-error "Schema properties must be an object: %S" val))
  (let ((out (webx-schema--empty-object)))
    (dolist (pair (webx-schema--object-entries val))
      (setf (map-elt out (car pair))
            (webx-schema--normalize-node (cdr pair) (1+ depth))))
    out))

(defun webx-schema--normalize-string-list (val)
  "Normalize schema `required' string array VAL."
  (unless (or (null val) (vectorp val) (listp val))
    (user-error "Schema required must be an array: %S" val))
  (vconcat (seq-map (lambda (item)
                      (if (stringp item)
                          item
                        (user-error "Schema required entry must be string: %S"
                                    item)))
                    val)))

(defun webx-schema--normalize-addl-props (val depth)
  "Normalize `additionalProperties' boolean or schema VAL at DEPTH."
  (cond
   ((or (eq val t) (eq val :false)) val)
   ((null val) :false)
   ((webx-schema--object-p val) (webx-schema--normalize-node val (1+ depth)))
   (t (user-error "Invalid additionalProperties value: %S" val))))

(defun webx-schema--normalize-array-keyword (key val depth)
  "Normalize array-valued schema keyword KEY with VAL at DEPTH."
  (pcase key
    ("required" (webx-schema--normalize-string-list val))
    ("enum"
     (unless (and (or (vectorp val) (listp val)) (> (length val) 0))
       (user-error "Schema enum must be a non-empty array"))
     (vconcat (seq-map (lambda (el) (webx-schema--normalize-value el (1+ depth)))
                       val)))
    ("examples"
     (unless (or (null val) (vectorp val) (listp val))
       (user-error "Schema examples must be an array"))
     (vconcat (seq-map (lambda (el) (webx-schema--normalize-value el (1+ depth)))
                       val)))
    (_
     (unless (and (or (vectorp val) (listp val)) (> (length val) 0))
       (user-error "Schema %s must be a non-empty array" key))
     (vconcat (seq-map (lambda (sub) (webx-schema--normalize-node sub (1+ depth)))
                       val)))))

(defun webx-schema--normalize-scalar-keyword (key val)
  "Normalize scalar-constrained schema keyword KEY with VAL."
  (pcase key
    ((or "minItems" "maxItems" "minLength" "maxLength")
     (unless (and (integerp val) (>= val 0))
       (user-error "Schema %s must be a non-negative integer: %S" key val))
     val)
    ((or "minimum" "maximum" "exclusiveMinimum" "exclusiveMaximum")
     (unless (numberp val)
       (user-error "Schema %s must be a number: %S" key val))
     val)
    ((or "deprecated" "readOnly" "writeOnly")
     (if (or (eq val :false) (null val)) :false t))
    (_
     (unless (stringp val)
       (user-error "Schema %s must be a string: %S" key val))
     val)))

(defun webx-schema--normalize-keyword (key val depth)
  "Normalize single schema keyword KEY with VAL at DEPTH."
  (unless (member key webx-schema-supported-keywords)
    (user-error "Unsupported JSON Schema keyword: %s" key))
  (pcase key
    ("$ref" (webx-schema--normalize-ref val))
    ("type" (webx-schema--normalize-type-spec val))
    ("properties" (webx-schema--normalize-props val depth))
    ("additionalProperties" (webx-schema--normalize-addl-props val depth))
    ("items" (webx-schema--normalize-node val (1+ depth)))
    ((or "required" "enum" "examples" "oneOf" "anyOf" "allOf")
     (webx-schema--normalize-array-keyword key val depth))
    ((or "const" "default" "example")
     (webx-schema--normalize-value val (1+ depth)))
    (_ (webx-schema--normalize-scalar-keyword key val))))

(defun webx-schema--normalize-node (schema depth)
  "Normalize schema object SCHEMA at DEPTH into a hash table."
  (when (> depth webx-schema-max-depth)
    (user-error "Schema exceeds max depth %d" webx-schema-max-depth))
  (cond
   ((or (eq schema t) (eq schema :false)) schema)
   ((null schema) (webx-schema--empty-object))
   ((not (webx-schema--object-p schema))
    (user-error "Schema must be an object or boolean: %S" schema))
   (t
    (let ((out (webx-schema--empty-object)))
      (dolist (pair (webx-schema--object-entries schema))
        (setf (map-elt out (car pair))
              (webx-schema--normalize-keyword (car pair) (cdr pair) depth)))
      out))))

(defun webx-schema-normalize (schema &optional components)
  "Normalize SCHEMA into a JSON-compatible hash table.
Rejects unsupported keywords (including `pattern' and
`patternProperties') and remote `$ref' values with `user-error'.
When COMPONENTS is non-nil, verify every local `$ref' resolves."
  (let ((normalized (webx-schema--normalize-node schema 0)))
    (when components
      (webx-schema-check-refs normalized components))
    normalized))

;;; Local component registry and $ref utilities

(defun webx-schema-register (name schema &optional registry)
  "Normalize SCHEMA and store it under NAME in REGISTRY.
REGISTRY defaults to `webx-schema-registry'."
  (let* ((table (or registry webx-schema-registry))
         (key (webx-schema--key-string name))
         (normalized (webx-schema-normalize schema)))
    (setf (map-elt table key) normalized)
    normalized))

(defun webx-schema-get (name &optional registry)
  "Return the schema registered under NAME in REGISTRY, or nil."
  (let* ((table (or registry webx-schema-registry))
         (key (webx-schema--key-string name)))
    (cond
     ((hash-table-p table) (map-elt table key))
     ((listp table)
      (cdr (assoc key (webx-schema--object-entries table))))
     (t nil))))

(defun webx-schema--ref-name (ref)
  "Extract the component name from local REF string, or nil."
  (when (and (stringp ref) (string-prefix-p webx-schema-ref-prefix ref))
    (substring ref (length webx-schema-ref-prefix))))

(defun webx-schema--assert-ref (ref components)
  "Signal `user-error' if local REF is missing from COMPONENTS."
  (when-let* ((name (webx-schema--ref-name ref)))
    (unless (webx-schema-get name components)
      (user-error "Unresolved local schema reference: %s" ref))))

(defun webx-schema-check-refs (node components)
  "Signal `user-error' if any local `$ref' in NODE is missing in COMPONENTS."
  (cond
   ((hash-table-p node)
    (when-let* ((ref (map-elt node "$ref")))
      (webx-schema--assert-ref ref components))
    (map-do (lambda (_k v) (webx-schema-check-refs v components)) node))
   ((vectorp node)
    (seq-do (lambda (el) (webx-schema-check-refs el components)) node))
   ((webx-schema--object-p node)
    (dolist (pair (webx-schema--object-entries node))
      (if (string= (car pair) "$ref")
          (webx-schema--assert-ref (cdr pair) components)
        (webx-schema-check-refs (cdr pair) components))))))

(defun webx-schema-rewrite-refs (node transform)
  "Return a deep copy of NODE with local `$ref' names mapped by TRANSFORM.
TRANSFORM receives the component name string and returns a new name."
  (cond
   ((hash-table-p node)
    (let ((out (webx-schema--empty-object)))
      (map-do (lambda (k v)
                (setf (map-elt out k)
                      (if (and (equal k "$ref") (stringp v))
                          (if-let* ((name (webx-schema--ref-name v)))
                              (concat webx-schema-ref-prefix
                                      (funcall transform name))
                            v)
                        (webx-schema-rewrite-refs v transform))))
              node)
      out))
   ((vectorp node)
    (vconcat (seq-map (lambda (el) (webx-schema-rewrite-refs el transform))
                      node)))
   (t node)))

;;; Validation

(cl-defstruct (webx-schema--ctx
               (:constructor webx-schema--ctx-create))
  "Internal mutable validation state enforcing depth/node/error bounds."
  (components nil)
  (nodes 0)
  (errors nil)
  (error-count 0))

(defun webx-schema--add-error (ctx path keyword message)
  "Append a validation error record to CTX unless `webx-schema-max-errors' hit."
  (when (< (webx-schema--ctx-error-count ctx) webx-schema-max-errors)
    (push (list :path path :keyword keyword :message message)
          (webx-schema--ctx-errors ctx))
    (cl-incf (webx-schema--ctx-error-count ctx))))

(defun webx-schema--type-matches-p (expected value)
  "Return non-nil when decoded VALUE satisfies JSON Schema type EXPECTED."
  (let ((actual (webx-schema--json-type value)))
    (cond
     ((equal expected "number") (member actual '("integer" "number")))
     (t (equal expected actual)))))

(defun webx-schema--validate-type (ctx schema value path)
  "Check `type' assertion on VALUE against SCHEMA."
  (when (map-contains-key schema "type")
    (let* ((spec (map-elt schema "type"))
           (allowed (if (vectorp spec) (append spec nil) (list spec))))
      (unless (seq-some (lambda (ty) (webx-schema--type-matches-p ty value))
                        allowed)
        (webx-schema--add-error
         ctx path "type"
         (format "Expected %s, got %s"
                 (string-join allowed "|")
                 (or (webx-schema--json-type value) "unknown")))))))

(defun webx-schema--validate-scalar (ctx schema value path)
  "Check string and numeric bounds on VALUE against SCHEMA."
  (when (stringp value)
    (let ((len (length value)))
      (when-let* ((minl (map-elt schema "minLength"))
                  ((< len minl)))
        (webx-schema--add-error
         ctx path "minLength" (format "Length %d < minLength %d" len minl)))
      (when-let* ((maxl (map-elt schema "maxLength"))
                  ((> len maxl)))
        (webx-schema--add-error
         ctx path "maxLength" (format "Length %d > maxLength %d" len maxl)))))
  (when (numberp value)
    (when-let* ((minv (map-elt schema "minimum"))
                ((< value minv)))
      (webx-schema--add-error
       ctx path "minimum" (format "Value %s < minimum %s" value minv)))
    (when-let* ((maxv (map-elt schema "maximum"))
                ((> value maxv)))
      (webx-schema--add-error
       ctx path "maximum" (format "Value %s > maximum %s" value maxv)))
    (when-let* ((exmin (map-elt schema "exclusiveMinimum"))
                ((<= value exmin)))
      (webx-schema--add-error
       ctx path "exclusiveMinimum"
       (format "Value %s <= exclusiveMinimum %s" value exmin)))
    (when-let* ((exmax (map-elt schema "exclusiveMaximum"))
                ((>= value exmax)))
      (webx-schema--add-error
       ctx path "exclusiveMaximum"
       (format "Value %s >= exclusiveMaximum %s" value exmax)))))

(defun webx-schema--validate-array (ctx schema value path depth)
  "Check array bounds and `items' schema on vector VALUE."
  (when (vectorp value)
    (let ((len (length value)))
      (when-let* ((mini (map-elt schema "minItems"))
                  ((< len mini)))
        (webx-schema--add-error
         ctx path "minItems" (format "Array length %d < minItems %d" len mini)))
      (when-let* ((maxi (map-elt schema "maxItems"))
                  ((> len maxi)))
        (webx-schema--add-error
         ctx path "maxItems" (format "Array length %d > maxItems %d" len maxi)))
      (when (map-contains-key schema "items")
        (let ((item-schema (map-elt schema "items"))
              (idx 0))
          (while (< idx len)
            (webx-schema--validate-node
             ctx item-schema (aref value idx)
             (format "%s[%d]" path idx) (1+ depth))
            (setq idx (1+ idx))))))))

(defun webx-schema--validate-object (ctx schema value path depth)
  "Check object `required', `properties', and `additionalProperties'."
  (when (webx-schema--object-p value)
    (let ((tbl (if (hash-table-p value)
                   value
                 (webx-schema--to-hash-table value)))
          (props (map-elt schema "properties"))
          (has-addl (map-contains-key schema "additionalProperties"))
          (addl (map-elt schema "additionalProperties")))
      (when-let* ((req (map-elt schema "required")))
        (seq-do (lambda (name)
                  (unless (map-contains-key tbl name)
                    (webx-schema--add-error
                     ctx (concat path "/" name) "required"
                     (format "Missing required property %s" name))))
                req))
      (map-do (lambda (k v)
                (let ((sub-path (concat path "/" k)))
                  (cond
                   ((and props (map-contains-key props k))
                    (webx-schema--validate-node
                     ctx (map-elt props k) v sub-path (1+ depth)))
                   ((and has-addl (eq addl :false))
                    (webx-schema--add-error
                     ctx sub-path "additionalProperties"
                     (format "Unexpected property %s" k)))
                   ((and has-addl (hash-table-p addl))
                    (webx-schema--validate-node
                     ctx addl v sub-path (1+ depth))))))
              tbl))))

(defun webx-schema--sub-matches-p (sub-schema value path depth components)
  "Return non-nil when VALUE validates cleanly against SUB-SCHEMA."
  (let ((sub-ctx (webx-schema--ctx-create :components components)))
    (webx-schema--validate-node sub-ctx sub-schema value path depth)
    (null (webx-schema--ctx-errors sub-ctx))))

(defun webx-schema--validate-combinators (ctx schema value path depth)
  "Check `enum', `const', `allOf', `anyOf', and `oneOf' assertions."
  (when (map-contains-key schema "const")
    (unless (webx-schema-json-equal-p value (map-elt schema "const"))
      (webx-schema--add-error ctx path "const" "Value does not match const")))
  (when-let* ((enum (map-elt schema "enum")))
    (unless (seq-some (lambda (cand) (webx-schema-json-equal-p value cand))
                      enum)
      (webx-schema--add-error ctx path "enum" "Value is not in enum")))
  (when-let* ((all-of (map-elt schema "allOf")))
    (seq-do (lambda (sub)
              (webx-schema--validate-node ctx sub value path (1+ depth)))
            all-of))
  (let ((comps (webx-schema--ctx-components ctx)))
    (when-let* ((any-of (map-elt schema "anyOf")))
      (unless (seq-some (lambda (sub)
                          (webx-schema--sub-matches-p
                           sub value path (1+ depth) comps))
                        any-of)
        (webx-schema--add-error ctx path "anyOf" "Value matched no anyOf branch")))
    (when-let* ((one-of (map-elt schema "oneOf")))
      (let ((matches (length
                      (seq-filter (lambda (sub)
                                    (webx-schema--sub-matches-p
                                     sub value path (1+ depth) comps))
                                  one-of))))
        (unless (= matches 1)
          (webx-schema--add-error
           ctx path "oneOf"
           (format "Value matched %d oneOf branches (expected 1)" matches)))))))

(defun webx-schema--validate-node (ctx schema value path depth)
  "Validate VALUE against normalized SCHEMA node at PATH and DEPTH."
  (cl-block nil
    (when (>= (webx-schema--ctx-error-count ctx) webx-schema-max-errors)
      (cl-return nil))
    (cl-incf (webx-schema--ctx-nodes ctx))
    (when (> (webx-schema--ctx-nodes ctx) webx-schema-max-nodes)
      (webx-schema--add-error ctx path "limit"
                              (format "Input exceeds max nodes %d"
                                      webx-schema-max-nodes))
      (cl-return nil))
    (when (> depth webx-schema-max-depth)
      (webx-schema--add-error ctx path "limit"
                              (format "Input exceeds max depth %d"
                                      webx-schema-max-depth))
      (cl-return nil))
    (cond
     ((eq schema t) nil)
     ((eq schema :false)
      (webx-schema--add-error ctx path "false" "Value disallowed by false schema"))
     ((when-let* ((ref (map-elt schema "$ref")))
        (let* ((name (webx-schema--ref-name ref))
               (target (and name (webx-schema-get
                                  name (webx-schema--ctx-components ctx)))))
          (if target
              (webx-schema--validate-node ctx target value path (1+ depth))
            (webx-schema--add-error
             ctx path "$ref" (format "Unresolved schema ref: %s" ref)))
          t)))
     (t
      (webx-schema--validate-type ctx schema value path)
      (webx-schema--validate-scalar ctx schema value path)
      (webx-schema--validate-array ctx schema value path depth)
      (webx-schema--validate-object ctx schema value path depth)
      (webx-schema--validate-combinators ctx schema value path depth)))))

(defun webx-schema-validate (schema value &optional components)
  "Validate decoded JSON VALUE against SCHEMA.
COMPONENTS is an optional hash table or alist of named local schemas
for resolving `#/components/schemas/<name>' references.  Returns nil
when valid, or a list of error plists `(:path :keyword :message)'
capped at `webx-schema-max-errors'."
  (let* ((norm (if (and (hash-table-p schema)
                        (not (map-some (lambda (k _v) (not (stringp k)))
                                       schema)))
                   schema
                 (webx-schema-normalize schema)))
         (ctx (webx-schema--ctx-create :components components)))
    (webx-schema--validate-node ctx norm value "" 0)
    (nreverse (webx-schema--ctx-errors ctx))))

(defun webx-schema-valid-p (schema value &optional components)
  "Return non-nil when VALUE satisfies SCHEMA under COMPONENTS."
  (null (webx-schema-validate schema value components)))

(provide 'webx-schema)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-schema.el ends here
