;;; webx-http.el --- Authoritative HTTP operations and codecs -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Defines authoritative `webx-http-operation' descriptors shared by
;; route compilation, dispatch, request codecs, response contract
;; validation, browser form binding, and OpenAPI 3.1.2 export.
;;
;; Framework-generated error outcomes (400, 401/403, 415, 500) are
;; composed into each operation's effective contract at registration
;; time so runtime behavior and generated specifications stay aligned.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'webx)
(require 'webx-schema)

(define-error 'webx-http-bad-request "Invalid HTTP request input" 'user-error)
(define-error 'webx-http-unsupported-media "Unsupported request media type" 'user-error)

(defconst webx-http-error-schema
  (webx-schema-normalize
   '(:type "object"
     :required ("error")
     :properties (:error (:type "string")
                  :details (:type "array"
                            :items (:type "object"
                                    :properties (:path (:type "string")
                                                 :keyword (:type "string")
                                                 :message (:type "string")))))))
  "Shared JSON Schema for framework error envelope responses.")

(cl-defstruct (webx-http-operation
               (:constructor webx-http-operation--create))
  "Authoritative HTTP contract descriptor attached to a `webx-route'."
  (id nil :documentation "Stable symbol or string identifying the operation.")
  (method nil :documentation "HTTP method symbol (GET, POST, ...) or t.")
  (path "/" :documentation "App-relative route pattern string.")
  (handler nil :documentation "Handler function of one `webx-request'.")
  (summary nil :documentation "Short human summary string.")
  (description nil :documentation "Longer operation description string.")
  (tags nil :documentation "List of tag strings.")
  (deprecated nil :documentation "Non-nil when operation is deprecated.")
  (parameters nil :documentation "List of normalized parameter plists.")
  (request-body nil :documentation "Optional normalized request-body plist.")
  (responses nil :documentation "Alist of STATUS string to response plist.")
  (effective-responses nil :documentation "Alist including framework outcomes.")
  (security nil :documentation "List/vector of OpenAPI security requirement maps.")
  (security-schemes nil :documentation "Optional alist of named security schemes.")
  (authorize nil :documentation "Optional predicate (REQUEST) denying with 403.")
  (schemas nil :documentation "Hash table of local component schemas.")
  (coverage 'complete :documentation "Symbol: complete, partial, excluded, legacy.")
  (visibility 'private :documentation "Symbol: private or public.")
  (methods nil :documentation "Explicit finite method list when METHOD is t.")
  (middleware-outcomes nil :documentation "Extra status alist from middleware.")
  (validate-runtime t :documentation "When non-nil, validate inputs and outputs."))

(defvar webx-http-operations (make-hash-table :test #'equal)
  "Optional default registry mapping operation IDs to descriptors.")

(defun webx-http--symbol-or-string-name (value)
  "Convert string, keyword, or symbol VALUE to a string, or nil."
  (cond
   ((stringp value) value)
   ((keywordp value) (substring (symbol-name value) 1))
   ((symbolp value) (symbol-name value))
   (t nil)))

(defun webx-http--id-string (id)
  "Convert operation ID symbol or string to a non-empty string."
  (let ((str (webx-http--symbol-or-string-name id)))
    (unless (and (stringp str) (not (string-empty-p str)))
      (user-error "Operation id must be a non-empty string or symbol: %S" id))
    str))

(defun webx-http--normalize-media-type (value)
  "Extract lowercase media type without parameters from header VALUE."
  (when (stringp value)
    (let* ((semi (string-search ";" value))
           (base (if semi (substring value 0 semi) value))
           (trimmed (downcase (string-trim base))))
      (unless (string-empty-p trimmed) trimmed))))

(defun webx-http--json-media-p (media-type)
  "Return non-nil when MEDIA-TYPE carries JSON content."
  (and (stringp media-type)
       (or (string= media-type "application/json")
           (string-suffix-p "+json" media-type))))

(defun webx-http--error-response (status message &optional details)
  "Return a JSON error envelope `webx-response' with STATUS and MESSAGE."
  (let ((obj (make-hash-table :test #'equal)))
    (setf (map-elt obj "error") message)
    (when details
      (setf (map-elt obj "details")
            (vconcat (seq-map (lambda (err)
                                (let ((entry (make-hash-table :test #'equal)))
                                  (setf (map-elt entry "path")
                                        (or (plist-get err :path) ""))
                                  (setf (map-elt entry "keyword")
                                        (or (plist-get err :keyword) "invalid"))
                                  (setf (map-elt entry "message")
                                        (or (plist-get err :message) "Invalid value"))
                                  entry))
                              details))))
    (webx-response-create
     :status status
     :headers '(("Content-Type" . "application/json"))
     :body (webx-schema-encode obj))))

(defun webx-http--path-param-names (pattern)
  "Return ordered list of `:name' parameter names in route PATTERN."
  (let (names)
    (dolist (seg (webx--parse-pattern pattern))
      (when (eq (car-safe seg) 'param)
        (push (cdr seg) names)))
    (nreverse names)))

(defun webx-http--normalize-path-key (pattern)
  "Return canonical path pattern with `:name' replaced by `{}'."
  (let ((segs (webx--parse-pattern pattern)))
    (if (null segs)
        "/"
      (concat "/"
              (mapconcat (lambda (seg)
                           (pcase seg
                             (`(param . ,_) "{}")
                             (`(rest . ,_) "*")
                             (_ seg)))
                         segs "/")))))

(defun webx-http--validate-param-style (in style explode)
  "Validate parameter IN, STYLE, and EXPLODE combination."
  (let ((eff-style (or style (if (eq in 'query) "form" "simple")))
        (eff-explode (if (eq explode :unset)
                         (eq in 'query)
                       (and explode (not (eq explode :false))))))
    (pcase in
      ('query
       (unless (string= eff-style "form")
         (user-error "Unsupported query parameter style: %s" eff-style))
       (cons eff-style eff-explode))
      ((or 'path 'header)
       (unless (string= eff-style "simple")
         (user-error "Unsupported %s parameter style: %s" in eff-style))
       (when eff-explode
         (user-error "Explode is not supported for %s parameters" in))
       (cons eff-style nil))
      (_ (user-error "Unsupported parameter location: %S" in)))))

(defun webx-http--parse-param-in (raw-in name)
  "Normalize parameter location RAW-IN for parameter NAME."
  (cond
   ((keywordp raw-in) (intern (substring (symbol-name raw-in) 1)))
   ((symbolp raw-in) raw-in)
   ((stringp raw-in) (intern raw-in))
   (t (user-error "Parameter %s requires :in" name))))

(defun webx-http--normalize-param (spec schemas)
  "Validate and normalize a single parameter descriptor SPEC."
  (unless (webx--plist-p spec)
    (user-error "Parameter descriptor must be a plist: %S" spec))
  (let* ((name (plist-get spec :name))
         (_ (unless (stringp name)
              (user-error "Parameter :name must be string: %S" name)))
         (in (webx-http--parse-param-in (plist-get spec :in) name))
         (explode (if (plist-member spec :explode)
                      (plist-get spec :explode)
                    :unset))
         (style-pair (webx-http--validate-param-style in (plist-get spec :style) explode))
         (required (if (eq in 'path) t (and (plist-get spec :required)
                                            (not (eq (plist-get spec :required) :false)))))
         (raw-schema (or (plist-get spec :schema) '(:type "string")))
         (schema (webx-schema-normalize raw-schema schemas)))
    (list :name name
          :in in
          :required required
          :style (car style-pair)
          :explode (cdr style-pair)
          :schema schema
          :default (if (plist-member spec :default)
                       (list :present t :value (plist-get spec :default))
                     nil)
          :description (plist-get spec :description))))

(defun webx-http--normalize-parameters (path params schemas)
  "Normalize PARAMS and reconcile with `:param' segments in PATH."
  (let* ((path-names (webx-http--path-param-names path))
         (normalized (seq-map (lambda (p) (webx-http--normalize-param p schemas))
                              params))
         (declared-path-names
          (seq-map (lambda (p) (plist-get p :name))
                   (seq-filter (lambda (p) (eq (plist-get p :in) 'path))
                               normalized)))
         (seen (make-hash-table :test #'equal)))
    (dolist (p normalized)
      (let ((key (format "%s:%s" (plist-get p :in) (plist-get p :name))))
        (when (map-elt seen key)
          (user-error "Duplicate parameter declaration: %s" key))
        (setf (map-elt seen key) t)))
    (dolist (dname declared-path-names)
      (unless (member dname path-names)
        (user-error "Declared path parameter %s absent from pattern %s" dname path)))
    (dolist (pname path-names)
      (unless (member pname declared-path-names)
        (setq normalized
              (append normalized
                      (list (webx-http--normalize-param
                             (list :name pname :in 'path :required t
                                   :schema '(:type "string"))
                             schemas))))))
    normalized))

(defun webx-http--default-media-codec (media)
  "Return the built-in request codec symbol for MEDIA, or nil."
  (cond
   ((webx-http--json-media-p media) 'json)
   ((string= media "application/x-www-form-urlencoded") 'form)
   (t nil)))

(defun webx-http--normalize-request-body (spec schemas)
  "Normalize request-body plist SPEC against SCHEMAS."
  (when spec
    (unless (webx--plist-p spec)
      (user-error "Request body descriptor must be a plist: %S" spec))
    (let ((content (plist-get spec :content))
          (norm-content nil))
      (unless (and (listp content) content)
        (user-error "Request body requires a non-empty :content alist"))
      (dolist (entry content)
        (let* ((media (webx-http--normalize-media-type (car entry)))
               (mval (cdr entry))
               (schema (when (plist-get mval :schema)
                         (webx-schema-normalize (plist-get mval :schema) schemas)))
               (codec (or (plist-get mval :codec)
                          (webx-http--default-media-codec media))))
          (unless media
            (user-error "Invalid request body media type: %S" (car entry)))
          (push (cons media (list :schema schema :codec codec)) norm-content)))
      (list :required (and (plist-get spec :required)
                           (not (eq (plist-get spec :required) :false)))
            :description (plist-get spec :description)
            :content (nreverse norm-content)))))

(defun webx-http--normalize-responses (responses schemas)
  "Normalize RESPONSES alist of STATUS string to response plist."
  (when (and responses (not (listp responses)))
    (user-error "Responses must be an alist: %S" responses))
  (seq-map
   (lambda (entry)
     (let* ((status (car entry))
            (spec (cdr entry))
            (content (plist-get spec :content))
            (headers (plist-get spec :headers))
            (norm-content
             (seq-map (lambda (c)
                        (let ((media (webx-http--normalize-media-type (car c)))
                              (cval (cdr c)))
                          (unless media
                            (user-error "Invalid response media type: %S" (car c)))
                          (cons media
                                (list :schema (when (plist-get cval :schema)
                                                (webx-schema-normalize
                                                 (plist-get cval :schema) schemas))))))
                      content))
            (norm-headers
             (seq-map (lambda (h)
                        (let ((hname (car h))
                              (hval (cdr h)))
                          (cons hname
                                (list :required (and (plist-get hval :required)
                                                     (not (eq (plist-get hval :required) :false)))
                                      :description (plist-get hval :description)
                                      :schema (when (plist-get hval :schema)
                                                (webx-schema-normalize
                                                 (plist-get hval :schema) schemas))))))
                      headers)))
       (unless (and (stringp status)
                    (or (string= status "default")
                        (string-match-p "\\`[1-5][0-9][0-9]\\'" status)))
         (user-error "Invalid response status key: %S" status))
       (cons status
             (list :description (or (plist-get spec :description)
                                    (format "HTTP %s" status))
                   :headers norm-headers
                   :content norm-content))))
   responses))

(defun webx-http--error-outcome (description)
  "Return a framework JSON error response descriptor with DESCRIPTION."
  (list :description description
        :headers nil
        :content (list (cons "application/json"
                             (list :schema webx-http-error-schema)))))

(defun webx-http--merge-framework-outcome (table status description)
  "Insert framework outcome STATUS into TABLE or reject conflict."
  (if-let* ((existing (assoc status table)))
      (let* ((content (plist-get (cdr existing) :content))
             (json-entry (assoc "application/json" content)))
        (unless json-entry
          (user-error
           "Operation response %s conflicts with framework JSON error contract"
           status))
        table)
    (append table (list (cons status (webx-http--error-outcome description))))))

(defun webx-http-effective-responses (operation)
  "Compose effective response contract for OPERATION.
Includes framework 400/401/403/415/500 outcomes and middleware outcomes."
  (let ((table (copy-sequence (webx-http-operation-responses operation))))
    (when (or (webx-http-operation-parameters operation)
              (webx-http-operation-request-body operation))
      (setq table (webx-http--merge-framework-outcome
                   table "400" "Invalid request input")))
    (when (webx-http-operation-security operation)
      (setq table (webx-http--merge-framework-outcome
                   table "401" "Unauthorized")))
    (when (webx-http-operation-authorize operation)
      (setq table (webx-http--merge-framework-outcome
                   table "403" "Forbidden")))
    (when (webx-http-operation-request-body operation)
      (setq table (webx-http--merge-framework-outcome
                   table "415" "Unsupported media type")))
    (dolist (extra (webx-http-operation-middleware-outcomes operation))
      (unless (assoc (car extra) table)
        (setq table (append table (list extra)))))
    (setq table (webx-http--merge-framework-outcome
                 table "500" "Internal server error"))
    table))

(cl-defun webx-http-operation-create
    (&key id method path handler summary description tags deprecated
          parameters request-body responses security security-schemes
          authorize schemas (coverage 'complete) (visibility 'private)
          methods middleware-outcomes (validate-runtime t))
  "Construct and validate a `webx-http-operation' descriptor.
Normalizes all schemas against `webx-schema', validates local `$ref's,
checks parameter/path agreement, and composes framework error outcomes."
  (let* ((op-id (webx-http--id-string id))
         (op-path (if (and (stringp path) (string-prefix-p "/" path))
                      path
                    (user-error "Operation path must start with '/': %S" path)))
         (schema-table (make-hash-table :test #'equal)))
    (when schemas
      (dolist (entry (webx-schema--object-entries schemas))
        (setf (map-elt schema-table (car entry))
              (webx-schema-normalize (cdr entry)))))
    ;; Verify cross-references across component schemas.
    (map-do (lambda (_k s) (webx-schema-check-refs s schema-table)) schema-table)
    (let* ((norm-params (webx-http--normalize-parameters
                         op-path parameters schema-table))
           (norm-body (webx-http--normalize-request-body
                       request-body schema-table))
           (norm-responses (webx-http--normalize-responses
                            responses schema-table))
           (norm-mw (webx-http--normalize-responses
                     middleware-outcomes schema-table))
           (op (webx-http-operation--create
                :id op-id
                :method method
                :path op-path
                :handler handler
                :summary summary
                :description description
                :tags tags
                :deprecated deprecated
                :parameters norm-params
                :request-body norm-body
                :responses norm-responses
                :security security
                :security-schemes security-schemes
                :authorize authorize
                :schemas schema-table
                :coverage coverage
                :visibility visibility
                :methods methods
                :middleware-outcomes norm-mw
                :validate-runtime validate-runtime)))
      (setf (webx-http-operation-effective-responses op)
            (webx-http-effective-responses op))
      op)))

(defun webx-http-compile-route (operation)
  "Compile `webx-http-operation' OPERATION into a `webx-route'."
  (unless (webx-http-operation-p operation)
    (user-error "Expected a webx-http-operation: %S" operation))
  (let* ((op-id (webx-http-operation-id operation))
         (name (intern op-id))
         (method (webx-http-operation-method operation))
         (path (webx-http-operation-path operation))
         (handler (or (webx-http-operation-handler operation)
                      (lambda (_req) (webx-error 501 "Not implemented")))))
    (webx-route method path handler name nil operation)))

(defun webx-http-compile-operations (operations &optional registry)
  "Validate a list of OPERATIONS for unique IDs and method/path pairs.
Returns a list of compiled `webx-route' objects.  When REGISTRY is
non-nil, also store each operation by ID in REGISTRY."
  (let ((ids (make-hash-table :test #'equal))
        (pairs (make-hash-table :test #'equal))
        (routes nil))
    (dolist (op operations)
      (let* ((op-id (webx-http-operation-id op))
             (canon (webx-http--normalize-path-key (webx-http-operation-path op)))
             (methods (if (eq (webx-http-operation-method op) t)
                          (webx-http-operation-methods op)
                        (list (webx-http-operation-method op)))))
        (when (map-elt ids op-id)
          (user-error "Duplicate HTTP operation id: %s" op-id))
        (setf (map-elt ids op-id) op)
        (dolist (m methods)
          (let ((key (format "%s %s" m canon)))
            (when (map-elt pairs key)
              (user-error "Ambiguous HTTP operation route: %s" key))
            (setf (map-elt pairs key) op-id)))
        (when registry
          (setf (map-elt registry op-id) op))
        (push (webx-http-compile-route op) routes)))
    (nreverse routes)))

;;; Request Codecs

(defun webx-http--expected-scalar-type (schema)
  "Return the primary non-null JSON type string for SCHEMA, or nil."
  (let ((ty (and (hash-table-p schema) (map-elt schema "type"))))
    (cond
     ((stringp ty) ty)
     ((vectorp ty)
      (seq-find (lambda (name) (not (equal name "null"))) ty))
     (t nil))))

(defun webx-http--coerce-scalar (raw schema name)
  "Coerce string RAW according to SCHEMA's type for parameter NAME."
  (pcase (webx-http--expected-scalar-type schema)
    ("integer"
     (unless (string-match-p "\\`-?[0-9]+\\'" raw)
       (signal 'webx-http-bad-request
               (list (format "Parameter %s must be an integer" name))))
     (string-to-number raw))
    ("number"
     (unless (string-match-p "\\`-?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:[eE][+-]?[0-9]+\\)?\\'" raw)
       (signal 'webx-http-bad-request
               (list (format "Parameter %s must be a number" name))))
     (string-to-number raw))
    ("boolean"
     (pcase (downcase raw)
       ((or "true" "1") t)
       ((or "false" "0") :false)
       (_ (signal 'webx-http-bad-request
                  (list (format "Parameter %s must be a boolean" name))))))
    ("null"
     (if (equal raw "null")
         :null
       (signal 'webx-http-bad-request
               (list (format "Parameter %s must be null" name)))))
    (_ raw)))

(defun webx-http--split-param-values (raw-values explode)
  "Split RAW-VALUES string list honoring EXPLODE boolean."
  (if explode
      raw-values
    (seq-mapcat (lambda (s)
                  (if (string-empty-p s) nil (split-string s ",")))
                raw-values)))

(defun webx-http--coerce-param-values (raw-values param)
  "Coerce RAW-VALUES string list according to PARAM descriptor."
  (let* ((name (plist-get param :name))
         (schema (plist-get param :schema))
         (ty (webx-http--expected-scalar-type schema))
         (explode (plist-get param :explode)))
    (if (equal ty "array")
        (let* ((items-schema (map-elt schema "items"))
               (parts (webx-http--split-param-values raw-values explode)))
          (vconcat (seq-map (lambda (v)
                              (webx-http--coerce-scalar v items-schema name))
                            parts)))
      (webx-http--coerce-scalar (car (last raw-values)) schema name))))

(defun webx-http--decode-form-urlencoded (body schema)
  "Parse `application/x-www-form-urlencoded' BODY matching SCHEMA."
  (let ((obj (make-hash-table :test #'equal))
        (props (and (hash-table-p schema) (map-elt schema "properties")))
        (grouped (make-hash-table :test #'equal)))
    (dolist (pair (split-string body "&" t))
      (let* ((eq-pos (string-search "=" pair))
             (raw-k (if eq-pos (substring pair 0 eq-pos) pair))
             (raw-v (if eq-pos (substring pair (1+ eq-pos)) ""))
             (k (decode-coding-string
                 (url-unhex-string (replace-regexp-in-string "+" " " raw-k t t))
                 'utf-8))
             (v (decode-coding-string
                 (url-unhex-string (replace-regexp-in-string "+" " " raw-v t t))
                 'utf-8)))
        (setf (map-elt grouped k) (append (map-elt grouped k) (list v)))))
    (map-do (lambda (k vals)
              (let* ((pschema (and props (map-elt props k)))
                     (ty (webx-http--expected-scalar-type pschema)))
                (setf (map-elt obj k)
                      (if (equal ty "array")
                          (let ((items (map-elt pschema "items")))
                            (vconcat (seq-map (lambda (v)
                                                (webx-http--coerce-scalar v items k))
                                              vals)))
                        (webx-http--coerce-scalar (car (last vals)) pschema k)))))
            grouped)
    obj))

(defun webx-http--raw-param-values (in name request)
  "Extract raw string values for parameter IN and NAME from REQUEST."
  (pcase in
    ('path (when-let* ((v (webx-request-param request name))) (list v)))
    ('query (seq-map #'cdr
                     (seq-filter (lambda (pair) (equal (car pair) name))
                                 (webx-request-query request))))
    ('header (when-let* ((v (webx-request-header request name))) (list v)))))

(defun webx-http--decode-param (param request components)
  "Decode one PARAM from REQUEST against COMPONENTS.
Returns plist `(:present BOOL :value VAL :errors LIST)'."
  (let* ((name (plist-get param :name))
         (in (plist-get param :in))
         (required (plist-get param :required))
         (default-spec (plist-get param :default))
         (schema (plist-get param :schema))
         (raw-values (webx-http--raw-param-values in name request)))
    (cond
     ((null raw-values)
      (cond
       (default-spec (list :present t :value (plist-get default-spec :value)))
       (required
        (list :present nil
              :errors (list (list :path (format "%s:%s" in name)
                                  :keyword "required"
                                  :message (format "Missing required %s parameter %s"
                                                   in name)))))
       (t (list :present nil))))
     (t
      (let* ((val (webx-http--coerce-param-values raw-values param))
             (verrs (webx-schema-validate schema val components))
             (errs (seq-map (lambda (e)
                              (list :path (format "%s:%s%s" in name
                                                  (plist-get e :path))
                                    :keyword (plist-get e :keyword)
                                    :message (plist-get e :message)))
                            verrs)))
        (list :present t :value val :errors errs))))))

(defun webx-http--decode-body-payload (codec raw-body schema)
  "Decode unibyte RAW-BODY using CODEC and optional SCHEMA."
  (let ((utf8 (decode-coding-string raw-body 'utf-8)))
    (pcase codec
      ('json (webx-schema-decode utf8))
      ('form (webx-http--decode-form-urlencoded utf8 schema))
      (_ utf8))))

(defun webx-http--decode-body (rb-spec request components)
  "Decode request body per RB-SPEC for REQUEST against COMPONENTS.
Returns plist `(:present BOOL :value VAL :media-type STR :errors LIST)'."
  (let* ((raw-body (or (webx-request-body request) ""))
         (empty-p (string-empty-p raw-body))
         (required (plist-get rb-spec :required))
         (content (plist-get rb-spec :content))
         (raw-ct (webx-request-header request "Content-Type"))
         (media (webx-http--normalize-media-type raw-ct)))
    (cond
     (empty-p
      (list :present nil :value nil :media-type media
            :errors (when required
                      (list (list :path "body"
                                  :keyword "required"
                                  :message "Missing required request body")))))
     (t
      (let ((entry (and media (assoc media content))))
        (unless entry
          (signal 'webx-http-unsupported-media
                  (list (format "Unsupported Content-Type: %s"
                                (or media "missing")))))
        (let* ((spec (cdr entry))
               (codec (plist-get spec :codec))
               (schema (plist-get spec :schema))
               (decoded (webx-http--decode-body-payload codec raw-body schema))
               (verrs (when schema
                        (webx-schema-validate schema decoded components)))
               (errs (seq-map (lambda (e)
                                (list :path (concat "body" (plist-get e :path))
                                      :keyword (plist-get e :keyword)
                                      :message (plist-get e :message)))
                              verrs)))
          (list :present t :value decoded :media-type media :errors errs)))))))

(defun webx-http-decode-request (operation request)
  "Decode and validate path, query, header, and body inputs for OPERATION.
Returns a plist `(:path :query :headers :body :media-type)' or signals
`webx-http-bad-request' / `webx-http-unsupported-media' with details."
  (let ((components (webx-http-operation-schemas operation))
        (path-tbl (make-hash-table :test #'equal))
        (query-tbl (make-hash-table :test #'equal))
        (header-tbl (make-hash-table :test #'equal))
        (errors nil)
        (body-info nil))
    (dolist (param (webx-http-operation-parameters operation))
      (let ((decoded (webx-http--decode-param param request components)))
        (when-let* ((errs (plist-get decoded :errors)))
          (setq errors (append errors errs)))
        (when (plist-get decoded :present)
          (let ((name (plist-get param :name))
                (val (plist-get decoded :value)))
            (pcase (plist-get param :in)
              ('path (setf (map-elt path-tbl name) val))
              ('query (setf (map-elt query-tbl name) val))
              ('header (setf (map-elt header-tbl name) val)))))))
    (when-let* ((rb (webx-http-operation-request-body operation)))
      (setq body-info (webx-http--decode-body rb request components))
      (when-let* ((errs (plist-get body-info :errors)))
        (setq errors (append errors errs))))
    (when errors
      (signal 'webx-http-bad-request
              (list "Request validation failed" errors)))
    (list :path path-tbl
          :query query-tbl
          :headers header-tbl
          :body (when (plist-get body-info :present)
                  (plist-get body-info :value))
          :media-type (plist-get body-info :media-type))))

(defun webx-http-input (request)
  "Return the decoded HTTP input plist stored on REQUEST, or nil."
  (plist-get (webx-request-state request) :http-input))

;;; Response validation & dispatch

(defun webx-http--response-header (response name)
  "Return header value for NAME (case-insensitive) from RESPONSE."
  (let ((target (downcase name)))
    (cdr (seq-find (lambda (pair) (string= target (downcase (car pair))))
                   (webx-response-headers response)))))

(defun webx-http--contract-fault (message)
  "Log local contract fault MESSAGE and return generic 500 JSON error."
  (message "webx response contract violation: %s" message)
  (webx-http--error-response 500 "Internal server error"))

(defun webx-http-validate-response (operation request response)
  "Validate RESPONSE against OPERATION's effective contract for REQUEST.
Returns RESPONSE when valid, or a generic 500 JSON error on violation."
  (cl-block nil
    (unless (and (webx-http-operation-p operation)
                 (webx-http-operation-validate-runtime operation))
      (cl-return response))
    (let* ((status (webx-response-status response))
           (status-key (number-to-string status))
           (effective (webx-http-operation-effective-responses operation))
           (spec (or (cdr (assoc status-key effective))
                     (cdr (assoc "default" effective)))))
      (unless spec
        (cl-return (webx-http--contract-fault
                    (format "Operation %s returned undeclared status %s"
                            (webx-http-operation-id operation) status-key))))
      (dolist (hdr (plist-get spec :headers))
        (when (plist-get (cdr hdr) :required)
          (unless (webx-http--response-header response (car hdr))
            (cl-return (webx-http--contract-fault
                        (format "Operation %s status %s missing header %s"
                                (webx-http-operation-id operation)
                                status-key (car hdr)))))))
      (let* ((content (plist-get spec :content))
             (method (webx-request-method request))
             (raw-body (or (webx-response-body response) ""))
             (skip-body (or (memq status '(204 304))
                            (eq method 'HEAD)
                            (webx-response-file response))))
        (when (and content (not skip-body))
          (let* ((media (webx-http--normalize-media-type
                         (webx-http--response-header response "Content-Type")))
                 (c-entry (and media (assoc media content))))
            (unless c-entry
              (cl-return (webx-http--contract-fault
                          (format "Operation %s status %s undeclared media %s"
                                  (webx-http-operation-id operation)
                                  status-key (or media "missing")))))
            (when-let* ((schema (plist-get (cdr c-entry) :schema))
                        ((webx-http--json-media-p media)))
              (let ((decoded (condition-case err
                                 (webx-schema-decode
                                  (if (multibyte-string-p raw-body)
                                      raw-body
                                    (decode-coding-string raw-body 'utf-8)))
                               (error
                                (cl-return
                                 (webx-http--contract-fault
                                  (format "Operation %s invalid JSON output: %s"
                                          (webx-http-operation-id operation)
                                          (error-message-string err))))))))
                (when-let* ((errs (webx-schema-validate
                                   schema decoded
                                   (webx-http-operation-schemas operation))))
                  (cl-return (webx-http--contract-fault
                              (format "Operation %s output failed schema: %S"
                                      (webx-http-operation-id operation)
                                      (car errs))))))))))
      response)))

(defun webx-http-dispatch-operation (operation request)
  "Enforce authorize, decode inputs, invoke handler, and validate response."
  (cl-block nil
    (when-let* ((auth-fn (webx-http-operation-authorize operation)))
      (unless (funcall auth-fn request)
        (cl-return (webx-http--error-response 403 "Forbidden"))))
    (condition-case err
        (let ((input (webx-http-decode-request operation request)))
          (setf (webx-request-state request)
                (plist-put (webx-request-state request) :http-input input))
          (let* ((handler (or (webx-http-operation-handler operation)
                              (lambda (_r) (webx-error 501 "Not implemented"))))
                 (raw (webx-response-normalize (funcall handler request))))
            (if (eq raw :async)
                :async
              (webx-http-validate-response operation request raw))))
      (webx-http-unsupported-media
       (webx-http--error-response 415 (cadr err)))
      (webx-http-bad-request
       (webx-http--error-response 400 (cadr err) (caddr err)))
      (json-error
       (webx-http--error-response 400 "Invalid JSON request body"))
      (user-error
       (webx-http--error-response 400 (error-message-string err)))
      (error
       (message "webx handler error: %s" (error-message-string err))
       (webx-http--error-response 500 "Internal server error")))))

;;; Form & Link Binding Helpers

(defun webx-http--expand-path-segments (segs params op-id)
  "Expand parsed route SEGS using PARAMS plist for operation OP-ID."
  (if (null segs)
      "/"
    (concat "/"
            (mapconcat
             (lambda (seg)
               (pcase seg
                 (`(param . ,name)
                  (let ((val (plist-get params (intern (concat ":" name)))))
                    (unless val
                      (user-error "Missing URL parameter :%s for %s" name op-id))
                    (url-hexify-string (format "%s" val))))
                 (`(rest . ,_)
                  (user-error "Cannot bind wildcard operation %s" op-id))
                 (_ seg)))
             segs "/"))))

(defun webx-http-operation-url (operation &optional params query)
  "Expand OPERATION's path pattern using PARAMS plist and optional QUERY."
  (let* ((pattern (webx-http-operation-path operation))
         (segs (webx--parse-pattern pattern))
         (op-id (webx-http-operation-id operation))
         (expanded (webx-http--expand-path-segments segs params op-id)))
    (if query
        (concat expanded "?"
                (mapconcat (lambda (pair)
                             (concat (url-hexify-string (format "%s" (car pair)))
                                     "="
                                     (url-hexify-string (format "%s" (cdr pair)))))
                           query "&"))
      expanded)))

(defun webx-http--select-form-enctype (method rb op-id)
  "Select HTML form enctype for METHOD and request-body RB of OP-ID."
  (let ((content (plist-get rb :content)))
    (cond
     ((eq method 'GET) nil)
     ((assoc "application/x-www-form-urlencoded" content)
      "application/x-www-form-urlencoded")
     ((assoc "multipart/form-data" content)
      "multipart/form-data")
     ((null rb) "application/x-www-form-urlencoded")
     (t (user-error "Operation %s does not accept an HTML form encoding"
                    op-id)))))

(defun webx-http-form-spec (operation &optional params)
  "Return HTML form attributes derived from OPERATION and PARAMS.
Rejects browser-incompatible methods (PUT/PATCH/DELETE) with `user-error'."
  (unless (webx-http-operation-p operation)
    (user-error "Expected a webx-http-operation: %S" operation))
  (let ((method (webx-http-operation-method operation))
        (op-id (webx-http-operation-id operation)))
    (unless (memq method '(GET POST))
      (user-error
       "Operation %s uses method %s, incompatible with native HTML forms"
       op-id method))
    (let* ((rb (webx-http-operation-request-body operation))
           (enctype (webx-http--select-form-enctype method rb op-id)))
      (list :operation-id op-id
            :action (webx-http-operation-url operation params)
            :method (downcase (symbol-name method))
            :enctype enctype))))

(provide 'webx-http)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-http.el ends here
