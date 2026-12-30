;;; webx-openapi.el --- Data-only OpenAPI 3.1.2 rendering and caching -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Generates deterministic OpenAPI 3.1.2 JSON documents directly from
;; registered `webx-route', `webx-http-operation', and `webx-app'
;; definitions.  Strictly data-only: emits no HTML, UI viewers, CSS, or
;; JavaScript assets.
;;
;; Caching uses a bounded in-memory table keyed by scope, mode,
;; strictness, servers, info fingerprint, and audience, invalidated by
;; `webx-apps-generation' changes, optional TTL, or explicit
;; `webx-openapi-invalidate'.  HTTP conditional delivery supports ETag
;; and RFC 9110 weak `If-None-Match' comparison (304 Not Modified).

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'webx)
(require 'webx-http)
(require 'webx-schema)

(declare-function webx-app-p "webx-apps" (object))
(declare-function webx-app-name "webx-apps" (app))
(declare-function webx-app-title "webx-apps" (app))
(declare-function webx-app-prefix "webx-apps" (app))
(declare-function webx-app-description "webx-apps" (app))
(declare-function webx-app-routes "webx-apps" (app))
(declare-function webx-app-enabled-p "webx-apps" (app))
(declare-function webx-app-openapi "webx-apps" (app))
(declare-function webx-apps-list "webx-apps" ())
(declare-function webx-apps-generation "webx-apps" ())
(declare-function webx-apps-attach-openapi "webx-apps" (name-or-app &optional path &rest options))

(defconst webx-openapi-version "3.1.2"
  "Target OpenAPI Specification version emitted by `webx-openapi'.")

(defconst webx-openapi--method-order
  '("get" "put" "post" "delete" "options" "head" "patch" "trace")
  "Canonical HTTP method ordering inside OpenAPI Path Item objects.")

(defcustom webx-openapi-cache-max-entries 64
  "Maximum number of cached OpenAPI JSON entries held in memory."
  :type 'natnum
  :group 'webx)

(defvar webx-openapi--cache (make-hash-table :test #'equal)
  "Bounded cache mapping scope keys to serialized OpenAPI entries.")

(defvar webx-openapi--cache-order nil
  "FIFO list of cache keys in `webx-openapi--cache' (oldest at tail).")

(defvar webx-openapi--local-generation 0
  "Fallback generation counter bumped by `webx-openapi-invalidate'.")

;;; Utilities

(defun webx-openapi--empty-object ()
  "Return a fresh empty string-keyed hash table for JSON `{}'."
  (make-hash-table :test #'equal))

(defun webx-openapi--generation ()
  "Return the current invalidation generation integer."
  (if (fboundp 'webx-apps-generation)
      (webx-apps-generation)
    webx-openapi--local-generation))

(defun webx-openapi--sorted-object (entries)
  "Build a string-keyed hash table inserting ENTRIES sorted by key."
  (let ((tbl (webx-openapi--empty-object)))
    (dolist (pair (seq-sort-by #'car #'string< entries))
      (setf (map-elt tbl (car pair)) (cdr pair)))
    tbl))

(defun webx-openapi--canonical-value (value)
  "Convert VALUE recursively to JSON-safe, key-sorted OpenAPI data.
Empty hash tables stay `{}`; empty vectors stay `[]'; plain nil in
object-value positions is converted to `:null' only where safe."
  (cond
   ((webx-schema--scalar-p value) value)
   ((null value) (webx-openapi--empty-object))
   ((vectorp value)
    (vconcat (seq-map #'webx-openapi--canonical-value value)))
   ((hash-table-p value)
    (let (entries)
      (map-do (lambda (k v)
                (push (cons (webx-schema--key-string k)
                            (webx-openapi--canonical-value v))
                      entries))
              value)
      (webx-openapi--sorted-object entries)))
   ((webx-schema--plist-p value)
    (let ((entries (seq-map (lambda (p)
                              (cons (car p)
                                    (webx-openapi--canonical-value (cdr p))))
                            (webx-schema--object-entries value))))
      (webx-openapi--sorted-object entries)))
   ((webx-schema--alist-p value)
    (let ((entries (seq-map (lambda (p)
                              (cons (car p)
                                    (webx-openapi--canonical-value (cdr p))))
                            (webx-schema--object-entries value))))
      (webx-openapi--sorted-object entries)))
   ((listp value)
    (vconcat (seq-map #'webx-openapi--canonical-value value)))
   ((symbolp value) (symbol-name value))
   (t (user-error "Unsupported value in OpenAPI document: %S" value))))

(defun webx-openapi--canonical-array (items)
  "Convert list or vector ITEMS into a canonical vector."
  (vconcat (seq-map #'webx-openapi--canonical-value items)))

(defun webx-openapi--path-to-openapi (pattern)
  "Convert route PATTERN to OpenAPI path template and path-param list.
Returns cons `(TEMPLATE . PARAM-NAMES)', or nil for wildcard patterns."
  (let ((segs (webx--parse-pattern pattern))
        (parts nil)
        (params nil)
        (wildcard nil))
    (dolist (seg segs)
      (pcase seg
        (`(rest . ,_) (setq wildcard t))
        (`(param . ,name)
         (push name params)
         (push (concat "{" name "}") parts))
        (_ (push seg parts))))
    (unless wildcard
      (cons (if parts (concat "/" (string-join (nreverse parts) "/")) "/")
            (nreverse params)))))

(defun webx-openapi--prefix-path (prefix path)
  "Join mount PREFIX and app-relative PATH with exactly one slash."
  (let ((p (string-remove-suffix "/" (or prefix "")))
        (r (if (string-prefix-p "/" (or path "/")) (or path "/") (concat "/" path))))
    (cond
     ((string-empty-p p) r)
     ((string= r "/") (concat p "/"))
     (t (concat p r)))))

(defun webx-openapi--derive-op-id (route method path-template)
  "Return a stable operationId string for ROUTE, METHOD, and PATH-TEMPLATE."
  (let* ((meta (webx-route-openapi route))
         (explicit (plist-get meta :operation-id))
         (name (webx-route-name route)))
    (cond
     ((stringp explicit) explicit)
     ((and explicit (symbolp explicit)) (symbol-name explicit))
     (name (symbol-name name))
     (t
      (let* ((slug (replace-regexp-in-string
                    "[^a-zA-Z0-9]+" "-"
                    (string-trim path-template "/+")))
             (clean (string-trim slug "-+")))
        (format "%s-%s"
                (downcase (symbol-name method))
                (if (string-empty-p clean) "root" clean)))))))

(defun webx-openapi--method-rank (method-str)
  "Return sort rank integer for lowercase METHOD-STR."
  (or (cl-position method-str webx-openapi--method-order :test #'string=)
      99))

(defun webx-openapi--normalize-param-obj (raw)
  "Normalize parameter plist or hash table RAW into an OpenAPI Parameter."
  (let ((tbl (webx-openapi--empty-object)))
    (cond
     ((webx-schema--object-p raw)
      (dolist (pair (webx-schema--object-entries raw))
        (let ((k (car pair))
              (v (cdr pair)))
          (cond
           ((string= k "schema")
            (setf (map-elt tbl "schema")
                  (webx-openapi--canonical-value (webx-schema-normalize v))))
           ((string= k "required")
            (setf (map-elt tbl "required")
                  (if (or (null v) (eq v :false)) :false t)))
           ((string= k "explode")
            (setf (map-elt tbl "explode")
                  (if (or (null v) (eq v :false)) :false t)))
           ((string= k "deprecated")
            (setf (map-elt tbl "deprecated")
                  (if (or (null v) (eq v :false)) :false t)))
           ((string= k "in")
            (setf (map-elt tbl "in") (webx-schema--key-string v)))
           ((string= k "default")
            (when (and (listp v) (plist-member v :present))
              (setf (map-elt tbl "default")
                    (webx-openapi--canonical-value (plist-get v :value)))))
           (t (setf (map-elt tbl k) (webx-openapi--canonical-value v)))))))
     (t (user-error "Invalid OpenAPI parameter descriptor: %S" raw)))
    tbl))

(defun webx-openapi--merge-path-params (explicit path-names)
  "Merge EXPLICIT parameter objects with required PATH-NAMES."
  (let ((result (seq-map #'webx-openapi--normalize-param-obj explicit)))
    (dolist (pname path-names)
      (let ((found (seq-find (lambda (p)
                               (and (equal (map-elt p "in") "path")
                                    (equal (map-elt p "name") pname)))
                             result)))
        (if found
            (setf (map-elt found "required") t)
          (let ((pobj (webx-openapi--empty-object))
                (schema (webx-openapi--empty-object)))
            (setf (map-elt schema "type") "string")
            (setf (map-elt pobj "name") pname)
            (setf (map-elt pobj "in") "path")
            (setf (map-elt pobj "required") t)
            (setf (map-elt pobj "schema") schema)
            (setq result (append result (list pobj)))))))
    (vconcat result)))

(defun webx-openapi--build-media-obj (spec)
  "Normalize one media-type SPEC into an OpenAPI Media Type object."
  (let ((mobj (webx-openapi--empty-object)))
    (when (and spec (webx-schema--object-p spec))
      (dolist (sp (webx-schema--object-entries spec))
        (pcase (car sp)
          ("codec" nil)
          ("schema"
           (when (cdr sp)
             (setf (map-elt mobj "schema")
                   (webx-openapi--canonical-value
                    (webx-schema-normalize (cdr sp))))))
          (sk
           (setf (map-elt mobj sk)
                 (webx-openapi--canonical-value (cdr sp)))))))
    mobj))

(defun webx-openapi--build-content-map (content-alist)
  "Normalize media-type CONTENT-ALIST into an OpenAPI Content object."
  (webx-openapi--sorted-object
   (seq-map (lambda (pair)
              (cons (webx-schema--key-string (car pair))
                    (webx-openapi--build-media-obj (cdr pair))))
            content-alist)))

(defun webx-openapi--build-header-obj (hspec)
  "Normalize one response header descriptor HSPEC into OpenAPI form."
  (let ((hobj (webx-openapi--empty-object)))
    (when (webx-schema--object-p hspec)
      (dolist (field (webx-schema--object-entries hspec))
        (pcase (car field)
          ("schema"
           (when (cdr field)
             (setf (map-elt hobj "schema")
                   (webx-openapi--canonical-value
                    (webx-schema-normalize (cdr field))))))
          ("required"
           (setf (map-elt hobj "required")
                 (if (or (null (cdr field)) (eq (cdr field) :false))
                     :false t)))
          (fk
           (setf (map-elt hobj fk)
                 (webx-openapi--canonical-value (cdr field)))))))
    hobj))

(defun webx-openapi--build-headers-map (headers)
  "Normalize response HEADERS alist into a sorted OpenAPI Headers object."
  (webx-openapi--sorted-object
   (seq-map (lambda (hp)
              (cons (car hp) (webx-openapi--build-header-obj (cdr hp))))
            (webx-schema--object-entries headers))))

(defun webx-openapi--build-response-obj (spec status)
  "Normalize response SPEC plist/hash-table for STATUS string."
  (let ((robj (webx-openapi--empty-object)))
    (setf (map-elt robj "description") (format "HTTP %s" status))
    (when (webx-schema--object-p spec)
      (dolist (pair (webx-schema--object-entries spec))
        (pcase (car pair)
          ("content"
           (when (cdr pair)
             (setf (map-elt robj "content")
                   (webx-openapi--build-content-map (cdr pair)))))
          ("headers"
           (when (cdr pair)
             (setf (map-elt robj "headers")
                   (webx-openapi--build-headers-map (cdr pair)))))
          (k
           (setf (map-elt robj k)
                 (webx-openapi--canonical-value (cdr pair)))))))
    robj))

(defun webx-openapi--build-responses-map (responses)
  "Normalize RESPONSES alist into a sorted OpenAPI Responses object."
  (let (entries)
    (dolist (pair responses)
      (let ((status (car pair)))
        (unless (and (stringp status)
                     (or (string= status "default")
                         (string-match-p "\\`[1-5][0-9][0-9]\\'" status)))
          (user-error "OpenAPI response status key must be a string code: %S"
                      status))
        (push (cons status (webx-openapi--build-response-obj (cdr pair) status))
              entries)))
    (webx-openapi--sorted-object entries)))

(defun webx-openapi--build-request-body (rb)
  "Normalize request-body plist RB into an OpenAPI Request Body object."
  (when rb
    (let ((out (webx-openapi--empty-object)))
      (when-let* ((desc (plist-get rb :description)))
        (setf (map-elt out "description") desc))
      (when (plist-member rb :required)
        (setf (map-elt out "required")
              (if (or (null (plist-get rb :required))
                      (eq (plist-get rb :required) :false))
                  :false t)))
      (when-let* ((content (plist-get rb :content)))
        (setf (map-elt out "content")
              (webx-openapi--build-content-map content)))
      out)))

(defun webx-openapi--build-operation-from-contract (op path-names app-prefix)
  "Project `webx-http-operation' OP into an OpenAPI Operation object."
  (let* ((obj (webx-openapi--empty-object))
         (op-id (webx-http-operation-id op))
         (qualified-id (if app-prefix (concat app-prefix "-" op-id) op-id)))
    (setf (map-elt obj "operationId") qualified-id)
    (when-let* ((s (webx-http-operation-summary op)))
      (setf (map-elt obj "summary") s))
    (when-let* ((d (webx-http-operation-description op)))
      (setf (map-elt obj "description") d))
    (when-let* ((tags (webx-http-operation-tags op)))
      (setf (map-elt obj "tags") (webx-openapi--canonical-array tags)))
    (when (webx-http-operation-deprecated op)
      (setf (map-elt obj "deprecated") t))
    (let ((params (webx-openapi--merge-path-params
                   (webx-http-operation-parameters op) path-names)))
      (when (> (length params) 0)
        (setf (map-elt obj "parameters") params)))
    (when-let* ((rb (webx-openapi--build-request-body
                     (webx-http-operation-request-body op))))
      (setf (map-elt obj "requestBody") rb))
    (setf (map-elt obj "responses")
          (webx-openapi--build-responses-map
           (webx-http-operation-effective-responses op)))
    (when-let* ((sec (webx-http-operation-security op)))
      (setf (map-elt obj "security") (webx-openapi--canonical-array sec)))
    (when (eq (webx-http-operation-coverage op) 'partial)
      (setf (map-elt obj "x-webx-undescribed") t))
    obj))

(defun webx-openapi--build-operation-from-meta
    (route method path-template path-names app-prefix)
  "Project ROUTE's `:openapi' metadata plist into an OpenAPI Operation."
  (let* ((meta (webx-route-openapi route))
         (undescribed (null meta))
         (obj (webx-openapi--empty-object))
         (raw-id (webx-openapi--derive-op-id route method path-template))
         (qualified-id (if app-prefix (concat app-prefix "-" raw-id) raw-id)))
    (setf (map-elt obj "operationId") qualified-id)
    (when-let* ((s (plist-get meta :summary)))
      (setf (map-elt obj "summary") s))
    (when-let* ((d (plist-get meta :description)))
      (setf (map-elt obj "description") d))
    (when-let* ((tags (plist-get meta :tags)))
      (setf (map-elt obj "tags") (webx-openapi--canonical-array tags)))
    (when (plist-member meta :deprecated)
      (setf (map-elt obj "deprecated")
            (if (or (null (plist-get meta :deprecated))
                    (eq (plist-get meta :deprecated) :false))
                :false t)))
    (let ((params (webx-openapi--merge-path-params
                   (plist-get meta :parameters) path-names)))
      (when (> (length params) 0)
        (setf (map-elt obj "parameters") params)))
    (when-let* ((rb (webx-openapi--build-request-body
                     (plist-get meta :request-body))))
      (setf (map-elt obj "requestBody") rb))
    (let ((responses (plist-get meta :responses)))
      (setf (map-elt obj "responses")
            (if responses
                (webx-openapi--build-responses-map responses)
              (webx-openapi--empty-object))))
    (when-let* ((sec (plist-get meta :security)))
      (setf (map-elt obj "security") (webx-openapi--canonical-array sec)))
    (when undescribed
      (setf (map-elt obj "x-webx-undescribed") t))
    (cons obj undescribed)))

(defun webx-openapi--qualify-schemas-and-refs (node app-name app-schema-names)
  "Rewrite local `$ref's in NODE matching APP-SCHEMA-NAMES with APP-NAME prefix."
  (if (not app-name)
      node
    (webx-schema-rewrite-refs
     node
     (lambda (name)
       (if (map-elt app-schema-names name)
           (concat app-name "." name)
         name)))))

(defun webx-openapi--collect-source-units (source opts)
  "Normalize SOURCE into unit plists `(:routes :prefix :app-name :schemas)'."
  (cond
   ((null source) nil)
   ((eq source 'apps)
    (unless (fboundp 'webx-apps-list)
      (user-error "webx-apps is not loaded"))
    (let ((excl-pred (plist-get opts :exclude-predicate))
          (units nil))
      (dolist (app (webx-apps-list))
        (let* ((oa (webx-app-openapi app))
               (eligible (and (webx-app-enabled-p app)
                              (or (plist-get oa :aggregate)
                                  (eq (plist-get oa :visibility) 'public))
                              (or (null excl-pred)
                                  (not (funcall excl-pred app))))))
          (when eligible
            (push (list :routes (webx-app-routes app)
                        :prefix (webx-app-prefix app)
                        :app-name (symbol-name (webx-app-name app))
                        :schemas (plist-get oa :schemas)
                        :security-schemes (plist-get oa :security-schemes))
                  units))))
      (nreverse units)))
   ((and (fboundp 'webx-app-p) (webx-app-p source))
    (let ((oa (webx-app-openapi source)))
      (list (list :routes (webx-app-routes source)
                  :prefix nil
                  :app-name nil
                  :schemas (plist-get oa :schemas)
                  :security-schemes (plist-get oa :security-schemes)))))
   ((and (listp source)
         (fboundp 'webx-app-p)
         (seq-every-p #'webx-app-p source))
    (seq-map (lambda (app)
               (let ((oa (webx-app-openapi app)))
                 (list :routes (webx-app-routes app)
                       :prefix (webx-app-prefix app)
                       :app-name (symbol-name (webx-app-name app))
                       :schemas (plist-get oa :schemas)
                       :security-schemes (plist-get oa :security-schemes))))
             source))
   ((listp source)
    (list (list :routes source :prefix nil :app-name nil :schemas nil)))
   (t (user-error "Unsupported OpenAPI source: %S" source))))

(defun webx-openapi--register-unit-schemas (unit global-schemas)
  "Collect UNIT schemas into GLOBAL-SCHEMAS and return local name table."
  (let ((app-name (plist-get unit :app-name))
        (local-names (make-hash-table :test #'equal))
        (raw-list nil))
    (when-let* ((s (plist-get unit :schemas)))
      (dolist (pair (webx-schema--object-entries s))
        (push (cons (car pair) (webx-schema-normalize (cdr pair))) raw-list)))
    (dolist (route (plist-get unit :routes))
      (when-let* ((op (webx-route-operation route))
                  (op-schemas (webx-http-operation-schemas op)))
        (map-do (lambda (k v) (push (cons k v) raw-list)) op-schemas))
      (when-let* ((meta (webx-route-openapi route))
                  (m-schemas (plist-get meta :schemas)))
        (dolist (pair (webx-schema--object-entries m-schemas))
          (push (cons (car pair) (webx-schema-normalize (cdr pair))) raw-list))))
    (dolist (pair raw-list)
      (setf (map-elt local-names (car pair)) t))
    (dolist (pair raw-list)
      (let ((qname (if app-name (concat app-name "." (car pair)) (car pair))))
        (setf (map-elt global-schemas qname)
              (webx-openapi--qualify-schemas-and-refs
               (cdr pair) app-name local-names))))
    local-names))

(defun webx-openapi--build-info (source opts)
  "Construct the deterministic OpenAPI `info' object."
  (let* ((raw-info (plist-get opts :info))
         (app-title (when (and (fboundp 'webx-app-p) (webx-app-p source))
                      (webx-app-title source)))
         (app-desc (when (and (fboundp 'webx-app-p) (webx-app-p source))
                     (webx-app-description source)))
         (title (or (plist-get opts :title)
                    (and raw-info (map-elt (webx-openapi--canonical-value raw-info) "title"))
                    app-title
                    "webx API"))
         (version (or (plist-get opts :version)
                      (and raw-info (map-elt (webx-openapi--canonical-value raw-info) "version"))
                      "0.1.0"))
         (desc (or (plist-get opts :description)
                   (and raw-info (map-elt (webx-openapi--canonical-value raw-info) "description"))
                   (and app-desc (not (string-empty-p app-desc)) app-desc)))
         (entries (list (cons "title" title) (cons "version" version))))
    (when desc
      (push (cons "description" desc) entries))
    (when raw-info
      (map-do (lambda (k v)
                (unless (assoc k entries)
                  (push (cons k v) entries)))
              (webx-openapi--canonical-value raw-info)))
    (webx-openapi--sorted-object entries)))

(defun webx-openapi--build-servers (source opts)
  "Construct optional OpenAPI `servers' vector from OPTS (never Host header)."
  (cond
   ((plist-get opts :servers)
    (webx-openapi--canonical-array (plist-get opts :servers)))
   ((plist-get opts :server-url)
    (let* ((base (string-remove-suffix "/" (plist-get opts :server-url)))
           (url (if (and (fboundp 'webx-app-p) (webx-app-p source))
                    (concat base (webx-app-prefix source))
                  base))
           (srv (webx-openapi--empty-object)))
      (setf (map-elt srv "url") url)
      (vector srv)))
   (t nil)))

;;; Document builder

(cl-defstruct (webx-openapi--state
               (:constructor webx-openapi--state-create))
  "Mutable projection state passed across routes in one build."
  (mode 'all)
  (strict-p nil)
  (schemas nil)
  (sec-schemes nil)
  (paths-map nil)
  (seen-op-ids nil)
  (seen-canon nil)
  (tag-set nil)
  (omitted nil)
  (excluded nil)
  (undescribed nil)
  (collisions nil))

(defun webx-openapi--project-method
    (state route method template path-names app-name local-names)
  "Project one METHOD of ROUTE at TEMPLATE into STATE."
  (let* ((op (webx-route-operation route))
         (meta (webx-route-openapi route))
         (m-str (downcase (symbol-name method)))
         (paths-map (webx-openapi--state-paths-map state))
         (path-item (or (map-elt paths-map template)
                        (let ((h (make-hash-table :test #'equal)))
                          (setf (map-elt paths-map template) h)
                          h))))
    (cl-block nil
      (let* ((canon-path (replace-regexp-in-string "{[^}]+}" "{}" template))
             (canon-key (format "%s %s" m-str canon-path))
             (seen-canon (webx-openapi--state-seen-canon state)))
        (when (or (map-elt path-item m-str)
                  (map-elt seen-canon canon-key))
          (when (webx-openapi--state-strict-p state)
            (user-error "Duplicate OpenAPI operation: %s %s"
                        (upcase m-str) template))
          (push (format "%s %s" (upcase m-str) template)
                (webx-openapi--state-collisions state))
          (cl-return nil))
        (setf (map-elt seen-canon canon-key) template))
      (let* ((is-undescribed (and (null op) (null meta)))
             (mode (webx-openapi--state-mode state)))
        (when (and is-undescribed (eq mode 'documented-only))
          (push (format "%s %s" (upcase m-str) template)
                (webx-openapi--state-omitted state))
          (cl-return nil))
        (when (and is-undescribed (webx-openapi--state-strict-p state))
          (user-error "Undescribed route in strict mode: %s %s"
                      (upcase m-str) template))
        (let* ((built (if op
                          (cons (webx-openapi--build-operation-from-contract
                                 op path-names app-name)
                                (eq (webx-http-operation-coverage op) 'partial))
                        (webx-openapi--build-operation-from-meta
                         route method template path-names app-name)))
               (op-obj (car built))
               (op-id (map-elt op-obj "operationId")))
          (when (map-elt (webx-openapi--state-seen-op-ids state) op-id)
            (if (webx-openapi--state-strict-p state)
                (user-error "Duplicate OpenAPI operationId: %s" op-id)
              (push (format "operationId:%s" op-id)
                    (webx-openapi--state-collisions state))))
          (setf (map-elt (webx-openapi--state-seen-op-ids state) op-id) t)
          (when (cdr built)
            (push (format "%s %s" (upcase m-str) template)
                  (webx-openapi--state-undescribed state)))
          (when-let* ((otags (map-elt op-obj "tags")))
            (seq-do (lambda (tg)
                      (setf (map-elt (webx-openapi--state-tag-set state) tg) t))
                    otags))
          (setf (map-elt path-item m-str)
                (webx-openapi--qualify-schemas-and-refs
                 op-obj app-name local-names)))))))

(defun webx-openapi--asset-route-p (route full-pattern)
  "Return non-nil when ROUTE or FULL-PATTERN is a static/asset route."
  (or (eq (webx-route-name route) 'webx-openapi-spec)
      (eq (webx-route-name route) 'webx-openapi-yaml-spec)
      (string-prefix-p "/_webx/assets/" full-pattern)
      (string-prefix-p "/static/" full-pattern)
      (null (webx-openapi--path-to-openapi full-pattern))))

(defun webx-openapi--html-only-responses-p (responses)
  "Return non-nil when RESPONSES declare only HTML media types."
  (let* ((media-types
          (thread-last responses
            (seq-mapcat (lambda (entry) (plist-get (cdr entry) :content)))
            (seq-map (lambda (centry)
                       (webx-http--normalize-media-type
                        (webx-schema--key-string (car centry)))))
            (delq nil))))
    (and media-types
         (seq-every-p (lambda (media)
                        (member media '("text/html" "application/xhtml+xml")))
                      media-types))))

(defun webx-openapi--html-route-p (route)
  "Return non-nil when ROUTE declares exclusively HTML responses."
  (let* ((op (webx-route-operation route))
         (meta (webx-route-openapi route))
         (responses (if op
                        (webx-http-operation-responses op)
                      (plist-get meta :responses))))
    (webx-openapi--html-only-responses-p responses)))

(defun webx-openapi--project-route (state route prefix app-name local-names)
  "Project ROUTE under PREFIX and APP-NAME into build STATE."
  (let* ((op (webx-route-operation route))
         (meta (webx-route-openapi route))
         (full-pattern (if prefix
                           (webx-openapi--prefix-path prefix (webx-route-pattern route))
                         (webx-route-pattern route)))
         (route-method (webx-route-method route))
         (is-excluded (or (plist-get meta :exclude)
                          (and op (eq (webx-http-operation-coverage op) 'excluded))
                          (webx-openapi--asset-route-p route full-pattern)
                          (webx-openapi--html-route-p route))))
    (when (and op (webx-http-operation-security-schemes op))
      (dolist (pair (webx-schema--object-entries
                     (webx-http-operation-security-schemes op)))
        (setf (map-elt (webx-openapi--state-sec-schemes state) (car pair))
              (webx-openapi--canonical-value (cdr pair)))))
    (cl-block nil
      (when is-excluded
        (push (format "%s %s" route-method full-pattern)
              (webx-openapi--state-excluded state))
        (cl-return nil))
      (let ((converted (webx-openapi--path-to-openapi full-pattern)))
        (unless converted
          (push (format "%s %s" route-method full-pattern)
                (webx-openapi--state-omitted state))
          (cl-return nil))
        (let ((methods (if (eq route-method t)
                           (or (plist-get meta :methods)
                               (and op (webx-http-operation-methods op)))
                         (list route-method))))
          (unless methods
            (when (webx-openapi--state-strict-p state)
              (user-error "Wildcard method route requires :methods: %s" full-pattern))
            (push (format "t %s" full-pattern)
                  (webx-openapi--state-omitted state))
            (cl-return nil))
          (dolist (m methods)
            (webx-openapi--project-method
             state route m (car converted) (cdr converted)
             app-name local-names)))))))

(defun webx-openapi--options-strict-p (options explicit-mode)
  "Return non-nil when OPTIONS and EXPLICIT-MODE request strict mode."
  (cond
   ((plist-member options :strict) (and (plist-get options :strict) t))
   ((null explicit-mode) t)
   (t (eq explicit-mode 'strict))))

(defun webx-openapi--resolve-mode (options)
  "Return cons `(MODE . STRICT-P)' for build/cache OPTIONS (defaults strict)."
  (let* ((explicit-mode (plist-get options :mode))
         (strict-p (webx-openapi--options-strict-p options explicit-mode))
         (mode (if strict-p 'strict (or explicit-mode 'all))))
    (cons mode strict-p)))

(defun webx-openapi--sorted-paths (paths-map)
  "Convert mutable PATHS-MAP into a key- and method-sorted hash table."
  (let (pentries)
    (map-do (lambda (template item)
              (when (> (hash-table-count item) 0)
                (let ((ordered (webx-openapi--empty-object))
                      (mentries nil))
                  (map-do (lambda (m op-obj) (push (cons m op-obj) mentries))
                          item)
                  (dolist (mp (seq-sort-by
                               (lambda (p) (webx-openapi--method-rank (car p)))
                               #'< mentries))
                    (setf (map-elt ordered (car mp)) (cdr mp)))
                  (push (cons template ordered) pentries))))
            paths-map)
    (webx-openapi--sorted-object pentries)))

(defun webx-openapi-build (source &rest options)
  "Build OpenAPI 3.1.2 document and diagnostics for SOURCE.
Defaults to `:mode strict': non-excluded API routes must provide
`:openapi' metadata or a `webx-http-operation' descriptor.  Asset and
HTML-only routes are automatically excluded from `paths'.
Returns plist `(:document HASH-TABLE :diagnostics PLIST)'.
Diagnostics contains `:omitted', `:excluded', `:undescribed', and
`:collisions'."
  (let* ((mode-pair (webx-openapi--resolve-mode options))
         (mode (car mode-pair))
         (strict-p (cdr mode-pair))
         (units (webx-openapi--collect-source-units source options))
         (state (webx-openapi--state-create
                 :mode mode
                 :strict-p strict-p
                 :schemas (webx-openapi--empty-object)
                 :sec-schemes (webx-openapi--empty-object)
                 :paths-map (make-hash-table :test #'equal)
                 :seen-op-ids (make-hash-table :test #'equal)
                 :seen-canon (make-hash-table :test #'equal)
                 :tag-set (make-hash-table :test #'equal)))
         (schemas (webx-openapi--state-schemas state))
         (sec-schemes (webx-openapi--state-sec-schemes state))
         (paths-map (webx-openapi--state-paths-map state))
         (tag-set (webx-openapi--state-tag-set state)))
    (when-let* ((extra-schemas (plist-get options :schemas)))
      (dolist (pair (webx-schema--object-entries extra-schemas))
        (setf (map-elt schemas (car pair))
              (webx-schema-normalize (cdr pair)))))
    (when-let* ((extra-sec (plist-get options :security-schemes)))
      (dolist (pair (webx-schema--object-entries extra-sec))
        (setf (map-elt sec-schemes (car pair))
              (webx-openapi--canonical-value (cdr pair)))))
    (dolist (unit units)
      (let* ((app-name (plist-get unit :app-name))
             (prefix (plist-get unit :prefix))
             (local-names (webx-openapi--register-unit-schemas unit schemas)))
        (when-let* ((unit-sec (plist-get unit :security-schemes)))
          (dolist (pair (webx-schema--object-entries unit-sec))
            (setf (map-elt sec-schemes (car pair))
                  (webx-openapi--canonical-value (cdr pair)))))
        (dolist (route (plist-get unit :routes))
          (webx-openapi--project-route state route prefix app-name local-names))))
    (when strict-p
      (map-do (lambda (_k s) (webx-schema-check-refs s schemas)) schemas)
      (map-do (lambda (_p item)
                (map-do (lambda (_m op-obj)
                          (webx-schema-check-refs op-obj schemas))
                        item))
              paths-map))
    (let* ((sorted-paths (webx-openapi--sorted-paths paths-map))
           (doc (webx-openapi--empty-object))
           (diags (list :omitted (nreverse (webx-openapi--state-omitted state))
                        :excluded (nreverse (webx-openapi--state-excluded state))
                        :undescribed (nreverse (webx-openapi--state-undescribed state))
                        :collisions (nreverse (webx-openapi--state-collisions state))))
           (partial-p (or (plist-get diags :omitted)
                          (plist-get diags :undescribed)
                          (plist-get diags :collisions))))
      (setf (map-elt doc "openapi") webx-openapi-version)
      (setf (map-elt doc "info") (webx-openapi--build-info source options))
      (when-let* ((servers (webx-openapi--build-servers source options)))
        (setf (map-elt doc "servers") servers))
      (when (> (hash-table-count tag-set) 0)
        (setf (map-elt doc "tags")
              (vconcat (seq-map (lambda (name)
                                  (let ((to (webx-openapi--empty-object)))
                                    (setf (map-elt to "name") name)
                                    to))
                                (sort (map-keys tag-set) #'string<)))))
      (setf (map-elt doc "paths") sorted-paths)
      (when (or (> (hash-table-count schemas) 0)
                (> (hash-table-count sec-schemes) 0))
        (let ((comps (webx-openapi--empty-object)))
          (when (> (hash-table-count schemas) 0)
            (let (sentries)
              (map-do (lambda (k v) (push (cons k v) sentries)) schemas)
              (setf (map-elt comps "schemas")
                    (webx-openapi--sorted-object sentries))))
          (when (> (hash-table-count sec-schemes) 0)
            (let (secentries)
              (map-do (lambda (k v) (push (cons k v) secentries)) sec-schemes)
              (setf (map-elt comps "securitySchemes")
                    (webx-openapi--sorted-object secentries))))
          (setf (map-elt doc "components") comps)))
      (when partial-p
        (setf (map-elt doc "x-webx-partial") t)
        (let ((dobj (webx-openapi--empty-object)))
          (setf (map-elt dobj "omittedCount") (length (plist-get diags :omitted)))
          (setf (map-elt dobj "excludedCount") (length (plist-get diags :excluded)))
          (setf (map-elt dobj "undescribedCount") (length (plist-get diags :undescribed)))
          (setf (map-elt dobj "collisionCount") (length (plist-get diags :collisions)))
          (when (plist-get options :include-diagnostics)
            (setf (map-elt dobj "omitted") (vconcat (plist-get diags :omitted)))
            (setf (map-elt dobj "excluded") (vconcat (plist-get diags :excluded)))
            (setf (map-elt dobj "undescribed") (vconcat (plist-get diags :undescribed)))
            (setf (map-elt dobj "collisions") (vconcat (plist-get diags :collisions))))
          (setf (map-elt doc "x-webx-diagnostics") dobj)))
      (list :document doc :diagnostics diags))))

(defun webx-openapi-document (source &rest options)
  "Return the deterministic OpenAPI 3.1.2 document hash table for SOURCE."
  (plist-get (apply #'webx-openapi-build source options) :document))

;;; Deterministic YAML serialization (stdlib-only)

(defconst webx-openapi--yaml-reserved-scalars
  '("true" "false" "null" "yes" "no" "on" "off" "~")
  "Case-insensitive scalar tokens requiring quotes when emitted as strings.")

(defun webx-openapi--yaml-needs-quotes-p (str)
  "Return non-nil when YAML string STR must be quoted to stay a string."
  (or (string-empty-p str)
      (member (downcase str) webx-openapi--yaml-reserved-scalars)
      (string-match-p
       "\\`[-?:,\\[\\]{}#&*!|>'\"%@`[:space:]]\\|[:#][[:space:]]\\|[:#]\\'\\|[\n\r\t]\\|[[:space:]]\\'\\|\\`-?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:[eE][+-]?[0-9]+\\)?\\'"
       str)))

(defun webx-openapi--yaml-scalar (value)
  "Serialize scalar VALUE as a YAML token."
  (cond
   ((eq value :null) "null")
   ((eq value t) "true")
   ((eq value :false) "false")
   ((numberp value) (number-to-string value))
   ((stringp value)
    (if (webx-openapi--yaml-needs-quotes-p value)
        (json-serialize value)
      value))
   (t (json-serialize (format "%s" value)))))

(defun webx-openapi--yaml-key (key)
  "Serialize YAML mapping KEY string."
  (if (webx-openapi--yaml-needs-quotes-p key)
      (json-serialize key)
    key))

(defun webx-openapi--yaml-lines (value indent)
  "Serialize canonical OpenAPI VALUE to a YAML string indented by INDENT."
  (let ((pad (make-string indent ?\s)))
    (cond
     ((hash-table-p value)
      (if (zerop (hash-table-count value))
          "{}"
        (let (entries)
          (map-do (lambda (k v) (push (cons k v) entries)) value)
          (mapconcat
           (lambda (pair)
             (let ((k (webx-openapi--yaml-key (car pair)))
                   (v (cdr pair)))
               (cond
                ((and (hash-table-p v) (> (hash-table-count v) 0))
                 (format "%s%s:\n%s" pad k
                         (webx-openapi--yaml-lines v (+ indent 2))))
                ((and (vectorp v) (> (length v) 0))
                 (format "%s%s:\n%s" pad k
                         (webx-openapi--yaml-lines v (+ indent 2))))
                ((hash-table-p v) (format "%s%s: {}" pad k))
                ((vectorp v) (format "%s%s: []" pad k))
                (t (format "%s%s: %s" pad k
                           (webx-openapi--yaml-scalar v))))))
           (seq-sort-by #'car #'string< entries)
           "\n"))))
     ((vectorp value)
      (if (zerop (length value))
          "[]"
        (mapconcat
         (lambda (el)
           (cond
            ((and (hash-table-p el) (> (hash-table-count el) 0))
             (let ((inner (webx-openapi--yaml-lines el (+ indent 2))))
               (concat pad "- " (substring inner (+ indent 2)))))
            ((and (vectorp el) (> (length el) 0))
             (format "%s-\n%s" pad (webx-openapi--yaml-lines el (+ indent 2))))
            ((hash-table-p el) (format "%s- {}" pad))
            ((vectorp el) (format "%s- []" pad))
            (t (format "%s- %s" pad (webx-openapi--yaml-scalar el)))))
         (append value nil)
         "\n")))
     (t (concat pad (webx-openapi--yaml-scalar value))))))

(defun webx-openapi--to-yaml (doc)
  "Serialize canonical OpenAPI document hash table DOC as deterministic YAML."
  (concat (webx-openapi--yaml-lines doc 0) "\n"))

;;; Caching & serialization

(defun webx-openapi-invalidate (&optional scope)
  "Invalidate cached OpenAPI documents for SCOPE, or clear the entire cache."
  (cl-incf webx-openapi--local-generation)
  (if (null scope)
      (progn
        (clrhash webx-openapi--cache)
        (setq webx-openapi--cache-order nil))
    (let (drop)
      (map-do (lambda (k _v)
                (when (equal (car k) scope)
                  (push k drop)))
              webx-openapi--cache)
      (dolist (k drop)
        (map-delete webx-openapi--cache k)
        (setq webx-openapi--cache-order
              (delq k webx-openapi--cache-order))))))

(defun webx-openapi--cache-scope (source opts)
  "Return the cache scope identifier for SOURCE and OPTS."
  (or (plist-get opts :scope)
      (cond
       ((eq source 'apps) 'apps)
       ((and (fboundp 'webx-app-p) (webx-app-p source)) (webx-app-name source))
       (t :ad-hoc))))

(defun webx-openapi--cache-key (source opts fmt)
  "Compute deterministic cache key for SOURCE, OPTS, and format FMT."
  (let* ((mode-pair (webx-openapi--resolve-mode opts))
         (mode (car mode-pair))
         (strict-p (cdr mode-pair))
         (scope (webx-openapi--cache-scope source opts))
         (servers (webx-openapi--build-servers source opts))
         (info (webx-openapi--build-info source opts))
         (audience (or (plist-get opts :audience)
                       (plist-get opts :visibility)
                       'private)))
    (list scope mode strict-p fmt
          (and servers (webx-schema-encode servers))
          (webx-schema-encode info)
          audience)))

(defun webx-openapi--cache-store (key entry)
  "Store ENTRY under KEY in `webx-openapi--cache', enforcing size cap."
  (setq webx-openapi--cache-order
        (cons key (delete key webx-openapi--cache-order)))
  (setf (map-elt webx-openapi--cache key) entry)
  (while (> (hash-table-count webx-openapi--cache)
            (max 1 webx-openapi-cache-max-entries))
    (let ((oldest (car (last webx-openapi--cache-order))))
      (setq webx-openapi--cache-order (butlast webx-openapi--cache-order))
      (when oldest (map-delete webx-openapi--cache oldest)))))

(defun webx-openapi--render-cached (source options fmt)
  "Return cached serialized OpenAPI document in format FMT (`json' or `yaml')."
  (let* ((use-cache (if (plist-member options :cache)
                        (plist-get options :cache)
                      t))
         (ttl (plist-get options :ttl))
         (gen (webx-openapi--generation))
         (now (float-time))
         (key (when use-cache (webx-openapi--cache-key source options fmt)))
         (cached (when (and use-cache (not (eq (car key) :ad-hoc)))
                   (map-elt webx-openapi--cache key))))
    (if (and cached
             (= (plist-get cached :generation) gen)
             (or (null ttl)
                 (< (- now (plist-get cached :created-at)) ttl)))
        (list :bytes (plist-get cached :bytes)
              :etag (plist-get cached :etag)
              :diagnostics (plist-get cached :diagnostics)
              :cache-hit t)
      (let* ((built (apply #'webx-openapi-build source options))
             (doc (plist-get built :document))
             (diags (plist-get built :diagnostics))
             (text (if (eq fmt 'yaml)
                       (webx-openapi--to-yaml doc)
                     (webx-schema-encode doc)))
             (bytes (encode-coding-string text 'utf-8))
             (etag (format "\"%s\"" (substring (secure-hash 'sha256 bytes) 0 32)))
             (entry (list :generation gen
                          :created-at now
                          :bytes bytes
                          :etag etag
                          :diagnostics diags)))
        (when (and use-cache (not (eq (car key) :ad-hoc)))
          (webx-openapi--cache-store key entry))
        (list :bytes bytes
              :etag etag
              :diagnostics diags
              :cache-hit nil)))))

(defun webx-openapi-json (source &rest options)
  "Return cached serialized OpenAPI 3.1.2 JSON and ETag for SOURCE.
Returns plist with keys `:json', `:etag', `:diagnostics', `:cache-hit'."
  (let ((res (webx-openapi--render-cached source options 'json)))
    (list :json (plist-get res :bytes)
          :etag (plist-get res :etag)
          :diagnostics (plist-get res :diagnostics)
          :cache-hit (plist-get res :cache-hit))))

(defun webx-openapi-yaml (source &rest options)
  "Return cached serialized OpenAPI 3.1.2 YAML and ETag for SOURCE.
Returns plist with keys `:yaml', `:etag', `:diagnostics', `:cache-hit'."
  (let ((res (webx-openapi--render-cached source options 'yaml)))
    (list :yaml (plist-get res :bytes)
          :etag (plist-get res :etag)
          :diagnostics (plist-get res :diagnostics)
          :cache-hit (plist-get res :cache-hit))))

;;; HTTP conditional handler, route helpers & static export

(defun webx-openapi--strip-weak-etag (tag)
  "Strip optional weak prefix `W/' and whitespace from ETag TAG."
  (let ((trimmed (string-trim (or tag ""))))
    (if (string-prefix-p "W/" trimmed)
        (string-trim (substring trimmed 2))
      trimmed)))

(defun webx-openapi--etag-matches-p (if-none-match etag)
  "Return non-nil when IF-NONE-MATCH header matches ETAG (RFC 9110 weak)."
  (when (and (stringp if-none-match) (not (string-empty-p if-none-match)))
    (let ((target (webx-openapi--strip-weak-etag etag))
          (candidates (split-string if-none-match "," t)))
      (seq-some (lambda (cand)
                  (let ((clean (webx-openapi--strip-weak-etag cand)))
                    (or (string= clean "*")
                        (string= clean target))))
                candidates))))

(defun webx-openapi--request-format (request default-fmt)
  "Determine response format (`json' or `yaml') for REQUEST."
  (let ((path (downcase (or (webx-request-path request) "")))
        (accept (downcase (or (webx-request-header request "Accept") ""))))
    (cond
     ((or (string-suffix-p ".yaml" path) (string-suffix-p ".yml" path)) 'yaml)
     ((eq default-fmt 'yaml) 'yaml)
     ((and (eq default-fmt 'auto)
           (or (string-search "application/yaml" accept)
               (string-search "text/yaml" accept)))
      'yaml)
     (t 'json))))

(defun webx-openapi-handler (source &rest options)
  "Return an HTTP handler serving cached OpenAPI 3.1.2 JSON or YAML.
Runs optional `:authorize' before reading cache or `If-None-Match'.
Supports `:format' (`json', `yaml', or `auto')."
  (let* ((auth-fn (plist-get options :authorize))
         (default-fmt (or (plist-get options :format) 'json))
         (custom-media (plist-get options :media-type))
         (public-p (and (eq (plist-get options :visibility) 'public)
                        (null auth-fn)))
         (cache-ctrl (or (plist-get options :cache-control)
                         (if public-p
                             "public, max-age=60"
                           "private, no-cache"))))
    (lambda (request)
      (if (and auth-fn (not (funcall auth-fn request)))
          (webx-error 403 "Forbidden")
        (let* ((fmt (webx-openapi--request-format request default-fmt))
               (media (or custom-media
                          (if (eq fmt 'yaml)
                              "application/yaml; charset=utf-8"
                            "application/json")))
               (result (webx-openapi--render-cached source options fmt))
               (etag (plist-get result :etag))
               (inm (webx-request-header request "If-None-Match")))
          (if (webx-openapi--etag-matches-p inm etag)
              (webx-response-create
               :status 304
               :headers (list (cons "ETag" etag)
                              (cons "Cache-Control" cache-ctrl))
               :body "")
            (webx-response-create
             :status 200
             :headers (list (cons "Content-Type" media)
                            (cons "ETag" etag)
                            (cons "Cache-Control" cache-ctrl))
             :body (plist-get result :bytes))))))))

(defun webx-openapi--route-format-options (path options)
  "Return OPTIONS copy with `:format' inferred from PATH when absent."
  (if (plist-member options :format)
      options
    (let ((lower (downcase path)))
      (plist-put (copy-sequence options) :format
                 (if (or (string-suffix-p ".yaml" lower)
                         (string-suffix-p ".yml" lower))
                     'yaml
                   'json)))))

(defun webx-openapi-route (path source &rest options)
  "Return a `webx-route' serving OpenAPI 3.1.2 JSON or YAML at PATH.
Infers YAML format when PATH ends in `.yaml' or `.yml' unless `:format'
is specified.  Marks the route `:exclude t' so it never documents itself."
  (let* ((opts (webx-openapi--route-format-options path options))
         (rname (if (eq (plist-get opts :format) 'yaml)
                    'webx-openapi-yaml-spec
                  'webx-openapi-spec)))
    (webx-route 'GET path (apply #'webx-openapi-handler source opts)
                rname '(:exclude t))))

(defun webx-openapi--sibling-yaml-path (path)
  "Return sibling `.yaml' path for `.json' PATH, or nil."
  (when (string-suffix-p ".json" path)
    (concat (string-remove-suffix ".json" path) ".yaml")))

(defun webx-openapi-attach (target &optional path &rest options)
  "Attach OpenAPI JSON (and sibling YAML) route(s) to TARGET at PATH.
TARGET is a `webx-app', an app name symbol, or a list of `webx-route'
objects.  PATH defaults to \"/openapi.json\".  Skips adding if a route
already matches PATH.  Returns the updated app or route list."
  (let ((spec-path (or path "/openapi.json")))
    (cond
     ((or (symbolp target) (and (fboundp 'webx-app-p) (webx-app-p target)))
      (unless (fboundp 'webx-apps-attach-openapi)
        (user-error "webx-apps is not loaded"))
      (apply #'webx-apps-attach-openapi target spec-path options))
     ((listp target)
      (let* ((routes (copy-sequence target))
             (has-path (lambda (p)
                         (seq-some (lambda (r) (string= (webx-route-pattern r) p))
                                   routes)))
             (yaml-path (webx-openapi--sibling-yaml-path spec-path)))
        (unless (funcall has-path spec-path)
          (setq routes (append routes
                               (list (apply #'webx-openapi-route
                                            spec-path target options)))))
        (when (and yaml-path (not (funcall has-path yaml-path)))
          (setq routes (append routes
                               (list (apply #'webx-openapi-route
                                            yaml-path target options)))))
        routes))
     (t (user-error "Unsupported target for webx-openapi-attach: %S" target)))))

(defun webx-openapi-export (file source &rest options)
  "Write deterministic OpenAPI 3.1.2 JSON or YAML for SOURCE to FILE.
Infers YAML when FILE ends in `.yaml' or `.yml' unless `:format' is set.
Writes atomically via a temporary sibling file and returns FILE's path."
  (unless (and (stringp file) (not (string-empty-p (string-trim file))))
    (user-error "Export file path must be a non-empty string"))
  (let* ((dest (expand-file-name file))
         (lower (downcase dest))
         (fmt (or (plist-get options :format)
                  (if (or (string-suffix-p ".yaml" lower)
                          (string-suffix-p ".yml" lower))
                      'yaml
                    'json)))
         (dir (file-name-directory dest))
         (tmp (make-temp-file (expand-file-name ".webx-openapi-" dir)))
         (bytes (plist-get (webx-openapi--render-cached
                            source (plist-put (copy-sequence options) :cache nil)
                            fmt)
                           :bytes)))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (with-temp-file tmp
              (set-buffer-multibyte nil)
              (insert bytes)))
          (rename-file tmp dest t)
          dest)
      (when (file-exists-p tmp)
        (ignore-errors (delete-file tmp))))))

(provide 'webx-openapi)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-openapi.el ends here
