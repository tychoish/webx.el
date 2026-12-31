;;; test-webx-test-browser.el --- Tests for webx-test-browser -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Tests for on-demand shim compilation, node:* import rewriting, token
;; authentication, path traversal guards, real Chromium execution of
;; `webx.el' frontend suites, assert/test shim edge cases, and failure
;; modes (assertion failure, rejected async test, import error, empty
;; manifest, timeout cleanup).

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'json)
(require 'url)
(require 'webx-build)
(require 'webx-server)
(require 'webx-test-browser)

(defconst test-wtb--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "Root directory of the `webx.el' repository.")

(defun test-wtb--count-lines (file)
  "Return the number of newline-separated lines in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (count-lines (point-min) (point-max))))

(defun test-wtb--chrome-available-p ()
  "Return non-nil when a Chromium executable is available."
  (condition-case nil
      (webx-test-browser--find-chrome)
    (user-error nil)))

(defun test-wtb--http (method url &optional headers body)
  "Perform a synchronous HTTP request and return (STATUS . BODY)."
  (let* ((url-request-method method)
         (url-show-status nil)
         (url-request-extra-headers headers)
         (url-request-data (when body (encode-coding-string body 'utf-8)))
         (buf (url-retrieve-synchronously url t t 5)))
    (should buf)
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (let ((status (when (looking-at "HTTP/[0-9.]+ \\([0-9]+\\)")
                          (string-to-number (match-string 1)))))
            (re-search-forward "\r?\n\r?\n" nil 'move)
            (cons status (buffer-substring-no-properties (point) (point-max)))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun test-wtb--write-fixture-project (dir files)
  "Write FILES alist of (REL-PATH . CONTENT) under DIR."
  (dolist (entry files)
    (let ((path (expand-file-name (car entry) dir)))
      (make-directory (file-name-directory path) t)
      (with-temp-file path
        (insert (cdr entry))))))

(defun test-wtb--with-shims (fn)
  "Compile browser test shims into a temp dir and call FN with the dir."
  (let ((shim-dir (make-temp-file "webx-test-shims-ert-" t)))
    (unwind-protect
        (progn
          (webx-build-browser-test-shims shim-dir)
          (funcall fn shim-dir))
      (webx-test-browser--remove-dir shim-dir))))

(defun test-wtb--run-fixture-mjs (modules fixture-dir &optional timeout)
  "Run MODULES from FIXTURE-DIR in Chromium and return the session outcome."
  (let ((stage-dir (make-temp-file "webx-test-fixture-stage-" t))
        (chrome (webx-test-browser--find-chrome))
        (token (webx-test-browser--generate-token)))
    (unwind-protect
        (progn
          (webx-build--copy-and-rewrite-tree fixture-dir stage-dir)
          (test-wtb--with-shims
           (lambda (shim-dir)
             (webx-test-browser--run-session
              (list :token token
                    :modules modules
                    :shim-dir shim-dir
                    :dist-dir nil
                    :test-dist-dir nil
                    :test-mjs-dir stage-dir)
              (or timeout 15)
              chrome))))
      (webx-test-browser--remove-dir stage-dir))))

(ert-deftest webx-test-browser-rewrite-preserves-lines-and-source ()
  (let* ((tmp (make-temp-file "webx-rewrite-" t))
         (src (expand-file-name "src" tmp))
         (dst (expand-file-name "dst" tmp))
         (src-file (expand-file-name "a.test.mjs" src))
         (src-rt (expand-file-name "runtime/rt.mjs" src))
         (original (concat "import assert from \"node:assert/strict\";\n"
                           "import { describe, test } from 'node:test';\n"
                           "import { eq } from \"webx:test-helper\";\n"
                           "const literal = \"node:test\";\n"
                           "export const ok = () => assert.ok(literal);\n")))
    (unwind-protect
        (progn
          (make-directory (file-name-directory src-rt) t)
          (with-temp-file src-file (insert original))
          (with-temp-file src-rt (insert "import \"node:test\";\n"))
          (webx-build--copy-and-rewrite-tree src dst '("runtime"))
          (let ((dst-file (expand-file-name "a.test.mjs" dst))
                (dst-rt (expand-file-name "runtime/rt.mjs" dst)))
            (should (= (test-wtb--count-lines dst-file)
                       (test-wtb--count-lines src-file)))
            (with-temp-buffer
              (insert-file-contents src-file)
              (should (string= (buffer-string) original)))
            (with-temp-buffer
              (insert-file-contents dst-file)
              (let ((text (buffer-string)))
                (should (string-match-p "\"/__webx_test/assert-shim\\.mjs\"" text))
                (should (string-match-p "'/__webx_test/test-shim\\.mjs'" text))
                (should (string-match-p "\"/__webx_test/assert-helpers\\.mjs\"" text))
                (should (string-match-p "const literal = \"node:test\";" text))))
            (with-temp-buffer
              (insert-file-contents dst-rt)
              (should (string-match-p "import \"node:test\";" (buffer-string))))))
      (delete-directory tmp t))))

(ert-deftest webx-test-browser-token-and-traversal-guards ()
  (let* ((tmp (make-temp-file "webx-guard-" t))
         (shim-dir (expand-file-name "shims" tmp))
         (secret (expand-file-name "secret.txt" tmp))
         (done-called nil)
         (server nil))
    (unwind-protect
        (progn
          (make-directory shim-dir t)
          (with-temp-file (expand-file-name "ok.mjs" shim-dir)
            (insert "export const ok = true;\n"))
          (with-temp-file secret
            (insert "TOP-SECRET\n"))
          (make-symbolic-link secret (expand-file-name "escape.mjs" shim-dir))
          (setq server
                (webx-server-start
                 :host "127.0.0.1"
                 :port 0
                 :routes (webx-test-browser--make-routes
                          (list :token "secret-token"
                                :modules '("/test/frontend/a.test.mjs")
                                :shim-dir shim-dir
                                :on-done (lambda (_d) (setq done-called t))
                                :on-error #'ignore))))
          (let ((base (format "http://127.0.0.1:%d" (webx-server-port server))))
            ;; Missing token -> 403
            (should (= 403 (car (test-wtb--http
                                 "POST" (concat base "/__webx_test/done")
                                 '(("Content-Type" . "application/json"))
                                 "{\"ok\":true}"))))
            ;; Wrong token -> 403
            (should (= 403 (car (test-wtb--http
                                 "POST" (concat base "/__webx_test/error")
                                 '(("Content-Type" . "application/json")
                                   ("X-Webx-Test-Token" . "wrong"))
                                 "{\"message\":\"boom\"}"))))
            (should-not done-called)
            ;; Invalid JSON with valid token -> 400
            (should (= 400 (car (test-wtb--http
                                 "POST" (concat base "/__webx_test/done")
                                 '(("Content-Type" . "application/json")
                                   ("X-Webx-Test-Token" . "secret-token"))
                                 "{bad"))))
            ;; Valid token + JSON -> 200
            (should (= 200 (car (test-wtb--http
                                 "POST" (concat base "/__webx_test/done")
                                 '(("Content-Type" . "application/json")
                                   ("X-Webx-Test-Token" . "secret-token"))
                                 "{\"ok\":true,\"total\":1}"))))
            (should done-called)
            ;; Traversal and symlink escape rejected
            (should (memq (car (test-wtb--http
                                "GET" (concat base "/__webx_test/../secret.txt")))
                          '(403 404)))
            (should (memq (car (test-wtb--http
                                "GET" (concat base "/__webx_test/escape.mjs")))
                          '(403 404)))
            ;; Valid static file served as text/javascript
            (let ((ok-resp (test-wtb--http "GET" (concat base "/__webx_test/ok.mjs"))))
              (should (= 200 (car ok-resp)))
              (should (string-match-p "export const ok = true;" (cdr ok-resp))))))
      (when server (webx-server-stop server))
      (delete-directory tmp t))))

(ert-deftest webx-test-browser-shims-edge-cases-in-chromium ()
  (skip-unless (test-wtb--chrome-available-p))
  (let ((dir (make-temp-file "webx-shim-edges-" t)))
    (unwind-protect
        (progn
          (test-wtb--write-fixture-project
           dir
           '(("edges.test.mjs" . "
import assert from \"node:assert/strict\";
import { describe, test, beforeEach, afterEach } from \"node:test\";

describe(\"assert-shim\", () => {
  test(\"strictEqual uses Object.is semantics\", () => {
    assert.strictEqual(NaN, NaN);
    assert.throws(() => assert.strictEqual(-0, +0), /strictEqual/);
    assert.notStrictEqual(-0, +0);
    assert.throws(() => assert.notStrictEqual(1, 1));
  });

  test(\"deepStrictEqual handles nested collections and cycles\", () => {
    assert.deepStrictEqual({ a: [1, { b: new Date(0) }], r: /abc/gi },
                           { a: [1, { b: new Date(0) }], r: /abc/gi });
    assert.deepStrictEqual(new Set([{ k: 1 }, 2]), new Set([2, { k: 1 }]));
    assert.deepStrictEqual(new Map([[\"x\", [1, 2]]]), new Map([[\"x\", [1, 2]]]));
    const c1 = { name: \"loop\" }; c1.self = c1;
    const c2 = { name: \"loop\" }; c2.self = c2;
    assert.deepStrictEqual(c1, c2);
    assert.throws(() => assert.deepStrictEqual([1], [2]));
  });

  test(\"rejects matches async errors\", async () => {
    await assert.rejects(async () => { throw new Error(\"boom 42\"); }, /boom 42/);
    await assert.rejects(async () => {
      await assert.rejects(async () => \"ok\");
    }, /Missing expected rejection/);
  });
});

const order = [];
describe(\"outer\", () => {
  beforeEach(() => order.push(\"b-outer\"));
  afterEach(() => order.push(\"a-outer\"));
  describe(\"inner\", () => {
    beforeEach(() => order.push(\"b-inner\"));
    afterEach(() => order.push(\"a-inner\"));
    test(\"runs hooks in order\", () => {
      order.push(\"body\");
    });
    test(\"unwinds afterEach after previous test\", () => {
      assert.deepStrictEqual(order, [\"b-outer\", \"b-inner\", \"body\", \"a-inner\", \"a-outer\", \"b-outer\", \"b-inner\"]);
    });
  });
});
")))
          (let* ((outcome (test-wtb--run-fixture-mjs
                           '("/test/frontend/edges.test.mjs") dir))
                 (payload (plist-get outcome :payload)))
            (should (eq (plist-get outcome :status) 'done))
            (unless (eq (plist-get payload :ok) t)
              (ert-fail (webx-test-browser--format-report payload)))
            (should (= (plist-get payload :passed) 5))
            (should (= (plist-get payload :failed) 0))))
      (delete-directory dir t))))

(ert-deftest webx-test-browser-failure-modes-in-chromium ()
  (skip-unless (test-wtb--chrome-available-p))
  ;; 1. Assertion failure + rejected async test
  (let ((dir (make-temp-file "webx-fail-assert-" t)))
    (unwind-protect
        (progn
          (test-wtb--write-fixture-project
           dir
           '(("fail.test.mjs" . "
import assert from \"node:assert/strict\";
import { test } from \"node:test\";
test(\"bad assert\", () => { assert.strictEqual(1, 2); });
test(\"bad async\", async () => { throw new Error(\"async boom\"); });
")))
          (let* ((outcome (test-wtb--run-fixture-mjs
                           '("/test/frontend/fail.test.mjs") dir))
                 (payload (plist-get outcome :payload)))
            (should (eq (plist-get outcome :status) 'done))
            (should (eq (plist-get payload :ok) :json-false))
            (should (= (plist-get payload :failed) 2))))
      (delete-directory dir t)))
  ;; 2. Top-level dynamic import error
  (let ((dir (make-temp-file "webx-fail-import-" t)))
    (unwind-protect
        (progn
          (test-wtb--write-fixture-project
           dir
           '(("bad.test.mjs" . "import \"/does-not-exist.mjs\";\n")))
          (let* ((outcome (test-wtb--run-fixture-mjs
                           '("/test/frontend/bad.test.mjs") dir))
                 (payload (plist-get outcome :payload)))
            (should (eq (plist-get outcome :status) 'error))
            (should (equal (plist-get payload :phase) "import"))))
      (delete-directory dir t)))
  ;; 3. Empty manifest
  (let ((dir (make-temp-file "webx-fail-empty-" t)))
    (unwind-protect
        (progn
          (make-directory dir t)
          (let* ((outcome (test-wtb--run-fixture-mjs nil dir))
                 (payload (plist-get outcome :payload)))
            (should (eq (plist-get outcome :status) 'error))
            (should (equal (plist-get payload :phase) "manifest"))))
      (delete-directory dir t)))
  ;; 4. Timeout cleanup
  (let ((dir (make-temp-file "webx-fail-timeout-" t)))
    (unwind-protect
        (progn
          (test-wtb--write-fixture-project
           dir
           '(("hang.test.mjs" . "
import { test } from \"node:test\";
test(\"never resolves\", () => new Promise(() => {}));
")))
          (let ((outcome (test-wtb--run-fixture-mjs
                          '("/test/frontend/hang.test.mjs") dir 1.0)))
            (should (eq (plist-get outcome :status) 'timeout))))
      (delete-directory dir t))))

(ert-deftest webx-test-browser-stage-respects-skip-build ()
  (let* ((tmp (make-temp-file "webx-skip-build-" t))
         (test-dir (expand-file-name "test/frontend" tmp))
         (test-dist (expand-file-name "assets/test-dist" tmp))
         (stage (expand-file-name "stage" tmp))
         (built-frontend nil)
         (built-tests nil))
    (unwind-protect
        (progn
          (make-directory test-dir t)
          (make-directory test-dist t)
          (with-temp-file (expand-file-name "a.test.eli" test-dir)
            (insert "(module a.test)\n"))
          (with-temp-file (expand-file-name "a.test.mjs" test-dist)
            (insert "import \"node:test\";\n"))
          (cl-letf (((symbol-function 'webx-build-frontend)
                     (lambda (_dir) (setq built-frontend t)))
                    ((symbol-function 'webx-build-frontend-tests)
                     (lambda (_dir) (setq built-tests t))))
            (let ((staged (webx-build-stage-browser-tests tmp stage t)))
              (should-not built-frontend)
              (should-not built-tests)
              (should (equal (plist-get staged :modules)
                             '("/assets/test-dist/a.test.mjs"))))
            ;; Missing assets/test-dist/*.test.mjs triggers test build even with skip-build
            (delete-file (expand-file-name "a.test.mjs" test-dist))
            (webx-build-stage-browser-tests tmp stage t)
            (should-not built-frontend)
            (should built-tests)))
      (delete-directory tmp t))))

(ert-deftest webx-test-browser-runs-webx-frontend-suites ()
  (skip-unless (test-wtb--chrome-available-p))
  (let ((report (webx-test-frontend-browser test-wtb--root
                                            :skip-build t
                                            :transport 'post)))
    (should (string-match-p "46/46 passed, 0 failed" report))))

(ert-deftest webx-test-browser-runs-webx-frontend-suites-via-cdp ()
  (skip-unless (webx-test-cdp-chrome-available-p))
  (let ((report (webx-test-frontend-browser test-wtb--root
                                            :skip-build t
                                            :transport 'cdp)))
    (should (string-match-p "46/46 passed, 0 failed" report))))

(ert-deftest webx-test-browser-coverage-rejects-post-transport ()
  (should-error (webx-test-frontend-browser test-wtb--root
                                            :skip-build t
                                            :transport 'post
                                            :coverage t)
                :type 'user-error))

(ert-deftest webx-test-browser-emits-lcov-coverage-via-cdp ()
  (skip-unless (webx-test-cdp-chrome-available-p))
  (let* ((tmp (make-temp-file "webx-fe-cov-" t))
         (lcov-file (expand-file-name "coverage/lcov.info" tmp)))
    (unwind-protect
        (progn
          (let ((report (webx-test-frontend-browser test-wtb--root
                                                    :skip-build t
                                                    :transport 'cdp
                                                    :coverage t
                                                    :coverage-file lcov-file)))
            (should (string-match-p "46/46 passed, 0 failed" report)))
          (should (file-readable-p lcov-file))
          (let ((text (with-temp-buffer
                        (insert-file-contents lcov-file)
                        (buffer-string))))
            (should (string-match-p "^SF:frontend/.*\\.eli$" text))
            (should-not (string-match-p "runtime/" text))
            (should-not (string-match-p "__webx_test" text))
            (let ((summary (webx-test-coverage-summary
                            (webx-test-coverage-parse-lcov text))))
              (should (> (plist-get summary :files) 0))
              (should (> (plist-get summary :lines-found) 0))
              (should (> (plist-get summary :lines-hit) 0)))))
      (delete-directory tmp t))))

(ert-deftest webx-test-browser-scan-eli-tests-finds-all-webx-cases ()
  (let* ((dir (expand-file-name "test/frontend" test-wtb--root))
         (files (sort (directory-files dir t "\\.test\\.eli\\'") #'string<))
         (all (cl-mapcan #'webx-test-browser-scan-eli-tests files)))
    (should (= (length all) 46))
    (let ((fuzzy (seq-find (lambda (s)
                             (equal (plist-get s :module)
                                    "/assets/test-dist/fuzzy.test.mjs"))
                           all)))
      (should fuzzy)
      (should (equal (plist-get fuzzy :suite) "webx.fuzzy"))
      (should (string-prefix-p "/assets/test-dist/fuzzy.test.mjs::webx.fuzzy::"
                               (plist-get fuzzy :id))))))

(ert-deftest webx-test-browser-define-frontend-suite-runs-via-ert ()
  (let* ((tmp (make-temp-file "webx-fe-suite-" t))
         (fe-dir (expand-file-name "test/frontend" tmp))
         (seen-ids nil)
         (env-starts 0))
    (unwind-protect
        (progn
          (make-directory fe-dir t)
          (with-temp-file (expand-file-name "sample.test.eli" fe-dir)
            (insert "(module sample.test\n"
                    "  (describe \"sample\"\n"
                    "    (lambda ()\n"
                    "      (test \"first\" (lambda () t))\n"
                    "      (test \"second\" (lambda () t)))))\n"))
          (eval `(webx-test-define-frontend-suite webx-test-wtb--sample-fe
                   :root ,tmp
                   :skip-build t)
                t)
          (let ((names (sort (mapcar #'ert-test-name
                                     (ert-select-tests
                                      "^webx-test-wtb--sample-fe-sample-" t))
                             #'string<)))
            (should (equal names
                           '(webx-test-wtb--sample-fe-sample-01-first
                             webx-test-wtb--sample-fe-sample-02-second)))
            (unwind-protect
                (cl-letf (((symbol-function 'webx-test-cdp-chrome-available-p)
                           (lambda () t))
                          ((symbol-function 'webx-test-browser--start-cdp-env)
                           (lambda (&rest _args)
                             (setq env-starts (1+ env-starts))
                             (list :page 'fake-page :server 'fake-srv)))
                          ((symbol-function 'webx-test-browser--stop-cdp-env)
                           #'ignore)
                          ((symbol-function 'webx-test-browser--run-single-cdp-test)
                           (lambda (_env id)
                             (push id seen-ids)
                             t)))
                  (let ((stats (ert-run-tests-batch
                                "^webx-test-wtb--sample-fe-sample-")))
                    (should (= (ert-stats-completed-expected stats) 2))
                    (should (= env-starts 1))
                    (should (= (length seen-ids) 2))
                    (should (string-suffix-p "::sample::first"
                                             (car (last seen-ids))))))
              (dolist (sym names)
                (ert-delete-test sym))
              (fmakunbound 'webx-test-wtb--sample-fe--cdp-cleanup)
              (fmakunbound 'webx-test-wtb--sample-fe--ensure-cdp)
              (makunbound 'webx-test-wtb--sample-fe--cdp-env)
              (remove-hook 'kill-emacs-hook
                           #'webx-test-wtb--sample-fe--cdp-cleanup))))
      (delete-directory tmp t))))

(ert-deftest webx-test-browser-single-cdp-test-maps-outcomes ()
  (cl-letf (((symbol-function 'require) (lambda (f &rest _) f))
            ((symbol-function 'cdp-page-clear-errors) #'ignore)
            ((symbol-function 'cdp-page-errors) (lambda (_p) nil))
            ((symbol-function 'cdp-page-eval)
             (lambda (_p _expr &rest _args)
               '(:status "passed"))))
    (should (webx-test-browser--run-single-cdp-test '(:page fake) "id-1")))
  (cl-letf (((symbol-function 'require) (lambda (f &rest _) f))
            ((symbol-function 'cdp-page-clear-errors) #'ignore)
            ((symbol-function 'cdp-page-errors) (lambda (_p) nil))
            ((symbol-function 'cdp-page-eval)
             (lambda (_p _expr &rest _args)
               '(:status "skipped" :skipReason "pending"))))
    (should-error (webx-test-browser--run-single-cdp-test '(:page fake) "id-2")
                  :type 'ert-test-skipped))
  (cl-letf (((symbol-function 'require) (lambda (f &rest _) f))
            ((symbol-function 'cdp-page-clear-errors) #'ignore)
            ((symbol-function 'cdp-page-errors) (lambda (_p) nil))
            ((symbol-function 'cdp-page-eval)
             (lambda (_p _expr &rest _args)
               '(:status "failed" :type "AssertionError" :message "nope"))))
    (should-error (webx-test-browser--run-single-cdp-test '(:page fake) "id-3")
                  :type 'ert-test-failed)))

(provide 'test-webx-test-browser)
;;; test-webx-test-browser.el ends here
