;;; webx-test-cdp.el --- Shared CDP E2E fixture harness for webx apps -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, tools, testing
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Reusable fixture-daemon launcher, SIGPIPE guard, and ERT case runner for
;; pure-Elisp `cdp.el' end-to-end suites across `webx' applications.  Loads
;; `cdp' only when executing a fixture session so ordinary `webx' consumers
;; do not require it at load time.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'package)
(require 'seq)
(require 'subr-x)

(declare-function cdp-close "cdp")
(declare-function cdp-find-chrome-executable "cdp")
(declare-function cdp-http-json "cdp")
(declare-function cdp-launch "cdp")
(declare-function cdp-page-clear-errors "cdp")
(declare-function cdp-page-goto "cdp")
(declare-function cdp-transport--alive-p "cdp")
(declare-function cdp-transport-pid "cdp")
(declare-function cdp-transport-port "cdp")
(declare-function cdp-transport-process-alive-p "cdp")
(declare-function cdp-transport-process-group-owned "cdp")
(declare-function cdp-transport-process-start-time "cdp")
(declare-function webx-apps-start "webx-apps" (&rest args))
(declare-function webx-server-port "webx-server" (server))
(declare-function webx-test-coverage-process-scripts "webx-test-coverage" (scripts url-map project-root &rest args))
(declare-function webx-test-coverage-summary "webx-test-coverage" (table))
(declare-function webx-test-coverage-write-lcov "webx-test-coverage" (table path &rest args))
(defvar cdp-browser-coverage-callback)
(defvar webx-apps--server)

(defgroup webx-test-cdp nil
  "Headless Chromium admission and fixture harness settings."
  :group 'webx
  :prefix "webx-test-cdp-")

(defcustom webx-test-cdp-admission-dir nil
  "Directory holding cross-process Chromium admission slot locks.
When nil, resolves dynamically from `WEBX_TEST_CDP_ADMISSION_DIR',
`XDG_RUNTIME_DIR', or `temporary-file-directory'."
  :type '(choice (const :tag "Auto" nil)
                 (directory :tag "Lock directory"))
  :group 'webx-test-cdp)

(defcustom webx-test-cdp-admission-timeout 30.0
  "Maximum seconds to wait for the host Chromium admission slot."
  :type 'number
  :group 'webx-test-cdp)

(defcustom webx-test-cdp-admission-poll-interval 0.05
  "Polling interval in seconds while waiting for an admission slot."
  :type 'number
  :group 'webx-test-cdp)

(defcustom webx-test-cdp-owner-init-grace 1.0
  "Seconds to wait for a newly created slot lock to publish `owner.eld'."
  :type 'number
  :group 'webx-test-cdp)

(defcustom webx-test-cdp-max-contexts 2
  "Maximum concurrent isolated CDP contexts allowed per admitted test job.
Initial value of 2 covers nested context-isolation tests without allowing
unbounded tabs."
  :type 'natnum
  :group 'webx-test-cdp)

(defcustom webx-test-cdp-idle-timeout 30.0
  "Seconds an unleased cached Chromium browser may stay idle before closing.
When nil, timer-based idle eviction is disabled (queued waiters still
trigger immediate yield on lease release)."
  :type '(choice (const :tag "No timer" nil)
                 (number :tag "Seconds"))
  :group 'webx-test-cdp)

(defcustom webx-test-cdp-health-timeout 2.0
  "Maximum seconds for a cached Chromium health probe before replacement."
  :type 'number
  :group 'webx-test-cdp)

(defvar webx-test-cdp-health-check-fn nil
  "Optional override `(FN TRANSPORT TIMEOUT)' for browser health probes.
When nil, uses `webx-test-cdp--default-health-check'.")

(defvar webx-test--browser-transport nil
  "Shared global `cdp-transport' used by `webx-test-require-browser'.")

(defvar webx-test--browser-error nil
  "Cached startup error `(SYMBOL . DATA)' from a failed `cdp-launch'.")

(defvar webx-test--browser-cleanup-registered nil
  "Non-nil once `webx-test-close-browser' is added to `kill-emacs-hook'.")

(defvar webx-test--browser-admission-slot nil
  "Admission lease plist currently held for the shared global browser.")

(defvar webx-test--held-admission-tokens nil
  "List of admission slot tokens currently held by this Emacs process.")

(defvar webx-test--browser-state 'idle
  "Shared browser state: idle, starting, ready, closing, or quarantined.")

(defvar webx-test--browser-generation 0
  "Monotonic counter incremented on every browser launch or close.")

(defvar webx-test--browser-launch-config nil
  "Normalized launch-args config matching `webx-test--browser-transport'.")

(defvar webx-test--browser-active-leases 0
  "Count of active leases currently referencing `webx-test--browser-transport'.")

(defvar webx-test--browser-idle-timer nil
  "Pending idle-eviction timer for the unleased shared browser.")

(defun webx-test-cdp--admission-dir ()
  "Return the resolved host-local admission lock directory."
  (or webx-test-cdp-admission-dir
      (let ((env-dir (getenv "WEBX_TEST_CDP_ADMISSION_DIR")))
        (when (and env-dir (not (string-empty-p env-dir)))
          env-dir))
      (expand-file-name
       "webx-cdp-admission"
       (or (let ((xdg (getenv "XDG_RUNTIME_DIR")))
             (and xdg (not (string-empty-p xdg)) xdg))
           temporary-file-directory))))

(defun webx-test-cdp--ensure-admission-dir ()
  "Create and return the admission directory, signalling on failure."
  (let ((dir (webx-test-cdp--admission-dir)))
    (condition-case err
        (unless (file-directory-p dir)
          (make-directory dir t))
      (file-error
       (error "Cannot create Chromium admission directory %s: %s"
              dir (error-message-string err))))
    (unless (file-writable-p dir)
      (error "Chromium admission directory is not writable: %s" dir))
    dir))

(defun webx-test-cdp--slot-lock-dir ()
  "Return path to the single host-wide Chromium admission lock directory."
  (expand-file-name "slot-0.lock" (webx-test-cdp--ensure-admission-dir)))

(defun webx-test-cdp--owner-file (lock-dir)
  "Return path to the owner metadata file inside LOCK-DIR."
  (expand-file-name "owner.eld" lock-dir))

(defun webx-test-cdp--read-proc-starttime (stat-file)
  "Read kernel `starttime' ticks (field 22) from STAT-FILE, or nil.
Kept local to avoid coupling to private `cdp-transport--*' helpers and
to retain compatibility with older `cdp.el' releases."
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents stat-file)
        (let ((s (buffer-string)))
          (when (string-match ".*)" s)
            (let* ((fields (split-string (substring s (match-end 0))))
                   ;; Field 22 (1-indexed) is 19 elements after ')'.
                   (ticks (car (nthcdr 19 fields))))
              (when ticks
                (cons 'proc-ticks (string-to-number ticks)))))))
    (error nil)))

(defun webx-test-cdp--pid-start-time (pid)
  "Return immutable OS start-time token for PID, or nil.
Prefers kernel `starttime' ticks from `/proc/PID/stat' (zero wall-clock
jitter), falling back to `process-attributes' `start'."
  (when (and (integerp pid) (> pid 0))
    (let ((stat-file (format "/proc/%d/stat" pid)))
      (or (and (file-readable-p stat-file)
               (webx-test-cdp--read-proc-starttime stat-file))
          (cdr (assq 'start (process-attributes pid)))))))

(defun webx-test-cdp--start-time-matches-p (actual expected)
  "Return non-nil when ACTUAL and EXPECTED represent the same process start.
Exact equality for `(proc-ticks . N)' tokens; 2s tolerance for Lisp time
lists from `process-attributes' to avoid Linux clock-conversion jitter."
  (cond
   ((null expected) t)
   ((null actual) nil)
   ((and (eq (car-safe actual) 'proc-ticks)
         (eq (car-safe expected) 'proc-ticks))
    (eql (cdr actual) (cdr expected)))
   ((equal actual expected) t)
   ((and (consp actual) (consp expected)
         (not (eq (car-safe actual) 'proc-ticks))
         (not (eq (car-safe expected) 'proc-ticks)))
    (< (abs (float-time (time-subtract actual expected))) 2.0))
   (t nil)))

(defun webx-test-cdp--pid-alive-p (pid &optional expected-start-time)
  "Return non-nil when PID is alive and matches EXPECTED-START-TIME.
When EXPECTED-START-TIME is nil, checks only that PID exists and is not
a zombie."
  (when (and (integerp pid) (> pid 0))
    (when-let* ((attrs (process-attributes pid))
                (state (cdr (assq 'state attrs))))
      (and (not (equal state "Z"))
           (or (null expected-start-time)
               (webx-test-cdp--start-time-matches-p
                (webx-test-cdp--pid-start-time pid)
                expected-start-time))))))

(defun webx-test-cdp--write-owner-metadata (lock-dir metadata)
  "Atomically write METADATA plist to `owner.eld' inside LOCK-DIR."
  (let* ((target (webx-test-cdp--owner-file lock-dir))
         (tmp (expand-file-name
               (format ".owner-%d-%d.tmp" (emacs-pid) (random 1000000))
               lock-dir))
         (coding-system-for-write 'utf-8-unix))
    (with-temp-file tmp
      (prin1 metadata (current-buffer))
      (insert "\n"))
    (rename-file tmp target t)
    metadata))

(defun webx-test-cdp--read-owner-metadata (lock-dir)
  "Read and return the owner plist from LOCK-DIR, or nil if absent/unreadable."
  (let ((file (webx-test-cdp--owner-file lock-dir)))
    (when (file-readable-p file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (read (current-buffer)))
        (error nil)))))

(defun webx-test-cdp--self-owns-p (owner)
  "Return non-nil when OWNER metadata belongs to this Emacs process."
  (and owner
       (eql (plist-get owner :pid) (emacs-pid))
       (webx-test-cdp--start-time-matches-p
        (webx-test-cdp--pid-start-time (emacs-pid))
        (plist-get owner :start-time))))

(defun webx-test-cdp--try-reclaim-stale-slot (lock-dir owner)
  "Reclaim LOCK-DIR if OWNER Emacs and its browser are both dead.
Returns non-nil when reclaimed.  Refuses to reclaim quarantined slots or
slots whose recorded browser PID is still alive."
  (when (and owner (not (eq (plist-get owner :state) 'quarantined)))
    (let ((owner-pid (plist-get owner :pid))
          (owner-start (plist-get owner :start-time))
          (browser-pid (plist-get owner :browser-pid))
          (browser-start (plist-get owner :browser-start-time)))
      (when (and (not (webx-test-cdp--pid-alive-p owner-pid owner-start))
                 (not (webx-test-cdp--pid-alive-p browser-pid browser-start)))
        (let ((grave (format "%s.stale-%d-%d"
                             lock-dir (emacs-pid) (random 1000000))))
          (condition-case nil
              (progn
                (rename-file lock-dir grave)
                (ignore-errors (delete-directory grave t))
                t)
            (file-error nil)))))))

(defun webx-test-cdp--touch-waiter-marker (dir token)
  "Create a waiter marker file for TOKEN in DIR and return its path."
  (let ((path (expand-file-name
               (format "waiter-%d-%s" (emacs-pid) token) dir)))
    (condition-case nil
        (with-temp-file path
          (prin1 (list :pid (emacs-pid)
                       :start-time (webx-test-cdp--pid-start-time (emacs-pid))
                       :token token)
                 (current-buffer)))
      (file-error nil))
    path))

(defun webx-test-cdp--has-waiters-p ()
  "Return non-nil when another live Emacs process is waiting for a slot."
  (let ((dir (webx-test-cdp--admission-dir)))
    (when (file-directory-p dir)
      (seq-some
       (lambda (file)
         (let ((meta (condition-case nil
                         (with-temp-buffer
                           (insert-file-contents file)
                           (goto-char (point-min))
                           (read (current-buffer)))
                       (error nil))))
           (cond
            ((null meta) nil)
            ((webx-test-cdp--pid-alive-p
              (plist-get meta :pid) (plist-get meta :start-time))
             (not (eql (plist-get meta :pid) (emacs-pid))))
            (t
             (ignore-errors (delete-file file))
             nil))))
       (directory-files dir t "\\`waiter-")))))

(defun webx-test-cdp--inspect-busy-slot (lock-dir missing-since)
  "Inspect busy LOCK-DIR and return an action symbol.
Returns `retry' after reclaiming a stale dead owner, `wait' while a live
owner holds the slot, or signals an error for self-deadlock, quarantine,
live-orphan ownership, or missing owner metadata past grace period."
  (let ((owner (webx-test-cdp--read-owner-metadata lock-dir)))
    (cond
     ((null owner)
      (if (and missing-since
               (> (- (float-time) missing-since)
                  webx-test-cdp-owner-init-grace))
          (error "Chromium admission slot %s has missing/corrupted owner metadata; refusing to bypass"
                 lock-dir)
        'wait))
     ((eq (plist-get owner :state) 'quarantined)
      (error "Chromium admission slot %s is quarantined (pid=%S browser-pid=%S reason=%S); clean up before retrying"
             lock-dir
             (plist-get owner :pid)
             (plist-get owner :browser-pid)
             (plist-get owner :reason)))
     ((webx-test-cdp--self-owns-p owner)
      (error "Chromium admission slot %s is already held by this Emacs process (pid=%d); refusing to self-deadlock"
             lock-dir (emacs-pid)))
     ((webx-test-cdp--pid-alive-p
       (plist-get owner :pid) (plist-get owner :start-time))
      'wait)
     ((webx-test-cdp--pid-alive-p
       (plist-get owner :browser-pid) (plist-get owner :browser-start-time))
      (ignore-errors
        (webx-test-cdp--write-owner-metadata
         lock-dir
         (plist-put (plist-put (copy-sequence owner) :state 'quarantined)
                    :reason "owner exited while browser process remained alive")))
      (error "Chromium admission slot %s owner pid=%S exited with live orphan browser pid=%S; refusing to recycle slot"
             lock-dir
             (plist-get owner :pid)
             (plist-get owner :browser-pid)))
     ((webx-test-cdp--try-reclaim-stale-slot lock-dir owner)
      'retry)
     (t 'wait))))

(cl-defun webx-test-cdp--acquire-admission (&optional (timeout webx-test-cdp-admission-timeout))
  "Acquire the single host-wide Chromium admission slot within TIMEOUT.
Returns a lease plist identifying the acquired slot.  Signals an error
on self-held deadlock, quarantined slot, missing/unwritable state, or
admission timeout."
  (when webx-test--held-admission-tokens
    (error "Chromium admission slot already held by this Emacs process (tokens=%S); refusing to self-deadlock"
           webx-test--held-admission-tokens))
  (let* ((dir (webx-test-cdp--ensure-admission-dir))
         (lock-dir (expand-file-name "slot-0.lock" dir))
         (token (format "%d-%d-%d" (emacs-pid) (random 1000000000)
                        (truncate (* 1000 (float-time)))))
         (deadline (+ (float-time) (max 0.0 timeout)))
         (missing-since nil)
         (waiter-file nil)
         (lease nil))
    (unwind-protect
        (progn
          (while (not lease)
            (condition-case nil
                (progn
                  (make-directory lock-dir nil)
                  (let ((meta (list :pid (emacs-pid)
                                    :start-time (webx-test-cdp--pid-start-time (emacs-pid))
                                    :browser-pid nil
                                    :browser-start-time nil
                                    :browser-pgrp-owned nil
                                    :acquired-at (float-time)
                                    :token token
                                    :state 'starting)))
                    (condition-case err
                        (webx-test-cdp--write-owner-metadata lock-dir meta)
                      (error
                       (ignore-errors (delete-directory lock-dir t))
                       (signal (car err) (cdr err))))
                    (push token webx-test--held-admission-tokens)
                    (setq lease (list :lock-dir lock-dir
                                      :token token
                                      :metadata meta))))
              (file-already-exists
               (unless waiter-file
                 (setq waiter-file
                       (webx-test-cdp--touch-waiter-marker dir token)))
               (unless (webx-test-cdp--read-owner-metadata lock-dir)
                 (unless missing-since (setq missing-since (float-time))))
               (when (webx-test-cdp--read-owner-metadata lock-dir)
                 (setq missing-since nil))
               (let ((action (webx-test-cdp--inspect-busy-slot
                              lock-dir missing-since)))
                 (when (eq action 'wait)
                   (when (>= (float-time) deadline)
                     (let ((owner (webx-test-cdp--read-owner-metadata lock-dir)))
                       (error "Timed out after %ss waiting for Chromium admission slot %s (holder pid=%S browser-pid=%S state=%S)"
                              timeout lock-dir
                              (plist-get owner :pid)
                              (plist-get owner :browser-pid)
                              (plist-get owner :state))))
                   (accept-process-output
                    nil (min (max 0.01 webx-test-cdp-admission-poll-interval)
                             (max 0.01 (- deadline (float-time))))))))))
          lease)
      (when (and waiter-file (file-exists-p waiter-file))
        (ignore-errors (delete-file waiter-file))))))

(defun webx-test-cdp--update-admission (lease &rest props)
  "Update LEASE's persisted `owner.eld' metadata with plist PROPS."
  (when lease
    (let* ((lock-dir (plist-get lease :lock-dir))
           (meta (copy-sequence (plist-get lease :metadata))))
      (while props
        (setq meta (plist-put meta (car props) (cadr props))
              props (cddr props)))
      (plist-put lease :metadata meta)
      (when (file-directory-p lock-dir)
        (webx-test-cdp--write-owner-metadata lock-dir meta)))))

(defun webx-test-cdp--record-browser-on-admission (lease tr)
  "Record browser transport TR's PID identity on admission LEASE."
  (when (and lease tr)
    (webx-test-cdp--update-admission
     lease
     :browser-pid (and (fboundp 'cdp-transport-pid) (cdp-transport-pid tr))
     :browser-start-time (and (fboundp 'cdp-transport-process-start-time)
                              (cdp-transport-process-start-time tr))
     :browser-pgrp-owned (and (fboundp 'cdp-transport-process-group-owned)
                              (cdp-transport-process-group-owned tr))
     :state 'ready)))

(defun webx-test-cdp--quarantine-admission (lease reason)
  "Mark LEASE quarantined with REASON instead of releasing it."
  (when lease
    (let ((token (plist-get lease :token)))
      (setq webx-test--held-admission-tokens
            (delq token webx-test--held-admission-tokens)))
    (ignore-errors
      (webx-test-cdp--update-admission lease :state 'quarantined :reason reason))
    (message "webx-test-cdp: quarantined slot %s: %s"
             (plist-get lease :lock-dir) reason)))

(defun webx-test-cdp--release-admission (lease)
  "Release admission LEASE after confirming owned cleanup completed."
  (when lease
    (let ((lock-dir (plist-get lease :lock-dir))
          (token (plist-get lease :token)))
      (setq webx-test--held-admission-tokens
            (delq token webx-test--held-admission-tokens))
      (when (file-directory-p lock-dir)
        (let ((owner (webx-test-cdp--read-owner-metadata lock-dir)))
          (when (or (null owner) (equal (plist-get owner :token) token))
            (ignore-errors (delete-directory lock-dir t))))))))

(defun webx-test-cdp--close-transport-ok-p (tr)
  "Close TR and return non-nil only when cleanup is confirmed complete."
  (if (not (and tr (fboundp 'cdp-close)))
      t
    (let ((status (condition-case err
                      (cdp-close tr)
                    (error (list :ok nil :errors (list (error-message-string err)))))))
      (cond
       ((and (consp status) (plist-member status :ok))
        (plist-get status :ok))
       ((fboundp 'cdp-transport-process-alive-p)
        (not (cdp-transport-process-alive-p tr)))
       (t t)))))

(defun webx-test-cdp--can-apply-context-limit-p (tr limit)
  "Return non-nil when LIMIT can be applied to transport TR."
  (and tr limit
       (fboundp 'cdp-transport-max-contexts)
       (recordp tr)
       (eq (type-of tr) 'cdp-transport)
       (null (cl-struct-slot-value 'cdp-transport 'max-contexts tr))))

(defun webx-test-cdp--apply-context-limit (tr limit)
  "Apply context LIMIT to transport TR when supported by installed `cdp.el'."
  (when (webx-test-cdp--can-apply-context-limit-p tr limit)
    (setf (cl-struct-slot-value 'cdp-transport 'max-contexts tr) limit)))

(defun webx-test-cdp--launch-admitted (lease launch-args)
  "Launch Chromium with LAUNCH-ARGS under admission LEASE.
Applies `webx-test-cdp-max-contexts' on the returned transport when the
installed `cdp.el' supports `cdp-transport-max-contexts', avoiding hard
keyword errors against older `cdp.el' releases."
  (let* ((limit (if (plist-member launch-args :max-contexts)
                    (plist-get launch-args :max-contexts)
                  webx-test-cdp-max-contexts))
         (args (if (and (plist-member launch-args :max-contexts)
                        (not (fboundp 'cdp-transport-max-contexts)))
                   (let ((copy (copy-sequence launch-args)))
                     (cl-remf copy :max-contexts)
                     copy)
                 launch-args))
         (tr (apply #'cdp-launch args)))
    (webx-test-cdp--apply-context-limit tr limit)
    (webx-test-cdp--record-browser-on-admission lease tr)
    tr))

(defun webx-test-cdp--cancel-idle-timer ()
  "Cancel any pending shared-browser idle eviction timer."
  (when (timerp webx-test--browser-idle-timer)
    (cancel-timer webx-test--browser-idle-timer))
  (setq webx-test--browser-idle-timer nil))

(defun webx-test-cdp--idle-evictable-p ()
  "Return non-nil when the shared browser is ready, unleased, and live."
  (and (eq webx-test--browser-state 'ready)
       (zerop webx-test--browser-active-leases)
       webx-test--browser-transport))

(defun webx-test-cdp--idle-evict (generation)
  "Close the shared browser if GENERATION is still current and unleased."
  (setq webx-test--browser-idle-timer nil)
  (when (and (eql generation webx-test--browser-generation)
             (webx-test-cdp--idle-evictable-p))
    (webx-test-close-browser)))

(defun webx-test-cdp--schedule-idle-evict ()
  "Schedule idle eviction for the current unleased shared browser."
  (webx-test-cdp--cancel-idle-timer)
  (when (and (numberp webx-test-cdp-idle-timeout)
             (>= webx-test-cdp-idle-timeout 0)
             (webx-test-cdp--idle-evictable-p))
    (let ((gen webx-test--browser-generation))
      (setq webx-test--browser-idle-timer
            (run-with-timer webx-test-cdp-idle-timeout nil
                            #'webx-test-cdp--idle-evict gen)))))

(defun webx-test-cdp--normalize-launch-config (launch-args)
  "Return canonical key-sorted alist representing plist LAUNCH-ARGS."
  (let ((pairs nil)
        (rest launch-args))
    (while rest
      (push (cons (car rest) (cadr rest)) pairs)
      (setq rest (cddr rest)))
    (sort pairs (lambda (a b)
                  (string< (symbol-name (car a))
                           (symbol-name (car b)))))))

(defun webx-test-cdp--default-health-check (tr timeout)
  "Return non-nil when TR responds to `/json/version' within TIMEOUT.
Transports without an integer port skip the HTTP probe and return t."
  (let ((port (and (fboundp 'cdp-transport-port)
                   (ignore-errors (cdp-transport-port tr)))))
    (if (not (integerp port))
        t
      (and (fboundp 'cdp-http-json)
           (condition-case nil
               (not (null (cdp-http-json port "/json/version" timeout)))
             (error nil))))))

(defun webx-test-cdp--transport-healthy-p (tr)
  "Return non-nil when TR's WebSocket is open and health check succeeds."
  (and tr
       (cdp-transport--alive-p tr)
       (let ((fn (or webx-test-cdp-health-check-fn
                     #'webx-test-cdp--default-health-check)))
         (condition-case nil
             (not (null (funcall fn tr webx-test-cdp-health-timeout)))
           (error nil)))))

(defun webx-test-close-browser ()
  "Close the shared global CDP browser transport and clear cached state.
Releases the host admission slot only after cleanup is confirmed;
otherwise quarantines the slot so another job cannot overlap a surviving
process.  Safe to call repeatedly or from `kill-emacs-hook'."
  (webx-test-cdp--cancel-idle-timer)
  (let ((tr webx-test--browser-transport)
        (lease webx-test--browser-admission-slot))
    (cl-incf webx-test--browser-generation)
    (setq webx-test--browser-state 'closing
          webx-test--browser-transport nil
          webx-test--browser-error nil
          webx-test--browser-admission-slot nil
          webx-test--browser-launch-config nil
          webx-test--browser-active-leases 0)
    (let ((ok (webx-test-cdp--close-transport-ok-p tr)))
      (if lease
          (if ok
              (progn
                (webx-test-cdp--release-admission lease)
                (setq webx-test--browser-state 'idle))
            (webx-test-cdp--quarantine-admission
             lease "cdp-close reported incomplete cleanup")
            (setq webx-test--browser-state 'quarantined))
        (setq webx-test--browser-state (if ok 'idle 'quarantined)))
      ok)))

(defun webx-test-reset-browser-state (page &optional base-url)
  "Reset PAGE between tests by clearing errors and navigating to BASE-URL.
BASE-URL defaults to \"about:blank\"."
  (when page
    (require 'cdp)
    (cdp-page-clear-errors page)
    (cdp-page-goto page (or base-url "about:blank"))))

(defun webx-test-cdp--assert-acquirable-state ()
  "Signal an error when shared browser state disallows acquisition."
  (pcase webx-test--browser-state
    ('starting
     (error "Reentrant Chromium acquisition while browser is starting"))
    ('closing
     (error "Reentrant Chromium acquisition while browser is closing"))
    ('quarantined
     (error "Shared Chromium slot is quarantined after incomplete cleanup; refusing to relaunch")))
  (when webx-test--browser-error
    (signal (car webx-test--browser-error) (cdr webx-test--browser-error))))

(defun webx-test-cdp--ensure-browser (launch-args &optional take-lease)
  "Return the healthy shared `cdp-transport' matching LAUNCH-ARGS.
When TAKE-LEASE is non-nil, increments `webx-test--browser-active-leases'.
Rejects reentrant calls during `starting'/`closing' and config mismatch
while an active lease is held."
  (require 'cdp)
  (unless webx-test--browser-cleanup-registered
    (add-hook 'kill-emacs-hook #'webx-test-close-browser)
    (setq webx-test--browser-cleanup-registered t))
  (webx-test-cdp--assert-acquirable-state)
  (webx-test-cdp--cancel-idle-timer)
  (let* ((config (webx-test-cdp--normalize-launch-config launch-args))
         (existing webx-test--browser-transport)
         (config-match (equal config webx-test--browser-launch-config))
         (healthy (and existing
                       config-match
                       (webx-test-cdp--transport-healthy-p existing))))
    (cond
     (healthy
      (when take-lease
        (cl-incf webx-test--browser-active-leases))
      existing)
     ((and existing (> webx-test--browser-active-leases 0))
      (error "Cannot replace actively leased Chromium browser (active=%d, config-match=%S)"
             webx-test--browser-active-leases config-match))
     (t
      (when (and existing (not (webx-test-close-browser)))
        (error "Previous Chromium owner could not be cleaned up; slot quarantined"))
      (setq webx-test--browser-state 'starting)
      (let ((lease nil)
            (ok nil))
        (unwind-protect
            (condition-case err
                (progn
                  (setq lease (or webx-test--browser-admission-slot
                                  (webx-test-cdp--acquire-admission)))
                  (setq webx-test--browser-admission-slot lease)
                  (let ((tr (webx-test-cdp--launch-admitted lease launch-args)))
                    (cl-incf webx-test--browser-generation)
                    (setq webx-test--browser-transport tr
                          webx-test--browser-launch-config config
                          webx-test--browser-state 'ready
                          ok t)
                    (when take-lease
                      (cl-incf webx-test--browser-active-leases))
                    tr))
              (error
               (setq webx-test--browser-error err)
               (signal (car err) (cdr err))))
          (unless ok
            (setq webx-test--browser-admission-slot nil
                  webx-test--browser-launch-config nil
                  webx-test--browser-state 'idle)
            (when lease
              (webx-test-cdp--release-admission lease)))))))))

(defun webx-test-browser-acquire (&rest launch-args)
  "Acquire an active lease on the shared Chromium transport for LAUNCH-ARGS.
Pair every call with `webx-test-browser-release', or prefer
`webx-test-with-browser-lease'."
  (webx-test-cdp--ensure-browser launch-args t))

(defun webx-test-browser-release (transport)
  "Release an active lease on TRANSPORT.
When active leases drop to zero, yields immediately if another Emacs
process is waiting for the host admission slot; otherwise schedules
generation-guarded idle eviction after `webx-test-cdp-idle-timeout'."
  (when (and transport
             (eq transport webx-test--browser-transport)
             (> webx-test--browser-active-leases 0))
    (cl-decf webx-test--browser-active-leases)
    (when (and (zerop webx-test--browser-active-leases)
               (eq webx-test--browser-state 'ready))
      (if (webx-test-cdp--has-waiters-p)
          (webx-test-close-browser)
        (webx-test-cdp--schedule-idle-evict)))))

(defmacro webx-test-with-browser-lease (spec &rest body)
  "Acquire a shared browser lease bound to `(car SPEC)', run BODY, and release.
SPEC has the form `(VAR [LAUNCH-ARGS...])'."
  (declare (indent 1) (debug (sexp body)))
  (let ((var (car spec))
        (args (cdr spec)))
    `(let ((,var (webx-test-browser-acquire ,@args)))
       (unwind-protect
           (progn ,@body)
         (webx-test-browser-release ,var)))))

(defun webx-test-require-browser (&rest launch-args)
  "Return the shared global CDP browser transport, launching it lazily.
Loads `cdp' only on demand so runtime consumers remain free of it.
Acquires the host admission slot before launching and retains it for the
entire lifetime of the cached browser.  Registers
`webx-test-close-browser' on `kill-emacs-hook' and caches any startup
error so later tests fail fast.  LAUNCH-ARGS pass to `cdp-launch'.
Prefer `webx-test-with-browser-lease' for new callers."
  (webx-test-cdp--ensure-browser launch-args nil))

(defun webx-test-cdp-default-url-map (project-root)
  "Return default coverage URL-map alist for PROJECT-ROOT's `assets/dist/'."
  (let ((dist (expand-file-name "assets/dist" project-root)))
    (when (file-directory-p dist)
      (list (cons "/assets/dist/" dist)
            (cons "/static/" dist)
            (cons (cons :regexp "\\`/[^/]+/static/\\(.+\\)\\'") dist)))))

(defun webx-test-cdp--env-coverage-file ()
  "Return non-empty `WEBX_TEST_COVERAGE_FILE' env var, or nil."
  (let ((val (getenv "WEBX_TEST_COVERAGE_FILE")))
    (and val (not (string-empty-p val)) val)))

(defun webx-test-cdp--flush-coverage (scripts root cov-file &optional url-map merge)
  "Process SCRIPTS under ROOT and write LCOV to COV-FILE.
Uses URL-MAP or `webx-test-cdp-default-url-map'.  Merges when MERGE is
non-nil.  Returns coverage summary plist."
  (when scripts
    (require 'webx-test-coverage)
    (let* ((project-root (expand-file-name (or root default-directory)))
           (effective-map (or url-map
                              (webx-test-cdp-default-url-map project-root)))
           (table (webx-test-coverage-process-scripts
                   scripts effective-map project-root)))
      (when cov-file
        (webx-test-coverage-write-lcov table cov-file :merge merge))
      (webx-test-coverage-summary table))))

(cl-defun webx-test-cdp-call-with-coverage
    (body-fn &key root coverage-file url-map (merge t))
  "Call BODY-FN while collecting coverage from all `cdp-with-context' pages.
Maps collected V8 `ScriptCoverage' scripts under ROOT using URL-MAP
\(defaulting to `webx-test-cdp-default-url-map') and writes LCOV to
COVERAGE-FILE (merging when MERGE is non-nil).  Returns BODY-FN's value."
  (require 'cdp)
  (let ((batches nil))
    (unwind-protect
        (let ((cdp-browser-coverage-callback
               (lambda (scripts)
                 (push scripts batches))))
          (funcall body-fn))
      (when (and batches coverage-file)
        (webx-test-cdp--flush-coverage
         (apply #'append (nreverse batches))
         root coverage-file url-map merge)))))

(defun webx-test-cdp--run-case (fn tr base origin collect-fn)
  "Invoke E2E case FN with TR, BASE, and ORIGIN.
When COLLECT-FN is non-nil, binds `cdp-browser-coverage-callback' to
COLLECT-FN for the duration of the call."
  (if collect-fn
      (let ((cdp-browser-coverage-callback collect-fn))
        (funcall fn tr base origin))
    (funcall fn tr base origin)))

(defmacro webx-test-cdp-with-coverage (args &rest body)
  "Run BODY collecting CDP coverage across `cdp-with-context' pages.
ARGS is a plist forwarded to `webx-test-cdp-call-with-coverage'
\(`:root', `:coverage-file', `:url-map', `:merge')."
  (declare (indent 1) (debug (sexp body)))
  `(webx-test-cdp-call-with-coverage (lambda () ,@body) ,@args))

(defun webx-test-cdp-sigpipe-ignored-p ()
  "Return non-nil when SIGPIPE is ignored in the current process."
  (or (daemonp)
      (not (file-readable-p "/proc/self/status"))
      (with-temp-buffer
        (insert-file-contents "/proc/self/status")
        (when (re-search-forward "^SigIgn:[ \t]+\\([0-9a-fA-F]+\\)" nil t)
          (not (zerop (logand (string-to-number (match-string 1) 16) #x1000)))))))

(defun webx-test-cdp-assert-sigpipe-ignored (&optional fixture-path)
  "Signal an error unless SIGPIPE is ignored in batch mode.
FIXTURE-PATH names the caller in the diagnostic message."
  (when (and noninteractive (not (webx-test-cdp-sigpipe-ignored-p)))
    (if fixture-path
        (error "%s requires SIGPIPE ignored; launch with `emacs -Q --fg-daemon=<name> -l %s'"
               fixture-path fixture-path)
      (error "CDP fixture requires SIGPIPE ignored; launch with `emacs -Q --fg-daemon=<name>'"))))

(defun webx-test-cdp-chrome-available-p ()
  "Return non-nil when `cdp' is loadable and Chromium is executable."
  (when (locate-library "cdp")
    (require 'cdp)
    (condition-case nil
        (cdp-find-chrome-executable)
      (error nil))))

(defun webx-test-cdp-fixture-serve (&optional env-prefix)
  "Start `webx-apps' on a local fixture port, signal readiness, and wait.
ENV-PREFIX defaults to \"WEBX_TEST\" and names `<PREFIX>_PORT' and
`<PREFIX>_READY' environment variables."
  (require 'webx-apps)
  (let* ((prefix (or env-prefix "WEBX_TEST"))
         (port (string-to-number (or (getenv (concat prefix "_PORT")) "0")))
         (ready (getenv (concat prefix "_READY"))))
    (webx-apps-start :host "127.0.0.1" :port port :mode 'local-only)
    (when ready
      (write-region (number-to-string (webx-server-port webx-apps--server))
                    nil ready nil 'silent))
    (unless (daemonp)
      (while t
        (accept-process-output nil 0.05)))))

(cl-defun webx-test-cdp-fixture-run
    (setup-fn &key (env-prefix "WEBX_TEST") fixture-path root load-file requires)
  "Bootstrap an isolated fixture daemon, call SETUP-FN, and serve HTTP.
Initializes packages from `<ENV-PREFIX>_PACKAGE_DIRECTORY' when set (or
when packages are not yet initialized), adds ROOT to `load-path' if not
already present, asserts SIGPIPE is ignored in batch mode, optionally
loads LOAD-FILE, requires each feature in REQUIRES, validates
`<ENV-PREFIX>_DIRECTORY' is non-empty, calls SETUP-FN with that
directory, and invokes `webx-test-cdp-fixture-serve'.  FIXTURE-PATH
names the caller in diagnostics (defaulting to LOAD-FILE)."
  (let* ((pkg-dir (getenv (concat env-prefix "_PACKAGE_DIRECTORY")))
         (custom-pkg-dir-p (and pkg-dir (not (string-empty-p pkg-dir)))))
    (when custom-pkg-dir-p
      (setq package-user-dir pkg-dir))
    (when (or custom-pkg-dir-p (not package--initialized))
      (package-initialize)))
  (when root
    (let ((dir (directory-file-name (expand-file-name root))))
      (unless (member dir load-path)
        (add-to-list 'load-path dir))))
  (webx-test-cdp-assert-sigpipe-ignored (or fixture-path load-file))
  (when load-file
    (load (expand-file-name load-file) nil t))
  (dolist (feature requires)
    (require feature))
  (let ((directory (getenv (concat env-prefix "_DIRECTORY"))))
    (unless (and directory (not (string-empty-p directory)))
      (error "%s_DIRECTORY must be set" env-prefix))
    (funcall setup-fn directory)
    (webx-test-cdp-fixture-serve env-prefix)))

(defun webx-test-cdp--fixture-load-path-args (project-root &optional extra-libs)
  "Return `-L' CLI arguments for the fixture daemon serving PROJECT-ROOT.
Forwards the directory containing `webx-test-cdp' and any libraries in
EXTRA-LIBS so consumer fixture suites do not hardcode checkout paths."
  (let ((dirs (list project-root)))
    (dolist (name (cons "webx-test-cdp" extra-libs))
      (when-let* ((lib (locate-library name)))
        (push (file-name-directory lib) dirs)))
    (seq-mapcat (lambda (d) (list "-L" (directory-file-name d)))
                (seq-uniq (delq nil dirs)))))

(defun webx-test-cdp--fixture-daemon-spec (project-root fixture setup-fn requires env-prefix)
  "Resolve `(SCRIPT EXTRA-LIBS DAEMON-ARGS)' for a fixture daemon.
PROJECT-ROOT is the app root passed to `webx-test-cdp-fixture-run'.
When SETUP-FN is a symbol, resolves SCRIPT from FIXTURE or `symbol-file'
and passes an `--eval' invocation requiring REQUIRES with ENV-PREFIX."
  (when (and setup-fn (not (symbolp setup-fn)))
    (error "SETUP-FN must be a symbol: %S" setup-fn))
  (let ((fixture-script
         (cond
          (fixture fixture)
          (setup-fn (or (symbol-file setup-fn 'defun)
                        (error "Cannot locate source file for :setup-fn %S" setup-fn)))
          (t (error "Either :setup-fn or :fixture must be provided")))))
    (if setup-fn
        (list fixture-script
              '("cdp" "websocket")
              (list "--eval"
                    (prin1-to-string
                     `(progn
                        (require 'webx-test-cdp)
                        (webx-test-cdp-fixture-run
                         ',setup-fn
                         :env-prefix ,env-prefix
                         :fixture-path ,fixture-script
                         :root ,project-root
                         :load-file ,(expand-file-name fixture-script project-root)
                         :requires ',requires)))))
      (list fixture-script nil (list "-l" fixture-script)))))

(defun webx-test-cdp--stop-fixture (state)
  "Stop the fixture daemon and clean temporary files described by STATE."
  (when state
    (let ((proc (plist-get state :proc))
          (stderr-buf (plist-get state :stderr-buf))
          (ready (plist-get state :ready))
          (dir (plist-get state :dir)))
      (when (and proc (process-live-p proc))
        (ignore-errors (signal-process proc 'SIGTERM))
        (let ((dl (+ (float-time) 2.0)))
          (while (and (process-live-p proc) (< (float-time) dl))
            (accept-process-output proc 0.05)))
        (when (process-live-p proc)
          (ignore-errors (delete-process proc))))
      (when (buffer-live-p stderr-buf)
        (kill-buffer stderr-buf))
      (when (and ready (file-exists-p ready))
        (ignore-errors (delete-file ready)))
      (when (and dir (file-directory-p dir))
        (ignore-errors (delete-directory dir t))))))

(cl-defun webx-test-cdp--start-fixture
    (&key root fixture setup-fn requires (prefix "")
          (env-prefix "WEBX_TEST") (daemon-prefix "webx-cdp") (timeout 15.0))
  "Start an owned `--fg-daemon' fixture server and wait until ready.
ROOT, FIXTURE, SETUP-FN, REQUIRES, PREFIX, ENV-PREFIX, DAEMON-PREFIX,
and TIMEOUT configure the fixture daemon and readiness wait.
Returns a plist with `:proc', `:stderr-buf', `:dir', `:ready', `:base',
and `:origin'."
  (pcase-let* ((project-root (expand-file-name (or root default-directory)))
               (`(,_fixture-script ,extra-libs ,daemon-args)
                (webx-test-cdp--fixture-daemon-spec
                 project-root fixture setup-fn requires env-prefix))
               (dir (make-temp-file (concat daemon-prefix "-") t))
               (ready (concat dir "-ready"))
               (daemon-name (format "%s-%d-%d"
                                    daemon-prefix (emacs-pid) (random 1000000)))
               (stderr-buf (generate-new-buffer (format " *%s-srv*" daemon-prefix)))
               (default-directory project-root)
               (process-environment
                (append (list (format "%s_DIRECTORY=%s" env-prefix dir)
                              (format "%s_READY=%s" env-prefix ready)
                              (concat "XDG_RUNTIME_DIR=" dir))
                        process-environment))
               (proc (make-process
                      :name (concat daemon-prefix "-fixture")
                      :command (append (list "emacs" "-Q"
                                             (concat "--fg-daemon=" daemon-name))
                                       (webx-test-cdp--fixture-load-path-args
                                        project-root extra-libs)
                                       daemon-args)
                      :buffer nil
                      :stderr stderr-buf
                      :connection-type 'pipe
                      :noquery t))
               (state (list :proc proc
                            :stderr-buf stderr-buf
                            :dir dir
                            :ready ready)))
    (condition-case err
        (progn
          (let ((deadline (+ (float-time) timeout)))
            (while (and (not (file-exists-p ready))
                        (process-live-p proc)
                        (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (unless (file-exists-p ready)
            (error "Fixture server did not become ready: %s"
                   (with-current-buffer stderr-buf (buffer-string))))
          (let* ((port (string-trim (with-temp-buffer
                                      (insert-file-contents ready)
                                      (buffer-string))))
                 (origin (concat "http://127.0.0.1:" port))
                 (base (concat origin prefix)))
            (plist-put (plist-put state :base base) :origin origin)))
      (error
       (webx-test-cdp--stop-fixture state)
       (signal (car err) (cdr err))))))

(cl-defun webx-test-cdp-call-with-fixture
    (body-fn &key root fixture setup-fn requires (prefix "")
             (env-prefix "WEBX_TEST") (daemon-prefix "webx-cdp") (timeout 15.0))
  "Start an owned `--fg-daemon' fixture server, launch CDP, and call BODY-FN.
BODY-FN receives `(TR BASE ORIGIN)'.  ROOT defaults to `default-directory'.
When SETUP-FN is a symbol, the fixture daemon loads FIXTURE (defaulting
to `(symbol-file SETUP-FN \\='defun)'), requires REQUIRES, calls SETUP-FN
with `<ENV-PREFIX>_DIRECTORY', and serves HTTP via
`webx-test-cdp-fixture-run'.  Otherwise FIXTURE must be provided and is
loaded directly with `-l'.
ENV-PREFIX names `<PREFIX>_DIRECTORY' and `<PREFIX>_READY' environment
variables passed to the fixture daemon.  BASE concatenates ORIGIN and
PREFIX.  TIMEOUT bounds readiness waiting in seconds."
  (require 'cdp)
  ;; Yield an unleased cached browser owned by this process so fresh fixtures
  ;; reuse the host slot instead of self-deadlocking.
  (when (and webx-test--browser-transport
             (zerop webx-test--browser-active-leases))
    (unless (webx-test-close-browser)
      (error "Idle cached Chromium owner could not be cleaned up; slot quarantined")))
  (let ((state nil)
        (lease nil)
        (tr nil))
    (unwind-protect
        (progn
          (setq lease (webx-test-cdp--acquire-admission))
          (setq state (webx-test-cdp--start-fixture
                       :root root
                       :fixture fixture
                       :setup-fn setup-fn
                       :requires requires
                       :prefix prefix
                       :env-prefix env-prefix
                       :daemon-prefix daemon-prefix
                       :timeout timeout))
          (setq tr (webx-test-cdp--launch-admitted lease nil))
          (funcall body-fn tr (plist-get state :base) (plist-get state :origin)))
      (let ((close-ok (if tr (webx-test-cdp--close-transport-ok-p tr) t)))
        (when lease
          (if close-ok
              (webx-test-cdp--release-admission lease)
            (webx-test-cdp--quarantine-admission
             lease "fixture cdp-close reported incomplete cleanup"))))
      (webx-test-cdp--stop-fixture state))))

(defmacro webx-test-cdp-with-fixture (spec &rest body)
  "Run BODY against an owned fixture daemon and CDP browser session.
SPEC has the form `((TR BASE ORIGIN) [KEY VALUE]...)'; remaining keywords
are forwarded to `webx-test-cdp-call-with-fixture'."
  (declare (indent 1) (debug (sexp body)))
  (let ((vars (car spec))
        (args (cdr spec)))
    `(webx-test-cdp-call-with-fixture
      (lambda ,vars ,@body)
      ,@args)))

(defun webx-test-cdp--slugify-case-name (name)
  "Convert case NAME string into a lowercase hyphenated symbol slug."
  (let* ((lower (downcase (if (symbolp name) (symbol-name name) name)))
         (slug (replace-regexp-in-string "[^a-z0-9]+" "-" lower)))
    (replace-regexp-in-string "\\`-\\|-\\'" "" slug)))

(defun webx-test-cdp--normalize-suite-cases (cases-form)
  "Return literal `(NAME FN)' entries from macro argument CASES-FORM."
  (let ((cases (if (eq (car-safe cases-form) 'quote)
                   (cadr cases-form)
                 cases-form)))
    (unless (and (listp cases) cases)
      (error "Expected non-empty list of (NAME FN) pairs for :cases, got %S"
             cases-form))
    cases))

;;;###autoload
(defmacro webx-test-define-e2e-suite (suite-name &rest args)
  "Define one zero-padded `ert-deftest' per case over a shared CDP fixture.
SUITE-NAME is a symbol prefix for generated test and helper names.
ARGS accepts `:cases' (literal or quoted list of `(NAME FN)'), optional
`:reset-fn' called before each case with `(TR BASE ORIGIN)', and fixture
keywords forwarded to `webx-test-cdp--start-fixture' (`:root', `:fixture',
`:setup-fn', `:requires', `:prefix', `:env-prefix', `:daemon-prefix',
`:timeout').

Indices are zero-padded so ERT's lexicographic test execution preserves
the declared case order for stateful suites.  Both the `--fg-daemon'
fixture and global browser transport start lazily on the first test
executed and shut down via `kill-emacs-hook'."
  (declare (indent 1))
  (let* ((cases-form (plist-get args :cases))
         (reset-fn (plist-get args :reset-fn))
         (fixture-args (copy-sequence args)))
    (cl-remf fixture-args :cases)
    (cl-remf fixture-args :reset-fn)
    (let* ((cases (webx-test-cdp--normalize-suite-cases cases-form))
           (width (max 2 (length (number-to-string (length cases)))))
           (idx-fmt (format "%%0%dd" width))
           (prefix (symbol-name suite-name))
           (root-form (plist-get fixture-args :root))
           (state-var (intern (format "%s--fixture-state" prefix)))
           (cov-var (intern (format "%s--coverage-scripts" prefix)))
           (cleanup-fn (intern (format "%s--fixture-cleanup" prefix)))
           (ensure-fn (intern (format "%s--ensure-fixture" prefix)))
           (idx 0)
           (test-forms nil))
      (dolist (entry cases)
        (setq idx (1+ idx))
        (let* ((label (car entry))
               (fn (cadr entry))
               (slug (webx-test-cdp--slugify-case-name label))
               (test-sym (intern (format "%s-%s-%s"
                                         prefix (format idx-fmt idx) slug)))
               (doc (format "Run %s E2E case: %s." prefix label)))
          (push
           `(ert-deftest ,test-sym ()
              ,doc
              (skip-unless (webx-test-cdp-chrome-available-p))
              (webx-test-with-browser-lease (tr)
                (let ((fix (,ensure-fn))
                      (cov-file (webx-test-cdp--env-coverage-file)))
                  ,@(when reset-fn
                      `((funcall ,reset-fn
                                 tr (plist-get fix :base)
                                 (plist-get fix :origin))))
                  (webx-test-cdp--run-case
                   #',fn tr (plist-get fix :base) (plist-get fix :origin)
                   (when cov-file
                     (lambda (scripts)
                       (push scripts ,cov-var)))))))
           test-forms)))
      `(progn
         (defvar ,state-var nil
           ,(format "Shared fixture state for `%s' E2E suite." prefix))
         (defvar ,cov-var nil
           ,(format "Collected CDP coverage batches for `%s' E2E suite." prefix))
         (defun ,cleanup-fn ()
           ,(format "Stop the shared fixture daemon for `%s'." prefix)
           (let ((cov-file (webx-test-cdp--env-coverage-file))
                 (batches ,cov-var))
             (setq ,cov-var nil)
             (when (and cov-file batches)
               (ignore-errors
                 (webx-test-cdp--flush-coverage
                  (apply #'append (nreverse batches))
                  ,root-form cov-file nil t))))
           (let ((st ,state-var))
             (setq ,state-var nil)
             (when (plist-get st :proc)
               (webx-test-cdp--stop-fixture st))))
         (defun ,ensure-fn ()
           ,(format "Lazily start and return the shared fixture for `%s'."
                    prefix)
           (add-hook 'kill-emacs-hook #',cleanup-fn)
           (when-let* ((err (plist-get ,state-var :error)))
             (signal (car err) (cdr err)))
           (let ((proc (plist-get ,state-var :proc)))
             (if (and proc (process-live-p proc))
                 ,state-var
               (condition-case err
                   (setq ,state-var
                         (webx-test-cdp--start-fixture ,@fixture-args))
                 (error
                  (setq ,state-var (list :error err))
                  (signal (car err) (cdr err)))))))
         ,@(nreverse test-forms)))))

(provide 'webx-test-cdp)
;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-test-cdp.el ends here
