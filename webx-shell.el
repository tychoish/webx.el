;;; webx-shell.el --- Multiplexed WebSocket shell/REPL protocol -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, hypermedia, tools
;; URL: https://github.com/tychoish/webx.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Session-backed REPL/shell protocol multiplexed over `webx-server'
;; WebSocket topic channels (`shell:<id>').  Downstream apps such as
;; `orgx-web' supply adapter callbacks (`:on-submit', `:on-complete',
;; `:on-list-sessions', `:on-switch', `:on-create') without duplicating
;; socket framing or transcript buffering.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'webx)
(require 'webx-server)

(defcustom webx-shell-transcript-limit 500
  "Maximum number of transcript entries retained per shell session."
  :type 'natnum
  :group 'webx)

(cl-defstruct (webx-shell-session
               (:constructor webx-shell-session--create))
  "State of one multiplexed shell session."
  (id "" :documentation "Session identifier string.")
  (title "" :documentation "Human-readable session title.")
  (prompt "> " :documentation "Current prompt label.")
  (status "ready" :documentation "Session status string.")
  (transcript nil :documentation "List of transcript entry plists (oldest first).")
  (meta nil :documentation "Arbitrary adapter metadata plist."))

(cl-defstruct (webx-shell
               (:constructor webx-shell--create))
  "Adapter-backed shell registry bound to a `webx-ws-hub'."
  (name "default" :documentation "Shell controller name.")
  (hub nil :documentation "Optional `webx-ws-hub' for broadcasts.")
  (prev-on-message nil
                   :documentation "Hub `on-message' displaced by `webx-shell-attach-hub'.")
  (hub-wrapper nil
               :documentation "Wrapper lambda installed by `webx-shell-attach-hub'.")
  (sessions (make-hash-table :test #'equal)
            :documentation "Map from session ID string to `webx-shell-session'.")
  (active-session-id nil :documentation "Default active session ID.")
  (on-submit nil :documentation "Callback (SESSION INPUT SHELL) on submit.")
  (on-complete nil :documentation "Callback (SESSION PREFIX SHELL) -> candidates.")
  (on-list-sessions nil :documentation "Optional callback (SHELL) -> session plists.")
  (on-switch nil :documentation "Optional callback (SESSION SHELL) on switch.")
  (on-create nil :documentation "Optional callback (TITLE SHELL) -> session ID/plist.")
  (seq-counter 0 :documentation "Monotonic transcript sequence counter.")
  (id-counter 0 :documentation "Monotonic session ID counter."))

(cl-defun webx-shell-create (&key (name "default") hub on-submit on-complete
                                  on-list-sessions on-switch on-create)
  "Create and return a `webx-shell' controller named NAME.
HUB is an optional `webx-ws-hub' for broadcasting `shell:output'
events.  ON-SUBMIT, ON-COMPLETE, ON-LIST-SESSIONS, ON-SWITCH, and
ON-CREATE customize session behavior."
  (webx-shell--create
   :name name
   :hub hub
   :on-submit on-submit
   :on-complete on-complete
   :on-list-sessions on-list-sessions
   :on-switch on-switch
   :on-create on-create))

(defun webx-shell-topic (session-id)
  "Return the WebSocket topic string for SESSION-ID."
  (concat "shell:" session-id))

(defun webx-shell--session-summary (session)
  "Serialize SESSION to a JSON-encodable plist.
Includes `:meta' when SESSION carries adapter metadata."
  (let ((base (list :id (webx-shell-session-id session)
                    :title (webx-shell-session-title session)
                    :prompt (webx-shell-session-prompt session)
                    :status (webx-shell-session-status session)
                    :count (length (webx-shell-session-transcript session))))
        (meta (webx-shell-session-meta session)))
    (if meta
        (append base (list :meta meta))
      base)))

(cl-defun webx-shell-create-session (shell &key id title (prompt "> ") meta)
  "Create a new session in SHELL and return it.
Optional ID, TITLE, PROMPT, and META override defaults."
  (let* ((sid (or id (format "s%d" (cl-incf (webx-shell-id-counter shell)))))
         (session (webx-shell-session--create
                   :id sid
                   :title (or title (format "Session %s" sid))
                   :prompt prompt
                   :status "ready"
                   :meta meta)))
    (setf (map-elt (webx-shell-sessions shell) sid) session)
    (unless (webx-shell-active-session-id shell)
      (setf (webx-shell-active-session-id shell) sid))
    session))

(defun webx-shell-get-session (shell session-id)
  "Return the session with SESSION-ID from SHELL, or nil."
  (when session-id
    (map-elt (webx-shell-sessions shell) session-id)))

(defun webx-shell-list-sessions (shell)
  "Return a list of summary plists for all sessions in SHELL."
  (if-let* ((cb (webx-shell-on-list-sessions shell)))
      (funcall cb shell)
    (seq-map #'webx-shell--session-summary
             (map-values (webx-shell-sessions shell)))))

(defun webx-shell-switch-session (shell session-id)
  "Switch SHELL's active session to SESSION-ID and return it.
Signals `user-error' if SESSION-ID is unknown."
  (let ((session (webx-shell-get-session shell session-id)))
    (unless session
      (user-error "Unknown shell session: %s" session-id))
    (setf (webx-shell-active-session-id shell) session-id)
    (when-let* ((cb (webx-shell-on-switch shell)))
      (funcall cb session shell))
    session))

(cl-defun webx-shell-append-output (shell session-id text
                                          &key (kind "output") status prompt)
  "Append TEXT entry of KIND to SESSION-ID's transcript in SHELL.
Caps transcript length at `webx-shell-transcript-limit', updates
optional STATUS and PROMPT, and broadcasts `shell:output' over
`shell:SESSION-ID' when a hub is attached."
  (let ((session (webx-shell-get-session shell session-id)))
    (unless session
      (user-error "Unknown shell session: %s" session-id))
    (when status
      (setf (webx-shell-session-status session) status))
    (when prompt
      (setf (webx-shell-session-prompt session) prompt))
    (let* ((seq-num (cl-incf (webx-shell-seq-counter shell)))
           (entry (list :seq seq-num
                        :kind kind
                        :text text
                        :prompt (webx-shell-session-prompt session)
                        :status (webx-shell-session-status session)))
           (updated (append (webx-shell-session-transcript session) (list entry)))
           (overflow (- (length updated) webx-shell-transcript-limit)))
      (setf (webx-shell-session-transcript session)
            (if (> overflow 0) (nthcdr overflow updated) updated))
      (when-let* ((hub (webx-shell-hub shell)))
        (webx-ws-broadcast
         hub
         (webx-shell-topic session-id)
         (append (list :type "shell:output" :session session-id) entry)))
      entry)))

(defun webx-shell--reply (hub client payload)
  "Send PAYLOAD to CLIENT via HUB when both are present."
  (when (and hub client)
    (webx-ws-send hub client payload))
  payload)

(defun webx-shell--handle-submit (shell client hub msg)
  "Handle a `shell:submit' MSG from CLIENT in SHELL."
  (let* ((sid (or (plist-get msg :session) (webx-shell-active-session-id shell)))
         (input (or (plist-get msg :input) ""))
         (session (webx-shell-get-session shell sid)))
    (if (not session)
        (webx-shell--reply hub client
                           (list :type "shell:error"
                                 :session sid
                                 :error (format "Unknown session: %s" sid)))
      (webx-shell-append-output shell sid input :kind "input")
      (when-let* ((cb (webx-shell-on-submit shell)))
        (condition-case err
            (let ((out (funcall cb session input shell)))
              (when (stringp out)
                (webx-shell-append-output shell sid out :kind "output")))
          (error
           (webx-shell-append-output shell sid (error-message-string err)
                                     :kind "error" :status "error")))))))

(defun webx-shell--handle-complete (shell client hub msg)
  "Handle a `shell:complete' MSG from CLIENT in SHELL."
  (let* ((sid (or (plist-get msg :session) (webx-shell-active-session-id shell)))
         (prefix (or (plist-get msg :prefix) ""))
         (req-id (plist-get msg :id))
         (session (webx-shell-get-session shell sid))
         (cb (webx-shell-on-complete shell))
         (candidates (if (and session cb)
                         (condition-case nil
                             (funcall cb session prefix shell)
                           (error nil))
                       nil)))
    (webx-shell--reply
     hub client
     (list :type "shell:completions"
           :id req-id
           :session sid
           :prefix prefix
           :candidates (vconcat candidates)))))

(defun webx-shell--handle-switch (shell client hub msg)
  "Handle a `shell:switch' MSG from CLIENT in SHELL."
  (let ((sid (plist-get msg :session)))
    (condition-case err
        (let ((session (webx-shell-switch-session shell sid)))
          (when (and hub client)
            (webx-ws-subscribe hub client (webx-shell-topic sid)))
          (webx-shell--reply
           hub client
           (list :type "shell:switched"
                 :session (webx-shell--session-summary session)
                 :transcript (vconcat (webx-shell-session-transcript session)))))
      (error
       (webx-shell--reply hub client
                          (list :type "shell:error"
                                :session sid
                                :error (error-message-string err)))))))

(defun webx-shell--resolve-created-session (shell title)
  "Create or resolve a session titled TITLE via SHELL's adapter."
  (let ((custom (when-let* ((cb (webx-shell-on-create shell)))
                  (funcall cb title shell))))
    (cond
     ((webx-shell-session-p custom) custom)
     ((stringp custom)
      (or (webx-shell-get-session shell custom)
          (webx-shell-create-session shell :id custom :title title)))
     (t (webx-shell-create-session shell :title title)))))

(defun webx-shell--handle-create (shell client hub msg)
  "Handle a `shell:create' MSG from CLIENT in SHELL."
  (let* ((title (plist-get msg :title))
         (session (webx-shell--resolve-created-session shell title))
         (sid (webx-shell-session-id session)))
    (when (and hub client)
      (webx-ws-subscribe hub client (webx-shell-topic sid)))
    (webx-shell--reply
     hub client
     (list :type "shell:sessions"
           :active sid
           :sessions (vconcat (webx-shell-list-sessions shell))))))

(defun webx-shell-handle-message (shell client text &optional hub)
  "Parse and dispatch shell JSON frame TEXT for SHELL and CLIENT.
HUB defaults to `(webx-shell-hub shell)'.  Returns non-nil when
the frame type was handled."
  (let* ((target-hub (or hub (webx-shell-hub shell)))
         (msg (ignore-errors
                (json-parse-string text
                                   :object-type 'plist
                                   :array-type 'list
                                   :null-object nil
                                   :false-object :false)))
         (type (and (plist-member msg :type) (plist-get msg :type))))
    (pcase type
      ("shell:submit"
       (webx-shell--handle-submit shell client target-hub msg)
       t)
      ("shell:complete"
       (webx-shell--handle-complete shell client target-hub msg)
       t)
      ("shell:sessions"
       (webx-shell--reply
        target-hub client
        (list :type "shell:sessions"
              :active (webx-shell-active-session-id shell)
              :sessions (vconcat (webx-shell-list-sessions shell))))
       t)
      ("shell:switch"
       (webx-shell--handle-switch shell client target-hub msg)
       t)
      ("shell:create"
       (webx-shell--handle-create shell client target-hub msg)
       t)
      (_ nil))))

(defun webx-shell-broadcast (shell session-id payload)
  "Broadcast PAYLOAD on SESSION-ID's topic when SHELL has a hub.
Returns the number of clients reached, or 0 when detached."
  (if-let* ((hub (webx-shell-hub shell)))
      (webx-ws-broadcast hub (webx-shell-topic session-id) payload)
    0))

(defun webx-shell-clear-session (shell session-id)
  "Clear SESSION-ID's transcript in SHELL and broadcast `shell:cleared'.
Signals `user-error' if SESSION-ID is unknown.  Returns SESSION."
  (let ((session (webx-shell-get-session shell session-id)))
    (unless session
      (user-error "Unknown shell session: %s" session-id))
    (setf (webx-shell-session-transcript session) nil)
    (webx-shell-broadcast shell session-id
                          (list :type "shell:cleared" :session session-id))
    session))

(defun webx-shell-attach-hub (shell hub)
  "Attach SHELL to WebSocket HUB, chaining any existing `on-message'.
Tracks the previous `on-message' and installed wrapper so
`webx-shell-detach-hub' can restore the hub cleanly."
  (when (webx-shell-hub shell)
    (webx-shell-detach-hub shell))
  (let* ((previous (webx-ws-hub-on-message hub))
         (wrapper (lambda (client text h)
                    (unless (webx-shell-handle-message shell client text h)
                      (when previous
                        (funcall previous client text h))))))
    (setf (webx-shell-hub shell) hub)
    (setf (webx-shell-prev-on-message shell) previous)
    (setf (webx-shell-hub-wrapper shell) wrapper)
    (setf (webx-ws-hub-on-message hub) wrapper))
  shell)

(defun webx-shell-detach-hub (shell)
  "Detach SHELL from its attached WebSocket hub.
Restores the previous `on-message' handler if SHELL's wrapper is
still installed, clears hub tracking slots, and returns SHELL."
  (let ((hub (webx-shell-hub shell))
        (previous (webx-shell-prev-on-message shell))
        (wrapper (webx-shell-hub-wrapper shell)))
    (when (and hub wrapper (eq (webx-ws-hub-on-message hub) wrapper))
      (setf (webx-ws-hub-on-message hub) previous))
    (setf (webx-shell-hub shell) nil)
    (setf (webx-shell-prev-on-message shell) nil)
    (setf (webx-shell-hub-wrapper shell) nil))
  shell)

(provide 'webx-shell)

;; Local Variables:
;; package-lint-main-file: "webx.el"
;; End:
;;; webx-shell.el ends here
