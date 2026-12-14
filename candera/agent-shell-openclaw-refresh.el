;;; agent-shell-openclaw-refresh.el --- Refresh OpenClaw agent-shell buffers -*- lexical-binding: t; -*-

;; Manual refresh for OpenClaw sessions used from agent-shell.
;;
;; The OpenClaw ACP bridge streams turns started by this ACP client, but
;; turns started elsewhere (e.g. the desktop app) are not pushed to it.
;; `session/load' also has a transcript fallback, but only when the
;; bridge's own ACP event ledger is incomplete.  A fresh bridge process
;; creates a new, complete ledger for the session it loads, so a normal
;; `agent-shell-reload' does not replay external turns.
;;
;; `candera/agent-shell-openclaw-refresh' works around this by loading
;; through a synthetic ACP session id while passing the real Gateway
;; session key in the `session/load' metadata.  The synthetic id has no
;; ledger, so the bridge falls back to the full Gateway transcript.
;;
;; Runs that nobody on this client started -- a background task finishing
;; and waking the agent, a cron job, a message from the desktop app --
;; are never pushed to the bridge either, so an idle shell would stay
;; stale until you pressed Super-r.  To fix that, each OpenClaw shell
;; polls its Gateway session while idle (see
;; `candera/agent-shell-openclaw--poll') and refreshes itself once the
;; transcript has grown and no run is active any more.

;;; Code:

(require 'agent-shell)
(require 'json)
(require 'map)
(require 'seq)

(defvar-local candera/agent-shell-openclaw-model nil
  "Model (\"provider/model\") of this buffer's OpenClaw gateway session.")

(defvar-local candera/agent-shell-openclaw-session-key nil
  "Gateway session key for this buffer's OpenClaw session.
Preserved across transcript refreshes, whose synthetic ACP session ids
do not appear in `openclaw sessions'.")

(defconst candera/agent-shell-openclaw--refresh-prefix "candera-refresh:"
  "Prefix for synthetic ACP session ids used by transcript refreshes.
The rest of the id is the real Gateway session key, so the mapping
survives an Emacs restart even though the bridge's in-memory session
store does not.")

(defvar candera/agent-shell-openclaw--refresh-handoff nil
  "Plist describing a pending OpenClaw transcript refresh.
Set by `candera/agent-shell-openclaw-refresh' and consumed by the next
matching agent-shell mode hook.")

(defun candera/agent-shell-openclaw--describe-key (session-id)
  "Return the `sessions.describe' key argument for ACP SESSION-ID."
  (if (string-prefix-p "agent:" session-id)
      session-id
    (concat "acp-bridge:" session-id)))

(defun candera/agent-shell-openclaw--describe-args (session-id)
  "Return the `openclaw' argv that describes the session for SESSION-ID.
Unlike `openclaw sessions --limit all', `sessions.describe' fetches one
row, so it stays fast (about 0.4s) however many sessions exist."
  (list "openclaw" "gateway" "call" "sessions.describe" "--json"
        "--timeout" "20000"
        "--params" (json-serialize
                    `((key . ,(candera/agent-shell-openclaw--describe-key
                               session-id))))))

(defun candera/agent-shell-openclaw--parse-describe-buffer ()
  "Parse the current buffer's `sessions.describe' output into a session row.
Returns the row alist, or nil if the output is not valid JSON."
  (goto-char (point-min))
  (when (search-forward "{" nil t)
    (backward-char)
    (condition-case nil
        (alist-get 'session
                   (json-parse-buffer :object-type 'alist :array-type 'list
                                      :null-object nil))
      (error nil))))

(defun candera/agent-shell-openclaw--describe-async (session-id callback)
  "Asynchronously describe the Gateway session for SESSION-ID.
Call CALLBACK with the session row alist, or nil on failure."
  (let ((out (generate-new-buffer " *openclaw-describe*" t))
        (err (generate-new-buffer " *openclaw-describe-err*" t)))
    (condition-case nil
        (make-process
         :name "openclaw-describe"
         :buffer out
         :command (candera/agent-shell-openclaw--describe-args session-id)
         :noquery t
         :stderr err
         :connection-type 'pipe
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (let ((row (unwind-protect
                            (when (and (zerop (process-exit-status proc))
                                       (buffer-live-p out))
                              (with-current-buffer out
                                (candera/agent-shell-openclaw--parse-describe-buffer)))
                          (when (buffer-live-p out) (kill-buffer out))
                          (when (buffer-live-p err) (kill-buffer err)))))
               (with-demoted-errors "openclaw describe callback error: %S"
                 (funcall callback row))))))
      (error
       (kill-buffer out)
       (kill-buffer err)
       (funcall callback nil)))))

(defun candera/agent-shell-openclaw--lookup-session-key (session-id)
  "Return the Gateway session key for SESSION-ID, or nil.
Refresh ids carry their key after
`candera/agent-shell-openclaw--refresh-prefix'.  A session attached to an
existing Gateway session (e.g. a desktop-app dashboard session) reports
the full session key as its ACP session id, so an id starting with
\"agent:\" is already the key.  Ordinary ACP session ids are resolved
with one `sessions.describe' call.

This blocks Emacs for the duration of the call, so use it only from
interactive commands, never from hooks or event handlers; those should
use `candera/agent-shell-openclaw--describe-async'."
  (cond
   ((string-prefix-p candera/agent-shell-openclaw--refresh-prefix session-id)
    (substring session-id
               (length candera/agent-shell-openclaw--refresh-prefix)))
   ((string-prefix-p "agent:" session-id)
    session-id)
   (t
    (with-temp-buffer
      (let ((argv (candera/agent-shell-openclaw--describe-args session-id)))
        (when (zerop (apply #'call-process (car argv) nil (list t nil) nil
                            (cdr argv)))
          (alist-get 'key
                     (candera/agent-shell-openclaw--parse-describe-buffer))))))))

(defun candera/agent-shell-openclaw--apply-model (buffer session-key row)
  "Apply ROW's model to BUFFER, recording SESSION-KEY.
Returns non-nil when the buffer's model changed."
  (let ((provider (alist-get 'modelProvider row))
        (model (alist-get 'model row)))
    (when (and model (buffer-live-p buffer))
      (with-current-buffer buffer
        (setq candera/agent-shell-openclaw-session-key session-key)
        (let ((new (if provider
                       (concat provider "/" model)
                     model)))
          (unless (equal new candera/agent-shell-openclaw-model)
            (setq candera/agent-shell-openclaw-model new)
            (agent-shell--update-header-and-mode-line)
            t))))))

(defun candera/agent-shell-openclaw--refresh-model (&optional buffer)
  "Asynchronously look up the gateway model for OpenClaw shell BUFFER.
Never blocks Emacs: the session is resolved with a single async
`sessions.describe' call, whether or not its key is already known."
  (let* ((buffer (or buffer (current-buffer)))
         (session-id
          (with-current-buffer buffer
            (and (derived-mode-p 'agent-shell-mode)
                 (eq (map-nested-elt (agent-shell--state)
                                     '(:agent-config :identifier))
                     'openclaw)
                 (or candera/agent-shell-openclaw-session-key
                     (map-nested-elt (agent-shell--state)
                                     '(:session :id)))))))
    (when (stringp session-id)
      (candera/agent-shell-openclaw--describe-async
       (if (string-prefix-p candera/agent-shell-openclaw--refresh-prefix
                            session-id)
           (substring session-id
                      (length candera/agent-shell-openclaw--refresh-prefix))
         session-id)
       (lambda (row)
         (when-let* ((key (alist-get 'key row))
                     ((buffer-live-p buffer)))
           (candera/agent-shell-openclaw--apply-model buffer key row)))))))

(defun candera/agent-shell-openclaw-refresh ()
  "Refresh this OpenClaw shell from its Gateway session transcript.
Turns started in the OpenClaw desktop app or another client are not
streamed to an existing ACP client.  Reload through a synthetic ACP
session id so the bridge uses its transcript fallback and renders the
full Gateway conversation, including those external turns.

The shell's real Gateway session key is preserved buffer-locally, so
subsequent prompts and refreshes keep using the same session."
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in an agent-shell buffer"))
  (unless (eq (map-nested-elt (agent-shell--state)
                              '(:agent-config :identifier))
              'openclaw)
    (user-error "Not an OpenClaw agent-shell"))
  (when (agent-shell--active-requests-p (agent-shell--state))
    (user-error "OpenClaw is busy; wait for the current turn to finish"))
  (let* ((session-id (map-nested-elt (agent-shell--state) '(:session :id)))
         (session-key
          (or candera/agent-shell-openclaw-session-key
              (candera/agent-shell-openclaw--lookup-session-key session-id))))
    (unless session-key
      (user-error "Could not resolve this shell's OpenClaw session key"))
    (setq candera/agent-shell-openclaw--refresh-handoff
          (list :buffer-name (buffer-name)
                :session-key session-key
                :synthetic-id
                (concat candera/agent-shell-openclaw--refresh-prefix
                        session-key)
                :verbosity agent-shell-session-restore-verbosity))
    (agent-shell-restart
     :session-id (plist-get candera/agent-shell-openclaw--refresh-handoff
                            :synthetic-id))))

(defun candera/agent-shell-openclaw--apply-refresh-handoff ()
  "Apply a pending transcript refresh to the current shell, if any.
The replacement shell must load through a synthetic ACP session id with
the real Gateway key in `session/load' metadata; that forces the
bridge's transcript fallback instead of its ACP-only event ledger."
  (when-let* ((handoff candera/agent-shell-openclaw--refresh-handoff)
              ((equal (buffer-name) (plist-get handoff :buffer-name)))
              ((eq (map-nested-elt (agent-shell--state)
                                   '(:agent-config :identifier))
                   'openclaw))
              ((equal (map-elt (agent-shell--state) :resume-session-id)
                      (plist-get handoff :synthetic-id))))
    (setq candera/agent-shell-openclaw--refresh-handoff nil)
    (setq-local candera/agent-shell-openclaw-session-key
                (plist-get handoff :session-key))
    (let ((original-verbosity (plist-get handoff :verbosity))
          (original-config (map-elt (agent-shell--state) :agent-config))
          (config-copy (copy-alist
                        (map-elt (agent-shell--state) :agent-config)))
          (done nil)
          (tokens nil))
      (setf (alist-get :session-meta config-copy)
            (list (cons 'sessionKey (plist-get handoff :session-key))
                  (cons 'requireExistingSession t)))
      (setq-local agent-shell-session-restore-verbosity 'full)
      (map-put! (agent-shell--state) :agent-config config-copy)
      (cl-labels
          ((restore-settings (_event)
             (unless done
               (setq done t)
               (when (buffer-live-p (current-buffer))
                 (setq-local agent-shell-session-restore-verbosity
                             original-verbosity)
                 (map-put! (agent-shell--state)
                           :agent-config original-config))
               (dolist (token tokens)
                 (ignore-errors
                   (agent-shell-unsubscribe :subscription token))))))
        (dolist (event '(session-restored init-finished error clean-up))
          (push (agent-shell-subscribe-to
                 :shell-buffer (current-buffer)
                 :event event
                 :on-event (lambda (event)
                             (restore-settings event)))
                tokens))))))

;;;; Idle polling for runs the bridge does not stream

(defcustom candera/agent-shell-openclaw-auto-refresh t
  "Non-nil means idle OpenClaw shells refresh when their session changes.
The Gateway transcript is polled while the shell is idle; if it grew
(for instance because a background task finished and the agent
responded) and no run is active, the shell is refreshed as if by
`candera/agent-shell-openclaw-refresh'.  A refresh replaces the buffer,
so it is postponed while there is unsent text at the prompt."
  :type 'boolean
  :group 'agent-shell)

(defcustom candera/agent-shell-openclaw-poll-interval 10
  "Seconds between Gateway polls of an idle OpenClaw shell."
  :type 'number
  :group 'agent-shell)

(defvar-local candera/agent-shell-openclaw--poll-timer nil
  "Timer polling this shell's Gateway session for outside activity.")

(defvar-local candera/agent-shell-openclaw--poll-pending nil
  "Non-nil while a poll of this shell's Gateway session is in flight.")

(defvar-local candera/agent-shell-openclaw--message-baseline nil
  "Gateway transcript message count this shell has already displayed.
Nil means unknown; the next poll records it without refreshing.")

(defun candera/agent-shell-openclaw--rpc-async (method params callback)
  "Call Gateway METHOD with PARAMS asynchronously.
CALLBACK receives the parsed JSON alist (JSON false and null are nil), or
nil on failure.  Never blocks Emacs."
  (let ((out (generate-new-buffer " *openclaw-rpc*" t))
        (err (generate-new-buffer " *openclaw-rpc-err*" t)))
    (condition-case nil
        (make-process
         :name "openclaw-rpc"
         :buffer out
         :command (list "openclaw" "gateway" "call" method "--json"
                        "--timeout" "20000"
                        "--params" (json-serialize params))
         :noquery t
         :stderr err
         :connection-type 'pipe
         :coding 'utf-8-unix
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (let ((result
                    (unwind-protect
                        (when (and (zerop (process-exit-status proc))
                                   (buffer-live-p out))
                          (with-current-buffer out
                            (goto-char (point-min))
                            (when (search-forward "{" nil t)
                              (backward-char)
                              (condition-case nil
                                  (json-parse-buffer :object-type 'alist
                                                     :array-type 'list
                                                     :null-object nil
                                                     :false-object nil)
                                (error nil)))))
                      (when (buffer-live-p out) (kill-buffer out))
                      (when (buffer-live-p err) (kill-buffer err)))))
               (with-demoted-errors "openclaw rpc callback error: %S"
                 (funcall callback result))))))
      (error
       (kill-buffer out)
       (kill-buffer err)
       (funcall callback nil)))))

(defun candera/agent-shell-openclaw--poll-handle (total active)
  "Act on a poll result in the current shell buffer.
TOTAL is the Gateway transcript's message count and ACTIVE is non-nil
while a run is in progress.  Refresh once the transcript has grown and
the run that grew it is over."
  (cond
   ;; The user started a turn while the poll was in flight; that turn
   ;; is streamed, and `turn-complete' will re-baseline.
   ((agent-shell--active-requests-p (agent-shell--state)) nil)
   ((null candera/agent-shell-openclaw--message-baseline)
    (setq candera/agent-shell-openclaw--message-baseline total))
   ;; Wait for the run to end so we refresh once, with the whole answer.
   (active nil)
   ((= total candera/agent-shell-openclaw--message-baseline) nil)
   ;; Refreshing replaces the buffer and would lose a half-typed prompt.
   ;; Leave the baseline alone so the next poll tries again.
   ((agent-shell--input) nil)
   (t
    (setq candera/agent-shell-openclaw--message-baseline total)
    (message "OpenClaw: session has new activity; refreshing %s" (buffer-name))
    (condition-case err
        (candera/agent-shell-openclaw-refresh)
      (user-error (message "OpenClaw auto-refresh skipped: %s"
                           (error-message-string err)))))))

(defun candera/agent-shell-openclaw--poll (buffer)
  "Poll BUFFER's Gateway session for activity this client did not stream."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and candera/agent-shell-openclaw-auto-refresh
                 (derived-mode-p 'agent-shell-mode)
                 candera/agent-shell-openclaw-session-key
                 (not candera/agent-shell-openclaw--poll-pending)
                 (not candera/agent-shell-openclaw--refresh-handoff)
                 (not (agent-shell--active-requests-p (agent-shell--state))))
        (setq candera/agent-shell-openclaw--poll-pending t)
        (candera/agent-shell-openclaw--rpc-async
         "chat.history"
         `((sessionKey . ,candera/agent-shell-openclaw-session-key)
           (limit . 1))
         (lambda (result)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (setq candera/agent-shell-openclaw--poll-pending nil)
               (let ((total (alist-get 'totalMessages result))
                     (active (alist-get 'hasActiveRun
                                        (alist-get 'sessionInfo result))))
                 (when (integerp total)
                   (candera/agent-shell-openclaw--poll-handle
                    total active)))))))))))

(defun candera/agent-shell-openclaw--start-polling ()
  "Start (or restart) idle polling for the current OpenClaw shell."
  (when (timerp candera/agent-shell-openclaw--poll-timer)
    (cancel-timer candera/agent-shell-openclaw--poll-timer))
  (setq candera/agent-shell-openclaw--message-baseline nil
        candera/agent-shell-openclaw--poll-pending nil)
  (let* ((buffer (current-buffer))
         (interval (max 2 candera/agent-shell-openclaw-poll-interval))
         timer)
    (setq timer
          (run-with-timer
           interval interval
           (lambda ()
             (if (buffer-live-p buffer)
                 (candera/agent-shell-openclaw--poll buffer)
               (cancel-timer timer)))))
    (setq candera/agent-shell-openclaw--poll-timer timer)
    (add-hook 'kill-buffer-hook
              (lambda ()
                (when (timerp candera/agent-shell-openclaw--poll-timer)
                  (cancel-timer candera/agent-shell-openclaw--poll-timer)))
              nil t)))

(advice-add
 'agent-shell--current-model-id :around
 (lambda (orig state)
   (or (funcall orig state)
       (and (eq (map-nested-elt state '(:agent-config :identifier)) 'openclaw)
            candera/agent-shell-openclaw-model))))

(defun candera/agent-shell-openclaw--on-event (_event)
  "Handle an OpenClaw shell event.
`_EVENT' is the event alist supplied by `agent-shell-subscribe-to'.
Besides refreshing the model, forget the polling baseline: a finished
turn adds messages this shell has just streamed, so only growth after
this point is news."
  (setq candera/agent-shell-openclaw--message-baseline nil)
  (candera/agent-shell-openclaw--refresh-model (current-buffer))
  (candera/agent-shell-openclaw--poll (current-buffer)))

(defun candera/agent-shell-openclaw--bind-refresh-key ()
  "Bind Super-r in this shell if its agent is OpenClaw."
  (when (eq (map-nested-elt (agent-shell--state) '(:agent-config :identifier))
            'openclaw)
    (let ((keymap (make-sparse-keymap)))
      (set-keymap-parent keymap (current-local-map))
      (define-key keymap (kbd "s-r") #'candera/agent-shell-openclaw-refresh)
      (use-local-map keymap))))

(add-hook 'agent-shell-mode-hook
          #'candera/agent-shell-openclaw--bind-refresh-key)

(add-hook 'agent-shell-mode-hook
          #'candera/agent-shell-openclaw--apply-refresh-handoff)

(add-hook 'agent-shell-mode-hook
          (lambda ()
            (when (eq (map-nested-elt (agent-shell--state)
                                      '(:agent-config :identifier))
                      'openclaw)
              (candera/agent-shell-openclaw--start-polling))))

(add-hook 'agent-shell-mode-hook
          (lambda ()
            (dolist (event '(init-finished turn-complete))
              (agent-shell-subscribe-to
               :shell-buffer (current-buffer)
               :event event
               :on-event #'candera/agent-shell-openclaw--on-event))))

(provide 'agent-shell-openclaw-refresh)
;;; agent-shell-openclaw-refresh.el ends here
