;;; agent-shell-openclaw-title.el --- Name OpenClaw editor sessions -*- lexical-binding: t; -*-

(require 'agent-shell)
(require 'json)
(require 'map)
(require 'subr-x)

(defvar-local candera/openclaw-title--subscription nil)
(defvar-local candera/openclaw-title--attempt nil)

(defun candera/openclaw-title--rpc (method params callback)
  "Call METHOD with PARAMS asynchronously, passing parsed JSON to CALLBACK.
Pass nil on failure.  Do not log prompt text or raw RPC output."
  (let ((out (generate-new-buffer " *openclaw-title*"))
        (err (generate-new-buffer " *openclaw-title-errors*")))
    (condition-case nil
        (make-process
         :name "openclaw-title" :buffer out :stderr err :connection-type 'pipe
         :noquery t :coding 'utf-8-unix
         :command (list "openclaw" "gateway" "call" method "--json"
                        "--timeout" "20000" "--params" (json-serialize params))
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (let ((result
                    (unwind-protect
                        (when (and (zerop (process-exit-status proc))
                                   (buffer-live-p out))
                          (with-current-buffer out
                            (goto-char (point-min))
                            (condition-case nil
                                (json-parse-buffer :object-type 'alist
                                                   :null-object nil)
                              (error nil))))
                      (when (buffer-live-p out) (kill-buffer out))
                      (when (buffer-live-p err) (kill-buffer err)))))
               (funcall callback result)))))
      (error
       (kill-buffer out)
       (kill-buffer err)
       (funcall callback nil)))))

(defun candera/openclaw-title--unnamed-p (row)
  (and (alist-get 'sessionId row)
       (not (eq t (alist-get 'archived row)))
       (not (or (alist-get 'label row) (alist-get 'displayName row)
                (alist-get 'autoLabel row)))))

(defun candera/openclaw-title--label (cwd topic)
  (let* ((dir (directory-file-name (abbreviate-file-name (or cwd "~/"))))
         (project (if (equal dir "~") "home" (file-name-nondirectory dir)))
         (prefix (format "Emacs · %s — " (truncate-string-to-width project 32)))
         (one-line (string-trim (replace-regexp-in-string "[[:space:]]+" " " topic))))
    (concat prefix (truncate-string-to-width one-line (- 94 (string-width prefix))
                                             nil nil "…"))))

(defun candera/openclaw-title--name (key prompt finish)
  "Name the unnamed Gateway session KEY for PROMPT; call FINISH with success."
  (candera/openclaw-title--rpc
   "sessions.describe" `((key . ,key))
   (lambda (result)
     (let* ((row (alist-get 'session result))
            (canonical (alist-get 'key row))
            (id (alist-get 'sessionId row)))
       (cond
        ((not (and canonical id (string-suffix-p (concat ":" key) canonical)))
         (funcall finish nil))
        ((not (candera/openclaw-title--unnamed-p row)) (funcall finish t))
        (t
         (candera/openclaw-title--rpc
          "sessions.title.prepare"
          `((agentId . ,(or (alist-get 'agentId row) "main")) (message . ,prompt))
          (lambda (prepared)
            (let ((topic (alist-get 'title prepared)))
              ;; The utility model may be unavailable.  Use the opening line.
              (unless (and (stringp topic) (not (string-blank-p topic)))
                (setq topic (car (split-string prompt "\n" t "[[:space:]]+"))))
              (candera/openclaw-title--rpc
               "sessions.patch"
               `((key . ,canonical) (expectedSessionId . ,id) (expectedArchived . :false)
                 ;; Explicit labels always win, even if set while we were naming.
                 (autoLabel . ,(candera/openclaw-title--label
                                (alist-get 'spawnedCwd row) topic)))
               (lambda (receipt) (funcall finish (not (null receipt))))))))))))))

(defun candera/openclaw-title--on-input (event)
  (condition-case nil
      (let* ((state (agent-shell--state))
             (id (map-nested-elt state '(:session :id)))
             (prompt (map-nested-elt event '(:data :prompt))))
        (when (and (eq 'openclaw (map-nested-elt state '(:agent-config :identifier)))
                   (stringp id)
                   (string-match-p "\\`[[:xdigit:]]\\{8\\}-[[:xdigit:]-]\\{27\\}\\'" id)
                   (not (equal id candera/openclaw-title--attempt))
                   (stringp prompt)
                   (not (string-blank-p (setq prompt (string-trim prompt))))
                   (not (string-prefix-p "/" prompt)))
          (let ((buffer (current-buffer)))
            (setq candera/openclaw-title--attempt id)
            (candera/openclaw-title--name
             (concat "acp-bridge:" id) (substring prompt 0 (min 512 (length prompt)))
             (lambda (ok)
               (unless ok
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (when (equal id candera/openclaw-title--attempt)
                       (setq candera/openclaw-title--attempt nil))))))))))
    (error (message "OpenClaw: could not start automatic session naming"))))

(defun candera/openclaw-title-subscribe ()
  "Subscribe this agent-shell buffer to automatic OpenClaw session naming."
  (unless candera/openclaw-title--subscription
    (setq candera/openclaw-title--subscription
          (agent-shell-subscribe-to :shell-buffer (current-buffer)
                                    :event 'input-submitted
                                    :on-event #'candera/openclaw-title--on-input))))

(provide 'agent-shell-openclaw-title)
;;; agent-shell-openclaw-title.el ends here
