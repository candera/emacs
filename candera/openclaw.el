;;; openclaw.el --- agent-shell entry points for the main OpenClaw gateway -*- lexical-binding: t; -*-

;; Successor to openclaw-trial.el.  Talks to the always-on gateway on the MacBook
;; (the OpenClaw.app service, loopback port 18789) through the `openclaw acp' bridge.
;; The session's working directory is the directory you pick, so the agent's file
;; tools operate on that real directory on the MacBook, not on a scratch workspace.
;;
;; Usage:
;;   (load "~/projects/ai-setup/openclaw.el")
;;   M-x openclaw-start          on the MacBook; prompts for the project directory
;;   M-x openclaw-start-remote   from another laptop over SSH/TRAMP
;;   C-u M-x openclaw-start      resume an existing ACP session id
;;
;; Models: pick with the agent-shell model command, or `/model ergo' (aliases:
;; sonnet, opus, ergo, kimi, gpt; see main-gateway/openclaw.bedrock.patch.json5).

(require 'agent-shell)
(require 'agent-shell-openclaw)
(require 'tramp)

(defcustom openclaw-executable "/Users/candera/.openclaw/bin/openclaw"
  "Absolute path of the app-managed `openclaw' CLI on the gateway host.
The OpenClaw app installs it here but does not put it on PATH."
  :type 'file
  :group 'openclaw)

(defcustom openclaw-remote-ssh-host "candera@gondolin.tail2e6b80.ts.net"
  "SSH destination of the MacBook that runs the gateway, for `openclaw-start-remote'."
  :type 'string
  :group 'openclaw)

(defcustom openclaw-default-directory "~/projects/"
  "Directory the prompt starts in when choosing a project directory.
For `openclaw-start-remote' this is a path on the MacBook."
  :type 'directory
  :group 'openclaw)

(defun openclaw--start (workspace &optional session-id)
  "Start an agent shell in WORKSPACE, optionally resuming SESSION-ID.
WORKSPACE is a local directory, or a TRAMP path to the gateway host."
  (let* ((agent-shell-cwd-function (lambda () workspace))
         (agent-shell-session-strategy 'new)
         ;; The gateway wants the host-local path, not the TRAMP one.
         (agent-shell-path-resolver-function
          (lambda (path) (or (file-remote-p path 'localname) path)))
         (command (list openclaw-executable "acp"))
         (config (agent-shell-openclaw-make-agent-config)))
    (setf (alist-get :client-maker config)
          (lambda (buffer)
            (let ((agent-shell-openclaw-acp-command command)
                  (agent-shell-openclaw-environment nil))
              (agent-shell-openclaw-make-client :buffer buffer))))
    (let ((buffer (agent-shell-start :config config :session-id session-id)))
      (when session-id
        (with-current-buffer buffer
          (setq-local agent-shell-session-restore-verbosity 'full)))
      buffer)))

;;;###autoload
(defun openclaw-start (&optional session-id)
  "Open an agent shell on the main gateway, working in a directory you choose.
With a prefix argument, prompt for an ACP SESSION-ID to resume."
  (interactive (list (when current-prefix-arg (read-string "ACP session ID: "))))
  (let ((dir (read-directory-name "OpenClaw working directory: "
                                  (expand-file-name openclaw-default-directory)
                                  nil t)))
    (openclaw--start (file-name-as-directory (expand-file-name dir)) session-id)))

;;;###autoload
(defun openclaw-start-remote (&optional session-id)
  "Open an agent shell on the MacBook's gateway from another machine, over SSH.
Prompts for the working directory on the MacBook.  With a prefix argument,
prompt for an ACP SESSION-ID to resume."
  (interactive (list (when current-prefix-arg (read-string "ACP session ID: "))))
  (let* ((prefix (format "/ssh:%s:" openclaw-remote-ssh-host))
         (dir (read-directory-name "OpenClaw working directory (on MacBook): "
                                   (concat prefix openclaw-default-directory)
                                   nil t)))
    (openclaw--start (file-name-as-directory dir) session-id)))

(provide 'openclaw)
;;; openclaw.el ends here
