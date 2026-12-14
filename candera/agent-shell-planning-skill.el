;;; agent-shell-planning-skill.el --- Complete planning skill in agent-shell -*- lexical-binding: t; -*-

;; OpenClaw's ACP bridge currently advertises built-in commands but not skills.
;; Add only the planning project's morning command to agent-shell's completion
;; candidates. OpenClaw still handles the submitted slash command itself.

(require 'agent-shell-completion)

(defun candera/agent-shell-planning-skill-completion (original &rest args)
  "Offer /morning-process in OpenClaw shells for the planning project."
  (let* ((source (or (and (boundp 'agent-shell-completion--shell-buffer)
                          (buffer-live-p agent-shell-completion--shell-buffer)
                          agent-shell-completion--shell-buffer)
                     (agent-shell--shell-buffer :no-error t :no-create t)))
         (state (and source (buffer-local-value 'agent-shell--state source)))
         (commands (and state (map-elt state :available-commands))))
    (if (and source
             (string-prefix-p "OpenClaw" (buffer-name source))
             (file-equal-p (buffer-local-value 'default-directory source)
                           (expand-file-name "~/projects/planning/"))
             (not (seq-some (lambda (command)
                              (equal (map-elt command 'name) "morning-process"))
                            commands)))
        (unwind-protect
            (progn
              (map-put! state :available-commands
                        (append commands
                                '(((name . "morning-process")
                                   (description . "Run the planning morning process")))))
              (apply original args))
          (map-put! state :available-commands commands))
      (apply original args))))

(advice-add 'agent-shell--command-completion-at-point :around
            #'candera/agent-shell-planning-skill-completion)

(provide 'agent-shell-planning-skill)
;;; agent-shell-planning-skill.el ends here
