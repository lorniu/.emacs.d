;;; -*- lexical-binding: t -*-

;;; Code:

(xzz gptel
  :ref "karthink/gptel"
  :config
  (setq gptel-default-mode 'org-mode
        gptel-expert-commands t
        gptel-prompt-prefix-alist '((markdown-mode . "## ")
                                    (org-mode . "** ")
                                    (text-mode . "## ")))

  (defun:hook gptel-mode-hook/indent ()
    (toggle-truncate-lines -1)
    (when (and (derived-mode-p 'org-mode)
               (bound-and-true-p org-indent-mode))
      (org-indent-mode -1)))

  (define-key gptel-mode-map (kbd "C-<return>") #'gptel-send))

(defun im/gptel-mark-region-role (start end role)
  "Mark region from START to END with the llm or user role."
  (interactive (list (region-beginning) (region-end)
                     (completing-read "Mark region role as: " '(response prompt ignore))))
  (if (or (not transient-mark-mode)
          (use-region-p))
      (with-silent-modifications
        (if (equal role "prompt")
            (remove-text-properties start end '(gptel))
          (put-text-property start end 'gptel (intern role)))
        (message "Region marked as %s" role))
    (message "No region specified, action canceled")))

(xzz agent-shell
  :bind (("C-c A"   . agent-shell)
         ("C-c C-A" . agent-shell-new-shell))
  :init
  (setq agent-shell-preferred-agent-config '(preselect . deepseek)
        agent-shell-session-restore-verbosity 'minimal ;; dsh ACP lacks session/load; minimal uses session/resume.
        agent-shell-deepseek-default-config-options
        `(("model" . ,(json-encode (list "deepseek-account" "deepseek-flash")))
          ("reasoning_effort" . "high")))
  (setq agent-shell-show-cost-indicator t)
  ;; Ask for new/resumed session on start; use 'new to always start fresh.
  (setq agent-shell-session-strategy 'prompt)
  ;; Keep the shell visible when following file links.
  (setq agent-shell-file-display-action '((display-buffer-reuse-window display-buffer-pop-up-window)))
  :config
  (require 'agent-shell-attention)
  (setopt agent-shell-attention-render-function #'agent-shell-attention-render-active)
  (setopt agent-shell-attention-notify-function #'agent-shell-attention-notify-default)
  (agent-shell-attention-mode 1))
