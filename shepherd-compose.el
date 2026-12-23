;;; shepherd-compose.el --- Write multiline prompts  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'shepherd-transcript)
(declare-function shepherd--current-session "shepherd" ())
(declare-function shepherd-send "shepherd" (text))
(declare-function shepherd-attach-buffer "shepherd" (buffer))
(declare-function shepherd-detach-buffer "shepherd" ())

(defvar shepherd--compose-drafts (make-hash-table :test #'eq :weakness 'key)
  "Drafts from killed composers, retained while their sessions are live.")

(defun shepherd-compose--header ()
  "Show the target and staged buffers without adding text to the prompt."
  (when shepherd--session
    (format " %s · C-c C-c send · C-c C-k leave · C-c b/B attach/detach: %s"
            (shepherd-session-label shepherd--session)
            (mapconcat (lambda (b) (or (buffer-name b) "(closed buffer)"))
                       (shepherd-session-prompt-buffers shepherd--session) ", "))))

(defun shepherd-compose--save ()
  "Preserve this session's draft when killing the composer."
  (when (and shepherd--session (not (eq (shepherd-session-status shepherd--session) 'stopped)))
    (save-restriction
      (widen)
      (unless (zerop (buffer-size))
        (puthash shepherd--session (buffer-substring-no-properties (point-min) (point-max))
                 shepherd--compose-drafts)))))

(defun shepherd-compose-send ()
  "Send the draft using the same queue and attachments as `shepherd-send'."
  (interactive)
  (when (eq (shepherd-session-status (shepherd--current-session)) 'stopped)
    (user-error "This Shepherd session has stopped"))
  (when (buffer-narrowed-p) (user-error "Widen the draft before sending"))
  (let ((draft (current-buffer)) (window (selected-window))
        (text (buffer-substring-no-properties (point-min) (point-max))))
    (when (string-blank-p text) (user-error "Empty prompt"))
    (unless (shepherd-send text) (user-error "Prompt not sent; draft retained"))
    (when (buffer-live-p draft)
      (with-current-buffer draft (erase-buffer))
      (when (and (window-live-p window) (eq (window-buffer window) draft))
        (quit-window nil window)))))

(defvar-keymap shepherd-compose-mode-map
  "C-c C-c" #'shepherd-compose-send
  "C-c C-k" #'quit-window
  "C-c b" #'shepherd-attach-buffer
  "C-c B" #'shepherd-detach-buffer)

(define-derived-mode shepherd-compose-mode text-mode "Shepherd Compose"
  "Write a prompt.  Send with \\[shepherd-compose-send] or leave with \\[quit-window]."
  (setq-local header-line-format '(:eval (shepherd-compose--header)))
  (add-hook 'kill-buffer-hook #'shepherd-compose--save nil t))

(defun shepherd-compose (&optional session)
  "Open or resume the draft for SESSION, defaulting to the current chat."
  (interactive)
  (let* ((target (or session (shepherd--current-session)))
         (buffer (cl-find-if (lambda (b)
                               (and (eq (buffer-local-value 'major-mode b) 'shepherd-compose-mode)
                                    (eq (buffer-local-value 'shepherd--session b) target)))
                             (buffer-list))))
    (unless buffer
      (setq buffer (generate-new-buffer (format "*shepherd compose: %s*" (shepherd-session-label target))))
      (with-current-buffer buffer
        (shepherd-compose-mode)
        (setq-local shepherd--session target
                    default-directory (shepherd-session-cwd target))
        (when-let* ((draft (gethash target shepherd--compose-drafts)))
          (insert draft)
          (remhash target shepherd--compose-drafts))))
    (pop-to-buffer buffer)))

(provide 'shepherd-compose)
;;; shepherd-compose.el ends here
