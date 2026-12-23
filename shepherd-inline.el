;;; shepherd-inline.el --- Ask about the object at point  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'shepherd-core)
(require 'shepherd-context)
(require 'subr-x)

(declare-function shepherd-project-root "shepherd" (&optional directory))
(declare-function shepherd-transcript-open "shepherd" (session &optional display))

(defvar-local shepherd--inline-overlay nil
  "The current buffer's inline conversation, if any.")

(defvar shepherd--inline-views (make-hash-table :test #'eq)
  "Map sessions to their source overlays for state change notifications.")

(defvar-keymap shepherd-inline-map
  :doc "Bindings active while an inline conversation is visible."
  "C-c i r" #'shepherd-inline-reply
  "C-c i o" #'shepherd-inline-open
  "C-c i q" #'shepherd-inline-dismiss)

(add-to-list 'minor-mode-map-alist (cons 'shepherd--inline-overlay shepherd-inline-map))

(defun shepherd--inline-session ()
  "Return this buffer's inline session."
  (or (and shepherd--inline-overlay
           (overlay-get shepherd--inline-overlay 'shepherd-session))
      (user-error "No inline conversation here")))

(defun shepherd-inline-dismiss ()
  "Remove the inline view without stopping its session."
  (interactive)
  (when shepherd--inline-overlay
    (if-let* ((owner (overlay-buffer shepherd--inline-overlay))
              ((not (eq owner (current-buffer))))
              (pos (overlay-start shepherd--inline-overlay)))
        ;; Indirect clones inherit the variable, but copy the overlay.
        (save-restriction
          (widen)
          (dolist (copy (overlays-in pos pos))
            (when (eq (overlay-get copy 'shepherd-session) (shepherd--inline-session))
              (delete-overlay copy))))
      (remhash (shepherd--inline-session) shepherd--inline-views)
      (delete-overlay shepherd--inline-overlay))
    (setq shepherd--inline-overlay nil)
    (remove-hook 'kill-buffer-hook #'shepherd-inline-dismiss t)
    (remove-hook 'clone-indirect-buffer-hook #'shepherd-inline-dismiss t)
    (remove-hook 'change-major-mode-hook #'shepherd-inline-dismiss t)))

(defun shepherd-inline-open ()
  "Continue the inline conversation in its full transcript."
  (interactive)
  (let ((session (shepherd--inline-session))
        (source (current-buffer)))
    (shepherd-transcript-open session)
    (with-current-buffer source (shepherd-inline-dismiss))))

(defun shepherd--inline-answer (session)
  "Collect just the last turn's visible text in SESSION, in display order."
  (let ((blocks (shepherd-session-blocks session))
        (prompt (shepherd-session-turn-prompt session))
        parts)
    (while (and blocks (not (eq (car blocks) prompt)))
      (let ((block (pop blocks)))
        (when (memq (shepherd-block-kind block) '(answer notice))
          (push (shepherd-block-text block) parts))))
    (let ((answer (string-trim (string-join parts "\n"))))
      (cond ((string-empty-p answer) "No text reply. Open the transcript for details.")
            ((string-match "\\`\\(?:[^\n]*\n\\)\\{12\\}" answer)
             (concat (substring answer 0 (match-end 0)) "… more in transcript"))
            (t answer)))))

(defun shepherd--inline-refresh (session)
  "Update SESSION's inline view on state changes, not every token."
  (when-let* ((overlay (gethash session shepherd--inline-views)))
    (let ((text (cond
                 ((shepherd-session-questions session) "Question pending. Open the transcript to answer.")
                 ((shepherd-session-permission session) "Waiting for approval…")
                 (t (pcase (shepherd-session-status session)
                      ('error (or (shepherd-session-last-error session) "Session error"))
                      ('stopped "Session stopped")
                      ('busy "Working…")
                      ('idle (if (shepherd-session-queued-steer session) "Queued…"
                               (shepherd--inline-answer session)))
                      (_ "Starting…"))))))
      (overlay-put overlay 'after-string
                   (concat (propertize "\nShepherd  " 'face 'bold)
                           (propertize "C-c i  r reply · o open · q dismiss\n" 'face 'shadow)
                           (propertize text 'face 'font-lock-doc-face))))))

(add-hook 'shepherd-turn-hook #'shepherd--inline-refresh)
(add-hook 'shepherd--display-refresh-hook #'shepherd--inline-refresh)

(defun shepherd--inline-show (session)
  "Display SESSION below the current line, replacing any previous view."
  (shepherd-inline-dismiss)
  (let ((end (line-end-position)))
    (setq shepherd--inline-overlay (make-overlay end end nil t t)))
  (overlay-put shepherd--inline-overlay 'shepherd-session session)
  (puthash session shepherd--inline-overlay shepherd--inline-views)
  (add-hook 'kill-buffer-hook #'shepherd-inline-dismiss nil t)
  (add-hook 'clone-indirect-buffer-hook #'shepherd-inline-dismiss nil t)
  (add-hook 'change-major-mode-hook #'shepherd-inline-dismiss nil t)
  (shepherd--inline-refresh session))

(defun shepherd--inline-read (label)
  "Read a non-empty prompt with LABEL."
  (let ((text (read-string label)))
    (when (string-blank-p text) (user-error "Empty prompt"))
    text))

(defun shepherd-inline-reply ()
  "Send a follow-up in this buffer's inline session without resending context."
  (interactive)
  (let ((session (shepherd--inline-session)))
    (when (shepherd-session-questions session)
      (user-error "Open the transcript to answer the pending question"))
    (unless (eq (shepherd-session-status session) 'idle)
      (user-error "Session is %s" (shepherd-session-status session)))
    (shepherd-send-prompt session (shepherd--inline-read "Reply: "))))

;;;###autoload
(defun shepherd-ask (&optional full)
  "Ask about the region or object at point in a new project session.
With prefix FULL, open a transcript instead of an inline preview.
The labelled context may include unsaved changes and persist in history.
A new preview replaces the previous one without stopping its session."
  (interactive "P")
  (require 'shepherd)
  (let* ((context (shepherd-context-at-point))
         (text (shepherd--inline-read
                (if context (format "Ask (%s): " (car context)) "Ask: ")))
         (session (shepherd-start (shepherd-project-root))))
    (shepherd-send-prompt session text nil (and context (list context)))
    (if full (shepherd-transcript-open session)
      (shepherd--inline-show session))))

(provide 'shepherd-inline)
;;; shepherd-inline.el ends here
