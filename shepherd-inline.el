;;; shepherd-inline.el --- Ask about the object at point  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'shepherd-core)
(require 'shepherd-context)
(require 'shepherd-table)
(require 'shepherd-transcript)
(require 'subr-x)

(declare-function shepherd-project-root "shepherd" (&optional directory))
(declare-function shepherd-transcript-open "shepherd" (session &optional display))

(defcustom shepherd-inline-model 'auto
  "Model for new inline questions and replies.
`auto' uses @smol with built-in omp and the default with other agents.
A string names an omp selector or an advertised ACP model ID.  Nil keeps
the normal model.  Opening the transcript restores the original model."
  :type '(choice (const :tag "Use omp's @smol when supported" auto)
                 (const :tag "Keep the default" nil)
                 (string :tag "Model selector"))
  :group 'shepherd)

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
  (shepherd-transcript-open (shepherd--inline-session)))

(defun shepherd--inline-answer (session)
  "Collect just the last turn's visible text in SESSION, in display order."
  (let ((blocks (shepherd-session-blocks session))
        (prompt (shepherd-session-turn-prompt session))
        parts)
    (while (and blocks (not (eq (car blocks) prompt)))
      (let ((block (pop blocks)))
        (pcase (shepherd-block-kind block)
          ('answer
           ;; Render before clipping so a fence or emphasis span can end
           ;; outside the preview.  Only the transcript needs live buttons.
           (let ((text (shepherd-block-text block)))
             (unless (string-empty-p text)
               (push (car (shepherd--markdown text)) parts))))
          ('notice (push (shepherd-block-text block) parts)))))
    (let ((answer (string-trim (string-join parts "\n"))))
      (if (string-empty-p answer) "No text reply. Open the transcript for details." answer))))

(defun shepherd--inline-wrap (text width &optional limit)
  "Wrap rendered TEXT at WIDTH columns, preserving explicit line breaks.
Stop after LIMIT lines when supplied.  Only edit a copy: the source buffer
may truncate lines, and the transcript must keep its original formatting."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (and (not (eobp)) (or (not limit) (> limit 0)))
      (let ((start (point)))
        (when (and (> (move-to-column width) width) (> (point) (1+ start)))
          (backward-char))
        (if (eolp) (forward-line 1)
          ;; Keep indentation with its first word and split oversized tokens.
          (let ((edge (point)))
            (unless (looking-at-p "[ \t]") (skip-chars-backward "^ \t" start))
            (skip-chars-backward " \t" start)
            (if (= start (point)) (goto-char edge)
              (delete-region (point) (progn (skip-chars-forward " \t") (point)))))
          (if (eolp) (forward-line 1) (insert "\n"))))
      (when limit (cl-decf limit)))
    (if (eobp) (buffer-string)
      (concat (buffer-substring (point-min) (point))
              (truncate-string-to-width "… more in transcript" width)))))

(defun shepherd--inline-refresh (session)
  "Update SESSION's inline view on state changes, not every token."
  (when-let* ((overlay (gethash session shepherd--inline-views))
              (shepherd--render-buffer (overlay-buffer overlay)))
    (let* ((shepherd--render-prefix-width 0)
           (shepherd-table-max-width 80)
           (width (shepherd-table-effective-width shepherd--render-buffer))
           (text (cond
                 ((shepherd-session-questions session) "Question pending. Open the transcript to answer.")
                 ((shepherd-session-permission session) "Waiting for approval…")
                 (t (pcase (shepherd-session-status session)
                      ('error (or (shepherd-session-last-error session) "Session error"))
                      ('stopped "Session stopped")
                      ('busy "Working…")
                      ('idle (if (shepherd-session-queued-steer session) "Queued…"
                               (shepherd--inline-answer session)))
                      (_ "Starting…"))))))
      (setq text (shepherd--inline-wrap text width 12))
      (let* ((header (concat (propertize "Shepherd  " 'face 'bold)
                             (when-let* ((model (shepherd-model-label session)))
                               (propertize (concat model "  ") 'face 'shadow))
                             (propertize "C-c i  r reply · o open · q dismiss" 'face 'shadow)))
             (preview (concat "\n" (shepherd--inline-wrap header width) "\n" text)))
        (add-face-text-property (- (length preview) (length text)) (length preview)
                                'font-lock-doc-face t preview)
        (overlay-put overlay 'after-string preview)))))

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
    (unless full
      (setf (shepherd-session-pending-model session)
            (if (eq shepherd-inline-model 'auto)
                (when (shepherd--omp-p (shepherd-session-agent-command session)) "@smol")
              shepherd-inline-model))
      (when (eq (shepherd-session-status session) 'idle)
        (shepherd--apply-pending-model session)))
    (shepherd-send-prompt session text nil (and context (list context)))
    (if full (shepherd-transcript-open session)
      (shepherd--inline-show session))))

(provide 'shepherd-inline)
;;; shepherd-inline.el ends here
