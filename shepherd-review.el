;;; shepherd-review.el --- Review reported edits by file  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'shepherd-diff)
(require 'diff-mode)
(require 'seq)

(declare-function shepherd--current-session "shepherd" ())
(defvar-local shepherd-review--session nil)
(defvar-local shepherd-review--files nil)
(defvar-local shepherd-review--reviewed nil)
(defvar-local shepherd-review--folded nil)
(defvar-local shepherd-review--comments nil)

(defun shepherd-review--reports (session)
  "Group SESSION's tool snapshots by path, oldest first."
  (let (updates reports)
    (dolist (block (shepherd-session-blocks session))
      (when (eq (shepherd-block-kind block) 'tool)
        (dolist (entry (plist-get (shepherd-block-extra block) :ordered-diffs))
          (push entry updates))))
    ;; Sorting newest first lets each push prepend the earlier snapshot.
    (dolist (entry (cl-sort updates #'> :key #'cdr))
      (when-let* ((path (plist-get (car entry) :path)))
        (push entry (alist-get path reports nil nil #'equal))))
    reports))

(defun shepherd-review--diff (old new)
  "Return annotated unified hunks comparing OLD and NEW."
  (let ((a (shepherd--buffer-with-text " *review old*" old))
        (b (shepherd--buffer-with-text " *review new*" new)))
    (unwind-protect
        (with-temp-buffer
          (diff-no-select a b "-u" t (current-buffer))
          (let ((inhibit-read-only t) start left right)
            (goto-char (point-max))
            (when (re-search-backward "^Diff finished" nil t)
              (when (looking-at "Diff finished (diff error)")
                (user-error "Could not compare reported snapshots"))
              (delete-region (max (point-min) (1- (point))) (point-max)))
            (goto-char (point-min))
            (while (not (eobp))
              (let ((beg (point)) (end (line-end-position)))
                (cond
                 ((looking-at "@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? [+]\\([0-9]+\\)")
                  (setq start (or start beg)
                        left (string-to-number (match-string 1))
                        right (string-to-number (match-string 2)))
                  (add-text-properties beg end '(face diff-hunk-header shepherd-hunk t)))
                 ((and start (memq (char-after) '(?+ ?- ?\s)))
                  (let ((removed (eq (char-after) ?-)) (added (eq (char-after) ?+)))
                    (add-text-properties
                     beg end (list 'face (cond (removed 'diff-removed) (added 'diff-added)
                                               (t 'diff-context))
                                   'shepherd-location (if removed (format "%d (old)" left)
                                                        (number-to-string right))))
                    (unless added (cl-incf left))
                    (unless removed (cl-incf right))))))
              (forward-line 1))
            (if start (buffer-substring start (point-max))
              (cond ((equal old new) "(no net changes)\n")
                    ((or (string-search "\0" (or old "")) (string-search "\0" (or new "")))
                     "(binary changes)\n")
                    ((equal (or old "") (or new "")) "(empty file)\n")
                    (t (user-error "No unified hunks returned by diff"))))))
      (kill-buffer a)
      (kill-buffer b))))

(defun shepherd-review--hunks (reports)
  "Combine only continuous REPORTS, excluding intervening edits by others."
  ;; Anchor each segment to its first report, even when earlier reports vanish.
  (let ((old (plist-get (caar reports) :old)) new parts (segment (cdar reports)))
    (pcase-dolist (`(,diff . ,arrival) reports)
      (when (and new (not (equal new (plist-get diff :old))))
        (push (propertize (shepherd-review--diff old new) 'shepherd-segment segment) parts)
        (setq segment arrival)
        (push "Snapshot gap: separate edit follows\n" parts)
        (setq old (plist-get diff :old)))
      (setq new (plist-get diff :new)))
    (push (propertize (shepherd-review--diff old new) 'shepherd-segment segment) parts)
    (string-join (nreverse parts))))

(defun shepherd-review--render ()
  "Render cached hunks, marks and draft feedback without running diff again."
  (let* ((inhibit-read-only t)
         (path-at-point (get-text-property (point) 'shepherd-path))
         (location (get-text-property (line-beginning-position) 'shepherd-location))
         (segment (get-text-property (line-beginning-position) 'shepherd-segment))
         (line (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
         target)
    (erase-buffer)
    (insert (format "%s · %d/%d reviewed · %d pending comments\n\n"
                    (shepherd-session-label shepherd-review--session)
                    (length shepherd-review--reviewed) (length shepherd-review--files)
                    (length shepherd-review--comments)))
    (unless shepherd-review--files (insert "No reported edits.\n"))
    (pcase-dolist (`(,path ,_ ,hunks) shepherd-review--files)
      (let ((start (point)))
        (insert (propertize (format "[%s] %s\n" (if (member path shepherd-review--reviewed) "x" " ") path)
                            'face 'bold 'shepherd-file-heading t))
        (unless (member path shepherd-review--folded) (insert hunks))
        (put-text-property start (point) 'shepherd-path path)
        (when (equal path path-at-point)
          (setq target start)
          (when location
            (save-excursion
              (let ((end (point)))
                (goto-char start)
                (while (and (< (point) end) (= target start))
                  (when (and (equal location (get-text-property (point) 'shepherd-location))
                             (equal segment (get-text-property (point) 'shepherd-segment))
                             (equal line (buffer-substring-no-properties (point) (line-end-position))))
                    (setq target (point)))
                  (forward-line 1)))))))
      (insert "\n"))
    (when shepherd-review--comments
      (insert (propertize "Pending comments (original lines)\n" 'face 'bold))
      (dolist (comment (reverse shepherd-review--comments))
        (insert (propertize (concat comment "\n") 'shepherd-comment comment))))
    (goto-char (or target (point-min)))))

(defun shepherd-review-refresh ()
  "Refresh the review, reopening changed files and keeping draft comments."
  (interactive)
  (let (files unchanged)
    (dolist (entry (shepherd-review--reports shepherd-review--session))
      (let* ((path (car entry)) (reports (cdr entry)) (cached (assoc path shepherd-review--files)))
        (if (equal reports (cadr cached))
            (progn (push path unchanged) (push cached files))
          (push (list path reports (shepherd-review--hunks reports)) files))))
    (setq shepherd-review--files (nreverse files)
          shepherd-review--reviewed (seq-intersection shepherd-review--reviewed unchanged)
          shepherd-review--folded (seq-intersection shepherd-review--folded unchanged)))
  (shepherd-review--render))

(defun shepherd-review--path ()
  "Return the path at point or signal a user error."
  (or (get-text-property (point) 'shepherd-path) (user-error "Choose a file first")))

(defun shepherd-review-toggle-reviewed ()
  "Toggle the reviewed mark on the current file."
  (interactive)
  (let ((path (shepherd-review--path)))
    (if (member path shepherd-review--reviewed)
        (setq shepherd-review--reviewed (delete path shepherd-review--reviewed))
      (push path shepherd-review--reviewed)))
  (shepherd-review--render))

(defun shepherd-review-toggle-file ()
  "Fold or expand the current file."
  (interactive)
  (let ((path (shepherd-review--path)))
    (unless (get-text-property (point) 'shepherd-file-heading)
      (shepherd-review--move 'shepherd-file-heading -1))
    (if (member path shepherd-review--folded)
        (setq shepherd-review--folded (delete path shepherd-review--folded))
      (push path shepherd-review--folded)))
  (shepherd-review--render))

(defun shepherd-review--move (property direction)
  "Move to the next PROPERTY heading in DIRECTION."
  (goto-char (save-excursion
               (beginning-of-line)
               (while (progn
                        (unless (zerop (forward-line direction)) (user-error "No further heading"))
                        (not (get-text-property (point) property))))
               (point))))

(defun shepherd-review-comment ()
  "Draft feedback on the current file or diff line."
  (interactive)
  (let* ((path (shepherd-review--path))
         (loc (get-text-property (line-beginning-position) 'shepherd-location))
         (where (if loc (concat path ":" loc) path))
         (quote (if loc (format " [%s]" (buffer-substring-no-properties
                                          (line-beginning-position) (line-end-position))) ""))
         (text (string-trim (read-string (format "Comment on %s: " where)))))
    (when (string-empty-p text) (user-error "Empty comment"))
    (push (concat where quote ": " text) shepherd-review--comments)
    (shepherd-review--render)))

(defun shepherd-review-delete-comment ()
  "Remove the pending comment at point."
  (interactive)
  (let ((comment (get-text-property (point) 'shepherd-comment)))
    (unless comment (user-error "Choose a pending comment"))
    (setq shepherd-review--comments (delq comment shepherd-review--comments)))
  (shepherd-review--render))

(defun shepherd-review-send-comments ()
  "Submit all pending feedback together, without replacing queued work."
  (interactive)
  (unless shepherd-review--comments (user-error "No pending comments"))
  (unless (and (eq (shepherd-session-status shepherd-review--session) 'idle)
               (not (shepherd-session-queued-steer shepherd-review--session)))
    (user-error "Wait for the session to be idle before sending feedback"))
  (unless (shepherd-send-prompt shepherd-review--session
                                (concat "Review comments on reported snapshots:\n\n"
                                        (string-join (reverse shepherd-review--comments) "\n")))
    (user-error "Could not send feedback; comments retained"))
  (setq shepherd-review--comments nil)
  (shepherd-review--render))

(defvar-keymap shepherd-review-mode-map
  :parent special-mode-map
  "n" (lambda () (interactive) (shepherd-review--move 'shepherd-hunk 1))
  "p" (lambda () (interactive) (shepherd-review--move 'shepherd-hunk -1))
  "]" (lambda () (interactive) (shepherd-review--move 'shepherd-file-heading 1))
  "[" (lambda () (interactive) (shepherd-review--move 'shepherd-file-heading -1))
  "TAB" #'shepherd-review-toggle-file
  "m" #'shepherd-review-toggle-reviewed
  "c" #'shepherd-review-comment
  "d" #'shepherd-review-delete-comment
  "s" #'shepherd-review-send-comments
  "g" #'shepherd-review-refresh)

(define-derived-mode shepherd-review-mode special-mode "Shepherd Review"
  "Review reported snapshots.  Killing this buffer discards review state."
  (setq-local header-line-format " n/p hunk   [/] file   TAB fold   m mark   c comment   d delete   s send   g refresh"))

(defun shepherd-review (&optional session)
  "Open or refresh the review of SESSION's reported edits."
  (interactive)
  (let* ((target (or session (shepherd--current-session)))
         (buffer (or (cl-find-if (lambda (b) (eq (buffer-local-value 'shepherd-review--session b) target))
                                 (buffer-list))
                     (generate-new-buffer (format "*shepherd review: %s*" (shepherd-session-label target))))))
    (with-current-buffer buffer
      (unless shepherd-review--session
        (shepherd-review-mode)
        (setq shepherd-review--session target
              default-directory (shepherd-session-cwd target)))
      (shepherd-review-refresh))
    (pop-to-buffer buffer)))

(provide 'shepherd-review)
;;; shepherd-review.el ends here
