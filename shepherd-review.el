;;; shepherd-review.el --- Review reported edits by file  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'shepherd-diff)
(require 'seq)

(declare-function shepherd--current-session "shepherd" ())
(defvar-local shepherd-review--session nil)
(defvar-local shepherd-review--files nil)
(defvar-local shepherd-review--reviewed nil)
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

(defun shepherd-review--line-number ()
  "Return the snapshot line number at point using Magit's hunk ranges."
  (let ((section (magit-section-at (line-beginning-position))))
    (when (and (magit-hunk-section-p section)
               (memq (char-after (line-beginning-position)) '(?+ ?- ?\s)))
      (let ((old (eq (char-after (line-beginning-position)) ?-)))
        ;; A no-newline marker consumes no line on either side.
        (- (magit-diff-hunk-line section old)
           (count-matches "^\\\\" (oref section content) (line-beginning-position)))))))

(defun shepherd-review--find-line (start segment number line)
  "Find LINE at snapshot NUMBER in SEGMENT between START and point."
  (let ((end (point)) (old (eq (aref line 0) ?-)))
    (save-excursion
      (goto-char start)
      (catch 'found
        (while (re-search-forward "^@@ " end t)
          (let* ((hunk (magit-section-at))
                 (range (if old (oref hunk from-range) (oref hunk to-range)))
                 (remaining (- number (car range))))
            (when (and (equal segment (get-text-property (point) 'shepherd-segment))
                       (<= 0 remaining) (< remaining (cadr range)))
              (goto-char (oref hunk content))
              (while (< (point) (oref hunk end))
                (when (memq (char-after) (if old '(?- ?\s) '(?+ ?\s)))
                  (when (zerop remaining)
                    (throw 'found (and (equal line (buffer-substring-no-properties
                                                    (point) (line-end-position)))
                                       (point))))
                  (cl-decf remaining))
                (forward-line 1)))))
        nil))))

(defun shepherd-review--hunks (reports)
  "Combine only continuous REPORTS, excluding intervening edits by others."
  ;; Anchor each segment to its first report, even when earlier reports vanish.
  (let ((old (plist-get (caar reports) :old)) new parts (segment (cdar reports)))
    (pcase-dolist (`(,diff . ,arrival) reports)
      (when (and new (not (equal new (plist-get diff :old))))
        (push (cons segment (shepherd-diff-hunks old new)) parts)
        (setq segment arrival)
        (setq old (plist-get diff :old)))
      (setq new (plist-get diff :new)))
    (push (cons segment (shepherd-diff-hunks old new)) parts)
    (nreverse parts)))

(defun shepherd-review--annotate (pos drafts)
  "Show DRAFTS newest first at POS without changing the diff text."
  (save-excursion
    (goto-char pos)
    (let* ((overlay (make-overlay pos (line-end-position)))
           (draft (car drafts))
           (anchor (get-text-property 0 'shepherd-anchor draft))
           (stale (or (= pos (point-min))
                      (and (nth 2 anchor) (not (magit-hunk-section-p (magit-section-at))))))
           (text (if stale (substring-no-properties draft) (nth 4 anchor)))
           (label (if (cdr drafts) (format "%d pending" (length drafts)) "Pending")))
      (overlay-put overlay 'shepherd-drafts drafts)
      (overlay-put overlay 'after-string
                   (propertize (format "   %s%s: %s" label (if stale " (original)" "")
                                       (truncate-string-to-width (string-replace "\n" " " text) 60 nil nil "…"))
                               'face 'font-lock-comment-face
                               'help-echo (mapconcat #'substring-no-properties drafts "\n"))))))

(defun shepherd-review--show-drafts (start drafts)
  "Place DRAFTS on matching lines, falling back to the file heading at START."
  (let (previews)
    (dolist (draft drafts)
      (pcase-let* ((`(,_ ,segment ,number ,line ,_) (get-text-property 0 'shepherd-anchor draft))
                   (pos (and number (shepherd-review--find-line start segment number line))))
        (push draft (alist-get (or pos start) previews))))
    (pcase-dolist (`(,pos . ,comments) previews)
      (shepherd-review--annotate pos comments))))

(defun shepherd-review--render (&optional changed)
  "Redraw the review, reopening CHANGED files."
  (let* ((inhibit-read-only t)
         (by-file (make-hash-table :test #'equal))
         unmatched
         (path-at-point (get-text-property (point) 'shepherd-path))
         (number (shepherd-review--line-number))
         (heading (and (not number) path-at-point (not (member path-at-point changed))
                       (magit-section-ident (magit-current-section))))
         (segment (get-text-property (line-beginning-position) 'shepherd-segment))
         (line (and number (buffer-substring-no-properties
                            (line-beginning-position) (line-end-position))))
         target)
    (dolist (draft shepherd-review--comments)
      (let ((path (car (get-text-property 0 'shepherd-anchor draft))))
        (if (assoc path shepherd-review--files)
            (push draft (gethash path by-file))
          (push draft unmatched))))
    (erase-buffer)
    (remove-overlays)
    (setq magit-section-highlighted-sections nil)
    (magit-insert-section (magit-section)
      (magit-insert-heading
        (format "%s · %d/%d reviewed · %d pending comments"
                (shepherd-session-label shepherd-review--session)
                (length shepherd-review--reviewed) (length shepherd-review--files)
                (length shepherd-review--comments)))
      ;; Keep drafts accessible even when the agent retracts an entire file.
      (when unmatched (shepherd-review--annotate (point-min) (nreverse unmatched)))
      (unless shepherd-review--files (insert "No reported edits.\n"))
      (pcase-dolist (`(,path ,_ ,segments) shepherd-review--files)
        (let ((start (point)))
          (shepherd-diff-insert-file path segments
                                     (if (member path shepherd-review--reviewed) "[x] " "[ ] ")
                                     (not (member path changed)))
          (shepherd-review--show-drafts start (gethash path by-file))
          (when (equal path path-at-point)
            (setq target (or (and number (shepherd-review--find-line start segment number line))
                             start))))))
    (goto-char (or (when-let* ((section (and heading (magit-get-section heading))))
                     (oref section start))
                   target (point-min)))
    (magit-section-show magit-root-section)
    (magit-section-update-highlight t)))

(defun shepherd-review-refresh ()
  "Refresh the review, reopening changed files and keeping draft comments."
  (interactive)
  (let (files unchanged changed)
    (dolist (entry (shepherd-review--reports shepherd-review--session))
      (let* ((path (car entry)) (reports (cdr entry)) (cached (assoc path shepherd-review--files)))
        (if (equal reports (cadr cached))
            (progn (push path unchanged) (push cached files))
          (push path changed)
          (push (list path reports (shepherd-review--hunks reports)) files))))
    (setq shepherd-review--files (nreverse files)
          shepherd-review--reviewed (seq-intersection shepherd-review--reviewed unchanged))
    (shepherd-review--render changed)))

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

(defun shepherd-review-comment ()
  "Draft feedback on the current file or diff line."
  (interactive)
  (let* ((path (shepherd-review--path))
         (number (shepherd-review--line-number))
         (loc (when number
                (format (if (eq (char-after (line-beginning-position)) ?-) "%d (old)" "%d")
                        number)))
         (where (if loc (concat path ":" loc) path))
         (line (and number (buffer-substring-no-properties
                            (line-beginning-position) (line-end-position))))
         (segment (get-text-property (line-beginning-position) 'shepherd-segment))
         (text (string-trim (read-string (format "Comment on %s: " where)))))
    (when (string-empty-p text) (user-error "Empty comment"))
    (push (propertize (concat where (when line (format " [%s]" line)) ": " text)
                      'shepherd-anchor (list path segment number line text))
          shepherd-review--comments)
    (shepherd-review--render)))

(defun shepherd-review--choose-draft ()
  "Return the draft on this line, prompting only when there are several."
  (let ((drafts (get-char-property (line-beginning-position) 'shepherd-drafts)))
    (cond
     ((null drafts) (user-error "No pending comment on this line"))
     ((null (cdr drafts)) (car drafts))
     (t
      (let ((choices (cl-loop for draft in drafts for i from 1
                              collect (cons (format "%d. %s" i (substring-no-properties draft)) draft))))
        (or (cdr (assoc (completing-read "Comment: " choices nil t) choices))
            (user-error "Choose a pending comment")))))))

(defun shepherd-review-edit-comment ()
  "Edit a pending comment on this line without changing its original location."
  (interactive)
  (let* ((draft (shepherd-review--choose-draft))
         (anchor (get-text-property 0 'shepherd-anchor draft))
         (old (or (nth 4 anchor) draft))
         (text (string-trim (read-string "Edit comment: " old))))
    (when (string-empty-p text) (user-error "Empty comment"))
    (setcar (memq draft shepherd-review--comments)
            (if anchor
                (propertize (concat (substring-no-properties draft 0 (- (length old))) text)
                            'shepherd-anchor (append (butlast anchor) (list text)))
              text))
    (shepherd-review--render)))

(defun shepherd-review-delete-comment ()
  "Remove the pending comment at point."
  (interactive)
  (setq shepherd-review--comments (delq (shepherd-review--choose-draft) shepherd-review--comments))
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
                                        (mapconcat #'substring-no-properties
                                                   (reverse shepherd-review--comments) "\n")))
    (user-error "Could not send feedback; comments retained"))
  (setq shepherd-review--comments nil)
  (shepherd-review--render))

(defvar-keymap shepherd-review-mode-map
  :parent shepherd-diff-mode-map
  "m" #'shepherd-review-toggle-reviewed
  "c" #'shepherd-review-comment
  "e" #'shepherd-review-edit-comment
  "d" #'shepherd-review-delete-comment
  "s" #'shepherd-review-send-comments
  "g" #'shepherd-review-refresh)

(define-derived-mode shepherd-review-mode shepherd-diff-mode "Shepherd Review"
  "Review reported snapshots.  Killing this buffer discards review state."
  (setq-local header-line-format " n/p hunk  [/] file  TAB fold  c add  e edit  d delete  s send  m mark  g refresh  D refine"))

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
