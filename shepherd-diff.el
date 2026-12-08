;;; shepherd-diff.el --- Review edits reported by the agent  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Keywords: tools, vc

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Two different questions, deliberately kept apart:
;;
;; 1. What did the agent say it changed?  ACP sends an edit as a whole-file
;;    snapshot -- `{type: diff, path, oldText, newText}' -- not a patch.  So
;;    the reported change is rendered by writing both sides to temp buffers
;;    and running `diff-no-select', which gives a real `diff-mode' buffer to
;;    read, navigate and refine.
;;
;; 2. What is actually on disk?  `vc-diff' / `magit-status'.  That is the
;;    authoritative view of the repository, but it cannot show a snapshot the
;;    agent reported and the working tree does not contain -- a reverted file,
;;    a path outside any repo, or an edit that never landed.
;;
;; Presenting one as the other would be a lie in either direction, so the
;; commands are separate and named for what they show.

;;; Code:

(require 'cl-lib)
(require 'diff)
(require 'subr-x)
(require 'shepherd-core)
(require 'shepherd-link)

(declare-function shepherd--current-session "shepherd" ())


(defgroup shepherd nil
  "Run and observe ACP agent sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defcustom shepherd-diff-reuse-buffer t
  "Non-nil to reuse a diff buffer for each reported file basename.
Nil opens a fresh buffer for every snapshot, preserving earlier diff views."
  :type 'boolean)

(defun shepherd--buffer-with-text (name text)
  "Return a temp buffer called NAME holding TEXT."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (insert (or text ""))
      (set-buffer-modified-p nil))
    buffer))

(defun shepherd--rewrite-diff-headers (path directory)
  "Point the diff in the current buffer at PATH relative to DIRECTORY.
Replace temporary input names with old/new labels for the reported file,
and make each label open PATH literally, including spaces, # and %."
  (let ((old-label (if (file-name-absolute-p path) path (concat "a/" path)))
        (new-label (if (file-name-absolute-p path) path (concat "b/" path)))
        (inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward "^diff -u [^\n]*$" nil t)
        (let ((start (match-beginning 0)))
          (replace-match (format "diff -u %s %s" old-label new-label) t t)
          (shepherd-link-file-button
           (+ start 8) (+ start 8 (length old-label)) (list path) directory)
          (shepherd-link-file-button
           (+ start 9 (length old-label))
           (+ start 9 (length old-label) (length new-label))
           (list path) directory)))
      (dolist (header (list (cons "---" old-label) (cons "+++" new-label)))
        (goto-char (point-min))
        ;; Unified diff timestamps follow a tab, not a space: a filename
        ;; containing spaces must not be mistaken for its timestamp.
        (when (re-search-forward
               (concat "^" (regexp-quote (car header)) " [^\t\n]*") nil t)
          (let ((start (+ (match-beginning 0) 4))
                (label (cdr header)))
            (replace-match (concat (car header) " " label) t t)
            (shepherd-link-file-button
             start (+ start (length label)) (list path) directory)))))))

(defun shepherd-show-diff (session diff)
  "Show DIFF, an edit snapshot for SESSION, in `diff-mode'.
This is the agent's report, not the repository's state; see
`shepherd-show-repo-diff' for the latter.  File buttons resolve the reported
path against SESSION's working directory, never against a previous diff."
  (let* ((path (plist-get diff :path))
         (old (plist-get diff :old))
         (new (plist-get diff :new))
         (directory (file-name-as-directory (shepherd-session-cwd session)))
         (old-buffer (shepherd--buffer-with-text " *shepherd-diff-old*" old))
         (new-buffer (shepherd--buffer-with-text " *shepherd-diff-new*" new))
         (name (format "*shepherd diff: %s*" (file-name-nondirectory path)))
         (target (if shepherd-diff-reuse-buffer
                     (get-buffer-create name)
                   (generate-new-buffer name))))
    (unwind-protect
        (progn
          (with-current-buffer target
            (let ((inhibit-read-only t)
                  (default-directory directory))
              ;; Erasing also removes buttons from a previously shown call.
              (erase-buffer)
              (diff-no-select old-buffer new-buffer "-u" t target))
            (setq-local default-directory directory)
            (shepherd--rewrite-diff-headers path directory)
            ;; A new file has no old side, so say so rather than showing an
            ;; empty one as if the file used to be blank-and-then-edited.
            (when (null old)
              (goto-char (point-min))
              (let ((inhibit-read-only t)
                    (start (point)))
                (insert (propertize
                         (format "(new file) %s\n\n" (abbreviate-file-name path))
                         'face 'font-lock-doc-face))
                (shepherd-link-file-button
                 (+ start (length "(new file) ")) (- (point) 2)
                 (list path) directory))))
          (display-buffer target)
          (with-current-buffer target
            (goto-char (point-min))
            (when (re-search-forward "^@@ " nil t)
              (beginning-of-line))))
      (kill-buffer old-buffer)
      (kill-buffer new-buffer))))

(defun shepherd-show-tool-diff (session block)
  "Show an edit snapshot reported by BLOCK in SESSION.
Only BLOCK's snapshots are offered, so historical tool headings never
open a newer call's changes to the same file.  Several snapshots prompt
by path; repeated paths get numbered labels to keep each one reachable."
  (let ((diffs (plist-get (shepherd-block-extra block) :diffs)))
    (unless diffs (user-error "No edit snapshots recorded for this tool call"))
    (shepherd-show-diff
     session
     (if (not (cdr diffs))
         (car diffs)
       (let ((seen (make-hash-table :test #'equal))
             choices)
         (dolist (diff diffs)
           (let* ((path (plist-get diff :path))
                  (label path)
                  (count 1))
             (while (gethash label seen)
               (setq count (1+ count)
                     label (format "%s (snapshot %d)" path count)))
             (puthash label t seen)
             (push (cons label diff) choices)))
         (setq choices (nreverse choices))
         (cdr (assoc (completing-read "Diff for: " choices nil t)
                     choices)))))))

(defun shepherd-show-repo-diff (session)
  "Show the working tree's changes for SESSION's project.
Authoritative and may include unrelated edits; use
`shepherd-show-diff' for what the agent reported."
  (interactive (list (shepherd--current-session)))
  (let ((default-directory (shepherd-session-cwd session)))
    (if (fboundp 'magit-status)
        (magit-status default-directory)
      (vc-diff nil))))

(defun shepherd-visit-location (session)
  "Open the first file the current turn's tool calls touched."
  (interactive (list (shepherd--current-session)))
  (let ((path (car (shepherd-session-locations session))))
    (if path
        (find-file path)
      (user-error "No file locations recorded for this turn"))))

(provide 'shepherd-diff)
;;; shepherd-diff.el ends here
