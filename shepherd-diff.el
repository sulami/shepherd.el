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
;;    snapshot -- `{type: diff, path, oldText, newText}' -- not a patch.
;;    Generate unified hunks from those strings and let Magit display them
;;    without involving the index, repository or working tree.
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
(require 'magit-diff)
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

(defun shepherd-diff-hunks (old new)
  "Return unified hunks for OLD and NEW without temporary file headers."
  (cond
   ((equal old new) "(no net changes)\n")
   ((equal (or old "") (or new "")) "(empty file)\n")
   ((or (string-search "\0" (or old "")) (string-search "\0" (or new "")))
    "(binary changes)\n")
   (t
    (let ((a (shepherd--buffer-with-text " *shepherd-diff-old*" old))
          (b (shepherd--buffer-with-text " *shepherd-diff-new*" new)))
      (unwind-protect
          (with-temp-buffer
            (diff-no-select a b "-u" t (current-buffer))
            (goto-char (point-min))
            (when (or (re-search-forward "^Diff finished (diff error)" nil t)
                      (not (re-search-forward "^@@ " nil t)))
              (user-error "Could not compare reported snapshots"))
            (let ((start (line-beginning-position)))
              (buffer-substring-no-properties
               start (if (re-search-forward "^\\(?:$\\|[^@ +\\\\-]\\)" nil t)
                         (line-beginning-position) (point-max)))))
        (kill-buffer a)
        (kill-buffer b))))))

(defun shepherd-diff--move (type forward)
  "Go to the next visible section of TYPE, backwards unless FORWARD."
  (let ((pos (if forward (point) (line-beginning-position))) section)
    (while (and (setq pos (if forward (next-single-property-change pos 'magit-section)
                            (previous-single-property-change pos 'magit-section)))
                (not (and (setq section (magit-section-at pos))
                          (eq (oref section type) type)
                          (= (oref section start) pos)
                          (not (magit-section-hidden (oref section parent)))))))
    (unless pos (user-error "No further %s" type))
    (magit-section-goto section)))

(defvar-keymap shepherd-diff-mode-map
  :parent magit-section-mode-map
  "n" (lambda () (interactive) (shepherd-diff--move 'hunk t))
  "p" (lambda () (interactive) (shepherd-diff--move 'hunk nil))
  "]" (lambda () (interactive) (shepherd-diff--move 'file t))
  "[" (lambda () (interactive) (shepherd-diff--move 'file nil))
  "TAB" #'magit-section-toggle
  "D" #'magit-diff-toggle-refine-hunk
  "q" #'quit-window
  "<remap> <magit-stage>" #'undefined
  "<remap> <magit-unstage>" #'undefined
  "<remap> <magit-apply>" #'undefined
  "<remap> <magit-discard>" #'undefined)

(define-derived-mode shepherd-diff-mode magit-section-mode "Shepherd Diff"
  "Read-only Magit sections for agent-reported snapshots."
  ;; Use Magit's section painting, never its worktree actions or file probes.
  (setq-local magit-file-section-map nil
              magit-hunk-section-map nil
              magit-section-set-visibility-hook nil
              magit-section-initial-visibility-alist nil
              magit-diff-adjust-tab-width nil
              magit-diff-fontify-hunk nil
              header-line-format " Reported edit   n/p hunk   TAB fold   D refine   q quit"))

(defun shepherd-diff--insert-segment (segment)
  "Wash only generated hunks from SEGMENT, never reported filenames."
  (let ((begin (point)))
    (insert (cdr segment))
    (put-text-property begin (point) 'shepherd-segment (car segment))
    (save-excursion
      (goto-char begin)
      (magit-wash-sequence #'magit-diff-wash-hunk))))

(defun shepherd-diff-insert-file (path segments prefix &optional preserve)
  "Insert a Magit file section for PATH with PREFIX and reported SEGMENTS.
Each segment is (ID . HUNKS).  PRESERVE keeps folds across review redraws."
  (let* ((magit-section-preserve-visibility (not preserve))
         (start (point))
         (label (string-replace "\n" "\\n" path)))
    (magit-insert-section (magit-file-section path)
      (magit-insert-heading (propertize (concat prefix label) 'face 'magit-diff-file-heading))
      (shepherd-diff--insert-segment (car segments))
      ;; Magit identifies sibling hunks by range.  Give each discontinuous
      ;; edit its own parent so identical ranges fold independently.
      (dolist (segment (cdr segments))
        (magit-insert-section (shepherd-gap (car segment))
          (magit-insert-heading (propertize "Snapshot gap: separate edit follows" 'face 'shadow))
          (shepherd-diff--insert-segment segment))))
    (let ((beg (+ start (length prefix))))
      (shepherd-link-file-button beg (+ beg (length label)) (list path) default-directory))
    (put-text-property start (point) 'shepherd-path path)))

(defun shepherd-show-diff (session diff)
  "Show DIFF as reported by SESSION, independent of the working tree."
  (let* ((path (plist-get diff :path))
         (old (plist-get diff :old))
         (new (plist-get diff :new))
         (hunks (shepherd-diff-hunks old new))
         (name (format "*shepherd diff: %s*" (file-name-nondirectory path)))
         (target (if shepherd-diff-reuse-buffer (get-buffer-create name)
                   (generate-new-buffer name))))
    (with-current-buffer target
      (setq-local default-directory (file-name-as-directory (shepherd-session-cwd session)))
      (shepherd-diff-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (remove-overlays)
        (magit-insert-section (magit-section)
          (shepherd-diff-insert-file path (list (cons nil hunks))
                                     (cond ((null old) "new file   ")
                                           ((null new) "deleted    ")
                                           (t "modified   "))))
        (goto-char (point-min))
        (when (re-search-forward "^@@ " nil t) (beginning-of-line))
        (magit-section-show magit-root-section)
        (magit-section-update-highlight t)))
    (display-buffer target)))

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
