;;; shepherd-diff.el --- Review edits reported by the agent  -*- lexical-binding: t; -*-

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

(declare-function shepherd--current-session "shepherd" ())


(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defcustom shepherd-diff-reuse-buffer t
  "Non-nil to reuse one diff buffer per session.
A resumed session with hundreds of edits would otherwise leave a buffer
behind for every row the reader visits."
  :type 'boolean)

(defun shepherd--buffer-with-text (name text)
  "Return a temp buffer called NAME holding TEXT."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (insert (or text ""))
      (set-buffer-modified-p nil))
    buffer))

(defun shepherd--rewrite-diff-headers (path)
  "Point the diff in the current buffer at PATH.
`diff-no-select' names its inputs after temp buffers, which is a path the
reader has never seen and cannot open; replace it with the file the agent
actually edited.  Absolute paths are used as-is rather than given the
a/ b/ prefixes: prefixing an absolute path produces `a//tmp/x'."
  (let ((label (if (file-name-absolute-p path)
                   path
                 (concat "a/" path))))
    (save-excursion
      (goto-char (point-min))
      (let ((inhibit-read-only t))
        (when (re-search-forward "^diff -u \\(\\S-+\\) \\(\\S-+\\)$" nil t)
          (replace-match (format "diff -u %s %s" label label) t t))
        (goto-char (point-min))
        (when (re-search-forward "^--- \\(\\S-+\\)\\(.*\\)$" nil t)
          (replace-match (format "--- %s%s" label (match-string 2)) t t))
        (goto-char (point-min))
        (when (re-search-forward "^+++ \\(\\S-+\\)\\(.*\\)$" nil t)
          (replace-match (format "+++ %s%s" label (match-string 2)) t t))))))

(defun shepherd-show-diff (_session diff)
  "Show DIFF, an edit snapshot, in `diff-mode'.
This is the agent's report, not the repository's state; see
`shepherd-show-repo-diff' for the latter."
  (let* ((path (plist-get diff :path))
         (old (plist-get diff :old))
         (new (plist-get diff :new))
         (old-buffer (shepherd--buffer-with-text " *shepherd-diff-old*" old))
         (new-buffer (shepherd--buffer-with-text " *shepherd-diff-new*" new))
         (name (format "*shepherd diff: %s*" (file-name-nondirectory path)))
         (target (if (and shepherd-diff-reuse-buffer
                          (get-buffer name))
                     (with-current-buffer (get-buffer name)
                       (let ((inhibit-read-only t)) (erase-buffer))
                       (current-buffer))
                   (get-buffer-create name))))
    (unwind-protect
        (progn
          (with-current-buffer target
            (let ((inhibit-read-only t))
              (diff-no-select old-buffer new-buffer nil t target))
            (shepherd--rewrite-diff-headers path)
            ;; A new file has no old side, so say so rather than showing an
            ;; empty one as if the file used to be blank-and-then-edited.
            (when (null old)
              (goto-char (point-min))
              (let ((inhibit-read-only t))
                (insert (propertize
                         (format "(new file) %s\n\n" (abbreviate-file-name path))
                         'face 'font-lock-doc-face)))))
          (display-buffer target)
          (with-current-buffer target
            (goto-char (point-min))
            (when (re-search-forward "^@@ " nil t)
              (beginning-of-line))))
      (kill-buffer old-buffer)
      (kill-buffer new-buffer))))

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
