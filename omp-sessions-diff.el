;;; omp-sessions-diff.el --- Review edits reported by the agent  -*- lexical-binding: t; -*-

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
(require 'omp-sessions-core)

(declare-function omp-sessions--current-session "omp-sessions" ())


(defgroup omp-sessions nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "omp-sessions-")

(defcustom omp-sessions-diff-reuse-buffer t
  "Non-nil to reuse one diff buffer per session.
A resumed session with hundreds of edits would otherwise leave a buffer
behind for every row the reader visits."
  :type 'boolean)

(defun omp-sessions--buffer-with-text (name text)
  "Return a temp buffer called NAME holding TEXT."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (insert (or text ""))
      (set-buffer-modified-p nil))
    buffer))

(defun omp-sessions--rewrite-diff-headers (path)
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

(defun omp-sessions-show-diff (_session diff)
  "Show DIFF, an edit snapshot, in `diff-mode'.
This is the agent's report, not the repository's state; see
`omp-sessions-show-repo-diff' for the latter."
  (let* ((path (plist-get diff :path))
         (old (plist-get diff :old))
         (new (plist-get diff :new))
         (old-buffer (omp-sessions--buffer-with-text " *omp-diff-old*" old))
         (new-buffer (omp-sessions--buffer-with-text " *omp-diff-new*" new))
         (name (format "*omp diff: %s*" (file-name-nondirectory path)))
         (target (if (and omp-sessions-diff-reuse-buffer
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
            (omp-sessions--rewrite-diff-headers path)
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

(defun omp-sessions-show-repo-diff (session)
  "Show the working tree's changes for SESSION's project.
Authoritative and may include unrelated edits; use
`omp-sessions-show-diff' for what the agent reported."
  (interactive (list (omp-sessions--current-session)))
  (let ((default-directory (omp-sessions-session-cwd session)))
    (if (fboundp 'magit-status)
        (magit-status default-directory)
      (vc-diff nil))))

(defun omp-sessions-visit-location (session)
  "Open the first file the current turn's tool calls touched."
  (interactive (list (omp-sessions--current-session)))
  (let ((path (car (omp-sessions-session-locations session))))
    (if path
        (find-file path)
      (user-error "No file locations recorded for this turn"))))

(provide 'omp-sessions-diff)
;;; omp-sessions-diff.el ends here
