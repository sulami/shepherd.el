;;; shepherd-plan.el --- Show the agent's plan and offer its commands  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Keywords: tools, processes

;; This file is not part of GNU Emacs.

;;; Commentary:

;; What the agent says it is about to do, before it does it: the plan from
;; `plan' session updates, and the slash commands from
;; `available_commands_update'.
;;
;; Plans are read as structured entries, never parsed out of prose.  omp
;; resends the full list after every `todo' tool call, so the newest update
;; replaces the previous list wholesale and the renderer replaces the
;; previous rendering wholesale too -- appending each plan would bury the
;; transcript under near-identical checklists.
;;
;; Entry status is one of "pending", "in_progress" or "completed".  The
;; current step is found by position (the first entry that is not
;; "completed"), not by matching text, because a plan may well contain the
;; same step text twice.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'shepherd-core)

(declare-function shepherd--current-session "shepherd" ())
(declare-function shepherd-view-refresh "shepherd-transcript" (session &optional block))
(declare-function shepherd-view-rebuild "shepherd-transcript" (session))


(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defconst shepherd-plan-block-extra 'plan
  "Tag marking a transcript block as the rendered plan.
The plan is one block rather than a section appended to the buffer: an
update replaces the block's text, and the view re-renders that block, so
the reader never sees two checklists.")

(defun shepherd-plan-entries (session)
  "Return SESSION's plan as a list of plists.
Each entry has :content, :priority and :status, exactly as the agent sent
them; an empty list means no plan has been received."
  (shepherd-session-plan session))

(defun shepherd-plan-current (session)
  "Return (INDEX . ENTRY) for SESSION's current plan step, or nil.
The current step is the first entry that is not completed.  Found by
position because the same step text can legitimately appear twice in a
plan, which makes text matching pick the wrong one."
  (cl-loop for entry in (shepherd-plan-entries session)
           for index from 0
           unless (equal "completed" (plist-get entry :status))
           return (cons index entry)))

(defun shepherd-plan-summary (session)
  "Return SESSION's progress as \"N/M done\", or nil when there is no plan."
  (let ((entries (shepherd-plan-entries session)))
    (when entries
      (format "%d/%d done"
              (cl-count "completed" entries
                        :key (lambda (entry) (plist-get entry :status))
                        :test #'equal)
              (length entries)))))

(defun shepherd--plan-line (entry index current)
  "Return a line for plan ENTRY at INDEX, marking CURRENT.
CURRENT is the (INDEX . ENTRY) pair from `shepherd-plan-current'.  The
marker column is padded on every line so the checkboxes line up, which is
what makes a long plan scannable at a glance."
  (let* ((completed (equal "completed" (plist-get entry :status)))
         (is-current (and current (= (car current) index)))
         (text (concat (if is-current "→ " "  ")
                       (if completed "[x] " "[ ] ")
                       (or (plist-get entry :content) "")
                       "\n")))
    (cond (is-current (propertize text 'face 'bold))
          (completed (propertize text 'face 'shepherd-reasoning))
          (t text))))

(defun shepherd-insert-plan (&optional session)
  "Render SESSION's plan into its transcript as one block.
The block's text is replaced on every update, so the list the agent sends
each time does not pile up as near-identical checklists.  With no plan, or
an empty one, the block is removed: an empty checklist is noise, and a
stale one would lie."
  (interactive (list (shepherd--current-session)))
  (let* ((entries (shepherd-plan-entries session))
         (current (shepherd-plan-current session))
         (block (cl-find-if (lambda (block)
                              (eq (shepherd-block-extra block) 'plan))
                            (shepherd-session-blocks session))))
    (cond
     ((null entries)
      (when block
        (setf (shepherd-session-blocks session)
              (delq block (shepherd-session-blocks session)))
        (shepherd-view-rebuild session)))
     (t
      (let ((text (concat (shepherd-plan-summary session) "\n"
                          (mapconcat (lambda (entry)
                                       (shepherd--plan-line
                                        entry
                                        (cl-position entry entries :test #'eq)
                                        current))
                                     entries ""))))
        (if block
            (progn
              (shepherd--replace-block-text block text)
              (shepherd-view-refresh session))
          ;; The plan is a row in the transcript like any other, so a turn
          ;; shows it where the agent sent it rather than at the buffer's end.
          (let ((block (shepherd--start-block session 'plan nil)))
            (setf (shepherd-block-extra block) 'plan
                  (shepherd-block-title block) "Plan")
            (shepherd--replace-block-text block text)
            (shepherd-view-refresh session))))))))

;;; Slash commands

(defun shepherd-read-command (session)
  "Return a slash command advertised by SESSION, chosen by the user.
Candidates show the name and the description; the name is parsed back out
of the selection rather than kept in a parallel list, so what the user
reads is exactly what they picked."
  (let ((commands (shepherd-session-commands session)))
    (unless commands
      (user-error "The agent has not advertised any slash commands for this session"))
    (let* ((candidates
            (mapcar (lambda (command)
                      (let ((description (plist-get command :description)))
                        (if (and description (not (string-empty-p description)))
                            (format "%s  %s" (plist-get command :name) description)
                          (plist-get command :name))))
                    commands))
           (choice (completing-read "Command: " candidates nil t)))
      (car (split-string choice "  " t)))))

(provide 'shepherd-plan)
;;; shepherd-plan.el ends here
