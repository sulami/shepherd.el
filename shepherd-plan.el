;;; shepherd-plan.el --- Show the agent's plan and offer its commands  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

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
;; replaces the previous list within its turn.  Earlier turns keep their
;; checklists, while repeated updates do not bury the transcript under
;; near-identical checklists.
;;
;; Entry status is one of "pending", "in_progress" or "completed". Prefer
;; the first in-progress entry, falling back to the first unfinished entry.
;; Steps are identified by position, not text: a plan can contain the same
;; step text twice. Live entries reset on a new turn; old blocks stay put.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'shepherd-core)

(declare-function shepherd--current-session "shepherd" ())
(declare-function shepherd-activity-open "shepherd" (session prompt &optional display))
(declare-function shepherd-transcript-open "shepherd" (session &optional display))
(declare-function shepherd--block-region "shepherd-transcript" (block))
(declare-function shepherd-view-refresh "shepherd-transcript" (session &optional block))


(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defconst shepherd-plan-block-extra 'plan
  "Tag marking a transcript block as a turn's rendered plan.
Each turn's plan is one block: an update replaces that block's text, and
the view re-renders it without changing the Activity drawer's fold state.")

(defun shepherd-plan-entries (session)
  "Return SESSION's plan as a list of plists.
Each entry has :content, :priority and :status, exactly as the agent sent
them; an empty list means no plan has been received for this turn."
  (shepherd-session-plan session))

(defun shepherd-plan-current (session)
  "Return (INDEX . ENTRY) for SESSION's current plan step, or nil.
Prefer the first in-progress entry, then the first unfinished entry.
Use position because duplicate step text can legitimately occur."
  (let ((entries (shepherd-plan-entries session)))
    (or (cl-loop for entry in entries
                 for index from 0
                 when (equal "in_progress" (plist-get entry :status))
                 return (cons index entry))
        (cl-loop for entry in entries
                 for index from 0
                 unless (equal "completed" (plist-get entry :status))
                 return (cons index entry)))))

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
  "Render SESSION's plan as one block belonging to its current turn.
Updates replace that turn's checklist without changing earlier turns.
With no real prompt, reuse the orphan plan block.  An empty plan removes
its block while retaining the turn's activity summary.
Interactively, show the plan in its turn's activity buffer, or in the
conversation when no real prompt owns it; signal a user error if absent.
Noninteractive updates never select another buffer or window."
  (interactive (list (shepherd--current-session)))
  (let* ((entries (shepherd-plan-entries session))
         (current (shepherd-plan-current session))
         (turn (shepherd-session-turn-prompt session))
         (block (cl-find-if (lambda (block)
                              (and (eq (shepherd-block-extra block) 'plan)
                                   (eq (shepherd-block-turn block) turn)))
                            (shepherd-session-blocks session))))
    ;; A process reset clears live entries, not the retained checklist.
    ;; Only an incoming empty update may remove that historical block.
    (when (and (called-interactively-p 'interactive) (null entries))
      (user-error "No plan available for this session"))
    (cond
     ((null entries)
      (when block
        (shepherd--remove-block session block)))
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
              (shepherd-view-refresh session block))
          ;; Core places the plan in this turn's activity group, or leaves
          ;; it as an orphan when no real prompt owns it.
          (progn
            (setq block (shepherd--start-block session 'plan nil))
            (setf (shepherd-block-extra block) 'plan
                  (shepherd-block-title block) "Plan")
            (shepherd--replace-block-text block text)
            (shepherd-view-refresh session block))))))
    (when (called-interactively-p 'interactive)
      (if turn
          (shepherd-activity-open session turn)
        (shepherd-transcript-open session))
      (when-let* ((region (shepherd--block-region block)))
        (goto-char (car region))))))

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
