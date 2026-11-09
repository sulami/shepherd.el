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


(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defconst shepherd-plan-section-property 'shepherd-plan-section
  "Text property tagging a rendered plan, so a re-render can delete it.")

;;; Reading the plan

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

;;; Rendering the plan

(defun shepherd--plan-line (entry index current)
  "Return a propertized line for plan ENTRY at INDEX, marking CURRENT.
CURRENT is the (INDEX . ENTRY) pair from `shepherd-plan-current'.  The
marker column is padded on every line so the checkboxes line up, which is
what makes a long plan scannable at a glance."
  (let* ((completed (equal "completed" (plist-get entry :status)))
         (is-current (and current (= (car current) index)))
         (face (cond (is-current 'bold)
                     (completed 'shepherd-reasoning)))
         (text (concat (if is-current "→ " "  ")
                       (if completed "[X] " "[ ] ")
                       (or (plist-get entry :content) "")
                       "\n")))
    (if face (propertize text 'face face) text)))

(defun shepherd--insert-plan-section (title lines)
  "Insert TITLE and LINES as a section at point.
`magit-section' is optional, so the form is evaluated rather than called:
without the library a macro cannot be expanded, and the byte-compiler
would turn the form into a call to a function that does not exist.  The
fallback is a bold title, which is all the transcript can do without it.

The plan is wrapped in a throwaway root section because `magit-insert-section'
makes the first section of a buffer the implicit root and then skips the text
properties on it -- so a plan inserted as the first section would render, but
not be a section, and could neither fold nor be found."
  (if (require 'magit-section nil t)
      (eval `(magit-insert-section (shepherd-plan-root nil nil)
               (magit-insert-section (shepherd-plan nil nil)
                 (magit-insert-heading ,title)
                 (insert ,(apply #'concat lines))))
            t)
    (insert (propertize (concat title "\n") 'face 'bold))
    (insert (apply #'concat lines))))

(defun shepherd--remove-plan-section ()
  "Delete every previously rendered plan in the current buffer, if any.
Loops rather than deleting one region, so that text tagged twice -- by an
older version, or by a render that ran twice -- cannot survive as rubble."
  (let ((start (text-property-not-all (point-min) (point-max)
                                      shepherd-plan-section-property nil)))
    (while start
      (delete-region start
                     (next-single-property-change
                      start shepherd-plan-section-property nil (point-max)))
      (setq start (text-property-not-all (point-min) (point-max)
                                         shepherd-plan-section-property nil)))))

(defun shepherd-insert-plan (&optional session)
  "Render SESSION's plan at the end of its transcript.
The previous rendering is removed first, so this is safe to call on every
plan update.  With no plan, or an empty one, nothing is shown: an empty
checklist is noise, and a stale one would lie."
  (interactive (list (shepherd--current-session)))
  (let ((buffer (shepherd-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((inhibit-read-only t)
              (at-end (= (point) (point-max)))
              (entries (shepherd-plan-entries session))
              (current (shepherd-plan-current session)))
          (shepherd--remove-plan-section)
          (when entries
            (save-excursion
              (goto-char (point-max))
              (let ((start (point)))
                (unless (or (= start (point-min)) (eq (char-before start) ?\n))
                  (insert "\n"))
                (shepherd--insert-plan-section
                 (shepherd-plan-summary session)
                 (cl-loop for entry in entries
                          for index from 0
                          collect (shepherd--plan-line entry index current)))
                ;; Tagged from START so that deleting the section also drops
                ;; the blank line it was separated with, leaving no rubble.
                (put-text-property start (point)
                                   shepherd-plan-section-property t))))
          (when at-end (goto-char (point-max))))))))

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
