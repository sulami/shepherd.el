;;; omp-sessions-plan.el --- Show the agent's plan and offer its commands  -*- lexical-binding: t; -*-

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
(require 'omp-sessions-core)

(declare-function omp-sessions--current-session "omp-sessions" ())


(defgroup omp-sessions nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "omp-sessions-")

(defconst omp-sessions-plan-section-property 'omp-sessions-plan-section
  "Text property tagging a rendered plan, so a re-render can delete it.")

;;; Reading the plan

(defun omp-sessions-plan-entries (session)
  "Return SESSION's plan as a list of plists.
Each entry has :content, :priority and :status, exactly as the agent sent
them; an empty list means no plan has been received."
  (omp-sessions-session-plan session))

(defun omp-sessions-plan-current (session)
  "Return (INDEX . ENTRY) for SESSION's current plan step, or nil.
The current step is the first entry that is not completed.  Found by
position because the same step text can legitimately appear twice in a
plan, which makes text matching pick the wrong one."
  (cl-loop for entry in (omp-sessions-plan-entries session)
           for index from 0
           unless (equal "completed" (plist-get entry :status))
           return (cons index entry)))

(defun omp-sessions-plan-summary (session)
  "Return SESSION's progress as \"N/M done\", or nil when there is no plan."
  (let ((entries (omp-sessions-plan-entries session)))
    (when entries
      (format "%d/%d done"
              (cl-count "completed" entries
                        :key (lambda (entry) (plist-get entry :status))
                        :test #'equal)
              (length entries)))))

;;; Rendering the plan

(defun omp-sessions--plan-line (entry index current)
  "Return a propertized line for plan ENTRY at INDEX, marking CURRENT.
CURRENT is the (INDEX . ENTRY) pair from `omp-sessions-plan-current'.  The
marker column is padded on every line so the checkboxes line up, which is
what makes a long plan scannable at a glance."
  (let* ((completed (equal "completed" (plist-get entry :status)))
         (is-current (and current (= (car current) index)))
         (face (cond (is-current 'bold)
                     (completed 'omp-sessions-reasoning)))
         (text (concat (if is-current "→ " "  ")
                       (if completed "[X] " "[ ] ")
                       (or (plist-get entry :content) "")
                       "\n")))
    (if face (propertize text 'face face) text)))

(defun omp-sessions--insert-plan-section (title lines)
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
      (eval `(magit-insert-section (omp-sessions-plan-root nil nil)
               (magit-insert-section (omp-sessions-plan nil nil)
                 (magit-insert-heading ,title)
                 (insert ,(apply #'concat lines))))
            t)
    (insert (propertize (concat title "\n") 'face 'bold))
    (insert (apply #'concat lines))))

(defun omp-sessions--remove-plan-section ()
  "Delete every previously rendered plan in the current buffer, if any.
Loops rather than deleting one region, so that text tagged twice -- by an
older version, or by a render that ran twice -- cannot survive as rubble."
  (let ((start (text-property-not-all (point-min) (point-max)
                                      omp-sessions-plan-section-property nil)))
    (while start
      (delete-region start
                     (next-single-property-change
                      start omp-sessions-plan-section-property nil (point-max)))
      (setq start (text-property-not-all (point-min) (point-max)
                                         omp-sessions-plan-section-property nil)))))

(defun omp-sessions-insert-plan (&optional session)
  "Render SESSION's plan at the end of its transcript.
The previous rendering is removed first, so this is safe to call on every
plan update.  With no plan, or an empty one, nothing is shown: an empty
checklist is noise, and a stale one would lie."
  (interactive (list (omp-sessions--current-session)))
  (let ((buffer (omp-sessions-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((inhibit-read-only t)
              (at-end (= (point) (point-max)))
              (entries (omp-sessions-plan-entries session))
              (current (omp-sessions-plan-current session)))
          (omp-sessions--remove-plan-section)
          (when entries
            (save-excursion
              (goto-char (point-max))
              (let ((start (point)))
                (unless (or (= start (point-min)) (eq (char-before start) ?\n))
                  (insert "\n"))
                (omp-sessions--insert-plan-section
                 (omp-sessions-plan-summary session)
                 (cl-loop for entry in entries
                          for index from 0
                          collect (omp-sessions--plan-line entry index current)))
                ;; Tagged from START so that deleting the section also drops
                ;; the blank line it was separated with, leaving no rubble.
                (put-text-property start (point)
                                   omp-sessions-plan-section-property t))))
          (when at-end (goto-char (point-max))))))))

;;; Slash commands

(defun omp-sessions-read-command (session)
  "Return a slash command advertised by SESSION, chosen by the user.
Candidates show the name and the description; the name is parsed back out
of the selection rather than kept in a parallel list, so what the user
reads is exactly what they picked."
  (let ((commands (omp-sessions-session-commands session)))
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

(provide 'omp-sessions-plan)
;;; omp-sessions-plan.el ends here
