;;; shepherd-harness.el --- Named ACP harnesses  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)

(defconst shepherd--harnesses
  '((claude-code "Claude Code" "claude-agent-acp")
    (codex "Codex" "codex-acp")
    (opencode "OpenCode" "opencode" "acp")
    (copilot "GitHub Copilot" "copilot" "--acp" "--stdio")
    (pi "Pi" "pi-acp")
    (omp "omp"))
  "Presets (ID NAME . COMMAND) for local ACP agents.
The command also identifies the history store.  The empty command is
reserved for the native omp launcher, distinct from custom omp argv.
Optional protocol features come from initialize and session responses.")

(defcustom shepherd-default-harness 'omp
  "Harness for new sessions and stored history.
Set this buffer-locally for a project.  A non-nil `shepherd-agent-command'
takes precedence.  Changing this does not redirect existing sessions."
  :group 'shepherd
  :type `(choice ,@(mapcar (lambda (entry) `(const :tag ,(cadr entry) ,(car entry)))
                           shepherd--harnesses)))

(defcustom shepherd-agent-command nil
  "Override `shepherd-default-harness' with a custom ACP command.
Use a list of strings: executable followed by arguments.  No shell or
additional flags are involved.  The agent starts in your home directory;
Shepherd sends the project directory in the ACP request.  Live sessions
retain their original command."
  :group 'shepherd
  :type '(choice (const :tag "Use the selected harness" nil)
                 (cons :tag "ACP command" (string :tag "Executable")
                       (repeat :tag "Arguments" string))))

(defun shepherd-harness-command (harness)
  "Return the command for HARNESS, signalling an error for an unknown ID."
  (cddr (or (assq harness shepherd--harnesses)
            (user-error "Unknown Shepherd harness: %s" harness))))

(defun shepherd--configured-command ()
  "Return the effective command for this buffer."
  (or shepherd-agent-command (shepherd-harness-command shepherd-default-harness)))

(defun shepherd--omp-p (command)
  "Whether COMMAND uses the integrated omp launcher."
  (null command))

(defun shepherd-harness-name (command)
  "Return the human-readable harness label for captured COMMAND."
  (or (cl-loop for (_id label . argv) in shepherd--harnesses
               when (equal command argv) return label)
      (file-name-nondirectory (car command))))

(defun shepherd--read-harness ()
  "Read a harness ID by display name."
  (let* ((choices (mapcar (lambda (entry) (cons (cadr entry) (car entry)))
                          shepherd--harnesses))
         (default (car (rassq shepherd-default-harness choices))))
    (cdr (assoc (completing-read "Harness: " choices nil t nil nil default) choices))))

(defmacro shepherd--with-agent-command (command &rest body)
  "Use captured COMMAND rather than the current defaults during BODY."
  (declare (indent 1) (debug (form body)))
  `(let ((shepherd-agent-command ,command)
         (shepherd-default-harness 'omp))
     ,@body))

(provide 'shepherd-harness)
;;; shepherd-harness.el ends here
