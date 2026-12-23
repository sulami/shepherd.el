;;; shepherd-omp.el --- Built-in omp harness integration  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'shepherd-harness)
(require 'server)

(defcustom shepherd-executable nil
  "Path to the executable for the built-in omp integration.
When nil, search `exec-path' and then the mise install location."
  :group 'shepherd
  :type '(choice (const :tag "Find automatically" nil) file))

(defcustom shepherd-extra-arguments nil
  "Extra arguments for the built-in omp integration, such as `--model'.
For a custom agent, put its arguments in `shepherd-agent-command' instead."
  :group 'shepherd
  :type '(repeat string))

(defcustom shepherd-emacs-access t
  "Let built-in omp chats use emacsclient to interact with this Emacs.
Starting or resuming a chat reuses this editor's Unix socket or starts
its server.  The agent gets guidance to consult live buffers when useful;
no buffer contents are sent at startup.  Use this only for trusted chats:
emacsclient can evaluate arbitrary Lisp with your Emacs permissions.

Nil disables Shepherd's setup on the next start or restart.  It does not
stop a shared server or sandbox a process running as your user.  Sessions
with tools or extensions disabled, or restricted to trusted extensions,
do not get the integration."
  :group 'shepherd
  :type 'boolean)

(defun shepherd--executable-file-p (path)
  (and path (file-regular-p path) (file-executable-p path)))

(defun shepherd-executable ()
  "Return the omp executable to run, or signal an error.
Commands hold `exec-path' from startup, which for a GUI Emacs is not the
user's shell path, so the mise install location is checked explicitly."
  (or (and shepherd-executable
           (shepherd--executable-file-p shepherd-executable)
           shepherd-executable)
      (cl-loop for dir in (exec-path)
               for candidate = (expand-file-name "omp" dir)
               when (shepherd--executable-file-p candidate)
               return candidate)
      (let ((candidate (expand-file-name
                        "~/.local/share/mise/installs/github-can1357-oh-my-pi/latest/omp")))
        (and (shepherd--executable-file-p candidate) candidate))
      (user-error "Could not find an executable omp; set `shepherd-executable'")))

(defcustom shepherd-approval-mode 'write
  "Policy passed to omp via --approval-mode, not to other ACP agents.
The default allows edits and asks before running shell commands.  This
does not sandbox the agent.  `yolo' approves all tools."
  :group 'shepherd
  :type '(choice (const :tag "Allow edits, ask for commands" write)
                 (const :tag "Ask for commands, deny writes on omp 18" always-ask)
                 (const :tag "Ask once, then cache" always-ask-cached)
                 (const :tag "Approve everything" yolo)))

(defconst shepherd--emacs-extension
  ;; Follow the Lisp source link as well: straight can byte-compile in a
  ;; build directory while keeping non-Lisp files in the source checkout.
  (let* ((library (or load-file-name buffer-file-name))
         (directory (file-name-directory library))
         (source (expand-file-name "shepherd-omp.el" directory)))
    (expand-file-name "shepherd-emacs.js"
                      (file-name-directory
                       (file-truename (if (file-exists-p source) source library)))))
  "Bundled omp extension that adds editor guidance to the system prompt.")

(defun shepherd--emacs-environment ()
  "Return child environment entries for this editor, or nil for a plain chat."
  (when (and shepherd-emacs-access
             (not (cl-some (lambda (arg)
                             (string-match-p
                              "\\`--\\(?:no-tools\\|no-extensions\\|trusted-extension\\)\\(?:=\\|\\'\\)" arg))
                           shepherd-extra-arguments)))
    (condition-case err
        (let ((client (or (and invocation-directory
                               (locate-file "emacsclient"
                                            (list invocation-directory
                                                  (expand-file-name "bin" invocation-directory))
                                            nil #'shepherd--executable-file-p))
                          (executable-find "emacsclient")))
              (evaluator (file-name-with-extension shepherd--emacs-extension "sh")))
          (unless client (error "Could not find emacsclient"))
          (unless (file-readable-p shepherd--emacs-extension)
            (error "Missing omp extension: %s" shepherd--emacs-extension))
          (unless (shepherd--executable-file-p evaluator)
            (error "Missing or non-executable editor helper: %s" evaluator))
          ;; `server-running-p' alone can succeed for *another* Emacs.
          ;; `server-start' on our own live listener would disconnect clients.
          (unless (and server-process (process-live-p server-process))
            (when server-use-tcp (error "Not starting a TCP Emacs server"))
            (when (server-running-p)
              (error "Another Emacs owns server %s; choose a different server-name" server-name))
            (server-start))
          (unless (and server-process (process-live-p server-process)
                       (eq (process-contact server-process :family) 'local))
            (error "This Emacs has no live Unix server socket"))
          (list (concat "SHEPHERD_EMACSCLIENT=" client)
                (concat "SHEPHERD_EMACS_EVAL=" evaluator)
                (format "SHEPHERD_EMACS_PID=%d" (emacs-pid))
                (concat "SHEPHERD_EMACS_SOCKET=" (process-contact server-process :service))))
      (error (display-warning 'shepherd
                              (format "Chat has no editor integration: %s" (error-message-string err)))
             nil))))

(defun shepherd-omp-argv (approval editor-env)
  "Build omp's ACP command with APPROVAL and optional EDITOR-ENV."
  (append (list (shepherd-executable) "acp" "--approval-mode" (symbol-name approval))
          (when editor-env (list "--extension" shepherd--emacs-extension))
          shepherd-extra-arguments))

(provide 'shepherd-omp)
;;; shepherd-omp.el ends here
