;;; omp-sessions.el --- Run and observe omp sessions from Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, processes
;; URL: https://codeberg.org/sulami/omp-sessions

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A small, project-aware client for omp (the agent harness), in the spirit
;; of Zen: start sessions in project roots, talk to them from a buffer, and
;; keep a single list of what is running and which session is mid-turn.
;;
;; Emacs owns the child process, so turn state is exact rather than guessed.
;; Entry points:
;;
;;   M-x omp-sessions-new        start a session in the project root
;;   M-x omp-sessions-list       show every session and its turn state
;;   M-x omp-sessions-send       prompt the session at point
;;
;; The session buffer uses `omp-sessions-mode', a read-only transcript
;; with a mode line indicator; the list buffer refreshes on every turn
;; boundary.

;;; Code:

(require 'omp-sessions-core)
(require 'omp-sessions-diff)
(require 'omp-sessions-notify)
(require 'omp-sessions-costs)
(require 'omp-sessions-plan)
(require 'project)
(require 'cl-lib)

(defgroup omp-sessions nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "omp-sessions-")

(defvar-local omp-sessions--session nil
  "The session struct a transcript buffer displays.")

(defface omp-sessions-busy
  '((t :inherit warning))
  "Face for a session that is mid-turn.")

(defface omp-sessions-idle
  '((t :inherit success))
  "Face for a session waiting for input.")

(defface omp-sessions-error
  '((t :inherit error))
  "Face for a session that failed.")

;; These deliberately do not inherit font-lock faces.  Themes disagree
;; wildly about them -- leuven paints font-lock-doc-face green, which made
;; reasoning look like a string literal -- so the transcript defines its own
;; so reasoning stays a quiet grey and prompts stay unmistakable under any
;; theme.

(defface omp-sessions-reasoning
  '((((class color) (background light)) :foreground "gray45")
    (((class color) (background dark)) :foreground "gray60")
    (t :inherit shadow))
  "Face for the agent's reasoning, kept out of the foreground colour.")

(defface omp-sessions-prompt
  '((((class color) (background light))
     :foreground "gray20" :background "gray93" :weight bold)
    (((class color) (background dark))
     :foreground "gray95" :background "gray20" :weight bold)
    (t :inherit bold))
  "Face for a prompt the user sent, which should stand out from output.")

(defface omp-sessions-tool
  '((t :inherit font-lock-warning-face))
  "Face for a tool call heading.")

;;; Transcript buffers

(defun omp-sessions--status-face (status)
  "Face for STATUS."
  (pcase status
    ('busy 'omp-sessions-busy)
    ('idle 'omp-sessions-idle)
    ('error 'omp-sessions-error)
    (_ 'shadow)))

(defvar-keymap omp-sessions-mode-map
  :doc "Keymap for `omp-sessions-mode'."
  "RET" #'omp-sessions-send
  "i"   #'omp-sessions-send
  "C-c C-c" #'omp-sessions-send
  "m"   #'omp-sessions-switch-model
  "t"   #'omp-sessions-switch-thinking
  "M"   #'omp-sessions-switch-mode
  "d"   #'omp-sessions-diff-at-point
  "D"   #'omp-sessions-show-repo-diff
  "o"   #'omp-sessions-visit-location
  "C-c s" #'omp-sessions-steer-edit
  "C-c p" #'omp-sessions-insert-plan
  "TAB" #'omp-sessions-toggle-fold
  "S-TAB" #'omp-sessions-toggle-all-folds
  "g"   #'omp-sessions-refresh-list
  "q"   #'quit-window)

(defun omp-sessions--section-bounds (pos)
  "Return (START . END) covering the transcript section containing POS, or nil.
Returns nil when POS falls outside every section, for instance in the
prompt echo above the first one; callers must treat that as \"nothing to
fold\" rather than defaulting to the whole buffer."
  (when-let* ((section (omp-sessions--section-at pos)))
    (cons (plist-get section :start) (plist-get section :end))))

(defun omp-sessions--set-section-folded (section folded)
  "Mark SECTION as FOLDED and apply that to its body and heading.
Only the body is made invisible; the heading stays readable, and its own
face is restored rather than replaced, so folding and unfolding is not
lossy."
  (let* ((start (plist-get section :start))
         (end (plist-get section :end))
         (body-start (save-excursion
                       (goto-char start)
                       (line-beginning-position 2)))
         (heading-end (save-excursion
                        (goto-char start)
                        (line-end-position))))
    (setf (plist-get section :folded) folded)
    (when (< body-start end)
      (let ((inhibit-read-only t))
        (save-excursion
          (remove-text-properties body-start end '(invisible nil))
          (when folded
            (put-text-property body-start end 'invisible 'omp-sessions-fold))
          (remove-text-properties start heading-end '(face nil))
          (add-face-text-property
           start heading-end
           (if folded 'bold
             (omp-sessions--block-face
              (get-text-property start 'omp-sessions-heading)))
           nil))))))

(defun omp-sessions-toggle-fold (&optional pos)
  "Fold or unfold the section at POS, defaulting to point.
Uses `invisible' text properties rather than `outline-mode': a process
filter appends the transcript, and text properties travel with the text
they were put on, whereas overlays would have to be moved on every chunk.
The folded state is also recorded on the section, so text streamed in
later is hidden too."
  (interactive)
  (when-let* ((section (omp-sessions--section-at (or pos (point)))))
    (omp-sessions--set-section-folded
     section (not (plist-get section :folded)))))

(defun omp-sessions-toggle-all-folds ()
  "Fold or unfold every section in the transcript."
  (interactive)
  (let* ((buffer (current-buffer))
         (sections (cl-remove-if-not (lambda (section)
                                       (eq (plist-get section :buffer) buffer))
                                     (reverse omp-sessions--sections))))
    (when sections
      ;; The first section decides the direction for all of them.
      (let ((target (not (plist-get (car sections) :folded))))
        (dolist (section sections)
          (omp-sessions--set-section-folded section target))))))

(define-derived-mode omp-sessions-mode special-mode "omp"
  "Major mode for an omp session transcript.

The transcript is read-only; type a prompt with \\[omp-sessions-send].
Output streams in while the agent works, and the mode line shows
whether the session is idle or mid-turn.

Sections (reasoning, response, tool calls) fold with \\[omp-sessions-toggle-fold]."
  (setq-local omp-sessions--session nil)
  (setq-local truncate-lines nil)
  (setq-local mode-line-process
              '(:eval (omp-sessions--mode-line-status omp-sessions--session)))
  ;; `invisible' is honoured only when the property appears in this list.
  ;; Set it rather than `add-to-invisibility-spec': that signals when the
  ;; spec is the symbol `t', which is what a fresh `special-mode' buffer
  ;; inherits, and the error would abort the rest of mode setup.
  (setq-local buffer-invisibility-spec '((omp-sessions-fold . t))))

(declare-function evil-set-initial-state "evil-core" (mode state))

(with-eval-after-load 'evil
  ;; `special-mode' lands in normal state under a global `evil-mode', which
  ;; rebinds RET and `i' to `evil-ret'/`evil-insert', so the transcript's
  ;; own keys never fire.  Keep the mode in Emacs state; it is a read-only
  ;; log rather than an editing buffer.
  (evil-set-initial-state 'omp-sessions-mode 'emacs))

(defun omp-sessions-refresh-list ()
  "Refresh the sessions list buffer, if it exists."
  (interactive)
  (when-let* ((buffer (get-buffer "*omp sessions*")))
    (with-current-buffer buffer
      (when (derived-mode-p 'omp-sessions-list-mode)
        (omp-sessions-list--refresh)))))

(defun omp-sessions--open-transcript (session)
  "Display SESSION's transcript buffer."
  (let ((buffer (omp-sessions-session-buffer session)))
    (with-current-buffer buffer
      (omp-sessions-mode)
      (setq-local omp-sessions--session session))
    (pop-to-buffer buffer)))

;;; Turns

(defun omp-sessions--read-prompt (session)
  "Read a prompt for SESSION, completing slash commands.
Completion is offered only for an empty-ish input that begins with `/',
because omp's commands are only meaningful at the start of a prompt and
running a 50-entry completion on every keystroke of a normal sentence
would be pure overhead."
  (let ((text (read-string "Prompt: ")))
    (if (and (not (string-empty-p text))
             (string-prefix-p "/" text)
             (null (cdr (split-string text " " t))))
        (let* ((commands (omp-sessions-session-commands session))
               (names (mapcar (lambda (c) (plist-get c :name)) commands))
               (stripped (substring text 1)))
          (if (null commands)
              text
            (concat "/"
                    (completing-read
                     "Command: "
                     (lambda (string predicate action)
                       (if (eq action 'metadata)
                           '(metadata
                             (category . omp-sessions-command)
                             (annotation-function
                              . (lambda (candidate)
                                  (when-let* ((c (cl-find candidate commands
                                                          :key (lambda (x) (plist-get x :name))
                                                          :test #'equal)))
                                    (concat "  " (or (plist-get c :description) ""))))))
                         (complete-with-action action names string predicate)))
                     nil t nil nil stripped))))
      text)))

(defun omp-sessions-send (text)
  "Send TEXT to the session in the current transcript buffer."
  (interactive
   (list (omp-sessions--read-prompt
          (or omp-sessions--session
              (user-error "Not an omp session buffer")))))
  (let ((session (or omp-sessions--session
                     (user-error "Not an omp session buffer"))))
    (omp-sessions-send-prompt session text)))

;;; Starting sessions

(defun omp-sessions-project-root (&optional directory)
  "Return the project root for DIRECTORY, or DIRECTORY itself.

Projectile wins when it is loaded and recognises the directory: it is
what this config actually uses, and it finds `.projectile'-marked trees
that `project-current' does not.  `project-current' is the fallback for
built-in project.el setups, and the directory itself for anything else.

`projectile-global-mode' need not be on -- it only installs the project.el
integration -- so `projectile-project-root' is called directly rather than
relying on `project-current' to route through it."
  (let ((default-directory (or directory default-directory)))
    (cond
     ((and (fboundp 'projectile-project-root)
           (ignore-errors (projectile-project-root))))
     ((project-current) (project-root (project-current)))
     (t (expand-file-name default-directory)))))

;;;###autoload
(defun omp-sessions-new (&optional directory)
  "Start an omp session in DIRECTORY, defaulting to the project root."
  (interactive)
  (let* ((root (omp-sessions-project-root directory))
         (session (omp-sessions-start root)))
    (message "Starting omp in %s…" root)
    (omp-sessions--open-transcript session)))

;;;###autoload
(defun omp-sessions-list ()
  "Show a list of running omp sessions."
  (interactive)
  (let ((buffer (get-buffer-create "*omp sessions*")))
    (with-current-buffer buffer
      (omp-sessions-list-mode)
      (omp-sessions-list--refresh))
    (pop-to-buffer buffer)))

;;;###autoload
(defun omp-sessions-send-to-project (prompt)
  "Start a session in the project root and send PROMPT to it."
  (interactive "sPrompt: ")
  (let ((root (omp-sessions-project-root)))
    (message "Starting omp in %s…" root)
    (omp-sessions-start
     root
     (lambda (ready)
       (omp-sessions-send-prompt ready prompt)))))

;;; Sessions list

(defvar-keymap omp-sessions-list-mode-map
  :doc "Keymap for `omp-sessions-list-mode'."
  "RET" #'omp-sessions-list-visit
  "o"   #'omp-sessions-list-visit
  "n"   #'next-line
  "p"   #'previous-line
  "g"   #'omp-sessions-list--refresh
  "r"   #'omp-sessions-resume
  "k"   #'omp-sessions-list-kill
  "s"   #'omp-sessions-list-send)

(define-derived-mode omp-sessions-list-mode special-mode "omp-sessions"
  "Major mode for listing omp sessions."
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function
              (lambda (&rest _) (omp-sessions-list--refresh))))

(defun omp-sessions-format-elapsed (seconds)
  "Format SECONDS as one human unit: 2s, 3m, 4h, 3d.
One unit only -- the largest that applies -- so the timer reads at a glance
and never grows past the width reserved for it."
  (let ((seconds (floor (or seconds 0))))
    (cond ((< seconds 60) (format "%ds" seconds))
          ((< seconds 3600) (format "%dm" (/ seconds 60)))
          ((< seconds 86400) (format "%dh" (/ seconds 3600)))
          (t (format "%dd" (/ seconds 86400))))))

(defun omp-sessions--day-rank (time)
  "Return (HEADING . RANK) for TIME.
Rank orders the headings by distance: Today 0, Yesterday 1, a weekday its
day count, then the wider buckets.  Sorting the headings by name instead
would put \"Older\" before \"Previous 30 days\" and order weekdays
alphabetically rather than by how long ago they were."
  (let* ((today (time-to-days nil))
         (when (time-to-days time))
         (days (- today when)))
    (cond ((<= days 0) (cons "Today" 0))
          ((= days 1) (cons "Yesterday" 1))
          ((<= days 6) (cons (format-time-string "%A" time) days))
          ((<= days 30) (cons "Previous 30 days" 7))
          (t (cons "Older" 8)))))

(defun omp-sessions--day-name (time)
  "Return the group heading for TIME.  See `omp-sessions--day-rank'."
  (car (omp-sessions--day-rank time)))

(defun omp-sessions--needs-attention-p (session)
  "Non-nil when SESSION is waiting on the user.
A busy session is working, not waiting; the interesting case is a session
that has stopped with something for the reader to answer."
  (and (not (omp-sessions-busy-p session))
       (eq (omp-sessions-session-status session) 'waiting)))

(defun omp-sessions-list--entries ()
  "Return (HEADING . SESSIONS) groups for display, empty ones omitted.
Attention first, then day buckets by distance, most recent first within
each group."
  (let ((groups (make-hash-table :test #'equal))
        (ranks (make-hash-table :test #'equal)))
    (dolist (session omp-sessions--sessions)
      (let* ((activity (omp-sessions-session-last-activity session))
             (attention (omp-sessions--needs-attention-p session))
             (pair (if attention
                       (cons "Needs attention" -1)
                     (omp-sessions--day-rank (or activity (seconds-to-time 0)))))
             (heading (car pair)))
        (puthash heading (cons session (gethash heading groups)) groups)
        (puthash heading (cdr pair) ranks)))
    ;; A heading with no sessions is not information; drop it rather than
    ;; printing an empty group.
    (mapcar (lambda (heading)
              (cons heading
                    (sort (gethash heading groups)
                          (lambda (a b)
                            (> (or (omp-sessions-session-last-activity a) 0)
                               (or (omp-sessions-session-last-activity b) 0))))))
            (sort (hash-table-keys groups)
                  (lambda (a b)
                    (let ((ra (gethash a ranks)) (rb (gethash b ranks)))
                      (if (= ra rb) (string< a b) (< ra rb))))))))

(defun omp-sessions--state (session)
  "Return the display state string for SESSION."
  (cond
   ((omp-sessions-busy-p session) "running")
   (t (pcase (omp-sessions-session-status session)
        ('starting "starting")
        ('idle "idle")
        ('error "error")
        (_ (format "%s" (omp-sessions-session-status session)))))))

(defun omp-sessions--timer-label (session)
  "Return the elapsed-time label for SESSION, or nil.
Only a running turn has a clock: a finished session showing a frozen
duration reads as if it were still working."
  (when-let* ((started (omp-sessions-session-turn-started session)))
    (when (omp-sessions-busy-p session)
      (omp-sessions-format-elapsed (- (float-time) started)))))

(defun omp-sessions-list--refresh ()
  "Redraw the sessions list, grouped by attention and recency."
  (let ((inhibit-read-only t)
        (point-at-entry (get-text-property (point) 'omp-sessions-session)))
    (erase-buffer)
    (insert (propertize "omp sessions\n" 'face 'bold))
    (let ((groups (omp-sessions-list--entries)))
      (if (not groups)
          (insert "\nNo sessions.  Start one with M-x omp-sessions-new.\n")
        (dolist (group groups)
          (insert (propertize (format "\n%s\n" (car group))
                              'face 'font-lock-keyword-face))
          (dolist (session (cdr group))
            (let ((start (point)))
              (insert (propertize (format "  %-9s " (omp-sessions--state session))
                                  'face (if (omp-sessions-busy-p session)
                                            'omp-sessions-busy
                                          (omp-sessions--status-face
                                           (omp-sessions-session-status session))))
                      (propertize (abbreviate-file-name
                                   (directory-file-name
                                    (omp-sessions-session-cwd session)))
                                  'face 'default)
                      (if-let* ((model (omp-sessions-model-label session)))
                          (propertize (format "  %s" model)
                                      'face 'font-lock-constant-face)
                        "")
                      (if-let* ((timer (omp-sessions--timer-label session)))
                          (propertize (format "  (%s)" timer) 'face 'shadow)
                        "")
                      (if-let* ((cost (omp-sessions-session-cost session)))
                          (propertize (format "  $%.4f" cost) 'face 'shadow)
                        "")
                      "\n")
              (put-text-property start (point) 'omp-sessions-session session))))))
    (goto-char (point-min))
    (when point-at-entry
      (omp-sessions-list--goto-session point-at-entry))))

(defun omp-sessions-list--goto-session (session)
  "Move point to SESSION's line, if present."
  (goto-char (point-min))
  (let ((found nil))
    (while (and (not found) (not (eobp)))
      (if (eq (get-text-property (point) 'omp-sessions-session) session)
          (setq found t)
        (forward-line 1)))
    (unless found (goto-char (point-min)))))

(defun omp-sessions-list--session-at-point ()
  "Return the session on the current line."
  (or (get-text-property (point) 'omp-sessions-session)
      (user-error "No session on this line")))

(defun omp-sessions-list-visit ()
  "Open the transcript for the session at point."
  (interactive)
  (omp-sessions--open-transcript (omp-sessions-list--session-at-point)))

(defun omp-sessions-list-kill ()
  "Stop the session at point."
  (interactive)
  (let ((session (omp-sessions-list--session-at-point)))
    (when (yes-or-no-p (format "Stop session in %s? "
                               (omp-sessions-session-cwd session)))
      (omp-sessions-stop session)
      (omp-sessions-list--refresh))))

(defun omp-sessions-list-send (text)
  "Send TEXT to the session at point."
  (interactive "sPrompt: ")
  (omp-sessions-send-prompt (omp-sessions-list--session-at-point) text)
  (omp-sessions-list--refresh))

;;; Mode line

(defun omp-sessions--mode-line-status (session)
  "Return a mode line fragment for SESSION.
Turn state first, then mode, model and cost, so a busy session is
obvious at a glance and the rest stays visible while working."
  (when session
    (list " ["
          (propertize (omp-sessions--state session)
                      'face (if (omp-sessions-busy-p session)
                                'omp-sessions-busy
                              (omp-sessions--status-face
                               (omp-sessions-session-status session))))
          "]"
          (when-let* ((mode (omp-sessions-config-value session "mode")))
            (unless (equal mode "default")
              (concat " " (propertize mode 'face 'font-lock-keyword-face))))
          (when-let* ((model (omp-sessions-model-label session)))
            (concat " " (propertize model 'face 'font-lock-constant-face)))
          (when-let* ((thinking (omp-sessions-config-value session "thinking")))
            (unless (member thinking '("off" nil))
              (concat "/" (propertize thinking 'face 'shadow))))
          (when-let* ((cost (omp-sessions-costs-label session)))
            (concat " " (propertize cost 'face 'shadow))))))

;;; Model and options

(defun omp-sessions--read-option (session id prompt)
  "Ask for one of SESSION's values for config option ID, using PROMPT.
Returns the value string, completing over both the value and its label."
  (let* ((option (or (omp-sessions-config-option session id)
                     (user-error "Session has no %s option" id)))
         (choices (plist-get option :options))
         (names (mapcar (lambda (choice)
                          (if (cdr choice)
                              (format "%s  %s" (car choice) (cdr choice))
                            (car choice)))
                        choices))
         (answer (completing-read
                  prompt
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (category . omp-sessions-option))
                      (complete-with-action action names string predicate)))
                  nil t)))
    ;; The candidate is "VALUE  LABEL", so take the value back off it.
    (car (split-string answer "  " t))))

(defun omp-sessions--current-session ()
  "Return the session in the current buffer, or signal a user error."
  (or omp-sessions--session
      (user-error "Not an omp session buffer")))

;;;###autoload
(defun omp-sessions-switch-model (model)
  "Switch the current session's model to MODEL."
  (interactive
   (list (omp-sessions--read-option (omp-sessions--current-session)
                                    "model" "Model: ")))
  (omp-sessions-set-config-option
   (omp-sessions--current-session) "model" model
   (lambda (s)
     (message "omp (%s) now using %s"
              (omp-sessions--short-name s)
              (or (omp-sessions-model-label s) "another model")))))

;;;###autoload
(defun omp-sessions-switch-thinking (level)
  "Switch the current session's thinking level to LEVEL."
  (interactive
   (list (omp-sessions--read-option (omp-sessions--current-session)
                                    "thinking" "Thinking: ")))
  (omp-sessions-set-config-option
   (omp-sessions--current-session) "thinking" level
   (lambda (s)
     (message "omp (%s) thinking: %s"
              (omp-sessions--short-name s)
              (or (omp-sessions-config-value s "thinking") "?")))))

;;;###autoload
(defun omp-sessions-switch-mode (mode)
  "Switch the current session's agent mode to MODE.
`default' runs tools normally; `plan' drafts a plan first."
  (interactive
   (list (omp-sessions--read-option (omp-sessions--current-session)
                                    "mode" "Mode: ")))
  (omp-sessions-set-config-option
   (omp-sessions--current-session) "mode" mode
   (lambda (s)
     (message "omp (%s) mode: %s"
              (omp-sessions--short-name s)
              (or (omp-sessions-config-value s "mode") "?")))))

(defun omp-sessions--after-turn (session)
  "Refresh the sessions list after SESSION changes state."
  (when-let* ((buffer (get-buffer "*omp sessions*")))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (derived-mode-p 'omp-sessions-list-mode)
          (omp-sessions-list--refresh)))))
  (when (buffer-live-p (omp-sessions-session-buffer session))
    (with-current-buffer (omp-sessions-session-buffer session)
      (force-mode-line-update))))

(add-hook 'omp-sessions-turn-hook #'omp-sessions--after-turn)

(with-eval-after-load 'evil
  ;; Same reason as `omp-sessions-mode': under a global `evil-mode' the
  ;; normal state swallows RET, s, k and g, leaving the list unusable.
  (evil-set-initial-state 'omp-sessions-list-mode 'emacs))

(defun omp-sessions-diff-at-point ()
  "Show the newest edit snapshot for the session in this buffer.
With several files touched, prompts for which one."
  (interactive)
  (let* ((session (or omp-sessions--session
                      (user-error "Not an omp session buffer")))
         (diffs (omp-sessions-session-diffs session)))
    (unless diffs
      (user-error "No edits recorded for this session"))
    (omp-sessions-show-diff
     session
     (if (= 1 (length diffs))
         (car diffs)
       (let* ((paths (mapcar (lambda (d) (plist-get d :path)) diffs))
              (choice (completing-read "Diff for: "
                                       (mapcar #'abbreviate-file-name paths)
                                       nil t)))
         (cl-find-if (lambda (d)
                       (equal (abbreviate-file-name (plist-get d :path)) choice))
                     diffs))))))

;;; Persistence commands

(defun omp-sessions--describe-entry (entry)
  "Return a completion candidate for recorded session ENTRY."
  (format "%-22s %s"
          (or (and (plist-get entry :title)
                   (not (string-empty-p (plist-get entry :title)))
                   (plist-get entry :title))
              (substring (plist-get entry :id) 0 8))
          (abbreviate-file-name (directory-file-name (plist-get entry :cwd)))))

;;;###autoload
(defun omp-sessions-resume ()
  "Resume a session stored by the agent, in its project directory.
The list comes from `session/list', so it includes sessions started
outside Emacs."
  (interactive)
  (let* ((recorded (omp-sessions-recorded t))
         (entries (mapcar #'omp-sessions--describe-entry recorded))
         (entry (and entries
                     (nth (cl-position (completing-read "Resume omp session: "
                                                        entries nil t)
                                       entries :test #'equal)
                          recorded))))
    (unless entry
      (user-error "No sessions stored by the agent"))
    (let ((session (omp-sessions-start (plist-get entry :cwd) nil (plist-get entry :id))))
      (message "Resuming omp session in %s…" (plist-get entry :cwd))
      (omp-sessions--open-transcript session))))

(provide 'omp-sessions)
;;; omp-sessions.el ends here
