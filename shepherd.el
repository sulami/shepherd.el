;;; shepherd.el --- Run and observe omp sessions from Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, processes
;; URL: https://codeberg.org/sulami/shepherd

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A small, project-aware client for omp (the agent harness), in the spirit
;; of Zen: start sessions in project roots, talk to them from a buffer, and
;; keep a single list of what is running and which session is mid-turn.
;;
;; Emacs owns the child process, so turn state is exact rather than guessed.
;; Entry points:
;;
;;   M-x shepherd-new        start a session in the project root
;;   M-x shepherd-list       show every session and its turn state
;;   M-x shepherd-send       prompt the session at point
;;
;; The session buffer uses `shepherd-mode', a read-only transcript
;; with a mode line indicator; the list buffer refreshes on every turn
;; boundary.

;;; Code:

(require 'shepherd-core)
(require 'shepherd-diff)
(require 'shepherd-notify)
(require 'shepherd-costs)
(require 'shepherd-plan)
(require 'project)
(require 'cl-lib)

(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defvar-local shepherd--session nil
  "The session struct a transcript buffer displays.")

(defface shepherd-busy
  '((t :inherit warning))
  "Face for a session that is mid-turn.")

(defface shepherd-idle
  '((t :inherit success))
  "Face for a session waiting for input.")

(defface shepherd-error
  '((t :inherit error))
  "Face for a session that failed.")

;; These deliberately do not inherit font-lock faces.  Themes disagree
;; wildly about them -- leuven paints font-lock-doc-face green, which made
;; reasoning look like a string literal -- so the transcript defines its own
;; so reasoning stays a quiet grey and prompts stay unmistakable under any
;; theme.

(defface shepherd-reasoning
  '((((class color) (background light)) :foreground "gray45")
    (((class color) (background dark)) :foreground "gray60")
    (t :inherit shadow))
  "Face for the agent's reasoning, kept out of the foreground colour.")

(defface shepherd-prompt
  '((((class color) (background light))
     :foreground "gray20" :background "gray93" :weight bold)
    (((class color) (background dark))
     :foreground "gray95" :background "gray20" :weight bold)
    (t :inherit bold))
  "Face for a prompt the user sent, which should stand out from output.")

(defface shepherd-tool
  '((t :inherit font-lock-warning-face))
  "Face for a tool call heading.")

;;; Transcript buffers

(defun shepherd--status-face (status)
  "Face for STATUS."
  (pcase status
    ('busy 'shepherd-busy)
    ('idle 'shepherd-idle)
    ('error 'shepherd-error)
    (_ 'shadow)))

(defvar-keymap shepherd-mode-map
  :doc "Keymap for `shepherd-mode'."
  "RET" #'shepherd-send
  "i"   #'shepherd-send
  "C-c C-c" #'shepherd-send
  "m"   #'shepherd-switch-model
  "t"   #'shepherd-switch-thinking
  "M"   #'shepherd-switch-mode
  "d"   #'shepherd-diff-at-point
  "D"   #'shepherd-show-repo-diff
  "o"   #'shepherd-visit-location
  "C-c s" #'shepherd-steer-edit
  "C-c p" #'shepherd-insert-plan
  "TAB" #'shepherd-toggle-fold
  "S-TAB" #'shepherd-toggle-all-folds
  "g"   #'shepherd-refresh-list
  "q"   #'quit-window)

(defun shepherd--section-bounds (pos)
  "Return (START . END) covering the transcript section containing POS, or nil.
Returns nil when POS falls outside every section, for instance in the
prompt echo above the first one; callers must treat that as \"nothing to
fold\" rather than defaulting to the whole buffer."
  (when-let* ((section (shepherd--section-at pos)))
    (cons (plist-get section :start) (plist-get section :end))))

(defun shepherd--set-section-folded (section folded)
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
            (put-text-property body-start end 'invisible 'shepherd-fold))
          (remove-text-properties start heading-end '(face nil))
          (add-face-text-property
           start heading-end
           (if folded 'bold
             (shepherd--block-face
              (get-text-property start 'shepherd-heading)))
           nil))))))

(defun shepherd-toggle-fold (&optional pos)
  "Fold or unfold the section at POS, defaulting to point.
Uses `invisible' text properties rather than `outline-mode': a process
filter appends the transcript, and text properties travel with the text
they were put on, whereas overlays would have to be moved on every chunk.
The folded state is also recorded on the section, so text streamed in
later is hidden too."
  (interactive)
  (when-let* ((section (shepherd--section-at (or pos (point)))))
    (shepherd--set-section-folded
     section (not (plist-get section :folded)))))

(defun shepherd-toggle-all-folds ()
  "Fold or unfold every section in the transcript."
  (interactive)
  (let* ((buffer (current-buffer))
         (sections (cl-remove-if-not (lambda (section)
                                       (eq (plist-get section :buffer) buffer))
                                     (reverse shepherd--sections))))
    (when sections
      ;; The first section decides the direction for all of them.
      (let ((target (not (plist-get (car sections) :folded))))
        (dolist (section sections)
          (shepherd--set-section-folded section target))))))

(define-derived-mode shepherd-mode special-mode "shepherd"
  "Major mode for a shepherd session transcript.

The transcript is read-only; type a prompt with \\[shepherd-send].
Output streams in while the agent works, and the mode line shows
whether the session is idle or mid-turn.

Sections (reasoning, response, tool calls) fold with \\[shepherd-toggle-fold]."
  (setq-local shepherd--session nil)
  (setq-local truncate-lines nil)
  (setq-local mode-line-process
              '(:eval (shepherd--mode-line-status shepherd--session)))
  ;; `invisible' is honoured only when the property appears in this list.
  ;; Set it rather than `add-to-invisibility-spec': that signals when the
  ;; spec is the symbol `t', which is what a fresh `special-mode' buffer
  ;; inherits, and the error would abort the rest of mode setup.
  (setq-local buffer-invisibility-spec '((shepherd-fold . t))))

(declare-function evil-set-initial-state "evil-core" (mode state))

(with-eval-after-load 'evil
  ;; `special-mode' lands in normal state under a global `evil-mode', which
  ;; rebinds RET and `i' to `evil-ret'/`evil-insert', so the transcript's
  ;; own keys never fire.  Keep the mode in Emacs state; it is a read-only
  ;; log rather than an editing buffer.
  (evil-set-initial-state 'shepherd-mode 'emacs))

(defun shepherd-refresh-list ()
  "Refresh the sessions list buffer, if it exists."
  (interactive)
  (when-let* ((buffer (get-buffer "*shepherd sessions*")))
    (with-current-buffer buffer
      (when (derived-mode-p 'shepherd-list-mode)
        (shepherd-list--refresh)))))

(defun shepherd--open-transcript (session)
  "Display SESSION's transcript buffer."
  (let ((buffer (shepherd-session-buffer session)))
    (with-current-buffer buffer
      (shepherd-mode)
      (setq-local shepherd--session session))
    (pop-to-buffer buffer)))

;;; Turns

(defun shepherd--read-prompt (session)
  "Read a prompt for SESSION, completing slash commands.
Completion is offered only for an empty-ish input that begins with `/',
because omp's commands are only meaningful at the start of a prompt and
running a 50-entry completion on every keystroke of a normal sentence
would be pure overhead."
  (let ((text (read-string "Prompt: ")))
    (if (and (not (string-empty-p text))
             (string-prefix-p "/" text)
             (null (cdr (split-string text " " t))))
        (let* ((commands (shepherd-session-commands session))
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
                             (category . shepherd-command)
                             (annotation-function
                              . (lambda (candidate)
                                  (when-let* ((c (cl-find candidate commands
                                                          :key (lambda (x) (plist-get x :name))
                                                          :test #'equal)))
                                    (concat "  " (or (plist-get c :description) ""))))))
                         (complete-with-action action names string predicate)))
                     nil t nil nil stripped))))
      text)))

(defun shepherd-send (text)
  "Send TEXT to the session in the current transcript buffer."
  (interactive
   (list (shepherd--read-prompt
          (or shepherd--session
              (user-error "Not a shepherd session buffer")))))
  (let ((session (or shepherd--session
                     (user-error "Not a shepherd session buffer"))))
    (shepherd-send-prompt session text)))

;;; Starting sessions

(defun shepherd-project-root (&optional directory)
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
(defun shepherd-new (&optional directory)
  "Start an omp session in DIRECTORY, defaulting to the project root."
  (interactive)
  (let* ((root (shepherd-project-root directory))
         (session (shepherd-start root)))
    (message "Starting omp in %s…" root)
    (shepherd--open-transcript session)))

;;;###autoload
(defun shepherd-list ()
  "Show a list of running omp sessions."
  (interactive)
  (let ((buffer (get-buffer-create "*shepherd sessions*")))
    (with-current-buffer buffer
      (shepherd-list-mode)
      (shepherd-list--refresh))
    (pop-to-buffer buffer)))

;;;###autoload
(defun shepherd-send-to-project (prompt)
  "Start a session in the project root and send PROMPT to it."
  (interactive "sPrompt: ")
  (let ((root (shepherd-project-root)))
    (message "Starting omp in %s…" root)
    (shepherd-start
     root
     (lambda (ready)
       (shepherd-send-prompt ready prompt)))))

;;; Sessions list

(defvar-keymap shepherd-list-mode-map
  :doc "Keymap for `shepherd-list-mode'."
  "RET" #'shepherd-list-visit
  "o"   #'shepherd-list-visit
  "n"   #'next-line
  "p"   #'previous-line
  "g"   #'shepherd-list--refresh
  "r"   #'shepherd-resume
  "k"   #'shepherd-list-kill
  "s"   #'shepherd-list-send)

(define-derived-mode shepherd-list-mode special-mode "shepherd-sessions"
  "Major mode for listing shepherd sessions."
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function
              (lambda (&rest _) (shepherd-list--refresh))))

(defun shepherd-format-elapsed (seconds)
  "Format SECONDS as one human unit: 2s, 3m, 4h, 3d.
One unit only -- the largest that applies -- so the timer reads at a glance
and never grows past the width reserved for it."
  (let ((seconds (floor (or seconds 0))))
    (cond ((< seconds 60) (format "%ds" seconds))
          ((< seconds 3600) (format "%dm" (/ seconds 60)))
          ((< seconds 86400) (format "%dh" (/ seconds 3600)))
          (t (format "%dd" (/ seconds 86400))))))

(defun shepherd--day-rank (time)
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

(defun shepherd--day-name (time)
  "Return the group heading for TIME.  See `shepherd--day-rank'."
  (car (shepherd--day-rank time)))

(defun shepherd--needs-attention-p (session)
  "Non-nil when SESSION is waiting on the user.
A busy session is working, not waiting; the interesting case is a session
that has stopped with something for the reader to answer."
  (and (not (shepherd-busy-p session))
       (eq (shepherd-session-status session) 'waiting)))

(defun shepherd-list--entries ()
  "Return (HEADING . SESSIONS) groups for display, empty ones omitted.
Attention first, then day buckets by distance, most recent first within
each group."
  (let ((groups (make-hash-table :test #'equal))
        (ranks (make-hash-table :test #'equal)))
    (dolist (session shepherd--sessions)
      (let* ((activity (shepherd-session-last-activity session))
             (attention (shepherd--needs-attention-p session))
             (pair (if attention
                       (cons "Needs attention" -1)
                     (shepherd--day-rank (or activity (seconds-to-time 0)))))
             (heading (car pair)))
        (puthash heading (cons session (gethash heading groups)) groups)
        (puthash heading (cdr pair) ranks)))
    ;; A heading with no sessions is not information; drop it rather than
    ;; printing an empty group.
    (mapcar (lambda (heading)
              (cons heading
                    (sort (gethash heading groups)
                          (lambda (a b)
                            (> (or (shepherd-session-last-activity a) 0)
                               (or (shepherd-session-last-activity b) 0))))))
            (sort (hash-table-keys groups)
                  (lambda (a b)
                    (let ((ra (gethash a ranks)) (rb (gethash b ranks)))
                      (if (= ra rb) (string< a b) (< ra rb))))))))

(defun shepherd--state (session)
  "Return the display state string for SESSION."
  (cond
   ((shepherd-busy-p session) "running")
   (t (pcase (shepherd-session-status session)
        ('starting "starting")
        ('idle "idle")
        ('error "error")
        (_ (format "%s" (shepherd-session-status session)))))))

(defun shepherd--timer-label (session)
  "Return the elapsed-time label for SESSION, or nil.
Only a running turn has a clock: a finished session showing a frozen
duration reads as if it were still working."
  (when-let* ((started (shepherd-session-turn-started session)))
    (when (shepherd-busy-p session)
      (shepherd-format-elapsed (- (float-time) started)))))

(defun shepherd-list--refresh ()
  "Redraw the sessions list, grouped by attention and recency."
  (let ((inhibit-read-only t)
        (point-at-entry (get-text-property (point) 'shepherd-session)))
    (erase-buffer)
    (insert (propertize "shepherd sessions\n" 'face 'bold))
    (let ((groups (shepherd-list--entries)))
      (if (not groups)
          (insert "\nNo sessions.  Start one with M-x shepherd-new.\n")
        (dolist (group groups)
          (insert (propertize (format "\n%s\n" (car group))
                              'face 'font-lock-keyword-face))
          (dolist (session (cdr group))
            (let ((start (point)))
              (insert (propertize (format "  %-9s " (shepherd--state session))
                                  'face (if (shepherd-busy-p session)
                                            'shepherd-busy
                                          (shepherd--status-face
                                           (shepherd-session-status session))))
                      (propertize (abbreviate-file-name
                                   (directory-file-name
                                    (shepherd-session-cwd session)))
                                  'face 'default)
                      (if-let* ((model (shepherd-model-label session)))
                          (propertize (format "  %s" model)
                                      'face 'font-lock-constant-face)
                        "")
                      (if-let* ((timer (shepherd--timer-label session)))
                          (propertize (format "  (%s)" timer) 'face 'shadow)
                        "")
                      (if-let* ((cost (shepherd-session-cost session)))
                          (propertize (format "  $%.4f" cost) 'face 'shadow)
                        "")
                      "\n")
              (put-text-property start (point) 'shepherd-session session))))))
    (goto-char (point-min))
    (when point-at-entry
      (shepherd-list--goto-session point-at-entry))))

(defun shepherd-list--goto-session (session)
  "Move point to SESSION's line, if present."
  (goto-char (point-min))
  (let ((found nil))
    (while (and (not found) (not (eobp)))
      (if (eq (get-text-property (point) 'shepherd-session) session)
          (setq found t)
        (forward-line 1)))
    (unless found (goto-char (point-min)))))

(defun shepherd-list--session-at-point ()
  "Return the session on the current line."
  (or (get-text-property (point) 'shepherd-session)
      (user-error "No session on this line")))

(defun shepherd-list-visit ()
  "Open the transcript for the session at point."
  (interactive)
  (shepherd--open-transcript (shepherd-list--session-at-point)))

(defun shepherd-list-kill ()
  "Stop the session at point."
  (interactive)
  (let ((session (shepherd-list--session-at-point)))
    (when (yes-or-no-p (format "Stop session in %s? "
                               (shepherd-session-cwd session)))
      (shepherd-stop session)
      (shepherd-list--refresh))))

(defun shepherd-list-send (text)
  "Send TEXT to the session at point."
  (interactive "sPrompt: ")
  (shepherd-send-prompt (shepherd-list--session-at-point) text)
  (shepherd-list--refresh))

;;; Mode line

(defun shepherd--mode-line-status (session)
  "Return a mode line fragment for SESSION.
Turn state first, then mode, model and cost, so a busy session is
obvious at a glance and the rest stays visible while working."
  (when session
    (list " ["
          (propertize (shepherd--state session)
                      'face (if (shepherd-busy-p session)
                                'shepherd-busy
                              (shepherd--status-face
                               (shepherd-session-status session))))
          "]"
          (when-let* ((mode (shepherd-config-value session "mode")))
            (unless (equal mode "default")
              (concat " " (propertize mode 'face 'font-lock-keyword-face))))
          (when-let* ((model (shepherd-model-label session)))
            (concat " " (propertize model 'face 'font-lock-constant-face)))
          (when-let* ((thinking (shepherd-config-value session "thinking")))
            (unless (member thinking '("off" nil))
              (concat "/" (propertize thinking 'face 'shadow))))
          (when-let* ((cost (shepherd-costs-label session)))
            (concat " " (propertize cost 'face 'shadow))))))

;;; Model and options

(defun shepherd--read-option (session id prompt)
  "Ask for one of SESSION's values for config option ID, using PROMPT.
Returns the value string, completing over both the value and its label."
  (let* ((option (or (shepherd-config-option session id)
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
                        '(metadata (category . shepherd-option))
                      (complete-with-action action names string predicate)))
                  nil t)))
    ;; The candidate is "VALUE  LABEL", so take the value back off it.
    (car (split-string answer "  " t))))

(defun shepherd--current-session ()
  "Return the session in the current buffer, or signal a user error."
  (or shepherd--session
      (user-error "Not a shepherd session buffer")))

;;;###autoload
(defun shepherd-switch-model (model)
  "Switch the current session's model to MODEL."
  (interactive
   (list (shepherd--read-option (shepherd--current-session)
                                    "model" "Model: ")))
  (shepherd-set-config-option
   (shepherd--current-session) "model" model
   (lambda (s)
     (message "shepherd (%s) now using %s"
              (shepherd--short-name s)
              (or (shepherd-model-label s) "another model")))))

;;;###autoload
(defun shepherd-switch-thinking (level)
  "Switch the current session's thinking level to LEVEL."
  (interactive
   (list (shepherd--read-option (shepherd--current-session)
                                    "thinking" "Thinking: ")))
  (shepherd-set-config-option
   (shepherd--current-session) "thinking" level
   (lambda (s)
     (message "shepherd (%s) thinking: %s"
              (shepherd--short-name s)
              (or (shepherd-config-value s "thinking") "?")))))

;;;###autoload
(defun shepherd-switch-mode (mode)
  "Switch the current session's agent mode to MODE.
`default' runs tools normally; `plan' drafts a plan first."
  (interactive
   (list (shepherd--read-option (shepherd--current-session)
                                    "mode" "Mode: ")))
  (shepherd-set-config-option
   (shepherd--current-session) "mode" mode
   (lambda (s)
     (message "shepherd (%s) mode: %s"
              (shepherd--short-name s)
              (or (shepherd-config-value s "mode") "?")))))

(defun shepherd--after-turn (session)
  "Refresh the sessions list after SESSION changes state."
  (when-let* ((buffer (get-buffer "*shepherd sessions*")))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (derived-mode-p 'shepherd-list-mode)
          (shepherd-list--refresh)))))
  (when (buffer-live-p (shepherd-session-buffer session))
    (with-current-buffer (shepherd-session-buffer session)
      (force-mode-line-update))))

(add-hook 'shepherd-turn-hook #'shepherd--after-turn)

(with-eval-after-load 'evil
  ;; Same reason as `shepherd-mode': under a global `evil-mode' the
  ;; normal state swallows RET, s, k and g, leaving the list unusable.
  (evil-set-initial-state 'shepherd-list-mode 'emacs))

(defun shepherd-diff-at-point ()
  "Show the newest edit snapshot for the session in this buffer.
With several files touched, prompts for which one."
  (interactive)
  (let* ((session (or shepherd--session
                      (user-error "Not a shepherd session buffer")))
         (diffs (shepherd-session-diffs session)))
    (unless diffs
      (user-error "No edits recorded for this session"))
    (shepherd-show-diff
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

(defun shepherd--describe-entry (entry)
  "Return a completion candidate for recorded session ENTRY."
  (format "%-22s %s"
          (or (and (plist-get entry :title)
                   (not (string-empty-p (plist-get entry :title)))
                   (plist-get entry :title))
              (substring (plist-get entry :id) 0 8))
          (abbreviate-file-name (directory-file-name (plist-get entry :cwd)))))

;;;###autoload
(defun shepherd-resume ()
  "Resume a session stored by the agent, in its project directory.
The list comes from `session/list', so it includes sessions started
outside Emacs."
  (interactive)
  (let* ((recorded (shepherd-recorded t))
         (entries (mapcar #'shepherd--describe-entry recorded))
         (entry (and entries
                     (nth (cl-position (completing-read "Resume shepherd session: "
                                                        entries nil t)
                                       entries :test #'equal)
                          recorded))))
    (unless entry
      (user-error "No sessions stored by the agent"))
    (let ((session (shepherd-start (plist-get entry :cwd) nil (plist-get entry :id))))
      (message "Resuming shepherd session in %s…" (plist-get entry :cwd))
      (shepherd--open-transcript session))))

(provide 'shepherd)
;;; shepherd.el ends here
