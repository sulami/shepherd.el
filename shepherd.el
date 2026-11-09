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
;;   M-x shepherd-switch     move between sessions, live or stored
;;   M-x shepherd-list       show every live session and its turn state
;;
;; The transcript buffer uses `shepherd-mode' and is disposable: it renders
;; the blocks the session holds, so closing it loses nothing and reopening it
;; rebuilds the conversation.  See `shepherd-transcript' for the rendering and
;; `shepherd-core' for the protocol.

;;; Code:

(require 'shepherd-core)
(require 'shepherd-transcript)
(require 'shepherd-diff)
(require 'shepherd-notify)
(require 'shepherd-costs)
(require 'shepherd-plan)
(require 'project)
(require 'cl-lib)
(require 'subr-x)

(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defface shepherd-busy
  '((t :inherit warning))
  "Face for a session that is mid-turn."
  :group 'shepherd)

(defface shepherd-idle
  '((t :inherit success))
  "Face for a session waiting for input."
  :group 'shepherd)

(defface shepherd-error
  '((t :inherit error))
  "Face for a session that failed."
  :group 'shepherd)

(defface shepherd-approval
  '((t :inherit warning))
  "Face for a session whose approval mode still asks before acting.
`yolo' is the default and is not shown, so anything drawn is a mode that
will interrupt."
  :group 'shepherd)

(defun shepherd--status-face (status)
  "Face for STATUS."
  (pcase status
    ('busy 'shepherd-busy)
    ('idle 'shepherd-idle)
    ('error 'shepherd-error)
    (_ 'shadow)))

;;;; Transcript mode

(defvar-keymap shepherd-mode-map
  :doc "Keymap for `shepherd-mode'.

Every command lives under the `C-c' prefix, and nothing else is bound.
That is deliberate: the transcript sits in evil's normal state so movement,
operators and a `SPC' leader keep working, and a command on a bare letter
would take that letter away from evil for as long as the buffer is focused.
`RET' stays free for the same reason -- sending is `C-c C-c'.

`TAB' is the one exception, because folding is what a transcript is for and
`TAB' is not an evil normal-state key."
  "C-c C-c" #'shepherd-send
  "C-c m"   #'shepherd-switch-model
  "C-c t"   #'shepherd-switch-thinking
  "C-c M"   #'shepherd-switch-mode
  "C-c a"   #'shepherd-switch-approval
  "C-c r"   #'shepherd-rename-session
  "C-c d"   #'shepherd-diff-at-point
  "C-c D"   #'shepherd-show-repo-diff
  "C-c o"   #'shepherd-visit-location
  "C-c s"   #'shepherd-steer-edit
  "C-c p"   #'shepherd-insert-plan
  "C-c n"   #'shepherd-next-prompt
  "C-c b"   #'shepherd-previous-prompt
  "C-c l"   #'shepherd-list
  "C-c g"   #'shepherd-refresh-list
  "C-c q"   #'quit-window
  "TAB"     #'shepherd-toggle-fold
  "S-TAB"   #'shepherd-toggle-all-folds)

(define-derived-mode shepherd-mode special-mode "shepherd"
  "Major mode for a shepherd session transcript.

The transcript is read-only; type a prompt with \\[shepherd-send].  Output
streams in while the agent works, and the mode line shows whether the
session is idle or mid-turn.

Blocks fold with \\[shepherd-toggle-fold]: reasoning starts folded to a
one-line preview, and tool output that is more than a line arrives folded,
which is what keeps a long turn readable."
  (setq-local truncate-lines nil)
  (setq-local mode-line-process
              '(:eval (shepherd--mode-line-status shepherd--session)))
  ;; `invisible' is honoured only when the property appears in this list.
  ;; Set it rather than `add-to-invisibility-spec': that signals when the
  ;; spec is the symbol `t', which is what a fresh `special-mode' buffer
  ;; inherits, and the error would abort the rest of mode setup.
  (setq-local buffer-invisibility-spec '((shepherd-fold . t))))

(declare-function evil-set-initial-state "evil-core" (mode state))
(declare-function evil-make-intercept-map "evil-core" (keymap &optional state))

(with-eval-after-load 'evil
  ;; Normal state, not Emacs state.  Emacs state -- what this used to force
  ;; -- has no evil maps at all, so a `SPC' leader
  ;; (`general-create-definer :states '(normal visual)') was dead in every
  ;; transcript and movement did not work.
  ;;
  ;; Normal state alone is not enough: evil's state map outranks the local
  ;; map, so `TAB' resolves to `evil-jump-forward' and never reaches this
  ;; mode's fold command.  An intercept map gives priority only to the keys
  ;; this map actually binds -- `C-c ...`, `TAB`, `S-TAB` -- and leaves
  ;; everything else, including evil's `g' prefix, to evil.  Measured with
  ;; and without: `gg', `gd', `ge', `?`, `h', `u' and `C-r' resolve
  ;; identically, so the intercept map takes nothing away.  (The auxiliary
  ;; keymap does not work for this: evil only activates auxiliary maps whose
  ;; keymap maps to a known mode, which a major mode's map does not.)
  (evil-set-initial-state 'shepherd-mode 'normal)
  (evil-make-intercept-map shepherd-mode-map 'normal))

(defun shepherd--transcript-buffer-name (session)
  "Return the base buffer name for SESSION's transcript.
The title is what makes a buffer list usable: a column of directories says
nothing about which chat is which, and the title is the only thing that
does.  It changes as the session is named, so this is re-applied by
`shepherd-transcript-sync-name' rather than set once at creation."
  (let ((title (shepherd-session-title session))
        (dir (file-name-nondirectory
              (directory-file-name (shepherd-session-cwd session)))))
    (format "*shepherd: %s*"
            (truncate-string-to-width
             (if title title (concat dir " (new)"))
             48 nil nil "…"))))

(defun shepherd--buffer-name-base (name)
  "Return NAME without the `\<N>' suffix `rename-buffer' adds for duplicates."
  (replace-regexp-in-string "\\<[0-9]+>\\'" "" name))

(defun shepherd-transcript-sync-name (session)
  "Rename SESSION's transcript buffer to match its current title.
Called from `shepherd-turn-hook', so a session is named by the time its
first turn ends, and from `shepherd-transcript-open'.

The comparison ignores the `\<N>' suffix that `rename-buffer' adds when two
sessions share a title: without that, the check fails for the second
session on every turn boundary and renames it forever, since its name never
equals the bare base.  Renaming only on a real change keeps `buffer-list'
order stable, which is what makes `C-x b' predictable."
  (when-let* ((buffer (shepherd-session-buffer session)))
    (when (buffer-live-p buffer)
      (let ((wanted (shepherd--transcript-buffer-name session)))
        (unless (string= (shepherd--buffer-name-base (buffer-name buffer)) wanted)
          (with-current-buffer buffer
            (rename-buffer wanted t)))))))

(defun shepherd-transcript-open (session)
  "Show SESSION's transcript, rendering it if the buffer is new.
Rendering is a full rebuild from the session's blocks, which is what makes
a closed view harmless: there is no state in the buffer that is not
derived from the blocks."
  (let ((buffer (shepherd-session-buffer session)))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer
                    (shepherd--transcript-buffer-name session)))
      (with-current-buffer buffer
        (shepherd-mode)
        (setq-local shepherd--session session))
      (setf (shepherd-session-buffer session) buffer))
    (shepherd-transcript-sync-name session)
    (pop-to-buffer buffer)
    (shepherd-transcript-render session)
    buffer))

;;;; Mode line

(defun shepherd--timer-label (session)
  "Return the elapsed-time label for SESSION, or nil.
Only a running turn has a clock: a finished session showing a frozen
duration reads as if it were still working."
  (when-let* ((started (shepherd-session-turn-started session)))
    (when (shepherd-busy-p session)
      (shepherd-format-elapsed (- (float-time) started)))))

(defun shepherd--mode-line-status (session)
  "Return a mode line fragment for SESSION.
Turn state first, then the title, then the option values, so a busy session
is obvious at a glance and everything else stays visible while working."
  (when session
    (list " ["
          (propertize (shepherd--state session)
                      'face (if (shepherd-busy-p session)
                                'shepherd-busy
                              (shepherd--status-face
                               (shepherd-session-status session))))
          "]"
          " "
          (propertize (shepherd-session-label session) 'face 'bold)
          (when-let* ((mode (shepherd-config-value session "mode")))
            (unless (equal mode "default")
              (concat " " (propertize mode 'face 'font-lock-keyword-face))))
          (when-let* ((model (shepherd-model-label session)))
            (concat " " (propertize model 'face 'font-lock-constant-face)))
          (when-let* ((thinking (shepherd-config-value session "thinking")))
            (unless (member thinking '("off" nil))
              (concat "/" (propertize thinking 'face 'shadow))))
          (when-let* ((approval (shepherd-approval-label session)))
            (concat " " (propertize approval 'face 'shepherd-approval)))
          (when-let* ((timer (shepherd--timer-label session)))
            (concat " " (propertize (format "(%s)" timer) 'face 'shadow)))
          (when-let* ((cost (shepherd-costs-label session)))
            (concat " " (propertize cost 'face 'shadow))))))

;;;; Turns

;; `shepherd--session' (the buffer's session) and `shepherd--at-end-p' (whether
;; the view is following the tail) live in the transcript module; they are
;; declared there and used from here.

(defun shepherd--current-session ()
  "Return the session in the current buffer, or signal a user error."
  (or shepherd--session
      (user-error "Not a shepherd session buffer")))

(defun shepherd--read-prompt (session)
  "Read a prompt for SESSION, completing slash commands.
Completion is offered only for input that begins with `/', because omp's
commands are only meaningful at the start of a prompt and running a
50-entry completion on every keystroke of a normal sentence would be pure
overhead."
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
   (list (shepherd--read-prompt (shepherd--current-session))))
  (shepherd-send-prompt (shepherd--current-session) text))

;;;; Starting and switching sessions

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

(defun shepherd-live-session-for (session-id)
  "Return the live session attached to SESSION-ID, or nil."
  (cl-find-if (lambda (session)
                (equal (shepherd-session-id session) session-id))
              shepherd--sessions))

;;;###autoload
(defun shepherd-new (&optional directory)
  "Start an omp session in DIRECTORY, defaulting to the project root."
  (interactive)
  (let* ((root (shepherd-project-root directory))
         (session (shepherd-start root)))
    (message "Starting omp in %s…" root)
    (shepherd-transcript-open session)))

;;;###autoload
(defun shepherd-send-to-project (prompt)
  "Start a session in the project root and send PROMPT to it."
  (interactive "sPrompt: ")
  (let* ((root (shepherd-project-root))
         (session (shepherd-start root)))
    ;; The session queues the prompt until its handshake completes, so this
    ;; does not have to wait for the process.
    (shepherd-send-prompt session prompt)
    (shepherd-transcript-open session)))

(defun shepherd--switch-label (name directory id)
  "Return a completion label for NAME in DIRECTORY, qualified by ID.
The id is always appended: two chats in one directory routinely share a
title -- the same first prompt asked twice, or a session resumed and asked
the same thing again -- and a label is the only thing the switcher resolves
a choice back to, so a repeat would make one of them unreachable.  An
8-character id is enough to tell them apart and is the same prefix
`session/list' displays."
  (format "%s  %s  %s"
          (truncate-string-to-width name 44 nil nil "…")
          (abbreviate-file-name (directory-file-name directory))
          (substring id 0 8)))

(defun shepherd--switch-candidates ()
  "Return completion candidates for every session, live and stored.
Live sessions come first, each with its state; stored ones follow, marked
by whether this Emacs already has a process for them.  The grouping is
deliberate: `M-x shepherd-switch' should reach both a session that is
running and one that was left yesterday without a second command for it."
  (let ((entries nil))
    (dolist (session (reverse shepherd--sessions))
      (push (list :session session
                  :id (shepherd-session-id session)
                  :label (shepherd--switch-label
                          (shepherd-session-label session)
                          (shepherd-session-cwd session)
                          (or (shepherd-session-id session) ""))
                  :sort (or (shepherd-session-last-activity session) 0)
                  :live t)
            entries))
    (dolist (entry (shepherd-recorded))
      (unless (shepherd-live-session-for (plist-get entry :id))
        (push (list :recorded entry
                    :id (plist-get entry :id)
                    :label (shepherd--switch-label
                            (or (and (not (string-empty-p (plist-get entry :title)))
                                     (plist-get entry :title))
                                "unnamed")
                            (plist-get entry :cwd)
                            (plist-get entry :id))
                    :sort (or (plist-get entry :updated) 0)
                    :live nil)
              entries)))
    (sort entries (lambda (a b) (> (plist-get a :sort) (plist-get b :sort))))))

(defun shepherd--read-session-choice ()
  "Prompt for one of the known sessions and return its candidate entry.
Completion matches on the label and resolves through the candidate list by
position, not by string: a label is unique by construction, and looking a
chosen label back up by value is the step that silently collapsed
duplicates when it was not."
  (let* ((candidates (shepherd--switch-candidates))
         (labels (mapcar (lambda (entry) (plist-get entry :label)) candidates)))
    (unless candidates
      (user-error "No sessions"))
    (let ((choice (completing-read
                   (format "Session (%d live, %d stored): "
                           (cl-count-if (lambda (c) (plist-get c :live)) candidates)
                           (cl-count-if-not (lambda (c) (plist-get c :live)) candidates))
                   (lambda (string predicate action)
                     (if (eq action 'metadata)
                         '(metadata
                           (category . shepherd-session)
                           (annotation-function
                            . (lambda (candidate)
                                (let ((entry (nth (cl-position candidate labels
                                                               :test #'equal)
                                                  candidates)))
                                  (when entry
                                    (concat "  "
                                            (if (plist-get entry :live)
                                                (shepherd--state (plist-get entry :session))
                                              "stored")))))))
                       (complete-with-action action labels string predicate)))
                   nil t)))
      (nth (cl-position choice labels :test #'equal) candidates))))

(defun shepherd--open-session-id (session-id)
  "Open SESSION-ID's transcript, resuming it from the agent's store if needed.
The resumed session's `cwd' comes from the store rather than from the
current buffer: ACP rejects a session id paired with a different directory."
  (if-let* ((live (shepherd-live-session-for session-id)))
      (shepherd-transcript-open live)
    (let ((recorded (cl-find-if (lambda (entry)
                                  (equal (plist-get entry :id) session-id))
                                (shepherd-recorded))))
      (unless recorded
        (user-error "No session with id %s" session-id))
      (let ((session (shepherd-start (plist-get recorded :cwd) nil session-id)))
        (message "Resuming %s…" (or (plist-get recorded :title) session-id))
        (shepherd-transcript-open session)))))

(defun shepherd--open-candidate (entry)
  "Open the session described by candidate ENTRY."
  (if-let* ((session (plist-get entry :session)))
      (shepherd-transcript-open session)
    (shepherd--open-session-id (plist-get entry :id))))

;;;###autoload
(defun shepherd-switch (&optional session-id)
  "Switch to an omp session, live or stored, by SESSION-ID or interactively.
A stored session is resumed in its own directory: ACP accepts a session id
only with its original `cwd', so the transcript's directory is the only
place it can be opened.

With SESSION-ID, the session is opened directly, which is what lets another
command jump to a session it already knows.  Without it, completion offers
both live sessions and everything the agent has stored."
  (interactive)
  (if session-id
      (shepherd--open-session-id session-id)
    (shepherd--open-candidate (shepherd--read-session-choice))))

;;;###autoload
(defun shepherd-resume ()
  "Resume a session the agent has stored, picking from all of them.
The label format and the resume path come from the switcher, so the two
commands cannot disagree about what a session is called or which one a
label refers to."
  (interactive)
  (shepherd-recorded t)
  (let ((choice (shepherd--read-session-choice)))
    (unless (plist-get choice :recorded)
      (user-error "That session is already live; use M-x shepherd-switch"))
    (shepherd--open-candidate choice)))

;;;; Sessions list

(defvar-keymap shepherd-list-mode-map
  :doc "Keymap for `shepherd-list-mode'.

Same rule as `shepherd-mode': commands under `C-c', nothing else, so the
buffer never takes a key away from evil.  `RET' opens the session at point,
which is the one thing a list is for and the one key `special-mode' users
expect."
  "RET" #'shepherd-list-visit
  "C-c o" #'shepherd-list-visit
  "C-c g" #'shepherd-list-refresh
  "C-c r" #'shepherd-resume
  "C-c s" #'shepherd-switch
  "C-c k" #'shepherd-list-kill
  "C-c R" #'shepherd-list-rename
  "C-c a" #'shepherd-list-switch-approval)

(define-derived-mode shepherd-list-mode special-mode "shepherd-sessions"
  "Major mode for listing live shepherd sessions."
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function
              (lambda (&rest _) (shepherd-list--refresh))))

(with-eval-after-load 'evil
  ;; Same arrangement as `shepherd-mode': normal state for the leader and
  ;; movement, and an intercept map so this buffer's `RET' wins over
  ;; `evil-ret' without disturbing anything else.
  (evil-set-initial-state 'shepherd-list-mode 'normal)
  (evil-make-intercept-map shepherd-list-mode-map 'normal))

(defconst shepherd-list-buffer-name "*shepherd sessions*"
  "Name of the sessions list buffer.")

(defun shepherd-list-buffer ()
  "Return the sessions list buffer, if one exists."
  (get-buffer shepherd-list-buffer-name))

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

(defun shepherd--list-row (session)
  "Return a propertized list row for SESSION.
Fixed columns -- state, title, directory, model, cost -- so the eye can
scan one column at a time, which is what makes a list of chats legible."
  (let ((title (shepherd-session-label session))
        (dir (abbreviate-file-name
              (directory-file-name (shepherd-session-cwd session))))
        (model (or (shepherd-model-label session) ""))
        (cost (if-let* ((session-cost (shepherd-session-cost session)))
                  (format "$%.4f" session-cost)
                ""))
        (timer (or (shepherd--timer-label session) "")))
    (concat
     (propertize (format "  %-9s " (shepherd--state session))
                 'face (if (shepherd-busy-p session)
                           'shepherd-busy
                         (shepherd--status-face (shepherd-session-status session))))
     (propertize (format "%-34s " (truncate-string-to-width title 34 nil nil "…"))
                 'face 'bold)
     (propertize (format "%-28s " (truncate-string-to-width dir 28 nil nil "…"))
                 'face 'shadow)
     (propertize (format "%-18s " (truncate-string-to-width model 18 nil nil "…"))
                 'face 'font-lock-constant-face)
     (if-let* ((approval (shepherd-approval-label session)))
         (propertize (format "%s " approval) 'face 'shepherd-approval)
       "")
     (propertize (format "%8s %5s" cost timer) 'face 'shadow)
     "\n")))

(defun shepherd-list--recorded-rows ()
  "Insert the agent's stored sessions, minus any that are live.
Without them a fresh Emacs shows an empty list and the only way back to
yesterday's conversation is to remember it exists, which is the complaint
this list exists to answer.  They are marked `stored' and opening one
resumes it rather than creating a session.

Only a warm cache is drawn.  Fetching the list spawns a short-lived agent
process, and this redraw runs from `shepherd-turn-hook', i.e. inside a
process filter at every turn boundary; blocking there would stall the turn
it is meant to report.  `shepherd-list--entries' primes the cache from a
command instead."
  (let ((stored (cl-remove-if (lambda (entry)
                                (shepherd-live-session-for (plist-get entry :id)))
                              (shepherd--recorded-cached))))
    (when stored
      (insert (propertize (format "\nStored (%d)\n" (length stored))
                          'face 'font-lock-keyword-face))
      (dolist (entry (seq-take stored 40))
        (let ((start (point)))
          (insert (propertize "  stored    " 'face 'shadow)
                  (propertize (format "%-34s "
                                      (truncate-string-to-width
                                       (or (and (not (string-empty-p (plist-get entry :title)))
                                                (plist-get entry :title))
                                           (substring (plist-get entry :id) 0 8))
                                       34 nil nil "…"))
                              'face 'bold)
                  (propertize (format "%-28s "
                                      (truncate-string-to-width
                                       (abbreviate-file-name
                                        (directory-file-name (plist-get entry :cwd)))
                                       28 nil nil "…"))
                              'face 'shadow)
                  (propertize (format "  %s"
                                      (format-time-string
                                       "%Y-%m-%d %H:%M"
                                       (seconds-to-time (or (plist-get entry :updated) 0))))
                              'face 'shadow)
                  "\n")
          (put-text-property start (point) 'shepherd-recorded entry)))
      (when (> (length stored) 40)
        (insert (propertize (format "  … %d more; s switches over all of them\n"
                                    (- (length stored) 40))
                            'face 'shadow))))))

(defun shepherd-list--refresh ()
  "Redraw the sessions list, grouped by attention and recency."
  (let ((inhibit-read-only t)
        (point-at-entry (get-text-property (point) 'shepherd-session)))
    (erase-buffer)
    (insert (propertize "shepherd sessions\n" 'face 'bold))
    (let ((groups (shepherd-list--entries)))
      (if (not groups)
          (insert "\nNo live sessions.  M-x shepherd-new starts one.\n")
        (dolist (group groups)
          (insert (propertize (format "\n%s\n" (car group))
                              'face 'font-lock-keyword-face))
          (dolist (session (cdr group))
            (let ((start (point)))
              (insert (shepherd--list-row session))
              (put-text-property start (point) 'shepherd-session session))))))
    (shepherd-list--recorded-rows)
    (when (null (shepherd--recorded-cached))
      (insert (propertize "\nStored sessions load on g.\n" 'face 'shadow)))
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
  "Return the live session on the current line."
  (or (get-text-property (point) 'shepherd-session)
      (user-error "No live session on this line")))

(defun shepherd-list--entry-at-point ()
  "Return (LIVE . VALUE) for the line at point.
VALUE is the session for a live row and the recorded entry for a stored
one, so commands that only make sense for a live session can say so."
  (if-let* ((session (get-text-property (point) 'shepherd-session)))
      (cons 'live session)
    (if-let* ((entry (get-text-property (point) 'shepherd-recorded)))
        (cons 'stored entry)
      (user-error "Nothing on this line"))))

(defun shepherd-list-visit ()
  "Open the transcript for the session at point.
A stored row is resumed in its own directory, which is the only way ACP
accepts an existing session id."
  (interactive)
  (let ((entry (shepherd-list--entry-at-point)))
    (if (eq (car entry) 'live)
        (shepherd-transcript-open (cdr entry))
      (shepherd--open-session-id (plist-get (cdr entry) :id)))))

(defun shepherd-list-kill ()
  "Stop the session at point."
  (interactive)
  (let ((session (shepherd-list--session-at-point)))
    (when (yes-or-no-p (format "Stop session in %s? "
                               (shepherd-session-cwd session)))
      (shepherd-stop session)
      (shepherd-list--refresh))))

(defun shepherd-list-rename ()
  "Rename the session at point."
  (interactive)
  (let ((session (shepherd-list--session-at-point)))
    (shepherd-rename-session
     session (read-string "Session name: "
                          (or (shepherd-session-title session) "")))
    (shepherd-list--refresh)))

(defun shepherd-list-switch-approval ()
  "Change the approval mode of the session at point."
  (interactive)
  (let ((session (shepherd-list--session-at-point)))
    (shepherd-switch-approval-default session)
    (shepherd-list--refresh)))

;;;###autoload
(defun shepherd-list ()
  "Show the live sessions, then the agent's stored ones.
The stored list is fetched here, by a command the user asked for, rather
than from the redraw that runs at every turn boundary."
  (interactive)
  (let ((buffer (get-buffer-create shepherd-list-buffer-name)))
    (with-current-buffer buffer
      (shepherd-list-mode))
    (pop-to-buffer buffer)
    (shepherd-list--refresh)
    (shepherd-list--refresh-stored)))

(defun shepherd-list--refresh-stored ()
  "Fetch the stored sessions and redraw the list.
Runs after the live rows are already on screen, so a slow agent process
delays only the second half of the buffer."
  (when (get-buffer shepherd-list-buffer-name)
    (message "shepherd: fetching stored sessions…")
    (shepherd-recorded t)
    (message nil)
    (when-let* ((buffer (get-buffer shepherd-list-buffer-name)))
      (with-current-buffer buffer
        (when (derived-mode-p 'shepherd-list-mode)
          (shepherd-list--refresh))))))

(defun shepherd-list-refresh ()
  "Refetch the stored sessions and redraw the list."
  (interactive)
  (shepherd-list--refresh)
  (shepherd-list--refresh-stored))

(defun shepherd-refresh-list ()
  "Refresh the sessions list buffer, if it exists."
  (interactive)
  (when-let* ((buffer (shepherd-list-buffer)))
    (with-current-buffer buffer
      (when (derived-mode-p 'shepherd-list-mode)
        (shepherd-list--refresh)))))

;;;; Options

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
              (shepherd-session-label s)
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
              (shepherd-session-label s)
              (or (shepherd-config-value s "thinking") "?")))))

;;;###autoload
(defun shepherd-switch-mode (mode)
  "Switch the current session's agent mode to MODE."
  (interactive
   (list (shepherd--read-option (shepherd--current-session)
                                "mode" "Mode: ")))
  (shepherd-set-config-option
   (shepherd--current-session) "mode" mode
   (lambda (s)
     (message "shepherd (%s) mode: %s"
              (shepherd-session-label s)
              (or (shepherd-config-value s "mode") "?")))))

(defun shepherd--approval-choices ()
  "Return the approval mode names, in escalating order."
  '("always-ask" "always-ask-cached" "write" "yolo"))

(defun shepherd-approval-label (session)
  "Return a short label for SESSION's approval mode.
Only a mode that still asks is labelled: `yolo' is the default and printing
it in every row and mode line would say nothing."
  (when-let* ((approval (shepherd-session-approval session)))
    (unless (eq approval 'yolo)
      (symbol-name approval))))

(defun shepherd-switch-approval-default (session)
  "Prompt for and apply a new approval mode on SESSION."
  (let* ((current (symbol-name (shepherd-session-approval session)))
         (choice (completing-read (format "Approval mode (now %s): " current)
                                  (shepherd--approval-choices) nil t nil nil
                                  current)))
    (when (eq (intern choice) (shepherd-session-approval session))
      (user-error "Already in approval mode %s" choice))
    (shepherd-restart session (intern choice)
                      (lambda (s)
                        (message "shepherd (%s) approval mode: %s"
                                 (shepherd-session-label s) choice)))))

;;;###autoload
(defun shepherd-switch-approval ()
  "Restart the current session's process with a different approval mode.
omp takes `--approval-mode' once, at startup, and offers no ACP option for
it, so the process is replaced and the conversation picked up again with
`session/resume'.  The transcript already on screen is kept -- nothing is
replayed -- and the next turn runs under the new mode.

This cannot be done mid-turn: the old process owns that turn, and killing
it would discard the answer being written."
  (interactive)
  (shepherd-switch-approval-default (shepherd--current-session)))

;;;; Folds

(defun shepherd-toggle-fold ()
  "Fold or unfold the block at point."
  (interactive)
  (let* ((session (shepherd--current-session))
         (block (shepherd-block-at (point))))
    (unless block (user-error "Nothing to fold here"))
    (shepherd--set-folded session block (not (shepherd-block-folded block)))))

(defun shepherd-toggle-all-folds ()
  "Fold or unfold every block in the transcript.
The first foldable block decides the direction for all of them, so pressing
this twice returns to the state it started in."
  (interactive)
  (let* ((session (shepherd--current-session))
         (blocks (cl-remove-if-not (lambda (block)
                                     (memq (shepherd-block-kind block)
                                           '(tool reasoning)))
                                   (reverse (shepherd-session-blocks session)))))
    (unless blocks (user-error "Nothing to fold"))
    (let ((target (not (shepherd-block-folded (car blocks)))))
      (dolist (block blocks)
        (shepherd--set-folded session block target)))))

;;;; Diff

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

;;;; Turn hooks

(defun shepherd--after-turn (session)
  "Refresh the sessions list and SESSION's buffer name after a state change.
The rename belongs here because this is the only place that runs on every
state change: the title arrives from the first prompt, from the agent's
store on attach, or from `shepherd-rename-session', and the buffer name has
to follow all three."
  (shepherd-transcript-sync-name session)
  (when-let* ((buffer (shepherd-list-buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (derived-mode-p 'shepherd-list-mode)
          (shepherd-list--refresh)))))
  (when (buffer-live-p (shepherd-session-buffer session))
    (with-current-buffer (shepherd-session-buffer session)
      (force-mode-line-update))))

(add-hook 'shepherd-turn-hook #'shepherd--after-turn)

(provide 'shepherd)
;;; shepherd.el ends here
