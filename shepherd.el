;;; shepherd.el --- Run and observe ACP agent sessions from Emacs  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.7.2") (markdown-mode "2.7"))
;; Keywords: tools, processes
;; URL: https://github.com/sulami/shepherd.el

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A small, project-aware client for ACP agents: start sessions in project
;; roots, talk to them from a buffer, and see which sessions are mid-turn.
;;
;; Emacs owns the child process, so turn state is exact rather than guessed.
;; Entry points:
;;
;;   M-x shepherd-new                ask where to start a session
;;   M-x shepherd-new-with-harness   choose an agent for one session
;;   M-x shepherd-new-other-window   start one beside the current window
;;   M-x shepherd-new-in-project     start in the current project without asking
;;   M-x shepherd-switch             move between sessions, live or stored
;;   M-x shepherd-list               show every live session and its turn state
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
(require 'display-line-numbers)
(require 'magit-section)
(require 'shepherd-inline)
(require 'shepherd-compose)
(require 'shepherd-review)


(defgroup shepherd nil
  "Run and observe ACP agent sessions from Emacs."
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

(defface shepherd-unread
  '((t :inherit bold :foreground "goldenrod"))
  "Face for a session whose turn ended while it was not on screen.
Deliberately louder than the idle face: the row exists to be noticed, and a
colour close to the ones already in the list would be invisible in practice."
  :group 'shepherd)

(defun shepherd--status-face (status)
  "Face for STATUS."
  (pcase status
    ('busy 'shepherd-busy)
    ('idle 'shepherd-idle)
    ('error 'shepherd-error)
    (_ 'shadow)))

;;;; Transcript mode

(defun shepherd--no-line-numbers-h ()
  "Turn line numbers back off when enabled in a shepherd UI buffer."
  (when display-line-numbers-mode
    (display-line-numbers-mode -1)))

(defun shepherd--disable-line-numbers ()
  "Keep line numbers disabled locally, including after global mode changes."
  (setq-local display-line-numbers nil)
  (add-hook 'display-line-numbers-mode-hook #'shepherd--no-line-numbers-h nil t)
  (display-line-numbers-mode -1))

(defun shepherd--filter-buffer-substring (beg end &optional delete)
  "Return original property-free Markdown between BEG and END.
View-only table padding and wrapping are omitted.  DELETE preserves Emacs's
normal deletion and read-only protection."
  (shepherd-table-copy beg end delete))

(defvar-local shepherd--table-reflow-timer nil
  "Deferred table reflow timer, or nil.")

(defun shepherd--cancel-table-reflow ()
  "Release the current buffer's pending table reflow."
  (when (timerp shepherd--table-reflow-timer)
    (cancel-timer shepherd--table-reflow-timer))
  (setq shepherd--table-reflow-timer nil))

(defun shepherd--schedule-table-reflow (&optional _window)
  "Defer layout when the current transcript's visible width changes.
Window hooks can run during redisplay; never replace buffer text there.
A single timer coalesces successive changes and uses the final width."
  (when (and (derived-mode-p 'shepherd-mode)
             (get-buffer-window-list (current-buffer) nil t)
             (not (equal shepherd--table-layout-width
                         (shepherd-table-effective-width)))
             (not (timerp shepherd--table-reflow-timer)))
    (setq shepherd--table-reflow-timer
          (run-with-timer 0.05 nil #'shepherd--reflow-tables (current-buffer)))))

(defun shepherd--reflow-table-blocks (session blocks)
  "Re-render SESSION's table BLOCKS without losing the reader's place.
Point, mark and every window's point/start use source offsets within each
replaced block.  Unaffected positions track edits with ordinary markers."
  (let* ((point-anchor (shepherd--table-position-anchor (point) blocks))
         (mark-anchor (when (mark t)
                        (shepherd--table-position-anchor (mark t) blocks)))
         (active mark-active)
         (follow (= (point) (point-max)))
         (windows
          (mapcar
           (lambda (window)
             (list window
                   (shepherd--table-position-anchor (window-point window) blocks)
                   (shepherd--table-position-anchor (window-start window) blocks)
                   (window-vscroll window t)
                   (= (window-point window) (point-max))))
           (get-buffer-window-list (current-buffer) nil t)))
         (anchors (append (list point-anchor mark-anchor)
                          (cl-mapcan (lambda (state) (list (nth 1 state) (nth 2 state)))
                                     windows)))
         (deactivate-mark nil))
    (unwind-protect
        (progn
          ;; Reapply each block's fold without making a new first-fold
          ;; decision or rebuilding the view.
          (dolist (block blocks) (shepherd--render-block session block)))
      (dolist (state windows)
        (pcase-let ((`(,window ,window-point ,start ,vscroll ,at-end) state))
          (when (and (window-live-p window)
                     (eq (window-buffer window) (current-buffer)))
            (set-window-point window (if at-end (point-max)
                                       (shepherd--table-anchor-position window-point)))
            (if at-end
                (with-selected-window window (recenter -1))
              (set-window-start window (shepherd--table-anchor-position start) t)
              (set-window-vscroll window vscroll t)))))
      ;; Selecting a following window can change buffer point; restore the
      ;; buffer's own anchors after every window has been handled.
      (goto-char (if follow (point-max)
                   (shepherd--table-anchor-position point-anchor)))
      (when mark-anchor
        (set-marker (mark-marker) (shepherd--table-anchor-position mark-anchor)))
      (setq mark-active active)
      (dolist (anchor anchors)
        (when (markerp anchor) (set-marker anchor nil))))))

(defun shepherd--reflow-tables (buffer)
  "Reflow settled table answers in live BUFFER after a width change.
Do not parse prose, closed views, or an answer that may still be streaming.
Future settles obtain the current width directly from the table renderer."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq shepherd--table-reflow-timer nil)
      ;; Fontification can dispatch timers.  If another render is in
      ;; progress, retain the old-width baseline and defer rather than
      ;; dropping this resize or re-entering the block renderer.
      (when shepherd--rendering (shepherd--schedule-table-reflow))
      (when (and shepherd--session
                 (get-buffer-window-list buffer nil t)
                 (not shepherd--rendering))
        (let ((width (shepherd-table-effective-width)))
          (unless (equal width shepherd--table-layout-width)
            (let ((blocks
                   (cl-remove-if-not
                    (lambda (block)
                      (and (eq (shepherd-block-kind block) 'answer)
                           (shepherd-block-settled block)
                           (not (shepherd-block-open block))
                           (when-let* ((region (shepherd--block-region block)))
                             (text-property-not-all
                              (car region) (cdr region) 'shepherd-table nil))))
                    (shepherd-session-blocks shepherd--session))))
              (when blocks
                (let ((shepherd--rendering t))
                  (shepherd--reflow-table-blocks shepherd--session blocks)))
              (setq shepherd--table-layout-width width))))))))

(defvar-keymap shepherd-mode-map
  :doc "Keymap for `shepherd-mode'.

Every command lives under the `C-c' prefix except folding.  That is
deliberate: the transcript sits in evil's normal state so movement,
operators and a `SPC' leader keep working.  `RET' follows text buttons
through their own keymap (and Evil's native button support), so elsewhere
it keeps its usual behaviour.  Sending is `C-c C-c'; `TAB' opens activity
summaries or folds marked details."
  "C-c C-c" #'shepherd-send
  "C-c e"   #'shepherd-compose
  "C-c R"   #'shepherd-review
  "C-c b"   #'shepherd-attach-buffer
  "C-c B"   #'shepherd-detach-buffer
  "C-c C-k" #'shepherd-stop-turn
  "C-c C-x" #'shepherd-delete-session
  "C-c m"   #'shepherd-switch-model
  "C-c t"   #'shepherd-switch-thinking
  "C-c M"   #'shepherd-switch-mode
  "C-c a"   #'shepherd-switch-approval
  "C-c r"   #'shepherd-rename-session
  "C-c d"   #'shepherd-diff-at-point
  "C-c D"   #'shepherd-show-repo-diff
  "C-c o"   #'shepherd-visit-location
  "C-c s"   #'shepherd-steer-edit
  "C-c P"   #'shepherd-insert-plan
  "C-c n"   #'shepherd-next-prompt
  "C-c p"   #'shepherd-previous-prompt
  "C-c l"   #'shepherd-list
  "C-c A"   #'shepherd-show-activity
  "C-c g"   #'shepherd-refresh-list
  "C-c q"   #'quit-window
  "C-c RET" #'shepherd-follow-link-at-point
  "TAB"     #'shepherd-toggle-fold
  "S-TAB"   #'shepherd-toggle-all-folds)

(define-derived-mode shepherd-mode special-mode "shepherd"
  "Major mode for a shepherd session transcript.

The transcript is read-only; type a prompt with \\[shepherd-send].  Use
\\[shepherd-attach-buffer] to select buffers for the next prompt and
\\[shepherd-detach-buffer] to remove them.  Output streams in while the
agent works, and the mode line shows whether the session is idle or mid-turn.

The conversation shows prompts, answers, questions and a compact activity
summary.  Press RET on a pending question to answer in the minibuffer.
\\[shepherd-show-activity] opens the selected turn's execution trace in a
separate buffer.  Thinking, tools and turn-owned plans stay out of the
conversation; a plan received before any prompt appears here instead."
  (shepherd--disable-line-numbers)
  (setq-local truncate-lines nil)
  (setq-local filter-buffer-substring-function #'shepherd--filter-buffer-substring)
  (setq-local mode-line-process
              '(:eval (shepherd--mode-line-status shepherd--session)))
  ;; `invisible' is honoured only when the property appears in this list.
  ;; Set it rather than `add-to-invisibility-spec': that signals when the
  ;; spec is the symbol `t', which is what a fresh `special-mode' buffer
  ;; inherits, and the error would abort the rest of mode setup.
  (setq-local buffer-invisibility-spec '(shepherd-spacing (shepherd-fold . t)))
  ;; Capture the baseline before installing hooks.  A newly opened view is
  ;; rendered at its actual width after `pop-to-buffer'.
  (setq-local shepherd--table-layout-width (shepherd-table-effective-width))
  (add-hook 'window-size-change-functions #'shepherd--schedule-table-reflow nil t)
  (add-hook 'window-buffer-change-functions #'shepherd--schedule-table-reflow nil t)
  ;; Also notice removing a narrower shared view without resizing this one.
  (add-hook 'window-configuration-change-hook #'shepherd--schedule-table-reflow nil t)
  (add-hook 'kill-buffer-hook #'shepherd--cancel-table-reflow nil t)
  (add-hook 'change-major-mode-hook #'shepherd--cancel-table-reflow nil t)
  ;; Opening a transcript clears its unread mark, but the mark can also be
  ;; set while the buffer is already open in a background frame, or while
  ;; the roster has focus.  These hooks cover the ways a buffer becomes the
  ;; thing being read.
  ;;
  ;; The first two are hooks: buffer-local entries are supported, and Emacs
  ;; runs them with the buffer current, so they can read `shepherd--session'.
  (add-hook 'window-buffer-change-functions #'shepherd--note-view nil t)
  (add-hook 'window-selection-change-functions #'shepherd--note-view nil t))

(defvar-keymap shepherd-activity-mode-map
  :parent shepherd-mode-map
  "C-c b" #'shepherd-show-conversation
  "q" #'quit-window)

(define-derived-mode shepherd-activity-mode shepherd-mode "shepherd-activity"
  "Read-only execution trace for one selected conversation turn.
Thinking, tools and plans appear chronologically.  This view stays on its
selected turn while other turns run.  \\[shepherd-show-conversation] returns
to the conversation; \\[quit-window] closes the window without stopping the agent."
  (setq-local shepherd--view-kind 'activity)
  (setq-local header-line-format
              " Activity · C-c b: conversation · q: close"))

;; `after-focus-change-function' is a variable holding *one function*, not a
;; hook: `add-hook' stores a list there, and the focus callback then calls
;; that list as a function and signals `invalid-function'.  It is also
;; frame-level, so a buffer-local entry would never be consulted and the
;; callback must rescan every transcript rather than assume which buffer is
;; current.  Registered once, globally, for the whole session.
(add-function :after after-focus-change-function #'shepherd--note-focus)

(declare-function evil-set-initial-state "evil-core" (mode state))
(declare-function evil-make-intercept-map "evil-core" (keymap &optional state aux))
(declare-function evil-get-auxiliary-keymap "evil-core"
                  (map state &optional create ignore-parent))

(with-eval-after-load 'evil
  (evil-set-initial-state 'shepherd-mode 'normal)
  (evil-set-initial-state 'shepherd-activity-mode 'normal)
  ;; Intercept only Shepherd's C-c and folding keys, plus the activity
  ;; view's own return/quit bindings.  Never promote special-mode's parent
  ;; map over the user's SPC leader, search keys or Evil's motions.
  (define-key shepherd-mode-map [intercept-state] nil)
  (dolist (map (list shepherd-mode-map shepherd-activity-mode-map))
    (let ((aux (evil-get-auxiliary-keymap map 'normal t t)))
      ;; Unlike `map-keymap', this does not traverse the parent keymap.
      (map-keymap-internal
       (lambda (event binding)
         (unless (memq event '(normal-state intercept-state override-state))
           (define-key aux (vector event) binding)))
       map))
    (when (eq map shepherd-activity-mode-map)
      ;; Share only the already filtered Shepherd auxiliary map.  Setting
      ;; the parent after the overrides also inherits its C-c submap, so
      ;; C-c b does not hide the shared Shepherd commands.
      (set-keymap-parent
       (evil-get-auxiliary-keymap map 'normal t t)
       (evil-get-auxiliary-keymap shepherd-mode-map 'normal t t)))
    (evil-make-intercept-map map 'normal t)))

(defun shepherd--transcript-buffer-name (session)
  "Return the base buffer name for SESSION's transcript.
The title is what makes a buffer list usable: a column of directories says
nothing about which chat is which, and the title is the only thing that
does.  It changes as the session is named, so this is re-applied by
`shepherd-transcript-sync-name' rather than set once at creation.

Until the agent has supplied a title the directory stands in, marked
\"(new)\": showing the bare directory would look like an ordinary session
whose title happens to be a folder name.  The marker goes away on the first
rename, when the title arrives."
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
  "Rename SESSION's conversation and activity buffers to match its title.
Ignore duplicate-name suffixes so repeated updates keep buffer-list order."
  (dolist (buffer (list (shepherd-session-buffer session)
                       (shepherd-session-activity-buffer session)))
    (when (buffer-live-p buffer)
      (let ((wanted (if (eq buffer (shepherd-session-buffer session))
                        (shepherd--transcript-buffer-name session)
                      (shepherd--activity-buffer-name session))))
        (unless (string= (shepherd--buffer-name-base (buffer-name buffer)) wanted)
          (with-current-buffer buffer
            (rename-buffer wanted t)))))))

(defconst shepherd-transcript-display-action
  '((display-buffer-reuse-window display-buffer-same-window))
  "How to show a transcript when the caller does not choose a window.
Reuse a window already showing the transcript, so returning to the
conversation from an activity trace lands on the view already on screen;
otherwise replace the selected window.  Opening a chat is a jump, not a
side panel, and splitting the frame for every session fills it with panes.")

(defconst shepherd-other-window-display-action
  '(display-buffer-use-some-window
    (inhibit-same-window . t)
    (inhibit-switch-frame . nil))
  "How to show a transcript without replacing the selected window.
`inhibit-same-window' keeps what the reader is looking at on screen: the
session list a row was clicked in, or the buffer `shepherd-new-other-window'
was invoked from.  `use-some-window' rather than `pop-up-window' reuses an
existing window when one is free instead of always splitting, which keeps
the frame from filling with panes.")

(defun shepherd-transcript-open (session &optional display)
  "Show SESSION's conversation, rebuilding it from the session's blocks.
Closing a view is harmless: buffer text and markers are disposable.

DISPLAY is the action passed to `pop-to-buffer'; nil uses
`shepherd-transcript-display-action'.  A mouse click in the session list
passes `shepherd-other-window-display-action' to show the transcript in
another window, so the row you clicked stays visible and a second click
opens another session instead of replacing the first."
  (when-let* ((overlay (gethash session shepherd--inline-views))
              (source (overlay-buffer overlay)))
    (with-current-buffer source (shepherd-inline-dismiss)))
  (shepherd--promote-model session)
  (let ((buffer (shepherd-session-buffer session)))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer
                    (shepherd--transcript-buffer-name session)))
      (with-current-buffer buffer
        (shepherd-mode)
        (setq-local shepherd--session session))
      (setf (shepherd-session-buffer session) buffer))
    (with-current-buffer buffer
      (setq-local default-directory (shepherd-session-cwd session)))
    (shepherd-transcript-sync-name session)
    (pop-to-buffer buffer (or display shepherd-transcript-display-action))
    (shepherd-transcript-render session)
    (with-current-buffer buffer
      (setq shepherd--table-layout-width (shepherd-table-effective-width))
      (shepherd--cancel-table-reflow))
    ;; Opening the transcript is reading it: the mark exists to draw the
    ;; reader here, and it has done its job.
    (shepherd--mark-read session)
    buffer))

(defun shepherd--activity-buffer-name (session)
  "Return the base buffer name for SESSION's execution trace."
  (concat "*shepherd activity: "
          (substring (shepherd--transcript-buffer-name session) 11 -1) "*"))

(defun shepherd-activity-open (session prompt &optional display)
  "Show SESSION's execution trace for real turn PROMPT.
DISPLAY is a `display-buffer' action.  By default, reuse a visible activity
window or open an ordinary second window, leaving the conversation intact.
Users can choose a side window through `display-buffer-alist'."
  (unless (and (eq (shepherd-block-kind prompt) 'prompt)
               (eq (shepherd-block-turn prompt) prompt)
               (memq prompt (shepherd-session-blocks session)))
    (user-error "No real turn selected"))
  (let* ((buffer (shepherd-session-activity-buffer session))
         (new (not (buffer-live-p buffer)))
         changed)
    (when new
      (setq buffer (generate-new-buffer (shepherd--activity-buffer-name session)))
      (with-current-buffer buffer
        (shepherd-activity-mode)
        (setq-local shepherd--session session))
      (setf (shepherd-session-activity-buffer session) buffer))
    (with-current-buffer buffer
      (setq changed (not (eq shepherd--activity-turn prompt)))
      (setq-local shepherd--activity-turn prompt
                  default-directory (shepherd-session-cwd session)))
    (shepherd-transcript-sync-name session)
    (let ((window (display-buffer
                   buffer (or display
                              `((display-buffer-reuse-window display-buffer-pop-up-window)
                                (inhibit-same-window . ,(not (eq (current-buffer) buffer))))))))
      (when (window-live-p window) (select-window window)))
    (shepherd-activity-render session)
    (with-current-buffer buffer
      (when (or new changed)
        (goto-char (if (and (eq prompt (shepherd-session-turn-prompt session))
                           (shepherd-busy-p session))
                       (point-max)
                     (point-min))))
      (setq shepherd--table-layout-width (shepherd-table-effective-width))
      (shepherd--cancel-table-reflow))
    buffer))

(defun shepherd-show-activity ()
  "Open the execution trace for the turn at point, or the active turn."
  (interactive)
  (let* ((session (shepherd--current-session))
         (block (shepherd-block-at (point)))
         (prompt (or (and block (if (eq (shepherd-block-kind block) 'prompt)
                                   block (shepherd-block-turn block)))
                     (and (eq shepherd--view-kind 'activity) shepherd--activity-turn)
                     (shepherd-session-turn-prompt session))))
    (unless prompt (user-error "No conversation turn yet"))
    (shepherd-activity-open session prompt)))

(defun shepherd-show-conversation ()
  "Show the conversation belonging to this activity buffer."
  (interactive)
  (shepherd-transcript-open (shepherd--current-session)))

;;;; Mode line

(defun shepherd--timer-label (session)
  "Return the elapsed-time label for SESSION, or nil.
Only a running turn has a clock: a finished session showing a frozen
duration reads as if it were still working."
  (when-let* ((started (shepherd-session-turn-started session)))
    (when (shepherd-busy-p session)
      (shepherd-format-elapsed (- (float-time) started)))))

(defun shepherd--config-display-value (session category fallback-id omp-default)
  "Return SESSION's current label for CATEGORY, omitting OMP-DEFAULT for omp.
FALLBACK-ID identifies the corresponding omp option if it lacks a category."
  (let* ((option (shepherd-config-option-for-category session category fallback-id))
         (value (plist-get option :current)))
    (cond
     ((not (shepherd--omp-p (shepherd-session-agent-command session)))
      (or (cdr (assoc value (plist-get option :options)))
          (and (stringp value) value)))
     ((and (stringp value) (not (equal value omp-default))) value))))

(defun shepherd--mode-line-status (session)
  "Return a mode line fragment for SESSION.
Turn state and model precede the working-directory leaf, which precedes
thinking level and cost so lower-priority details truncate first. The
session's name is deliberately absent: `mode-line-format' already shows
it as the buffer's name, a few columns to the left."
  (when session
    (list " ["
          (propertize (pcase (shepherd--state session)
                        ("running" (propertize "▶" 'help-echo "Running"))
                        ("idle" (propertize "○" 'help-echo "Idle"))
                        ("needs input" (propertize "?" 'help-echo "Needs input"))
                        (state state))
                      'face (if (shepherd-busy-p session)
                                'shepherd-busy
                              (shepherd--status-face
                               (shepherd-session-status session))))
          "]"
          (when-let* ((mode (shepherd--config-display-value session "mode" "mode" "default")))
            (concat " " (propertize mode 'face 'font-lock-keyword-face)))
          (when-let* ((model (shepherd-model-label session)))
            (concat " " (propertize model 'face 'font-lock-constant-face)))
          (when-let* ((cwd (shepherd-session-cwd session)))
            (unless (string-empty-p cwd)
              (let ((leaf (shepherd--short-name session)))
                (concat " " (propertize
                             (replace-regexp-in-string
                              "%" "%%" (if (string-empty-p leaf) "/" leaf) t t)
                             'face 'shadow)))))
          (when-let* ((thinking (shepherd--config-display-value session "thought_level" "thinking" "off")))
            (concat " " (propertize thinking 'face 'shadow)))
          (when-let* ((approval (shepherd-approval-label session)))
            (concat " " (propertize approval 'face 'shepherd-approval)))
          (when-let* ((timer (shepherd--timer-label session)))
            (concat " " (propertize (format "(%s)" timer) 'face 'shadow)))
          (when-let* ((cost (shepherd-costs-label session)))
            (concat " " (propertize cost 'face 'shadow))))))

;;;; Turns

;; `shepherd--session' and the output-follow state live in the transcript module.

(defun shepherd--current-session ()
  "Return the session in the current buffer, or signal a user error."
  (or shepherd--session
      (user-error "Not a shepherd session buffer")))

(defun shepherd--attachable-buffer-p (candidate)
  "Return non-nil for a live user buffer or completion CANDIDATE."
  (let* ((value (if (consp candidate) (car candidate) candidate))
         (buffer (and value (get-buffer value))))
    (and (buffer-live-p buffer)
         (not (string-prefix-p " " (buffer-name buffer)))
         (not (minibufferp buffer)))))

(defun shepherd--live-prompt-buffers (session)
  "Return SESSION's staged buffers, requiring review if one was closed."
  (let ((buffers (shepherd-session-prompt-buffers session)))
    (unless (cl-every #'buffer-live-p buffers)
      (setf (shepherd-session-prompt-buffers session)
            (cl-remove-if-not #'buffer-live-p buffers))
      (user-error "A closed buffer was detached; review attachments before sending"))
    buffers))

(defun shepherd-attach-buffer (buffer)
  "Stage BUFFER as context for the next chat prompt in this session.
Repeat to attach more buffers.  Sending captures each buffer's accessible
text, including unsaved edits.  The agent may retain it in session history.
Slash commands leave the staged buffers alone."
  (interactive
   (list (read-buffer "Attach buffer: " nil t #'shepherd--attachable-buffer-p)))
  (let* ((session (shepherd--current-session))
         (source (and buffer (get-buffer buffer))))
    (when (eq (shepherd-session-status session) 'stopped)
      (user-error "This Shepherd session has stopped"))
    (unless (shepherd--attachable-buffer-p source)
      (user-error "Select a live buffer to attach"))
    (unless (memq source (shepherd-session-prompt-buffers session))
      (setf (shepherd-session-prompt-buffers session)
            (append (shepherd-session-prompt-buffers session) (list source))))
    (message "Attached for the next prompt: %s" (buffer-name source))))

(defun shepherd-detach-buffer ()
  "Remove a staged buffer from this session's next prompt."
  (interactive)
  (let* ((session (shepherd--current-session))
         (buffers (shepherd--live-prompt-buffers session)))
    (unless buffers (user-error "No buffers attached to the next prompt"))
    (let* ((choices (mapcar (lambda (buffer) (cons (buffer-name buffer) buffer)) buffers))
           (name (completing-read "Detach buffer: " choices nil t)))
      (when-let* ((source (cdr (assoc name choices))))
        (setf (shepherd-session-prompt-buffers session) (delq source buffers))
        (message "Detached: %s" name)))))

(defun shepherd--prompt-label (label names)
  "Return a minibuffer LABEL that shows the attached buffer NAMES."
  (if names
      (format "%s (attached: %s): " label (shepherd--buffer-labels names))
    (concat label ": ")))

(defun shepherd--read-prompt (session)
  "Read a prompt for SESSION, completing slash commands.
Only offer the agent's advertised commands when the text starts with `/';
commands are only meaningful at the start of a prompt."
  (let* ((names (mapcar #'buffer-name (shepherd--live-prompt-buffers session)))
         (text (read-string (shepherd--prompt-label "Prompt" names))))
    (if (and (shepherd--slash-prompt-p session text)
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
  "Send TEXT with any staged buffers to the current transcript's session.
Slash commands are sent unchanged and do not consume staged buffers."
  (interactive
   (list (shepherd--read-prompt (shepherd--current-session))))
  (let* ((session (shepherd--current-session))
         (buffers (unless (shepherd--slash-prompt-p session text)
                    (shepherd--live-prompt-buffers session)))
         (attachments (mapcar (lambda (buffer)
                                (with-current-buffer buffer
                                  (cons (buffer-name)
                                        (buffer-substring-no-properties (point-min) (point-max)))))
                              buffers)))
    ;; Submitted snapshots are now owned by the send or queue path.
    (when buffers (setf (shepherd-session-prompt-buffers session) nil))
    (shepherd-send-prompt session text nil attachments)))

(defun shepherd-steer-edit ()
  "Take back and edit the queued prompt, keeping its original buffer snapshots."
  (interactive)
  (let* ((session (shepherd--current-session))
         (queued (shepherd--take-queued-prompt session))
         (attachments (shepherd--queued-prompt-attachments queued))
         (edited (read-string (shepherd--prompt-label "Edit queued prompt" (mapcar #'car attachments))
                              (shepherd--queued-prompt-text queued))))
    (unless (string-empty-p edited)
      (when (and attachments (shepherd--slash-prompt-p session edited))
        (message "Edited slash command will be sent without buffer attachments"))
      (shepherd-send-prompt session edited (shepherd--queued-prompt-callback queued) attachments))))

(defun shepherd-stop-turn ()
  "Stop the turn running in this buffer, or reconnect an errored session.
For a running turn, only the turn is aborted: its process stays alive and the
session goes back to idle once the agent settles it.  In error state, replace
the process and resume the same saved conversation instead.  A queued prompt
is taken back rather than sent, and a notice keeps its text recoverable."
  (interactive)
  (shepherd-cancel-turn (shepherd--current-session)))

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

(cl-defun shepherd-live-session-for (session-id &optional (agent-command (shepherd--configured-command)))
  "Return the live session with SESSION-ID for AGENT-COMMAND, or nil.
Without AGENT-COMMAND, use the configured agent.  Explicit nil means omp."
  (and session-id
       (cl-find-if (lambda (session)
                     (and (equal (shepherd-session-id session) session-id)
                          (equal (shepherd-session-agent-command session) agent-command)))
                   shepherd--sessions)))

(defun shepherd--read-directory ()
  "Ask for the directory to start a session in.
Completion runs over projectile's known projects when it is available,
because those are the few directories a session is actually started in;
`read-directory-name' is the fallback and also lets any other directory be
chosen.  Prompting is the point: `shepherd-new' used to silently take the
current buffer's project root, which cannot start a session anywhere the
user is not already looking."
  (let ((root (shepherd-project-root)))
    (if (and (fboundp 'projectile-known-projects)
             (projectile-known-projects))
        (let* ((projects (mapcar #'file-name-as-directory
                                 (projectile-known-projects)))
               (choice (completing-read "Start session in: "
                                        projects nil nil nil nil root)))
          (expand-file-name choice))
      (read-directory-name "Start session in: " root))))

;;;###autoload
(defun shepherd-new (&optional directory display harness)
  "Start an agent session in DIRECTORY, asking for one when called interactively.
The prompt starts at the current project root, so the common case of
starting in the project being edited is a single RET.  The transcript
replaces the selected window unless DISPLAY asks for another one, as
`shepherd-new-other-window' does.  With a prefix, choose HARNESS too."
  (interactive (list (shepherd--read-directory) nil (and current-prefix-arg (shepherd--read-harness))))
  (let* ((root (file-name-as-directory
                (expand-file-name (or directory (shepherd-project-root)))))
         (session (if harness
                      (shepherd--with-agent-command (shepherd-harness-command harness)
                        (shepherd-start root))
                    (shepherd-start root))))
    (message "Starting an agent in %s…" root)
    (shepherd-transcript-open session display)))

;;;###autoload
(defun shepherd-new-with-harness (harness &optional directory)
  "Start HARNESS in DIRECTORY without changing the project or global default."
  (interactive (list (shepherd--read-harness) (shepherd--read-directory)))
  (shepherd-new directory nil harness))

;;;###autoload
(defun shepherd-new-other-window (&optional directory)
  "Start an agent session in DIRECTORY without replacing the current window.
The directory prompt is the same as `shepherd-new'."
  (interactive (list (shepherd--read-directory)))
  (shepherd-new directory shepherd-other-window-display-action))

;;;###autoload
(defun shepherd-new-in-project ()
  "Start an agent session in the current project without prompting.
Project discovery follows `shepherd-project-root'."
  (interactive)
  (shepherd-new (shepherd-project-root)))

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

(defun shepherd--short-session-id (id)
  "Return at most the first eight characters of ID for display."
  (substring id 0 (min 8 (length id))))

(defun shepherd--unique-label (label used)
  "Reserve LABEL in the USED hash table, adding a suffix to avoid duplicates."
  (let ((candidate label)
        (n 1))
    (while (gethash candidate used)
      (setq n (1+ n)
            candidate (format "%s <%d>" label n)))
    (puthash candidate t used)
    candidate))

(defun shepherd--switch-label (name directory id)
  "Return a completion label for NAME in DIRECTORY, with a short ID if known."
  (let ((title (truncate-string-to-width name 44 nil nil "…"))
        (dir (abbreviate-file-name (directory-file-name directory))))
    (if id
        (format "%s  %s  %s" title dir (shepherd--short-session-id id))
      (format "%s  %s" title dir))))

(defun shepherd--switch-candidates ()
  "Return completion candidates for every session, live and stored.
Include all live sessions and the configured agent's stored sessions."
  (let ((used (make-hash-table :test #'equal))
        entries)
    (dolist (session (reverse shepherd--sessions))
      (push (list :session session
                  :label (shepherd--unique-label
                          (shepherd--switch-label (shepherd-session-label session)
                                                  (shepherd-session-cwd session)
                                                  (shepherd-session-id session))
                          used)
                  :sort (or (shepherd-session-last-activity session) 0))
            entries))
    (dolist (entry (shepherd-recorded))
      (let ((id (plist-get entry :id))
            (title (plist-get entry :title)))
        (unless (shepherd-live-session-for id (plist-get entry :agent-command))
          (push (list :recorded entry
                      :label (shepherd--unique-label
                              (shepherd--switch-label
                               (if (or (null title) (string-empty-p title)) "unnamed" title)
                               (plist-get entry :cwd) id)
                              used)
                      :sort (or (plist-get entry :updated) 0))
                entries))))
    (sort entries (lambda (a b) (> (plist-get a :sort) (plist-get b :sort))))))

(defun shepherd--agent-profile-label (command)
  "Label COMMAND without displaying custom arguments or full paths."
  (let ((name (shepherd-harness-name command)))
    (if (cl-find command shepherd--harnesses :key #'cddr :test #'equal) name
      (format "%s [%s]" (truncate-string-to-width name 18 nil nil "…")
              (substring (shepherd--name-scope command) 0 8)))))

(defun shepherd--read-session-choice ()
  "Prompt for one of the known sessions and return its candidate entry."
  (let ((candidates (shepherd--switch-candidates)))
    (unless candidates
      (user-error "No sessions"))
    (let* ((choices (mapcar (lambda (entry) (cons (plist-get entry :label) entry))
                            candidates))
           (live (cl-count-if (lambda (entry) (plist-get entry :session)) candidates))
           (choice (completing-read
                    (format "Session (%d live, %d stored): " live (- (length candidates) live))
                    (lambda (string predicate action)
                      (if (eq action 'metadata)
                          `(metadata
                            (category . shepherd-session)
                            (annotation-function
                             . ,(lambda (candidate)
                                  (when-let* ((entry (cdr (assoc candidate choices))))
                                    (let* ((session (plist-get entry :session))
                                           (command (if session
                                                        (shepherd-session-agent-command session)
                                                      (plist-get (plist-get entry :recorded) :agent-command))))
                                      (concat "  " (if session (shepherd--state session) "stored")
                                              (when-let* ((profile (shepherd--agent-profile-label command)))
                                                (concat " · " profile))))))))
                        (complete-with-action action choices string predicate)))
                    nil t)))
      (or (cdr (or (assoc choice choices)
                   (and completion-ignore-case (assoc-string choice choices t))))
          (user-error "No session selected")))))

(defun shepherd--open-recorded (recorded &optional display)
  "Open RECORDED's transcript with the agent that reported it.
DISPLAY is forwarded to `shepherd-transcript-open'."
  (let ((id (plist-get recorded :id))
        (command (plist-get recorded :agent-command)))
    (if-let* ((live (shepherd-live-session-for id command)))
        (shepherd-transcript-open live display)
      (let ((session (shepherd--with-agent-command command
                       (shepherd-start (plist-get recorded :cwd) nil id)))
            (title (plist-get recorded :agent-title))
            (label (plist-get recorded :title)))
        (when (and command title (not (shepherd-session-agent-title session)))
          (shepherd--note-agent-title session title))
        (message "Resuming %s…" (if (or (null label) (string-empty-p label)) id label))
        (shepherd-transcript-open session display)))))

(defun shepherd--open-session-id (session-id)
  "Open SESSION-ID for the configured agent, using storage if needed."
  (if-let* ((live (shepherd-live-session-for session-id)))
      (shepherd-transcript-open live)
    (let ((recorded (cl-find session-id (shepherd-recorded) :test #'equal
                             :key (lambda (entry) (plist-get entry :id)))))
      (unless recorded
        (user-error "No session with id %s" session-id))
      (shepherd--open-recorded recorded))))

(defun shepherd--open-candidate (entry)
  "Open the session described by candidate ENTRY."
  (if-let* ((session (plist-get entry :session)))
      (shepherd-transcript-open session)
    (shepherd--open-recorded (plist-get entry :recorded))))

;;;###autoload
(defun shepherd-switch (&optional session-id)
  "Switch to an agent session, live or stored, by SESSION-ID or interactively.
A stored session is resumed with its original agent and working directory.

With SESSION-ID, open that session for the currently configured agent.
Without it, completion offers live sessions from every agent and stored
sessions from the configured agent."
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

;;;###autoload
(defun shepherd-delete-session ()
  "Delete a live or stored session from its agent's history after confirmation.
Use this transcript's session, the selected sessions-list row, or completion
elsewhere.  Built-in omp deletion also removes saved artifacts and backups;
other agents may only remove the session from their history list.  Only
confirmed deletion closes transcript views."
  (interactive)
  (let* ((entry
          (cond
           ((derived-mode-p 'shepherd-mode)
            (cons 'live (or shepherd--session
                            (user-error "No session in this transcript"))))
           ((derived-mode-p 'shepherd-list-mode)
            (shepherd-list--entry-at-point))
           (t
            (let ((choice (shepherd--read-session-choice)))
              (if-let* ((session (plist-get choice :session)))
                  (cons 'live session)
                (cons 'stored (plist-get choice :recorded)))))))
         (live (eq (car entry) 'live))
         (data (cdr entry))
         (agent-command (shepherd--entry-agent-command entry))
         (id (if live (shepherd-session-id data) (plist-get data :id)))
         (cwd (if live (shepherd-session-cwd data) (plist-get data :cwd)))
         (name (if live (shepherd-session-label data)
                 (let ((title (or (plist-get data :title) "")))
                   (if (string-empty-p title) "unnamed" title)))))
    (unless (and (stringp id) (not (string-empty-p id)))
      (user-error "Session is still initializing; no session ID to delete"))
    (let ((inhibit-quit t))
      (unwind-protect
          (when (shepherd--delete-session-data
                 id cwd agent-command
                 (lambda ()
                   (yes-or-no-p
                    (if agent-command
                        (format "Remove session %S [%s] in %s from the agent's history (%s)? "
                                name id cwd (shepherd--agent-profile-label agent-command))
                      (format "Permanently delete session %S [%s] in %s, including saved history, artifacts and backups? "
                              name id cwd)))))
            (dolist (buffer (buffer-list))
              (with-current-buffer buffer
                (when shepherd--inline-overlay
                  (let ((owner (shepherd--inline-session)))
                    (when (and (equal (shepherd-session-agent-command owner) agent-command)
                               (equal (shepherd-session-id owner) id))
                      (shepherd-inline-dismiss))))
                (let ((owner (cond ((derived-mode-p 'shepherd-review-mode) shepherd-review--session)
                                   ((derived-mode-p 'shepherd-mode 'shepherd-compose-mode) shepherd--session))))
                  (when (and owner (equal (shepherd-session-agent-command owner) agent-command)
                             (equal (shepherd-session-id owner) id))
                    (kill-buffer buffer)))))
            (unless agent-command
              (shepherd-costs-forget-session id)))
        (shepherd-refresh-list)))))

;;;; Sessions list

(defvar-keymap shepherd-list-mode-map
  :doc "Keymap for `shepherd-list-mode'.

Single-key actions operate on session rows; headings fold with RET or TAB."
  "RET" #'shepherd-list-visit
  "g"   #'shepherd-list-refresh
  "r"   #'shepherd-resume
  "s"   #'shepherd-switch
  "k"   #'shepherd-list-kill
  "d"   #'shepherd-delete-session
  "m"   #'shepherd-list-mark-read
  "R"   #'shepherd-list-rename
  "a"   #'shepherd-list-switch-approval
  "N"   #'shepherd-new
  "q"   #'quit-window
  "?"   #'describe-mode
  "n"   #'magit-section-forward
  "p"   #'magit-section-backward
  "C-n" #'magit-section-forward
  "C-p" #'magit-section-backward
  "C-j" #'magit-section-forward
  "C-k" #'magit-section-backward
  "TAB" #'shepherd-list-toggle-section
  "S-TAB" #'shepherd-list-cycle-sections
  "<backtab>" #'shepherd-list-cycle-sections
  "^"   #'magit-section-up
  "M-n" #'magit-section-forward-sibling
  "M-p" #'magit-section-backward-sibling
  "<mouse-1>" #'shepherd-list-mouse-visit
  "<mouse-2>" #'shepherd-list-mouse-visit)

(defvar-local shepherd-list--refresh-timer nil
  "Timer repainting elapsed runtime while a live session is busy.")

(defvar-local shepherd-list--catch-up-timer nil
  "One-shot redraw scheduled when the list becomes visible.")

(defvar-local shepherd-list--needs-refresh nil
  "Whether the hidden list should redraw when it is next displayed.")

(defun shepherd-list--stop-refresh-timer ()
  "Cancel and clear this list buffer's runtime repaint timer."
  (when shepherd-list--refresh-timer
    (cancel-timer shepherd-list--refresh-timer)
    (setq shepherd-list--refresh-timer nil)))

(defun shepherd-list--cancel-timers ()
  "Release this list buffer's redraw timers."
  (shepherd-list--stop-refresh-timer)
  (when shepherd-list--catch-up-timer
    (cancel-timer shepherd-list--catch-up-timer)
    (setq shepherd-list--catch-up-timer nil)))

(defun shepherd-list--visible-p ()
  "Return non-nil when this list is shown on any connected terminal."
  (or (get-buffer-window (current-buffer) 'visible)
      (cl-some (lambda (window) (eq (frame-visible-p (window-frame window)) t))
               (get-buffer-window-list (current-buffer) nil t))))

(defun shepherd-list--refresh-tick (buffer)
  "Repaint cached sessions only while the list BUFFER is displayed."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (derived-mode-p 'shepherd-list-mode)
        (if (shepherd-list--visible-p)
            (shepherd-list--refresh)
          (shepherd-list--stop-refresh-timer))))))

(defun shepherd-list--sync-refresh-timer ()
  "Keep a runtime repaint timer only while the list is visible and busy."
  (if (and (shepherd-list--visible-p)
           (cl-some #'shepherd-busy-p shepherd--sessions))
      (unless shepherd-list--refresh-timer
        (setq shepherd-list--refresh-timer
              (run-at-time 1 1 #'shepherd-list--refresh-tick (current-buffer))))
    (shepherd-list--stop-refresh-timer)))

(defun shepherd-list--redraw-if-visible ()
  "Redraw this list now or leave it marked for display later."
  (if (shepherd-list--visible-p)
      (shepherd-list--refresh)
    (setq shepherd-list--needs-refresh t)
    (shepherd-list--stop-refresh-timer)))

(defun shepherd-list--catch-up (buffer)
  "Redraw BUFFER outside redisplay if it is still visible and stale."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq shepherd-list--catch-up-timer nil)
      (when (and (derived-mode-p 'shepherd-list-mode) shepherd-list--needs-refresh)
        (shepherd-list--redraw-if-visible)))))

(defun shepherd-list--window-buffer-changed (_window)
  "Schedule catch-up without changing buffer text during redisplay."
  (when (and shepherd-list--needs-refresh
             (not shepherd-list--catch-up-timer)
             (shepherd-list--visible-p))
    (setq shepherd-list--catch-up-timer
          (run-with-timer 0.05 nil #'shepherd-list--catch-up (current-buffer))))
  (shepherd-list--sync-refresh-timer))

(defun shepherd-list--history-status ()
  "Return the history loading or failure indicator for this list."
  (cond
   ((gethash (shepherd--configured-command) shepherd--recorded-refreshes)
    (propertize " Loading history… " 'face 'shadow))
   ((when-let* ((failure (gethash (shepherd--configured-command) shepherd--recorded-refresh-errors)))
      (propertize (concat " History refresh failed: " failure " (g retries) ") 'face 'warning)))))

(define-derived-mode shepherd-list-mode magit-section-mode "shepherd-sessions"
  "Major mode for live and stored shepherd sessions.

\\<shepherd-list-mode-map>Use \\[shepherd-list-visit] to open a row or fold a heading, and
\\[shepherd-list-toggle-section] to fold a row's group.  Navigate sections with
\\[magit-section-forward] and \\[magit-section-backward].  \\[shepherd-list-kill] stops
only a live process; \\[shepherd-delete-session] removes a session from the
agent's history after confirmation.  \\[describe-mode] shows all actions."
  (shepherd--disable-line-numbers)
  (setq-local truncate-lines t)
  (add-hook 'kill-buffer-hook #'shepherd-list--cancel-timers nil t)
  (add-hook 'change-major-mode-hook #'shepherd-list--cancel-timers nil t)
  (add-hook 'window-buffer-change-functions #'shepherd-list--window-buffer-changed nil t)
  ;; A frame can become visible again without changing any window's buffer.
  (add-hook 'pre-redisplay-functions #'shepherd-list--window-buffer-changed nil t)
  (setq-local header-line-format
              '((:eval (shepherd-list--history-status))
                " RET open/fold  TAB fold  n/p navigate  N new  k stop  d delete  m read  R rename  a approval  s switch  r resume  g refresh  q quit  ? help"))
  (setq-local revert-buffer-function
              (lambda (&rest _) (shepherd-list--refresh))))

(with-eval-after-load 'evil
  (dolist (mode '(shepherd-list-mode shepherd-diff-mode shepherd-review-mode))
    (evil-set-initial-state mode 'normal))
  ;; Intercept only this mode's own keys.  Promoting the entire derived
  ;; map would also promote inherited suppression, SPC and search bindings,
  ;; taking ordinary motions and the user's leader away from Evil.
  (dolist (map (list shepherd-list-mode-map shepherd-diff-mode-map shepherd-review-mode-map))
    (define-key map [intercept-state] nil)
    (let ((aux (evil-get-auxiliary-keymap map 'normal t t)))
      ;; Unlike `map-keymap', this does not traverse the parent keymap.
      (map-keymap-internal
       (lambda (event binding)
         (unless (memq event '(normal-state intercept-state override-state))
           (define-key aux (vector event) binding)))
       map))
    (evil-make-intercept-map map 'normal t)))

(defclass shepherd-list-root-section (magit-section) ()
  "Root section of the shepherd sessions list.")

(defclass shepherd-list-group-section (magit-section) ()
  "A group of sessions, identified by its heading name.")

(defclass shepherd-list-live-section (magit-section) ()
  "A row whose value is a live shepherd session.")

(defclass shepherd-list-stored-section (magit-section) ()
  "A row whose value is a stored session entry.")

(defun shepherd--entry-agent-command (entry)
  "Return the captured command for live or stored session row ENTRY."
  (if (eq (car entry) 'live)
      (shepherd-session-agent-command (cdr entry))
    (plist-get (cdr entry) :agent-command)))

(defun shepherd--session-key (id agent-command)
  "Identify ID within its agent's namespace, where nil means omp."
  (if agent-command (cons agent-command id) id))

(cl-defmethod magit-section-ident-value ((section shepherd-list-live-section))
  "Identify SECTION by agent and session id, or the object during startup."
  (let ((session (oref section value)))
    (if-let* ((id (shepherd-session-id session)))
        (shepherd--session-key id (shepherd-session-agent-command session))
      session)))

(cl-defmethod magit-section-ident-value ((section shepherd-list-stored-section))
  "Identify SECTION by agent and stored session id."
  (let ((entry (oref section value)))
    (shepherd--session-key (plist-get entry :id) (plist-get entry :agent-command))))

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

(defun shepherd--day-rank (time &optional now)
  "Return (HEADING . RANK) for TIME relative to NOW, defaulting to today.
After Today and Yesterday, use weekdays within the current Monday-Sunday
week, then Last week, Earlier this month, Last month, and Older.
Ranks keep the groups chronological rather than alphabetic."
  (let* ((now (or now (current-time)))
         (today (time-to-days now))
         (day (time-to-days time))
         (days (- today day))
         (current (decode-time now))
         (stamp (decode-time time))
         (month (decoded-time-month current))
         (year (decoded-time-year current))
         (this-week-start (- today
                             (mod (1- (decoded-time-weekday current)) 7)))
         (last-week-start (- this-week-start 7)))
    (cond
     ((<= days 0) (cons "Today" 0))
     ((= days 1) (cons "Yesterday" 1))
     ((>= day this-week-start) (cons (format-time-string "%A" time) days))
     ((>= day last-week-start) (cons "Last week" 7))
     ((and (= (decoded-time-year stamp) year)
           (= (decoded-time-month stamp) month))
      (cons "Earlier this month" 8))
     ((and (= (decoded-time-year stamp) (if (= month 1) (1- year) year))
           (= (decoded-time-month stamp) (if (= month 1) 12 (1- month))))
      (cons "Last month" 9))
     (t (cons "Older" 10)))))

(defun shepherd-list--entry-time (entry)
  "Return the sorting timestamp for live or stored ENTRY.

The two kinds answer different questions.  A live row uses when you last
sent it a prompt -- `shepherd-session-last-activity', which nothing else
stamps, so a streaming reply cannot move a row.  A stored row can only use
the agent's `:updated', which can reflect agent writes too.  So a stored row
may sort above a live one whose prompt was sent later."

  (or (if (eq (car entry) 'live)
          (shepherd-session-last-activity (cdr entry))
        (plist-get (cdr entry) :updated))
      0))

(defun shepherd-list--entries ()
  "Return (HEADING . ENTRIES) groups of live and last-fetched stored sessions.
Each entry is (LIVE . SESSION) or (STORED . ENTRY), as returned by
`shepherd-list--entry-at-point'.  Live sessions replace stored copies.
Date buckets are chronological, newest first within each group.
Keep fetched history visible regardless of age.  Never fetch here: redraws
also run inside process filters."
  (let ((groups (make-hash-table :test #'equal))
        (ranks (make-hash-table :test #'equal))
        (live-ids (make-hash-table :test #'equal))
        (now (current-time))
        entries)
    (dolist (session shepherd--sessions)
      (when-let* ((id (shepherd-session-id session)))
        (puthash (shepherd--session-key id (shepherd-session-agent-command session)) t live-ids))
      (push (cons 'live session) entries))
    (dolist (entry (shepherd--recorded-last))
      (unless (gethash (shepherd--session-key (plist-get entry :id) (plist-get entry :agent-command))
                       live-ids)
        (push (cons 'stored entry) entries)))
    (dolist (entry entries)
      (let* ((pair (shepherd--day-rank (shepherd-list--entry-time entry) now))
             (heading (car pair)))
        (push entry (gethash heading groups))
        (puthash heading (cdr pair) ranks)))
    (mapcar (lambda (heading)
              (cons heading
                    (sort (gethash heading groups)
                          (lambda (a b)
                            (> (shepherd-list--entry-time a)
                               (shepherd-list--entry-time b))))))
            (sort (hash-table-keys groups)
                  (lambda (a b)
                    (< (gethash a ranks) (gethash b ranks)))))))

(defun shepherd--state (session)
  "Return the display state string for SESSION."
  (cond
   ;; The turn is still in flight until the agent resolves it, so without
   ;; this a stop would look like nothing happened for however long the
   ;; abort takes.
   ((shepherd-session-cancelling session) "stopping")
   ((shepherd-session-questions session) "needs input")
   ((shepherd-busy-p session) "running")
   (t (pcase (shepherd-session-status session)
        ('starting "starting")
        ('idle "idle")
        ('error "error")
        (_ (format "%s" (shepherd-session-status session)))))))

(defun shepherd-list--row-columns (entry profile)
  "Return propertized display columns for live or stored ENTRY.
The fourth column holds a live model or a stored update date.  Runtime is
part of a live status only while `shepherd--timer-label' supplies it.
PROFILE identifies the harness that owns the row."
  (let* ((live (eq (car entry) 'live))
         (data (cdr entry))
         (timer (and live (shepherd--timer-label data)))
         (state (if live (shepherd--state data) "stored"))
         (title (if live
                    (shepherd-session-label data)
                  (let ((title (or (plist-get data :title) "")))
                    (if (string-empty-p title)
                        (shepherd--short-session-id (plist-get data :id))
                      title))))
         (dir (abbreviate-file-name
               (directory-file-name
                (if live (shepherd-session-cwd data) (plist-get data :cwd)))))
         (model-or-updated
          (if live
              (or (shepherd-model-label data) "")
            (format-time-string
             "%Y-%m-%d %H:%M"
             (seconds-to-time (or (plist-get data :updated) 0)))))
         (approval (if live (or (shepherd-approval-label data) "") ""))
         (cost (if live (or (shepherd-costs-total-label data) "") "")))
    (list
     (propertize (if timer (format "%s (%s)" state timer) state)
                 'face (if live
                           (if (shepherd-busy-p data)
                               'shepherd-busy
                             (shepherd--status-face (shepherd-session-status data)))
                         'shadow))
     ;; An unread title is drawn in the unread face rather than given its own
     ;; column: a marker column would be blank in every read row, which is
     ;; most of them, and the title is what the reader scans for anyway.
     (propertize title 'face (if (and live (shepherd-session-unread data))
                                 'shepherd-unread
                               'bold))
     (propertize dir 'face 'shadow)
     (propertize model-or-updated 'face (if live 'font-lock-constant-face 'shadow))
     (propertize approval 'face 'shepherd-approval)
     (propertize cost 'face 'shadow)
     (propertize (or profile "") 'face 'shadow))))

(defun shepherd-list--layout (groups)
  "Return (WIDTHS . ROWS) for the cached entry GROUPS.
ROWS maps each entry to its display columns, computed once for this redraw.
Widths cap the status, title, directory and model or update date columns.
Approval, cost and agent profile retain their widths.  Empty columns reserve
no space."
  (let ((widths (make-vector 7 0))
        (rows (make-hash-table :test #'eq))
        profiles)
    (dolist (group groups)
      (dolist (entry (cdr group))
        (let* ((command (shepherd--entry-agent-command entry))
               (profile (or (cdr (assoc command profiles))
                            (let ((label (shepherd--agent-profile-label command)))
                              (push (cons command label) profiles)
                              label)))
               (columns (shepherd-list--row-columns entry profile)))
          (puthash entry columns rows)
          (cl-loop for column in columns
                   for index from 0
                   for limit across [14 28 22 18 nil nil nil]
                   for width = (string-width column)
                   do (aset widths index
                            (max (aref widths index)
                                 (if limit (min width limit) width)))))))
    (cons widths rows)))

(defun shepherd-list--row (columns widths)
  "Return a list row from propertized COLUMNS and shared WIDTHS.
Use one space between visible columns, padding only before another value
in this row.  Trailing empty metadata never adds padding or separators."
  (let ((last (cl-position-if-not #'string-empty-p columns :from-end t)))
    (concat
     "  "
     (string-join
      (cl-loop for column in columns
               for width across widths
               for index from 0
               when (and last (<= index last) (> width 0))
               collect (truncate-string-to-width
                        column width nil (and (< index last) ?\s) "…"))
      " ")
     "\n")))

(defun shepherd-list--refresh ()
  "Redraw cached sessions, preserving selection and group visibility."
  (setq shepherd-list--needs-refresh nil)
  (let* ((inhibit-read-only t)
         (section-at-entry (magit-current-section))
         (group-at-entry
          (and section-at-entry
               (if (eq (oref section-at-entry type) 'shepherd-list-group-section)
                   section-at-entry
                 (oref section-at-entry parent))))
         (group-index
          (and group-at-entry magit-root-section
               (cl-position group-at-entry (oref magit-root-section children)))))
    (erase-buffer)
    (magit-insert-section (shepherd-list-root-section)
      (magit-insert-heading (propertize "shepherd sessions" 'face 'bold))
      (let* ((groups (shepherd-list--entries))
             (layout (shepherd-list--layout groups))
             (widths (car layout))
             (rows (cdr layout)))
        (if (not groups)
            (insert (if (shepherd--recorded-fetched-p)
                        "\nNo sessions.  N starts one.\n"
                      "\nNo live sessions.  N starts one.\n"))
          (dolist (group groups)
            (insert "\n")
            (magit-insert-section (shepherd-list-group-section (car group))
              (magit-insert-heading (car group))
              (dolist (entry (cdr group))
                (let ((row (shepherd-list--row (gethash entry rows) widths)))
                  (if (eq (car entry) 'live)
                      (magit-insert-section (shepherd-list-live-section (cdr entry))
                        (insert row))
                    (magit-insert-section (shepherd-list-stored-section (cdr entry))
                      (insert row))))))))))
    ;; Insertion remembers hidden flags; showing the root applies them to
    ;; the newly inserted bodies using Magit's cached visibility state.
    (magit-section-show magit-root-section)
    (let* ((groups (oref magit-root-section children))
           (target (or (shepherd-list--find-section section-at-entry)
                       (shepherd-list--find-section group-at-entry)
                       (nth (min (or group-index 0)
                                 (max 0 (1- (length groups))))
                            groups)
                       magit-root-section)))
      (goto-char (oref (shepherd-list--visible-section target) start)))
    ;; Redraws from process filters do not run the post-command hook.
    (magit-section-update-highlight t)
    (shepherd-list--sync-refresh-timer)))

(defun shepherd-list--find-section (old)
  "Find OLD's new section by identity, independent of its group."
  (when old
    (let ((type (oref old type))
          (identity (magit-section-ident-value old)))
      (catch 'found
        (magit-map-sections
         (lambda (section)
           (when (and (or (eq (oref section type) type)
                          (and (memq type '(shepherd-list-live-section
                                           shepherd-list-stored-section))
                               (memq (oref section type)
                                     '(shepherd-list-live-section
                                       shepherd-list-stored-section))))
                      (equal (magit-section-ident-value section) identity))
             (throw 'found section))))
        nil))))

(defun shepherd-list--visible-section (section)
  "Return SECTION or the heading of its outermost hidden ancestor."
  (let ((parent (oref section parent)))
    (while parent
      (when (oref parent hidden)
        (setq section parent))
      (setq parent (oref parent parent))))
  section)

(defun shepherd-list-toggle-section ()
  "Toggle the current group, including when point is on one of its rows."
  (interactive)
  (let ((section (magit-current-section)))
    (when (memq (oref section type)
                '(shepherd-list-live-section shepherd-list-stored-section))
      (setq section (oref section parent)))
    (unless (eq (oref section type) 'shepherd-list-group-section)
      (user-error "No session group here"))
    (magit-section-toggle section)
    (goto-char (oref (shepherd-list--visible-section (magit-current-section)) start))
    (magit-section-update-highlight t)))

(defun shepherd-list-cycle-sections ()
  "Cycle all groups, keeping the selected section visible."
  (interactive)
  (magit-section-cycle-global)
  (goto-char (oref (shepherd-list--visible-section (magit-current-section)) start))
  (magit-section-update-highlight t))

(defun shepherd-list--session-at-point ()
  "Return the live session in the selected section."
  (let ((section (magit-current-section)))
    (if (eq (oref section type) 'shepherd-list-live-section)
        (oref section value)
      (user-error "No live session here"))))

(defun shepherd-list--entry-at-point ()
  "Return (LIVE . SESSION) or (STORED . ENTRY) for the selected row."
  (let ((section (magit-current-section)))
    (pcase (oref section type)
      ('shepherd-list-live-section (cons 'live (oref section value)))
      ('shepherd-list-stored-section (cons 'stored (oref section value)))
      (_ (user-error "No session here")))))

(defun shepherd-list-visit (&optional display)
  "Open the selected session, or toggle the selected group heading.
A stored row is resumed in its own directory, as required by ACP.
DISPLAY is forwarded to `shepherd-transcript-open'; nil replaces the
selected window, which is what RET gets."
  (interactive)
  (if (eq (oref (magit-current-section) type) 'shepherd-list-group-section)
      (shepherd-list-toggle-section)
    (let ((entry (shepherd-list--entry-at-point)))
      (if (eq (car entry) 'live)
          (shepherd-transcript-open (cdr entry) display)
        (shepherd--open-recorded (cdr entry) display)))))

(defun shepherd-list-mouse-visit (event)
  "Open the session clicked in EVENT in another window, or toggle a heading.
Separate from `shepherd-list-visit' only in the display action: a click is
aimed at a row the reader keeps wanting to see, while RET is a deliberate
jump into the transcript."
  (interactive "e")
  (mouse-set-point event)
  (shepherd-list-visit shepherd-other-window-display-action))

(defun shepherd-list-mark-read ()
  "Clear the unread mark on the session at point.
Opening a session does this already; this is for dismissing the mark on a
row whose answer you have read elsewhere, such as in the transcript of a
sibling session."
  (interactive)
  (let ((session (shepherd-list--session-at-point)))
    (unless (shepherd-session-unread session)
      (user-error "Session is not marked unread"))
    (setf (shepherd-session-unread session) nil)
    (shepherd-list--refresh)))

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
(defun shepherd-list (&optional harness)
  "Show live sessions and refresh stored history for HARNESS.
With a prefix, select a harness for this list instead of the default."
  (interactive (list (and current-prefix-arg (shepherd--read-harness))))
  (let ((buffer (get-buffer-create shepherd-list-buffer-name))
        (source (current-buffer))
        (local-agent (or harness (local-variable-p 'shepherd-agent-command)
                         (local-variable-p 'shepherd-default-harness)))
        (command (unless harness shepherd-agent-command))
        (selected (or harness shepherd-default-harness)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'shepherd-list-mode)
        (shepherd-list-mode))
      ;; Only explicitly local settings should outlive this invocation.  A
      ;; global list keeps following changes to the default on later redraws.
      (when (or harness (not (eq source buffer)))
        (if local-agent
            (setq-local shepherd-agent-command command shepherd-default-harness selected)
          (kill-local-variable 'shepherd-agent-command)
          (kill-local-variable 'shepherd-default-harness))))
    (pop-to-buffer buffer)
    (shepherd-list--refresh)
    (shepherd--refresh-recorded)))

(defun shepherd-list--history-refreshed (command success)
  "Reflect the finished refresh for COMMAND when this list still uses it."
  (when-let* ((buffer (shepherd-list-buffer)))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'shepherd-list-mode)
                 (equal command (shepherd--configured-command)))
        (when success (shepherd-list--redraw-if-visible))
        (force-mode-line-update)))))

(add-hook 'shepherd--recorded-refresh-hook #'shepherd-list--history-refreshed)

(defun shepherd-list-refresh ()
  "Refresh stored sessions in the background, even if the cache is fresh."
  (interactive)
  (shepherd-list--redraw-if-visible)
  (shepherd--refresh-recorded t)
  (force-mode-line-update))

(defun shepherd-refresh-list ()
  "Refresh the sessions list from cache when next visible."
  (interactive)
  (when-let* ((buffer (shepherd-list-buffer)))
    (with-current-buffer buffer
      (when (derived-mode-p 'shepherd-list-mode)
        (shepherd-list--redraw-if-visible)))))

;;;; MCP servers

(defun shepherd--mcp-pairs-from-string (string)
  "Return STRING parsed as space-separated KEY=VALUE pairs.
Used for the env and header prompts: values may contain spaces when quoted,
which `split-string-and-unquote' handles."
  (mapcar (lambda (pair)
            (let ((split (string-match "=" pair)))
              (unless split
                (user-error "Expected KEY=VALUE, got %s" pair))
              (cons (substring pair 0 split) (substring pair (1+ split)))))
          (split-string-and-unquote string)))

(defun shepherd--mcp-entry-label (server)
  "Return a one-line description of SERVER for prompts and messages."
  (let ((type (shepherd--mcp-type server)))
    (format "%s (%s: %s)"
            (plist-get server :name) type
            (if (equal type "stdio")
                (string-join
                 (mapcar (lambda (part) (format "%s" part))
                         (cons (plist-get server :command)
                               (plist-get server :args)))
                 " ")
              (plist-get server :url)))))

(defun shepherd--mcp-restart-current ()
  "Restart the session in this buffer so it picks up the current server list.
MCP servers are configured at attachment time; restarting applies changes
to a live session if its agent can resume the conversation.

The callback runs on the failure path too, so it only announces success when
the handshake actually left the session idle; a failed reconnect has already
recorded its reason in the session's error."
  (let ((session (shepherd--current-session)))
    (shepherd-restart session (shepherd-session-approval session)
                      (lambda (s)
                        (when (eq (shepherd-session-status s) 'idle)
                          (message "shepherd (%s): reconnected" (shepherd-session-label s)))))))

(defun shepherd--mcp-maybe-restart-current (prompt)
  "Offer to reconnect the current transcript's session with PROMPT."
  (when (and (derived-mode-p 'shepherd-mode) shepherd--session
             (memq (shepherd-session-status shepherd--session) '(idle error))
             (shepherd--supports-resume-p shepherd--session)
             (y-or-n-p prompt))
    (shepherd--mcp-restart-current)))

;;;###autoload
(defun shepherd-mcp-add (name type target args env headers)
  "Declare an MCP server for sessions started from now on.
NAME identifies it.  TYPE is `stdio' for a local process or `http'/`sse'
for a remote endpoint.  Agents can support different transports.

For stdio, TARGET is the command and ARGS its arguments; ENV holds
environment variables as (KEY . VALUE) pairs, where a bare KEY is taken
from the agent's environment.  For remote transports, TARGET is the URL,
ARGS is ignored and HEADERS holds request headers the same way.

The entry is appended to `shepherd-mcp-file', which the next session reads.
A server already declared in `shepherd-mcp-servers' is refused instead:
that variable wins, so saving a second copy would do nothing.

Interactively, offer OAuth for a remote server without a configured
Authorization header or stored token.  The declaration is kept if login
is skipped or fails; use `shepherd-mcp-authorize' to log in later.

If a server cannot connect, shepherd skips it for that session and keeps
its declaration."
  (interactive
   (let* ((name (string-trim (read-string "Server name: ")))
          (type (completing-read "Transport: " '("stdio" "http" "sse")
                                 nil t nil nil "stdio")))
     (if (equal type "stdio")
         (list name type
               (string-trim (read-string "Command: "))
               (split-string-and-unquote (read-string "Arguments: "))
               (shepherd--mcp-pairs-from-string
                (read-string "Environment (KEY=VALUE …): "))
               nil)
       (list name type
             (string-trim (read-string "URL: "))
             nil
             nil
             (shepherd--mcp-pairs-from-string
              (read-string "Headers (Name=Value …): "))))))
  (when (string-empty-p name)
    (user-error "An MCP server needs a name"))
  (when (cl-find name shepherd-mcp-servers :key (lambda (s) (plist-get s :name))
                 :test #'equal)
    (user-error "%s is declared in `shepherd-mcp-servers'; edit that instead"
                name))
  (let ((server (append (list :name name :type type)
                        (if (equal type "stdio")
                            (list :command target :args args :env env)
                          (list :url target :headers headers)))))
    ;; Validate before saving: a malformed entry would otherwise surface as
    ;; a failed handshake on the next session instead of here.
    (shepherd--mcp-server-entry server)
    (setq shepherd--mcp-file-servers
          (append (cl-remove name shepherd--mcp-file-servers
                             :key (lambda (s) (plist-get s :name))
                             :test #'equal)
                  (list server)))
    (shepherd--save-mcp-servers)
    (message "Added MCP server %s to %s" (shepherd--mcp-entry-label server)
             shepherd-mcp-file)
    (when (and (called-interactively-p 'any)
               (member (shepherd--mcp-type server) '("http" "sse"))
               (not (assoc-string "Authorization" headers t))
               (not (shepherd-mcp--token target))
               (y-or-n-p (format "Authorise %s via OAuth now? " name)))
      (condition-case err
          (shepherd-mcp-authorize target)
        (error
         (user-error "MCP server %s added, but OAuth failed: %s. Run M-x shepherd-mcp-authorize to retry"
                     name (error-message-string err)))))
    (shepherd--mcp-maybe-restart-current "Restart this session to connect it now? ")))

;;;###autoload
(defun shepherd-mcp-authorize (url)
  "Authorise shepherd against the OAuth-protected MCP server at URL.
The browser opens on the server's authorization page and the redirect is
caught on a loopback listener, so no copy-pasting is involved.  The token is
stored in `shepherd-mcp-token-file' and sent as the `Authorization' header
on every session that declares the server."
  (interactive
   (list (let ((urls (delete-dups
                      (delq nil (mapcar (lambda (server)
                                          (unless (equal (or (plist-get server :type)
                                                             "stdio")
                                                         "stdio")
                                            (plist-get server :url)))
                                        (append shepherd-mcp-servers
                                                shepherd--mcp-file-servers))))))
           (unless urls (user-error "No remote MCP servers are declared"))
           (completing-read "Authorise MCP server: " urls nil t))))
  (shepherd-mcp-login url)
  (message "shepherd: %s authorised for future connections" url))

;;;###autoload
(defun shepherd-mcp-forget-token (url)
  "Delete the stored OAuth token for URL.
The server stays declared; it simply connects without credentials until it
is authorised again."
  (interactive
   (list (let ((urls (let (found)
                       (maphash (lambda (url _token) (push url found))
                                shepherd--mcp-tokens)
                       found)))
           (unless urls (user-error "No stored MCP tokens"))
           (completing-read "Forget MCP token for: " urls nil t))))
  (unless (shepherd-mcp-forget url)
    (user-error "No token stored for %s" url))
  (message "shepherd: forgot the token for %s" url))

;;;###autoload
(defun shepherd-mcp-remove (name)
  "Remove the MCP server NAME added with `shepherd-mcp-add'.
Only `shepherd-mcp-file' is edited; a server declared in
`shepherd-mcp-servers' has to be removed there.  A token stored for the
removed server's URL is deleted too, so the token file does not keep live
credentials for a server the user believes is gone."
  (interactive
   (list (let ((names (mapcar (lambda (s) (plist-get s :name))
                              shepherd--mcp-file-servers)))
           (unless names
             (user-error "No servers were added with `shepherd-mcp-add'"))
           (completing-read "Remove MCP server: " names nil t))))
  (let* ((removed (cl-remove name shepherd--mcp-file-servers
                             :key (lambda (s) (plist-get s :name))
                             :test #'equal))
         (gone (cl-remove-if-not (lambda (s)
                                   (equal name (plist-get s :name)))
                                 shepherd--mcp-file-servers)))
    (when (equal (length removed) (length shepherd--mcp-file-servers))
      (user-error "%s is not in %s" name shepherd-mcp-file))
    (setq shepherd--mcp-file-servers removed)
    (shepherd--save-mcp-servers)
    (let ((forgotten nil))
      (dolist (server gone)
        (when-let* ((url (plist-get server :url)))
          (when (shepherd-mcp-forget url)
            (setq forgotten t))))
      (message "Removed MCP server %s%s" name
               (if forgotten " and its stored token" "")))
    (shepherd--mcp-maybe-restart-current "Restart this session to drop it now? ")))

;;;; Options

(defun shepherd--require-config-option (session category fallback-id)
  "Return SESSION's option for CATEGORY, using FALLBACK-ID for omp."
  (or (shepherd-config-option-for-category session category fallback-id)
      (user-error "Session has no %s option" fallback-id)))

(defun shepherd--read-option (option prompt)
  "Prompt for an advertised choice from OPTION, returning its exact value."
  (let* ((choices (or (plist-get option :options)
                      (user-error "No values advertised for this option")))
         (used (make-hash-table :test #'equal))
         (candidates
          (mapcar (lambda (choice)
                    (let ((label (cond
                                  ((null (cdr choice)) (format "%s" (car choice)))
                                  ((stringp (car choice)) (format "%s  %s" (car choice) (cdr choice)))
                                  (t (cdr choice)))))
                      (cons (shepherd--unique-label label used) (car choice))))
                  choices))
         (answer (completing-read
                  prompt
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (category . shepherd-option))
                      (complete-with-action action candidates string predicate)))
                  nil t)))
    (let ((choice (or (assoc answer candidates)
                      (and completion-ignore-case (assoc-string answer candidates t)))))
      (unless choice (user-error "No option value selected"))
      (cdr choice))))

(defun shepherd--switch-config-option (category fallback-id prompt value readp callback)
  "Set an option for CATEGORY to VALUE, reading it with PROMPT when READP.
Use FALLBACK-ID for omp and call CALLBACK when the new value is confirmed."
  (let* ((session (shepherd--current-session))
         (option (shepherd--require-config-option session category fallback-id))
         (id (plist-get option :id)))
    (shepherd-set-config-option session id (if readp (shepherd--read-option option prompt) value)
                                callback)))

;;;###autoload
(defun shepherd-switch-model (model)
  "Switch the current session's model to MODEL."
  (interactive (list nil))
  (shepherd--switch-config-option
   "model" "model" "Model: " model (called-interactively-p 'any)
   (lambda (s)
     (message "shepherd (%s) now using %s"
              (shepherd-session-label s)
              (or (shepherd-model-label s) "another model")))))

;;;###autoload
(defun shepherd-switch-thinking (level)
  "Switch the current session's thinking level to LEVEL."
  (interactive (list nil))
  (shepherd--switch-config-option
   "thought_level" "thinking" "Thinking: " level (called-interactively-p 'any)
   (lambda (s)
     (message "shepherd (%s) thinking: %s"
              (shepherd-session-label s)
              (or (shepherd--config-display-value s "thought_level" "thinking" nil) "?")))))

;;;###autoload
(defun shepherd-switch-mode (mode)
  "Switch the current session's agent mode to MODE."
  (interactive (list nil))
  (shepherd--switch-config-option
   "mode" "mode" "Mode: " mode (called-interactively-p 'any)
   (lambda (s)
     (message "shepherd (%s) mode: %s"
              (shepherd-session-label s)
              (or (shepherd--config-display-value s "mode" "mode" nil) "?")))))

;;;###autoload
(defun shepherd-configure-session ()
  "Choose any supported setting advertised by the current agent."
  (interactive)
  (let* ((session (shepherd--current-session))
         (options (cl-loop for option in (shepherd-session-config-options session)
                           for id = (plist-get option :id)
                           when (plist-get option :options)
                           collect (cons (format "%s (%s)" (or (plist-get option :name) id) id) option))))
    (unless options (user-error "No settings advertised by this session"))
    (let* ((key (completing-read "Setting: " options nil t))
           (option (cdr (assoc key options)))
           (value (shepherd--read-option option (concat key ": "))))
      (shepherd-set-config-option session (plist-get option :id) value))))

(defun shepherd--approval-choices ()
  "Return the approval mode names, in escalating order."
  '("always-ask" "always-ask-cached" "write" "yolo"))

(defun shepherd-approval-label (session)
  "Return the explicit CLI approval policy for SESSION, if any."
  (when-let* (((shepherd--omp-p (shepherd-session-agent-command session)))
              (approval (shepherd-session-approval session)))
    (symbol-name approval)))

(defun shepherd-switch-approval-default (session)
  "Prompt for and apply a new approval mode on SESSION."
  (unless (shepherd--omp-p (shepherd-session-agent-command session))
    (user-error "Changing the approval preset is only supported for the built-in omp agent"))
  (unless (memq (shepherd-session-status session) '(idle error))
    (user-error "Cannot change approval while the session is busy"))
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
  "Restart the current built-in omp session with a different approval mode.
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
  "Toggle a tool, reasoning or image fold, or open an activity summary.
Other block kinds have no foldable disclosure and signal a user error."
  (interactive)
  (let* ((session (shepherd--current-session))
         (block (shepherd-block-at (point))))
    (pcase (and block (shepherd-block-kind block))
      ('activity
       (shepherd-activity-open session (shepherd-block-turn block)))
      ((or 'tool 'reasoning 'image)
       (shepherd--set-folded session block (not (shepherd-block-folded block))))
      (_ (user-error "Nothing to fold here")))))

(defun shepherd-toggle-all-folds ()
  "Fold or unfold the detail blocks rendered in this buffer.
The first foldable block decides the direction; other turns are untouched."
  (interactive)
  (let* ((session (shepherd--current-session))
         (blocks (cl-remove-if-not
                  (lambda (block)
                    (and (memq (shepherd-block-kind block) '(tool reasoning image))
                         (shepherd--block-region block)))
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
    (with-current-buffer buffer
      (when (derived-mode-p 'shepherd-list-mode)
        (shepherd-list--redraw-if-visible))))
  (dolist (buffer (list (shepherd-session-buffer session)
                       (shepherd-session-activity-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (force-mode-line-update)))))

(add-hook 'shepherd-turn-hook #'shepherd--after-turn)

(provide 'shepherd)
;;; shepherd.el ends here
