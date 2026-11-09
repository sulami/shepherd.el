;;; shepherd-transcript.el --- Render a session's transcript  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Keywords: tools
;; Package-Requires: ((emacs "29.1"))

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The transcript is a list of blocks on the session; this module projects them
;; into a buffer.  Both halves of that sentence matter:
;;
;; * Blocks are the data.  `shepherd-core' appends chunks to them whether or
;;   not a window shows the session, so closing the view cannot lose output and
;;   reopening it is a rebuild, not a replay from the agent.
;;
;; * The buffer is disposable.  Every marker this module keeps lives on the
;;   block, so a killed buffer becomes a nil marker rather than a dangling
;;   buffer reference, and the next render starts from `point-min'.
;;
;; Rendering is incremental because streaming is: a chunk appends to the block
;; that is open, and only a block that has stopped changing is re-rendered
;; wholesale.  Markdown fontification is in that second category.  Parsing
;; mid-word produces garbage -- a half-received code fence turns the rest of the
;; answer into a literal block -- so the visible text during a turn is plain,
;; and a short idle timer plus the end of the turn are what settle it.
;;
;; Presentation follows Zen, not the default Emacs look: prompts are a tinted
;; block with an accent edge, reasoning is a quiet grey row collapsed to one
;; line, tool calls are a heading with monospace output that stays folded when
;; there is any, and the answer is the only thing rendered as prose.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'shepherd-core)

(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

;;;; Faces

;; These deliberately do not inherit font-lock faces.  Themes disagree wildly
;; about them -- leuven paints font-lock-doc-face green -- so the transcript
;; defines its own, and reasoning stays a quiet grey under any theme.

(defface shepherd-reasoning
  '((((class color) (background light)) :foreground "gray45")
    (((class color) (background dark)) :foreground "gray60")
    (t :inherit shadow))
  "Face for the agent's reasoning, kept out of the foreground colour."
  :group 'shepherd)

(defface shepherd-prompt
  '((((class color) (background light))
     :foreground "gray15" :background "#eef4fb" :extend t :weight bold)
    (((class color) (background dark))
     :foreground "gray95" :background "#2b3a4a" :extend t :weight bold)
    (t :inherit bold :extend t))
  "Face for a prompt the user sent.
Extends to the window edge so the row reads as a block rather than as a
line of especially dark text."
  :group 'shepherd)

(defface shepherd-prompt-edge
  '((((class color) (background light))
     :foreground "#3d7bbf" :background "#3d7bbf" :extend t)
    (((class color) (background dark))
     :foreground "#6ea8e0" :background "#6ea8e0" :extend t)
    (t :inherit bold))
  "Face for the accent edge down a prompt row."
  :group 'shepherd)

(defface shepherd-tool
  '((((class color) (background light)) :foreground "#3d7bbf")
    (((class color) (background dark)) :foreground "#78a9e0")
    (t :inherit font-lock-keyword-face))
  "Face for a tool call heading."
  :group 'shepherd)

(defface shepherd-tool-output
  '((t :family "Monospace"))
  "Face for a tool call's output.
Monospace is the signal that this is program output rather than prose, and
it is also the only face here that a reader can rely on: it does not pick
up the theme's foreground."
  :group 'shepherd)

(defface shepherd-notice
  '((t :inherit shadow))
  "Face for a transcript notice."
  :group 'shepherd)

(defface shepherd-heading
  '((t :inherit bold))
  "Face for a block heading that is not a tool call."
  :group 'shepherd)

(defface shepherd-failure
  '((t :inherit error))
  "Face for a tool call that failed."
  :group 'shepherd)

(declare-function markdown-mode "markdown-mode" ())

(defconst shepherd-transcript-settle-delay 0.25
  "Seconds of quiet after which a streaming block is finalised.
Long enough that a burst of chunks is parsed once, short enough that the
answer looks rendered while it is still being read.")

(defvar-local shepherd--session nil
  "The session struct this transcript buffer displays.")

(defvar-local shepherd--rendering nil
  "Non-nil while this buffer is being rebuilt.
`shepherd-view-refresh' would otherwise re-enter the renderer from the
fontification hooks that the renderer itself runs.")

;;;; Heading and body text

(defun shepherd--block-heading (block)
  "Return BLOCK's heading line without its trailing newline, or nil.
A tool call and a reasoning block get a disclosure glyph only when they
have a body to hide: an arrow that does nothing is worse than no arrow,
because it makes the reader try.  Reasoning adds the first line of its own
text while folded, which is what makes a long chain of thought skimmable."
  (let* ((folded (shepherd-block-folded block))
         (body (string-trim (or (shepherd-block-text block) "")))
         (foldable (not (string-empty-p body)))
         (glyph (if foldable (if folded "▸ " "▾ ") "  ")))
    (pcase (shepherd-block-kind block)
      ('tool
       (let ((failed (equal (shepherd-block-status block) "failed")))
         (concat glyph
                 (propertize (or (shepherd-block-title block) "tool")
                             'face (if failed 'shepherd-failure 'shepherd-tool))
                 (when failed (propertize "  failed" 'face 'shepherd-failure)))))
      ('reasoning
       (concat glyph
               (propertize "Thinking" 'face 'shepherd-reasoning)
               (when folded
                 (let ((preview (shepherd--preview body)))
                   (when preview
                     (propertize (concat "  " preview)
                                 'face 'shepherd-reasoning))))))
      (_ nil))))

(defun shepherd--preview (text)
  "Return the first meaningful line of TEXT, clipped for a heading."
  (when-let* ((line (cl-find-if (lambda (line)
                                  (not (string-empty-p (string-trim line))))
                                (split-string (or text "") "\n")))
              (trimmed (string-trim line)))
    (unless (string-empty-p trimmed)
      (let ((one-line (replace-regexp-in-string "[ \t\n]+" " " trimmed)))
        (if (> (length one-line) 68)
            (concat (substring one-line 0 68) "…")
          one-line)))))

(defun shepherd--markdown (text)
  "Return TEXT with `markdown-mode' fontification, or TEXT unchanged.
Fontification runs in a throwaway buffer because this buffer is not in
`markdown-mode' -- the transcript mixes kinds, and a major mode applies to
the whole buffer.  Only the `face' property is carried over: the parser's
own bookkeeping properties hold references to that temp buffer and mean
nothing here."
  (if (or (not (require 'markdown-mode nil t))
          (string-empty-p text))
      text
    (with-temp-buffer
      (insert text)
      (delay-mode-hooks (markdown-mode))
      (font-lock-ensure)
      (let ((faces nil)
            (pos (point-min))
            (end (point-max)))
        (while (< pos end)
          (let ((face (get-text-property pos 'face))
                (next (next-single-property-change pos 'face nil end)))
            (when face (push (list pos next face) faces))
            (setq pos next)))
        (list (buffer-substring-no-properties (point-min) (point-max))
              (nreverse faces))))))

(defun shepherd--insert-fontified (text)
  "Insert TEXT, applying markdown faces but nothing else.
The face spans come from a temp buffer, so they are converted to zero-based
offsets before being added to this buffer's start: a temp position is 1-based
and adding it directly shifts every span one character to the right, which
in a short answer lands past `point-max'."
  (let* ((result (shepherd--markdown text))
         (start (point)))
    (if (stringp result)
        (insert result)
      (insert (car result))
      (dolist (span (cadr result))
        (put-text-property (+ start (nth 0 span) -1)
                           (+ start (nth 1 span) -1)
                           'face (nth 2 span))))))

(defun shepherd--body-face (block)
  "Face to apply to BLOCK's body as a whole, or nil."
  (pcase (shepherd-block-kind block)
    ('reasoning 'shepherd-reasoning)
    ('tool 'shepherd-tool-output)
    ('notice 'shepherd-notice)
    (_ nil)))

(defun shepherd--tool-folded-p (block)
  "Non-nil when BLOCK's output should be folded.
Any output at all, not merely more than one line: the heading already
states what the call did, and a row that sometimes expands and sometimes
does not makes the transcript's height unpredictable.  Zen settled on the
same rule after trying the height-based one."
  (not (string-empty-p (string-trim (or (shepherd-block-text block) "")))))

;;;; Renderer

(defun shepherd--view-buffer (session)
  "Return SESSION's live transcript buffer, or nil."
  (let ((buffer (shepherd-session-buffer session)))
    (and (buffer-live-p buffer) buffer)))

(defun shepherd--at-end-p ()
  "Non-nil when point is at the end of the accessible buffer."
  (= (point) (point-max)))

(defun shepherd--place-markers (block start end body-start)
  "Record START, END and BODY-START on BLOCK as markers in this buffer.
END is not an inserting-type marker: the next block's separator is inserted
exactly at this position, and an inserting marker would advance past it and
swallow the whole following row.  Appending moves END explicitly instead."
  (setf (shepherd-block-start block) (copy-marker start)
        (shepherd-block-end block) (copy-marker end)
        (shepherd-block-body-start block) (copy-marker body-start)))

(defun shepherd--block-region (block)
  "Return (START . END) for BLOCK in this buffer, or nil when unrendered."
  (when (and (markerp (shepherd-block-start block))
             (markerp (shepherd-block-end block))
             (eq (marker-buffer (shepherd-block-start block)) (current-buffer))
             (eq (marker-buffer (shepherd-block-end block)) (current-buffer)))
    (cons (marker-position (shepherd-block-start block))
          (marker-position (shepherd-block-end block)))))

(defun shepherd--insert-heading (heading)
  "Insert HEADING and return the position where its body starts."
  (insert heading "\n")
  (point))

(defun shepherd--render-block (session block)
  "Render BLOCK into SESSION's view, replacing any earlier rendering.
Everything about a block's appearance is decided here, so a fold toggle, a
tool status change and a finished stream all take the same path."
  (when-let* ((buffer (shepherd--view-buffer session)))
    (with-current-buffer buffer
      ;; No re-entry guard here: this is the primitive the full rebuild
      ;; calls for every block, so guarding it made a rebuild render nothing.
      ;; The guard belongs on the entry points below, which are the ones
      ;; fontification hooks can reach.
      (let* ((inhibit-read-only t)
             (at-end (shepherd--at-end-p))
             (region (shepherd--block-region block)))
          (when region
            (delete-region (car region) (cdr region)))
          (goto-char (or (car region) (point-max)))
          (let ((start (point))
                (text (shepherd-block-text block))
                (kind (shepherd-block-kind block))
                (body-start nil))
            ;; A blank line between rows: a transcript of adjacent blocks is
            ;; hard to scan, and the separator belongs to the block below so
            ;; that deleting a block leaves no gap.
            (unless (= start (point-min)) (insert "\n"))
            (pcase kind
              ('prompt
               (setq body-start (point))
               (shepherd--insert-prompt
                text (eq (shepherd-block-extra block) 'queued)))
              ('notice
               (setq body-start (point))
               (insert (propertize (concat "— " (string-trim text) " —\n")
                                   'face 'shepherd-notice)))
              (_
               (let ((heading (shepherd--block-heading block)))
                 (when heading
                   (setq body-start (shepherd--insert-heading heading)))
                 (unless body-start (setq body-start (point)))
                 (when (and text (not (string-empty-p text)))
                   (shepherd--insert-body block text)))))
            (unless body-start (setq body-start start))
            (shepherd--place-markers block start (point) body-start)
            (shepherd--apply-fold block)
            (when at-end (goto-char (point-max))))))))

(defun shepherd--insert-prompt (text &optional queued)
  "Insert TEXT as a prompt row, marked as QUEUED when it has not been sent.
The accent edge is a character so that it survives copying the text out and
so that a terminal-width window does not need a stretch glyph to draw it."
  (let ((start (point))
        (lines (split-string (or text "") "\n")))
    (dolist (line lines)
      (insert (propertize "▏ " 'face 'shepherd-prompt-edge)
              (propertize line 'face 'shepherd-prompt)
              (if queued (propertize "   [queued]" 'face 'shadow) "")
              "\n"))
    (put-text-property start (point) 'shepherd-prompt-line t)))

(defun shepherd--insert-body (block text)
  "Insert BLOCK's TEXT as its body, rendered according to its kind."
  (let ((start (point))
        (face (shepherd--body-face block)))
    (pcase (shepherd-block-kind block)
      ('answer (shepherd--insert-fontified text))
      (_ (insert text)))
    (when face (put-text-property start (point) 'face face))
    (unless (eq (char-before (point)) ?\n) (insert "\n"))))

(defun shepherd--apply-fold (block)
  "Apply BLOCK's fold state to its rendered body."
  (let ((region (shepherd--block-region block)))
    (when region
      (let* ((inhibit-read-only t)
             (body-start (marker-position (shepherd-block-body-start block)))
             (end (cdr region)))
        (when (and body-start (< body-start end))
          (remove-text-properties body-start end '(invisible nil))
          (when (shepherd-block-folded block)
            (put-text-property body-start end 'invisible 'shepherd-fold)))))))

(defun shepherd-view-block-added (session block)
  "Display BLOCK, which SESSION just created."
  (shepherd--render-block session block))

(defun shepherd-view-block-appended (session block)
  "Show BLOCK's newly appended text.
Appending is the hot path during a turn, so it inserts the delta rather
than re-rendering the block: a paragraph is worth a few hundred chunks, and
re-rendering all of them per chunk would parse the same text hundreds of
times."
  (when-let* ((buffer (shepherd--view-buffer session)))
    (with-current-buffer buffer
      (let ((region (shepherd--block-region block)))
        (if (not region)
            (shepherd--render-block session block)
          (let ((inhibit-read-only t)
                (at-end (shepherd--at-end-p))
                (marker (shepherd-block-end block))
                (text (shepherd-block-text block))
                (rendered (or (shepherd-block-rendered-text block) "")))
            ;; The delta is what has not been inserted yet.  Comparing the
            ;; whole text against what was rendered is cheap -- both are
            ;; strings the block already holds -- and it cannot drift the way
            ;; counting chunks can.
            (when (and (> (length text) (length rendered))
                       (string-prefix-p rendered text))
              (let ((start (marker-position marker)))
                (save-excursion
                  (goto-char marker)
                  (insert (substring text (length rendered)))
                  (set-marker marker (point)))
                (when-let* ((face (shepherd--body-face block)))
                  (put-text-property start (marker-position marker) 'face face))
                (when (shepherd-block-folded block)
                  (put-text-property start (marker-position marker)
                                     'invisible 'shepherd-fold))))
            (setf (shepherd-block-rendered-text block) text)
            (when at-end (goto-char (point-max)))
            (shepherd--schedule-settle session block)))))))

(defun shepherd--schedule-settle (session block)
  "Finalise BLOCK once SESSION's stream has been quiet for a moment.
The timer carries BLOCK rather than looking it up when it fires: a new
block can open in between, and finalising whatever is newest would then
fontify the wrong row."
  (when (timerp (shepherd-session-settle-timer session))
    (cancel-timer (shepherd-session-settle-timer session)))
  (setf (shepherd-session-settle-timer session)
        (run-with-idle-timer
         shepherd-transcript-settle-delay nil
         (lambda ()
           (setf (shepherd-session-settle-timer session) nil)
           (shepherd-view-block-finished session block)))))

(defun shepherd-view-block-finished (session block)
  "Finalise BLOCK: render its body as markdown, and decide its first fold.
Runs when the block stopped growing -- on the idle timer during a turn, and
when the block closes -- because parsing half a code fence or half a word
produces garbage that would then be baked into the view.

The render always happens; SETTLED gates only the fold decision, which must
happen exactly once so a reader who unfolded a long tool output does not
have it folded again.  Gating the render on it would ship every answer
half-rendered: the idle timer fires mid-turn, chunks keep arriving, and the
end-of-turn call would then skip the parser."
  (when block
    (unless (shepherd-block-settled block)
      (setf (shepherd-block-settled block) t)
      (when (and (eq (shepherd-block-kind block) 'tool)
                 (shepherd--tool-folded-p block))
        (setf (shepherd-block-folded block) t)))
    (shepherd-view-refresh session block)))

;;;; Fold state

(defun shepherd-block-at (pos)
  "Return the block containing POS in the current buffer, or nil."
  (let ((session shepherd--session))
    (when session
      (cl-find-if (lambda (block)
                    (when-let* ((region (shepherd--block-region block)))
                      (and (<= (car region) pos) (<= pos (cdr region)))))
                  (shepherd-session-blocks session)))))

(defun shepherd--set-folded (session block folded)
  "Set BLOCK's fold state to FOLDED and apply it in SESSION's view."
  (setf (shepherd-block-folded block) folded)
  (when-let* ((buffer (shepherd--view-buffer session)))
    (with-current-buffer buffer
      (when (eq (current-buffer) (shepherd--view-buffer session))
        ;; The heading states the folded state, so it is re-rendered rather
        ;; than only the body being hidden.
        (shepherd--render-block session block)))))

;;;; Navigation

(defun shepherd--prompt-positions ()
  "Return the start position of every prompt row in the buffer.
Collected explicitly rather than with `text-property-search-*': those
search by property *value* and skip or include the region at point
depending on a flag, and the flag reads like its opposite."
  (let ((pos (point-min))
        (limit (point-max))
        out)
    (while (setq pos (text-property-not-all pos limit 'shepherd-prompt-line nil))
      (push pos out)
      (setq pos (next-single-property-change pos 'shepherd-prompt-line nil limit)))
    (nreverse out)))

(defun shepherd-next-prompt ()
  "Move to the next prompt row in the transcript."
  (interactive)
  (let ((next (cl-find-if (lambda (pos) (> pos (point)))
                          (shepherd--prompt-positions))))
    (if next (goto-char next) (user-error "No next prompt"))))

(defun shepherd-previous-prompt ()
  "Move to the previous prompt row in the transcript."
  (interactive)
  (let ((previous (car (last (cl-remove-if-not (lambda (pos) (< pos (point)))
                                               (shepherd--prompt-positions))))))
    (if previous (goto-char previous) (user-error "No previous prompt"))))


;;;; Full render

(defun shepherd-transcript-render (session)
  "Rebuild SESSION's transcript buffer from its blocks.
A full rewrite is the only renderer that cannot disagree with the model:
every marker is reset here, so a view that existed before a structural
change -- a block dropped, a plan rewritten -- cannot keep stale positions."
  (when-let* ((buffer (shepherd--view-buffer session)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (shepherd--rendering t)
            (at-end (or (= (point-max) (point-min)) (shepherd--at-end-p))))
        (dolist (block (shepherd-session-blocks session))
          (setf (shepherd-block-start block) nil
                (shepherd-block-end block) nil
                (shepherd-block-body-start block) nil
                (shepherd-block-rendered-text block) nil))
        (erase-buffer)
        ;; Blocks are newest first; a transcript reads oldest first.
        (dolist (block (reverse (shepherd-session-blocks session)))
          (shepherd--render-block session block))
        (when (or at-end (bobp)) (goto-char (point-max)))))))

;;;; Refresh entry points

(defun shepherd-view-refresh (session &optional block)
  "Re-render BLOCK, or SESSION's newest block, in SESSION's view.
This is the path for a change that is not an append: a tool call's output
being replaced, a fold toggling, a plan being rewritten.  Streaming appends
go through `shepherd-view-block-appended' instead, which is far cheaper."
  (shepherd--render-block session (or block (car (shepherd-session-blocks session)))))

(defun shepherd-view-rebuild (session)
  "Rebuild SESSION's whole view from its blocks.
For structural changes -- a block removed, or one inserted below the stream
rather than at the end -- where per-block rendering would leave gaps."
  (shepherd-transcript-render session))

(provide 'shepherd-transcript)
;;; shepherd-transcript.el ends here
