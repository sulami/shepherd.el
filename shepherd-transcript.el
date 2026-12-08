;;; shepherd-transcript.el --- Render a session's transcript  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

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
;; * The buffer is disposable.  Its marker, fold and rendered-text caches are
;;   buffer-local, so conversation and activity views can project the same
;;   model independently, and killing either view cannot lose session data.
;;
;; Rendering is incremental because streaming is: a chunk appends to the block
;; that is open, and only a block that has stopped changing is re-rendered
;; wholesale.  Markdown fontification is in that second category.  Parsing
;; mid-word produces garbage -- a half-received code fence turns the rest of the
;; answer into a literal block -- so the visible text during a turn is plain,
;; and a short idle timer plus the end of the turn are what settle it.
;;
;; Conversation views keep prompts and answers in the foreground.  A compact
;; activity button opens a separate view of one turn's chronological reasoning,
;; tools and plan.  Only tool bodies are folded by default in that detail view.

;;; Code:

(require 'cl-lib)
(require 'gv)
(require 'subr-x)
(require 'shepherd-core)
(require 'shepherd-link)
(require 'shepherd-image)
(require 'shepherd-diff)
(require 'shepherd-table)
(require 'markdown-mode)

(declare-function shepherd-activity-open "shepherd" (session prompt &optional display))
(declare-function shepherd-plan-entries "shepherd-plan" (session))
(declare-function shepherd-plan-current "shepherd-plan" (session))
(declare-function shepherd-plan-summary "shepherd-plan" (session))

(defgroup shepherd nil
  "Run and observe ACP agent sessions from Emacs."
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
     :foreground "#3d7bbf" :inherit shepherd-prompt)
    (((class color) (background dark))
     :foreground "#6ea8e0" :inherit shepherd-prompt)
    (t :inherit shepherd-prompt))
  "Face for the rail down the left edge of a prompt row.
It inherits `shepherd-prompt' so the rail sits on the prompt's tint rather
than on a background of its own: a background here fills the whole
character cell, which hides the glyph and turns the row into a solid
square.  Only the glyph is inked."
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

(defconst shepherd-transcript-settle-delay 0.25
  "Seconds of quiet after which a streaming block is finalised.
Long enough that a burst of chunks is parsed once, short enough that the
answer looks rendered while it is still being read.")

(defconst shepherd-transcript-prompt-indent 2
  "Cells of tinted space between a prompt's rail and its text.
The gap is drawn from the prompt's own background rather than from the
rail's cell, which is what keeps the glyph visible.")

(defconst shepherd-transcript-prompt-rail "▏"
  "Glyph down the left edge of a prompt row.
A character rather than a stretch glyph, so it survives copying the text
out and needs no pixel arithmetic in a terminal.  It is one ninth of a
cell wide in a monospaced font, so it reads as a rail instead of a block,
and its ink spans the full line box, so consecutive lines join into one
unbroken rail.")

(defconst shepherd-transcript-divider-width 48
  "Width of the rule drawn above the plan.
Fixed rather than window-wide: a rule that changed width with the frame
would have to be redrawn on every resize, and the transcript is a log of
what happened rather than a layout.")

(defvar-local shepherd--session nil
  "The session struct this transcript buffer displays.")

(defvar-local shepherd--rendering nil
  "Non-nil while this buffer is being rebuilt.
`shepherd-view-refresh' would otherwise re-enter the renderer from the
fontification hooks that the renderer itself runs.")

(defvar-local shepherd--table-layout-width nil
  "Effective width of this buffer's last complete visible table layout.
Kept unchanged while visible blocks render until deferred reflow runs, so
resize hooks cannot discard the width change they are about to handle.
Hidden table rendering invalidates it so redisplay reflows every table.")

(defvar-local shepherd--view-kind 'conversation
  "Projection shown by this buffer: `conversation' or `activity'.")

(defvar-local shepherd--activity-turn nil
  "Real prompt selected by this activity buffer, independent of the live turn.")

(cl-defstruct (shepherd-block-view (:constructor shepherd-block-view--create))
  "Disposable rendering state of one block in one buffer."
  start end body-start rendered-text fold-overlay)

(defvar-local shepherd--block-views nil
  "Eq hash from model blocks to this buffer's disposable rendering state.")

(defun shepherd--block-view (block &optional create)
  "Return BLOCK's state in this buffer, creating it when CREATE is non-nil."
  (when (and create (not shepherd--block-views))
    (setq shepherd--block-views (make-hash-table :test #'eq)))
  (or (and shepherd--block-views (gethash block shepherd--block-views))
      (when create
        (let ((view (shepherd-block-view--create)))
          (puthash block view shepherd--block-views)
          view))))

(defun shepherd--view-start (block)
  "Return BLOCK's start marker in the current view."
  (when-let* ((view (shepherd--block-view block)))
    (shepherd-block-view-start view)))
(gv-define-setter shepherd--view-start (value block)
  `(setf (shepherd-block-view-start (shepherd--block-view ,block t)) ,value))

(defun shepherd--view-end (block)
  "Return BLOCK's end marker in the current view."
  (when-let* ((view (shepherd--block-view block)))
    (shepherd-block-view-end view)))
(gv-define-setter shepherd--view-end (value block)
  `(setf (shepherd-block-view-end (shepherd--block-view ,block t)) ,value))

(defun shepherd--view-body-start (block)
  "Return BLOCK's body marker in the current view."
  (when-let* ((view (shepherd--block-view block)))
    (shepherd-block-view-body-start view)))
(gv-define-setter shepherd--view-body-start (value block)
  `(setf (shepherd-block-view-body-start (shepherd--block-view ,block t)) ,value))

(defun shepherd--view-rendered-text (block)
  "Return the source last projected for BLOCK in the current view."
  (when-let* ((view (shepherd--block-view block)))
    (shepherd-block-view-rendered-text view)))
(gv-define-setter shepherd--view-rendered-text (value block)
  `(setf (shepherd-block-view-rendered-text (shepherd--block-view ,block t)) ,value))

(defun shepherd--view-fold-overlay (block)
  "Return BLOCK's fold overlay in the current view."
  (when-let* ((view (shepherd--block-view block)))
    (shepherd-block-view-fold-overlay view)))
(gv-define-setter shepherd--view-fold-overlay (value block)
  `(setf (shepherd-block-view-fold-overlay (shepherd--block-view ,block t)) ,value))

;;;; Heading and body text

(defconst shepherd--tool-language-modes
  '((("python" "py") python-mode python-ts-mode)
    (("javascript" "js") js-mode js-ts-mode javascript-mode)
    (("typescript" "ts") typescript-mode typescript-ts-mode)
    (("ruby" "rb") ruby-mode ruby-ts-mode)
    (("rust" "rs") rust-mode rust-ts-mode)
    (("elisp" "el" "emacs-lisp") emacs-lisp-mode)
    (("bash" "sh" "shell" "zsh") sh-mode bash-ts-mode))
  "Recognized tool languages and their allowed major modes.
Titles are untrusted: resolving arbitrary TAG-mode names can toggle minor modes.")

(defun shepherd--tool-code-mode (language)
  "Return an installed, allowed major mode for LANGUAGE, or nil."
  (when-let* ((entry (cl-find-if (lambda (entry)
                                 (member (downcase language) (car entry)))
                               shepherd--tool-language-modes)))
    (let ((mode (markdown-get-lang-mode (caar entry))))
      (cond
       ((memq mode (cdr entry)) mode)
       ((fboundp (cadr entry)) (cadr entry))))))

(defun shepherd--code-face-spans (text mode)
  "Return zero-based face spans for TEXT fontified with language MODE.
The disposable buffer runs no mode hooks and does not visit a file."
  (with-temp-buffer
    (insert text)
    (delay-mode-hooks (funcall mode))
    (font-lock-ensure)
    (let ((pos (point-min)) spans)
      (while (< pos (point-max))
        (let ((face (get-text-property pos 'face))
              (next (next-single-property-change pos 'face nil (point-max))))
          (when face
            (push (list (1- pos) (1- next) face) spans))
          (setq pos next)))
      (nreverse spans))))

(defun shepherd--tool-code-spans (title)
  "Return zero-based face spans for language-tagged code cells in TITLE.
Only installed language modes are used; code and captions stay literal."
  (let ((tag "^\\[\\([[:alnum:]_+-]+\\|?\\)\\][^\n]*\n")
        (cursor 0)
        spans)
    (when (eq (string-match-p tag title) 0)
      (while (string-match tag title cursor)
        (let* ((language (match-string 1 title))
               (start (match-end 0))
               (end (if (string-match tag title start)
                        (match-beginning 0)
                      (length title)))
               (mode (shepherd--tool-code-mode language)))
          (setq cursor end)
          (when (and mode (< start end))
            (push (list start end 'shepherd-tool-output) spans)
            (dolist (span (shepherd--code-face-spans (substring title start end) mode))
              (push (list (+ start (nth 0 span)) (+ start (nth 1 span)) (nth 2 span))
                    spans))))))
    (nreverse spans)))

(defun shepherd--tool-title (block failed)
  "Return BLOCK's styled title, preserving FAILED heading colour.
Execute code uses cached language faces above the heading's base face."
  (let* ((title (or (shepherd-block-title block) "tool"))
         (styled (propertize title 'face (if failed 'shepherd-failure 'shepherd-tool))))
    (when (equal (plist-get (shepherd-block-extra block) :kind) "execute")
      (let ((cache (plist-get (shepherd-block-extra block) :code-spans)))
        (unless (equal (car cache) title)
          (setq cache (cons title (shepherd--tool-code-spans title)))
          (setf (shepherd-block-extra block)
                (plist-put (shepherd-block-extra block) :code-spans cache)))
        (dolist (span (cdr cache))
          ;; Prepend: syntax colours must outrank the tool heading's blue.
          (add-face-text-property (nth 0 span) (nth 1 span) (nth 2 span) nil styled))))
    styled))

(defun shepherd--read-code-mode (path)
  "Infer an allowed language mode from PATH without visiting the file.
Classify `auto-mode-alist' entries, including tree-sitter selector wrappers,
but never call those selectors or arbitrary file-associated functions."
  (let* ((selected (assoc-default (file-name-sans-versions path)
                                  auto-mode-alist #'string-match))
         (mode (if (consp selected) (car selected) selected))
         (entry (and mode
                     (cl-find-if
                      (lambda (entry)
                        (cl-some (lambda (candidate)
                                   (or (eq mode candidate)
                                       (eq mode (intern-soft
                                                 (concat (symbol-name candidate) "-maybe")))))
                                 (cdr entry)))
                      shepherd--tool-language-modes))))
    (when entry (shepherd--tool-code-mode (caar entry)))))

(defun shepherd--read-row-spans (rows mode)
  "Fontify ROWS with MODE and map faces back to their source offsets.
Each row is (SOURCE-OFFSET CODE); read annotations are not part of CODE."
  (let ((faces (shepherd--code-face-spans (mapconcat #'cadr rows "\n") mode))
        (offset 0)
        spans)
    (dolist (row rows)
      (let ((end (+ offset (length (cadr row)))))
        (while (and faces (<= (nth 1 (car faces)) offset))
          (setq faces (cdr faces)))
        (let ((remaining faces))
          (while (and remaining (< (nth 0 (car remaining)) end))
            (pcase-let* ((`(,begin ,finish ,face) (car remaining))
                         (from (max offset begin))
                         (to (min end finish)))
              (when (< from to)
                (push (list (+ (car row) (- from offset))
                            (+ (car row) (- to offset)) face)
                      spans)))
            (setq remaining (cdr remaining))))
        (setq offset (1+ end))))
    (nreverse spans)))

(defun shepherd--read-section-spans (text start end mode numbered)
  "Fontify TEXT's file section START..END with MODE, excluding annotations.
NUMBERED means only labeled source rows are code.  Gaps reset syntax state
so an incomplete string in one excerpt cannot colour a later excerpt."
  (let ((row-pattern "^\\([0-9]+\\)\\(?:-\\([0-9]+\\)\\)?[:|]")
        (notice-pattern
         "\\`\\(?:…\\|\\[\\(?:Showing lines\\|[0-9]+ more lines\\|Range \\|Path \\|…\\)\\|Line [0-9]+ is beyond end of file\\|Note: interpreted as \\)")
        (cursor start)
        previous rows groups)
    (setq numbered (or numbered
                       (let ((match (string-match row-pattern text start)))
                         (and match (< match end)))))
    (cl-labels ((flush ()
                  (when rows
                    (push (shepherd--read-row-spans (nreverse rows) mode) groups)
                    (setq rows nil))))
      (while (< cursor end)
        (let ((line-end (min end (or (string-match "\n" text cursor) end))))
          (if numbered
              (if (eq (string-match row-pattern text cursor) cursor)
                  (let* ((number (string-to-number (match-string 1 text)))
                         (last (if (match-string 2 text)
                                   (string-to-number (match-string 2 text))
                                 number))
                         (code-start (match-end 0)))
                    (when (and previous (/= number (1+ previous))) (flush))
                    (push (list code-start (substring text code-start line-end)) rows)
                    (setq previous last))
                (flush)
                (setq previous nil))
            (let ((line (substring text cursor line-end)))
              (if (string-match-p notice-pattern line)
                  (flush)
                (push (list cursor line) rows))))
          (setq cursor (1+ line-end))))
      (flush))
    (apply #'nconc (nreverse groups))))

(defun shepherd--read-code-spans (text paths)
  "Return face spans for files in read TEXT, using reported PATHS as fallback.
Hashline headers identify each file in multi-path results.  Headerless raw
or line-numbered output requires one unambiguous reported file."
  (let ((header "^\\[\\(.+\\)#[[:xdigit:]]\\{4\\}\\][ \t]*$")
        (cursor 0)
        sections groups)
    (while (string-match header text cursor)
      (let* ((path (match-string 1 text))
             (start (min (length text) (1+ (match-end 0))))
             (end (if (string-match header text start)
                      (match-beginning 0)
                    (length text))))
        (push (list path start end t) sections)
        (setq cursor end)))
    (unless sections
      (when (= (length paths) 1)
        (setq sections (list (list (car paths) 0 (length text) nil)))))
    (dolist (section (nreverse sections))
      (pcase-let ((`(,path ,start ,end ,numbered) section))
        (when-let* ((mode (shepherd--read-code-mode path)))
          (push (shepherd--read-section-spans text start end mode numbered) groups))))
    (apply #'nconc (nreverse groups))))

(defun shepherd--insert-tool-text (block text)
  "Insert literal tool TEXT, applying cached read-code faces for BLOCK."
  (let ((start (point)))
    (insert text)
    (when (and (equal (plist-get (shepherd-block-extra block) :kind) "read")
               (not (equal (shepherd-block-status block) "failed")))
      (let* ((key (list text (plist-get (shepherd-block-extra block) :locations)))
             (cache (plist-get (shepherd-block-extra block) :read-spans)))
        (unless (equal (car cache) key)
          (setq cache (cons key (shepherd--read-code-spans text (cadr key))))
          (setf (shepherd-block-extra block)
                (plist-put (shepherd-block-extra block) :read-spans cache)))
        (dolist (span (cdr cache))
          (add-face-text-property (+ start (nth 0 span)) (+ start (nth 1 span))
                                  (nth 2 span)))))))

(defun shepherd--block-heading (block)
  "Return BLOCK's detail heading without its trailing newline, or nil.
Tools and reasoning get disclosure glyphs only when they have a body.
Folded reasoning includes a preview; unfolded reasoning shows its full body."
  (let* ((kind (shepherd-block-kind block))
         (folded (shepherd-block-folded block))
         (body (unless (eq kind 'tool) (string-trim (shepherd-block-text block))))
         (foldable (if (eq kind 'tool)
                       (shepherd--tool-has-body-p block)
                     (or (not (string-empty-p body))
                         (cl-some #'shepherd-image-p (shepherd-block-contents block)))))
         (glyph (if foldable (if folded "▸ " "▾ ") "  ")))
    (pcase kind
      ('tool
       (let ((failed (equal (shepherd-block-status block) "failed")))
         (concat glyph
                 (shepherd--tool-title block failed)
                 (when failed (propertize "  failed" 'face 'shepherd-failure)))))
      ('reasoning
       (concat glyph
               (propertize "Thinking" 'face 'shepherd-reasoning)
               (when folded
                 (let ((preview (shepherd--preview body)))
                   (when preview
                     (propertize (concat "  " preview)
                                 'face 'shepherd-reasoning))))))
      ('image
       (concat glyph (propertize (or (shepherd-block-title block) "Image")
                                'face 'shepherd-heading)))
      ('plan
       ;; Separate the checklist from preceding execution output.
       (concat (propertize (make-string shepherd-transcript-divider-width ?─)
                           'face 'shadow)
               "\n"
               (propertize (or (shepherd-block-title block) "Plan")
                           'face 'shepherd-heading)))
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

(defun shepherd--markdown-mode ()
  "Turn the current temp buffer into the markdown dialect the transcript uses.
`markdown-mode' plus a rebind of `markdown-table-at-point-p-function' to
`gfm--table-at-point-p', because agents write tables without the outer
pipes (`a | b' over `---|---') and plain `markdown-mode' does not
fontify those as tables.  Visible-cell layout subsequently recognizes safe
rectangular tables itself, including spaced unpiped delimiter rows.

The rebind is chosen over entering `gfm-mode' itself, which would be the
obvious way to get it.  That mode's body sets `markdown-link-space-sub-char'
and `markdown-wiki-link-search-subdirectories' with plain `setq' rather than
`setq-local', so instantiating it here -- in a temp buffer, on every
settled answer -- would silently change the user's own markdown buffers for
the rest of the session.  It also runs a fenced-block language scan and
changes `paragraph-separate', neither of which is wanted for a read-only
render.  Everything the transcript needs is this one buffer-local binding.

`delay-mode-hooks' keeps user mode hooks out of this disposable rendering
buffer."
  (delay-mode-hooks (markdown-mode))
  (setq-local markdown-table-at-point-p-function #'gfm--table-at-point-p))

(defun shepherd--markdown-targets ()
  "Extract primitive link and image targets from the fontified buffer.
Use Markdown's own balanced-link matching and reference definitions.  No
keymaps, match data or closures from this disposable buffer escape."
  (let ((end (point-max))
        (anchors (shepherd-link--heading-anchors))
        targets)
    (dolist (reference '(nil t))
      (goto-char (point-min))
      ;; The native matcher assumes a font-lock caller checks its limit.
      ;; At EOF it otherwise reuses the preceding link's match data.
      (while (and (< (point) end)
                  (markdown-match-generic-links end reference))
        (let* ((image (and (match-beginning 1) t))
               (begin (match-beginning (if image 0 3)))
               (finish (match-end (if image 0 3)))
               (alt (match-string-no-properties 3))
               (destination (string-trim (match-string-no-properties 6)))
               (target (if reference
                           (car (markdown-reference-definition
                                 (if (string-empty-p destination)
                                     alt destination)))
                         destination)))
          (when (and target (not (string-empty-p target)) (< begin finish))
            ;; Angle-delimited destinations are Markdown syntax, not a
            ;; part of the URI.  Preserve all percent-encoding otherwise.
            (when (and (string-prefix-p "<" target)
                       (string-suffix-p ">" target))
              (setq target (substring target 1 -1)))
            (let ((entry (list :start begin :end finish :target target
                               :image image :alt alt)))
              (when (string-prefix-p "#" target)
                (let ((anchor (cdr (assoc (shepherd-link--fragment target)
                                          anchors))))
                  (when anchor (setq entry (plist-put entry :anchor anchor)))))
              (push entry targets))))))
    (goto-char (point-min))
    (while (and (< (point) end) (markdown-match-angle-uris end))
      (let ((begin (match-beginning 2))
            (finish (match-end 2))
            (target (match-string-no-properties 2)))
        ;; An angle-delimited destination inside a link/image must not
        ;; produce a second, concealed button.
        (unless (or (get-text-property begin 'composition)
                    (markdown-inline-code-at-point-p begin)
                    (eq (get-text-property begin 'invisible) 'markdown-markup))
          (push (list :start begin :end finish :target target
                      :image nil :alt nil)
                targets))))
    (sort targets (lambda (a b) (< (plist-get a :start) (plist-get b :start))))))
(defvar shepherd--render-buffer nil
  "Transcript buffer whose windows constrain disposable Markdown rendering.")

(defvar shepherd--render-prefix-width 0
  "Columns reserved for an answer's inherited transcript line prefix.")


(defun shepherd--markdown (text)
  "Return rendered TEXT, fontification SPANS, TARGETS and table descriptors.
Fontify the original Markdown before laying out visible table cells.  Safe
display properties conceal syntax independently of transcript folds; source
descriptors preserve raw copying and positions across wrapped cells.
SPANS use 1-based positions, as do remapped link/image TARGETS."
  (if (string-empty-p text)
      text
    (with-temp-buffer
      (insert text)
      (shepherd--markdown-mode)
      (setq-local markdown-hide-markup t
                  markdown-hide-urls t)
      (font-lock-ensure)
      (let* ((layout (shepherd-table-layout
                      (shepherd--markdown-targets)
                      (max 1 (- (shepherd-table-effective-width shepherd--render-buffer)
                                shepherd--render-prefix-width))
                      shepherd--render-prefix-width shepherd--render-buffer))
             (spans nil)
             (pos (point-min))
             (end (point-max)))
        (while (< pos end)
          (let* ((face (get-text-property pos 'face))
                 (native-display (get-text-property pos 'display))
                 (display
                  (cond
                   ((eq (get-text-property pos 'invisible) 'markdown-markup) "")
                   ;; Native URL hiding uses composition rather than display.
                   ;; Keep it concealed without copying parser internals or
                   ;; letting the bare-URL pass buttonize the destination.
                   ((get-text-property pos 'composition) "")
                   ;; Strings render headings, quote edges and rules; spaces
                   ;; align table cells after their markup has been hidden.
                   ;; Do not carry image or margin display objects across.
                   ((or (stringp native-display)
                        (and (consp native-display)
                             (eq (car native-display) 'space)))
                    native-display)))
                 (next (min (next-single-property-change pos 'face nil end)
                            (next-single-property-change pos 'invisible nil end)
                            (next-single-property-change pos 'display nil end)
                            (next-single-property-change pos 'composition nil end))))
            (when (or face display)
              (push (list pos next face display) spans))
            (setq pos next)))
        (list (shepherd-table--safe-string (point-min) (point-max))
              (nreverse spans)
              (car layout)
              (cadr layout))))))

(defun shepherd--insert-fontified (text session block)
  "Insert Markdown TEXT for SESSION and BLOCK, with links and images.
Display properties are independent of `shepherd-fold' invisibility, so
unfolding cannot reveal delimiters or disturb table alignment.  Parser
offsets become live transcript positions and heading markers."
  (let* ((shepherd--render-buffer (current-buffer))
         (shepherd--render-prefix-width 0)
         (result (shepherd--markdown text))
         (start (point)))
    (if (stringp result)
        (insert result)
      (insert (car result))
      (shepherd-table-install start (nth 3 result))
      ;; Hidden layouts use the configured cap, not the last visible width.
      ;; Invalidate that baseline so showing the same window reflows them;
      ;; visible block renders must leave a pending resize baseline intact.
      (when (and (nth 3 result)
                 (not (get-buffer-window-list (current-buffer) nil t)))
        (setq shepherd--table-layout-width nil))
      (dolist (span (cadr result))
        (let ((from (+ start (nth 0 span) -1))
              (to (+ start (nth 1 span) -1)))
          (when (nth 2 span)
            (put-text-property from to 'face (nth 2 span)))
          (when (nth 3 span)
            ;; Neither delimiters nor cell alignment may leak into a
            ;; subsequently inserted chunk or the body's final newline.
            (add-text-properties from to
                                 `(display ,(nth 3 span)
                                   rear-nonsticky t)))))
      (dolist (entry (nth 2 result))
        (let ((from (+ start (plist-get entry :start) -1))
              (to (+ start (plist-get entry :end) -1))
              (target (plist-get entry :target)))
          (if (plist-get entry :image)
              (shepherd-image-apply-reference
               session block from to target (plist-get entry :alt)
               (get-text-property from 'shepherd-table-cell-width))
            (shepherd-link-button
             from to target (shepherd-session-cwd session)
             (when-let* ((anchor (plist-get entry :anchor)))
               (copy-marker (+ start anchor -1))))))))))

(defun shepherd--body-face (block)
  "Face to apply to BLOCK's body as a whole, or nil."
  (pcase (shepherd-block-kind block)
    ('reasoning 'shepherd-reasoning)
    ('tool 'shepherd-tool-output)
    ('notice 'shepherd-notice)
    (_ nil)))

(defun shepherd--tool-has-body-p (block)
  "Non-nil when BLOCK has text or images to disclose."
  (or (not (string-empty-p (shepherd-block-text block)))
      (cl-some #'shepherd-image-p (shepherd-block-contents block))))

;;;; Renderer

(defun shepherd--view-buffer (session)
  "Return SESSION's live conversation buffer, or nil."
  (let ((buffer (shepherd-session-buffer session)))
    (and (buffer-live-p buffer) buffer)))

(defun shepherd--view-buffers (session)
  "Return SESSION's live conversation and activity buffers."
  (cl-remove-if-not #'buffer-live-p
                    (list (shepherd-session-buffer session)
                          (shepherd-session-activity-buffer session))))

(defun shepherd--block-visible-p (block)
  "Non-nil when BLOCK belongs in the current projection."
  (and block
       (if (eq shepherd--view-kind 'activity)
           (or (eq block shepherd--activity-turn)
               (and shepherd--activity-turn
                    (eq (shepherd-block-turn block) shepherd--activity-turn)
                    (or (memq (shepherd-block-kind block) '(reasoning tool plan))
                        (and (eq (shepherd-block-kind block) 'image)
                             (shepherd-block-parent block)))))
         (and (not (shepherd-block-parent block))
              (memq (shepherd-block-kind block) '(prompt activity answer image notice plan question))))))

(defun shepherd--view-blocks (session)
  "Return this view's blocks in reading order, including queued echoes last."
  (if (eq shepherd--view-kind 'activity)
      (when shepherd--activity-turn
        (cons shepherd--activity-turn
              (when-let* ((activity (shepherd-block-activity shepherd--activity-turn)))
                (reverse (shepherd-block-children activity)))))
    (let (blocks queued)
      (dolist (block (reverse (shepherd-session-blocks session)))
        (cond
         ((eq (shepherd-block-extra block) 'queued) (push block queued))
         ((and (shepherd--block-visible-p block)
               (not (eq (shepherd-block-kind block) 'activity)))
          (push block blocks)
          (when-let* ((activity (shepherd-block-activity block)))
            (push activity blocks)))))
      (append (nreverse blocks) (nreverse queued)))))

(defun shepherd--activity-summary (session activity)
  "Derive ACTIVITY's compact status from SESSION and its model children."
  (let* ((turn (shepherd-block-turn activity))
         (active (eq turn (shepherd-session-turn-prompt session)))
         (entries (and active (eq (shepherd-session-status session) 'busy)
                       (not (equal (shepherd-block-status activity) "failed"))
                       (shepherd-plan-entries session)))
         (step (and entries (shepherd-plan-current session)))
         (tools (cl-remove-if-not
                 (lambda (block) (eq (shepherd-block-kind block) 'tool))
                 (shepherd-block-children activity)))
         (failed (cl-remove-if-not
                  (lambda (block) (equal (shepherd-block-status block) "failed")) tools))
         (latest (and active
                      (cl-find-if
                       (lambda (block)
                         (and (eq (shepherd-block-turn block) turn)
                              (not (memq (shepherd-block-kind block) '(prompt activity notice)))
                              (shepherd-block-open block)))
                       (shepherd-session-blocks session))))
         (pending (and active (shepherd-session-permission session)))
         (status (cond
                  (pending (format "Approval needed: %s" (or (shepherd--preview pending) "a tool")))
                  ((and active (shepherd-session-cancelling session)) "Stopping")
                  ((and active (shepherd-session-questions session)) "Waiting for input")
                  ((equal (shepherd-block-status activity) "failed") "Failed")
                  ((and active (eq (shepherd-session-status session) 'busy))
                   (pcase (and latest (shepherd-block-kind latest))
                     ('reasoning "Thinking")
                     ('tool (or (shepherd--preview (shepherd-block-title latest)) "Working"))
                     (_ "Working")))
                  (t "Complete"))))
    (concat (propertize "Activity" 'face 'shepherd-heading)
            " · " (propertize status 'face (cond (pending 'warning)
                                                 ((equal status "Failed") 'shepherd-failure)
                                                 (t 'shadow)))
            (when entries
              (concat " · "
                      (propertize
                       (if step
                           (concat (format "Step %d/%d" (1+ (car step)) (length entries))
                                   (when-let* ((preview (shepherd--preview (plist-get (cdr step) :content))))
                                     (concat ": " preview)))
                         (shepherd-plan-summary session))
                       'face 'shadow 'shepherd-plan-step t)))
            (when tools (format " · %d tool%s" (length tools) (if (= (length tools) 1) "" "s")))
            (when failed
              (propertize (format " · %d failed: %s" (length failed)
                                  (or (shepherd--preview (shepherd-block-title (car failed))) "tool"))
                          'face 'shepherd-failure)))))

(defun shepherd--block-insertion-position (session block)
  "Return where an unrendered BLOCK belongs in this projection of SESSION."
  (or (cl-loop for next in (cdr (memq block (shepherd--view-blocks session)))
               for region = (shepherd--block-region next)
               when region return (car region))
      (point-max)))

(defun shepherd--tail-position ()
  "Return the position at the end of this view's last line of text.
`point-max' is the empty line after the final newline, where a block
cursor draws beneath the last row.  Under a prompt's rail that reads as
the rail continuing one line, which is why the reader follows the end of
the text instead: the newline itself."
  (if (and (> (point-max) (point-min))
           (eq (char-before (point-max)) ?\n))
      (1- (point-max))
    (point-max)))

(defun shepherd--at-end-p ()
  "Non-nil when point is at the end of this view's text.
Includes `point-max', the empty line past it, so a reader parked there by
`end-of-buffer' still counts as following."
  (>= (point) (shepherd--tail-position)))

(defun shepherd--following-output-p ()
  "Non-nil only when the reader is at this view's output tail."
  (shepherd--at-end-p))

(defun shepherd--table-position-anchor (position blocks)
  "Capture POSITION relative to source in one of BLOCKS, or as a marker.
Heading positions are relative to the block start, not its body.  Positions
outside replaced regions use ordinary markers, including their boundary."
  (let ((block (cl-find-if
                (lambda (block)
                  (when-let* ((region (shepherd--block-region block)))
                    (and (<= (car region) position) (< position (cdr region)))))
                blocks)))
    (if (not block)
        (copy-marker position t)
      (let ((body (marker-position (shepherd--view-body-start block))))
        (if (< position body)
            (list block 'heading (- position (shepherd--view-start block)))
          (list block 'body (shepherd-table-source-offset body position)))))))

(defun shepherd--table-anchor-position (anchor)
  "Return the current buffer position corresponding to ANCHOR."
  (if (markerp anchor)
      (marker-position anchor)
    (pcase-let ((`(,block ,part ,offset) anchor))
      (if (eq part 'heading)
          (min (+ (shepherd--view-start block) offset)
               (shepherd--view-body-start block))
        (shepherd-table-view-position
         (shepherd--view-body-start block) offset (shepherd--view-end block))))))

(defun shepherd--place-markers (block start end body-start)
  "Record START, END and BODY-START in BLOCK's buffer-local view state.
Starts advance past preceding replacements once a region is nonempty.
END stays before boundary insertions so it cannot swallow the next row."
  (setf (shepherd--view-start block) (copy-marker start (< start end))
        (shepherd--view-end block) (copy-marker end)
        (shepherd--view-body-start block)
        (copy-marker body-start (< body-start end))))

(defun shepherd--block-region (block)
  "Return (START . END) for BLOCK in this buffer, or nil when unrendered."
  (when (and (markerp (shepherd--view-start block))
             (markerp (shepherd--view-end block))
             (eq (marker-buffer (shepherd--view-start block)) (current-buffer))
             (eq (marker-buffer (shepherd--view-end block)) (current-buffer)))
    (cons (marker-position (shepherd--view-start block))
          (marker-position (shepherd--view-end block)))))

(defun shepherd--insert-heading (heading)
  "Insert HEADING and return the position where its body starts."
  (insert heading "\n")
  (point))

(defun shepherd--activate-tool-diff (button)
  "Open the snapshots reported by the tool call attached to BUTTON."
  (shepherd-show-tool-diff (button-get button 'shepherd-session)
                          (button-get button 'shepherd-block)))

(defun shepherd--buttonize-tool-heading (session block start end)
  "Make BLOCK's heading between START and END actionable for SESSION.
Reported filenames open files; the remaining text opens only this call's
reported snapshots.  Sparse link bindings leave TAB and motion alone."
  (shepherd-link-files start end (plist-get (shepherd-block-extra block) :locations)
                       (shepherd-session-cwd session))
  (when (plist-get (shepherd-block-extra block) :diffs)
    (let ((pos start))
      (while (< pos end)
        (let ((next (next-single-property-change pos 'button nil end)))
          (unless (get-text-property pos 'button)
            (make-text-button pos next
                              'type 'shepherd-link
                              'action #'shepherd--activate-tool-diff
                              'keymap shepherd-link-map
                              'mouse-face 'highlight
                              'follow-link t
                              'help-echo "Show this tool call's reported edits"
                              'shepherd-session session
                              'shepherd-block block)
            (add-text-properties pos next
                                 '(front-sticky nil rear-nonsticky t)))
          (setq pos next))))))

(defun shepherd--activate-activity (button)
  "Open the turn represented by BUTTON in the dedicated activity view."
  (shepherd-activity-open (button-get button 'shepherd-session)
                          (shepherd-block-turn (button-get button 'shepherd-block))))

(defun shepherd--activate-plan (button)
  "Open BUTTON's owning activity turn at its full plan's heading."
  (let* ((session (button-get button 'shepherd-session))
         (plan (button-get button 'shepherd-block))
         (buffer (shepherd-activity-open session (shepherd-block-turn plan))))
    (with-current-buffer buffer
      (when (shepherd--block-region plan)
        (goto-char (shepherd--view-body-start plan))
        (forward-line -1)))))

(defun shepherd--buttonize-activity-heading (session block start end)
  "Make BLOCK's summary open its activity, or its plan at the step preview."
  (let ((position start))
    (while (< position end)
      (let* ((step (get-text-property position 'shepherd-plan-step))
             (next (next-single-property-change position 'shepherd-plan-step nil end))
             (plan (and step (cl-find 'plan (shepherd-block-children block)
                                      :key #'shepherd-block-kind))))
        (make-text-button position next 'type 'shepherd-link
                          'action (if plan #'shepherd--activate-plan #'shepherd--activate-activity)
                          'keymap shepherd-link-map 'mouse-face 'highlight 'follow-link t
                          'help-echo (if plan "Show this turn's full plan" "Open this turn's activity")
                          'shepherd-session session 'shepherd-block (or plan block)
                          'front-sticky nil 'rear-nonsticky t)
        (setq position next)))))

(defun shepherd--activate-question (button)
  "Run BUTTON's question action if its question is still pending."
  (let ((block (button-get button 'shepherd-block)))
    (when (and block (eq (shepherd-block-status block) 'pending))
      (funcall (button-get button 'shepherd-question-action)
               (button-get button 'shepherd-session) block))))

(defun shepherd--buttonize-question (session block start end action)
  "Make the text from START to END run ACTION on SESSION's question BLOCK."
  (make-text-button start end 'type 'shepherd-link
                    'action #'shepherd--activate-question
                    'keymap shepherd-link-map 'mouse-face 'highlight 'follow-link t
                    'help-echo nil 'shepherd-question-action action
                    'shepherd-session session 'shepherd-block block
                    'front-sticky nil 'rear-nonsticky t))

(defun shepherd--insert-question (session block)
  "Insert SESSION's question BLOCK and return the position after its row."
  (let ((start (point))
        (status (shepherd-block-status block)))
    (insert (propertize "Agent asks: " 'face 'shepherd-heading)
            (shepherd-block-title block) "\n  ")
    (if (eq status 'pending)
        (progn
          ;; Options are ordinary text: inspecting or copying one does not
          ;; activate the picker or imply that that particular option was chosen.
          (shepherd--buttonize-question session block start
                                        (save-excursion (goto-char start) (line-end-position))
                                        #'shepherd-answer-question)
          (let ((decline-start (point)))
            (insert (propertize "[Decline]" 'face 'link))
            (shepherd--buttonize-question session block decline-start (point)
                                          #'shepherd-decline-question))
          (insert "  ")
          (let ((answer-start (point)))
            (insert (propertize "[RET to answer]" 'face 'link) "\n")
            ;; A reader following output lands on the final newline.
            (shepherd--buttonize-question session block answer-start (point)
                                          #'shepherd-answer-question)))
      (insert (propertize (format "[%s]" status) 'face 'shadow) "\n")))
  (point))


(defun shepherd--render-block (session block &optional buffer)
  "Render BLOCK in BUFFER's projection of SESSION, replacing its old region.
BUFFER defaults to the current session view, otherwise the conversation.
View callbacks choose the buffers; this primitive never dispatches itself."
  (when-let* ((buffer (or buffer
                         (and (eq shepherd--session session)
                              (memq (current-buffer) (shepherd--view-buffers session))
                              (current-buffer))
                         (shepherd--view-buffer session))))
    (with-current-buffer buffer
      (when (and (shepherd--block-visible-p block)
                 (not (and (eq (shepherd-block-kind block) 'answer)
                           (string-blank-p (shepherd-block-text block)))))
        (let* ((inhibit-read-only t)
               (kind (shepherd-block-kind block))
               (text (if (eq kind 'activity)
                         (shepherd--activity-summary session block)
                       (shepherd-block-text block)))
               (region (shepherd--block-region block)))
          ;; Summaries change only on meaningful state transitions, not chunks.
          (unless (and (eq kind 'activity) region
                       (equal-including-properties text (shepherd--view-rendered-text block)))
            (let* ((following (and (not shepherd--rendering) (shepherd--following-output-p)))
                   (output-changed (or (not region)
                                       (not (equal text (shepherd--view-rendered-text block)))))
                   (reader (and region (shepherd--table-position-anchor (point) (list block))))
                   (windows
                    (when region
                      (mapcar (lambda (window)
                                (list window
                                      (shepherd--table-position-anchor (window-point window) (list block))
                                      (shepherd--table-position-anchor (window-start window) (list block))
                                      (>= (window-point window) (shepherd--tail-position))))
                              (get-buffer-window-list buffer nil t))))
                   (anchors (cons reader
                                  (cl-mapcan (lambda (state) (list (nth 1 state) (nth 2 state))) windows))))
              (unwind-protect
                  (progn
                    (save-excursion
                      (when region (delete-region (car region) (cdr region)))
                      (goto-char (or (car region) (shepherd--block-insertion-position session block)))
                      (let ((start (point)) body-start)
                        ;; Adjacent answer fragments keep their original whitespace.
                        (unless (or (= start (point-min))
                                    (and (eq kind 'answer) (shepherd-block-turn block)
                                         (cl-some
                                          (lambda (previous)
                                            (and (eq (shepherd-block-kind previous) 'answer)
                                                 (eq (shepherd-block-turn previous) (shepherd-block-turn block))
                                                 (when-let* ((before (shepherd--block-region previous)))
                                                   (and (<= (car before) (1- start))
                                                        (< (1- start) (cdr before))))))
                                          (shepherd-session-blocks session))))
                          (insert "\n"))
                        (pcase kind
                          ('prompt
                           (setq body-start (point))
                           (shepherd--insert-prompt text (eq (shepherd-block-extra block) 'queued)))
                          ('activity
                           (let ((heading-start (point)))
                             (setq body-start (shepherd--insert-heading text))
                             (shepherd--buttonize-activity-heading session block heading-start (1- body-start))))
                          ('question
                           (setq body-start (shepherd--insert-question session block)))
                          ('notice
                           (setq body-start (point))
                           (insert (propertize (concat "— " (string-trim text) " —\n") 'face 'shepherd-notice)))
                          (_
                           (when-let* ((heading (shepherd--block-heading block)))
                             (let ((heading-start (point)))
                               (setq body-start (shepherd--insert-heading heading))
                               (when (eq kind 'tool)
                                 (shepherd--buttonize-tool-heading session block heading-start (1- body-start)))))
                           (unless body-start (setq body-start (point)))
                           (when (or (not (string-empty-p text)) (shepherd-block-contents block))
                             (shepherd--insert-body session block text))))
                        (shepherd--place-markers block start (point) (or body-start start))
                        (setf (shepherd--view-rendered-text block) text)
                        (shepherd--apply-fold block session)))
                    (when reader (goto-char (shepherd--table-anchor-position reader)))
                    (dolist (state windows)
                      (pcase-let ((`(,window ,position ,start ,at-end) state))
                        (when (and (window-live-p window) (eq (window-buffer window) buffer))
                          (set-window-point window (if (and at-end output-changed)
                                                       (shepherd--tail-position)
                                                     (shepherd--table-anchor-position position)))
                          (set-window-start window (shepherd--table-anchor-position start) t))))
                    (when (and following (or output-changed (shepherd--at-end-p)))
                      (goto-char (shepherd--tail-position))))
                (dolist (anchor anchors)
                  (when (markerp anchor) (set-marker anchor nil)))))))))))

(defun shepherd--insert-prompt (text &optional queued)
  "Insert TEXT as a prompt row, marked as QUEUED when it has not been sent.
The rail and the gap after it are repeated on every visual line by
`wrap-prefix', and the gap is drawn in the prompt's own face so that the
rail's cell keeps its glyph rather than a background of its own."
  (let* ((start (point))
         (gap (make-string shepherd-transcript-prompt-indent ?\s))
         (rail (concat (propertize shepherd-transcript-prompt-rail
                                   'face 'shepherd-prompt-edge)
                       (propertize gap 'face 'shepherd-prompt)))
         (lines (split-string (or text "") "\n")))
    (dolist (line lines)
      (let ((row (point)))
        (insert rail
                (propertize line 'face 'shepherd-prompt)
                (if queued (propertize "   [queued]" 'face 'shadow) ""))
        ;; Set over the row's characters, which is where the display engine
        ;; looks for it: the prefix is drawn at the start of each
        ;; continuation line, so it has to cover the text that wraps.
        (put-text-property row (point) 'wrap-prefix rail)
        (insert "\n")))
    (put-text-property start (point) 'shepherd-prompt-line t)))

(defun shepherd--insert-body (session block text)
  "Insert BLOCK's TEXT and ordered image content in SESSION's view."
  (let ((start (point))
        (face (shepherd--body-face block)))
    (pcase (shepherd-block-kind block)
      ('answer (shepherd--insert-fontified text session block))
      ('image (shepherd-image-insert (shepherd-block-extra block) session block))
      ('tool
       (if (cl-some #'shepherd-image-p (shepherd-block-contents block))
           (let (previous)
             (dolist (part (shepherd-block-contents block))
               (let ((image (shepherd-image-p part)))
                 ;; Adjacent text uses the preview's separator even after a
                 ;; trailing newline; images just need their own line.
                 (when (and previous (or (not (bolp))
                                         (and (stringp previous) (not image))))
                   (insert "\n"))
                 (if image
                     (shepherd-image-insert part session block)
                   (shepherd--insert-tool-text block part))
                 (setq previous part))))
         (shepherd--insert-tool-text block text)))
      (_ (insert text)))
    ;; Keep image controls' link styling while adding the body font family.
    (when face (add-face-text-property start (point) face t))
    (shepherd--buttonize-plain-links start (point) (shepherd-session-cwd session))
    (when (eq (shepherd-block-kind block) 'tool)
      (shepherd-link-files start (point)
                           (plist-get (shepherd-block-extra block) :locations)
                           (shepherd-session-cwd session)))
    (unless (or (eq (char-before (point)) ?\n)
                (and (eq (shepherd-block-kind block) 'answer)
                     (shepherd-block-open block)
                     (not (shepherd-block-settled block))))
      (insert "\n"))))

(defun shepherd--isearch-open-fold (overlay)
  "Unfold the model block owned by OVERLAY when isearch reveals a match."
  (shepherd--set-folded (overlay-get overlay 'shepherd-session)
                        (overlay-get overlay 'shepherd-block) nil))

(defun shepherd--apply-fold (block &optional session)
  "Apply BLOCK's fold to its body in the current projection only."
  (let ((region (shepherd--block-region block))
        (overlay (shepherd--view-fold-overlay block)))
    (if (and region (not (eq (shepherd-block-kind block) 'activity))
             (shepherd-block-folded block)
             (< (shepherd--view-body-start block) (cdr region)))
        (progn
          (unless (and (overlayp overlay) (eq (overlay-buffer overlay) (current-buffer)))
            (when (overlayp overlay) (delete-overlay overlay))
            (setq overlay (make-overlay (shepherd--view-body-start block) (cdr region)))
            (setf (shepherd--view-fold-overlay block) overlay)
            (overlay-put overlay 'invisible 'shepherd-fold)
            (overlay-put overlay 'shepherd-session (or session shepherd--session))
            (overlay-put overlay 'shepherd-block block)
            (overlay-put overlay 'isearch-open-invisible #'shepherd--isearch-open-fold))
          (move-overlay overlay (shepherd--view-body-start block) (cdr region)))
      (when (overlayp overlay) (delete-overlay overlay))
      (setf (shepherd--view-fold-overlay block) nil))))

(defun shepherd-view-block-added (session block)
  "Project SESSION's newly created BLOCK into each view that owns it."
  (shepherd-view-refresh session block))

(defun shepherd--append-in-view (session block)
  "Append BLOCK's unrendered source delta in this view of SESSION."
  (when (and (not shepherd--rendering) (shepherd--block-visible-p block))
    (let* ((region (shepherd--block-region block))
           (text (shepherd-block-text block))
           (rendered (or (shepherd--view-rendered-text block) "")))
      (if (or (not region) (not (string-prefix-p rendered text)))
          (shepherd--render-block session block (current-buffer))
        (let ((inhibit-read-only t)
              (following (shepherd--following-output-p))
              (marker (shepherd--view-end block))
              (windows (mapcar (lambda (window) (cons window (>= (window-point window) (shepherd--tail-position))))
                               (get-buffer-window-list (current-buffer) nil t))))
          (when (> (length text) (length rendered))
            (let ((start (marker-position marker)))
              ;; Settling may add one layout newline, never part of the source.
              (when (and (not (string-empty-p rendered))
                         (not (string-suffix-p "\n" rendered))
                         (> start (shepherd--view-body-start block))
                         (eq (char-before start) ?\n))
                (delete-region (1- start) start)
                (setq start (1- start)))
              (save-excursion
                (goto-char marker)
                (insert (substring text (length rendered)))
                (set-marker marker (point)))
              (set-marker-insertion-type (shepherd--view-start block) t)
              (set-marker-insertion-type (shepherd--view-body-start block) t)
              (when-let* ((face (shepherd--body-face block)))
                (put-text-property start (marker-position marker) 'face face))
              (shepherd--apply-fold block session)))
          (setf (shepherd--view-rendered-text block) text)
          (dolist (state windows)
            (when (and (cdr state) (window-live-p (car state)))
              (set-window-point (car state) (shepherd--tail-position))))
          (when following (goto-char (shepherd--tail-position))))))))

(defun shepherd-view-block-appended (session block)
  "Show BLOCK's newly appended source without reparsing unchanged text."
  (dolist (buffer (shepherd--view-buffers session))
    (with-current-buffer buffer (shepherd--append-in-view session block)))
  (shepherd--schedule-settle session block))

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

The renderer is always called; whitespace-only answers remain model-only.
SETTLED gates only the fold decision, which must happen exactly once so a
reader who unfolded long output does not have it folded again.  Gating the
render on it would ship every answer
half-rendered: the idle timer fires mid-turn, chunks keep arriving, and the
end-of-turn call would then skip the parser."
  (when block
    (unless (shepherd-block-settled block)
      (setf (shepherd-block-settled block) t)
      (when (and (eq (shepherd-block-kind block) 'tool)
                 (shepherd--tool-has-body-p block))
        (setf (shepherd-block-folded block) t)))
    (shepherd-view-refresh session block)))

;;;; Fold state

(defun shepherd-block-at (pos)
  "Return the block containing POS in the current buffer, or nil."
  (let ((session shepherd--session))
    (when session
      (cl-find-if (lambda (block)
                    (when-let* ((region (shepherd--block-region block)))
                      (and (<= (car region) pos) (< pos (cdr region)))))
                  (shepherd-session-blocks session)))))

(defun shepherd--set-folded (session block folded)
  "Set BLOCK's model fold to FOLDED and refresh only its owning views."
  (if (eq (shepherd-block-kind block) 'activity)
      (shepherd-activity-open session (shepherd-block-turn block))
    (setf (shepherd-block-folded block) folded)
    (shepherd-view-refresh session block)))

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

(defun shepherd--rebuild-position-anchor (position blocks)
  "Capture POSITION in surviving BLOCKS before a full buffer rewrite.
Use source offsets for surviving rows, with half-open block boundaries.
Deleted rows collapse to the next surviving row's start, or the preceding
row's end if there is no next row.  An empty transcript stays at its start."
  (let (previous previous-end next next-start)
    (or
     (cl-loop for block in blocks
              for region = (shepherd--block-region block)
              when (and region (<= (car region) position) (< position (cdr region)))
              return (let ((body (marker-position (shepherd--view-body-start block))))
                       (if (< position body)
                           (list block 'heading (- position (shepherd--view-start block)))
                         (list block 'body (shepherd-table-source-offset body position))))
              when (and region (> (car region) position)
                        (or (not next-start) (< (car region) next-start)))
              do (setq next block next-start (car region))
              when (and region (<= (cdr region) position)
                        (or (not previous-end) (> (cdr region) previous-end)))
              do (setq previous block previous-end (cdr region)))
     (cond
      (next (list next 'heading 0))
      (previous (list previous 'end 0))
      (t (copy-marker (point-min)))))))

(defun shepherd--rebuild-anchor-position (anchor)
  "Resolve a full-rebuild ANCHOR in the current projection."
  (if (and (consp anchor) (eq (cadr anchor) 'end))
      (marker-position (shepherd--view-end (car anchor)))
    (shepherd--table-anchor-position anchor)))

(defun shepherd--clear-view-state ()
  "Release this buffer's old markers and overlays, including deleted blocks."
  (when shepherd--block-views
    (maphash
     (lambda (_block view)
       (when (overlayp (shepherd-block-view-fold-overlay view))
         (delete-overlay (shepherd-block-view-fold-overlay view)))
       (dolist (marker (list (shepherd-block-view-start view)
                             (shepherd-block-view-end view)
                             (shepherd-block-view-body-start view)))
         (when (markerp marker) (set-marker marker nil))))
     shepherd--block-views))
  (setq shepherd--block-views nil))

(defun shepherd--activity-header (session)
  "Refresh this activity view's status without replacing any detail regions."
  (when (eq shepherd--view-kind 'activity)
    (let ((status (when-let* ((turn shepherd--activity-turn)
                             (activity (shepherd-block-activity turn)))
                    (shepherd--activity-summary session activity))))
      (setq header-line-format
            (concat (replace-regexp-in-string "%" "%%" (or status "Activity") t t)
                    "   C-c b: conversation · q: close")))))

(defun shepherd--render-view (session buffer)
  "Rebuild BUFFER's selected projection of SESSION, preserving reader anchors."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((inhibit-read-only t)
             (shepherd--rendering t)
             (at-end (shepherd--at-end-p))
             (blocks (shepherd--view-blocks session))
             (point-anchor (shepherd--rebuild-position-anchor (point) blocks))
             (windows
              (mapcar
               (lambda (window)
                 (list window
                       (shepherd--rebuild-position-anchor (window-point window) blocks)
                       (shepherd--rebuild-position-anchor (window-start window) blocks)
                       (window-vscroll window t)
                       (>= (window-point window) (shepherd--tail-position))))
               (get-buffer-window-list buffer nil t)))
             (anchors (cons point-anchor
                            (cl-mapcan (lambda (state) (list (nth 1 state) (nth 2 state))) windows))))
        (unwind-protect
            (progn
              (shepherd--clear-view-state)
              (erase-buffer)
              (dolist (block blocks) (shepherd--render-block session block buffer))
              (dolist (state windows)
                (pcase-let ((`(,window ,position ,start ,vscroll ,window-at-end) state))
                  (when (and (window-live-p window) (eq (window-buffer window) buffer))
                    (set-window-point window (if window-at-end (shepherd--tail-position)
                                               (shepherd--rebuild-anchor-position position)))
                    (set-window-start window (shepherd--rebuild-anchor-position start) t)
                    (set-window-vscroll window vscroll t))))
              (goto-char (if at-end (shepherd--tail-position)
                           (shepherd--rebuild-anchor-position point-anchor)))
              (shepherd--activity-header session))
          (dolist (anchor anchors)
            (when (markerp anchor) (set-marker anchor nil))))))))

(defun shepherd-transcript-render (session)
  "Rebuild only SESSION's conversation buffer from model blocks."
  (shepherd--render-view session (shepherd-session-buffer session)))

(defun shepherd-activity-render (session)
  "Rebuild SESSION's activity buffer without changing its selected real turn."
  (shepherd--render-view session (shepherd-session-activity-buffer session)))

;;;; Refresh entry points

(defun shepherd--refresh-turn-summary (session turn)
  "Refresh TURN's summary and selected detail header after a model change."
  (when-let* ((turn turn) (activity (shepherd-block-activity turn)))
    (when-let* ((buffer (shepherd--view-buffer session)))
      (with-current-buffer buffer
        (unless shepherd--rendering (shepherd--render-block session activity buffer))))
    (when-let* ((buffer (shepherd-session-activity-buffer session))
                (live (buffer-live-p buffer)))
      (with-current-buffer buffer
        (when (and (not shepherd--rendering) (eq shepherd--activity-turn turn))
          (shepherd--activity-header session))))))

(defun shepherd-view-state-changed (session)
  "Update SESSION's per-turn status buttons and selected activity header."
  (when-let* ((buffer (shepherd--view-buffer session)))
    (with-current-buffer buffer
      (unless shepherd--rendering
        (dolist (block (shepherd-session-blocks session))
          (when (eq (shepherd-block-kind block) 'activity)
            (shepherd--render-block session block buffer))))))
  (when-let* ((buffer (shepherd-session-activity-buffer session))
              (live (buffer-live-p buffer)))
    (with-current-buffer buffer
      (unless shepherd--rendering (shepherd--activity-header session)))))

(defun shepherd-view-refresh (session &optional block)
  "Re-render BLOCK, or SESSION's newest block, in each owning projection."
  (when-let* ((block (or block (car (shepherd-session-blocks session)))))
    (dolist (buffer (shepherd--view-buffers session))
      (with-current-buffer buffer
        (unless shepherd--rendering (shepherd--render-block session block buffer))))
    (shepherd--refresh-turn-summary session (shepherd-block-turn block))))

(defun shepherd-view-rebuild (session)
  "Rebuild both of SESSION's live projections after a structural change."
  (shepherd-transcript-render session)
  (shepherd-activity-render session))

(provide 'shepherd-transcript)
;;; shepherd-transcript.el ends here
