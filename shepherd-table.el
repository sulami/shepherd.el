;;; shepherd-table.el --- Source-preserving Markdown table views -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Copyright (C) 2026 Robin Schroer

;;; Commentary:

;; Tables are laid out only after Markdown has concealed its syntax.  The view
;; retains source fragments, but may interleave cells across continuation rows.
;; Descriptors record every original character, independently of display-only
;; separators and padding, for copying and restoring positions after reflow.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'markdown-mode)

(defcustom shepherd-table-max-width 100
  "Maximum displayed table width in character columns.
The narrowest window displaying a transcript can lower this limit.  Tables
shrink to their contents, and use stacked cells when columns cannot fit."
  :type '(integer :tag "Columns")
  :group 'shepherd)

(defun shepherd-table-effective-width (&optional buffer)
  "Return the table width cap for BUFFER, or the current buffer.
A shared view uses the narrowest displaying window; hidden views use the
configured cap.  Windows without a right fringe reserve one body column for
the continuation marker, so a full-width table cannot soft-wrap at its edge."
  (let ((width (max 1 shepherd-table-max-width)))
    (dolist (window (get-buffer-window-list (or buffer (current-buffer)) nil t))
      (let* ((frame (window-frame window))
             (graphic (display-graphic-p frame))
             (columns (if graphic
                          (floor (/ (float (window-body-width window t))
                                    (frame-char-width frame)))
                        (window-body-width window)))
             (right-fringe (or (nth 1 (window-fringes window))
                               (frame-parameter frame 'right-fringe)
                               (frame-char-width frame)))
             (reserve (if (or (not graphic) (zerop right-fringe)) 1 0)))
        (setq width (min width (max 1 (- columns reserve))))))
    width))

(defvar shepherd-table--prefix-width 0
  "Line-prefix columns preceding the table currently being laid out.")

(defvar shepherd-table--view-buffer nil
  "Transcript whose face remappings and native compositions are measured.")

(defvar shepherd-table--measurement-windows nil
  "One displaying window per frame participating in the current layout.")

(defun shepherd-table--safe-string (begin end &optional cell)
  "Return BEGIN to END with transferable display properties only.
CELL discards Markdown's pre-concealment absolute table padding."
  (let ((text (buffer-substring-no-properties begin end))
        (pos begin))
    (while (< pos end)
      (let* ((face (get-text-property pos 'face))
             (native (get-text-property pos 'display))
             (display (cond
                       ((or (eq (get-text-property pos 'invisible) 'markdown-markup)
                            (get-text-property pos 'composition)) "")
                       ((stringp native) native)
                       ((and (not cell) (consp native) (eq (car native) 'space))
                        native)))
             (next (min (next-single-property-change pos 'face nil end)
                        (next-single-property-change pos 'display nil end)
                        (next-single-property-change pos 'invisible nil end)
                        (next-single-property-change pos 'composition nil end)
                        (next-single-property-change pos 'shepherd-table nil end)
                        (next-single-property-change pos 'shepherd-table-cell-width nil end))))
        (when face (put-text-property (- pos begin) (- next begin) 'face face text))
        (when display
          (put-text-property (- pos begin) (- next begin) 'display display text))
        (dolist (property '(shepherd-table shepherd-table-cell-width))
          (when-let* ((value (get-text-property pos property)))
            (put-text-property (- pos begin) (- next begin) property value text)
            (put-text-property (- pos begin) (- next begin) 'rear-nonsticky t text)))
        (setq pos next)))
    (when (> (length text) 0)
      (put-text-property 0 (length text) 'rear-nonsticky t text))
    text))

(defun shepherd-table--row ()
  "Parse the fontified line at point into source cell ranges.
Escaped pipes and pipes inside inline code are content, not separators."
  (let ((begin (line-beginning-position))
        (end (line-end-position))
        pipes cells)
    (save-excursion
      (goto-char begin)
      (while (search-forward "|" end t)
        (let ((pos (1- (point))) (slashes 0))
          (save-excursion
            (goto-char pos)
            (while (eq (char-before) ?\\) (cl-incf slashes) (backward-char)))
          (unless (or (= (% slashes 2) 1)
                      (markdown--face-p pos '(markdown-inline-code-face)))
            (push pos pipes)))))
    (setq pipes (nreverse pipes))
    (when pipes
      (let* ((leading (string-match-p "\\`[ \t]*\\'"
                                       (buffer-substring-no-properties begin (car pipes))))
             (trailing (string-match-p "\\`[ \t]*\\'"
                                        (buffer-substring-no-properties (1+ (car (last pipes))) end)))
             (from (if leading (1+ (car pipes)) begin)))
        (dolist (pipe (if leading (cdr pipes) pipes))
          (push (cons from pipe) cells)
          (setq from (1+ pipe)))
        (unless trailing (push (cons from end) cells))
        ;; With a trailing pipe, the preceding iteration already emitted the
        ;; final cell.  A single leading/trailing pipe is not a table row.
        (when cells
          (list :begin begin :end (min (1+ end) (point-max))
                :line-end end :cells (nreverse cells) :pipes pipes
                :leading leading :trailing trailing))))))

(defun shepherd-table--delimiter (row)
  "Return ROW's alignment vector, or nil when it is not a delimiter."
  (when row
    (let (alignments valid)
      (setq valid t)
      (dolist (range (plist-get row :cells))
        (let ((cell (string-trim (buffer-substring-no-properties
                                 (car range) (cdr range)))))
          (if (not (string-match-p "\\`:-+:\\'\\|\\`:-+\\'\\|\\`-+:\\'\\|\\`-+\\'" cell))
              (setq valid nil)
            (push (cond ((and (string-prefix-p ":" cell)
                              (string-suffix-p ":" cell)) 'center)
                        ((string-suffix-p ":" cell) 'right)
                        (t 'left))
                  alignments))))
      (and valid (vconcat (nreverse alignments))))))

(defun shepherd-table--tables ()
  "Recognize rectangular header/delimiter tables in the fontified buffer.
Markdown's code-block guard is checked explicitly, including GFM's unpiped
fallback.  A ragged candidate is rejected wholesale rather than repaired."
  (save-excursion
    (goto-char (point-min))
    (let (tables fence)
      (while (not (eobp))
        (cond
         ((looking-at "^[ \t]*\\(`\\{3,\\}\\|~\\{3,\\}\\)")
          (let ((mark (match-string-no-properties 1)))
            (if fence
                (when (and (= (aref mark 0) (car fence))
                           (>= (length mark) (cdr fence))
                           (string-match-p "\\`[ \t]*\\'"
                                           (buffer-substring-no-properties
                                            (match-end 1) (line-end-position))))
                  (setq fence nil))
              (setq fence (cons (aref mark 0) (length mark)))))
          (forward-line 1))
         ((or fence (markdown-code-block-at-point-p)) (forward-line 1))
         (t
          (let* ((header (shepherd-table--row))
                 (delimiter (save-excursion (forward-line 1) (shepherd-table--row)))
                 (alignments (shepherd-table--delimiter delimiter)))
            (if (not (and header alignments
                          (= (length (plist-get header :cells)) (length alignments))))
                (if (and header alignments)
                    ;; A mismatched delimiter invalidates this whole run;
                    ;; do not discover another "header" inside its body.
                    (progn
                      (forward-line 2)
                      (while (and (not (eobp))
                                  (not (markdown-code-block-at-point-p))
                                  (shepherd-table--row))
                        (forward-line 1)))
                  (forward-line 1))
              (let ((rows (list delimiter header))
                    (columns (length alignments))
                    (valid t))
                (forward-line 2)
                (while (and (not (eobp))
                            (not (markdown-code-block-at-point-p))
                            (shepherd-table--row))
                  (let ((row (shepherd-table--row)))
                    (unless (= columns (length (plist-get row :cells)))
                      (setq valid nil))
                    (push row rows))
                  (forward-line 1))
                (when valid
                  (setq rows (nreverse rows))
                  (push (list :begin (plist-get header :begin)
                              :end (plist-get (car (last rows)) :end)
                              :rows rows :alignments alignments)
                        tables))))))))
      (nreverse tables))))

(defun shepherd-table--hide-edge-spaces (text)
  "Conceal TEXT's leading and trailing source whitespace, without removing it."
  (let ((begin 0) (end (length text)))
    (while (and (< begin end) (memq (aref text begin) '(?\s ?\t)))
      (cl-incf begin))
    (while (and (> end begin) (memq (aref text (1- end)) '(?\s ?\t)))
      (cl-decf end))
    (when (> begin 0) (put-text-property 0 begin 'display "" text))
    (when (< end (length text)) (put-text-property end (length text) 'display "" text))
    text))

(defun shepherd-table--glyphs (text)
  "Split TEXT into property-retaining clusters without native composition.
Unicode marks, emoji modifiers/tags, ZWJ sequences and regional-indicator
pairs stay together.  Native glyph segmentation is display-state dependent
and can stall on concealed fragment links in a displayed transcript."
  (let ((start 0) (offset 0) (length (length text))
        previous (regional 0) clusters)
    (while (< offset length)
      (let* ((char (aref text offset))
             (indicator (<= #x1f1e6 char #x1f1ff))
             (extend (or (memq (get-char-code-property char 'general-category) '(Mn Mc Me))
                         (<= #x1f3fb char #x1f3ff)
                         (<= #xe0020 char #xe007f)))
             (join (and previous
                        (or extend (= char #x200d) (= previous #x200d)
                            (and indicator (= (% regional 2) 1))))))
        (unless (or (= offset 0) join)
          (push (substring text start offset) clusters)
          (setq start offset))
        (setq regional (if indicator (1+ regional) 0)
              previous char)
        (cl-incf offset)))
    (when (< start offset) (push (substring text start offset) clusters))
    (nreverse clusters)))

(defun shepherd-table--pixel-columns (text)
  "Measure TEXT on the selected frame in its default-character units."
  (/ (float (if (and (>= emacs-major-version 31)
                     (buffer-live-p shepherd-table--view-buffer))
                (string-pixel-width text shepherd-table--view-buffer)
              (string-pixel-width text)))
     (frame-char-width)))

(defun shepherd-table--glyph-width (text)
  "Measure displayed TEXT in columns, conservatively across displaying frames."
  (let ((display (get-text-property 0 'display text)))
    (if (equal display "")
        0
      (if shepherd-table--measurement-windows
          (let ((width 0))
            (dolist (window shepherd-table--measurement-windows)
              (setq width
                    (max width
                         (if (display-graphic-p (window-frame window))
                             (with-selected-window window (shepherd-table--pixel-columns text))
                           (string-width (if (stringp display) display text))))))
            width)
        (if (display-graphic-p)
            (shepherd-table--pixel-columns text)
          (string-width (if (stringp display) display text)))))))

(defun shepherd-table--cell (range targets)
  "Make a layout cell for source RANGE, respecting atomic image TARGETS.
TARGETS are source-ordered and begin at this cell or later."
  (let* ((begin (car range))
         (end (cdr range))
         (text (shepherd-table--hide-edge-spaces
                (shepherd-table--safe-string begin end t)))
         (glyphs (shepherd-table--glyphs text))
         (images (make-hash-table :test #'eql))
         (offset 0) (skip 0) (natural 0) (minimum 1) units)
    (while (and targets (< (plist-get (car targets) :start) end))
      (let ((entry (pop targets)))
        (when (and (plist-get entry :image)
                   (>= (plist-get entry :start) begin)
                   (<= (plist-get entry :end) end))
          (puthash (- (plist-get entry :start) begin) entry images))))
    (dolist (glyph glyphs)
      (let* ((finish (+ offset (length glyph)))
             (image (and (>= offset skip) (gethash offset images))))
        (cond
         (image
          (setq skip (- (plist-get image :end) begin))
          (let ((width (max 1 (min 24 (+ 2 (string-width
                                            (or (plist-get image :alt) "Image")))))))
            (push (list offset skip width nil t) units)
            (cl-incf natural width)))
         ((>= offset skip)
          (let ((width (shepherd-table--glyph-width glyph)))
            (push (list offset finish width
                        (and (> width 0) (string-match-p "\\`[ \t]+\\'" glyph)) nil)
                  units)
            (cl-incf natural width)
            (setq minimum (max minimum (ceiling width))))))
        (setq offset finish)))
    (setq units (nreverse units))
    (list :begin begin :end end :text text :units units
          :images (cl-remove-if-not (lambda (unit) (nth 4 unit)) units)
          :natural (ceiling natural) :minimum minimum)))

(defun shepherd-table--budgets (natural minimum available)
  "Water-fill column NATURAL widths above MINIMUM within AVAILABLE.
Binary search avoids repeatedly visiting columns for a giant source cell."
  (if (<= (apply #'+ (append natural nil)) available)
      (copy-sequence natural)
    (let ((low 0) (high (apply #'max (append natural nil))))
      (while (< low high)
        (let* ((level (/ (+ low high 1) 2))
               (used (cl-loop for n across natural for m across minimum
                              sum (min n (max m level)))))
          (if (<= used available) (setq low level) (setq high (1- level)))))
      (let* ((widths (cl-map 'vector (lambda (n m) (min n (max m low))) natural minimum))
             (remaining (- available (apply #'+ (append widths nil)))))
        (dotimes (index (length widths))
          (when (and (> remaining 0) (< (aref widths index) (aref natural index)))
            (cl-incf (aref widths index))
            (cl-decf remaining)))
        widths))))

(defun shepherd-table--fragment (cell begin end width)
  "Make CELL's source fragment BEGIN to END, constrained to WIDTH."
  (let ((text (shepherd-table--hide-edge-spaces
               (substring (plist-get cell :text) begin end)))
        (images (make-hash-table :test #'eql))
        (offset 0) (skip 0) (visible 0))
    ;; Allocate each atomic image its own share, not the entire column: an
    ;; image can share a fragment with ordinary text or another image.
    (dolist (image (plist-get cell :images))
      (when (and (>= (nth 0 image) begin) (<= (nth 1 image) end))
        (let ((columns (min width (nth 2 image))))
          (puthash (- (nth 0 image) begin) (cons (- (nth 1 image) begin) columns) images)
          (put-text-property (- (nth 0 image) begin) (- (nth 1 image) begin)
                             'shepherd-table-cell-width columns text))))
    (dolist (glyph (shepherd-table--glyphs text))
      (when (>= offset skip)
        (if-let* ((image (gethash offset images)))
            (progn
              (cl-incf visible (cdr image))
              (setq skip (car image)))
          (cl-incf visible (shepherd-table--glyph-width glyph))))
      (cl-incf offset (length glyph)))
    (list :begin (+ (plist-get cell :begin) begin) :text text :width visible)))

(defun shepherd-table--wrap (cell width)
  "Wrap CELL at words, then graphemes, without dropping source characters."
  (let ((units (plist-get cell :units))
        (start 0) (finish 0) (used 0) (break nil) (tail nil) fragments)
    (while units
      (let* ((unit (car units))
             (whitespace (nth 3 unit))
             (size (if (and whitespace (zerop used)) 0
                     (min width (nth 2 unit))))
             (overflow (and (> used 0) (> (+ used size) width))))
        (cond
         ((and overflow whitespace)
          ;; Keep the separator as concealed trailing source, not an earlier
          ;; word break.  Reserve the cap so the next visible unit wraps even
          ;; when fractional glyph widths leave a little unused space.
          (setq finish (nth 1 unit) break finish tail (cdr units)
                units tail used width))
         (overflow
          (let ((end (or break finish)))
            (push (shepherd-table--fragment cell start end width) fragments)
            (setq start end used 0 finish end)
            (when break (setq units tail))
            (setq break nil tail nil)))
         (t
          (setq finish (nth 1 unit))
          (cl-incf used size)
          (when (and whitespace (> used 0))
            (setq break finish tail (cdr units)))
          (setq units (cdr units))))))
    (when (or (> finish start) (null fragments))
      (push (shepherd-table--fragment cell start (length (plist-get cell :text)) width)
            fragments))
    (nreverse fragments)))

(defun shepherd-table--emit-source (descriptor source-begin text)
  "Insert TEXT and register its original SOURCE-BEGIN in DESCRIPTOR."
  (let ((begin (- (point) (plist-get descriptor :view-begin))))
    (when (> (length text) 0)
      (put-text-property 0 (length text) 'rear-nonsticky t text))
    (insert text)
    (when (> (length text) 0)
      (push (vector begin (+ begin (length text))
                    (- source-begin (1+ (plist-get descriptor :source-begin))))
            (plist-get descriptor :runs)))))

(defun shepherd-table--source-hidden (source begin end descriptor)
  "Insert concealed SOURCE characters BEGIN to END with DESCRIPTOR mapping."
  (when (< begin end)
    (let ((text (with-current-buffer source
                  (buffer-substring-no-properties begin end))))
      (put-text-property 0 (length text) 'display "" text)
      (shepherd-table--emit-source descriptor begin text))))

(defun shepherd-table--padding (column)
  "Insert a view-only space reaching absolute COLUMN, independent of faces."
  (insert (propertize " " 'display `(space :align-to ,(+ column shepherd-table--prefix-width))
                      'rear-nonsticky t)))

(defun shepherd-table--render-row (source row cells widths alignments descriptor)
  "Insert ROW's CELLS with WIDTHS and ALIGNMENTS, preserving SOURCE bytes."
  (let* ((wrapped (vconcat (cl-mapcar #'shepherd-table--wrap cells (append widths nil))))
         (height (apply #'max (mapcar #'length (append wrapped nil))))
         (pipes (copy-sequence (plist-get row :pipes)))
         (leading (plist-get row :leading)))
    ;; Source indentation before an outer pipe is not cell content.
    (when leading
      (shepherd-table--source-hidden source (plist-get row :begin) (car pipes) descriptor))
    (dotimes (line height)
      (if (and (= line 0) leading)
          (shepherd-table--emit-source descriptor (pop pipes) "|")
        (insert "|"))
      (let ((column 1))
        (dotimes (index (length cells))
          (let* ((fragment (pop (aref wrapped index)))
                 (width (aref widths index))
                 (content (if fragment (plist-get fragment :width) 0))
                 (indent (pcase (aref alignments index)
                           ('right (- width content))
                           ('center (/ (- width content) 2))
                           (_ 0))))
            (shepherd-table--padding (+ column 1 indent))
            (when fragment
              (let ((text (plist-get fragment :text)))
                (shepherd-table--emit-source descriptor (plist-get fragment :begin) text)))
            (shepherd-table--padding (+ column width 2))
            (if (and (= line 0) pipes)
                (shepherd-table--emit-source descriptor (pop pipes) "|")
              (insert "|"))
            (cl-incf column (+ width 3)))))
      (if (< line (1- height))
          (insert "\n")
        (when (plist-get row :trailing)
          (shepherd-table--source-hidden source (1+ (car (last (plist-get row :pipes))))
                                        (plist-get row :line-end) descriptor))
        (if (< (plist-get row :line-end) (plist-get row :end))
            (shepherd-table--emit-source descriptor (plist-get row :line-end) "\n")
          nil)))))

(defun shepherd-table--render-delimiter (source row widths alignments descriptor)
  "Insert ROW's bounded visual delimiter, retaining its original SOURCE."
  (shepherd-table--source-hidden source (plist-get row :begin) (plist-get row :line-end)
                                descriptor)
  (insert "|")
  (dotimes (index (length widths))
    (let* ((width (+ 2 (aref widths index)))
           (alignment (aref alignments index))
           (left (memq alignment '(left center)))
           (right (memq alignment '(right center))))
      ;; Only preserve a leading colon when the source actually specified it.
      (let* ((range (nth index (plist-get row :cells)))
             (original (with-current-buffer source
                         (string-trim (buffer-substring-no-properties (car range) (cdr range))))))
        (setq left (and left (string-prefix-p ":" original))))
      (insert (if left ":" "-")
              (make-string (- width 2) ?-)
              (if right ":" "-") "|")))
  (when (< (plist-get row :line-end) (plist-get row :end))
    (shepherd-table--emit-source descriptor (plist-get row :line-end) "\n")))

(defun shepherd-table--render-stacked (source rows prepared width descriptor)
  "Insert bounded stacked cells for ROWS that cannot fit a normal table."
  (cl-loop for row-tail on rows for row = (car row-tail)
           for cells in prepared for index from 0 do
           (if (= index 1)
               (progn
                 (shepherd-table--source-hidden source (plist-get row :begin)
                                               (plist-get row :line-end) descriptor)
                 (insert (make-string width ?-)))
             (let ((cursor (plist-get row :begin)))
               (cl-loop for cell-tail on cells for cell = (car cell-tail) do
                        (shepherd-table--source-hidden source cursor (plist-get cell :begin) descriptor)
                        (cl-loop for fragments on (shepherd-table--wrap cell width)
                                 for fragment = (car fragments) do
                                 (shepherd-table--emit-source descriptor (plist-get fragment :begin)
                                                             (plist-get fragment :text))
                                 (when (cdr fragments) (insert "\n")))
                        (setq cursor (plist-get cell :end))
                        (when (cdr cell-tail) (insert "\n")))
               (shepherd-table--source-hidden source cursor (plist-get row :line-end) descriptor)))
           (when (< (plist-get row :line-end) (plist-get row :end))
             (shepherd-table--emit-source descriptor (plist-get row :line-end) "\n"))
           (when (and (> index 1) (cdr row-tail)) (insert "\n"))))

(defun shepherd-table--render (source table targets width)
  "Insert a laid-out TABLE from SOURCE within WIDTH, returning its descriptor."
  (let* ((begin (plist-get table :begin))
         (end (plist-get table :end))
         (rows (plist-get table :rows))
         (alignments (plist-get table :alignments))
         (columns (length alignments))
         (natural (make-vector columns 1))
         (minimum (make-vector columns 1))
         (prepared (with-current-buffer source
                     (let ((cell-targets targets))
                       (mapcar
                        (lambda (row)
                          (mapcar
                           (lambda (range)
                             (while (and cell-targets
                                         (< (plist-get (car cell-targets) :start) (car range)))
                               (setq cell-targets (cdr cell-targets)))
                             (shepherd-table--cell range cell-targets))
                           (plist-get row :cells)))
                        rows))))
         ;; `:begin` and `:end` are declared here, as nil, because
         ;; `shepherd-table-install` fills them in with `setf (plist-get ...)`.
         ;; `setf` on a key that is *absent* from a plist cannot work by
         ;; mutation: its expander wraps the form in a `let` that rebinds the
         ;; plist variable, so when the plist is reached through a copy -- a
         ;; text property, a list element -- the new cons is written to a
         ;; binding that is then discarded.  The markers silently stayed nil,
         ;; and copying a table then failed on `marker-position'.
         (descriptor (list :source-begin (1- begin) :source-end (1- end)
                           :source (with-current-buffer source
                                     (buffer-substring-no-properties begin end))
                           :view-begin (point) :view-end nil :width width :runs nil
                           :source-runs nil :begin nil :end nil)))
    (cl-loop for cells in prepared for row-index from 0 unless (= row-index 1) do
             (cl-loop for cell in cells for index from 0 do
                      (aset natural index (max (aref natural index) (plist-get cell :natural)))
                      (aset minimum index (max (aref minimum index) (plist-get cell :minimum)))))
    (if (> (+ (* 3 columns) 1 (apply #'+ (append minimum nil))) width)
        (shepherd-table--render-stacked source rows prepared width descriptor)
      (let ((widths (shepherd-table--budgets natural minimum (- width (* 3 columns) 1))))
        (cl-loop for row in rows for cells in prepared for index from 0 do
                 (if (= index 1)
                     (shepherd-table--render-delimiter source row widths alignments descriptor)
                   (shepherd-table--render-row source row cells widths alignments descriptor)))))
    (setf (plist-get descriptor :view-end) (point)
          (plist-get descriptor :runs) (nreverse (plist-get descriptor :runs)))
    (setf (plist-get descriptor :source-runs)
          (vconcat (sort (copy-sequence (plist-get descriptor :runs))
                         (lambda (a b) (< (aref a 2) (aref b 2))))))
    (add-text-properties (plist-get descriptor :view-begin) (point)
                         (list 'shepherd-table descriptor 'rear-nonsticky t))
    descriptor))

(defun shepherd-table--source-run-index (runs offset)
  "Find the first source-ordered RUNS entry ending after source OFFSET."
  (let ((low 0) (high (length runs)))
    (while (< low high)
      (let* ((index (/ (+ low high) 2))
             (run (aref runs index)))
        (if (<= (+ (aref run 2) (- (aref run 1) (aref run 0))) offset)
            (setq low (1+ index))
          (setq high index))))
    low))

(defun shepherd-table--descriptor-index (descriptors offset)
  "Find the first source-ordered DESCRIPTORS entry ending after OFFSET."
  (let ((low 0) (high (length descriptors)))
    (while (< low high)
      (let ((index (/ (+ low high) 2)))
        (if (<= (plist-get (aref descriptors index) :source-end) offset)
            (setq low (1+ index))
          (setq high index))))
    low))

(defun shepherd-table--mapped-position (descriptors offset)
  "Map zero-based original OFFSET through source-ordered DESCRIPTORS vector."
  (let* ((index (shepherd-table--descriptor-index descriptors offset))
         (descriptor (and (< index (length descriptors)) (aref descriptors index))))
    (cond
     ((and descriptor (>= offset (plist-get descriptor :source-begin)))
      (let* ((local (- offset (plist-get descriptor :source-begin)))
             (runs (plist-get descriptor :source-runs))
             (run (aref runs (shepherd-table--source-run-index runs local))))
        (+ (plist-get descriptor :view-begin) (aref run 0) (- local (aref run 2)))))
     (descriptor
      (+ offset (plist-get descriptor :view-begin) (- (plist-get descriptor :source-begin))))
     ((> index 0)
      (let ((previous (aref descriptors (1- index))))
        (+ offset (plist-get previous :view-end) (- (plist-get previous :source-end)))))
     (t (1+ offset)))))

(defun shepherd-table--target-ranges (descriptors begin end)
  "Map source target BEGIN to END through source-ordered DESCRIPTORS vector."
  (let ((index (shepherd-table--descriptor-index descriptors (1- begin)))
        (cursor begin) ranges)
    (while (and (< index (length descriptors))
                (< (1+ (plist-get (aref descriptors index) :source-begin)) end))
      (let* ((descriptor (aref descriptors index))
             (from (1+ (plist-get descriptor :source-begin)))
             (to (1+ (plist-get descriptor :source-end))))
        (when (< cursor from)
          (push (cons (shepherd-table--mapped-position descriptors (1- cursor))
                      (shepherd-table--mapped-position descriptors (1- from))) ranges))
        (let* ((runs (plist-get descriptor :source-runs))
               (run-index (shepherd-table--source-run-index runs (- (max cursor from) from))))
          (while (and (< run-index (length runs))
                      (< (+ from (aref (aref runs run-index) 2)) end))
            (let* ((run (aref runs run-index))
                   (source (+ from (aref run 2)))
                   (a (max cursor source))
                   (b (min end (+ source (- (aref run 1) (aref run 0)))))
                   (view (+ (plist-get descriptor :view-begin) (aref run 0))))
              (push (cons (+ view (- a source)) (+ view (- b source))) ranges))
            (cl-incf run-index)))
        (setq cursor (min end to)))
      (cl-incf index))
    (when (< cursor end)
      (push (cons (shepherd-table--mapped-position descriptors (1- cursor))
                  (shepherd-table--mapped-position descriptors (1- end))) ranges))
    (sort ranges (lambda (a b) (< (car a) (car b))))))

(defun shepherd-table-layout (targets width &optional prefix buffer)
  "Lay out fontified Markdown in the current buffer within WIDTH.
PREFIX is the inherited line-prefix width, already subtracted from WIDTH;
BUFFER supplies displaying frames and transcript face remappings.
Return (REMAPPED-TARGETS DESCRIPTORS) using 1-based view positions."
  (let* ((shepherd-table--prefix-width (or prefix 0))
         (shepherd-table--view-buffer buffer)
         (shepherd-table--measurement-windows
          (and buffer (cl-delete-duplicates (get-buffer-window-list buffer nil t)
                                            :key #'window-frame :test #'eq)))
         (source (current-buffer))
         (tables (shepherd-table--tables))
         (cursor (point-min)) (table-targets targets) descriptors descriptor-index rendered mapped)
    (when tables
      (with-temp-buffer
        (dolist (table tables)
          (while (and table-targets
                      (< (plist-get (car table-targets) :start) (plist-get table :begin)))
            (setq table-targets (cdr table-targets)))
          (insert (with-current-buffer source
                    (shepherd-table--safe-string cursor (plist-get table :begin))))
          (push (shepherd-table--render source table table-targets width) descriptors)
          (while (and table-targets
                      (< (plist-get (car table-targets) :start) (plist-get table :end)))
            (setq table-targets (cdr table-targets)))
          (setq cursor (plist-get table :end)))
        (insert (with-current-buffer source
                  (shepherd-table--safe-string cursor (point-max))))
        (setq rendered (buffer-string)))
      (setq descriptors (nreverse descriptors))
      (setq descriptor-index (vconcat descriptors))
      (dolist (entry targets)
        (let* ((ranges (shepherd-table--target-ranges
                        descriptor-index (plist-get entry :start) (plist-get entry :end)))
               (anchor (and ranges (plist-get entry :anchor)))
               (mapped-anchor (and anchor
                                   (shepherd-table--mapped-position descriptor-index (1- anchor)))))
          (dolist (range ranges)
            (let ((copy (copy-sequence entry)))
              (setq copy (plist-put copy :start (car range))
                    copy (plist-put copy :end (cdr range)))
              (when mapped-anchor
                (setq copy (plist-put copy :anchor mapped-anchor)))
              (push copy mapped)))))
      (let ((inhibit-modification-hooks t))
        (erase-buffer)
        (insert rendered)))
    (list (if tables (nreverse mapped) targets) descriptors)))

(defun shepherd-table-install (start descriptors)
  "Install DESCRIPTORS' live markers after inserting rendered text at START.
Each descriptor must already carry `:begin`/`:end` keys, created nil where the
descriptor is built.  `setf` on an *absent* plist key rebinds the plist
variable instead of mutating, so when the plist is reached through a list
element the new head is discarded and the marker is lost."
  (dolist (descriptor descriptors)
    (setf (plist-get descriptor :begin)
          (copy-marker (+ start (plist-get descriptor :view-begin) -1)))
    (setf (plist-get descriptor :end)
          (copy-marker (+ start (plist-get descriptor :view-end) -1)))))

(defun shepherd-table--view-source (runs pos at-start)
  "Map view-local POS in RUNS to a source offset.
AT-START non-nil maps a leading edge, in three steps: the run containing POS,
then a run whose view end is exactly POS, then the next run's source start.
The middle step keeps a copy that begins at a run boundary in source order;
the next run can carry a far-ahead offset when a separator was displaced.
With AT-START nil the trailing edge maps the last run ending at or before
POS.  A wrapped row draws its
closing \"|\" early, so a run's source offset can jump far past its
neighbours; the returned offset is a span boundary, and callers clamp
intervals to it rather than filtering runs by order."
  (let (found)
    (dolist (run runs)
      (when (and (not found) (>= pos (aref run 0)) (< pos (aref run 1)))
        (setq found (+ (aref run 2) (- pos (aref run 0))))))
    (unless found
      (if at-start
          ;; A boundary that coincides with a run's view end continues that
          ;; run in source order, which beats the next run's start: around a
          ;; displaced separator the next run carries a source offset far
          ;; ahead, and taking it would invert the span.
          (progn
            (dolist (run runs)
              (when (and (not found) (= pos (aref run 1)))
                (setq found (+ (aref run 2) (- (aref run 1) (aref run 0))))))
            (dolist (run runs)
              (when (and (not found) (>= (aref run 0) pos)) (setq found (aref run 2)))))
        (dolist (run runs)
          (when (not (< pos (aref run 1)))
            (setq found (+ (aref run 2) (- (aref run 1) (aref run 0))))))))
    (or found 0)))

(defun shepherd-table--descriptors (begin end)
  "Return live table descriptors intersecting BEGIN to END, in view order."
  (let ((pos begin) descriptors)
    (while (< pos end)
      (when-let* ((descriptor (get-text-property pos 'shepherd-table)))
        (unless (memq descriptor descriptors) (push descriptor descriptors)))
      (setq pos (next-single-property-change pos 'shepherd-table nil end)))
    (nreverse descriptors)))

(defun shepherd-table-copy (begin end &optional delete)
  "Copy BEGIN to END as property-free original Markdown, optionally DELETE.
Normal substring extraction retains deletion and read-only protection;
source descriptors omit view-only table characters."
  (substring-no-properties (shepherd-table--copy begin end delete)))

(defun shepherd-table--copy (begin end &optional delete)
  "Apply Emacs's legacy wrappers to original source selected by BEGIN and END.
Wrappers retain their normal order, global-hook splicing, and control over
whether and how often extraction and DELETE reach the innermost operation."
  ;; The native wrapper macro needs the hook symbol to splice its global
  ;; value at a local `t' sentinel.  Keep that symbol, but isolate the read of
  ;; this legacy extension point; the modern function slot is our caller.
  (cl-symbol-macrolet
      ((filter-buffer-substring-functions
        (symbol-value 'filter-buffer-substring-functions)))
    (subr--with-wrapper-hook-no-warnings
      filter-buffer-substring-functions (begin end delete)
      (shepherd-table--source-substring begin end delete))))

(defun shepherd-table--source-substring (begin end &optional delete)
  "Extract source bytes selected by BEGIN to END and optionally DELETE.
Whole tables retain every byte; partial selections omit view-only characters."
  (let* ((a (min begin end)) (b (max begin end))
         (descriptors (shepherd-table--descriptors a b)) pieces)
    (if (null descriptors)
        (if delete
            (save-excursion
              (goto-char begin)
              (delete-and-extract-region begin end))
          (buffer-substring begin end))
      (dolist (descriptor descriptors)
        (let* ((from (marker-position (plist-get descriptor :begin)))
               (to (marker-position (plist-get descriptor :end)))
               (start (max a from)) (finish (min b to))
               (source (plist-get descriptor :source)) intervals)
          (if (and (<= a from) (>= b to))
              (setq intervals (list (cons 0 (length source))))
            (let* ((runs (plist-get descriptor :runs))
                   (lo (shepherd-table--view-source runs (- start from) t))
                   (hi (shepherd-table--view-source runs (- finish from) nil))
                   ;; Runs are not source-ordered around a displaced separator,
                   ;; so the two edges can disagree in direction.  An inverted
                   ;; span would clamp every interval away and emit an empty
                   ;; copy, which is worse than keeping the view-selected runs;
                   ;; the run-level view intersection is already exact there.
                   (span (<= lo hi)))
              (dolist (run runs)
                (let ((x (max (- start from) (aref run 0)))
                      (y (min (- finish from) (aref run 1))))
                  (when (< x y)
                    (let ((a (+ (aref run 2) (- x (aref run 0))))
                          (b (+ (aref run 2) (- y (aref run 0)))))
                      (when span
                        (setq a (max a lo) b (min b hi)))
                      (when (< a b) (push (cons a b) intervals))))))))
          (push (list (- start a) (- finish a)
                      (mapconcat (lambda (range) (substring source (car range) (cdr range)))
                                 (sort intervals (lambda (x y) (< (car x) (car y)))) ""))
                pieces)))
      (let ((ordinary (if delete
                          (save-excursion
                            (goto-char begin)
                            (delete-and-extract-region begin end))
                        (buffer-substring begin end)))
            (cursor 0) chunks)
        (dolist (piece (nreverse pieces))
          (push (substring ordinary cursor (nth 0 piece)) chunks)
          (push (nth 2 piece) chunks)
          (setq cursor (nth 1 piece)))
        (push (substring ordinary cursor) chunks)
        (apply #'concat (nreverse chunks))))))

(defun shepherd-table-source-offset (start pos)
  "Map buffer POS to an original source offset relative to body START."
  (let ((delta 0) found)
    (dolist (descriptor (shepherd-table--descriptors start (min (point-max) (1+ pos))))
      (let* ((begin (marker-position (plist-get descriptor :begin)))
             (end (marker-position (plist-get descriptor :end)))
             (length (length (plist-get descriptor :source))))
        (if (>= pos end)
            (cl-incf delta (- (- end begin) length))
          (when (>= pos begin)
            (let ((local (- pos begin)) (nearest nil) (distance most-positive-fixnum))
              (dolist (run (plist-get descriptor :runs))
                (let* ((x (aref run 0)) (y (aref run 1))
                       (d (cond ((< local x) (- x local))
                                ((>= local y) (- local y)) (t 0))))
                  (when (< d distance)
                    (setq distance d
                          nearest (+ (aref run 2) (max 0 (min (- y x) (- local x))))))))
              (setq found (+ (- begin start delta) (or nearest 0))))))))
    (or found (- pos start delta))))

(defun shepherd-table-view-position (start offset &optional end)
  "Map original source OFFSET from body START into the current view.
END optionally limits the body; generated table characters have no offsets."
  (let ((delta 0) found)
    (dolist (descriptor (shepherd-table--descriptors start (or end (point-max))))
      (let* ((begin (marker-position (plist-get descriptor :begin)))
             (finish (marker-position (plist-get descriptor :end)))
             (source-begin (- begin start delta))
             (length (length (plist-get descriptor :source))))
        (cond
         ((>= offset (+ source-begin length))
          (cl-incf delta (- (- finish begin) length)))
         ((and (not found) (>= offset source-begin))
          (let* ((local (- offset source-begin))
                 (runs (plist-get descriptor :source-runs))
                 (index (shepherd-table--source-run-index runs local)))
            (when (< index (length runs))
              (let ((run (aref runs index)))
                (when (>= local (aref run 2))
                  (setq found (+ begin (aref run 0) (- local (aref run 2))))))))))))
    (max start (min (or end (point-max)) (or found (+ start offset delta))))))

(provide 'shepherd-table)
;;; shepherd-table.el ends here
