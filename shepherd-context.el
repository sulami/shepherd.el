;;; shepherd-context.el --- Pick context for a question at point  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'shepherd-transcript)
(require 'magit-section)
(require 'thingatpt)

(declare-function dired-get-marked-files "dired")
(declare-function backtrace-get-frame-start "backtrace")
(declare-function backtrace-get-frame-end "backtrace")
(declare-function flymake-diagnostics "flymake")
(declare-function flymake-diagnostic-text "flymake")
(declare-function flycheck-overlay-errors-at "flycheck")
(declare-function flycheck-error-message "flycheck")

(defun shepherd-context--extract (beg end &optional label explicit)
  "Return labelled accessible text between BEG and END.
Bound implicit excerpts around point.  Never truncate an EXPLICIT selection."
  (let ((start (max (point-min) beg)) (stop (min (point-max) end)))
    (when (< start stop)
      (when (and (not explicit) (> (- stop start) 8000))
        (setq start (max start (min (- stop 8000) (- (point) 4000)))
              stop (+ start 8000)
              label (concat (or label "") " excerpt")))
      (let ((text (substring-no-properties
                   (if explicit (funcall region-extract-function nil)
                     (filter-buffer-substring start stop)))))
        (unless (string-blank-p text)
          (cons (format "%s:%d-%d%s" (if buffer-file-name (abbreviate-file-name buffer-file-name)
                                         (buffer-name))
                        (line-number-at-pos start t) (line-number-at-pos (1- stop) t)
                        (if label (concat " " label) ""))
                text))))))

(defun shepherd-context--diagnostics ()
  "Return diagnostics overlapping point, if a checker is active."
  (or (and (bound-and-true-p flymake-mode)
           (mapcar #'flymake-diagnostic-text (flymake-diagnostics (point))))
      (and (bound-and-true-p flycheck-mode)
           (mapcar #'flycheck-error-message (flycheck-overlay-errors-at (point))))))

(defun shepherd-context--section ()
  "Capture the current Magit section with its file or revision."
  (when-let* ((section (magit-current-section))
              (parent (oref section parent)))
    (let ((type (oref section type))
          (value (oref section value)))
      (when (eq type 'hunk) (setq value (oref parent value)))
      (shepherd-context--extract (oref section start) (oref section end)
                                 (format "%s %s" type (if (stringp value) value ""))))))

(defun shepherd-context-at-point ()
  "Return a (LABEL . TEXT) attachment for the region or object at point.
Use the accessible, possibly unsaved buffer contents, never the file on disk."
  (save-excursion
    (save-match-data
      (or (cond
           ((use-region-p)
            (shepherd-context--extract (region-beginning) (region-end) "selection" t))
           ((derived-mode-p 'dired-mode)
            (let ((paths (dired-get-marked-files)))
              (cons (format "Dired: %d paths" (length paths)) (string-join paths "\n"))))
           ((derived-mode-p 'shepherd-mode 'shepherd-activity-mode)
            (when-let* ((block (shepherd-block-at (point)))
                        (bounds (shepherd--block-region block)))
              (shepherd-context--extract (car bounds) (cdr bounds)
                                         (symbol-name (shepherd-block-kind block)))))
           ((derived-mode-p 'magit-mode) (shepherd-context--section))
           ((derived-mode-p 'backtrace-mode)
            (when-let* ((beg (backtrace-get-frame-start)) (end (backtrace-get-frame-end)))
              (shepherd-context--extract beg end "frame")))
           ((derived-mode-p 'compilation-mode)
            ;; Keep the compiler's own path, column and diagnostic together.
            (shepherd-context--extract (line-beginning-position) (line-end-position) "compilation"))
           (t
            (if-let* ((messages (shepherd-context--diagnostics)))
                (cons (format "%s:%d diagnostic" (or buffer-file-name (buffer-name))
                              (line-number-at-pos nil t))
                      (concat (string-join messages "\n") "\n"
                              (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
              (when-let* (((derived-mode-p 'prog-mode))
                          (bounds (bounds-of-thing-at-point 'defun)))
                (shepherd-context--extract (car bounds) (cdr bounds) "definition")))))
          (unless (use-region-p)
            (shepherd-context--extract (line-beginning-position) (line-end-position)))))))

(provide 'shepherd-context)
;;; shepherd-context.el ends here
