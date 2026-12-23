;;; shepherd-context-tests.el --- Selection and mode-specific prompts  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'shepherd)
(require 'compile)
(ert-deftest shepherd-context-rectangle-excludes-other-columns ()
  (with-temp-buffer
    (insert "ab secret\ncd secret")
    (goto-char (point-min))
    (let ((transient-mark-mode t))
      (push-mark (point) nil t)
      (rectangle-mark-mode 1)
      (forward-line 1)
      (forward-char 2)
      (should (equal (cdr (shepherd-context-at-point)) "ab\ncd")))))

(require 'dired)

(ert-deftest shepherd-context-selection-definition-and-narrowing ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun first () 1)\n(defun second ()\n  (+ 2 3))\n")
    (search-backward "2 3")
    (should (equal (string-trim (cdr (shepherd-context-at-point))) "(defun second ()\n  (+ 2 3))"))
    (let ((transient-mark-mode t))
      (push-mark (+ 3 (point)) nil t)
      (should (equal (cdr (shepherd-context-at-point)) "2 3"))
      (deactivate-mark))
    (narrow-to-region (line-beginning-position) (line-end-position))
    (should-not (string-search "defun" (cdr (shepherd-context-at-point))))))

(ert-deftest shepherd-context-compilation-and-dired ()
  (with-temp-buffer
    (insert "foo.rs:4:5: error: expected a name\nother error")
    (goto-char (point-min))
    (compilation-mode)
    (should (equal (cdr (shepherd-context-at-point)) "foo.rs:4:5: error: expected a name")))
  (with-temp-buffer
    (dired-mode default-directory)
    (cl-letf (((symbol-function 'dired-get-marked-files) (lambda () '("/a" "/b"))))
      (should (equal (cdr (shepherd-context-at-point)) "/a\n/b")))))

(ert-deftest shepherd-context-long-input-and-empty-line ()
  (with-temp-buffer
    (should-not (shepherd-context-at-point))
    (insert (make-string 9000 ?x) "end")
    (should (string-suffix-p "end" (cdr (shepherd-context-at-point))))
    (should (string-search "excerpt" (car (shepherd-context-at-point))))
    (let ((transient-mark-mode t))
      (push-mark (point-min) nil t)
      (should (equal (cdr (shepherd-context-at-point)) (buffer-string))))))

(provide 'shepherd-context-tests)
;;; shepherd-context-tests.el ends here
