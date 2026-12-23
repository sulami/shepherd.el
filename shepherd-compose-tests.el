;;; shepherd-compose-tests.el --- Draft and attachment tests  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'shepherd)

(ert-deftest shepherd-compose-draft-and-attachments ()
  (save-window-excursion
    (let* ((source (generate-new-buffer "compose source"))
           (session (shepherd-session--create :title "Draft" :cwd default-directory
                                              :status 'busy :prompt-buffers (list source)))
           (shepherd--compose-drafts (make-hash-table :test #'eq))
           (buffer (shepherd-compose session)))
      (unwind-protect
          (progn
            (insert "first\nsecond")
            (call-interactively (key-binding (kbd "C-c C-k")))
            (should-not (shepherd-session-queued-steer session))
            (should (eq buffer (shepherd-compose session)))
            (kill-buffer buffer)
            (setq buffer (shepherd-compose session))
            (should (equal (buffer-string) "first\nsecond"))
            (should (string-search (buffer-name source) (shepherd-compose--header)))
            (with-current-buffer source (insert "unsaved"))
            (shepherd-compose-send)
            (with-current-buffer source (insert " later"))
            (let ((queued (shepherd-session-queued-steer session)))
              (should (equal (shepherd--queued-prompt-text queued) "first\nsecond"))
              (should (equal (cdar (shepherd--queued-prompt-attachments queued)) "unsaved")))
            (shepherd-compose session)
            (should (zerop (buffer-size)))
            (shepherd-attach-buffer source)
            (insert "/status")
            (shepherd-compose-send)
            (should (equal (shepherd-session-prompt-buffers session) (list source)))
            (shepherd-compose session)
            (insert "retry")
            (kill-buffer source)
            (should-error (shepherd-compose-send) :type 'user-error)
            (should (equal "retry" (buffer-string))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (when (buffer-live-p source) (kill-buffer source))))))

(provide 'shepherd-compose-tests)
;;; shepherd-compose-tests.el ends here
