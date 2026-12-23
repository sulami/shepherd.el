;;; shepherd-harness-tests.el --- Harness selection and isolation  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'shepherd)

(ert-deftest shepherd-harness-identity-survives-default-changes ()
  "The same opaque session ID can be live and stored with different agents."
  (let ((shepherd--sessions nil)
        (shepherd--recorded-cache nil)
        (shepherd-agent-command nil)
        (shepherd-default-harness 'omp)
        (shepherd--renamed (make-hash-table :test #'equal))
        (shepherd-turn-hook nil))
    (cl-letf (((symbol-function 'shepherd--spawn-process) #'ignore)
              ((symbol-function 'shepherd--handshake) #'ignore))
      (dolist (id '(omp claude-code codex opencode copilot pi))
        (setq shepherd-default-harness id)
        (let* ((session (shepherd-start temporary-file-directory nil "shared"))
               (command (shepherd-session-agent-command session)))
          (setf (shepherd-session-status session) 'idle
                (shepherd-session-title session) (symbol-name id))
          (push (list command (float-time) (list :id "shared" :title (symbol-name id)))
                shepherd--recorded-cache)))
      (dolist (id '(omp claude-code codex opencode copilot pi))
        (setq shepherd-default-harness id)
        (let ((session (shepherd-live-session-for "shared")))
          (should (equal (shepherd-session-title session) (symbol-name id)))
          (should (equal (plist-get (car (shepherd-recorded)) :title) (symbol-name id)))
          (unless (eq id 'omp)
            (should-not (shepherd-session-approval session))
            (should-not (shepherd--omp-p (shepherd-session-agent-command session)))))))))

(ert-deftest shepherd-harness-local-selection-and-explicit-override ()
  (let ((shepherd-default-harness 'codex)
        (shepherd-agent-command nil))
    (with-temp-buffer
      (setq-local shepherd-default-harness 'copilot)
      (should (equal (shepherd--snapshot-agent-command) '("copilot" "--acp" "--stdio")))
      (setq-local shepherd-agent-command '("custom" "--stdio"))
      (shepherd--with-agent-command (shepherd-harness-command 'omp)
        (should (shepherd--omp-p (shepherd--snapshot-agent-command))))
      (should (equal (shepherd--configured-command) '("custom" "--stdio"))))
    (should (equal (shepherd--configured-command) '("codex-acp")))
    (setq shepherd-default-harness 'unknown)
    (should-error (shepherd--snapshot-agent-command) :type 'user-error)))

(ert-deftest shepherd-harness-configure-extra-option ()
  "Expose advertised controls beyond model, effort and mode by their wire IDs."
  (let ((shepherd--session (shepherd-session--create
                            :id "chat" :status 'idle :agent-command '("claude-agent-acp")))
        request)
    (shepherd--store-config-options
     shepherd--session
     '[((id . "speed-flag") (name . "Fast") (type . "boolean") (currentValue . t))])
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (let ((items (all-completions "" table)))
                   (or (car (member "Off" items)) (car items)))))
              ((symbol-function 'shepherd--send-raw)
               (lambda (_ message) (setq request message))))
      (call-interactively #'shepherd-configure-session)
      (should (equal (alist-get 'method request) "session/set_config_option"))
      (let ((params (alist-get 'params request)))
        (should (equal (alist-get 'configId params) "speed-flag"))
        (should (eq (alist-get 'value params) :false))))))

(provide 'shepherd-harness-tests)
;;; shepherd-harness-tests.el ends here
