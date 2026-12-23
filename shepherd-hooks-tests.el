;;; shepherd-hooks-tests.el --- Public extension hook tests  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'shepherd)

(defun shepherd-hooks-tests--session (&optional status)
  "Return a test session with STATUS."
  (shepherd-session--create :id "hook-session" :cwd temporary-file-directory
                            :status (or status 'busy)))

(ert-deftest shepherd-turn-started-hook-runs-once-for-a-sent-turn-and-isolates-errors ()
  (let* ((session (shepherd-hooks-tests--session 'idle))
         (calls nil)
         (sent t)
         (request-id nil)
         (shepherd-turn-started-hook
          (list (lambda (_session) (error "extension broke"))
                (lambda (owner) (push owner calls))))
         (shepherd-turn-hook nil)
         (shepherd-turn-finished-hook nil)
         (shepherd-generate-titles nil))
    (cl-letf (((symbol-function 'shepherd--send-raw)
               (lambda (_session message)
                 (when sent
                   (setq request-id (alist-get 'id message))
                   t))))
      (shepherd-send-prompt session "First")
      (should (equal calls (list session)))
      (shepherd--handle-response
       session request-id '((result . ((stopReason . "end_turn")))))
      (should (equal calls (list session)))
      (shepherd-send-prompt session "Second")
      (should (= (length calls) 2))
      (shepherd--handle-response
       session request-id '((result . ((stopReason . "end_turn")))))
      (should (= (length calls) 2))
      (setq sent nil)
      (should-not (shepherd-send-prompt session "Never sent"))
      (should (= (length calls) 2)))))

(ert-deftest shepherd-file-edit-and-tool-failed-hooks-dedupe-and-skip-replay ()
  (let* ((session (shepherd-hooks-tests--session 'starting))
         (edits nil)
         (failures nil)
         (content (vector '((type . "diff") (path . "file.el")
                            (oldText . "old") (newText . "new"))))
         (shepherd-file-edit-reported-hook
          (list (lambda (_session _diff) (error "edit hook broke"))
                (lambda (_session diff) (push diff edits))))
         (shepherd-tool-failed-hook
          (list (lambda (_session _block) (error "tool hook broke"))
                (lambda (_session block) (push block failures))))
         (shepherd-turn-hook nil))
    ;; Stored-session replay must not notify extensions.
    (shepherd--apply-update
     session '((sessionUpdate . "tool_call") (toolCallId . "replayed")
               (title . "Edit") (kind . "edit") (status . "pending")))
    (shepherd--apply-update
     session `((sessionUpdate . "tool_call_update") (toolCallId . "replayed")
               (status . "completed") (content . ,content)))
    (should-not edits)
    (should-not failures)
    (setf (shepherd-session-status session) 'busy)
    (shepherd--apply-update
     session '((sessionUpdate . "tool_call") (toolCallId . "live")
               (title . "Edit") (kind . "edit") (status . "pending")))
    (let ((update `((sessionUpdate . "tool_call_update") (toolCallId . "live")
                    (status . "completed") (content . ,content))))
      (shepherd--apply-update session update)
      (should (= (length edits) 1))
      (should (equal (plist-get (car edits) :path) "file.el"))
      (shepherd--apply-update session update)
      (should (= (length edits) 1)))
    (shepherd--apply-update
     session '((sessionUpdate . "tool_call_update") (toolCallId . "live")
               (status . "failed")))
    (should (= (length failures) 1))
    (should (eq (shepherd-block-kind (car failures)) 'tool))
    (should (equal (shepherd-block-status (car failures)) "failed"))
    (shepherd--apply-update
     session '((sessionUpdate . "tool_call_update") (toolCallId . "live")
               (status . "failed")))
    (should (= (length failures) 1))))

(ert-deftest shepherd-permission-requested-hook-runs-once-and-isolates-errors ()
  (let* ((session (shepherd-hooks-tests--session 'busy))
         (requests nil)
         (replies nil)
         (shepherd-permission-action 'approve)
         (shepherd-permission-requested-hook
          (list (lambda (_session _params) (error "permission hook broke"))
                (lambda (_session params) (push params requests)))))
    (cl-letf (((symbol-function 'shepherd--send-raw)
               (lambda (_session message) (push message replies) t)))
      (let ((params '((sessionId . "hook-session")
                      (toolCall . ((toolCallId . "call") (title . "Run tests")))
                      (options . [((optionId . "allow") (kind . "allow_once"))]))))
        (shepherd--answer-permission session `((id . 1) (params . ,params)))
        (should (= (length requests) 1))
        (should (equal (alist-get 'toolCall (car requests))
                       '((toolCallId . "call") (title . "Run tests"))))
        (should (= (length replies) 1)))
      (shepherd--answer-permission
       session '((id . 2) (params . ((sessionId . "other")
                                     (options . [((optionId . "allow")
                                                  (kind . "allow_once"))])))))
      (should (= (length requests) 1))
      (should (= (length replies) 2)))))

(ert-deftest shepherd-cost-threshold-hook-crosses-once-and-skips-replay ()
  (let* ((session (shepherd-hooks-tests--session 'starting))
         (crossed nil)
         (shepherd-cost-threshold 5)
         (shepherd--cost-threshold-fired (make-hash-table :test #'eq :weakness 'key))
         (shepherd-cost-threshold-hook
          (list (lambda (&rest _) (error "cost hook broke"))
                (lambda (owner amount currency)
                  (push (list owner amount currency) crossed)))))
    (cl-letf (((symbol-function 'shepherd--refresh-display) #'ignore)
              ((symbol-function 'shepherd-view-state-changed) #'ignore))
      (shepherd--apply-update
       session '((sessionUpdate . "usage_update") (used . 1)
                 (cost . ((amount . 10.0) (currency . "USD")))))
      (should-not crossed)
      (setf (shepherd-session-status session) 'busy)
      (shepherd--apply-update
       session '((sessionUpdate . "usage_update") (used . 2)
                 (cost . ((amount . 2.0) (currency . "USD")))))
      (should-not crossed)
      (shepherd--apply-update
       session '((sessionUpdate . "usage_update") (used . 3)
                 (cost . ((amount . 6.0) (currency . "USD")))))
      (should (= (length crossed) 1))
      (pcase-let ((`(,owner ,amount ,currency) (car crossed)))
        (should (eq owner session))
        (should (= amount 6.0))
        (should (equal currency "USD")))
      (shepherd--apply-update
       session '((sessionUpdate . "usage_update") (used . 4)
                 (cost . ((amount . 8.0) (currency . "USD")))))
      (shepherd--apply-update
       session '((sessionUpdate . "usage_update") (used . 5)
                 (cost . ((amount . 1.0) (currency . "USD")))))
      (shepherd--apply-update
       session '((sessionUpdate . "usage_update") (used . 6)
                 (cost . ((amount . 7.0) (currency . "USD")))))
      (should (= (length crossed) 1)))))

(ert-deftest shepherd-turn-finished-hook-isolates-extension-errors ()
  (let* ((session (shepherd-hooks-tests--session 'busy))
         (finished nil)
         (shepherd-turn-finished-hook
          (list (lambda (_session) (error "finished hook broke"))
                (lambda (owner) (push owner finished))))
         (shepherd-turn-hook nil)
         (shepherd-turn-started-hook nil))
    (cl-letf (((symbol-function 'shepherd-view-state-changed) #'ignore)
              ((symbol-function 'shepherd-view-block-finished) #'ignore)
              ((symbol-function 'shepherd-view-refresh) #'ignore))
      (shepherd--prompt-replied
       session '((result . ((stopReason . "end_turn")))) nil)
      (should (eq (car finished) session))
      (should (eq (shepherd-session-status session) 'idle)))))

(provide 'shepherd-hooks-tests)
;;; shepherd-hooks-tests.el ends here
