;;; shepherd-inventory-tests.el --- ACP history regression tests  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'shepherd)

(defmacro shepherd-inventory-tests--isolated (&rest body)
  "Run BODY with private names, processes and inventory."
  (declare (indent 0) (debug t))
  `(let* ((directory (make-temp-file "shepherd-inventory-test-" t))
          (shepherd-names-file (expand-file-name "names.el" directory))
          (shepherd-sessions-root (expand-file-name "omp-store" directory))
          (shepherd--session-file-cache nil)
          (shepherd--session-file-stamp 0)
          (shepherd--renamed (make-hash-table :test #'equal))
          (shepherd--title-targets (make-hash-table :test #'eq))
          (shepherd--recorded-cache nil)
          (shepherd--sessions nil)
          (shepherd-delete-timeout 3)
          (shepherd-list-timeout 3))
     (unwind-protect (progn ,@body)
       (dolist (session (copy-sequence shepherd--sessions))
         (shepherd-stop session))
       (delete-directory directory t))))

(defun shepherd-inventory-tests--command (log capabilities first &optional second third deletion)
  "Return an ACP test command logging starts in LOG and serving canned replies.
CAPABILITIES, FIRST, SECOND and THIRD are JSON results; DELETION is a
JSON-RPC reply fragment (result or error) for the session named shared."
  (list "/bin/sh" "-c"
        (concat "printf 'started\\n' >> \"$1\"\n"
                "while IFS= read -r line; do\n"
                "  case \"$line\" in\n"
                "    *'\"method\":\"initialize\"'*)\n"
                "      case \"$line\" in\n"
                "        *'\"clientCapabilities\":{}'*) reply='\"result\":'$2 ;;\n"
                "        *) exit 1 ;;\n"
                "      esac\n"
                "      printf '%s\\n' '{\"jsonrpc\":\"2.0\",\"method\":\"_test/notification\"}'\n"
                "      printf '%s\\n' '{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"_test/request\"}'\n"
                "      IFS= read -r response || exit 1\n"
                "      case \"$response\" in *'\"id\":1'*'\"code\":-32601'*) ;; *) exit 1 ;; esac ;;\n"
                "    *'\"method\":\"session/list\"'*'\"cursor\":\"page-two\"'*) reply='\"result\":'$4 ;;\n"
                "    *'\"method\":\"session/list\"'*'\"cursor\":\"page-three\"'*) reply='\"result\":'$5 ;;\n"
                "    *'\"method\":\"session/list\"'*) reply='\"result\":'$3 ;;\n"
                "    *'\"method\":\"session/delete\"'*'\"sessionId\":\"shared\"'*) reply=$6 ;;\n"
                "    *) exit 1 ;;\n"
                "  esac\n"
                "  id=${line#*'\"id\":'}; id=${id%%[!0-9]*}\n"
                "  printf '{\"jsonrpc\":\"2.0\",\"id\":%s,%s}\\n' \"$id\" \"$reply\"\n"
                "done\n")
        "shepherd-test-agent" log capabilities first (or second "") (or third "") (or deletion "")))

(ert-deftest shepherd-inventory-negotiates-and-isolates-paginated-history ()
  "Keep history per command, including an empty but supported inventory."
  (shepherd-inventory-tests--isolated
    (let* ((log (expand-file-name "agent-starts" directory))
           (capable "{\"protocolVersion\":1,\"agentCapabilities\":{\"sessionCapabilities\":{\"list\":{}}}}")
           (cwd (expand-file-name "shepherd-title-legitimate" temporary-file-directory))
           (first (json-serialize
                   `((sessions . [((sessionId . "first") (cwd . ,cwd) (title . "ACP title"))])
                     (nextCursor . "page-two"))))
           (full (shepherd-inventory-tests--command
                  log capable first "{\"sessions\":[],\"nextCursor\":\"page-three\"}"
                  "{\"sessions\":[{\"sessionId\":\"unnamed\",\"cwd\":\"/\",\"updatedAt\":\"2026-01-01T00:00:00Z\"}],\"nextCursor\":null}"))
           (empty (shepherd-inventory-tests--command log capable "{\"sessions\":[]}"))
           (unsupported (shepherd-inventory-tests--command log "{\"protocolVersion\":1}" first))
           (shepherd-agent-command full))
      (setf (nth 3 full) (copy-sequence (nth 3 full)))
      (cl-letf (((symbol-function 'shepherd-stored-title)
                 (lambda (&rest _) (ert-fail "Read from the omp transcript store"))))
        (let ((history (shepherd-recorded)))
          (should (equal (mapcar (lambda (entry) (plist-get entry :id)) history)
                         '("unnamed" "first")))
          (should (equal (mapcar (lambda (entry) (plist-get entry :title)) history)
                         '("" "ACP title")))
          (dolist (command (list unsupported empty))
            (let ((shepherd-agent-command command))
              (should-not (shepherd--recorded-last))
              (should-not (shepherd--recorded-fetched-p))
              (should-not (shepherd-recorded))
              (should (shepherd--recorded-fetched-p))
              (should-not (shepherd-recorded))))
          (let ((shepherd-agent-command nil))
            (should-not (shepherd--recorded-last)))
          (should (equal (shepherd-recorded) history))
          (let ((original (mapcar #'copy-sequence full))
                (uncached (shepherd-agent-sessions)))
            (aset (nth 3 full) 0 ?X)
            (should (equal (plist-get (car uncached) :agent-command) original))
            (should-not (shepherd--recorded-last))
            (let ((shepherd-agent-command original))
              (should (equal (shepherd--recorded-last) history))
              (should (equal (plist-get (car history) :agent-command) original))))))
      (with-temp-buffer
        (insert-file-contents log)
        (should (equal (buffer-string) "started\nstarted\nstarted\nstarted\n"))))))

(ert-deftest shepherd-inventory-local-names-survive-reload-per-agent ()
  "Equal session IDs do not share a name; clearing restores the live title."
  (shepherd-inventory-tests--isolated
    (let* ((command '("acp-agent" "--token" "secret-test-value"))
           (shepherd-agent-command '("some-other-agent"))
           (omp (shepherd-session--create :id "shared" :cwd directory))
           (custom (shepherd-session--create :id "shared" :cwd directory
                                             :agent-command command)))
      (shepherd-rename-session omp "omp name")
      (shepherd-rename-session custom "custom name")
      (with-temp-buffer
        (insert-file-contents shepherd-names-file)
        (should-not (search-forward "secret-test-value" nil t)))
      (let ((shepherd--renamed (make-hash-table :test #'equal))
            (stored-omp (shepherd-session--create :id "shared" :cwd directory))
            (stored-custom (shepherd-session--create :id "shared" :cwd directory
                                                     :agent-command (copy-sequence command)))
            (other (shepherd-session--create :id "shared" :cwd directory
                                             :agent-command shepherd-agent-command)))
        (shepherd--load-names)
        (mapc #'shepherd--restore-rename (list stored-omp stored-custom other))
        (should (equal (shepherd-session-title stored-omp) "omp name"))
        (should (equal (shepherd-session-title stored-custom) "custom name"))
        (should-not (shepherd-session-title other))
        (let* ((entry (shepherd--recorded-entry '((sessionId . "shared") (title . "Initial ACP title"))
                                                 command (shepherd--name-scope command)))
               (shepherd--recorded-cache (list (list command (float-time) entry))))
          (shepherd--note-agent-title stored-custom "Updated ACP title")
          (should (equal (shepherd-session-title stored-custom) "custom name"))
          (should (equal (plist-get entry :title) "custom name"))
          (should (equal (plist-get entry :agent-title) "Updated ACP title"))
          (should (equal (shepherd-rename-session stored-custom "") "Updated ACP title"))
          (should (equal (plist-get entry :title) "Updated ACP title"))
          (shepherd--note-agent-title stored-custom nil)
          (should (equal (plist-get entry :title) "")))
        (let ((shepherd--renamed (make-hash-table :test #'equal))
              (reopened (shepherd-session--create :id "shared" :cwd directory
                                                  :agent-command command)))
          (shepherd--load-names)
          (shepherd--restore-rename reopened)
          (should-not (shepherd-session-title reopened))
          (should (equal (gethash "shared" shepherd--renamed) "omp name")))))))

(ert-deftest shepherd-inventory-custom-delete-negotiates-before-touching-live-state ()
  "ACP failure is non-destructive; success only removes the matching agent's data."
  (dolist (case '((absent "{}" "\"result\":{}")
                  (null "{\"delete\":null}" "\"result\":{}")
                  (failure "{\"delete\":{}}" "\"error\":{\"code\":-32603,\"message\":\"store refused\",\"data\":\"reason\"}")
                  (success "{\"delete\":{}}" "\"result\":{}")
                  (already-absent "{\"delete\":{}}" "\"error\":{\"code\":-32002,\"message\":\"not found\"}")))
    (shepherd-inventory-tests--isolated
      (let* ((scenario (nth 0 case))
             (capabilities (concat "{\"protocolVersion\":1,\"agentCapabilities\":{\"sessionCapabilities\":"
                                   (nth 1 case) "}}"))
             (command (shepherd-inventory-tests--command
                       (expand-file-name "agent-starts" directory) capabilities ""
                       nil nil (nth 2 case)))
             (shepherd-agent-command command)
             (id "shared")
             (omp (shepherd-session--create :id id :cwd directory :status 'idle))
             (custom (shepherd-session--create :id id :cwd directory :status 'idle
                                               :agent-command command))
             (now (float-time))
             (builtin-entry (list :id id :title "omp name"))
             (custom-entry (list :id id :title "custom name"))
             (shepherd--recorded-cache (list (list nil now builtin-entry)
                                             (list command now custom-entry)))
             confirmed)
        (dolist (session (list omp custom))
          (push session shepherd--sessions)
          (setf (shepherd-session-process session)
                (make-pipe-process :name "delete-fixture" :noquery t)))
        (shepherd-rename-session omp "omp name")
        (shepherd-rename-session custom "custom name")
        (let ((confirm (lambda () (setq confirmed t))))
          (pcase scenario
            ((or 'absent 'null)
             (should-error (shepherd--delete-session-data id directory command confirm)
                           :type 'user-error)
             (should-not confirmed))
            ('failure
             (let ((err (should-error (shepherd--delete-session-data id directory command confirm))))
               (should (string-match-p "store refused" (error-message-string err))))
             (should confirmed))
            (_ (should (shepherd--delete-session-data id directory command confirm))
               (should confirmed))))
        (should (process-live-p (shepherd-session-process omp)))
        (should (equal (cdr (shepherd--recorded-snapshot nil)) (list builtin-entry)))
        (let ((deleted (memq scenario '(success already-absent)))
              (shepherd--renamed (make-hash-table :test #'equal)))
          (shepherd--load-names)
          (should (equal (gethash id shepherd--renamed) "omp name"))
          (if deleted
              (progn
                (should-not (process-live-p (shepherd-session-process custom)))
                (should-not (shepherd--recorded-last))
                (should-not (gethash (shepherd--session-name-key custom) shepherd--renamed)))
            (should (process-live-p (shepherd-session-process custom)))
            (should (equal (shepherd--recorded-last) (list custom-entry)))
            (should (equal (gethash (shepherd--session-name-key custom) shepherd--renamed)
                           "custom name"))))))))

(ert-deftest shepherd-inventory-title-worker-uses-session-agent-not-current-default ()
  "A custom session never starts a title worker; an existing omp session still can."
  (shepherd-inventory-tests--isolated
    (let* ((shepherd-agent-command '("/no-such-test-agent"))
           (shepherd-executable (expand-file-name "title-agent" directory))
           (omp (shepherd-session--create :id "omp" :cwd directory))
           (custom (shepherd-session--create :id "custom" :cwd directory
                                             :agent-command shepherd-agent-command))
           worker)
      (with-temp-file shepherd-executable
        (insert "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"))
      (set-file-modes shepherd-executable #o700)
      (unwind-protect
          (progn
            (should-not (shepherd-request-title custom "Custom prompt"))
            (setq worker (shepherd-request-title omp "omp prompt"))
            (should (and worker (process-live-p (shepherd-session-process worker)))))
        (when worker (shepherd--title-finish worker))))))

(provide 'shepherd-inventory-tests)
;;; shepherd-inventory-tests.el ends here
