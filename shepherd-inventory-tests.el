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
          (shepherd--recorded-refreshes (make-hash-table :test #'equal))
          (shepherd--recorded-refresh-errors (make-hash-table :test #'equal))
          (shepherd--sessions nil)
          (shepherd-delete-timeout 3)
          (shepherd-list-timeout 3))
     (unwind-protect (progn ,@body)
       (maphash (lambda (command _job) (shepherd--cancel-recorded-refresh command))
                shepherd--recorded-refreshes)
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

(defun shepherd-inventory-tests--list-command (directory)
  "Return an ACP fixture that gates each reply on a file in DIRECTORY."
  (list "/bin/sh" "-c"
        (concat "printf 'start\\n' >> \"$1/events\"\n"
                "while IFS= read -r line; do\n"
                "  case \"$line\" in\n"
                "    *'\"method\":\"initialize\"'*) request=initialize ;;\n"
                "    *'\"method\":\"session/list\"'*'\"cursor\":\"page-two\"'*) request=second ;;\n"
                "    *'\"method\":\"session/list\"'*) request=first ;;\n"
                "    *'\"method\":\"session/delete\"'*'\"sessionId\":\"shared\"'*) request=delete ;;\n"
                "    *) exit 1 ;;\n"
                "  esac\n"
                "  printf '%s\\n' \"$request\" >> \"$1/events\"\n"
                "  while [ ! -f \"$1/$request.reply\" ]; do sleep 0.02; done\n"
                "  IFS= read -r reply < \"$1/$request.reply\" || exit 1\n"
                "  id=${line#*'\"id\":'}; id=${id%%[!0-9]*}\n"
                "  printf '{\"jsonrpc\":\"2.0\",\"id\":%s,%s}\\n' \"$id\" \"$reply\"\n"
                "done\n")
        "shepherd-list-test-agent" directory))

(defun shepherd-inventory-tests--list-processes ()
  "Return the Emacs subprocesses running this test's ACP command."
  (cl-remove-if-not (lambda (process)
                      (equal (process-command process) shepherd-agent-command))
                    (process-list)))

(defmacro shepherd-inventory-tests--list-fixture (&rest body)
  "Run BODY with a private sessions list and controllable ACP process."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (with-temp-buffer
       (shepherd-inventory-tests--isolated
         (let* ((shepherd-list-buffer-name (generate-new-buffer-name " *shepherd-inventory-list*"))
                (shepherd-agent-command (shepherd-inventory-tests--list-command directory))
                (shepherd-recorded-cache-seconds 60))
           (unwind-protect (progn ,@body)
             (dolist (process (shepherd-inventory-tests--list-processes))
               (delete-process process))
             (when-let* ((buffer (shepherd-list-buffer)))
               (kill-buffer buffer))))))))

(defun shepherd-inventory-tests--list-reply (directory request reply)
  "Publish the JSON-RPC REPLY fragment for REQUEST in DIRECTORY."
  (let ((file (expand-file-name (concat request ".reply") directory)))
    (with-temp-file (concat file ".new") (insert reply "\n"))
    (rename-file (concat file ".new") file t)))

(defun shepherd-inventory-tests--list-ready (directory)
  "Allow the ACP fixture in DIRECTORY to finish initialization."
  (shepherd-inventory-tests--list-reply
   directory "initialize"
   (concat "\"result\":{\"protocolVersion\":1,\"agentCapabilities\":{"
           "\"sessionCapabilities\":{\"list\":{},\"delete\":{}}}}")))

(defun shepherd-inventory-tests--list-page (directory request rows &optional next)
  "Answer REQUEST in DIRECTORY with session ID/title pairs ROWS and cursor NEXT."
  (let ((sessions (vconcat (mapcar (lambda (row)
                                    `((sessionId . ,(car row))
                                      (title . ,(cdr row)) (cwd . ,directory)))
                                  rows))))
    (shepherd-inventory-tests--list-reply
     directory request
     (concat "\"result\":" (json-serialize
                            `((sessions . ,sessions) ,@(when next `((nextCursor . ,next)))))))))

(defun shepherd-inventory-tests--list-events (directory)
  "Return the agent starts and requests observed in DIRECTORY."
  (let ((file (expand-file-name "events" directory)))
    (if (file-exists-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (buffer-string))
      "")))

(defun shepherd-inventory-tests--list-live (directory id title)
  "Add a live session with ID and TITLE in DIRECTORY."
  (let ((session (shepherd-session--create
                  :id id :title title :cwd directory :status 'idle
                  :agent-command shepherd-agent-command
                  :process (make-pipe-process :name "inventory-list-fixture" :noquery t))))
    (push session shepherd--sessions)
    session))

(defun shepherd-inventory-tests--list-contains-p (text)
  "Return non-nil if the list buffer or its header contains TEXT."
  (with-current-buffer (shepherd-list-buffer)
    (let ((status-form (cadr (assq :eval header-line-format))))
      (or (string-search text (buffer-string))
          (and status-form (string-search text (or (eval status-form t) "")))))))

(defmacro shepherd-inventory-tests--await (condition)
  "Wait for CONDITION while dispatching process output, with a fixed bound."
  `(let ((deadline (+ (float-time) 3)))
     (while (and (not ,condition) (< (float-time) deadline))
       (accept-process-output nil 0.02))
     (should ,condition)))

(ert-deftest shepherd-inventory-list-opens-without-waiting-and-coalesces-pages ()
  "Render live rows immediately, then publish both pages from one worker."
  (shepherd-inventory-tests--list-fixture
    (shepherd-inventory-tests--list-live directory "live" "A live session")
    (shepherd-inventory-tests--list-page directory "first" '(("one" . "Page one")) "page-two")
    ;; The agent cannot finish initialization until `shepherd-list' returns.
    (shepherd-list)
    (should (shepherd-inventory-tests--list-contains-p "A live session"))
    (should (shepherd-inventory-tests--list-contains-p "Loading history…"))
    (shepherd-inventory-tests--list-ready directory)
    (shepherd-inventory-tests--await
     (string-suffix-p "second\n" (shepherd-inventory-tests--list-events directory)))
    (dotimes (_ 2)
      (with-temp-buffer (shepherd-list))
      (shepherd-list-refresh))
    (should (= 1 (length (shepherd-inventory-tests--list-processes))))
    (should-not (shepherd-inventory-tests--list-contains-p "Page one"))
    (shepherd-inventory-tests--list-page directory "second" '(("two" . "Page two")))
    (shepherd-inventory-tests--await (shepherd-inventory-tests--list-contains-p "Page two"))
    (should (shepherd-inventory-tests--list-contains-p "Page one"))
    (should-not (shepherd-inventory-tests--list-contains-p "Loading history…"))
    (should (equal (shepherd-inventory-tests--list-events directory)
                   "start\ninitialize\nfirst\nsecond\n"))
    ;; A new buffer should reuse fresh history but still show it when stale.
    (delete-file (expand-file-name "initialize.reply" directory))
    (kill-buffer (shepherd-list-buffer))
    (let ((workers (shepherd-inventory-tests--list-processes)))
      (with-temp-buffer (shepherd-list))
      (should (shepherd-inventory-tests--list-contains-p "Page two"))
      (should-not (shepherd-inventory-tests--list-contains-p "Loading history…"))
      (should-not (cl-set-difference (shepherd-inventory-tests--list-processes) workers)))
    (let ((shepherd-recorded-cache-seconds 0))
      (with-temp-buffer (shepherd-list))
      (should (shepherd-inventory-tests--list-contains-p "A live session"))
      (should (shepherd-inventory-tests--list-contains-p "Page one"))
      (should (shepherd-inventory-tests--list-contains-p "Page two"))
      (should (shepherd-inventory-tests--list-contains-p "Loading history…")))))

(ert-deftest shepherd-inventory-list-gives-each-request-its-own-timeout ()
  "A page can arrive within its own budget after the initial budget elapsed."
  (shepherd-inventory-tests--list-fixture
    (let ((shepherd-list-timeout 1.5))
      (shepherd-inventory-tests--list-page directory "first" '(("one" . "First page")) "page-two")
      (shepherd-list)
      (sleep-for 0.85)
      (shepherd-inventory-tests--list-ready directory)
      (shepherd-inventory-tests--await
       (string-suffix-p "second\n" (shepherd-inventory-tests--list-events directory)))
      (sleep-for 0.85)
      (shepherd-inventory-tests--list-page directory "second" '(("two" . "Last page")))
      (shepherd-inventory-tests--await (shepherd-inventory-tests--list-contains-p "Last page"))
      (should (shepherd-inventory-tests--list-contains-p "First page")))))

(ert-deftest shepherd-inventory-list-keeps-last-complete-history-on-page-failure ()
  "A stalled or refused later page must not replace complete history."
  (dolist (failure '(timeout rpc))
    (ert-info ((format "Later page failure: %s" failure))
      (shepherd-inventory-tests--list-fixture
        (shepherd-inventory-tests--list-ready directory)
        (shepherd-inventory-tests--list-page
         directory "first" '(("one" . "Saved one") ("two" . "Saved two")))
        (shepherd-list)
        (shepherd-inventory-tests--await (shepherd-inventory-tests--list-contains-p "Saved two"))
        (shepherd-inventory-tests--list-page
         directory "first" '(("partial" . "Partial result")) "page-two")
        (let ((shepherd-list-timeout (if (eq failure 'timeout) 1.25 shepherd-list-timeout)))
          (shepherd-list-refresh)
          (should (shepherd-inventory-tests--list-contains-p "Loading history…"))
          (shepherd-inventory-tests--await
           (string-suffix-p "second\n" (shepherd-inventory-tests--list-events directory)))
          (should (shepherd-inventory-tests--list-contains-p "Saved one"))
          (should (shepherd-inventory-tests--list-contains-p "Saved two"))
          (should-not (shepherd-inventory-tests--list-contains-p "Partial result"))
          (when (eq failure 'rpc)
            (shepherd-inventory-tests--list-reply
             directory "second" "\"error\":{\"code\":-32603,\"message\":\"fixture refused page\"}"))
          (shepherd-inventory-tests--await
           (shepherd-inventory-tests--list-contains-p "History refresh failed:"))
          (should (shepherd-inventory-tests--list-contains-p "Saved one"))
          (should (shepherd-inventory-tests--list-contains-p "Saved two"))
          (should-not (shepherd-inventory-tests--list-contains-p "Partial result"))
          (should-not (shepherd-inventory-tests--list-contains-p "Loading history…")))))))

(ert-deftest shepherd-inventory-list-keeps-rename-from-during-refresh ()
  "A buffered page cannot undo a newer local name when it becomes visible."
  (shepherd-inventory-tests--list-fixture
    (let ((session (shepherd-inventory-tests--list-live directory "named" "Live title")))
      (shepherd-inventory-tests--list-ready directory)
      (shepherd-inventory-tests--list-page
       directory "first" '(("named" . "Old agent title")) "page-two")
      (shepherd-list)
      (shepherd-inventory-tests--await
       (string-suffix-p "second\n" (shepherd-inventory-tests--list-events directory)))
      (shepherd-rename-session session "New local title")
      ;; Remove the live row so it cannot mask a stale title in stored history.
      (shepherd-stop session)
      (shepherd-inventory-tests--list-page directory "second" '(("other" . "Next page")))
      (shepherd-inventory-tests--await (shepherd-inventory-tests--list-contains-p "Next page"))
      (should (shepherd-inventory-tests--list-contains-p "New local title"))
      (should-not (shepherd-inventory-tests--list-contains-p "Old agent title")))))

(ert-deftest shepherd-inventory-list-does-not-revive-session-deleted-during-refresh ()
  "A session deleted during a paginated refresh must stay out of history."
  (shepherd-inventory-tests--list-fixture
    (shepherd-inventory-tests--list-ready directory)
    (shepherd-inventory-tests--list-page
     directory "first" '(("shared" . "Remove this row") ("keep" . "Keep this row")))
    (shepherd-list)
    (shepherd-inventory-tests--await (shepherd-inventory-tests--list-contains-p "Remove this row"))
    (shepherd-inventory-tests--list-page
     directory "first" '(("shared" . "Remove this row")) "page-two")
    (shepherd-list-refresh)
    (shepherd-inventory-tests--await
     (string-suffix-p "second\n" (shepherd-inventory-tests--list-events directory)))
    (shepherd-inventory-tests--list-reply directory "delete" "\"result\":{}")
    (goto-char (point-min))
    (should (search-forward "Remove this row" nil t))
    (cl-letf (((symbol-function 'yes-or-no-p) #'always))
      (shepherd-delete-session))
    (should-not (shepherd-inventory-tests--list-contains-p "Remove this row"))
    (shepherd-inventory-tests--list-page directory "second" '(("keep" . "Keep this row")))
    (shepherd-inventory-tests--await
     (not (shepherd-inventory-tests--list-contains-p "Loading history…")))
    (should-not (shepherd-inventory-tests--list-contains-p "Remove this row"))
    (should (shepherd-inventory-tests--list-contains-p "Keep this row"))))

(ert-deftest shepherd-inventory-list-ignores-reply-for-other-profile ()
  "A completed refresh loads only the history for the selected profile."
  (shepherd-inventory-tests--list-fixture
    (let* ((first-agent shepherd-agent-command)
           (second-agent '("/bin/sh" "-c" "exit 99"))
           (second-entry (list :id "shared" :title "Second profile" :cwd directory
                               :agent-command second-agent :updated 0))
           (shepherd--recorded-cache (list (list second-agent (float-time) second-entry))))
      (shepherd-list)
      (with-temp-buffer
        (setq-local shepherd-agent-command second-agent)
        (shepherd-list))
      (should (shepherd-inventory-tests--list-contains-p "Second profile"))
      (shepherd-inventory-tests--list-ready directory)
      (shepherd-inventory-tests--list-page directory "first" '(("shared" . "First profile")))
      (shepherd-inventory-tests--await
       (cdr (shepherd--recorded-snapshot first-agent)))
      (should (shepherd-inventory-tests--list-contains-p "Second profile"))
      (should-not (shepherd-inventory-tests--list-contains-p "First profile"))
      (with-temp-buffer (shepherd-list))
      (should (shepherd-inventory-tests--list-contains-p "First profile"))
      (should-not (shepherd-inventory-tests--list-contains-p "Second profile")))))

(ert-deftest shepherd-inventory-completion-can-extend-default-timeout ()
  (shepherd-inventory-tests--list-fixture
    (shepherd-inventory-tests--list-page directory "first" '(("one" . "First")))
    (let ((shepherd-list-timeout 0.05)
          (timer (run-at-time 0.2 nil #'shepherd-inventory-tests--list-ready directory)))
      (unwind-protect
          (should (equal (plist-get (car (shepherd-agent-sessions 3)) :id) "one"))
        (cancel-timer timer)))))

(ert-deftest shepherd-inventory-completion-joins-list-refresh ()
  "A synchronous deadline leaves the active list refresh and its pages intact."
  (shepherd-inventory-tests--list-fixture
    (shepherd-inventory-tests--list-ready directory)
    (shepherd-inventory-tests--list-page directory "first" '(("one" . "First")) "page-two")
    (shepherd-list)
    (shepherd-inventory-tests--await
     (string-suffix-p "second\n" (shepherd-inventory-tests--list-events directory)))
    (should-error (shepherd-agent-sessions 0.02))
    (should (shepherd-inventory-tests--list-contains-p "Loading history…"))
    (shepherd-inventory-tests--list-page directory "second" '(("two" . "Second")))
    (should (equal (sort (mapcar (lambda (entry) (plist-get entry :title)) (shepherd-recorded t))
                         #'string<)
                   '("First" "Second")))
    (should (equal (shepherd-inventory-tests--list-events directory)
                   "start\ninitialize\nfirst\nsecond\n"))
    (should (shepherd-inventory-tests--list-contains-p "Second"))))

(ert-deftest shepherd-inventory-list-outlasts-first-completion-waiter ()
  "A list that joins completion does not inherit its shorter deadline."
  (shepherd-inventory-tests--list-fixture
    (let ((timer (run-at-time 0.01 nil #'shepherd-list)))
      (unwind-protect
          (progn
            (should-error (shepherd-agent-sessions 0.25))
            (should (shepherd-inventory-tests--list-contains-p "Loading history…"))
            (shepherd-inventory-tests--list-ready directory)
            (shepherd-inventory-tests--list-page directory "first" '(("one" . "History row")))
            (shepherd-inventory-tests--await
             (shepherd-inventory-tests--list-contains-p "History row"))
            (should (equal (shepherd-inventory-tests--list-events directory)
                           "start\ninitialize\nfirst\n")))
        (cancel-timer timer)))))

(ert-deftest shepherd-inventory-completion-timeout-reports-failure-in-list ()
  "When completion owns the timed-out fetch, the list explains why it kept its cache."
  (shepherd-inventory-tests--list-fixture
    (let* ((entry (list :id "saved" :title "Cached history" :cwd directory :updated 0
                        :agent-command shepherd-agent-command))
           (shepherd--recorded-cache (list (list shepherd-agent-command (float-time) entry))))
      (shepherd-list)
      (shepherd-inventory-tests--list-page directory "first" '(("one" . "Partial page")) "page-two")
      (let ((shepherd-list-timeout 0.65)
            (timer (run-at-time 0.2 nil #'shepherd-inventory-tests--list-ready directory)))
        (unwind-protect
            (should (equal (shepherd-recorded t) (list entry)))
          (cancel-timer timer)))
      (should (shepherd-inventory-tests--list-contains-p "History refresh failed: Session inventory timed out"))
      (should (shepherd-inventory-tests--list-contains-p "Cached history"))
      (should-not (shepherd-inventory-tests--list-contains-p "Partial page")))))

(ert-deftest shepherd-inventory-cached-title-does-not-override-fresh-page ()
  (shepherd-inventory-tests--list-fixture
    (shepherd-list)
    (let ((session (shepherd-inventory-tests--list-live directory "one" nil)))
      (shepherd--note-agent-title session "Cached title")
      (shepherd-stop session))
    (shepherd-inventory-tests--list-page directory "first" '(("one" . "Fresh title")))
    (shepherd-inventory-tests--list-ready directory)
    (shepherd-inventory-tests--await (shepherd-inventory-tests--list-contains-p "Fresh title"))
    (should-not (shepherd-inventory-tests--list-contains-p "Cached title"))))

(ert-deftest shepherd-inventory-list-keeps-agent-title-update-between-pages ()
  "A refresh cannot restore old agent titles, including explicitly cleared ones."
  (shepherd-inventory-tests--list-fixture
    (let ((renamed (shepherd-inventory-tests--list-live directory "renamed" "Live rename"))
          (cleared (shepherd-inventory-tests--list-live directory "cleared" "Live clear")))
      (shepherd-inventory-tests--list-ready directory)
      (shepherd-inventory-tests--list-page
       directory "first" '(("renamed" . "Stale title") ("cleared" . "Cleared title")) "page-two")
      (shepherd-list)
      (shepherd-inventory-tests--await
       (string-suffix-p "second\n" (shepherd-inventory-tests--list-events directory)))
      (shepherd--apply-update renamed '((sessionUpdate . "session_info_update") (title . "New title")))
      (shepherd--apply-update cleared '((sessionUpdate . "session_info_update") (title . :null)))
      (shepherd-stop renamed)
      (shepherd-stop cleared)
      (shepherd-inventory-tests--list-page directory "second" '(("other" . "Next page")))
      (shepherd-inventory-tests--await (shepherd-inventory-tests--list-contains-p "Next page"))
      (should (shepherd-inventory-tests--list-contains-p "New title"))
      (should-not (shepherd-inventory-tests--list-contains-p "Stale title"))
      (should-not (shepherd-inventory-tests--list-contains-p "Cleared title")))))

(ert-deftest shepherd-inventory-list-refresh-switches-cached-rows-before-failure ()
  "A failed forced refresh cannot leave the previous profile's rows visible."
  (shepherd-inventory-tests--list-fixture
    (let* ((other '("/bin/sh" "-c" "exit 99"))
           (shepherd--recorded-cache
            (list (list shepherd-agent-command (float-time)
                        (list :id "x" :title "Old profile" :cwd directory :updated 0
                              :agent-command shepherd-agent-command))
                  (list other (float-time)
                        (list :id "x" :title "New profile" :cwd directory :updated 0
                              :agent-command other)))))
      (shepherd-list)
      (should (shepherd-inventory-tests--list-contains-p "Old profile"))
      (let ((shepherd-agent-command other))
        (shepherd-list-refresh)
        (should (shepherd-inventory-tests--list-contains-p "New profile"))
        (should-not (shepherd-inventory-tests--list-contains-p "Old profile"))
        (shepherd-inventory-tests--await
         (shepherd-inventory-tests--list-contains-p "History refresh failed:"))
        (should (shepherd-inventory-tests--list-contains-p "New profile"))
        (should-not (shepherd-inventory-tests--list-contains-p "Old profile"))))))

(provide 'shepherd-inventory-tests)
;;; shepherd-inventory-tests.el ends here
