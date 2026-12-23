;;; shepherd-tests.el --- Shepherd regression tests  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'shepherd)
(require 'shepherd-inventory-tests)
(require 'shepherd-question-tests)
(require 'shepherd-compose-tests)
(require 'shepherd-context-tests)
(require 'shepherd-harness-tests)
(require 'shepherd-hooks-tests)
(require 'shepherd-inline-tests)
(require 'shepherd-review-tests)
(require 'markdown-mode)
(require 'server)
(require 'warnings)

(defvar projectile-project-root-cache)
(declare-function projectile-project-root "projectile" (&optional dir))

;; Out-of-focus turn completions and questions can play a sound. Tests that
;; care about playback stub `shepherd--play-sound-file' themselves so the
;; batch run never spawns a real player.
(setq shepherd-finish-sound nil)

;; Prompt tests must not start real naming agents.  Naming tests below drive
;; their callbacks explicitly and isolate the names file they now write.
(setq shepherd-generate-titles nil)

(ert-deftest shepherd-list-retains-history-after-cache-expiry ()
  "Completion cache expiry must not remove displayed history or selection."
  (let* ((now (float-time))
         (stored (list :id "stored-history" :cwd temporary-file-directory
                       :title "History" :updated now))
         (shepherd--sessions
          (list (shepherd-session--create
                 :id "live-session" :cwd temporary-file-directory :title "Live"
                 :status 'idle :last-activity now)))
         (shepherd--recorded-cache (list (list nil now stored)))
         (shepherd-recorded-cache-seconds 60))
    (cl-letf (((symbol-function 'shepherd--start-worker)
               (lambda (&rest _) (error "Redraw must not fetch history"))))
      (with-temp-buffer
        (shepherd-list-mode)
        (shepherd-list--refresh)
        (let* ((group (car (oref magit-root-section children)))
               (row (cl-find 'shepherd-list-stored-section
                             (oref group children)
                             :key (lambda (section) (oref section type)))))
          (goto-char (oref row start))
          (setcar (shepherd--recorded-snapshot nil) (- now 120))
          (should-not (shepherd--recorded-cached))
          (shepherd-list--refresh)
          (should (equal (magit-section-ident-value (magit-current-section))
                         "stored-history"))
          (should (eq (car (shepherd-list--entry-at-point)) 'stored))
          (shepherd-list-toggle-section)
          (shepherd-list--refresh)
          (should (oref (magit-current-section) hidden))
          (should (equal (sort (mapcar #'magit-section-ident-value
                                      (oref (magit-current-section) children))
                              #'string<)
                         '("live-session" "stored-history"))))))))

(ert-deftest shepherd-day-rank-calendar-week-boundaries ()
  "Previous-week dates share a bucket instead of leaking into weekdays."
  (let ((system-time-locale "C"))
    (cl-labels ((date (parts) (apply #'encode-time 0 0 12 parts)))
      (dolist (case '(((25 11 2026) (25 11 2026) "Today")
                      ((25 11 2026) (24 11 2026) "Yesterday")
                      ((25 11 2026) (23 11 2026) "Monday")
                      ((25 11 2026) (22 11 2026) "Last week")
                      ((25 11 2026) (19 11 2026) "Last week")
                      ((25 11 2026) (16 11 2026) "Last week")
                      ((25 11 2026) (15 11 2026) "Earlier this month")
                      ((25 11 2026) (31 10 2026) "Last month")
                      ((25 11 2026) (30 9 2026) "Older")
                      ((23 11 2026) (22 11 2026) "Yesterday")
                      ((23 11 2026) (21 11 2026) "Last week")
                      ((22 11 2026) (16 11 2026) "Monday")
                      ((15 1 2027) (31 12 2026) "Last month")
                      ((20 3 2028) (29 2 2028) "Last month")))
        (pcase-let ((`(,now ,then ,heading) case))
          (should (equal (car (shepherd--day-rank (date then) (date now)))
                         heading)))))))

(ert-deftest shepherd-turn-notifications-observe-in-flight-state ()
  "The start redraw sees a running request and clock; completion sees idle."
  (let* ((session (shepherd-session--create
                   :id "turn-state" :cwd temporary-file-directory :title "Turn"
                   :status 'idle))
         (shepherd--sessions (list session))
         (shepherd--recorded-cache nil)
         (shepherd-turn-finished-hook nil)
         observations request-id)
    (with-temp-buffer
      (shepherd-list-mode)
      (let* ((view (current-buffer))
             (shepherd-turn-hook
              (list (lambda (_session)
                      (with-current-buffer view
                        (shepherd-list--refresh)
                        (push (list (shepherd--state session)
                                    (and (shepherd-busy-p session) t)
                                    (and (shepherd--timer-label session) t))
                              observations))))))
        (cl-letf (((symbol-function 'shepherd--send-raw)
                   (lambda (_session message)
                     (setq request-id (alist-get 'id message)))))
          (shepherd-send-prompt session "Start a turn")
          (should (equal observations '(("running" t t))))
          (shepherd--handle-response
           session request-id
           `((id . ,request-id) (result . ((stopReason . "end_turn")))))
          (should (equal (reverse observations)
                         '(("running" t t) ("idle" nil nil)))))))))

(ert-deftest shepherd-cancel-turn-takes-back-queued-prompt ()
  "Stopping a turn clears the queued prompt and quotes it instead.
Sending it on `stopReason' cancelled would start the next turn the instant
the user asked for this one to stop, and leaving it queued would deliver it
only after a *later* turn ends -- `shepherd--flush-queued' runs on the next
prompt reply -- so it is taken back and its text kept in a notice."
  (let* ((session (shepherd-session--create
                   :id "cancel-turn" :cwd temporary-file-directory :title "Stop"
                   :status 'idle))
         (shepherd--sessions (list session))
         (shepherd--recorded-cache nil)
         (shepherd-turn-finished-hook nil)
         (shepherd-turn-hook nil)
         sent request-id)
    (cl-letf (((symbol-function 'shepherd--send-raw)
               (lambda (_session message)
                 (if (alist-get 'id message)
                     (setq request-id (alist-get 'id message))
                   (push message sent)))))
      (shepherd-send-prompt session "Take a while")
      (shepherd-send-prompt session "And then this" nil '(("scratch buffer" . "private buffer text")))
      (should (shepherd-busy-p session))
      (shepherd-cancel-turn session)
      (should (eq (shepherd-session-cancelling session) t))
      (should (equal (shepherd--state session) "stopping"))
      (should (equal (length sent) 1))
      (should (equal (alist-get 'method (car sent)) "session/cancel"))
      (should (equal (alist-get 'sessionId (alist-get 'params (car sent)))
                     "cancel-turn"))
      (should (null (alist-get 'id (car sent))))
      (shepherd--handle-response
       session request-id
       `((id . ,request-id) (result . ((stopReason . "cancelled")))))
      (should-not (shepherd-session-cancelling session))
      (should (eq (shepherd-session-status session) 'idle))
      (should (equal (shepherd--state session) "idle"))
      ;; The queue is empty, and only the stop itself went out.
      (should-not (shepherd-session-queued-steer session))
      (should (equal (length sent) 1))
      ;; The provisional [queued] row is gone; a notice quotes the text.
      (should-not (cl-some (lambda (block)
                             (eq (shepherd-block-extra block) 'queued))
                           (shepherd-session-blocks session)))
      (let ((notice (car (shepherd-session-blocks session))))
        (should (eq (shepherd-block-kind notice) 'notice))
        (should (string-search "And then this" (shepherd-block-text notice)))
        (should (string-search "scratch buffer" (shepherd-block-text notice)))
        (should-not (string-search "private buffer text" (shepherd-block-text notice)))))))

(ert-deftest shepherd-unsendable-prompt-does-not-stick-busy ()
  "A prompt that could not be written must not leave the session unusable.
The request is removed from the pending table -- `shepherd-busy-p' keys off
it, so a stale entry would read `running' forever and `shepherd-send-prompt'
would queue every later prompt behind a turn that never existed -- the
status goes to `error', and no prompt echo is left claiming it went out."
  (let* ((session (shepherd-session--create
                   :id "send-fail" :cwd temporary-file-directory :title "Fail"
                   :status 'idle))
         (shepherd--sessions (list session))
         (shepherd--recorded-cache nil)
         (shepherd-turn-finished-hook nil)
         (shepherd-turn-hook nil))
    (cl-letf (((symbol-function 'shepherd--send-raw)
               ;; Exactly what a dead process or an unserializable OBJECT
               ;; makes `shepherd--send-raw' report.
               (lambda (&rest _) nil)))
      ;; It reports and returns nil rather than signalling: the queued path
      ;; reaches this from the process filter, where a signal would unwind
      ;; into the filter instead of reaching a caller that can handle it.
      (should-not (shepherd-send-prompt session "Never sent")))
    (should-not (shepherd-busy-p session))
    (should (eq (shepherd-session-status session) 'error))
    (should (hash-table-empty-p (shepherd-session-pending session)))
    (should-not (shepherd-session-turn-started session))
    (should-not (cl-some (lambda (block) (eq (shepherd-block-kind block) 'prompt))
                         (shepherd-session-blocks session)))
    (should (equal (shepherd--state session) "error"))))

(ert-deftest shepherd-stop-clears-turn-state ()
  "Stopping a session must leave nothing claiming a turn is still running.
The sentinel skips sessions whose status is `stopped', so a prompt left in
the pending table would keep `shepherd-busy-p' true and an open transcript
reading `running' with a ticking clock, forever."
  (let* ((session (shepherd-session--create
                   :id "stop-session" :cwd temporary-file-directory :title "Stop"
                   :status 'idle))
         (shepherd--sessions (list session))
         (shepherd--recorded-cache nil)
         (shepherd-turn-finished-hook nil)
         (shepherd-turn-hook nil))
    (cl-letf (((symbol-function 'shepherd--send-raw) (lambda (&rest _) t)))
      (shepherd-send-prompt session "Start a turn")
      (should (shepherd-busy-p session))
      (shepherd-send-prompt session "Queued behind it")
      (should (shepherd-session-queued-steer session))
      (shepherd-stop session))
    (should (eq (shepherd-session-status session) 'stopped))
    (should-not (shepherd-busy-p session))
    (should (hash-table-empty-p (shepherd-session-pending session)))
    (should-not (shepherd-session-turn-started session))
    (should-not (shepherd-session-cancelling session))
    (should-not (shepherd-session-queued-steer session))
    (should (equal (shepherd--state session) "stopped"))
    ;; The provisional queued row goes with the queue.
    (should-not (cl-some (lambda (block)
                           (eq (shepherd-block-extra block) 'queued))
                         (shepherd-session-blocks session)))))

(ert-deftest shepherd-cancel-turn-rejects-duplicate-stop ()
  "A second stop while the first is landing is refused, not re-sent."
  (let* ((session (shepherd-session--create
                   :id "double-stop" :cwd temporary-file-directory :title "Stop"
                   :status 'idle))
         (shepherd--sessions (list session))
         (shepherd--recorded-cache nil)
         (shepherd-turn-finished-hook nil)
         (shepherd-turn-hook nil)
         (sent 0)
         request-id)
    (cl-letf (((symbol-function 'shepherd--send-raw)
               (lambda (_session message)
                 (if (alist-get 'id message)
                     (setq request-id (alist-get 'id message))
                   (cl-incf sent))
                 t)))
      (shepherd-send-prompt session "Take a while")
      (shepherd-cancel-turn session)
      (should (= sent 1))
      (should-error (shepherd-cancel-turn session) :type 'user-error)
      ;; Only the one cancel went out, and the stop still settles.
      (should (= sent 1))
      (should (eq (shepherd-session-cancelling session) t))
      (shepherd--handle-response
       session request-id
       `((id . ,request-id) (result . ((stopReason . "cancelled")))))
      (should-not (shepherd-session-cancelling session))
      (should (eq (shepherd-session-status session) 'idle)))))

(defmacro shepherd-tests--with-activity (session prompt &rest body)
  "Run BODY in SESSION's real activity view of PROMPT, cleaning up new views."
  (declare (indent 2) (debug (form form body)))
  `(save-window-excursion
     (let* ((existing (shepherd-session-activity-buffer ,session))
            (activity (shepherd-activity-open ,session ,prompt)))
       (unwind-protect
           (with-current-buffer activity ,@body)
         (unless (eq activity existing)
           (when (buffer-live-p activity) (kill-buffer activity)))))))

(defun shepherd-tests--attach-activity (session prompt blocks)
  "Associate explicit fixture BLOCKS with PROMPT's activity in SESSION."
  (let ((activity (shepherd-block--create :kind 'activity :turn prompt
                                         :children (reverse blocks) :open nil)))
    (setf (shepherd-block-turn prompt) prompt
          (shepherd-block-activity prompt) activity)
    (dolist (block blocks)
      (setf (shepherd-block-turn block) prompt
            (shepherd-block-parent block) activity))
    (push activity (shepherd-session-blocks session))
    activity))

(defun shepherd-tests--table-session (text &optional open directory)
  "Render a real answer containing TEXT in the current buffer."
  (shepherd-mode)
  (let* ((block (shepherd-block--create :id 1 :kind 'answer :text-cache text
                                        :open open :settled t))
         (session (shepherd-session--create
                   :cwd (or directory temporary-file-directory) :buffer (current-buffer)
                   :blocks (list block))))
    (setq-local shepherd--session session)
    (shepherd-transcript-render session)
    (cons session block)))

(defun shepherd-tests--table-lines ()
  "Return visible table lines, interpreting concealment and fixed padding."
  (save-excursion
    (goto-char (point-min))
    (let (lines)
      (while (not (eobp))
        (when (get-text-property (point) 'shepherd-table)
          (let ((end (line-end-position)) (column 0) parts)
            (while (< (point) end)
              (let* ((display (get-text-property (point) 'display))
                     (next (next-single-property-change (point) 'display nil end))
                     (text (cond
                            ((stringp display) display)
                            ((and (consp display) (eq (car display) 'space))
                             (make-string (max 0 (- (ceiling (plist-get (cdr display) :align-to))
                                                    column)) ?\s))
                            ((and (consp display) (eq (car display) 'image)) "")
                            (t (buffer-substring-no-properties (point) next)))))
                (push text parts)
                (cl-incf column (string-width text))
                (goto-char next)))
            (push (apply #'concat (nreverse parts)) lines)))
        (forward-line 1))
      (nreverse lines))))

(ert-deftest shepherd-tables-wrap-visible-cells-and-shrink ()
  "Visible content, not hidden Markdown, determines padding and wrapping."
  (let ((shepherd-table-max-width 32))
    (with-temp-buffer
      (let* ((text (concat "| Name | Value |\n|:---|---:|\n"
                           "| *one* | **two** |\n| `three` | four |\n"
                           "| [five](https://example.test/a/very/long/path) | six |\n"))
             (entry (shepherd-tests--table-session text))
             (block (cdr entry))
             (lines (shepherd-tests--table-lines)))
        (should (= (length lines) 5))
        (should (cl-every (lambda (line) (< (string-width line) 32)) lines))
        (let ((separators (mapcar (lambda (line) (string-match "|" line 1)) lines)))
          (should (apply #'= separators)))
        (should (string-match-p "|:" (cadr lines)))
        (should (string-match-p ":|\\'" (cadr lines)))
        (should (equal-including-properties
                 (filter-buffer-substring (shepherd--view-body-start block)
                                          (shepherd--view-end block)) text))))))

(ert-deftest shepherd-tables-keep-full-words-before-overflowing-whitespace ()
  "Full cells retain their last word and conceal all boundary separators."
  (let ((shepherd-table-max-width 14))
    (with-temp-buffer
      (let* ((text "| Field |\n|---|\n| alpha beta   one two xx z |\n")
             (entry (shepherd-tests--table-session text)) (block (cdr entry))
             (start (shepherd--view-body-start block))
             (cells (mapcar (lambda (line) (string-trim (substring line 1 -1)))
                            (nthcdr 2 (shepherd-tests--table-lines)))))
        (should (equal cells '("alpha beta" "one two xx" "z")))
        (goto-char start)
        (search-forward "alpha")
        (let ((begin (- (point) 5)))
          (search-forward "beta")
          (should (equal-including-properties
                   (filter-buffer-substring begin (point)) "alpha beta")))
        (should (equal-including-properties
                 (filter-buffer-substring start (shepherd--view-end block)) text))))))

(ert-deftest shepherd-tables-parse-code-and-escaped-pipes ()
  "Inline code and escaped pipes remain single cells in both source dialects."
  (dolist (text '("| Code | Note |\n|---|---|\n| `a|b` | escaped \\| pipe |\n"
                  "Code | Note\n---|---\n`a|b` | escaped \\| pipe\n"
                  "Code | Note\n--- | ---\n`a|b` | escaped \\| pipe\n"))
    (with-temp-buffer
      (let* ((entry (shepherd-tests--table-session text)) (block (cdr entry)))
        (should (shepherd-tests--table-lines))
        (should (cl-some (lambda (line) (string-match-p "a|b" line))
                         (shepherd-tests--table-lines)))
        (should (equal-including-properties
                 (filter-buffer-substring (shepherd--view-body-start block)
                                          (shepherd--view-end block)) text))))))

(ert-deftest shepherd-tables-reject-ragged-and-fenced-candidates ()
  "Ragged sources and all fences stay source text, including unpiped GFM."
  (dolist (text '("| a | b |\n|---|---|\n| 1 |\n| 2 | 3 | 4 |\n"
                  "a | b\n---|---\n| 1 |\n"
                  "```text\na | b\n---|---\n1 | 2\n```\n"
                  "~~~~text\n| a | b |\n|---|---|\n| 1 | 2 |\n~~~~\n"
                  "```\na | b\n---|---\n1 | 2\n"))
    (with-temp-buffer
      (let* ((entry (shepherd-tests--table-session text)) (block (cdr entry)))
        (should-not (shepherd-tests--table-lines))
        (should (equal-including-properties
                 (filter-buffer-substring (shepherd--view-body-start block)
                                          (shepherd--view-end block)) text))))))

(ert-deftest shepherd-tables-wrap-words-graphemes-and-copy-partial-source ()
  "Long words and Unicode are never truncated or split inside graphemes."
  (let ((shepherd-table-max-width 24))
    (with-temp-buffer
      (let* ((word (make-string 97 ?x))
             (unicode "日本語éé👩‍💻👍🏽🇬🇧🎉日本語")
             (text (format "| Name | Value |\n|---|---|\n| *%s* | %s |\n" word unicode))
             (entry (shepherd-tests--table-session text))
             (block (cdr entry))
             (start (shepherd--view-body-start block))
             (lines (shepherd-tests--table-lines)))
        (should (> (length lines) 4))
        (should (cl-every (lambda (line) (<= (string-width line) 24)) lines))
        (should (equal-including-properties
                 (filter-buffer-substring start (shepherd--view-end block)) text))
        ;; Select exactly the source characters of a cell's first fragment.
        (goto-char start)
        (search-forward "xxx")
        (let ((begin (- (point) 3)))
          (should (equal-including-properties (filter-buffer-substring begin (point)) "xxx")))
        ;; Every retained source character maps back, even after cells have
        ;; been interleaved with continuation rows and synthetic padding.
        (dotimes (offset (length text))
          (let ((view (shepherd-table-view-position start offset (shepherd--view-end block))))
            (should (= (shepherd-table-source-offset start view) offset))))
        (dolist (cluster '("é" "👩‍💻" "👍🏽" "🇬🇧"))
          (should (cl-some (lambda (line) (string-match-p (regexp-quote cluster) line)) lines)))
        (dolist (line lines)
          (should-not (string-match-p "[| ]́" line))
          (should-not (string-match-p "👩[| ]\\|[| ]‍\\|‍[| ]" line)))))))

(ert-deftest shepherd-tables-stack-when-structure-cannot-fit ()
  "Pathologically narrow views stack cells, but still retain all source."
  (let ((shepherd-table-max-width 8))
    (with-temp-buffer
      (let* ((text "| first | second | third |\n|---|---|---|\n| a long value | b | c |\n")
             (entry (shepherd-tests--table-session text)) (block (cdr entry))
             (lines (shepherd-tests--table-lines)))
        (should (cl-every (lambda (line) (<= (string-width line) 8)) lines))
        (should-not (cl-some (lambda (line) (string-prefix-p "|" line)) lines))
        (should (equal-including-properties
                 (filter-buffer-substring (shepherd--view-body-start block)
                                          (shepherd--view-end block)) text))))))

(ert-deftest shepherd-table-copy-applies-legacy-filters-to-original-source ()
  "Length-changing filters transform source Markdown, not rendered offsets."
  (let ((shepherd-table-max-width 22))
    (with-temp-buffer
      (let* ((text "| Name | Value |\n|---|---|\n| *alpha* | a long value that wraps inside its cell |\n")
             (entry (shepherd-tests--table-session text)) (block (cdr entry))
             (begin (shepherd--view-body-start block)) (end (shepherd--view-end block)))
        (let ((filter-buffer-substring-functions
               (list (lambda (fun beg finish delete)
                       (concat (propertize "stamp:" 'face 'bold)
                               (funcall fun beg finish delete))))))
          (should (equal-including-properties
                   (filter-buffer-substring begin end) (concat "stamp:" text))))
        (let ((filter-buffer-substring-functions
               (list (lambda (fun beg finish delete)
                       (substring (funcall fun beg finish delete) 0 1)))))
          (should (equal-including-properties (filter-buffer-substring begin end) "|")))))))

(ert-deftest shepherd-table-copy-legacy-filter-controls-deletion ()
  "A legacy filter can retain the selected source even for a delete request."
  (let ((shepherd-table-max-width 22))
    (with-temp-buffer
      (let* ((text "| Value |\n|---|\n| a long value that wraps inside its cell |\n")
             (entry (shepherd-tests--table-session text)) (block (cdr entry))
             (begin (shepherd--view-body-start block)) (end (shepherd--view-end block))
             (before (buffer-string))
             (filter-buffer-substring-functions
              (list (lambda (fun beg finish _delete) (funcall fun beg finish nil)))))
        (should (equal-including-properties (filter-buffer-substring begin end t) text))
        (should (equal-including-properties (buffer-string) before))))))

(ert-deftest shepherd-table-partial-copy-omits-generated-breaks-and-deletes-safely ()
  "Partial copying selects source bytes only and keeps normal delete protection."
  (let ((shepherd-table-max-width 14))
    (with-temp-buffer
      (let* ((word "abcdefghijklmnopqrstuvwxyz0123456789")
             (text (concat "Before.\n\n| Name |\n|---|\n| **" word "** |\n\nAfter.\n"))
             (entry (shepherd-tests--table-session text)) (block (cdr entry))
             (start (shepherd--view-body-start block))
             (offset (string-match word text))
             (begin (shepherd-table-view-position start offset (shepherd--view-end block)))
             (end (shepherd-table-view-position start (+ offset (length word))
                                                (shepherd--view-end block))))
        (should (equal-including-properties (filter-buffer-substring begin end) word))
        (should-error (filter-buffer-substring begin end t) :type 'buffer-read-only)
        (should (equal-including-properties
                 (filter-buffer-substring start (shepherd--view-end block)) text))
        (let ((inhibit-read-only t))
          (should (equal-including-properties (filter-buffer-substring begin end t) word)))
        (should-not (string-match-p "abcdefgh" (buffer-string)))))))

(ert-deftest shepherd-table-copy-preserves-selected-text-after-row-end ()
  "Copying from a wrapped row's end keeps later selected words in source order."
  (let ((shepherd-table-max-width 20))
    (with-temp-buffer
      (let* ((text "| Left | Right |\n|---|---|\n| alpha beta gamma delta | red green blue yellow |\n")
             (entry (shepherd-tests--table-session text)) (block (cdr entry)))
        (goto-char (shepherd--view-body-start block))
        (search-forward "red")
        (let ((begin (1- (line-end-position))))
          (search-forward "green")
          (should (equal-including-properties
                   (filter-buffer-substring begin (point)) "beta green|")))))))

(ert-deftest shepherd-table-partial-row-copy-restores-source-order ()
  "A visual row copy contains selected source prefixes, not view padding."
  (let ((shepherd-table-max-width 20))
    (with-temp-buffer
      (let* ((text "| Left | Right |\n|---|---|\n| abcdefghijklmnop | XYZUVWQRST |\n")
             (entry (shepherd-tests--table-session text)) (block (cdr entry))
             (start (shepherd--view-body-start block))
             (row (string-match "| abc" text)))
        (goto-char (shepherd-table-view-position start row (shepherd--view-end block)))
        (let ((copy (filter-buffer-substring (line-beginning-position) (line-end-position))))
          (should (string-match-p "\\`| [a-z]+| [A-Z]+|\\'" copy))
          (should (< (length copy) (length "| abcdefghijklmnop | XYZUVWQRST |")))
          (should (equal-including-properties copy (substring-no-properties copy))))))))


(ert-deftest shepherd-table-wrapped-links-and-following-anchors-remain-live ()
  "Every linked continuation is clickable; later headings use remapped offsets."
  (let* ((shepherd-table-max-width 26)
         (directory (make-temp-file "shepherd-table-links" t))
         (file (expand-file-name "target.txt" directory))
         (label "first second third fourth fifth sixth")
         (text (format "| Link | Note |\n|---|---|\n| [%s](target.txt) | value |\n\n[go](#destination)\n\n## Destination\n\nReached.\n" label)))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file (insert "Destination file.\n"))
          (with-temp-buffer
            (let* ((entry (shepherd-tests--table-session text nil directory))
                   (block (cdr entry)) (view (current-buffer)))
              (dolist (word '("first" "third" "sixth"))
                (set-buffer view)
                (goto-char (shepherd--view-body-start block))
                (search-forward word)
                (let ((button (button-at (1- (point)))))
                  (should button)
                  (button-activate button)
                  (should (equal (buffer-file-name) file))))
              (set-buffer view)
              (goto-char (shepherd--view-body-start block))
              (search-forward "[go]")
              (button-activate (button-at (- (point) 2)))
              (should (eq (current-buffer) view))
              (should (looking-at "## Destination"))
              (should (equal-including-properties
                       (filter-buffer-substring (shepherd--view-body-start block)
                                                (shepherd--view-end block)) text)))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest shepherd-table-displayed-concealed-fragment-link-does-not-stall ()
  "Native segmentation must finish on concealed in-cell fragment destinations."
  (save-window-excursion
    (let ((shepherd-table-max-width 40))
      (with-temp-buffer
        (set-window-buffer (selected-window) (current-buffer))
        (let* ((text (concat "| Name | State | Explanation |\n|:---|:---:|---:|\n"
                             "| *alpha* | **ready** | *A long italic sentence wraps over several cell lines.* |\n"
                             "| **beta** | `a|b` | ordinary cell content |\n"
                             "| 日本語 | café | " (make-string 96 ?x) " |\n"
                             "| *gamma* | [jump](#destination) | a\\|b and **bold words** |\n\n"
                             "## Destination\n\nReached.\n"))
               (entry (shepherd-tests--table-session text)) (block (cdr entry)))
          (goto-char (shepherd--view-body-start block))
          (search-forward "jump")
          (let ((button (button-at (1- (point)))))
            (should button)
            (button-activate button))
          (should (looking-at "## Destination"))
          (should (cl-every (lambda (line) (<= (string-width line) 40))
                           (shepherd-tests--table-lines)))
          (should (equal-including-properties
                   (filter-buffer-substring (shepherd--view-body-start block)
                                            (shepherd--view-end block)) text)))))))

(ert-deftest shepherd-table-zero-fringe-boundary-does-not-soft-wrap ()
  "A real visible window reserves the terminal-style continuation column."
  (save-window-excursion
    (delete-other-windows)
    (skip-unless (> (window-body-width) 32))
    (when (> (window-total-width) 64) (split-window-right 54))
    (let ((shepherd-table-max-width 1000))
      (with-temp-buffer
        ;; Hidden buffers still use the configured cap, without a phantom
        ;; continuation marker allowance.
        (should (= (shepherd-table-effective-width) shepherd-table-max-width))
        (let ((window (selected-window)))
          (set-window-buffer window (current-buffer))
          (set-window-fringes window 0 0)
          (let* ((text (concat "| Boundary |\n|---|\n| " (make-string 300 ?x) " |\n"))
                 (entry (shepherd-tests--table-session text)) (block (cdr entry))
                 (columns (if (display-graphic-p (window-frame window))
                              (floor (/ (float (window-body-width window t))
                                        (frame-char-width (window-frame window))))
                            (window-body-width window)))
                 (row-height (frame-char-height (window-frame window)))
                 (rows 0))
            (should (= (shepherd-table-effective-width) (1- columns)))
            (goto-char (shepherd--view-body-start block))
            (while (< (point) (shepherd--view-end block))
              (let* ((begin (line-beginning-position))
                     (next (save-excursion (forward-line 1) (point)))
                     (bounded (window-text-pixel-size window begin next nil nil nil t))
                     (usable-pixels (* (shepherd-table-effective-width)
                                       (frame-char-width (window-frame window)))))
                ;; Batch vertical-motion counts leading display-empty source
                ;; ghosts.  Compare real rendered height at the actual window
                ;; width instead: ordinary soft-wrapping would add a screen row.
                (should (<= (car bounded) usable-pixels))
                (should (= (cdr bounded) row-height))
                (cl-incf rows)
                (goto-char next)))
            (should (> rows 3))
            (should (equal-including-properties
                     (filter-buffer-substring (shepherd--view-body-start block)
                                              (shepherd--view-end block)) text))))))))

(defun shepherd-tests--await-table-reflow ()
  "Dispatch pending real reflow timers, with a bounded wait."
  (let ((deadline (+ (float-time) 2)))
    (while (and (timerp shepherd--table-reflow-timer) (< (float-time) deadline))
      (sleep-for 0.05))
    (should-not shepherd--table-reflow-timer)))

(ert-deftest shepherd-table-hidden-settle-refits-on-return-to-same-window ()
  "A hidden table settled at the cap fits when the previous viewport returns."
  (save-window-excursion
    (delete-other-windows)
    (skip-unless (> (window-body-width) 60))
    (split-window (selected-window) 40 'right)
    (let ((shepherd-table-max-width 100))
      (with-temp-buffer
        (let ((view (current-buffer)) (window (selected-window))
              (other (generate-new-buffer " *shepherd-hidden-table*")))
          (unwind-protect
              (progn
                (set-window-buffer window view)
                (let* ((entry (shepherd-tests--table-session "| Value |\n|---|\n| initial |\n"))
                       (session (car entry)) (block (cdr entry))
                       (width (shepherd-table-effective-width))
                       (text (concat "| Value |\n|---|\n| " (make-string 150 ?x) " |\n")))
                  (set-window-buffer window other)
                  (setf (shepherd-block-text-cache block) text)
                  (shepherd-view-block-finished session block)
                  (set-window-buffer window view)
                  (shepherd--schedule-table-reflow)
                  (shepherd-tests--await-table-reflow)
                  (should (cl-every (lambda (line) (<= (string-width line) width))
                                    (shepherd-tests--table-lines)))
                  (should (equal-including-properties
                           (filter-buffer-substring (shepherd--view-body-start block)
                                                    (shepherd--view-end block)) text))))
            (kill-buffer other)))))))

(ert-deftest shepherd-table-resize-preserves-source-point-mark-and-folds ()
  "A narrower shared window reflows without moving the reader in source."
  (save-window-excursion
    (delete-other-windows)
    (skip-unless (> (window-body-width) 50))
    (let ((shepherd-table-max-width 60))
      (with-temp-buffer
        (set-window-buffer (selected-window) (current-buffer))
        (let* ((text "| Subject | Description |\n|---|---|\n| reading | remains here with several words and more content to wrap |\n")
               (entry (shepherd-tests--table-session text))
               (session (car entry)) (block (cdr entry))
               (start (shepherd--view-body-start block))
               (point-offset (string-match "reading" text))
               (mark-offset (string-match "here" text))
               (old-lines (length (shepherd-tests--table-lines))))
          (goto-char (shepherd-table-view-position start point-offset (shepherd--view-end block)))
          (set-mark (shepherd-table-view-position start mark-offset (shepherd--view-end block)))
          (setq mark-active t)
          (let ((narrow (split-window (selected-window) 24 'right)))
            (set-window-buffer narrow (current-buffer))
            (shepherd--schedule-table-reflow)
            (shepherd-tests--await-table-reflow)
            (setq start (shepherd--view-body-start block))
            (should (= (shepherd-table-source-offset start (point)) point-offset))
            (should (= (shepherd-table-source-offset start (mark)) mark-offset))
            (should mark-active)
            (should (> (length (shepherd-tests--table-lines)) old-lines))
            (should (cl-every (lambda (line) (<= (string-width line) 24))
                             (shepherd-tests--table-lines)))
            (shepherd--set-folded session block t)
            (delete-window narrow)
            (shepherd--schedule-table-reflow)
            (shepherd-tests--await-table-reflow)
            (should (shepherd-block-folded block))
            (shepherd--set-folded session block nil)
            (should (equal-including-properties
                     (filter-buffer-substring (shepherd--view-body-start block)
                                              (shepherd--view-end block)) text))
            (goto-char (point-max))
            (let ((again (split-window (selected-window) 24 'right)))
              (set-window-buffer again (current-buffer))
              (set-window-point again (point-max))
              (shepherd--schedule-table-reflow)
              (shepherd-tests--await-table-reflow)
              (should (= (point) (point-max)))
              (should (= (window-point again) (point-max))))))))))

(ert-deftest shepherd-table-resize-skips-streams-and-append-stays-source-based ()
  "Reflow never rewrites an open stream or extends metadata into new chunks."
  (save-window-excursion
    (delete-other-windows)
    (skip-unless (> (window-body-width) 50))
    (let ((shepherd-table-max-width 60))
      (with-temp-buffer
        (set-window-buffer (selected-window) (current-buffer))
        (let* ((text "| Name | Value |\n|---|---|\n| long words here | more long words here |\n")
               (entry (shepherd-tests--table-session text t))
               (session (car entry)) (block (cdr entry))
               (before (buffer-string)))
          (unwind-protect
              (progn
                (set-window-buffer (split-window (selected-window) 24 'right) (current-buffer))
                (shepherd--schedule-table-reflow)
                (shepherd-tests--await-table-reflow)
                (should (equal-including-properties (buffer-string) before))
                (setf (shepherd-block-text-cache block) (concat text "New prose."))
                (shepherd-view-block-appended session block)
                (goto-char (shepherd--view-body-start block))
                (search-forward "New prose.")
                (should-not (get-text-property (1- (point)) 'shepherd-table))
                (should-not (get-text-property (1- (point)) 'display))
                (should (equal (shepherd--view-rendered-text block) (concat text "New prose.")))
                (setf (shepherd-block-open block) nil)
                (shepherd-view-block-finished session block)
                (should (cl-every (lambda (line) (<= (string-width line) 24))
                                 (shepherd-tests--table-lines)))
                (shepherd-transcript-render session)
                (should (equal-including-properties
                         (filter-buffer-substring (shepherd--view-body-start block)
                                                  (shepherd--view-end block))
                         (concat text "New prose.\n"))))
            (when-let* ((timer (shepherd-session-settle-timer session))) (cancel-timer timer))))))))

(ert-deftest shepherd-table-killed-view-cancels-pending-reflow ()
  "Closing a resized view releases its timer instead of retaining dead buffers."
  (save-window-excursion
    (delete-other-windows)
    (skip-unless (> (window-body-width) 50))
    (let ((buffer (generate-new-buffer " *shepherd-table-kill*"))
          (shepherd-table-max-width 60) timer)
      (unwind-protect
          (with-current-buffer buffer
            (set-window-buffer (selected-window) buffer)
            (shepherd-tests--table-session "| a | b |\n|---|---|\n| long value | another long value |\n")
            (set-window-buffer (split-window (selected-window) 24 'right) buffer)
            (shepherd--schedule-table-reflow)
            (setq timer shepherd--table-reflow-timer)
            (should (timerp timer))
            (kill-buffer buffer)
            (should-not (memq timer timer-list)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest shepherd-rendering-does-not-mutate-markdown-settings ()
  "Rendering an answer must not change the user's markdown configuration.
Entering `gfm-mode' would be the obvious way to get GFM table detection, but
its body sets `markdown-link-space-sub-char' and
`markdown-wiki-link-search-subdirectories' with plain `setq', which leaks
out of the temp buffer into every markdown buffer in the session."
  (require 'markdown-mode)
  (let ((space (default-value 'markdown-link-space-sub-char))
        (subdirs (default-value 'markdown-wiki-link-search-subdirectories)))
    (shepherd--markdown "# heading\n\n| a | b |\n|---|---|\n| 1 | 2 |\n")
    (should (equal (default-value 'markdown-link-space-sub-char) space))
    (should (equal (default-value 'markdown-wiki-link-search-subdirectories)
                   subdirs))))

(ert-deftest shepherd-answer-conceals-markup-without-concealing-code ()
  "Markdown syntax is display-only, including after folding and rebuilding."
  (with-temp-buffer
    (shepherd-mode)
    (let* ((raw (concat "**bold** and *emphasis*, `**literal**`, [label](https://example.test).\n"
                        "\n# Heading\n\n```text\n**code**\n```\n\n**unfinished\n"))
           (answer (shepherd-block--create :kind 'answer :text-cache raw :open nil))
           (literal-blocks
            (mapcar (lambda (kind)
                      (shepherd-block--create :kind kind :text-cache "**literal**\n"
                                              :open nil))
                    '(prompt reasoning tool)))
           (session (shepherd-session--create
                     :cwd temporary-file-directory :buffer (current-buffer)
                     :blocks (cons answer literal-blocks))))
      (setq-local shepherd--session session)
      (shepherd-tests--attach-activity session (car literal-blocks) (cdr literal-blocks))
      (cl-labels
          ((locate (needle)
             (goto-char (shepherd--view-body-start answer))
             (search-forward needle (shepherd--view-end answer))
             (- (point) (length needle)))
           (concealed-p (pos)
             (or (invisible-p pos)
                 (equal (get-char-property pos 'display) "")))
           (check-answer ()
             ;; Copying the buffer still yields the original Markdown.
             (should (equal-including-properties
                      (filter-buffer-substring (shepherd--view-body-start answer)
                                               (shepherd--view-end answer)) raw))
             (dolist (needle '("**bold**" "*emphasis*" "`**literal**`"))
               (let ((pos (locate needle)))
                 (should (concealed-p pos))
                 (should (concealed-p (+ pos (1- (length needle)))))))
             (should (concealed-p (locate "[label]")))
             (should (concealed-p (locate "](https://example.test)")))
             (should-not (concealed-p (locate "label")))
             (should (concealed-p (locate "# Heading")))
             (should (concealed-p (locate "```text")))
             (should (concealed-p (1+ (locate "\n```\n"))))
             (dolist (needle '("**literal**" "**code**" "**unfinished"))
               (should-not (concealed-p (locate needle))))))
        (shepherd-transcript-render session)
        (check-answer)
        (let ((prompt (car literal-blocks)))
          (goto-char (shepherd--view-body-start prompt))
          (search-forward "**literal**" (shepherd--view-end prompt))
          (should-not (concealed-p (- (point) (length "**literal**"))))
          (save-window-excursion
            (shepherd-tests--with-activity session prompt
              (dolist (block (cdr literal-blocks))
                (goto-char (shepherd--view-body-start block))
                (search-forward "**literal**" (shepherd--view-end block))
                (should-not (concealed-p (- (point) (length "**literal**"))))))))
        (setf (shepherd-block-folded answer) t)
        (shepherd-view-refresh session answer)
        (should (invisible-p (locate "bold")))
        (setf (shepherd-block-folded answer) nil)
        (shepherd-view-refresh session answer)
        (check-answer)
        (shepherd-transcript-render session)
        (check-answer)))))

(ert-deftest shepherd-concealed-delimiters-do-not-hide-appended-text ()
  "A closing delimiter cannot conceal later streaming chunks or newlines."
  (with-temp-buffer
    (shepherd-mode)
    (let* ((block (shepherd-block--create :kind 'answer :text-cache ""))
           (session (shepherd-session--create
                     :cwd temporary-file-directory :buffer (current-buffer) :blocks (list block))))
      (setq-local shepherd--session session)
      (unwind-protect
          (progn
            (shepherd-transcript-render session)
            (setf (shepherd-block-text-cache block) "**bold**")
            (shepherd-view-block-appended session block)
            (should (equal (buffer-substring-no-properties
                            (shepherd--view-body-start block)
                            (shepherd--view-end block)) "**bold**"))
            (shepherd-view-block-finished session block)
            (should-not (get-char-property (1- (shepherd--view-end block)) 'display))
            (setf (shepherd-block-text-cache block) "**bold** appended")
            (shepherd-view-block-appended session block)
            (goto-char (shepherd--view-body-start block))
            (search-forward " appended" (shepherd--view-end block))
            (should-not (get-char-property (1- (point)) 'display))
            (should-not (invisible-p (1- (point))))
            (shepherd-view-block-finished session block)
            (goto-char (shepherd--view-body-start block))
            (search-forward " appended" (shepherd--view-end block))
            (should-not (get-char-property (1- (point)) 'display)))
        (when-let* ((timer (shepherd-session-settle-timer session)))
          (cancel-timer timer))))))

(ert-deftest shepherd-redrawing-older-answer-preserves-later-blocks ()
  "Refreshing old prose and folding later output cannot overwrite either block."
  (with-temp-buffer
    (shepherd-mode)
    (let* ((answer-text "**bold**\n")
           (tool-text "**literal tool output**\n")
           (answer (shepherd-block--create :id 1 :kind 'answer
                                          :text-cache answer-text :open nil))
           (tool (shepherd-block--create :id 2 :kind 'answer
                                        :text-cache tool-text :open nil))
           (session (shepherd-session--create
                     :cwd temporary-file-directory :buffer (current-buffer) :blocks (list tool answer))))
      (setq-local shepherd--session session)
      (cl-labels
          ((check-blocks ()
             (should (<= (marker-position (shepherd--view-end answer))
                         (marker-position (shepherd--view-start tool))))
             (should (equal (buffer-substring-no-properties
                             (shepherd--view-body-start answer)
                             (shepherd--view-end answer)) answer-text))
             (should (equal (buffer-substring-no-properties
                             (shepherd--view-body-start tool)
                             (shepherd--view-end tool)) tool-text))
             (should (equal (get-char-property (shepherd--view-body-start answer)
                                              'display) ""))))
        (shepherd-transcript-render session)
        (check-blocks)
        (shepherd-view-refresh session answer)
        (check-blocks)
        (shepherd--set-folded session tool t)
        (check-blocks)
        (shepherd--set-folded session tool nil)
        (check-blocks)))))

(defmacro shepherd-tests--with-names-file (&rest body)
  "Run BODY with an isolated names file and title caches."
  (declare (indent 0) (debug t))
  `(let* ((directory (make-temp-file "shepherd-names-test-" t))
          (shepherd-names-file (expand-file-name "names.el" directory))
          (shepherd--renamed (make-hash-table :test #'equal))
          (shepherd--title-targets (make-hash-table :test #'eq))
          (shepherd-turn-hook nil)
          (shepherd-turn-finished-hook nil))
     (unwind-protect (progn ,@body)
       (delete-directory directory t))))

(ert-deftest shepherd-title-applied-from-session-update ()
  "A title received over ACP names the target session."
  (shepherd-tests--with-names-file
    (let* ((agent (shepherd-session--create :cwd temporary-file-directory :status 'starting))
           (target (shepherd-session--create :id "wire-title" :cwd temporary-file-directory
                                             :title "provisional"
                                             :title-source 'provisional
                                             :status 'idle))
           (line (json-serialize
                  `((jsonrpc . "2.0")
                    (method . "session/update")
                    (params . ((sessionId . "x")
                               (update . ((sessionUpdate . "agent_message_chunk")
                                          (content . ((type . "text")
                                                      (text . "Fix S3 retry")))))))))))
      (puthash agent target shepherd--title-targets)
      (shepherd--worker-handle-line agent line #'shepherd--title-handle-message)
      (shepherd--apply-generated-title agent)
      (should (equal (shepherd-session-label target) "Fix S3 retry")))))

(ert-deftest shepherd-generated-title-respects-precedence ()
  "Generated titles preserve manual/stored names and stopped sessions."
  (shepherd-tests--with-names-file
    (dolist (case '((provisional "prompt line" nil "Generated")
                    (user "my name" t "my name")
                    (stored "agent title" nil "agent title")))
      (let* ((source (nth 0 case))
             (existing (nth 1 case))
             (user-titled (nth 2 case))
             (expected (nth 3 case))
             (agent (shepherd-session--create :cwd temporary-file-directory :status 'starting))
             (target (shepherd-session--create
                      :id (symbol-name source) :cwd temporary-file-directory :title existing
                      :title-source source :status 'idle :user-titled user-titled))
             (line (json-serialize
                    `((jsonrpc . "2.0")
                      (method . "session/update")
                      (params . ((sessionId . "x")
                                 (update . ((sessionUpdate . "agent_message_chunk")
                                            (content . ((type . "text")
                                                        (text . "Generated")))))))))))
        (puthash agent target shepherd--title-targets)
        (shepherd--worker-handle-line agent line #'shepherd--title-handle-message)
        (shepherd--apply-generated-title agent)
        (should (equal (shepherd-session-label target) expected))))
    (let* ((agent (shepherd-session--create :cwd temporary-file-directory :status 'starting))
           (target (shepherd-session--create
                    :id "stopped-title" :cwd temporary-file-directory :title "leftover"
                    :title-source 'provisional :status 'stopped))
           (line (json-serialize
                  `((jsonrpc . "2.0")
                    (method . "session/update")
                    (params . ((sessionId . "x")
                               (update . ((sessionUpdate . "agent_message_chunk")
                                          (content . ((type . "text")
                                                      (text . "Generated")))))))))))
      (puthash agent target shepherd--title-targets)
      (shepherd--worker-handle-line agent line #'shepherd--title-handle-message)
      (shepherd--apply-generated-title agent)
      (should (equal (shepherd-session-label target) "leftover")))))

(ert-deftest shepherd-generated-title-survives-reload-and-manual-override ()
  "Reload restores generated titles; late generation cannot undo a rename."
  (shepherd-tests--with-names-file
    (let* ((target (shepherd-session--create
                    :id "durable-title" :cwd temporary-file-directory :status 'idle
                    :title "First prompt" :title-source 'provisional))
           (agent (shepherd-session--create
                   :blocks (list (shepherd-block--create
                                  :kind 'answer :chunks '("**Durable name**"))))))
      (puthash agent target shepherd--title-targets)
      (shepherd--apply-generated-title agent)
      (let ((shepherd--renamed (make-hash-table :test #'equal))
            (restored (shepherd-session--create :id "durable-title" :cwd temporary-file-directory)))
        (shepherd--load-names)
        (shepherd--restore-rename restored)
        (should (equal (shepherd-session-label restored) "Durable name"))
        (shepherd-rename-session restored "Manual name")
        (puthash agent restored shepherd--title-targets)
        (shepherd--apply-generated-title agent)
        (let ((shepherd--renamed (make-hash-table :test #'equal))
              (renamed (shepherd-session--create :id "durable-title" :cwd temporary-file-directory)))
          (shepherd--load-names)
          (shepherd--restore-rename renamed)
          (should (equal (shepherd-session-label renamed) "Manual name")))))))

(ert-deftest shepherd-approval-restart-preserves-generated-title ()
  "Changing approval mode keeps a saved name instead of the raw prompt."
  (shepherd-tests--with-names-file
    (let* ((shepherd-sessions-root
            (expand-file-name "journals" (file-name-directory shepherd-names-file)))
           (project-directory (expand-file-name "project" shepherd-sessions-root))
           (shepherd--session-file-cache nil)
           (shepherd--session-file-stamp nil)
           (target (shepherd-session--create
                    :id "restart-title" :cwd temporary-file-directory :status 'idle
                    :title-source 'provisional))
           (agent (shepherd-session--create
                   :blocks (list (shepherd-block--create
                                  :kind 'answer :chunks '("Friendly generated name"))))))
      (unwind-protect
          (progn
            (make-directory project-directory t)
            (with-temp-file (expand-file-name "2026-11-12_restart-title.jsonl"
                                             project-directory)
              (dolist (record '(((type . "title") (title . ""))
                                ((type . "session") (version . 3) (id . "restart-title"))
                                ((type . "message")
                                 (message . ((role . "user")
                                             (content . [((type . "text")
                                                          (text . "Original raw prompt"))]))))))
                (insert (json-serialize record) "\n")))
            (puthash agent target shepherd--title-targets)
            (shepherd--apply-generated-title agent)
            (cl-letf (((symbol-function 'shepherd--spawn-process)
                       (lambda (_session)
                         (make-pipe-process :name "shepherd-restart-title-test" :noquery t)))
                      ((symbol-function 'shepherd--request)
                       (lambda (_session method _params callback)
                         (pcase method
                           ("initialize"
                            (funcall callback '((result . ((protocolVersion . 1))))))
                           ("session/resume"
                            (funcall callback '((result . ((sessionId . "restart-title"))))))
                           (_ (error "Unexpected method: %s" method))))))
              (shepherd-restart target 'write))
            (should (equal (shepherd-session-label target) "Friendly generated name")))
        (when-let* ((process (shepherd-session-process target)))
          (when (process-live-p process) (delete-process process)))))))

(defmacro shepherd-tests--with-recovery-session (&rest body)
  "Run BODY with a named session, disposable processes and captured ACP writes."
  (declare (indent 0) (debug t))
  `(shepherd-tests--with-names-file
     (let* ((session (shepherd-session--create
                      :id "recovery-session" :cwd temporary-file-directory
                      :status 'idle :approval 'always-ask-cached))
            (shepherd--sessions (list session))
            (shepherd--recorded-cache nil)
            (shepherd-approval-mode 'yolo)
            (view (generate-new-buffer " *shepherd-recovery-view-test*"))
            messages processes process-buffers old-process old-buffer)
       (cl-letf (((symbol-function 'shepherd--spawn-process)
                  (lambda (target)
                    (let* ((buffer (generate-new-buffer " *shepherd-recovery-test*"))
                           (process
                            (make-pipe-process
                             :name "shepherd-recovery-test" :buffer buffer :noquery t
                             :sentinel (lambda (proc event)
                                         (shepherd--process-sentinel target proc event)))))
                      (push buffer process-buffers)
                      (push process processes)
                      (setf (shepherd-session-proc-buffer target) buffer)
                      process)))
                 ((symbol-function 'shepherd--send-raw)
                  (lambda (_target message)
                    (push message messages)
                    t)))
         (unwind-protect
             (progn
               (setq old-process (shepherd--spawn-process session)
                     old-buffer (shepherd-session-proc-buffer session))
               (setf (shepherd-session-process session) old-process)
               (with-current-buffer view
                 (shepherd-mode)
                 (setq shepherd--session session)
                 (setf (shepherd-session-buffer session) view)
                 (shepherd-transcript-render session))
               (shepherd-rename-session session "Recovery conversation")
               ,@body)
           (setf (shepherd-session-status session) 'stopped)
           (when (buffer-live-p view) (kill-buffer view))
           (dolist (process processes)
             (when (process-live-p process) (delete-process process)))
           (dolist (buffer process-buffers)
             (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(defun shepherd-tests--reply (session request reply)
  "Deliver REPLY to SESSION for REQUEST through the ACP process filter."
  (shepherd--process-filter
   session (concat (json-serialize
                    (append `((jsonrpc . "2.0") (id . ,(alist-get 'id request))) reply))
                   "\n")))

(defmacro shepherd-tests--with-acp-agent (&rest body)
  "Run BODY with a fresh custom session and capture its serialized ACP writes."
  (declare (indent 0) (debug t))
  `(let ((session (shepherd-session--create
                   :cwd temporary-file-directory :agent-command '("other-acp")))
         (shepherd--sessions nil)
         (shepherd-mcp-servers nil)
         (shepherd--mcp-file-servers nil)
         (shepherd-generate-titles nil)
         (shepherd-turn-hook nil)
         (shepherd-turn-finished-hook nil)
         messages)
     (cl-letf (((symbol-function 'shepherd--send-raw)
                (lambda (_target message)
                  (push (json-parse-string (json-serialize message) :object-type 'alist)
                        messages))))
       ,@body)))

(defun shepherd-tests--acp-update (session session-id update)
  "Deliver an ACP session notification with SESSION-ID and UPDATE."
  (shepherd--process-filter
   session
   (concat (json-serialize `((jsonrpc . "2.0") (method . "session/update")
                            (params . ((sessionId . ,session-id) (update . ,update)))))
           "\n")))

(ert-deftest shepherd-acp-required-methods-are-enough-to-prompt ()
  (shepherd-tests--with-acp-agent
    (shepherd--handshake session nil nil)
    (shepherd-send-prompt session "Queued question")
    (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
    (should (equal (alist-get 'method (car messages)) "session/new"))
    (should (equal (alist-get 'mcpServers (alist-get 'params (car messages))) []))
    (should-not (assq 'sessionId (alist-get 'params (car messages))))
    (shepherd-tests--reply session (car messages) '((result . ((sessionId . "opaque")))))
    (let ((params (alist-get 'params (car messages))))
      (should (equal (alist-get 'method (car messages)) "session/prompt"))
      (should (equal (alist-get 'sessionId params) "opaque"))
      (should (equal (alist-get 'text (aref (alist-get 'prompt params) 0)) "Queued question")))
    (shepherd-tests--acp-update
     session "opaque" '((sessionUpdate . "agent_message_chunk")
                        (content . ((type . "text") (text . "Agent answer")))))
    (shepherd-tests--reply session (car messages) '((result . ((stopReason . "end_turn")))))
    (should (eq (shepherd-session-status session) 'idle))
    (should (equal (shepherd-block-text (car (shepherd-session-blocks session))) "Agent answer"))
    (should (equal (mapcar (lambda (message) (alist-get 'method message)) (reverse messages))
                   '("initialize" "session/new" "session/prompt")))))

(ert-deftest shepherd-acp-authentication-retries-original-attach-before-flushing-prompt ()
  (dolist (method '("session/new" "session/load" "session/resume"))
    (shepherd-tests--with-acp-agent
      (let* ((id (unless (equal method "session/new") "saved"))
             (noninteractive nil)
             (choices 0)
             (ready 0))
        (setf (shepherd-session-id session) id)
        (shepherd--handshake session (lambda (_) (cl-incf ready)) id method)
        (shepherd-send-prompt session "Hold until attached")
        (shepherd-tests--reply
         session (car messages)
         '((result . ((protocolVersion . 1)
                      (agentCapabilities . ((loadSession . t) (sessionCapabilities . ((resume . nil)))))
                      (authMethods . [((id . "shell") (type . "terminal") (name . "Terminal"))
                                      ((id . "default") (name . "Agent login"))
                                      ((id . "typed") (type . "agent") (name . "Agent login"))
                                      ((id . "unknown") (type . "future") (name . "Future login"))])))))
        (let ((original (car messages)))
          (should (equal (alist-get 'method original) method))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt collection &rest _)
                       (should (equal (mapcar #'car collection)
                                      '("Cancel" "Agent login (default)" "Agent login (typed)")))
                       (cl-incf choices)
                       "Agent login (typed)")))
            (shepherd-tests--reply session original
                                   '((error . ((code . -32000) (message . "Sign in required"))))))
          (should (equal (alist-get 'method (car messages)) "authenticate"))
          (should (equal (alist-get 'params (car messages)) '((methodId . "typed"))))
          (should (eq (shepherd-session-status session) 'starting))
          (shepherd-tests--reply session (car messages) '((result . nil)))
          (should (equal (alist-get 'method (car messages)) method))
          (should (equal (alist-get 'params (car messages)) (alist-get 'params original)))
          (should (eq (shepherd-session-status session) 'starting))
          (should (= 0 ready))
          (shepherd-tests--reply session (car messages)
                                 (if id '((result . nil)) '((result . ((sessionId . "new")))))))
        (should (equal (mapcar (lambda (msg) (alist-get 'method msg)) messages)
                       (list "session/prompt" method "authenticate" method "initialize")))
        (should (equal (alist-get 'text (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))
                       "Hold until attached"))
        (should-not (shepherd-session-queued-steer session))
        (should (= 1 choices))
        (should (= 1 ready))))))

(ert-deftest shepherd-acp-authentication-failures-retain-queued-prompt ()
  (dolist (scenario '(declined quit terminal-only login-error retry-required))
    (shepherd-tests--with-acp-agent
      (let* ((noninteractive nil)
             (required '((error . ((code . -32000) (message . "Sign in required")))))
             (methods (if (eq scenario 'terminal-only)
                          '[((id . "shell") (type . "terminal") (name . "Terminal"))]
                        '[((id . "login") (name . "Login"))]))
             (asked 0))
        (shepherd--handshake session nil nil)
        (shepherd-send-prompt session "Keep this draft")
        (shepherd-tests--reply session (car messages)
                               `((result . ((protocolVersion . 1) (authMethods . ,methods)))))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _)
                     (cl-incf asked)
                     (pcase scenario
                       ('declined "Cancel")
                       ('quit (signal 'quit nil))
                       (_ "Login (login)")))))
          (shepherd-tests--reply session (car messages) required)
          (pcase scenario
            ('login-error
             (shepherd-tests--reply session (car messages)
                                    '((error . ((code . -32603) (message . "Login failed"))))))
            ('retry-required
             (shepherd-tests--reply session (car messages) '((result . nil)))
             (shepherd-tests--reply session (car messages) required))))
        (should (eq (shepherd-session-status session) 'error))
        (should (string-match-p "Sign in using the agent" (shepherd-session-last-error session)))
        (when (eq scenario 'login-error)
          (should (string-match-p "Login failed" (shepherd-session-last-error session))))
        (unless (eq scenario 'login-error)
          (should (string-match-p "Sign in required" (shepherd-session-last-error session))))
        (should (hash-table-empty-p (shepherd-session-pending session)))
        (should (member "Keep this draft" (mapcar #'shepherd-block-text (shepherd-session-blocks session))))
        (should (= asked (if (eq scenario 'terminal-only) 0 1)))
        (should (equal (mapcar (lambda (msg) (alist-get 'method msg)) messages)
                       (pcase scenario
                         ('retry-required '("session/new" "authenticate" "session/new" "initialize"))
                         ('login-error '("authenticate" "session/new" "initialize"))
                         (_ '("session/new" "initialize")))))))))

(ert-deftest shepherd-acp-authentication-does-not-reload-partial-history ()
  (shepherd-tests--with-acp-agent
    (let ((noninteractive nil)
          asked)
      (setf (shepherd-session-id session) "saved"
            (shepherd-session-initial-open session) t)
      (shepherd--handshake session nil "saved" "session/load")
      (shepherd-tests--reply
       session (car messages)
       '((result . ((protocolVersion . 1)
                    (agentCapabilities . ((loadSession . t)))
                    (authMethods . [((id . "login") (name . "Login"))])))))
      (shepherd-tests--acp-update
       session "saved" '((sessionUpdate . "agent_message_chunk")
                         (content . ((type . "text") (text . "Partially loaded")))))
      (let ((load-request (car messages))
            (history (shepherd-session-blocks session)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _) (setq asked t) "Login (login)")))
          (shepherd-tests--reply session load-request
                                 '((error . ((code . -32000) (message . "Sign in required"))))))
        (should-not asked)
        (should (eq (car messages) load-request))
        (should (eq (shepherd-session-blocks session) history))
        (should (eq (shepherd-session-status session) 'error))
        (should (string-match-p "partial history" (shepherd-session-last-error session)))))))

(ert-deftest shepherd-acp-turn-error-keeps-the-conversation-usable ()
  (shepherd-tests--with-acp-agent
    (setf (shepherd-session-id session) "existing" (shepherd-session-status session) 'idle)
    (shepherd-send-prompt session "First")
    (shepherd-send-prompt session "Hold this")
    (shepherd-tests--reply session (car messages) '((error . ((code . -32002) (message . "Missing file")))))
    (should (eq (shepherd-session-status session) 'idle))
    (should-not (shepherd-session-queued-steer session))
    (should (cl-some (lambda (b) (string-match-p "Missing file" (shepherd-block-text b)))
                     (shepherd-session-blocks session)))
    (shepherd-send-prompt session "Try again")
    (should (equal (mapcar (lambda (m) (alist-get 'method m)) messages)
                   '("session/prompt" "session/prompt")))
    (should (equal (alist-get 'sessionId (alist-get 'params (car messages))) "existing"))))

(ert-deftest shepherd-acp-login-after-prompt-rejection-without-resume ()
  (shepherd-tests--with-acp-agent
    (setf (shepherd-session-id session) "open" (shepherd-session-status session) 'idle
          (shepherd-session-agent-capabilities session) '((loadSession . t)))
    (shepherd-send-prompt session "Before login")
    (shepherd-tests--reply session (car messages)
                           '((error . ((code . -32000) (message . "Sign in from a terminal")))))
    (should (cl-find-if (lambda (b) (string-match-p "Sign in from a terminal" (shepherd-block-text b)))
                        (shepherd-session-blocks session)))
    (shepherd-send-prompt session "After login")
    (should (equal (mapcar (lambda (m) (alist-get 'method m)) messages)
                   '("session/prompt" "session/prompt")))
    (should (equal (alist-get 'sessionId (alist-get 'params (car messages))) "open"))))

(ert-deftest shepherd-acp-login-after-prompt-rejection-with-resume ()
  (shepherd-tests--with-acp-agent
    (let ((capabilities '((sessionCapabilities . ((resume . nil))))))
      (setf (shepherd-session-id session) "open" (shepherd-session-status session) 'idle
            (shepherd-session-agent-capabilities session) capabilities)
      (shepherd-send-prompt session "Before login")
      (shepherd-tests--reply session (car messages)
                             '((error . ((code . -32000) (message . "Sign in from a terminal")))))
      (cl-letf (((symbol-function 'shepherd--spawn-process) #'ignore))
        (shepherd-send-prompt session "After login"))
      (shepherd-tests--reply session (car messages)
                             `((result . ((protocolVersion . 1) (agentCapabilities . ,capabilities)))))
      (should (equal (alist-get 'sessionId (alist-get 'params (car messages))) "open"))
      (shepherd-tests--reply session (car messages) '((result . nil)))
      (should (equal (mapcar (lambda (m) (alist-get 'method m)) (reverse messages))
                     '("session/prompt" "initialize" "session/resume" "session/prompt")))
      (should (equal (alist-get 'text (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))
                     "After login")))))

(ert-deftest shepherd-acp-incompatible-version-does-not-create-session ()
  (shepherd-tests--with-acp-agent
    (shepherd--handshake session nil nil)
    (shepherd-send-prompt session "Hold until ready")
    (let ((initialize (car messages)))
      (shepherd-tests--reply session initialize '((result . ((protocolVersion . 2)))))
      (should (eq (car messages) initialize)))
    (should (eq (shepherd-session-status session) 'error))
    (should (string-match-p "Unsupported ACP protocol version: 2"
                            (shepherd-session-last-error session)))
    (should (member "Hold until ready" (mapcar #'shepherd-block-text (shepherd-session-blocks session))))))

(ert-deftest shepherd-acp-open-prefers-load-and-falls-back-to-resume ()
  (dolist (case '((t "session/load") (:false "session/resume")))
    (shepherd-tests--with-acp-agent
      (setf (shepherd-session-id session) "saved")
      (shepherd--handshake session nil "saved" "session/load")
      (shepherd-tests--reply
       session (car messages)
       `((result . ((protocolVersion . 1)
                    (agentCapabilities . ((loadSession . ,(car case))
                                          (sessionCapabilities . ((resume . nil)))))))))
      (should (equal (alist-get 'method (car messages)) (cadr case)))
      (should (equal (alist-get 'sessionId (alist-get 'params (car messages))) "saved"))
      (when (equal (cadr case) "session/load")
        (shepherd-tests--acp-update
         session "saved" '((sessionUpdate . "agent_message_chunk")
                           (content . ((type . "text") (text . "Replayed answer"))))))
      (when (equal (cadr case) "session/load")
        (dolist (text '("Last prompt" " in history"))
          (shepherd-tests--acp-update
           session "saved" `((sessionUpdate . "user_message_chunk") (messageId . "last")
                             (content . ((type . "text") (text . ,text)))))))
      (shepherd-tests--reply session (car messages) '((result . nil)))
      (should (eq (shepherd-session-status session) 'idle))
      (should (equal (shepherd-session-id session) "saved"))
      (let ((block (car (shepherd-session-blocks session))))
        (if (eq (car case) t)
            (progn
              (should (equal (shepherd-block-text (shepherd-session-turn-prompt session))
                             "Last prompt in history"))
              (should (member "Replayed answer" (mapcar #'shepherd-block-text (shepherd-session-blocks session)))))
          (should (string-match-p "Reopened without history" (shepherd-block-text block))))))))

(defmacro shepherd-tests--with-stored-acp-open (&rest body)
  "Run BODY with a custom session opening stored history in a transcript view."
  (declare (indent 0) (debug t))
  `(shepherd-tests--with-acp-agent
     (shepherd-tests--with-names-file
       (let ((shepherd-agent-command '("other-acp")))
         (cl-letf (((symbol-function 'shepherd--spawn-process) #'ignore))
           (setq session (shepherd-start temporary-file-directory nil "saved"))
           (with-temp-buffer
             (shepherd-mode)
             (let ((view (current-buffer)))
               (setq shepherd--session session)
               (setf (shepherd-session-buffer session) view)
               (shepherd-transcript-render session)
               ,@body)))))))

(ert-deftest shepherd-acp-failed-open-before-replay-retries-load ()
  (dolist (resume '(nil t))
    (shepherd-tests--with-stored-acp-open
      (let* ((capabilities (append '((loadSession . t))
                                   (when resume '((sessionCapabilities . ((resume . nil)))))))
             (initialize `((result . ((protocolVersion . 1)
                                      (agentCapabilities . ,capabilities))))))
        (shepherd-tests--reply session (car messages) initialize)
        (should (equal (alist-get 'method (car messages)) "session/load"))
        (shepherd-rename-session session "Local title")
        (shepherd-send-prompt session "Held question")
        (shepherd-tests--deliver-question
         session "setup" `((mode . "form") (requestId . ,(alist-get 'id (car messages)))
                           (message . "Load options") (requestedSchema . ((type . "object") (properties)))))
        (shepherd-tests--acp-update
         session "saved" '((sessionUpdate . "usage_update") (used . 17)))
        (shepherd-tests--reply session (car messages) '((error . ((message . "Load rejected")))))
        (should (eq (shepherd-session-status session) 'error))
        (shepherd-restart session nil)
        (shepherd-tests--reply session (car messages) initialize)
        (should (equal (alist-get 'method (car messages)) "session/load"))
        (should (equal (alist-get 'sessionId (alist-get 'params (car messages))) "saved"))
        (shepherd-tests--acp-update
         session "saved" '((sessionUpdate . "agent_message_chunk")
                           (content . ((type . "text") (text . "Recovered history")))))
        (shepherd-tests--reply session (car messages) '((result . nil)))
        (should-not (shepherd-session-tokens session))
        (should (equal (shepherd-session-label session) "Local title"))
        (should (eq (shepherd-session-buffer session) view))
        (with-current-buffer view
          (should (= (how-many "Recovered history" (point-min) (point-max)) 1))
          (should (= (how-many "Held question" (point-min) (point-max)) 1)))
        (let ((prompt (car messages)))
          (should (equal (alist-get 'method prompt) "session/prompt"))
          (should (equal (alist-get 'text (aref (alist-get 'prompt (alist-get 'params prompt)) 0))
                         "Held question"))
          (shepherd-tests--reply session prompt '((result . ((stopReason . "end_turn")))))
          (if resume
              (progn
                (shepherd-restart session nil)
                (shepherd-tests--reply session (car messages) initialize)
                (should (equal (alist-get 'method (car messages)) "session/resume")))
            (should-error (shepherd-restart session nil) :type 'user-error)
            (should (eq (car messages) prompt))))))))

(ert-deftest shepherd-acp-failed-open-after-replay-requires-reopening ()
  (shepherd-tests--with-stored-acp-open
    (shepherd-tests--reply
     session (car messages) '((result . ((protocolVersion . 1)
                                         (agentCapabilities . ((loadSession . t)
                                                               (sessionCapabilities . ((resume . nil)))))))))
    (shepherd-tests--acp-update
     session "saved" '((sessionUpdate . "user_message_chunk") (messageId . "partial")
                       (content . ((type . "text") (text . "Partial history")))))
    (shepherd-send-prompt session "Unsent question")
    (let ((load-request (car messages)))
      (shepherd-tests--reply session load-request '((error . ((message . "Load interrupted")))))
      (let ((failure (should-error (shepherd-restart session nil) :type 'user-error)))
        (should (string-match-p "stop this session and reopen" (error-message-string failure))))
      (should (eq (car messages) load-request)))
    (should (eq (shepherd-session-status session) 'error))
    (should (eq (shepherd-session-buffer session) view))
    (with-current-buffer view
      (should (= (how-many "Partial history" (point-min) (point-max)) 1))
      (should (= (how-many "Unsent question.*\\[queued\\]" (point-min) (point-max)) 1)))))

(ert-deftest shepherd-acp-reconnect-does-not-load-into-retained-history ()
  (dolist (capabilities '(((loadSession . t) (sessionCapabilities . ((resume . :null))))
                          ((loadSession . t) (sessionCapabilities . ((resume . nil))))))
    (shepherd-tests--with-acp-agent
      (setf (shepherd-session-id session) "saved")
      (shepherd-tests--acp-update
       session "saved" '((sessionUpdate . "agent_message_chunk")
                         (content . ((type . "text") (text . "Already rendered")))))
      (let ((history (shepherd-session-blocks session)))
        (shepherd--handshake session nil "saved" "session/resume")
        (shepherd-tests--reply session (car messages)
                               `((result . ((protocolVersion . 1)
                                            (agentCapabilities . ,capabilities)))))
        (if (eq :null (alist-get 'resume (alist-get 'sessionCapabilities capabilities)))
            (progn
              (should (equal (alist-get 'method (car messages)) "initialize"))
              (should (eq (shepherd-session-status session) 'error))
              (should (string-match-p "reconnecting without replay" (shepherd-session-last-error session))))
          (should (equal (alist-get 'method (car messages)) "session/resume"))
          (shepherd-tests--reply session (car messages) '((result . nil)))
          (should (eq (shepherd-session-status session) 'idle)))
        (should (eq (shepherd-session-blocks session) history))))))

(ert-deftest shepherd-acp-mcp-transports-follow-initialize-capabilities ()
  (dolist (capabilities '(((http . t) (sse . :false)) ((sse . t)) nil))
    (shepherd-tests--with-acp-agent
      (let ((shepherd-mcp-servers '((:name "stdio" :command "./server")
                                    (:name "http" :type http :url "https://example.test/mcp")
                                    (:name "sse" :type sse :url "https://example.test/sse"))))
        (shepherd--handshake session nil nil)
        (shepherd-tests--reply session (car messages)
                               `((result . ((protocolVersion . 1)
                                            (agentCapabilities . ((mcpCapabilities . ,capabilities)))))))
        (let* ((servers (alist-get 'mcpServers (alist-get 'params (car messages))))
               (stdio (aref servers 0)))
          (should (equal (mapcar (lambda (entry) (alist-get 'name entry)) servers)
                         (cond ((alist-get 'http capabilities) '("stdio" "http"))
                               ((alist-get 'sse capabilities) '("stdio" "sse"))
                               (t '("stdio")))))
          (should (equal (alist-get 'command stdio) (expand-file-name "server" temporary-file-directory)))
          (should-not (assq 'type stdio))
          (should (equal (alist-get 'env stdio) [])))
        (let ((attach (car messages)))
          (shepherd-tests--reply
           session attach '((error . ((code . -32603) (message . "Cannot connect")
                                      (data . ((details . "stdio: not reachable")))))))
          (should (eq (car messages) attach))
          (should (equal (shepherd-session-last-error session) "Cannot connect: stdio: not reachable")))))))

(ert-deftest shepherd-acp-options-use-group-values-and-typed-booleans ()
  (shepherd-tests--with-acp-agent
    (let ((options '[((id . "engine") (name . "Engine") (category . "model")
                      (type . "select") (currentValue . "id /  3")
                      (options . [((group . "recommended") (name . "Recommended")
                                   (options . [((value . "id /  3") (name . "Fast model"))]))
                                  ((group . "other") (name . "Other")
                                   (options . [((value . "strict") (name . "Accurate model"))]))]))
                     ((id . "cache") (name . "Cache") (type . "boolean") (currentValue . t))
                     ((id . "future") (type . "future-option"))]))
      (shepherd--handshake session nil nil)
      (let* ((params (alist-get 'params (car messages)))
             (client (alist-get 'clientCapabilities params))
             (config (alist-get 'configOptions (alist-get 'session client))))
        (should (assq 'boolean config)))
      (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
      (shepherd-tests--acp-update session "saved" `((sessionUpdate . "config_option_update")
                                                      (configOptions . ,options)))
      (shepherd-tests--reply session (car messages) '((result . ((sessionId . "saved")))))
      (should (equal (shepherd-model-label session) "Fast model"))
      (should (equal (plist-get (shepherd-config-option-for-category session "model") :options)
                     '(("id /  3" . "Fast model") ("strict" . "Accurate model"))))
      (should-not (shepherd-config-option session "future"))
      (shepherd-set-config-option session "cache" :false)
      (let ((params (alist-get 'params (car messages))))
        (should (equal (alist-get 'configId params) "cache"))
        (should (equal (alist-get 'type params) "boolean"))
        (should (eq (alist-get 'value params) :false)))
      (shepherd-tests--reply
       session (car messages)
       '((result . ((configOptions . [((id . "cache") (name . "Cache")
                                       (type . "boolean") (currentValue . :false))
                                      ((id . "model") (name . "A simulation option") (type . "select")
                                       (currentValue . "strict")
                                       (options . [((value . "strict") (name . "Strict"))]))])))))
      (should (eq (shepherd-config-value session "cache") :false))
      (should-not (shepherd-model-label session))
      (shepherd-tests--acp-update session "saved" '((sessionUpdate . "config_option_update") (configOptions . [])))
      (should-not (shepherd-config-option session "cache")))))

(ert-deftest shepherd-acp-session-metadata-patches-only-the-addressed-title ()
  (shepherd-tests--with-acp-agent
    (setf (shepherd-session-id session) "here")
    (shepherd-tests--acp-update session "here" '((sessionUpdate . "session_info_update")
                                                   (title . "Agent's title")))
    (shepherd-tests--acp-update session "elsewhere" '((sessionUpdate . "session_info_update")
                                                        (title . "Another session")))
    (shepherd-tests--acp-update session "here" '((sessionUpdate . "session_info_update")
                                                   (updatedAt . "2026-12-08T09:45:20Z")))
    (should (equal (shepherd-session-label session) "Agent's title"))
    (shepherd-tests--acp-update session "here" '((sessionUpdate . "session_info_update")
                                                   (title . :null)))
    (should-not (equal (shepherd-session-label session) "Agent's title"))))

(ert-deftest shepherd-acp-unknown-method-errors-only-for-requests ()
  (shepherd-tests--with-acp-agent
    (shepherd--handshake session nil nil)
    (let* ((initialize (car messages))
           (id (alist-get 'id initialize)))
      (shepherd--process-filter session "{\"jsonrpc\":\"2.0\",\"method\":\"other/notification\"}\n")
      (should (eq (car messages) initialize))
      ;; An overlapping agent id must not consume our pending initialize.
      (shepherd--process-filter session (format "{\"jsonrpc\":\"2.0\",\"method\":\"other/request\",\"id\":%d}\n" id))
      (should (equal (alist-get 'id (car messages)) id))
      (should (= (alist-get 'code (alist-get 'error (car messages))) -32601))
      (shepherd-tests--reply session initialize '((result . ((protocolVersion . 1)))))
      (should (equal (alist-get 'method (car messages)) "session/new")))))

(ert-deftest shepherd-error-send-resumes-with-only-new-prompt ()
  "A rejected turn recovers on new input without replaying or retrying it."
  (shepherd-tests--with-recovery-session
    (shepherd-send-prompt session "Original failed prompt")
    (let ((original-request (car messages))
          (original-prompt (car (shepherd-session-blocks session))))
      (shepherd--process-filter
       session
       (concat (json-serialize
                '((jsonrpc . "2.0") (method . "session/update")
                  (params . ((sessionId . "recovery-session")
                             (update . ((sessionUpdate . "agent_message_chunk")
                                        (content . ((type . "text")
                                                    (text . "Existing answer")))))))))
               "\n"))
      (let ((original-answer (car (shepherd-session-blocks session))))
        (shepherd-send-prompt session "Earlier queued text")
        (shepherd-cancel-turn session)
        (shepherd-tests--reply session original-request
                               '((error . ((code . -32603)
                                           (message . "Backend rejected the turn")))))
        (should (eq (shepherd-session-status session) 'error))
        (should-not (shepherd-busy-p session))
        (should-not (shepherd-session-turn-started session))
        (should-not (shepherd-session-cancelling session))
        (should (hash-table-empty-p (shepherd-session-pending session)))
        (setf (shepherd-session-buffer-fill session) "old partial frame")
        (shepherd-send-prompt session "Explicit new prompt")
        (should (eq (shepherd-session-status session) 'starting))
        (should-not (eq (shepherd-session-process session) old-process))
        (should-not (process-live-p old-process))
        (should-not (buffer-live-p old-buffer))
        (should (string-empty-p (or (shepherd-session-buffer-fill session) "")))
        (should (eq (shepherd-session-approval session) 'always-ask-cached))
        (should (equal (shepherd-session-last-error session) "Backend rejected the turn"))
        (should (equal (alist-get 'method (car messages)) "initialize"))
        (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
        (should (equal (alist-get 'method (car messages)) "session/resume"))
        (should (equal (alist-get 'sessionId (alist-get 'params (car messages)))
                       "recovery-session"))
        (should (equal (alist-get 'cwd (alist-get 'params (car messages)))
                       temporary-file-directory))
        (shepherd-tests--reply
         session (car messages)
         '((result . ((sessionId . "recovery-session")
                      (configOptions . [((id . "model") (category . "model")
                                         (currentValue . "provider/saved-model")
                                         (options . []))])))))
        (should (eq (shepherd-session-status session) 'busy))
        (should (shepherd-busy-p session))
        (should (shepherd-session-turn-started session))
        (should-not (shepherd-session-cancelling session))
        (should-not (shepherd-session-last-error session))
        (should-not (shepherd-session-queued-steer session))
        (should (equal (shepherd-current-model session) "provider/saved-model"))
        (should (equal (shepherd-session-id session) "recovery-session"))
        (should (equal (shepherd-session-label session) "Recovery conversation"))
        (should (memq original-prompt (shepherd-session-blocks session)))
        (should (memq original-answer (shepherd-session-blocks session)))
        (should (equal (shepherd-block-text original-answer) "Existing answer"))
        (with-current-buffer view
          (should (string-match-p "Original failed prompt" (buffer-string)))
          (should (string-match-p "Existing answer" (buffer-string)))
          (should (string-match-p "Explicit new prompt" (buffer-string))))
        (should (equal
                 (mapcar (lambda (request)
                           (alist-get 'text (aref (alist-get 'prompt
                                                            (alist-get 'params request)) 0)))
                         (seq-filter (lambda (request)
                                       (equal (alist-get 'method request) "session/prompt"))
                                     (reverse messages)))
                 '("Original failed prompt" "Explicit new prompt")))
        (should-not (cl-some (lambda (block) (eq (shepherd-block-extra block) 'queued))
                             (shepherd-session-blocks session)))
        (should-not (cl-some (lambda (block)
                              (and (eq (shepherd-block-kind block) 'prompt)
                                   (equal (shepherd-block-text block) "Earlier queued text")))
                            (shepherd-session-blocks session)))
        (should (cl-some (lambda (block)
                          (and (eq (shepherd-block-kind block) 'notice)
                               (string-match-p (regexp-quote "Earlier queued text")
                                               (shepherd-block-text block))))
                        (shepherd-session-blocks session)))
        (shepherd-tests--reply session (car messages)
                               '((result . ((stopReason . "end_turn")))))
        (should (eq (shepherd-session-status session) 'idle))
        (should-not (shepherd-busy-p session))
        (should-not (shepherd-session-turn-started session))
        (should (hash-table-empty-p (shepherd-session-pending session)))))))

(ert-deftest shepherd-error-cancel-resumes-without-sending ()
  "Stop recovers an error, taking any held text back instead of sending it."
  (dolist (queued '(nil "Withdraw this queued text"))
    (shepherd-tests--with-recovery-session
      (shepherd-send-prompt session "Rejected prompt")
      (let ((request (car messages))
            (prompt (car (shepherd-session-blocks session))))
        (when queued (shepherd-send-prompt session queued))
        (shepherd-tests--reply session request
                               '((error . ((message . "Turn rejected")))))
        (shepherd-cancel-turn session)
        (should (eq (shepherd-session-status session) 'starting))
        (should-not (shepherd-session-queued-steer session))
        (should-not (shepherd-session-cancelling session))
        (should-not (shepherd-session-turn-started session))
        (should-not (shepherd-busy-p session))
        (should-error (shepherd-cancel-turn session) :type 'user-error)
        (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
        (shepherd-tests--reply session (car messages)
                               '((result . ((sessionId . "recovery-session")))))
        (should (eq (shepherd-session-status session) 'idle))
        (should-not (shepherd-session-last-error session))
        (should-not (shepherd-session-cancelling session))
        (should-not (shepherd-session-turn-started session))
        (should (hash-table-empty-p (shepherd-session-pending session)))
        (should (equal (shepherd-session-label session) "Recovery conversation"))
        (should (memq prompt (shepherd-session-blocks session)))
        (should (equal (mapcar (lambda (message) (alist-get 'method message))
                              (reverse messages))
                       '("session/prompt" "initialize" "session/resume")))
        (should-not (cl-some (lambda (block) (eq (shepherd-block-extra block) 'queued))
                             (shepherd-session-blocks session)))
        (when queued
          (should (cl-some (lambda (block)
                            (and (eq (shepherd-block-kind block) 'notice)
                                 (string-match-p (regexp-quote queued)
                                                 (shepherd-block-text block))))
                          (shepherd-session-blocks session))))))))

(ert-deftest shepherd-error-recovery-spawn-failure-preserves-session ()
  "An unsuccessful spawn leaves the old process and new queued text usable."
  (shepherd-tests--with-recovery-session
    (shepherd-send-prompt session "Failed original")
    (shepherd-tests--reply session (car messages)
                           '((error . ((message . "Turn rejected")))))
    (let ((pending (shepherd-session-pending session)))
      (cl-letf (((symbol-function 'shepherd--spawn-process)
                 (lambda (target)
                   (setf (shepherd-session-proc-buffer target)
                         (generate-new-buffer " *shepherd-failed-spawn-test*"))
                   (error "Unable to spawn"))))
        (should-error (shepherd-send-prompt session "New held text"))
        (should-error (shepherd-restart session 'write)))
      (should (eq (shepherd-session-status session) 'error))
      (should (eq (shepherd-session-approval session) 'always-ask-cached))
      (should (eq (shepherd-session-process session) old-process))
      (should (eq (shepherd-session-proc-buffer session) old-buffer))
      (should (process-live-p old-process))
      (should (buffer-live-p old-buffer))
      (should (eq (shepherd-session-pending session) pending))
      (should (equal (shepherd-session-last-error session) "Turn rejected"))
      (should-not (shepherd-session-turn-started session))
      (should-not (shepherd-session-cancelling session))
      (shepherd-restart session (shepherd-session-approval session))
      (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
      (shepherd-tests--reply session (car messages)
                             '((result . ((sessionId . "recovery-session")))))
      (should (shepherd-busy-p session))
      (should (equal (alist-get 'text
                               (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))
                     "New held text"))
      (shepherd-tests--reply session (car messages)
                             '((result . ((stopReason . "end_turn")))))
      (should (eq (shepherd-session-status session) 'idle))
      (should-not (shepherd-session-queued-steer session))
      (should-not (shepherd-session-last-error session)))))

(ert-deftest shepherd-error-recovery-handshake-failures-retain-queue ()
  "Failed handshake or prompt writes retain recoverable state and queued text."
  (dolist (failure '(initialize-write initialize-reply resume-write resume-reply prompt-write))
    (shepherd-tests--with-recovery-session
      (shepherd-send-prompt session "Original rejected prompt")
      (shepherd-tests--reply session (car messages)
                             '((error . ((message . "Turn rejected")))))
      (let ((send-raw (symbol-function 'shepherd--send-raw)))
        (cl-letf (((symbol-function 'shepherd--send-raw)
                   (lambda (target message)
                     (if (or (and (eq failure 'initialize-write)
                                  (equal (alist-get 'method message) "initialize"))
                             (and (eq failure 'resume-write)
                                  (equal (alist-get 'method message) "session/resume"))
                             (and (eq failure 'prompt-write)
                                  (equal (alist-get 'method message) "session/prompt")))
                         nil
                       (funcall send-raw target message)))))
          (shepherd-send-prompt session "Held through handshake failure")
          (unless (eq failure 'initialize-write)
            (shepherd-tests--reply
             session (car messages)
             (if (eq failure 'initialize-reply)
                 '((error . ((message . "Initialize rejected"))))
               '((result . ((protocolVersion . 1)))))))
          (when (memq failure '(resume-reply prompt-write))
            (shepherd-tests--reply
             session (car messages)
             (if (eq failure 'resume-reply)
                 '((error . ((message . "Resume rejected"))))
               '((result . ((sessionId . "recovery-session")))))))))
      (should (eq (shepherd-session-status session) 'error))
      (should (shepherd-session-last-error session))
      (should (cl-some (lambda (block)
                        (and (eq (shepherd-block-extra block) 'queued)
                             (equal (shepherd-block-text block)
                                    "Held through handshake failure")))
                      (shepherd-session-blocks session)))
      (should-not (shepherd-busy-p session))
      (should-not (shepherd-session-turn-started session))
      (should-not (shepherd-session-cancelling session))
      (should (hash-table-empty-p (shepherd-session-pending session)))
      (should-not (process-live-p old-process))
      (should (process-live-p (shepherd-session-process session)))
      (shepherd-restart session (shepherd-session-approval session))
      (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
      (shepherd-tests--reply session (car messages)
                             '((result . ((sessionId . "recovery-session")))))
      (should (shepherd-busy-p session))
      (should-not (shepherd-session-last-error session))
      (should-not (shepherd-session-queued-steer session))
      (should (equal (alist-get 'text
                               (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))
                     "Held through handshake failure"))
      (shepherd-tests--reply session (car messages)
                             '((result . ((stopReason . "end_turn")))))
      (should (eq (shepherd-session-status session) 'idle))
      (should-not (shepherd-session-turn-started session)))))

(ert-deftest shepherd-error-process-exit-clears-stale-turn-state ()
  "A process dying after a prompt error still settles pending state and clock."
  (shepherd-tests--with-recovery-session
    (shepherd-send-prompt session "Rejected before process exit")
    (shepherd-tests--reply session (car messages)
                           '((error . ((message . "Turn rejected")))))
    (shepherd-send-prompt session "Held after exit")
    (let ((process (shepherd-session-process session)))
      ;; An initialize error must not make the later process exit invisible.
      (shepherd-tests--reply session (car messages)
                             '((error . ((message . "Initialize rejected")))))
      (shepherd--request session "session/list" nil #'ignore)
      (setf (shepherd-session-cancelling session) t
            (shepherd-session-turn-started session) (float-time))
      (delete-process process)
      (should (eq (shepherd-session-status session) 'error))
      (should (string-match-p "omp exited" (shepherd-session-last-error session)))
      (should (hash-table-empty-p (shepherd-session-pending session)))
      (should-not (shepherd-session-turn-started session))
      (should-not (shepherd-session-cancelling session))
      (shepherd-cancel-turn session)
      (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
      (shepherd-tests--reply session (car messages)
                             '((result . ((sessionId . "recovery-session")))))
      (should (eq (shepherd-session-status session) 'idle))
      (should-not (shepherd-session-queued-steer session))
      (should-not (shepherd-session-last-error session)))))

(ert-deftest shepherd-error-recovery-before-first-session-uses-new ()
  "Recovery before an id exists creates the first native session normally."
  (shepherd-tests--with-recovery-session
    (setf (shepherd-session-id session) nil
          (shepherd-session-approval session) nil
          (shepherd-session-status session) 'starting)
    (shepherd--handshake session nil nil)
    (shepherd-tests--reply session (car messages)
                           '((error . ((message . "Initialize rejected")))))
    (shepherd-send-prompt session "First explicit prompt")
    (should (eq (shepherd-session-approval session) shepherd-approval-mode))
    (should (eq (shepherd-session-status session) 'starting))
    (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
    (should (equal (alist-get 'method (car messages)) "session/new"))
    (shepherd-tests--reply session (car messages)
                           '((result . ((sessionId . "first-native-session")))))
    (should (equal (shepherd-session-id session) "first-native-session"))
    (should (shepherd-busy-p session))
    (should-not (shepherd-session-last-error session))
    (should-not (shepherd-session-queued-steer session))
    (should (equal (alist-get 'text
                             (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))
                   "First explicit prompt"))
    (shepherd-tests--reply session (car messages)
                           '((result . ((stopReason . "end_turn")))))
    (should (eq (shepherd-session-status session) 'idle))
    (should-not (shepherd-session-turn-started session))))

(ert-deftest shepherd-approval-restart-spawn-failure-keeps-idle-process ()
  "A failed approval-mode spawn leaves the original idle connection intact."
  (shepherd-tests--with-recovery-session
    (cl-letf (((symbol-function 'shepherd--spawn-process)
               (lambda (_target) (error "Unable to spawn"))))
      (should-error (shepherd-restart session 'write)))
    (should (eq (shepherd-session-status session) 'idle))
    (should (eq (shepherd-session-approval session) 'always-ask-cached))
    (should (eq (shepherd-session-process session) old-process))
    (should (eq (shepherd-session-proc-buffer session) old-buffer))
    (should (process-live-p old-process))
    (shepherd-send-prompt session "Still usable without restart")
    (should (shepherd-busy-p session))
    (shepherd-tests--reply session (car messages)
                           '((result . ((stopReason . "end_turn")))))
    (should (eq (shepherd-session-status session) 'idle))
    (should-not (shepherd-session-last-error session))))

(ert-deftest shepherd-mcp-servers-encode-as-acp-arrays ()
  "Every server field omp iterates is sent as an array, never an object.
`json-serialize' writes Lisp nil as `{}', and omp answers an object where it
expects an array with an opaque internal error that fails the whole
`session/new', so an empty env, args or header list must still be `[]'."
  (let* ((shepherd-mcp-servers
          '((:name "fs" :command "npx" :args ("-y" "pkg" "/tmp"))
            (:name "api" :type "http" :url "https://example.test/mcp"
             :headers (("Authorization" . "Bearer t")))
            (:name "legacy" :type "sse" :url "https://example.test/sse")
            (:name "bare" :command "bin")))
         (shepherd--mcp-file-servers nil)
         (json (json-serialize `((mcpServers . ,(shepherd--mcp-servers-json))))))
    (should (string-match-p "\"mcpServers\":\\[" json))
    ;; stdio: args pass through and env is present as an empty array.
    (should (string-match-p
             "\"name\":\"fs\",\"type\":\"stdio\",\"command\":\"npx\",\"args\":\\[\"-y\",\"pkg\",\"/tmp\"\\],\"env\":\\[\\]"
             json))
    ;; http: headers as name/value objects, still an array.
    (should (string-match-p
             "\"type\":\"http\",\"url\":\"https://example.test/mcp\",\"headers\":\\[{\"name\":\"Authorization\",\"value\":\"Bearer t\"}\\]"
             json))
    ;; sse without headers and stdio without args both get empty arrays.
    (should (string-match-p "\"name\":\"legacy\",\"type\":\"sse\",\"url\":\"https://example.test/sse\",\"headers\":\\[\\]" json))
    (should (string-match-p "\"name\":\"bare\",\"type\":\"stdio\",\"command\":\"bin\",\"args\":\\[\\],\"env\":\\[\\]" json))
    ;; The whole payload must parse back as the array omp expects.
    (let ((parsed (alist-get 'mcpServers (json-parse-string json :object-type 'alist))))
      (should (vectorp parsed))
      (should (= 4 (length parsed)))
      (should (vectorp (alist-get 'env (aref parsed 0)))))))

(ert-deftest shepherd-mcp-servers-empty-stays-an-array ()
  "An empty server list is `[]', not the `{}' Lisp nil would serialize to."
  (let ((shepherd-mcp-servers nil)
        (shepherd--mcp-file-servers nil))
    (should (vectorp (shepherd--mcp-servers-json)))
    (should (equal "{\"cwd\":\"/x\",\"mcpServers\":[]}"
                   (json-serialize `((cwd . "/x")
                                     (mcpServers . ,(shepherd--mcp-servers-json))))))))

(ert-deftest shepherd-mcp-servers-sent-on-new-load-and-resume ()
  "The declared servers reach every request that can create a session."
  (shepherd-tests--with-recovery-session
    (let ((shepherd-mcp-servers '((:name "fs" :command "npx" :args ("-y")))))
      (dolist (phase '(("new" nil "session/new")
                       ("load" "recovery-session" "session/load")
                       ("resume" "recovery-session" "session/resume")))
        (setq messages nil)
        (shepherd--attach-session session nil (nth 1 phase) (nth 2 phase))
        (let* ((params (alist-get 'params (car messages)))
               (servers (alist-get 'mcpServers params)))
          (should (equal (alist-get 'method (car messages)) (nth 2 phase)))
          (should (vectorp servers))
          (should (equal "fs" (alist-get 'name (aref servers 0))))
          (should (equal "npx" (alist-get 'command (aref servers 0)))))))))

(ert-deftest shepherd-mcp-servers-file-wins-nothing-and-init-wins-collision ()
  "Servers from the file are sent, and the init file's copy wins a clash."
  (let* ((directory (make-temp-file "shepherd-mcp-test-" t))
         (shepherd-mcp-file (expand-file-name "servers.el" directory))
         (shepherd-mcp-servers '((:name "shared" :command "init-bin")))
         (shepherd--mcp-file-servers nil))
    (unwind-protect
        (progn
          (setq shepherd--mcp-file-servers
                '((:name "shared" :command "file-bin")
                  (:name "extra" :command "extra-bin")))
          (shepherd--save-mcp-servers)
          (setq shepherd--mcp-file-servers nil)
          (shepherd--load-mcp-servers)
          (should (equal '("shared" "extra")
                         (mapcar (lambda (s) (plist-get s :name))
                                 shepherd--mcp-file-servers)))
          (let ((servers (append (shepherd--mcp-servers-json) nil)))
            (should (= 2 (length servers)))
            ;; The init-file copy is the one sent for the clashing name.
            (should (equal "init-bin" (alist-get 'command (car servers))))
            (should (equal "extra" (alist-get 'name (cadr servers))))))
      (delete-directory directory t))))

(ert-deftest shepherd-mcp-add-saves-and-refuses-a-duplicate ()
  "Adding a server writes the file, and a shadowed name is refused."
  (let* ((directory (make-temp-file "shepherd-mcp-add-test-" t))
         (shepherd-mcp-file (expand-file-name "servers.el" directory))
         (shepherd-mcp-servers nil)
         (shepherd--mcp-file-servers nil))
    (unwind-protect
        (progn
          (shepherd-mcp-add "fs" "stdio" "npx" '("-y" "pkg")
                            '(("TOKEN" . "abc")) nil)
          (should (equal '("fs")
                         (mapcar (lambda (s) (plist-get s :name))
                                 shepherd--mcp-file-servers)))
          (should (equal "npx" (plist-get (car shepherd--mcp-file-servers) :command)))
          (should (equal '(("TOKEN" . "abc"))
                         (plist-get (car shepherd--mcp-file-servers) :env)))
          ;; The saved file is what a fresh Emacs reads back.
          (setq shepherd--mcp-file-servers nil)
          (shepherd--load-mcp-servers)
          (should (equal "fs" (plist-get (car shepherd--mcp-file-servers) :name)))
          ;; A name already in the defcustom cannot be added again.
          (let ((shepherd-mcp-servers '((:name "taken" :command "x"))))
            (should-error (shepherd-mcp-add "taken" "stdio" "y" nil nil nil)
                          :type 'user-error))
          ;; Removing takes it back out of both memory and the file.
          (shepherd-mcp-remove "fs")
          (should-not shepherd--mcp-file-servers)
          (shepherd--load-mcp-servers)
          (should-not shepherd--mcp-file-servers))
      (delete-directory directory t))))

(ert-deftest shepherd-mcp-add-validates-before-saving ()
  "A malformed entry is refused at the command, not at the next session."
  (let* ((directory (make-temp-file "shepherd-mcp-bad-test-" t))
         (shepherd-mcp-file (expand-file-name "servers.el" directory))
         (shepherd-mcp-servers nil)
         (shepherd--mcp-file-servers nil))
    (unwind-protect
        (progn
          (should-error (shepherd-mcp-add "nourl" "http" "" nil nil nil)
                        :type 'error)
          (should-error (shepherd-mcp-add "nocmd" "stdio" "" nil nil nil)
                        :type 'error)
          (should-not shepherd--mcp-file-servers)
          (should-not (file-exists-p shepherd-mcp-file)))
      (delete-directory directory t))))

(ert-deftest shepherd-mcp-session-error-reports-the-server ()
  "A failed handshake keeps the cause, not just omp's `Internal error'.
MCP is the common way to fail here, and the server's own message is the
only part that says which entry is wrong."
  (shepherd-tests--with-recovery-session
    (setf (shepherd-session-id session) nil)
    (shepherd--attach-session session nil nil)
    (shepherd-tests--reply
     session (car messages)
     '((error . ((code . -32603)
                 (message . "Internal error")
                 (data . ((details . "notion: HTTP 401: invalid_token")))))))
    (should (eq (shepherd-session-status session) 'error))
    (should (equal (shepherd-session-last-error session)
                   "Internal error: notion: HTTP 401: invalid_token"))))

(ert-deftest shepherd-mcp-entry-accepts-symbol-type-and-string-args-guard ()
  "A symbol `:type' is the natural spelling, and string `:args' must not
become one argument per character."
  ;; Symbol types resolve to the same transports as strings.
  (should (equal "http"
                 (alist-get 'type (shepherd--mcp-server-entry
                                   '(:name "a" :type http :url "https://x/mcp")))))
  (should (equal "sse"
                 (alist-get 'type (shepherd--mcp-server-entry
                                   '(:name "a" :type sse :url "https://x/sse")))))
  (should (equal "stdio"
                 (alist-get 'type (shepherd--mcp-server-entry
                                   '(:name "a" :type stdio :command "bin")))))
  ;; A string where a list of arguments belongs is refused, not exploded.
  (should-error (shepherd--mcp-server-entry
                 '(:name "a" :command "bin" :args "-y pkg"))
                :type 'error)
  ;; Nor may a non-string hide inside a list.
  (should-error (shepherd--mcp-server-entry
                 '(:name "a" :command "bin" :args ("-y" 5)))
                :type 'error)
  ;; A proper list still becomes a JSON array of arguments.
  (should (equal ["-y" "pkg"]
                 (alist-get 'args (shepherd--mcp-server-entry
                                   '(:name "a" :command "bin"
                                     :args ("-y" "pkg")))))))

(ert-deftest shepherd-mcp-restart-announces-success-only-when-idle ()
  "The restart callback runs on the failure path too.
Reporting a reconnect next to a failed handshake would tell the user the
servers are live when omp never accepted them."
  (shepherd-tests--with-recovery-session
    (let ((shepherd-mcp-servers '((:name "dead" :type "http"
                                    :url "http://127.0.0.1:9/mcp")))
          (shepherd--session session)
          (reported nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (when (string-match-p "reconnected" format-string)
                     (push (apply #'format format-string args) reported)))))
        ;; A failing handshake: the callback still fires, and must stay quiet.
        ;; The error is not an MCP one, because an MCP failure is retried
        ;; without that server and would end up idle.
        (shepherd--mcp-restart-current)
        (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
        (shepherd-tests--reply
         session (car messages)
         '((error . ((code . -32603) (message . "Internal error")
                     (data . ((details . "spawn ENOMEM")))))))
        (should (eq (shepherd-session-status session) 'error))
        (should-not reported)
        ;; A successful handshake does announce it.
        (shepherd--mcp-restart-current)
        (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
        (shepherd-tests--reply session (car messages)
                               '((result . ((sessionId . "recovery-session")))))
        (should (eq (shepherd-session-status session) 'idle))
        (should (= 1 (length reported)))))))

(ert-deftest shepherd-mcp-failing-server-retries-without-it ()
  "One unreachable server must not cost the whole session.
`session/resume' fails outright on a server that cannot connect, so without
the retry a single bad entry makes every approval-mode change and reconnect
fail, locking the user out of a session they already had.  Only the server
the error names is dropped: the others still connect."
  (shepherd-tests--with-recovery-session
    (let ((shepherd-mcp-servers '((:name "dead" :type "http"
                                    :url "http://127.0.0.1:9/mcp")
                                  (:name "fine" :type "http"
                                   :url "https://example.test/mcp")))
          (shepherd--mcp-file-servers nil)
          (callbacks 0)
          (prompts 0))
      (cl-letf (((symbol-function 'shepherd--flush-queued)
                 (lambda (&rest _) (cl-incf prompts))))
        (setf (shepherd-session-id session) nil)
        (shepherd--attach-session session (lambda (_s) (cl-incf callbacks)) nil)
        ;; First attempt carries both servers.
        (should (equal "session/new" (alist-get 'method (car messages))))
        (should (= 2 (length (alist-get 'mcpServers (alist-get 'params (car messages))))))
        (shepherd-tests--reply
         session (car messages)
         '((error . ((code . -32603) (message . "Internal error")
                     (data . ((details . "dead: ECONNREFUSED")))))))
        ;; It retried with only the failing server removed.
        (should (equal "session/new" (alist-get 'method (car messages))))
        (let* ((servers (alist-get 'mcpServers (alist-get 'params (car messages))))
               (names (mapcar (lambda (s) (alist-get 'name s)) (append servers nil))))
          (should (vectorp servers))
          (should (equal '("fine") names)))
        (should (eq (shepherd-session-status session) 'idle))
        (should (cl-some (lambda (block)
                           (and (eq (shepherd-block-kind block) 'notice)
                                (string-match-p "dead"
                                                (shepherd-block-text block))))
                         (shepherd-session-blocks session)))
        ;; The retry completes the handshake normally, exactly once.
        (shepherd-tests--reply session (car messages)
                               '((result . ((sessionId . "fresh-session")))))
        (should (eq (shepherd-session-status session) 'idle))
        (should (equal (shepherd-session-id session) "fresh-session"))
        (should (= 1 callbacks))
        (should (= 1 prompts))))))

(ert-deftest shepherd-mcp-fallback-drops-each-bad-server-in-turn ()
  "Two bad servers are both dropped, one retry at a time.
Dropping everything at once would hide the second entry and lose servers
that were working."
  (shepherd-tests--with-recovery-session
    (let ((shepherd-mcp-servers '((:name "bad1" :type "http" :url "http://127.0.0.1:9/mcp")
                                  (:name "good" :type "http" :url "https://example.test/mcp")
                                  (:name "bad2" :type "http" :url "http://127.0.0.1:9/mcp")))
          (shepherd--mcp-file-servers nil))
      (setf (shepherd-session-id session) nil)
      (shepherd--attach-session session nil nil)
      (shepherd-tests--reply
       session (car messages)
       '((error . ((code . -32603) (message . "Internal error")
                   (data . ((details . "bad1: ECONNREFUSED")))))))
      (should (equal '("good" "bad2")
                     (mapcar (lambda (s) (alist-get 'name s))
                             (append (alist-get 'mcpServers
                                                (alist-get 'params (car messages)))
                                     nil))))
      (shepherd-tests--reply
       session (car messages)
       '((error . ((code . -32603) (message . "Internal error")
                   (data . ((details . "bad2: ECONNREFUSED")))))))
      (should (equal '("good")
                     (mapcar (lambda (s) (alist-get 'name s))
                             (append (alist-get 'mcpServers
                                                (alist-get 'params (car messages)))
                                     nil))))
      (shepherd-tests--reply session (car messages)
                             '((result . ((sessionId . "survivor")))))
      (should (eq (shepherd-session-status session) 'idle)))))

(ert-deftest shepherd-mcp-non-mcp-failure-is-not-retried ()
  "An unrelated handshake failure stays an error.
Retrying it without a server would hide the real cause and start a session
that is missing its tools for no reason."
  (shepherd-tests--with-recovery-session
    (let ((shepherd-mcp-servers '((:name "fine" :type "http"
                                   :url "http://127.0.0.1:9/mcp")))
          (shepherd--mcp-file-servers nil))
      (setf (shepherd-session-id session) nil)
      (shepherd--attach-session session nil nil)
      (shepherd-tests--reply
       session (car messages)
       '((error . ((code . -32603) (message . "Internal error")
                   (data . ((details . "spawn ENOMEM")))))))
      (should (eq (shepherd-session-status session) 'error))
      (should (equal (shepherd-session-last-error session)
                     "Internal error: spawn ENOMEM"))
      ;; No retry was sent.
      (should (equal "session/new" (alist-get 'method (car messages))))
      (should (= 1 (length (alist-get 'mcpServers (alist-get 'params (car messages)))))))))

(ert-deftest shepherd-mcp-oauth-token-reuse-and-refresh ()
  "A fresh token is reused; an expired one is refreshed, not reused.
The refresh is what keeps a long-lived session working, and it must persist
the rotated refresh token: servers that rotate invalidate the old one."
  (let* ((directory (make-temp-file "shepherd-oauth-test-" t))
         (shepherd-mcp-token-file (expand-file-name "tokens.el" directory))
         (shepherd--mcp-tokens (make-hash-table :test #'equal))
         (url "https://example.test/mcp")
         (calls nil))
    (unwind-protect
        (progn
          (puthash url (list :access "fresh" :refresh "r1"
                             :expires (+ (float-time) 3600)
                             :token-url "https://example.test/token"
                             :client-id "cid")
                   shepherd--mcp-tokens)
          ;; A fresh token must not hit the network at all.
          (cl-letf (((symbol-function 'shepherd-mcp--http)
                     (lambda (&rest _) (error "should not refresh"))))
            (should (equal "fresh" (shepherd-mcp-access-token url))))
          ;; Expired: refresh, and keep the rotated refresh token.
          (puthash url (list :access "old" :refresh "r1" :expires 0
                             :token-url "https://example.test/token"
                             :client-id "cid")
                   shepherd--mcp-tokens)
          (cl-letf (((symbol-function 'shepherd-mcp--http)
                     (lambda (_url &rest args)
                       (push args calls)
                       (list :status 200
                             :json '((access_token . "new")
                                     (refresh_token . "r2")
                                     (expires_in . 3600))))))
            (should (equal "new" (shepherd-mcp-access-token url))))
          (should (equal "r2" (plist-get (shepherd-mcp--token url) :refresh)))
          ;; The refreshed token is on disk, so an Emacs restart reuses it.
          (setq shepherd--mcp-tokens (make-hash-table :test #'equal))
          (shepherd-mcp--load-tokens)
          (should (equal "new" (plist-get (shepherd-mcp--token url) :access)))
          (should (equal "r2" (plist-get (shepherd-mcp--token url) :refresh))))
      (delete-directory directory t))))

(ert-deftest shepherd-mcp-oauth-refused-refresh-signals ()
  "A refused refresh signals, so the caller can ask for a re-login.
Returning nil silently would start a session with no tools and no reason
given."
  (let* ((shepherd--mcp-tokens (make-hash-table :test #'equal))
         (url "https://example.test/mcp"))
    (puthash url (list :access "old" :refresh "r1" :expires 0
                       :token-url "https://example.test/token"
                       :client-id "cid")
             shepherd--mcp-tokens)
    (cl-letf (((symbol-function 'shepherd-mcp--http)
               (lambda (&rest _)
                 (list :status 400 :json '((error . "invalid_grant")
                                           (error_description . "expired"))))))
      (should-error (shepherd-mcp-access-token url)
                    :type 'error))))

(ert-deftest shepherd-mcp-oauth-token-file-is-private ()
  "The token file holds bearer tokens, so it must be owner-only."
  (let* ((directory (make-temp-file "shepherd-oauth-mode-" t))
         (shepherd-mcp-token-file (expand-file-name "tokens.el" directory))
         (shepherd--mcp-tokens (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (puthash "https://example.test/mcp"
                   (list :access "a" :refresh "r" :expires (+ (float-time) 60))
                   shepherd--mcp-tokens)
          (shepherd-mcp--save-tokens)
          (should (equal #o600 (file-modes shepherd-mcp-token-file))))
      (delete-directory directory t))))

(ert-deftest shepherd-mcp-oauth-header-precedence ()
  "A declared Authorization header wins; a stored token fills a gap.
Overriding an explicit header would be surprising, and inventing one for a
stdio server would leak a token into a local process."
  (let ((shepherd--mcp-tokens (make-hash-table :test #'equal))
        (url "https://example.test/mcp"))
    (puthash url (list :access "tok" :expires (+ (float-time) 3600))
             shepherd--mcp-tokens)
    (should (equal '(((name . "authorization") (value . "Bearer mine")))
                   (append (alist-get 'headers
                                      (shepherd--mcp-server-entry
                                       `(:name "a" :type "http" :url ,url
                                         :headers (("authorization" . "Bearer mine")))))
                           nil)))
    (should (equal "Bearer tok"
                   (shepherd-mcp--authorization-header
                    `(:name "b" :type "http" :url ,url))))
    (should-not (shepherd-mcp--authorization-header
                 '(:name "c" :command "bin")))
    ;; Through the entry builder, so the header really reaches the payload.
    (should (equal "Bearer tok"
                   (alist-get 'value
                              (aref (alist-get 'headers
                                               (shepherd--mcp-server-entry
                                                `(:name "d" :type "http" :url ,url)))
                                    0))))))

(ert-deftest shepherd-mcp-oauth-callback-query-parsing ()
  "The redirect's query is read from the first \"?\".
`url-generic-parse-url' treats a bare path as a host and moves the query
into the path, which silently produced a wrong code."
  (should (equal '(("code" . "abc") ("state" . "xyz"))
                 (sort (shepherd-mcp--query-params "/callback?code=abc&state=xyz")
                       (lambda (a b) (string< (car a) (car b))))))
  ;; Percent escapes are decoded, so the code is usable as a form value.
  (should (equal '(("code" . "a b"))
                 (shepherd-mcp--query-params "/callback?code=a%20b")))
  (should-not (shepherd-mcp--query-params "/callback"))
  ;; The code itself may contain characters a naive split would eat.
  (should (equal "x+y/z="
                 (cdr (assoc "code"
                             (shepherd-mcp--query-params
                              "/cb?code=x%2By%2Fz%3D&state=2"))))))

(ert-deftest shepherd-mcp-oauth-pkce-challenge-matches-verifier ()
  "The S256 challenge is the base64url SHA-256 of the verifier.
A mismatch is rejected by the server, so this is the one piece of PKCE that
has to be exactly right."
  (let* ((pair (shepherd-mcp--pkce-pair))
         (verifier (car pair))
         (challenge (cdr pair)))
    (should (stringp verifier))
    ;; RFC 7636: 43 to 128 characters.  A shorter verifier is rejected by
    ;; servers that validate the range, which real ones do.
    (should (<= 43 (length verifier) 128))
    (should (equal challenge
                   (shepherd-mcp--base64url
                    (secure-hash 'sha256 verifier nil nil t))))
    ;; base64url, not standard base64: no padding, no + or /.
    (should-not (string-match-p "[+/=]" challenge))
    ;; Two logins must not reuse the same verifier.
    (should-not (equal verifier (car (shepherd-mcp--pkce-pair))))))

(ert-deftest shepherd-mcp-forget-removes-token-from-disk ()
  "Forgetting a token drops it from memory and the file.
Without this the token file accumulates live credentials for servers the
user has removed."
  (let* ((directory (make-temp-file "shepherd-forget-" t))
         (shepherd-mcp-token-file (expand-file-name "tokens.el" directory))
         (shepherd--mcp-tokens (make-hash-table :test #'equal))
         (keep "https://keep.test/mcp")
         (drop "https://drop.test/mcp"))
    (unwind-protect
        (progn
          (puthash keep (list :access "a" :expires (+ (float-time) 60))
                   shepherd--mcp-tokens)
          (puthash drop (list :access "b" :expires (+ (float-time) 60))
                   shepherd--mcp-tokens)
          (shepherd-mcp--save-tokens)
          (should (shepherd-mcp-forget drop))
          ;; Gone from memory and from what a restart would read back.
          (should-not (shepherd-mcp--token drop))
          (setq shepherd--mcp-tokens (make-hash-table :test #'equal))
          (shepherd-mcp--load-tokens)
          (should-not (shepherd-mcp--token drop))
          (should (equal "a" (plist-get (shepherd-mcp--token keep) :access)))
          ;; Forgetting twice reports nothing to do.
          (should-not (shepherd-mcp-forget drop))
          (should-not (shepherd-mcp-forget "https://never.test/mcp")))
      (delete-directory directory t))))

(ert-deftest shepherd-mcp-remove-drops-the-token-too ()
  "Removing a declared server also deletes its token."
  (let* ((directory (make-temp-file "shepherd-rm-" t))
         (shepherd-mcp-file (expand-file-name "servers.el" directory))
         (shepherd-mcp-token-file (expand-file-name "tokens.el" directory))
         (shepherd-mcp-servers nil)
         (shepherd--mcp-file-servers nil)
         (shepherd--mcp-tokens (make-hash-table :test #'equal))
         (url "https://gone.test/mcp"))
    (unwind-protect
        (progn
          (shepherd-mcp-add "gone" "http" url nil nil nil)
          (puthash url (list :access "a" :expires (+ (float-time) 60))
                   shepherd--mcp-tokens)
          (shepherd-mcp--save-tokens)
          (should (shepherd-mcp--token url))
          (shepherd-mcp-remove "gone")
          (should-not shepherd--mcp-file-servers)
          (should-not (shepherd-mcp--token url))
          ;; And it is gone from the file a restart would read.
          (setq shepherd--mcp-tokens (make-hash-table :test #'equal))
          (shepherd-mcp--load-tokens)
          (should-not (shepherd-mcp--token url)))
      (delete-directory directory t))))

(ert-deftest shepherd-mcp-all-servers-skipped-gets-one-summary ()
  "When every server fails, the transcript says so in one line.
Per-server notices alone leave the reader to join them up."
  (shepherd-tests--with-recovery-session
    (let ((shepherd-mcp-servers '((:name "one" :type "http" :url "http://127.0.0.1:9/mcp")
                                  (:name "two" :type "http" :url "http://127.0.0.1:9/mcp")))
          (shepherd--mcp-file-servers nil))
      (setf (shepherd-session-id session) nil)
      (shepherd--attach-session session nil nil)
      (shepherd-tests--reply
       session (car messages)
       '((error . ((code . -32603) (message . "Internal error")
                   (data . ((details . "one: ECONNREFUSED")))))))
      (shepherd-tests--reply
       session (car messages)
       '((error . ((code . -32603) (message . "Internal error")
                   (data . ((details . "two: ECONNREFUSED")))))))
      ;; Both were dropped, so the retry sends an empty list.
      (should (zerop (length (alist-get 'mcpServers (alist-get 'params (car messages))))))
      (shepherd-tests--reply session (car messages)
                             '((result . ((sessionId . "bare")))))
      (should (eq (shepherd-session-status session) 'idle))
      (let ((notices (mapcar #'shepherd-block-text
                             (seq-filter (lambda (b) (eq (shepherd-block-kind b) 'notice))
                                         (shepherd-session-blocks session)))))
        (should (cl-some (lambda (n) (string-match-p "started without 2 MCP servers" n))
                         notices))
        (should (cl-some (lambda (n) (string-match-p "one" n)) notices))
        (should (cl-some (lambda (n) (string-match-p "two" n)) notices))))))

(ert-deftest shepherd-title-normalizes-model-output ()
  "Quoted, marked-up or multi-line names are cleaned up or refused."
  (should (equal (shepherd--normalize-title "Plain title") "Plain title"))
  (should (equal (shepherd--normalize-title "\"Quoted\"") "Quoted"))
  (should (equal (shepherd--normalize-title "`Ticked`") "Ticked"))
  (should (equal (shepherd--normalize-title "**Bold**") "Bold"))
  (should (equal (shepherd--normalize-title "# Heading") "Heading"))
  (should (equal (shepherd--normalize-title "  padded  ") "padded"))
  ;; Refused: empty, multi-line, bulleted, or carrying control characters.
  (should-not (shepherd--normalize-title ""))
  (should-not (shepherd--normalize-title "   "))
  (should-not (shepherd--normalize-title "one\ntwo"))
  (should-not (shepherd--normalize-title "- bullet"))
  (should-not (shepherd--normalize-title "bell\u0007"))
  ;; Long names are clipped to the title limit.
  (let ((long (shepherd--normalize-title
               "A title that is definitely much longer than the limit allows")))
    (should (<= (length long) (1+ shepherd-title-limit)))
    (should (string-suffix-p "…" long))))

(ert-deftest shepherd-concealed-table-markup-keeps-columns-aligned ()
  "Real italic/bold faces and concealed links align on every rendered row."
  (save-window-excursion
    (let ((shepherd-table-max-width 40))
      (with-temp-buffer
        (set-window-buffer (selected-window) (current-buffer))
        (let* ((text (concat "| Name | Value |\n|---|---|\n"
                             "| `x` | **one** |\n| **ab** | `two` |\n"
                             "| long | *three* |\n"
                             "| [label](https://example.test) | four |\n"
                             "| \\*literal\\* | five |\n"))
               (entry (shepherd-tests--table-session text))
               (session (car entry)) (block (cdr entry)))
          (dotimes (_ 2)
            (shepherd-transcript-render session)
            (goto-char (shepherd--view-body-start block))
            (let (first-widths second-widths)
              (while (< (point) (shepherd--view-end block))
                (let ((start (line-beginning-position))
                      (end (line-end-position)) separators)
                  (while (search-forward "|" end t)
                    (unless (equal (get-char-property (1- (point)) 'display) "")
                      (push (1- (point)) separators)))
                  (setq separators (nreverse separators))
                  (when (= (length separators) 3)
                    (push (car (window-text-pixel-size (selected-window) start (nth 1 separators)))
                          first-widths)
                    (push (car (window-text-pixel-size (selected-window) start (nth 2 separators)))
                          second-widths)
                    (should (<= (car (window-text-pixel-size (selected-window) start end))
                                (* (shepherd-table-effective-width) (frame-char-width)))))
                  (forward-line 1)))
              (should (= (length first-widths) 7))
              (should (<= (- (apply #'max first-widths) (apply #'min first-widths)) 1))
              (should (<= (- (apply #'max second-widths) (apply #'min second-widths)) 1)))
            (should (equal-including-properties
                     (filter-buffer-substring (shepherd--view-body-start block)
                                              (shepherd--view-end block)) text))
            (shepherd--set-folded session block t)
            (shepherd--set-folded session block nil)))))))

(ert-deftest shepherd-prompt-rows-keep-the-rail-out-of-its-own-cell ()
  "The rail and gap keep their separate faces on wrapped prompt lines."
  (should-not (cl-some (lambda (clause) (plist-member (cdr clause) :background))
                       (get 'shepherd-prompt-edge 'face-defface-spec)))
  (with-temp-buffer
    (shepherd-mode)
    (let* ((text "A prompt long enough to wrap in a narrow window.")
           (prompt (shepherd-block--create :kind 'prompt :text-cache text :open nil))
           (session (shepherd-session--create
                     :cwd temporary-file-directory :buffer (current-buffer)
                     :blocks (list prompt))))
      (setq-local shepherd--session session)
      (shepherd-transcript-render session)
      (let* ((start (point-min))
             (gap-end (+ start 1 shepherd-transcript-prompt-indent))
             (newline (save-excursion (goto-char start) (line-end-position))))
        (should (equal (buffer-substring-no-properties start (1+ start))
                       shepherd-transcript-prompt-rail))
        (should (eq (get-text-property start 'face) 'shepherd-prompt-edge))
        (should (cl-every (lambda (pos) (eq (get-text-property pos 'face)
                                            'shepherd-prompt))
                          (number-sequence (1+ start) (1- gap-end))))
        (should (equal (substring-no-properties
                        (get-text-property start 'wrap-prefix))
                       (buffer-substring-no-properties start gap-end)))
        (should (eq (get-text-property 0 'face
                                       (get-text-property start 'wrap-prefix))
                    'shepherd-prompt-edge))
        ;; The prefix has to reach the row's last character: setting it on
        ;; the rail alone leaves wrapped lines starting at column 0.
        (should (equal-including-properties
                 (get-text-property (1- newline) 'wrap-prefix)
                 (get-text-property start 'wrap-prefix)))
        ;; The newline is not a continuation of anything, so it carries no
        ;; prefix; keeping it off there also keeps the property off the
        ;; empty final line of a view that ends with a prompt.
        (should-not (get-text-property newline 'wrap-prefix))
        (should (eq (get-text-property start 'shepherd-prompt-line) t))))))

(ert-deftest shepherd-copying-transcript-yanks-raw-markdown ()
  "Copying rendered prose or folded output must not export display properties."
  (let ((kill-ring nil)
        (kill-ring-yank-pointer nil)
        (last-command nil)
        (this-command nil)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil)
        (select-enable-clipboard nil)
        (select-enable-primary nil))
    (with-temp-buffer
      (shepherd-mode)
      (let* ((answer-text (concat "**bold** and `**literal**`, [label](https://example.test).\n\n"
                                  "| Name  | Value |\n|-------|-------|\n"
                                  "| **x** | `y`   |\n"))
             (tool-text "**literal tool output**\n")
             (answer (shepherd-block--create :id 1 :kind 'answer
                                            :text-cache answer-text :open nil))
             (tool (shepherd-block--create :id 2 :kind 'tool :title "Output"
                                          :text-cache tool-text :open nil))
             (prompt (shepherd-block--create :kind 'prompt :text-cache "Copy this turn" :open nil))
             (session (shepherd-session--create
                       :cwd temporary-file-directory :buffer (current-buffer) :blocks (list tool answer prompt))))
        (setq-local shepherd--session session)
        (shepherd-tests--attach-activity session prompt (list tool))
        (shepherd-transcript-render session)
        (cl-labels ((copy-and-yank (block expected)
                      (kill-ring-save (shepherd--view-body-start block)
                                      (shepherd--view-end block))
                      (should (equal-including-properties (current-kill 0 t) expected))
                      (with-temp-buffer
                        (yank)
                        (should (equal-including-properties (buffer-string) expected)))))
          (copy-and-yank answer answer-text)
          (save-window-excursion
            (shepherd-tests--with-activity session prompt
              (shepherd--set-folded session tool t)
              (copy-and-yank tool tool-text))))))))

(ert-deftest shepherd-naming-sessions-stay-out-of-the-list ()
  "A session started only to generate a title must not appear as a row.
omp persists one whatever the flags say -- `--no-session' has no effect over
ACP -- so the list has to drop them, or every named session adds a row
titled after the scaffolding sentence."
  (let ((tmp (file-name-as-directory (expand-file-name temporary-file-directory)))
        (keep (file-name-as-directory (expand-file-name "~/src/shepherd"))))
    (should (shepherd--naming-cwd-p (concat tmp "shepherd-titleABC123/")))
    ;; A real session in a temp dir is still a session.
    (should-not (shepherd--naming-cwd-p (concat tmp "other-123/")))
    (should-not (shepherd--naming-cwd-p keep))
    (should-not (shepherd--naming-cwd-p (concat keep "src/shepherd-title/")))))

;;; Sound tests appended to the suite.

(ert-deftest shepherd-sound-handles-headless-discovery ()
  "No installed player is a valid state; an explicit setting stays explicit."
  (cl-letf (((symbol-function 'executable-find) (lambda (_program) nil)))
    (let ((shepherd-sound-player nil))
      (should-not (shepherd--sound-player))
      (should-not (shepherd-sound-available-p))
      (should-not (shepherd--play-sound-file "/unused/sound.aiff")))
    (let ((shepherd-sound-player '("missing-player" "--flag")))
      (should (equal (shepherd--sound-player) '("missing-player" "--flag")))
      (should-not (shepherd-sound-available-p)))))

(ert-deftest shepherd-sound-selects-a-compatible-automatic-player ()
  "Automatic discovery must not select ALSA's PCM player for Ogg sounds."
  (let ((shepherd-sound-player nil)
        (shepherd-finish-sound t)
        (shepherd-default-sound "/fixture/complete.oga")
        (installed '("aplay")))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (program)
                 (when (member program installed)
                   (concat "/fixture/bin/" program)))))
      (let ((shepherd-finish-sound nil))
        (should (equal (shepherd--sound-player) '("aplay"))))
      (should-not (shepherd--sound-player))
      (should-not (shepherd-sound-available-p))
      ;; Playback's actual file takes precedence over the configured default.
      (should (equal (shepherd--sound-player "/fixture/complete.WAV") '("aplay")))
      (let ((shepherd-finish-sound "/fixture/complete.WAV"))
        (should (equal (shepherd--sound-player) '("aplay")))
        (should (shepherd-sound-available-p)))
      (setq installed '("aplay" "ffplay"))
      (should (equal (shepherd--sound-player)
                     '("ffplay" "-nodisp" "-autoexit" "-loglevel" "quiet")))
      (should (shepherd-sound-available-p))
      ;; An explicit command remains the user's deliberate override.
      (let ((shepherd-sound-player '("aplay" "--quiet")))
        (should (equal (shepherd--sound-player) '("aplay" "--quiet")))))))

(ert-deftest shepherd-sound-respects-the-visibility-gate ()
  "Sound only for a turn the reader was not looking at."
  (let* ((session (shepherd-session--create :cwd temporary-file-directory :status 'idle))
         (sound-file (make-temp-file "shepherd-finish-sound-" nil ".aiff"))
         (calls 0)
         (visible nil)
         (shepherd-finish-sound sound-file)
         (shepherd-default-sound nil)
         (shepherd--sound-warned nil))
    (unwind-protect
        (cl-letf (((symbol-function 'shepherd--play-sound-file)
                   (lambda (file)
                     (should (equal file sound-file))
                     (cl-incf calls)
                     t))
                  ((symbol-function 'shepherd-session-visible-p)
                   (lambda (_session) visible)))
          (shepherd-maybe-play-finish-sound session)
          (should (= calls 1))
          (setq calls 0 visible t)
          (shepherd-maybe-play-finish-sound session)
          (should (= calls 0))
          ;; Disabled means disabled, whatever the visibility.
          (setq visible nil)
          (let ((shepherd-finish-sound nil))
            (shepherd-maybe-play-finish-sound session)
            (should (= calls 0))))
      (delete-file sound-file))))

(ert-deftest shepherd-sound-warns-once-about-a-missing-file ()
  "A missing sound file is reported once, not at every turn boundary."
  (let ((shepherd-finish-sound "/nonexistent/shepherd-sound.aiff")
        (shepherd--sound-warned nil)
        (warnings 0)
        (calls 0))
    (cl-letf (((symbol-function 'shepherd--play-sound-file)
               (lambda (_file) (cl-incf calls) t))
              ((symbol-function 'shepherd-session-visible-p) (lambda (_s) nil))
              ((symbol-function 'display-warning)
               (lambda (&rest _) (cl-incf warnings))))
      (dotimes (_ 3)
        (shepherd-maybe-play-finish-sound
         (shepherd-session--create :cwd temporary-file-directory :status 'idle)))
      (should (= warnings 1))
      (should (= calls 0)))))

(defconst shepherd-tests--png
  "iVBORw0KGgoAAAANSUhEUgAAABAAAAAICAYAAADwdn+XAAAAGklEQVR4nGP4oKHxHx/WSPmAFzOMGjAcDAAA9icukJRjwNsAAAAASUVORK5CYII=")

(defmacro shepherd-tests--with-transcript (session &rest body)
  "Run BODY with an isolated SESSION and its real disposable transcript."
  (declare (indent 1) (debug (symbolp body)))
  `(save-window-excursion
     (with-temp-buffer
       (shepherd-mode)
       (let* ((,session (shepherd-session--create
                         :id "activity-test" :cwd temporary-file-directory
                         :title "Activity test" :status 'idle
                         :buffer (current-buffer)))
              (shepherd--sessions (list ,session))
              (shepherd--recorded-cache nil)
              (shepherd-generate-titles nil)
              (shepherd-turn-hook nil)
              (shepherd-turn-finished-hook nil)
              (shepherd-question-waiting-hook nil))
         (setq-local shepherd--session ,session)
         (unwind-protect
             (progn ,@body)
           (when-let* ((timer (shepherd-session-settle-timer ,session)))
             (cancel-timer timer))
           (when-let* ((activity (shepherd-session-activity-buffer ,session))
                       (live (buffer-live-p activity)))
             (kill-buffer activity)))))))

(defmacro shepherd-tests--with-delete-fixture (&rest body)
  "Run BODY with owned processes, real views and isolated session metadata."
  (declare (indent 0) (debug t))
  `(shepherd-tests--with-names-file
     (let* ((shepherd-sessions-root (expand-file-name "sessions" directory))
            (project (expand-file-name "project" shepherd-sessions-root))
            (target (shepherd-session--create
                     :id "delete-target" :cwd directory :status 'idle
                     :last-activity (float-time) :cost 3.0))
            (other (shepherd-session--create
                    :id "delete-other" :cwd directory :status 'idle
                    :last-activity (float-time) :cost 3.0))
            (shepherd--sessions (list target other))
            (shepherd--recorded-cache (list (list nil (float-time))))
            (shepherd--session-file-cache nil)
            (shepherd--session-file-stamp (float-time))
            (shepherd-costs--location-cache (make-hash-table :test #'equal))
            (shepherd-costs--totals-cache (make-hash-table :test #'equal))
            (list-buffer (generate-new-buffer " *shepherd-delete-list*"))
            (shepherd-list-buffer-name (buffer-name list-buffer))
            views processes target-files other-files protected-files)
       (unwind-protect
           (progn
             (make-directory project t)
             (dolist (session (list target other))
               (let* ((id (shepherd-session-id session))
                      (file (expand-file-name (concat "2026-11-12_" id ".jsonl") project))
                      (side (string-remove-suffix ".jsonl" file))
                      (files (list file (expand-file-name "__advisor.jsonl" side)
                                   (expand-file-name "child.jsonl" side)))
                      (process (make-pipe-process :name id :noquery t))
                      (view (generate-new-buffer " *shepherd-delete-view*")))
                 (push process processes)
                 (push view views)
                 (setf (shepherd-session-process session) process
                       (shepherd-session-buffer session) view)
                 (set-process-sentinel
                  process (lambda (proc event)
                            (shepherd--process-sentinel session proc event)))
                 (make-directory side t)
                 (dolist (path files)
                   (with-temp-file path
                     (insert (json-serialize `((type . "session") (version . 3) (id . ,id))) "\n")
                     (insert (json-serialize
                              '((type . "message")
                                (message . ((usage . ((cost . ((total . 1.0))))))))) "\n")))
                 (if (eq session target) (setq target-files files) (setq other-files files))
                 (push (cons id file) shepherd--session-file-cache)
                 (with-current-buffer view
                   (shepherd-mode)
                   (setq-local shepherd--session session)
                   (shepherd--start-prompt-block session "Keep this conversation")
                   (shepherd--append-text session 'answer "Historical answer")
                   (shepherd-transcript-render session))
                 (shepherd-rename-session session (concat "Local " id))
                 (should (shepherd-costs-breakdown session))
                 (push (list :id id :cwd directory :title (shepherd-session-title session)
                             :updated (float-time)) (cdr (shepherd--recorded-snapshot nil)))))
             (setq protected-files
                   (list (concat (car target-files) ".bak")
                         (concat (car target-files) ".lock")
                         (concat (car target-files) ".lock.os")
                         (concat (cadr target-files) ".bak")))
             (dolist (path protected-files)
               (with-temp-file path (insert "Unowned backup or lock")))
             (with-current-buffer list-buffer
               (shepherd-list-mode)
               (shepherd-list--refresh))
             ,@body
             (dolist (path protected-files)
               (should (file-regular-p path))
               (with-temp-buffer
                 (insert-file-contents path)
                 (should (equal (buffer-string) "Unowned backup or lock")))))
         (dolist (process processes)
           (when (process-live-p process)
             (set-process-sentinel process #'ignore)
             (delete-process process)))
         (dolist (session (list target other))
           (when-let* ((timer (shepherd-session-settle-timer session)))
             (cancel-timer timer)))
         (dolist (view (cons list-buffer views))
           (when (buffer-live-p view) (kill-buffer view)))))))

(defun shepherd-tests--select-session-row (id)
  "Select the actual live or stored list row for ID."
  (let ((row (catch 'found
               (magit-map-sections
                (lambda (section)
                  (when (and (memq (oref section type)
                                   '(shepherd-list-live-section shepherd-list-stored-section))
                             (equal (magit-section-ident-value section) id))
                    (throw 'found section))))
               nil)))
    (should row)
    (goto-char (oref row start))
    (shepherd-list--entry-at-point)))

(defun shepherd-tests--await-roster-catch-up ()
  "Dispatch the pending roster redraw, with a bounded wait."
  (let ((deadline (+ (float-time) 2)))
    (while (and shepherd-list--catch-up-timer (< (float-time) deadline))
      (sleep-for 0.05))
    (should-not shepherd-list--catch-up-timer)))

(defun shepherd-tests--saved-names ()
  "Read the isolated names file, including changes persisted by deletion."
  (with-temp-buffer
    (insert-file-contents shepherd-names-file)
    (read (current-buffer))))

(ert-deftest shepherd-delete-cancel-preserves-live-session-and-history ()
  "Declining deletion leaves the process, transcript and every cache intact."
  (shepherd-tests--with-delete-fixture
    (let ((history (copy-tree shepherd--recorded-cache))
          (index (copy-tree shepherd--session-file-cache))
          (names (shepherd-tests--saved-names))
          (locations (copy-hash-table shepherd-costs--location-cache))
          (totals (copy-hash-table shepherd-costs--totals-cache))
          (view (shepherd-session-buffer target)))
      (with-current-buffer list-buffer
        (should (eq (car (shepherd-tests--select-session-row "delete-target")) 'live))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil))
                  ((symbol-function 'shepherd--delete-stored-session)
                   (lambda (&rest _) (error "Declined deletion reached backend"))))
          (call-interactively #'shepherd-delete-session))
        (should (eq (cdr (shepherd-list--entry-at-point)) target)))
      (should (process-live-p (shepherd-session-process target)))
      (should (memq target shepherd--sessions))
      (should (eq (shepherd-session-status target) 'idle))
      (should (buffer-live-p view))
      (with-current-buffer view (should (string-match-p "Historical answer" (buffer-string))))
      (should (equal shepherd--recorded-cache history))
      (should (equal shepherd--session-file-cache index))
      (should (equal (shepherd-tests--saved-names) names))
      (should (equal (gethash "delete-target" shepherd--renamed) "Local delete-target"))
      (should (equal (hash-table-count shepherd-costs--location-cache) (hash-table-count locations)))
      (maphash (lambda (key value) (should (equal (gethash key shepherd-costs--location-cache) value))) locations)
      (should (equal (hash-table-count shepherd-costs--totals-cache) (hash-table-count totals)))
      (maphash (lambda (key value) (should (equal (gethash key shepherd-costs--totals-cache) value))) totals))))

(ert-deftest shepherd-delete-preparation-quit-preserves-history-and-local-state ()
  "C-g while preparing native deletion stops writers without deleting history."
  (dolist (phase '("initialize" "session/resume" "advertisement"))
    (ert-info ((format "Quit during %s" phase))
      (shepherd-tests--with-delete-fixture
        (let ((history (copy-tree shepherd--recorded-cache))
              (index (copy-tree shepherd--session-file-cache))
              (names (shepherd-tests--saved-names))
              (locations (copy-hash-table shepherd-costs--location-cache))
              (totals (copy-hash-table shepherd-costs--totals-cache))
              (view (shepherd-session-buffer target))
              (files (mapcar (lambda (path)
                               (cons path (with-temp-buffer
                                            (insert-file-contents path)
                                            (buffer-string))))
                             (append target-files other-files protected-files)))
              (now (float-time))
              (shepherd-list-timeout 1.0)
              (shepherd-delete-timeout 5.0)
              (quit-flag nil)
              (debug-on-quit nil)
              native-worker pending notification-worker prompted)
          (unwind-protect
              (with-current-buffer view
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                          ((symbol-function 'float-time) (lambda (&rest _) now))
                          ((symbol-function 'shepherd--spawn-process)
                           (lambda (worker)
                             (setq native-worker worker)
                             (let ((process (make-pipe-process :name "delete-quit" :noquery t)))
                               (push process processes)
                               process)))
                          ((symbol-function 'accept-process-output)
                           (lambda (&rest _)
                             (cl-incf now 0.25)
                             ;; Use Emacs's real wait primitive to consume a
                             ;; pending reader quit.  If quitting is deferred,
                             ;; make the provider ready so a broken boundary
                             ;; proceeds into native deletion.
                             (setq quit-flag t)
                             (sit-for 0)
                             (when pending
                               (funcall (car pending) `((result . ,(cdr pending))))
                               (setq pending nil))
                             (when notification-worker
                               (shepherd--apply-update
                                notification-worker
                                '((sessionUpdate . "available_commands_update")
                                  (availableCommands . [((name . "session"))])))
                               (setq notification-worker nil))
                             t))
                          ((symbol-function 'shepherd--request)
                           (lambda (worker method _params &optional callback)
                             (let ((reply
                                    (pcase method
                                      ("initialize" '((protocolVersion . 1)))
                                      ("session/resume"
                                       (if (member phase '("session/resume" "advertisement"))
                                           (setq notification-worker worker)
                                         (shepherd--apply-update
                                          worker
                                          '((sessionUpdate . "available_commands_update")
                                            (availableCommands . [((name . "session"))]))))
                                       '((sessionId . "delete-target")))
                                      ("session/prompt"
                                       (setq prompted t)
                                       (shepherd--append-text worker 'answer "Session deleted: delete-target")
                                       '((stopReason . "end_turn")))
                                      ("session/list"
                                       (if prompted '((sessions . []))
                                         '((sessions . [((sessionId . "delete-target"))]))))
                                      (_ (error "Unexpected native method: %s" method)))))
                               (if (equal method phase)
                                   (setq pending (cons callback reply))
                                 (funcall callback `((result . ,reply))))))))
                  (should (eq (condition-case nil
                                  (progn (call-interactively #'shepherd-delete-session) 'returned)
                                (quit 'quit))
                              'quit))))
            ;; A failed assertion must not leak a pending quit into later ERTs.
            (let ((inhibit-quit t)) (setq quit-flag nil)))
          (should-not prompted)
          (should native-worker)
          (should-not (process-live-p (shepherd-session-process native-worker)))
          (should (eq (shepherd-session-status native-worker) 'stopped))
          (should (hash-table-empty-p (shepherd-session-pending native-worker)))
          (should-not (process-live-p (shepherd-session-process target)))
          (should (eq (shepherd-session-status target) 'stopped))
          (should-not (memq target shepherd--sessions))
          (should (process-live-p (shepherd-session-process other)))
          (should (buffer-live-p view))
          (should (buffer-live-p (shepherd-session-buffer other)))
          (should (buffer-live-p list-buffer))
          (with-current-buffer view
            (should (string-match-p "Historical answer" (buffer-string))))
          (dolist (entry files)
            (should (file-regular-p (car entry)))
            (with-temp-buffer
              (insert-file-contents (car entry))
              (should (equal (buffer-string) (cdr entry)))))
          (should (equal shepherd--recorded-cache history))
          (should (equal shepherd--session-file-cache index))
          (should (equal (shepherd-tests--saved-names) names))
          (should (equal (gethash "delete-target" shepherd--renamed) "Local delete-target"))
          (should (equal (gethash "delete-other" shepherd--renamed) "Local delete-other"))
          (should (= (hash-table-count shepherd-costs--location-cache) (hash-table-count locations)))
          (maphash (lambda (key value)
                     (should (equal (gethash key shepherd-costs--location-cache) value)))
                   locations)
          (should (= (hash-table-count shepherd-costs--totals-cache) (hash-table-count totals)))
          (maphash (lambda (key value)
                     (should (equal (gethash key shepherd-costs--totals-cache) value)))
                   totals))))))

(ert-deftest shepherd-delete-resume-outlasts-inventory-timeout-and-cleans-local-state ()
  "A slow resume within the deletion bound still completes native deletion."
  (shepherd-tests--with-delete-fixture
    (shepherd-stop target)
    (let ((view (shepherd-session-buffer target))
          (other-costs (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) other-files))
          (now (float-time))
          (shepherd-list-timeout 0.01)
          (shepherd-delete-timeout 5.0)
          native-worker resume-reply resume-ready-at prompted)
      (save-window-excursion
        (switch-to-buffer list-buffer)
        (shepherd-list--refresh)
        (shepherd-tests--select-session-row "delete-target")
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'float-time) (lambda (&rest _) now))
                  ((symbol-function 'shepherd--spawn-process)
                   (lambda (worker)
                     (setq native-worker worker)
                     (let ((process (make-pipe-process :name "delete-slow-resume" :noquery t)))
                       (push process processes)
                       process)))
                  ((symbol-function 'accept-process-output)
                   (lambda (&rest _)
                     (cl-incf now 0.25)
                     ;; No sleep: the first event-loop boundary has no reply,
                     ;; so inventory's tiny bound cannot accidentally suffice.
                     (when (and resume-reply (>= now resume-ready-at))
                       (funcall resume-reply '((result . ((sessionId . "delete-target")))))
                       (setq resume-reply nil)
                       (shepherd--apply-update
                        native-worker
                        '((sessionUpdate . "available_commands_update")
                          (availableCommands . [((name . "session")
                                                 (description . "Manage sessions"))]))))
                     t))
                  ((symbol-function 'shepherd--request)
                   (lambda (worker method _params &optional callback)
                     (pcase method
                       ("initialize" (funcall callback '((result . ((protocolVersion . 1))))))
                       ("session/resume"
                        (setq resume-reply callback resume-ready-at (+ now 0.5)))
                       ("session/prompt"
                        (setq prompted t)
                        ;; Mock only the provider's fixture-owned deletion:
                        ;; Shepherd must not unlink artifacts or lock sidecars.
                        (dolist (path target-files) (delete-file path))
                        (shepherd--append-text worker 'answer "Session deleted: delete-target")
                        (funcall callback '((result . ((stopReason . "end_turn"))))))
                       ("session/list"
                        (funcall callback
                                 (if prompted '((result . ((sessions . []))))
                                   '((result . ((sessions . [((sessionId . "delete-target"))])))))))
                       (_ (error "Unexpected native method: %s" method))))))
          (call-interactively #'shepherd-delete-session))
        (should (eq (cdr (shepherd-tests--select-session-row "delete-other")) other)))
      (should-not (buffer-live-p view))
      (should (buffer-live-p (shepherd-session-buffer other)))
      (should (process-live-p (shepherd-session-process other)))
      (should-not (process-live-p (shepherd-session-process native-worker)))
      (dolist (path target-files) (should-not (file-exists-p path)))
      (dolist (path other-files) (should (file-regular-p path)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :id)) (shepherd--recorded-last))
                     '("delete-other")))
      (should-not (gethash "delete-target" shepherd--renamed))
      (should-not (assoc "delete-target" (shepherd-tests--saved-names)))
      (should (assoc "delete-other" (shepherd-tests--saved-names)))
      (should-not shepherd--session-file-cache)
      (should-not (gethash (cons (shepherd-costs--sessions-root) "delete-target")
                           shepherd-costs--location-cache))
      (should (gethash (cons (shepherd-costs--sessions-root) "delete-other")
                      shepherd-costs--location-cache))
      (dolist (path target-files) (should-not (gethash path shepherd-costs--totals-cache)))
      (should (equal (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) other-files)
                     other-costs)))))

(ert-deftest shepherd-delete-live-stops-all-attachments-and-closes-only-matching-views ()
  "Confirmed deletion removes duplicate attachments and old matching transcripts."
  (shepherd-tests--with-delete-fixture
    (let* ((duplicate (shepherd-session--create
                       :id "delete-target" :cwd directory :status 'idle))
           (stopped (shepherd-session--create
                     :id "delete-target" :cwd directory :status 'stopped))
           (title-process (make-pipe-process :name "delete-title" :noquery t))
           (title-agent (shepherd-session--create
                         :status 'idle :process title-process
                         :title-resources (shepherd-title-resources--create :process title-process)))
           (duplicate-process (make-pipe-process :name "delete-duplicate" :noquery t))
           (view (shepherd-session-buffer target)))
      (push title-process processes)
      (push duplicate-process processes)
      (setf (shepherd-session-process duplicate) duplicate-process)
      (push duplicate shepherd--sessions)
      ;; This agent targets a session object no longer in the live list.
      (puthash title-agent stopped shepherd--title-targets)
      (dolist (session (list duplicate stopped))
        (let ((view (generate-new-buffer " *shepherd-delete-old-view*")))
          (push view views)
          (setf (shepherd-session-buffer session) view)
          (with-current-buffer view
            (shepherd-mode)
            (setq-local shepherd--session session))))
      (with-current-buffer list-buffer
        (shepherd-list--refresh)
        (shepherd-tests--select-session-row "delete-target"))
      (with-current-buffer view
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'shepherd--delete-stored-session)
                   (lambda (&rest _)
                     ;; Native deletion must not race any owned writer, but
                     ;; its acknowledgement has not authorized view disposal.
                     (should-not (process-live-p (shepherd-session-process target)))
                     (should-not (process-live-p duplicate-process))
                     (should-not (process-live-p title-process))
                     (should (buffer-live-p view))
                     (should (buffer-live-p (shepherd-session-buffer stopped)))
                     t)))
          (call-interactively #'shepherd-delete-session)))
      (should-not (buffer-live-p view))
      ;; Closing the invoking transcript leaves the hidden roster untouched.
      (with-current-buffer list-buffer
        (should (shepherd-tests--select-session-row "delete-target")))
      (save-window-excursion
        (switch-to-buffer list-buffer)
        (run-hook-with-args 'pre-redisplay-functions (selected-window))
        (shepherd-tests--await-roster-catch-up)
        (let (present)
          (magit-map-sections
           (lambda (section)
             (when (and (memq (oref section type)
                              '(shepherd-list-live-section shepherd-list-stored-section))
                        (equal (magit-section-ident-value section) "delete-target"))
               (setq present t))))
          (should-not present))
        (should (eq (cdr (shepherd-tests--select-session-row "delete-other")) other)))
      (dolist (session (list target duplicate stopped))
        (should (eq (shepherd-session-status session) 'stopped))
        (should-not (memq session shepherd--sessions))
        (should-not (buffer-live-p (shepherd-session-buffer session))))
      (should-not (process-live-p (shepherd-session-process target)))
      (should-not (process-live-p duplicate-process))
      (should-not (process-live-p title-process))
      (should-not (gethash title-agent shepherd--title-targets))
      (should (process-live-p (shepherd-session-process other)))
      (should (buffer-live-p (shepherd-session-buffer other)))
      (should (equal shepherd--sessions (list other)))
      (should-not (cl-find "delete-target" (shepherd--recorded-last) :test #'equal
                           :key (lambda (entry) (plist-get entry :id))))
      (should-not (gethash "delete-target" shepherd--renamed))
      (should-not (assoc "delete-target" (shepherd-tests--saved-names)))
      (should (assoc "delete-other" (shepherd-tests--saved-names)))
      (should-not shepherd--session-file-cache))))

(ert-deftest shepherd-delete-stored-removes-history-and-only-its-cost-caches ()
  "Deleting a stored row clears transcript and side totals without global eviction."
  (shepherd-tests--with-delete-fixture
    (shepherd-stop target)
    (let ((view (shepherd-session-buffer target))
          (other-costs (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) other-files)))
      (save-window-excursion
        (switch-to-buffer list-buffer)
        (shepherd-list--refresh)
        (should (eq (car (shepherd-tests--select-session-row "delete-target")) 'stored))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'shepherd--delete-stored-session) (lambda (&rest _) t)))
          (call-interactively #'shepherd-delete-session))
        (should-not (equal (magit-section-ident-value (magit-current-section)) "delete-target"))
        (should (eq (cdr (shepherd-tests--select-session-row "delete-other")) other)))
      (should-not (buffer-live-p view))
      (should (buffer-live-p (shepherd-session-buffer other)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :id)) (shepherd--recorded-last))
                     '("delete-other")))
      (should-not (gethash "delete-target" shepherd--renamed))
      (should-not (assoc "delete-target" (shepherd-tests--saved-names)))
      (should (assoc "delete-other" (shepherd-tests--saved-names)))
      (should-not shepherd--session-file-cache)
      (should-not (gethash (cons (shepherd-costs--sessions-root) "delete-target")
                           shepherd-costs--location-cache))
      (should (gethash (cons (shepherd-costs--sessions-root) "delete-other")
                      shepherd-costs--location-cache))
      (dolist (path target-files) (should-not (gethash path shepherd-costs--totals-cache)))
      (should (equal (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) other-files)
                     other-costs)))))

(ert-deftest shepherd-delete-backend-failure-retains-history-view-and-local-metadata ()
  "A failed native deletion may stop attachments but cannot discard the conversation."
  (shepherd-tests--with-delete-fixture
    (let ((history (copy-tree shepherd--recorded-cache))
          (index (copy-tree shepherd--session-file-cache))
          (names (shepherd-tests--saved-names))
          (view (shepherd-session-buffer target))
          (costs (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) target-files)))
      (with-current-buffer view
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'shepherd--delete-stored-session)
                   (lambda (&rest _) (error "Native deletion refused"))))
          (should-error (call-interactively #'shepherd-delete-session))))
      (should-not (process-live-p (shepherd-session-process target)))
      (should (eq (shepherd-session-status target) 'stopped))
      (should (buffer-live-p view))
      (with-current-buffer view (should (string-match-p "Historical answer" (buffer-string))))
      (should (process-live-p (shepherd-session-process other)))
      (should (equal shepherd--recorded-cache history))
      (should (equal shepherd--session-file-cache index))
      (should (equal (shepherd-tests--saved-names) names))
      (should (equal (gethash "delete-target" shepherd--renamed) "Local delete-target"))
      (should (gethash (cons (shepherd-costs--sessions-root) "delete-target")
                      shepherd-costs--location-cache))
      (should (equal (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) target-files) costs))
      (with-current-buffer list-buffer
        (shepherd-list--refresh)
        (should (eq (car (shepherd-tests--select-session-row "delete-target")) 'stored))))))

(ert-deftest shepherd-delete-post-inventory-second-page-retains-stored-session ()
  "A native ACK is insufficient when a later inventory page still has the session."
  (shepherd-tests--with-delete-fixture
    (shepherd-stop target)
    (let ((history (copy-tree shepherd--recorded-cache))
          (index (copy-tree shepherd--session-file-cache))
          (names (shepherd-tests--saved-names))
          (costs (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) target-files))
          prompted)
      (with-current-buffer list-buffer
        (shepherd-list--refresh)
        (shepherd-tests--select-session-row "delete-target")
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'shepherd--spawn-process)
                   (lambda (_worker)
                     (let ((process (make-pipe-process :name "delete-inventory" :noquery t)))
                       (push process processes)
                       process)))
                  ((symbol-function 'shepherd--request-sync)
                   (lambda (worker method params &rest _)
                     (pcase method
                       ("initialize" '((protocolVersion . 1)))
                       ("session/resume"
                        (setf (shepherd-session-commands worker) '((:name "session")))
                        '((sessionId . "delete-target")))
                       ("session/prompt"
                        (setq prompted t)
                        ;; Provider acknowledgement required before checking inventory absence.
                        (shepherd--append-text worker 'answer "Session deleted: delete-target")
                        '((stopReason . "end_turn")))
                       ("session/list"
                        (if (or (not prompted) (and (listp params) (alist-get 'cursor params)))
                            '((sessions . [((sessionId . "delete-target"))]))
                          '((sessions . [((sessionId . "delete-other"))])
                            (nextCursor . "second-page"))))
                       (_ (error "Unexpected native method: %s" method))))))
          (should-error (call-interactively #'shepherd-delete-session)))
        (should (equal (plist-get (cdr (shepherd-list--entry-at-point)) :id) "delete-target")))
      (should (buffer-live-p (shepherd-session-buffer target)))
      (should (equal shepherd--recorded-cache history))
      (should (equal shepherd--session-file-cache index))
      (should (equal (shepherd-tests--saved-names) names))
      (should (equal (gethash "delete-target" shepherd--renamed) "Local delete-target"))
      (should (gethash (cons (shepherd-costs--sessions-root) "delete-target")
                      shepherd-costs--location-cache))
      (should (equal (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) target-files) costs)))))

(ert-deftest shepherd-delete-waits-for-post-resume-command-advertisement ()
  "Deferred command metadata and trailing blank steps cannot hide confirmed deletion."
  (shepherd-tests--with-delete-fixture
    (shepherd-stop target)
    (let ((view (shepherd-session-buffer target))
          deferred-worker prompted)
      (save-window-excursion
        (switch-to-buffer list-buffer)
        (shepherd-list--refresh)
        (shepherd-tests--select-session-row "delete-target")
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'shepherd--spawn-process)
                   (lambda (_worker)
                     (let ((process (make-pipe-process :name "delete-deferred" :noquery t)))
                       (push process processes)
                       process)))
                  ((symbol-function 'accept-process-output)
                   (lambda (&rest _)
                     ;; Deliver the real notification only after resume has
                     ;; returned, at the next controlled event-loop boundary.
                     (when deferred-worker
                       (shepherd--apply-update
                        deferred-worker
                        '((sessionUpdate . "available_commands_update")
                          (availableCommands . [((name . "session")
                                                 (description . "Manage sessions"))])))
                       (setq deferred-worker nil))
                     t))
                  ((symbol-function 'shepherd--request-sync)
                   (lambda (worker method _params &rest _)
                     (pcase method
                       ("initialize" '((protocolVersion . 1)))
                       ("session/resume"
                        (setq deferred-worker worker)
                        '((sessionId . "delete-target")))
                       ("session/prompt"
                        (setq prompted t)
                        (shepherd--apply-update
                         worker '((sessionUpdate . "agent_message_chunk")
                                  (content . ((type . "text")
                                              (text . "Session deleted: delete-target")))))
                        (shepherd--apply-update
                         worker '((sessionUpdate . "agent_thought_chunk")
                                  (content . ((type . "text") (text . "Cleanup complete")))))
                        (shepherd--apply-update
                         worker '((sessionUpdate . "agent_message_chunk")
                                  (content . ((type . "text") (text . " \t\n")))))
                        '((stopReason . "end_turn")))
                       ("session/list"
                        (if prompted '((sessions . []))
                          '((sessions . [((sessionId . "delete-target"))]))))
                       (_ (error "Unexpected native method: %s" method))))))
          (call-interactively #'shepherd-delete-session))
        (should-not (equal (magit-section-ident-value (magit-current-section)) "delete-target"))
        (should (eq (cdr (shepherd-tests--select-session-row "delete-other")) other)))
      (should-not (buffer-live-p view))
      (should (buffer-live-p (shepherd-session-buffer other)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :id)) (shepherd--recorded-last))
                     '("delete-other")))
      (should-not (gethash "delete-target" shepherd--renamed))
      (should-not (assoc "delete-target" (shepherd-tests--saved-names)))
      (should (assoc "delete-other" (shepherd-tests--saved-names)))
      (should-not shepherd--session-file-cache)
      (should-not (gethash (cons (shepherd-costs--sessions-root) "delete-target")
                           shepherd-costs--location-cache))
      (dolist (path target-files) (should-not (gethash path shepherd-costs--totals-cache))))))

(ert-deftest shepherd-delete-later-error-overrides-acknowledgement-before-blank-step ()
  "A later cleanup error must preserve recovery data even after an ACK and blank step."
  (shepherd-tests--with-delete-fixture
    (shepherd-stop target)
    (let ((history (copy-tree shepherd--recorded-cache))
          (index (copy-tree shepherd--session-file-cache))
          (names (shepherd-tests--saved-names))
          (costs (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) target-files))
          prompted)
      (with-current-buffer list-buffer
        (shepherd-list--refresh)
        (shepherd-tests--select-session-row "delete-target")
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'shepherd--spawn-process)
                   (lambda (_worker)
                     (let ((process (make-pipe-process :name "delete-later-error" :noquery t)))
                       (push process processes)
                       process)))
                  ((symbol-function 'shepherd--request-sync)
                   (lambda (worker method _params &rest _)
                     (pcase method
                       ("initialize" '((protocolVersion . 1)))
                       ("session/resume"
                        (setf (shepherd-session-commands worker) '((:name "session")))
                        '((sessionId . "delete-target")))
                       ("session/prompt"
                        (setq prompted t)
                        (dolist (update
                                 '(((sessionUpdate . "agent_message_chunk")
                                    (content . ((type . "text")
                                                (text . "Session deleted: delete-target"))))
                                   ((sessionUpdate . "agent_thought_chunk")
                                    (content . ((type . "text") (text . "Checking artifacts"))))
                                   ((sessionUpdate . "agent_message_chunk")
                                    (content . ((type . "text") (text . "Artifact cleanup failed"))))
                                   ((sessionUpdate . "agent_thought_chunk")
                                    (content . ((type . "text") (text . "Leaving recovery data"))))
                                   ((sessionUpdate . "agent_message_chunk")
                                    (content . ((type . "text") (text . "\n\t "))))))
                          (shepherd--apply-update worker update))
                        '((stopReason . "end_turn")))
                       ("session/list"
                        (if prompted '((sessions . []))
                          '((sessions . [((sessionId . "delete-target"))]))))
                       (_ (error "Unexpected native method: %s" method))))))
          (let ((failure (should-error (call-interactively #'shepherd-delete-session))))
            (should (string-match-p "Artifact cleanup failed" (error-message-string failure)))))
        (should (equal (plist-get (cdr (shepherd-list--entry-at-point)) :id) "delete-target")))
      (should (buffer-live-p (shepherd-session-buffer target)))
      (should (process-live-p (shepherd-session-process other)))
      (should (equal shepherd--recorded-cache history))
      (should (equal shepherd--session-file-cache index))
      (should (equal (shepherd-tests--saved-names) names))
      (should (equal (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) target-files)
                     costs)))))

(ert-deftest shepherd-delete-missing-post-inventory-retains-stored-session ()
  "An omitted inventory field is not proof that native deletion completed."
  (shepherd-tests--with-delete-fixture
    (shepherd-stop target)
    (let ((history (copy-tree shepherd--recorded-cache))
          (index (copy-tree shepherd--session-file-cache))
          (names (shepherd-tests--saved-names))
          (costs (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) target-files))
          prompted)
      (with-current-buffer list-buffer
        (shepherd-list--refresh)
        (shepherd-tests--select-session-row "delete-target")
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'shepherd--spawn-process)
                   (lambda (_worker)
                     (let ((process (make-pipe-process :name "delete-malformed-inventory" :noquery t)))
                       (push process processes)
                       process)))
                  ((symbol-function 'shepherd--request-sync)
                   (lambda (worker method _params &rest _)
                     (pcase method
                       ("initialize" '((protocolVersion . 1)))
                       ("session/resume"
                        (setf (shepherd-session-commands worker) '((:name "session")))
                        '((sessionId . "delete-target")))
                       ("session/prompt"
                        (setq prompted t)
                        (shepherd--append-text worker 'answer "Session deleted: delete-target")
                        '((stopReason . "end_turn")))
                       ("session/list"
                        (if prompted '((nextCursor . nil))
                          '((sessions . [((sessionId . "delete-target"))]))))
                       (_ (error "Unexpected native method: %s" method))))))
          (should-error (call-interactively #'shepherd-delete-session)))
        (should (equal (plist-get (cdr (shepherd-list--entry-at-point)) :id) "delete-target")))
      (should (buffer-live-p (shepherd-session-buffer target)))
      (should (equal shepherd--recorded-cache history))
      (should (equal shepherd--session-file-cache index))
      (should (equal (shepherd-tests--saved-names) names))
      (should (equal (gethash "delete-target" shepherd--renamed) "Local delete-target"))
      (should (gethash (cons (shepherd-costs--sessions-root) "delete-target")
                      shepherd-costs--location-cache))
      (should (equal (mapcar (lambda (path) (gethash path shepherd-costs--totals-cache)) target-files) costs)))))

(defun shepherd-tests--block-text-position (block text)
  "Find literal TEXT inside BLOCK's real rendered body."
  (save-excursion
    (goto-char (shepherd--view-body-start block))
    (search-forward text (shepherd--view-end block))
    (- (point) (length text))))

(defun shepherd-tests--visible-text (&optional start end)
  "Return transcript text between START and END outside invisible folds."
  (apply #'string
         (cl-loop for position from (or start (point-min)) below (or end (point-max))
                  unless (invisible-p position)
                  collect (char-after position))))

(defun shepherd-tests--tab-block (block)
  "Use the transcript's real TAB command on BLOCK's heading."
  (goto-char (shepherd--view-start block))
  (call-interactively (lookup-key shepherd-mode-map (kbd "TAB"))))

(ert-deftest shepherd-activity-plans-update-only-the-selected-turn ()
  "Replacing a checklist preserves history; removing it retains the summary."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (let ((first (shepherd--start-prompt-block session "First plan turn")))
        (shepherd--apply-update session '((sessionUpdate . "plan")
                                         (entries . [((content . "Earlier checklist") (status . "pending"))])))
        (let ((first-plan (car (shepherd-session-blocks session)))
              (second (shepherd--start-prompt-block session "Second plan turn")))
          (shepherd--apply-update session '((sessionUpdate . "plan")
                                           (entries . [((content . "Initial checklist") (status . "pending"))])))
          (let ((second-plan (car (shepherd-session-blocks session)))
                (summary (shepherd-block-activity second)))
            (shepherd-tests--with-activity session second
              (shepherd--apply-update session '((sessionUpdate . "plan")
                                               (entries . [((content . "Updated checklist") (status . "completed"))])))
              (should (string-match-p "Updated checklist" (shepherd-tests--visible-text)))
              (should-not (string-match-p "Earlier checklist" (buffer-string)))
              (shepherd--apply-update session '((sessionUpdate . "plan") (entries . [])))
              (should-not (string-match-p "Updated checklist" (buffer-string))))
            (should (eq (shepherd-block-activity second) summary))
            (should-not (memq second-plan (shepherd-session-blocks session)))
            (should (string-match-p "Earlier checklist" (shepherd-block-text first-plan)))
            (should (shepherd--block-region summary))
            (shepherd-tests--with-activity session first
              (should (string-match-p "Earlier checklist" (shepherd-tests--visible-text))))))))))

(ert-deftest shepherd-plan-current-prefers-first-in-progress-by-position ()
  "An active step outranks pending work; duplicate text does not change its index."
  (dolist (case '((("completed" "pending" "in_progress" "in_progress") . 2)
                  (("pending" "pending" "completed") . 0)
                  (("completed" "pending" "pending") . 1)
                  (("completed" "completed") . nil)
                  (nil . nil)))
    (let* ((entries (mapcar (lambda (status)
                             (list :content "Repeated step" :status status))
                           (car case)))
           (session (shepherd-session--create :plan entries))
           (current (shepherd-plan-current session)))
      (if (cdr case)
          (progn
            (should (= (car current) (cdr case)))
            (should (eq (cdr current) (nth (cdr case) entries))))
        (should-not current)))))

(ert-deftest shepherd-plan-new-prompts-clear-live-state-not-archived-checklists ()
  "Live and replayed prompts clear both orphan and previous-turn live plans."
  (dolist (source '(live replay))
    (dolist (previous '(orphan turn))
      (shepherd-tests--with-transcript session
        (let ((old-prompt (when (eq previous 'turn)
                            (shepherd--start-prompt-block session "Earlier prompt"))))
          (shepherd--apply-update
           session '((sessionUpdate . "plan")
                     (entries . [((content . "Archived checklist") (status . "in_progress"))])))
          (let* ((archived (car (shepherd-session-blocks session)))
                 (archived-text (shepherd-block-text archived)))
            (when old-prompt
              (shepherd--prompt-replied session '((result . ((stopReason . "end_turn")))) nil))
            (should (shepherd-plan-entries session))
            (if (eq source 'live)
                (cl-letf (((symbol-function 'shepherd--send-raw) (lambda (&rest _) t)))
                  (shepherd-send-prompt session "New prompt"))
              (shepherd--apply-update
               session '((sessionUpdate . "user_message_chunk")
                         (content . ((type . "text") (text . "New prompt"))))))
            (should-not (shepherd-plan-entries session))
            (should-not (shepherd-plan-current session))
            (let ((noninteractive nil))
              (should-error (call-interactively #'shepherd-insert-plan) :type 'user-error))
            (should (memq archived (shepherd-session-blocks session)))
            (should (equal (shepherd-block-text archived) archived-text))
            (if old-prompt
                (shepherd-tests--with-activity session old-prompt
                  (should (string-match-p "Archived checklist" (shepherd-tests--visible-text))))
              (should (shepherd--block-region archived)))))))))

(ert-deftest shepherd-plan-queued-prompt-clears-only-when-activated ()
  "A provisional prompt keeps the running plan, then discards its live ownership."
  (shepherd-tests--with-transcript session
    (let (messages)
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session message) (push message messages) t)))
        (shepherd-send-prompt session "First turn")
        (let ((request (car messages))
              (first (shepherd-session-turn-prompt session)))
          (shepherd--apply-update
           session '((sessionUpdate . "plan")
                     (entries . [((content . "First-turn checklist") (status . "in_progress"))])))
          (let ((archived (car (shepherd-session-blocks session)))
                (entries (shepherd-plan-entries session)))
            (shepherd-send-prompt session "Queued turn")
            (let ((queued (car (shepherd-session-blocks session))))
              (should (eq (shepherd-session-turn-prompt session) first))
              (should (eq (shepherd-plan-entries session) entries))
              (should (string-match-p "Step 1/1: First-turn checklist" (buffer-string)))
              (shepherd-tests--reply session request '((result . ((stopReason . "end_turn")))))
              (should (eq (shepherd-session-turn-prompt session) queued))
              (should (eq (shepherd-session-status session) 'busy))
              (should-not (shepherd-plan-entries session))
              (should-not (string-match-p "Step [0-9]+/" (buffer-string)))
              (should (memq archived (shepherd-session-blocks session)))
              (shepherd--apply-update
               session '((sessionUpdate . "plan")
                         (entries . [((content . "Queued-turn checklist") (status . "pending"))])))
              (should (string-match-p "Step 1/1: Queued-turn checklist" (buffer-string)))
              (should-not (string-match-p "Step 1/1: First-turn checklist" (buffer-string)))
              (shepherd-tests--with-activity session first
                (should (string-match-p "First-turn checklist" (shepherd-tests--visible-text)))
                (should-not (string-match-p "Queued-turn checklist" (buffer-string)))))))))))

(ert-deftest shepherd-inbound-turn-refreshes-previous-activity-plan-summary ()
  "Inbound activation retires live progress without replacing selected history."
  (shepherd-tests--with-transcript session
    (set-window-buffer (selected-window) (current-buffer))
    (let ((main (current-buffer))
          (first-step "Historical active checklist")
          (next-step "Next-turn active checklist")
          request)
      ;; Only the outbound wire is replaced; inbound ACP delivery stays real.
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session message) (setq request message) t)))
        (cl-labels ((deliver (update)
                      (shepherd--process-filter
                       session
                       (concat
                        (json-serialize
                         `((jsonrpc . "2.0") (method . "session/update")
                           (params . ((sessionId . ,(shepherd-session-id session))
                                      (update . ,update)))))
                        "\n")))
                    (row-text (summary)
                      (with-current-buffer main
                        (buffer-substring-no-properties
                         (shepherd--view-start summary) (shepherd--view-end summary)))))
          (shepherd-send-prompt session "First busy turn")
          (deliver `((sessionUpdate . "plan")
                     (entries . [((content . ,first-step) (status . "in_progress"))])))
          (let* ((first (shepherd-session-turn-prompt session))
                 (summary (shepherd-block-activity first))
                 (archived (car (shepherd-session-blocks session)))
                 (archived-text (shepherd-block-text archived)))
            (should (eq (shepherd-session-status session) 'busy))
            (should (gethash (alist-get 'id request) (shepherd-session-pending session)))
            (should (string-match-p (regexp-quote first-step) (row-text summary)))
            (with-current-buffer main
              (should (text-property-not-all
                       (shepherd--view-start summary) (shepherd--view-end summary)
                       'shepherd-plan-step nil)))
            (shepherd-tests--with-activity session first
              (set-window-buffer (selected-window) (current-buffer))
              (should (string-match-p (regexp-quote first-step) header-line-format))
              (goto-char (shepherd-tests--block-text-position archived first-step))
              (let ((selected (selected-window)) (reader (point)))
                (cl-labels ((assert-retired ()
                              (should (string-match-p "Complete" (row-text summary)))
                              (should-not (string-match-p
                                           (regexp-quote first-step) (row-text summary)))
                              (with-current-buffer main
                                (should-not (text-property-not-all
                                             (shepherd--view-start summary)
                                             (shepherd--view-end summary)
                                             'shepherd-plan-step nil)))
                              (should (string-match-p "Complete" header-line-format))
                              (dolist (step (list first-step next-step))
                                (should-not (string-match-p
                                             (regexp-quote step) header-line-format)))
                              (should (eq shepherd--activity-turn first))
                              (should (eq (selected-window) selected))
                              (should (= (point) reader))
                              (should (= (window-point selected) reader))
                              (should (memq archived (shepherd-session-blocks session)))
                              (should (equal (shepherd-block-text archived) archived-text))
                              (should (string-match-p
                                       (regexp-quote first-step) (shepherd-tests--visible-text)))
                              (should-not (string-match-p
                                           (regexp-quote next-step) (buffer-string)))))
                  (deliver '((sessionUpdate . "user_message_chunk")
                             (content . ((type . "text") (text . "Next inbound turn")))))
                  (should-not (eq (shepherd-session-turn-prompt session) first))
                  (should (eq (shepherd-session-status session) 'busy))
                  (should (gethash (alist-get 'id request) (shepherd-session-pending session)))
                  (should-not (shepherd-plan-current session))
                  ;; Inspect the existing row and header before any other update.
                  (assert-retired)
                  (deliver `((sessionUpdate . "plan")
                             (entries . [((content . ,next-step) (status . "in_progress"))])))
                  (should (string-match-p
                           (regexp-quote next-step)
                           (row-text (shepherd-block-activity
                                      (shepherd-session-turn-prompt session)))))
                  (assert-retired))))))))))

(ert-deftest shepherd-summary-plan-replacements-preserve-status-and-attention ()
  "Structured plan progress supplements, rather than replaces, activity state."
  (shepherd-tests--with-transcript session
    (setf (shepherd-session-status session) 'busy)
    (let* ((prompt (shepherd--start-prompt-block session "Track current work"))
           (summary (shepherd-block-activity prompt))
           (selected (selected-window))
           (long-step (concat "\n  " (make-string 70 ?x) "\nNot a second heading")))
      (cl-labels ((summary-text ()
                   (buffer-substring-no-properties
                    (shepherd--view-start summary) (shepherd--view-end summary))))
        (shepherd--apply-update
         session `((sessionUpdate . "plan")
                   (entries . [((content . "Pending earlier step") (status . "pending"))
                               ((content . "Finished step") (status . "completed"))
                               ((content . ,long-step) (status . "in_progress"))
                               ((content . "Another active step") (status . "in_progress"))])))
        (should (string-match-p
                 (regexp-quote (concat "Step 3/4: " (make-string 68 ?x) "…"))
                 (summary-text)))
        (should-not (string-match-p "Not a second heading" (summary-text)))
        (should (eq (selected-window) selected))
        (should-not (shepherd-session-activity-buffer session))
        (shepherd--append-text session 'reasoning "Private current reasoning")
        (should (string-match-p "Thinking.*Step 3/4:" (summary-text)))
        (shepherd--apply-update
         session '((sessionUpdate . "tool_call") (toolCallId . "attention")
                   (title . "Failed operation") (status . "failed")))
        (should (string-match-p "Step 3/4:" (summary-text)))
        (should (string-match-p "1 tool" (summary-text)))
        (should (string-match-p "1 failed: Failed operation" (summary-text)))
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (_question)
                     (should (string-match-p "Approval needed: Delete file" (summary-text)))
                     (should (string-match-p "Step 3/4:" (summary-text)))
                     (should (string-match-p "1 failed: Failed operation" (summary-text)))
                     t)))
          (shepherd--ask-permission session "Delete file"))
        (should-not (string-match-p "Approval needed" (summary-text)))
        (shepherd--apply-update
         session '((sessionUpdate . "plan")
                   (entries . [((content . "Finished replacement") (status . "completed"))
                               ((content . "Next replacement") (status . "pending"))])))
        (should (string-match-p "Step 2/2: Next replacement" (summary-text)))
        (should-not (string-match-p "Step 3/4:" (summary-text)))
        (setf (shepherd-session-cancelling session) t)
        (shepherd--notify session)
        (should (string-match-p "Stopping.*Step 2/2: Next replacement" (summary-text)))
        (setf (shepherd-session-cancelling session) nil)
        (dolist (status '(idle error stopped))
          (setf (shepherd-session-status session) status)
          (shepherd--notify session)
          (should-not (string-match-p "Step [0-9]+/" (summary-text))))
        (setf (shepherd-session-status session) 'busy)
        (shepherd--notify session)
        (should (string-match-p "Step 2/2: Next replacement" (summary-text)))
        (shepherd--apply-update
         session '((sessionUpdate . "plan")
                   (entries . [((content . "Finished replacement") (status . "completed"))
                               ((content . "Next replacement") (status . "completed"))])))
        (should (string-match-p "2/2 done" (summary-text)))
        (should-not (string-match-p "Step [0-9]+/" (summary-text)))
        (shepherd--apply-update session '((sessionUpdate . "plan") (entries . [])))
        (should-not (shepherd-plan-entries session))
        (should-not (string-match-p "Step [0-9]+/\\|[0-9]+/[0-9]+ done" (summary-text)))
        (should (string-match-p "1 failed: Failed operation" (summary-text)))
        (should (eq (shepherd-block-activity prompt) summary))
        (should (eq (selected-window) selected))))))

(ert-deftest shepherd-summary-plan-finish-hides-progress-but-keeps-command ()
  "Finishing hides either plan segment without making the final checklist vanish."
  (dolist (status '("in_progress" "completed"))
    (shepherd-tests--with-transcript session
      (set-window-buffer (selected-window) (current-buffer))
      (setf (shepherd-session-status session) 'busy)
      (let* ((prompt (shepherd--start-prompt-block session "Finish with a plan"))
             (summary (shepherd-block-activity prompt)))
        (shepherd--apply-update
         session `((sessionUpdate . "plan")
                   (entries . [((content . "Final checklist") (status . ,status))])))
        (let ((entries (shepherd-plan-entries session)))
          (should (string-match-p
                   (if (equal status "completed") "1/1 done" "Step 1/1: Final checklist")
                   (buffer-string)))
          (shepherd--prompt-replied session '((result . ((stopReason . "end_turn")))) nil)
          (should (eq (shepherd-plan-entries session) entries))
          (let ((text (buffer-substring-no-properties
                       (shepherd--view-start summary) (shepherd--view-end summary))))
            (should (string-match-p "Complete" text))
            (should-not (string-match-p "Step [0-9]+/\\|[0-9]+/[0-9]+ done" text)))
          (let ((noninteractive nil))
            (command-execute (key-binding (kbd "C-c P"))))
          (with-current-buffer (shepherd-session-activity-buffer session)
            (should (eq shepherd--activity-turn prompt))
            (should (string-match-p "Final checklist" (shepherd-tests--visible-text)))))))))

(ert-deftest shepherd-plan-process-boundaries-clear-live-state-but-keep-checklists ()
  "Restart, stop and crash reset live plans without deleting turn history."
  (dolist (boundary '(restart stop-idle stop-busy crash-idle crash-busy))
    (shepherd-tests--with-recovery-session
      (shepherd-send-prompt session "Plan before process boundary")
      (let ((request (car messages))
            (prompt (shepherd-session-turn-prompt session)))
        (shepherd--apply-update
         session '((sessionUpdate . "plan")
                   (entries . [((content . "Historical checklist") (status . "in_progress"))])))
        (let* ((archived (car (shepherd-session-blocks session)))
               (archived-text (shepherd-block-text archived)))
          (unless (memq boundary '(stop-busy crash-busy))
            (shepherd-tests--reply session request '((result . ((stopReason . "end_turn"))))))
          (should (shepherd-plan-entries session))
          (pcase boundary
            ('restart (shepherd-restart session 'write))
            ((or 'stop-idle 'stop-busy) (shepherd-stop session))
            ((or 'crash-idle 'crash-busy) (delete-process (shepherd-session-process session))))
          (should-not (shepherd-plan-entries session))
          (should-not (shepherd-plan-current session))
          (with-current-buffer view
            (let ((noninteractive nil))
              (should-error (call-interactively #'shepherd-insert-plan) :type 'user-error)))
          (should (memq archived (shepherd-session-blocks session)))
          (should (equal (shepherd-block-text archived) archived-text))
          (shepherd-tests--with-activity session prompt
            (should (string-match-p "Historical checklist" (shepherd-tests--visible-text)))))))))

(ert-deftest shepherd-summary-plan-button-targets-heading-before-later-tools ()
  "RET and button activation select the owning turn and its actual plan heading."
  (dolist (activation '(ret button))
    (shepherd-tests--with-transcript session
      (set-window-buffer (selected-window) (current-buffer))
      (setf (shepherd-session-status session) 'busy)
      (let* ((main (current-buffer))
             (first (shepherd--start-prompt-block session "Archived turn")))
        (shepherd--apply-update
         session '((sessionUpdate . "plan")
                   (entries . [((content . "Archived checklist") (status . "pending"))])))
        (let* ((prompt (shepherd--start-prompt-block session "Current turn"))
               (summary (shepherd-block-activity prompt)))
          (shepherd--apply-update
           session '((sessionUpdate . "plan")
                     (entries . [((content . "Wait for later") (status . "pending"))
                                 ((content . "Current checklist step") (status . "in_progress"))])))
          (let ((plan (car (shepherd-session-blocks session))))
            (shepherd--apply-update
             session '((sessionUpdate . "tool_call") (toolCallId . "after-plan")
                       (title . "Follows the checklist") (status . "completed")))
            (let ((tool (shepherd--tool-block session "after-plan")))
              (shepherd-activity-open session first)
              (should (eq shepherd--activity-turn first))
              (select-window (get-buffer-window main t))
              (goto-char (shepherd--view-start summary))
              (search-forward "Step 2/2:" (shepherd--view-end summary))
              (goto-char (match-beginning 0))
              (let ((step-button (button-at (point))))
                (should step-button)
                (should (equal (button-label step-button) "Step 2/2: Current checklist step"))
                (save-excursion
                  (goto-char (shepherd--view-start summary))
                  (search-forward "Activity" (shepherd--view-end summary))
                  (let ((trace-button (button-at (match-beginning 0))))
                    (should trace-button)
                    (should-not (equal trace-button step-button)))
                  (search-forward "1 tool" (shepherd--view-end summary))
                  (let ((tool-count-button (button-at (match-beginning 0))))
                    (should tool-count-button)
                    (should-not (equal tool-count-button step-button))))
                (if (eq activation 'ret)
                    (command-execute (key-binding (kbd "RET")))
                  (button-activate step-button)))
              (let ((activity (shepherd-session-activity-buffer session)))
                (should (eq (window-buffer (selected-window)) activity))
                (with-current-buffer activity
                  (should (eq shepherd--activity-turn prompt))
                  (should-not (string-match-p "Archived checklist" (buffer-string)))
                  (should (< (shepherd--view-start plan) (shepherd--view-start tool)))
                  (let ((heading (save-excursion
                                   (goto-char (shepherd--view-start plan))
                                   (search-forward "Plan" (shepherd--view-body-start plan))
                                   (match-beginning 0))))
                    (should (= (point) heading))
                    (should (eq (shepherd-block-at (point)) plan))))))))))))

(ert-deftest shepherd-conversation-and-activity-project-independent-content ()
  "Main prose stays separate from chronological, unindented turn details."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (setf (shepherd-session-status session) 'busy)
      (let* ((main (current-buffer))
             (prompt (shepherd--start-prompt-block session "Visible prompt"))
             (summary (shepherd-block-activity prompt)))
        (should (shepherd--block-region summary))
        (let ((reasoning (shepherd--append-text session 'reasoning "Private **literal thought**")))
          (shepherd--apply-update session '((sessionUpdate . "tool_call") (toolCallId . "early")
                                           (title . "Early tool") (status . "completed")
                                           (content . [((type . "content")
                                                        (content . ((type . "text") (text . "Private tool body"))))])))
          (let ((tool (shepherd--tool-block session "early"))
                (answer (shepherd--append-text session 'answer "Visible **answer**")))
            (shepherd--apply-update session '((sessionUpdate . "plan")
                                             (entries . [((content . "Private checklist") (status . "pending"))])))
            (let ((plan (car (shepherd-session-blocks session))))
              (shepherd--add-notice session "Visible client notice")
              (should-not (shepherd--block-region reasoning))
              (should-not (shepherd--block-region tool))
              (should-not (shepherd--block-region plan))
              (should-not (string-match-p "literal thought\\|Private tool body"
                                          (filter-buffer-substring (point-min) (point-max))))
              (should (string-match-p "Visible client notice" (buffer-string)))
              (shepherd-tests--with-activity session prompt
                (should (string-match-p "Visible prompt" (buffer-string)))
                (should-not (string-match-p "Visible \\*\\*answer\\*\\*\\|Visible client notice" (buffer-string)))
                (should-not (shepherd--block-region summary))
                (should-not (shepherd--block-region answer))
                (should (< (shepherd--view-start reasoning) (shepherd--view-start tool)))
                (should (< (shepherd--view-start tool) (shepherd--view-start plan)))
                (let ((pos (shepherd-tests--block-text-position reasoning "**literal thought**")))
                  (should-not (invisible-p pos))
                  (should-not (get-char-property pos 'display))
                  (should-not (get-text-property pos 'line-prefix)))
                (shepherd--set-folded session tool nil)
                (should (string-match-p "Private tool body" (shepherd-tests--visible-text)))
                (let ((detail-start (shepherd--view-start prompt))
                      (detail-text (buffer-string)))
                  (with-current-buffer main
                    (should-not (eq detail-start (shepherd--view-start prompt)))
                    (shepherd-transcript-render session))
                  (should (eq detail-start (shepherd--view-start prompt)))
                  (should (equal-including-properties detail-text (buffer-string)))
                  (let ((main-start (with-current-buffer main (shepherd--view-start prompt))))
                    (shepherd-activity-render session)
                    (with-current-buffer main
                      (should (eq main-start (shepherd--view-start prompt)))
                      (should-not (shepherd--block-region tool)))))))))))))

(ert-deftest shepherd-activity-selection-stays-fixed-while-other-turns-run ()
  "Incoming turns do not replace the selected prompt or leak their details."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (let* ((main (current-buffer))
             (first (shepherd--start-prompt-block session "Inspect first turn")))
        (shepherd--append-text session 'reasoning "First private detail")
        (shepherd-tests--with-activity session first
          (let ((activity (current-buffer)) (before (buffer-string)))
            (with-current-buffer main
              (shepherd--start-prompt-block session "Second turn")
              (shepherd--append-text session 'reasoning "Second private detail")
              (shepherd--append-text session 'answer "Second public answer")
              (shepherd-view-rebuild session))
            (should (eq shepherd--activity-turn first))
            (should (equal-including-properties before (buffer-string)))
            (should-not (string-match-p "Second" (buffer-string)))
            (let ((second (shepherd-session-turn-prompt session)))
              (should (eq activity (shepherd-activity-open session second)))
              (should (eq shepherd--activity-turn second))
              (should (string-match-p "Second private detail" (buffer-string)))
              (should-not (string-match-p "First private detail" (buffer-string)))
              (should-not (string-match-p "Second public answer" (buffer-string))))))))))

(ert-deftest shepherd-conversation-hidden-activity-preserves-reader-viewport ()
  "Internal changes, settlement and structural rebuilds do not scroll readers."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (set-window-buffer (selected-window) (current-buffer))
      (shepherd--start-prompt-block
       session (mapconcat #'identity (make-list (* 3 (window-body-height)) "Prompt context line") "\n"))
      (goto-char (point-min))
      (forward-line (max 2 (/ (window-body-height) 2)))
      (set-window-start (selected-window) (point) t)
      (let ((reader (point)) (start (window-start)))
        (shepherd--apply-update session '((sessionUpdate . "plan")
                                         (entries . [((content . "Temporary internal plan") (status . "pending"))])))
        (shepherd--append-text session 'reasoning "Initial private thought")
        (shepherd--append-text session 'reasoning "\nMore private thought")
        (shepherd-view-block-finished session (car (shepherd-session-blocks session)))
        (shepherd--apply-update session '((sessionUpdate . "plan") (entries . [])))
        (shepherd--append-text session 'answer "Public answer after plan removal")
        (should (= (point) reader))
        (should (= (window-point) reader))
        (should (= (window-start) start))
        (should-not (shepherd--following-output-p))))))

(ert-deftest shepherd-plan-removal-retains-summary-reader-position ()
  "An empty activity group keeps its summary and reader anchor."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((prompt (shepherd--start-prompt-block session "Reader prompt"))
             (summary (shepherd-block-activity prompt)))
        (shepherd--apply-update session '((sessionUpdate . "plan")
                                         (entries . [((content . "Temporary plan") (status . "pending"))])))
        (shepherd--append-text session 'answer "Answer after plan")
        (goto-char (shepherd--view-start summary))
        (set-window-start (selected-window) (point) t)
        (shepherd--apply-update session '((sessionUpdate . "plan") (entries . [])))
        (should (eq (shepherd-block-activity prompt) summary))
        (should (= (point) (shepherd--view-start summary)))
        (should (= (window-start) (shepherd--view-start summary)))
        (should-not (shepherd--following-output-p))
        (search-forward "Activity")
        (goto-char (match-beginning 0))
        (command-execute (key-binding (kbd "RET")))
        (with-current-buffer (shepherd-session-activity-buffer session)
          (should (eq shepherd--activity-turn prompt))
          (should-not (string-match-p "Temporary plan" (buffer-string))))))))

(ert-deftest shepherd-activity-plan-removal-anchors-gap-to-next-surviving-child ()
  "Deleted detail text collapses to the next surviving row, not its body."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (let ((prompt (shepherd--start-prompt-block session "Reader prompt")))
        (shepherd--apply-update session '((sessionUpdate . "plan")
                                         (entries . [((content . "Temporary plan") (status . "pending"))])))
        (let* ((plan (car (shepherd-session-blocks session)))
               (reasoning (shepherd--append-text session 'reasoning "Following reasoning\nPrivate detail")))
          (shepherd-tests--with-activity session prompt
            (set-window-buffer (selected-window) (current-buffer))
            (goto-char (+ 10 (shepherd-tests--block-text-position plan "Temporary plan")))
            (set-window-start (selected-window) (shepherd--view-start plan) t)
            (shepherd--apply-update session '((sessionUpdate . "plan") (entries . [])))
            (should (= (point) (shepherd--view-start reasoning)))
            (should (= (window-start) (shepherd--view-start reasoning)))
            (should-not (invisible-p (point)))
            (should-not (shepherd--following-output-p))
            (shepherd--append-text session 'answer "Public output stays elsewhere")
            (should (= (point) (shepherd--view-start reasoning)))
            (should (= (window-start) (shepherd--view-start reasoning)))))))))

(ert-deftest shepherd-plan-removal-preserves-surviving-boundary-and-buffer-start ()
  "Existing block boundaries retain their half-open ownership after a rebuild."
  (dolist (location '(answer-boundary buffer-start))
    (save-window-excursion
      (shepherd-tests--with-transcript session
        (set-window-buffer (selected-window) (current-buffer))
        (shepherd--start-prompt-block session "Reader prompt")
        (shepherd--apply-update
         session '((sessionUpdate . "plan")
                   (entries . [((content . "Temporary plan") (status . "pending"))])))
        (let ((answer (shepherd--append-text session 'answer "Answer after plan")))
          (goto-char (if (eq location 'answer-boundary)
                         (shepherd--view-start answer) (point-min)))
          (set-window-start (selected-window) (point) t)
          (run-hooks 'post-command-hook)
          (shepherd--apply-update session '((sessionUpdate . "plan") (entries . [])))
          (let ((expected (if (eq location 'answer-boundary)
                              (marker-position (shepherd--view-start answer)) (point-min))))
            (should (= (point) expected))
            (should (= (window-start) expected))
            (run-hooks 'post-command-hook)
            (shepherd--apply-update
             session '((sessionUpdate . "agent_message_chunk")
                       (content . ((type . "text") (text . " more public output")))))
            (should (= (point) expected))
            (should (= (window-start) expected))
            (should-not (shepherd--following-output-p))))))))

(ert-deftest shepherd-two-views-follow-only-at-their-own-output-tail ()
  "Both projections follow streaming at EOF and preserve stationary readers."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (let* ((main (current-buffer))
             (prompt (shepherd--start-prompt-block
                      session (mapconcat #'identity (make-list 30 "Prompt context") "\n"))))
        (shepherd-tests--with-activity session prompt
          (let ((activity (current-buffer)))
            (dolist (entry (list (cons main 'answer) (cons activity 'reasoning)))
              (with-current-buffer (car entry)
                (set-window-buffer (selected-window) (current-buffer))
                (goto-char (point-max))
                (let ((block (shepherd--append-text session (cdr entry) "First streaming line")))
                  (should (= (point) (shepherd--tail-position)))
                  (shepherd--append-text session (cdr entry) " and delta")
                  (should (= (point) (shepherd--tail-position)))
                  (goto-char (shepherd-tests--block-text-position prompt "Prompt context"))
                  (forward-line 4)
                  (set-window-start (selected-window) (point) t)
                  (let ((reader (point)) (start (window-start)))
                    (shepherd--append-text session (cdr entry) " while looking back")
                    (shepherd-view-block-finished session block)
                    (shepherd-view-rebuild session)
                    (should (= (point) reader))
                    (should (= (window-point) reader))
                    (should (= (window-start) start))
                    (should-not (shepherd--following-output-p)))
                  (goto-char (point-max))
                  (shepherd--append-text session (cdr entry) " and follow again")
                  (should (= (point) (shepherd--tail-position))))))))))))

(ert-deftest shepherd-summary-surfaces-tool-failure-and-pending-approval ()
  "A closed activity view cannot conceal failure or a blocking approval."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (setf (shepherd-session-status session) 'busy)
      (let* ((main (current-buffer))
             (prompt (shepherd--start-prompt-block session "Attention turn"))
             (summary (shepherd-block-activity prompt)))
        (should (string-match-p "Working" (shepherd-tests--visible-text)))
        (shepherd--append-text session 'reasoning "Hidden private thought")
        (should (string-match-p "Thinking" (shepherd-tests--visible-text)))
        (should (shepherd--at-end-p))
        (let ((tick (buffer-chars-modified-tick)))
          (shepherd--append-text session 'reasoning " streamed delta")
          (should (= tick (buffer-chars-modified-tick))))
        (shepherd--apply-update session '((sessionUpdate . "tool_call") (toolCallId . "failure")
                                         (title . "Failed operation") (status . "pending")
                                         (content . [((type . "content")
                                                      (content . ((type . "text") (text . "Private failure detail"))))])))
        (shepherd--apply-update session '((sessionUpdate . "tool_call_update")
                                         (toolCallId . "failure") (status . "failed")))
        (should (string-match-p "1 tool" (shepherd-tests--visible-text)))
        (should (string-match-p "1 failed: Failed operation" (shepherd-tests--visible-text)))
        (should (shepherd--at-end-p))
        (should-not (string-match-p "Private failure detail" (buffer-string)))
        (should-not (shepherd-session-activity-buffer session))
        (let (observed)
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (_question)
                       (setq observed t)
                       (should (equal (shepherd-session-permission session) "Delete important file"))
                       (with-current-buffer main
                         (should (string-match-p "Approval needed: Delete important file" (shepherd-tests--visible-text)))
                         (should (string-match-p "1 failed" (shepherd-tests--visible-text))))
                       t)))
            (shepherd--ask-permission session "Delete important file"))
          (should observed))
        (should-not (shepherd-session-permission session))
        (should-not (string-match-p "Approval needed" (buffer-string)))
        (should (shepherd--at-end-p))
        (shepherd--append-text session 'answer "Answer after activity transitions")
        (should (shepherd--at-end-p))
        (shepherd--prompt-replied session '((result . ((stopReason . "end_turn")))) nil)
        (should (string-match-p "Complete" (shepherd-tests--visible-text)))
        (should (string-match-p "1 failed" (shepherd-tests--visible-text)))
        (should (shepherd--block-region summary))))))

(ert-deftest shepherd-failed-turn-summary-survives-reconnect-and-later-turns ()
  "A prompt error remains visible after connection recovery and new work."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (let* ((main (current-buffer))
             (prompt (shepherd--start-prompt-block session "Fail this turn"))
             (summary (shepherd-block-activity prompt)))
        (shepherd--append-text session 'answer "Partial response")
        (shepherd--prompt-replied session '((error . ((message . "Provider failed")))) nil)
        (shepherd-tests--with-activity session prompt
          (dolist (status '(starting idle busy))
            (setf (shepherd-session-status session) status)
            (shepherd--notify session)
            (with-current-buffer main
              (should (string-match-p "Failed"
                                      (buffer-substring-no-properties
                                       (shepherd--view-start summary) (shepherd--view-end summary)))))
            (should (string-match-p "Failed" header-line-format)))
          (shepherd--start-prompt-block session "Later successful turn")
          (shepherd--append-text session 'answer "Successful response")
          (shepherd--prompt-replied session '((result . ((stopReason . "end_turn")))) nil)
          (shepherd-view-rebuild session)
          (with-current-buffer main
            (should (string-match-p "Failed"
                                    (buffer-substring-no-properties
                                     (shepherd--view-start summary) (shepherd--view-end summary)))))
          (should (string-match-p "Failed" header-line-format)))))))

(ert-deftest shepherd-process-crash-retains-only-in-flight-turn-failure ()
  "A crash fails running work, not the last successfully completed turn."
  (dolist (running '(t nil))
    (shepherd-tests--with-transcript session
      (let* ((prompt (shepherd--start-prompt-block session "Turn before crash"))
             (summary (shepherd-block-activity prompt))
             (process (make-pipe-process
                       :name "shepherd-turn-outcome-test" :noquery t
                       :sentinel (lambda (proc event)
                                   (shepherd--process-sentinel session proc event)))))
        (unwind-protect
            (progn
              (setf (shepherd-session-process session) process)
              (shepherd--append-text session 'answer "Response before crash")
              (if running
                  (setf (shepherd-session-status session) 'busy)
                (shepherd--prompt-replied session '((result . ((stopReason . "end_turn")))) nil))
              (delete-process process)
              (should (eq (shepherd-session-status session) 'error))
              (should (string-match-p
                       (if running "Failed" "Complete")
                       (buffer-substring-no-properties
                        (shepherd--view-start summary) (shepherd--view-end summary)))))
          (when (process-live-p process) (delete-process process)))))))

(ert-deftest shepherd-unsent-prompt-does-not-relabel-the-last-successful-turn ()
  "A write failure before the prompt echo leaves the previous outcome intact."
  (shepherd-tests--with-transcript session
    (let* ((prompt (shepherd--start-prompt-block session "Completed turn"))
           (summary (shepherd-block-activity prompt)))
      (shepherd--append-text session 'answer "Successful answer")
      (shepherd--prompt-replied session '((result . ((stopReason . "end_turn")))) nil)
      ;; No process exists: the actual send path fails before creating an echo.
      (should-not (shepherd-send-prompt session "Never sent"))
      (should (eq (shepherd-session-status session) 'error))
      (should (eq (shepherd-session-turn-prompt session) prompt))
      (should (string-match-p "Complete"
                              (buffer-substring-no-properties
                               (shepherd--view-start summary) (shepherd--view-end summary))))
      (should-not (string-match-p "Never sent" (buffer-string))))))

(ert-deftest shepherd-summary-ret-opens-the-real-turn-in-another-window ()
  "The conversation summary is a button, not a fold hiding internal rows."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((main (current-buffer))
             (prompt (shepherd--start-prompt-block session "Open trace"))
             (summary (shepherd-block-activity prompt)))
        (shepherd--append-text session 'reasoning "Detailed trace")
        (goto-char (shepherd--view-start summary))
        (search-forward "Activity")
        (goto-char (match-beginning 0))
        (command-execute (key-binding (kbd "RET")))
        (let ((activity (shepherd-session-activity-buffer session)))
          (should (buffer-live-p activity))
          (should-not (eq main activity))
          (should (get-buffer-window main t))
          (with-current-buffer activity
            (should (eq shepherd--activity-turn prompt))
            (should (string-match-p "Detailed trace" (shepherd-tests--visible-text)))))))))

(ert-deftest shepherd-plan-opens-details-only-on-explicit-command ()
  "ACP plans stay quiet; C-c P makes the current turn's plan visible."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((main (current-buffer))
             (noninteractive nil)
             (prompt (shepherd--start-prompt-block session "Plan this turn")))
        (shepherd--apply-update session '((sessionUpdate . "plan")
                                         (entries . [((content . "Inspect deployment logs")
                                                      (status . "in_progress"))])))
        (should-not (buffer-live-p (shepherd-session-activity-buffer session)))
        (should (eq (window-buffer (selected-window)) main))
        (command-execute (key-binding (kbd "C-c P")))
        (with-current-buffer (shepherd-session-activity-buffer session)
          (should (eq shepherd--activity-turn prompt))
          (should (get-buffer-window (current-buffer)))
          (should (string-match-p "Inspect deployment logs" (shepherd-tests--visible-text)))
          (shepherd--apply-update session '((sessionUpdate . "plan") (entries . [])))
          (should-error (command-execute (key-binding (kbd "C-c P"))) :type 'user-error))))))

(ert-deftest shepherd-pre-turn-plan-remains-visible-without-exposing-thoughts ()
  "A plan before the first real prompt remains reachable without a fake turn."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (set-window-buffer (selected-window) (current-buffer))
      (shepherd--apply-update session '((sessionUpdate . "plan")
                                       (entries . [((content . "Prepare workspace") (status . "pending"))])))
      (shepherd--append-text session 'reasoning "Private pre-turn thought")
      (let ((noninteractive nil))
        (command-execute (key-binding (kbd "C-c P"))))
      (should-not (shepherd-session-turn-prompt session))
      (should (string-match-p "Prepare workspace" (shepherd-tests--visible-text)))
      (should-not (string-match-p "Private pre-turn thought" (shepherd-tests--visible-text)))
      (should-not (buffer-live-p (shepherd-session-activity-buffer session)))
      (shepherd-transcript-render session)
      (should (string-match-p "Prepare workspace" (shepherd-tests--visible-text))))))

(ert-deftest shepherd-conversation-tab-does-not-hide-unmarked-text ()
  "TAB cannot invisibly fold prompts, prose answers or client notices."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((prompt (shepherd--start-prompt-block session "Visible prompt"))
             (answer (shepherd--append-text session 'answer "Visible answer"))
             (notice (shepherd--add-notice session "Visible notice")))
        (dolist (block (list prompt answer notice))
          (goto-char (shepherd--view-body-start block))
          (should-error (command-execute (key-binding (kbd "TAB"))) :type 'user-error)
          (should-not (invisible-p (point))))
        (should (string-match-p "Visible prompt" (shepherd-tests--visible-text)))
        (should (string-match-p "Visible answer" (shepherd-tests--visible-text)))
        (should (string-match-p "Visible notice" (shepherd-tests--visible-text)))))))

(ert-deftest shepherd-evil-activity-controls-preserve-motion-and-shared-prefixes ()
  "Normal-state activity controls fold real bodies without taking over SPC."
  (skip-unless (require 'evil nil t))
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((main (current-buffer))
             (noninteractive nil)
             (prompt (shepherd--start-prompt-block session "Inspect activity"))
             (reasoning (shepherd--append-text session 'reasoning "Private detail text")))
        (shepherd--apply-update session '((sessionUpdate . "tool_call")
                                         (toolCallId . "evil-fold-tool") (title . "Read logs")
                                         (status . "completed")
                                         (content . [((type . "content")
                                                      (content . ((type . "text") (text . "Tool detail text"))))])))
        (let ((tool (gethash "evil-fold-tool" (shepherd-session-tool-blocks session))))
          (shepherd-view-block-finished session (shepherd--close-block session))
          (shepherd-activity-open session prompt)
          (evil-local-mode 1)
          (evil-normal-state)
          (should (invisible-p (shepherd--view-body-start tool)))
          (goto-char (shepherd--view-start tool))
          (command-execute (key-binding (kbd "TAB")))
          (should-not (invisible-p (shepherd--view-body-start tool)))
          (goto-char (shepherd--view-body-start reasoning))
          (let ((start (point)))
            (command-execute (key-binding (kbd "SPC")))
            (should (= (point) (1+ start))))
          (command-execute (key-binding (kbd "S-TAB")))
          (should (invisible-p (shepherd--view-body-start reasoning)))
          (should (invisible-p (shepherd--view-body-start tool)))
          (shepherd--apply-update session '((sessionUpdate . "plan")
                                           (entries . [((content . "Inspect latest plan") (status . "pending"))])))
          (command-execute (key-binding (kbd "C-c P")))
          (should (string-match-p "Inspect latest plan" (shepherd-tests--visible-text)))
          (command-execute (key-binding (kbd "C-c b")))
          (should (eq (window-buffer (selected-window)) main)))))))

(ert-deftest shepherd-killing-either-view-keeps-the-other-view-and-model-live ()
  "Closing one projection cannot stop streaming or discard fold choices."
  (let* ((session (shepherd-session--create :id "view-reopen" :title "View reopen"
                                            :cwd temporary-file-directory :status 'idle))
         (shepherd--sessions (list session))
         (shepherd-turn-hook nil)
         (shepherd-turn-finished-hook nil))
    (unwind-protect
        (save-window-excursion
          (let* ((main (shepherd-transcript-open session))
                 (prompt (shepherd--start-prompt-block session "Keep both views")))
            (shepherd--append-text session 'reasoning "First private thought")
            (shepherd--apply-update session '((sessionUpdate . "tool_call") (toolCallId . "reopen")
                                             (title . "Reopened tool") (status . "pending")
                                             (content . [((type . "content")
                                                          (content . ((type . "text") (text . "Private tool result"))))])))
            (let* ((tool (shepherd--tool-block session "reopen"))
                   (activity (shepherd-activity-open session prompt)))
              (shepherd-view-block-finished session tool)
              (with-current-buffer activity (shepherd--set-folded session tool nil))
              (kill-buffer main)
              (should (buffer-live-p activity))
              (shepherd--apply-update session '((sessionUpdate . "tool_call_update")
                                               (toolCallId . "reopen") (status . "failed")))
              (shepherd--append-text session 'reasoning "Thought received with main closed")
              (shepherd--append-text session 'answer "Answer received with main closed")
              (should-not (buffer-live-p (shepherd-session-buffer session)))
              (with-current-buffer activity
                (should (eq shepherd--activity-turn prompt))
                (should (string-match-p "Thought received with main closed" (buffer-string)))
                (should-not (string-match-p "Answer received with main closed" (buffer-string))))
              (setq main (shepherd-transcript-open session))
              (with-current-buffer main
                (should (string-match-p "Answer received with main closed" (buffer-string)))
                (should (string-match-p "1 failed" (shepherd-tests--visible-text)))
                (should-not (string-match-p "Private tool result" (buffer-string))))
              (kill-buffer activity)
              (should (buffer-live-p main))
              (shepherd--append-text session 'reasoning "Thought received with detail closed")
              (let ((reopened (shepherd-activity-open session prompt)))
                (should-not (eq activity reopened))
                (with-current-buffer reopened
                  (should (eq shepherd--activity-turn prompt))
                  (should-not (shepherd-block-folded tool))
                  (should-not (invisible-p (shepherd--view-body-start tool)))
                  (should (string-match-p "Thought received with detail closed" (buffer-string))))))))
      (when-let* ((timer (shepherd-session-settle-timer session))) (cancel-timer timer))
      (dolist (buffer (shepherd--view-buffers session)) (kill-buffer buffer)))))

(ert-deftest shepherd-activity-whitespace-answers-stay-compact-before-real-response ()
  "Whitespace between ACP tool steps neither answers nor opens blank rows."
  (shepherd-tests--with-transcript session
    (let (previous-answer)
      (dolist (prompt-text '("First whitespace turn" "Later whitespace turn"))
        (shepherd--apply-update
         session `((sessionUpdate . "user_message_chunk")
                   (content . ((type . "text") (text . ,prompt-text)))))
        (let ((prompt (shepherd-session-turn-prompt session))
              summary)
          (when previous-answer
            (should-not (invisible-p (shepherd--view-body-start previous-answer))))
          (dotimes (step 10)
            (shepherd--apply-update
             session `((sessionUpdate . "agent_thought_chunk")
                       (content . ((type . "text")
                                   (text . ,(format "Private reasoning %d\nHidden detail" step))))))
            (setq summary (shepherd-block-activity prompt))
            (shepherd--apply-update
             session `((sessionUpdate . "agent_message_chunk")
                       (content . ((type . "text")
                                   (text . ,(if (zerop step) "\n\n" " \t\n\n"))))))
            (should (shepherd--block-region summary))
            (should-not (string-match-p
                         "\n[ \t]*\n[ \t]*\n"
                         (shepherd-tests--visible-text (shepherd--view-start prompt))))
            ;; An idle settle and the following tool both use the normal
            ;; renderer, not just the fresh-chunk display path.
            (shepherd-view-block-finished session (car (shepherd-session-blocks session)))
            (shepherd--apply-update
             session `((sessionUpdate . "tool_call")
                       (toolCallId . ,(format "%s-%d" prompt-text step))
                       (title . ,(format "Tool step %d" step)) (status . "completed")
                       (content . [((type . "content")
                                    (content . ((type . "text")
                                                (text . "Hidden tool output"))))])))
            (should (shepherd--block-region summary))
            (let ((visible (shepherd-tests--visible-text (shepherd--view-start prompt))))
              (should (string-match-p (regexp-quote prompt-text) visible))
              (should-not (string-match-p "Private reasoning" visible))
              (should-not (string-match-p "Hidden tool output" visible))
              (should-not (string-match-p "\n[ \t]*\n[ \t]*\n" visible))))
          (shepherd-transcript-render session)
          (should (shepherd--block-region summary))
          (should-not (string-match-p
                       "\n[ \t]*\n[ \t]*\n"
                       (shepherd-tests--visible-text (shepherd--view-start prompt))))
          (shepherd--apply-update
           session '((sessionUpdate . "agent_message_chunk")
                     (content . ((type . "text") (text . "Substantive public answer")))))
          (let ((answer (car (shepherd-session-blocks session))))
            (should-not (invisible-p
                         (shepherd-tests--block-text-position answer "Substantive public answer")))
            (shepherd--prompt-replied session '((result . ((stopReason . "end_turn")))) nil)
            (shepherd-transcript-render session)
            (should (equal (filter-buffer-substring (shepherd--view-body-start answer)
                                                   (shepherd--view-end answer))
                           "Substantive public answer\n"))
            (should-not (string-match-p
                         "\n[ \t]*\n[ \t]*\n"
                         (shepherd-tests--visible-text (shepherd--view-start prompt))))
            (setq previous-answer answer)))))))

(ert-deftest shepherd-blank-lines-compact-across-chunks-and-blocks ()
  "Compact the display without losing source whitespace or indentation."
  (shepherd-tests--with-transcript session
    (cl-labels ((send (kind text)
                  (shepherd--apply-update
                   session `((sessionUpdate . ,kind)
                             (content . ((type . "text") (text . ,text)))))))
      (send "user_message_chunk" "Spacing")
      (send "agent_message_chunk" "One\n\n\n")
      (send "agent_message_chunk" " \t\n\n    Two\n\n\n\n")
      (let ((first (car (shepherd-session-blocks session))))
        (should (equal (shepherd-tests--visible-text (shepherd--view-body-start first))
                       "One\n\n\n    Two\n\n\n"))
        (should (equal (filter-buffer-substring (shepherd--view-body-start first) (point-max))
                       "One\n\n\n \t\n\n    Two\n\n\n\n"))
        (send "agent_thought_chunk" "Pause")
        (send "agent_message_chunk" "\n\nThree\n")
        (dolist (pass '(stream rebuild))
          (when (eq pass 'rebuild) (shepherd-transcript-render session))
          (should (equal (shepherd-tests--visible-text (shepherd--view-body-start first))
                         "One\n\n\n    Two\n\n\nThree\n")))))))

(ert-deftest shepherd-blank-lines-restore-indentation-after-settle ()
  (shepherd-tests--with-transcript session
    (shepherd--start-prompt-block session "Spacing")
    (shepherd--apply-update
     session '((sessionUpdate . "agent_message_chunk")
               (content . ((type . "text") (text . "One\n\n\n    ")))))
    (let ((answer (car (shepherd-session-blocks session))))
      (shepherd-view-block-finished session answer)
      (should (equal (shepherd-tests--visible-text (shepherd--view-body-start answer))
                     "One\n\n\n"))
      (shepherd--apply-update
       session '((sessionUpdate . "agent_message_chunk")
                 (content . ((type . "text") (text . "Two")))))
      (should (equal (shepherd-tests--visible-text (shepherd--view-body-start answer))
                     "One\n\n\n    Two")))))

(ert-deftest shepherd-answer-stream-preserves-leading-indent-and-paragraph-whitespace ()
  "Deferred blank chunks become indentation; later blanks remain paragraph breaks."
  (shepherd-tests--with-transcript session
    (shepherd--apply-update
     session '((sessionUpdate . "user_message_chunk")
               (content . ((type . "text") (text . "Preserve answer whitespace")))))
    (shepherd--apply-update
     session '((sessionUpdate . "agent_thought_chunk")
               (content . ((type . "text") (text . "Private indentation analysis")))))
    (let* ((prompt (shepherd-session-turn-prompt session))
           (summary (shepherd-block-activity prompt)))
      (shepherd--apply-update
       session '((sessionUpdate . "agent_message_chunk")
                 (content . ((type . "text") (text . "    ")))))
      (should (shepherd--block-region summary))
      (shepherd--apply-update
       session '((sessionUpdate . "agent_message_chunk")
                 (content . ((type . "text") (text . "indented first line\n")))))
      (let ((answer (car (shepherd-session-blocks session))))
        (should (shepherd--block-region summary))
        (should (equal (shepherd-tests--visible-text (shepherd--view-body-start answer)
                                                    (shepherd--view-end answer))
                       "    indented first line\n"))
        (shepherd--apply-update
         session '((sessionUpdate . "agent_message_chunk")
                   (content . ((type . "text") (text . "\n")))))
        (should (equal (shepherd-tests--visible-text (shepherd--view-body-start answer)
                                                    (shepherd--view-end answer))
                       "    indented first line\n\n"))
        (shepherd--apply-update
         session '((sessionUpdate . "agent_message_chunk")
                   (content . ((type . "text") (text . "Second paragraph")))))
        (should (shepherd-block-open answer))
        (should (equal (shepherd-tests--visible-text (shepherd--view-body-start answer)
                                                    (shepherd--view-end answer))
                       "    indented first line\n\nSecond paragraph"))
        (should (equal (filter-buffer-substring (shepherd--view-body-start answer)
                                               (shepherd--view-end answer))
                       "    indented first line\n\nSecond paragraph"))
        ;; Idle settling adds a view-only terminator.  Continuing this still
        ;; open answer must join the paragraph, not retain that newline.
        (shepherd-view-block-finished session answer)
        (should (shepherd-block-open answer))
        (should (equal (shepherd-tests--visible-text (shepherd--view-body-start answer)
                                                    (shepherd--view-end answer))
                       "    indented first line\n\nSecond paragraph\n"))
        (shepherd--apply-update
         session '((sessionUpdate . "agent_message_chunk")
                   (content . ((type . "text") (text . ". Continued")))))
        (should (equal (shepherd-tests--visible-text (shepherd--view-body-start answer)
                                                    (shepherd--view-end answer))
                       "    indented first line\n\nSecond paragraph. Continued"))
        (should (equal (filter-buffer-substring (shepherd--view-body-start answer)
                                               (shepherd--view-end answer))
                       "    indented first line\n\nSecond paragraph. Continued"))
        ;; Completing and reopening the transcript preserve the same source
        ;; indentation and paragraph boundaries, with one final row newline.
        (dotimes (pass 2)
          (if (zerop pass)
              (shepherd--prompt-replied session '((result . ((stopReason . "end_turn")))) nil)
            (shepherd-transcript-render session))
          (should (equal (shepherd-tests--visible-text (shepherd--view-body-start answer)
                                                      (shepherd--view-end answer))
                         "    indented first line\n\nSecond paragraph. Continued\n"))
          (should (equal (filter-buffer-substring (shepherd--view-body-start answer)
                                                 (shepherd--view-end answer))
                         "    indented first line\n\nSecond paragraph. Continued\n")))))))

(ert-deftest shepherd-same-turn-output-keeps-source-whitespace-without-row-gaps ()
  "Interleaved activity separates model blocks, not consecutive output lines."
  (shepherd-tests--with-transcript session
    (let* ((first-source "    First output line")
           (second-source "Second **output** line\n")
           (third-source "Third output line\n\nDeliberate paragraph\n    indented continuation\n")
           (expected (concat first-source "\n" second-source third-source)))
      (cl-labels ((send-text (kind text)
                    (shepherd--apply-update
                     session `((sessionUpdate . ,kind)
                               (content . ((type . "text") (text . ,text)))))))
        (send-text "user_message_chunk" "Output spacing turn")
        (send-text "agent_thought_chunk" "Private setup")
        (progn
          (send-text "agent_message_chunk" first-source)
          (let ((first (car (shepherd-session-blocks session))))
            (send-text "agent_thought_chunk" "Private intermediate thought")
            (send-text "agent_message_chunk" "Second ")
            (send-text "agent_message_chunk" "**output** line\n")
            (let ((second (car (shepherd-session-blocks session))))
              (shepherd--apply-update
               session '((sessionUpdate . "tool_call") (toolCallId . "spacing-tool")
                         (title . "Spacing tool") (status . "pending")))
              (send-text "agent_message_chunk" third-source)
              (let* ((third (car (shepherd-session-blocks session)))
                     (answers (list first second third)))
                ;; A late tool refresh still belongs inside the earlier drawer.
                (shepherd--apply-update
                 session '((sessionUpdate . "tool_call_update")
                           (toolCallId . "spacing-tool") (status . "completed")
                           (content . [((type . "content")
                                        (content . ((type . "text")
                                                    (text . "Private tool result"))))])))
                (dolist (pass '(stream settle refresh finish rebuild))
                  (pcase pass
                    ('settle (shepherd-view-block-finished session third))
                    ('refresh
                     (dolist (answer answers) (shepherd-view-refresh session answer)))
                    ('finish
                     (shepherd--prompt-replied
                      session '((result . ((stopReason . "end_turn")))) nil))
                    ('rebuild (shepherd-view-rebuild session)))
                  (should (equal (shepherd-tests--visible-text
                                  (shepherd--view-body-start first) (shepherd--view-end third))
                                 expected))
                  (should (equal (filter-buffer-substring
                                  (shepherd--view-body-start first) (shepherd--view-end third))
                                 expected))
                  ;; Keep a single separator between the summary and answer.
                  (should (equal (filter-buffer-substring
                                  (shepherd--view-start first) (shepherd--view-body-start first))
                                 "\n")))
                (send-text "user_message_chunk" "Next output turn")
                (let ((next-prompt (shepherd-session-turn-prompt session)))
                  (send-text "agent_message_chunk" "Next turn output\n")
                  (let ((next-answer (car (shepherd-session-blocks session))))
                    (dolist (pass '(stream rebuild))
                      (when (eq pass 'rebuild) (shepherd-view-rebuild session))
                      (should (equal (filter-buffer-substring
                                      (shepherd--view-end third)
                                      (shepherd--view-body-start next-prompt))
                                     "\n"))
                      (should (equal (filter-buffer-substring
                                      (shepherd--view-start next-answer)
                                      (shepherd--view-body-start next-answer))
                                     "\n"))
                      (should (equal (shepherd-tests--visible-text
                                      (shepherd--view-body-start first) (shepherd--view-end third))
                                     expected)))))))))))))

(ert-deftest shepherd-activity-tool-fold-choices-survive-status-kill-and-reopen ()
  "Tool folds remain model choices; rebuilding either buffer preserves them."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (let* ((main (current-buffer))
             (prompt (shepherd--start-prompt-block session "Fold choices"))
             (reasoning (shepherd--append-text session 'reasoning "Detailed reasoning visible")))
        (shepherd--apply-update session '((sessionUpdate . "tool_call") (toolCallId . "fold")
                                         (title . "Foldable tool") (status . "pending")
                                         (content . [((type . "content")
                                                      (content . ((type . "text") (text . "Searchable tool body"))))])))
        (let ((tool (shepherd--tool-block session "fold")))
          (shepherd--append-text session 'answer "Public answer")
          (should (shepherd-block-folded tool))
          (shepherd-tests--with-activity session prompt
            (should-not (invisible-p (shepherd--view-body-start reasoning)))
            (should (invisible-p (shepherd--view-body-start tool)))
            (should (eq (shepherd-block-at (shepherd--view-start tool)) tool))
            (shepherd-tests--tab-block tool)
            (should-not (invisible-p (shepherd--view-body-start tool)))
            (shepherd--apply-update session '((sessionUpdate . "tool_call_update")
                                             (toolCallId . "fold") (status . "completed")))
            (shepherd-view-block-finished session tool)
            (shepherd-view-rebuild session)
            (should-not (shepherd-block-folded tool))
            (should-not (invisible-p (shepherd--view-body-start tool)))
            (with-current-buffer main (should-not (shepherd--block-region tool))))
          (shepherd-tests--with-activity session prompt
            (should-not (shepherd-block-folded tool))
            (should-not (invisible-p (shepherd--view-body-start tool)))
            (call-interactively (lookup-key shepherd-mode-map (kbd "S-TAB")))
            (should (shepherd-block-folded tool))
            (should (shepherd-block-folded reasoning))
            (call-interactively (lookup-key shepherd-mode-map (kbd "S-TAB")))
            (should-not (shepherd-block-folded tool))
            (should-not (shepherd-block-folded reasoning))
            (should (with-current-buffer main
                      (string-match-p "Public answer" (shepherd-tests--visible-text))))
            (shepherd-tests--tab-block tool)
            (let ((overlay (shepherd--view-fold-overlay tool)))
              (should (invisible-p (shepherd--view-body-start tool)))
              (funcall (overlay-get overlay 'isearch-open-invisible) overlay)
              (should-not (invisible-p (shepherd--view-body-start tool)))
              (should-not (shepherd-block-folded tool)))))))))

(ert-deftest shepherd-activity-highlights-tagged-execute-code ()
  "Eval cells use language faces without changing text, output or folds."
  (require 'python)
  (shepherd-tests--with-transcript session
    (let* ((prompt (shepherd--start-prompt-block session "Highlight code"))
           (title "[py] Python\ndef greet():\n    return \"hello\"\n[js] JavaScript\nconst answer = \"world\";")
           (python-mode-hook (list (lambda () (ert-fail "Rendering ran a mode hook")))))
      (shepherd--apply-update
       session `((sessionUpdate . "tool_call") (toolCallId . "code")
                 (kind . "execute") (title . ,title) (status . "pending")
                 (content . [((type . "content")
                              (content . ((type . "text") (text . "Plain output"))))])))
      (shepherd--append-text session 'answer "Public answer")
      (shepherd-tests--with-activity session prompt
        (let ((tool (shepherd--tool-block session "code")))
          (cl-labels ((check-faces ()
                        (goto-char (shepherd--view-start tool))
                        (search-forward "def")
                        (should (eq 'font-lock-keyword-face
                                    (car (ensure-list (get-text-property (- (point) 3) 'face)))))
                        (search-forward "hello")
                        (should (eq 'font-lock-string-face
                                    (car (ensure-list (get-text-property (1- (point)) 'face)))))
                        (search-forward "const")
                        (should (eq 'font-lock-keyword-face
                                    (car (ensure-list (get-text-property (- (point) 5) 'face)))))
                        (should (equal (buffer-substring-no-properties
                                        (- (shepherd--view-body-start tool) (length title) 1)
                                        (1- (shepherd--view-body-start tool)))
                                       title))))
            (check-faces)
            (should (invisible-p (shepherd--view-body-start tool)))
            (should (eq (get-text-property (shepherd--view-body-start tool) 'face)
                        'shepherd-tool-output))
            (shepherd--apply-update session '((sessionUpdate . "tool_call_update")
                                             (toolCallId . "code") (status . "completed")))
            (shepherd-view-rebuild session)
            (check-faces)))))))

(ert-deftest shepherd-tool-language-tags-cannot-toggle-minor-modes ()
  "Unrecognized tags must not invoke global minor modes while rendering."
  (let ((enabled menu-bar-mode)
        (block (shepherd-block--create
                :kind 'tool :title "[menu-bar]\ndef greet(): pass"
                :extra '(:kind "execute"))))
    (unwind-protect
        (progn
          (shepherd--block-heading block)
          (should (eq menu-bar-mode enabled)))
      (menu-bar-mode (if enabled 1 -1)))))

(ert-deftest shepherd-tool-unknown-cells-do-not-hide-later-languages ()
  "Unknown eval cells bound known-language cells without absorbing their code."
  (let* ((block (shepherd-block--create
                 :kind 'tool :extra '(:kind "execute")
                 :title "[?]\nx\n[py]\ndef greet(): return \"hello\"\n[?]\nx\n[el]\n(defun greet () \"hello\")"))
         (heading (shepherd--block-heading block)))
    (dolist (token '("def greet" "defun greet"))
      (let ((pos (string-match token heading)))
        (should (eq (car (ensure-list (get-text-property pos 'face heading)))
                    'font-lock-keyword-face))))
    (let ((pos (string-match "\\[?\\]\nx" heading)))
      (should (eq (get-text-property (+ pos 4) 'face heading) 'shepherd-tool)))))

(ert-deftest shepherd-activity-keeps-untagged-and-unavailable-code-plain ()
  "Do not guess languages from prose, list expressions or unknown tags."
  (shepherd-tests--with-transcript session
    (let ((prompt (shepherd--start-prompt-block session "Plain code")))
      (dolist (case '(("read" "[py] Not executable\ndef greet(): pass")
                      ("execute" "[1, 2],\ndef greet(): pass")
                      ("execute" "[shepherd-unknown-language]\ndef greet(): pass")))
        (shepherd--apply-update
         session `((sessionUpdate . "tool_call") (toolCallId . ,(cadr case))
                   (kind . ,(car case)) (title . ,(cadr case)) (status . "completed"))))
      (shepherd-tests--with-activity session prompt
        (dolist (case '(("read" "[py] Not executable\ndef greet(): pass")
                        ("execute" "[1, 2],\ndef greet(): pass")
                        ("execute" "[shepherd-unknown-language]\ndef greet(): pass")))
          (goto-char (shepherd--view-start (shepherd--tool-block session (cadr case))))
          (search-forward "def")
          (should (eq (get-text-property (- (point) 3) 'face) 'shepherd-tool)))))))

(ert-deftest shepherd-activity-highlights-incomplete-multifile-read-bodies ()
  "Source faces win in partial reads without colouring metadata or changing folds."
  (require 'python)
  (require 'elisp-mode)
  (shepherd-tests--with-transcript session
    (let* ((prompt (shepherd--start-prompt-block session "Inspect partial files"))
           (text (concat "Reading 2 file sections\n"
                         "[worker.py#A1B2]\n"
                         "41:    return \"hello\"\n"
                         "42:    unfinished = \"partial\n"
                         "…\n"
                         "90:    if ready:\n"
                         "91:        return \"after gap\"\n"
                         "92:    gap = \"missing close\n"
                         "110:    if recovered:\n"
                         "111:        return \"after jump\"\n"
                         "[Showing lines 41-111 of 140. Use :112 to continue]\n"
                         "[notes.el#B2C3]\n"
                         "18:(defun greet ()\n"
                         "19:  \"unfinished string\n"
                         "[…8ln elided; more source below]\n"
                         "29:(defun later ()\n"
                         "30:  \"hello again\"\n"
                         "31:  (if ready\n"
                         "32-35:  (when ready\n"
                         "[8 more lines in file.]\n"
                         "… 60 more characters"))
           (python-mode-hook (list (lambda () (ert-fail "Rendering ran python-mode-hook"))))
           (emacs-lisp-mode-hook (list (lambda () (ert-fail "Rendering ran emacs-lisp-mode-hook")))))
      (shepherd--apply-update
       session `((sessionUpdate . "tool_call") (toolCallId . "partial-read")
                 (kind . "read") (title . "Reading partial source files") (status . "pending")
                 (content . [((type . "content")
                              (content . ((type . "text") (text . ,text))))])))
      (shepherd--append-text session 'answer "Public answer")
      (shepherd-tests--with-activity session prompt
        (let ((tool (shepherd--tool-block session "partial-read")))
          (cl-labels
              ((locate (needle)
                 (goto-char (shepherd--view-body-start tool))
                 (search-forward needle (shepherd--view-end tool))
                 (- (point) (length needle)))
               (check-body ()
                 ;; Derive the source range from the text, not heading length;
                 ;; the renderer's terminating newline belongs to this copy.
                 (let ((start (locate text))
                       (end (shepherd--view-end tool)))
                   (should (equal (buffer-substring-no-properties start end)
                                  (concat text "\n")))
                   (should (equal (filter-buffer-substring start end)
                                  (concat text "\n"))))
                 (dolist (needle '("return \"hello\"" "if ready:" "if recovered:"
                                   "defun greet" "defun later" "if ready\n" "when ready"))
                   (should (eq (car (ensure-list (get-text-property (locate needle) 'face)))
                               'font-lock-keyword-face)))
                 ;; Native modes distinguish strings from docstrings. Test
                 ;; source highlighting at each gap, not their face names.
                 (dolist (literal '(("41:" . "hello\"") ("42:" . "partial")
                                    ("91:" . "after gap") ("111:" . "after jump")
                                    ("19:" . "unfinished string") ("30:" . "hello again")))
                   (should-not
                    (equal (get-text-property (locate (cdr literal)) 'face)
                           (get-text-property (locate (car literal)) 'face))))
                 (dolist (needle '("Reading 2 file sections" "41:" "42:" "…" "90:" "110:"
                                   "[Showing lines 41-111 of 140. Use :112 to continue]"
                                   "18:" "19:" "[…8ln elided; more source below]" "29:" "31:"
                                   "32-35:" "[8 more lines in file.]" "… 60 more characters"))
                   (let ((start (locate needle)))
                     (dotimes (offset (length needle))
                       (should (eq (get-text-property (+ start offset) 'face)
                                   'shepherd-tool-output)))))))
            (check-body)
            (should (shepherd-block-folded tool))
            (should (invisible-p (shepherd--view-body-start tool)))
            (shepherd--apply-update session '((sessionUpdate . "tool_call_update")
                                             (toolCallId . "partial-read") (status . "in_progress")))
            (shepherd-view-rebuild session)
            (check-body)
            (should (shepherd-block-folded tool))
            (should (invisible-p (shepherd--view-body-start tool)))
            (shepherd-tests--tab-block tool)
            (should-not (shepherd-block-folded tool))
            (should-not (invisible-p (shepherd--view-body-start tool)))
            (shepherd--apply-update session '((sessionUpdate . "tool_call_update")
                                             (toolCallId . "partial-read") (status . "completed")))
            (shepherd-view-refresh session tool)
            (shepherd-view-rebuild session)
            (check-body)
            (should-not (shepherd-block-folded tool))
            (should-not (invisible-p (shepherd--view-body-start tool)))))))))

(ert-deftest shepherd-activity-highlights-pipe-and-replaced-raw-javascript-reads ()
  "Reported filenames, including safe aliases, select faces for replaced read bodies."
  (require 'js)
  (shepherd-tests--with-transcript session
    (let* ((prompt (shepherd--start-prompt-block session "Inspect browser code"))
           (numbered "7|const message = \"old\";\n8|return message;")
           (raw "const replacement = \"new\";\nreturn replacement;")
           (auto-mode-alist (cons '("\\.js\\'" . javascript-mode) auto-mode-alist))
           (js-mode-hook (list (lambda () (ert-fail "Rendering ran js-mode-hook"))))
           (find-file-hook (list (lambda () (ert-fail "Rendering visited a source file")))))
      (shepherd--apply-update
       session `((sessionUpdate . "tool_call") (toolCallId . "javascript-read")
                 (kind . "read") (title . "Reading browser source") (status . "pending")
                 (locations . [((path . "browser.js"))])
                 (content . [((type . "content")
                              (content . ((type . "text") (text . ,numbered))))])))
      (shepherd--append-text session 'answer "Public answer")
      (shepherd-tests--with-activity session prompt
        (let ((tool (shepherd--tool-block session "javascript-read")))
          (cl-labels
              ((locate (needle)
                 (goto-char (shepherd--view-body-start tool))
                 (search-forward needle (shepherd--view-end tool))
                 (- (point) (length needle)))
               (check-body (text string)
                 (let ((start (locate text))
                       (end (shepherd--view-end tool)))
                   (should (equal (buffer-substring-no-properties start end) (concat text "\n")))
                   (should (equal (filter-buffer-substring start end) (concat text "\n"))))
                 (dolist (keyword '("const" "return"))
                   (should (eq (car (ensure-list (get-text-property (locate keyword) 'face)))
                               'font-lock-keyword-face)))
                 (should (eq (car (ensure-list (get-text-property (locate string) 'face)))
                             'font-lock-string-face))))
            (check-body numbered "old")
            (dolist (prefix '("7|" "8|"))
              (should (eq (get-text-property (locate prefix) 'face) 'shepherd-tool-output)))
            (shepherd-tests--tab-block tool)
            ;; Updating content replaces the old projection, retaining the path
            ;; and manual fold choice, rather than reusing stale source faces.
            (shepherd--apply-update
             session `((sessionUpdate . "tool_call_update") (toolCallId . "javascript-read")
                       (status . "completed")
                       (content . [((type . "content")
                                    (content . ((type . "text") (text . ,raw))))])))
            (check-body raw "new")
            (should-not (string-match-p "message\\|old" (buffer-substring-no-properties
                                                        (shepherd--view-body-start tool)
                                                        (shepherd--view-end tool))))
            (should-not (shepherd-block-folded tool))
            (shepherd-view-rebuild session)
            (check-body raw "new")
            (should-not (invisible-p (shepherd--view-body-start tool)))))))))

(ert-deftest shepherd-activity-keeps-unknown-directory-and-failed-reads-plain ()
  "Only successful file reads with safe filename modes receive source faces."
  (require 'menu-bar)
  (let ((enabled menu-bar-mode))
    (unwind-protect
        (shepherd-tests--with-transcript session
          (let* ((prompt (shepherd--start-prompt-block session "Inspect plain read results"))
                 (auto-mode-alist (cons '("\\.shepherd-malicious\\'" . menu-bar-mode) auto-mode-alist))
                 (menu-bar-mode-hook (list (lambda () (ert-fail "Rendering invoked menu-bar-mode"))))
                 (cases '(("unknown-read" "completed" "file.shepherd-unknown"
                           "def greet(): return \"unknown file\"")
                          ("directory-read" "completed" nil
                           "src/\n  def greet(): return \"directory entry\"")
                          ("failed-read" "failed" "worker.py"
                           "def greet(): return \"failed output\"")
                          ("malicious-read" "completed" "file.shepherd-malicious"
                           "def greet(): return \"unsafe filename mode\""))))
            (dolist (case cases)
              (pcase-let ((`(,id ,status ,path ,text) case))
                (shepherd--apply-update
                 session `((sessionUpdate . "tool_call") (toolCallId . ,id)
                           (kind . "read") (title . "Reading files and directories") (status . ,status)
                           ,@(when path `((locations . [((path . ,path))])))
                           (content . [((type . "content")
                                        (content . ((type . "text") (text . ,text))))])))))
            (shepherd--append-text session 'answer "Public answer")
            (shepherd-tests--with-activity session prompt
              (dolist (pass '(initial rebuild))
                (when (eq pass 'rebuild) (shepherd-view-rebuild session))
                (dolist (case cases)
                  (let ((tool (shepherd--tool-block session (car case))))
                    (goto-char (shepherd--view-body-start tool))
                    (search-forward "def greet(): return" (shepherd--view-end tool))
                    (let ((start (- (point) (length "def greet(): return"))))
                      (dotimes (offset (length "def greet(): return"))
                        (should (eq (get-text-property (+ start offset) 'face)
                                    'shepherd-tool-output))))
                    (search-forward "\"" (shepherd--view-end tool))
                    (should (eq (get-text-property (point) 'face) 'shepherd-tool-output))))))
            (should (eq menu-bar-mode enabled))))
      (let ((menu-bar-mode-hook nil))
        (menu-bar-mode (if enabled 1 -1))))))

(ert-deftest shepherd-activity-queued-echo-does-not-own-current-turn ()
  "Only queue promotion starts the next real prompt's independent Activity."
  (shepherd-tests--with-transcript session
    (let (request-id)
      ;; Only the wire is replaced; request callbacks, queue and view stay real.
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session message)
                   (setq request-id (alist-get 'id message)) t)))
        (shepherd-send-prompt session "First real prompt")
        (let* ((first-prompt (shepherd-session-turn-prompt session))
               (first-thought (shepherd--append-text session 'reasoning "First thought"))
               (first-drawer (shepherd-block-activity first-prompt))
               (first-request request-id))
          (shepherd-send-prompt session "Second queued prompt")
          (let ((queued (car (shepherd-session-blocks session))))
            (should (eq (shepherd-block-extra queued) 'queued))
            (should-not (shepherd-block-turn queued))
            (should (eq (shepherd-session-turn-prompt session) first-prompt))
            (shepherd--apply-update
             session '((sessionUpdate . "tool_call") (toolCallId . "after-queue")
                       (title . "Still first turn") (status . "pending")))
            (let ((tool (shepherd--tool-block session "after-queue"))
                  (first-answer (shepherd--append-text session 'answer "First answer")))
              (should (eq (shepherd-block-parent tool) first-drawer))
              (should-not (shepherd--block-region first-thought))
              (should-not (invisible-p (shepherd--view-start queued)))
              (should-not (invisible-p (shepherd--view-body-start first-answer)))
              (should (< (shepherd--view-start first-answer) (shepherd--view-start queued)))
              (shepherd-transcript-render session)
              (should (< (shepherd--view-start first-answer) (shepherd--view-start queued)))
              (shepherd--handle-response
               session first-request
               `((id . ,first-request) (result . ((stopReason . "end_turn")))))
              (should (eq (shepherd-session-turn-prompt session) queued))
              (should-not (shepherd-block-extra queued))
              (should (eq (shepherd-block-turn queued) queued))
              (should (< (shepherd--view-start first-answer) (shepherd--view-start queued)))
              (let ((chronology (reverse (shepherd-session-blocks session))))
                (should (< (cl-position first-answer chronology)
                           (cl-position queued chronology))))
              (let* ((second-thought (shepherd--append-text session 'reasoning "Second thought"))
                     (second-drawer (shepherd-block-activity queued)))
                (should-not (eq first-drawer second-drawer))
                (should (eq (shepherd-block-parent second-thought) second-drawer))
                (should-not (shepherd--block-region second-thought))
                (shepherd--append-text session 'answer "Second answer")
                (should-not (shepherd--block-region second-thought))
                (shepherd--handle-response
                 session request-id
                 `((id . ,request-id) (result . ((stopReason . "end_turn")))))
                (shepherd-transcript-render session)
                (should (= (cl-count 'activity (shepherd-session-blocks session)
                                    :key #'shepherd-block-kind) 2))
                (should (< (shepherd--view-start first-answer) (shepherd--view-start queued)))
                (should (< (shepherd--view-start first-prompt)
                           (shepherd--view-start first-drawer)))
                (should (< (shepherd--view-start queued)
                           (shepherd--view-start second-drawer)))
                (should-not (string-match-p "\\[queued\\]" (buffer-string)))))))))))

(ert-deftest shepherd-buffer-context-replay-after-idless-header-prefix ()
  (dolist (prefix '("<" "<!--"))
    (shepherd-tests--with-acp-agent
      (let ((wire (shepherd--prompt-wire-text "Review" '(("notes" . "private snapshot")))))
        (dolist (part (list prefix wire))
          (shepherd--apply-user-message session `((content . ((type . "text") (text . ,part))))))
        (let ((texts (mapcar #'shepherd-block-text (shepherd-session-blocks session))))
          (should (member prefix texts))
          (should (member "Review" texts))
          (should-not (seq-some (lambda (text) (and text (string-search "private snapshot" text))) texts)))))))

(ert-deftest shepherd-buffer-context-queues-snapshots-and-replays-as-one-prompt ()
  (shepherd-tests--with-acp-agent
    (let ((source (generate-new-buffer "context.el"))
          (scratch (generate-new-buffer "notes, 日本語"))
          (body (concat "α\n```\n<!-- shepherd-buffer-context:1 -->\n" (make-string 70000 ?界) "最後")))
      (unwind-protect
          (with-temp-buffer
            (shepherd-mode)
            (setq shepherd--session session)
            (setf (shepherd-session-id session) "context"
                  (shepherd-session-status session) 'idle
                  (shepherd-session-buffer session) (current-buffer))
            (with-current-buffer source
              (setq buffer-file-name "/unused/context.el")
              (insert "Outside narrowing\n" (propertize body 'face 'bold))
              (narrow-to-region (- (point) (length body)) (point)))
            (with-current-buffer scratch (insert "scratch snapshot\n"))
            (shepherd-send "First turn")
            (let ((first (car messages)))
              (shepherd-attach-buffer source)
              (shepherd-attach-buffer scratch)
              (shepherd-attach-buffer source)
              (with-current-buffer source (insert " at submit"))
              (shepherd-send "Review the snapshots")
              (should (eq first (car messages)))
              (should (= (how-many "context\\.el" (point-min) (point-max)) 1))
              (should (string-match-p "notes, 日本語" (buffer-string)))
              (should-not (string-match-p "scratch snapshot" (buffer-string)))
              (with-current-buffer source (insert " Later edit"))
              (with-current-buffer scratch (set-buffer-modified-p nil))
              (kill-buffer scratch)
              (shepherd-tests--reply session first '((result . ((stopReason . "end_turn")))))
              (let* ((request (car messages))
                     (parts (alist-get 'prompt (alist-get 'params request)))
                     (text (alist-get 'text (aref parts 0))))
                (should (equal (alist-get 'method request) "session/prompt"))
                (should (= (length parts) 1))
                (should (string-search (concat body " at submit\n") text))
                (should (string-search "scratch snapshot\n" text))
                (should-not (string-search "Outside narrowing" text))
                (should-not (string-search "Later edit" text))
                (should (string-search "\n````\n" text))
                (let ((file (make-temp-file "shepherd-buffer-context-title-")))
                  (unwind-protect
                      (progn
                        (with-temp-file file
                          (insert (decode-coding-string
                                   (json-serialize
                                    `((type . "message") (message . ((role . "user") (content . ,parts)))))
                                   'utf-8)
                                  "\n"))
                        (should (equal (shepherd--first-prompt-title file) "Review the snapshots")))
                    (delete-file file)))
                (dolist (replay-style '(whole with-id without-id))
                  (let* ((replay (shepherd-session--create :id "stored" :cwd temporary-file-directory))
                         (boundary (string-search "scratch snapshot" text))
                         (pieces (if (eq replay-style 'whole) (list text)
                                   (list (substring text 0 8) (substring text 8 boundary)
                                         (substring text boundary)))))
                    (dolist (piece pieces)
                      (shepherd-tests--acp-update
                       replay "stored" `((sessionUpdate . "user_message_chunk")
                                         ,@(when (eq replay-style 'with-id) '((messageId . "split")))
                                         (content . ((type . "text") (text . ,piece)))))
                      (shepherd-tests--acp-update replay "stored" '((sessionUpdate . "current_mode_update"))))
                    ;; Even ID-less adjacent user turns must remain separate.
                    (when (eq replay-style 'without-id)
                      (shepherd-tests--acp-update
                       replay "stored" '((sessionUpdate . "user_message_chunk")
                                         (content . ((type . "text") (text . "A distinct turn"))))))
                    (shepherd-tests--acp-update
                     replay "stored" '((sessionUpdate . "agent_message_chunk")
                                       (content . ((type . "text") (text . "Replayed answer")))))
                    (let ((prompts (cl-remove-if-not (lambda (block) (eq (shepherd-block-kind block) 'prompt))
                                                     (shepherd-session-blocks replay))))
                      (should (= (length prompts) (if (eq replay-style 'without-id) 2 1)))
                      (should (equal (shepherd-block-text (car (last prompts)))
                                     (shepherd-block-text (shepherd-session-turn-prompt session))))
                      (should (eq (shepherd-block-turn (car (shepherd-session-blocks replay)))
                                  (car prompts))))))
                (shepherd-tests--reply session request '((result . ((stopReason . "end_turn")))))
                (shepherd-send "One more question")
                (should (equal (alist-get 'text (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))
                               "One more question")))))
        (when (buffer-live-p source)
          (with-current-buffer source (set-buffer-modified-p nil))
          (kill-buffer source))
        (when (buffer-live-p scratch) (kill-buffer scratch))))))

(ert-deftest shepherd-buffer-context-detach-quit-and-slash-do-not-leak-context ()
  (shepherd-tests--with-acp-agent
    (let ((keep (generate-new-buffer "kept notes"))
          (omit (generate-new-buffer "detached notes")))
      (unwind-protect
          (with-temp-buffer
            (shepherd-mode)
            (setq shepherd--session session)
            (setf (shepherd-session-id session) "context"
                  (shepherd-session-status session) 'idle)
            (with-current-buffer keep (insert "kept snapshot"))
            (with-current-buffer omit (insert "detached snapshot"))
            (shepherd-attach-buffer keep)
            (shepherd-attach-buffer omit)
            (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (buffer-name omit))))
              (shepherd-detach-buffer))
            (let (label)
              (cl-letf (((symbol-function 'read-string)
                         (lambda (prompt &rest _) (setq label prompt) (signal 'quit nil))))
                (condition-case nil (call-interactively #'shepherd-send) (quit nil)))
              (should (string-search (buffer-name keep) label))
              (should-not (string-search (buffer-name omit) label)))
            (should-not messages)
            (shepherd-send "/status")
            (should (equal (alist-get 'text (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))
                           "/status"))
            (shepherd-tests--reply session (car messages) '((result . ((stopReason . "end_turn")))))
            (shepherd-send-prompt session "/status" nil '(("never attach" . "private body")))
            (should (equal (alist-get 'text (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))
                           "/status"))
            (shepherd-tests--reply session (car messages) '((result . ((stopReason . "end_turn")))))
            (let ((shepherd--session (shepherd-session--create :status 'idle :id "other")))
              (shepherd-send "Different session")
              (should (equal (alist-get 'text (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))
                             "Different session")))
            (shepherd-attach-buffer omit)
            (kill-buffer omit)
            (let ((last (car messages)))
              (should-error (shepherd-send "Review first") :type 'user-error)
              (should (eq (car messages) last)))
            (shepherd-send "/tmp/notes has some context")
            (let ((text (alist-get 'text (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))))
              (should (string-search "kept snapshot" text))
              (should-not (string-search "detached snapshot" text))))
        (kill-buffer keep)
        (when (buffer-live-p omit) (kill-buffer omit))))))

(ert-deftest shepherd-buffer-context-queued-edit-retains-snapshots-after-write-failure ()
  (shepherd-tests--with-recovery-session
    (ignore old-buffer)
    (with-current-buffer view
      (shepherd-send "First turn")
      (let ((first (car messages)))
        (with-temp-buffer
          (rename-buffer "queue source" t)
          (insert "text at submit")
          (let ((source (current-buffer)))
            (with-current-buffer view
              (shepherd-attach-buffer source)
              (shepherd-send "Original request")))
          (erase-buffer)
          (insert "text after submit"))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _)
                     (shepherd-tests--reply session first '((result . ((stopReason . "end_turn")))))
                     "Edited request"))
                  ((symbol-function 'shepherd--send-raw) #'ignore))
          (shepherd-steer-edit))
        (should (eq first (car messages)))
        (should (string-match-p "Edited request.*\\[queued\\]" (buffer-string)))
        (should-not (string-search "text at submit" (buffer-string)))
        (shepherd-restart session (shepherd-session-approval session))
        (shepherd-tests--reply session (car messages) '((result . ((protocolVersion . 1)))))
        (shepherd-tests--reply session (car messages) '((result . ((sessionId . "recovery-session")))))
        (let ((text (alist-get 'text (aref (alist-get 'prompt (alist-get 'params (car messages))) 0))))
          (should (string-search "\nEdited request\n" text))
          (should (string-search "text at submit" text))
          (should-not (string-search "text after submit" text)))))))

(ert-deftest shepherd-activity-replay-images-and-closed-views-keep-turn-state ()
  "Replay keeps thought images in detail and root images in the conversation."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (let ((main (current-buffer)))
        (setf (shepherd-session-buffer session) nil)
        (let ((first (shepherd--start-prompt-block session "Answer-only prompt")))
          (shepherd--append-text session 'answer "Answer without detail")
          (should (shepherd-block-activity first)))
        (let ((prompt (shepherd--start-prompt-block session "Image prompt")))
          (shepherd--apply-update session `((sessionUpdate . "user_message_chunk")
                                           (content . ((type . "image") (mimeType . "image/png")
                                                       (data . ,shepherd-tests--png)))))
          (let ((input (car (shepherd-session-blocks session))))
            (shepherd--apply-update session '((sessionUpdate . "agent_thought_chunk")
                                             (content . ((type . "image") (mimeType . "image/png")
                                                         (uri . "https://example.test/thought.png")))))
            (let ((thought (car (shepherd-session-blocks session))))
              (shepherd--apply-update session `((sessionUpdate . "agent_message_chunk")
                                               (content . ((type . "image") (mimeType . "image/png")
                                                           (data . ,shepherd-tests--png)))))
              (let* ((output (car (shepherd-session-blocks session)))
                     (image (shepherd-block-extra output)))
                (shepherd--append-text session 'answer "After output image")
                (setf (shepherd-session-buffer session) main)
                (shepherd-transcript-render session)
                (should (shepherd--block-region input))
                (should (shepherd--block-region output))
                (should-not (shepherd--block-region thought))
                (should (equal (shepherd-image-data image) (base64-decode-string shepherd-tests--png)))
                (dotimes (_ 2)
                  (shepherd-tests--with-activity session prompt
                    (should (shepherd--block-region thought))
                    (should-not (shepherd--block-region output))
                    (should (button-at (shepherd--view-body-start thought)))
                    (should-not (invisible-p (shepherd--view-body-start thought)))
                    (setf (shepherd-session-buffer session) nil)
                    (shepherd--append-text session 'reasoning "Detail updates while main is closed")
                    (should (string-match-p "Detail updates while main is closed" (buffer-string)))))
                (setf (shepherd-session-buffer session) main)
                (shepherd-transcript-render session)
                (should (eq (shepherd-block-extra output) image))
                (should (= (cl-count 'activity (shepherd-session-blocks session) :key #'shepherd-block-kind) 2))
                (should-not (string-match-p "Detail updates" (buffer-string)))))))))))

(ert-deftest shepherd-images-preserve-stream-order-without-a-view ()
  "An image divides streamed text and survives a later view rebuild."
  (let ((session (shepherd-session--create :cwd temporary-file-directory :status 'idle)))
    (dolist (content `(((type . "text") (text . "Before"))
                       ((type . "image") (mimeType . "image/png")
                        (data . ,shepherd-tests--png))
                       ((type . "text") (text . "After"))))
      (shepherd--apply-update session
                              `((sessionUpdate . "agent_message_chunk")
                                (content . ,content))))
    (shepherd--close-block session)
    (let* ((blocks (reverse (shepherd-session-blocks session)))
           (image (shepherd-block-extra (nth 1 blocks))))
      (should (equal (mapcar #'shepherd-block-kind blocks) '(answer image answer)))
      (should (equal (shepherd-block-text (car blocks)) "Before"))
      (should (equal (shepherd-block-text (nth 2 blocks)) "After"))
      (should-not (shepherd-block-open (nth 1 blocks)))
      (should (equal (shepherd-image-data image)
                     (base64-decode-string shepherd-tests--png)))
      (dotimes (_ 2)
        (with-temp-buffer
          (shepherd-mode)
          (setq-local shepherd--session session)
          (setf (shepherd-session-buffer session) (current-buffer))
          (shepherd-transcript-render session)
          (goto-char (point-min))
          (search-forward "Before")
          (search-forward "Image")
          (search-forward "After")
          (should-not (string-match-p (regexp-quote shepherd-tests--png) (buffer-string)))
          (should (eq (shepherd-block-extra (nth 1 blocks)) image)))))))

(ert-deftest shepherd-tool-text-updates-respect-session-agent ()
  "Only built-in omp previews elide command echoes and collapse text."
  ;; A custom command can name the omp executable without opting into the
  ;; integration, and changing the global setting cannot change either session.
  (dolist (command '(nil ("omp" "acp")))
    (let ((shepherd-agent-command (unless command '("other-agent" "acp")))
          (session (shepherd-session--create :cwd temporary-file-directory
                                             :agent-command command)))
      (shepherd--apply-update
       session '((sessionUpdate . "tool_call") (toolCallId . "text-tool")
                 (kind . "execute") (title . "Text output")
                 (content . [((type . "content")
                              (content . ((type . "text") (text . "$ result"))))
                             ((type . "content")
                              (content . ((type . "text") (text . "  repeat\t"))))
                             ((type . "content")
                              (content . ((type . "text") (text . "  repeat\t"))))
                             ((type . "content")
                              (content . ((type . "text") (text . " \t"))))
                             ((type . "content")
                              (content . ((type . "text") (text . "end  "))))])))
      (let ((tool (shepherd--tool-block session "text-tool")))
        (should (equal (shepherd-block-text tool)
                       (if command "$ result\n  repeat\t\n  repeat\t\n \t\nend  "
                         "repeat\nend")))
        (shepherd--apply-update
         session '((sessionUpdate . "tool_call_update") (toolCallId . "text-tool")
                   (content . [((type . "content")
                                (content . ((type . "text") (text . "$ replacement"))))
                               ((type . "content")
                                (content . ((type . "text") (text . "  updated\n"))))])))
        (should (equal (shepherd-block-text tool)
                       (if command "$ replacement\n  updated\n" "updated")))))))

(ert-deftest shepherd-custom-tool-text-limit-keeps-later-images-and-diffs ()
  "Literal whitespace counts toward the text cap but not against other content."
  (let ((session (shepherd-session--create :cwd temporary-file-directory
                                           :agent-command '("other-agent" "acp")))
        (output (make-string shepherd-tool-output-limit ?x)))
    (shepherd--apply-update
     session `((sessionUpdate . "tool_call") (toolCallId . "mixed-tool")
               (content . [((type . "content")
                            (content . ((type . "text") (text . " \t"))))
                           ((type . "content")
                            (content . ((type . "text") (text . ,output))))
                           ((type . "content")
                            (content . ((type . "image") (mimeType . "image/png")
                                        (data . ,shepherd-tests--png))))
                           ((type . "content")
                            (content . ((type . "text") (text . "after"))))
                           ((type . "diff") (path . "changed.txt")
                            (oldText . "before\n") (newText . "after\n"))])))
    (let* ((tool (shepherd--tool-block session "mixed-tool"))
           (clipped (concat (substring output 0 (- shepherd-tool-output-limit 3))
                            "\n… 9 more characters")))
      (should (equal (shepherd-block-text tool) (concat " \t\n" clipped)))
      (pcase-let ((`(,whitespace ,text ,image) (shepherd-block-contents tool)))
        (should (equal whitespace " \t"))
        (should (equal text clipped))
        (should (equal (shepherd-image-data image)
                       (base64-decode-string shepherd-tests--png))))
      (should (equal (plist-get (shepherd-block-extra tool) :diffs)
                     '((:path "changed.txt" :old "before\n" :new "after\n")))))))

(ert-deftest shepherd-custom-whitespace-only-tool-output-can-be-expanded ()
  "A whitespace-only custom tool body folds but expands verbatim."
  (shepherd-tests--with-transcript session
    (setf (shepherd-session-agent-command session) '("other-agent" "acp"))
    (let ((prompt (shepherd--start-prompt-block session "Inspect whitespace"))
          (output " \t\n  \n"))
      (shepherd--apply-update
       session `((sessionUpdate . "tool_call") (toolCallId . "whitespace-tool")
                 (title . "Whitespace output") (status . "completed")
                 (content . [((type . "content")
                              (content . ((type . "text") (text . ,output))))])))
      (shepherd-view-block-finished session (shepherd--close-block session))
      (shepherd-tests--with-activity session prompt
        (let ((tool (shepherd--tool-block session "whitespace-tool")))
          (should (invisible-p (shepherd--view-body-start tool)))
          (goto-char (1- (shepherd--view-body-start tool)))
          (beginning-of-line)
          (should (looking-at-p "▸ "))
          (shepherd-toggle-fold)
          (should-not (invisible-p (shepherd--view-body-start tool)))
          (should (equal (buffer-substring-no-properties
                          (shepherd--view-body-start tool) (shepherd--view-end tool))
                         output)))))))

(ert-deftest shepherd-custom-tool-images-do-not-collapse-text-separators ()
  "Images start on their own lines without collapsing adjacent text parts."
  (shepherd-tests--with-transcript session
    (setf (shepherd-session-agent-command session) '("other-agent" "acp"))
    (let ((prompt (shepherd--start-prompt-block session "Inspect mixed output")))
      (shepherd--apply-update
       session `((sessionUpdate . "tool_call") (toolCallId . "mixed-tool")
                 (title . "Mixed output") (status . "pending")
                 (content . [((type . "content")
                              (content . ((type . "text") (text . "first\n"))))
                             ((type . "content")
                              (content . ((type . "text") (text . "  second\n"))))
                             ((type . "content")
                              (content . ((type . "image") (mimeType . "image/png")
                                          (data . ,shepherd-tests--png))))
                             ((type . "content")
                              (content . ((type . "text") (text . "third\n"))))
                             ((type . "content")
                              (content . ((type . "text") (text . "fourth  "))))])))
      (shepherd-tests--with-activity session prompt
        (let* ((tool (shepherd--tool-block session "mixed-tool"))
               (start (shepherd--view-body-start tool))
               (end (shepherd--view-end tool))
               (image-start (next-single-property-change start 'shepherd-image nil end))
               (image-end (next-single-property-change image-start 'shepherd-image nil end)))
          (should-not (invisible-p start))
          (should (shepherd-image-p (get-text-property image-start 'shepherd-image)))
          (should (equal (buffer-substring-no-properties start image-start) "first\n\n  second\n"))
          (should (equal (buffer-substring-no-properties image-end end) "\nthird\n\nfourth  \n")))))))

(ert-deftest shepherd-tool-image-content-survives-status-but-not-replacement ()
  "Status updates cannot erase images, and replacement cannot retain them."
  (save-window-excursion
    (shepherd-tests--with-transcript session
      (shepherd--start-prompt-block session "Tool images")
      (shepherd--apply-update
       session `((sessionUpdate . "tool_call") (toolCallId . "image-tool")
                 (title . "Image output") (status . "pending")
                 (content . [((type . "content")
                              (content . ((type . "text") (text . "first"))))
                             ((type . "content")
                              (content . ((type . "image") (mimeType . "image/png")
                                          (data . ,shepherd-tests--png))))
                             ((type . "content")
                              (content . ((type . "text") (text . "last"))))])))
      (let* ((block (car (shepherd-session-blocks session)))
             (parts (shepherd-block-contents block))
             (image (nth 1 parts)))
        (shepherd-tests--with-activity session (shepherd-session-turn-prompt session)
          (should (equal (car parts) "first"))
          (should (equal (nth 2 parts) "last"))
          (should (equal (shepherd-image-data image)
                         (base64-decode-string shepherd-tests--png)))
          (shepherd--apply-update session
                                  '((sessionUpdate . "tool_call_update")
                                    (toolCallId . "image-tool") (status . "completed")))
          (should (eq (nth 1 (shepherd-block-contents block)) image))
          (shepherd--set-folded session block nil)
          (goto-char (shepherd--view-body-start block))
          (search-forward "first")
          (search-forward "Image")
          (search-forward "last")
          (shepherd--apply-update
           session `((sessionUpdate . "tool_call_update") (toolCallId . "image-tool")
                     (content . [((type . "content")
                                  (content . ((type . "image") (mimeType . "image/png")
                                              (data . ,shepherd-tests--png))))])))
          (should (equal (shepherd-block-text block) ""))
          (shepherd-view-block-finished session (shepherd--close-block session))
          (should (shepherd-block-folded block))
          (should (invisible-p (shepherd--view-body-start block)))
          (should (shepherd-image-p
                   (get-text-property (shepherd--view-body-start block) 'shepherd-image)))
          (shepherd--apply-update
           session '((sessionUpdate . "tool_call_update") (toolCallId . "image-tool")
                     (content . [((type . "content")
                                  (content . ((type . "text") (text . "replacement"))))])))
          (should (equal (shepherd-block-text block) "replacement"))
          (should-not (cl-some #'shepherd-image-p (shepherd-block-contents block)))
          (should-not (string-match-p "first\\|last" (buffer-string)))
          (shepherd--apply-update session
                                  '((sessionUpdate . "tool_call_update")
                                    (toolCallId . "image-tool") (content . [])))
          (should-not (shepherd-block-contents block))
          (should (equal (shepherd-block-text block) "")))))))

(ert-deftest shepherd-transcript-project-context-follows-session-directory ()
  "Project commands use the session directory, including after reopening."
  (skip-unless (require 'projectile nil t))
  (skip-unless (executable-find "git"))
  (let* ((directory (make-temp-file "shepherd-project-context" t))
         (root (file-name-as-directory (expand-file-name "project" directory)))
         (cwd (file-name-as-directory (expand-file-name "nested" root)))
         (unrelated (file-name-as-directory (expand-file-name "unrelated" directory)))
         (session (shepherd-session--create :cwd cwd :status 'idle))
         (plain (shepherd-session--create :cwd unrelated :status 'idle))
         (projectile-project-root-cache (make-hash-table :test #'equal)))
    (unwind-protect
        (save-window-excursion
          (make-directory cwd t)
          (make-directory unrelated t)
          (should (= (call-process "git" nil nil nil "init" "--quiet" "--template=" root) 0))
          ;; Opening from outside the project must not leak the caller's context.
          (let ((default-directory unrelated))
            (shepherd-transcript-open session))
          (with-current-buffer (shepherd-session-buffer session)
            (should (equal (buffer-local-value 'default-directory (current-buffer))
                           (shepherd-session-cwd session)))
            (should (equal (file-truename (projectile-project-root))
                           (file-truename root)))
            ;; A live view can have its directory changed independently.
            (setq-local default-directory unrelated)
            (should-not (projectile-project-root)))
          (shepherd-transcript-open session)
          (with-current-buffer (shepherd-session-buffer session)
            (should (equal (buffer-local-value 'default-directory (current-buffer))
                           (shepherd-session-cwd session)))
            (should (equal (file-truename (projectile-project-root))
                           (file-truename root))))
          ;; Opening a non-project session from a project must not invent a root.
          (shepherd-transcript-open plain)
          (with-current-buffer (shepherd-session-buffer plain)
            (should (equal default-directory (shepherd-session-cwd plain)))
            (should-not (projectile-project-root))))
      (dolist (entry (list session plain))
        (when (buffer-live-p (shepherd-session-buffer entry))
          (kill-buffer (shepherd-session-buffer entry))))
      (delete-directory directory t))))

(ert-deftest shepherd-markdown-links-navigate-files-and-headings ()
  "Inline/reference links and an EOF anchor navigate without hanging."
  (let* ((directory (make-temp-file "shepherd-links" t))
         (file (expand-file-name "README.md" directory))
         (text "[file](README.md#target-heading), [reference][docs].\n\n[docs]: README.md\n\n## Local Heading\n\n[up](#local-heading)"))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file (insert "# Document\n\n## Target Heading\n\nReached.\n"))
          (with-temp-buffer
            (shepherd-mode)
            (let* ((view (current-buffer))
                   (block (shepherd-block--create :id 1 :kind 'answer :text-cache text))
                   (session (shepherd-session--create
                             :cwd directory :buffer view :blocks (list block))))
              (setq-local shepherd--session session)
              (shepherd-transcript-render session)
              (dolist (label '("file" "reference"))
                (set-buffer view)
                (goto-char (point-min))
                (search-forward label)
                (button-activate (button-at (1- (point))))
                (should (equal (buffer-file-name) file))
                (when (equal label "file")
                  (should (looking-at "## Target Heading"))))
              (set-buffer view)
              (goto-char (point-min))
              (search-forward "[up]")
              (button-activate (button-at (- (point) 2)))
              (should (eq (current-buffer) view))
              (should (looking-at "## Local Heading")))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest shepherd-markdown-image-cache-survives-reopening ()
  "Reference images retain bytes after the source file and view disappear."
  (let* ((directory (make-temp-file "shepherd-images" t))
         (file (expand-file-name "red blue.png" directory))
         (bytes (base64-decode-string shepherd-tests--png))
         (text "![local](red%20blue.png)\n![reference][pic]\n\n[pic]: red%20blue.png\n")
         (block (shepherd-block--create :id 1 :kind 'answer :text-cache text))
         (session (shepherd-session--create :cwd directory :blocks (list block)))
         image)
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (with-temp-file file
              (set-buffer-multibyte nil)
              (insert bytes)))
          (dotimes (pass 2)
            (with-temp-buffer
              (shepherd-mode)
              (setq-local shepherd--session session)
              (setf (shepherd-session-buffer session) (current-buffer))
              (shepherd-transcript-render session)
              (let ((cached (gethash "red%20blue.png" (shepherd-block-image-cache block))))
                (if (= pass 0) (setq image cached) (should (eq cached image)))
                (should (equal (shepherd-image-data cached) bytes))
                (should (eq (shepherd-image-state cached) 'ready)))
              (should (equal-including-properties
                       (filter-buffer-substring (point-min) (point-max)) text)))
            (when (= pass 0) (delete-file file))))
      (delete-directory directory t))))

(ert-deftest shepherd-unread-set-when-a-turn-ends-unseen ()
  "A turn that finishes with its transcript off screen is marked unread.
The blocks record what the agent did, not whether anyone was looking, so
this is the one piece of state the transcript cannot answer for itself."
  (let ((session (shepherd-session--create :cwd temporary-file-directory :title "T" :status 'idle)))
    (cl-letf (((symbol-function 'shepherd-session-visible-p) (lambda (_s) nil))
              ((symbol-function 'shepherd--notify) #'ignore))
      (shepherd--mark-unread session)
      (should (shepherd-session-unread session)))
    ;; Seen: nothing to draw attention to.
    (setf (shepherd-session-unread session) nil)
    (cl-letf (((symbol-function 'shepherd-session-visible-p) (lambda (_s) t))
              ((symbol-function 'shepherd--notify) #'ignore))
      (shepherd--mark-unread session)
      (should-not (shepherd-session-unread session)))))

(ert-deftest shepherd-unread-cleared-by-reading-and-by-a-new-turn ()
  "Reading clears the mark; a new turn supersedes it.
A queued prompt goes out the moment the previous turn ends, so a session
that keeps working must not flash unread and then read as busy."
  (let ((session (shepherd-session--create :cwd temporary-file-directory :title "T" :status 'idle)))
    (cl-letf (((symbol-function 'shepherd--notify) #'ignore))
      (setf (shepherd-session-unread session) t)
      (shepherd--mark-read session)
      (should-not (shepherd-session-unread session))
      ;; Idempotent: the window hooks call it on every change.
      (shepherd--mark-read session)
      (should-not (shepherd-session-unread session))
      (setf (shepherd-session-unread session) t)
      (shepherd--note-new-turn session)
      (should-not (shepherd-session-unread session)))))

(ert-deftest shepherd-unread-row-is-highlighted ()
  "The list draws an unread session's title in the unread face.
The face goes on the title rather than its own column: a marker column
would be empty in every read row, which is most of them."
  (let ((live (shepherd-session--create :id "unread-row" :cwd temporary-file-directory
                                        :title "Alpha" :status 'idle))
        (read (shepherd-session--create :id "read-row" :cwd temporary-file-directory
                                        :title "Beta" :status 'idle)))
    (setq shepherd--sessions (list live read))
    (setf (shepherd-session-unread live) t)
    (let ((buffer (get-buffer-create shepherd-list-buffer-name)))
      (with-current-buffer buffer
        (shepherd-list-mode)
        (shepherd-list--refresh)
        (goto-char (point-min))
        (should (search-forward "Alpha" nil t))
        (should (eq (get-text-property (match-beginning 0) 'face) 'shepherd-unread))
        (goto-char (point-min))
        (should (search-forward "Beta" nil t))
        (should (eq (get-text-property (match-beginning 0) 'face) 'bold)))
      (kill-buffer buffer))))

(ert-deftest shepherd-note-view-only-reads-a-visible-transcript ()
  "The window hooks clear the mark only when the buffer is on screen.
Being shown in a background frame is not being read."
  (let ((session (shepherd-session--create :cwd temporary-file-directory :title "T" :status 'idle)))
    (with-temp-buffer
      (shepherd-mode)
      (setq-local shepherd--session session)
      (cl-letf (((symbol-function 'shepherd-session-visible-p) (lambda (_s) nil))
                ((symbol-function 'shepherd--notify) #'ignore))
        (setf (shepherd-session-unread session) t)
        (shepherd--note-view)
        (should (shepherd-session-unread session)))
      (cl-letf (((symbol-function 'shepherd-session-visible-p) (lambda (_s) t))
                ((symbol-function 'shepherd--notify) #'ignore))
        (shepherd--note-view)
        (should-not (shepherd-session-unread session))))))

(ert-deftest shepherd-agent-output-does-not-reorder-the-list ()
  "Ordering follows the last prompt sent, not the agent's writes.
Stamping recency on every streamed chunk made rows jump under the reader
while a reply arrived — movement they did not cause."
  (let* ((a (shepherd-session--create :id "a" :cwd temporary-file-directory :title "A"
                                      :status 'idle :last-activity 100.0))
         (b (shepherd-session--create :id "b" :cwd temporary-file-directory :title "B"
                                      :status 'idle :last-activity 200.0))
         (shepherd--sessions (list a b))
         (shepherd--recorded-cache '())
         (order (lambda ()
                  (mapcar (lambda (entry) (shepherd-session-title (cdr entry)))
                          (cl-loop for group in (shepherd-list--entries)
                                   append (cdr group))))))
    (should (equal (funcall order) '("B" "A")))
    ;; A streamed answer is not user activity.
    (shepherd--apply-update
     a `((sessionUpdate . "agent_message_chunk")
         (content . ((type . "text") (text . "streaming")))))
    (should (= (shepherd-session-last-activity a) 100.0))
    (should (equal (funcall order) '("B" "A")))
    ;; Sending a prompt is.
    (setf (shepherd-session-last-activity a) 300.0)
    (should (equal (funcall order) '("A" "B")))))

(ert-deftest shepherd-focus-reads-only-visible-transcripts ()
  "A focus change marks visible transcripts read without touching hidden ones."
  (let* ((visible (shepherd-session--create :id "v" :cwd temporary-file-directory
                                            :title "V" :status 'idle))
         (hidden (shepherd-session--create :id "h" :cwd temporary-file-directory
                                           :title "H" :status 'idle))
         (shepherd--sessions (list visible hidden)))
    (setf (shepherd-session-unread visible) t
          (shepherd-session-unread hidden) t)
    (cl-letf (((symbol-function 'shepherd-session-visible-p)
               (lambda (session) (eq session visible)))
              ((symbol-function 'shepherd--notify) #'ignore))
      (shepherd--note-focus)
      (should-not (shepherd-session-unread visible))
      (should (shepherd-session-unread hidden)))))

;;; Real localhost image downloads: no URL callback mocks.

(defun shepherd-tests--image-server (handler)
  "Start a localhost HTTP server invoking HANDLER with client and path."
  (make-network-process
   :name "shepherd-image-http-test" :server t :host "127.0.0.1"
   :family 'ipv4 :service t :coding 'binary :noquery t
   :log (lambda (server client _message)
          (set-process-query-on-exit-flag client nil)
          (process-put server 'clients (cons client (process-get server 'clients))))
   :filter
   (lambda (client chunk)
     (let ((request (concat (process-get client 'request) chunk)))
       (process-put client 'request request)
       (when (and (not (process-get client 'handled))
                  (string-match-p "\r\n\r\n" request))
         (process-put client 'handled t)
         (funcall handler client (cadr (split-string (car (split-string request "\r\n"))))))))))

(defun shepherd-tests--image-reply (client status bytes)
  "Send STATUS and binary BYTES, then close CLIENT."
  (process-send-string
   client (concat (format "HTTP/1.1 %d %s\r\nContent-Type: image/png\r\nContent-Length: %d\r\nConnection: close\r\n\r\n"
                          status (if (= status 200) "OK" "Not Found")
                          (string-bytes bytes))
                  bytes))
  (delete-process client))

(defun shepherd-tests--stop-image-server (server)
  "Close SERVER and every accepted connection."
  (dolist (client (process-get server 'clients))
    (when (process-live-p client) (delete-process client)))
  (delete-process server))

(defun shepherd-tests--await-image (predicate)
  "Drive real network callbacks until PREDICATE holds, bounded to three seconds."
  (let ((deadline (+ (float-time) 3)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (should (funcall predicate))))

(ert-deftest shepherd-remote-image-error-control-retries ()
  "A real HTTP error leaves an actionable control on the same cached image."
  (let* ((bytes (base64-decode-string shepherd-tests--png))
         (requests 0)
         (server (shepherd-tests--image-server
                  (lambda (client _path)
                    (cl-incf requests)
                    (shepherd-tests--image-reply client (if (= requests 1) 404 200)
                                                  (if (= requests 1) "" bytes)))))
         (url-proxy-services nil))
    (unwind-protect
        (with-temp-buffer
          (shepherd-mode)
          (let* ((image (shepherd-image--create
                         :uri (format "http://127.0.0.1:%d/image.png"
                                      (process-contact server :service))))
                 (block (shepherd-block--create :kind 'image :extra image :text-cache "Image"))
                 (session (shepherd-session--create :cwd temporary-file-directory :buffer (current-buffer)
                                                    :blocks (list block))))
            (setq-local shepherd--session session)
            (shepherd-transcript-render session)
            (button-activate (button-at (shepherd--view-body-start block)))
            (shepherd-tests--await-image (lambda () (eq (shepherd-image-state image) 'error)))
            (should (= requests 1))
            (let ((retry (button-at (shepherd--view-body-start block))))
              (should retry)
              (button-activate retry))
            (shepherd-tests--await-image (lambda () (eq (shepherd-image-state image) 'ready)))
            (should (= requests 2))
            (should (equal (shepherd-image-data image) bytes))
            (should-not (shepherd-image-error image))))
      (shepherd-tests--stop-image-server server))))

(ert-deftest shepherd-remote-image-loading-is-single-flight ()
  "Two activations share one real HTTP request; the response buffer is released."
  (let* ((bytes (base64-decode-string shepherd-tests--png))
         (requests 0)
         client response
         (server (shepherd-tests--image-server
                  (lambda (connection _path)
                    (cl-incf requests)
                    (setq client connection))))
         (url-proxy-services nil))
    (unwind-protect
        (with-temp-buffer
          (shepherd-mode)
          (let* ((image (shepherd-image--create
                         :uri (format "http://127.0.0.1:%d/image.png"
                                      (process-contact server :service))))
                 (block (shepherd-block--create :kind 'image :extra image :text-cache "Image"))
                 (session (shepherd-session--create :cwd temporary-file-directory :buffer (current-buffer)
                                                    :blocks (list block))))
            (setq-local shepherd--session session)
            (shepherd-transcript-render session)
            (button-activate (button-at (shepherd--view-body-start block)))
            (setq response (car (shepherd-image-request image)))
            (shepherd-tests--await-image (lambda () client))
            (shepherd-image--load image session block)
            (accept-process-output nil 0.02)
            (should (= requests 1))
            (shepherd-tests--image-reply client 200 bytes)
            (shepherd-tests--await-image (lambda () (eq (shepherd-image-state image) 'ready)))
            (should (equal (shepherd-image-data image) bytes))
            (should-not (buffer-live-p response))
            (should-not (shepherd-image-request image))))
      (shepherd-tests--stop-image-server server))))

(ert-deftest shepherd-remote-image-timeout-releases-request-and-allows-retry ()
  "A server that never replies times out, closes the socket, and can be retried."
  (let* ((bytes (base64-decode-string shepherd-tests--png))
         (requests 0)
         stalled
         (server (shepherd-tests--image-server
                  (lambda (client _path)
                    (cl-incf requests)
                    (if (= requests 1) (setq stalled client)
                      (shepherd-tests--image-reply client 200 bytes)))))
         (url-proxy-services nil)
         (shepherd-image-request-timeout 1))
    (unwind-protect
        (with-temp-buffer
          (shepherd-mode)
          (let* ((image (shepherd-image--create
                         :uri (format "http://127.0.0.1:%d/image.png"
                                      (process-contact server :service))))
                 (block (shepherd-block--create :kind 'image :extra image :text-cache "Image"))
                 (session (shepherd-session--create :cwd temporary-file-directory :buffer (current-buffer)
                                                    :blocks (list block))))
            (setq-local shepherd--session session)
            (shepherd-transcript-render session)
            (button-activate (button-at (shepherd--view-body-start block)))
            (shepherd-tests--await-image (lambda () (eq (shepherd-image-state image) 'error)))
            (shepherd-tests--await-image (lambda () (not (process-live-p stalled))))
            (should (= requests 1))
            (should-not (shepherd-image-request image))
            (let ((retry (button-at (shepherd--view-body-start block))))
              (should retry)
              (button-activate retry))
            (shepherd-tests--await-image (lambda () (eq (shepherd-image-state image) 'ready)))
            (should (= requests 2))
            (should (equal (shepherd-image-data image) bytes))))
      (shepherd-tests--stop-image-server server))))

(ert-deftest shepherd-remote-image-timeout-closes-redirected-connection ()
  "Redirect ancestor GC must not leave the final stalled socket downloading."
  (let* (paths stalled
         (server (shepherd-tests--image-server
                  (lambda (client path)
                    (push path paths)
                    (if (equal path "/stalled")
                        (setq stalled client)
                      (process-send-string
                       client (format "HTTP/1.1 302 Found\r\nLocation: %s\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
                                      (if (equal path "/start") "/middle" "/stalled")))
                      (delete-process client)))))
         (url-proxy-services nil)
         (shepherd-image-request-timeout 1))
    (unwind-protect
        (with-temp-buffer
          (shepherd-mode)
          (let* ((image (shepherd-image--create
                         :uri (format "http://127.0.0.1:%d/start"
                                      (process-contact server :service))))
                 (block (shepherd-block--create :kind 'image :extra image :text-cache "Image"))
                 (session (shepherd-session--create :cwd temporary-file-directory :buffer (current-buffer)
                                                    :blocks (list block))))
            (setq-local shepherd--session session)
            (shepherd-transcript-render session)
            (button-activate (button-at (shepherd--view-body-start block)))
            (shepherd-tests--await-image (lambda () (eq (shepherd-image-state image) 'error)))
            (shepherd-tests--await-image (lambda () (not (process-live-p stalled))))
            (should (equal paths '("/stalled" "/middle" "/start")))
            (should-not (shepherd-image-request image))
            (should (button-at (shepherd--view-body-start block)))))
      (shepherd-tests--stop-image-server server))))

;;; Tool/file buttons exercise real navigation and reported snapshot content.

(defun shepherd-tests--reported-edit (session id title path old new &optional text)
  "Feed one completed edit to SESSION and return its transcript block."
  (shepherd--apply-update
   session `((sessionUpdate . "tool_call") (toolCallId . ,id)
             (title . ,title) (kind . "edit") (status . "pending")))
  (shepherd--apply-update
   session `((sessionUpdate . "tool_call_update") (toolCallId . ,id)
             (status . "completed")
             (content . ,(vconcat
                          (list `((type . "diff") (path . ,path)
                                  (oldText . ,old) (newText . ,new)))
                          (when text
                            (list `((type . "content")
                                    (content . ((type . "text") (text . ,text))))))))))
  (shepherd--tool-block session id))

(defun shepherd-tests--displayed-diff (removed added)
  "Return a displayed diff containing the REMOVED and ADDED fixture lines."
  (or (cl-loop for window in (window-list)
               for buffer = (window-buffer window)
               when (with-current-buffer buffer
                      (and (derived-mode-p 'diff-mode)
                           (save-excursion
                             (goto-char (point-min))
                             (and (re-search-forward (concat "^-" (regexp-quote removed) "$") nil t)
                                  (re-search-forward (concat "^\\+" (regexp-quote added) "$") nil t)))))
               return buffer)
      (ert-fail "Expected reported edit was not displayed in diff-mode")))

(defun shepherd-tests--cleanup-tool-view (session directory)
  "Dispose of SESSION and the file/diff buffers owned by its fixture."
  (dolist (buffer (buffer-list))
    (when (or (eq buffer (shepherd-session-buffer session))
              (eq buffer (shepherd-session-activity-buffer session))
              (with-current-buffer buffer
                (or (and (derived-mode-p 'diff-mode) (equal default-directory directory))
                    (and buffer-file-name (string-prefix-p directory buffer-file-name)))))
      (kill-buffer buffer)))
  (delete-directory directory t))

(ert-deftest shepherd-diff-no-reuse-preserves-first-same-path-snapshot ()
  "Opening the next snapshot with reuse disabled cannot overwrite the first view."
  (let* ((directory (file-name-as-directory (make-temp-file "shepherd-diff-no-reuse" t)))
         (session (shepherd-session--create :cwd directory :status 'idle))
         (shepherd-diff-reuse-buffer nil))
    (unwind-protect
        (save-window-excursion
          (shepherd-transcript-open session)
          (shepherd--start-prompt-block session "Inspect snapshots")
          (shepherd-tests--reported-edit session "first" "First independent snapshot" "same.el"
                                         "first removed\n" "first added\n")
          (shepherd-tests--reported-edit session "second" "Second independent snapshot" "same.el"
                                         "second removed\n" "second added\n")
          (let ((view (shepherd-activity-open session (shepherd-session-turn-prompt session))))
            (with-current-buffer view
              (goto-char (point-min))
              (search-forward "First independent snapshot")
              (button-activate (button-at (match-beginning 0))))
            (let ((first (shepherd-tests--displayed-diff "first removed" "first added")))
              (with-current-buffer view
                (goto-char (point-min))
                (search-forward "Second independent snapshot")
                (button-activate (button-at (match-beginning 0))))
              (shepherd-tests--displayed-diff "second removed" "second added")
              (should (buffer-live-p first))
              (with-current-buffer first
                (should (string-match-p "^-first removed$" (buffer-string)))
                (should (string-match-p "^\\+first added$" (buffer-string)))
                (should-not (string-match-p "second removed\\|second added" (buffer-string)))))))
      (shepherd-tests--cleanup-tool-view session directory))))

(ert-deftest shepherd-tool-headings-open-their-own-historical-snapshots ()
  "A newer edit to the same file must not replace an older row's diff."
  (let* ((directory (file-name-as-directory (make-temp-file "shepherd-tool-diffs" t)))
         (session (shepherd-session--create :cwd directory :status 'idle)))
    (unwind-protect
        (save-window-excursion
          (shepherd-transcript-open session)
          (shepherd--start-prompt-block session "Inspect historical edits")
          (shepherd-tests--reported-edit session "first" "First edit" "change.el"
                                         "original\n" "intermediate\n" "Changed the first value")
          (shepherd-tests--reported-edit session "second" "Second edit" "change.el"
                                         "intermediate\n" "final\n" "Changed the second value")
          ;; Status-only refresh must keep the first row's snapshots and buttons.
          (shepherd--apply-update session '((sessionUpdate . "tool_call_update")
                                           (toolCallId . "first") (status . "completed")))
          (let ((view (shepherd-activity-open session (shepherd-session-turn-prompt session))))
            (with-current-buffer view
              (goto-char (point-min))
              (search-forward "First edit")
              (goto-char (match-beginning 0))
              (command-execute (key-binding (kbd "RET"))))
            (let ((diff (shepherd-tests--displayed-diff "original" "intermediate")))
              (with-current-buffer diff
                (should-not (string-match-p "^\\+final$" (buffer-string)))))
            (with-current-buffer view
              (goto-char (point-min))
              (search-forward "Second edit")
              (goto-char (match-beginning 0))
              (command-execute (key-binding (kbd "C-c RET"))))
            (shepherd-tests--displayed-diff "intermediate" "final")))
      (shepherd-tests--cleanup-tool-view session directory))))

(ert-deftest shepherd-tool-filenames-open-literal-paths-without-diffs ()
  "Late file locations support header/body links, without inventing write diffs."
  (let* ((directory (file-name-as-directory (make-temp-file "shepherd-tool-files" t)))
         (relative "part #100%.el")
         (file (expand-file-name relative directory))
         (text (concat "[" relative "#ABCD]\nwritten"))
         (session (shepherd-session--create :cwd directory :status 'idle)))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file (insert "(message \"literal filename\")\n"))
          (shepherd-transcript-open session)
          (shepherd--start-prompt-block session "Inspect reported filenames")
          (shepherd--apply-update session `((sessionUpdate . "tool_call") (toolCallId . "write")
                                           (kind . "edit") (title . ,(concat "Writing " relative))))
          (shepherd--apply-update
           session `((sessionUpdate . "tool_call_update") (toolCallId . "write")
                     (status . "completed")
                     (content . [((type . "content")
                                  (content . ((type . "text") (text . ,text))))])))
          (shepherd--apply-update
           session `((sessionUpdate . "tool_call_update") (toolCallId . "write")
                     (locations . [((path . ,relative))])))
          (let ((view (shepherd-activity-open session (shepherd-session-turn-prompt session)))
                (block (shepherd--tool-block session "write")))
            (with-current-buffer view
              (goto-char (point-min))
              (search-forward "Writing ")
              (should-not (button-at (- (point) (length "Writing "))))
              (command-execute (key-binding (kbd "RET"))))
            (set-buffer (window-buffer (selected-window)))
            (should (equal (buffer-file-name) file))
            (should (equal (buffer-string) "(message \"literal filename\")\n"))
            (switch-to-buffer view)
            (shepherd--set-folded session block t)
            (goto-char (shepherd--view-start block))
            (command-execute (key-binding (kbd "TAB")))
            (goto-char (shepherd--view-body-start block))
            (should-not (invisible-p (point)))
            (should (equal (filter-buffer-substring (point) (shepherd--view-end block))
                           (concat text "\n")))
            (search-forward relative)
            (goto-char (match-beginning 0))
            (command-execute (key-binding (kbd "C-c RET")))
            (should (equal (buffer-file-name) file))
            (should (equal (buffer-string) "(message \"literal filename\")\n"))))
      (shepherd-tests--cleanup-tool-view session directory))))

(ert-deftest shepherd-tool-diff-file-headers-open-the-reported-file ()
  "Relative diff labels preserve spaces, hashes and percent signs on navigation."
  (let* ((directory (file-name-as-directory (make-temp-file "shepherd-diff-files" t)))
         (relative "change #100%.el")
         (file (expand-file-name relative directory))
         (session (shepherd-session--create :cwd directory :status 'idle)))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file (insert "current disk value\n"))
          (shepherd-transcript-open session)
          (shepherd--start-prompt-block session "Inspect reported file headers")
          (shepherd-tests--reported-edit session "edit" "Changing a value" relative
                                         "reported old\n" "reported new\n")
          (shepherd-activity-open session (shepherd-session-turn-prompt session))
          (goto-char (point-min))
          (search-forward "Changing a value")
          (button-activate (button-at (match-beginning 0)))
          (let ((diff (shepherd-tests--displayed-diff "reported old" "reported new")))
            (with-current-buffer diff
              (goto-char (point-min))
              (re-search-forward (concat "^" (regexp-quote "+++ ")))
              (search-forward relative)
              (button-activate (button-at (match-beginning 0)))))
          (set-buffer (window-buffer (selected-window)))
          (should (equal (buffer-file-name) file))
          (should (equal (buffer-string) "current disk value\n")))
      (shepherd-tests--cleanup-tool-view session directory))))

(ert-deftest shepherd-tool-multiple-diffs-and-ambiguous-filenames-select-the-right-file ()
  "Multi-file calls and shared basenames must navigate the selected target."
  (let* ((directory (file-name-as-directory (make-temp-file "shepherd-ambiguous-files" t)))
         (left "left/shared.el")
         (right "right/shared.el")
         (right-file (expand-file-name right directory))
         (session (shepherd-session--create :cwd directory :status 'idle)))
    (unwind-protect
        (save-window-excursion
          (dolist (path (list left right))
            (make-directory (file-name-directory (expand-file-name path directory)) t)
            (with-temp-file (expand-file-name path directory)
              (insert (if (equal path right) "right disk\n" "left disk\n"))))
          (shepherd-transcript-open session)
          (shepherd--start-prompt-block session "Inspect multi-file changes")
          (shepherd--apply-update session '((sessionUpdate . "tool_call") (toolCallId . "multi")
                                           (title . "Changing two files") (kind . "edit")))
          (shepherd--apply-update
           session `((sessionUpdate . "tool_call_update") (toolCallId . "multi")
                     (status . "completed")
                     (content . [((type . "diff") (path . ,left)
                                  (oldText . "left old\n") (newText . "left new\n"))
                                 ((type . "diff") (path . ,right)
                                  (oldText . "right old\n") (newText . "right new\n"))
                                 ((type . "content")
                                  (content . ((type . "text") (text . "shared.el"))))])))
          (shepherd-activity-open session (shepherd-session-turn-prompt session))
          ;; Supply a user selection, then inspect real diff/file navigation.
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt choices &rest _)
                       (cond ((test-completion right-file choices) right-file)
                             ((test-completion right choices) right)
                             (t (ert-fail "The requested file was not offered"))))))
            (goto-char (point-min))
            (search-forward "Changing two files")
            (button-activate (button-at (match-beginning 0)))
            (shepherd-tests--displayed-diff "right old" "right new")
            (with-current-buffer (shepherd-session-activity-buffer session)
              (goto-char (shepherd--view-body-start (shepherd--tool-block session "multi")))
              (search-forward "shared.el")
              (button-activate (button-at (match-beginning 0))))
            (set-buffer (window-buffer (selected-window)))
            (should (equal (buffer-file-name) right-file))
            (should (equal (buffer-string) "right disk\n"))))
      (shepherd-tests--cleanup-tool-view session directory))))

(ert-deftest shepherd-reported-filenames-do-not-link-unrelated-paths-or-urls ()
  "A reported basename must not steal a longer name, foreign path or URL."
  (with-temp-buffer
    (insert "known.el unknown-known.el /other/known.el https://example.test/known.el [known.el#ABCD]")
    (shepherd-link-files (point-min) (point-max) '("known.el") temporary-file-directory)
    (goto-char (point-min))
    (should (button-at (point)))
    (dolist (text '("unknown-known.el" "/other/known.el" "https://example.test/known.el"))
      (search-forward text)
      (should-not (button-at (1- (point)))))
    (search-forward "[known.el")
    (should (button-at (1- (point))))))

;;; Editor access through the real child process and a private Emacs socket.

(defmacro shepherd-tests--with-editor-probe (&rest body)
  "Run BODY with a fake omp executable and isolated real server state."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (and (featurep 'make-network-process '(:family local))
                       (file-executable-p "/bin/sh")
                       (or (executable-find "emacsclient")
                           (file-executable-p (expand-file-name "emacsclient" invocation-directory))
                           (file-executable-p (expand-file-name "bin/emacsclient" invocation-directory)))))
     ;; Keep the socket path below the platform's Unix socket length limit.
     (let* ((default-directory (file-name-as-directory (make-temp-file "/tmp/shepherd-ed-" t)))
            (server-socket-dir (expand-file-name "socket" default-directory))
            (server-name "editor's socket")
            (server-use-tcp nil)
            (server-process nil)
            (server-clients nil)
            (server-mode nil)
            (server-log nil)
            (new-server-buffer (not (get-buffer server-buffer)))
            (global-minor-modes (copy-sequence global-minor-modes))
            (kill-emacs-hook (copy-sequence kill-emacs-hook))
            (kill-emacs-query-functions (copy-sequence kill-emacs-query-functions))
            (delete-frame-functions (copy-sequence delete-frame-functions))
            (suspend-tty-functions (copy-sequence suspend-tty-functions))
            (process-environment (copy-sequence process-environment))
            (shepherd-executable (expand-file-name "fake-omp" default-directory))
            (shepherd-emacs-access t)
            (shepherd-extra-arguments nil))
       (unwind-protect
           (progn
             (dolist (name '("SHEPHERD_EMACSCLIENT" "SHEPHERD_EMACS_SOCKET"
                             "SHEPHERD_EMACS_EVAL" "SHEPHERD_EMACS_PID"
                             "SHEPHERD_TEST_FORM" "SHEPHERD_TEST_PID_OVERRIDE"
                             "ALTERNATE_EDITOR" "EMACS_SERVER_FILE"))
               (setenv name nil))
             (with-temp-file shepherd-executable
               (insert "#!/bin/sh\nset -e\n"
                       "printf '%s\\n' \"${SHEPHERD_EMACSCLIENT-unset}\" "
                       "\"${SHEPHERD_EMACS_SOCKET-unset}\" \"${SHEPHERD_EMACS_EVAL-unset}\" "
                       "\"${SHEPHERD_EMACS_PID-unset}\" > probe\n"
                       "if [ -n \"$SHEPHERD_TEST_FORM\" ]; then\n"
                       "  if [ -n \"$SHEPHERD_TEST_PID_OVERRIDE\" ]; then\n"
                       "    export SHEPHERD_EMACS_PID=\"$SHEPHERD_TEST_PID_OVERRIDE\"\n"
                       "  fi\n"
                       "  exec \"$SHEPHERD_EMACS_EVAL\" \"$SHEPHERD_TEST_FORM\" >> probe\n"
                       "fi\n"))
             (set-file-modes shepherd-executable #o700)
             ,@body)
         (unwind-protect
             (when server-process (server-start t t))
           (when-let* ((new-server-buffer) (buffer (get-buffer server-buffer)))
             (kill-buffer buffer))
           (delete-directory default-directory t))))))

(defun shepherd-tests--editor-probe (&optional reject)
  "Return the spawned command and the probe's environment and eval output.
Expect a nonzero exit if REJECT is non-nil."
  (let ((session (shepherd-session--create :cwd default-directory :approval 'yolo))
        process)
    (unwind-protect
        (progn
          (setq process (shepherd--spawn-process session))
          ;; The child is waiting for this very Emacs, so drive all processes.
          (let ((deadline (+ (float-time) 3)))
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output nil 0.01)))
          (should (eq (process-status process) 'exit))
          (if reject
              (should-not (zerop (process-exit-status process)))
            (should (equal (list (process-exit-status process) (shepherd-session-stderr session))
                           '(0 ""))))
          (cons (process-command process)
                (with-temp-buffer
                  (insert-file-contents "probe")
                  (split-string (string-trim-right (buffer-string) "\n") "\n"))))
      (when (and process (process-live-p process)) (delete-process process))
      (when (buffer-live-p (shepherd-session-proc-buffer session))
        (kill-buffer (shepherd-session-proc-buffer session))))))

(ert-deftest shepherd-custom-agent-keeps-its-command-across-turns-and-restarts ()
  "Drive an independent stdio ACP peer without any omp configuration."
  (shepherd-tests--with-names-file
    (let* ((argument "one literal argument; $(exit 1)")
           (peer '(let ((tag (pop command-line-args-left)))
                    (while t
                      (let* ((request (json-parse-string (read-from-minibuffer "") :object-type 'alist))
                             (method (alist-get 'method request))
                             (result
                              (pcase method
                                ("initialize" '((protocolVersion . 1)
                                                (agentCapabilities . ((sessionCapabilities . ((resume . ())))))))
                                ("session/new" '((sessionId . "s")))
                                ("session/resume"
                                 (unless (equal "s" (alist-get 'sessionId (alist-get 'params request)))
                                   (error "Resumed the wrong session"))
                                 (setq tag (concat "resumed: " tag))
                                 (make-hash-table))
                                ("session/prompt"
                                 (princ (json-serialize
                                         `((jsonrpc . "2.0") (method . "session/update")
                                           (params . ((sessionId . "s")
                                                      (update . ((sessionUpdate . "agent_message_chunk")
                                                                 (content . ((type . "text") (text . ,tag))))))))))
                                 (terpri)
                                 '((stopReason . "end_turn")))
                                (_ (error "Unexpected method %s" method)))))
                        (princ (json-serialize `((jsonrpc . "2.0") (id . ,(alist-get 'id request))
                                                 (result . ,result))))
                        (terpri)))))
           (shepherd-agent-command
            (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                  "--eval" (prin1-to-string peer) (copy-sequence argument)))
           (shepherd-extra-arguments '("--omp-only"))
           (shepherd--sessions nil)
           (shepherd-generate-titles t)
           session)
      (cl-labels ((settle ()
                    (let ((deadline (+ (float-time) 3))
                          (proc (shepherd-session-process session)))
                      (while (and (< (float-time) deadline)
                                  (memq (shepherd-session-status session) '(starting busy)))
                        (accept-process-output proc 0.02))
                      (should (eq (shepherd-session-status session) 'idle)))))
        (unwind-protect
            (cl-letf (((symbol-function 'shepherd--emacs-environment)
                       (lambda () (ert-fail "Custom agent requested the omp extension")))
                      ((symbol-function 'shepherd-executable)
                       (lambda () (ert-fail "Custom agent tried to launch omp"))))
              (setq session (shepherd-start directory))
              (should (equal (process-command (shepherd-session-process session)) shepherd-agent-command))
              ;; Even an in-place customization edit must not retarget the live session.
              (aset (car (last shepherd-agent-command)) 0 ?X)
              (let ((shepherd-agent-command '("not-the-running-agent")))
                (shepherd-send-prompt session "First prompt")
                (settle)
                (should (equal (shepherd-session-id session) "s"))
                (should (equal (shepherd-block-text (car (shepherd-session-blocks session))) argument))
                (shepherd-restart session nil)
                (settle)
                (shepherd-send-prompt session "Second prompt")
                (settle)
                (should (equal (shepherd-block-text (car (shepherd-session-blocks session)))
                               (concat "resumed: " argument)))))
          (when session (shepherd-stop session)))))))

(ert-deftest shepherd-custom-agent-displays-reported-currency-without-the-omp-store ()
  (let ((session (shepherd-session--create :agent-command '("other-agent"))))
    (cl-letf (((symbol-function 'shepherd-costs--sessions-root)
               (lambda () (ert-fail "Custom agent consulted the omp store"))))
      (shepherd--apply-update session '((sessionUpdate . "usage_update")
                                        (used . 42) (cost . ((amount . 1.25) (currency . "CAD")))))
      (should (equal (shepherd-costs-label session) "1.25 CAD")))))

(ert-deftest shepherd-editor-access-reaches-the-originating-emacs-and-reuses-it ()
  (shepherd-tests--with-editor-probe
    (with-temp-buffer
      (setenv "SHEPHERD_TEST_FORM"
              (prin1-to-string `(with-current-buffer ,(buffer-name) (buffer-string))))
      (let* ((prompts '("--system-prompt" "Custom system prompt\nkept verbatim"
                        "--append-system-prompt" "An explicit appendix"))
             (shepherd-extra-arguments (copy-sequence prompts))
             (parent-environment (copy-sequence process-environment))
             listener)
        (dolist (contents '("First unsaved contents" "Edited since the first session"))
          (erase-buffer)
          (insert contents)
          (pcase-let* ((`(,command ,client ,socket ,evaluator ,pid ,result)
                        (shepherd-tests--editor-probe))
                       (extension-index (cl-position "--extension" command :test #'equal)))
            (should extension-index)
            (let ((extension (nth (1+ extension-index) command)))
              (should (file-name-absolute-p extension))
              (should (file-readable-p extension)))
            (should (equal (append (cl-subseq command 0 extension-index)
                                   (nthcdr (+ extension-index 2) command))
                           (append (list shepherd-executable "acp" "--approval-mode" "yolo")
                                   prompts)))
            (should (equal shepherd-extra-arguments prompts))
            (should (equal process-environment parent-environment))
            (should (file-name-absolute-p client))
            (should (file-name-absolute-p evaluator))
            (should (equal socket (expand-file-name server-name server-socket-dir)))
            (should (equal pid (number-to-string (emacs-pid))))
            (should (equal result (prin1-to-string contents)))
            (should (and server-process (process-live-p server-process)))
            (if listener (should (eq listener server-process))
              (setq listener server-process))))))))

(ert-deftest shepherd-editor-access-rejects-a-mismatched-server-pid ()
  (shepherd-tests--with-editor-probe
    (with-temp-buffer
      (insert "Unsaved contents")
      (setenv "SHEPHERD_TEST_FORM"
              (prin1-to-string `(with-current-buffer ,(buffer-name) (insert "Unexpected edit"))))
      ;; Run the real wrapper against a live server with the wrong expected owner.
      (setenv "SHEPHERD_TEST_PID_OVERRIDE" (number-to-string (1+ (emacs-pid))))
      (pcase-let ((`(,_ ,_ ,_ ,_ ,pid . ,_) (shepherd-tests--editor-probe t)))
        (should (equal pid (number-to-string (emacs-pid))))
        (should (equal (buffer-string) "Unsaved contents"))))))

(ert-deftest shepherd-editor-access-does-not-use-an-occupied-socket ()
  (shepherd-tests--with-editor-probe
    (make-directory server-socket-dir)
    (let* ((socket (expand-file-name server-name server-socket-dir))
           clients warnings
           (occupied (make-network-process
                      :name "shepherd-foreign-listener" :server t :family 'local
                      :service socket :noquery t :filter #'ignore :sentinel #'ignore
                      :log (lambda (_server client _message) (push client clients)))))
      (unwind-protect
          (let ((inode (file-attribute-inode-number (file-attributes socket))))
            (cl-letf (((symbol-function 'display-warning)
                       (lambda (type message &rest _)
                         (when (eq type 'shepherd) (push message warnings)))))
              (should (equal (shepherd-tests--editor-probe)
                             `((,shepherd-executable "acp" "--approval-mode" "yolo")
                               "unset" "unset" "unset" "unset"))))
            (should warnings)
            (should-not server-process)
            (should (process-live-p occupied))
            (should (equal (file-attribute-inode-number (file-attributes socket)) inode)))
        (delete-process occupied)
        (dolist (client clients) (delete-process client))))))

(ert-deftest shepherd-editor-access-disabled-modes-do-not-start-a-server ()
  (shepherd-tests--with-editor-probe
    (dolist (arguments '(nil ("--no-tools") ("--no-tools=true")
                         ("--no-extensions") ("--no-extensions=true")
                         ("--trusted-extension" "/unused/extension.js")
                         ("--trusted-extension=/unused/extension.js")))
      (ert-info ((format "Editor access disabled by %S" (or arguments 'shepherd-emacs-access)))
        (let ((shepherd-emacs-access (not (null arguments)))
              (shepherd-extra-arguments arguments))
          (should (equal (shepherd-tests--editor-probe)
                         `((,shepherd-executable "acp" "--approval-mode" "yolo"
                            ,@shepherd-extra-arguments) "unset" "unset" "unset" "unset")))
          (should-not server-process)
          (should-not (file-exists-p (expand-file-name server-name server-socket-dir))))))))

(ert-deftest shepherd-stderr-filter-retains-short-and-bounded-tails ()
  "The installed stderr filter keeps short chunks and the last 4000 characters."
  (let* ((shepherd-emacs-access nil)
         (session (shepherd-session--create :cwd temporary-file-directory
                                            :approval 'yolo))
         (make-process-function (symbol-function 'make-process))
         process stderr)
    (unwind-protect
        (cl-letf (((symbol-function 'shepherd-executable) (lambda () "/unused/omp"))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (setq stderr (plist-get args :stderr))
                     ;; The real process and installed filters are used; no omp
                     ;; or model is needed to exercise stderr retention.
                     (funcall make-process-function
                              :name "shepherd-stderr-test" :noquery t
                              :buffer (plist-get args :buffer)
                              :command (list (executable-find "cat"))
                              :stderr stderr))))
          (setq process (shepherd--spawn-process session))
          (let ((filter (process-filter stderr)))
            (dolist (chunks (list '("") '("warning\n")
                                 (list (make-string 3999 ?a))
                                 (list (make-string 4000 ?b))
                                 (list (make-string 4001 ?c))
                                 (list (make-string 3999 ?d) "XY")
                                 (list (make-string 7000 ?e) "tail")
                                 '("é" "短い警告")))
              (setf (shepherd-session-stderr session) "")
              (dolist (chunk chunks) (funcall filter stderr chunk))
              (let ((text (apply #'concat chunks)))
                (should (equal (shepherd-session-stderr session)
                               (substring text (max 0 (- (length text) 4000)))))))))
      (dolist (pipe (list process stderr))
        (when (and (processp pipe) (process-live-p pipe)) (delete-process pipe)))
      (when (buffer-live-p (shepherd-session-proc-buffer session))
        (kill-buffer (shepherd-session-proc-buffer session))))))

(defun shepherd-tests--deliver-question (session id params)
  "Deliver question ID with ACP PARAMS to SESSION and return its newest block."
  (shepherd--process-filter
   session (concat (json-serialize `((jsonrpc . "2.0") (id . ,id)
                                     (method . "elicitation/create") (params . ,params)))
                   "\n"))
  (car (shepherd-session-blocks session)))

(defun shepherd-tests--receive-question (session id &optional mode)
  "Deliver a scope question from omp to SESSION and return its newest block."
  (shepherd-tests--deliver-question
   session id `((sessionId . ,(shepherd-session-id session)) (mode . ,(or mode "form"))
                (message . "Fill in the form")
                (requestedSchema . ((type . "object") (required . ["scope"])
                                    (properties . ((scope (type . "string") (title . "Which scope?")
                                                          (oneOf . [((const . "current")
                                                                     (title . "This project"))])))))))))

(ert-deftest shepherd-question-from-background-to-reviewed-answer ()
  "Receiving a question leaves focus alone; only submitting replies to omp."
  (shepherd-tests--with-transcript session
    (let ((window (selected-window))
          (background (window-buffer))
          sent)
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session message) (push message sent) t)))
        (shepherd-send-prompt session "Help me choose")
        (let* ((prompt-id (alist-get 'id (pop sent)))
               ;; Agent and client request IDs have separate namespaces.
               (question (shepherd-tests--receive-question session prompt-id)))
          (should-not sent)
          (should (eq window (selected-window)))
          (should (eq background (window-buffer)))
          (should (equal (shepherd--state session) "needs input"))
          (shepherd-transcript-render session)
          (goto-char (point-min))
          (search-forward "Which scope?")
          (let ((heading (button-at (1- (point)))))
            (should heading)
            (should-not (button-get heading 'help-echo)))
          (should-not (string-search "C-g" (shepherd-tests--visible-text)))
          (search-forward "[RET to answer]")
          (should (eq (char-after) ?\n))
          (should (button-at (point)))
          (should-not (button-get (button-at (point)) 'help-echo))
          (let (selected reviewed)
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (prompt collection &rest _)
                         (should-not sent)
                         (if selected
                             (progn
                               (should (equal (sort (all-completions "" collection) #'string<)
                                              '("1. Which scope? — This project" "Submit answers")))
                               (should-not (string-search "This project" prompt))
                               (setq reviewed t) "Submit answers")
                           (should (test-completion "This project" collection))
                           (setq selected t) "This project"))))
              (button-activate (button-at (point))))
            (should reviewed))
          (should (equal sent `(((jsonrpc . "2.0") (id . ,prompt-id)
                                 (result . ((action . "accept") (content . ((scope . "current")))))))))
          (should (equal (shepherd--state session) "running"))
          (should (gethash prompt-id (shepherd-session-pending session)))
          (goto-char (point-min))
          (search-forward "Which scope?")
          (should-not (button-at (1- (point))))
          (should-error (shepherd-answer-question session question) :type 'user-error))))))

(defmacro shepherd-tests--with-question-alerts (session echoes sounds replies &rest body)
  "Run BODY with SESSION and capture its ECHOES, SOUNDS and ACP REPLIES."
  (declare (indent 4) (debug (symbolp symbolp symbolp symbolp body)))
  `(let ((waiting-hook shepherd-question-waiting-hook))
     (shepherd-tests--with-transcript ,session
       (let ((shepherd-question-waiting-hook waiting-hook)
             (shepherd-finish-sound (make-temp-file "shepherd-question-sound-" nil ".aiff"))
             ,echoes ,sounds ,replies)
         (unwind-protect
             (cl-letf (((symbol-function 'message)
                        (lambda (format-string &rest args)
                          (when format-string
                            (let ((text (apply #'format-message format-string args)))
                              (when (string-prefix-p "Shepherd: " text)
                                (push text ,echoes))
                              text))))
                       ((symbol-function 'shepherd--play-sound-file)
                        (lambda (file) (push file ,sounds) t))
                       ((symbol-function 'shepherd--send-raw)
                        (lambda (_session reply) (push reply ,replies) t)))
               ,@body)
           (delete-file shepherd-finish-sound))))))

(ert-deftest shepherd-question-alerts-only-on-entering-waiting ()
  "Notify once while any question is pending, without replacing the finish alert."
  (let ((finish-hook shepherd-turn-finished-hook))
    (shepherd-tests--with-question-alerts session echoes sounds sent
      (let ((shepherd-turn-finished-hook finish-hook)
            (waiting "Shepherd: Activity test is waiting for an answer"))
        (shepherd-send-prompt session "Choose a scope")
        (let* ((prompt (pop sent))
               (first (shepherd-tests--receive-question session 10)))
          (should (equal echoes (list waiting)))
          (should (equal sounds (list shepherd-finish-sound)))
          (setq echoes nil sounds nil)
          (let ((second (shepherd-tests--receive-question session 11)))
            (shepherd-transcript-render session)
            (cl-letf (((symbol-function 'shepherd-question-read)
                       (lambda (_fields) '((scope . "current")))))
              (shepherd-answer-question session first)
              ;; A new request is still part of the same wait if another remains.
              (let ((third (shepherd-tests--receive-question session 12)))
                (shepherd-answer-question session second)
                (shepherd-answer-question session third))))
          (should-not echoes)
          (should-not sounds)
          (let ((fourth (shepherd-tests--receive-question session 13)))
            (should (equal echoes (list waiting)))
            (should (equal sounds (list shepherd-finish-sound)))
            (shepherd-tests--reply session prompt '((result . ((stopReason . "end_turn")))))
            (should (eq (shepherd-block-status fourth) 'expired)))
          (should (equal echoes (list "Shepherd: Activity test finished" waiting)))
          (should (equal sounds (list shepherd-finish-sound shepherd-finish-sound)))
          (setq echoes nil sounds nil)
          (shepherd-tests--receive-question session 14)
          (should (equal echoes (list waiting)))
          (should (equal sounds (list shepherd-finish-sound))))))))

(ert-deftest shepherd-question-alert-skips-invalid-cancelling-and-focused ()
  (shepherd-tests--with-question-alerts session echoes sounds sent
    (shepherd-tests--receive-question session 10 "url")
    (should (= -32602 (alist-get 'code (alist-get 'error (pop sent)))))
    (setf (shepherd-session-cancelling session) t)
    (shepherd-tests--receive-question session 11)
    (should (equal (alist-get 'result (pop sent)) '((action . "cancel"))))
    (setf (shepherd-session-cancelling session) nil)
    (should-not (shepherd-session-questions session))
    (set-window-buffer (selected-window) (current-buffer))
    (cl-letf (((symbol-function 'frame-focus-state) (lambda (&optional _frame) t)))
      (let ((question (shepherd-tests--receive-question session 12)))
        (should (eq (shepherd-block-status question) 'pending))))
    (should-not sent)
    (should-not echoes)
    (should-not sounds)))

(ert-deftest shepherd-question-alert-keeps-echo-with-sound-disabled ()
  (shepherd-tests--with-question-alerts session echoes sounds sent
    (let ((shepherd-finish-sound nil))
      (shepherd-tests--receive-question session 10))
    (should (equal echoes '("Shepherd: Activity test is waiting for an answer")))
    (should-not sounds)
    (should-not sent)))

(ert-deftest shepherd-question-alert-error-leaves-request-answerable ()
  (shepherd-tests--with-transcript session
    (let* (notified sent
           (shepherd-question-waiting-hook
            (list (lambda (owner)
                    (setq notified owner)
                    (error "Alert failure")))))
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session reply) (push reply sent) t))
                ((symbol-function 'shepherd-question-read)
                 (lambda (_fields) '((scope . "current")))))
        (let ((question (shepherd-tests--receive-question session 10)))
          (should (eq notified session))
          (should-not sent)
          (shepherd-answer-question session question)
          (let ((reply (pop sent)))
            (should (equal (alist-get 'id reply) 10))
            (should (equal (alist-get 'result reply)
                           '((action . "accept") (content . ((scope . "current"))))))
            (should-not sent)))))))

(ert-deftest shepherd-question-alert-survives-reentrant-receive-and-decline ()
  "Keep the waiting alert when a view hook replaces the first pending form."
  (shepherd-tests--with-question-alerts session echoes sounds sent
    (let* (first second
           (shepherd-turn-hook
            (list (lambda (owner)
                    (unless first
                      (setq first (caar (shepherd-session-questions owner)))
                      (setq second (shepherd-tests--receive-question owner 11))
                      (shepherd-decline-question owner first))))))
      (shepherd-tests--receive-question session 10)
      (should (equal sent '(((jsonrpc . "2.0") (id . 10) (result . ((action . "decline")))))))
      (should (eq (shepherd-block-status second) 'pending))
      (should (equal echoes '("Shepherd: Activity test is waiting for an answer")))
      (should (equal sounds (list shepherd-finish-sound))))))

(ert-deftest shepherd-question-alert-skips-form-declined-by-prepended-hook ()
  (shepherd-tests--with-question-alerts session echoes sounds sent
    (let ((shepherd-question-waiting-hook
           (cons (lambda (owner)
                   (shepherd-decline-question owner (caar (shepherd-session-questions owner))))
                 shepherd-question-waiting-hook)))
      (shepherd-tests--receive-question session 10))
    (should (equal sent '(((jsonrpc . "2.0") (id . 10) (result . ((action . "decline")))))))
    (should-not echoes)
    (should-not sounds)))

(ert-deftest shepherd-question-alert-logs-missing-sound-without-showing-warnings ()
  (shepherd-tests--with-question-alerts session echoes sounds sent
    (let ((shepherd-finish-sound (concat shepherd-finish-sound "/missing.aiff"))
          (shepherd--sound-warned nil)
          (warning-minimum-level :warning)
          (warning-minimum-log-level :warning)
          (warning-suppress-types nil)
          (warning-suppress-log-types nil)
          (warning-fill-prefix nil)
          (log (generate-new-buffer "*Shepherd test warnings*"))
          (warn (symbol-function 'display-warning)))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'display-warning)
                       (lambda (type text &optional level _buffer-name)
                         ;; Batch warnings never try to show the log in a window.
                         (let ((noninteractive nil)
                               (after-init-time (or after-init-time (current-time))))
                           (funcall warn type text level (buffer-name log))))))
              (dolist (id '(10 11))
                (let ((question (shepherd-tests--receive-question session id)))
                  (should-not (get-buffer-window log t))
                  (shepherd-decline-question session question))))
            (with-current-buffer log
              (should (= 1 (how-many (regexp-quote (concat shepherd-finish-sound " does not exist."))
                                     (point-min) (point-max)))))
            (should (equal echoes (make-list 2 "Shepherd: Activity test is waiting for an answer")))
            (should-not sounds))
        (kill-buffer log)))))

(ert-deftest shepherd-question-previews-choices-and-submits-other-text ()
  "Show choices in the transcript and only ask for text when Other is selected."
  (dolist (selection '(listed-only other-only listed-and-other))
    (shepherd-tests--with-transcript session
      (let ((schema '((type . "object")
                      (properties .
                       ((q0 (type . "string") (title . "Scan depth")
                            (oneOf . [((const . "wire-depth-fast") (title . "Quick scan")
                                       (description . "Inspect changed files"))
                                      ((const . "wire-depth-full") (title . "Full scan"))]))
                        (q1 (type . "array") (title . "Report sections")
                            (items (type . "string")
                                   (anyOf . [((const . "wire-section-overview") (title . "Overview"))
                                             ((const . "wire-section-notes") (title . "Migration notes")
                                              (description . "Flag breaking changes"))])))
                        (q1__other (type . "string") (title . "Report sections — Other"))))))
            (private "  Private custom report details  ")
            (listed (not (eq selection 'other-only)))
            (other (not (eq selection 'listed-only)))
            answering read-other reviewed sent)
        (cl-labels ((check-preview ()
                      (let ((preview (shepherd-tests--visible-text))
                            (position 0)
                            (case-fold-search t))
                        ;; Ordered field headings and unique labels keep each
                        ;; choice under its own field rather than in a flat list.
                        (dolist (text '("Configure the scan" "Scan depth" "Quick scan"
                                        "Inspect changed files" "Full scan" "Report sections"
                                        "Overview" "Migration notes" "Flag breaking changes"
                                        "Other (type your own)"))
                          (let ((match (string-search text preview)))
                            (should (and match (<= position match)))
                            (setq position (+ match (length text)))
                            (should-not (string-search text preview position))))
                        (should-not (string-match-p (rx (or "wire-" "q1__other" "Skip this field"
                                                            "No selections" "Submit answers")) preview))
                        (should-not (string-search (string-trim private) (buffer-string))))))
          (cl-letf (((symbol-function 'shepherd--send-raw)
                     (lambda (_session reply) (push reply sent) t))
                    ((symbol-function 'completing-read)
                     (lambda (prompt choices &optional _predicate _required _initial _history default &rest _)
                       (should answering)
                       (should-not sent)
                       (cond ((string-prefix-p "Scan depth" prompt)
                              (if listed (should (car (all-completions "Quick scan" choices))) default))
                             ((test-completion "Submit answers" choices)
                              (should (eq read-other other))
                              (should (= (length (all-completions "" choices)) 3))
                              (let ((report (car (all-completions "2. Report sections — " choices))))
                                (should report)
                                (should (eq listed (and (string-search "Overview" report) t)))
                                (should (eq listed (and (string-search "Migration notes" report) t)))
                                (should (eq other (and (string-search (string-trim private) report) t))))
                              ;; Review must not leak an answer into the transcript.
                              (shepherd-transcript-render session)
                              (check-preview)
                              (should-not sent)
                              (setq reviewed t)
                              "Submit answers")
                             (t (ert-fail (format "Unexpected choice prompt: %s" prompt))))))
                    ((symbol-function 'completing-read-multiple)
                     (lambda (prompt choices &rest _)
                       (should answering)
                       (should-not sent)
                       (should (string-prefix-p "Report sections" prompt))
                       (should (test-completion "Other (type your own)" choices))
                       (append (when listed
                                 (list (should (car (all-completions "Overview" choices)))
                                       (should (car (all-completions "Migration notes" choices)))))
                               (when other '("Other (type your own)")))))
                    ((symbol-function 'read-string)
                     (lambda (prompt &rest _)
                       (should answering)
                       (should-not sent)
                       (should other)
                       (should-not read-other)
                       (should (string-prefix-p "Report sections — Other" prompt))
                       (setq read-other t)
                       private)))
            (shepherd-tests--deliver-question
             session 19 `((sessionId . ,(shepherd-session-id session)) (mode . "form")
                          (message . "Configure the scan") (requestedSchema . ,schema)))
            (check-preview)
            (should-not sent)
            (goto-char (point-min))
            (search-forward "Configure the scan")
            (setq answering t)
            (button-activate (button-at (1- (point))))
            (should reviewed)
            (let ((content (append (when listed
                                     '((q0 . "wire-depth-fast")
                                       (q1 . ["wire-section-overview" "wire-section-notes"])))
                                   (when other `((q1__other . ,private))))))
              (should (equal sent `(((jsonrpc . "2.0") (id . 19)
                                     (result . ((action . "accept")
                                                (content . ,content))))))))
            (shepherd-transcript-render session)
            (should-not (string-search (string-trim private) (buffer-string)))))))))

(ert-deftest shepherd-question-cancel-decline-and-unsupported-mode ()
  (shepherd-tests--with-transcript session
    (let (sent)
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session message) (push message sent) t))
                ((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil))))
        (shepherd-answer-question session (shepherd-tests--receive-question session 0))
        (should (equal sent '(((jsonrpc . "2.0") (id . 0) (result . ((action . "cancel")))))))
        (setq sent nil)
        (shepherd-tests--receive-question session "decline-id")
        (goto-char (point-max))
        (search-backward "Decline")
        (should (button-at (point)))
        (should-not (button-get (button-at (point)) 'help-echo))
        (button-activate (button-at (point)))
        (should (equal sent '(((jsonrpc . "2.0") (id . "decline-id") (result . ((action . "decline")))))))
        (setq sent nil)
        (shepherd-tests--receive-question session 7 "url")
        (should (equal (alist-get 'id (car sent)) 7))
        (should (= (alist-get 'code (alist-get 'error (car sent))) -32602))
        (should-not (shepherd-session-questions session))))))

(ert-deftest shepherd-question-ui-errors-release-peer-without-sharing-input ()
  (dolist (failure '(render read))
    (shepherd-tests--with-transcript session
      (let (sent block)
        (cl-letf (((symbol-function 'shepherd--send-raw)
                   (lambda (_session reply) (push reply sent) t)))
          (pcase failure
            ('render
             ;; Refreshing the failed row reaches the same broken renderer.
             (cl-letf (((symbol-function 'shepherd-view-refresh)
                        (lambda (&rest _) (error "Display failure"))))
               (setq block (shepherd-tests--receive-question session 9))))
            ('read
             (setq block (shepherd-tests--receive-question session 9))
             (cl-letf (((symbol-function 'completing-read)
                        (lambda (&rest _) (error "Private partial answer"))))
               (should-error (shepherd-answer-question session block)))))
          (should (eq (shepherd-block-status block) 'failed))
          (should-not (shepherd-session-questions session))
          (should-error (shepherd-answer-question session block) :type 'user-error)
          (should (= (length sent) 1))
          (should (equal (alist-get 'id (car sent)) 9))
          (should (= -32603 (alist-get 'code (alist-get 'error (car sent)))))
          (should-not (alist-get 'result (car sent)))
          (should-not (string-search "Private partial answer" (json-serialize (car sent)))))))))

(ert-deftest shepherd-question-unsupported-from-display-hook-is-internal-error ()
  "A valid question whose display hook fails gets one non-disclosing reply."
  (shepherd-tests--with-transcript session
    (let* ((private "Private display-hook detail")
           (shepherd-turn-hook (list (lambda (_session)
                                      (signal 'shepherd-question-unsupported (list private)))))
           sent)
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session reply) (push reply sent) t)))
        (shepherd-tests--receive-question session "display-error")
        (should-not (shepherd-session-questions session))
        (should (= (length sent) 1))
        (let* ((reply (car sent))
               (error-data (alist-get 'error reply)))
          (should (equal (alist-get 'id reply) "display-error"))
          (should (= -32603 (alist-get 'code error-data)))
          (should-not (assq 'result reply))
          (should-not (string-search private (json-serialize reply)))
          (should-not (string-search private (buffer-string))))))))

(ert-deftest shepherd-question-plan-approval-enum-preserves-both-decisions ()
  (dolist (choice '("Approve and execute" "Refine plan"))
    (shepherd-tests--with-transcript session
      (let (reply)
        (cl-letf (((symbol-function 'shepherd--send-raw) (lambda (_session msg) (setq reply msg)))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt table &optional _pred _required _initial _hist default &rest _)
                     (if (test-completion choice table) choice default))))
          (shepherd--handle-line
           session (concat "{\"method\":\"elicitation/create\",\"id\":4,\"params\":{\"mode\":\"form\","
                           "\"sessionId\":\"activity-test\",\"message\":\"Approve plan and start implementation?\","
                           "\"requestedSchema\":{\"type\":\"object\",\"required\":[\"value\"],\"properties\":{"
                           "\"value\":{\"type\":\"string\",\"enum\":[\"Approve and execute\",\"Refine plan\"]}}}}}"))
          (shepherd-answer-question session (car (shepherd-session-blocks session)))
          (should (equal (alist-get 'result reply) `((action . "accept") (content . ((value . ,choice)))))))))))

(ert-deftest shepherd-question-request-scope-and-invalid-schema ()
  "A handshake question expires with that request; malformed fields never enter the view."
  (shepherd-tests--with-transcript session
    (let (sent)
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session message) (push message sent) t)))
        (puthash 1 (cons "initialize" #'ignore) (shepherd-session-pending session))
        (cl-labels ((deliver (schema)
                      (shepherd--handle-line session (concat "{\"method\":\"elicitation/create\",\"id\":9,\"params\":{"
                                                            "\"mode\":\"form\",\"requestId\":1,\"message\":\"Fill in the form\","
                                                            "\"requestedSchema\":{\"type\":\"object\",\"properties\":" schema "}}}"))))
          (dolist (invalid '("{\"x\":true}" "false"))
            (deliver invalid)
            (should-not (shepherd-session-blocks session))
            (should (= -32602 (alist-get 'code (alist-get 'error (pop sent))))))
          (shepherd--handle-line session "{\"method\":\"elicitation/create\",\"id\":9,\"params\":null}")
          (should (= -32602 (alist-get 'code (alist-get 'error (pop sent)))))
          (deliver "{\"x\":{\"type\":\"boolean\",\"default\":null}}")
          (let ((block (car (shepherd-session-blocks session))))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt _choices &optional _predicate _required _initial _history default &rest _)
                         default)))
              (shepherd-answer-question session block))
            (should (equal (alist-get 'result (pop sent)) '((action . "accept") (content)))))
          (deliver "{}")
          (shepherd--handle-response session 1 nil)
          (should (equal (alist-get 'result (pop sent)) '((action . "cancel"))))
          (should-not (shepherd-session-questions session))
          (deliver "{}")
          (should (= -32602 (alist-get 'code (alist-get 'error (pop sent))))))))))

(ert-deftest shepherd-question-expiry-render-error-does-not-block-request-completion ()
  "Retire all questions for a completed request even if the first repaint fails."
  (shepherd-tests--with-transcript session
    (let ((render (symbol-function 'shepherd--render-block))
          callback-messages render-failed sent)
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session reply) (push reply sent) t)))
        (puthash 1 (cons "initialize" (lambda (message) (push message callback-messages)))
                 (shepherd-session-pending session))
        (let ((params '((mode . "form") (requestId . 1) (message . "Provide details")
                        (requestedSchema . ((type . "object") (properties))))))
          (shepherd-tests--deliver-question session 10 params)
          (shepherd-tests--deliver-question session 11 params))
        (let ((unrelated (shepherd-tests--receive-question session 12))
              (response '((result . ((protocolVersion . 1))))))
          (should-not sent)
          (cl-letf (((symbol-function 'shepherd--render-block)
                     (lambda (owner block &optional buffer)
                       (when (and (not render-failed) (eq (shepherd-block-status block) 'expired))
                         (setq render-failed t)
                         (error "Cannot paint the first expired question"))
                       (funcall render owner block buffer))))
            (shepherd-tests--reply session '((id . 1)) response))
          (should render-failed)
          (should (equal callback-messages (list (append '((jsonrpc . "2.0") (id . 1)) response))))
          (should (equal (mapcar #'car (shepherd-session-questions session)) (list unrelated)))
          (should (equal (sort sent (lambda (a b) (< (alist-get 'id a) (alist-get 'id b))))
                         '(((jsonrpc . "2.0") (id . 10) (result . ((action . "cancel"))))
                           ((jsonrpc . "2.0") (id . 11) (result . ((action . "cancel"))))))))))))

(ert-deftest shepherd-question-expiry-during-entry-never-sends-late-answers ()
  "Tool timeout, turn completion and process shutdown invalidate an open reader."
  (dolist (event '(tool-timeout end-turn stop))
    (shepherd-tests--with-transcript session
      (let (sent prompt-id)
        (cl-letf (((symbol-function 'shepherd--send-raw)
                   (lambda (_session message) (push message sent) t)))
          (shepherd-send-prompt session "Choose")
          (setq prompt-id (alist-get 'id (pop sent)))
          (shepherd--apply-update session '((sessionUpdate . "tool_call") (name . "ask") (toolCallId . "call")))
          (when (eq event 'tool-timeout) (shepherd-send-prompt session "Queue this for later"))
          (let ((question (shepherd-tests--receive-question session 9)))
            (cl-letf (((symbol-function 'shepherd-question-read)
                       (lambda (_schema)
                         (pcase event
                           ('tool-timeout (shepherd--apply-update session '((sessionUpdate . "tool_call_update")
                                                                            (toolCallId . "call") (status . "completed"))))
                           ('end-turn (shepherd--handle-response session prompt-id '((result . ((stopReason . "end_turn"))))))
                           ('stop (shepherd-stop session)))
                         '((scope . "current")))))
              (should-error (shepherd-answer-question session question) :type 'user-error))
            (should (eq (shepherd-block-status question) 'expired))
            (should (equal sent (unless (eq event 'stop)
                                  '(((jsonrpc . "2.0") (id . 9) (result . ((action . "cancel"))))))))))))))

(ert-deftest shepherd-question-custom-agent-keeps-unlinked-fields-independent ()
  "An unrelated ask completion leaves both fields of the custom form answerable."
  (shepherd-tests--with-transcript session
    (let ((shepherd-agent-command nil)
          (params `((sessionId . ,(shepherd-session-id session)) (mode . "form")
                    (message . "Choose a direction and add a note")
                    (requestedSchema . ((type . "object")
                                        (properties . ((direction (type . "string") (title . "Direction")
                                                                  (enum . ["North" "South"]))
                                                       (direction__other (type . "string")
                                                                         (title . "Direction — Other"))))))))
          sent)
      ;; An explicit command remains custom even if it launches omp and the
      ;; current global setting would start a built-in session.
      (setf (shepherd-session-agent-command session) '("omp" "acp"))
      (cl-letf (((symbol-function 'shepherd--send-raw)
                 (lambda (_session message) (push message sent) t))
                ((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (if (test-completion "Submit answers" choices) "Submit answers"
                     (should (test-completion "North" choices))
                     "North")))
                ((symbol-function 'read-string)
                 (lambda (prompt &rest _)
                   (should (string-prefix-p "Direction — Other" prompt))
                   "Use the back door")))
        (shepherd-send-prompt session "Choose")
        (setq sent nil)
        (shepherd--apply-update session '((sessionUpdate . "tool_call") (name . "ask") (toolCallId . "call")))
        (let ((unlinked (shepherd-tests--deliver-question session 9 params)))
          (shepherd-tests--deliver-question session 10 (cons '(toolCallId . "call") params))
          (shepherd--apply-update session '((sessionUpdate . "tool_call_update") (toolCallId . "call")
                                            (status . "completed")))
          (should (equal sent '(((jsonrpc . "2.0") (id . 10) (result . ((action . "cancel")))))))
          (shepherd-answer-question session unlinked)
          (should (equal (car sent)
                         '((jsonrpc . "2.0") (id . 9)
                           (result . ((action . "accept")
                                      (content . ((direction . "North")
                                                  (direction__other . "Use the back door")))))))))))))

(ert-deftest shepherd-permission-filter-answers-string-and-numeric-ids ()
  "Framed agent requests preserve valid IDs and resolve selected/cancelled outcomes."
  (dolist (id '("permission-1" 0 17))
    (dolist (action '(approve cancel))
      (let ((session (shepherd-session--create :id "current" :cwd temporary-file-directory))
            (shepherd-permission-action action)
            replies)
        ;; An agent ID can collide with one of our outstanding requests.
        (puthash id (cons "session/prompt" (lambda (_) (ert-fail "Request misrouted")))
                 (shepherd-session-pending session))
        (cl-letf (((symbol-function 'shepherd--send-raw)
                   (lambda (_session reply) (push reply replies) t)))
          (let* ((line (concat
                        (json-serialize
                         `((jsonrpc . "2.0") (id . ,id)
                           (method . "session/request_permission")
                           (params . ((sessionId . "current")
                                      (toolCall . ((title . "Write file")))
                                      (options . [((optionId . "reject") (kind . "reject_once"))
                                                  ((optionId . "allow") (kind . "allow_once"))])))))
                        "\n"))
                 (split (/ (length line) 2)))
            (shepherd--process-filter session (substring line 0 split))
            (should-not replies)
            (shepherd--process-filter session (substring line split))))
        (should (= (length replies) 1))
        (should (equal (alist-get 'id (car replies)) id))
        (should (equal (alist-get 'outcome (alist-get 'result (car replies)))
                       (if (eq action 'approve)
                           '((outcome . "selected") (optionId . "allow"))
                         '((outcome . "cancelled")))))
        (should (gethash id (shepherd-session-pending session)))))))

(ert-deftest shepherd-permission-only-grants-once-to-the-addressed-session ()
  (dolist (action '(approve ask))
    (dolist (scenario '(both-options persistent-only foreign-session))
      (shepherd-tests--with-acp-agent
        (setf (shepherd-session-id session) "current")
        (let* ((shepherd-permission-action action)
               (target (if (eq scenario 'foreign-session) "elsewhere" "current"))
               (persistent '((kind . "allow_always") (optionId . "allow_once") (name . "Remember")))
               (once '((kind . "allow_once") (optionId . "opaque-once-id") (name . "This time")))
               (options (if (eq scenario 'persistent-only) (vector persistent) (vector persistent once)))
               asked)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (setq asked t))))
            (shepherd--process-filter
             session
             (concat (json-serialize
                      `((jsonrpc . "2.0") (id . "permission") (method . "session/request_permission")
                        (params . ((sessionId . ,target) (options . ,options)
                                   (toolCall . ((toolCallId . "call") (title . "Run tool")))))))
                     "\n")))
          (should (eq asked (and (eq action 'ask) (eq scenario 'both-options))))
          (should (equal (alist-get 'outcome (alist-get 'result (car messages)))
                         (if (eq scenario 'both-options)
                             '((outcome . "selected") (optionId . "opaque-once-id"))
                           '((outcome . "cancelled"))))))))))

(ert-deftest shepherd-title-allocation-failure-preserves-the-real-turn ()
  "Workspace/config failure never spawns a namer or prevents the real prompt."
  (dolist (stage '(workspace config-create config-write))
    (shepherd-tests--with-names-file
      (let* ((temporary-file-directory (file-name-directory shepherd-names-file))
             (shepherd-sessions-root (expand-file-name "sessions" temporary-file-directory))
             (shared (expand-file-name "shared-data" temporary-file-directory))
             (target (shepherd-session--create :id "main" :cwd temporary-file-directory
                                               :status 'idle))
             (shepherd-generate-titles t)
             (make-temp-file-function (symbol-function 'make-temp-file))
             (write-region-function (symbol-function 'write-region))
             (spawn-count 0)
             request-id)
        (with-temp-file shared (insert "keep"))
        (cl-letf (((symbol-function 'make-temp-file)
                   (lambda (prefix &optional directory suffix text)
                     (if (or (and (eq stage 'workspace) directory)
                             (and (eq stage 'config-create) (not directory)))
                         (error "Injected allocation failure")
                       (funcall make-temp-file-function prefix directory suffix text))))
                  ((symbol-function 'write-region)
                   (lambda (start end filename &rest args)
                     (if (and (eq stage 'config-write) (string-suffix-p ".yml" filename))
                         (error "Injected overlay write failure")
                       (apply write-region-function start end filename args))))
                  ((symbol-function 'shepherd--title-spawn-process)
                   (lambda (_agent) (cl-incf spawn-count) (error "Must fail closed")))
                  ((symbol-function 'shepherd--send-raw)
                   (lambda (session message)
                     (when (eq session target) (setq request-id (alist-get 'id message)))
                     t)))
          (should (shepherd-send-prompt target "Fix the real session"))
          (should (shepherd-busy-p target))
          (shepherd--process-filter
           target (concat (json-serialize
                           `((id . ,request-id) (result . ((stopReason . "end_turn")))))
                          "\n")))
        (should (= spawn-count 0))
        (should (eq (shepherd-session-status target) 'idle))
        (should (equal (shepherd-session-title target) "Fix the real session"))
        (should (eq (shepherd-session-title-source target) 'provisional))
        (should (hash-table-empty-p shepherd--title-targets))
        (should (equal (directory-files temporary-file-directory nil
                                       directory-files-no-dot-files-regexp)
                       '("shared-data")))))))

(defun shepherd-tests--title-executable (directory)
  "Create a real child that waits for input, exiting only on an `exit' line."
  (let ((file (expand-file-name "title-process" directory)))
    (with-temp-file file
      (insert "#!/bin/sh\nwhile IFS= read -r line; do\n"
              "  if [ \"$line\" = exit ]; then exit 0; fi\ndone\n"))
    (set-file-modes file #o700)
    file))

(ert-deftest shepherd-title-startup-failure-releases-all-owned-resources ()
  "Every allocation stage unwinds processes, buffers, workspace, config and timer."
  (dolist (stage '(stderr-buffer stderr-pipe stdout-buffer process timer initialize))
    (shepherd-tests--with-names-file
      (let* ((temporary-file-directory (file-name-directory shepherd-names-file))
             (shepherd-sessions-root (expand-file-name "sessions" temporary-file-directory))
             (shepherd-executable (shepherd-tests--title-executable temporary-file-directory))
             (target (shepherd-session--create :id "startup" :cwd temporary-file-directory
                                               :title "Provisional" :title-source 'provisional
                                               :status 'idle))
             (spawn-function (symbol-function 'shepherd--title-spawn-process))
             (buffer-function (symbol-function 'generate-new-buffer))
             (pipe-function (symbol-function 'make-pipe-process))
             (process-function (symbol-function 'make-process))
             (timer-function (symbol-function 'run-with-timer))
             (send-function (symbol-function 'process-send-string))
             agent resources)
        (cl-letf (((symbol-function 'shepherd--title-spawn-process)
                   (lambda (namer)
                     (setq agent namer resources (shepherd-session-title-resources namer))
                     (funcall spawn-function namer)))
                  ((symbol-function 'generate-new-buffer)
                   (lambda (name &optional inhibit-hooks)
                     (if (or (and (eq stage 'stderr-buffer)
                                  (equal name " *shepherd:title-stderr*"))
                             (and (eq stage 'stdout-buffer)
                                  (equal name " *shepherd:title*")))
                         (error "Injected buffer failure")
                       (funcall buffer-function name inhibit-hooks))))
                  ((symbol-function 'make-pipe-process)
                   (lambda (&rest args)
                     (if (eq stage 'stderr-pipe) (error "Injected stderr failure")
                       (apply pipe-function args))))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (if (eq stage 'process) (error "Injected spawn failure")
                       (apply process-function args))))
                  ((symbol-function 'run-with-timer)
                   (lambda (&rest args)
                     (if (eq stage 'timer) (error "Injected timer failure")
                       (apply timer-function args))))
                  ((symbol-function 'process-send-string)
                   (lambda (process text)
                     (if (eq stage 'initialize) (error "Injected send failure")
                       (funcall send-function process text)))))
          (should-not (shepherd-request-title target "Name this")))
        (should agent)
        (should-not (shepherd-session-title-resources agent))
        (should-not (shepherd-session-process agent))
        (should-not (shepherd-session-proc-buffer agent))
        (should (hash-table-empty-p (shepherd-session-pending agent)))
        (should (hash-table-empty-p shepherd--title-targets))
        (should-not (and (processp (shepherd-title-resources-process resources))
                         (process-live-p (shepherd-title-resources-process resources))))
        (should-not (and (processp (shepherd-title-resources-stderr resources))
                         (process-live-p (shepherd-title-resources-stderr resources))))
        (should-not (buffer-live-p (shepherd-title-resources-stdout resources)))
        (should-not (buffer-live-p (shepherd-title-resources-stderr-buffer resources)))
        (should-not (file-exists-p (shepherd-title-resources-workdir resources)))
        (should-not (file-exists-p (shepherd-title-resources-config resources)))
        (when-let* ((timer (shepherd-title-resources-timer resources)))
          (should-not (memq timer timer-list)))
        (shepherd--title-finish agent)
        (should (equal (shepherd-session-title target) "Provisional"))
        (should (equal (directory-files temporary-file-directory nil
                                       directory-files-no-dot-files-regexp)
                       '("title-process")))))))

(defun shepherd-tests--title-store (directory cwd &optional name)
  "Write a real-shaped persisted session in DIRECTORY with header CWD."
  (make-directory directory t)
  (let ((file (expand-file-name (or name "session.jsonl") directory)))
    (with-temp-file file
      (insert (json-serialize '((type . "title") (title . ""))) "\n"
              (json-serialize `((type . "session") (version . 3)
                                (id . "title-test") (cwd . ,cwd))) "\n"))
    file))

(ert-deftest shepherd-title-completion-cleans-only-proven-owned-artifacts ()
  "A completed child releases owned artifacts while unrelated store data survives."
  (shepherd-tests--with-names-file
    (let* ((temporary-file-directory (file-name-directory shepherd-names-file))
           (shepherd-sessions-root (expand-file-name "sessions" temporary-file-directory))
           (shepherd-executable (shepherd-tests--title-executable temporary-file-directory))
           (target (shepherd-session--create :id "completed" :cwd temporary-file-directory
                                             :title "Provisional" :title-source 'provisional
                                             :status 'idle))
           (agent (shepherd-request-title target "Name this"))
           (resources (shepherd-session-title-resources agent))
           (process (shepherd-session-process agent))
           (workdir (shepherd-title-resources-workdir resources))
           (basename (file-name-nondirectory workdir))
           (owned (expand-file-name (concat "owned-" basename) shepherd-sessions-root))
           (foreign (expand-file-name (concat "foreign-" basename) shepherd-sessions-root))
           (mixed (expand-file-name (concat "mixed-" basename) shepherd-sessions-root))
           (unknown (expand-file-name (concat "unknown-" basename) shepherd-sessions-root))
           (malformed (expand-file-name (concat "malformed-" basename) shepherd-sessions-root))
           (unexpected (expand-file-name (concat "unexpected-" basename) shepherd-sessions-root)))
      (unwind-protect
          (progn
            (let* ((file (shepherd-tests--title-store owned (file-truename workdir)))
                   (artifacts (expand-file-name "session" owned)))
              (with-temp-file (concat file ".lock.os") (insert "lock"))
              (shepherd-tests--title-store artifacts workdir "__advisor.jsonl"))
            (shepherd-tests--title-store foreign temporary-file-directory)
            (shepherd-tests--title-store mixed workdir)
            (shepherd-tests--title-store mixed temporary-file-directory "foreign.jsonl")
            (make-directory unknown t)
            (with-temp-file (expand-file-name "precious" unknown) (insert "keep"))
            (make-directory malformed t)
            (with-temp-file (expand-file-name "session.jsonl" malformed) (insert "broken"))
            (shepherd-tests--title-store unexpected workdir)
            (make-directory (expand-file-name "session-unrelated" unexpected) t)
            (with-temp-file (expand-file-name "session-unrelated/precious" unexpected)
              (insert "keep"))
            (funcall (process-filter process) process
                     (concat (json-serialize
                              '((method . "session/update")
                                (params . ((update . ((sessionUpdate . "agent_message_chunk")
                                                     (content . ((type . "text")
                                                                 (text . "Generated name")))))))))
                             "\n"))
            (process-send-string process "exit\n")
            (let ((deadline (+ (float-time) 5)))
              (while (and (shepherd-session-title-resources agent)
                          (< (float-time) deadline))
                (accept-process-output process 0.05)))
            (should-not (shepherd-session-title-resources agent))
            (should (equal (shepherd-session-title target) "Generated name"))
            (should (eq (shepherd-session-title-source target) 'generated))
            (should-not (file-exists-p owned))
            (dolist (directory (list foreign mixed unknown malformed unexpected))
              (should (file-directory-p directory)))
            (should (file-exists-p
                     (expand-file-name "session-unrelated/precious" unexpected)))
            (should-not (file-exists-p workdir))
            (should-not (file-exists-p (shepherd-title-resources-config resources)))
            (should-not (buffer-live-p (shepherd-title-resources-stdout resources)))
            (should-not (buffer-live-p (shepherd-title-resources-stderr-buffer resources)))
            (should-not (process-live-p (shepherd-title-resources-stderr resources)))
            (should-not (memq (shepherd-title-resources-timer resources) timer-list))
            (should (hash-table-empty-p shepherd--title-targets))
            ;; Recreate the pathname after cleanup: a repeat must not delete it.
            (make-directory workdir)
            (shepherd--title-finish agent)
            (should (file-directory-p workdir)))
        (shepherd--title-finish agent)
        (when (file-directory-p workdir) (delete-directory workdir t))))))

(ert-deftest shepherd-title-teardown-is-reentrant-and-ownership-safe ()
  "Reentrant deletion cannot repeat cleanup or consume resources it never owned."
  (shepherd-tests--with-names-file
    (let* ((temporary-file-directory (file-name-directory shepherd-names-file))
           (shepherd-sessions-root (expand-file-name "sessions" temporary-file-directory))
           (shepherd-executable (shepherd-tests--title-executable temporary-file-directory))
           (target (shepherd-session--create :id "reentrant" :cwd temporary-file-directory
                                             :title "Provisional" :title-source 'provisional
                                             :status 'idle))
           (agent (shepherd-request-title target "Name this"))
           (resources (shepherd-session-title-resources agent))
           (workdir (shepherd-title-resources-workdir resources))
           (delete-function (symbol-function 'delete-process))
           (reentries 0))
      (cl-letf (((symbol-function 'delete-process)
                 (lambda (process)
                   (cl-incf reentries)
                   (should-not (shepherd-session-title-resources agent))
                   (should-not (gethash agent shepherd--title-targets))
                   (shepherd--title-finish agent)
                   (funcall delete-function process))))
        (shepherd--title-finish agent))
      (should (> reentries 0))
      (should-not (file-exists-p workdir))
      (should-not (file-exists-p (shepherd-title-resources-config resources)))
      (should-not (process-live-p (shepherd-title-resources-process resources)))
      (should-not (process-live-p (shepherd-title-resources-stderr resources)))
      (should (equal (shepherd-session-title target) "Provisional"))
      (let* ((buffer (generate-new-buffer " *shepherd-unowned*"))
             (process (make-pipe-process :name "shepherd-unowned" :buffer buffer :noquery t))
             (config (expand-file-name "unowned.yml" temporary-file-directory))
             (store (expand-file-name
                     (concat "real-project-"
                             (file-name-nondirectory (directory-file-name temporary-file-directory)))
                     shepherd-sessions-root))
             (unowned (shepherd-session--create :cwd temporary-file-directory
                                                :process process :proc-buffer buffer)))
        (unwind-protect
            (progn
              (with-temp-file config (insert "keep"))
              (shepherd-tests--title-store store temporary-file-directory)
              ;; Stale process properties are not an ownership record.
              (process-put process 'shepherd-title-workdir temporary-file-directory)
              (process-put process 'shepherd-title-config config)
              (shepherd--title-finish unowned)
              (shepherd--title-finish unowned)
              (should (file-directory-p temporary-file-directory))
              (should (file-directory-p store))
              (should (file-exists-p config))
              (should (process-live-p process))
              (should (buffer-live-p buffer)))
          (delete-process process)
          (kill-buffer buffer))))))

(ert-deftest shepherd-table-images-remain-atomic-and-controls-fit-cells ()
  "An image is displayed once; native specs and remote labels obey cell bounds."
  (let* ((shepherd-table-max-width 24)
         (directory (make-temp-file "shepherd-table-images" t))
         (file (expand-file-name "picture.png" directory))
         (remote "https://example.test/no-automatic-request.png")
         (text (concat "| Picture | Description |\n|---|---|\n"
                       "| ![a long image label](picture.png) | many words wrapping onto several rows |\n"
                       "| ![a long remote label](" remote ") | more words for wrapping |\n"
                       "\n![outside](picture.png)\n")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (with-temp-file file
              (set-buffer-multibyte nil)
              (insert (base64-decode-string shepherd-tests--png))))
          (with-temp-buffer
            (let* ((entry (shepherd-tests--table-session text nil directory))
                   (block (cdr entry))
                   (table-images nil) outside)
              (let ((pos (shepherd--view-body-start block))
                    (end (shepherd--view-end block)))
                (while (< pos end)
                  (when-let* ((image (get-text-property pos 'shepherd-image)))
                    (let ((display (get-text-property pos 'display))
                          (columns (get-text-property pos 'shepherd-table-cell-width)))
                      (if columns
                          (progn
                            (push (cons image display) table-images)
                            (cond
                             ((stringp display) (should (<= (string-width display) columns)))
                             ((and (consp display) (eq (car display) 'image))
                              (should (<= (image-property display :max-width)
                                          (* columns (frame-char-width)))))))
                        (setq outside display))))
                  (setq pos (next-single-property-change pos 'shepherd-image nil end))))
              (should (= (length table-images) 2))
              (should (eq (shepherd-image-state (gethash remote (shepherd-block-image-cache block)))
                          'new))
              (when (and (consp outside) (eq (car outside) 'image))
                (let ((inside (cdr (cl-find-if
                                   (lambda (entry) (equal (shepherd-image-uri (car entry)) "picture.png"))
                                   table-images))))
                  (should-not (eq inside outside))
                  (should (< (image-property inside :max-width) (image-property outside :max-width)))))
              (should (equal-including-properties
                       (filter-buffer-substring (shepherd--view-body-start block)
                                                (shepherd--view-end block)) text)))))
      (delete-directory directory t))))

(ert-deftest shepherd-click-opens-in-another-window ()
  "A clicked row opens its transcript in another window, RET does not care.
The click is aimed at a row the reader wants to keep seeing, so replacing
the list would hide the very thing they were choosing from."
  (should (equal shepherd-other-window-display-action
                 '(display-buffer-use-some-window (inhibit-same-window . t)
                                                  (inhibit-switch-frame . nil))))
  ;; The action must forbid the same window, or clicking replaces the list.
  (should (eq (cdr (assq 'inhibit-same-window
                         (cdr shepherd-other-window-display-action)))
              t))
  ;; Both open paths forward it: live and stored rows.
  (let (seen)
    (cl-letf (((symbol-function 'shepherd-transcript-open)
               (lambda (_session &optional display)
                 (push (list 'live display) seen) nil))
              ((symbol-function 'shepherd--open-recorded)
               (lambda (_recorded &optional display)
                 (push (list 'stored display) seen) nil))
              ((symbol-function 'magit-current-section)
               (lambda () (shepherd-list-root-section)))
              ((symbol-function 'mouse-set-point) #'ignore))
      ;; Stub the section type to a row, not a heading, without needing a
      ;; real magit section object.
      (cl-letf (((symbol-function 'oref)
                 (lambda (_object _slot) 'shepherd-list-live-section))
                ((symbol-function 'shepherd-list--entry-at-point)
                 (lambda () (cons 'live nil)))
                ((symbol-function 'shepherd-list--session-at-point)
                 (lambda () nil)))
        (shepherd-list-visit shepherd-other-window-display-action)
        (should (equal (car seen) (list 'live shepherd-other-window-display-action))))
      (setq seen nil)
      (cl-letf (((symbol-function 'oref)
                 (lambda (_object _slot) 'shepherd-list-live-section))
                ((symbol-function 'shepherd-list--entry-at-point)
                 (lambda () (cons 'stored (list :id "stored-id")))))
        (shepherd-list-visit shepherd-other-window-display-action)
        (should (equal (car seen) (list 'stored shepherd-other-window-display-action))))
      ;; RET passes no action, leaving it to the default display action.
      (setq seen nil)
      (cl-letf (((symbol-function 'oref)
                 (lambda (_object _slot) 'shepherd-list-live-section))
                ((symbol-function 'shepherd-list--entry-at-point)
                 (lambda () (cons 'live nil))))
        (shepherd-list-visit)
        (should (equal (car seen) (list 'live nil)))))))

(ert-deftest shepherd-new-replaces-the-window-unless-asked-otherwise ()
  "Starting a chat replaces the selected window; only the -other-window
command splits, so a new chat does not leave the previous buffer beside it."
  (let* ((session (shepherd-session--create
                   :id "new-window" :cwd temporary-file-directory
                   :title "New window" :status 'idle))
         (shepherd--sessions (list session))
         (shepherd--recorded-cache nil))
    (cl-letf (((symbol-function 'shepherd-start) (lambda (&rest _) session)))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (switch-to-buffer (get-buffer-create " *shepherd-work*"))
            (let ((work (current-buffer)))
              (shepherd-new temporary-file-directory)
              (should (= 1 (length (window-list))))
              (should (eq (window-buffer (selected-window))
                          (shepherd-session-buffer session)))
              (should (buffer-live-p work))
              (kill-buffer (shepherd-session-buffer session))
              (switch-to-buffer work)
              (shepherd-new-other-window temporary-file-directory)
              (should (= 2 (length (window-list))))
              (should (eq (window-buffer (selected-window))
                          (shepherd-session-buffer session)))
              (should (eq (window-buffer (get-buffer-window work t)) work))))
        (when (buffer-live-p (shepherd-session-buffer session))
          (kill-buffer (shepherd-session-buffer session)))
        (when-let* ((work (get-buffer " *shepherd-work*")))
          (kill-buffer work))))))

(ert-deftest shepherd-ui-live-selection-survives-agent-change ()
  "Same short ID and title from two live agents must not merge their rows or choices."
  (let* ((now (float-time))
         (agent '("external-agent" "--acp"))
         (omp (shepherd-session--create :id "s1" :title "Review" :status 'idle
                                        :cwd temporary-file-directory :last-activity now))
         (custom (shepherd-session--create :id "s1" :title "Review" :status 'idle
                                           :cwd temporary-file-directory :last-activity (- now 1)
                                           :agent-command agent))
         (shepherd-agent-command nil)
         (shepherd--sessions (list custom omp))
         (shepherd--recorded-cache (list (list nil now) (list agent now))))
    (cl-letf (((symbol-function 'shepherd-transcript-open)
               (lambda (session &optional _display) session)))
      (with-temp-buffer
        (shepherd-list-mode)
        (shepherd-list--refresh)
        (should (eq (cdr (shepherd-tests--select-session-row "s1")) omp))
        (setq shepherd-agent-command agent)
        (setf (shepherd-session-last-activity custom) (+ now 1))
        (shepherd-list--refresh)
        (should (eq (shepherd-list-visit) omp))
        (should (eq (shepherd-switch "s1") custom)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (let* ((choices (all-completions "Review" table))
                          (metadata (completion-metadata "Review" table nil))
                          (annotate (completion-metadata-get metadata 'annotation-function)))
                     (should (= (length choices) 2))
                     (should-not (equal (car choices) (cadr choices)))
                     (let ((annotations (mapcar annotate choices)))
                       (should (cl-some (lambda (text)
                                          (string-match-p "external-agent \\[[[:xdigit:]]\\{8\\}\\]" text))
                                        annotations))
                       (nth (cl-position "  idle · omp" annotations :test #'equal) choices))))))
        (should (eq (call-interactively #'shepherd-switch) omp))))))

(ert-deftest shepherd-ui-stored-row-opens-original-agent ()
  "A stored row remains distinct from a live session with the same opaque ID."
  (let* ((agent '("external-agent" "--acp"))
         (omp (shepherd-session--create :id "x" :cwd temporary-file-directory
                                        :title "Review" :status 'idle))
         (shepherd--sessions (list omp))
         (recorded (list :id "x" :cwd temporary-file-directory :title ""
                         :agent-command agent :updated (float-time)))
         (shepherd-agent-command agent)
         (shepherd--recorded-cache (list (list agent (float-time) recorded))))
    (with-temp-buffer
      (shepherd-list-mode)
      (shepherd-list--refresh)
      (goto-char (point-min))
      (should (re-search-forward "^  stored +x " nil t))
      (beginning-of-line)
      (setq shepherd-agent-command nil)
      (cl-letf (((symbol-function 'shepherd-start)
                 (lambda (cwd _callback id)
                   (shepherd-session--create :cwd cwd :id id :agent-command shepherd-agent-command)))
                ((symbol-function 'shepherd-transcript-open)
                 (lambda (session &optional _display) session)))
        (let ((attached (shepherd-list-visit)))
          (should-not (eq attached omp))
          (should (equal (shepherd-session-id attached) "x"))
          (should (equal (shepherd-session-agent-command attached) agent)))))))

(ert-deftest shepherd-ui-roster-follows-local-invocation-and-global-default ()
  "A timer sees the caller's local history, but a global list follows default changes."
  (let* ((original (default-value 'shepherd-agent-command))
         (local '("external-agent" "--profile" "local"))
         (other '("external-agent" "--profile" "other"))
         (shepherd-list-buffer-name (generate-new-buffer-name " *shepherd-ui-roster*"))
         (shepherd--sessions nil)
         (shepherd--recorded-cache
          (cl-loop for command in (list nil local other)
                   for title in '("Global history" "Local history" "Other history")
                   collect (list command (float-time)
                                 (list :id "x" :cwd temporary-file-directory :title title
                                       :agent-command command :updated (float-time))))))
    (unwind-protect
        (save-window-excursion
          (set-default 'shepherd-agent-command nil)
          (with-temp-buffer
            (setq-local shepherd-agent-command local)
            (shepherd-list))
          (with-temp-buffer
            (let ((roster (shepherd-list-buffer)))
              (shepherd-list--refresh-tick roster)
              (with-current-buffer roster
                (should (string-match-p "Local history" (buffer-string)))
                (should-not (string-match-p "Global history" (buffer-string))))
              (shepherd-list)
              (should (string-match-p "Global history" (buffer-string)))
              (set-default 'shepherd-agent-command other)
              (shepherd-list--refresh-tick roster)
              (should (string-match-p "Other history" (buffer-string)))
              (should-not (string-match-p "Global history" (buffer-string))))))
      (set-default 'shepherd-agent-command original)
      (when-let* ((roster (shepherd-list-buffer)))
        (kill-buffer roster)))))

(ert-deftest shepherd-ui-hidden-roster-catches-up-only-when-shown ()
  "Pause while hidden and catch up even if no window changed buffers."
  (let* ((shepherd-list-buffer-name (generate-new-buffer-name " *shepherd-ui-roster*"))
         (shepherd-agent-command nil)
         (shepherd--recorded-cache (list (list nil (float-time))))
         (session (shepherd-session--create :id "live" :title "Before hiding"
                                            :cwd temporary-file-directory))
         (shepherd--sessions (list session)))
    (puthash 1 '("session/prompt" . ignore) (shepherd-session-pending session))
    (unwind-protect
        (save-window-excursion
          (shepherd-list)
          (let ((roster (current-buffer)))
            (should (string-match-p "Before hiding" (buffer-string)))
            (should (timerp shepherd-list--refresh-timer))
            ;; Model an iconified frame: the list is in the same window
            ;; but no visible frame is displaying it.
            (cl-letf (((symbol-function 'get-buffer-window) #'ignore)
                      ((symbol-function 'get-buffer-window-list) #'ignore))
              (setf (shepherd-session-title session) "While hidden")
              (shepherd--after-turn session)
              (shepherd-list--refresh-tick roster)
              (should (string-match-p "Before hiding" (buffer-string)))
              (should-not shepherd-list--refresh-timer))
            ;; Another terminal can display the list when the selected
            ;; terminal cannot see it.
            (cl-letf (((symbol-function 'get-buffer-window) #'ignore))
              (run-hook-with-args 'pre-redisplay-functions (selected-window))
              (should (string-match-p "Before hiding" (buffer-string)))
              ;; The frame can disappear again before the timer runs.
              (cl-letf (((symbol-function 'get-buffer-window-list) #'ignore))
                (shepherd-tests--await-roster-catch-up)
                (should (string-match-p "Before hiding" (buffer-string)))
                (should-not shepherd-list--refresh-timer))
              (run-hook-with-args 'pre-redisplay-functions (selected-window))
              (shepherd-tests--await-roster-catch-up)
              (should (string-match-p "While hidden" (buffer-string)))
              (should (timerp shepherd-list--refresh-timer)))))
      (when-let* ((roster (shepherd-list-buffer)))
        (kill-buffer roster)))))

(ert-deftest shepherd-ui-custom-transcript-rejects-approval-before-prompt ()
  "Never offer omp approval presets on another agent's transcript."
  (with-temp-buffer
    (shepherd-mode)
    (setq-local shepherd--session
                (shepherd-session--create :id "x" :cwd temporary-file-directory
                                          :status 'idle :agent-command '("external-agent")))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (ert-fail "Offered omp approval presets"))))
      (should-error (call-interactively #'shepherd-switch-approval) :type 'user-error))))

(ert-deftest shepherd-ui-custom-deletion-closes-only-matching-transcript ()
  "Custom deletion means removing history; decline keeps every view intact."
  (let* ((agent '("external-agent" "--acp"))
         (custom-view (generate-new-buffer " *shepherd-custom-delete*"))
         (omp-view (generate-new-buffer " *shepherd-omp-delete*"))
         (id (buffer-name custom-view))
         (shepherd--sessions nil)
         (shepherd--recorded-cache nil)
         (shepherd--renamed (make-hash-table :test #'equal))
         confirm deleted)
    (unwind-protect
        (progn
          (dolist (view (list custom-view omp-view))
            (with-current-buffer view
              (shepherd-mode)
              (setq-local shepherd--session
                          (shepherd-session--create
                           :id id :cwd temporary-file-directory :status 'stopped
                           :agent-command (and (eq view custom-view) agent)))))
          (cl-letf (((symbol-function 'shepherd--call-with-worker)
                     (lambda (_command callback) (funcall callback nil)))
                    ((symbol-function 'shepherd--initialize-worker)
                     (lambda (&rest _) '((delete))))
                    ((symbol-function 'shepherd--request-sync)
                     (lambda (&rest _) (setq deleted t) nil))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (prompt)
                       (should (string-match-p "from the agent's history" prompt))
                       (should (string-match-p "external-agent \\[[[:xdigit:]]\\{8\\}\\]" prompt))
                       confirm))
                    ((symbol-function 'shepherd-costs-forget-session)
                     (lambda (&rest _) (ert-fail "Deleted omp cost history"))))
            (with-current-buffer custom-view (shepherd-delete-session))
            (should (buffer-live-p custom-view))
            (should-not deleted)
            (setq confirm t)
            (with-current-buffer custom-view (shepherd-delete-session))
            (should deleted)
            (should-not (buffer-live-p custom-view))
            (should (buffer-live-p omp-view))))
      (dolist (view (list custom-view omp-view))
        (when (buffer-live-p view) (kill-buffer view))))))

(ert-deftest shepherd-ui-option-picker-preserves-opaque-values ()
  "Category-driven pickers must send the agent's exact IDs and typed values."
  (with-temp-buffer
    (shepherd-mode)
    (setq-local shepherd--session
                (shepherd-session--create
                 :id "x" :cwd temporary-file-directory :status 'idle
                 :agent-command '("external-agent")
                 :config-options '((:id "engine" :category "model" :type "select"
                                     :current "old" :options (("old" . "First engine")
                                                              ("a  b" . "Next engine")))
                                    (:id "reflect" :category "thought_level" :type "boolean"
                                     :current t :options ((t . "On") (:false . "Off")))
                                    (:id "workspace" :category "mode" :type "select"
                                     :current "default" :options (("default" . "Read only"))))))
    (let ((status (apply #'concat (shepherd--mode-line-status shepherd--session))))
      (should (string-match-p "First engine" status))
      (should (string-match-p "Read only" status)))
    (let (requests)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt table &rest _)
                   (when (string-prefix-p "Model" prompt)
                     ;; A session update can reorder options while the picker is open.
                     (push '(:id "new-engine" :category "model" :type "select"
                             :current "a  b" :options (("a  b" . "Another engine")))
                           (shepherd-session-config-options shepherd--session)))
                   (cl-find-if (lambda (label)
                                 (string-match-p (if (string-prefix-p "Model" prompt)
                                                     "Next engine" "Off")
                                                 label))
                               (all-completions "" table))))
                ((symbol-function 'shepherd--request)
                 (lambda (_session method params _callback)
                   (when (equal method "session/set_config_option")
                     (push (cons (alist-get 'configId params) (alist-get 'value params)) requests)))))
        (call-interactively #'shepherd-switch-model)
        (call-interactively #'shepherd-switch-thinking))
      (should (equal (nreverse requests) '(("engine" . "a  b") ("reflect" . :false)))))))

(ert-deftest shepherd-ui-mcp-changes-do-not-offer-unsupported-restart ()
  "A non-resumable agent cannot restart, but declarations still apply to future sessions."
  (let* ((dir (make-temp-file "shepherd-mcp-ui-" t))
         (shepherd-mcp-file (expand-file-name "servers.el" dir))
         (shepherd-mcp-servers nil)
         (shepherd--mcp-file-servers nil))
    (unwind-protect
        (with-temp-buffer
          (shepherd-mode)
          (setq-local shepherd--session
                      (shepherd-session--create :id "x" :status 'idle :cwd dir
                                                :agent-command '("external-agent")))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (ert-fail "Offered an unsupported restart"))))
            (shepherd-mcp-add "local" "stdio" "example" nil nil nil)
            (setq shepherd--mcp-file-servers nil)
            (shepherd--load-mcp-servers)
            (should (equal (plist-get (car shepherd--mcp-file-servers) :name) "local"))
            (shepherd-mcp-remove "local")
            (shepherd--load-mcp-servers)
            (should-not shepherd--mcp-file-servers)))
      (delete-directory dir t))))

(provide 'shepherd-tests)
;;; shepherd-tests.el ends here

(ert-deftest shepherd-following-a-queued-prompt-parks-point-on-the-row ()
  "Following output must not leave point on the empty line after the last row.
`point-max' is past the final newline, so a block cursor there draws a
full cell beneath the last block.  Under a prompt's rail that reads as the
rail continuing one line, which is what a queued echo -- always the last
block in the view -- showed.  Point belongs on the newline instead."
  (with-temp-buffer
    (shepherd-mode)
    (let ((session (shepherd-session--create
                    :id "tail" :cwd temporary-file-directory :title "Tail"
                    :status 'idle :buffer (current-buffer))))
      (setq-local shepherd--session session)
      (cl-letf (((symbol-function 'shepherd--send-raw) (lambda (&rest _) t)))
        (shepherd-send-prompt session "A running prompt")
        (shepherd-send-prompt session "Queued behind it"))
      (should (= (point) (shepherd--tail-position)))
      (should-not (= (point) (point-max)))
      (should (eq (char-after (point)) ?\n))
      ;; The empty line past the text still counts as following.
      (goto-char (point-max))
      (should (shepherd--following-output-p))
      ;; A reader above the last row does not.
      (goto-char (point-min))
      (should-not (shepherd--following-output-p)))))
