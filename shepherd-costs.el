;;; shepherd-costs.el --- Reconcile omp's cost split  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Keywords: tools, processes
;; Package-Requires: ((emacs "29.1"))

;; This file is not part of GNU Emacs.

;;; Commentary:

;; ACP reports one cumulative cost per session, in a single `usage_update' at
;; the end of each turn, and it carries no split: subagents and advisors are
;; spent by other model calls inside the same session, and only their sum reaches
;; the wire.  The split exists on disk, where omp writes a transcript
;; `<timestamp>_<sessionId>.jsonl' plus a sibling directory of the same stem
;; holding `__advisor.jsonl' and one file per subagent, each with the same
;; `message.usage.cost.total' records.
;;
;; Reading the split is cheap; trusting it is not.  A session can be compacted,
;; a file can be missing because a run moved its data, and a newer omp may write
;; a shape this code does not know.  Any of those turns into a plausible-looking
;; split under a correct total, which is a worse lie than showing no split at
;; all, so nothing is returned unless the three disk sums add up to the ACP
;; figure.  `shepherd-costs-breakdown' is that gate; the label degrades to
;; the aggregate.
;;
;; Two properties here are load-bearing and were established by measuring:
;;
;; * Only `message.usage.cost.total' counts.  Top-level `usage' records exist
;;   too, on `model_usage' entries for background work (job widgets, memory),
;;   and they are *not* part of the figure ACP reports: on a real session they
;;   added 0.062 USD on top of a 30.80 USD session, so counting them would break
;;   reconciliation by construction.
;;
;; * A sum read from disk is cached against each file's size and modification
;;   time.  `shepherd-costs-label' is meant for a mode line, which redisplays
;;   often, and one real transcript is 30 MB; re-reading it per redisplay would
;;   stall Emacs for seconds.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'shepherd-core)


(defgroup shepherd nil
  "Run and observe ACP agent sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defconst shepherd-costs--supported-version 3
  "Newest session-file version whose records this reader understands.
omp writes version 3 today.  A newer version may move the fields read here, so
an unknown version yields no split rather than a guess at a changed layout.")

(defconst shepherd-costs--tolerance 0.01
  "Largest difference in USD at which the disk sums still count as the total.
A cent, not a percentage: the figures are sums of many rounded per-call costs,
so they differ from the agent's own total by rounding noise, and anything larger
means the files are stale or incomplete.")

(defvar shepherd-costs--location-cache (make-hash-table :test #'equal)
  "Cached (ROOT . SESSION-ID) -> (TRANSCRIPT . SIDE-DIR).
Resolving a session walks every project directory, so it is done once; an entry
is re-walked only when its transcript has disappeared.")

(defvar shepherd-costs--totals-cache (make-hash-table :test #'equal)
  "Cached file path -> (:offset :cost :supported :records :fingerprint).
Keyed by path rather than by session, because a transcript and its advisor file
are read independently and a session's side directory can gain files mid-run.")

(defun shepherd-costs--sessions-root ()
  "Return the directory omp keeps its sessions in."
  (let ((root (or shepherd-sessions-root
                  (expand-file-name "~/.omp/agent/sessions"))))
    (if (string-suffix-p "/" root) root (concat root "/"))))

;;; Locating a session

(defun shepherd-costs--sibling-dir-p (transcript)
  "Return TRANSCRIPT's sibling directory, or nil when there is none.
The directory is always the transcript path minus its extension, so it can be
tested directly instead of re-walking the tree; a session that gains its first
subagent mid-run then starts counting without a cache invalidation."
  (let ((sibling (string-remove-suffix ".jsonl" transcript)))
    (when (file-directory-p sibling) sibling)))

(defun shepherd-costs--walk (root wanted)
  "Return the transcript under ROOT whose name ends in WANTED, or nil.
WANTED is \"_<session-id>\".  One walk answers both halves: the transcript is
the file and the side directory is the entry naming the same stem."
  (catch 'found
    (dolist (project (ignore-errors (directory-files root t "\\`[^.]" t)))
      (when (file-directory-p project)
        (dolist (entry (ignore-errors (directory-files project t nil t)))
          (when (and (not (file-directory-p entry))
                     (string-suffix-p (concat wanted ".jsonl") entry))
            (throw 'found entry)))))))

(defun shepherd-costs--find-session (root session-id)
  "Return (cons TRANSCRIPT-PATH SIDE-DIR) for SESSION-ID under ROOT, or nil.
The side directory is nil when the session has none, which is the case until a
subagent or the advisor first runs."
  (when (and (stringp session-id)
             (not (string-empty-p session-id))
             ;; The id is interpolated into a filename match, so a separator
             ;; would match a session outside the intended project directory.
             (not (string-match-p "[/\\]" session-id)))
    (let* ((key (cons root session-id))
           (wanted (concat "_" session-id))
           (hit (gethash key shepherd-costs--location-cache 'none)))
      (cond
       ;; A cached miss stays a miss until the file appears; `file-regular-p'
       ;; on the sentinel would otherwise signal.
       ((eq hit 'none)
        (let ((transcript (shepherd-costs--walk root wanted)))
          (puthash key (or transcript 'missing) shepherd-costs--location-cache)
          (when transcript
            (cons transcript (shepherd-costs--sibling-dir-p transcript)))))
       ((stringp hit)
        (if (file-regular-p hit)
            (cons hit (shepherd-costs--sibling-dir-p hit))
          (remhash key shepherd-costs--location-cache)
          (shepherd-costs--find-session root session-id)))
       (t nil)))))

(defun shepherd-costs--side-files (directory)
  "Return DIRECTORY's JSONL files, sorted, or nil.
Sorting keeps a run's file order stable; the totals do not depend on it.  A
session that never ran a subagent or the advisor has no side directory at all,
so a nil DIRECTORY is the normal case rather than an error."
  (when (and directory (file-directory-p directory))
    (sort (directory-files directory t "\\.jsonl\\'" t) #'string<)))

;;; Reading one file

(defun shepherd-costs--record-cost (record)
  "Return RECORD's `message.usage.cost.total' as a float, or nil.
Only message records carry a cost that the session total includes; the
top-level `usage' on `model_usage' records is background work billed outside
the turn, so it is deliberately not read here."
  (let ((total (alist-get 'total
                          (alist-get 'cost
                                     (alist-get 'usage
                                                (alist-get 'message record))))))
    (and (numberp total) (float total))))

(defun shepherd-costs--absorb-line (line)
  "Return (cons SUPPORTED COST) for one JSONL LINE, or nil if it is not a record.
SUPPORTED is nil for a session header this reader does not understand."
  (let ((record (condition-case nil
                    (json-parse-string line :object-type 'alist)
                  (error nil))))
    (cond
     ((not (consp record)) nil)
     ((equal (alist-get 'type record) "session")
      (let ((version (alist-get 'version record)))
        ;; A missing version is not evidence of a changed layout, so such a
        ;; file is read rather than dropped.
        (cons (not (and (integerp version)
                        (> version shepherd-costs--supported-version)))
              0.0)))
     (t (cons t (or (shepherd-costs--record-cost record) 0.0))))))

(defun shepherd-costs--absorb (path start)
  "Read PATH from byte START to the end, summing costs.
Returns (:cost :supported :records :next), where :next is the offset of the last
complete line.  The read resumes at START because a real transcript is 19 MB and
a full parse costs about two seconds; a mode line cannot pay that per redisplay,
so a turn should cost what it appended.  The final line is left unread when it
has no newline: that is a record omp is still writing, and consuming it would
either lose its cost or double-count it once it is finished.
A caller that passes START from a previous call must check that :next does not
exceed the new file size, which is how a truncated or rewritten file shows up."
  (with-temp-buffer
    ;; No decoding: the offset this returns is handed back to
    ;; `insert-file-contents' as a byte position, and a multibyte transcript
    ;; makes character positions larger than byte ones.  Mixing the two silently
    ;; re-reads tens of kilobytes and counts their costs a second time.
    (let ((coding-system-for-read 'no-conversion))
      (insert-file-contents path nil start nil))
    (let ((cost 0.0)
          (supported t)
          (records 0)
          (next start))
      (goto-char (point-min))
      (while (not (eobp))
        (let ((end (line-end-position)))
          (if (>= end (point-max))
              ;; Unterminated final line: a write in progress.
              (goto-char (point-max))
            (let* ((line (string-trim
                          (decode-coding-string
                           (buffer-substring-no-properties (point) end)
                           'utf-8)))
                   (result (unless (string-empty-p line)
                             (shepherd-costs--absorb-line line))))
              (setq next (+ start (1+ (- end (point-min)))))
              (when result
                (cl-incf records)
                (unless (car result)
                  (setq supported nil))
                (setq cost (+ cost (cdr result))))
              (forward-line 1)))))
      (list :cost cost :supported supported :records records :next next))))

(defun shepherd-costs--sum-file (path)
  "Return the USD total recorded in the JSONL file at PATH.
Only `message.usage.cost.total' is summed: `model_usage' records carry their
own cost, but for background work that ACP never adds to a session's total, so
including them would make the split reconcile against nothing.  Returns 0.0 when
the file cannot be read or its format is unsupported."
  (plist-get (shepherd-costs--file-totals path) :cost))

;;; Reading with a resume point
;;
;; Every file is read once and then continued from where it stopped, because the
;; alternative is a two-second parse per turn on a real transcript.  The entry
;; keeps the bytes consumed, the sums so far, and a fingerprint of the bytes
;; immediately before that offset: an append cannot change them, so a mismatch
;; means the file was rewritten in place, which neither the size nor the
;; modification time can distinguish from an append.

(defconst shepherd-costs--fingerprint-window 64
  "Bytes before the read offset that identify the file's content.
omp compacts a session by rewriting it, and the replacement can land on the same
length, so length alone cannot tell a rewrite from an append.")

(defun shepherd-costs--file-stamp (path)
  "Return a change stamp for PATH from its size and modification time."
  (let ((attributes (file-attributes path)))
    (when attributes
      (list (file-attribute-size attributes)
            (file-attribute-modification-time attributes)))))

(defun shepherd-costs--fingerprint (path offset)
  "Return a hash of the bytes ending at OFFSET in PATH, or nil.
An append writes only at and after OFFSET, so these bytes are unchanged by one."
  (when (> offset 0)
    (let ((start (max 0 (- offset shepherd-costs--fingerprint-window))))
      (condition-case nil
          (with-temp-buffer
            (let ((coding-system-for-read 'no-conversion))
              (insert-file-contents path nil start offset))
            (secure-hash 'sha1 (current-buffer)))
        (error nil)))))

(defun shepherd-costs--entry (path)
  "Return PATH's accumulated entry as (:offset :cost :supported :records).
Never signals: a session file may vanish, and a mode line must not care."
  (let* ((size (or (file-attribute-size (file-attributes path)) 0))
         (cached (gethash path shepherd-costs--totals-cache))
         (offset (plist-get cached :offset))
         (rewritten (or (null cached)
                        (null offset)
                        (> offset size)
                        (not (equal (plist-get cached :fingerprint)
                                    (shepherd-costs--fingerprint
                                     path offset)))))
         (base (if rewritten
                   (list :offset 0 :cost 0.0 :supported t :records 0)
                 cached)))
    (cond
     ;; Nothing appended since the last read: the common case on every
     ;; redisplay, and the reason a turn costs what it added rather than the
     ;; whole session.
     ((and (not rewritten) (>= (plist-get base :offset) size)) base)
     ((zerop size) base)
     (t
      (let ((chunk (shepherd-costs--absorb path (plist-get base :offset))))
        (let ((entry (list :offset (plist-get chunk :next)
                           :cost (+ (plist-get base :cost)
                                    (plist-get chunk :cost))
                           :supported (and (plist-get base :supported)
                                           (plist-get chunk :supported)
                                           ;; Nothing parseable in a non-empty
                                           ;; file means the format is not what
                                           ;; this code assumes, and a silent
                                           ;; zero could reconcile against a zero
                                           ;; total by accident.
                                           (or (> (plist-get chunk :records) 0)
                                               (not rewritten)))
                           :records (+ (plist-get base :records)
                                       (plist-get chunk :records))
                           :fingerprint (shepherd-costs--fingerprint
                                         path (plist-get chunk :next)))))
          (puthash path entry shepherd-costs--totals-cache)
          entry))))))

(defun shepherd-costs--file-totals (path)
  "Return (:supported BOOL :cost FLOAT) for the JSONL file at PATH.
Unparsable lines are skipped rather than aborting, because a session file grows
while it is read: its last line is often a half-written record, and dropping the
file over that would report a cost that silently stops growing.  A newer format
version makes the whole file untrusted instead, since the fields read here may
have moved."
  (if (not (file-regular-p path))
      (list :supported nil :cost 0.0)
    (let ((entry (shepherd-costs--entry path)))
      (list :supported (and entry (plist-get entry :supported))
            :cost (or (plist-get entry :cost) 0.0)))))

(defun shepherd-costs--totals (transcript sides)
  "Return the split across TRANSCRIPT and SIDES.
:SUPPORTED is nil when any file could not be trusted, which makes the caller
withhold the split entirely rather than report a partial one."
  (let ((agent (shepherd-costs--file-totals transcript))
        (subagents 0.0)
        (advisors 0.0)
        (supported t))
    (unless (plist-get agent :supported)
      (setq supported nil))
    (dolist (path sides)
      (let ((totals (shepherd-costs--file-totals path)))
        (unless (plist-get totals :supported)
          (setq supported nil))
        (if (equal (file-name-nondirectory path) "__advisor.jsonl")
            (setq advisors (+ advisors (plist-get totals :cost)))
          (setq subagents (+ subagents (plist-get totals :cost))))))
    (list :supported supported
          :agent (plist-get agent :cost)
          :subagents subagents
          :advisors advisors)))

;;; Public interface

(defun shepherd-costs-forget-session (session-id)
  "Forget cached locations and file totals belonging to SESSION-ID.
Remove transcript and side-file totals even when their location was already
evicted.  Leave other sessions' caches and all files untouched."
  (maphash (lambda (key _location)
             (when (equal (cdr key) session-id)
               (remhash key shepherd-costs--location-cache)))
           shepherd-costs--location-cache)
  (let ((pattern (concat "_" (regexp-quote session-id)
                         "\\(?:\\.jsonl\\|/[^/]+\\)\\'")))
    (maphash (lambda (path _totals)
               (when (string-match-p pattern path)
                 (remhash path shepherd-costs--totals-cache)))
             shepherd-costs--totals-cache)))

(defun shepherd-costs-breakdown (session)
  "Return SESSION's cost split as a plist, or nil when it cannot be trusted.
The plist is (:agent :subagents :advisors), in USD, summed from omp's own
session files.  It is returned only when those three add up to the aggregate the
agent reported over ACP, because a split beside a total it does not explain
misdirects worse than showing no split at all."
  (let ((stated (shepherd-session-cost session)))
    (when (and (shepherd--omp-p (shepherd-session-agent-command session))
               (member (shepherd-session-cost-currency session) '(nil "USD"))
               (numberp stated) (> stated 0))
      (let* ((root (shepherd-costs--sessions-root))
             (id (shepherd-session-id session))
             (located (shepherd-costs--find-session root id)))
        (when located
          (let* ((sides (shepherd-costs--side-files (cdr located)))
                 (totals (shepherd-costs--totals (car located) sides))
                 (agent (plist-get totals :agent))
                 (subagents (plist-get totals :subagents))
                 (advisors (plist-get totals :advisors)))
            (when (and (plist-get totals :supported)
                       (<= (abs (- stated (+ agent subagents advisors)))
                           shepherd-costs--tolerance))
              (list :agent agent
                    :subagents subagents
                    :advisors advisors))))))))

(defun shepherd-costs--format-amount (amount)
  "Format AMOUNT, keeping enough digits to be useful below one cent."
  (if (and (> amount 0) (< amount 0.01))
      (format "%.4f" amount)
    (format "%.2f" amount)))

(defun shepherd-costs--split-label (split)
  "Return SPLIT rendered for one line, or nil when every category is zero.
Categories that spent nothing are omitted, so a session that never used an
advisor reads as a plain agent figure instead of a row of zeroes."
  (let ((parts (cl-remove-if (lambda (part) (<= (cdr part) 0))
                             (list (cons "agent" (plist-get split :agent))
                                   (cons "subagents"
                                         (plist-get split :subagents))
                                   (cons "advisors"
                                         (plist-get split :advisors))))))
    (when parts
      (concat (mapconcat (lambda (part)
                           (format "%s %s"
                                   (car part)
                                   (shepherd-costs--format-amount
                                    (cdr part))))
                         parts
                         " + ")
              " USD"))))

(defun shepherd-costs-total-label (session)
  "Format SESSION's aggregate ACP cost in the agent's reported currency."
  (when-let* ((amount (shepherd-session-cost session)))
    (let ((currency (or (shepherd-session-cost-currency session)
                        (when (shepherd--omp-p (shepherd-session-agent-command session)) "USD"))))
      (string-join (delq nil (list (shepherd-costs--format-amount amount) currency)) " "))))

(defun shepherd-costs-label (session)
  "Return SESSION's cost for a mode line or an echo area, or nil.
The split when omp's files reconcile with the agent's total, and the bare
aggregate otherwise."
  (or (when-let* ((split (shepherd-costs-breakdown session)))
        (shepherd-costs--split-label split))
      (shepherd-costs-total-label session)))

(provide 'shepherd-costs)
;;; shepherd-costs.el ends here
