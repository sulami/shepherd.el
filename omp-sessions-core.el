;;; omp-sessions-core.el --- ACP process and session state  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Keywords: tools, processes
;; Package-Requires: ((emacs "29.1"))

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The protocol layer: one `omp acp' child process per session, spoken to
;; over newline-delimited JSON-RPC on stdio.
;;
;; Two things here are load-bearing and were established by driving the real
;; agent rather than by reading a spec:
;;
;; * omp frames messages as one JSON object per line.  There are no
;;   Content-Length headers, so this is not LSP framing.
;;
;; * `session/prompt' *resolves* when the turn finishes, and only then.  Its
;;   resolution carries `stopReason'.  So a turn is in flight exactly while a
;;   prompt request is outstanding, and that request is the authoritative
;;   mid-turn signal.  Nothing on disk can tell you this: the transcript file
;;   is appended to while the turn runs, and the `.lock.os' files beside it
;;   are left behind by finished sessions, so neither distinguishes a busy
;;   session from an idle one.
;;
;; Notifications arrive with no id; responses carry the id we sent.

;;; Code:

(require 'cl-lib)
(require 'json)

(defgroup omp-sessions nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "omp-sessions-")

(defcustom omp-sessions-executable nil
  "Path to the omp executable.
When nil, search `exec-path' and then the mise install location."
  :type '(choice (const :tag "Find automatically" nil) file))

(defcustom omp-sessions-extra-arguments nil
  "Extra command line arguments passed before `acp'.
Useful for `--profile' or `--model'."
  :type '(repeat string))

(defcustom omp-sessions-approval-mode 'always-ask
  "Approval mode passed to omp as `--approval-mode'.
One of `always-ask', `always-ask-cached', `write' or `yolo'.

The default asks, and unanswered requests are surfaced in the buffer for
you to approve or reject.  `yolo' approves everything and is what a
non-interactive client must use to get any work done at all."
  :type '(choice (const :tag "Ask every time" always-ask)
                 (const :tag "Ask once, then cache" always-ask-cached)
                 (const :tag "Auto-approve writes" write)
                 (const :tag "Auto-approve everything" yolo)))

(defcustom omp-sessions-permission-action 'ask
  "How to answer agent permission requests.
`ask' shows a prompt in the session buffer and waits for a decision;
`cancel' rejects immediately (the request still gets a reply, so the turn
does not hang); `approve' allows once without asking."
  :type '(choice (const :tag "Ask me" ask)
                 (const :tag "Always cancel" cancel)
                 (const :tag "Always allow once" approve)))

(defcustom omp-sessions-turn-hook nil
  "Hook run whenever a session starts or finishes a turn.
Each function receives the session struct and is called with the
session's buffer current, so it can update faces or mode lines."
  :type 'hook)

(defconst omp-sessions--protocol-version 1
  "ACP protocol version this client speaks.")

(cl-defstruct (omp-sessions-session (:constructor omp-sessions-session--create))
  "A single omp session driven by this Emacs."
  (id nil)
  (cwd nil)
  (title nil)
  (status 'starting)
  (process nil)
  (buffer nil)
  (pending (make-hash-table :test #'eq)
           :documentation "Request id -> (METHOD . callback).
The callback is called with the whole response object.")
  (next-id 0)
  (buffer-fill nil)
  (stderr "" :documentation "Recent stderr, for error reporting.")
  (output "" :documentation "Partial assistant text of the current turn.")
  (cost nil)
  (tokens nil)
  (config-options nil
                  :documentation "Alist of config id -> option plist from the agent.
Each entry has :id, :category, :current and :options, where :options is
the selectable values.")
  (last-error nil)
  (insert-position nil
                   :documentation "Marker where the next chunk is appended.
Markers move with the text, so an overlay or a narrowed region above the
insertion point cannot make streaming chunks land in the wrong place.")
  (open-block nil
              :documentation "The transcript section currently receiving text.
One of `reasoning', `answer' or nil.  Streamed chunks arrive in many
small pieces, so the block has to be opened once and appended to, not
created per chunk."))

(defvar omp-sessions--sessions nil
  "All live sessions, newest last.")

;;; Executable and process

(defun omp-sessions--executable-file-p (path)
  (and path (file-regular-p path) (file-executable-p path)))

(defun omp-sessions-executable ()
  "Return the omp executable to run, or signal an error.
Commands hold `exec-path' from startup, which for a GUI Emacs is not the
user's shell path, so the mise install location is checked explicitly."
  (or (and omp-sessions-executable
           (omp-sessions--executable-file-p omp-sessions-executable)
           omp-sessions-executable)
      (cl-loop for dir in (exec-path)
               for candidate = (expand-file-name "omp" dir)
               when (omp-sessions--executable-file-p candidate)
               return candidate)
      (let ((candidate (expand-file-name
                        "~/.local/share/mise/installs/github-can1357-oh-my-pi/latest/omp")))
        (and (omp-sessions--executable-file-p candidate) candidate))
      (user-error "Could not find an executable omp; set `omp-sessions-executable'")))

(defun omp-sessions--process-filter (session chunk)
  "Handle CHUNK of output from SESSION's process.
omp writes one JSON object per line, so partial lines are buffered."
  (setf (omp-sessions-session-buffer-fill session)
        (concat (or (omp-sessions-session-buffer-fill session) "") chunk))
  ;; Take one line at a time, re-reading the slot each iteration and
  ;; shortening it in place. Handling a line can block -- the `ask'
  ;; permission policy prompts with `y-or-n-p' -- and Emacs runs process
  ;; filters while waiting for keyboard input, so a nested call can append
  ;; to the slot. Holding a local snapshot across the handler would then
  ;; overwrite whatever the nested call buffered, silently dropping it.
  (let (line)
    (while (setq line (omp-sessions--take-line session))
      (unless (string-empty-p (string-trim line))
        (omp-sessions--handle-line session line)))))

(defun omp-sessions--take-line (session)
  "Pop the first complete line from SESSION's buffer, or return nil."
  (let ((fill (omp-sessions-session-buffer-fill session)))
    (when-let* ((newline (string-match "\n" fill)))
      (prog1 (substring fill 0 newline)
        (setf (omp-sessions-session-buffer-fill session)
              (substring fill (1+ newline)))))))

(defun omp-sessions--handle-line (session line)
  "Dispatch one JSON LINE from SESSION."
  (let* ((message (condition-case err
                      (json-parse-string line :object-type 'alist
                                              :null-object nil
                                              :false-object nil)
                    (error
                     ;; A malformed line is not worth killing the session
                     ;; over: omp sometimes writes diagnostics to stdout.
                     (message "omp-sessions: unparsable line: %S" err)
                     nil))))
    ;; Dispatch on the presence of `method', not on `id'.  An agent request
    ;; such as `session/request_permission' carries both a method and a
    ;; top-level id, so keying on the id alone would feed it to the response
    ;; handler and let agent ids collide with ours; omp starts its own ids at
    ;; 0 while our first request is 1.
    (if (alist-get 'method message)
        (omp-sessions--handle-notification session message)
      (when-let* ((id (alist-get 'id message)))
        (omp-sessions--handle-response session id message)))))

(defun omp-sessions--handle-response (session id message)
  "Resolve SESSION's pending request ID with MESSAGE."
  (let ((entry (gethash id (omp-sessions-session-pending session))))
    (when entry
      (remhash id (omp-sessions-session-pending session))
      (funcall (cdr entry) message))))

(defun omp-sessions--handle-notification (session message)
  "Apply notification or agent request MESSAGE to SESSION."
  (let* ((method (alist-get 'method message))
         (params (alist-get 'params message)))
    (cond
     ;; The agent asking permission would block the turn forever if ignored,
     ;; so answer the way a headless client must: allow nothing implicitly.
     ((string= method "session/request_permission")
      (omp-sessions--answer-permission session message))
     ((string= method "session/update")
      (omp-sessions--apply-update session (alist-get 'update params)))
     (t nil))))

(defun omp-sessions--answer-permission (session message)
  "Answer the permission request MESSAGE for SESSION.
The request id is top-level, beside `method' -- not inside `params',
where a notification's payload would put it.  Getting this wrong means
no reply is ever sent and the turn waits forever, so it is read from
MESSAGE here.

The reply shape follows ACP: `selected' with the chosen `optionId', or
`cancelled'.  Rejecting must still send a reply, otherwise the turn
blocks."
  (let ((id (alist-get 'id message))
        (params (alist-get 'params message)))
    (when (numberp id)
      (let* ((options (alist-get 'options params))
             (tool (alist-get 'title (alist-get 'toolCall params)))
             (allow (alist-get 'optionId
                               (cl-find-if (lambda (o)
                                             (string-prefix-p "allow"
                                                              (or (alist-get 'kind o) "")))
                                           options)))
             (choice (pcase omp-sessions-permission-action
                       ('approve 'allow)
                       ('cancel 'cancel)
                       (_ (omp-sessions--ask-permission session tool options))))
             (outcome (if (and (eq choice 'allow) allow)
                          `((outcome . "selected") (optionId . ,allow))
                        `((outcome . "cancelled")))))
        (omp-sessions--send-raw
         session `((jsonrpc . "2.0")
                   (id . ,id)
                   (result . ((outcome . ,outcome)))))))))

(defun omp-sessions--ask-permission (session tool options)
  "Ask the user about TOOL for SESSION, given OPTIONS.
Returns `allow' or `cancel'.  Runs inside the process filter, so it must
use a plain blocking prompt rather than a command's minibuffer setup.

A quit or an error must not escape: it would unwind past the reply and
leave the prompt request pending, which is the hang this function exists
to prevent.  Any failure therefore degrades to `cancel'."
  (let* ((label (or tool "a tool"))
         (allow (cl-find-if (lambda (o)
                              (string-prefix-p "allow" (or (alist-get 'kind o) "")))
                            options)))
    (if (not allow)
        'cancel
      (condition-case nil
          (if (y-or-n-p (format "omp (%s) wants to: %s — allow? "
                                (omp-sessions--short-name session)
                                label))
              'allow
            'cancel)
        (quit 'cancel)
        (error 'cancel)))))

(defun omp-sessions--short-name (session)
  "Return a short label for SESSION, for prompts and messages."
  (file-name-nondirectory
   (directory-file-name (omp-sessions-session-cwd session))))

(defun omp-sessions--store-config-options (session options)
  "Record the agent's config OPTIONS on SESSION.
OPTIONS is the `configOptions' array from `session/new' or
`session/set_config_option'.  Each entry is flattened to :id, :category,
:current and :options, the last being (VALUE . NAME) pairs."
  (setf (omp-sessions-session-config-options session)
        (mapcar (lambda (option)
                  (list :id (alist-get 'id option)
                        :category (alist-get 'category option)
                        :current (alist-get 'currentValue option)
                        :options (mapcar (lambda (choice)
                                           (cons (alist-get 'value choice)
                                                 (alist-get 'name choice)))
                                         (alist-get 'options option))))
                options)))

(defun omp-sessions-config-option (session id)
  "Return SESSION's config option whose id is ID, or nil."
  (cl-find-if (lambda (option) (equal (plist-get option :id) id))
              (omp-sessions-session-config-options session)))

(defun omp-sessions-current-model (session)
  "Return SESSION's current model value, or nil when unknown."
  (plist-get (omp-sessions-config-option session "model") :current))

(defun omp-sessions-config-value (session id)
  "Return SESSION's current value for config option ID, or nil."
  (plist-get (omp-sessions-config-option session id) :current))

(defun omp-sessions-model-label (session)
  "Return a short display name for SESSION's current model.
Strips the provider prefix so the mode line stays readable."
  (when-let* ((model (omp-sessions-current-model session)))
    (let ((slash (cl-position ?/ model :from-end t)))
      (if slash (substring model (1+ slash)) model))))

(defun omp-sessions-set-config-option (session id value &optional callback)
  "Set SESSION's config option ID to VALUE.
CALLBACK is called with the session once the agent confirms."
  (unless (eq (omp-sessions-session-status session) 'idle)
    (user-error "Cannot change options while the session is busy"))
  (omp-sessions--request
   session "session/set_config_option"
   `((sessionId . ,(omp-sessions-session-id session))
     (configId . ,id)
     (value . ,value))
   (lambda (reply)
     (if-let* ((error (alist-get 'error reply)))
         ;; Report and stop: running the callback would print a success
         ;; message for a change the agent rejected.
         (message "omp-sessions: could not set %s: %s"
                  id (alist-get 'message error))
       (omp-sessions--store-config-options
        session (alist-get 'configOptions (alist-get 'result reply)))
       (omp-sessions--notify session)
       (when callback (funcall callback session))))))

(defun omp-sessions--refresh-display (session)
  "Redraw SESSION's transcript mode line.
Cheaper than `omp-sessions--notify', which also runs the turn hook and
would make a cost tick or an option change look like a turn boundary."
  (when (buffer-live-p (omp-sessions-session-buffer session))
    (with-current-buffer (omp-sessions-session-buffer session)
      (force-mode-line-update))))

(defun omp-sessions--process-sentinel (session process event)
  "Mark SESSION as dead when PROCESS reports EVENT.
Without this, a crash or a killed process leaves the outstanding prompt
in the pending table, so `omp-sessions-busy-p' reports `running' forever
and the row can never settle."
  (when (and (memq (process-status process) '(exit signal closed failed))
             (not (eq (omp-sessions-session-status session) 'error)))
    (let ((code (process-exit-status process)))
      (setf (omp-sessions-session-status session) 'error
            (omp-sessions-session-last-error session)
            (format "omp exited (%s%s)%s"
                    (string-trim event)
                    (if (integerp code) (format ", code %d" code) "")
                    (let ((stderr (string-trim (or (omp-sessions-session-stderr session) ""))))
                      (if (string-empty-p stderr) "" (format ": %s" stderr))))
            (omp-sessions-session-pending session) (make-hash-table :test #'eq))
      (omp-sessions--insert-transcript
       session (format "\n[omp exited: %s]\n" (omp-sessions-session-last-error session))
       'font-lock-warning-face)
      (omp-sessions--notify session))))

(defun omp-sessions--insert-position (session buffer)
  "Return SESSION's insert marker in BUFFER, creating it if needed.
A marker rather than `point-max' so that text inserted by anything else
-- an overlay, a folded section, the user's own typing in a log -- cannot
shift where streamed output lands."
  (let ((marker (omp-sessions-session-insert-position session)))
    (unless (and (markerp marker) (eq (marker-buffer marker) buffer))
      (setq marker (set-marker (make-marker) (point-max) buffer))
      (setf (omp-sessions-session-insert-position session) marker))
    marker))

(defun omp-sessions--insert-transcript (session text &optional face)
  "Append TEXT to SESSION's transcript buffer, in FACE when given.
Keeps point at the end when it was already there, so streaming output
does not fight a reader who scrolled up.

When the block currently receiving text is folded, the new text is made
invisible as it arrives.  Folding a reasoning section while the agent is
still thinking otherwise leaves the newly streamed text showing under a
hidden prefix, which is exactly backwards."
  (let ((buffer (omp-sessions-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let* ((inhibit-read-only t)
               (at-end (= (point) (point-max)))
               (marker (omp-sessions--insert-position session buffer))
               (section (omp-sessions--section-at (1- (marker-position marker))))
               (folded (plist-get section :folded))
               (start (marker-position marker)))
          (save-excursion
            (goto-char marker)
            (insert (if face (propertize text 'face face) text))
            (set-marker marker (point)))
          (when folded
            (put-text-property start (point-max) 'invisible 'omp-sessions-fold))
          (when at-end (goto-char (point-max))))))))

(defvar omp-sessions--sections nil
  "Registered transcript sections, newest first.
Each entry is a plist of :buffer, :start, :end and :folded.  :end is a
marker so the section grows as text streams into it, and starting a new
section closes the previous one.  :folded is kept here rather than being
read back from the text, because text that has not been streamed in yet
cannot carry an `invisible' property.")

(defun omp-sessions--register-section (buffer start)
  "Record a section in BUFFER beginning at START, ending at buffer end.
The end is a marker, so the section grows with the text streamed into it;
starting a new section closes the previous one by pinning its end."
  (let ((previous (cl-find-if (lambda (section)
                                (eq (plist-get section :buffer) buffer))
                              omp-sessions--sections)))
    (when previous
      (setf (plist-get previous :end) (copy-marker start)))
    (push (list :buffer buffer
                :start start
                :end (copy-marker (point-max) t)
                :folded nil)
          omp-sessions--sections)))

(defun omp-sessions--section-at (pos)
  "Return the section plist containing POS, or nil."
  (let ((buffer (current-buffer)))
    (when (boundp 'omp-sessions--sections)
      (cl-find-if (lambda (section)
                    (and (eq (plist-get section :buffer) buffer)
                         (<= (plist-get section :start) pos)))
                  omp-sessions--sections))))

(defun omp-sessions--open-block (session kind heading)
  "Start a new collapsible KIND section in SESSION's transcript.
KIND is a symbol stored in the section's text properties; HEADING is the
one-line summary shown when the section is folded."
  (let ((buffer (omp-sessions-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((inhibit-read-only t)
              (at-end (= (point) (point-max)))
              (marker (omp-sessions--insert-position session buffer)))
          (save-excursion
            (goto-char marker)
            (insert "\n")
            (let ((start (point)))
              (insert (propertize (format "%s\n" heading)
                                  'face (omp-sessions--block-face kind)
                                  'omp-sessions-heading kind))
              (put-text-property start (point) 'omp-sessions-section-start t)
              (omp-sessions--register-section buffer start))
            (set-marker marker (point)))
          (when at-end (goto-char (point-max)))
          (setf (omp-sessions-session-open-block session) kind))))))

(defun omp-sessions--block-face (kind)
  "Face for a transcript section of KIND."
  (pcase kind
    ('reasoning 'font-lock-doc-face)
    ('answer 'default)
    ('tool 'font-lock-warning-face)
    ('prompt 'font-lock-comment-face)
    (_ 'default)))

(defun omp-sessions--append-block-text (session text kind)
  "Append TEXT to SESSION's open block of KIND, opening one if needed.
Consecutive chunks of the same kind extend one section, so folding covers
the whole reasoning or answer rather than a fragment of it."
  (unless (eq (omp-sessions-session-open-block session) kind)
    (omp-sessions--open-block session kind
                              (pcase kind
                                ('reasoning "Reasoning")
                                ('answer "Response")
                                (_ (capitalize (symbol-name kind))))))
  (omp-sessions--insert-transcript session text))

(defun omp-sessions--apply-update (session update)
  "Fold UPDATE into SESSION's stream state."
  (let ((kind (alist-get 'sessionUpdate update)))
    (cond
     ((equal kind "agent_message_chunk")
      (let* ((content (alist-get 'content update))
             (text (alist-get 'text content)))
        (when text
          (setf (omp-sessions-session-output session)
                (concat (or (omp-sessions-session-output session) "") text))
          (omp-sessions--append-block-text session text 'answer))))
     ((equal kind "agent_thought_chunk")
      (let* ((content (alist-get 'content update))
             (text (alist-get 'text content)))
        (when text
          (omp-sessions--append-block-text session text 'reasoning))))
     ((equal kind "tool_call")
      (let ((title (or (alist-get 'title update) "tool")))
        ;; A tool call ends whatever was streaming: the answer resumes in a
        ;; fresh section afterwards rather than continuing under a heading
        ;; that no longer describes it.
        (setf (omp-sessions-session-open-block session) nil)
        (omp-sessions--open-block session 'tool (format "Tool: %s" title))
        (omp-sessions--insert-transcript session "\n")))
     ((equal kind "usage_update")
      ;; Cost grows during a turn, so this has to refresh the mode line
      ;; rather than wait for the turn to end.
      (setf (omp-sessions-session-cost session)
            (alist-get 'amount (alist-get 'cost update))
            (omp-sessions-session-tokens session)
            (alist-get 'used update))
      (omp-sessions--refresh-display session))
     ((equal kind "config_option_update")
      ;; The agent changed its own options (model, thinking, mode) rather
      ;; than being told to; the payload carries the full option set.
      (omp-sessions--store-config-options
       session (alist-get 'configOptions update))
      (omp-sessions--refresh-display session))
     ((equal kind "session_info_update")
      (let ((updated (alist-get 'updatedAt update)))
        (setf (omp-sessions-session-title session)
              (or (omp-sessions-session-title session)
                  (when updated "")))))
     (t nil))))

(defun omp-sessions--send-raw (session object)
  "Write OBJECT to SESSION's process as one JSON line."
  (let ((process (omp-sessions-session-process session)))
    (when (process-live-p process)
      (condition-case err
          (process-send-string process (concat (json-serialize object) "\n"))
        (error (message "omp-sessions: send failed: %S" err))))))

(defun omp-sessions--request (session method params &optional callback)
  "Send request METHOD with PARAMS to SESSION, calling CALLBACK with the reply."
  (let ((id (cl-incf (omp-sessions-session-next-id session))))
    (puthash id (cons method (or callback #'ignore))
             (omp-sessions-session-pending session))
    (omp-sessions--send-raw
     session `((jsonrpc . "2.0")
               (id . ,id)
               (method . ,method)
               (params . ,params)))
    id))

;;; Session lifecycle

(defun omp-sessions-start (directory &optional callback session-id)
  "Start an omp session in DIRECTORY.
CALLBACK is called with the session once it is ready to take a prompt.
When SESSION-ID is given, the agent resumes that existing session in
DIRECTORY instead of creating a new one, which is how a session survives
an Emacs restart: omp stores transcripts itself, so the id is all that
needs keeping."
  (let* ((default-directory (file-name-as-directory (expand-file-name directory)))
         (session (omp-sessions-session--create :cwd default-directory
                                                :status 'starting))
         (name (format "omp:%s" (file-name-nondirectory
                                 (directory-file-name default-directory))))
         (process (make-process
                   :name name
                   :buffer (generate-new-buffer (format " *%s*" name))
                   ;; Every flag goes after `acp': that subcommand owns them,
                   ;; and `--approval-mode' before `acp' is parsed as a global
                   ;; flag with different semantics.
                   :command (append (list (omp-sessions-executable) "acp"
                                          "--approval-mode"
                                          (symbol-name omp-sessions-approval-mode))
                                    omp-sessions-extra-arguments)
                   :coding 'utf-8-unix
                   :noquery t
                   :connection-type 'pipe
                   :filter (lambda (_proc chunk)
                             (omp-sessions--process-filter session chunk))
                   :sentinel (lambda (proc event)
                               (omp-sessions--process-sentinel session proc event))
                   :stderr (make-pipe-process
                            :name (format "%s-stderr" name)
                            :noquery t
                            :filter (lambda (_proc chunk)
                                      (setf (omp-sessions-session-stderr session)
                                            (substring
                                             (concat (omp-sessions-session-stderr session)
                                                     chunk)
                                             -4000)))))))
    (setf (omp-sessions-session-process session) process
          (omp-sessions-session-buffer session) (process-buffer process))
    (push session omp-sessions--sessions)
    (omp-sessions--request
     session "initialize"
     `((protocolVersion . ,omp-sessions--protocol-version)
       (clientInfo . ((name . "omp-sessions")
                      (version . "0.1.0"))))
     (lambda (reply)
       (if-let* ((error (alist-get 'error reply)))
           (progn
             (setf (omp-sessions-session-status session) 'error
                   (omp-sessions-session-last-error session)
                   (alist-get 'message error))
             (omp-sessions--notify session))
         (omp-sessions--attach-session session callback session-id))))
    session))

(defun omp-sessions--attach-session (session callback &optional session-id)
  "Attach SESSION to SESSION-ID, or create a new one, then call CALLBACK."
  (omp-sessions--request
   session (if session-id "session/resume" "session/new")
   (if session-id
       `((sessionId . ,session-id)
         (cwd . ,(omp-sessions-session-cwd session))
         (mcpServers . []))
     `((cwd . ,(omp-sessions-session-cwd session))
       (mcpServers . [])))
   (lambda (reply)
     (cond
      ((alist-get 'error reply)
       (setf (omp-sessions-session-status session) 'error
             (omp-sessions-session-last-error session)
             (alist-get 'message (alist-get 'error reply)))
       (omp-sessions--notify session))
      (t
       (setf (omp-sessions-session-id session)
             (or (alist-get 'sessionId (alist-get 'result reply)) session-id)
             (omp-sessions-session-status session) 'idle)
       (omp-sessions--store-config-options
        session (alist-get 'configOptions (alist-get 'result reply)))
       ;; Record immediately, not only at turn boundaries: a session that
       ;; is opened and never prompted should still be resumable.
       (omp-sessions-record session)
       (omp-sessions--notify session)
       (when callback (funcall callback session)))))))

(defun omp-sessions-busy-p (session)
  "Return non-nil when SESSION is mid-turn.
A prompt request is in flight exactly while a turn runs; see the file
commentary for why no file-based signal is trustworthy."
  (cl-some (lambda (entry) (string= (car entry) "session/prompt"))
           (let (methods)
             (maphash (lambda (_id pair) (push pair methods))
                      (omp-sessions-session-pending session))
             methods)))

(defun omp-sessions-send-prompt (session text &optional callback)
  "Send TEXT as the next prompt to SESSION.
CALLBACK is called with the session when the turn ends."
  (unless (eq (omp-sessions-session-status session) 'idle)
    (user-error "Session is not ready (status: %s)"
                (omp-sessions-session-status session)))
  (setf (omp-sessions-session-output session) ""
        (omp-sessions-session-status session) 'busy)
  ;; Record the question here rather than in the command that sent it, so
  ;; every entry point -- the transcript, the list, and the project command
  ;; -- leaves the prompt visible above its answer.
  (setf (omp-sessions-session-open-block session) nil)
  (omp-sessions--insert-transcript session
                                   (format "\n> %s\n" text)
                                   'font-lock-comment-face)
  (omp-sessions--notify session)
  (omp-sessions--request
   session "session/prompt"
   `((sessionId . ,(omp-sessions-session-id session))
     (prompt . [((type . "text") (text . ,text))]))
   (lambda (reply)
     (cond
      ((alist-get 'error reply)
       (setf (omp-sessions-session-status session) 'error
             (omp-sessions-session-last-error session)
             (alist-get 'message (alist-get 'error reply))))
      (t
       (setf (omp-sessions-session-status session) 'idle)))
     (omp-sessions--notify session)
     (when callback (funcall callback session)))))

(defun omp-sessions-stop (session)
  "Stop SESSION's process and drop it from the list."
  (when-let* ((process (omp-sessions-session-process session)))
    (when (process-live-p process)
      (delete-process process)))
  (setq omp-sessions--sessions
        (delq session omp-sessions--sessions))
  (omp-sessions--notify session))

(defun omp-sessions--notify (session)
  "Run `omp-sessions-turn-hook' for SESSION, with its buffer current."
  (when (buffer-live-p (omp-sessions-session-buffer session))
    (with-current-buffer (omp-sessions-session-buffer session)
      (run-hook-with-args 'omp-sessions-turn-hook session))))

;;; Persistence

(defcustom omp-sessions-state-file
  (expand-file-name "omp-sessions/sessions.eld" user-emacs-directory)
  "File recording sessions started from Emacs.
omp keeps the transcripts itself; this only remembers which sessions
belong to which project and what they were called, so they can be
reopened after a restart."
  :type 'file)

(defun omp-sessions--read-state ()
  "Return the recorded sessions as a list of plists."
  (if (file-readable-p omp-sessions-state-file)
      (condition-case err
          (with-temp-buffer
            (insert-file-contents omp-sessions-state-file)
            (read (current-buffer)))
        (error
         (message "omp-sessions: could not read state: %s" (cadr err))
         nil))
    nil))

(defun omp-sessions--write-state (entries)
  "Write ENTRIES, a list of session plists, to `omp-sessions-state-file'."
  (make-directory (file-name-directory omp-sessions-state-file) t)
  (with-temp-file omp-sessions-state-file
    (let ((print-length nil) (print-level nil))
      (insert ";; omp sessions, written by omp-sessions.el\n")
      (pp entries (current-buffer)))))

(defun omp-sessions-record (session)
  "Record SESSION so it can be resumed later.
Keyed by session id, since that is what the agent needs to reload it."
  (when-let* ((id (omp-sessions-session-id session)))
    (let* ((state (omp-sessions--read-state))
           (entry (list :id id
                        :cwd (omp-sessions-session-cwd session)
                        :title (omp-sessions-session-title session)
                        :updated (float-time)))
           (rest (cl-remove-if (lambda (e) (equal (plist-get e :id) id)) state)))
      (omp-sessions--write-state (cons entry rest)))))

(defun omp-sessions-forget (session)
  "Drop SESSION from the recorded list."
  (when-let* ((id (omp-sessions-session-id session)))
    (omp-sessions--write-state
     (cl-remove-if (lambda (e) (equal (plist-get e :id) id))
                   (omp-sessions--read-state)))))

(defun omp-sessions-recorded ()
  "Return recorded sessions, newest first."
  (sort (copy-sequence (omp-sessions--read-state))
        (lambda (a b)
          (> (or (plist-get a :updated) 0)
             (or (plist-get b :updated) 0)))))

(provide 'omp-sessions-core)
;;; omp-sessions-core.el ends here
