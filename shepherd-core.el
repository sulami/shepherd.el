;;; shepherd-core.el --- ACP process and session state  -*- lexical-binding: t; -*-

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

(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defcustom shepherd-executable nil
  "Path to the omp executable.
When nil, search `exec-path' and then the mise install location."
  :type '(choice (const :tag "Find automatically" nil) file))

(defcustom shepherd-extra-arguments nil
  "Extra command line arguments passed before `acp'.
Useful for `--profile' or `--model'."
  :type '(repeat string))

(defcustom shepherd-approval-mode 'yolo
  "Approval mode new sessions are started with, as omp's `--approval-mode'.
One of `always-ask', `always-ask-cached', `write' or `yolo'.

Measured against omp 18.12.4: only shell commands produce a
`session/request_permission', which this client answers.  File writes do
not -- under `always-ask' omp denies them itself with \"Tool call denied by
user\" and never asks, so a client cannot approve what it is not asked
about, and a session that cannot edit files is useless.

`yolo' is the default because the point of the tool is to run sessions, not
to answer a prompt per command.  `write' keeps commands asking while writes
go through; `always-ask' denies every write."
  :type '(choice (const :tag "Auto-approve writes, ask for commands" write)
                 (const :tag "Ask for commands, deny writes (broken in omp 18)" always-ask)
                 (const :tag "Ask once, then cache" always-ask-cached)
                 (const :tag "Approve everything" yolo)))

(defcustom shepherd-permission-action 'ask
  "How to answer agent permission requests.
`ask' shows a prompt in the session buffer and waits for a decision;
`cancel' rejects immediately (the request still gets a reply, so the turn
does not hang); `approve' allows once without asking."
  :type '(choice (const :tag "Ask me" ask)
                 (const :tag "Always cancel" cancel)
                 (const :tag "Always allow once" approve)))

(defcustom shepherd-turn-hook nil
  "Hook run whenever a session starts or finishes a turn.
Each function receives the session struct and is called with the
session's buffer current, so it can update faces or mode lines."
  :type 'hook)

(defcustom shepherd-turn-finished-hook nil
  "Hook run when a turn ends, with the session as its argument.
Unlike `shepherd-turn-hook' this fires once per turn, after the
status is back to idle, so it is the right place for notifications and
anything that must not run on every state change."
  :type 'hook)

(defcustom shepherd-sessions-root (expand-file-name "~/.omp/agent/sessions")
  "Directory where omp stores its session transcripts.
Each project gets a subdirectory and each session a
`<timestamp>_<id>.jsonl' file there, beside a directory of the same stem
holding its subagent transcripts.  Both the title lookup and the cost
breakdown read this store; nothing else is authoritative for either."
  :type 'directory)

(declare-function shepherd--current-session "shepherd" ())

(defconst shepherd--protocol-version 1
  "ACP protocol version this client speaks.")

(cl-defstruct (shepherd-block (:constructor shepherd-block--create))
  "One row of a session's transcript.
Blocks are the transcript's model, and the buffer is a projection of them:
the buffer can be killed, reopened or never created at all, and the
conversation still exists.  Streaming appends chunks to the newest block
rather than to the buffer, so a closed view costs nothing and a reopened
one is rebuilt from what the agent actually sent.

TEXT is joined lazily from CHUNKS: an answer arrives in hundreds of
fragments, and concatenating each onto a growing string copies the whole
answer per chunk."
  (id 0)
  (kind 'answer
        :documentation "One of `prompt', `reasoning', `answer', `tool', `notice' or `plan'.")
  (title nil :documentation "Heading text; the tool name, or the notice's label.")
  (chunks nil :documentation "Fragments received so far, newest first.")
  (text-cache nil)
  (folded nil :documentation "Whether the body is hidden.  Kept here, not in the text,
because a chunk that has not been rendered yet cannot carry a property.")
  (open t :documentation "Non-nil while the agent may still append to this block.")
  (start nil :documentation "View marker at the block's first character, or nil.")
  (end nil :documentation "View marker after the block's last character, or nil.")
  (body-start nil
              :documentation "View marker where the body begins, after the heading.
Folding hides from here to the block's end, so the heading stays readable.")
  (rendered-text nil
                 :documentation "What the view currently shows for this block's body.")
  (settled nil
            :documentation "Non-nil once the block stopped growing and was finalised.
Markdown fontification and the initial fold decision happen then, not while
chunks are still arriving.")
  (status nil
          :documentation "The ACP status of a tool call: `pending', `in_progress',
`completed' or `failed'.  Drives whether the body is worth showing, and
whether the heading states a failure.")
  (extra nil :documentation "Kind-specific data, such as an edit block's path."))

(cl-defstruct (shepherd-session (:constructor shepherd-session--create))
  "A single omp session driven by this Emacs."
  (id nil)
  (cwd nil)
  (title nil :documentation "Display name: a local rename, else the agent's own
stored title, else the first prompt.  See `shepherd-session-label'.")
  (user-titled nil :documentation "Non-nil once the user named this session, which
stops the agent's stored title and the provisional one from overriding it.")
  (approval nil
            :documentation "The `--approval-mode' this session's process was started with.
omp has no ACP option for it, so changing it means a new process; this is
what the mode line shows and what a restart reuses.")
  (status 'starting)
  (process nil)
  (proc-buffer nil :documentation "Hidden buffer that receives the process's stdout.
It is not the transcript: sharing one buffer meant closing the view killed
the session and left the session pointing at a dead buffer.")
  (buffer nil :documentation "The transcript view buffer, or nil when none is open.
Disposable: `shepherd-transcript-render' rebuilds it from BLOCKS.")
  (blocks nil :documentation "Transcript blocks, newest first.
Newest first so streaming appends in constant time and the streaming block
is `(car blocks)'.")
  (next-block-id 0)
  (tool-blocks (make-hash-table :test #'equal)
               :documentation "toolCallId -> tool block.
Progress updates name the call they belong to, so the block is found by id
rather than by assuming the newest tool row is the one being updated.")
  (pending (make-hash-table :test #'eq)
           :documentation "Request id -> (METHOD . callback).
The callback is called with the whole response object.")
  (next-id 0)
  (buffer-fill nil)
  (stderr "" :documentation "Recent stderr, for error reporting.")
  (cost nil)
  (tokens nil)
  (config-options nil
                  :documentation "Alist of config id -> option plist from the agent.
Each entry has :id, :category, :current and :options, where :options is
the selectable values.")
  (last-error nil)
  (diffs nil
         :documentation "Edit snapshots from the current turn, newest first.
Each is a plist of :path, :old and :new, taken from ACP diff content
blocks.  These are whole-file snapshots, not patches.")
  (plan nil
         :documentation "The agent's latest plan.
A list of plists with :content, :priority and :status, straight from the
`plan' session update.")
  (commands nil
            :documentation "Slash commands the agent advertises.
Each is a plist of :name and :description, from
`available_commands_update'.")
  (locations nil
             :documentation "Files the current turn's tool calls touched.
Collected from `toolCall.locations' so a row can jump to the file.")
  (last-activity nil
                 :documentation "Float time of the last prompt or agent write.
Drives recency sorting in the sessions list; never stamped for draft
typing, which would reorder rows under the cursor.")
  (turn-started nil
                :documentation "Float time this turn began, for the elapsed timer.
Cleared when the turn ends, so a finished session shows no clock.")
  (queued-steer nil
                :documentation "A prompt held while a turn was running.
ACP has no steering: a second `session/prompt' mid-turn makes omp cancel
the running turn and start over, so the text is kept here and sent when
the turn ends.")
  (settle-timer nil
                :documentation "Idle timer that finalises the open block once the
stream goes quiet.  Markdown is only re-parsed when a block has stopped
growing, so this is what keeps a mid-word reparse out of the view."))

(defvar shepherd--sessions nil
  "All live sessions, newest last.")

;;; Executable and process

(defun shepherd--executable-file-p (path)
  (and path (file-regular-p path) (file-executable-p path)))

(defun shepherd-executable ()
  "Return the omp executable to run, or signal an error.
Commands hold `exec-path' from startup, which for a GUI Emacs is not the
user's shell path, so the mise install location is checked explicitly."
  (or (and shepherd-executable
           (shepherd--executable-file-p shepherd-executable)
           shepherd-executable)
      (cl-loop for dir in (exec-path)
               for candidate = (expand-file-name "omp" dir)
               when (shepherd--executable-file-p candidate)
               return candidate)
      (let ((candidate (expand-file-name
                        "~/.local/share/mise/installs/github-can1357-oh-my-pi/latest/omp")))
        (and (shepherd--executable-file-p candidate) candidate))
      (user-error "Could not find an executable omp; set `shepherd-executable'")))

(defun shepherd--process-filter (session chunk)
  "Handle CHUNK of output from SESSION's process.
omp writes one JSON object per line, so partial lines are buffered."
  (setf (shepherd-session-buffer-fill session)
        (concat (or (shepherd-session-buffer-fill session) "") chunk))
  ;; Take one line at a time, re-reading the slot each iteration and
  ;; shortening it in place. Handling a line can block -- the `ask'
  ;; permission policy prompts with `y-or-n-p' -- and Emacs runs process
  ;; filters while waiting for keyboard input, so a nested call can append
  ;; to the slot. Holding a local snapshot across the handler would then
  ;; overwrite whatever the nested call buffered, silently dropping it.
  (let (line)
    (while (setq line (shepherd--take-line session))
      (unless (string-empty-p (string-trim line))
        (shepherd--handle-line session line)))))

(defun shepherd--take-line (session)
  "Pop the first complete line from SESSION's buffer, or return nil."
  (let ((fill (shepherd-session-buffer-fill session)))
    (when-let* ((newline (string-match "\n" fill)))
      (prog1 (substring fill 0 newline)
        (setf (shepherd-session-buffer-fill session)
              (substring fill (1+ newline)))))))

(defun shepherd--handle-line (session line)
  "Dispatch one JSON LINE from SESSION."
  (let* ((message (condition-case err
                      (json-parse-string line :object-type 'alist
                                              :null-object nil
                                              :false-object nil)
                    (error
                     ;; A malformed line is not worth killing the session
                     ;; over: omp sometimes writes diagnostics to stdout.
                     (message "shepherd: unparsable line: %S" err)
                     nil))))
    ;; Dispatch on the presence of `method', not on `id'.  An agent request
    ;; such as `session/request_permission' carries both a method and a
    ;; top-level id, so keying on the id alone would feed it to the response
    ;; handler and let agent ids collide with ours; omp starts its own ids at
    ;; 0 while our first request is 1.
    (if (alist-get 'method message)
        (shepherd--handle-notification session message)
      (when-let* ((id (alist-get 'id message)))
        (shepherd--handle-response session id message)))))

(defun shepherd--handle-response (session id message)
  "Resolve SESSION's pending request ID with MESSAGE."
  (let ((entry (gethash id (shepherd-session-pending session))))
    (when entry
      (remhash id (shepherd-session-pending session))
      (funcall (cdr entry) message))))

(defun shepherd--handle-notification (session message)
  "Apply notification or agent request MESSAGE to SESSION."
  (let* ((method (alist-get 'method message))
         (params (alist-get 'params message)))
    (cond
     ;; The agent asking permission would block the turn forever if ignored,
     ;; so answer the way a headless client must: allow nothing implicitly.
     ((string= method "session/request_permission")
      (shepherd--answer-permission session message))
     ((string= method "session/update")
      (shepherd--apply-update session (alist-get 'update params)))
     (t nil))))

(defun shepherd--answer-permission (session message)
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
             (choice (pcase shepherd-permission-action
                       ('approve 'allow)
                       ('cancel 'cancel)
                       (_ (shepherd--ask-permission session tool options))))
             (outcome (if (and (eq choice 'allow) allow)
                          `((outcome . "selected") (optionId . ,allow))
                        `((outcome . "cancelled")))))
        (shepherd--send-raw
         session `((jsonrpc . "2.0")
                   (id . ,id)
                   (result . ((outcome . ,outcome)))))))))

(defun shepherd--ask-permission (session tool options)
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
          (if (y-or-n-p (format "shepherd (%s) wants to: %s — allow? "
                                (shepherd--short-name session)
                                label))
              'allow
            'cancel)
        (quit 'cancel)
        (error 'cancel)))))

(defun shepherd--short-name (session)
  "Return a short label for SESSION, for prompts and messages."
  (file-name-nondirectory
   (directory-file-name (shepherd-session-cwd session))))

(defun shepherd--store-config-options (session options)
  "Record the agent's config OPTIONS on SESSION.
OPTIONS is the `configOptions' array from `session/new' or
`session/set_config_option'.  Each entry is flattened to :id, :category,
:current and :options, the last being (VALUE . NAME) pairs."
  (setf (shepherd-session-config-options session)
        (mapcar (lambda (option)
                  (list :id (alist-get 'id option)
                        :category (alist-get 'category option)
                        :current (alist-get 'currentValue option)
                        :options (mapcar (lambda (choice)
                                           (cons (alist-get 'value choice)
                                                 (alist-get 'name choice)))
                                         (alist-get 'options option))))
                options)))

(defun shepherd-config-option (session id)
  "Return SESSION's config option whose id is ID, or nil."
  (cl-find-if (lambda (option) (equal (plist-get option :id) id))
              (shepherd-session-config-options session)))

(defun shepherd-current-model (session)
  "Return SESSION's current model value, or nil when unknown."
  (plist-get (shepherd-config-option session "model") :current))

(defun shepherd-config-value (session id)
  "Return SESSION's current value for config option ID, or nil."
  (plist-get (shepherd-config-option session id) :current))

(defun shepherd-model-label (session)
  "Return a short display name for SESSION's current model.
Strips the provider prefix so the mode line stays readable."
  (when-let* ((model (shepherd-current-model session)))
    (let ((slash (cl-position ?/ model :from-end t)))
      (if slash (substring model (1+ slash)) model))))

(defun shepherd-set-config-option (session id value &optional callback)
  "Set SESSION's config option ID to VALUE.
CALLBACK is called with the session once the agent confirms."
  (unless (eq (shepherd-session-status session) 'idle)
    (user-error "Cannot change options while the session is busy"))
  (shepherd--request
   session "session/set_config_option"
   `((sessionId . ,(shepherd-session-id session))
     (configId . ,id)
     (value . ,value))
   (lambda (reply)
     (if-let* ((error (alist-get 'error reply)))
         ;; Report and stop: running the callback would print a success
         ;; message for a change the agent rejected.
         (message "shepherd: could not set %s: %s"
                  id (alist-get 'message error))
       (shepherd--store-config-options
        session (alist-get 'configOptions (alist-get 'result reply)))
       (shepherd--notify session)
       (when callback (funcall callback session))))))

(defun shepherd--refresh-display (session)
  "Redraw SESSION's transcript mode line.
Cheaper than `shepherd--notify', which also runs the turn hook and
would make a cost tick or an option change look like a turn boundary."
  (when (buffer-live-p (shepherd-session-buffer session))
    (with-current-buffer (shepherd-session-buffer session)
      (force-mode-line-update))))

(defun shepherd--process-sentinel (session process event)
  "Mark SESSION as dead when PROCESS reports EVENT.
Without this, a crash or a killed process leaves the outstanding prompt
in the pending table, so `shepherd-busy-p' reports `running' forever
and the row can never settle.

A process that is no longer SESSION's is ignored: `shepherd-restart' kills
the old one after installing the new one, and its \"killed\" event must not
stamp the restarted session as failed.  A session the user stopped is
ignored for the same reason: `shepherd-stop' kills the process on purpose,
and reporting that as a crash would be a lie the user cannot dismiss."
  (when (and (eq process (shepherd-session-process session))
             (memq (process-status process) '(exit signal closed failed))
             (not (memq (shepherd-session-status session) '(error stopped))))
    (let ((code (process-exit-status process)))
      (setf (shepherd-session-status session) 'error
            (shepherd-session-last-error session)
            (format "omp exited (%s%s)%s"
                    (string-trim event)
                    (if (integerp code) (format ", code %d" code) "")
                    (let ((stderr (string-trim (or (shepherd-session-stderr session) ""))))
                      (if (string-empty-p stderr) "" (format ": %s" stderr))))
            (shepherd-session-pending session) (make-hash-table :test #'eq))
      (shepherd--add-notice session
                            (format "omp exited: %s"
                                    (shepherd-session-last-error session)))
      (shepherd--notify session))))

;;; Transcript model

;; The transcript is a list of blocks in the session struct; the buffer is a
;; projection of them.  This split is what makes a closed window harmless: the
;; process writes into blocks, and a view can be rebuilt from them at any time.
;; It also keeps the reader's view stable, because blocks only ever grow at the
;; end and the view re-renders the block that changed rather than the buffer.

(declare-function shepherd-view-block-added "shepherd-transcript" (session block))
(declare-function shepherd-view-block-appended "shepherd-transcript" (session block))
(declare-function shepherd-view-block-finished "shepherd-transcript" (session block))
(declare-function shepherd-view-refresh "shepherd-transcript" (session &optional block))
(declare-function shepherd-view-rebuild "shepherd-transcript" (session))
(declare-function shepherd-insert-plan "shepherd-plan" (&optional session))

(defun shepherd-block-text (block)
  "Return BLOCK's full text.
Chunks are kept in reverse so appending is constant time; this is the one
place that pays for joining them, and only when a block is rendered."
  (or (shepherd-block-text-cache block)
      (setf (shepherd-block-text-cache block)
            (apply #'concat (nreverse (copy-sequence
                                       (shepherd-block-chunks block)))))))

(defun shepherd--apply-text (block text)
  "Append TEXT to BLOCK and invalidate its joined text."
  (setf (shepherd-block-chunks block) (cons text (shepherd-block-chunks block))
        (shepherd-block-text-cache block) nil))

(defun shepherd--replace-block-text (block text)
  "Make TEXT BLOCK's whole body.
Tool progress frames repeat the complete output so far rather than a delta,
so their block is rewritten instead of appended to."
  (setf (shepherd-block-chunks block) (list text)
        (shepherd-block-text-cache block) nil))

(defun shepherd--close-block (session)
  "Mark SESSION's newest block closed, so the next chunk starts a new one.
Returns the closed block, or nil when there was nothing open."
  (when-let* ((block (car (shepherd-session-blocks session))))
    (when (shepherd-block-open block)
      (setf (shepherd-block-open block) nil)
      block)))

(defun shepherd--start-block (session kind &optional title extra)
  "Append a new KIND block to SESSION's transcript and return it.
TITLE is the heading; EXTRA is kind-specific data.  Whatever was still
receiving text is closed first: a tool call ends the answer above it, and
the answer after it starts a fresh block rather than continuing under a
heading that no longer describes it.

The block is not rendered here.  It has no text yet, and rendering it empty
and again once the caller fills it in would draw every prompt and notice
twice; callers render after their text is in place."
  (let* ((previous (shepherd--close-block session))
         (block (shepherd-block--create
                 :id (cl-incf (shepherd-session-next-block-id session))
                 :kind kind :title title :extra extra)))
    ;; A block that is no longer receiving text can be finalised now rather
    ;; than waiting for the idle timer: this is where its markdown gets
    ;; parsed and its initial fold decided.
    (when previous
      (shepherd-view-block-finished session previous))
    (push block (shepherd-session-blocks session))
    block))

(defun shepherd--append-text (session kind text)
  "Append TEXT to SESSION's newest block, opening a KIND block if needed.
An empty chunk opens nothing: the agent sends them (an empty thought before
a tool call is common), and a block created for one renders as a heading
with no body."
  (unless (string-empty-p text)
    (let* ((block (car (shepherd-session-blocks session)))
           (fresh (not (and block (shepherd-block-open block)
                            (eq (shepherd-block-kind block) kind)))))
      (when fresh
        (setq block (shepherd--start-block
                     session kind
                     (pcase kind
                       ('reasoning "Thinking")
                       ('answer "Response")
                       (_ (capitalize (symbol-name kind))))))
        ;; Reasoning is the one kind that starts folded.  It is the agent
        ;; talking to itself, and a turn's transcript is unreadable when
        ;; every chain of thought is open; the heading shows its first line,
        ;; so it is still skimmable without unfolding anything.
        (when (eq kind 'reasoning)
          (setf (shepherd-block-folded block) t)))
      (shepherd--apply-text block text)
      ;; A new block has to be drawn; an existing one only grows, which the
      ;; append path handles without re-rendering.
      (if fresh
          (shepherd-view-block-added session block)
        (shepherd-view-block-appended session block))
      block)))

(defun shepherd--add-notice (session text)
  "Append TEXT to SESSION's transcript as a notice block."
  (let ((block (shepherd--start-block session 'notice nil)))
    (shepherd--apply-text block text)
    (shepherd-view-block-added session block)
    block))

(defun shepherd--truncate-text (text limit)
  "Return TEXT shortened to LIMIT characters, noting how much was cut.
Tool output is unbounded on the wire, so the transcript keeps a readable
prefix rather than letting one result swamp the buffer."
  (if (<= (length text) limit)
      text
    (concat (substring text 0 limit)
            (format "\n… %d more characters" (- (length text) limit)))))

(defun shepherd--start-prompt-block (session text &optional queued)
  "Record TEXT as a prompt in SESSION's transcript.
Used for a live prompt, a queued one and a replayed one, so the transcript
reads the same either way.  QUEUED marks a prompt that has not gone out;
it is set before the row is drawn, because the row shows the marker."
  (let ((block (shepherd--start-block session 'prompt nil)))
    (shepherd--apply-text block text)
    (when queued (setf (shepherd-block-extra block) 'queued))
    (shepherd-view-block-added session block)
    block))


(defconst shepherd-tool-output-limit 4000
  "Characters of a tool call's output kept in the transcript.
Tool output is unbounded on the wire: one `find /` or a failing build can
carry megabytes, and the transcript is a log, not a viewer.")

(defun shepherd--tool-display (blocks)
  "Return (OUTPUT . DIFFS) for a tool call's content BLOCKS.
ACP repeats the command as the first content block, which the heading
already shows, and sends the same result twice (once with a trailing
newline), so the echo is dropped and identical results collapse."
  (let (texts diffs)
    (dolist (block (append blocks nil))
      (pcase (alist-get 'type block)
        ("content"
         (let ((inner (alist-get 'content block)))
           (when (equal (alist-get 'type inner) "text")
             (push (alist-get 'text inner) texts))))
        ("diff"
         (push (list :path (alist-get 'path block)
                     :old (alist-get 'oldText block)
                     :new (alist-get 'newText block))
               diffs))))
    (let* ((texts (nreverse texts))
           ;; The first block echoes the command for execute calls, which the
           ;; heading already states.  It is recognised by its shape rather
           ;; than by position: an edit call's first block is its result, and
           ;; dropping that unconditionally threw away what the call did.
           (texts (if (and (cdr texts) (string-prefix-p "$ " (or (car texts) "")))
                      (cdr texts)
                    texts))
           (results (delete-dups
                     (delq nil (mapcar #'string-trim texts)))))
      (cons (when results (mapconcat #'identity results "\n"))
            (nreverse diffs)))))

(defun shepherd--tool-block (session tool-id)
  "Return SESSION's block for the tool call TOOL-ID, or nil."
  (gethash tool-id (shepherd-session-tool-blocks session)))

(defun shepherd--apply-update (session update)
  "Fold UPDATE into SESSION's transcript."
  (let ((kind (alist-get 'sessionUpdate update)))
    (cond
     ((equal kind "user_message_chunk")
      ;; Replayed prompts carry an ACP text block: `{type: text, text: ...}'.
      (let* ((content (alist-get 'content update))
             (text (or (alist-get 'text content)
                       (and (stringp content) content))))
        (when (and text (not (string-empty-p text)))
          (shepherd--start-prompt-block session text))))
     ((equal kind "agent_message_chunk")
      (let* ((content (alist-get 'content update))
             (text (alist-get 'text content)))
        (when text
          ;; The agent writing counts as activity, so a session it is still
          ;; producing output for cannot sort below an idle one.
          (setf (shepherd-session-last-activity session) (float-time))
          (shepherd--append-text session 'answer text))))
     ((equal kind "agent_thought_chunk")
      (let* ((content (alist-get 'content update))
             (text (alist-get 'text content)))
        (when text

          (shepherd--append-text session 'reasoning text))))
     ((equal kind "tool_call")
      ;; One block per call, keyed by toolCallId, so the progress updates that
      ;; follow land on the call they belong to instead of on whichever tool
      ;; row happens to be newest.
      (let* ((tool-id (alist-get 'toolCallId update))
             (title (or (alist-get 'title update) "tool"))
             (block (shepherd--start-block session 'tool title tool-id)))
        ;; A plist from the start: this slot also carries the call's kind and
        ;; its latest diff, and assigning the bare id here first made
        ;; `plist-get' run on a string.
        (setf (shepherd-block-extra block)
              (list :tool-id tool-id :kind (alist-get 'kind update))
              (shepherd-block-status block) (alist-get 'status update))
        (when tool-id
          (puthash tool-id block (shepherd-session-tool-blocks session)))
        ;; Locations name the files this call touched; keep them so a row can
        ;; jump to the file even when the call reports no diff.
        (dolist (location (append (alist-get 'locations update) nil))
          (let ((path (alist-get 'path location)))
            (when path
              (cl-pushnew path (shepherd-session-locations session)
                          :test #'equal))))
        (shepherd-view-block-added session block)))

     ((equal kind "tool_call_update")
      ;; ACP sends one of these per progress frame, each repeating the whole
      ;; content array.  The block's text is therefore replaced, not appended:
      ;; the frame carries the complete output so far, and appending would
      ;; print the growing output once per frame.
      (let ((block (shepherd--tool-block session (alist-get 'toolCallId update))))
        (when block
          (let* ((display (shepherd--tool-display (alist-get 'content update)))
                 (output (car display))
                 (diffs (cdr display)))
            ;; Diff blocks are whole-file snapshots; keep them on the session
            ;; so a command can open one in diff-mode.  ACP replaces the
            ;; content collection on every update, so the newest per path wins.
            (dolist (diff diffs)
              (when (plist-get diff :path)
                (setf (shepherd-session-diffs session)
                      (cons diff
                            (cl-remove (plist-get diff :path)
                                       (shepherd-session-diffs session)
                                       :key (lambda (d) (plist-get d :path))
                                       :test #'equal)))))
            (when diffs
              (setf (plist-get (shepherd-block-extra block) :diff) (car diffs)))
            (shepherd--replace-block-text
             block (shepherd--truncate-text (or output "")
                                            shepherd-tool-output-limit))
            (setf (shepherd-block-status block) (alist-get 'status update))
            (shepherd-view-refresh session)))))
     ((equal kind "plan")
      ;; omp sends this after each todo update, with the full list, and the
      ;; newest list replaces the previous one wholesale.
      (setf (shepherd-session-plan session)
            (mapcar (lambda (entry)
                      (list :content (alist-get 'content entry)
                            :priority (alist-get 'priority entry)
                            :status (alist-get 'status entry)))
                    (append (alist-get 'entries update) nil)))
      (shepherd-insert-plan session))
     ((equal kind "available_commands_update")
      (setf (shepherd-session-commands session)
            (mapcar (lambda (command)
                      (list :name (alist-get 'name command)
                            :description (alist-get 'description command)))
                    (append (alist-get 'availableCommands update) nil))))
     ((equal kind "usage_update")
      ;; Cost grows during a turn, so this has to refresh the mode line
      ;; rather than wait for the turn to end.
      (setf (shepherd-session-cost session)
            (alist-get 'amount (alist-get 'cost update))
            (shepherd-session-tokens session)
            (alist-get 'used update))
      (shepherd--refresh-display session))
     ((equal kind "config_option_update")
      ;; The agent changed its own options (model, thinking, mode) rather
      ;; than being told to; the payload carries the full option set.
      (shepherd--store-config-options
       session (alist-get 'configOptions update))
      (shepherd--refresh-display session))
     (t nil))))

(defun shepherd--send-raw (session object)
  "Write OBJECT to SESSION's process as one JSON line."
  (let ((process (shepherd-session-process session)))
    (when (process-live-p process)
      (condition-case err
          (process-send-string process (concat (json-serialize object) "\n"))
        (error (message "shepherd: send failed: %S" err))))))

(defun shepherd--request (session method params &optional callback)
  "Send request METHOD with PARAMS to SESSION, calling CALLBACK with the reply."
  (let ((id (cl-incf (shepherd-session-next-id session))))
    (puthash id (cons method (or callback #'ignore))
             (shepherd-session-pending session))
    (shepherd--send-raw
     session `((jsonrpc . "2.0")
               (id . ,id)
               (method . ,method)
               (params . ,params)))
    id))

;;; Session lifecycle

(defun shepherd--spawn-process (session)
  "Create SESSION's omp process and return it.
The process writes its stdout into a hidden buffer that nobody displays:
the transcript is rendered from the session's blocks, so the two must not
be the same buffer.  When they were, `quit-window' with
`kill-buffer-on-exit' killed the transcript, which also killed the session's
only data and left the struct pointing at a dead buffer."
  (let ((name (format "shepherd:%s" (shepherd--short-name session))))
    (setf (shepherd-session-proc-buffer session)
          (generate-new-buffer (format " *%s*" name)))
    (make-process
     :name name
     :buffer (shepherd-session-proc-buffer session)
     ;; Every flag goes after `acp': that subcommand owns them, and
     ;; `--approval-mode' before `acp' is parsed as a global flag with
     ;; different semantics.
     :command (append (list (shepherd-executable) "acp"
                            "--approval-mode"
                            (symbol-name (shepherd-session-approval session)))
                      shepherd-extra-arguments)
     :coding 'utf-8-unix
     :noquery t
     :connection-type 'pipe
     :filter (lambda (_proc chunk)
               (shepherd--process-filter session chunk))
     :sentinel (lambda (proc event)
                 (shepherd--process-sentinel session proc event))
     :stderr (make-pipe-process
              :name (format "%s-stderr" name)
              :noquery t
              :filter (lambda (_proc chunk)
                        (setf (shepherd-session-stderr session)
                              (substring
                               (concat (shepherd-session-stderr session)
                                       chunk)
                               -4000)))))))

(defun shepherd--handshake (session callback session-id &optional method)
  "Initialize SESSION's process, then attach it and call CALLBACK.
SESSION-ID, when given, is the stored session to attach to, using METHOD:
`session/load' replays the conversation, `session/resume' picks it up
without replaying.  METHOD defaults to `session/load'."
  (shepherd--request
   session "initialize"
   `((protocolVersion . ,shepherd--protocol-version)
     (clientInfo . ((name . "shepherd")
                    (version . "0.1.0"))))
   (lambda (reply)
     (if-let* ((error (alist-get 'error reply)))
         (progn
           (setf (shepherd-session-status session) 'error
                 (shepherd-session-last-error session)
                 (alist-get 'message error))
           (shepherd--notify session))
       (shepherd--attach-session session callback session-id method)))))

(defun shepherd-start (directory &optional callback session-id)
  "Start an omp session in DIRECTORY, returning it immediately.
CALLBACK is called with the session once it is ready to take a prompt.
When SESSION-ID is given, the agent resumes that existing session in
DIRECTORY instead of creating a new one, which is how a session survives
an Emacs restart: omp stores transcripts itself, so the id is all that
needs keeping.

A session is usable before its process is ready: prompts sent while it
initialises are queued on the session and flushed by the handshake, so a
command that starts a session can send its first prompt without waiting."
  (let* ((default-directory (file-name-as-directory (expand-file-name directory)))
         ;; Stamp creation: a session opened and not yet prompted is new, and
         ;; with no timestamp it would sort into "Older" below chats used
         ;; months ago.
         (session (shepherd-session--create :cwd default-directory
                                            :id session-id
                                            :status 'starting
                                            :approval shepherd-approval-mode
                                            :last-activity (float-time)))
         (process (shepherd--spawn-process session)))
    (setf (shepherd-session-process session) process)
    ;; A name given in this Emacs survives the session being reopened, which
    ;; is the point of naming it: the store still has the old title.
    (shepherd--restore-rename session)
    (push session shepherd--sessions)
    (shepherd--handshake session callback session-id "session/load")
    session))

(defun shepherd-restart (session approval &optional callback)
  "Restart SESSION's process with APPROVAL, calling CALLBACK when ready.
omp reads `--approval-mode' once, at startup, and exposes no ACP option for
it, so this is the only way to change it.  The conversation is picked up
again with `session/resume', which keeps it without replaying it into the
transcript that is already on screen.

The new process is created before the old one is deleted, so a failure to
spawn leaves the running process in place.  Once spawned it replaces the
slot immediately, which is what stops the old process's death from being
reported as a crash; a failed handshake after that point surfaces as an
error status on the session rather than as a dead transcript."
  (unless (eq (shepherd-session-status session) 'idle)
    (user-error "Cannot change approval mode while the session is busy"))
  (unless (memq approval '(always-ask always-ask-cached write yolo))
    (user-error "Unknown approval mode: %s" approval))
  (let* ((old (shepherd-session-process session))
         ;; Captured before spawning, because spawning installs the new
         ;; process's own buffer in this slot; killing the slot afterwards
         ;; would delete the fresh process's output buffer.
         (old-buffer (shepherd-session-proc-buffer session))
         (session-id (shepherd-session-id session)))
    ;; Set before spawning: `shepherd--spawn-process' reads this slot for its
    ;; `--approval-mode' argument, so spawning first launched omp with the old
    ;; mode while the mode line already claimed the new one.
    (setf (shepherd-session-approval session) approval
          (shepherd-session-pending session) (make-hash-table :test #'eq)
          (shepherd-session-tool-blocks session) (make-hash-table :test #'equal)
          (shepherd-session-status session) 'starting)
    (let ((process (shepherd--spawn-process session)))
      ;; Replace the slot before the old process dies: the sentinel ignores
      ;; events from a process that is no longer SESSION's, and it fires
      ;; synchronously when the old one is deleted.
      (setf (shepherd-session-process session) process))
    (when (process-live-p old) (delete-process old))
    (when (buffer-live-p old-buffer) (kill-buffer old-buffer))
    (shepherd--add-notice session (format "approval mode: %s" approval))
    (shepherd--handshake session callback session-id "session/resume")
    session))

(defun shepherd--attach-session (session callback &optional session-id method)
  "Attach SESSION to SESSION-ID, or create a new one, then call CALLBACK.

Attaching to a stored session uses `session/load' by default: load replays
the conversation as `session/update' notifications, so the transcript is
rebuilt from it, and every replay arrives before the request is answered --
2100 updates landed ahead of the reply on a large session -- which means
nothing else has to wait for them.

METHOD overrides that choice.  A restart passes `session/resume', which
picks the conversation up without replaying it: the blocks it would replay
are already in the transcript, and a second copy is the only thing the user
would see."
  (shepherd--request
   session (if session-id (or method "session/load") "session/new")
   (if session-id
       `((sessionId . ,session-id)
         (cwd . ,(shepherd-session-cwd session))
         (mcpServers . []))
     `((cwd . ,(shepherd-session-cwd session))
       (mcpServers . [])))
   (lambda (reply)
     (cond
      ((alist-get 'error reply)
       (setf (shepherd-session-status session) 'error
             (shepherd-session-last-error session)
             (alist-get 'message (alist-get 'error reply))))
      (t
       (setf (shepherd-session-id session)
             (or (alist-get 'sessionId (alist-get 'result reply)) session-id)
             (shepherd-session-status session) 'idle)
       (shepherd--store-config-options
        session (alist-get 'configOptions (alist-get 'result reply)))
       ;; A stored session's own title comes from the agent's files; a live
       ;; one is named after its first prompt below.
       (when (and session-id (not (shepherd-session-user-titled session)))
         (shepherd--apply-stored-title session session-id))))
     (shepherd--notify session)
     ;; Prompts typed before the process was ready go out now, in order.
     (shepherd--flush-queued session)
     (when callback (funcall callback session)))))

(defun shepherd-busy-p (session)
  "Return non-nil when SESSION is mid-turn.
A prompt request is in flight exactly while a turn runs; see the file
commentary for why no file-based signal is trustworthy."
  (cl-some (lambda (entry) (string= (car entry) "session/prompt"))
           (let (methods)
             (maphash (lambda (_id pair) (push pair methods))
                      (shepherd-session-pending session))
             methods)))

(defun shepherd-send-prompt (session text &optional callback)
  "Send TEXT as the next prompt to SESSION, or queue it.
CALLBACK is called with the session when the turn ends.

Two cases queue instead of sending.  Before the handshake completes there
is no session id yet, so `session/prompt' would be rejected; the prompt is
held on the session and flushed by the handshake.  During a turn, omp
cancels it and starts over on a second `session/prompt', so the text is
held here and flushed when the turn ends.  `shepherd-steer-cancel' takes a
queued prompt back."
  (cond
   ((eq (shepherd-session-status session) 'idle)
    (shepherd--send-prompt-now session text callback))
   (t
    ;; One slot: the newest prompt wins, which is what a single queue entry
    ;; can honestly promise.  The echo says so rather than silently dropping
    ;; the earlier text.
    (when (shepherd-session-queued-steer session)
      (shepherd--add-notice
       session (format "replaced a queued prompt: %s"
                       (shepherd-session-queued-steer session))))
    (setf (shepherd-session-queued-steer session) text)
    (shepherd--start-prompt-block session text t)
    (shepherd--notify session)
    session)))

(defun shepherd-steer-cancel (session)
  "Take back the queued prompt for SESSION, returning it.
The caller re-enters it for editing; nothing is sent."
  (let ((queued (shepherd-session-queued-steer session)))
    (unless queued
      (user-error "Nothing queued for this session"))
    (setf (shepherd-session-queued-steer session) nil)
    (shepherd--drop-queued-echo session)
    (shepherd--notify session)
    queued))

(defun shepherd-steer-edit ()
  "Take back the queued prompt and put it back in the prompt for editing."
  (interactive)
  (let* ((session (shepherd--current-session))
         (text (shepherd-steer-cancel session))
         (edited (read-string "Edit queued prompt: " text)))
    (unless (string-empty-p edited)
      (shepherd-send-prompt session edited))))

(defun shepherd--drop-queued-echo (session)
  "Remove the queued prompt's echo from SESSION's transcript.
The echo was provisional: the prompt never went out, and leaving it in a
transcript that is otherwise a log of what happened would claim it did."
  (let ((blocks (seq-remove (lambda (block)
                              (eq (shepherd-block-extra block) 'queued))
                            (shepherd-session-blocks session))))
    (setf (shepherd-session-blocks session) blocks)
    ;; A rebuild, not a refresh: removing a block from the model leaves its
    ;; text in the buffer, and `shepherd-view-refresh' only redraws one block.
    (shepherd-view-rebuild session)))

(defun shepherd--flush-queued (session)
  "Send SESSION's queued prompt, if the session is ready for it.
Also marks the echo as sent rather than queued, since the flush edits that
block instead of echoing the text a second time."
  (when (and (shepherd-session-queued-steer session)
             (eq (shepherd-session-status session) 'idle)
             (shepherd-session-id session))
    (let ((text (shepherd-session-queued-steer session)))
      (setf (shepherd-session-queued-steer session) nil)
      ;; Clearing the marker has to be drawn, or the row keeps saying
      ;; [queued] for a prompt that has already gone out.
      (let (sent)
        (dolist (block (shepherd-session-blocks session))
          (when (eq (shepherd-block-extra block) 'queued)
            (setf (shepherd-block-extra block) nil)
            (push block sent)))
        (dolist (block (nreverse sent))
          (shepherd-view-refresh session block)))
      (shepherd--send-prompt-now session text nil t))))

(defun shepherd--send-prompt-now (session text &optional callback no-echo)
  "Send TEXT to SESSION immediately, which must be idle.
CALLBACK runs when the turn ends.  Split from `shepherd-send-prompt' so the
queued path can bypass the queue without recursing.  NO-ECHO skips the
transcript echo, for a prompt already shown as queued."
  (unless (eq (shepherd-session-status session) 'idle)
    (user-error "Session is not ready (status: %s)"
                (shepherd-session-status session)))
  (setf (shepherd-session-status session) 'busy
        (shepherd-session-last-activity session) (float-time)
        (shepherd-session-turn-started session) (float-time)
        ;; A new turn starts with a clean slate of the files it touches.
        (shepherd-session-locations session) nil)
  (when (and (not (shepherd-session-title session))
             (not (shepherd-session-user-titled session)))
    (setf (shepherd-session-title session) (shepherd-provisional-title text)))
  ;; Record the question here rather than in the command that sent it, so
  ;; every entry point -- the transcript, the list, and the project command
  ;; -- leaves the prompt visible above its answer.
  (unless no-echo
    (shepherd--start-prompt-block session text))
  (shepherd--notify session)
  (shepherd--request
   session "session/prompt"
   `((sessionId . ,(shepherd-session-id session))
     (prompt . [((type . "text") (text . ,text))]))
   (lambda (reply)
     (cond
      ((alist-get 'error reply)
       (setf (shepherd-session-status session) 'error
             (shepherd-session-last-error session)
             (alist-get 'message (alist-get 'error reply))))
      (t
       (setf (shepherd-session-status session) 'idle
             (shepherd-session-turn-started session) nil)))
     ;; Nothing more streams into the turn's last block, so it can be
     ;; finalised: fontified as markdown, folded if it is tool output.
     (when-let* ((block (shepherd--close-block session)))
       (shepherd-view-block-finished session block))
     (shepherd--notify session)
     (run-hook-with-args 'shepherd-turn-finished-hook session)
     ;; A held prompt goes out now, while the session is idle.
     (shepherd--flush-queued session)
     (when callback (funcall callback session)))))

(defun shepherd-stop (session)
  "Stop SESSION's process and drop it from the list.
The transcript blocks are kept: the session row is removed, but a view that
is still open keeps showing the conversation that happened."
  ;; The status is set before the process dies so the sentinel treats the
  ;; kill as intended rather than as a crash; it checks the status when it
  ;; runs, and deleting the process runs it synchronously.
  (setf (shepherd-session-status session) 'stopped)
  (when-let* ((process (shepherd-session-process session)))
    (when (process-live-p process)
      (delete-process process)))
  (let ((buffer (shepherd-session-proc-buffer session)))
    (when (buffer-live-p buffer) (kill-buffer buffer)))
  (setq shepherd--sessions
        (delq session shepherd--sessions))
  (shepherd--notify session))

(defun shepherd--notify (session)
  "Run `shepherd-turn-hook' for SESSION, with its view current when open.
The hook receives the buffer it should update and is run in it, but the
view is optional: with no window open there is nothing to redraw, and the
process keeps writing to blocks regardless."
  (let ((buffer (shepherd-session-buffer session)))
    (if (buffer-live-p buffer)
        (with-current-buffer buffer
          (run-hook-with-args 'shepherd-turn-hook session))
      (run-hook-with-args 'shepherd-turn-hook session))))

;;; Titles

;; A session with no name is a session you cannot find again, and omp's
;; `session/list' reply carries no title: only ids, directories and
;; timestamps.  The names exist in the transcripts themselves, as a `title'
;; record at the head of each jsonl file, so they have to be read from there.
;;
;; Three sources, in order: a name the user gave, the agent's own stored
;; title, then the first line of the first prompt.  The provisional title is
;; what makes a brand new session identifiable in the list before the agent
;; has had a turn to name it.

(defconst shepherd-title-limit 40
  "Characters kept from a prompt in a provisional session title.
Long enough to tell two prompts apart, short enough for a list row.")

(defun shepherd-provisional-title (text)
  "Return TEXT's first non-blank line, clipped, as a session title."
  (let* ((line (or (cl-find-if (lambda (line) (not (string-empty-p (string-trim line))))
                                (split-string (or text "") "\n"))
                   ""))
         (trimmed (string-trim line)))
    (if (> (length trimmed) shepherd-title-limit)
        (concat (substring trimmed 0 shepherd-title-limit) "…")
      trimmed)))

(defun shepherd-session-label (session)
  "Return SESSION's display name.
Falls back to the directory's name before the first prompt has been sent."
  (or (shepherd-session-title session)
      (shepherd--short-name session)))

(defvar shepherd--session-file-cache nil
  "Cached (SESSION-ID . FILE) alist for the agent's store.
Building it walks every project directory once; doing that per session id
made listing 50 sessions take most of a second.")

(defvar shepherd--session-file-stamp 0
  "Float time `shepherd--session-file-cache' was built.")

(defcustom shepherd-session-index-seconds 30
  "How long the session id -> file index stays usable.
The store gains a file whenever a session starts, including one this Emacs
did not start, so an index that never expires silently loses every session
created after it was built: no stored title, no first-prompt fallback, and
a switcher row showing nothing but an id."
  :type 'number)

(defun shepherd--session-file-index (&optional refresh)
  "Return an alist of session id to transcript file under the store.
The id is the file name's tail after the last underscore, which is what omp
writes; nothing else identifies the session.
REFRESH rebuilds the index instead of reading it, and a stale index is
rebuilt too: the store gains a file whenever any session starts."
  (if (and (not refresh)
           shepherd--session-file-cache
           (< (- (float-time) shepherd--session-file-stamp)
              shepherd-session-index-seconds))
      shepherd--session-file-cache
    (setq shepherd--session-file-cache
          (let ((root (file-name-as-directory (expand-file-name
                                               shepherd-sessions-root)))
                index)
            (dolist (project (ignore-errors (directory-files root t "\\`[^.]" t)))
              (when (file-directory-p project)
                (dolist (file (ignore-errors (directory-files project t "\\.jsonl\\'" t)))
                  (let* ((base (file-name-nondirectory file))
                         (underscore (cl-position ?_ base :from-end t)))
                    (when underscore
                      (let ((id (substring base (1+ underscore) -6)))
                        (unless (assoc id index)
                          (push (cons id file) index))))))))
            index)
          shepherd--session-file-stamp (float-time))
    shepherd--session-file-cache))

(defun shepherd--session-file (session-id)
  "Return the transcript file omp stores for SESSION-ID, or nil.
A miss rebuilds the index once before giving up: the id can belong to a
session that started after the index was built, and reporting no file for
it would cost that session its name for the rest of the Emacs session."
  (when (and session-id (stringp session-id) (not (string-empty-p session-id))
             (not (string-match-p "[/\\]" session-id)))
    (or (cdr (assoc session-id (shepherd--session-file-index)))
        (cdr (assoc session-id (shepherd--session-file-index t))))))

(defun shepherd--read-session-head (file &optional from end)
  "Return FILE's text between FROM and END, defaulting to its first block."
  (when (file-regular-p file)
    (with-temp-buffer
      (insert-file-contents file nil (or from 0) end)
      (buffer-string))))

(defun shepherd--first-prompt-title (file)
  "Return a title taken from FILE's first user message, or nil.
A stored session usually has no `title' record: omp leaves the field empty
and interesting names come from a client that generates them.  The first
thing the user asked is the next best name, and it is already in the file."
  (let ((lines (split-string (or (shepherd--read-session-head file 0 65536) "")
                             "\n" t)))
    (cl-loop for line in lines
             for record = (condition-case nil
                              (json-parse-string line :object-type 'alist
                                                       :null-object nil
                                                       :false-object nil)
                            (error nil))
             when (equal (alist-get 'type record) "message")
             when (equal (alist-get 'role (alist-get 'message record)) "user")
             return (shepherd-provisional-title
                     (mapconcat (lambda (block)
                                  (or (alist-get 'text block) ""))
                                (append (alist-get 'content
                                                   (alist-get 'message record))
                                        nil)
                                " ")))))

(defun shepherd--title-record (file)
  "Return the non-empty `title' record at FILE's head, or nil."
  (when-let* ((head (shepherd--read-session-head file 0 4096))
              (line (car (split-string head "\n")))
              (record (condition-case nil
                          (json-parse-string line :object-type 'alist
                                                   :null-object nil
                                                   :false-object nil)
                        (error nil))))
    (when (equal (alist-get 'type record) "title")
      (let ((title (alist-get 'title record)))
        (and (stringp title) (not (string-empty-p title)) title)))))

(defun shepherd-stored-title (session-id)
  "Return a display name for SESSION-ID from the agent's store, or nil.
Prefers the `title' record omp wrote, and falls back to the first user
message.  Only the head of the file is read: the record is its first line,
and these files run to tens of megabytes.

The fallback matters more than it looks: omp leaves the title empty unless
something names the session, so a store full of chats otherwise shows as a
column of ids."
  (when-let* ((file (shepherd--session-file session-id)))
    (or (shepherd--title-record file)
        (shepherd--first-prompt-title file))))

(defun shepherd--apply-stored-title (session session-id)
  "Set SESSION's title from SESSION-ID's stored record, if it has one.
Does nothing when the user named the session, which outranks the agent."
  (when-let* ((title (shepherd-stored-title session-id)))
    (unless (shepherd-session-user-titled session)
      (setf (shepherd-session-title session) title))))

(defcustom shepherd-names-file
  (expand-file-name "shepherd-names.el" user-emacs-directory)
  "File where session names given here are saved.
omp's store is the agent's, and rewriting its transcript to rename a
conversation is not something a client should do, so a name given here is
kept here.  It has to outlive Emacs: a name that vanishes at exit puts the
session back among the unnamed ones, which is the whole problem names are
for."
  :type 'file)

(defvar shepherd--renamed (make-hash-table :test #'equal)
  "Session id -> a name the user gave it.
Loaded from `shepherd-names-file' and written back on every change.")

(defun shepherd--load-names ()
  "Read saved session names into `shepherd--renamed'."
  (when (file-readable-p shepherd-names-file)
    (condition-case err
        (with-temp-buffer
          (insert-file-contents shepherd-names-file)
          (dolist (pair (read (current-buffer)))
            (when (and (consp pair) (stringp (car pair)) (stringp (cdr pair)))
              (puthash (car pair) (cdr pair) shepherd--renamed))))
      (error
       ;; A damaged file costs the names, not the client; saying so once is
       ;; better than signalling from `require'.
       (display-warning 'shepherd
                        (format "Could not read %s: %s"
                                shepherd-names-file (cadr err))
                        :warning)))))

(defun shepherd--save-names ()
  "Write `shepherd--renamed' to `shepherd-names-file'."
  (condition-case err
      (with-temp-file shepherd-names-file
        (let (pairs)
          (maphash (lambda (id name) (push (cons id name) pairs)) shepherd--renamed)
          (prin1 (seq-sort (lambda (a b) (string< (car a) (car b))) pairs)
                 (current-buffer))
          (insert "\n")))
    (error
     (display-warning 'shepherd
                      (format "Could not save %s: %s"
                              shepherd-names-file (cadr err))
                      :warning))))

(shepherd--load-names)

(defun shepherd-rename-session (session name)
  "Name SESSION NAME, which outranks the agent's automatic title."
  (interactive
   (let ((session (shepherd--current-session)))
     (list session
           (read-string "Session name: "
                        (or (shepherd-session-title session) "")))))
  (if (string-empty-p (string-trim name))
      ;; Clearing the name returns the session to the agent's own title.
      (progn
        (setf (shepherd-session-user-titled session) nil)
        (remhash (shepherd-session-id session) shepherd--renamed)
        (setf (shepherd-session-title session) nil)
        (shepherd--apply-stored-title session (shepherd-session-id session)))
    (let ((trimmed (string-trim name)))
      (setf (shepherd-session-title session) trimmed
            (shepherd-session-user-titled session) t)
      (puthash (shepherd-session-id session) trimmed shepherd--renamed)))
  (shepherd--save-names)
  (shepherd--notify session)
  (shepherd-session-title session))

(defun shepherd--restore-rename (session)
  "Apply a rename this Emacs session remembers for SESSION."
  (when-let* ((name (gethash (shepherd-session-id session) shepherd--renamed)))
    (setf (shepherd-session-title session) name
          (shepherd-session-user-titled session) t)))

;;; Persistence

(defvar shepherd-list-timeout 5
  "Seconds to wait for the agent's session list.
The agent answers in well under a second in practice, so this only bounds
a misbehaving binary and stays short enough to sit behind a completion
prompt.")

(defun shepherd-agent-sessions (&optional timeout)
  "Ask the agent for every session it has stored, as a list of plists.
Uses a throwaway `omp acp' process: the list lives in omp's own store, so
asking it is the only way to see sessions started outside Emacs.  The
exchange is synchronous, since the caller is a completion table and
cannot wait on a callback.

Both requests are written up front; omp handles them in order, so there
is no need to wait for the initialize reply before asking for the list."
  (let* ((timeout (or timeout shepherd-list-timeout))
         (buffer (generate-new-buffer " *shepherd-list*"))
         (result nil)
         process)
    (setq process
          (make-process
           :name "shepherd-list"
           :buffer buffer
           :command (append (list (shepherd-executable) "acp"
                                  "--approval-mode" "always-ask")
                            shepherd-extra-arguments)
           :coding 'utf-8-unix
           :noquery t
           :connection-type 'pipe
           :filter (lambda (_proc chunk)
                     (setq result
                           (shepherd--consume-list-chunk buffer chunk result)))))
    (unwind-protect
        (progn
          (shepherd--send-to-process
           process (list (cons 'jsonrpc "2.0") (cons 'id 1)
                         (cons 'method "initialize")
                         (cons 'params
                               (list (cons 'protocolVersion shepherd--protocol-version)
                                     (cons 'clientInfo
                                           (list (cons 'name "shepherd")
                                                 (cons 'version "0.1.0")))))))
          (shepherd--send-to-process
           process (list (cons 'jsonrpc "2.0") (cons 'id 2)
                         (cons 'method "session/list") (cons 'params nil)))
          (let ((deadline (+ (float-time) timeout)))
            (while (and (null result) (< (float-time) deadline)
                        (process-live-p process))
              (accept-process-output process 0.05))))
      (when (process-live-p process) (delete-process process))
      (kill-buffer buffer))
    result))

(defun shepherd--consume-list-chunk (buffer chunk result)
  "Parse CHUNK from BUFFER into RESULT, returning the new session list.

Consume only text up to the last newline.  A `^.*$' walk also matches at
`point-max', so it would treat an unterminated trailing line -- a reply
split across reads, and a 50-session list is far over one read -- as a
complete message and delete it, losing the reply entirely."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (insert chunk))
      (goto-char (point-min))
      (let ((complete (save-excursion
                        (goto-char (point-max))
                        (when (search-backward "\n" nil t)
                          (1+ (point))))))
        (when complete
          (while (< (point) complete)
            (let ((line (buffer-substring-no-properties
                         (point) (line-end-position))))
              (forward-line 1)
              (unless (string-empty-p (string-trim line))
                (setq result (shepherd--collect-list-line line result)))))
          (delete-region (point-min) complete))))
    result))

(defun shepherd--collect-list-line (line result)
  "Return sessions parsed from LINE, or RESULT unchanged.
Only the `session/list' reply carries a sessions array, so every other
line is ignored.

The reply has no titles, so each entry's title is read from the agent's
transcript file.  A rename made in this Emacs wins over both, since it is
the only name the user chose."
  (let ((message (condition-case nil
                     (json-parse-string line :object-type 'alist
                                             :null-object nil
                                             :false-object nil)
                   (error nil))))
    (if-let* ((sessions (alist-get 'sessions (alist-get 'result message))))
        ;; JSON arrays parse as vectors, so convert before walking.
        (mapcar (lambda (entry)
                  (let ((id (alist-get 'sessionId entry)))
                    (list :id id
                          :cwd (alist-get 'cwd entry)
                          :title (or (gethash id shepherd--renamed)
                                     (shepherd-stored-title id)
                                     "")
                          :local nil
                          :updated (shepherd--parse-timestamp
                                    (alist-get 'updatedAt entry))
                          :count (alist-get 'messageCount
                                            (alist-get '_meta entry)))))
                (append sessions nil))
      result)))

(defun shepherd--parse-timestamp (stamp)
  "Turn an ISO8601 STAMP into a float time, or 0 when unparsable."
  (if (and stamp (stringp stamp))
      (condition-case nil
          (float-time (date-to-time stamp))
        (error 0))
    0))

(defun shepherd--send-to-process (process object)
  "Write OBJECT to PROCESS as one JSON line."
  (when (process-live-p process)
    (process-send-string process (concat (json-serialize object) "\n"))))

(defvar shepherd--recorded-cache nil
  "Cached session list, so one command spawns at most one agent process.
Bound to nil by the command that needs the list.")

(defcustom shepherd-recorded-cache-seconds 30
  "How long a fetched session list stays usable.
`session/list' costs one short-lived agent process, so a completion table
cannot repeat it; but the list must also reflect a session started since,
which is why this expires rather than living for the Emacs session."
  :type 'number)

(defvar shepherd--recorded-stamp 0
  "Float time the cached session list was fetched.")

(defun shepherd--recorded-cached ()
  "Return the cached session list if it is still fresh, else nil.
Never fetches: callers on a redisplay path must not spawn a process."
  (and shepherd--recorded-cache
       (< (- (float-time) shepherd--recorded-stamp)
          shepherd-recorded-cache-seconds)
       shepherd--recorded-cache))

(defun shepherd-recorded (&optional refresh)
  "Return the agent's stored sessions, newest first.
omp owns the transcripts and reports them over `session/list', so that is
the only source: a second, Emacs-side record would drift, keep offering
sessions deleted from omp's store, and overwrite the agent's timestamps.
Pass REFRESH to bypass the cache."
  (if (and (not refresh) (shepherd--recorded-cached))
      shepherd--recorded-cache
    (setq shepherd--recorded-cache
          (condition-case err
              (sort (shepherd-agent-sessions)
                    (lambda (a b)
                      (> (or (plist-get a :updated) 0)
                         (or (plist-get b :updated) 0))))
            (error
             (message "shepherd: could not list the agent's sessions: %s"
                      (cadr err))
             nil))
          shepherd--recorded-stamp (float-time))
    shepherd--recorded-cache))

(provide 'shepherd-core)
;;; shepherd-core.el ends here
