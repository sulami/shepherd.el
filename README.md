# shepherd

A small, project-aware Emacs client for [omp](https://github.com/can1357/oh-my-pi),
roughly what Zen is to the desktop: start sessions in project roots, talk to them
from a buffer, and see at a glance which session is mid-turn.

Emacs owns each `omp acp` child process, so turn state is exact rather than
inferred from files on disk.

## Usage

```elisp
(add-to-list 'load-path "/path/to/shepherd")
(require 'shepherd)
```

- `M-x shepherd-new` — start a session in the current project root (or
  `M-x shepherd-new` with a directory) and open its transcript.  The root
  comes from `projectile-project-root` when projectile is loaded, then
  `project-current`, then the directory itself.
- `M-x shepherd-switch` — go to any session, live or stored, from one
  completion table.  A live one opens; a stored one is resumed in its own
  directory with its history replayed.  This is the command to reach for
  when you do not remember which buffer a chat was in.
- `M-x shepherd-list` — a buffer of the live sessions, grouped by
  attention and then by day, with turn state, title, directory, model,
  approval mode, cost and a live elapsed timer.
- `M-x shepherd-resume` — the stored-sessions-only path, kept for when
  the list is what you want.
- `M-x shepherd-send` in a transcript buffer sends a prompt.
- `M-x shepherd-send-to-project` starts a session and sends a prompt in
  one step.
- `M-x shepherd-rename-session` names the current session.  A name given
  here outranks the agent's own title.
- `M-x shepherd-switch-model`, `shepherd-switch-thinking`,
  `shepherd-switch-mode` change the model, thinking level and agent mode,
  completing over the agent's own lists.
- `M-x shepherd-switch-approval` restarts the session's process under a
  different `--approval-mode`.  omp has no ACP option for it, so this is
  the only way; the conversation is picked up with `session/resume` and
  nothing is replayed.

Both modes are in evil's normal state, and every command is on a `C-c`
prefix so that movement, operators and a `SPC` leader behave exactly as they
do everywhere else.  The only exceptions are keys evil leaves free:
in the transcript `TAB` folds and `S-TAB` folds everything; in the list
`RET` opens the session at point.

In the sessions list: `RET` opens, `C-c s` switches over everything live or
stored, `C-c r` resumes a stored session, `C-c R` renames, `C-c a` changes
the approval mode, `C-c k` stops a session, `C-c g` refreshes.

In a transcript: `C-c C-c` sends a prompt (typing `/` on its own completes
the agent's slash commands), `C-c m` switches the model, `C-c t` the
thinking level, `C-c M` the agent mode, `C-c a` the approval mode, `C-c r`
renames, `C-c d` opens the agent's edit diff, `C-c D` the repo's own diff,
`C-c o` visits the file the turn touched, `C-c s` takes back a queued
prompt, `C-c n`/`C-c b` jump between prompts, `TAB` folds the block at
point, `S-TAB` folds or unfolds all of them, `C-c l` shows the session
list, `C-c g` refreshes it, `C-c q` buries the transcript.

A prompt sent while a turn is running is queued, not sent: ACP has no
steering, and a second `session/prompt` mid-turn makes omp cancel the
running turn.  The queued text goes out when the turn ends, and the row
that shows it says `[queued]`.  A prompt typed before the process has
finished its handshake is queued the same way and flushed by it.

## The transcript

The transcript is a list of blocks on the session, and the buffer is a
projection of them.  That split is what makes closing a window harmless:
the process keeps appending to blocks whether or not anything displays
them, so a closed view loses nothing and reopening it rebuilds the
conversation without asking the agent to replay it.

Rendering follows Zen rather than the default Emacs look:

- A prompt is a tinted block with an accent edge down its left side, so a
  question is recognisable at a glance without reading it.
- Reasoning is a grey row folded to a one-line preview of what the agent
  is thinking.  It is the agent talking to itself; a turn is unreadable
  when every chain of thought is open.
- A tool call is a heading — its kind and title — with monospace output.
  Any output at all arrives folded, because a command that printed
  anything is already taller than its own heading.
- The answer is the only prose, and it is rendered as markdown: headings,
  emphasis, lists, inline code and fenced blocks all get faces.

Markdown is parsed only once a block has stopped growing — on a short idle
timer during a turn, and at the end of it.  Parsing mid-word produces
garbage (half a code fence turns the rest of the answer into a literal
block), so the streaming text is plain and settled text is rendered.

Reasoning and prompt colours come from the `shepherd-reasoning`,
`shepherd-prompt`, `shepherd-prompt-edge` and `shepherd-tool` faces.
They deliberately do not inherit font-lock faces: themes disagree about
those, and leuven paints `font-lock-doc-face` green.

The mode line shows turn state, the session's title, agent mode, model,
thinking level, approval mode, a live timer and the session's cost.

The transcript is read-only, so evil's editing commands (`i`, `d`, `o`) do
nothing there -- `special-mode` maps them to `ignore` -- which is intended:
it is a log, and prompts go through `C-c C-c`.

## Titles

A session with no name is a session you cannot find again, and omp's
`session/list` reply carries no title: only ids, directories and
timestamps.  Names are resolved in three steps, in order:

1. a name given with `shepherd-rename-session`, saved to
   `shepherd-names-file` so it survives Emacs exiting,
2. the `title` record omp writes at the head of the session's jsonl,
3. the first thing you asked in that session.

Only the head of the file is read; these files run to tens of megabytes.
The id-to-file index behind this expires after 30 seconds and rebuilds on a
miss, so a session started after Emacs last looked — by another client, or
by omp directly — still gets its name.

The transcript buffer is named after the same title, `*shepherd: <title>*`,
and follows it: a new session says `(new)` until its first prompt names it,
a stored one shows the name it had on disk, and a rename updates the buffer.
A column of directories in the buffer list says nothing about which chat is
which; the title is the only thing that does.

## Approvals

omp asks before running commands, and a client that ignores the request
hangs the turn.  `shepherd-permission-action` controls the answer:

- `ask` (default) — a `y-or-n-p` prompt names the tool and the project
- `approve` — allow once, no prompt
- `cancel` — reject immediately

`shepherd-approval-mode` is what new sessions are started with, and is
passed to omp as `--approval-mode`: `yolo` (default), `write`,
`always-ask-cached` or `always-ask`.

`yolo` is the default because the point of the tool is to run sessions,
not to answer a prompt per command.  `write` keeps commands asking while
writes go through; `always-ask` denies file writes itself in omp 18
without sending a request, so a client cannot approve them.

## Configuration

```elisp
(setq shepherd-executable "/opt/homebrew/bin/omp")       ; default: search exec-path, then mise
(setq shepherd-approval-mode 'yolo)                     ; what new sessions start with
(setq shepherd-permission-action 'approve)              ; answer yes automatically
(setq shepherd-extra-arguments '("--model" "@tiny"))      ; appended after `acp'
(setq shepherd-sessions-root "~/.omp/agent/sessions")   ; where titles and costs are read
(setq shepherd-names-file "~/.emacs.d/shepherd-names.el") ; names given here
```

Extra arguments go **after** `acp`, which is where the subcommand parses
its own flags.

`shepherd-turn-hook` runs on every turn boundary with the session and its
buffer current, which is where extra UI belongs.  `shepherd-turn-finished-hook`
fires once per turn, after the status is back to idle.

## How turn state works

`session/prompt` resolves only when the turn ends, and its result carries
`stopReason`. So a session is mid-turn exactly while a prompt request is
outstanding, and that outstanding request is the state the list and mode line
render.

The obvious alternatives do not work: omp appends to the transcript file while
a turn runs, and the `.lock.os` files beside it are left behind by finished
sessions, so neither distinguishes busy from idle.

## Scope

Speaks ACP v1 over newline-delimited JSON-RPC on stdio.  Streams assistant
text, thoughts and tool calls into foldable blocks; renders answers as
markdown; shows and changes the agent's model, thinking level, mode and
approval mode; displays the agent's plan; completes its slash commands;
queues prompts sent mid-turn or before attach; renders edit diffs in
`diff-mode`; rebuilds a resumed session's history; and reconstructs the agent /
subagent / advisor cost split from omp's session files, showing it only when it
reconciles with the total ACP reports.

Not yet done: editing transcripts, inline image display, and syntax
highlighting inside fenced code blocks (the blocks are tagged, but the
highlighter is not wired up).
