# omp-sessions

A small, project-aware Emacs client for [omp](https://github.com/can1357/oh-my-pi),
roughly what Zen is to the desktop: start sessions in project roots, talk to them
from a buffer, and see at a glance which session is mid-turn.

Emacs owns each `omp acp` child process, so turn state is exact rather than
inferred from files on disk.

## Usage

```elisp
(add-to-list 'load-path "/path/to/omp-sessions")
(require 'omp-sessions)
```

- `M-x omp-sessions-new` — start a session in the current project root (or
  `M-x omp-sessions-new` with a directory) and open its transcript.  The root
  comes from `projectile-project-root` when projectile is loaded, then
  `project-current`, then the directory itself.
- `M-x omp-sessions-list` — a buffer of every session, busy ones first, with
  turn state and accumulated cost.
- `M-x omp-sessions-send` in a transcript buffer, or `s` in the list buffer,
  sends a prompt.
- `M-x omp-sessions-send-to-project` starts a session and sends a prompt in
  one step.
- `M-x omp-sessions-switch-model` changes the model for the current session,
  completing over the agent's own list.
- `M-x omp-sessions-switch-thinking` does the same for the thinking level.
- `M-x omp-sessions-switch-mode` switches between `default`, which runs
  tools, and `plan`, which drafts a plan first.
- `M-x omp-sessions-resume` reopens any session omp has stored, in its
  project directory, with the conversation replayed into the transcript.
  The list comes from the agent's own `session/list`, so it includes
  sessions started outside Emacs, and it refreshes each time the command
  runs.

In the sessions list: `RET` opens a transcript, `r` resumes a recorded
session, `k` stops a session, `g` refreshes.  Sessions are grouped by
attention and then by day, with a live elapsed timer on running ones.

In a transcript: `RET`/`i` sends a prompt (typing `/` on its own completes
the agent's slash commands), `m` switches the model, `t` the thinking
level, `M` the agent mode, `d` opens the agent's edit diff, `D` the repo's
own diff, `o` visits the file the turn touched, `C-c s` takes back a
queued prompt, `TAB` folds the section at point, `S-TAB` folds or unfolds
all of them, `q` buries it.

A prompt sent while a turn is running is queued, not sent: ACP has no
steering, and a second `session/prompt` mid-turn makes omp cancel the
running turn.  The queued text goes out when the turn ends.

The transcript groups streamed output into sections — reasoning, response,
tool calls — so `TAB` can collapse a long chain of thought down to its
heading while leaving the answer visible.

Reasoning renders in a muted grey and your own prompts get a tinted, bold
background, via the `omp-sessions-reasoning` and `omp-sessions-prompt`
faces.  They deliberately do not inherit font-lock faces: themes disagree
about those, and leuven paints `font-lock-doc-face` green.

The mode line shows turn state, agent mode, model, thinking level and the
session's cost, and stays live while a turn runs.

Both modes use evil's Emacs state, so a global `evil-mode` does not
shadow those keys.

## Approvals

omp asks before running commands or writing files, and a client that
ignores the request hangs the turn.  `omp-sessions-permission-action`
controls the answer:

- `ask` (default) — a `y-or-n-p` prompt names the tool and the project
- `approve` — allow once, no prompt
- `cancel` — reject immediately

`omp-sessions-approval-mode` is passed to omp as `--approval-mode`:
`write` (default), `always-ask`, `always-ask-cached` or `yolo`.

Note that omp 18 only asks about shell commands.  Under `always-ask` it
denies file writes itself without sending a request, so a client cannot
approve them; `write` is the default for that reason.

## Configuration

```elisp
(setq omp-sessions-executable "/opt/homebrew/bin/omp")   ; default: search exec-path, then mise
(setq omp-sessions-approval-mode 'write)                  ; ask less
(setq omp-sessions-permission-action 'approve)            ; answer yes automatically
(setq omp-sessions-extra-arguments '("--model" "@tiny"))  ; appended after `acp'
```

Extra arguments go **after** `acp`, which is where the subcommand parses
its own flags.

`omp-sessions-turn-hook` runs on every turn boundary with the session and its
buffer current, which is where extra UI belongs.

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
text, thoughts and tool calls into foldable sections; shows and changes the
agent's model, thinking level and mode; displays the agent's plan; completes
its slash commands; queues prompts sent mid-turn; renders edit diffs in
`diff-mode`; replays a resumed session's history; and reconstructs the agent /
subagent / advisor cost split from omp's session files, showing it only when it
reconciles with the total ACP reports.

Not yet done: editing transcripts, a text-property rendering of the transcript
(it is plain streamed text), and inline image display.
