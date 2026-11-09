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
  `M-x omp-sessions-new` with a directory) and open its transcript.
- `M-x omp-sessions-list` — a buffer of every session, busy ones first, with
  turn state and accumulated cost.
- `M-x omp-sessions-send` in a transcript buffer, or `s` in the list buffer,
  sends a prompt.
- `M-x omp-sessions-send-to-project` starts a session and sends a prompt in
  one step.

In the sessions list: `RET` opens a transcript, `k` stops a session, `g`
refreshes.

## Configuration

```elisp
(setq omp-sessions-executable "/opt/homebrew/bin/omp")   ; default: search exec-path, then mise
(setq omp-sessions-extra-arguments '("--profile" "work")) ; passed before `acp'
```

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

Prototype. It speaks ACP v1 over newline-delimited JSON-RPC on stdio, streams
assistant text, thoughts, tool-call titles, usage and cost, and answers
permission requests by cancelling them — it will not approve edits on your
behalf. Not yet done: resuming existing sessions, editing transcripts,
model/mode switching, and a text-property transcript rendering.
