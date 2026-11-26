# shepherd

A small, project-aware Emacs client for [omp](https://github.com/can1357/oh-my-pi):
start sessions in project roots, talk to them from a buffer, and see at a
glance which session is mid-turn.

Emacs owns each `omp acp` child process, so turn state is exact rather than
inferred from files on disk.

## Usage

Requires Emacs 29.1 or newer, `magit-section` 4.0 or newer (also included in
Magit), and `markdown-mode` 2.7 or newer. Install both packages before loading
shepherd; Markdown rendering and heading navigation use `markdown-mode`.

```elisp
(add-to-list 'load-path "/path/to/shepherd")
(require 'shepherd)
```

- `M-x shepherd-new` — ask where to start, then start a session there and
  open its transcript.  The prompt completes over projectile's known
  projects, starting at the current project root, so the common case is a
  single `RET`; any other directory can still be typed.  Called with a
  directory it does not ask.  The root comes from `projectile-project-root`
  when projectile is loaded, then `project-current`, then the directory
  itself.
- `M-x shepherd-new-in-project` — start in the current project and open its
  transcript without asking for a directory. Uses the same Projectile-first
  discovery, falling back to `project-current` and the current directory.
- `M-x shepherd-switch` — go to any session, live or stored, from one
  completion table.  A live one opens; a stored one is resumed in its own
  directory with its history replayed.  This is the command to reach for
  when you do not remember which buffer a chat was in.
- `M-x shepherd-list` — live and stored sessions together in collapsible
  date groups, with turn state, title, directory, model, approval mode and
  cost. Running rows show elapsed time inside the status, e.g. `running (3m)`.
  A session whose turn ended while its transcript was not on screen is drawn
  unread: its title is highlighted until you look at it.
- `M-x shepherd-resume` — the stored-sessions-only path, kept for when
  the list is what you want.
- `M-x shepherd-send` in a transcript buffer sends a prompt.
- `M-x shepherd-stop-turn` stops the turn that transcript is running,
  leaving its process alive (`C-c C-k`). In error state, it reconnects the
  same conversation instead, without sending queued text.
- `M-x shepherd-delete-session` permanently deletes a session after confirmation:
  the current transcript, the selected live or stored list row, or a session
  chosen with completion elsewhere (`C-c C-x` in transcripts, `d` in the list).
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
- `M-x shepherd-mcp-add` declares an MCP server for sessions started from
  now on: a stdio command with its arguments and environment, or an
  http/sse URL with headers.  `M-x shepherd-mcp-remove` takes one back
  out.  See [MCP servers](#mcp-servers).

Conversation and activity buffers use the session's working directory as
`default-directory`. Project commands such as `projectile-find-file` therefore
use the session's project, including when its directory is below the project
root. Sessions outside a project retain Projectile's normal project-selection
behavior.

The sessions list, conversation and activity views are read-only, suppress line
numbers even with `global-display-line-numbers-mode`, and use Evil's normal
state. Transcript commands use a `C-c` prefix so movement, operators and a `SPC`
leader keep working. `C-c A` opens the selected turn's activity. In the activity
view, `TAB` toggles a detail block and `S-TAB` toggles the rendered foldable blocks
without changing other turns. `C-c b` returns to the conversation; `q` closes
the activity window without stopping the session.

The sessions list uses real Magit sections: the current row is highlighted,
groups fold, and selection and fold state survive refreshes and reopening.
Its header shows the main actions; `?` displays help.

A row is drawn unread when its turn ended while the transcript was not on
screen — no window showing it, its window not selected, or its frame without
focus. The title carries the `shepherd-unread` face rather than a marker
column, since a marker would be blank in every read row. Looking at the
transcript clears the mark, whether by opening it or by switching to a window
that already shows it; a new turn clears it too, because a queued prompt goes
out the moment the previous turn ends and a session that keeps working must
not read as unread while it is busy. `m` clears a row by hand and
`M-x shepherd-mark-all-read` clears all of them.

Live and stored rows share the same timeline, newest first within each group,
but "newest" means something different for the two kinds. A live row is
ordered by when you last sent it a prompt, and nothing else stamps that: the
agent's streaming output used to, which made rows reorder themselves while a
reply arrived — movement you did not cause. So a session that is mid-turn
keeps its place until you prompt it again.

A stored row has to use the timestamp omp reports, and `session/list` carries
only the update time, which moves on agent writes too. Stored rows therefore
sort by that, and can sit above a live row whose prompt was sent later. The
prompt time does exist in each session's jsonl, but reading one file per row
on every refresh to refine the order is not worth it.

Today and Yesterday take precedence; remaining dates in the current
Monday–Sunday week use weekday headings. Older dates use Last week, Earlier
this month, Last month and Older. A live session replaces its stored copy, and
all cached history is shown rather than only the newest forty entries.
The last fetched history stays visible until `g` or reopening the list fetches
a replacement. Completion-cache expiry does not remove rows; automatic
redraws never fetch history from the agent.

Table columns size themselves to the loaded rows, with compact limits on
title, directory and model/update widths. Empty columns and trailing padding
are omitted. The list repaints once per second while a prompt is in flight,
keeping `running (3m)` current; the clock and periodic repaint stop when idle.

- `n`/`p` move between sections (also `C-n`/`C-p` and `C-j`/`C-k`).
  `^` moves to the parent; `M-n`/`M-p` move between siblings.
- `TAB` folds the current group, including when point is on a session row.
  `S-TAB` cycles visibility across the list.
- `RET` opens a session or toggles a group heading.  Clicking with `mouse-1`
  opens the session in another window instead, so the list stays on screen and
  a second click opens a second session rather than replacing the first;
  clicking a group heading still toggles it.
- `N` starts a new session; `s` switches over everything live or stored,
  `r` resumes a stored session, `R` renames, `a` changes approval mode,
  `k` stops a session's process without deleting its history, `d` permanently
  deletes a live or stored session after confirmation, `m` marks a row read,
  `g` refreshes, and `q` quits the list window.
  `M-x shepherd-mark-all-read` clears every unread mark.

Evil's ordinary movement, search and `SPC` leader remain available; `k`
retains the list's stop action.

In a transcript: `C-c C-c` sends a prompt (typing `/` on its own completes
the agent's slash commands), `C-c C-k` stops the turn that is running,
`C-c C-x` permanently deletes the session after confirmation, `C-c m`
switches the model, `C-c t` the thinking level, `C-c M` the agent mode,
`C-c a` the approval mode, `C-c r` renames, `C-c d` opens the session's newest
reported edit snapshots, `C-c D` the repo's own diff, `C-c o` visits the file
the turn touched,
`C-c s` takes back a queued prompt, `C-c n`/`C-c p` jump between prompts,
`C-c P` shows the current plan, `C-c A` opens activity for the turn at point.
`TAB` opens an activity summary or toggles a tool, reasoning or image block;
`S-TAB` folds or unfolds those detail blocks in the current view.
`C-c l` shows the session list, `C-c g` refreshes it,
`C-c q` buries the transcript.

A prompt sent while a turn is running is queued, not sent: ACP has no
steering, and a second `session/prompt` mid-turn makes omp cancel the
running turn.  The queued text goes out when the turn ends, and the row
that shows it says `[queued]`.  A prompt typed before the process has
finished its handshake is queued the same way and flushed by it.

A session in `error` reconnects when you send another prompt: its process is
replaced and the same conversation resumed before delivery. The failed original
prompt is not retried. As with the normal single-slot queue, a newer prompt
replaces an older queued one; the displaced text remains in a notice.

While a turn is running, `C-c C-k` stops it without replacing the process:
it sends ACP's `session/cancel`, the agent aborts and resolves the outstanding
prompt with `stopReason` `cancelled`. The row reads `stopping` until that
resolution lands. A prompt queued during
the stopped turn is *not* sent -- doing so would start the next turn the
instant the current one was stopped.  It is also not left queued, because
the queue only flushes when a *later* turn ends, which would deliver the
text long after the fact; it is taken back off the queue with its `[queued]`
row removed, and the notice that replaces it quotes the text so it is not
lost.

In `error`, `C-c C-k` reconnects the same conversation, taking any queued text
back into a notice without sending it. If reconnecting fails, the error remains
actionable: send or stop again to try a fresh connection.

### Permanently deleting a session

`shepherd-delete-session` asks for `yes` or `no`, identifying the session by
name, full ID and working directory. Declining changes nothing. After `yes`,
Shepherd stops all its processes attached to that session and cancels matching
title generation, then uses omp's native `/session delete` to remove saved
history, artifacts and backups. This is irreversible.

Only confirmed deletion removes the session from the list and switcher, forgets
its saved local name, and closes all matching transcript views, including
previously stopped ones. On failure, names and views remain, but processes
already stopped stay stopped. The list reflects that stopped state. `k` still
only stops a session's process; its saved history remains resumable.

`C-g` cancels preparation while omp initializes or resumes the session; already
stopped processes stay stopped, but saved history, names and views remain.
Once `/session delete` is sent, quitting is deferred through acknowledgement,
inventory verification and local cleanup. `shepherd-delete-timeout` gives
preparation and native execution/verification separate 60-second budgets,
shared across all RPCs and inventory pages in each phase. The short completion
inventory timeout is unchanged.

Filesystem errors can leave deletion partial: omp may remove the transcript
before artifact cleanup fails. Shepherd reports the error and keeps open
transcript views available for recovery.
Lost or timed-out replies can also leave completion unknown; Shepherd reports
the failure and retains names and transcript views rather than claiming success.

Stop other omp clients holding the session first: an external client can write
again and recreate it after deletion. Native deletion preserves persistent OS
lock sidecars and shared blobs; Shepherd never unlinks these itself.

The installed ACP's stored lookup does not support custom `--session-dir`
storage correctly. Deletion reports a missing session in that case rather than
pretending success; there is no direct-filesystem fallback.

## The transcript

The transcript is a list of blocks on the session, with two independent buffer
projections: the conversation and the selected turn's activity. The process
keeps appending to blocks whether or not either view exists. Closing or killing
a view loses no session data; reopening rebuilds it without asking the agent to
replay history. Buffer markers, render caches and fold overlays belong to each
view, not to the shared blocks.

- The conversation contains prompts, assistant answers/images and client
  notices. A prompt is a tinted block with an accent edge down its left side.
- Every real turn has a compact **Activity** summary between its prompt and
  response, including before output arrives. It shows working/thinking status,
  tool count, failed tools and any pending approval. While the turn is running,
  a structured ACP plan adds `Step N/M: current step`; all-completed plans show
  `N/M done` until the turn settles. Thinking and tool output never interrupt
  the answer. Plan text is not extracted from reasoning prose.
- The summary is a button: `RET` or a click opens that turn's execution trace.
  `C-c A` opens activity for the turn at point, falling back to the active turn.
  Clicking the plan step (or pressing `RET` there) jumps to the full checklist
  in that trace. The current step prefers an in-progress entry, falling back
  to the first unfinished entry; long steps use a one-line preview.
  Queued prompt echoes are not real turns and have no activity view.
- Activity opens in an ordinary second window through `display-buffer`, reusing
  a visible activity window. Its buffer is also available through normal buffer
  switching. `display-buffer-alist` can choose another layout, including a side
  window. One activity buffer per session stays on the selected turn while later
  turns run; opening another turn's summary explicitly changes the selection.
- The activity view shows the selected prompt and its reasoning, tool calls,
  thought images and plan in chronological order, without an outer drawer.
  Thinking is visible by default in the `shepherd-reasoning` face. Tool headings
  retain their file/diff actions and monospace bodies; bodies containing output
  on their initial settle start folded. Manual fold choices survive refreshes
  and reopening.
- Execute tool titles tagged with a language, such as `[py]` or `[js]`,
  syntax-highlight the following code using installed Emacs major modes for
  Python, JavaScript, TypeScript, Ruby, Rust, Emacs Lisp and shell code.
  Short tags (`py`, `js`, `ts`, `rb`, `rs`, `el`, `sh`) are recognized, and
  multiple tagged cells can use different languages. Unknown tags, including
  `[?]`, and unavailable languages stay plain without preventing later cells
  from highlighting. Tool output and copied code remain literal.
- `C-c P` opens the latest turn's plan, even while reading an older trace.
  ACP plan updates never select a window. Each update replaces that turn's
  checklist; an empty update removes it. A new real prompt or process
  restart/stop/crash clears the live plan, but historical checklists remain
  in their original turns. Queuing a prompt does not clear the running plan.
  Activating a new real turn immediately removes the previous turn's step
  from its Activity line and any open activity header, including ACP-supplied
  prompts. The historical checklist stays in the original turn's trace.
  A plan received before any prompt stays in the conversation; the command
  reports an error without modifying history when no plan is available for
  the latest turn. Prompts, answers, notices and plans cannot be folded with `TAB`.
- Answers render as Markdown: headings, emphasis, lists, inline code and fenced
  blocks get faces. Reasoning and tool output remain literal.
- Each view follows new output only when its reader is at the end. Moving away
  stops following; returning to the end resumes it. Activity changes update the
  conversation's summary in place without inserting execution details.
- Markdown syntax is concealed rather than deleted: `**bold**` displays as
  bold, links as their labels and headings without `#`. Blockquotes and
  horizontal rules use Markdown's rendered view. Copies contain raw Markdown
  without display or folding properties, so yanking elsewhere reveals the
  syntax. Inline and fenced code contents, prompts, reasoning and tool output
  stay literal.
- Links are buttons: `RET`, `C-c RET` or a click follows inline/reference
  links and visible bare URLs. Project-relative and `file:` links open in
  Emacs; other URLs use `browse-url`. Heading fragments navigate within the
  transcript or the linked Markdown file. Tool output remains literal,
  including when its URLs are clickable; `TAB` still folds the block.
- Tool headings with reported edits are buttons: `RET`, `C-c RET` or a click
  on non-filename heading text opens that call's snapshot in `diff-mode`.
  Older rows retain their own before/after text even after another call edits
  the same file. A multi-file call prompts for which reported edit to show.
  Set `shepherd-diff-reuse-buffer` to nil to open a fresh snapshot buffer each
  time; earlier views retain their contents even for another edit to the same file.
- Reported filenames in tool headings/output open files in Emacs, relative to
  the session directory. Spaces, `#` and `%` remain literal; ambiguous basenames
  prompt for the full path. Filename buttons take precedence over a heading's
  diff action, and copies retain the original tool text. Operations reporting
  only file locations have file links, not fabricated before/after diffs.
  Unified diff headers also link to the reported file on disk, not a snapshot.
- ACP assistant and tool images render inline in graphical Emacs, including
  resumed history. Mixed tool text/images keep their original order. Previews
  fit the transcript window; activate one to open full-size `image-mode`.
  Markdown inline/reference images support local paths, `file:` and data
  URIs. HTTP/HTTPS images show a load button and fetch only when activated,
  without cookies. Requests time out after `shepherd-image-request-timeout`
  seconds (default 30); download errors and timeouts offer an explicit retry
  button. Bytes remain in the session model across folds and view reopening.
  Terminal displays and decoding/download errors show readable labels instead.
  Copies retain raw Markdown; ACP images copy as readable labels, not encoded
  image bytes.
- Tables use the visible cell contents after Markdown syntax concealment, so
  emphasis, links and inline code do not leave columns padded for hidden markup.
  Short tables shrink to their contents. Long cells wrap at word boundaries,
  then at display-cluster boundaries for long tokens, without truncating text
  or splitting combining characters and emoji sequences. Column alignment and
  the header separator retain the delimiter row's alignment meaning.
- `shepherd-table-max-width` caps tables at **100 columns** by default. The
  actual limit is the smaller of that cap and the transcript window's usable
  width; when several windows show the same transcript, the narrowest wins.
  Windows without a right fringe reserve one column for the continuation marker.
  Resizing reflows settled table answers without rebuilding the conversation;
  folds and source-relative point, mark and window starts are preserved.
  A view already following the end continues to follow it. Live streams use
  the current width when they next settle, rather than being parsed on resize.
  Tables settled while hidden are refit when displayed again.
  Extremely narrow views that cannot fit the table's column structure use a
  bounded stacked cell/row presentation instead. Inline image previews stay
  within their cell and appear only once.
- Table layout is presentation only: copying a complete table returns its
  complete original Markdown, including its original spacing, pipes and
  delimiter row. Partial copies omit view-only padding and wrap breaks while
  retaining selected source characters. Only safely recognised rectangular
  tables are laid out; ragged tables and fenced code remain literal. Tables
  without outer pipes are supported with compact or spaced delimiter rows
  (`a | b` over `---|---` or `--- | ---`). Copies preserve the source's
  original outer-pipe convention and Markdown elsewhere too.

Client notices, including errors and cancelled queued prompts, stay visible in
the conversation. Failed tools are highlighted in their turn's activity summary;
failed turns stay marked after reconnecting or starting later turns. Idle
disconnects and failures before a new prompt is sent do not relabel a completed
turn. Pending
approvals name the tool there as well as in the decision prompt. A
queued prompt echo stays after the active response and is not a new turn until
sent. Copying the conversation copies only that view, not hidden execution
details; copy from the activity buffer to include its original internal text.
The unread marker still tracks reading the conversation: inspecting a trace,
especially an older turn, does not mark a new answer read.

Markdown is parsed only once a block has stopped growing — on a short idle
timer during a turn, and at the end of it.  Parsing mid-word produces
garbage (half a code fence turns the rest of the answer into a literal
block), so the streaming text is plain and settled text is rendered.

Reasoning and prompt colours come from the `shepherd-reasoning`,
`shepherd-prompt`, `shepherd-prompt-edge` and `shepherd-tool` faces.
They deliberately do not inherit font-lock faces: themes disagree about
those, and leuven paints `font-lock-doc-face` green.

The mode line shows turn state (`▶` running, `○` idle; other states keep
their labels), agent mode, model, the session's working-directory leaf,
thinking level, approval mode, a live timer and the session's cost. Status
and model precede the directory; thinking level and cost follow it, so
they truncate sooner in narrow windows. Root directories show `/`.
The session's name is not repeated there: it is already the buffer's name,
a few columns to the left. The sessions list keeps word-based states.

The transcript is read-only, so evil's editing commands (`i`, `d`, `o`) do
nothing there -- `special-mode` maps them to `ignore` -- which is intended:
it is a log, and prompts go through `C-c C-c`.

## Titles

A session with no name is a session you cannot find again, and omp's
`session/list` reply carries no title: only ids, directories and
timestamps.  Names are resolved in four steps, in order:

1. a manual or generated name saved in `shepherd-names-file`, restored
   when Emacs starts,
2. the `title` record omp writes at the head of the session's jsonl,
3. a generated title, described below,
4. the first thing you asked in that session.

The local name file stores only IDs and names, not whether a name was manual
or generated. On resume or an approval-mode restart, either is restored as
a protected local name: omp's title cannot replace it, and no new name is
generated automatically. A manual rename replaces it; clearing the name
with `shepherd-rename-session` returns to omp's stored title.

Only the head of the file is read; these files run to tens of megabytes.
The id-to-file index behind this expires after 30 seconds and rebuilds on a
miss, so a session started after Emacs last looked — by another client, or
by omp directly — still gets its name.

### Generated titles

The first prompt says what you typed; a summary says what the session
turned out to be about, which is what makes a list of chats scannable.  So
the first prompt of an unnamed session is sent twice: once to the session,
and once to a separate throwaway agent asked to turn it into a name —
`shepherd-generate-titles` controls this, and `shepherd-title-model`
(default `@tiny`) which model does it.

That agent is a second `omp acp` process, started with tools, skills, rules,
extensions and omp's own titling all disabled, and a system prompt that
says the message is untrusted data and must not be acted on.  Without both
halves a prompt that reads like an instruction would be obeyed, and its
answer pasted in as a session name.

It is also isolated from the store, which matters more than it looks — omp
persists a session for every `session/new` and the list and switcher read
that same store, so a naming run would otherwise add a row to them titled
after the scaffolding sentence:

- it runs in its own empty temporary directory, not in your project, and
  that directory is removed afterwards along with whatever omp wrote for it;
- `--no-session` is passed, though omp ignores it over ACP, so the row is
  also filtered out by the directory it ran in — belt and braces, because
  the flag alone does nothing;
- memory is turned off with a private overlay, without which every naming
  request recalls your long-term memories into a session omp writes to disk,
  so unrelated personal context would land in the store and could leak into
  the name.

If the private directory or memory-off overlay cannot be created, naming is
skipped rather than using a shared directory or enabling memory. The real
prompt still runs with its provisional name. Cleanup removes only owned
artifacts; a stored naming directory must have matching session `cwd` metadata
before it is deleted, so unrelated or unrecognised files are left alone.

`shepherd-title-timeout` (default 120s) abandons a stalled run: without it a
hanging provider would leave the process, its buffers and its directory alive
for the rest of the session.  `shepherd-extra-arguments` is deliberately not
passed to this process — those configure the sessions you talk to, and
appending them would pass `--model` twice and silently upgrade every title
generation along with your sessions.

The first line of the prompt is shown immediately as a provisional title, so
the session is identifiable while the real one is being generated.  When the
generated name arrives it replaces that provisional one, and nothing else:
a rename by you wins, an existing name in omp's store wins, and a session
that has already gone (`stopped` or `error`) keeps the name it had, since
its list row is no longer there to undo a change to.  A generated name is
also cleaned up before use — quotes, backticks, `**`, a leading `#` and
surrounding whitespace are stripped, and anything multi-line, bulleted or
carrying control characters is rejected — because a model asked for a plain
title will still sometimes answer with markdown.  A failure to generate one
costs the name and nothing else: the prompt is sent regardless.

Accepted generated names are saved in `shepherd-names-file`, using the same
session-ID-to-name mapping as manual renames. They survive Emacs restarting
and approval-mode changes; renaming manually replaces the saved generated name.

The transcript buffer is named after the same title, `*shepherd: <title>*`,
and follows it: a new session says `(new)` until its first prompt names it,
a stored one shows the name it had on disk, and a rename updates the buffer.
A column of directories in the buffer list says nothing about which chat is
which; the title is the only thing that does.

## Approvals

omp asks before running commands, and a client that ignores the request
hangs the turn.  `shepherd-permission-action` controls the answer:

- `ask` (default) — a `y-or-n-p` prompt names the tool and the project; the
  conversation's active summary also shows the pending approval until answered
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
(setq shepherd-generate-titles t)                       ; name sessions by summary
(setq shepherd-title-model "@tiny")                     ; model that names them
(setq shepherd-title-timeout 120)                       ; abandon a stalled naming run
(setq shepherd-delete-timeout 60)                       ; budget for each deletion phase
(setq shepherd-image-request-timeout 30)                 ; abandon a stalled image download
(setq shepherd-table-max-width 100)                     ; table cap, also bounded by view width
(setq shepherd-sessions-root "~/.omp/agent/sessions")   ; where titles and costs are read
(setq shepherd-mcp-servers nil)                         ; MCP servers sent to every session
(setq shepherd-mcp-file "~/.emacs.d/shepherd-mcp-servers.el") ; servers added interactively
(setq shepherd-names-file "~/.emacs.d/shepherd-names.el") ; manual and generated names
(setq shepherd-finish-sound t)                          ; t, a file, or nil
(setq shepherd-default-sound "/System/Library/Sounds/Glass.aiff") ; what t means
(setq shepherd-sound-player '("afplay"))                ; nil: pick one automatically
```

Extra arguments go **after** `acp`, which is where the subcommand parses
its own flags.  They are not passed to the naming process: it takes
`shepherd-title-model` instead, so upgrading your sessions' model does not
silently upgrade every title generation with it.

`shepherd-finish-sound` plays once when a turn ends while its transcript is
not the visible, focused buffer.

Playback runs through a player subprocess rather than Emacs's own audio.
Many builds have no sound support at all — `play-sound-internal` is absent
from the binary, and `play-sound` only discovers that by signalling, so it
would be the same error at every turn — and a subprocess sidesteps the
question entirely.  `shepherd-sound-player` names the command (`afplay`,
`paplay`, `pw-play`, `aplay`, `ffplay` or `play`, found on the path, with
`afplay` first); the sound file is passed as its last argument.  The process
is spawned and not waited on, since a sound lasts seconds and must never
hold up a turn, and it gets no buffer of its own so a chatty player cannot
grow one nobody reads.

`M-x shepherd-report-sound` says which player and file this machine will
actually use, or what is missing. A missing file or failed player launch is
reported once. Without a compatible automatic player, playback is skipped
quietly; decoder or audio-device errors from an already-running player are
not collected.

`shepherd-default-sound` is what `t` stands for, and defaults to whichever
system sound this machine actually has (the macOS one, then the freedesktop
one).  Where neither exists it is nil, and nothing is played or reported.

`shepherd-turn-hook` runs on every turn boundary with the session and its
buffer current, which is where extra UI belongs.  `shepherd-turn-finished-hook`
fires once per turn, after the turn settles, including an error reply.

## MCP servers

omp in ACP mode ignores its own `mcp.json`: the ACP client owns the server
list, and omp says so explicitly.  `~/.omp/agent/mcp.json` therefore has no
effect on shepherd sessions — `/mcp list` inside one still prints those
entries, but nothing is connected and no tools appear.  The servers have to
be named in the `session/new`, `session/load` and `session/resume` requests,
which is what `shepherd-mcp-servers` and `shepherd-mcp-add` do.

`M-x shepherd-mcp-add` asks for a name and a transport, then for the command
and arguments plus `KEY=VALUE` environment pairs, or for a URL plus header
pairs.  It validates the entry and appends it to `shepherd-mcp-file`, so it
survives Emacs restarting. For an HTTP or SSE server without an
`Authorization` header or a stored token, Shepherd offers to open the browser
for OAuth before offering to restart the current session. Declining or
failing OAuth leaves the server declared. Use `M-x shepherd-mcp-authorize`
to sign in later or renew access, and `M-x shepherd-mcp-forget-token` to
clear a stored token without removing the server. OAuth tokens are stored
separately in `shepherd-mcp-token-file`.

`M-x shepherd-mcp-remove` edits the declaration file. For a declarative
setup, set the variable instead:

```elisp
(setq shepherd-mcp-servers
      '((:name "filesystem" :command "npx"
         :args ("-y" "@modelcontextprotocol/server-filesystem" "/tmp")
         :env (("TOKEN" . "abc")))
        (:name "api" :type "http" :url "https://example.com/mcp"
         :headers (("Authorization" . "Bearer token")))))
```

`:type` is `stdio` when omitted, else `http` or `sse`; stdio takes
`:command`, `:args` and `:env`, the remote transports take `:url` and
`:headers`.  When both sources name a server, the variable wins.

Environment and header values are sent literally.  omp resolves a bare value
from its own environment and runs one starting with `!` as a command, so a
secret need not be written into the variable.

Three behaviours matter in practice, all measured against omp 18.12.4:

- **One bad server does not cost the session.**  A missing binary, an
  unreachable URL or an expired token makes omp answer `Internal error` with
  that server's name and message in `data.details`.  Shepherd skips the
  offending server, retries the handshake, and records a notice with the
  reason; the remaining servers still connect.  If several are bad, each is
  dropped in turn, one retry at a time, and a closing notice names them all.
  The entry stays declared, so fixing it takes effect on the next start.
- **Servers connect when the process is created.**  A running session keeps
  the list it started with; restarting it (which changing the approval mode
  also does) is what applies a change.  `/mcp reload` and `/mcp enable`
  inside a session do not.
- **A remote server that is slow to list its tools may never register
  them.**  Local stdio and local HTTP servers that answer within a few
  seconds appear on the following turn; a large remote server that takes
  longer did not enter the tool registry at all in testing.

MCP tools need no rendering support: omp sends them as ordinary ACP tool
calls, and they are mounted as `xd://mcp__<server>_<tool>` devices like the
built-in ones.

Approval is omp's, not shepherd's: MCP tools are write-tier, so under
`always-ask` omp denies them itself with "Tool call denied by user" and never
sends a `session/request_permission` — a client cannot approve what it is
not asked about, which is the same limitation `shepherd-approval-mode`
already describes for file writes.  `write` and `yolo` let them through.

## How turn state works

`session/prompt` resolves when the turn ends, and its result carries
`stopReason`. Shepherd tracks a turn while its prompt request is outstanding;
that request is the running state rendered by the list and mode line. An error
reply settles the local request but may leave the agent's state uncertain,
so recovery replaces the process rather than assuming it is idle.

The obvious alternatives do not work: omp appends to the transcript file while
a turn runs, and the `.lock.os` files beside it are left behind by finished
sessions, so neither distinguishes busy from idle.

## Linux

Linux uses the same local `omp acp` process and configuration as macOS. Install
a Linux build of [omp](https://github.com/can1357/oh-my-pi), configure its model
providers, and make `omp` available in Emacs's `exec-path`. The mise install
location is also checked; for other locations set `shepherd-executable`
explicitly. A desktop-launched Emacs may not inherit your shell's `PATH`.

On Debian 13 (trixie), the Emacs dependencies can be installed with:

```sh
sudo apt install emacs-nox elpa-magit-section elpa-markdown-mode git diffutils
```

Alternatively, install `magit-section` and `markdown-mode` through Emacs's
package manager. Older distribution packages may not meet the versions above.
`diff` is used for edit snapshots; Git supplies project detection for Git
repositories. Terminal Emacs is supported, but inline images require a
graphical Emacs with support for the image's format.
When a terminal cannot report frame focus, the selected transcript window is
treated as visible; it does not play a finish sound merely because focus is
unknown.

Finish sounds are optional. Linux tries `paplay`, `pw-play`, `aplay`, `ffplay`
and `play`; set `shepherd-sound-player` to choose explicitly. The default sound
is the freedesktop completion sound when installed, otherwise nil. A headless
system does not need a sound theme or player. `M-x shepherd-report-sound` is
autoloaded and can diagnose the configuration before starting any session.
Automatic selection skips `aplay` for Ogg files and tries a compatible player
instead. An explicit player setting is honoured unchanged; choose a supported
format (`aplay` needs PCM such as WAV, not the theme's Ogg file).

The Linux runtime check uses Debian 13, Emacs 30.1, `magit-section` 4.3.5,
`markdown-mode` 2.7 and omp 18.12.4. Terminal rendering and GTK/X11 rendering
with native PNG previews are exercised (the graphical check uses Xvfb).
The macOS regression suite uses Emacs 31.1.
Native Windows and TRAMP session processes are not supported.

For the Debian-packaged dependencies above, run the regressions without loading
your Emacs configuration:

```sh
emacs --batch -Q -L . \
  --eval '(progn (require (quote package)) (setq package-directory-list (quote ("/usr/share/emacs/site-lisp/elpa"))) (package-initialize))' \
  -l shepherd-tests.el -f ert-run-tests-batch-and-exit
```

The suite uses temporary fixtures and does not need a sound player, model
credentials, or a graphical display. Projectile integration is exercised when
that optional package is installed.

## Scope

Speaks ACP v1 over newline-delimited JSON-RPC on stdio. Streams assistant text
and images in the conversation, with a compact per-turn activity summary and a
separate selected-turn trace of thinking, tools and plans; renders answers as
Markdown with clickable links; shows and changes the agent's model, thinking
level, mode and approval mode; updates each turn's plan in place in its trace;
completes the agent's slash commands;
queues prompts sent mid-turn or before attach; opens per-call reported edit
snapshots in `diff-mode`, with clickable tool filenames and diff headers;
rebuilds a resumed session's history; and reconstructs the agent / subagent /
advisor cost split from omp's session files, showing it only when it
reconciles with the total ACP reports.

Not yet done: editing transcripts and syntax highlighting inside fenced
code blocks (the blocks are tagged, but the highlighter is not wired up).

## License

Shepherd is licensed under the GNU General Public License, version 3 or
(at your option) any later version (`GPL-3.0-or-later`). See [LICENSE](LICENSE).
