# The Zen brief: an omp client in Emacs

This document extracts the feature set, requirements and design philosophy from
the "Zen RepRap" chat — the long Zen session in which the native GPUI client
was built against omp's ACP server — and restates it as a brief for building the
same tool **on top of Emacs** rather than as a native window.

The point of the port is not to reimplement Zen's pixels. It is to reach the
same capabilities using Emacs's own affordances: the minibuffer for input and
choice, `diff-mode`/magit for review, buffers and modes for everything else.
Where Zen had to *build* a widget, Emacs usually already has one.

Sections marked **Verified** were checked against a live `omp acp` process while
writing this document; the rest come from the session transcript.

**Source of the transcript.** The chat is `"Zen RepRap"`, chat id 5 in
`~/Library/Application Support/Zen/workspace-3652ab8f4200b029/metadata.json`,
whose `session_id` is `01a1ab56-91a9-75c0-8f0c-edce4a272ef6`. The authoritative
transcript is omp's own store at
`~/.omp/agent/sessions/-src-zen/2026-11-05T10-52-19-753Z_01a1ab56-….jsonl`
(17 MB, 61 user messages). Zen's `journal.jsonl` is a delta journal beside it and
holds 56 of those; the three extra in omp's file are load-test prompts
("Run: echo one…", "Count slowly from 1 to 40", "Write out the numbers 1 to 30")
with no requirements in them, so either source works but the jsonl is the
complete one.

Where the assistant's own claims in that chat were later retracted within the
same conversation, this document prefers the final statement or, better, the
code in `~/src/zen/src/`.

---

## 1. What the tool is

One Emacs for every omp session, across all projects, with a single place to
see what is running and what needs attention. Deliberately *not* grouped by
project: the user works in the same three or four directories and wants one
list, not a tree.

```
omp (ACP over stdio)  ──►  one process per session
                            │
                            ├── transcript buffer   (streamed, foldable)
                            ├── sessions buffer     (live list, attention first)
                            └── status line         (turn state, model, cost)
```

Emacs owns the child process, so turn state is exact rather than inferred.
This is the single most important architectural property and the rest of the
document builds on it.

---

## 2. Features, as requested in the session

Grouped by what they are, in the order they were asked for. Each carries the
constraint the user actually stated.

### Transcript and streaming

| Requirement | Notes from the session |
|---|---|
| Syntax highlighting for execute tool calls tagged with a language | omp titles eval cells `[py] caption\ncode`. Must not fire on non-execute rows whose title begins `[word]`, and must not treat `[1, 2],` as a language tag. |
| Execute tool output shown inline | Scrollable area that moves with the content and collapses with the execute block. |
| **If there is output, always collapse** | "If the command is short enough, it doesn't collapse, but then shows the output. If there's output, we should always collapse, as that's more than one line in total then." |
| Inner content scrolls independently of the transcript | Applies to execute output and edit diffs. |
| Scroll bars where content scrolls | Must not be sticky to the content. |
| Copy images from output | Right-click context menu in Zen. |
| Restyle user prompts | "They're really ugly… continue emulating the JetBrains style, making sure they're easily recognizable." |
| Narrower, centred content | Terminal output, diffs and code blocks "a touch narrower, maybe 10–20%", horizontally centred; question UI compact, not full width, slightly smaller font. |
| Colour discipline | Reasoning in a non-foreground colour (grey); prompts must stand out. |

### Not requirements — GPUI pain that Emacs does not have

Most of the scrolling work in the session was fixing problems that exist only
because Zen paints its own frames. Listing them as requirements for the Emacs
tool would invent work. They do not carry over, and the reason is worth stating
so nobody re-derives it:

| Zen problem | Why it does not apply in Emacs |
|---|---|
| Scrolling/typing in a large transcript burned a full CPU | Emacs redraws the visible window with jit-lock; there is no full-frame rebuild per event. |
| Custom scrollbar with tick marks, sticky to content | `scroll-bar-mode` overlay scrollbars are the platform's; movement is the window's job. |
| Scroll wheel dead until dislodged; cannot reach the bottom | Buffer point motion and `scroll-conservatively`/`recenter` semantics, not manual offset arithmetic. |
| Height miscalculated because rows are lazily measured | Text in a buffer has a definite height; nothing is "measured later". |
| Auto-follow breaks after late row growth | `window-point` insertion type plus `recenter` at the tail; see `FollowMode` in Zen, but in Emacs it is `(set-window-point …)` on new output. |
| Lazy-loading the transcript top | Not needed; a 25k-line buffer renders fine and `session/load` replay is ~1.7 s. |
| Window title centring around the traffic lights | `frame-title-format`, and on macOS the title bar is the system's. |
| Right sidebar resize via drag | `window-resize`/`enlarge-window`, or just let the user split as they like. |
| Per-frame cost accounting | Mode line `:eval` recomputed on redisplay only. |

### Attention and the sessions list

| Requirement | Notes |
|---|---|
| Sort by last message sent | Replaced six status groups. |
| **Chats needing attention bump to the top, in a separate group** | Attention = a question or a permission prompt awaiting an answer. |
| Day headings | "needs attention", then Today, Yesterday, weekday names for days 2–6, "Previous 30 days", "Older". |
| Retired chats park separately | Not by day. Acknowledged tradeoff: an old retired chat sits under "Retired", not its day. |
| Grey turn timer after the name | Ticks up **only while running**, always visible regardless of name length. |
| Human time units | `2s`, `3m`, `4h`, `3d` — one unit, the largest that applies. |
| Fresh chats belong in Today | A new chat must not land in "Older" (a real bug found and fixed). |

### Cost and usage

| Requirement | Notes |
|---|---|
| Cost in the status bar | — |
| Split into agent / subagent / advisors | "similar to how omp does it" |
| Persist cost across restarts | — |

Findings that shape this (**Verified**): `usage_update` carries one aggregate
`cost` and is emitted **once per turn, at `agent_end`** — it never arrives
mid-turn. ACP's prompt `Usage` carries token counts only. The subagent/advisor
split is *not* on the wire; it has to be reconstructed from omp's session
directory, and only shown when it reconciles with the ACP total within a cent.

### Plan and commands

| Requirement | Notes |
|---|---|
| Display omp's plan / todo list | Collapsible, above the input, showing the current step. |
| Slash-command completion | **Only active when the input is empty**; they only work at the start anyway, and that saves the work. Limited to 4–5 lines tall ("it's currently way too tall"). |

**Verified:** `available_commands_update` carries the agent's real command list —
53 entries on this machine (`security`, `model`, `switch`, `fast`, `slow`,
`skillful`, `extended-context`, `computer`, …), though the count varies with
configuration, so read it from the notification rather than assuming a number.

**Correction on plans:** omp does **not** emit ACP `plan` updates, despite the
schema defining them and the adapter having a constructor. Probing a real turn
that used the `todo` tool produced zero `plan` notifications; the plan exists
only as that tool's prose output. See Step 5.

### Steering

> "I think omp has some kind of wait until a steering command actually gets
> sent, so in the meantime it should stay in the input box in a state that
> shows it's about to be sent, but with the ability to abort sending it to
> continue editing it."

The queue is the requirement: a sent-but-not-yet-delivered prompt stays
visible and editable, and can be recalled.

### Session management

| Requirement | Notes |
|---|---|
| One session list across all projects | Not grouped per project. |
| Pick a working directory for a new chat | **No file browser.** "Realistically I'm working with the same 3–4 directories over and over." A picker over recently used directories. |
| Changing directory on an existing chat | Explicitly punted. |

### Notifications

| Requirement | Notes |
|---|---|
| Play a sound when a turn finishes out of focus | "just sound, no notification" |

---

## 3. The implied design philosophy

These are the judgements that recur through the session, stated as rules. They
are the part most worth carrying across intact.

**1. Measure, don't assume.** Every non-trivial claim in the session was settled
by probing the live server, the binary, or real data — capability lists, whether
cost arrives mid-turn, what a permission request's id field looks like. Guesses
that survived into code were the ones later found wrong.

**2. Distrust a number that has not been reconciled.** The cost split is only
displayed when the disk-derived figures agree with the ACP total. "A wrong split
beside a right total would be worse than no split."

**3. Never fabricate data to fill a gap.** Legacy chats have no timestamp, so
they stay in "Older" rather than being backfilled with invented dates. If the
protocol does not carry a field, the UI does not show one.

**4. Label things for what they are.** Showing only advisor *verdicts* while
calling them "advisor output" was identified as a correctness bug, not a naming
quibble.

**5. Quiet chrome; a surface must be recognisable without reading it.** Dense
layout, muted reasoning, prompts that stand out, backgrounds suppressed because
they distract. Distinguish by fill, edge and label rather than by borders.

**6. Recognisable over clever.** The scroll work went in circles precisely
because a custom implementation was doing something odd instead of using the
native scrollable area — the user's own diagnosis. Prefer the platform's
mechanism.

**7. Verify the path that actually runs.** A benchmark taken on a static file
proved nothing about the append path, and the incremental reader was in fact
rescanning every turn. Test the real ordering of events, and assert on work
done (bytes parsed), not just on output.

**8. State a limitation instead of hiding it.** "No pixel screenshot is possible
here; rendering is evidenced by span output" is the register. Blocked work is
named as blocked, with the reason, and with what would unblock it.

**9. Keep the user's live state untouched.** Test in isolated data directories;
never write fixtures into the real store; confirm the user's own process is not
disturbed.

---

## 4. The port: what each Zen feature becomes in Emacs

The central mapping. Emacs already owns most of these widgets.

| Zen (native) | Emacs equivalent | Why |
|---|---|---|
| Custom text input with queue | `minibuffer` via `read-string`, or a dedicated `comint`-style buffer for queued steering | Minibuffer is the standard prompt; queued steering needs a visible, editable buffer. |
| Slash-command popup | `completing-read` with a metadata category, gated on empty input | Completion UI is free; the gate stays a one-line check. |
| Workspace/directory picker | `completing-read` over recent dirs, `project-known-project-roots` as the seed | No new UI. The "3–4 directories" case is exactly what recentf gives you. |
| Sidebar list of chats | `tabulated-list-mode` buffer (or `vtable`) | Sortable, keybound, refreshable; reuses `revert-buffer`. |
| Day headings and grouping | `tabulated-list` with separator rows, or `magit-section` sections | `magit-section` gives collapsible grouped sections for free. |
| Turn timer | Mode-line `:eval` fragment | Already implemented; 1 Hz refresh only while busy. |
| Status bar (ctx %, cost, model) | Mode-line `:eval` | Already implemented. |
| Streaming transcript | Read-only buffer, `invisible` text properties for folding | Already implemented; proven to work on a 25k-line replay. |
| Syntax-highlighted code | `tree-sitter` major modes, or `font-lock` for the language you have | Emacs's native path; no grammar plumbing needed. |
| Execute output inline | `make-indirect-buffer` + `special-mode` in a `display-buffer` side window, or an overlay with a scrollbar | See §5. |
| Edit diffs in transcript | **`diff-mode`**, opened from the tool row | The strongest reason to port: `diff-apply-hunk`, `diff-refine-hunk`, magit's hunk staging. |
| Copy image / context menu | `context-menu-mode`, `mouse-3` | Native. |
| Sound on finish out of focus | `(play-sound-file …)` gated on `(not (is-window-active))` | Native, and the gate is the point. |
| Attention group | Sort key in the list buffer, refreshed from session state | Turn state is exact because Emacs owns the process. |
| Advisor notes / cost split | Read omp's session directory, reconcile before showing | Protocol does not carry it (verified). |

### Two hard-won specifics to carry over

**Turn state.** `session/prompt` resolves only when the turn ends, and its result
carries `stopReason`. So *a turn is in flight exactly while a prompt request is
outstanding*. Nothing on disk can tell you this: the transcript is appended
during a turn and the `.lock.os` files are left by finished sessions.
(**Verified.**)

**History on resume.** `session/load` replays the conversation as ordinary
`session/update` notifications, and they all arrive **before** the load reply,
so rendering can stream them through the same path as a live turn. A 25k-line
session replays in ~1.7s. (**Verified.**)

---

## 5. What to build, in order

Instructions to whoever implements this. Each step is independently useful and
independently verifiable; do not start the next before the current one runs.

### Step 0 — foundations (done)

Existing in this package: ACP process management, turn state, streaming
transcript with folding, sessions list, mode line with model/thinking/mode/cost,
permission handling, model/mode/thinking switching, resume with replay.

### Step 1 — session list as a real Emacs list

Two frameworks fit and they are **not** composable: `tabulated-list-mode` gives
you columns and sorting but has no collapsible groups, while `magit-section`
gives collapsible group headings but makes you align columns by hand. Pick one.

**Recommendation: `magit-section`.** The grouping is the requirement — attention
first, then day buckets, collapsible — and the column set is small and fixed, so
manual alignment is a few `format` calls. Note that `magit-section` also brings
the `TAB`/`S-TAB` bindings and section visiting that users already know from
magit.

If collapsing turns out not to matter, `tabulated-list-mode` is the lazier
option: emit the group names as non-selectable heading rows and rely on sorting.
Do not try to have both.

- Columns: state, directory, title or id, model, cost, elapsed.
- Sort: attention first (a pending permission or question), then
  `last-activity` descending, then id for determinism.
- Groups: `Needs attention`, `Today`, `Yesterday`, weekday names for days 2–6,
  `Previous 30 days`, `Older`. Retired sessions park in their own section
  rather than by day — Zen's choice, with that tradeoff stated.
- `RET` opens, `k` stops, `g` reverts, `r` resumes.
- Stamp `last-activity` when a prompt is submitted and when the agent writes,
  never on draft typing — that would shuffle rows under the cursor.
- A new session must land in `Today`, not `Older`; Zen shipped that bug once.

Verify: start two sessions, prompt one, and confirm it sorts to the top and the
other stays put; kill a session and confirm the row disappears.

### Step 2 — edit diffs: two distinct things, not one

An edit arrives as an ACP content block that is a **whole-file snapshot**, not a
patch (verified on the wire and in Zen's `FileDiff`):

```json
{"type": "diff", "path": "/tmp/a.txt", "oldText": "one\ntwo\n", "newText": "one\nTHREE\n"}
```

`oldText` is absent for a new file. ACP replaces a tool's content collection on
every update, so the newest pair describes the file as it stands.

**This package currently drops those blocks**: `omp-sessions--apply-update` only
collects blocks whose `type` is `"content"` with a `"text"` payload. Wiring them
up is step one.

Then keep two views apart — they answer different questions:

1. **What the agent claimed it did.** Render the reported snapshot in a
   `*omp-diff*` buffer with `diff-no-select` (it takes two buffers, so write
   `oldText`/`newText` into temp buffers first) or `diff-mode` over a
   synthesised unified diff. This works for new files, for non-git trees, and for
   paths outside any repo. `diff-mode` gives `diff-apply-hunk` and
   `diff-refine-hunk` for free; `smerge` is available if conflict markers appear.
2. **What is actually on disk.** `magit-status` on the project root. This is
   authoritative and shows everything else in the tree, but it **cannot** show a
   diff that exists only in the protocol payload — an edit the agent reported but
   the working tree does not contain is invisible to magit.

So: `RET` on a tool row opens the reported snapshot; a separate key opens
`magit-status` for the real repo state. Do not present the snapshot as if it were
the repo's diff, and do not expect magit to cover the protocol-only case.

- Render the tool row collapsed by default; if there is any output or diff, it
  collapses (Zen's rule: more than one line means collapse).
- Use `locations` for `next-error`-style navigation so `M-.` reaches the line.

Verify: make the agent edit a file, open the reported snapshot, and compare it
with `magit-status`; then revert the file on disk and confirm the snapshot still
shows the agent's claimed edit while magit shows none. That divergence is the
whole reason for two views.

### Step 3 — minibuffer-first input and slash completion

- Prompt entry via `read-string` keyed to the transcript, or a small
  `special-mode` compose buffer if multi-line is wanted.
- Slash completion: `completing-read` over `available_commands_update`, offered
  **only when the input is empty**.
- Show command name and description via completion metadata, capped at ~5 rows.

Verify: type `/` in an empty prompt and confirm the list appears; type `/` after
text and confirm it does not.

### Step 4 — steering queue

ACP has no steering. Zen states it plainly (`src/app.rs:543-549`):

> ACP has no steering: a second `session/prompt` during a turn makes omp cancel
> that turn and start over (verified against the live server), so "steering"
> cannot be forwarded mid-turn. The text is held here instead and sent as soon
> as the turn ends, which is what omp's own queue does one layer down.

So the queue is client-side and single-slot (`queued_steer: Option<SharedString>`):
exactly one prompt waits, and it flushes on `TurnFinished`, not on any timer.

- Submitting while a turn runs stores the text and shows it in the prompt area
  marked pending — not sent.
- On `TurnFinished`, if the session is `Ready`, flush it as the next prompt.
- Abort recalls it into the prompt buffer for editing instead of sending.

Verify: send a prompt mid-turn, abort it, edit it, and confirm only the edited
text is delivered. Then confirm a *sent* queued prompt arrives as the next turn
rather than cancelling the current one.

### Step 5 — plan display, from the `todo` tool's output

**Not from ACP plan updates.** omp emits none. The plan is the prose output of
the `todo` tool, which rewrites the whole list on every call, so the **newest**
todo row's output is the current plan and a chat with no todo calls has none.

**Which field carries it (measured, not assumed).** Every todo frame in a real
turn arrived with `status: "completed"` and one `content` block of
`{type: "content", content: {type: "text", text: "…"}}`, with the plan text in
that block; `rawOutput` was also present with the same text under
`rawOutput.content`. So the existing `completed`/`failed` gate in
`omp-sessions--apply-update` does **not** drop plan output — but do not rely on
that: read the plan by sniffing the text (`looks_like_plan` below) from whatever
frames arrive, and if a future omp version only sends `in_progress` frames, take
the text from `rawOutput.content` rather than loosening the gate that prevents
tool-output duplication. Verifying which of the two is populated is a one-line
check when you implement it.

Real output, captured from a live turn:

```
Remaining items (3):
 - Inspect the directory for README context [in_progress] (Tasks)
 - Create README.md [pending] (Tasks)
Overall: 0/3 done, 3 open.
Active phase 1/1 "Tasks" (0/3).
  Tasks:
    - [ ] Inspect the directory for README context (in progress)
    - [ ] Create README.md
    - [ ] Verify README.md exists and contains the intended content
```

Port Zen's `parse_plan` (`src/conversation.rs:180`), which is small and already
proven:

- Sniff with `looks_like_plan`: the text contains `Overall:` **and** some line
  begins `- [`. Do not key on the tool's name or title — omp fills the title
  with intent prose.
- `Overall: N/M done, K open.` gives the counts.
- A phase heading is an *indented* `Name:` line with no checkbox (the indent is
  what separates it from `Remaining items (3):`, which sits at column zero).
- A step is `- [X] text` or `- [ ] text`; strip a trailing `(in progress)` marker
  because the highlight already shows it.
- Return nil when no phase has steps, so an unrelated tool cannot blank the
  panel. A fully finished plan still parses — show it complete.

**Current step**: the first not-done step across phases, in order. Track it by
*position*, not by text: the same step text can appear in two phases ("Run
tests" under Implement and under Verify), so matching by text highlights both.

Render it as a collapsible `magit-section` above the prompt, with `N/M done` in
the heading. Hide the section when there is no plan.

Verify: prompt the agent to use the `todo` tool for a multi-step task and
confirm the panel appears, the current step advances as it works, and no ACP
`plan` notification is expected anywhere in the path.

### Step 6 — notifications

- On `TurnFinished` while the session's buffer is not the selected window,
  `(play-sound-file …)`. No desktop notification.
- Gate on `is-window-active` of the *frame showing that buffer*, not global
  focus — the distinction matters with several sessions.

Verify: run a turn in a background buffer and confirm the sound plays; run one
in the active buffer and confirm it does not.

### Step 7 — cost split and advisor notes (only if reconciled)

- Read omp's session directory (`<timestamp>_<sessionId>.jsonl` plus a sibling
  directory with `__advisor.jsonl` and per-subagent files).
- Categorise by filename; sum `usage.cost.total`.
- **Show the split only when it matches the ACP aggregate within a cent**,
  otherwise show the single figure.
- Fail safe on format: gate on the first `session` record's `version <= 3`, and
  degrade to no split rather than a wrong one.

Verify: compare the computed split against a manual re-extraction of one real
session; they must match exactly.

---

## 6. Constraints and non-goals

- **macOS-only is not a constraint here.** Emacs runs everywhere the tooling
  does; use `executable-find` and standard paths rather than hardcoding.
- **No file browser** for directory choice. A picker over recent directories.
- **No project grouping** in the session list.
- **No notification banners** — sound only.
- **Do not invent protocol fields.** If ACP does not send it, do not display it.
- **Do not show an unreconciled cost split.**
- **Keep the user's live sessions untouched.** Test with isolated data
  directories.

---

## 7. What actually shipped in Zen

The requirements above are what was *asked for*; this is what exists at `HEAD` of
`~/src/zen`, which is the more reliable baseline for a port.

| Module | Lines | What it covers |
|---|---|---|
| `app.rs` | 6068 | UI, event loop, config options, permission prompts |
| `store.rs` | 2204 | Chats, metadata snapshots, `last_activity`, `usage` |
| `sessions.rs` | 2190 | Sidebar grouping, sections, `format_elapsed` |
| `conversation.rs` | 1869 | Transcript model, `parse_plan`, `FileDiff`, replay |
| `highlight.rs` | 994 | `[lang] caption` cell splitting, tree-sitter spans |
| `budget.rs` | 848 | Budget polling |
| `costs.rs` | 747 | Incremental session-file tail, cost split |
| `agent.rs` | 733 | ACP process, session lifecycle, resume |
| `interaction.rs` | 661 | Permission/question UI state |
| `diff.rs` | 507 | Side-by-side rows from `oldText`/`newText` snapshots |
| `title.rs` | 380 | Chat title generation |
| `main.rs` | 91 | Entry point |

**Corrections worth carrying**, since mid-chat claims were later retracted:

- Cost split *is* derivable from omp's session directory, and `costs.rs`
  implements it — reconcile against the ACP total before showing it.
- The incremental reader's real figures are **303 ms once, then 746 µs per
  append**; an earlier "277 ms → 264 µs" was measured on a static file and
  proved nothing about the append path.
- Compaction and notice updates: omp does not emit them. The capability-gate
  explanation was unsound, and the conclusion was later restored on different
  evidence (no constructor in the adapter).

**Styling and interaction conventions** — the part a port must reproduce in
Emacs terms rather than pixels:

- Tinted blocks over bordered cards; selection and emphasis by blue tint, not
  border, because a transcript is mostly monospace text and borders compete.
- Dense, quiet chrome; a prompt row, a tool row and a reasoning row must be
  distinguishable at a glance by fill, edge and label.
- Follow the transcript tail as a *layout state*, re-applied each pass, never a
  one-shot jump — late height growth otherwise leaves the view short.
- Scrollbars always present so they can be grabbed.
- JetBrains `expUI` light palette with a mapped dark counterpart.
- Collapse anything with more than one line of output.

In Emacs these become: faces (`omp-sessions-prompt`, `omp-sessions-reasoning`),
`invisible` text properties for folding, `window-point` insertion plus
`recenter` for following, and `scroll-bar-mode` — all already implemented in
this package.

---

## 8. Open questions

1. **Retired chats**: park them in their own section (as Zen does) or file them
   by day? Zen chose parking and flagged the tradeoff.
2. **Multi-line prompts**: `read-string` is standard but awkward past a few
   lines. A compose buffer may be worth it.
3. **Transcript replay in a live session**: `session/load` rebuilds history, but
   the same session cannot be opened twice. Decide whether resuming a session
   already open in Emacs focuses the existing buffer instead of starting a
   second process.
