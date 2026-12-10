# Efrit - AI-Powered Emacs Coding Assistant

**Version 0.4.1**

Efrit is an AI coding agent that brings Claude's intelligence directly into Emacs. It can execute natural language commands, explore codebases, run shell commands, and have multi-turn conversations - all while you stay in your editor.

**Core principle**: Zero client-side intelligence. Claude makes all decisions, Efrit executes.

> ⚠️ **Security Note**: Efrit executes AI-generated code in your Emacs. See [SECURITY.md](SECURITY.md) for trust model and recommended practices.

## Features

### Agentic Task Execution (`efrit-do`)
Execute natural language commands that Claude translates to actions:
- "Create a buffer with today's date"
- "List all elisp files in this directory and count them"
- "Search for the function definition of `efrit-execute`"
- "Run git status and show me the output"

### Agent Session Buffer (`efrit-agent`)
A structured, real-time view of agentic sessions with:
- Session status and elapsed time in header-line
- Task progress tracking (TODOs) updated by Claude
- Conversation view with expandable tool calls (folded bodies are
  searchable: `isearch` honours `search-invisible`).  Past turns fold
  under one line; `RET` opens one, `C-u RET` opens it and expands every
  tool row inside (closes and collapses the same way)
- The model's answers rendered as Markdown in place: headers, emphasis,
  code blocks with the language's fontification, links, block quotes,
  pipe tables as aligned columns, images (`![alt](file-or-url)`, drawn
  in the buffer; `+` / `-` / `=` resize the one at point), and file
  references like `lisp/efrit.el:120` that open the file (`RET`, or
  `M-.` to visit with `M-,` back).  Streamed text is rendered in
  batches (`efrit-agent-stream-flush-seconds`, 50 ms), not per delta
- Select part of an earlier answer and `C-c C-y` quotes it into the
  input as a `>` block (queued for the next turn when one is running);
  `C-c C-z` narrows to the last turn (`C-u 3 C-c C-z` the last three),
  `C-c C-a` widens
- A Markdown transcript of every session is written as it goes under
  `efrit-data-directory/transcripts/` (`efrit-transcript-enabled`);
  `C-c C-f` opens this session's
- A prompt that is writable at all times.  `RET` while a turn runs
  steers the running turn: the model reads the text with its next
  tool results (a steer the turn no longer has room for starts the
  next turn).  `M-RET` (or `C-u RET`) queues the input for the next
  turn instead.  Both are `efrit-agent-busy-submit-*-function`.  `C-c C-q`
  lists and drops queued inputs.  Queued something, then wanted to
  steer?  `M-RET` on an empty input offers to steer the newest queued
  input into the running turn (`efrit-agent-busy-reroute-function`).
- `@path` mentions complete over the project's files and inline the
  file for the model; images are attached.  Drag a file onto the buffer
  or paste an image to mention it (kept outside the project, under
  `efrit-agent-dropped-directory`).  `/shot` attaches a screenshot of
  the frame with a layout block (every window's rectangle and the
  constructs of its mode, header and tab lines), so "this thing" in a
  crop can be placed; the model points back with `show_ui_element`,
  which flashes a window's mode or header line.
- `/commands` at the start of the input run efrit's own commands:
  `/help` lists them (`/new`, `/model`, `/mode`, `/queue`, `/shot`, ...).
- Lists in the input: `S-RET` on a `- ` or `1. ` line continues the
  list (on an empty item it ends it), `TAB` / `S-TAB` indent and dedent
  the item.
- The diff preview (`show_diff_preview`) opens the file at the change
  on `o` or `RET`; it finds the hunk by its text, not its line numbers.
- `C-c C-.` (menu `g`) regenerates: the last question is sent again
  and the old exchange is replaced when the new turn succeeds.  `C-u`
  edits the question first.
- Code blocks in answers are things: `C-c C-b` copies the block at
  point raw (off a block, pick one by completion), `C-c C-j` inserts
  it at point in the other window without leaving the agent buffer.
- Four approval levels say how much an agent may do unasked: `manual`
  (ask about everything), `verify` (edits free, the reviewer vouches for
  the rest), `auto` (everything in the project free, reviewed), `YOLO`
  (no prompts, no review).  Per agent buffer, kept across resume.  Click
  the level in the header or the mode line, `/preset auto`, menu `P`;
  the dialog explains each level and has the decision-model advisor as
  a checkbox.  `efrit-approval-default` is the level of a new agent.
- The model is per agent too: click it in the header or the mode line,
  `/model NAME`, `/model default`; `efrit-default-model` stays the
  default.  A long list is grouped by family (`claude ▸`, `gpt ▸`), the
  gateway's bare aliases (`smart`, `fast`) in their own section, the
  models you chose last on top.
- Two places, two buttons: `📁 ~/src/foo` is the agent's directory,
  where its tools, shell and grants run (`/cd`, or the button: change
  it, open it in Dired, or move to the target file's project); `⧉
  foo.el:120` is the buffer you work in, what "this file" and "here"
  mean to the model (the button: go to it, show another buffer there,
  dismiss its context).  When the target file is outside the agent's
  directory the ⧉ turns to the warning face, the label says so, and the
  model is told.  `smart ▾` sets how tool results unfold in this agent;
  the session id has a small menu (copy, rename, dashboard); the usage
  readout reports on click.  The key hint opens the agent's menu.
- Optional desktop notification when a slow turn ends while you are in
  another buffer (`efrit-notify-enabled`; through `alert` when
  installed, else `notifications-notify`, else the echo area).

**Several Emacsen** (`efrit-sync`): the Emacs that runs an agent can
let your other Emacsen watch and drive it.  On the host, `M-x
efrit-sync-host-mode`, then `M-x efrit-sync-pair` shows a one-time
code (5 minutes; `C-u` chooses the scopes).  On the other machine,
`C-u M-x efrit-sync-connect HOST` with the code; after that, `M-x
efrit-sync-connect HOST` alone.  `M-x efrit-sync-sessions` opens one of
the host's sessions in an agent buffer here that follows it live
(turns, tool rows, notes, the streamed answer).  What you can do there
is the device's scopes: with `session:read` you watch; with
`session:drive` the input line works as on the host (RET sends or
steers, M-RET queues, `C-c C-k` cancels) and the header's model,
approval and folder buttons set the host's; with `session:approve`
the host's prompts (the sandbox menu, limits, a diff preview, a
question) appear as rows with a button per answer, and the first
answer from any keyboard wins — the transcript on both sides says who.
The host runs every command through the same functions its own keys
call and checks the scopes first; a `⇄ HOST` button in the header
names the link.  The link is the host's Unix socket (mode 0600)
forwarded over ssh with your own ssh config, or TLS for a device
without ssh to the host: set `efrit-sync-tls-bind` to a VPN or
loopback address on the host (never every interface) and `socat`
fronts the socket with a self-signed certificate; the pairing code
then reads `CODE@HOST:PORT#PREFIX`, the peer pins the certificate's
fingerprint on first use and refuses any other after.  Each Emacs has
an Ed25519 device key (`ssh-keygen`), the host keeps the paired
devices with their scopes in `.efrit/sync/devices.json`, and `M-x
efrit-sync-devices` shows who is connected and revokes one.  Nothing
Lisp crosses the wire: frames are JSON, events are allowlisted per
field.  `docs/sync-design.md` has the plan: shared editing of
ordinary buffers and the rest of the T3 Code interop.

**T3 Code threads** (`efrit-t3`, an unofficial client): `M-x
efrit-t3-connect` with a t3code environment's pairing URL pairs this
Emacs (the token stays under `.efrit/t3/`, mode 0600) and opens the
environment's thread list; `⛨` marks a thread whose agent waits for an
approval, RET opens one.  A thread is an agent buffer fed by the
server: the `❯` user lines, the assistant's answer as it streams, the
agent's commands and file changes as tool rows with their output, its
approval requests as rows with a button per option (the row says
`— decision` once anyone, here or on the phone, answers), its
questions typed into the input.  RET sends a message to the thread
(it steers a running turn; M-RET queues), `C-c C-k` interrupts the
run, the `⇄ t3 HOST` header button has the connection's menu.  What
you may do is the pairing's scopes (`orchestration:read` to watch,
`orchestration:operate` to answer and send); the server's refusals
land in the buffer.  A reconnect resumes after the last event it saw.
No external package: `efrit-websocket` is a small RFC 6455 client over
`open-network-stream`, `efrit-t3-rpc` speaks t3code's RPC envelope on
top of it.

**Shared buffers** (`efrit-sync-share`): `M-x efrit-share-buffer` in
any ordinary buffer on the host; on another of your Emacsen, `M-x
efrit-sync-open-buffer` opens a replica that follows it, in the same
major mode when that mode is on `efrit-sync-share-modes`, with the
other devices' points and regions drawn and named.  With the
`buffer:write` scope you type into it and the text converges on every
side, whatever the order the keystrokes crossed in: each character
has an id that sorts between its neighbours' (a Logoot CRDT,
`efrit-crdt.el`), the host sequences the ops, your own undo stays
yours.  Shells, terminals and anything with a live process cannot be
shared.  `M-x efrit-sync-share-to-host` shares a peer's buffer the
other way round, through the host.  `C-c C-f` follows another
device's point; `M-x efrit-sync-buffers` lists what a host shares.
`C-c C-a` colours what each other device typed (one colour per
device, the same one its cursor wears), `C-c C-w` lists who is in the
buffer, `C-c C-=` checks the replica against the host and re-syncs
it when they differ (`efrit-sync-share-authors-refresh-seconds` is
the pause before the colours are redrawn after a remote edit).
Keystrokes go out in one frame per pause, not one per key.  A link
that drops (the ssh forward, the VPN, the host restarting) comes back
by itself with a growing pause (`efrit-sync-reconnect`, on by default;
`efrit-sync-disconnect` and a refusal never reconnect); meanwhile your
replica stays editable and the mode line counts the edits it keeps
(`, N edits kept`), which land on the host's text once the link is
back, next to whatever the others typed.

**A colleague's device** pairs under their name (`C-u M-x
efrit-sync-pair` asks); what it does is written down as theirs
(`ana via laptop`) in the transcript, the prompt answers and the grant
history.  With the `session:propose` scope instead of `session:drive`
they can suggest a line: it appears in your agent buffer as a
proposal with Send and Drop, and nothing runs until you press Send.

**efrit on your phone, through T3 Code** (`efrit-acp`): the other
direction.  The shim is a Python script kept outside this repository
(`bin/efrit-acp` is in `.gitignore`; `docs/sync-design.md` §6.2 has
its protocol).  Register it in T3 Code as a "Local ACP command" with `EFRIT_ACP_PAIRING` set to a code from `M-x
efrit-sync-pair` (and `EFRIT_ACP_HOST` when the Emacs is elsewhere:
`ssh:HOST`, or `tls:HOST:PORT`; a TLS pairing code says it all).  T3
then starts efrit threads: each is a new agent buffer in your Emacs,
the thread's messages are the user's lines, the answer and the tool
rows stream to T3's desktop, web and phone apps, and efrit's approval
prompts arrive there as T3 approvals with the sandbox menu's own
choices (once, this session, no, deny all).  The tap on the phone is
an answer in efrit's prompt mailbox: first answer wins, the transcript
and the grant history say it came from the shim's label.  The shim is
Python with the standard library only; it keeps its own `ssh-keygen`
device key and the TLS pins under `~/.efrit/acp/`.

**Several agent buffers** (`efrit-agent-instances-mode`): one buffer
per project, `*efrit[proj]*`; `C-u M-x efrit` opens another instance,
`*efrit[proj:2]*`, and menu `j` names it.  They live in side windows
grouped by project (`efrit-agent-side`).  `C-c t` hides and restores a
project's agent windows per tab, `C-c l` switches between all of them.
Each has its own session: its own turns, project root for the sandbox
and tools, cancel (`C-c C-k` stops only this one), queue and question
menu.  Gnus gets `*efrit[gnus]*` (`efrit-gnus-own-buffer`).  A sandbox
prompt is one at a time: a request from another session that arrives
while a prompt is open is denied with a note, and the model can retry.

**Navigation and context** (after claude-code-ide): the model has
`xref_references`, `xref_apropos`, `imenu_symbols` and `treesit_info`,
answered by whatever backend you run (eglot, lsp-mode, etags, the
elisp backend), and `show_location` to open a file for you at a text
anchor.  `get_diagnostics path="project"` covers every open file of
the project.  The header shows what editor context the next turn
carries (`⧉ foo.el:120, 3 lines`); `C-c C-;` dismisses the current
file's until you move on, `C-c ;` restores it.
`M-x efrit-agent-mention-range` on a region puts `@file#L10-L20` into
the input: the model gets those lines, not the file.  In a diff
preview `E` opens the change in ediff; edit buffer B, quit, accept:
the model applies your text (`user_edits`).  `C-c C-m` `S` saves the
menu's toggles with `customize-save-variable`.

**Briefs, pins, next steps** (after ai-code-interface):

- Commands from any buffer build a structured brief (Goal / Scope /
  Context / Boundaries / Agent responsibilities / Verification
  evidence): `efrit-fix-errors-in-scope` (the Flymake/Flycheck errors
  of the region, line, defun or file), `efrit-investigate-exception`
  (a visible `*compilation*`, `*Backtrace*` or `*Warnings*`, the
  region, C-u the clipboard; a question), `efrit-send-dwim` (Dired
  marks, region, diagnostics at point as `@file#L42`, else the line),
  `efrit-refactor` (Fowler's catalog; placeholders ask you with a
  default from point), `blame-analysis` / `log-analysis` prompts for
  `efrit-scope-run`, `efrit-shell-command` (`:words` has the model
  write the one-liner; you edit, it runs in `*compilation*`).
- A question is a read-only turn: `explain`, `review`,
  `efrit-investigate-exception` and Magit `explain`/`question` make the
  sandbox refuse writes, shell and eval for that turn without asking.
- `C-u RET` grills you first: the model asks its clarifying questions
  and does not act until you answer (`C-c g` arms it too).  `C-u` on
  `efrit-scope-run` adds the files of your other windows, `C-u C-u`
  the clipboard as well.
- `efrit-prompt-suffix-functions`: an abnormal hook over every
  outgoing input (a context with the text, the command, a memo).  Add
  your project rule or test-after-change instruction there.
- Text marked with `efrit-mark-verbatim` (a pasted diff) is data: no
  mention expansion inside it.
- `efrit-context-pin` on a region pins `file#L10-L20` for this project:
  sent with every turn (header shows `+N pins`) until
  `efrit-context-unpin` / `efrit-context-clear-pins`.  After `@file`,
  typing `#` completes the file's definitions and writes the range.
- Answers that end with a `Next steps` list get buttons: `RET` on an
  item or `M-1`..`M-4` sends that step.  `efrit-next-steps-ask` asks
  the model for such a list on non-change prompts.
- After each `edit_file`/`edit_buffer`, the new Flymake/Flycheck
  diagnostics of the file (against the turn's baseline) are appended
  to the tool result, so the model fixes what it broke before saying
  done (`efrit-diagnostics-baseline-enabled`).
- `get_last_error`: the model can read your recent command errors
  with backtrace frames (`efrit-last-error-mode`, on with efrit);
  `eval_sexp` results also list messages written and buffers changed.
- `C-c C-,` / menu `,`: checkpoint, the running turn stops and reports
  goal, files, hypothesis, tests, blockers, failed approaches, next.
- Magit: `C-c e` on a hunk (or selected hunks) explains, asks, changes
  or writes tests, with a provenance line; changes are refused on a
  historical diff.  `efrit-agent-dashboard` (menu `D`) lists every
  agent buffer with project, branch, dirty count, status and queue.
- The `position` context source now carries the enclosing function
  and type headers with line ranges (tree-sitter, else which-function).
  `path#L3-L5` and `path:L3-L5` in answers open the file with the range
  selected.

**A turn that can be left alone** (after superchat):

- Every tool result the model reads is numbered (`#12`), and an answer
  built on results ends with `Sources: #12 #15`.  efrit checks the
  line: the ids that name a real, successful result of this turn are
  the answer's references (shown as a note, listed to the reviewer
  next to the calls); an invented or stale id is counted as dropped.
  `efrit-provenance-enabled`.
- A turn going round (the same failure back for the eighth time, one
  file edited four times) gets one PROCESS CHECK in its prompt with
  its own counts and a line to change course.  It is never stopped.
  `efrit-guard-enabled`, thresholds `efrit-guard-min-calls`,
  `efrit-guard-errors`, `efrit-guard-churn`.
- At the iteration cap, instead of a dead `failed`, the model writes a
  look-back with no tools: `Status: finished | blocked | continue`,
  then done, failed and why, left, plan, what to check.  Unattended
  (or at the YOLO level) a `continue` goes to a judge, a second
  request apart from the turn; only an explicit CONTINUE raises the
  cap one step, at most `efrit-lookback-max-continues` (2) times; a
  judge that fails or answers in no agreed shape ends the turn with
  the look-back as the answer.  The judge never approves a tool call
  and never grants anything.  `efrit-lookback-enabled`.
- Unattended, an unusual sandbox request is deferred, not denied: the
  turn waits on it as on a question (`waiting`), the question survives
  a restart, and your answer, from here, a paired device or the phone,
  runs the rest of the batch again with a one-time grant (the calls
  before it ran already and keep their results), or denies it and the
  model goes on, or stops the turn.  Only the three options or one
  plain word (`yes`, `no`, `stop`) count; a sentence is a no.
  `efrit-deferred-enabled`.
- Timers: `follow_up` (once) and `schedule` (every N seconds, daily at
  HH:MM) tools, or `M-x efrit-timers-show`, `efrit-timers-add`,
  `efrit-timers-cancel-id`.  A due timer starts a new turn of its
  session with the timer's text as the user's line and prompts
  answered by policy, after a running turn ends; it never answers a
  pending question.  Kept in `timers.json` (shared between Emacsen on
  one home); missed firings collapse to one; a turn a timer started
  may chain at most `efrit-timers-chain-max` (3) further `follow_up`s.
  `efrit-timers-enabled`.
- Notes: the model keeps facts, decisions (with their why) and
  rejected approaches per project (`note` / `notes` tools,
  `efrit-notes-show`), read into every request under a budget.  A note
  may supersede earlier ones; nothing is deleted by the model
  (`efrit-notes-add` and `efrit-notes-forget` are yours).
  `efrit-notes-consolidate` merges duplicates and marks stale notes;
  `efrit-notes-consolidate-daily` ("HH:MM") does it for every project
  once a day.  `efrit-notes-enabled`.
- `/handoff` replaces a long history with one written handoff (the old
  history is saved first, under the old session id; what you type
  while it is written queues); `/fork` opens a new agent buffer that
  starts from a copy of this one's history.  `efrit-handoff-max-chars`
  bounds what the handoff request reads.
- `efrit-complete-mode`: ghost text at point when typing pauses, TAB
  takes it, any other command drops it; no session, no tools, no
  sandbox.  `efrit-complete-model` picks the model.
- A call orphaned by a crash is marked as such at resume (the model
  is told it may have run); tool results leave room for the notes
  appended after them; the diagnostics note after an edit also names
  stray control and private-use characters; `buffer_info` describes a
  buffer's mode, minor modes and commands; an empty model response is
  retried like a dropped connection.

**Outside the agent buffer:**

- `M-x efrit-rewrite-region`: the model rewrites the selected text per
  your instruction; the change is drawn over the text itself (removed
  lines in red, new lines in green; `efrit-rewrite-preview` `buffer`
  for a diff popup instead), then it replaces the region (only if the
  region is unchanged since).
- `M-x efrit-edit-history-mode` (or the global variant) records what
  you change in a buffer as diffs, one entry per burst of typing, and
  the `edit-history` context source shows the model the latest ones:
  "continue what I was doing" works.  Off by default.
- A turn you cancel mid-answer keeps the text that arrived, marked
  `[answer cut short here]` in the history, so the next turn knows.
- `M-x efrit-scope-run`: run a library prompt (`explain`, `fix`,
  `document`, `tests`, `review`, `simplify`, or your own) over the
  region, the defun at point, or the buffer, as a turn in the agent
  buffer.  Prompts may use `{{{:text}}}`, `{{{:file}}}`, `{{{:mode}}}`,
  `{{{:scope}}}`, `{{{:lines}}}`.
- `M-x efrit-commit-message` in a commit buffer: a conventional commit
  message from the staged diff (read through VC); `C-u` asks for three
  and opens a pick panel.  A `.github/git-commit-instructions.md` in
  the repository is obeyed.
- A sandbox prompt for a shell line or an elisp form has `e`: edit the
  text, then allow; the edited text runs once, no standing grant.
- `eval_sexp` balances an unbalanced form before evaluation and tells
  the model; `edit_buffer` refuses positional edits to a buffer that
  changed since the model read it.

**Agent Buffer Keybindings:**

Actions use the `C-c` prefix so standard editing keys (`C-k`, `C-g`,
`C-h`, `C-M-*`, ...) keep their normal meaning in the input region.

| Key | Action |
|-----|--------|
| `TAB` / `S-TAB` | Move between sections |
| `M-n` / `M-p` | Next / previous tool call |
| `RET` | Expand/collapse tool at point |
| `RET` (input) | Send; steer while a turn runs |
| `M-RET` / `C-u RET` (input) | Queue for the next turn |
| `S-RET` / `C-j` (input) | Newline |
| `C-c C-c` | Send input / continue session |
| `C-c C-q` (input) | Show / drop queued inputs |
| `C-c C-w` | Copy the last answer |
| `C-c C-i` | Copy the session id |
| `C-c C-x` | Restart: fresh session, same windows |
| `C-c C-y` | Quote the region into the input (queued when busy) |
| `C-c C-z` / `C-c C-a` | Narrow to the last N turns / widen |
| `C-c C-f` | Open this session's transcript file |
| `C-c C-.` | Regenerate the last answer (`C-u`: edit the question) |
| `C-c C-;` / `C-c ;` | Dismiss / restore the current file's editor context |
| `C-c l` / `C-c t` / `C-c I` | Switch agent buffer / toggle this project's / new instance |
| `C-c C-b` / `C-c C-j` | Copy the code block at point / insert it in the other window |
| `+` / `-` / `=` (transcript), `C-c +` etc. | Resize the image at point, else all |
| `S-RET` on a list item | Continue the list; `TAB` / `S-TAB` indent it |
| `C-c C-k` | Cancel session |
| `C-c C-n` | New session |
| `C-c C-r` | Resume paused session |
| `C-c C-p` | Pause session |
| `C-c C-h` | Browse session history |
| `C-c C-t` | Toggle expand tool at point |
| `C-c C-e` | Expand all tool calls |
| `C-c C-d` | Collapse all tool calls |
| `C-c C-v` | Cycle verbosity (minimal/normal/verbose) |
| `C-c C-o` | Cycle display mode (minimal/smart/verbose) |
| `C-c C-g` | Refresh display |
| `C-c C-q` (conversation) | Quit buffer (session continues) |
| `1`-`4` | Select option when Claude asks (in input region) |
| `C-c ?` / `?` (transcript) | The buffer's command menu (transient) |

### Rich Tool Suite
Efrit provides Claude with 35+ tools:

| Category | Tools |
|----------|-------|
| **Code Execution** | `eval_sexp` (elisp), `shell_exec` (shell commands) |
| **File Editing** | `edit_file`, `create_file`, `undo_edit`, `format_file` |
| **Codebase Exploration** | `search_content`, `read_file`, `project_files`, `glob_files`, `file_info` |
| **Version Control** | `vcs_status`, `vcs_diff`, `vcs_log`, `vcs_blame` |
| **Task Management** | `todo_write`, `session_complete`, `request_user_input` |
| **Safety** | `confirm_action`, `checkpoint`, `restore_checkpoint`, `show_diff_preview` |
| **Diagnostics** | `get_diagnostics`, `elisp_docs` |
| **Issue Tracking** | `beads_ready`, `beads_create`, `beads_update`, `beads_close`, `beads_list` |
| **External** | `web_search`, `fetch_url`, `read_image` |
| **Buffer Management** | `buffer_create`, `display_in_buffer` |

### Robust Error Handling
- Circuit breaker prevents infinite loops
- Automatic error recovery and retry
- Security controls on shell commands

### AI-to-AI Communication
Other AI agents (Claude Code, Cursor, etc.) can interact with Efrit via file-based JSON queue for autonomous development.

### Mail and documents (Gnus, Google Drive, Google Calendar, Confluence)
`efrit-gnus` analyzes selected Gnus articles with a library of two-part
prompts (`M-x efrit-prompts-manage`), and the model gets `gnus_search`
and `gnus_articles`. Documents the articles link to, and documents
related to them (the notes Calendar attached to the meeting, the
Confluence page with the same title), are fetched through
`efrit-documents` and its sources; `doc_search` and `doc_fetch` let the
model look for more. Setup, including which Google APIs to enable in
the Cloud console, is in [docs/DOCUMENTS.md](docs/DOCUMENTS.md).

## Installation

### Prerequisites
- Emacs 29.1+
- Anthropic API key from [console.anthropic.com](https://console.anthropic.com/)

### Quick Start

```bash
git clone https://github.com/steveyegge/efrit.git
cd efrit
```

Generate the autoloads once (`make autoloads`), then add to
`~/.emacs.d/init.el`:

```elisp
(add-to-list 'load-path "/path/to/efrit/lisp")
(load "efrit-autoloads")   ; every command available lazily, incl. efrit-doctor
```

or, to load everything eagerly, `(require 'efrit)` instead of the
`load`.  With `use-package :load-path`, put the `load` in `:init`
(see `docs/examples/proxy-config.el`).

### API Key Configuration

**Option A: Encrypted authinfo (recommended)**

Create `~/.authinfo.gpg`:
```
machine api.anthropic.com login personal password YOUR_API_KEY_HERE
```

**Option B: Environment variable**
```bash
export ANTHROPIC_API_KEY="sk-your-key-here"
```

**Option C: Plain authinfo**

Create `~/.authinfo`:
```
machine api.anthropic.com login personal password YOUR_API_KEY_HERE
```

Verify with `M-x efrit-doctor`.

## Usage

### When to Use Each Mode

| Mode | Use When | Tools Available |
|------|----------|-----------------|
| **`efrit-do`** | Quick agentic commands, shows progress in minibuffer | Full suite (35+ tools) |
| **`efrit-agent`** | Complex tasks needing visibility and interaction | Full suite + structured UI |

**Decision guide:**
- **Just asking?** → `M-x efrit` (the same buffer; a question is a turn with read-only tools)
- **Quick command?** → `efrit-do` (runs in background, shows progress buffer)
- **Complex task?** → `efrit-agent` (real-time visibility, can guide mid-session)

**Key differences:**
- `efrit-do`: Fire-and-forget, progress buffer with raw output
- `efrit-agent`: Interactive session buffer with expandable tool calls, TODO tracking, and mid-session guidance (`i` key)

### Commands

| Command | Description |
|---------|-------------|
| `M-x efrit-do` | Execute natural language command asynchronously with progress buffer |
| `M-x efrit-agent` | Open the structured agent session buffer |
| `M-x efrit-do-sync` | Execute natural language command synchronously (blocking) |
| `M-x efrit-do-silently` | Execute command asynchronously without showing progress buffer |
| `M-x efrit-do-show-progress` | Show the progress buffer for the active command |
| `M-x efrit-do-show-queue` | Show commands queued for execution |
| `M-x efrit-doctor` | Run diagnostics |
| `M-x efrit-help` | Show help |

### Examples

**Simple queries:**
```
M-x efrit-do RET
> what buffer am I in?
```

**Code exploration:**
```
M-x efrit-do RET
> search for all uses of 'defcustom' in this project and list them
```

**Multi-step tasks:**
```
M-x efrit-do RET
> create a new elisp file with a function that reverses a string, include proper headers
```

**Shell integration:**
```
M-x efrit-do RET
> run git log --oneline -10 and summarize the recent changes
```

**Conversational:**
```
M-x efrit RET
> Help me understand how the error handling works in this file
[analyzes current buffer and explains]
> Can you refactor it to use condition-case-unless-debug instead?
```

### Agentic Workflows

**Bug fix workflow:**
```
M-x efrit-agent RET
> The function `my-parse-data` throws an error on empty input. Find and fix it.

Claude will:
1. Search for the function definition
2. Analyze the code
3. Identify the bug
4. Create the fix with edit_file
5. Show you the diff for review
```

**Refactoring workflow:**
```
M-x efrit-agent RET
> Refactor all uses of deprecated `my-old-api` to use `my-new-api` in this project

Claude will:
1. Find all occurrences with search_content
2. Create a TODO list for each file
3. Edit each file, showing progress
4. Verify changes compile
```

**Mid-session guidance:**
While Claude is working, you can:
- Press `i` to inject guidance: "Focus on the src/ directory only"
- Press `k` to cancel if going wrong direction
- Wait for questions - Claude will ask via `request_user_input` and you can respond directly in the buffer

**Providing corrections:**
When Claude asks a question, you can:
- Type your response after the `>` prompt and press `C-c C-s` to send
- Press `1`, `2`, `3`, or `4` to select from offered options
- Type "actually, I meant..." to correct course

### Async Execution (Default Behavior)

By default, `efrit-do` executes asynchronously:

```
M-x efrit-do RET
> create a buffer with a function to reverse strings
```

Efrit automatically:
1. Displays a **progress buffer** with real-time updates on Claude's thinking and tool execution
2. Supports **interruption** with `C-g` (keyboard-quit)
3. **Queues commands** if another command is already running (use `efrit-do-show-queue` to view)
4. Shows **session status** in the minibuffer and modeline

The progress buffer shows:
- Claude's reasoning and tool calls
- Results from each step
- Time elapsed

### Synchronous Execution (Legacy)

For simpler tasks or scripting, use `efrit-do-sync` for blocking execution:

```elisp
(efrit-do-sync "list all python files in current directory")
```

This is the older API that waits for completion before returning.

### Background Execution

To run a command without showing the progress buffer:

```
M-x efrit-do-silently RET
> long running task...
```

Progress is visible in the minibuffer. Show the buffer later with `M-x efrit-do-show-progress`.

### Key Bindings

Enable the global keymap:
```elisp
(efrit-setup-keybindings)  ; Binds C-c C-e prefix
```

Then use:
- `C-c C-e c` - Chat interface
- `C-c C-e d` - Async command with progress buffer
- `C-c C-e D` - Async command in background
- `C-c C-e q` - Start remote queue
- `C-c C-e Q` - Queue status

## Agent Communication (MCP)

AI agents can interact with Efrit via the Model Context Protocol:

```elisp
(efrit-remote-queue-start)  ; Start the queue
```

**Request format:**
```json
{
  "id": "req_001",
  "version": "1.0.0",
  "type": "tool",
  "content": "{\"name\":\"read_file\",\"input\":{\"path\":\"a.el\"}}",
  "timestamp": "2025-11-28T20:00:00Z"
}
```

Types: `tool` (one tool of efrit's catalog by name, `content` a JSON `{"name", "input"}` as the model sends it; the call gets the same consent and sandbox checks as the model's own, `eval_sexp` included), `command` (natural language), `status` (health check)

**Response format:**
```json
{
  "id": "req_001",
  "version": "1.0.0",
  "status": "success",
  "result": "*scratch*",
  "timestamp": "2025-11-28T20:00:01Z"
}
```

See [mcp/README.md](mcp/README.md) for MCP server setup.

## Migration Guide

If you have existing keybindings or configurations using older Efrit APIs:

**Old name** → **New name** | **Status**
--- | --- | ---
`efrit-do` (sync) | `efrit-do-sync` | Deprecated
`efrit-do-async` | `efrit-do` | Primary interface
`efrit-do-async-legacy` | — | Do not use

If you have in your `init.el`:
```elisp
;; OLD: sync command (blocking)
(global-set-key (kbd "C-c C-e d") 'efrit-do)

;; NEW: use async command with progress buffer
(global-set-key (kbd "C-c C-e d") 'efrit-do)
```

Or if you have code calling `efrit-do-async`:
```elisp
;; OLD: explicit async
(efrit-do-async "your command")

;; NEW: efrit-do is async by default
(efrit-do "your command")
```

The async API is now recommended for all use cases. Use `efrit-do-sync` only if you need blocking behavior (e.g., in scripts where waiting for completion is required).

## Configuration

```elisp
;; Model selection (default: claude-sonnet-5-5).  A gateway may take
;; a short alias such as "sonnet"; api.anthropic.com wants the full id.
(setq efrit-default-model "claude-sonnet-5-5")

;; Max tokens per response
(setq efrit-max-tokens 8192)

;; Data directory
(setq efrit-data-directory (expand-file-name ".efrit" user-emacs-directory))

;; Enable debug logging
(setq efrit-log-level 'debug)

;; Progress buffer configuration
(setq efrit-do-show-progress-buffer t)  ; Show progress buffer automatically
(setq efrit-do-queue-max-size 10)       ; Max commands to queue
```

### Version control

The `vcs_status`, `vcs_diff`, `vcs_log` and `vcs_blame` tools, the
project file list and checkpoints all go through Emacs's VC layer, not
a `git` subprocess, so they work wherever VC does (local, TRAMP) with
your VC settings.  A `checkpoint` is a Git stash named
`efrit-checkpoint <id>: <description>`; you will see it in `git stash
list` and Magit.  In a tree without Git, checkpoints are file snapshots
under `.efrit/checkpoints/`.

### Remote hosts (TRAMP)

A path with a TRAMP prefix is on another machine, and the local
project's default grants never apply to it, even when the project root
itself is remote.  What the model may read or write there is decided
per host:

```elisp
(setq efrit-sandbox-remote-hosts
      '(("build-box"          . (:read allow :write ask))
        ("prod-"              . (:read once  :write deny))
        ("/sudo:"             . (:read deny  :write deny))))
(setq efrit-sandbox-remote-default '(:read ask :write once))
```

A host entry matches the TRAMP identity (`/ssh:me@box:`), the host
name, or a host suffix.  `allow` needs no prompt, `ask` prompts with
the usual once / session / project scopes, `once` prompts and only a
one-time grant is offered, `deny` refuses without a prompt.  The
policy covers every path the sandbox sees: the file tools, elisp
evaluated by `eval_sexp` (through the file-name handler), buffers
visiting remote files, and shell commands run in a remote project root
(governed by the host's write policy).  The sandbox decides lexically
for remote paths and never opens a connection to ask.  `M-x
efrit-permissions` shows and edits both variables.

### Elisp Evaluation Safety

Efrit includes safety controls for `eval_sexp`:

```elisp
;; Timeout for elisp evaluation (default: 30 seconds)
(setq efrit-tools-eval-timeout 30)

;; Disable elisp evaluation entirely (Claude uses predefined tools only)
(setq efrit-tools-sexp-evaluation-enabled nil)
```

See [SECURITY.md](SECURITY.md) for full security configuration.

### Shell Command Security

Efrit restricts which shell commands Claude can execute. By default, a wide range of development tools are allowed (git, npm, cargo, go, python, etc.).

```elisp
;; Disable all shell security checks (trust Claude completely)
(setq efrit-do-shell-security-enabled nil)

;; OR allow all commands but keep forbidden pattern checks
(setq efrit-do-allowed-shell-commands '("*"))

;; Add additional allowed commands
(add-to-list 'efrit-do-allowed-shell-commands "mycustomtool")

;; Disable forbidden pattern checking
(setq efrit-do-forbidden-shell-patterns nil)
```

The default forbidden patterns block truly dangerous commands like `sudo`, `shutdown`, and shell command injection via `$(...)` or backticks.

## Data Directory

By default, all data lives under `.efrit/` inside `user-emacs-directory`:

```
.efrit/
├── cache/       # Temporary cache
├── context/     # Context persistence
├── queues/      # AI communication (requests/responses/processing/archive)
├── logs/        # Debug logs
└── sessions/    # Session data
```

## Troubleshooting

**Check installation:**
```elisp
M-x efrit-doctor
```

**API issues:**
```elisp
M-: (efrit-common-get-api-key)  ; Should return your key
```

**Debug logging:**
```elisp
(setq efrit-log-level 'debug)
M-x efrit-log-show
```

**View errors:**
```elisp
M-x efrit-show-errors
```

## Development

```bash
make compile  # Byte-compile elisp
make test     # Run test suite
```

Beyond the unit tests: `M-x efrit-testdrive` runs a dozen short model
turns in a throwaway project and checks every outcome itself (section
13 plays host and peers of efrit-sync in one Emacs, section 14 runs
the walk-away batch: deferred permissions, timers, look-back, guard,
notes, handoff); `M-x efrit-testdrive-tour` shows what only eyes can
check.  Across real machines, `bin/efrit-live` drives several Emacsen
through `emacsclient` (local, or `ssh HOST emacsclient -e`) and runs
the plan's steps where they belong: `bin/efrit-live phase2 HOST PEER`
for the ssh pair, `phase3 HOST PEER ADDR` for TLS, `phase1 MACHINE`
for the one-Emacs batch, `observe MACHINE STEP` to watch for what a
phone does.  Every step is also `M-x efrit-live` in that Emacs;
`M-x efrit-live-report` tabulates the results (`live-results.jsonl`
under the data directory).

See [DEVELOPMENT.md](DEVELOPMENT.md) for contributor guidelines.

## Architecture

Efrit follows the **Pure Executor** principle:
- Claude decides what to do
- Efrit executes those decisions
- No pattern matching or heuristics in the client

See [ARCHITECTURE.md](ARCHITECTURE.md) for design details.

## License

Apache License 2.0. See [LICENSE](LICENSE).
