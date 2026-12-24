# Changelog

All notable changes to Efrit will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Changed
- **API Simplification**: `efrit-do` is now the primary async interface (non-blocking execution with progress buffer)
  - Old `efrit-do` (sync) renamed to `efrit-do-sync`
  - Old `efrit-do-async` renamed to `efrit-do`
  - Old `efrit-do-async-legacy` deprecated (use `efrit-do-sync` instead)
- **Documentation**: Added migration guide in README for users upgrading from previous versions
- **Key bindings**: Updated default keybinding documentation to reflect new async-first approach

### Added
- **Progress buffer integration**: Async commands now show real-time progress with thinking and tool execution
- **Command queuing**: Support for queuing commands while another is running
- **Background execution**: `efrit-do-silently` for non-blocking execution without visible progress buffer
- **Progress visualization**: Interactive progress buffer with session status updates

### Deprecated
- `efrit-do-sync`: Use `efrit-do` for async or if blocking is needed use `efrit-do-sync` explicitly
- `efrit-do-async-legacy`: Use `efrit-do-sync` if blocking behavior is required
- `efrit-do-async`: Use `efrit-do` (now the primary interface)
- `efrit-api-url`: Use `efrit-api-base-url` in efrit-common.el instead. The legacy variable still works as an override but is deprecated.


## [0.39.4] - 2026-12-23

### Added
- A `start_session` tool. It makes an agent buffer for a directory and
  starts its first turn with a message that the model wrote. The user
  is asked at each call, with the directory and the message in view.
  No grant covers it, and with nobody at the keyboard it is refused.
- `vcs_stage`, `vcs_unstage`, `vcs_commit` and `vcs_push` tools. A
  push asks the user every time.
- Key `x` ("explain first") at the approval prompt. The request stays
  undecided: the model gives its reason and makes the same request
  again.
- A reviewer model for each agent: the "reviewer model" submenu of the
  approval dropdown, and `M-x efrit-select-session-review-model`.
- The reviewer decides a raise of the per-turn limits of API calls and
  of tool calls at the approval levels in
  `efrit-limits-reviewer-raise-levels` (verify, auto, YOLO). The
  look-back at the limit is the proposal, with a line "More calls: N".
  After `efrit-lookback-max-continues` raises in one turn the user is
  asked as before.
- `efrit-repl-context-compress-to` (0.5). A request over the context
  budget is elided until the text of its messages is that fraction of
  its size. nil elides only until the request fits.
- A read tool reads the buffer of a local file that is open, inside
  the project or not, with no grant: `read_buffer`, `buffer_info`,
  `buffer_scan`, `editor_state`, and the buffer argument of
  `symbol_info`, `live_state` and `key_bindings`. A protected file, a
  remote file and a guarded buffer with no file keep their rules.
  `read_buffer` takes `refresh`, which reverts a buffer with no
  unsaved edits when its file changed on disk.
- The option list of a question ends with a button "type something
  else". Key `e` on the button of an option puts that option in the
  input for editing.
- `make test-unit` prints the output of each failed test and takes
  `TEST_SELECTOR`, a regexp on test names.

### Changed
- Per-turn limits by approval level: 1000 tool calls and 1000 API
  calls at levels verify and auto, 5000 of each at YOLO
  (`efrit-do-max-tool-calls-by-level`,
  `efrit-limits-max-iterations-by-level`). Level manual keeps the
  plain options.
- The working-seconds limit is raised without a question at levels
  verify, auto and YOLO.
- Settings and grants use one key for a project root, and settings go
  to the checkout that holds the root, as grants do. A settings file
  below the checkout root is not read: move it to
  `<checkout>/.efrit/settings.json`.
- `*Messages*` is not a guarded buffer.
- A session with no chosen directory is rooted at the checkout of the
  buffer's directory. An instance made for a directory, and `/cd`,
  stay as given.
- A question from the model is answered from one list in the chat. No
  popup opens.
- The project notes and the TODO list go in an `<efrit-state>` block
  at the end of the last user message of a request, after the cache
  breakpoint. The system prompt does not hold them, so a `todo_write`
  leaves the system prompt as it was.
- Two instruction files with the same text reach the prompt once. The
  more specific file keeps the text.
- A retry of a request inside the retry budget goes to the efrit log
  and is not shown in the transcript.
- `eval_sexp` refuses a form that names an option behind a per-turn
  limit.
- The test Emacs of `bin/efrit-tui` is isolated before efrit loads: it
  works in a scratch directory, efrit keeps its data there, and it
  finds no API key. `EFRIT_TUI_SCRATCH` names the directory,
  `EFRIT_TUI_API=real` leaves the key reachable, and
  `EFRIT_TUI_INIT=user` isolates nothing.
- A write under the `.git` entry of a work tree is denied whatever the
  grants say: the `.git` directory, everything under it, and the
  `.git` file of a worktree or a submodule
  (`efrit-sandbox-always-deny-write`). git runs the programs in
  `.git/hooks` and obeys `.git/config`. A read is allowed as before. A
  command line is not a path, and the shell capability decides it. A
  customized value of the option does not get the new entry.

### Fixed
- An answer that was cut inside a tool call does not end the turn.
- An answer with no text and no tool call that stopped at `max_tokens`
  ends the turn with an error that names the limit. The request is not
  sent again.
- The context guard counts a request as the API does: it uses the
  input count that the last response reported. A request that the API
  refuses as too long is elided and sent again once.
- `read_image` sends the image to the model. It sent the path, the
  size and the type only.
- `vcs_status` counts ahead and behind with `git rev-list`, and
  reports null, not 0, when the count is unknown.
- A log read through `efrit-vcs-log` leaves the caller's buffer
  current.
- efrit-buffer-watch keeps the modification tick only. A
  `track-changes` tracker cleared the `before-change-functions` of an
  agent buffer.
- A "$" in `TEST_SELECTOR` reaches the test runner.
- `<return>` reaches an open transient menu with point in the input.
  The input keymap bound `<return>`, and a menu with a RET suffix
  refused the key.
- A typed answer to a question keeps its digits: after any typed text
  a digit is text, not the key of an option.
- The hard tool-call caps follow a raise of the tool-call limit.
- A retry timer that fires more than
  `efrit-reconnect-late-timer-seconds` (60) late starts the count of
  retries over. A laptop that slept spent the retry budget in its
  sleep.
- During a request the header names the key that cancels the turn. The
  text header named `k`, which inserts a letter.
- efrit's global advice is installed once, not for each agent buffer:
  `efrit-agent-mode` in a new buffer reaches no advice installer when
  the advice is in place. The eval sandbox refuses an installer inside
  an eval, and its refusal names the efrit functions that reached the
  installer.
- An agent buffer whose setup or first turn fails is killed, and
  nobody is asked (`efrit-agent-instance-discard`).

## [0.39.3] - 2026-12-15

### Added
- A streamed answer that arrives complete and holds no text and no tool
  call is saved as it came: the request body and the raw event stream
  go under the data directory's `logs/` as `empty-answer-<stamp>-<purpose>.request.json`
  and `.response.sse`, named in the log. The look-back under YOLO
  still ends with "the model returned nothing" (1.5b, 2026-12-15:
  one output token and `end_turn`, three times) and nothing kept the
  bytes that would say why.

### Fixed
- The live harness requires efrit-repl-session itself. In a fresh
  Emacs step 1.0 failed with `void-function efrit-repl-session-id`:
  the interpreter resolves a call's function before it evaluates the
  argument whose own call would have loaded the file.

## [0.39.2] - 2026-12-15

### Fixed
- The look-back request at the round limit keeps the tools in the
  request and forbids their use with `tool_choice` `none`, instead of
  sending a request without tools. A request whose history holds
  tool_use and tool_result blocks but defines no tools is one the API
  rejects; the route in use answered it with one token and `end_turn`,
  three times in a row, and the turn ended with "the model returned
  nothing" (live drives 2026-12-14 and 2026-12-15, steps 1.5a and
  1.5b). Dropping the tools had also moved the cached prefix.

## [0.39.1] - 2026-12-15

### Added
- `M-x efrit-doctor` warns when efrit files changed on disk after this
  Emacs loaded them, names them, and offers "Reload efrit now". Code
  autoloaded later runs the new version against neighbours that still
  run the old (a `wrong-number-of-arguments` from a button or a tool is
  the symptom). The test drive's code line uses the same check
  (`efrit-reload-stale-features`).

## [0.39.0] - 2026-12-15

The leftovers of 0.38.0 and the last prompts that waited on another
session's menu.

### Security
- `define_tool`'s own prompt (`efrit-sandbox-approve-once`) no longer
  waits on another session's open menu: the turn pauses with "Ask me
  now and go on / Skip it and go on / Stop here", and "Ask me now"
  re-runs the call so its own prompt opens; the allow grants nothing.
  Under `efrit-do` the request is denied with the usual words.
- `confirm_action` and `show_diff_preview` asked while another
  session's prompt is open pause the turn the same way; under
  `efrit-do` the result says the user could not be asked and why.
- A limit reached while another session's prompt is open pauses the
  turn with a `limits` question (four buttons) instead of waiting on
  that menu; your answer in the agent buffer raises the limit or stops
  the turn, in the same turn. Otherwise the limits prompt is unchanged.
- A paused turn whose deferred record only asks again survives a
  restart as such (`on_allow` is persisted): the allow after the
  restart asks, it does not grant.
- The unattended policy answer is read before the wait for another
  session's prompt (it needs no menu).
- A sandbox prompt or refusal reached from inside a run_ert,
  load_project_file, reproduce_command or probe_command form names
  that tool, not eval_sexp; the menu offers `e` on every Lisp form
  prompt, the lisp-dev tools' included.
- An always-denied path refusal publishes `sandbox-denied` like every
  other refusal.
- A tool call from bin/efrit or the MCP queue during an efrit-do
  command no longer logs into that command's session.
- `M-x efrit-settings-trust-project` and the doctor's register button
  ask about each `.efrit/` file and record only the ones confirmed;
  the Lisp call without CONFIRM records them as before. An unconfirmed
  `.efrit/settings.json` or `sandbox.json` read while another session's
  prompt is open is not cached as empty: the next read asks.

### Added
- `buffer_scan` stops at `efrit-tool-introspect-scan-max-seconds`
  (default 10 s) with what it found, `truncated` set and a warning
  naming how many buffers were scanned.

### Changed
- efrit-do installs the session's persist hooks when a command's
  session is created, so an Emacs killed during the first command keeps
  its context.
- The per-writer id helpers (`efrit-shared-id-*`) live in
  efrit-settings; efrit-notes no longer loads efrit-timers.
- The agent buffer's unused boxed status-line pair is parked under
  attic/ with the legacy renderer; the one-second timer only refreshes
  the mode line.

### Fixed
- An answer to a paused turn's question (connection, limit, deferred
  permission) appears once in the transcript, not twice.
- The model's result for a deferred `confirm_action` or
  `show_diff_preview` names the tool, not a missing capability.
- A tool's `signal` choice for its own prompt does not reach a prompt
  another session opens inside that prompt's recursive edit; those
  wait as before.

## [0.38.0] - 2026-12-15

Item 9 of the 2026-12 adversarial review: the fixers' skipped
optionals and the unassigned findings (B9.1 to B9.35).

### Security
- The reviewer's verdict is the JSON object that opens its answer
  (whitespace or one code fence before it); prose first, or an approve
  followed by an object that rejects, counts as no verdict and
  `efrit-review-on-failure` decides. A reject that opens the answer
  stands whatever follows it.
- The reviewer's confidence travels inside its verdict
  (`efrit-review-verdict`, `efrit-review-vouch`); `efrit-review--last-vouch`
  is gone, so one batch's vouch is never read for another batch or
  session. The "emacs: testing" vouch is honoured only at an approval
  level where the reviewer may vouch, and an external Emacs it lets
  through is asked about every time: no standing `shell` grant (the
  `auto` level's default) runs it unseen.
- The sandbox check is twelve rules in one ordered list
  (`efrit-sandbox-check-rules`), each a function that returns a verdict;
  the order and each rule are covered by tests. No decision changed.
- The sandbox prompt for load_project_file, run_ert, reproduce_command
  and probe_command names that tool, not eval_sexp; a form edited at
  the prompt runs for the tool that asked.
- search_content (Elisp fallback) and buffer_scan refuse a regexp that
  nests a quantifier (`\(a*\)*`, `a+\{2,\}`) and match other patterns
  one line at a time, so the time budget can stop a slow pattern inside
  one file; a pattern that can match a newline still searches across
  lines.
- get_last_error returns the backtrace frames at the signal (function
  names only, never argument values) on Emacs 30+; `debug-on-error` and
  `debugger` are left alone.
- Tool inputs: a wrong type, a missing or null required member inside
  todos[], changes[], stubs[] or annotations[] is a tool error that
  names the member instead of an internal error; a whole float stands
  for an integer there too; a null optional member is absent.

### Added
- The sandbox menu's `e`, `?`, `y` and `b` work on the whole form when
  the detail was cut; the heading keeps the cut form; the in-menu
  details view is capped at `efrit-sandbox-ui-details-view-lines` (60)
  and points at `b`.
- Reconnect gives up on a request that fails
  `efrit-reconnect-waiting-max-failures` (10) times in a row while
  waiting with the endpoint answering its probe; the turn ends with the
  error instead of re-sending the conversation forever, in unattended
  mode too. A probe that finds the endpoint down starts the count over.
- Timer and note ids are strings unique per Emacs process
  (`#k3x9a-7`), so two Emacsen sharing timers.json or notes.json never
  mint the same id and drop each other's entry; old numeric ids stay
  valid; `cancel_timer`'s `id` and `note`'s `replaces` take strings.
- The cross-session routine history (tool-patterns.json) is written
  once when a turn ends, when Emacs exits, or after
  `efrit-tool-defs-history-idle-seconds` (30), instead of at every new
  call shape; a save merges what another Emacs wrote; at most
  `efrit-tool-defs-history-max-roots` (20) projects are kept.
- The undo directory drops entries untouched for
  `efrit-undo-edit-max-age-days` (default 30) at each registered edit.
- `@` file completion lists new files after
  `efrit-agent-mention-files-cache-seconds` (default 5), with company
  and corfu too; the `completion-in-region-mode-hook` entry is gone.
- The session diff computes each file's diff once and reuses it while
  the file, its visiting buffer and (under version control) HEAD stand
  still; a file outside version control larger than
  `efrit-session-diff-max-snapshot-bytes` (256 kB) is tracked without a
  copy of its text and named as too large to diff.
- The efrit-sync TLS peer connects without freezing Emacs: an
  unreachable or down host fails on `efrit-sync-tls-connect-seconds`
  (15 s) or at once when the kernel or the resolver says so, and the
  reconnect backoff takes it from there; the certificate pin is checked
  before any byte goes out. The WebSocket client (T3) opens
  asynchronously; `efrit-websocket-connect-timeout` now covers the TCP
  connect and TLS as well as the upgrade, and a refused or unreachable
  host reaches ON-ERROR and ON-CLOSE instead of blocking.
- The live harness pairs its peer under an identity of its own
  (`efrit-live-<time>`); `2.3-host` records the device that took the
  run's code from the host's peer records and fails when none did, so
  `2.10-host` can no longer revoke a device you still use.
- The drive's "No grant leaked outside the project" step diffs the
  whole session grant table against a snapshot taken before section 2,
  so a grant filed under another checkout is caught.
- One rule for where a turn starts (`efrit-agent-turn-starts`), shared
  by narrowing, turn folding and the attention ring: a queued or steer
  line drawn right after a turn counts as its own turn everywhere.

### Changed
- Requiring efrit-agent, efrit-do, efrit-session, efrit-session-metrics
  or efrit-context-sources no longer installs hooks, advice or timers
  or reads the context files; the first agent buffer and efrit-do's
  first command do (`efrit-agent--ensure-global-hooks`,
  `efrit-session-ensure`, `efrit-context-refresh-ensure`, each with a
  disable). `efrit-last-error-mode` and the timer poll stay on at load
  on purpose. efrit-do reads the persisted context once per Emacs
  instead of once per command.
- The code-review commit hook is on `vc-checkin-hook` and
  `magit-post-commit-hook` only while a staged review waits for its
  commit.
- `efrit-do-next` runs the next queued command through `efrit-do`;
  while a session runs it leaves the queue alone and says so.
- `efrit-resume-session` is the agent command only, autoloaded from
  efrit-agent; the efrit-do transcript browser's command is
  `efrit-do-resume-session`.
- The streaming transport collects text, thinking and tool-input deltas
  per block and joins them once; a 200 kB answer in 10 000 deltas costs
  about 0.08 s of filter time instead of about 0.7 s (measured in the
  sandbox with `benchmark-run`).
- Dead code parked under attic/: the efrit-do session-history browser,
  the queue's legacy processing hooks, efrit-do's load-time context
  setup, the efrit-common path validators, the `<elisp>` block
  extractor, three session leftovers and the todo-workflow script.
  test/README.md describes the current suite; ARCHITECTURE.md's
  dependency list matches the code.

### Fixed
- A synced peer buffer redraws a message where it was, so a steer echo,
  a note or a tool row that arrived after it stays below it, and
  streaming updates no longer leave blank lines behind.
- A T3 connect that is refused, unreachable or fails its handshake now
  ends with "connection closed" instead of staying on "connecting";
  reconnecting no longer reports the old socket's close as a failure.
- A tool dispatch error whose message contains "Quit" is an error
  result; only a real C-g ends the turn as interrupted.
- The advisor line survives a null probability, score or level from the
  decision backend; an answer it cannot read yields
  `[ADVISOR: unavailable (…)]` instead of no line and a 3 s wait.
- Timer turns with per-writer ids count toward `efrit-timers-chain-max`;
  the diagnose popup's "Last Emacs error" row shows the error text;
  `1.4a` prints the string timer id; info_lookup's `exact` and
  buffer_info's `commands` read false however the transport wrote it.

## [0.37.0] - 2026-12-14

The open items of the 2026-12 adversarial review, items 1 to 8.

### Security
- A registered project's `.efrit/settings.json`, `.efrit/sandbox.json`
  and `.efrit/tools.json` count only while their content matches what
  you confirmed: a pull that changes one opens a prompt with the diff;
  until you say yes the file is ignored and a note in the agent buffer
  says so. Files efrit writes are confirmed as written;
  `M-x efrit-settings-trust-project` confirms the files present. After
  this upgrade every registered project's existing files ask once;
  `M-x efrit-doctor` lists them with a Confirm button so you can do it
  before the next turn.
- `define_tool` and `undefine_tool` refuse the project scope while the
  project's `tools.json` is not confirmed, instead of rewriting it and
  confirming what it held.
- The model can never write efrit's project registry (`projects.json`),
  the confirmed copies under `trusted/`, or rename or delete the data
  directory itself, whatever path the data directory has; the rest of
  the data directory stays a housekeeping place.
- `bin/efrit eval` runs through efrit's `eval_sexp` tool when efrit is
  loaded: the eval walker, the grants, the sandbox prompt, the circuit
  breaker and the audit apply as they do to the model, and the envelope
  says `"sandbox": "efrit"`; a bare Emacs still evaluates directly and
  says `"sandbox": "none"`. `bin/efrit stop` asks the same way. In the
  efrit mode `eval` and `stop` wait for your answer without a timeout
  unless `-t` is given. The sandbox prompt, its details and the
  transcript line say that the form came from `bin/efrit` (or the MCP
  queue), not from the model.
- A `tool` request from the MCP queue runs as a turn of its own
  (begin/end turn, breaker and rate limits reset, origin `mcp` in the
  transcript).

### Added
- While one agent buffer's sandbox menu is open, another session's
  unusual request no longer waits on that menu (which froze it): the
  request is kept for you, the second turn pauses with a permission
  question whose note and result say another session's prompt is open,
  and `Allow it once and go on` runs the call when you get to it. Under
  `efrit-do` the request is denied and the result says why.
- User-defined tools are per project: two agent buffers in two projects
  each see the global definitions plus their own project's, and one
  project's turn start no longer drops the other's tools.
- `M-x efrit-doctor` names a `.efrit/` file that is present but ignored
  (project not registered, or not confirmed) with a button that
  registers and confirms, or confirms, through the prompt, and an image
  cache left in the old temporary location with a button that deletes
  it. The doctor reads project files without opening the prompt, and so
  does `M-x efrit-permissions`, whose project heading names the files
  it ignores.
- efrit-sync negotiates capabilities in the handshake: `hello` and
  `welcome` carry a list, each side keeps the intersection, and a peer
  or host from before the list gets the old protocol and a transcript
  note that it is outdated. The protocol number stays 1.
- Shared buffers carry an epoch: ops made before the host re-identified
  its text are dropped instead of landing at random places, and edits
  kept while a link was down are dropped when the host's epoch changed
  meanwhile.
- Shared-buffer op frames are numbered per device; host and replicas
  detect a lost or repeated frame and re-sync, and a digest from before
  the host took a replica's last frame no longer causes a spurious
  re-sync.
- A peer accepts a session snapshot, a shared-buffer snapshot or a
  session list only when it asked for it; the host invites
  (`buf.stale`, `sessions.changed`) instead of pushing to such a peer,
  and a reply's handler is filed before the request is sent.
- test/test-followup-K.el fails the build if a live file requires a
  parked feature or `attic/` reaches `load-path`.

### Changed
- Dead code moves to a top-level `attic/` directory, outside every load
  path: the EIEIO context builder, metrics and diff classes, the second
  UI stack (`efrit-ui*`), the agent buffer's old full-buffer renderer,
  and the executor's unused `url-retrieve` callback; each file says
  when and why, and `attic/README.md` says how to run its tests or bring
  it back. `M-x efrit-dashboard`, `efrit-todos-show` and
  `efrit-modeline-enable` are no longer autoloaded; `efrit-agent-dashboard`
  is the dashboard.
- The remote queue writes responses to a `.tmp` name and renames them
  into place, takes a request a client renamed into the directory,
  ignores partial files and sweeps stale ones; the MCP client's cleanup
  removes stale partial responses.

### Fixed
- A question menu held back while another session's sandbox prompt was
  open now opens when that prompt closes (the reopen signalled and never
  ran), and several sessions' menus open one after the other instead of
  the newest replacing the rest. An answer typed in one agent buffer
  closes that buffer's menu only, not another session's.
- A `.efrit/` file in a project that is not registered is named once per
  session in the agent buffer, not only in the log.
- `make compile` passes its top-level lint again: the `defvar` inside
  `efrit-version` moved to top level.

## [0.36.4] - 2026-12-14

### Fixed
- Live step 1.5b: under YOLO a read the model wanders into outside the
  project (a symlink out of `/usr/share`) now defers and pauses the
  turn, as it should; the step denies such a pause, up to three times,
  and judges the look-back verdicts that came before it.

## [0.36.3] - 2026-12-14

### Fixed
- Killing an agent buffer that only renders a session (a sync peer
  buffer in the same Emacs, under the host session's id) no longer
  forgets that session.  `efrit-agent--forget-session-on-kill` ran
  `efrit-session-forget` for the id and dropped the owner's live
  session from the registry and every per-session table: from then on
  the owner's level read as unset, the reviewer ran under YOLO, and
  an unusual sandbox request was refused instead of deferred.  Only
  the session's own buffer forgets it.  Found by the test drive:
  section 13 pairs with itself and kills its peer buffer; the section
  14 deferral steps then failed in the drive and passed alone.

## [0.36.2] - 2026-12-14

### Security
- The approval level that gates a tool is the running session's.
  `efrit-approval--session` preferred the agent session of whatever
  buffer was current, and a tool runs from a process sentinel in the
  buffer the user happens to be in: with a second agent buffer
  current, one session's tools took the other session's level for
  their prompts (answered by policy or not), their default grants,
  their review and their model.  The running session now comes first;
  the buffer's own session serves the header
  (`efrit-approval-buffer-level`) and the set commands
  (`efrit-approval-set`, `efrit-session-set-model`,
  `efrit-approval-set-advisor`), which act on the agent in front of
  the user.

### Fixed
- Killing an agent buffer with an open question (a deferred
  permission, a question of the model's) closes its menu.  The menu
  lives in the minibuffer area and stood there with nothing behind it
  to take the answer.
- The test drive keeps its log: `*efrit-log*` is uncapped for the run
  (`efrit-testdrive-log-lines`) and saved under the data directory's
  `logs/`, named at the end of the report.  At the debug level the
  1000-line cap lost the lines of an early failed step within a
  minute.

## [0.36.1] - 2026-12-14

The first live drive of 0.36.0 (90 PASS, 7 FAIL, 2 SKIP): four of the
failures were the drive's own, two were drive expectations behind
0.36.0's changes, one was model variance.

### Fixed
- `efrit-do` turns run as their session's code: the adapter binds
  `efrit-with-session` around the turn's start and every tool
  dispatch, as the REPL loop does.  The sandbox's turn state, the
  limits' one-shot raise and the unattended answers are keyed by
  `efrit-current-session-id`; an `efrit-do` tool recorded them under
  nil, and the turn's end summed up no unattended answer.
- Test drive, section 14: the outside-write steps (1.2a–1.2d) wrote
  under the drive's own root since 0.36.0 and never paused; they
  write to the drive's second directory again.
- Test drive, section 9: the unattended step opens its prompts under
  the drive's session, so the end-of-turn summary finds them; the
  reviewer-flag step no longer fails on the advice flag naming the
  advised function (`[FLAG advice: advice-add save-buffer tzz-note]`),
  it checks that the user's own `defun` is not flagged.

## [0.36.0] - 2026-12-13

An adversarial review of every file under `lisp/` (eighteen reviewers,
one per area, about 330 findings) and the fixes for the ones that were
plainly wrong.  Twelve new test files (`test/test-adversarial-*.el`,
about 280 tests) each fail on the code before the fix.  The findings,
what was fixed and what stays open are in the private review notes.

### Security

- The eval sandbox refuses a `cl-letf` or any run-time redefinition of the primitives its own path and grant checks call (`file-truename`, `file-exists-p`, `expand-file-name` …); a timer the form schedules runs under the guards when it fires and may not prompt; `.efrit/tools.json`-style helpers (`efrit-tool-defs`, `efrit-approval`, `efrit-grant-history`, `efrit-unattended`, the prompt policy variables) are refused from `eval_sexp`; a denied name under `load-path` is not an exempt read.
- A plain host in `efrit-sandbox-remote-hosts` matches that host and its subdomains only; naming a file in a request no longer makes its directory an expected target; the reviewer's vouch grants the file it judged, not the repository around it; the always-deny list ignores letter case; writing `.dir-locals.el` is denied whatever the grants say (`efrit-sandbox-always-deny-write`).
- A review verdict that arrives after the turn was cancelled runs nothing; a batch run because the review call failed records no cover and says so; the review reads no remote file and no file the sandbox would refuse; a review escalation is answered by the exact option or one word and the allowance names the inputs the user saw; a vouch without a grant scope is good for one request.
- A project's `.efrit/settings.json`, `.efrit/sandbox.json` and `.efrit/tools.json` are honoured only after efrit registered the project on this machine (a grant or setting saved there, or `M-x efrit-settings-trust-project`); a project tool definition runs as `exec` whatever class it declares; a project settings file cannot set a limit below 1.
- A tool call whose streamed input did not parse is answered with an error, never run with empty arguments; a stream cut inside a tool call delivers the text and drops the half call.
- The curl transports write the request URL into the private config file, delete the key-bearing temp files when curl cannot start, and log a failing request transform by name, never as a closure.
- Tool inputs are checked against the tool's declared parameters before anything runs: booleans arrive as t or nil whatever the transport wrote, null fields are absent, a field of the wrong type is a tool error.
- `buffer_create`, `create_buffer` and `probe_command` enter real major modes only (`efrit-major-mode-p`), never a minor mode or a command such as `eval-buffer`; a code fence's language can select a major mode derived from `prog-mode` or `text-mode` only, and a tree-sitter mode without its grammar is skipped instead of offering to install it.
- `display_in_buffer` is a write and refuses buffers efrit did not create; `glob_files` and `file_info` resolve their paths through the sandbox; `search_content` passes the pattern after `-e` and the path after `--`; `vcs_diff` and the VCS wrappers refuse a revision that starts with `-`; `reproduce_command`, `load_project_file` and `run_ert` run under the eval sandbox; `symbol_info`, `live_state` and `emacs_apropos` redact secret-bearing variables; read tools visit files with safe local variables only.
- `fetch_url` and `web_search` stop at a refused permission, parse the host from the URL, check every redirect hop, and send no cookies; `format_file`, the beads tools and external formatters run under the sandbox's shell check with an argument vector.
- Remote images in model text are no longer fetched as the text renders (`efrit-markdown-images` defaults to `local`); image sources must be local regular files under the project or the data directory; the image cache moved out of the shared temporary directory.
- Instruction files: a symlinked `CLAUDE.md` out of the project is ignored, `@imports` stay under the project and never name a protected file; the Gnus search tool refuses control characters; document ids are validated before they enter a request path; the media endpoint's file extension is allowlisted; a prompt template's placeholder default can no longer name a function.
- efrit-sync: a device remembers the host behind each link and refuses a challenge naming another; the host checks a peer's key line, caps and does not intern pre-authentication frames, requires `session:approve` to answer a waiting session's question, denies every model when its list is empty, and refuses a queue request id that could name a file outside `responses/`; a queue request never borrows a live turn's session; shared buffers check delete lengths, id shapes and site words on the wire and run the replica's mode on an empty buffer (`org-mode` left the default allowlist).
- Package review: the reviewer's `read_package_file` and the report's buttons accept only files of the package itself; the mode re-asserts its hook before every unpack.
- Private files: transcripts, undo copies, progress logs, dropped files, screenshots, session logs and the queue directories are created owner-only; the undo store keeps no copy of sensitive files.

### Fixed

- Reconnect classifies API errors by type (`overloaded_error` is retried), reads only the transport error, and retries the streaming transport's own stall and reset failures; cancel without a session id cancels nothing; custom headers replace defaults of the same name; the refusal retry keeps the caller's timeout.
- Saved sessions keep empty tool inputs as objects and arrays as arrays, hold UTC timestamps (a resumed session no longer dates from 1970), resume idle, and cut their history on a turn boundary.
- Timers: the chain bound applies to `schedule` too; `in`/`every` are bounded; timers.json and notes.json are written atomically and a broken file is read again before it is moved aside.
- Per-session, not process-global: target call counts, unattended raises, "continue once" raises, the question-turn mark, the diagnostics baseline, buffer staleness, the diff preview's state.
- The question menu shows again (its item parser dropped nil keys), answers the session that asked, cancels on C-g, lists digits 1-9, and shows its detail text in the minibuffer fallback; queued and steered inputs reach the model with mentions expanded; a timer's text is never merged with queued input.
- Disk edits keep the file's coding system and line ends and write through a temporary file; `edit_file` counts and replaces case-exactly; backups are copies; `undo_edit` restores through the visiting buffer and refuses when the file changed; `create_file … overwrite` registers the overwritten content.
- `read_file` caps line-range reads, validates coding names and reads a large file once; `buffer_scan`, `treesit_info`, pagination, the outline cache and compressed-file mode lookups no longer error at their edges.
- The agent buffer: streaming no longer drags the cursor out of the input; expand-all leaves closed folds alone; the SVG header survives quotes in the status; cancel ends a turn as interrupted; every edit goes through the render wrapper; `display_hint` finds its row; a one-line code fence no longer swallows the rest of a tool result.
- The circuit breaker and the dispatcher read a tool result's status, never its text, for errors and denials; the legacy executor reads control signals from the result struct.
- The test drive never touches the user's own agent buffer, grants, notes, timers, limits, clipboard or `*compilation*`; one C-g stops it; the live harness unsubscribes its watcher, records stray step values as FAIL and cleans up its scratch project (`1.x-cleanup`).
- `M-x efrit-version` prints the real version; `efrit-reload` restores keymaps after a failed load and reloads the running copy; the doctor's probe has a deadline; `efrit-run-tests` loads ERT suites only.

### Open

Design items the review raised and this release does not close are
listed in the private notes: per-file confirmation of `.efrit/*.json`
after a pull, per-root tool registries, a non-blocking wait when two
sessions prompt at once, the `bin/efrit eval` channel outside the
sandbox, and the dead `efrit-ui*` stack.

## [0.35.19] - 2026-12-11

Phase 1 on the mini, fifth run: 13 PASS, 1 FAIL, 1 SKIP.  The whole
chain holds on the direct API; the SKIP is the model making two of
the three calls the guard needs, the FAIL is the harness's.

### Fixed

- Live 1.7 starts with no live notes on the scratch project.  Earlier runs in the same Emacs had left the `make check` → `make test` correction in the notes store; asked to remember `make check`, the model found the contradiction in its prompt and asked which to keep — the right move, which the step read as "no note call".

## [0.35.18] - 2026-12-11

Phase 1 on the mini, fourth run: 8 PASS, 5 FAIL, 1 SKIP, and the
five were two faults.

### Fixed

- The repetition note landed in the completion message.  The watch counted `session_complete` as part of a routine; a model that ends every turn with it (Opus 5) made `read_file → session_complete` a routine across three sessions, the dispatcher appended "[note: you ran …]" to the session_complete result, the message parser took the note in, and the Sources line was no longer the answer's last line: no provenance.  `efrit-tool-defs-unwatched-tools` leaves out `session_complete` and `request_user_input`, and the dispatcher appends no notice (repeat note, loop warning) to the result of the call that ends the turn — nothing reads it.  Test extended.
- Live: `efrit-live-turn` cleared its event record before waiting for the session to go idle, so an ending that arrived during that wait — the previous turn's, or the one `efrit-live-ensure-idle` publishes for an abandoned question (0.35.17) — stood for the new turn's, and from 1.5a on every step judged the step before it (1.5a saw the "attended" turn's end, 1.6 the look-back's tools, 1.7 the guard's, 1.8 a session still busy).  The record is cleared at the submit, and the turn's end is the `turn-complete` newer than the `turn-start` that carries the step's text (`efrit-live-wait-turn-end`); 1.4b waits for the timer turn's own end the same way.  Test `test-live-turn-waits-for-its-own-ending`.

## [0.35.17] - 2026-12-11

Phase 1 on the mini, third run: 11 PASS, 3 FAIL, 1 SKIP.  Two of
the three were one event the harness did not absorb.

### Fixed

- Live: a step whose turn ended in a question the step did not expect (1.7: the model asked instead of calling `note`) left the session waiting, and 1.8's handoff was refused ("hand over between turns").  `efrit-live-turn` and 1.8 abandon such a question first (`efrit-live-ensure-idle`); 1.7's note quotes what the model asked.  Steps that answer on purpose use `efrit-live-answer` as before.
- Live: `efrit-live-last-answer` reads `session_complete`'s message when the turn had no text (Opus 5 writes the answer there); 1.1's note showed an empty answer.

## [0.35.16] - 2026-12-11

Phase 1 on the mini (Opus 5, direct API): 9 PASS, 4 FAIL, 1 SKIP; one
of the four was efrit's, three were the harness's.

### Fixed

- A review request had no limit of its own: it ran under `efrit-api-async-timeout` (300 s), longer than any reviewer answer and longer than a live turn.  On the direct API over `url-retrieve` one review call never came back (the turn's own request had answered in a second); the turn sat on it until the harness cancelled at 180 s.  `efrit-review-timeout` (90 s) now bounds the request; past it `efrit-review-on-failure` decides as for any failed review.  Test `test-review-request-has-its-own-shorter-timeout`.
- Live phase 1 starts with step 1.0, a fresh scratch session: in a long-lived Emacs the scratch buffer kept the last run's history, and 1.1 asked about a file whose contents were already in it — the model answered from memory, no tool.
- Live 1.2b read a `read_file` after the replayed write as a repeat of the read before the pause; Opus 5 reads its work back.  The first tool of the replay is what must be the deferred write.
- Live 1.2d and the turn timeout report the turn's tools, answer, and reviews started/answered, so a FAIL carries its evidence; 1.6 (three reviewed exec calls and a redirect round) waits twice the turn timeout.

## [0.35.15] - 2026-12-11

Phase 2 on the Linux box, run 6: 26 PASS, 1 FAIL, and the FAIL was
the step's own race.

### Fixed

- Live 2.13-peer-readonly looked the replica up after the host's unshare could have landed, and the peer forgets a replica on `buf.unshared` before it turns the buffer read-only: `bufferp nil` (runs 3 and 6).  2.13-peer keeps the buffer it opened; the read-only step takes that when the table no longer has it.
- `bin/efrit-live finish` printed an empty note for every background step: its note query used `cl-find`, which is not autoloaded, and the error was hidden.  `seq-find`.

## [0.35.14] - 2026-12-11

Live phase 1 on the mini (Opus 5, direct API) and phase 2 run 5 on
the Linux box.  Opus 5 ends every turn by calling `session_complete`,
which the harness and the provenance step had only half allowed for;
and a package upgrade from the user's own timer wedged a step for an
hour on a prompt nobody could answer.

### Fixed

- The Sources line was not read when the model wrote its answer as text and then called `session_complete` with a bare summary: only the completion message was parsed, so a turn that cited its tools correctly got no `sources` event (live 1.1 on the mini).  The text block of the same response is read when the completion message names no sources.  Test `test-provenance-reads-the-sources-line-beside-a-session-complete` (fails before, passes after).
- efrit-live steps judged a turn done only on `end_turn`; a turn ended through `session_complete` (`session-complete`) counted as a failure ("ended session-complete after Allow", live 1.2b).  `efrit-live-finished-p` accepts both, in the five places that asked.
- A `.dir-locals.el` question ("apply? y, n, !, i, +" — a `read-char-choice`, not a y-or-n-p) raised by anything running under a live step's wait loop (a package-vc upgrade from the user's own timer, on the mini) sat on top of the step for an hour: the timeout cannot fire beneath a prompt.  `efrit-live-run` and the unattended test drive bind `enable-local-variables` to `:safe` for their duration: safe values apply, unsafe ones are ignored, nothing asks.

## [0.35.13] - 2026-12-10

The second drive on the mini: 95 PASS, 3 FAIL, 1 SKIP.  Two of the
three were `efrit-vcs-diff-strings` returning nothing there.

### Fixed

- A `diff-command` that is not a diff program (that Emacs has `diff-command` `git` with the default switches, so every diff ran `git -u -r a b`: a usage error) left the edit history, the rewrite preview and `edit_file` results empty, and before 0.35.12 filled them with git's usage text.  `efrit-vcs-diff-strings` now tells a failed run from a clean one (a `--- ` header, or `diff-sentinel`'s "(no differences)"), runs plain `diff -u` in its place, and logs the command's first line once.  `efrit-doctor` says so in the Installation layer: "diff-command "git" cannot diff two files".  Tests on the real `git` usage error.

## [0.35.12] - 2026-12-10

The first drive against the direct API (a Mac mini, `claude-opus-5`
on api.anthropic.com; every earlier drive went through a gateway):
72 PASS, 25 FAIL, 2 SKIP, and 23 of the 25 were one fault.

### Fixed

- **A thinking block in the history failed every request after it.**  The model returned a `thinking` block with empty text and empty signature to a request that had not asked for thinking.  efrit stored the response as it came and sent it back with the next request; the API answered 400, `messages.N.content.0.thinking: each thinking block must contain thinking`, and did so for every request from then on (37 in a row).  Three changes: the stream assembler now folds `signature_delta` into the block (it kept the text and lost the signature, so even a real thinking block could not have gone back); a thinking block without text or without signature is dropped from the assembled response; and `efrit-repl-session-get-api-messages` and `efrit-session-get-api-messages-for-continuation` drop such blocks from histories made earlier or reloaded from disk, and an assistant message left with nothing goes with them (`efrit-content-replayable-messages`).  Tests: the mock stream's `thinking` scenario, `test-repl-session-drops-thinking-blocks-the-api-refuses`.
- `efrit-vcs-diff-strings` (the edit history, the rewrite preview, `edit_file` results) passed `-u` to `diff-no-select`, which replaces the user's `diff-switches`: with `diff-command` `git` and switches `("diff" "--no-index")` the command was `git -u a b` and the edit history recorded git's usage text.  The user's switches are kept and `-u` is added only when none of them selects unified output; the result starts at the first `--- ` header, so git's `diff --git` and `index` lines are not part of it.

## [0.35.11] - 2026-12-10

Live phase 2, third run: pairing, connect, session list, subscribe,
watch and drive pass; the approval step (2.8) and the reconnect step
(2.12) found the items below.

### Fixed

- `efrit-agent-input.el` did not load on Emacs 30.1: the docstring of `efrit-agent-input-prompt-function` quoted the prompt as `"> "` with bare double quotes, which ends the string, so `defvar-local` got five arguments.  Emacs 32 tolerates the extra ones; 30 refuses the file at eager macro-expansion, and with it every `(require 'efrit-agent)`.  Found by the Linux peer's first `efrit-agent-mode`.  A reader-level check over every file finds no other over-long `defvar`/`defconst`/`defvar-local`.
- A response with `stop_reason` `refusal` and no content (the route's content filter judged the conversation before generating; back in a second, `out=0`) was treated as an empty reply and so as a transport failure: retried twice, then ended as "the model returned nothing 3 times".  The same request gets the same answer.  The loop now ends the turn at once with a message that names the refusal and says to rephrase or start a new session; `efrit-reconnect` does not retry it.  Test `test-repl-loop-refusal-ends-the-turn-at-once`.
- A turn that ended in an API error published no `turn-complete` event (only the cancelled-request path did).  Subscribers that wait for the end of a turn (the test drive, efrit-gnus's batch driver, efrit-live) waited out their timeout: the live 2.8 host step sat 180 s after a 25 s refusal.  Both adapters (`efrit-repl-loop--on-api-error`, `efrit-do-async--on-api-error`) now publish `turn-complete` with `:stop-reason "api-error"` and `:error-message`.  The elisp-error finish, whose event the engine publishes, goes through `efrit-repl-loop--fail-turn` and publishes no second one.  Test `test-repl-loop-api-error-fails-turn` checks the event.
- Live step 2.12-peer failed with "no ready link" when the host restarted before the peer step started (the step took the link through `efrit-live-link`, which requires `ready`).  It now takes the link as it is and waits for the drop or the reconnect from there.

### Changed

- Live harness: step messages that report how a turn ended append the turn's `:error-message` (`efrit-live-ended`), so a refused or failed turn reads "api-error: the route refused this request ..." in the report instead of "api-error".

## [0.35.10] - 2026-12-10

Live phase 2 began: the laptop hosts, a bare peer Emacs on a Linux
box connects through a reverse ssh tunnel to the host's socket (the
box cannot ssh to the laptop), pairs, and is granted its scopes.  The
first finding is below; the phase stopped there.

### Fixed

- **A peer's session list did not follow the host.**  The peer asked for the list once, at connect; an agent opened on the host after that (or closed) stayed out of the list until a reconnect, and `efrit-sync-sessions` offered the old ones.  Live: the host's scratch agent, made after the peer connected, was missing from the peer's list.  The host now sends every peer with `session:read` a fresh `sessions` frame when the set of ids changes: on the new `session-opened` event (published when an agent buffer gets its session, before any turn), on a handoff's rename, and after a session is forgotten (its buffer killed).  Unchanged sets send nothing.  `efrit-sync-peer-refresh-sessions` asks again on demand.  Test over a local socket: open an agent after the connect, see it listed; kill it, see it gone.

### Changed

- efrit-live 2.4-peer asks for the list once more and waits for the host's session id to be in it, instead of judging the first list it has.

## [0.35.9] - 2026-12-10

Sixth live drive (laptop, 0.35.8): 95 PASS, 2 FAIL, 2 SKIP.  The timer
steps pass; what is left is the reviewer model's lgtm and one more
harness assumption.

### Changed

- efrit-live 1.6 names the tool: "run the program false three times with the run_program tool".  Left to itself the model ran it once with run_program and then from eval_sexp, whose result counts as a success however the command ended, so the guard had one failure to look at.  With fewer run_program calls than the guard's minimum the step is SKIP and says how many.

## [0.35.8] - 2026-12-10

Fifth live drive (laptop, 0.35.7): 94 PASS, 4 FAIL, 1 SKIP; the
diagnostics note is back (step 11 passes with the project trusted).
The three live-step failures were the harness's own timing and
assumptions; efrit itself behaved.

### Changed

- efrit-live 1.4a asks for a six-minute timer, not two: 1.5a–1.8 run in between (two look-backs and a judge among them) and the two-minute timer fired during 1.8's handoff, so 1.8 counted it gone ("timers did not follow the new id") and 1.4b found its turn without the note.  1.4b waits until the timer's `:at' plus a margin, whatever 1.4a asked for; 1.8's message gives the three counts.
- efrit-live 1.5b is SKIP when the look-back itself said finished or blocked: the turn ends there by design and the judge is not consulted (`efrit-loop--handle-look-back'); it asked for a verdict that could not exist.

## [0.35.7] - 2026-12-10

Fourth live drive (laptop, 0.35.6): 95 PASS, 3 FAIL, 1 SKIP.  The
missing diagnostics note, three drives running, is explained.

### Fixed

- **No new-diagnostics note on Emacs 30+ outside `trusted-content`.**  Since Emacs 30, `flymake--run-backend` refuses a backend on untrusted content, disables it and prints one line ("Disabling elisp-flymake-byte-compile in greet.el (untrusted content)"); the buffer shows nothing and efrit's note after an edit had nothing to report.  The drive's throwaway project is never trusted, so its deliberate typo never produced a diagnostic, whatever the wait.  `efrit-doctor` now warns when the project is not trusted content and says what to add to `trusted-content`; the note's record and debug line carry the disabled backends and `trusted-content-p`; the drive's step 11 trusts the drive's own project for the step.
- The 1.5b live step (look-back under YOLO) is SKIP, not FAIL, when the model finishes under the iteration cap: no look-back ran, so there was no verdict to judge.

## [0.35.6] - 2026-12-10

Third live drive (laptop, 0.35.5): 94 PASS, 4 FAIL, 1 SKIP, and the
queue step that locked Emacs for two hours passed in under a minute.

### Changed

- The test drive's reconnect fake took the last message with `last`; the adapter hands the request's messages as a vector, so the answering call signalled and both parts of the step ended in `elisp-error`.  `seq-elt`.
- efrit-live step 1.1 tells the model the file exists and not to ask which; a turn that still pauses on a question is reported as that question, not judged on the previous turn's answer (the check quoted section 13's reply).
- The diagnostics note keeps what it computed in `efrit-diagnostics-baseline-last` (file, seconds waited, checker and its backends, diagnostics read, baseline, new), and the drive's step 11 prints it with `byte-compile-warnings` when the note is missing: `*efrit-log*` rolls over in minutes under a drive and the debug line was gone every time it was wanted.

## [0.35.5] - 2026-12-09

From the second live test drive (laptop, real model, 93/5/1).  One
step locked Emacs for two hours; the fix and what it taught are the
first entry.

### Fixed

- **A form's own wait is not the form.**  `efrit-sandbox-eval-form` let-binds `efrit-sandbox-eval--active` around the whole evaluation, and a `(sleep-for N)` in the model's form runs the user's timers and redisplay hooks on that extent.  A pre-redisplay hook of the user's configuration entered a remote TRAMP buffer; the buffer guard judged it as the model's sweep over remote buffers and signalled a refusal, from inside redisplay, on every redisplay for the length of the sleep: "Error running timer", `redisplay--pre-redisplay-functions:` errors, and an Emacs that answered nothing for two hours.  Two defenses.  The wait primitives (`sleep-for`, `sit-for`, `accept-process-output`, `read-event`, `read-char`, `redisplay`) are advised to clear the active flag for their duration: nothing of the form's runs while it waits, so nothing is lost (`efrit-sandbox-eval--guard-wait`).  And the buffer guard's list of Emacs's own switchers now includes `redisplay--pre-redisplay-functions` and `timer-event-handler`, which enter buffers themselves before any hook runs, for a wait the advice does not wrap.  A test fires a timer into a form's `sleep-for`; each defense passes it alone.
- The connectivity question's answer crashed the agent buffer's spinner: `efrit-repl-loop-resume-after-reconnect-answer` published `thinking-start` with the `if` form that chooses the label instead of the label (a missing comma in a backquote).  `efrit-agent--on-thinking-start` failed with `stringp` on every Keep-waiting or Retry answer.  Test through the REPL path.
- The new-diagnostics note after an edit polled the checker with `sit-for`, which returns at once while keyboard or mouse input is pending: with the user active the polls spun for the whole ceiling without reading the checker's process, and the note was missing again (both drive runs).  The polls are `accept-process-output`, which runs the sentinels and timers whatever the keyboard does; the ceiling is 5 s; a debug line says how long it waited, which checker it found and how many diagnostics it read.

### Added

- `efrit-log-errors-with-backtrace`: around code that runs off the command loop (a timer, an event subscriber), an error that escapes is logged with the frames from the signalling call outward, taken at the signal with `handler-bind` (Emacs 30+; on 29 the error is logged without frames), then goes on as before.  The drive's `Error running timer: (wrong-type-argument stringp nil)` twice after a deferred-permission answer has no frames anywhere; the question-menu timers, the chooser's opener and `efrit-publish`'s subscriber calls carry the macro now, so the next one names its function.

### Changed

- The shipped default model is `claude-sonnet-5-5` (`efrit-default-model`, the fallback list, README, the setup snippet, the proxy example).  A gateway alias such as `sonnet` is a per-configuration choice: the model menu lists what the endpoint offers.
- The test drive's reconnect step: the fake model answers with the word the latest user line asks for, so part 2 ("INDIA") is judged on its own reply rather than part 1's "HOTEL".
- efrit-live step 1.1 accepts any tool-backed turn (the model answered with `file_info` and `project_files`, not `read_file`); the check is that the Sources line names one of the turn's tools.

## [0.35.4] - 2026-12-09

From the first live test drive (laptop, real model, 88/10/1).  Six of
the ten failures were efrit's; the fixes below.  Three were the drive's
or the live harness's own assumptions; one was the reviewer model
passing a staged bug (1 finding, lgtm), left as a model observation.

### Fixed

- Reconnect stopped dead when the endpoint stayed down.  After a retry pause the probe reported its own failure as `No response from the endpoint (probe)`, a text its classifier did not read as transient, so `efrit-reconnect-handle-failure` did nothing: no further retry, no question, the turn hung until cancelled.  The text is a named constant and classified; a test runs the budget down on dead probes alone and reaches the question.
- An empty model reply was retried without limit.  At the round cap the look-back request (no tools) came back with nothing; the loop treated it as a failure in transit and re-sent the identical request four times over two minutes, each answered empty from cache.  `efrit-loop-empty-response-limit` (3): the first two are retried, the third ends the turn with a message the reconnect layer does not retry.
- A queued input could be lost.  `efrit-agent--send-queued` runs 0.1 s after a turn ends; when a new turn had started in between (the user, or a harness), it dequeued the text, failed to start it against the busy session, and never put it back: a timer's text queued during a cancelled turn vanished, and its "⏲ a timer starts this turn" note landed on the user's turn.  It now leaves the queue alone while a turn runs and restores it when a start fails.
- JSON booleans from the API stream read as true.  `json-parse-string` gives `:false`; every consumer, `efrit-json-bool` included, checked only json.el's `:json-false`.  `glob_files` with `recursive: false` died in dispatch (`Invalid slot type ... :false`); `treesit_info`'s `children` and `show_ui_element`'s `multi` could not be turned off.  `efrit-json-bool` knows `:false`, `:json-false`, `:null`, nil and the words a model writes as strings ("false", "no", "off", "0"); the three sites use it.
- `project_files` ignored `path` in a git project: it answered with the project's own file list whatever the path, and named the project as root.  The project list answers only for a path inside the project, cut to that subtree; any other path is walked, with a warning that says so.
- The loop guard did not see a program that ran and failed: `run_program` reports a non-zero exit as an ok result, so `false` three times was three successes to it.  A result whose text carries `[Exit: N]` with N non-zero counts as a failed call for the guard.
- The new-diagnostics note after an edit waited a fixed 0.6 s for the checker.  Flymake's elisp backend byte-compiles in a separate Emacs, longer than that on a Mac, so the live drive's deliberate typo came back without its note.  The note starts the checker and waits for its backends to report (polls of 0.1 s, ceiling `efrit-diagnostics-baseline-wait`, now 3 s), so a buffer without a checker costs nothing and a slow one costs what it takes.

### Changed

- The test drive's dashboard step reads the row by its current layout (mark, buffer pill, folder, project, branch, dirty, status pill, queue, model, last); it read columns by the layout before 0.12.0.
- efrit-live steps: 1.2b accepts any write tool for "create it" (the model used `create_file`); the outside-write prompt tells the model to attempt the write even after an earlier refusal nearby (1.2d: it remembered 1.2c's Deny and did not try, so nothing deferred); 1.8 waits for the handoff event by its `:from`, the old id, since the event is keyed on the new one (0.33.2).

## [0.35.3] - 2026-12-09

### Security

- A protected name that is a symlink to an unprotected place was not denied.  The sandbox checks `efrit-sandbox-always-deny` against canonical paths, and `~/.ssh/config` kept in a dotfiles checkout resolves to `.../files/ssh_config`, which no regexp matches: a write to `~/.ssh/config` went through to a grant prompt.  Every check now tests the name as given as well as its truename (`efrit-sandbox--always-denied-name-p`): `efrit-sandbox-check`, `efrit-sandbox-allowed-p`, `efrit-sandbox-expected-p`, the buffer check and the expected-read list.  Found by the test suite on a Mac whose `~/.ssh/config` is such a link.  The other direction (writing `files/ssh_config` by that name) is a repository edit and stays one.

### Fixed

- `efrit-doctor` reported "Cannot connect" for a reachable endpoint in an Emacs that had not opened a network connection yet: the TLS probe called `gnutls-boot-parameters` before `gnutls.el` was loaded (it is Lisp, loaded by the first stream, not by Emacs), and the void-function error landed in the connect handler.  Doctor requires `gnutls`.
- eval's "buffers changed" line named `*Native-compile-Log*` on a native-compiling Emacs whenever a newly loaded function got a trampoline; the native-compilation logs are left out (`efrit-eval-observe-ignored-buffers`).  `*Warnings*` stays reported.
- Package review's diff was empty under zsh: `efrit-package-review--diff` passed `-x *.elc` and the other exclusions to `diff-no-select`, which joins the switches into a shell command and quotes only the file names, so the user's shell saw a glob.  zsh refuses an unmatched glob and the whole "diff" was `no matches found: *.elc`; bash kept it literal by luck.  The patterns are shell-quoted.
- `test-review`'s standing-instructions test read the developer's own `~/.claude/CLAUDE.md` (29 KB of it pushed the fixture's line past the cut); it binds `efrit-instructions-user-files` to nil.  `test-instructions`' total-cap test assumed short section headings; the headings carry the file's full path, and macOS temp paths are long enough to stub both sections.  Bodies 4000, cap 7000.
- `make test-unit` on macOS: 26 tests in six suites (sandbox, permissions UI, review confidence, TRAMP paths, VCS, SVG header) failed because the temporary directory sits under `/var`, a symlink to `/private/var`.  Fixtures are built there with `make-temp-file` and compared with what the sandbox hands back, and the sandbox canonicalizes.  The runner now gives every suite the truename of the temporary directory; a suite that wants a symlink builds its own (`test-sandbox.el` does).
- `make test-unit` ran every `test/test-*.el`, the four scripts without an `ert-deftest` included (`test-real-integration.el` calls the API at load, `test-todo-execution-workflow.el` loads a file that no longer exists, both reported as crashed suites): the Makefile defined `TEST_FILES` as a wildcard above the target's `TEST_FILES ?=`, so the runner's own selection never ran under make.  The wildcard is gone; `make test-unit TEST_FILES="test/test-api.el"` limits the run as documented.
- `test-svg-header`: the header click test asked for a button by x alone, which is ambiguous once a long directory name makes the folder button on row 1 span the model button's x on row 0; it passes the row, as a real click does.

## [0.35.2] - 2026-12-09

### Fixed

- `efrit-doctor` reported `edit-history`, `pins` and `session-diff` as unknown context sources: its allowlist was a copy of the first seven built-ins.  It checks `efrit-context--builtin-sources`, the table the sources dispatch through, and a test keeps the two from drifting again.
- `make test-unit` showed "no ERT summary (exit 255)" and an empty tail for a suite that died at load; the runner keeps the suite's last lines.

## [0.35.1] - 2026-12-09

### Fixed

- `efrit-live-wait` redisplays between polls.  A live step can wait minutes for the other machine, and `accept-process-output` alone leaves the watched Emacs looking frozen for that long; the person following the run now sees the agent buffer and the prompts as they happen.
- `bin/efrit-live` accepts a multi-word `EFRIT_LIVE_EMACSCLIENT` (`"emacsclient -s efrit"`); it was quoted as one word for the local machine and only worked over ssh.  Its usage text ends at the header comment instead of running into the first line of code.

## [0.35.0] - 2026-12-09

### Added

- `key_bindings`: keys and keymaps without evaluating anything.  A key (`"C-x C-f"`, `"<f3>"`) gives what it runs in a buffer and which map binds it (a minor mode, the local map, the global map), with a prefix's own bindings listed; a command gives its keys, its remapping, its `repeat-map` and that map's bindings; a keymap variable gives its direct bindings (prefixes named, not descended; bounded by `efrit-tool-key-bindings-max`).  Read class, not reviewed.  The 2026-12-09 transcript count put keymap and repeat-map questions among the commonest `eval_sexp` forms.
- `read_buffer` is offered to the model (it was a hidden chat-mode alias): a buffer's text by name, whole or by `start_line`/`end_line`, under the sandbox's buffer check.  Read class.
- `live_state` reports, per name, whether it is a loaded feature and the library file of that name on `load-path`, so `featurep`, `locate-library` and `package-built-in-p` probes need no eval.

### Changed

- `eval_sexp` is no longer introduced as the "PRIMARY TOOL".  Its description and the system prompt say what the transcripts showed: four of five `eval_sexp` calls were reads a tool could have answered, each an exec call the reviewer had to read.  The prompt now opens the execution rules with "look before you eval", lists the read tools first in the selection guide, and uses `read_buffer` and `key_bindings` in the examples that used to inspect through `eval_sexp`.  The next `efrit-transcript-stats` run says whether the model followed.

## [0.34.2] - 2026-12-09

### Fixed

- `format_file_list` never worked from the model: it was dispatched as an input string, which the dispatcher extracts only from `expr`/`expression`/`code`/`command`, so its `content` parameter never reached the handler and every call failed with "requires input parameter".  The handler takes the tool input now.

### Changed

- `efrit-transcript-stats`, after a first run over real transcripts: `composition` now needs a loop (a branch on one file check is `file-op`), `ui` means a display function or a question (point motion inside a read is `inspect`), `require` alone no longer makes a form `lisp-dev`, and transcripts whose project is under the temporary directory (test drives) are skipped and counted in the first line, so the numbers are the user's own sessions.

## [0.34.1] - 2026-12-09

### Added

- `M-x efrit-transcript-stats` (`lisp/support/efrit-transcript-stats.el`): what the model did with its tools, counted from the transcripts.  Calls per tool; every `eval_sexp` form put in one class by the symbols it uses (`lisp-dev`, `composition` -- a loop or a branch over a file, search, shell or VC primitive, what a script over the tools could do -- `file-op`, `buffer-edit`, `ui`, `inspect`), with examples so the reader can judge the heuristic; the calls-per-turn histogram and how many turns chained three or more calls, each a model round trip.  The report is copied to the kill ring.  It exists to put a number under a design question (how much of `eval_sexp` is composition the tools could carry) before any new interface is built.

### Changed

- The MCP server's `execute` tool and the remote queue no longer take raw Elisp (`type: "eval"`).  The third type is `tool`: `content` is the JSON `{"name", "input"}` of one tool of the catalog, as the model sends it, run through `efrit-do--execute-tool` with the same circuit breaker, consent prompt and sandbox checks as the model's own call; `eval_sexp` remains reachable that way, as a tool.  An unknown name or a malformed body is refused before anything runs.  `mcp/src/types.ts`, `mcp/src/server.ts` and the TypeScript tests follow.

## [0.34.0] - 2026-12-09

### Changed

- **One definition per tool** (`efrit-tool-spec.el`).  A built-in tool was three entries in three hand-kept tables: the JSON schema the model reads (`efrit-do--tools-schema`, alists in the API's shape), the dispatch alist naming its handler and argument shape, and its permission class (the default of `efrit-permission-tool-classes`).  Nothing checked that they agreed.  Each tool is now one `efrit-deftool` in the catalog `efrit-do-schema.el`: description, parameters as Lisp data -- `(NAME TYPE [DESCRIPTION] [:required t])` with types `string`, `integer`, `number`, `boolean`, `object`, `(enum ...)`, `(array TYPE)`, `(object PARAM...)` -- handler, argument shape and class.  The schema vector (`efrit-tool-specs-schema`), the dispatcher's lookup (`efrit-tool-spec-get`) and the class lookup (`efrit-tool-spec-class-of`) are derived from it; a definition that does not fit the form is refused at load time with the reason.  The 73 definitions (68 offered to the model, 5 hidden chat-mode aliases) were converted mechanically from the old tables and checked equal to them: every handler and class identical, every schema identical apart from three `required` keys the hand-written alists carried inconsistently (`list_tools` had `required: []` with no parameters; `beads_ready` and `beads_list` had parameters and no `required`), which now follow one rule.  Definition order is schema order and therefore part of the request prefix the API caches: new tools go at the end of their group.
- `efrit-permission-tool-classes` is now the user's override alist (default nil); a tool's class comes from its definition, then from `efrit-register-tool` for registered tools, then `read`.  `efrit-reload` reports the new default once.
- `eval_sexp` refuses forms that name the catalog or the registry (`efrit-deftool`, `efrit-tool-spec-*`, `efrit-register-tool`, `efrit-tool-registry-*`): a form could otherwise reclass `edit_file` as a read for the reviewer, or register a tool around the `define_tool` prompt.

## [0.33.4] - 2026-12-09

### Fixed

- **Sandbox**: closed an `eval_sexp` bypass.  The static inspector refused the sandbox's own functions and the cell writers (`fset`, `set`, `advice-add`, ...) by name, but a form reached them through a name the walk could not read -- `(funcall (read "fset") ...)`, the same built with `concat`, a forbidden symbol hidden inside a self-evaluating hash-table or record literal, or a compiled-function object -- and so could redefine `efrit-sandbox-check` to `ignore` or clear `efrit-sandbox-enabled`, turning every later check off for the rest of the session.  Three defenses now stand behind the inspector: the static walk descends into vector, hash-table and record literals (so a forbidden symbol in one is still found) and refuses compiled-function literals and the compilers that make them (`byte-compile`, `native-compile`, `make-byte-code`), whose output reaches the cells through bytecode ops; and during an eval the cell writers (`fset`, `defalias`, `set`, `set-default`, `defvaralias`, `makunbound`, `fmakunbound`, `set-default-toplevel-value`) are advised to refuse a forbidden target however its name was computed, and the advice installers (`advice-add`, `advice-remove`, `add-function`, ...) are refused outright except while a `require`/`load` the form issued sets up its own advice.  `cl-letf` stubbing of an ordinary function cell (the supported way to stub a collaborator for a fixture) is unaffected.

## [0.33.3] - 2026-12-04

### Added

- `efrit-live`: the live test plan as scripted steps.  `lisp/support/efrit-live.el` defines one function per step of the plan (`efrit-live-defstep`), each with a role (`solo`, `host`, `peer`, `observe`) and a PASS/FAIL/SKIP result with a note, written as one JSON line to `live-results.jsonl` under `efrit-data-directory`; `M-x efrit-live` runs one, `M-x efrit-live-report` tabulates them, `efrit-live-run` returns the status as a string so `emacsclient -e` prints it.  `bin/efrit-live` is the orchestrator: a shell script that runs on one machine and drives every Emacs through `emacsclient` (local, or over `ssh HOST emacsclient -e`), sequencing the host and peer halves of a step (`efrit-live-start`/`efrit-live-status` for a side that waits) and carrying pairing codes and session ids itself, never through the link under test.  Phases: `phase1` (the 0.33 agent-side batch on one Emacs: provenance, deferred permissions allow/deny/sentence/word with replay from the deferred call, timers set and fired, look-back attended and judged, guard, notes, handoff with the queue and the timers following, per-session tables freed), `phase2 HOST PEER` (ssh: host up, pair, connect, subscribe, watch, drive, approve from the peer, reconnect on host restart, shared buffer both ways with digests, unshare, handoff with a peer attached, revoke), `phase3 HOST PEER ADDR` (TLS: listener, code, pin equals the fingerprint, pinned reconnect, shared buffer), `observe M STEP` (E-M watches for what the phone does: the t3 device's session, an answered prompt attributed to it, a deferred permission answered, a timer's turn).  Section 14 of `M-x efrit-testdrive` runs the phase 1 steps on the drive's own project.  `test/test-live.el` checks the contract and runs the solo steps on a fake model

## [0.33.2] - 2026-12-02

After a review of the 0.33.0 agent-side changes (deferred permissions, timers, look-back, guard, provenance, notes, handoff, completion).

### Fixed

- Deferred permissions: the answer to the waiting question is read exactly.  "Allow it once and go on" or one plain word (`allow`, `yes`, `y`, `once`, `grant`, `ok`) grants; `stop`, `abort`, `cancel` stop; anything else, a sentence that happens to start with "y" included ("you must not write there"), is a no.  Before, any text starting with `y` granted
- Deferred permissions: a sandbox target that is not a path (a command's names, an exact command line, a host, a fileless buffer) came back from the session file as a string, so the one-time grant never matched the request and "Allow" paused on the same call again, for ever.  Such targets travel as tagged objects now and come back as themselves; the question describes them in the sandbox's words (`run git, make`, `run the command …`) instead of `shell on (shell git make)`
- Deferred permissions: "Allow" ran the whole tool batch again, so the calls before the deferred one (an edit, a command) ran twice.  The replay starts at the deferred call; the earlier calls keep their results; the replayed calls' results replace, call by call, the ones that said they waited (fresh `#N` ids), and a denial rewrites the deferred and skipped results in place.  The loop's `drop-last-tool-results` seam is gone; the adapter has `rewrite-tool-result-fn`
- Deferred permissions: efrit-do's one-shot loop could defer a request with nobody to answer it; the sandbox defers only under a loop that pauses on questions (`efrit-deferred-supported`, bound by the loop from the adapter)
- Deferred permissions: the resumed turn sets its sandbox turn up again from the user's last message (the paths they named are expected, not deferred again) and continues the result ids from the history
- Timers: the unattended flag was set on the session when the timer fired, not when its turn started, so it leaked onto a user's turn running at that moment (its prompts answered by policy); a timer's text could also answer a question the session was waiting on.  The flag is now set as the timer's own turn starts (also from the queue) and cleared at its end; a session that is busy or waiting queues the text, and a repeating timer is not queued twice.  A turn a timer started may set at most `efrit-timers-chain-max` (3) further `follow_up` one-shots in a row, so an unattended model cannot keep itself going every minute
- Timers: `timers.json` is read again before every write and merged three ways (what both Emacsen knew, what each changed), so one Emacs's save no longer drops a timer the other set, and a timer the other fired or cancelled does not come back to fire again; a file that does not parse is moved to `timers.json.broken` instead of being overwritten empty; a fired one-shot is pruned at the next save; a malformed timer in the file is skipped by the poll; a start that failed (the agent buffer not there yet) keeps the timer for the next poll instead of dropping it; `cancel_timer` only cancels the calling session's timers; `efrit-timers-add` validates `every N` and the floor; the poll stops itself when nothing can fire; daily timers survive a DST change (`encode-time` on day-1, not 86400 s back)
- Look-back: a judge whose request failed, or who answered in no agreed shape, counted as CONTINUE and the turn went on unattended; now only an explicit CONTINUE continues, anything else ends the turn with the look-back as the answer and a note saying why.  A `Status:` line may go on after the word (`Status: blocked — I need the file name`); `continued` is not `continue`.  A turn that ended while its look-back request was out (cancel, API error, timeout) no longer leaves the `looking` phase behind, which sent the next turn's first request with no tools
- Look-back: efrit's own note that carries a turn past the round limit no longer reads as the user's text to the answer-first guard: it neither answers the model's question nor starts a new refusal count
- Guard: the failure signature took every digit out, so `exit status 2` and `exit status 127`, or `expected 3, got 4` and `got 5`, read as one failure repeating; now only line and column positions (`line 12`, `:40:3`, `a.el:12:3`), hex and paths go.  A relative `path` in an edit is expanded against the project root, so `a.el` and `/project/a.el` count as one file.  The never-registered `write_file` is out of the edit tools
- Provenance: a Sources line with words around the ids (`Sources: #12 (the file), #15 (the grep)`), in bold, or as a list item is read: the `#N` tokens count, bare numbers there do not; `Sources: none of this turn` names nothing.  The last answer's references were kept in a table nothing read; gone
- Notes: `notes.json` is read again before every write and merged per project by id (a note another Emacs wrote survives this one's save; a note forgotten here does not come back); a file that does not parse is moved to `notes.json.broken`.  A note's text is at most `efrit-notes-max-chars` (2000) and its refs at most `efrit-notes-max-refs` (20); `efrit-notes-forget` loads first, refuses an unknown id, and takes the forgotten id out of every later note's refs.  The prompt section counts its header in the budget and stops at the first note that does not fit (no gap in the middle of the list).  A consolidation replacement keeps the kind of what it replaces (a merged `rejected` cannot come back as a `fact`), and one bad item no longer stops the others.  `efrit-notes-consolidate-daily` is a plain Emacs timer that consolidates every project in the file once a day, started by `efrit-notes-ensure-daily-consolidation` when the tools are set up; the earlier version needed a session and was never called
- Handoff: the session is held while the handoff is written (a second `/handoff` is refused, input typed meanwhile queues and goes out when the handoff is applied), and a turn that started meanwhile keeps its history.  The new id takes over everything keyed by the old one: the session-local variables (a standing answer still stands), the timers set on the session (`efrit-timers-rekey-session`), the per-session tables (dropped for the old id); peers watching the old id hear `session-renamed`, move their subscription and keep following.  A fork is saved under its own id at once
- Completion: `M-x efrit-complete` outside the mode left the ghost text until the next `efrit-complete`; it now puts the post-command hook on for its one suggestion and the next command drops it.  The C-g binding is gone (quit keeps its meaning; any command drops the suggestion anyway); a read-only buffer is refused up front
- Per-session tables (session-local variables, guard, look-back, provenance, review rejections, stall rounds, session diff, reconnect state, a deferred request nobody took) grew with every agent buffer opened and closed in one Emacs; they are dropped when the buffer is killed (`efrit-session-forget`, `efrit-session-forget-functions`), after a handoff for the old id, and when an efrit-do session completes
- The test runner (`make test-unit`, `lisp/dev/efrit-run-tests.el`) gives every suite a throwaway `user-emacs-directory`: suites that drive a real turn recorded grants, denials, transcripts and sessions in the developer's own `~/.emacs.d` (3391 grant-history entries from `/nowhere/outside/` and `~/tmp`); `test-deferred.el` binds `efrit-data-directory` itself

### Added

- `efrit-timers-chain-max`, `efrit-timers-rekey-session`, `efrit-notes-max-chars`, `efrit-notes-max-refs`, `efrit-notes-consolidate-all`, `efrit-notes-ensure-daily-consolidation`, `efrit-session-forget`, `efrit-session-forget-functions`, `efrit-handoff-pending-p`, `efrit-handoff-rekey`; events `session-renamed` (also on the wire) and `handoff` on the wire; look-back verdicts `unclear` and `failed`; the agent buffer renders a deferred call as "waiting for you", not as declined

### Changed

- The `efrit-loop-adapter` struct gained `rewrite-tool-result-fn` and the global `efrit-loop--rewrite-tool-result-function` is gone; `efrit-loop--drop-last-tool-results` and `efrit-repl-session-drop-last-tool-results` are gone; `efrit-provenance-entries` stays, `efrit-provenance-last-refs` is gone

## [0.33.1] - 2026-12-01

After a review of the 0.33.0 sync changes.

### Fixed

- Reconnect: `Connection refused` from a socket whose listener is gone (the host restarting, the usual case) was matched as a final refusal by the unanchored reason pattern and the link closed for good after one try; the final reasons are now whole strings.  A link that never connected is still told, not retried
- Reconnect: a close answered the pending replies while the link's state still read `ready` over a dead process; a reply handler that asked again (a replica subscribing, a buffer shared to the host resharing) left a request nothing would send and, for the owned buffer, detached it from its share.  The state changes first now, and the replica's and the owner's handlers ignore the link's own `denied` (of `link`): the next `ready` asks again
- Reconnect: each ssh attempt left its process output buffer behind; the socket poll of a forwarded link was an untracked timer chain that could run into the next attempt.  Both are the link's now and go with it
- Shared buffers: a buffer shared to the host (`efrit-sync-share-to-host`) lost its `shared→HOST` label on any state change, and the snapshot after a reconnect changed its major mode and cleared its modified flag; the label stays, the mode and the flag are the user's
- Shared buffers: the host hands the owner's site back by device id even when the owner's old connection is still on the host (a half-open socket), dropping the old one; before, the owner came back as a plain subscriber and the relay ended "owner did not come back" while the owner typed
- Shared buffers: `efrit-unshare-buffer` in a replica tested site 1 for ownership, which the first ordinary subscriber also holds, and could turn that replica into a dead buffer; it tests ownership now and tells a subscriber what to do instead
- Shared buffers: a batch of a peer's edits that failed on the host part way left the applied part on the host only; the applied prefix now reaches the other peers, the sender gets the reject and the snapshot as before
- Shared buffers: edits kept across a drop were replayed under whatever site the new snapshot gave; a changed site (the host restarted) drops them with a message instead of replaying ids of another site
- Shared buffers: a flush whose socket had died before its sentinel ran lost the edits; `efrit-sync-peer--send` says whether it wrote and the outbox keeps them
- Shared buffers: `efrit-sync-share-authors-mode` lost its edit hook after any snapshot (the mode change ran `kill-all-local-variables`) and stayed on, overlays and all, after `efrit-unshare-buffer` and `buf.unshared`; a replica told `buf.unshared` stayed in the table and was subscribed again at every reconnect
- `test-sync-live.el`: the first test waited on a `session.list` reply that has no ref (it asks `buffer.list` now); the check test's message stub ended before the reply arrived
- The host's `bye` on a peer whose socket had closed under it was a SIGPIPE in a batch Emacs (the test suite); the host lets the pending close through first

### Changed

- `efrit-sync-link` lost the never-used `on-ready` slot and gained `socket-timer`

## [0.33.0] - 2026-12-01

After two reviews of other agents' code: superchat (an Emacs agent in the terminal) and ethermacs (an Etherpad client).  Mechanisms were reimplemented, never copied.

### Added

- Provenance: every tool result the model reads begins with an id (`#12 `), and an answer that rests on tool results ends with one `Sources: #12 #15` line.  efrit reads it back: ids that name a result of this turn that did not fail are the answer's references (a `sources` event, a note in the buffer, a column in the reviewer's recap of the turn, `-> #12`); an id from another turn, a failed call or an invented number is counted as dropped.  Ids count up per session and continue after a resume.  `efrit-provenance-enabled`
- Guard: over a turn's tool calls efrit counts the same failure coming back (eight errors, worded as they may be), the same file edited again and again (four edits), and calls repeated; after `efrit-guard-min-calls` (18) with one of those holding, the system prompt gains one PROCESS CHECK section with the turn's own counts and a line to change the approach.  Once per turn; the turn is never stopped.  The counts are also the facts the look-back reads (`efrit-guard-digest`)
- Look-back at the iteration cap: a turn that reaches its cap with nobody raising it gets one more request with no tools, and must begin with `Status: finished`, `Status: blocked` or `Status: continue`, then look back over the turn with efrit's facts: done, failed and why, left, the plan, what to check.  That text is the turn's answer.  `continue` with prompts answered by policy (unattended, YOLO) goes to a judge, a second no-tools request apart from the turn, that says DONE, CONTINUE or BLOCKED; CONTINUE raises the cap one step, at most `efrit-lookback-max-continues` (2) times, with the look-back and the verdict in front of the model.  The judge never approves a tool call and never grants anything; its verdict is a fact in the history (events `look-back-start`, `look-back`, `look-back-verdict`, `look-back-continued`)
- Deferred permissions: with prompts answered by policy, an unusual sandbox request is no longer denied on the spot.  The turn pauses on it as on a question of the model's (status `waiting`, kind `permission`, "Allow it once and go on / Deny it and go on / Stop here"), the pending question is kept in the session file so it survives a restart, and the answer, from this keyboard, a paired device or the phone, runs the whole tool batch again with a one-time grant (allow), sends the usual denial and goes on (deny), or ends the turn (stop).  Nothing is granted by anyone but the user.  `efrit-deferred-enabled`; events `permission-deferred`, `permission-answered`
- Timers: the model (tools `follow_up` once, `schedule` every N seconds or daily at HH:MM) or the user (`M-x efrit-timers-show`, `efrit-timers-add`) sets a timer on a session.  Timers live in `timers.json` and survive a restart; a poll every `efrit-timers-poll-seconds` (60) delivers the due ones as a new turn of their session with the timer's text as the user's input, prompts answered by policy for that turn (nobody is watching, by definition), queued behind a running turn.  Missed firings collapse to one.  Bounds: no sooner than `efrit-timers-min-seconds`, at most `efrit-timers-max-per-session` (8) live per session, a model's repeating timer lapses after `efrit-timers-lapse-days` (7).  Events `timer-set`, `timer-fired`, `timer-cancelled`
- Notes: conclusions kept per project in `notes.json` and read into every request's system prompt under `efrit-notes-prompt-max-chars`.  A note is a `fact`, a `decision` (with its why) or a `rejected` (tried or considered and dropped, so it is not proposed again); a note may cite earlier notes it corrects or merges, which drop out of the live set but stay in the file.  The model writes with the `note` tool and reads with `notes`; the user with `efrit-notes-add`, `efrit-notes-show`, `efrit-notes-forget`.  `M-x efrit-notes-consolidate` asks the model, apart from any turn, to merge duplicates and mark stale notes, writing replacement notes through the same path; `efrit-notes-consolidate-daily` makes it a daily timer
- Orphaned tool calls: a turn that died (Emacs stopped, the turn crashed) between a tool call and its result used to leave a history the API refuses.  The repair at resume now writes a result that says so ("Error: interrupted. … it may have had effects") and publishes a note naming the calls, so the model and the user both know the call may have run
- Tool results leave room for efrit's notices: a result near `efrit-do-tool-result-max-chars` is cut to leave `efrit-do--tool-result-reserve-max` for the diagnostics and odd-character notes appended after it, so those are never the part cut
- After every edit, the diagnostics note also names odd characters in the file (control characters, private-use code points, U+FFFD) with their line numbers: the ones a model types by accident and nobody sees.  `efrit-diagnostics-baseline-odd-characters`
- `buffer_info` tool: a buffer's mode name, its local minor modes, narrowing, remoteness and up to `efrit-tool-buffer-info-max-commands` of its mode's commands with their first doc line, for "what can I do in this buffer" questions without an eval
- An empty response from the model (no content, no stop reason) is a transport failure like any other: the reconnect path retries it with backoff instead of ending the turn
- `M-x efrit-handoff` (`/handoff`): between turns, a side request reads the conversation and writes a handoff (asked, done, left, decisions and why, files, next step); the session's history is replaced by that one text as the opening user message, the old history saved first under the old session id and named in the handoff, the agent buffer keeping its transcript above a divider.  `M-x efrit-fork` (`/fork`): a new agent buffer in the same directory whose session starts with a copy of this one's history up to now
- `efrit-complete-mode`: ghost-text completion.  When typing pauses for `efrit-complete-delay` (0.3 s), one side request asks for the text to insert at point (the top-level form at point and the two before it in Lisp modes, `efrit-complete-lines-before`/`-after` elsewhere); the answer shows dimmed after the cursor; TAB inserts it, typing through it keeps the rest, anything else drops it.  No session, no tools, no sandbox; an answer for text that moved is dropped unseen.  `M-x efrit-complete` asks once by hand
- efrit-sync links reconnect.  A link that was up and that the user did not close comes back by itself after a dropped ssh forward, TLS socket or host restart: `efrit-sync-reconnect-seconds` (2), doubled per failed attempt up to `efrit-sync-reconnect-max-seconds` (60), at most `efrit-sync-reconnect-max-attempts` (30); the counter resets on welcome.  The same link object returns: its peer buffers subscribe again from their cursors (no replay of what they saw) and its replicas subscribe again.  `efrit-sync-disconnect` and a refusal (revoked, unknown device, bad signature, a changed certificate) never reconnect.  The peer buffer's prompt and the ⇄ menu say `reconnecting`; `efrit-sync-link-state-functions` tells other libraries.  A handshake without a welcome within `efrit-sync-handshake-seconds` (20) of the socket opening is a failure like any other, not a link stuck in `connecting` forever
- Shared buffers keep working across a drop.  A replica whose link is down stays editable: its edits wait in an outbox (`, N edits kept` in the mode line, at most `efrit-sync-share-outbox-max`), and when the link is back they are re-applied on the host's fresh snapshot and sent, so everyone's edits meet.  The host gives the same device its site number back, so its ids and its author colour stay its own.  A buffer a peer shared to the host survives the peer's drop for `efrit-sync-share-owner-grace-seconds` (60): the other devices go on editing, the owner takes the share back on return with their edits in it; past the grace the relay ends
- Shared-buffer edits go out in batches: one `buffer.op`/`buf.op` frame with an `ops` array once typing pauses for `efrit-sync-share-batch-idle-seconds` (0.1 s), or after `efrit-sync-share-batch-max-seconds` (2) of continuous typing, in both directions; the host's own edits are flushed before any digest, snapshot or relay of a peer's ops so the order holds.  A single-op frame keeps the flat fields a 0.31 peer reads
- Shared buffers: `efrit-sync-share-authors-mode` (`C-c C-a`) colours the text other devices typed, one background per device from the pill palette keyed by its label, the same colour everywhere the device appears; your own text stays plain; `efrit-sync-share-author-at` names the device at point.  The attribution is free: every character's id carries its site.  `efrit-sync-share-who-here` (`C-c C-w`) lists the devices in the buffer with their site, where their point is, how many characters they typed.  `efrit-sync-share-check` (`C-c C-=`) compares the replica's digest with the host's (`buffer.digest` command) and re-syncs when they differ, or on a prefix argument; on the host it sends the digest to every replica.  `efrit-sync-share-debug-ops` logs every batch sent or received
- `test/test-sync-live.el`: the peer side against a host that runs elsewhere, over the real ssh forward or TLS, when `EFRIT_TEST_SYNC_HOST` names it (and `EFRIT_TEST_SYNC_PAIRING_CODE` pairs the first time): handshake and scopes, the shared buffer named by `EFRIT_TEST_SYNC_BUFFER` opens and checks equal, a forced drop reconnects with the same site.  Skipped otherwise.  The test drive's section 13 gained the drop-and-reconnect step with kept edits and the one-frame-per-pause check

### Changed

- The timers of shared buffers (cursor throttle, host digest, outgoing batch, author refresh) go through one helper that keeps each timer in a buffer-local variable and runs it only while the buffer lives and is still shared; the `efrit-sync-share` struct lost its `digest-timer` slot
- `efrit-sync-peer-close` (public) closes a link for good, as the drive and the tests need; `efrit-sync-peer--close` alone may now schedule a reconnect
- A reconnecting link presents the key it paired with (`efrit-sync-auth-client-hello` keeps a key set on the handshake)

### Fixed

- The replica table was keyed on the link record itself; `equal` hashing changed with the record's process and state slots, which a reconnect changes, and the entries were lost.  Links now have a stable id

## [0.32.0] - 2026-11-30

### Added

- Colleagues, first slice: `efrit-sync-pair` with a prefix argument asks whose device the code is for; a device paired under another name is that person's everywhere it acts: the transcript, the prompt mailbox and the grant history say `IDENTITY via LABEL`, the devices buffer shows `LABEL (IDENTITY)`.  The scope `session:propose` lets such a device suggest a line without running anything: RET in its peer buffer sends `session.propose`, the host's buffer shows a `✎ … proposes:` row with Send and Drop, Send runs the line as the host's user's own turn (the model, the sandbox and the grant history see you; the transcript names the proposer), Drop removes it, and the proposer is told which.  `session.send` from a device without `session:drive` stays denied
- Shared buffers: `C-c C-f` follows another device's point (the window scrolls as it moves; `→ LABEL` in the mode line; `C-u C-c C-f` or the device leaving stops it); `M-x efrit-sync-buffers` is a list (mode, size, devices, who shares it; `●` on an open replica; RET opens, `u` drops your replica, `g` refreshes); `efrit-unshare-buffer` (`C-c C-u`) also works on a buffer you shared to the host, which ends the relay and leaves you a plain buffer; `efrit-sync-share-mode` (lighter `⇄`) carries these keys in every shared buffer
- `efrit-doctor` has a Sync layer: `ssh-keygen -Y` and the OpenSSH version, the device key and its mode, the host socket and its mode, paired devices and their scopes, the TLS listener's bind, socat, openssl and certificate, GnuTLS for connecting, open links, shared buffers, T3 token files and their modes, `bin/efrit-acp` and python3
- The test drive has section 13, "Several Emacsen": in one Emacs it hosts, pairs with a real `ssh-keygen` signature, lists, subscribes, watches a turn, drives one from the peer, answers a prompt from the peer and checks the attribution, revokes, shares a buffer and edits it from both sides, and starts the TLS listener when socat and openssl are there.  `test-testdrive.el` runs it in batch with a fake model, so it is the automated pre-flight of the live test plan

## [0.31.0] - 2026-11-30

### Added

- Shared editing of ordinary buffers between paired Emacsen.  On the host, `M-x efrit-share-buffer`; on a peer with `buffer:read`, `M-x efrit-sync-open-buffer` opens a replica that follows the host's text, enters the host's major mode when its name is in `efrit-sync-share-modes` (a name from the wire is looked up, never called), and shows the other devices' points and regions as overlays named by device.  With `buffer:write` the replica is editable and everyone's typing meets: the host is the sequencer, a peer's op is applied to the host's buffer and sent on, so concurrent edits converge to one text on every replica.  `M-x efrit-unshare-buffer` turns the replicas read-only.  Buffers with a live process, shell and terminal buffers, agent buffers and minibuffers are refused.  The reverse direction too: `M-x efrit-sync-share-to-host` shares one of the peer's buffers through the host, which keeps the authoritative copy for the other devices; only the owner may end it
- `efrit-crdt.el`, the text CRDT behind it: Logoot ids as vectors of 16-bit words with a site number per level, runs of consecutive ids kept as one text property per block, a block that grows only while every offset it ever had is still present (so no replica extends a block another has cut), remote deletes that remove only characters whose ids match, remote edits kept out of `buffer-undo-list' with the list's positions shifted so your own undo still names the right text, a digest for the host to catch edits the change hooks did not see (`with-silent-modifications`) and re-sync the replica
- efrit-sync host: `efrit-sync-host-define-command` for other libraries' commands, `efrit-sync-host-peer-dropped-functions`; peer: `efrit-sync-link-request` (a request off any session buffer) and `efrit-sync-peer-frame-functions` for frames the peer file does not know

## [0.30.1] - 2026-11-30

### Changed

- `bin/efrit-acp` stays out of the repository (ignored); `test/test-acp.el` skips when it is absent instead of failing

## [0.30.0] - 2026-11-30

### Added

- `efrit-acp`: efrit as an agent for T3 Code (and any Agent Client Protocol client).  A Python script, standard library only, kept outside this repository (`bin/efrit-acp` is ignored; its protocol is in `docs/sync-design.md` §6.2 and `test/test-acp.el` exercises it when present), registered in t3 as a "Local ACP command"; it is a paired efrit-sync device with no agent logic of its own.  `session/new` opens a fresh agent instance on the Emacs that hosts efrit-sync (`session.new`, below), `session/prompt` sends the line as the user's and returns when the turn completes, the session's events become `session/update` (the answer as text deltas, tool rows as `tool_call` / `tool_call_update` with a kind per efrit tool, notes as quoted lines), efrit's modal prompts become `session/request_permission` with t3's four kinds mapped onto efrit's own option names (`once`, `session`, `no`, `deny-all`), the model's questions become a `session/elicitation` form, `session/cancel` cancels the turn.  So the phone's tap on a T3 approval lands in efrit's prompt mailbox, first answer wins, the transcript and the grant history say by which label.  Reaches the host over its Unix socket, over `ssh -N -L`, or over the TLS listener with a TLS pairing code that pins the certificate; signs with its own `ssh-keygen` key like an Emacs peer.  Configured by flags or `EFRIT_ACP_*` environment variables (t3's provider settings carry an environment); `--check` connects and prints the host and scopes
- efrit-sync host command `session.new` (scope `session:drive`): a peer opens a new agent instance in one of the host's agent directories, by label as `session.set` takes or the first; the reply carries the new session's id and meta.  The buffer is not shown; the host's user finds it in the ring and the dashboard with the opener's note in it

## [0.29.0] - 2026-11-30

### Added

- efrit-t3, an unofficial client for T3 Code: `efrit-t3-connect URL [PAIRING]` pairs with a t3code environment (the pairing URL's token exchanged for a bearer token, kept 0600 under `efrit-data-directory/t3/`), opens its RPC socket and shows the thread list (`⛨` on a thread that waits for an approval, those first; `●` on one open here; `R` connects again).  A thread opens as an agent buffer fed by the server's projection and events: the `❯` user lines, the assistant's Markdown (with a cursor while it streams), reasoning as a shadowed `∴` line, commands and file changes as tool rows with their output and exit code, approval requests as rows with one button per option that fold into `prompt — decision` once anyone answers, the agent's questions typed into the input.  RET sends a message (`steer_active` while a run is live, M-RET queues it), C-c C-k interrupts the run, C-c C-a answers by decision name; the `⇄ t3 HOST` header button has the connection's menu and the model / approval / folder buttons read the thread's model, runtime mode and branch.  A reconnect subscribes after the last sequence and keeps the transcript.  What the server refuses lands in the buffer as a `⇄` warning
- `efrit-websocket.el`, an RFC 6455 client over `open-network-stream` (`ws://` and `wss://`): masked frames, fragments, ping/pong, close codes, UTF-8 checked, protocol errors close the socket with the right code.  No external package
- `efrit-t3-rpc.el`, t3code's Effect RPC envelope over that socket (Request / Chunk / Exit / Ack / Interrupt / Pong; one Ack per Chunk frame for the server's window of eight), unary calls, streaming subscriptions, `efrit-t3-rpc-call-sync`, and the auth bootstrap (`/oauth/token` token exchange, `/api/auth/websocket-ticket/rpc` with the bare route as fallback, `orchestrationProtocol=2`)
- `efrit-http-post-json` takes `:content-type`; a string body is then sent as is (the token exchange is form-encoded)

### Fixed

- A peer buffer's prompt rows failed with `text-read-only` when `efrit-sync-peer` ran byte-compiled: `efrit-agent--with-render` is a macro and was declared as a function, so the `.elc` called it.  The file requires `efrit-agent-core` now

## [0.28.0] - 2026-11-29

### Added

- efrit-sync over TLS (`efrit-sync-tls.el`), for a device that cannot ssh to the host.  Emacs cannot terminate TLS as a server, so the host runs `socat` (argv, no shell) in front of its Unix socket: `openssl-listen` on `efrit-sync-tls-bind`:`efrit-sync-tls-port`, every connection forwarded to the same socket the ssh peers use, same handshake, scopes and commands.  The bind address must be named (`0.0.0.0` and `::` are refused).  The certificate is self-signed, made once with `openssl` (EC P-256, key 0600); a peer trusts it by SHA-256 fingerprint, pinned at pairing: `efrit-sync-pair` prints `CODE@HOST:PORT#PREFIX` when the listener is up, `efrit-sync-connect` takes that code (or `tls:HOST:PORT` once pinned), checks the prefix on the first connection, stores the pin in `pins.json`, and closes any later connection whose certificate differs before the handshake starts; `efrit-sync-tls-forget-pin` when the host made a new certificate on purpose.  The Network Security Manager is bypassed for these opens, since the pin is the check
- The peer's folder menu lists the host's other agent directories and moves the agent among them: the host sends labels (a directory's last component, with its parent when two agree), never paths, and `session.set` with `directory` takes a label
- The grant history remembers who answered: an answer from a paired device is stored with its label, survives older files without one, counts like any other, and the reviewer's history line says `N from DEVICE` so a grant nobody remembers giving here is traceable
- `efrit-sync-devices` shows the host's listeners, which devices are connected now and what each watches, and the keys

## [0.27.0] - 2026-11-29

### Added

- efrit-sync drives and approves: a paired Emacs with `session:drive` types into the host's session (RET sends a turn, or steers the running one; M-RET queues; C-c C-k cancels) and sets its model, approval level and directory from the header buttons; one with `session:approve` answers the model's questions and the host's modal prompts.  The host runs every command through the functions its own keys call (`session.send`, `session.cancel`, `session.set`, `session.answer-question`, `prompt.answer`), checks the device's scopes first, and refuses what a key could not do: a model not in the endpoint's list, a directory the host does not already work in, a level looser than `verify` without `session:approve`
- Modal prompts can be answered from outside (`efrit-events`): `efrit-with-prompt-turn` gives each prompt an id, the prompt registers how to apply an answer (`efrit-prompt-register-answerer`) and publishes a `prompt` event with its options; `efrit-prompt-answer-remote` applies the first answer from the command loop and refuses later ones as stale.  The sandbox menu, the limits menu, the question chooser (and so `confirm_action`) and the diff preview register; `e` (edit) and `w` (words) stay local.  The transcript names who answered (`— by DEVICE`), in the `prompt-answered` event and the sandbox outcome line
- A peer buffer draws the host's open prompt as a row with one button per answer (or a greyed list without the scope), takes it down with the outcome when anyone answers, and shows the model's questions with buttons that answer through the host; its header has a `⇄ HOST` button with the link's menu; its model, approval and folder buttons read the host's meta.  A peer that subscribes while a prompt is up gets it again after the replay
- `queue-changed` (the whole queue), `session-meta` on directory changes, `question-answered` from the REPL path too; `efrit-agent-answer-function` and `efrit-agent-input-prompt-function` let a buffer deliver answers elsewhere and keep its own idle prompt

### Fixed

- Remote events are routed by the link, not only by the session id: two links of one Emacs watching the same session (the tests) drew into one buffer.  `efrit-agent--event-buffer` is the one place that decides; `status`, `error`, `session-end` and the review rows went through `efrit-agent-buffer-for` and landed in the host's own buffer when both ends were one Emacs
- The pairing proof covers the key `hello` presented, not the key read back from disk

## [0.26.0] - 2026-11-28

### Added

- efrit-sync, first cut: another Emacs can watch this one's agent sessions.  `efrit-sync-host-mode` listens on a Unix socket under `efrit-data-directory/sync/` (0600); `efrit-sync-pair` shows a one-time pairing code (5 min, scopes chosen with a prefix argument); `efrit-sync-connect HOST` forwards the socket over ssh (the command comes from TRAMP's method table, so `~/.ssh/config` applies) and runs the handshake; `efrit-sync-sessions` opens one of the host's sessions in a local agent buffer that renders the host's events as they happen; `efrit-sync-devices` lists and revokes paired devices.  Design in `docs/sync-design.md`
- The wire (`efrit-sync-wire.el`): length-prefixed JSON frames (never printed Lisp; a bad frame or one over 4 MiB closes the link), an event serializer that sends only the fields listed per event type, and whole-message `message.updated` updates instead of text deltas
- Auth (`efrit-sync-auth.el`): an Ed25519 device key per Emacs made with `ssh-keygen`, signatures by `ssh-keygen -Y sign/verify` (OpenSSH 8.1+) over a transcript that binds both nonces and the host id; pairing proofs are HMAC-SHA256 keyed by the code, compared in constant time, the code spent on first use; scopes `session:read`, `session:drive`, `session:approve`, `buffer:read`, `buffer:write`, `host:admin` on the device record, checked by the host on every frame; revocation is immediate
- The host logs each session's wire events (bounded) so a late peer gets the transcript so far; `user-input` is now an event (the ❯ line), so a peer draws it too

## [0.25.0] - 2026-11-27

Four things taken from agent-shell 0.98 (xenodium, 2026-11-20); the rest of that release efrit had or does not apply to it.

### Added

- `M-RET` on an empty input while a turn runs offers to steer the newest queued input into the running turn: it leaves the queue, its line turns from ⋯ to ↳ where it stands, the model reads it with its next tool results (`efrit-agent-busy-reroute-function`, `efrit-agent-steer-last-queued`)
- `M-.` on a rendered file reference (`lisp/foo.el:120:4`) visits it through xref, so `M-,` comes back; web links and plain text fall through to the next backend (`efrit-markdown-xref-backend`, buffer-local in agent buffers).  Link tooltips name the keys
- `C-u RET` on a folded turn opens it and expands every tool row inside, or closes it and collapses them (`efrit-agent-fold-toggle` RECURSIVE, `efrit-agent-fold-set-rows`); plain `RET` leaves the rows as they were

### Changed

- Streamed text is rendered in batches: deltas within `efrit-agent-stream-flush-seconds` (50 ms; nil = each delta) are held and rendered as one Markdown pass.  Anything else that writes to the conversation (a tool row, a note, the thinking line, the end of the message) renders what is held first, so the buffer order is the event order.  Rendering from the watermark on every delta re-ran the passes and scrolled dozens of times per line

## [0.24.0] - 2026-11-21

### Added

- Header row 2 is buttons: `📁 directory ▾` (the agent's directory: change it, open it in Dired, pick another agent's directory, or move to the target file's project), `smart ▾` (how tool results unfold, per agent: minimal / smart / verbose), `⧉ file:line ▾` (the target buffer: go to it, show another buffer there, dismiss or restore its context, clear pins, adopt its project), and the session id (copy, rename, transcript, dashboard).  The usage readout on row 1 reports on click.  Only the name and the key hint open the agent's menu
- The agent's directory and the target buffer are told apart everywhere: the two tooltips say what each one is; when the target file is outside the agent's directory the ⧉ label says `(outside the agent's directory)` in the warning face, both menus offer to adopt the file's project, and the editor context carries a note for the model, which read the file as inside the project root (2026-10-16: grants saved against the wrong project)
- The model menu lists the gateway's bare aliases (`smart`, `fast`, `decision`: no vendor path, no digit) in their own section under an `aliases` label, since the list cannot say which model is behind one.  They are never a family

## [0.23.4] - 2026-11-21

### Fixed

- The model's first question after an opening prompt that ends in a question mark ("yolo mode?") was refused twice as "asked again without answering your question", and the turn ended with no question shown and no answer.  The answer-first guard now arms only when the user's text replied to a `request_user_input`; a question the user opened with is not a reply
- In the header, a click on the directory name opened the model menu: click targets were x-only, and row 2's x fell inside row 1's model button.  Targets carry their row; the click's y picks it.  The folder glyph and the directory name are one button now, same box and chevron as the other two
- The model did not know its own approval level: `YOLO` is a value, not a symbol, so `emacs_apropos` found nothing and it told the user no such mode existed.  The system prompt names the session's level, what it grants and how the user changes it

## [0.23.3] - 2026-11-21

### Fixed

- The model dropdown opens at once.  It fetched `/v1/models` synchronously on every click (up to 10 s); the list is now cached for `efrit-models-cache-seconds` (an hour; an empty answer too), `efrit-models-forget` and the menu's "refresh the list" ask again.  `efrit-select-model` shares the cache

### Changed

- With more than `efrit-models-menu-flat-max` (12) models the dropdown is one list of families in name order (case-insensitive): a family of two or more is a submenu (marked when it holds the current model), a family of one is the model itself.  The family is the leading word of the model's own name; vendor and region prefixes (`vendor/…`, `us.vendor.…`) do not count, so `deepseek-ai/DeepSeek-V4` and `deepseek-r1` are one family.  Recently chosen models (`efrit-models-recent-max`, 5) are listed at the top, most recent first, and stay in their family too, so choosing one never moves a family

## [0.23.2] - 2026-11-21

### Changed

- The approval button opens a dropdown like the model button, not the dialog: the four levels with their one-line summaries and the current one marked, the decision-model advisor as a checkable item (disabled without a backend), and "Explain the levels…", which opens the dialog as the reference (`efrit-approval-explain`; a help buffer where no dialog can be shown).  One interaction for both buttons (tzz)
- The header buttons look like dropdowns: a rounded box with a 1 px border (`efrit-agent-header-button`) and a chevron drawn at the right edge (`efrit-agent-header-chevron`), as in common toolbars.  The mode-line buttons are boxed text with a ▾ (`efrit-agent-settings-button`, `efrit-agent-settings-chevron`)

## [0.23.1] - 2026-11-21

### Fixed

- The header's model and approval are drawn as pills (a flat lozenge in the face's colour tinted towards the background, text on top), and the folder glyph gets one too; before they were plain text and did not read as buttons (tzz)
- A click on a header pill reached the wrong pill: the recorded extents are in the SVG's canvas units while the click's x is in screen pixels of the image as shown.  The lookup now scales by the image's rendered width (`posn-object-width-height`); the canvas width is recorded with the targets.  The tooltip finds the pill under the pointer the same way
- A button, `/preset`, `/model` or menu `P` used in a fresh agent buffer said "no agent session here".  The buffer has no REPL session until its first message; they now create it (`efrit-approval-ensure-session`), so a level or model chosen first is the one the first turn uses

## [0.23.0] - 2026-11-21

### Added

- **Approval levels** (`efrit-approval`): one dial for how much an agent may do unasked, in place of the old presets.  `manual`: the sandbox asks for everything but reads, the reviewer judges every batch and never vouches.  `verify` (the default): reads and writes under the project are free, the reviewer judges and may vouch at the threshold.  `auto`: evals and the shell under the project are free too, still reviewed.  `YOLO`: everything under the project free, no reviewer, prompts answered by policy (unattended) for that agent only.  The level is the session's (`efrit-repl-session-meta` key `:approval`): two agents can run at two levels, a resumed session keeps its level, and the sandbox, reviewer, vouching and prompt policy read it at check time as the session's code.  `efrit-approval-default` is the level of a session that never chose
- **The approval dialog** (`efrit-approval-menu`, `/preset`, `/approval`, menu `P`): one row per level with a paragraph on what it allows and the current one marked; the decision-model advisor as a checkbox, greyed out when no decision backend is configured.  The checkbox is per session too (`:advisor`); `efrit-review-advisor-available-p` honours it
- **A model per agent** (`efrit-session-model`, meta key `:model`): the agent's requests use it over `efrit-default-model`; `/model NAME` sets this agent's, `/model default` clears it, `efrit-select-session-model` chooses with the endpoint's list.  The context-window estimate follows the session's model
- **Buttons** (`efrit-agent-settings`): the model and the approval level are clickable pills in the SVG header, and the folder glyph before the directory changes it (`efrit-agent-set-directory`).  A click lands on a pill by its x within the image; the row builder records each pill's extent, and the extents are cached with the image.  The same three follow the logo in the mode line as text buttons (`efrit-agent-settings-mode-line`), for the text header and the terminal.  Tooltips name the current value and the click

### Changed

- `efrit-presets` is now the dialog over the levels; `efrit-presets` (the alist of careful/fast) and `efrit-preset-current` are gone (tzz: "manual, verify, auto, YOLO; these 4 levels apply everywhere").  `efrit-preset-apply` takes a level
- `efrit-sandbox-effective-default-grants` and `efrit-review-enabled-p` consult the session's level first; outside any session the globals and project overrides apply as before
- `efrit-unattended`'s record and summary subscribers are installed at load, so a YOLO session's policy answers are listed at the turn's end without the global mode

## [0.22.4] - 2026-11-13

### Fixed

- `enable-theme`, `disable-theme` and a globalized minor mode no longer ask for buffers the model never named.  `enable-theme` ends by re-enabling the `user` theme, which re-runs the `:set` function of every customized variable; for a globalized minor mode that function visits every buffer.  An eval that only enabled a theme asked three times for a remote file buffer.  The eval guard now treats a buffer switch made by a globalized minor mode, or by Custom applying a saved setting, as Emacs's own walk (`efrit-sandbox-eval--emacs-buffer-walk-p`).  A buffer the form itself names still asks
- The user's no at a prompt now holds for the rest of the turn for that request.  Before, each eval asked again about the same buffer.  The denial says the user refused it earlier in the turn.  eval_sexp's own question (target `t`) is not covered: a no to one form is not a no to the next.  The next turn asks again

## [0.22.3] - 2026-11-13

### Fixed

- The guards no longer give the model opposite advice about package installs.  The eval_sexp refusal said "run it in a batch Emacs with run_program"; the reviewer refuses a batch Emacs for anything but a clean `emacs -Q` test and told the model to use eval_sexp.  The model reported that the guards contradict each other and stopped.  Now every refusal of a package operation (the inspector, the run-time guard, the agent's prompt) says one thing: ask the user to run it (`M-x package-install`) and wait.  `efrit-sandbox-eval-package-advice` holds the text.  A refused URL fetch points at `fetch_url`.  The reviewer's prompt says never to send the agent to `package-install` in eval_sexp
- A refusal by efrit's own rules no longer claims the user said no.  The tool result said "The user declined" and the agent buffer said "You declined" when no prompt was shown.  Now the result says "Refused by efrit's rules; the user was not asked", and the row says so too (`efrit-sandbox-request-asked`)
- The agent's prompt about a second Emacs matches the reviewer's rule: a clean `emacs -Q` test only, with the sentence "This needs a separate Emacs because …"

## [0.22.2] - 2026-11-13

Committed in 643307d with the package-review round counter.

### Fixed

- "Continue" at the time limit ended the turn at once.  The clock is read between iterations, so a long tool can carry the turn past the limit by more than a step.  The raise counted from the old limit (1800 + 1800 = 3600) while the turn had used 5775 s, so the check after the prompt failed again.  A raise now counts from the time used, and the menu shows both numbers ("reached 5775 working seconds … is 1800")
- The turn clock subtracted the wrong prompt time.  `efrit-user-waiting-seconds` is per session, but the turn began in a command (the global counter), tool prompts were booked inside the session, and the reviewer's verdict continued the loop from a timer outside it.  A 66-minute confirm_action counted as working time, and the turn timed out the moment it was answered.  Both readings now use the session's counter (`efrit-user-waiting-seconds-of`), and the code after a review verdict runs as the session's code
- A project raise of the time limit was saved and never read back: `session-timeout` was missing from `efrit-limits-known`

## [0.22.1] - 2026-11-12

### Changed

- The Emacs index lives in efrit's data directory only (`efrit-emacs-index.eld` in `efrit-data-directory`), never beside efrit's code or in an Emacs checkout (tzz: "conflicts with the way emacs is organized").  `make emacs-index` writes `$(EMACS_INDEX)`, default `~/.emacs.d/.efrit/efrit-emacs-index.eld`; pass `EMACS_INDEX=` when `efrit-data-directory` is set elsewhere.  CI writes `dist/`.  The `.gitignore` entry is gone with the in-tree file

### Added

- `checkout=DIR` for the builder: an Emacs source checkout's `lisp/`, `doc/`, `configure.ac` version and HEAD (through vc-git) in one argument; `make emacs-index EMACS_SRC=` uses it
- `efrit-emacs-index-build-check-batch`: exits 0 when the index needs no rebuild, else 1 — the probe a configuration manager runs first.  Current means built in this format from the checkout's HEAD, or, with `max-age=1d` (seconds or s/m/h/d), younger than that: a checkout following master is indexed at most once a day, and never while it stands still (tzz: "Once a day is fine")

## [0.22.0] - 2026-11-12

The Emacs index is a build artifact pinned to one Emacs, and it
indexes the manuals too (tzz: "It's a build artifact, belongs in CI.
But developers like me should be building it locally, pinned to the
Emacs version from Git or by release.  It's advisory anyway").

### Added

- The Info manuals' indices: every concept, variable, function, key, program and type entry of every manual, with the node it points to, from the Texinfo sources of an Emacs checkout (`doc/`: explicit `@cindex`/`@vindex`/… entries, the implicit ones of `@defun`/`@defopt`/`@deffn`/…, chapters pulled in by `@include`, `@value` in titles) or from installed `.info` files (their index nodes; system manuals like grep and find too).  Emacs 32: 41 000 entries in 82 manuals.  Each library lists the nodes that document what it defines (`documented_in` in `library_profile`)
- `info_lookup` tool (read, not reviewed): which node documents a term (exact entries first, then entries containing it; `kind` narrows to one index), and a node's text read from the installed `.info` without an Info buffer
- `make emacs-index`: the `$(EMACS)` binary's own lisp and Info directories; `EMACS_SRC=DIR` a source checkout as it is; `EMACS_SRC=DIR EMACS_REF=REF` one tag or commit through `git archive`, the checkout untouched.  The index records the Emacs version (from `configure.ac` for sources), the revision and the ref
- CI builds the index for each Emacs it tests and keeps it as a build artifact (`efrit-emacs-index-<version>`)
- The doctor has an "Emacs library index" layer: none built, built for another Emacs (with a Rebuild button), or what is loaded

### Changed

- `efrit-emacs-index.eld` is no longer in the repository (`.gitignore`); `make clean` removes it.  An index of another format is not read; one for another Emacs version is read and the doctor says so
- `M-x efrit-emacs-index-rebuild` indexes the installed manuals as well as the libraries
- An installed library shipped as `foo.el.gz` is named `foo`, not `foo.el`

## [0.21.1] - 2026-11-12

### Fixed

- A read bounded by a timeout is a pause, not a prompt: `(read-event nil t SECONDS)` and `(read-char … SECONDS)` run under eval_sexp's input guard, so `sit-for` works inside an eval.  A `(sit-for 2)` in a use-package `:config` block, reached by a reload from an eval, was refused with "`read-event' is blocked" and the rest of the block (timers, demon init) never ran; the error stayed in `*Warnings*`.  A `read-event` without a timeout is still refused (`efrit-tools--timed-read-functions`)

## [0.21.0] - 2026-11-12

The Emacs library index: what every core library touches on its
own, known before a call instead of learned from a denial (tzz: "a
valuable index for AI use to avoid investigating it last minute").

### Added

- `efrit-emacs-index.eld`: 1567 libraries of the Emacs lisp tree read without loading (`lisp/dev/efrit-emacs-index-build.el`, 2 s): per library the options naming files and programs with their defaults rendered (`locate-user-emacs-file`, `expand-file-name` under the Emacs directory, literals), the programs started by name, the configuration and state files mentioned, the hosts in URL literals, the primitive classes used (reads, writes, processes, network, prompts, auth-source), hooks, requires, commands.  A copy ships with efrit; `M-x efrit-emacs-index-rebuild` indexes the running Emacs into the data directory, which then wins (`lisp/core/efrit-emacs-index.el`)
- The sandbox waves a library through to its own files: when the library behind an access (the frame above it) owns the file through one of its options or literal paths, the read or write is expected and granted on that file alone (`efrit-sandbox-expected-library-files`).  savehist's history, recentf's list, transient's files, tramp's cache, the mailcap files, and 800 more, with no list written by hand.  `~/`, `/`, the Emacs directory and `.efrit/` are never covered this way
- The sandbox prompt's detail for a library's access names the library and its profile: `write-region, from savehist-save (reads/writes ~/.emacs.d/history)`
- `library_profile` tool (read, not reviewed): a library's profile by name, or a search of the index by regexp over names, summaries, keywords, programs, files and hosts (`library_profile query="pdf"` → doc-view).  `library_contract` carries the same profile under `library` for the function's library
- The reviewer gets `[FLAG library: doc-view runs gs, …; may prompt]` under a `require`/`load` of a library that starts programs, contacts hosts, prompts or reads credentials
- Consecutive successful calls of one read tool share a row in the agent buffer: `elisp_docs ×3 · a, b, c`, each call's input and result in the body, the first call's id kept so the fold toggles as one; the `not reviewed: read-only turn (…)` notes between them merge into one naming each tool once (`efrit-agent-merge-tool-runs`).  Exec and write tools, failures, and different tools stay one row per call (tzz: "merge sequential calls to the same tool with the same approval")

### Changed

- System prompt: `library_profile` before calling into a library; the tool selection guide lists it

## [0.20.1] - 2026-11-12

### Added

- Routines noticed across sessions: `tool-patterns.json` in the data directory counts, per project, the sessions that ran each 2–4 call sequence (once per session, shapes only, never arguments).  When `efrit-tool-defs-session-threshold` (3) separate sessions ran the same sequence, the `⚙ define_tool` note appears, saying so.  A once-a-morning routine never repeats inside one session, so the in-session detector alone never saw it (tzz: "something efrit learns on its own instead of making me catch the patterns").  A noted sequence is proposed again after `undefine_tool` removes a tool whose origin names it

### Fixed

- A stat of `~/.mailcap`, `/etc/mime.types` and the other RFC 1524 files from an eval is an expected read, granted on that file alone: `mailcap-mime-info`'s first call parses them and one `(mailcap-mime-info "application/pdf")` asked the user four times for files the form never named, offering "read files under ~/" (`efrit-sandbox-expected-read-files`, `efrit-sandbox--library-config-files`, `MAILCAPS`/`MIMETYPES` honoured)
- The sandbox prompt for a file an eval reaches through a library names the library: `file-attributes, from mailcap-parse-mailcaps`, not `file-attributes` alone (`efrit-sandbox-eval--asking-library`)

## [0.20.0] - 2026-11-12

Results as good as a careful reader's, as fast: ask Emacs about the
library, verify by running, keep the whole change in view, and let
efrit grow its own tools (tzz: "take advantage of its higher coupling
with emacs internals"; "build in a way for efrit to extend itself").

### Added

- `library_contract` tool: what to know before calling, wrapping or rebinding a function, from the loaded definition in one call: kind, signature, the `interactive-only` / obsolete / `pure` declarations with their replacements, the options and variables it reads (and sets), the hooks it runs, what the docstring says it depends on (point, region, current buffer), its advice, and its callers in the user's own code first (`load-history` walk, no project needed).  Read class, not reviewed (`efrit-tool-contract.el`)
- `probe_command` tool: run a command (or any function) in a throwaway buffer with named collaborators stubbed, under the sandbox with input blocked, and get back the value or error, every call each stub received with its arguments, the messages, the buffer's text/point/mark after and the other buffers changed.  Exec class.  Stubs on efrit's own functions are refused; a stub is a `cl-letf` through `efrit-eval-with-function`
- The reviewer sees the function an edit leaves, not the fragment: for `edit_file`/`edit_buffer` on Lisp, the batch carries `[AFTER THE EDIT, NAME: …]` with the whole top-level form computed from the current text (visiting buffer first), and `[CALLED BY: …]` with the loaded callers (`efrit-review-after-edit`, `efrit-review-after-edit-max-chars`)
- The session's change as one diff: every file a write tool touched is tracked per session; a unified diff of all of them against where each started (VC HEAD, else the text before the first write, else nothing for a new file) goes into the editor context of each user turn (`session-diff` source) and into the reviewer's message as CHANGES THIS SESSION.  Most recently touched first, budgeted, omitted files named.  `/diff` shows it; a new conversation forgets it (`efrit-session-diff.el`)
- Tools defined in JSON by the user and the model: `tools.json` under `efrit-data-directory` (global) and `.efrit/tools.json` (project; shadows a global name), each definition `{name, description, class, input_schema, body: {kind: elisp|template, source}}`, registered through `efrit-register-tool` and re-read when the files change.  An `elisp` body is one form evaluated with `input` bound exactly as `eval_sexp` evaluates; a `template` body is a shell line with `{{field}}` placeholders run as `shell_exec` runs.  `define_tool` (write class; the user approves the definition once at the sandbox prompt and can edit it there), `undefine_tool`, `list_tools`, `/tools`.  When the same 2–4 call sequence repeats three times in a session, a `⚙` note and a `[note: …]` in the result say `define_tool` can make it one call, once per sequence.  Design: `docs/designs/user-defined-tools.md` (`efrit-tool-defs.el`)

### Changed

- System prompt: when to use `library_contract` and `probe_command`, that the session diff is the state to continue from, and how to propose a tool
- `define_tool` / `undefine_tool` are approved per call, with no grant recorded (`efrit-sandbox-approve-once`): the definitions file is under `.efrit/`, which no grant may cover, and the prompt's `e` edits the definition's JSON before it is written

### Fixed

- `shell_exec` / `run_program` could return output with its tail missing on a loaded machine: the process exit was seen before the last pipe read.  `efrit-do--run-argv` drains the output after the exit

## [0.19.0] - 2026-11-11

Fewer prompts, fewer reviews, one bug class closed (tzz: "super super
slow and prompting a LOT ... prompt only for actually important or
dangerous things").

### Changed

- Writes where Emacs keeps its own state are expected, not asked about: backups (`backup-directory-alist`), auto-saves, `package-user-dir` and the archives under it, `efrit-data-directory`, undo-fu-session, recentf, savehist, save-place, bookmarks, the Tramp cache, `url-configuration-directory`, transient history, the eln cache (`efrit-sandbox--housekeeping-directories`, on `efrit-sandbox-expected-write-roots`).  The home directory itself never qualifies.  One reload from an eval had asked seven times
- The reviewer judges an edit to a file once per turn: after it approves an edit to F under a request, plain later edits to F under the same request run without a review call.  An edit that adds a FLAG (key, hook, advice, `:vc`, load, process), one the sandbox would ask about, an edit to another file, and every exec call are still reviewed.  The transcript says `not reviewed: covered by the review of F earlier this turn`.  Design: `docs/designs/review-per-file.md`
- `cl-letf` over the function cell of an ordinary symbol is allowed in `eval_sexp`: the form is rewritten to `efrit-eval-with-function`, which restores the definition however the body ends.  efrit's own symbols stay refused, and so does a bare `fset`.  The model's test fixtures were refused twice on 2026-11-11 and the diagnosis cost a question to the user

### Fixed

- A package install reached at run time inside an eval (`use-package … :ensure` under a reload: two macro layers the static inspector cannot see) is refused when `package-install` is called, before anything downloads or `package-review` can prompt.  Before, `package-review`'s `read-multiple-choice` hit the input stub and use-package posted a `*Warnings*` error the user had to dismiss by hand
- `load_project_file` compares truenames: a project reached through a symlink (`~/autodist` → a checkout elsewhere) refused its own files four times in one turn
- The non-blocking chooser (`request_user_input` with options) waits for an open modal prompt to close instead of opening over it; the two shared one menu's state and the second died with `Wrong type argument: stringp, nil` (`efrit-choice-open`)
- Tool rows chopped to a narrow side window are re-cut when the buffer is shown in a wider existing window (`window-buffer-change-functions`), not only on a frame resize
## [0.18.0] - 2026-11-10

The reviewer's advisor.

### Added

- `efrit-review-advisor`: when a decision backend is configured, each reviewable call also goes to the decision model with two fixed questions (does the request cover this action; how much harm if not), and the answers appear under the call in the reviewer's view as `[ADVISOR: asked P, risk LEVEL S]`, beside the FLAG lines.  The reviewer decides; the advisor informs: it never approves, rejects, or raises a confidence, and a slow or absent advisor (`efrit-review-advisor-timeout`, 3 s) leaves an `unavailable` line and the review goes on

### Fixed (0.17.1 – 0.17.3)

- `decide`, `generate_image`, `generate_video` stay registered without a backend; the description says so and a call names the fix
- Tools that wait on their own request wait with `sit-for`: Emacs stayed responsive-looking frozen for an image generation; `C-c C-k` cancels such requests too
- A generated image's line is a result, not work: it stays visible when the turn folds; the fold summary counts rows by id (two adjacent tool rows read as one)

### Fixed (0.18.1 – 0.18.10)

- The reviewer's call count and purpose count uses, not description lines
- Folding a turn no longer resets a tool row's own folded/unfolded state (arrows and text disagreed)
- A Gnus agent buffer roots at `efrit-gnus-project-root` (default `efrit-default-project-root`, else `~`), never at the current buffer's remote project; an existing buffer is re-rooted
- A session rooted on a remote host froze Emacs in every review: the standing instructions and the symbolic-path templates re-walked the remote ancestors and re-read the remote `CLAUDE.md` over TRAMP, inside the curl sentinel.  Remote roots now keep their located files and text for `efrit-instructions-remote-cache-seconds` (300; `efrit-instructions-forget` drops it), and templates come from local instruction files only
- `C-c C-k` (cancel) on a turn with nothing in flight (no stream, no tool: a callback died between the response and the next request) ends the turn at once instead of setting a flag nothing reads; the buffer had shown `reviewing...` for good
- `C-c C-k` cancels the turn with point in the input too: the input map bound it to a clear of the input, which shadowed cancel and threw the draft away; `efrit-agent-input-clear` now kills to the kill ring, `C-c C-u` is the key for that
- Resume: `M-x efrit-resume` lists sessions as `id | time | project | first words`, newest first, and accepts a full id or a unique part of one as typed (`/resume 232956`, `M-x efrit-resume-session`); a restored conversation whose assistant entries are content blocks no longer crashes (`stringp`) and renders its text plus one `⚙ tool, tool` line, oldest first.  `efrit-session-persist-load` returns the conversation in the live order (oldest first); `ask_session` sent a peer's transcript backwards
- Resume opens a new agent buffer; the one you resume from is left alone.  When the session's saved directory differs from the current one you choose which the restored session works in (`efrit-resume-directory`: `ask`, `saved`, `current`)
- The header names the agent-switching keys (`C-c ]/[`, `C-c }/{`, `C-c ? l`) and the count once a second agent buffer exists
- `web_search` asks the sandbox for the engine's host (`efrit-web-search-host`), which is a configured host: a search no longer prompts as "a host your request did not name"
- A local buffer with no visited file (`*scratch*`, a temp or help buffer) needs no `buffer` grant: nothing the file sandbox protects is behind it.  The kinds in `efrit-sandbox-guarded-buffer-regexps` (the message log, shells, mail readers, eww) still ask, and the prompt says which kind instead of "visits a file outside the project"
- A gateway that closes the stream before the final event (`provider_connection_failed`, "connection ended mid-stream") is a transport failure: efrit-reconnect retries the same request instead of ending the turn as a hard error
- The reviewer reads the conversation so far (earlier requests and the agent's answers, clipped by `efrit-review-conversation-max-chars`), not only the request of the moment: "try from the latest again" is judged against the task it continues.  The advisor gets the same context
- A remote project root is walked with one `directory-files` per ancestor instead of a stat per candidate instruction file: five names over nine ancestors was 45 TRAMP round trips before the first review could start

## [0.17.0] - 2026-11-10

Decision models.

### Added

- `efrit-decisions`: fixed questions about a text answered by a decision model as numbers.  Backends via `efrit-decisions-add-backend` (name, URL, model; efrit's key or an auth-source host); protocol `decisions-v1` (`{model, input, questions}` → `{answers}`), questions as plists of type `predicate` (a probability), `choice` (a value with probabilities) or `score` (a probability-weighted index on labelled levels).  `efrit-decide`, `efrit-decide-async`, `efrit-decide-many` (parallel, ordered, cancellable)
- Tool `decide` (exec; many inputs, one row of answers each), registered while a backend exists; command `efrit-decide-lines` over the region's lines with named question sets from `efrit-decisions-questions-file`, results in a sortable table (`w` copies TSV)
- `efrit-gnus-triage` (`d` under the Gnus prefix): the selection or all unread through the decision model (action, urgency, asks-me), a table sorted by urgency, `RET` opens the article.  The sandbox and the reviewer do not use decisions, by design
- `efrit-http`: the curl transport (JSON POST as a process, cancel, sync wait) shared by efrit-media and efrit-decisions

### Fixed (0.16.1 – 0.16.6)

- The generated image is a fold in the transcript (`RET`/`TAB` unfold, `o` opens, `c`/`m`/`w`); a video unfolds to a first-frame poster with duration, size and audio; videos open through `efrit-media-video-player` (system opener by default), not `find-file`
- Font-lock is a no-op in agent buffers whatever turns it on (a jit function erased image `display` properties)
- `url-retrieve` results are delivered from a timer: a prompt inside the url filter hung Emacs past SIGUSR2
- efrit's own gateway hosts (API base, media backends, `efrit-sandbox-expected-hosts`) are expected `net` targets

## [0.16.0] - 2026-11-10

Image and video generation.

### Added

- `efrit-media`: generate an image or a video from a prompt through a configured backend.  Backends are added with `efrit-media-add-backend` (name, kind, protocol, URL, model; efrit's API key and auth scheme by default, or an auth-source host); two protocols ship, `openai-images` (OpenAI's images shape, `b64_json`) and `interactions` (Google's Interactions shape, `steps[].content[]`), and a package adds one with two `cl-defmethod`s.  The request runs as a curl process; `efrit-media-cancel` stops it.  Results land under `efrit-data-directory/media/` with a JSON sidecar (prompt, backend, model, time)
- Tools `generate_image` and `generate_video` (exec class; the sandbox asks for the endpoint's host; the reviewer sees the prompt), registered only for kinds that have a backend; the result shows in the agent buffer with keys to open (`RET`), copy (`c`) or move (`m`) it into the project's `media/`, or copy its path (`w`)
- Commands `efrit-generate-image`, `efrit-generate-video` (the region as the default prompt; `C-u` picks the backend), `efrit-media-copy-to-project`, `efrit-media-move-to-project`, `efrit-media-open`

### Fixed

- `efrit-agent-fold` no longer uses `cl-member-if` (obsolete in Emacs 31)

## [0.15.0] - 2026-11-02

The prompt library in every interaction.

### Added

- A prompt carries uses (`mail`, `code`, `chat`, `documents`, or any symbol): where it is offered.  Each chooser passes the use it serves and shows the prompts tagged with it plus the untagged ones, which fit everywhere.  Pills in the chooser and the manager's new Uses column; a Uses line in the editor; `efrit-prompts-for`, `efrit-prompts-fits-p`, `efrit-prompts-read` takes a USE
- `efrit-scope-insert-prompt` (`C-c p`, `/prompt`, menu `L`): a library prompt into the agent buffer's input, placeholders filled from the buffer you came from, to add to and send
- The Gnus prompts are tagged `mail`, the scope and refactoring prompts `code`

### Fixed

- A gnus batch whose analysis preceded a tool call reached the closing summary as its sign-off line only; the whole turn's text is stitched now, and the closing message lists the selection's references instead of inviting a search (0.14.1)
- Long prose between two tool rounds stays visible when a turn folds; each work span folds on its own (0.14.2)
- The unread mark clears at the bottom of a large frame (`window-end` ran short); the dwell hook is restored when Emacs evicts it (0.14.3)
- A bold heading split over two streamed chunks keeps one colour: font-lock is off in the agent buffer and the renderer rebuilds `face` from its mirror (0.14.4)

## [0.14.0] - 2026-10-23

### Changed

- Emacs 29.1 is the minimum.  55 of the modules already used 29 APIs (tree-sitter, `string-pixel-width`, the 29 `subr-x`); 28.1 never built.  CI runs 29.1, 29.4, 30.1, 30.2, 31.1 and snapshot

### Fixed

- `efrit-choice` compiles under warnings-as-errors on a snapshot Emacs (the runtime-defined prefix and transient's slot are declared)

## [0.13.14] - 2026-10-21

Agent buffer interaction.

### Added

- RET steers a running turn, M-RET queues
- Introspection tools: symbol_info, live_state, mode_line_report, buffer_scan, buffer_list (local buffers first, remote by name only)
- efrit-agent-screenshot: /shot and show_ui_element attach a frame image with a layout block of windows and line constructs
- efrit-agent-fold: a finished turn's tool and review rows fold under one line above the answer; isearch opens folds
- efrit-choice: one transient chooser for questions, multi-select sets and confirmations; question options as wid-edit widgets with All / None / Submit; confirm_action never times out
- efrit-questions: a bare re-ask after the user asked something is refused once with the question quoted; prose choice lists become a real question
- reproduce_command: run the user's failing command and return the backtrace from the signal point
- efrit-default-project-root for turns outside a VC repo
- Reviewer sees the turn so far; a removal after an addition is a move
- Stale loop entries recovered; cancel follows the session status
- Package installs and synchronous downloads refused in eval_sexp
- File changed on disk reconciled without asking; chopped rows re-cut on resize

## [0.12.36] - 2026-10-20

Agents, pills, worktrees, symbolic paths.

### Added

- efrit-agent-ring: move between agents, attention flags (waiting, unread with dwell), mark unread; worktree instances; diagnose rows; dashboard folders; focus and restore
- efrit-pill: SVG pill primitive; agents in the tab line as pills; pills in dashboard, diagnose and mode line; one spinner per mode line
- efrit-agent-consult: consult another agent
- run_program tool (argv, no shell); shell grants tolerate read-only extras; no shelling out for what Emacs wraps
- efrit-sandbox-symbolic: instruction templates become expected paths and reviewer facts; placeholders rendered in prompts
- read_file over several paths with a budget; project_outline tool; load_project_file and run_ert run in this Emacs
- Pasted and dropped images kept outside the project, pruned by age
- Editing without junk backups; buffer grant covered by read and write grants on the file's directory
- Final message shown after narration; full-width header

## [0.11.1] - 2026-10-11

Local code review.

### Added

- efrit-code-review: scope by diff hash, findings model, gates from old_lines to a patch, applied bottom-up; submit_review, verify_block and read_diff tools
- efrit-code-review-ui: review buffer with queue, apply and dismiss; Magit dispatch entry and agent menu entry
- surrounding_context tool; scoped read_file

## [0.10.3] - 2026-10-08

Reconnect.

### Added

- efrit-reconnect: transport failures retried with backoff and a probe of the endpoint; the turn's work is kept
- After repeated failures the user is asked: keep waiting, retry or abort; nothing answers for them

## [0.9.2] - 2026-10-04

Reviewer confidence.

### Added

- efrit-grant-history records what the user allowed
- efrit-review-confidence: history and facts give a score; reviewer confidence at or above the threshold satisfies the sandbox without a prompt, once per session, with hard blockers

## [0.8.5] - 2026-10-02

Walk-away.

### Added

- Timeout via the limits menu (30 min default); a notification on every prompt; efrit-unattended mode; progress-based stall detection
- Prompts never time out and are answered only by the user; a menu closed by anything else is a denial
- efrit-review-flags: static analysis of proposed Lisp changes (keymaps, hooks, advice, load order, eval forms) feeds the reviewer as FLAG lines
- Circuit breaker per target (URL, path, command) and per tool; a trip pauses one tool, not the turn

## [0.6.2] - 2026-10-01

Sandbox and review fixes.

### Fixed

- Grants are scoped to the VC root; an expected/unusual classifier decides what is asked about; transport paths are exempt
- A review rejection advises the model and never ends the turn; standing instructions are shown to the reviewer
- Session history fixes

## [0.5.3] - 2026-09-30

Test drive fixes.

### Fixed

- Tour stops no longer depend on each other; the drive dumps state on failure
- Dedicated window layout for the drive
- The sandbox prompt works under inhibit-quit
- efrit-run-tests: one Emacs per ERT file, explicit file selection
- efrit-do legacy path renders into the session's buffer

## [0.5.0] - 2026-09-29

Editor-integrated agent.

### Added

- efrit-api-stream: streaming over curl; token-by-token rendering, real cancel, partial answer kept on timeout
- efrit-api-auth-scheme for bearer-token LLM proxies; efrit-api-request-transforms and efrit-api-extra-body
- efrit-permissions: consent before mutating tool calls, with a diff preview and edit-before-approve in the prompt
- efrit-events: an event bus the agent buffer subscribes to; idle timer; live token usage in the header line
- efrit-context-sources: editor context (buffer, point, region, project) prepended to REPL turns; editor_state tool
- efrit-file-io: buffer-aware, verified file edits
- efrit-models: model discovery and selection; gateway model errors recognised
- efrit-doctor: checks every configuration layer and offers fixes
- efrit-agent-svg-header: graphical header for the agent buffer
- efrit-system-prompt-functions; dead task classifier dropped
- Tramp: sandbox and tool processes are remote-aware
- Generated autoloads cover lisp/ subdirectories; make test runs ERT
- Agent buffer scrolls only windows that were following the output
- Smaller ports: transient menu, template expander, Lisp balance check, tail truncation, warn-once, hardened persistence
- efrit-sandbox: scope grants per project (read, write, shell, net, elisp, buffer), JSON store, every tool checked, eval_sexp wrapped with static inspection and dynamic enforcement; live buffers visiting out-of-project files gated
- efrit-sandbox-ui: transient prompt with the form shown, grant list, ? toggles inline details, y yanks, b opens a buffer; a denial continues the turn as a failed tool result
- efrit-review: a second model reviews mutating tool calls before they run; every turn shows its review status; control-only turns emit no review note; network calls reviewed
- efrit-instructions: AGENTS.md / CLAUDE.md loaded in layers
- efrit-limits: circuit breaker per turn with a raise prompt; limits menu
- efrit-reload: self-updating reload that refreshes keymaps, reverts unmodified buffers visiting reloaded files, adopts changed defcustom defaults the user never set
- Agent buffer: comint-style input, user-turn block, answers as prose, one-line tool rows chopped at the window width, menus for choices and limits, review rows, report buffers on demand, SVG activity spinner; the window is dedicated and closes on quit
- emacs_apropos tool and a prompt that teaches the model Emacs first
- Permissions: editor across projects, per-command shell grants, project policy file; read requests ask for the enclosing git tree once and absorb narrower grants
- Zero byte-compile warnings, gated in make
- efrit-package-review: wraps package-review (Emacs 31); the model reads sources, diff and changelog before "Install?", with a rendered report; batch review of installed packages
- efrit-testdrive: guided live test drive of the whole system
- efrit-tool-registry: packages register tools and submit prompts
- efrit-settings: per-project settings file
- efrit-log-mode with a debug toggle; API requests and responses, bus events, sandbox decisions and raw reviewer answers logged
- efrit-permissions-ui split out; sandbox prompt N/q
- API: astral characters escaped as UTF-16 surrogate pairs; JSON escapes never case-converted; synchronous requests keep Emacs alive; a turn whose request cannot be built fails instead of hanging
- Reload drops features whose file was removed
- Agent buffer subscribes to the bus; efrit-loop knows no interface
- efrit-gnus: analyse Gnus articles in isolated batch turns with a stitched closing summary; generic expander for articles with links
- efrit-documents: a source protocol with doc_* tools; Google Drive, Google Calendar, Confluence and Jira sources; efrit-auth over auth-source and OAuth2
- efrit-prompts and a prompt editor: scoped task prompts, review before send
- efrit-markdown: renderer for the agent buffer (images, tables, code blocks)
- efrit-agent-mentions: @file completion with #symbol and #L ranges, slash commands, drag and drop of files and images
- efrit-agent-menu: the transient menu for the agent buffer
- efrit-transcript: the turn is appended to a transcript file as it goes
- API watchdog for asynchronous requests; timeouts tuned
- Agent buffer: queue and steer while a turn runs, invisible folds with isearch support, undo hygiene, quote region into prompt, narrow to the last N turns, list editing in the input
- efrit-vcs: all version-control work through VC and Magit, never a shell git; efrit-magit hunk actions with provenance; efrit-commit builds commit messages from the staged diff
- Multi-session: rendering routed by session id, per-session project root, per-turn state keyed by session; efrit-agent-instances with *efrit[project]* buffers, side-window slots, rename, dashboard
- Navigation tools: xref_references, xref_apropos, imenu_symbols, treesit_info, show_location, get_last_error; get_diagnostics over the project
- efrit-brief: question-only briefs drive a read-only turn; efrit-ask side requests; efrit-rewrite with an editable-region protocol; efrit-scope task commands; regenerate the last turn
- efrit-commands: send-DWIM, investigate-exception, checkpoint steer, :shell commands, blame and log prompts, refactor catalog
- efrit-diagnostics-baseline: new diagnostics appended to edit results; fix-errors-in-scope
- efrit-edit-history context source; efrit-inline-diff hunk overlays; efrit-text-window; efrit-throttle; efrit-notify; efrit-presets; efrit-next-steps buttons; efrit-elisp-fix balancer
- ediff review from the diff preview; context indicator in the input header; pins

## [0.4.1] - 2025-11-30

### Added
- **efrit-chat improvements**: Batch mode support and error classification
- **Transparency features**: Tool visibility indicators and incremental response display for streaming content
- **Input handling**: Display of thinking/reasoning to users when available
- **Buffer tools**: New buffer creation and editing capabilities in efrit-chat
- **Session features**: History navigation (M-p/M-n) and context-aware input completion in efrit-agent
- **Error recovery**: Action buttons in efrit-agent for failed tool execution
- **Display enhancements**: Inline diff display for tool results and thinking indicator display

### Changed
- **Chat refactoring**: Reorganized efrit-chat.el into three focused modules
  - `efrit-chat-api.el`: API communication
  - `efrit-chat-buffer.el`: Buffer management
  - `efrit-chat-persistence.el`: Session persistence and history
- **UI refactoring**: Split efrit-agent into 5 logical modules for better maintainability
  - `efrit-agent-core.el`: Core session management
  - `efrit-agent-render.el`: Rendering logic
  - `efrit-agent-integration.el`: Executor integration
  - `efrit-agent-tools.el`: Tool-specific display
  - `efrit-agent-input.el`: Input handling
- **Tool handlers**: Extracted tool-specific logic from efrit-do.el into `efrit-do-handlers.el`
- **Model version**: Fixed model version mismatch issues in efrit-chat

### Fixed
- Fixed efrit-chat model version configuration
- Fixed efrit-agent mode initialization logic
- Corrected Makefile dependency paths for reorganized modules
- Corrected link to contributor guidelines in README
- Improved error handling and classification in chat mode
- Fixed batch mode support for concurrent requests

### Removed
- Removed debug test files and stale documentation references

## [0.4.0] - 2025-11-28

### Added
- **Public release of 0.4.0**: First stable version with modernized architecture
- **Comprehensive documentation**: Consolidated from 27 files to 10
- **Test coverage reporting**: Added coverage metrics to test runner
- **Development tooling**: Improved with CLAUDE.md agent instructions
- **Session persistence**: Full session transcript persistence and resume capability
- **Autonomous startup**: Development mode for daemon startup and testing

### Changed
- **Async architecture refactoring**: Simplified and reorganized core modules
  - Moved executor and tools to core/ directory
  - Consolidated session-related modules (6 modules → 1 focused efrit-session.el)
  - Reorganized interfaces into interfaces/ directory
  - Merged UI modules into support/efrit-ui.el
- **Major version bump**: Incremented to 0.4.0 to reflect significant modernization
- **Testing**: Expanded automated test specs for Tiers 1-6
- **MCP integration**: Enabled ESM tests and improved security

### Fixed
- Fixed unicode escape bug causing API failures
- Fixed session message syncing for transcript persistence
- Fixed circuit breaker being too restrictive for multi-step coding tasks
- Added error loop detection to circuit breaker
- Fixed multibyte text in HTTP request errors

## [0.3.1] - 2025-11-26

### Added
- **Multimodal support**: Added read_image tool for image analysis
- **Image handling**: Proper base64 encoding and Anthropic Claude API integration
- **Resource limits**: Budget management system (efrit-budget.el)

### Fixed
- Fixed void function error requiring efrit-tool-utils at load time
- Improved read_image tool prompting to prevent find-file misuse
- Fixed sandbox bypass for read-only operations

## [0.3.0] - 2025-11-24

### Added
- **First working e2e multi-turn chat**: Complete request/response cycle with proper tool handling
- **Tool protocol fixes**: Proper tool_use_id capture and tool result submission
- **MCP server foundation**: Started TypeScript/Node MCP server implementation
- **Todo write system**: Implemented todo_write tool for session note-taking

### Changed
- **Tool protocol**: Completely rewrote tool result submission format
- **Circuit breaker**: Added better error recovery and action buttons

### Fixed
- Fixed tool use protocol to properly submit tool results back to Claude
- Fixed multibyte text in HTTP request errors
- Fixed streamlined mode tool_result format

## [0.2.0] and Earlier

Earlier versions focused on architecture modernization, refactoring, and laying groundwork for the public release.

---

## Legend

- **Added**: New features
- **Changed**: Changes in existing functionality
- **Fixed**: Bug fixes
- **Removed**: Removed functionality
- **Deprecated**: Deprecated functionality (will be removed in a future version)
