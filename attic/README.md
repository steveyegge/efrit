# attic/ — parked code

Code that nothing under `lisp/` calls, kept instead of deleted. Each
file starts with a dated comment that says why it was parked and what
replaced it. Nothing here is on any load path: the Makefile globs,
the autoload generator, the test runner and `efrit-reload` all read
`lisp/` and `test/` only. `test/test-followup-K.el` fails if a file
under `lisp/` requires a parked feature or if `attic/` turns up on
`load-path` after `(require 'efrit)`.

## Contents

| file | parked | why | replaced by |
|---|---|---|---|
| `efrit-context.el` | 2026-12-14 | EIEIO context builder, no caller | `lisp/core/efrit-session-context.el` |
| `efrit-metrics.el` | 2026-12-14 | EIEIO metrics class, no caller | `lisp/core/efrit-session-metrics.el` |
| `efrit-diff.el` | 2026-12-14 | EIEIO diff class, no caller | `lisp/interfaces/efrit-agent-tools.el`, `lisp/tools/efrit-tool-show-diff-preview.el` |
| `efrit-ui.el`, `efrit-ui-dashboard.el`, `efrit-ui-faces.el`, `efrit-ui-performance.el`, `efrit-ui-todos.el` | 2026-12-14 | second UI stack, reachable only through autoloads | `lisp/interfaces/efrit-agent*.el`, `lisp/core/efrit-progress.el` |
| `efrit-agent-legacy-renderer.el` | 2026-12-14, status line 2026-12-15 | full-buffer renderer cut out of `efrit-agent.el`; its boxed status line followed once its refresh was a scan that found nothing | `lisp/interfaces/efrit-agent-render.el` |
| `efrit-executor-url-response.el` | 2026-12-14 | `url-retrieve` callback cut out of `efrit-executor.el` | `lisp/core/efrit-api.el` |
| `efrit-do-queue-legacy.el` | 2026-12-14 | queue processing hooks cut out of `efrit-do-queue.el`, never called | `efrit-do--on-async-complete` in `lisp/interfaces/efrit-do.el`, `efrit-do-next` |
| `efrit-session-history.el` | 2026-12-14 | efrit-do session browser, reachable only through autoloads, crashed on its first row | `efrit-resume` in `lisp/interfaces/efrit-agent.el`, `efrit-list-sessions` in `lisp/core/efrit-session-transcript.el` |
| `efrit-common-validators.el` | 2026-12-15 | path, filename and key-logging validators cut out of `efrit-common.el`, no caller; prefix match without a trailing slash or `file-truename` | `efrit-sandbox-check` in `lisp/core/efrit-sandbox.el` |
| `efrit-tools-extract.el` | 2026-12-15 | `<elisp>` block extractor cut out of `efrit-tools.el`, no caller; its regexp never matched | `tool_use` blocks through `lisp/interfaces/efrit-do-dispatch.el` |
| `efrit-session-leftovers.el` | 2026-12-15 | `efrit-session-add-work-item` (stored nothing) and two unified-context shapes, no caller | `efrit-session-add-work` in `lisp/core/efrit-session-worklog.el`, the REPL session's messages |
| `efrit-do-init-legacy.el` | 2026-12-15 | efrit-do's load-time context read and kill-emacs save, which doubled both | `efrit-session-ensure` in `lisp/core/efrit-session.el` |

Tests for parked code are under `attic/test/`.  Two files there are
not ERT suites: `test-todo-execution-workflow.el` (parked 2026-12-15,
a script that loaded two files that no longer exist) and
`test-api-dashboard-integration.sh`.

## Running a parked test by hand

Each test file under `attic/test/` puts `attic/` and the `lisp/`
subdirectories on `load-path` itself, so one `-l` is enough:

    emacs -Q --batch -l attic/test/test-efrit-diff.el -f ert-run-tests-batch-and-exit

`attic/test/test-api-dashboard-integration.sh` makes paid API calls and
requires a feature that no file provides; it is kept as a record only.
`attic/test/test-todo-execution-workflow.el` loads files that no longer
exist and is kept as a record only.

## Bringing a file back

Move it into the `lisp/` subdirectory it came from, move its test into
`test/`, delete the "Parked" paragraph from its header, and remove its
feature from `test-followup-K--parked-features` in
`test/test-followup-K.el`.
