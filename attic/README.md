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
| `efrit-agent-legacy-renderer.el` | 2026-12-14 | full-buffer renderer cut out of `efrit-agent.el` | `lisp/interfaces/efrit-agent-render.el` |
| `efrit-executor-url-response.el` | 2026-12-14 | `url-retrieve` callback cut out of `efrit-executor.el` | `lisp/core/efrit-api.el` |

Tests for parked code are under `attic/test/`.

## Running a parked test by hand

Each test file under `attic/test/` puts `attic/` and the `lisp/`
subdirectories on `load-path` itself, so one `-l` is enough:

    emacs -Q --batch -l attic/test/test-efrit-diff.el -f ert-run-tests-batch-and-exit

`attic/test/test-api-dashboard-integration.sh` makes paid API calls and
requires a feature that no file provides; it is kept as a record only.

## Bringing a file back

Move it into the `lisp/` subdirectory it came from, move its test into
`test/`, delete the "Parked" paragraph from its header, and remove its
feature from `test-followup-K--parked-features` in
`test/test-followup-K.el`.
