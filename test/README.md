# Efrit Test Suite

## ERT suites (no API calls)

Every `test/test-*.el` that contains an `ert-deftest` is an ERT suite.
`lisp/dev/efrit-run-tests.el` runs each suite in its own batch Emacs,
so state cannot leak between files:

```bash
# every suite, EFRIT_TEST_JOBS (default 4) at a time
make test-unit

# a selection
make test-unit TEST_FILES="test/test-api.el test/test-vcs.el"

# the tests whose name matches a regexp
make test-unit TEST_FILES="test/test-vcs.el" TEST_SELECTOR="ahead"

# one suite by hand
emacs -Q --batch -L lisp -L lisp/core -L lisp/support -L lisp/interfaces -L lisp/tools -L lisp/dev -L test \
  -l ert -l test/test-api.el -f ert-run-tests-batch-and-exit
```

Suites use throwaway temporary directories and mock the network;
none reads the user's init file, dotfiles or data directory.

### Shared helpers and fixtures

- **efrit-test-sandbox-helpers.el**, **efrit-test-package-review-helpers.el** - helpers required by several suites (not suites themselves)
- **fixtures/** - fake servers the sync, T3 and ACP suites start (`ws-echo-server.py`, `t3-fake-server.py`, `acp-fake-client.py`)
- **scripts/** - fake `curl` and a fake streaming endpoint for the media, decisions and API-stream suites

### Other checks

- **lint-toplevel.el** - definition forms swallowed by paren errors (`make lint-toplevel`, part of `make compile`)
- **efrit-coverage.el** - coverage over testcover.el (`make coverage`, `make coverage-report`)
- **efrit-test-simple.sh** - load and compile smoke test (`make test-simple`)

## Integration tests (real API calls)

**These make real API calls and consume tokens.** Configure the API key
in `~/.authinfo` or `ANTHROPIC_API_KEY` first and check usage after.

- **efrit-integration-tests.el** with **run-integration-tests.sh** - session flow end to end
- **efrit-test-runner.el** with **efrit-test-specs.el** - declarative specs by tier (`make test-auto` runs tier 1, `make test-tier TIER=n`)

## Parked tests

Tests of parked code live under `attic/test/`, beside the code they
test, outside every load path; the runner never picks them up. Each
file puts `attic/` and the `lisp/` directories on `load-path` itself:

```bash
emacs -Q --batch -l attic/test/test-efrit-diff.el -f ert-run-tests-batch-and-exit
```

See `attic/README.md` for the list and the rules.
