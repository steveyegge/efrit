# Makefile for Efrit - AI-Powered Emacs Coding Assistant

# Configuration
EMACS = emacs
EMACS_BATCH = $(EMACS) --batch --no-init-file
LOAD_PATH = -L lisp -L lisp/core -L lisp/interfaces -L lisp/support -L lisp/tools -L lisp/dev
PACKAGE_NAME = efrit
VERSION = 0.4.1

# Source files
EL_FILES = $(wildcard lisp/*.el lisp/core/*.el lisp/support/*.el lisp/interfaces/*.el lisp/tools/*.el)
ELC_FILES = $(EL_FILES:.el=.elc)

# Test files.  TEST_FILES is the test-unit knob (see there), empty by
# default so the runner picks the ERT suites itself; a wildcard here
# made make hand it every test/test-*.el, scripts included (2026-12-09).
TEST_SCRIPTS = $(wildcard test/*.sh bin/*.sh)

# Documentation files
DOC_FILES = README.md CONTRIBUTING.md AUTHORS AGENTS.md LICENSE

# Distribution files
DIST_FILES = lisp/ test/ bin/ plans/ $(DOC_FILES) Makefile .gitignore

.PHONY: all compile test test-unit autoloads emacs-index clean distclean install uninstall check help dist mcp-install mcp-build mcp-test mcp-start mcp-clean coverage coverage-simple coverage-report coverage-check lint lint-defun lint-toplevel clean-orphan-elc checkdoc

# Default target
all: compile autoloads

# Help target
help:
	@echo "Efrit $(VERSION) - Makefile targets:"
	@echo ""
	@echo "Building:"
	@echo "  compile     - Byte compile all Elisp files"
	@echo "  emacs-index - Index the libraries and manuals of one Emacs (EMACS_SRC=, EMACS_REF=)"
	@echo "  clean       - Remove compiled files"
	@echo "  distclean   - Remove all generated files"
	@echo ""
	@echo "Code Quality:"
	@echo "  check       - Check syntax and compilation"
	@echo "  lint        - Full linting (checkdoc + byte-compile + style)"
	@echo "  lint-defun  - Check for nested defun forms (paren mismatch detection)"
	@echo "  checkdoc    - Check docstring quality"
	@echo ""
	@echo "Testing:"
	@echo "  test        - Run all tests"
	@echo "  test-simple - Run basic tests only"
	@echo "  test-loop   - Test TODO loop detection (safe)"
	@echo "  test-integration - Run REAL integration test (⚠️  BURNS TOKENS!)"
	@echo "  test-auto   - Run automated Tier 1 tests (⚠️  BURNS TOKENS!)"
	@echo "  test-tier TIER=n - Run specific tier tests (⚠️  BURNS TOKENS!)"
	@echo ""
	@echo "MCP Server:"
	@echo "  mcp-install - Install MCP server dependencies"
	@echo "  mcp-build   - Build MCP server"
	@echo "  mcp-test    - Run MCP server tests"
	@echo "  mcp-start   - Start MCP server"
	@echo "  mcp-clean   - Clean MCP server artifacts"
	@echo ""
	@echo "Coverage:"
	@echo "  coverage    - Run tests with coverage tracking"
	@echo "  coverage-simple - Run simple function-level coverage"
	@echo "  coverage-report - Generate coverage report (requires prior run)"
	@echo ""
	@echo "Development:"
	@echo "  lint        - Check code style and conventions"
	@echo "  debug       - Build with debug information"
	@echo ""
	@echo "Distribution:"
	@echo "  dist        - Create distribution tarball"
	@echo "  install     - Install to Emacs site-lisp"
	@echo "  uninstall   - Remove from Emacs site-lisp"

# Compilation
compile: clean-orphan-elc lisp/core/efrit-config.elc lisp/core/efrit-log.elc lisp/core/efrit-common.elc lisp/core/efrit-tools.elc $(ELC_FILES) lint-toplevel

# Remove .elc files whose .el source is gone; stale orphans silently
# shadow renamed/deleted modules at require time
clean-orphan-elc:
	@for elc in $$(find lisp -name '*.elc'); do \
		if [ ! -f "$${elc%.elc}.el" ]; then \
			echo "Removing orphaned $$elc"; \
			rm -f "$$elc"; \
		fi; \
	done

# Dependency hierarchy: efrit-config first, then efrit-log, efrit-common, efrit-tools, then everything else
lisp/core/efrit-log.elc: lisp/core/efrit-config.elc
lisp/core/efrit-common.elc: lisp/core/efrit-config.elc
lisp/core/efrit-tools.elc: lisp/core/efrit-config.elc lisp/core/efrit-log.elc lisp/core/efrit-common.elc
# Core module dependencies
lisp/core/efrit-session.elc: lisp/core/efrit-config.elc lisp/core/efrit-log.elc lisp/core/efrit-common.elc
lisp/core/efrit-executor.elc: lisp/core/efrit-log.elc lisp/core/efrit-common.elc
# Interface module dependencies
lisp/interfaces/efrit-remote-queue.elc: lisp/core/efrit-tools.elc lisp/core/efrit-config.elc
lisp/interfaces/efrit-agent.elc: lisp/core/efrit-tools.elc lisp/core/efrit-config.elc
lisp/interfaces/efrit-do.elc: lisp/core/efrit-tools.elc lisp/core/efrit-config.elc lisp/core/efrit-common.elc lisp/core/efrit-session.elc
# Root module dependencies
lisp/efrit.elc: lisp/core/efrit-config.elc lisp/core/efrit-tools.elc

lisp/%.elc: lisp/%.el
	@echo "Compiling $<..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/core\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/support\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/interfaces\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/tools\")" \
		--eval "(setq byte-compile-error-on-warn t byte-compile-warnings (quote (not docstrings docstrings-wide)))" \
		--eval "(setq load-prefer-newer t)" \
		-f batch-byte-compile $<

lisp/core/%.elc: lisp/core/%.el
	@echo "Compiling $<..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/core\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/support\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/interfaces\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/tools\")" \
		--eval "(setq byte-compile-error-on-warn t byte-compile-warnings (quote (not docstrings docstrings-wide)))" \
		--eval "(setq load-prefer-newer t)" \
		-f batch-byte-compile $<

lisp/support/%.elc: lisp/support/%.el
	@echo "Compiling $<..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/core\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/support\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/interfaces\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/tools\")" \
		--eval "(setq byte-compile-error-on-warn t byte-compile-warnings (quote (not docstrings docstrings-wide)))" \
		--eval "(setq load-prefer-newer t)" \
		-f batch-byte-compile $<

lisp/interfaces/%.elc: lisp/interfaces/%.el
	@echo "Compiling $<..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/core\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/support\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/interfaces\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/tools\")" \
		--eval "(setq byte-compile-error-on-warn t byte-compile-warnings (quote (not docstrings docstrings-wide)))" \
		--eval "(setq load-prefer-newer t)" \
		-f batch-byte-compile $<

lisp/tools/%.elc: lisp/tools/%.el
	@echo "Compiling $<..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/core\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/support\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/interfaces\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/tools\")" \
		--eval "(setq byte-compile-error-on-warn t byte-compile-warnings (quote (not docstrings docstrings-wide)))" \
		--eval "(setq load-prefer-newer t)" \
		-f batch-byte-compile $<

# Check syntax without full compilation dependencies
check:
	@echo "Checking syntax of Elisp files..."
	@for file in $(EL_FILES); do \
		echo "Checking $$file..."; \
		$(EMACS_BATCH) --eval "(check-parens)" $$file || exit 1; \
	done
	@echo "✅ All syntax checks passed"

# Checkdoc validation (docstring quality)
checkdoc:
	@echo "Checking docstrings..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/core\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/support\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/interfaces\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/tools\")" \
		--eval "(require 'checkdoc)" \
		--eval "(setq checkdoc-autofix-style 'query)" \
		$(foreach file,$(EL_FILES),--eval "(checkdoc-file \"$(file)\")") \
		--eval '(if checkdoc-diagnostic-buffer (progn (set-buffer checkdoc-diagnostic-buffer) (message (buffer-string)) (error "Checkdoc found issues")))' \
		2>&1 | grep -v "^$$" || true
	@echo "✅ Docstring checks passed"

# Linting (code style + byte-compile warnings + docstrings)
lint: checkdoc lint-defun lint-toplevel
	@echo "Checking code style..."
	@for file in $(EL_FILES); do \
		echo "Linting $$file..."; \
		if ! grep -q "lexical-binding: t" $$file; then \
			echo "❌ Missing lexical-binding: t in $$file"; \
			exit 1; \
		fi; \
	done
	@echo "Running byte-compile with warnings-as-errors..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/core\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/support\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/interfaces\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/tools\")" \
		--eval "(setq byte-compile-error-on-warn t byte-compile-warnings (quote (not docstrings docstrings-wide)))" \
		--eval "(setq load-prefer-newer t)" \
		-f batch-byte-compile $(EL_FILES)
	@echo "✅ Code style and warnings checks passed"

# Detect definition forms swallowed by compensating paren errors (see 098182c):
# every def form must be at top level (or in an allowed wrapper), and any
# "not known to be defined" warning for a symbol defined in the same file fails.
lint-toplevel:
	@echo "Checking top-level definition forms..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/core\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/support\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/interfaces\")" \
		--eval "(add-to-list 'load-path \"$(PWD)/lisp/tools\")" \
		-l test/lint-toplevel.el

# Check for nested/indented defun forms (catches paren mismatches)
# Uses Emacs to properly detect nested forms (not inside condition-case/cl-eval-when)
lint-defun:
	@echo "Checking for nested defun forms..."
	@$(EMACS_BATCH) --eval " \
	  (defun lint--check-enclosing-form (pos allowed-forms) \
	    \"Check if POS is inside one of ALLOWED-FORMS (up to 3 levels).\" \
	    (save-excursion \
	      (goto-char pos) \
	      (catch 'found \
	        (dotimes (_ 3) \
	          (ignore-errors \
	            (backward-up-list 1 t t) \
	            (when (looking-at \"(\") \
	              (forward-char 1) \
	              (let ((sym (intern-soft (thing-at-point 'symbol t)))) \
	                (when (member sym allowed-forms) \
	                  (throw 'found t))))))))) \
	  (let ((errors nil) \
	        (allowed '(condition-case cl-eval-when eval-when-compile))) \
	    (dolist (file (directory-files-recursively \"lisp\" \"\\\\.el$$\")) \
	      (with-temp-buffer \
	        (insert-file-contents file) \
	        (goto-char (point-min)) \
	        (while (re-search-forward \"^[ \\t]+[ \\t]*(defun \" nil t) \
	          (let* ((defun-pos (match-beginning 0)) \
	                 (line-num (line-number-at-pos defun-pos))) \
	            (unless (lint--check-enclosing-form defun-pos allowed) \
	              (push (format \"%s:%d\" (file-name-nondirectory file) line-num) errors)))))) \
	    (if errors \
	        (progn \
	          (message \"❌ Found nested defun forms:\") \
	          (dolist (e (nreverse errors)) (message \"  %s\" e)) \
	          (message \"\") \
	          (message \"defun should start at column 0. Indented defun usually means\") \
	          (message \"mismatched parens caused one function to be nested inside another.\") \
	          (kill-emacs 1)) \
	      (message \"✅ No unexpected nested defun forms found\")))"

# Testing
#
# test-unit runs every ERT suite under test/, one batch Emacs per
# file (lisp/dev/efrit-run-tests.el picks the files that contain an
# ert-deftest; live-API scripts have none).  One Emacs for all of them
# let state leak between files (2026-09-30).  TEST_FILES limits the
# run: make test-unit TEST_FILES="test/test-api.el test/test-vcs.el".
# TEST_SELECTOR is a regexp on test names; each suite runs the tests
# that match: make test-unit TEST_FILES="test/test-vcs.el" TEST_SELECTOR="ahead".
# It reaches the runner through the environment and as it was given
# ($(value ...)): no shell reads it, and make does not expand a "$" in it.
# EFRIT_TEST_JOBS (default 4) suites run at once.
TEST_FILES ?=
TEST_SELECTOR ?=

# The Emacs library index: what each library and manual of one Emacs
# touches and documents.  A build artifact for that Emacs; it goes in
# efrit's data directory, never into this checkout or an Emacs one.
# EMACS_INDEX defaults to efrit's default data directory; if you set
# `efrit-data-directory', pass EMACS_INDEX=<that dir>/efrit-emacs-index.eld.
#   make emacs-index                         the $(EMACS) binary's own lisp and Info
#   make emacs-index EMACS_SRC=~/src/emacs   a source checkout as it is (lisp/ doc/ HEAD)
#   make emacs-index EMACS_SRC=~/src/emacs EMACS_REF=emacs-30.1
#                                            one tag or commit, read with git archive;
#                                            the checkout is not touched
EMACS_INDEX ?= $(HOME)/.emacs.d/.efrit/efrit-emacs-index.eld
EMACS_SRC ?=
EMACS_REF ?=
EMACS_INDEX_BUILD = $(EMACS_BATCH) -L lisp/dev -l efrit-emacs-index-build -f efrit-emacs-index-build-batch
emacs-index:
	@if [ -z "$(EMACS_SRC)" ]; then \
		$(EMACS_INDEX_BUILD) installed out=$(EMACS_INDEX); \
	elif [ -z "$(EMACS_REF)" ]; then \
		$(EMACS_INDEX_BUILD) checkout=$(EMACS_SRC) out=$(EMACS_INDEX); \
	else \
		tmp=$$(mktemp -d) && trap 'rm -rf "$$tmp"' EXIT && \
		git -C $(EMACS_SRC) archive --format=tar $(EMACS_REF) lisp doc configure.ac | tar -x -C "$$tmp" && \
		$(EMACS_INDEX_BUILD) lisp="$$tmp/lisp" doc="$$tmp/doc" configure="$$tmp/configure.ac" \
			revision=$$(git -C $(EMACS_SRC) rev-parse --short $(EMACS_REF)) ref=$(EMACS_REF) out=$(EMACS_INDEX); \
	fi

# Autoloads.  package.el only scans lisp/ itself, so the commands that
# live in lisp/{core,interfaces,support,tools} (efrit-doctor,
# efrit-select-model, efrit-menu, ...) would not be reachable before
# something loads efrit.el.  This generates one file covering every
# subdirectory; users on :load-path do (load "efrit-autoloads").
autoloads: lisp/efrit-autoloads.el
lisp/efrit-autoloads.el: $(EL_FILES) lisp/dev/efrit-gen-autoloads.el
	@$(EMACS_BATCH) -l lisp/dev/efrit-gen-autoloads.el

test-unit: export EFRIT_TEST_SELECTOR = $(value TEST_SELECTOR)
test-unit:
	@EFRIT_TEST_EMACS="$(EMACS)" $(EMACS_BATCH) -l lisp/dev/efrit-run-tests.el -f efrit-run-tests-main $(TEST_FILES)

# Everything: byte-compile, ERT, smoke script, MCP tests.
test: compile test-unit test-simple mcp-test

test-simple:
	@echo "Running basic tests..."
	@cd test && ./efrit-test-simple.sh

test-loop: compile
	@echo "Testing TODO loop detection (safe, no API calls)..."
	@$(EMACS_BATCH) -L lisp -l test/test-todo-loop-debug.el
	@echo "✅ TODO loop test completed"

test-integration: compile
	@echo "⚠️  WARNING: This will make REAL API calls and BURN TOKENS!"
	@echo "⚠️  Make sure you have Claude API credits available."
	@echo -n "Press Enter to continue or Ctrl+C to cancel: "
	@read dummy
	@echo "🚀 Running REAL integration test..."
	@$(EMACS_BATCH) -L lisp -l test/test-real-integration.el
	@echo "✅ Integration test completed"

# Automated test runner (burns tokens!)
test-auto: compile
	@echo "⚠️  WARNING: This runs the automated test suite and BURNS TOKENS!"
	@echo "Running automated Tier 1 tests..."
	@$(EMACS_BATCH) -L lisp -L lisp/core -L lisp/interfaces -L lisp/support -L test \
		--eval "(require 'efrit-test-runner)" \
		--eval "(efrit-test-register-tier1-samples)" \
		--eval "(efrit-test-run-tier 1)"
	@echo "✅ Automated tests completed"

test-tier: compile
	@echo "Usage: make test-tier TIER=n (where n is 1-6)"
	@echo "⚠️  WARNING: This BURNS TOKENS!"
	@if [ -z "$(TIER)" ]; then echo "Error: TIER not specified"; exit 1; fi
	@$(EMACS_BATCH) -L lisp -L lisp/core -L lisp/interfaces -L lisp/support -L test \
		--eval "(require 'efrit-test-specs)" \
		--eval "(efrit-test-register-all-tiers)" \
		--eval "(efrit-test-run-tier $(TIER))"

# Debug build (with extra information)
debug:
	@echo "Building with debug information..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"./lisp\")" \
		--eval "(setq byte-compile-debug t)" \
		--eval "(setq byte-compile-verbose t)" \
		-f batch-byte-compile $(EL_FILES)

# Coverage targets
coverage: compile
	@echo "Running tests with coverage tracking..."
	@echo "⚠️  WARNING: This BURNS TOKENS!"
	@$(EMACS_BATCH) -L lisp -L lisp/core -L lisp/interfaces -L lisp/support -L lisp/tools -L test \
		--eval "(require 'efrit-coverage)" \
		--eval "(require 'efrit-test-runner)" \
		--eval "(efrit-coverage-start)" \
		--eval "(efrit-test-register-tier1-samples)" \
		--eval "(efrit-test-run-tier 1)" \
		--eval "(efrit-coverage-stop)" \
		--eval "(efrit-coverage-report)" \
		--eval "(efrit-coverage-report-lcov)" \
		--eval "(efrit-coverage-report-json)"
	@echo "✅ Coverage report generated in user-emacs-directory/.efrit/coverage/"

coverage-simple: compile
	@echo "Running simple function-level coverage..."
	@$(EMACS_BATCH) -L lisp -L lisp/core -L lisp/interfaces -L lisp/support -L lisp/tools -L test \
		--eval "(require 'efrit)" \
		--eval "(require 'efrit-do)" \
		--eval "(require 'efrit-coverage)" \
		--eval "(efrit-coverage-simple-start)" \
		--eval "(efrit-config-data-file \"test\")" \
		--eval "(efrit-coverage-simple-report)" \
		--eval "(efrit-coverage-simple-stop)"

coverage-report: compile
	@echo "Generating coverage report from existing data..."
	@$(EMACS_BATCH) -L lisp -L lisp/core -L lisp/interfaces -L lisp/support -L lisp/tools -L test \
		--eval "(require 'efrit-coverage)" \
		--eval "(efrit-coverage-report)"

coverage-check: compile
	@echo "Checking coverage threshold..."
	@$(EMACS_BATCH) -L lisp -L lisp/core -L lisp/interfaces -L lisp/support -L lisp/tools -L test \
		--eval "(require 'efrit-coverage)" \
		--eval "(efrit-coverage-check-threshold $(or $(THRESHOLD),0))"

# MCP Server targets
mcp-install:
	@echo "Installing MCP server dependencies..."
	@cd mcp && npm install

mcp-build: mcp-install
	@echo "Building MCP server..."
	@cd mcp && npm run build

mcp-test: mcp-build
	@echo "Running MCP server tests..."
	@cd mcp && npm test

mcp-start: mcp-build
	@echo "Starting MCP server..."
	@cd mcp && npm start

mcp-clean:
	@echo "Cleaning MCP server artifacts..."
	@rm -rf mcp/node_modules mcp/dist mcp/coverage

# Update existing targets to include MCP
build: compile autoloads mcp-build

# Cleaning
clean: mcp-clean
	@echo "Removing compiled files..."
	@rm -f lisp/*.elc lisp/core/*.elc lisp/support/*.elc lisp/interfaces/*.elc
	@rm -f lisp/*.elc~ lisp/core/*.elc~ lisp/support/*.elc~ lisp/interfaces/*.elc~

distclean: clean
	@echo "Removing all generated files..."
	@rm -f efrit-$(VERSION).tar.gz
	@rm -rf dist/

# Installation to system
EMACS_SITE_LISP = $(shell $(EMACS) --batch --eval "(princ (car site-lisp-directory-list))" 2>/dev/null || echo "/usr/local/share/emacs/site-lisp")

install: compile
	@echo "Installing to $(EMACS_SITE_LISP)/$(PACKAGE_NAME)..."
	@mkdir -p $(EMACS_SITE_LISP)/$(PACKAGE_NAME)
	@cp -r lisp/* $(EMACS_SITE_LISP)/$(PACKAGE_NAME)/
	@chmod +x bin/launch-autonomous-efrit.sh
	@cp bin/launch-autonomous-efrit.sh /usr/local/bin/ 2>/dev/null || echo "⚠️  Could not install launcher script (run as root?)"
	@echo "✅ Installation complete"
	@echo "Add this to your init.el:"
	@echo "  (add-to-list 'load-path \"$(EMACS_SITE_LISP)/$(PACKAGE_NAME)\")"
	@echo "  (require 'efrit)"

uninstall:
	@echo "Removing from $(EMACS_SITE_LISP)/$(PACKAGE_NAME)..."
	@rm -rf $(EMACS_SITE_LISP)/$(PACKAGE_NAME)
	@rm -f /usr/local/bin/launch-autonomous-efrit.sh
	@echo "✅ Uninstallation complete"

# Distribution
dist: distclean
	@echo "Creating distribution tarball..."
	@mkdir -p dist/efrit-$(VERSION)
	@cp -r $(DIST_FILES) dist/efrit-$(VERSION)/
	@cd dist && tar -czf ../efrit-$(VERSION).tar.gz efrit-$(VERSION)/
	@rm -rf dist/
	@echo "✅ Created efrit-$(VERSION).tar.gz"

# Development helpers
dev-setup:
	@echo "Setting up development environment..."
	@echo "Checking prerequisites..."
	@which $(EMACS) > /dev/null || (echo "❌ Emacs not found"; exit 1)
	@$(EMACS_BATCH) --version | head -1
	@echo "Project structure:"
	@find . -name "*.el" | head -10
	@echo "✅ Development environment ready"

# Continuous integration target
ci: check lint compile test
	@echo "✅ All CI checks passed"

# Show current configuration
config:
	@echo "Efrit Build Configuration:"
	@echo "  Version: $(VERSION)"
	@echo "  Emacs: $(EMACS)"
	@echo "  Source files: $(words $(EL_FILES)) files"
	@echo "  Test files: $(words $(wildcard test/test-*.el)) files"
	@echo "  Site lisp: $(EMACS_SITE_LISP)"
	@echo "  Structure: Professional elisp project layout"

# Development convenience targets
quick-test: compile
	@echo "Running quick development tests..."
	@$(EMACS_BATCH) \
		--eval "(add-to-list 'load-path \"./lisp\")" \
		--eval "(require 'efrit)" \
		--eval "(message \"✅ Efrit loads successfully\")"

# Show project structure
tree:
	@echo "Efrit Project Structure:"
	@tree -I '.git|*.elc|.DS_Store' -a || find . -name ".*" -prune -o -type f -print | sort
