;;; efrit-do-handlers.el --- Tool handlers for efrit-do -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Free Software Foundation, Inc.

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; This module contains all tool handler functions for efrit-do.
;; Each handler processes a specific tool call from Claude and returns
;; a formatted result string.
;;
;; Tool handlers follow a standard pattern:
;; 1. Validate input (hash-table, required fields)
;; 2. Extract fields from tool-input
;; 3. Call the underlying tool function
;; 4. Format and return the result
;;
;; The dispatch table in efrit-do.el maps tool names to these handlers.
;;
;; FIELD ACCESS PATTERNS:
;;
;; Two patterns are used for extracting fields from tool-input hash tables:
;;
;; 1. Input Structs (efrit-tool-inputs.el) - for complex tools:
;;    (let* ((input (efrit-foo-input-create tool-input))
;;           (field (efrit-foo-input-get-field input)))
;;      ...)
;;    Use when: Tool has complex validation, type coercion, default values,
;;    or multiple validation rules (e.g., todo_write, glob_files).
;;
;; 2. Extract-fields helper - for simple tools:
;;    (or (efrit-do--validate-hash-table tool-input "tool-name")
;;        (efrit-do--validate-required tool-input "tool-name" "field")
;;        (let* ((args (efrit-do--extract-fields tool-input '("f1" "f2")))
;;               (result (tool-fn args)))
;;          (efrit-do--format-tool-result result "Label")))
;;    Use when: Tool just needs to extract values and pass them through
;;    (e.g., web_search, vcs_diff, read_file).
;;
;; Choose the simpler pattern when possible; use structs for validation.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'efrit-tools)
(require 'efrit-tool-inputs)
(require 'efrit-session)
(require 'efrit-repl-session)
(require 'efrit-progress)
(require 'efrit-common)
(require 'efrit-todo)
(require 'efrit-sandbox)
(require 'efrit-events)
(require 'efrit-result-struct)   ; efrit-tool-result-attach-block

;; Forward declarations
(declare-function efrit-tool-emacs-apropos "efrit-tool-emacs-apropos")
(declare-function efrit-tool-confirm-action "efrit-tool-confirm-action")
(declare-function efrit-tool-checkpoint "efrit-tool-checkpoint")
(declare-function efrit-tool-restore-checkpoint "efrit-tool-checkpoint")
(declare-function efrit-tool-list-checkpoints "efrit-tool-checkpoint")
(declare-function efrit-tool-delete-checkpoint "efrit-tool-checkpoint")
(declare-function efrit-tool-show-diff-preview "efrit-tool-show-diff-preview")
(declare-function efrit-tool-web-search "efrit-tool-web-search")
(declare-function efrit-tool-fetch-url "efrit-tool-fetch-url")
(declare-function efrit-tool-project-files "efrit-tool-project-files")
(declare-function efrit-tool-search-content "efrit-tool-search-content")
(declare-function efrit-tool-read-file "efrit-tool-read-file")
(declare-function efrit-tool-read-files "efrit-tool-outline")
(declare-function efrit-tool-project-outline "efrit-tool-outline")
(declare-function efrit-tool-load-project-file "efrit-tool-lisp-dev")
(declare-function efrit-tool-run-ert "efrit-tool-lisp-dev")
(declare-function efrit-tool-reproduce-command "efrit-tool-lisp-dev")
(declare-function efrit-tool-symbol-info "efrit-tool-introspect")
(declare-function efrit-tool-library-contract "efrit-tool-contract")
(declare-function efrit-tool-library-profile "efrit-tool-contract")
(declare-function efrit-tool-info-lookup "efrit-tool-contract")
(declare-function efrit-tool-probe-command "efrit-tool-lisp-dev")
(declare-function efrit-tool-show-ui-element "efrit-agent-screenshot")
(declare-function efrit-tool-live-state "efrit-tool-introspect")
(declare-function efrit-tool-key-bindings "efrit-tool-introspect")
(declare-function efrit-tool-mode-line-report "efrit-tool-introspect")
(declare-function efrit-tool-buffer-scan "efrit-tool-introspect")
(declare-function efrit-tool-buffer-list "efrit-tool-introspect")
(declare-function efrit-tool-undo-edit "efrit-tool-undo-edit")
(declare-function efrit-tool-edit-file "efrit-tool-edit-file")
(declare-function efrit-tool-create-file "efrit-tool-create-file")
(declare-function efrit-tool-file-info "efrit-tool-file-info")
(declare-function efrit-tool-vcs-status "efrit-tool-vcs-status")
(declare-function efrit-tool-vcs-diff "efrit-tool-vcs-diff")
(declare-function efrit-tool-vcs-log "efrit-tool-vcs-log")
(declare-function efrit-tool-vcs-blame "efrit-tool-vcs-blame")
(declare-function efrit-tool-vcs-stage "efrit-tool-vcs-write")
(declare-function efrit-tool-vcs-unstage "efrit-tool-vcs-write")
(declare-function efrit-tool-vcs-commit "efrit-tool-vcs-write")
(declare-function efrit-tool-vcs-push "efrit-tool-vcs-write")
(declare-function efrit-tool-elisp-docs "efrit-tool-elisp-docs")
(declare-function efrit-tool--get-project-root "efrit-tool-utils")
(declare-function efrit-set-project-root "efrit-tool-utils")
(declare-function efrit-clear-project-root "efrit-tool-utils")
(declare-function efrit-session-active "efrit-session")
(declare-function efrit-session-set-pending-question "efrit-session")
(declare-function efrit-progress-show-message "efrit-progress")
(declare-function efrit-log "efrit-log")
;; Buffer tools (for chat-mode aliases)
(declare-function efrit-tool-create-buffer "efrit-tool-edit-buffer")
(declare-function efrit-tool-edit-buffer "efrit-tool-edit-buffer")
(declare-function efrit-tool-read-buffer "efrit-tool-edit-buffer")
(declare-function efrit-tool-buffer-info "efrit-tool-edit-buffer")
;; Other tools with dynamic require
(declare-function efrit-tool-get-diagnostics "efrit-tool-get-diagnostics")
(declare-function efrit-tool-xref-references "efrit-tool-navigate")
(declare-function efrit-tool-xref-apropos "efrit-tool-navigate")
(declare-function efrit-tool-imenu-symbols "efrit-tool-navigate")
(declare-function efrit-tool-treesit-info "efrit-tool-navigate")
(declare-function efrit-tool-surrounding-context "efrit-tool-navigate")
(declare-function efrit-tool-show-location "efrit-tool-navigate")
(declare-function efrit-tool-get-last-error "efrit-tool-last-error")
(declare-function efrit-tool-read-image "efrit-tool-read-image")
(declare-function efrit-tool-format-file "efrit-tool-format-file")
(declare-function efrit-tool-beads-ready "efrit-tool-beads")
(declare-function efrit-tool-beads-create "efrit-tool-beads")
(declare-function efrit-tool-beads-update "efrit-tool-beads")
(declare-function efrit-tool-beads-close "efrit-tool-beads")
(declare-function efrit-tool-beads-list "efrit-tool-beads")
(declare-function efrit-tool-beads-show "efrit-tool-beads")
(declare-function efrit-context-snapshot "efrit-context-sources")
(declare-function efrit-context-target-buffer "efrit-context-sources")

;; TODO struct accessors, state and the efrit-do--* aliases come from
;; efrit-todo.el (required above).

;;; Customization

(defcustom efrit-do-shell-security-enabled t
  "When non-nil, enforce security restrictions on shell commands.
Recommended to keep enabled for safety."
  :type 'boolean
  :group 'efrit-do)

(defcustom efrit-do-glob-files-max-results 1000
  "Maximum number of files to return from glob_files.
Prevents runaway searches from overwhelming the system."
  :type 'integer
  :group 'efrit-do)

(defcustom efrit-do-shell-output-max 8000
  "Characters of shell_exec output returned to the model; the tail is kept."
  :type 'integer
  :group 'efrit-do)

(defcustom efrit-do-shell-timeout 10
  "Seconds to allow a shell_exec or run_program command before it is killed.
run_program may ask for more, up to `efrit-do-run-program-max-timeout'."
  :type 'integer
  :group 'efrit-do)

(defcustom efrit-do-run-program-max-timeout 120
  "Longest timeout the model may request for one run_program call, in seconds."
  :type 'integer
  :group 'efrit-do)

;;; Shell command security

(defcustom efrit-do-allowed-shell-commands
  '("ls" "pwd" "date" "whoami" "uname" "df" "ps" "top"
    "cat" "head" "tail" "wc" "grep" "find" "which"
    "echo" "printf" "basename" "dirname" "realpath"
    "git" "make" "emacs" "python" "python3" "pip" "pip3"
    "node" "npm" "npx" "pnpm" "yarn" "bun"
    "cargo" "rustc" "rustup"
    "go" "gofmt"
    "java" "javac" "mvn" "gradle"
    "ruby" "gem" "bundle" "rake"
    "php" "composer"
    "dotnet" "nuget"
    "zig" "cmake" "ninja"
    "docker" "docker-compose"
    "kubectl" "helm"
    "terraform" "ansible"
    "curl" "wget" "jq" "yq"
    "rg" "fd" "ag" "ack" "sed" "awk" "sort" "uniq" "tr" "cut"
    "diff" "patch" "file" "stat" "du" "tree"
    "tar" "gzip" "gunzip" "zip" "unzip"
    "ssh" "scp" "rsync"
    "test" "[")
  "List of shell commands considered safe for AI execution.
Use \"*\" as the sole element to allow ALL commands (disables command whitelist).
Example: (setq efrit-do-allowed-shell-commands \\='(\"*\"))"
  :type '(repeat string)
  :group 'efrit-do)

(defcustom efrit-do-forbidden-shell-patterns
  '("sudo" "su" "passwd"
    "shutdown" "reboot"
    "fdisk" "mkfs" "mount" "umount"
    "\\$(" "`" "\\${")
  "Patterns that are forbidden in shell commands.
Set to nil to disable pattern checking entirely.

By default, only truly dangerous system-level commands are blocked.
Pipes, redirects, and command chaining are allowed for development workflows."
  :type '(repeat string)
  :group 'efrit-do)

;;; Macro for simple tool handlers

(defmacro efrit-define-simple-tool-handler (name tool-name
                                                  &rest args)
  "Define a simple tool handler function NAME for TOOL-NAME.

ARGS is a plist with the following keys:
  :require     - Library to require (symbol)
  :required    - List of required field names (strings)
  :fields      - Field specs for `efrit-do--extract-fields'
  :fn          - The underlying tool function to call (symbol)
  :label       - Label for formatting the result (string)
  :custom-validation - Optional form that returns error string or nil

This macro expands to a defun that:
1. Requires the library if specified
2. Validates tool-input is a hash table
3. Validates required fields exist
4. Runs custom validation if specified
5. Extracts fields and calls the tool function
6. Formats and returns the result

Example:
  (efrit-define-simple-tool-handler efrit-do--handle-web-search \"web_search\"
    :require efrit-tool-web-search
    :required (\"query\")
    :fields (\"query\" \"site\" \"max_results\" \"type\")
    :fn efrit-tool-web-search
    :label \"Web Search Result\")"
  (declare (indent 2))
  (let ((require-lib (plist-get args :require))
        (required-fields (plist-get args :required))
        (field-specs (plist-get args :fields))
        (tool-fn (plist-get args :fn))
        (label (plist-get args :label))
        (custom-validation (plist-get args :custom-validation)))
    `(defun ,name (tool-input)
       ,(format "Handle %s tool.\nAuto-generated by `efrit-define-simple-tool-handler'." tool-name)
       ,@(when require-lib `((require ',require-lib)))
       (or (efrit-do--validate-hash-table tool-input ,tool-name)
           ,@(mapcar (lambda (field)
                       `(efrit-do--validate-required tool-input ,tool-name ,field))
                     required-fields)
           ,@(when custom-validation (list custom-validation))
           (let* ((args (efrit-do--extract-fields tool-input ',field-specs))
                  (result (,tool-fn args)))
             (efrit-do--format-tool-result result ,label))))))

(defmacro efrit-define-optional-input-handler (name tool-name
                                                     &rest args)
  "Define a handler NAME for TOOL-NAME where all input fields are optional.

Similar to `efrit-define-simple-tool-handler' but skips validation.
ARGS is a plist with:
  :require - Library to require (symbol)
  :fields  - Field specs for extraction
  :fn      - The underlying tool function
  :label   - Label for formatting result"
  (declare (indent 2))
  (let ((require-lib (plist-get args :require))
        (field-specs (plist-get args :fields))
        (tool-fn (plist-get args :fn))
        (label (plist-get args :label)))
    `(defun ,name (tool-input)
       ,(format "Handle %s tool.\nAuto-generated by `efrit-define-optional-input-handler'." tool-name)
       ,@(when require-lib `((require ',require-lib)))
       (let* ((args (when (hash-table-p tool-input)
                      (efrit-do--extract-fields tool-input ',field-specs)))
              (result (,tool-fn args)))
         (efrit-do--format-tool-result result ,label)))))

;;; Helper functions

(defun efrit-do--validate-elisp (code-string)
  "Check if CODE-STRING is valid elisp syntax.
Returns (valid-p . error-msg) where valid-p is t/nil and error-msg
describes the syntax error if validation fails."
  (when (and code-string (stringp code-string))
    (condition-case err
        (progn
          ;; Try to read the string as elisp - this catches syntax errors
          (ignore (read-from-string code-string))
          (cons t nil))
      (error
       (cons nil (error-message-string err))))))

(defun efrit-do--validate-shell-command (command)
  "Validate that COMMAND is safe for execution.
Returns (SAFE-P . ERROR-MESSAGE) where SAFE-P is t if safe."
  (cl-block validate-shell
    (if (not efrit-do-shell-security-enabled)
        (cons t nil) ; Security disabled, allow all

      (let ((command-clean (string-trim command)))

        ;; Check for empty command
        (when (string-empty-p command-clean)
          (cl-return-from validate-shell
            (cons nil "Empty shell command not allowed")))

        ;; Extract the main command (first word)
        (let ((main-command (car (split-string command-clean))))

          ;; Check if main command is in allowed list (unless "*" wildcard)
          (unless (or (member "*" efrit-do-allowed-shell-commands)
                      (member main-command efrit-do-allowed-shell-commands))
            (cl-return-from validate-shell
              (cons nil (format "Shell command '%s' not in allowed whitelist" main-command))))

          ;; Check for forbidden patterns (if any)
          (dolist (pattern efrit-do-forbidden-shell-patterns)
            (when (string-match-p pattern command-clean)
              (cl-return-from validate-shell
                (cons nil (format "Shell command contains forbidden pattern: %s" pattern)))))

          ;; Command appears safe
          (cons t nil))))))

(defun efrit-do--validate-hash-table (tool-input tool-name)
  "Validate TOOL-INPUT is a hash-table for TOOL-NAME.
Returns error string if invalid, nil if valid."
  (unless (hash-table-p tool-input)
    (efrit-format-error tool-name "requires a hash table input")))

(defun efrit-do--validate-required (tool-input tool-name field)
  "Validate required FIELD exists in TOOL-INPUT for TOOL-NAME.
Returns error string if invalid, nil if valid."
  (let ((val (gethash field tool-input)))
    (when (or (null val) (and (stringp val) (string-empty-p val)))
      (efrit-format-validation-error field (format "required by %s" tool-name)))))

(defun efrit-do--extract-fields (tool-input field-specs)
  "Extract fields from TOOL-INPUT according to FIELD-SPECS.
FIELD-SPECS is a list of (json-key . transform-fn) or just json-key strings.
Returns an alist with SYMBOL keys suitable for passing to tool functions.
A field absent from TOOL-INPUT is left out.  A field present with nil
is kept: the dispatcher hands a boolean the model set to false over as
nil (`efrit-do--normalize-tool-input'), and a tool whose default is
true must see (FIELD . nil), not a missing FIELD."
  (delq nil
        (mapcar (lambda (spec)
                  (let* ((key (if (consp spec) (car spec) spec))
                         (transform (if (consp spec) (cdr spec) #'identity))
                         (val (gethash key tool-input 'absent))
                         ;; Convert string keys to symbols for alist-get compatibility
                         (sym-key (if (stringp key) (intern key) key)))
                    (unless (eq val 'absent)
                      (cons sym-key (funcall transform val)))))
                field-specs)))

(defun efrit-do--format-tool-result (result label)
  "Format tool RESULT with LABEL for return to Claude."
  (format "\n[%s]\n%s" label (json-encode result)))

(defun efrit-do--vector-to-list (val)
  "Convert VAL from vector to list if needed."
  (if (vectorp val) (append val nil) val))

;;; Core tool handlers

(defun efrit-do--handle-eval-sexp (input-str)
  "Handle eval_sexp tool to evaluate Emacs Lisp code.
INPUT-STR is the elisp expression to evaluate.
Validates syntax before execution and returns the result or error."
  (let ((validation (efrit-do--validate-elisp input-str)))
    (if (car validation)
        ;; Valid elisp - proceed with execution.  Errors signalled by
        ;; the evaluated expression are caught inside
        ;; `efrit-tools-eval-sexp' and returned as a result string, so
        ;; an error signal reaching this handler comes from efrit's own
        ;; dispatch machinery (rate-limit and other pre-checks), not
        ;; from INPUT-STR (ef-hn6).
        (condition-case eval-err
            (let ((eval-result (efrit-tools-eval-sexp input-str)))
              (format "\n[Executed: %s]\n[Result: %s]"
                      input-str
                      eval-result))
          ;; Sandbox denials end the turn; the dispatcher handles them
          (efrit-sandbox-denied (signal (car eval-err) (cdr eval-err)))
          (error
           (format "\n[Efrit internal error: %s]\n[This error was raised by efrit's own tool dispatch, NOT by your elisp, which was likely never evaluated. Do not debug efrit internals. Retry the tool call once; if the error persists, stop and report it to the user.]"
                   (error-message-string eval-err))))
      ;; Invalid elisp - report syntax error
      (format "\n[Syntax Error in %s: %s]"
              input-str (cdr validation)))))

(define-error 'efrit-shell-timeout "Shell command timeout")

(defun efrit-do--run-argv (argv timeout &optional stdin)
  "Run ARGV (a list of strings, no shell) and return (OUTPUT . EXIT-CODE).
STDIN, when a string, is written to the process and its input closed.
Kill the process and signal `efrit-shell-timeout' if it runs longer
than TIMEOUT seconds.  `shell-command-to-string' wrapped in
`with-timeout' cannot time out at all: timers never fire while Emacs
blocks inside `call-process'.  This loop checks the clock between
`accept-process-output' calls instead."
  (with-temp-buffer
    ;; Run in the project root, on its host: for a Tramp root
    ;; `start-file-process' spawns the program remotely (efrit-tramp).
    (let* ((default-directory (efrit-tool--get-project-root))
           (proc (if (file-remote-p default-directory)
                     (apply #'start-file-process "efrit-run" (current-buffer) argv)
                   (make-process :name "efrit-run"
                                 :buffer (current-buffer)
                                 :command argv
                                 :connection-type 'pipe)))
           (deadline (+ (float-time) timeout)))
      (set-process-query-on-exit-flag proc nil)
      ;; C-g while waiting must kill the command, not leave it running
      ;; against a dead buffer
      (unwind-protect
          (progn
            (when (stringp stdin)
              (process-send-string proc stdin)
              (process-send-eof proc))
            (while (process-live-p proc)
              (accept-process-output proc 0.2)
              (when (and (process-live-p proc)
                         (> (float-time) deadline))
                (delete-process proc)
                (signal 'efrit-shell-timeout (list (mapconcat #'identity argv " ")))))
            ;; the exit can be seen before the last of the output is
            ;; read from the pipe: drain it, or a loaded machine loses
            ;; the tail (the test suite at 6 jobs, 2026-11-12)
            (while (accept-process-output proc 0.05)))
        (when (process-live-p proc) (delete-process proc)))
      (cons (buffer-string) (process-exit-status proc)))))

(defun efrit-do--shell-exec-to-string (command timeout)
  "Run COMMAND via the shell and return its output as a string."
  (car (efrit-do--run-argv (list shell-file-name shell-command-switch command) timeout)))

(defun efrit-do--handle-shell-exec (input-str)
  "Handle shell_exec tool to execute a shell command.
INPUT-STR is the shell command to execute.
With the scope sandbox on, the command names on the line need a
`shell' grant (`efrit-sandbox-shell-commands'); a line matching
`efrit-sandbox-shell-always-ask' is asked about every time.  Without
the sandbox the legacy whitelist applies.
Returns output or security error."
  (when (bound-and-true-p efrit-sandbox-enabled)
    (efrit-sandbox-check 'shell input-str "shell_exec" input-str)
    ;; the user may have rewritten the line at the prompt
    (when-let* ((edited (efrit-sandbox-take-edited-input "shell_exec")))
      (efrit-log 'info "shell_exec: running the user's edited line instead of the model's")
      (setq input-str edited)))
  (let ((validation (if (bound-and-true-p efrit-sandbox-enabled)
                        (cons t nil)
                      (efrit-do--validate-shell-command input-str))))
    (if (car validation)
        ;; Command is safe, execute it
        (condition-case shell-err
            (let* ((start-time (current-time))
                   (shell-result (efrit-do--shell-exec-to-string
                                  input-str efrit-do-shell-timeout))
                   (end-time (current-time))
                   (duration (float-time (time-subtract end-time start-time))))
              (format "\n[Executed: %s]%s\n[Duration: %.2fs]\n[Result: %s]"
                      input-str
                      (let ((remote (file-remote-p (efrit-tool--get-project-root))))
                        (if remote (format "\n[On host: %s]" remote) ""))
                      duration
                      ;; Keep the tail: that's where the error is
                      (efrit-truncate-output shell-result efrit-do-shell-output-max 'tail)))
          (efrit-shell-timeout
           (format "\n[Shell command killed after exceeding the %d second timeout: %s]"
                   efrit-do-shell-timeout input-str))
          (error (format "\n[Error executing shell command '%s': %s]"
                         input-str (error-message-string shell-err))))
      ;; Command failed validation
      (format "\n[SECURITY: Shell command blocked - %s]\n[Command: %s]"
              (cdr validation) input-str))))

(defun efrit-do--handle-run-program (tool-input)
  "Handle run_program: one program with an argument vector, no shell.
The sandbox sees the program name alone, so a grant on `tmux' covers
every tmux call and nothing else; there is no redirection,
substitution or loop for the user to read.  STDIN, when given, is fed
to the program, which replaces `echo X | prog'.  The result carries
the exit code (2026-10-16: a tmux.conf review asked the user eight
times for lines of `tmux ... 2>&1 | grep ...; sleep; for v in ...')."
  (or (efrit-do--validate-hash-table tool-input "run_program")
      (let* ((program (gethash "program" tool-input))
             (args (efrit-do--vector-to-list (gethash "args" tool-input)))
             (stdin (gethash "stdin" tool-input))
             (timeout (let ((v (gethash "timeout" tool-input)))
                        (if (and (numberp v) (> v 0)) (min v efrit-do-run-program-max-timeout)
                          efrit-do-shell-timeout)))
             (argv (cons program args))
             (line (and (stringp program) (listp args) (cl-every #'stringp args)
                        (mapconcat #'shell-quote-argument argv " "))))
        (cond
         ((or (not (stringp program)) (string-empty-p program))
          "\n[Error: run_program requires 'program', the executable name or path]")
         ((not (and (listp args) (cl-every #'stringp args)))
          "\n[Error: run_program 'args' must be an array of strings]")
         ((not (or (null stdin) (stringp stdin)))
          "\n[Error: run_program 'stdin' must be a string]")
         (t
          (when (bound-and-true-p efrit-sandbox-enabled)
            (efrit-sandbox-check 'shell line "run_program" line))
          (condition-case err
              (let* ((start (current-time))
                     (run (efrit-do--run-argv argv timeout stdin))
                     (duration (float-time (time-subtract (current-time) start))))
                (format "\n[Ran: %s]%s\n[Exit: %d]\n[Duration: %.2fs]\n[Output: %s]"
                        line
                        (let ((remote (file-remote-p (efrit-tool--get-project-root))))
                          (if remote (format "\n[On host: %s]" remote) ""))
                        (cdr run) duration
                        (efrit-truncate-output (car run) efrit-do-shell-output-max 'tail)))
            (efrit-sandbox-denied (signal (car err) (cdr err)))
            (efrit-shell-timeout
             (format "\n[Program killed after exceeding the %d second timeout: %s]" timeout line))
            (file-missing
             (format "\n[Error: program not found: %s]" program))
            (error (format "\n[Error running %s: %s]" line (error-message-string err)))))))))

(defun efrit-do--handle-todo-write (tool-input)
  "Handle todo_write tool - replaces entire TODO list.
TOOL-INPUT is a hash table with a `todos' array.
Each todo has content, status, and activeForm.

This is a Pure Executor implementation - it simply stores what
Claude sends without validation or state machine logic."
  (let* ((input (efrit-todo-write-input-create tool-input))
         (todos-array (efrit-todo-write-input-get-todos input))
         (new-todos nil))
    ;; Convert the input array to our internal TODO item format
    (when (and todos-array (> (length todos-array) 0))
      (let ((counter 0))
        (seq-doseq (todo-data todos-array)
          (let* ((content (gethash "content" todo-data ""))
                 (status-str (gethash "status" todo-data "pending"))
                 ;; activeForm is stored but not yet used (for future UI display)
                 (_active-form (gethash "activeForm" todo-data content))
                 (status (intern status-str))
                 ;; Map status strings to internal symbols
                 (internal-status (cond
                                   ((eq status 'pending) 'todo)
                                   ((eq status 'in_progress) 'in-progress)
                                   ((eq status 'completed) 'completed)
                                   (t 'todo)))
                 (todo-id (format "todo-%d" (cl-incf counter)))
                 (todo (efrit-do-todo-item-create
                        :id todo-id
                        :content content
                        :status internal-status
                        :priority 'medium
                        :created-at (current-time)
                        :completed-at (when (eq internal-status 'completed)
                                        (current-time)))))
            ;; activeForm will be used by *efrit-todos* buffer (ef-kyl)
            (push todo new-todos)))))

    ;; Replace the entire TODO list (nreverse is destructive, so capture result)
    (setq efrit-do--current-todos (nreverse new-todos))
    (setq efrit-do--todo-counter (length efrit-do--current-todos))
    (efrit-publish 'todos-changed `((:todos . ,efrit-do--current-todos)))

    ;; Return a summary
    (let* ((total (length efrit-do--current-todos))
           (pending (seq-count (lambda (todo)
                                 (eq (efrit-do-todo-item-status todo) 'todo))
                               efrit-do--current-todos))
           (in-progress (seq-count (lambda (todo)
                                     (eq (efrit-do-todo-item-status todo) 'in-progress))
                                   efrit-do--current-todos))
           (completed (seq-count (lambda (todo)
                                   (eq (efrit-do-todo-item-status todo) 'completed))
                                 efrit-do--current-todos))
           ;; Find the current in-progress task
           (current-task (seq-find (lambda (todo)
                                     (eq (efrit-do-todo-item-status todo) 'in-progress))
                                   efrit-do--current-todos)))
      (efrit-log 'debug "todo_write: stored %d todos (%d pending, %d in-progress, %d completed)"
                 total pending in-progress completed)
      (format "\n[TODO list updated: %d total (%d pending, %d in-progress, %d completed)%s]"
              total pending in-progress completed
              (if current-task
                  (format "\nCurrent task: %s" (efrit-do-todo-item-content current-task))
                "")))))

(defun efrit-do--handle-buffer-create (tool-input)
  "Handle buffer_create tool to create or update a buffer with content.
TOOL-INPUT is a hash table with name, content, and optional mode fields.
A mode that is not a major mode of this Emacs is not entered; the
result says so."
  (let* ((input (efrit-buffer-create-input-create tool-input))
         (name (efrit-buffer-create-input-get-name input))
         (content (efrit-buffer-create-input-get-content input))
         (mode (efrit-buffer-create-input-get-mode input))
         (mode-asked (and (hash-table-p tool-input) (gethash "mode" tool-input))))
    (condition-case err
        (let ((result (efrit-tools-create-buffer name content mode)))
          (format "\n[%s]%s" result
                  (if (and mode-asked (not mode))
                      (format "\n[mode %s ignored: not a major mode in this Emacs]" mode-asked)
                    "")))
      (efrit-sandbox-denied (signal (car err) (cdr err)))
      (error
       (format "\n[Error creating buffer: %s]" (error-message-string err))))))

(defun efrit-do--handle-format-file-list (tool-input)
  "Handle format_file_list tool to format a file listing for display.
TOOL-INPUT is the tool's hash table; its `content' is a
newline-separated list of file paths.  A bare string is accepted too.
Until 0.34.1 the tool was dispatched as an input string, which the
dispatcher extracts only from expr/expression/code/command, never
from `content': every call failed with \"requires input parameter\"."
  (let ((content (cond ((hash-table-p tool-input) (gethash "content" tool-input))
                       ((stringp tool-input) tool-input))))
    (if (not (stringp content))
        "\n[Error: format_file_list needs content, a newline-separated list of paths]"
      (condition-case err
          (format "\n[Formatted file list]\n%s" (efrit-tools-format-file-list content))
        (error
         (format "\n[Error formatting file list: %s]" (error-message-string err)))))))

(defun efrit-do--handle-format-todo-list (tool-input)
  "Handle format_todo_list tool to format current TODOs for display.
TOOL-INPUT is a hash table with optional sort-by field."
  (let* ((input (efrit-format-todo-list-input-create tool-input))
         (sort-by (efrit-format-todo-list-input-get-sort-by input)))
    (condition-case err
        (let ((result (efrit-tools-format-todo-list efrit-do--current-todos sort-by)))
          (format "\n[Formatted TODO list]\n%s" result))
      (error
       (format "\n[Error formatting TODO list: %s]" (error-message-string err))))))

(defun efrit-do--handle-session-complete (tool-input)
  "Handle session_complete tool with TOOL-INPUT hash table.
This signals that a multi-step session is complete."
  (let* ((input (efrit-session-complete-input-create tool-input))
         (message (efrit-session-complete-input-get-message input)))
    ;; Return a special marker that the async handler can detect
    (format "\n[SESSION-COMPLETE: %s]" (or message "Task completed"))))

(defun efrit-do--handle-display-in-buffer (tool-input input-str)
  "Handle display_in_buffer tool to show content in an Emacs buffer.
TOOL-INPUT has buffer_name, content, and optional window_height.
INPUT-STR is fallback content if not in tool-input."
  (let* ((buffer-name (if (hash-table-p tool-input)
                         (gethash "buffer_name" tool-input)
                       "*efrit-display*"))
         (content (if (hash-table-p tool-input)
                     (gethash "content" tool-input)
                   input-str))
         (height (when (hash-table-p tool-input)
                   (gethash "window_height" tool-input))))
    (condition-case err
        (let ((result (efrit-tools-display-in-buffer buffer-name content height)))
          (format "\n[%s]" result))
      (efrit-sandbox-denied (signal (car err) (cdr err)))
      (error
      (format "\n[Error displaying in buffer: %s]" (error-message-string err))))))

(defun efrit-do--handle-glob-files (tool-input)
  "Handle glob_files tool to list files matching pattern.
Includes safety limits to prevent hanging on large directories."
  ;; Validate input - must be a hash table with required 'pattern' field
   (let* ((input (efrit-glob-files-input-create tool-input))
          (validation (efrit-glob-files-input-is-valid input)))
     (if (not (car validation))
        (format "\n[Error: %s]" (cdr validation))
        (let* ((pattern (efrit-glob-files-input-get-pattern input))
               (extension (efrit-glob-files-input-get-extension input))
               (recursive (efrit-glob-files-input-get-recursive input)))

          ;; Validate required fields
          (cond
       ((or (null pattern) (string-empty-p pattern))
        "\n[Error: glob_files requires 'pattern' field (directory path)]")

       ((or (null extension) (string-empty-p extension))
        "\n[Error: glob_files requires 'extension' field (e.g., 'el' or 'py,js' or '*')]")

       (t
        (condition-case err
            ;; the directory is a read like any other path tool's: under
            ;; the project root without a prompt, outside it with one
            (let* ((expanded-pattern (efrit-resolve-path-simple pattern 'read "glob_files"))
                   (extensions (if (string= extension "*")
                                   nil
                                 (mapcar #'string-trim (split-string extension ","))))
                   (file-limit efrit-do-glob-files-max-results))
              ;; Reject dangerous patterns that could hang Emacs
              (when (and recursive
                         (member (file-name-as-directory expanded-pattern)
                                 (list (expand-file-name "~/") "/")))
                (error "Recursive search from '%s' not allowed - too broad. Please specify a more specific directory" pattern))

              ;; Verify directory exists
              (unless (file-directory-p expanded-pattern)
                (error "Directory not found: %s" expanded-pattern))

              (let* ((walk (efrit-do--glob-walk expanded-pattern extensions recursive file-limit))
                     (all-files (car walk))
                     (limit-reached (cdr walk))
                     (file-count (length all-files))
                     (preview (if (> (length all-files) 10)
                                  (append (seq-take all-files 8)
                                          (list (format "... and %d more files" (- (length all-files) 8))))
                                all-files)))
                (format "\n[Found %d files%s in %s:\n%s]"
                        file-count
                        (if limit-reached
                            (format " (limit %d reached)" file-limit)
                          "")
                        pattern
                        (mapconcat #'identity preview "\n"))))
          (efrit-sandbox-denied (signal (car err) (cdr err)))
          (error
           (format "\n[Error finding files: %s]" (error-message-string err))))))))))

(defun efrit-do--glob-walk (directory extensions recursive limit)
  "Files under DIRECTORY with one of EXTENSIONS (nil: any), at most LIMIT.
Hidden entries are skipped; with RECURSIVE, subdirectories are entered
\(symlinked ones are not).  Returns (FILES . MORE-P): MORE-P says the
walk stopped at LIMIT, so a home-sized tree costs LIMIT entries, not a
full traversal before the cut."
  (let ((queue (list directory))
        (files nil)
        (count 0)
        (more nil))
    (while (and queue (not more))
      (dolist (entry (condition-case nil
                         (directory-files (pop queue) t "\\`[^.]" t)
                       (file-error nil)))
        (unless more
          (cond
           ((file-directory-p entry)
            (when (and recursive (not (file-symlink-p entry)))
              (setq queue (append queue (list entry)))))
           ((or (null extensions)
                (member (file-name-extension entry) extensions))
            (if (< count limit)
                (progn (push entry files) (setq count (1+ count)))
              (setq more t)))))))
    (cons (nreverse files) more)))

(defun efrit-do--waiting-for-user-marker (question options &optional multi)
  "Format the [WAITING-FOR-USER] tool result for QUESTION with OPTIONS.
The executor and the REPL loop both recognize this marker and pause
the turn until the user responds.  MULTI says the answer may name
several options."
  (format "\n[WAITING-FOR-USER]\nQuestion: %s%s%s\n\nSession paused. User response required before continuing."
          question
          (if options
              (format "\nOptions: %s" (mapconcat #'identity options ", "))
            "")
          (if multi "\n(multi-select: the answer lists the chosen options, separated by \"; \", or says none)" "")))

(defun efrit-do--handle-request-user-input (tool-input)
  "Handle request_user_input tool to pause and ask user a question.
Sets the session to waiting-for-user state and emits a progress event.

Works in two execution paths: the efrit-do executor path, which uses
the active `efrit-session', and the agent-buffer REPL path, where
`efrit-repl-loop--tool-session' is dynamically bound to the REPL
session whose tool call is executing (ef-dcn)."
  (let* ((input (efrit-request-user-input-input-create tool-input))
         (validation (efrit-request-user-input-input-is-valid input)))
    (if (not (car validation))
        (format "\n[Error: %s]" (cdr validation))
      (let* ((question (efrit-request-user-input-input-get-question input))
             (options (efrit-request-user-input-input-get-options input))
             (multi (efrit-json-bool (gethash "multi" tool-input)))
             (repl-session (bound-and-true-p efrit-repl-loop--tool-session))
             (session (and (not repl-session) (efrit-session-active))))
        (cond
         ;; REPL path: store the question on the REPL session; the loop
         ;; pauses on the marker and the next user input is the answer.
         (repl-session
          (setf (efrit-repl-session-pending-question repl-session)
                (list question options (current-time) (and multi (list :multi t))))
          (when (fboundp 'efrit-agent-show-question)
            (efrit-agent-show-question question options
                                       (efrit-repl-session-buffer repl-session) multi))
          (efrit-do--waiting-for-user-marker question options multi))

         ((not session)
          "\n[Error: request_user_input requires an active session]")

         (t
          ;; Set pending question on session
          (efrit-session-set-pending-question
           session question
           (when options options))

          ;; Show in agent buffer
          (when (fboundp 'efrit-agent-show-question)
            (efrit-agent-show-question question options))

          ;; Emit progress event
          (efrit-progress-show-message
           (format "Question for user: %s" question)
           'claude)

          ;; Return a special marker that the executor can recognize
          (efrit-do--waiting-for-user-marker question options)))))))

(defun efrit-do--handle-confirm-action (tool-input)
  "Handle confirm_action tool to get user confirmation for destructive operations.
Prompts user synchronously and returns confirmation result as JSON."
  (require 'efrit-tool-confirm-action)
  (or (efrit-do--validate-hash-table tool-input "confirm_action")
      (efrit-do--validate-required tool-input "confirm_action" "action")
      (let* ((args (efrit-do--extract-fields
                    tool-input '("action" "details" "severity"
                                 ("options" . efrit-do--vector-to-list)
                                 "timeout_seconds")))
             (result (efrit-tool-confirm-action args)))
        (efrit-do--format-tool-result result "Confirmation Result"))))

;;; Checkpoint Tool Handlers - Phase 3: Workflow Enhancement

(efrit-define-simple-tool-handler efrit-do--handle-checkpoint "checkpoint"
  :require efrit-tool-checkpoint
  :required ("description")
  :fields ("description")
  :fn efrit-tool-checkpoint
  :label "Checkpoint Result")

(efrit-define-simple-tool-handler efrit-do--handle-restore-checkpoint "restore_checkpoint"
  :require efrit-tool-checkpoint
  :required ("checkpoint_id")
  :fields ("checkpoint_id" "keep_checkpoint")
  :fn efrit-tool-restore-checkpoint
  :label "Restore Result")

(defun efrit-do--handle-list-checkpoints ()
  "Handle list_checkpoints tool to list all available checkpoints.
Returns JSON-encoded list of checkpoint metadata."
  (require 'efrit-tool-checkpoint)
  (let ((result (efrit-tool-list-checkpoints nil)))
    (format "\n[Checkpoints]\n%s" (json-encode result))))

(efrit-define-simple-tool-handler efrit-do--handle-delete-checkpoint "delete_checkpoint"
  :require efrit-tool-checkpoint
  :required ("checkpoint_id")
  :fields ("checkpoint_id")
  :fn efrit-tool-delete-checkpoint
  :label "Delete Result")

(defun efrit-do--convert-changes-array (changes)
  "Convert CHANGES array from hash tables to alists for tool functions.
A content sent as JSON null (a new file, a deletion) is nil, as the
preview tests it; the parser hands it over as `:null'."
  (mapcar (lambda (change)
            (if (hash-table-p change)
                (let ((content (lambda (key)
                                 (let ((value (gethash key change)))
                                   (if (eq value :null) nil value)))))
                  `((file . ,(gethash "file" change))
                    (old_content . ,(funcall content "old_content"))
                    (new_content . ,(funcall content "new_content"))))
              change))
          (efrit-do--vector-to-list changes)))

(defun efrit-do--handle-show-diff-preview (tool-input)
  "Handle show_diff_preview tool to show proposed changes in a diff view."
  (require 'efrit-tool-show-diff-preview)
  (or (efrit-do--validate-hash-table tool-input "show_diff_preview")
      (efrit-do--validate-required tool-input "show_diff_preview" "changes")
      (let ((changes (gethash "changes" tool-input)))
        (if (zerop (length changes))
            (efrit-format-validation-error "changes" "must be non-empty")
          (let* ((args (efrit-do--extract-fields
                        tool-input '("description" "apply_mode")))
                 (args-with-changes (cons `(changes . ,(efrit-do--convert-changes-array changes))
                                          args))
                 (result (efrit-tool-show-diff-preview args-with-changes)))
            (efrit-do--format-tool-result result "Diff Preview Result"))))))

;;; Web Search Tool Handler - Phase 4: External Knowledge

(efrit-define-simple-tool-handler efrit-do--handle-web-search "web_search"
  :require efrit-tool-web-search
  :required ("query")
  :fields ("query" "site" "max_results" "type")
  :fn efrit-tool-web-search
  :label "Web Search Result")

(efrit-define-simple-tool-handler efrit-do--handle-fetch-url "fetch_url"
  :require efrit-tool-fetch-url
  :required ("url")
  :fields ("url" "selector" "format" "max_length")
  :fn efrit-tool-fetch-url
  :label "Fetch URL Result")

;;; Phase 1/2: Codebase Exploration Tool Handlers

(efrit-define-optional-input-handler efrit-do--handle-project-files "project_files"
  :require efrit-tool-project-files
  :fields ("path" "pattern" "max_depth" "include_hidden" "max_files" "offset")
  :fn efrit-tool-project-files
  :label "Project Files Result")

(efrit-define-simple-tool-handler efrit-do--handle-search-content "search_content"
  :require efrit-tool-search-content
  :required ("pattern")
  :fields ("pattern" "is_regex" "path" "file_pattern"
           "context_lines" "max_results" "case_sensitive" "offset")
  :fn efrit-tool-search-content
  :label "Search Content Result")

(efrit-define-simple-tool-handler efrit-do--handle-read-file-1 "read_file"
  :require efrit-tool-read-file
  :required ("path")
  :fields ("path" "start_line" "end_line" "encoding" "max_size")
  :fn efrit-tool-read-file
  :label "Read File Result")

(efrit-define-optional-input-handler efrit-do--handle-read-files "read_file"
  :require efrit-tool-outline
  :fields ("paths" "budget")
  :fn efrit-tool-read-files
  :label "Read Files Result")

(defun efrit-do--handle-read-file (tool-input)
  "read_file: one path with an optional range, or several paths whole (efrit-tool-outline)."
  (if (and (hash-table-p tool-input)
           (let ((paths (gethash "paths" tool-input)))
             (and paths (> (length paths) 0))))
      (efrit-do--handle-read-files tool-input)
    (efrit-do--handle-read-file-1 tool-input)))

(efrit-define-simple-tool-handler efrit-do--handle-load-project-file "load_project_file"
  :require efrit-tool-lisp-dev
  :required ("path")
  :fields ("path")
  :fn efrit-tool-load-project-file
  :label "Load Result")

(efrit-define-optional-input-handler efrit-do--handle-run-ert "run_ert"
  :require efrit-tool-lisp-dev
  :fields ("selector")
  :fn efrit-tool-run-ert
  :label "ERT Result")

(efrit-define-optional-input-handler efrit-do--handle-reproduce-command "reproduce_command"
  :require efrit-tool-lisp-dev
  :fields ("command" "form" "buffer")
  :fn efrit-tool-reproduce-command
  :label "Reproduced")

(efrit-define-simple-tool-handler efrit-do--handle-probe-command "probe_command"
  :require efrit-tool-lisp-dev
  :required ("command")
  :fields ("command" "text" "point" "mark" "mode" "args" "stubs")
  :fn efrit-tool-probe-command
  :label "Probe")

(efrit-define-optional-input-handler efrit-do--handle-project-outline "project_outline"
  :require efrit-tool-outline
  :fields ("path" "pattern" "max_files")
  :fn efrit-tool-project-outline
  :label "Project Outline")

(efrit-define-simple-tool-handler efrit-do--handle-symbol-info "symbol_info"
  :require efrit-tool-introspect
  :required ("symbol")
  :fields ("symbol" "buffer" "include_source" "include_callers")
  :fn efrit-tool-symbol-info
  :label "Symbol Info")

(efrit-define-optional-input-handler efrit-do--handle-info-lookup "info_lookup"
  :require efrit-tool-contract
  :fields ("term" "kind" "exact" "manual" "node")
  :fn efrit-tool-info-lookup
  :label "Info Lookup")

(efrit-define-optional-input-handler efrit-do--handle-library-profile "library_profile"
  :require efrit-tool-contract
  :fields ("library" "query")
  :fn efrit-tool-library-profile
  :label "Library Profile")

(efrit-define-simple-tool-handler efrit-do--handle-library-contract "library_contract"
  :require efrit-tool-contract
  :required ("symbol")
  :fields ("symbol" "include_callers")
  :fn efrit-tool-library-contract
  :label "Library Contract")

(efrit-define-simple-tool-handler efrit-do--handle-live-state "live_state"
  :require efrit-tool-introspect
  :required ("names")
  :fields (("names" . efrit-do--vector-to-list) "buffer")
  :fn efrit-tool-live-state
  :label "Live State")

(efrit-define-optional-input-handler efrit-do--handle-key-bindings "key_bindings"
  :require efrit-tool-introspect
  :fields ("key" "command" "keymap" "buffer")
  :fn efrit-tool-key-bindings
  :label "Key Bindings")

(efrit-define-optional-input-handler efrit-do--handle-mode-line-report "mode_line_report"
  :require efrit-tool-introspect
  :fields ("frame" "buffer")
  :fn efrit-tool-mode-line-report
  :label "Mode Line Report")

(efrit-define-optional-input-handler efrit-do--handle-buffer-list "buffer_list"
  :require efrit-tool-introspect
  :fields ("pattern" "include_hidden" "max")
  :fn efrit-tool-buffer-list
  :label "Buffer List")

(efrit-define-simple-tool-handler efrit-do--handle-buffer-scan "buffer_scan"
  :require efrit-tool-introspect
  :required ("pattern")
  :fields ("pattern" "buffer" "buffer_regexp" "context" "max" "from_end" "include_remote")
  :fn efrit-tool-buffer-scan
  :label "Buffer Scan")

(efrit-define-simple-tool-handler efrit-do--handle-undo-edit "undo_edit"
  :require efrit-tool-undo-edit
  :required ("path")
  :fields ("path")
  :fn efrit-tool-undo-edit
  :label "Undo Edit Result")

(efrit-define-simple-tool-handler efrit-do--handle-edit-file "edit_file"
  :require efrit-tool-edit-file
  :required ("path" "old_str" "new_str")
  :fields ("path" "old_str" "new_str" "replace_all")
  :fn efrit-tool-edit-file
  :label "Edit File Result")

(efrit-define-simple-tool-handler efrit-do--handle-create-file "create_file"
  :require efrit-tool-create-file
  :required ("path" "content")
  :fields ("path" "content" "overwrite" "show")
  :fn efrit-tool-create-file
  :label "Create File Result")

(efrit-define-simple-tool-handler efrit-do--handle-file-info "file_info"
  :require efrit-tool-file-info
  :required ("paths")
  :fields (("paths" . efrit-do--vector-to-list))
  :fn efrit-tool-file-info
  :label "File Info Result")

(efrit-define-optional-input-handler efrit-do--handle-vcs-status "vcs_status"
  :require efrit-tool-vcs-status
  :fields ("path")
  :fn efrit-tool-vcs-status
  :label "VCS Status Result")

(efrit-define-optional-input-handler efrit-do--handle-vcs-diff "vcs_diff"
  :require efrit-tool-vcs-diff
  :fields ("path" "staged" "commit" "context_lines")
  :fn efrit-tool-vcs-diff
  :label "VCS Diff Result")

(efrit-define-optional-input-handler efrit-do--handle-vcs-log "vcs_log"
  :require efrit-tool-vcs-log
  :fields ("path" "count" "since" "author" "grep")
  :fn efrit-tool-vcs-log
  :label "VCS Log Result")

(efrit-define-simple-tool-handler efrit-do--handle-vcs-blame "vcs_blame"
  :require efrit-tool-vcs-blame
  :required ("path")
  :fields ("path" "start_line" "end_line")
  :fn efrit-tool-vcs-blame
  :label "VCS Blame Result")

(efrit-define-simple-tool-handler efrit-do--handle-vcs-stage "vcs_stage"
  :require efrit-tool-vcs-write
  :required ("files")
  :fields (("files" . efrit-do--vector-to-list) "path")
  :fn efrit-tool-vcs-stage
  :label "VCS Stage Result")

(efrit-define-simple-tool-handler efrit-do--handle-vcs-unstage "vcs_unstage"
  :require efrit-tool-vcs-write
  :required ("files")
  :fields (("files" . efrit-do--vector-to-list) "path")
  :fn efrit-tool-vcs-unstage
  :label "VCS Unstage Result")

(efrit-define-simple-tool-handler efrit-do--handle-vcs-commit "vcs_commit"
  :require efrit-tool-vcs-write
  :required ("message")
  :fields ("message" ("files" . efrit-do--vector-to-list) "path")
  :fn efrit-tool-vcs-commit
  :label "VCS Commit Result")

(efrit-define-optional-input-handler efrit-do--handle-vcs-push "vcs_push"
  :require efrit-tool-vcs-write
  :fields ("path")
  :fn efrit-tool-vcs-push
  :label "VCS Push Result")

(defun efrit-do--handle-set-project-root (tool-input)
  "Handle set_project_root: refused under the scope sandbox.
Letting the model move the project root let it move its own fence.
The tool is no longer in the schema; a stale conversation may still
call it, so answer clearly instead of silently obeying."
  (require 'efrit-tool-utils)
  (if (bound-and-true-p efrit-sandbox-enabled)
      (format "\n[Error: set_project_root is not available. The project root is %s and only the user can change it (M-x efrit-set-project-root). If you need files outside it, request them by path and the user will be asked to grant access.]"
              (efrit-tool--get-project-root))
    (efrit-do--handle-set-project-root-legacy tool-input)))

(defun efrit-do--handle-set-project-root-legacy (tool-input)
  "Pre-sandbox set_project_root behaviour (efrit-sandbox-enabled nil)."
  (or (efrit-do--validate-hash-table tool-input "set_project_root")
      (let ((path (gethash "path" tool-input)))
        (cond
         ;; Empty path means clear and auto-detect
         ((or (null path) (string-empty-p path))
          (efrit-clear-project-root)
          (format "\n[Project root cleared. Now using auto-detection: %s]"
                  (efrit-tool--get-project-root)))
         ;; Set explicit path
         (t
          (let ((result (efrit-set-project-root path)))
            (if result
                (format "\n[Project root set to: %s]" result)
              (efrit-format-error "set_project_root"
                                  (format "Path does not exist: %s" path)))))))))

(efrit-define-simple-tool-handler efrit-do--handle-emacs-apropos "emacs_apropos"
  :require efrit-tool-emacs-apropos
  :required ("query")
  :fields ("query" "kind" "include_values" "include_internal" "max")
  :fn efrit-tool-emacs-apropos
  :label "Emacs Apropos Result")

(efrit-define-simple-tool-handler efrit-do--handle-elisp-docs "elisp_docs"
  :require efrit-tool-elisp-docs
  :required ("symbol")
  :fields (("symbol" . efrit-do--vector-to-list) "type" "include_source" "related")
  :fn efrit-tool-elisp-docs
  :label "Elisp Docs Result")

(efrit-define-simple-tool-handler efrit-do--handle-xref-references "xref_references"
  :require efrit-tool-navigate
  :required ("symbol")
  :fields ("symbol" "file" "line" "column")
  :fn efrit-tool-xref-references
  :label "References")

(efrit-define-simple-tool-handler efrit-do--handle-xref-apropos "xref_apropos"
  :require efrit-tool-navigate
  :required ("pattern")
  :fields ("pattern" "file")
  :fn efrit-tool-xref-apropos
  :label "Definitions")

(efrit-define-optional-input-handler efrit-do--handle-imenu-symbols "imenu_symbols"
  :require efrit-tool-navigate
  :fields ("file")
  :fn efrit-tool-imenu-symbols
  :label "Symbols")

(efrit-define-optional-input-handler efrit-do--handle-treesit-info "treesit_info"
  :require efrit-tool-navigate
  :fields ("file" "line" "column" "ancestors" "children" "whole_tree")
  :fn efrit-tool-treesit-info
  :label "Syntax")

(efrit-define-optional-input-handler efrit-do--handle-surrounding-context "surrounding_context"
  :require efrit-tool-navigate
  :fields ("file" "line" "depth")
  :fn efrit-tool-surrounding-context
  :label "Context")

(efrit-define-simple-tool-handler efrit-do--handle-show-ui-element "show_ui_element"
  :require efrit-agent-screenshot
  :required ("buffer")
  :fields ("buffer" "element")
  :fn efrit-tool-show-ui-element
  :label "UI Element")

(efrit-define-simple-tool-handler efrit-do--handle-show-location "show_location"
  :require efrit-tool-navigate
  :required ("file")
  :fields ("file" "start_text" "end_text" "line" "end_line")
  :fn efrit-tool-show-location
  :label "Shown")

(efrit-define-optional-input-handler efrit-do--handle-get-last-error "get_last_error"
  :require efrit-tool-last-error
  :fields ("count")
  :fn efrit-tool-get-last-error
  :label "Last error")

(efrit-define-optional-input-handler efrit-do--handle-get-diagnostics "get_diagnostics"
  :require efrit-tool-get-diagnostics
  :fields ("path" ("sources" . efrit-do--vector-to-list) "severity")
  :fn efrit-tool-get-diagnostics
  :label "Diagnostics Result")

(defun efrit-do--handle-read-image (tool-input)
  "Handle read_image: send the image to the model with a text about the file.
The image goes to the model as a content block of the tool result
\(`efrit-tool-result-attach-block').  The string returned here is the
text of that result: the path, the size and the type of the file.  A
failed read returns the tool's error and attaches nothing."
  (require 'efrit-tool-read-image)
  (or (efrit-do--validate-hash-table tool-input "read_image")
      (efrit-do--validate-required tool-input "read_image" "path")
      (let* ((args (efrit-do--extract-fields tool-input '("path")))
             (result (efrit-tool-read-image args)))
        ;; `eq' t: a failed read has `:json-false' here, which is non-nil
        (if (eq (alist-get 'success result) t)
            (let ((metadata (alist-get 'metadata result))
                  (warnings (alist-get 'warnings result)))
              (when-let* ((image (alist-get 'image result)))
                (efrit-tool-result-attach-block image))
              (efrit-do--format-tool-result
               `((success . t)
                 (path . ,(alist-get 'path metadata))
                 (size . ,(alist-get 'size metadata))
                 (mime_type . ,(alist-get 'mime_type metadata))
                 ,@(when warnings `((warnings . ,warnings))))
               "Read Image Result"))
          (efrit-do--format-tool-result result "Read Image Result")))))

(efrit-define-simple-tool-handler efrit-do--handle-format-file "format_file"
  :require efrit-tool-format-file
  :required ("path")
  :fields ("path")
  :fn efrit-tool-format-file
  :label "Format File Result")

;;; Beads issue tracking tools

(defun efrit-do--handle-beads-ready (tool-input)
  "Handle beads_ready tool to get ready work (unblocked issues)."
  (require 'efrit-tool-beads)
  (let ((args (when (hash-table-p tool-input)
                (let ((ht (make-hash-table :test 'equal)))
                  (when-let* ((limit (gethash "limit" tool-input)))
                    (puthash "limit" limit ht))
                  (when-let* ((priority (gethash "priority" tool-input)))
                    (puthash "priority" priority ht))
                  (when-let* ((assignee (gethash "assignee" tool-input)))
                    (puthash "assignee" assignee ht))
                  (if (hash-table-empty-p ht) nil ht)))))
    (efrit-tool-beads-ready args)))

(defun efrit-do--handle-beads-create (tool-input)
  "Handle beads_create tool to create a new issue."
  (require 'efrit-tool-beads)
  (or (efrit-do--validate-hash-table tool-input "beads_create")
      (efrit-do--validate-required tool-input "beads_create" "title")
      (let* ((title (gethash "title" tool-input))
             (args (when (hash-table-p tool-input)
                     (let ((ht (make-hash-table :test 'equal)))
                       (when-let* ((type (gethash "type" tool-input)))
                         (puthash "type" type ht))
                       (when-let* ((priority (gethash "priority" tool-input)))
                         (puthash "priority" priority ht))
                       (when-let* ((description (gethash "description" tool-input)))
                         (puthash "description" description ht))
                       (when-let* ((acceptance (gethash "acceptance" tool-input)))
                         (puthash "acceptance" acceptance ht))
                       (if (hash-table-empty-p ht) nil ht)))))
        (efrit-tool-beads-create title args))))

(defun efrit-do--handle-beads-update (tool-input)
  "Handle beads_update tool to update an issue."
  (require 'efrit-tool-beads)
  (or (efrit-do--validate-hash-table tool-input "beads_update")
      (efrit-do--validate-required tool-input "beads_update" "id")
      (let* ((id (gethash "id" tool-input))
             (args (when (hash-table-p tool-input)
                     (let ((ht (make-hash-table :test 'equal)))
                       (when-let* ((status (gethash "status" tool-input)))
                         (puthash "status" status ht))
                       (when-let* ((priority (gethash "priority" tool-input)))
                         (puthash "priority" priority ht))
                       (when-let* ((assignee (gethash "assignee" tool-input)))
                         (puthash "assignee" assignee ht))
                       (when-let* ((description (gethash "description" tool-input)))
                         (puthash "description" description ht))
                       (if (hash-table-empty-p ht) nil ht)))))
        (efrit-tool-beads-update id args))))

(defun efrit-do--handle-beads-close (tool-input)
  "Handle beads_close tool to close an issue."
  (require 'efrit-tool-beads)
  (or (efrit-do--validate-hash-table tool-input "beads_close")
      (efrit-do--validate-required tool-input "beads_close" "id")
      (let* ((id (gethash "id" tool-input))
             (reason (gethash "reason" tool-input)))
        (efrit-tool-beads-close id reason))))

(defun efrit-do--handle-beads-list (tool-input)
  "Handle beads_list tool to list issues with optional filtering."
  (require 'efrit-tool-beads)
  (let ((args (when (hash-table-p tool-input)
                (let ((ht (make-hash-table :test 'equal)))
                  (when-let* ((status (gethash "status" tool-input)))
                    (puthash "status" status ht))
                  (when-let* ((priority (gethash "priority" tool-input)))
                    (puthash "priority" priority ht))
                  (when-let* ((type (gethash "type" tool-input)))
                    (puthash "type" type ht))
                  (when-let* ((assignee (gethash "assignee" tool-input)))
                    (puthash "assignee" assignee ht))
                  (when-let* ((limit (gethash "limit" tool-input)))
                    (puthash "limit" limit ht))
                  (if (hash-table-empty-p ht) nil ht)))))
    (efrit-tool-beads-list args)))

(defun efrit-do--handle-beads-show (tool-input)
  "Handle beads_show tool to show detailed issue information."
  (require 'efrit-tool-beads)
  (or (efrit-do--validate-hash-table tool-input "beads_show")
      (efrit-do--validate-required tool-input "beads_show" "id")
      (let* ((id (gethash "id" tool-input)))
        (efrit-tool-beads-show id))))

;;; Tool Name Aliases
;;
;; These handlers provide aliases for chat-mode tool names.
;; Canonical naming uses object_verb pattern (buffer_create, buffer_read).
;; Aliases accept verb_object pattern (create_buffer).
;; Both patterns work identically.  read_buffer is a tool of its own
;; since 0.35.0 (offered to the model, line ranges).

(defun efrit-do--handle-create-buffer-alias (tool-input)
  "Alias handler for create_buffer (canonical: buffer_create).
TOOL-INPUT contains name, content, and optional mode fields."
  (require 'efrit-tool-edit-buffer)
  (or (efrit-do--validate-hash-table tool-input "create_buffer")
      (efrit-do--validate-required tool-input "create_buffer" "name")
      (let* ((name (gethash "name" tool-input))
             (content (gethash "content" tool-input ""))
             (mode (gethash "mode" tool-input))
             (read-only (gethash "read-only" tool-input))
             (args `((name . ,name)
                     ,@(when content `((content . ,content)))
                     ,@(when mode `((mode . ,mode)))
                     ,@(when read-only `((read-only . ,read-only))))))
        (format "\n[%s]" (efrit-tool-create-buffer args)))))

(defun efrit-do--handle-edit-buffer-alias (tool-input)
  "Alias handler for edit_buffer.
TOOL-INPUT contains buffer, text, position, and optional replace fields."
  (require 'efrit-tool-edit-buffer)
  (or (efrit-do--validate-hash-table tool-input "edit_buffer")
      (efrit-do--validate-required tool-input "edit_buffer" "buffer")
      (let* ((buffer (gethash "buffer" tool-input))
             (text (gethash "text" tool-input ""))
             (position (gethash "position" tool-input "end"))
             (replace (gethash "replace" tool-input))
             (from-pos (gethash "from-pos" tool-input))
             (to-pos (gethash "to-pos" tool-input))
             (args `((buffer . ,buffer)
                     (text . ,text)
                     ,@(when position `((position . ,(if (stringp position)
                                                          (intern position)
                                                        position))))
                     ,@(when replace `((replace . ,replace)))
                     ,@(when from-pos `((from-pos . ,from-pos)))
                     ,@(when to-pos `((to-pos . ,to-pos))))))
        (format "\n[%s]" (efrit-tool-edit-buffer args)))))

(declare-function efrit-tool-read-buffer-refresh "efrit-tool-edit-buffer" (buffer wanted))
(declare-function efrit-sandbox-check-buffer-read "efrit-sandbox" (buffer &optional tool detail))

(defun efrit-do--handle-read-buffer (tool-input)
  "Handle read_buffer: a buffer's text by name, whole or by line range.
TOOL-INPUT has buffer (required) and optional start_line and end_line
\(1-indexed, inclusive), and refresh (revert the buffer from its file
first, `efrit-tool-read-buffer-refresh').  The read passes the
sandbox's buffer check in `efrit-tool-read-buffer'.  A hidden chat-mode alias until 0.35.0, with
character positions; the model needs lines, as read_file gives them."
  (require 'efrit-tool-edit-buffer)
  (or (efrit-do--validate-hash-table tool-input "read_buffer")
      (efrit-do--validate-required tool-input "read_buffer" "buffer")
      (let* ((name (gethash "buffer" tool-input))
             (buf (get-buffer name))
             (start-line (gethash "start_line" tool-input))
             (end-line (gethash "end_line" tool-input)))
        (if (not buf)
            (format "\n[Error: no buffer named %s]" name)
          (let* ((refreshed (efrit-tool-read-buffer-refresh buf (gethash "refresh" tool-input)))
                 (total (with-current-buffer buf (count-lines (point-min) (point-max))))
                 (first (if (integerp start-line) (max 1 start-line) 1))
                 (last (if (integerp end-line) (min total (max first end-line)) total))
                 (bounds (with-current-buffer buf
                           (save-excursion
                             (save-restriction
                               (widen)
                               (goto-char (point-min))
                               (forward-line (1- first))
                               (let ((from (point)))
                                 (forward-line (- last first))
                                 (cons from (line-end-position)))))))
                 (text (efrit-tool-read-buffer `((buffer . ,buf) (start . ,(car bounds)) (end . ,(cdr bounds))))))
            (format "\n[Buffer %s, lines %d-%d of %d%s]\n%s" (buffer-name buf) first last total (or refreshed "") text))))))

(defun efrit-do--handle-buffer-info-alias (tool-input)
  "Alias handler for buffer_info.
TOOL-INPUT contains buffer name to get info about."
  (require 'efrit-tool-edit-buffer)
  (or (efrit-do--validate-hash-table tool-input "buffer_info")
      (efrit-do--validate-required tool-input "buffer_info" "buffer")
      (let* ((buffer (gethash "buffer" tool-input))
             (args `((buffer . ,buffer) (commands . ,(gethash "commands" tool-input))))
             (result (efrit-tool-buffer-info args)))
        ;; the alist as JSON, as the other read tools answer; the old
        ;; "[((name . …))]" print was hard for the model to read
        (if (stringp result)
            (format "\n[%s]" result)
          (efrit-do--format-tool-result result "Buffer Info")))))

(defun efrit-do--handle-editor-state (tool-input)
  "Handle editor_state: return the editor-context snapshot.
TOOL-INPUT may name a BUFFER; otherwise the user's working buffer is
used (see `efrit-context-target-buffer')."
  (require 'efrit-context-sources)
  (require 'efrit-sandbox)
  (let* ((name (and (hash-table-p tool-input) (gethash "buffer" tool-input)))
         (buf (if (and name (not (string-empty-p name)))
                  (or (get-buffer name)
                      (error "No buffer named %s" name))
                (efrit-context-target-buffer))))
    ;; A named buffer may visit a file outside the project; the default
    ;; target buffer is always allowed by the buffer rules.
    (when (and name (not (string-empty-p name)))
      (efrit-sandbox-check-buffer-read buf "editor_state"))
    (or (efrit-context-snapshot buf)
        "<editor-context>\n(no context sources enabled)\n</editor-context>")))

(defun efrit-do--handle-get-context-alias (_tool-input)
  "Alias handler for get_context.
Returns Emacs context information (current buffer, point, etc.)."
  (format "\n[%s]" (efrit-tools-get-context)))

;;; Display Hint Handler
;;
;; Controls how tool results are displayed in the agent buffer.

(defun efrit-do--handle-display-hint (tool-input)
  "Handle display_hint tool call.
TOOL-INPUT is a hash table with keys:
  tool_use_id (required): ID of the tool call to modify
  summary (required): Summary text to display when collapsed
  render_type (optional): text, diff, elisp, json, shell, grep, markdown, error
  auto_expand (optional): whether to auto-expand (boolean)
  importance (optional): normal, success, warning, error
  annotations (optional): array of {line, note} objects"
  (require 'efrit-agent-tools)
  (require 'efrit-agent-core)
  
  (condition-case err
      (let* ((tool-use-id (gethash "tool_use_id" tool-input))
             (summary (gethash "summary" tool-input))
             (render-type (gethash "render_type" tool-input))
             (auto-expand (gethash "auto_expand" tool-input))
             (importance (gethash "importance" tool-input))
             (annotations (gethash "annotations" tool-input))
             ;; the buffer of the session whose tool this is, not "the" one
             (agent-buffer (or (and (bound-and-true-p efrit-repl-loop--tool-session)
                                    (efrit-repl-session-buffer efrit-repl-loop--tool-session))
                               (and (boundp 'efrit-agent-buffer-name)
                                    (get-buffer efrit-agent-buffer-name)))))
        
        ;; Validate required parameters
        (unless tool-use-id
          (error "display_hint requires tool_use_id parameter"))
        (unless summary
          (error "display_hint requires summary parameter"))
        
        ;; Convert string parameters to symbols if needed
        (when (stringp importance)
          (setq importance (intern importance)))
        (when (stringp render-type)
          (setq render-type (intern render-type)))
        
        ;; Apply the display hint (only works in agent buffer context)
        (if (and (fboundp 'efrit-agent--apply-display-hint) agent-buffer)
            (with-current-buffer agent-buffer
              (efrit-agent--apply-display-hint tool-use-id summary render-type auto-expand importance annotations))
          ;; If not in agent buffer context, just return a message
          (format "\n[Display hint would apply to %s: %s]" tool-use-id summary)))
    
    (error
     (format "\n[Error in display_hint: %s]" (error-message-string err)))))

(provide 'efrit-do-handlers)

;;; efrit-do-handlers.el ends here
