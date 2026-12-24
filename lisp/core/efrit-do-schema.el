;;; efrit-do-schema.el --- The catalog of built-in tools -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Free Software Foundation, Inc.

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.34.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai
;; URL: https://github.com/stevey/efrit

;;; Commentary:
;;
;; Every tool efrit offers the model, one `efrit-deftool' each
;; (efrit-tool-spec.el).  A definition carries what used to live in
;; three tables: the schema the model reads, the handler the
;; dispatcher calls with the argument shape it wants, and the
;; permission class the reviewer and the consent policy go by.  The
;; schema vector the API sends is `efrit-tool-specs-schema'; this
;; file's `efrit-do--get-current-tools-schema' adds the budget hints
;; and the tools other packages registered.
;;
;; Tool Naming Convention:
;;
;; CANONICAL: object_verb pattern (e.g., buffer_create, file_read, vcs_diff)
;; ALIASES: verb_object pattern (e.g., create_buffer, read_file) also work
;;
;; The aliases are hidden definitions at the end of this file: the
;; dispatcher knows them, the model is not offered them.

;;; Code:

(require 'cl-lib)
(require 'efrit-tool-spec)
(require 'efrit-tool-registry)

;; Forward declarations for optional budget integration
(declare-function efrit-budget-remaining "efrit-budget")
(declare-function efrit-budget-format-warning "efrit-budget")

;;; Budget Hints for Tool Schemas
;;
;; These functions modify tool descriptions dynamically based on remaining
;; context budget, giving Claude guidance on how much data tools can return.

(defvar efrit-do--budget-hints-alist
  '(("project_files" . "Budget allows ~%d files.")
    ("search_content" . "Budget allows ~%d matches with context.")
    ("read_file" . "Budget allows ~%d KB of file content.")
    ("vcs_log" . "Budget allows ~%d commits.")
    ("vcs_diff" . "Budget allows ~%d KB of diff output.")
    ("vcs_blame" . "Budget allows ~%d lines of blame output."))
  "Alist mapping tool names to budget hint templates.
Template uses %d for the calculated limit based on remaining budget.")

(defvar efrit-do--budget-item-sizes
  '(("project_files" . 100)      ; ~100 tokens per file entry
    ("search_content" . 200)     ; ~200 tokens per match with context
    ("read_file" . 285)          ; ~285 tokens per KB (1KB / 3.5 chars/token)
    ("vcs_log" . 150)            ; ~150 tokens per commit entry
    ("vcs_diff" . 285)           ; ~285 tokens per KB
    ("vcs_blame" . 50))          ; ~50 tokens per blame line
  "Alist mapping tool names to estimated tokens per item.
Used to calculate budget limits from remaining token budget.")

(defun efrit-do--budget-hint-for-tool (tool-name remaining-budget)
  "Generate budget hint for TOOL-NAME given REMAINING-BUDGET tokens.
Returns a hint string or nil if no hint applies."
  (when-let* ((template (alist-get tool-name efrit-do--budget-hints-alist nil nil #'string=))
              (item-size (alist-get tool-name efrit-do--budget-item-sizes nil nil #'string=))
              (limit (max 1 (floor (/ (float remaining-budget) item-size)))))
    (format template limit)))

(defun efrit-do--inject-budget-hints (schema budget)
  "Return copy of SCHEMA with budget hints injected into descriptions.
BUDGET is an efrit-budget struct from efrit-budget.el.
If BUDGET is nil, returns schema unchanged."
  (if (or (null budget)
          (not (fboundp 'efrit-budget-remaining)))
      schema
    (let ((remaining (efrit-budget-remaining budget)))
      (if (or (null remaining) (< remaining 5000))
          schema ; Don't modify if budget critically low or unknown
        (vconcat
         (mapcar
          (lambda (tool)
            (let* ((name (alist-get "name" tool nil nil #'string=))
                   (description (alist-get "description" tool nil nil #'string=))
                   (hint (efrit-do--budget-hint-for-tool name remaining)))
              (if hint
                  ;; Create a copy with modified description
                  (let ((new-tool (copy-tree tool)))
                    (setcdr (assoc "description" new-tool #'string=)
                            (concat description "\n\n[" hint "]"))
                    new-tool)
                tool)))
          schema))))))

(defun efrit-do--budget-warning-prompt (budget)
  "Generate budget warning string if BUDGET is low.
Returns nil if no warning needed, otherwise a warning string
suitable for prepending to system prompt."
  (when (and budget (fboundp 'efrit-budget-format-warning))
    (efrit-budget-format-warning budget)))

;;; The catalog
;;
;; Definition order is the order the model sees, and part of the request
;; prefix the API caches: add new tools at the end of their group, do
;; not reorder.

(efrit-deftool "eval_sexp"
  :class exec :handler efrit-do--handle-eval-sexp :args :input-str
  :description "Evaluate Elisp inside the running Emacs, for what no other tool does: run a command, change state, open or arrange things, test Lisp. For complex multi-step tasks (3+ steps), use todo_write to track progress.

NOT for looking things up. A value, a definition, a buffer's text, a key, a search: live_state, symbol_info, read_buffer, key_bindings, buffer_scan answer those read-only, unreviewed and without a grant; eval_sexp is an exec call the reviewer reads every time. Reach for it when the task CHANGES something or runs a command.

EXAMPLES:
- Open files: (find-file \"/path/to/file.txt\")
- Open all images: (dolist (f (directory-files-recursively \"~/Pictures\" \"\\\\.\\\\(?:png\\\\|jpe?g\\\\)$\")) (find-file f))
- Create buffer: (switch-to-buffer (get-buffer-create \"*My Buffer*\"))
- Edit text: (with-current-buffer \"file.txt\" (goto-char (point-min)) (insert \"Hello\"))
- Navigate: (goto-line 50) or (goto-char (point-max))
- Search: (re-search-forward \"pattern\" nil t)

NEVER call synchronous user-input functions (read-string, y-or-n-p, yes-or-no-p, completing-read, read-char, etc.) - they freeze all of Emacs and are rejected with an error. To ask the user something, use the request_user_input tool instead."
  :params ((expr string "The Elisp expression to evaluate" :required t)))

(efrit-deftool "run_program"
  :class exec :handler efrit-do--handle-run-program :args :tool-input
  :description "Run ONE external program with an argument array, no shell. Prefer this over shell_exec for any single command: the user is asked about the program name alone, so a grant on it covers every later call, and there is no quoting, redirection or substitution to get wrong. Output (stdout and stderr) and the exit code come back; do the filtering, counting and looping yourself or in eval_sexp. Use stdin to feed input instead of `echo X | prog'. Give a longer timeout for slow programs.

EXAMPLES:
- {\"program\": \"tmux\", \"args\": [\"-L\", \"t\", \"list-keys\", \"-T\", \"prefix\"]}
- {\"program\": \"git\", \"args\": [\"status\", \"--short\"]}
- {\"program\": \"python3\", \"args\": [\"-\"], \"stdin\": \"print(2+2)\"}

NOT for searching, listing or reading files: use search_content, project_files, file_info, read_file (no permission prompt). NOT for Emacs operations: use eval_sexp."
  :params ((program string "Executable name (looked up in PATH) or path" :required t)
           (args (array string) "Arguments, one array element each, unquoted")
           (stdin string "Text written to the program's standard input")
           (timeout integer "Seconds before the program is killed (default 10, max 120)")))

(efrit-deftool "shell_exec"
  :class exec :handler efrit-do--handle-shell-exec :args :input-str
  :description "Execute a shell command line and return the result. ONLY when the user asked for the shell, or the line needs the shell itself (a pipeline between two programs the model cannot replace, a glob the program must receive expanded). For one program, use run_program: it asks the user less. NOT for searching, listing or reading files: use search_content, project_files, file_info, read_file (no permission prompt; a shell line asks the user). Avoid redirection, substitution, loops and `eval': each makes the line one the user must read and approve by hand.

EXAMPLES:
- Pipelines between programs: \"ps aux | grep emacs\"
- Build systems that want a shell: \"make build\"

DO NOT USE for Emacs operations like opening files - use eval_sexp instead."
  :params ((command string "The shell command to execute" :required t)))

(efrit-deftool "buffer_create"
  :class write :handler efrit-do--handle-buffer-create :args :tool-input
  :description "Create a read-only report buffer for output too long for the conversation. Not shown automatically: the user opens it from the tool row. Short results belong in your reply instead."
  :params ((name string "Buffer name (e.g. '*efrit-report: Files*')" :required t)
           (content string "Buffer content" :required t)
           (mode string "Optional major mode (e.g. 'markdown-mode', 'org-mode')")))

(efrit-deftool "format_file_list"
  :class control :handler efrit-do--handle-format-file-list :args :tool-input
  :description "Format content as a markdown file list with bullet points."
  :params ((content string "Raw content to format as file list" :required t)))

(efrit-deftool "format_todo_list"
  :class control :handler efrit-do--handle-format-todo-list :args :tool-input
  :description "Format TODO list with optional sorting."
  :params ((sort_by (enum "status" "priority") "Optional sorting criteria")))

(efrit-deftool "display_in_buffer"
  :class write :handler efrit-do--handle-display-in-buffer :args :both
  :description "Display content in a specific buffer. The buffer is erased first, so name a new buffer or one efrit created; a buffer the user visits is refused."
  :params ((buffer_name string "Buffer name" :required t)
           (content string "Content to display" :required t)
           (window_height number "Optional window height")))

(efrit-deftool "session_complete"
  :class control :handler efrit-do--handle-session-complete :args :tool-input
  :description "Mark the current session as complete with a final result message."
  :params ((message string "Completion message summarizing what was accomplished" :required t)))

(efrit-deftool "todo_write"
  :class control :handler efrit-do--handle-todo-write :args :tool-input
  :description "PROACTIVE TASK TRACKING - Use this tool to give the user visibility into your progress.

YOU MUST USE THIS TOOL WHEN:
1. Task requires 3+ distinct steps or operations
2. User gives you multiple things to do (numbered list, comma-separated, etc.)
3. You need to explore/investigate before implementing
4. Task involves iterating over multiple files, functions, or items
5. Task could take multiple API turns to complete

RECOGNIZE THESE PATTERNS:
- 'Fix all the X in Y' → Multiple fixes = use todo_write
- 'Update A, B, and C' → Multiple items = use todo_write
- 'Refactor the X system' → Large change = use todo_write
- 'Find and fix' → Investigation + fixing = use todo_write
- 'Add X to all Y files' → Iteration = use todo_write

DO NOT USE for:
- Single eval_sexp operations (open file, navigate, simple edit)
- Pure questions that need no Emacs operations
- Tasks completable in 1-2 tool calls

Each TODO item requires:
- content: Imperative form (e.g., 'Fix the bug in auth.el')
- status: pending | in_progress | completed
- activeForm: Present continuous (e.g., 'Fixing the bug in auth.el')

WORKFLOW:
1. Call todo_write with ALL planned tasks at start (first task in_progress)
2. After each task completes, call todo_write to mark it completed and set next in_progress
3. When all done, call session_complete

IMPORTANT: Only ONE task in_progress at a time. Mark complete IMMEDIATELY after finishing."
  :params ((todos (array (object (content string "Task in imperative form (e.g., 'Fix the bug')" :required t) (status (enum "pending" "in_progress" "completed") "Task status" :required t) (activeForm string "Task in present continuous (e.g., 'Fixing the bug')" :required t))) "The complete TODO list" :required t)))

(efrit-deftool "glob_files"
  :class read :handler efrit-do--handle-glob-files :args :tool-input
  :description "Get list of files matching a pattern. INFORMATIONAL ONLY - does not open files. Use results with eval_sexp to perform actions.

EXAMPLES:
- Find images: pattern=\"~/Pictures\" extension=\"png,jpg,jpeg\"
- Find code files: pattern=\"~/project/src\" extension=\"py,js,ts\"
- Find all files: pattern=\"~/Documents\" extension=\"*\""
  :params ((pattern string "Directory path to search (supports ~ expansion)" :required t)
           (extension string "File extensions to match (comma-separated, or * for all)" :required t)
           (recursive boolean "Whether to search subdirectories (default: true)")))

(efrit-deftool "request_user_input"
  :class control :handler efrit-do--handle-request-user-input :args :tool-input
  :description "Pause execution and ask the user a question. Use this when you need clarification, confirmation, or a choice from the user before proceeding. The session will pause until the user responds.

EXAMPLES:
- Clarification: \"Which file do you want me to modify: config.el or init.el?\"
- Confirmation: \"This will delete 15 files. Proceed?\" with options [\"Yes\", \"No\"]
- Choice: \"How should I format the output?\" with options [\"Table\", \"List\", \"JSON\"]

IMPORTANT: After calling this tool, the session pauses. You will receive the user's response in the next API call continuation.

RULES: (1) If the user answers with a question of their own, answer it in text BEFORE asking again; a repeated ask without an answer is refused. (2) Never put choices in a final message as prose (\"1. ... 2. ... Which one?\"): the user gets no option list. Choices always go through this tool, with the options list. (3) Options are things only the user can decide; do not offer a plan you have already chosen as three variants of itself. (4) For a set the user picks several from (which items to adopt, which files to include), pass multi=true: the user gets toggles and RET, and the answer lists the chosen options separated by \"; \". Never ask the user to type numbers. (5) The user can always type an answer in place of an option, or edit an option and send that: an answer that matches no option is the user's own words."
  :params ((question string "The question to ask the user" :required t)
           (options (array string) "Optional list of choices. If provided, user picks one (or several with multi). If omitted, user provides free-form input.")
           (multi boolean "The user may choose several options (toggles + RET); the answer lists them separated by \"; \"")))

(efrit-deftool "confirm_action"
  :class control :handler efrit-do--handle-confirm-action :args :tool-input
  :description "Request explicit user confirmation before a destructive or important operation. Use this INSTEAD of request_user_input when confirming a specific action.

SEVERITY LEVELS:
- info: Simple y/n prompt for low-risk confirmations
- warning: Yellow highlighting, shows details list, uses completing-read
- danger: Red highlighting, requires typing 'yes' explicitly (not just y/n)

EXAMPLES:
- Delete files: action=\"Delete 15 files permanently\" severity=\"danger\" details=[\"file1.txt\",...]
- Modify config: action=\"Update production config\" severity=\"warning\"
- Create directory: action=\"Create src/utils/ directory\" severity=\"info\"

The session PAUSES until the user responds, however long that takes; there is no timeout. If the result is an error, the prompt itself failed; the action was never started."
  :params ((action string "Short description of what will happen" :required t)
           (details (array string) "Optional list of specific items affected (files, settings, etc.)")
           (severity (enum "info" "warning" "danger") "Severity level: info (y/n), warning (highlighting), danger (type 'yes')")
           (options (array string) "Custom choices (default: ['Yes', 'No']). The first option is the affirmative one: confirmed is true when the user chooses it")))

(efrit-deftool "checkpoint"
  :class write :handler efrit-do--handle-checkpoint :args :tool-input
  :description "Create a restore point before risky operations. Uses git stash internally.

EXAMPLES:
- Before refactoring: checkpoint description=\"Before refactoring auth module\"
- Before bulk changes: checkpoint description=\"Before renaming all variables\"

Returns checkpoint_id which can be used with restore_checkpoint to undo changes."
  :params ((description string "What operation we're about to do (required)" :required t)))

(efrit-deftool "restore_checkpoint"
  :class write :handler efrit-do--handle-restore-checkpoint :args :tool-input
  :description "Restore from a previous checkpoint created by the checkpoint tool.

EXAMPLES:
- Undo all changes: restore_checkpoint checkpoint_id=\"efrit-20251125-123456-abc123\"
- Keep checkpoint after restore: restore_checkpoint checkpoint_id=\"...\" keep_checkpoint=true

If the refactoring went wrong, this undoes all changes back to the checkpoint."
  :params ((checkpoint_id string "ID of checkpoint to restore (required)" :required t)
           (keep_checkpoint boolean "If true, don't delete checkpoint after restore (default: false)")))

(efrit-deftool "list_checkpoints"
  :class read :handler efrit-do--handle-list-checkpoints :args :none
  :description "List all available checkpoints. Shows checkpoint IDs, descriptions, and creation times.")

(efrit-deftool "delete_checkpoint"
  :class write :handler efrit-do--handle-delete-checkpoint :args :tool-input
  :description "Delete a checkpoint without restoring it. Use when you're satisfied with changes and don't need the safety net."
  :params ((checkpoint_id string "ID of checkpoint to delete (required)" :required t)))

(efrit-deftool "show_diff_preview"
  :class control :handler efrit-do--handle-show-diff-preview :args :tool-input
  :description "Show the user proposed changes in a diff view before applying them. Use this when you want to preview multiple file changes and let the user approve, reject, or selectively apply them.

EXAMPLES:
- Refactoring: Show all files that will change before renaming a function
- Code generation: Preview new files before creating them
- Bulk edits: Show diff of all affected files before making changes

The user sees a unified diff view and can:
- Approve all changes
- Reject all changes
- In selective mode: Choose which changes to apply
- Edit a change in ediff before approving. Then the result's user_edits lists {index, file, new_content}: apply THAT new_content for those changes, not your proposal.

IMPORTANT: Session PAUSES until user responds."
  :params ((changes (array (object (file string) (old_content string) (new_content string))) "List of changes. Each has: file (path), old_content (current, or null for new file), new_content (proposed, or null for deletion)" :required t)
           (description string "What these changes accomplish")
           (apply_mode (enum "all_or_nothing" "selective") "all_or_nothing (default): approve/reject all. selective: user picks which changes")))

(efrit-deftool "xref_references"
  :class read :handler efrit-do--handle-xref-references :args :tool-input
  :description "Where a symbol is used, through the xref backend of the file's buffer (eglot, lsp-mode, etags, the elisp backend: whatever the user runs). Results are file:line: summary. Give file and line so the backend resolves the symbol in scope. Read-only."
  :params ((symbol string "The identifier" :required t)
           (file string "File whose backend answers (default: the user's buffer)")
           (line integer "1-based line to place point at first")
           (column integer "0-based column")))

(efrit-deftool "xref_apropos"
  :class read :handler efrit-do--handle-xref-apropos :args :tool-input
  :description "Definitions whose names match a pattern, through the xref backend (words for elisp and LSP, a regexp for etags). Read-only."
  :params ((pattern string :required t)
           (file string "File whose backend answers (default: the user's buffer)")))

(efrit-deftool "imenu_symbols"
  :class read :handler efrit-do--handle-imenu-symbols :args :tool-input
  :description "The definitions of a file as its major mode's imenu sees them: name, kind, 1-based line. Cheap structure for any language. Read-only."
  :params ((file string "Default: the user's buffer")))

(efrit-deftool "treesit_info"
  :class read :handler efrit-do--handle-treesit-info :args :tool-input
  :description "The tree-sitter syntax node at a position (type, field, line range, text), its ancestors and named children; or the whole tree to depth 20 with whole_tree. Needs a *-ts-mode buffer. Read-only."
  :params ((file string)
           (line integer "1-based (default: point)")
           (column integer "0-based")
           (ancestors integer "How many parents to list (default 3)")
           (children boolean "List the named children (default true)")
           (whole_tree boolean "The whole tree instead")))

(efrit-deftool "surrounding_context"
  :class read :handler efrit-do--handle-surrounding-context :args :tool-input
  :description "The definition(s) enclosing a line of a file, whole, from tree-sitter: the function at depth 1, its class or module too at depth 2. Cheaper than read_file for what is around a place. Needs a grammar for the file's language. Read-only."
  :params ((file string :required t)
           (line integer "1-based" :required t)
           (depth integer "How many enclosing definitions (default 1, at most 3)")))

(efrit-deftool "show_location"
  :class read :handler efrit-do--handle-show-location :args :tool-input
  :description "Show the user a place in a file: open it in a window (focus stays here) and highlight the range for a moment. Prefer start_text/end_text anchors (they survive line drift); line/end_line as a fallback. Use it to point at what you are talking about."
  :params ((file string :required t)
           (start_text string "Exact text where the range starts")
           (end_text string "Exact text where it ends (searched after start_text)")
           (line integer "1-based, when no start_text")
           (end_line integer)))

(efrit-deftool "show_ui_element"
  :class read :handler efrit-do--handle-show-ui-element :args :tool-input
  :description "Point at a piece of the user's screen: flash the mode line, header line or tab line of a window (by buffer name) for two seconds and return where it is in frame pixels. Use it instead of describing a location in words (\"the arc on row 2 next to the status word\"), and when a user's screenshot shows a window line, to confirm which one you mean before acting. A screenshot the user attaches with /shot comes with a LAYOUT block: window rectangles and the constructs of each line; read it before asking which element they meant."
  :params ((buffer string "Name of the buffer whose window line to flash" :required t)
           (element (enum "mode-line" "header-line" "tab-line") "Default mode-line")))

(efrit-deftool "get_last_error"
  :class read :handler efrit-do--handle-get-last-error :args :tool-input
  :description "The user's recent command errors in this Emacs (message, condition, command, buffer, backtrace frame summary), newest first. Use this when the user asks why something just failed, before reproducing anything. Read-only."
  :params ((count integer "How many (default 1)")))

(efrit-deftool "web_search"
  :class net :handler efrit-do--handle-web-search :args :tool-input
  :description "Search the web for documentation, solutions, and examples. Use this when you need to look up information, find how to do something in Emacs, or research a problem.

EXAMPLES:
- Documentation: query=\"emacs company-mode configuration\"
- How-to: query=\"how to parse json in elisp\"
- Site-specific: query=\"magit stage hunks\" site=\"emacs.stackexchange.com\"

PRIVACY: Search queries are sent to an external search engine.
Do not include sensitive user data in queries.

RATE LIMITED: Max 10 searches per session by default.
REQUIRES USER CONSENT on first use in session."
  :params ((query string "Search terms (required)" :required t)
           (site string "Optional site restriction (e.g., 'emacs.stackexchange.com')")
           (max_results number "Maximum results to return (default: 5)")
           (type (enum "general" "docs" "code") "Search type hint (default: general)")))

(efrit-deftool "fetch_url"
  :class net :handler efrit-do--handle-fetch-url :args :tool-input
  :description "Retrieve content from a specific URL. Use this to fetch documentation pages, README files, or other web content found via web_search.

EXAMPLES:
- Fetch docs: url=\"https://www.gnu.org/software/emacs/manual/html_node/elisp/index.html\"
- GitHub README: url=\"https://raw.githubusercontent.com/user/repo/main/README.md\" format=\"text\"
- Extract section: url=\"https://emacs.stackexchange.com/q/12345\" selector=\".answer\"

SECURITY: By default, only fetches from allowed domains (gnu.org, github.com, stackexchange.com, etc.).
Configure via efrit-fetch-url-security-level and efrit-fetch-url-allowed-domains."
  :params ((url string "URL to fetch (required)" :required t)
           (selector string "Optional CSS selector to extract specific content (#id, .class, or tag)")
           (format (enum "text" "markdown" "html") "Output format (default: markdown)")
           (max_length number "Max content length in chars (default: 50000)")))

(efrit-deftool "project_files"
  :class read :handler efrit-do--handle-project-files :args :tool-input
  :description "List files in the project directory. Uses git ls-files for git repos (fast, respects .gitignore), falls back to directory traversal otherwise.

EXAMPLES:
- List all: project_files (no args, shows project root)
- Filter by glob: project_files pattern=\"*.el\"
- Specific dir: project_files path=\"lisp/\"
- Include hidden: project_files include_hidden=true

Returns: File paths with metadata (size, mtime, relative paths)."
  :params ((path string "Directory to scan (default: project root)")
           (pattern string "Glob pattern filter (e.g., \"*.el\")")
           (max_depth number "Max directory depth (default: 5)")
           (include_hidden boolean "Include dotfiles (default: false)")
           (max_files number "Max files to return (default: 500)")
           (offset number "Pagination offset (default: 0)")))

(efrit-deftool "search_content"
  :class read :handler efrit-do--handle-search-content :args :tool-input
  :description "Search for content across the codebase. Uses ripgrep when available for best performance.

EXAMPLES:
- Simple search: search_content pattern=\"defun my-function\"
- Regex search: search_content pattern=\"defun.*test\" is_regex=true
- Filter files: search_content pattern=\"TODO\" file_pattern=\"*.el\"
- Case sensitive: search_content pattern=\"MyClass\" case_sensitive=true

Returns: Matches with file path, line number, column, content, and context lines."
  :params ((pattern string "Search pattern (required)" :required t)
           (is_regex boolean "Treat pattern as regex (default: false)")
           (path string "Search scope directory (default: project root)")
           (file_pattern string "Glob filter for files (e.g., \"*.el\")")
           (context_lines number "Lines before/after match (default: 2)")
           (max_results number "Max results (default: 50)")
           (case_sensitive boolean "Case sensitive search (default: false)")
           (offset number "Pagination offset (default: 0)")))

(efrit-deftool "load_project_file"
  :class exec :handler efrit-do--handle-load-project-file :args :tool-input
  :description "Load one Emacs Lisp source file of THIS project into the running Emacs (the source, never a stale .elc). Use it after editing a .el file so the new definitions are live, and before run_ert for a test file. This is the in-process route: eval_sexp refuses `load', and a separate `emacs --batch' is refused too. Returns the features provided."
  :params ((path string "A .el file under the project root" :required t)))

(efrit-deftool "run_ert"
  :class exec :handler efrit-do--handle-run-ert :args :tool-input
  :description "Run ERT tests in the running Emacs and return counts plus the failing tests' messages. selector is a regexp on test names (default: every loaded test) or a list of names. Load the test file first with load_project_file. Prefer this over any emacs --batch: it runs here, now, with the user's libraries."
  :params ((selector string "Regexp on test names, or \"t\" for all")))

(efrit-deftool "reproduce_command"
  :class exec :handler efrit-do--handle-reproduce-command :args :tool-input
  :description "Reproduce an error the user reports from a key or command: runs the command (call-interactively, in the user's buffer) or a form, with the backtrace captured at the point of the signal, as toggle-debug-on-error would show it. Returns error, condition, data and the real frames. Use it FIRST when the user says 'X gives an error' and names or implies the command (look the key up with eval_sexp (key-binding (kbd \"<f3>\")) if needed); get_last_error is the recorded summary, this is the live reproduction. Exec class: reviewed like eval_sexp. Commands that prompt in the minibuffer cannot be driven; pass form with the arguments spelled out instead."
  :params ((command string "Interactive command name, e.g. tzz/transient/context")
           (form string "A Lisp form to evaluate instead of a command")
           (buffer string "Buffer to run in (default: the user's buffer)")))

(efrit-deftool "probe_command"
  :class exec :handler efrit-do--handle-probe-command :args :tool-input
  :description "Run a command (or any function) in a THROWAWAY buffer you set up, with named collaborators STUBBED, and see what it did: the value or error, every call each stub received (with arguments), the messages written, the buffer's text/point/mark after, other buffers changed. The buffer is killed afterwards; stubs are restored. Use it to verify behaviour instead of reasoning about it or asking the user: how an Embark action receives its target, what a command sends to efrit-submit, what a hook function inserts. Exec class, reviewed like eval_sexp. Synchronous user input is blocked (a prompting command fails, it does not hang): pass args to supply what the prompt would read. Stubs on efrit's own functions are refused.

EXAMPLES:
- probe_command command=\"tzz-efrit-explain-region\" args=[\"\\\"some text\\\"\"] stubs=[{\"symbol\":\"efrit-submit\",\"lambda\":\"(lambda (shown &optional api buffer) t)\"}]
- probe_command command=\"fill-paragraph\" text=\"a long line …\" point=1 mode=\"text-mode\"
- probe_command command=\"my-insert-date\" stubs=[{\"symbol\":\"current-time-string\",\"lambda\":\"(lambda (&rest _) \\\"Tue Jan 1 00:00:00 2030\\\")\"}]"
  :params ((command string "The command or function to run" :required t)
           (text string "Initial buffer contents (default empty)")
           (point integer "Point in the text, 1-based (default 1)")
           (mark integer "Mark position; given, the region is active")
           (mode string "Major mode to enable first, e.g. emacs-lisp-mode (default fundamental-mode)")
           (args (array string) "Lisp source of each argument; with args the function is applied, not called interactively")
           (stubs (array (object (symbol string :required t) (lambda string "Source of a lambda replacing the function for the run" :required t))) "Functions to replace for the run; every call is recorded")))

(efrit-deftool "project_outline"
  :class read :handler efrit-do--handle-project-outline :args :tool-input
  :description "Every top-level definition in the project's source files, by file, with line numbers (imenu). A few thousand tokens for a typical project; cached, so repeating it is free. Call it FIRST when a task spans files you have not read: it answers 'where is X' in one call, then read the two or three files whole. Read-only."
  :params ((path string "Directory (default: the project root)")
           (pattern string "Glob to keep only some files, e.g. *.el or lisp/interfaces/*")
           (max_files integer "Default 400")))

(efrit-deftool "symbol_info"
  :class read :handler efrit-do--handle-symbol-info :args :tool-input
  :description "Everything about one Emacs Lisp symbol in ONE call: kinds (function/command/macro/variable/user-option/face), signature, docstring, defining file and line, the definition's source text, the current value (in a buffer you name), default and standard values, advice, whether it is compiled, and (optionally) its callers. Read-only, not reviewed. Use this instead of search_content + read_file + eval_sexp probes of symbol-file/fboundp/describe-*.

EXAMPLES:
- symbol_info symbol=\"efrit-agent-spinner-mode-line-string\"
- symbol_info symbol=\"global-mode-string\" buffer=\"*scratch*\"
- symbol_info symbol=\"efrit-agent-buffers\" include_callers=true"
  :params ((symbol string "The symbol's name" :required t)
           (buffer string "Buffer whose binding of a variable is read (default: the user's buffer)")
           (include_source boolean "Include the definition's text (default true)")
           (include_callers boolean "Walk xref for callers (default false; slower)")))

(efrit-deftool "info_lookup"
  :class read :handler efrit-do--handle-info-lookup :args :tool-input
  :description "Which node of the Emacs manuals documents a term, from the indices of every Info manual (Emacs, Elisp, Gnus, Org, Tramp, auth, url, the installed GNU manuals…): concepts, variables, functions, keys, programs. Then read a node's text with manual= and node=. Faster and more reliable than searching source or guessing: the manual says what an option is for, what a feature needs, which commands go together. Read class, not reviewed.

EXAMPLES:
- info_lookup term=\"PDF\"
- info_lookup term=\"mailcap-user-mime-data\" kind=\"variable\" exact=true
- info_lookup manual=\"emacs\" node=\"Document View\""
  :params ((term string "Word, symbol or phrase to find in the indices")
           (kind (enum "concept" "variable" "function" "key" "program" "type") "Only entries of this index")
           (exact boolean "Only entries equal to term (default: containing it too)")
           (manual string "With node: the manual to read, e.g. emacs, elisp, gnus")
           (node string "With manual: the node whose text to return")))

(efrit-deftool "library_profile"
  :class read :handler efrit-do--handle-library-profile :args :tool-input
  :description "What an Emacs LIBRARY touches ON ITS OWN, before you call anything in it: the options that name its files and programs (with defaults), the state/config files it reads or writes, the programs it starts, the hosts it contacts, whether it prompts or reads auth-source, its hooks and requires. From a static index of the whole Emacs lisp tree (not loaded, not run). Use it before calling into mailcap, doc-view, tramp, package, url, epg, ispell, gnus, erc, eww… so you know what the sandbox will see and which option to set, instead of learning it from a denial. query= searches the index (\"pdf\", \"spell\", \"~/.authinfo\", \"mutool\") when you do not know the library's name. Read class, not reviewed.

EXAMPLES:
- library_profile library=\"mailcap\"
- library_profile library=\"doc-view\"
- library_profile query=\"pdf\""
  :params ((library string "Feature or file name, e.g. mailcap, doc-view, tramp-cache")
           (query string "Regexp over names, summaries, keywords, programs, files, hosts")))

(efrit-deftool "library_contract"
  :class read :handler efrit-do--handle-library-contract :args :tool-input
  :description "What to know BEFORE calling, wrapping or rebinding a function, from the definitions loaded in this Emacs, in ONE call: kind (command/macro/alias/autoload), signature and interactive spec, the author's declarations (interactive-only and its replacement, obsolete since/replacement, pure, side-effect-free, indent), the user options and variables the body reads or sets (a ! marks sets), the hooks it runs, advice on it now, the first paragraph of its docstring, what it depends on positionally (point, the region, the mark, the minibuffer, the current buffer), and its callers in the loaded code, the user's own files first. Read-only, not reviewed. Use it instead of reading a library file in slices: magit-status being interactive-only, git-link-commit reading the word at point, an Embark action's minibuffer injection are each one call here.

EXAMPLES:
- library_contract symbol=\"magit-status\"
- library_contract symbol=\"git-link-commit\"
- library_contract symbol=\"embark--mark-target\" include_callers=false"
  :params ((symbol string "The function's name" :required t)
           (include_callers boolean "List callers from the loaded code (default true)")))

(efrit-deftool "define_tool"
  :class write :handler efrit-tool-defs-handle-define :args :tool-input
  :description "Define a NEW TOOL for this project (or globally) from a JSON definition, so a routine you keep rebuilding from eval_sexp/shell_exec calls becomes one call the user approves once. The user sees the definition at the prompt and can edit it; it is written to .efrit/tools.json (scope project) or the global tools.json, and is available from your next call. Body kinds: elisp (ONE form evaluated with `input' bound to the call's input as an alist with string keys; runs exactly as eval_sexp runs: inspected, guarded, no synchronous user input) or template (a shell line with {{field}} placeholders filled, shell-quoted, from the input; runs as shell_exec runs). The class (read/write/exec/net) decides how the reviewer and the sandbox treat calls. Propose one when you notice yourself repeating a 2-4 call sequence, or when a [note: you ran … N times] appears in a result; say in one line what the tool will do before calling define_tool. Write class.

EXAMPLES:
- define_tool scope=\"project\" pattern=\"shell_exec(make) → eval_sexp(compilation-start)\" definition={\"name\":\"run_tests\",\"description\":\"Run make test; return the failing lines.\",\"class\":\"exec\",\"input_schema\":{\"type\":\"object\",\"properties\":{\"target\":{\"type\":\"string\",\"description\":\"make target (default test)\"}},\"required\":[]},\"body\":{\"kind\":\"template\",\"source\":\"make {{target}} 2>&1 | grep -E 'FAIL|Error' | head -40\"}}
- define_tool scope=\"global\" definition={\"name\":\"buffer_outline\",\"description\":\"The imenu outline of a buffer.\",\"class\":\"read\",\"input_schema\":{\"type\":\"object\",\"properties\":{\"buffer\":{\"type\":\"string\"}},\"required\":[\"buffer\"]},\"body\":{\"kind\":\"elisp\",\"source\":\"(with-current-buffer (alist-get \\\"buffer\\\" input nil nil #'equal) (mapcar #'car (imenu--make-index-alist t)))\"}}"
  :params ((definition object "The tool: name, description, class, input_schema, body {kind, source}" :required t)
           (scope (enum "project" "global") "Where it lives (default project)")
           (pattern string "The repeated call sequence this replaces, for the record")))

(efrit-deftool "undefine_tool"
  :class write :handler efrit-tool-defs-handle-undefine :args :tool-input
  :description "Remove a tool defined with define_tool, by name and scope. Write class."
  :params ((name string "The tool's name" :required t)
           (scope (enum "project" "global") "Where it lives (default project)")))

(efrit-deftool "list_tools"
  :class read :handler efrit-tool-defs-handle-list :args :tool-input
  :description "The tools the user and you defined with define_tool, with scope, class and origin. Call it before defining one, so you extend what exists instead of duplicating it.")

(efrit-deftool "live_state"
  :class read :handler efrit-do--handle-live-state :args :tool-input
  :description "Current values of named variables and the bound/fbound state of names, in one buffer. Names only: nothing is evaluated or called, so it is read-only and not reviewed. Use it for every 'what is X right now' instead of an eval_sexp of (list x y z).

EXAMPLE: live_state names=[\"global-mode-string\", \"header-line-format\", \"efrit-agent--thinking-label\"] buffer=\"*efrit-agent*\""
  :params ((names (array string) "Symbol names" :required t)
           (buffer string "Buffer whose bindings are read (default: the user's buffer)")))

(efrit-deftool "mode_line_report"
  :class read :handler efrit-do--handle-mode-line-report :args :tool-input
  :description "Every window's mode line, header line and tab line as rendered text, taken apart into the constructs they are made of, each named by the variable or (:eval FUNCTION) it came from; plus global-mode-string and mode-line-misc-info. Answers 'what is that thing in the mode line / header' by name in one call. Read-only.

EXAMPLE: mode_line_report buffer=\"*efrit-agent*\""
  :params ((frame (enum "selected" "all") "Windows of the selected frame (default) or all frames")
           (buffer string "Only windows showing this buffer")))

(efrit-deftool "key_bindings"
  :class read :handler efrit-do--handle-key-bindings :args :tool-input
  :description "Keys and keymaps, read without evaluating anything: what a key runs in a buffer and which map binds it (minor mode, local, global); where a command is bound, what it is remapped to, and its repeat-map with that map's bindings; the bindings of a keymap variable. Read-only, not reviewed. Use it instead of eval_sexp with key-binding, where-is-internal, lookup-key, (get CMD 'repeat-map) or map-keymap.

EXAMPLES:
- key_bindings key=\"C-x C-f\"  -> binding, bound_in
- key_bindings command=\"text-scale-increase\"  -> keys, repeat_map, repeat_map_bindings
- key_bindings keymap=\"org-mode-map\"  -> its direct bindings (prefixes named, not descended)"
  :params ((key string "A key description, as `kbd' reads it: \"C-x C-f\", \"<f3>\", \"M-x\"")
           (command string "A command name")
           (keymap string "A keymap variable's name")
           (buffer string "Buffer whose active maps answer (default: the user's buffer)")))

(efrit-deftool "buffer_list"
  :class read :handler efrit-do--handle-buffer-list :args :tool-input
  :description "The user's live buffers: name, file, remote (TRAMP host or false), size, major mode, modified, shown. Nothing is entered or read. Local buffers come first. RULE for remote buffers (the user's): consider local buffers first; then the NAMES of remote ones; only when a remote buffer is very likely the one that matters, ask the user (request_user_input) before reading it. Never sweep remote buffers with a search: each costs a round trip to the host and a grant prompt.

EXAMPLES:
- buffer_list pattern=\"report\\|adopt\"
- buffer_list  (everything; then buffer_scan or read_buffer on the ones that matter)"
  :params ((pattern string "Regexp on buffer and file names")
           (include_hidden boolean "Also names starting with a space (default false)")
           (max integer "Default 200")))

(efrit-deftool "buffer_info"
  :class read :handler efrit-do--handle-buffer-info-alias :args :tool-input
  :description "One buffer: file, major and minor modes, size, point, narrowing, remote host. With commands=true, the commands its local keymap binds (key, command, first doc line): learn a mode's own commands before driving it with eval_sexp. Read-only; passes the sandbox's buffer check.

EXAMPLES:
- buffer_info buffer=\"*Group*\" commands=true
- buffer_info buffer=\"init.el\""
  :params ((buffer string "Buffer name" :required t)
           (commands boolean "Also list the local keymap's commands (default false)")))

(efrit-deftool "buffer_scan"
  :class read :handler efrit-do--handle-buffer-scan :args :tool-input
  :description "Regexp matches with surrounding lines in one buffer, or in every live buffer whose name matches buffer_regexp. Read-only; each buffer passes the sandbox's buffer check. Use it instead of re-search-forward loops in eval_sexp: logs (*efrit-log*, *Messages*), the agent transcript, any buffer.

EXAMPLES:
- buffer_scan buffer=\"*efrit-log*\" pattern=\"sandbox: denied\" from_end=true max=5
- buffer_scan buffer_regexp=\"^\\\\*efrit\" pattern=\"kill.ring\" context=3"
  :params ((pattern string "Emacs regexp" :required t)
           (buffer string "Buffer name (default: the user's buffer)")
           (buffer_regexp string "Scan every live buffer whose name matches, instead of buffer")
           (context integer "Lines of context each side (default 2)")
           (max integer "Most matches returned (default 200)")
           (from_end boolean "Newest first: search from the end")
           (include_remote boolean "Under buffer_regexp, also scan buffers of remote files (default false: they are listed as skipped)")))

(efrit-deftool "read_file"
  :class read :handler efrit-do--handle-read-file :args :tool-input
  :description "Read files and return their contents with metadata. READ WHOLE FILES, SEVERAL AT ONCE: pass paths=[...] for every file the task touches in ONE call; the result holds them all under a token budget (default 40k), and a file that does not fit comes back as its outline (definitions with line numbers) so you read a range of it next. Do not read a file in 60-line windows: nine range reads of one file cost nine round trips where one whole read costs one.

EXAMPLES:
- The files of a feature, whole: read_file paths=[\"lisp/a.el\", \"lisp/b.el\", \"test/test-a.el\"]
- One file, whole: read_file path=\"lisp/efrit.el\"
- A range of a big file (after its outline): read_file path=\"init.el\" start_line=100 end_line=150

Returns: per file, content, size, line count; or the outline when over budget. Binary files return metadata only."
  :params ((path string "One file to read (or use paths)")
           (paths (array string) "Several files, whole, in one result")
           (budget integer "Token budget for a paths read (default 40000)")
           (start_line number "Start line (1-indexed, optional)")
           (end_line number "End line (inclusive, optional)")
           (encoding string "Encoding override (optional)")
           (max_size number "Max bytes to read (default: 100000)")))

(efrit-deftool "undo_edit"
  :class write :handler efrit-do--handle-undo-edit :args :tool-input
  :description "Undo the most recent edit to a specific file. Complementary to checkpoint/restore (which work at session level).

   WHEN TO USE:
   - You edited a file and want to revert just that file
   - After running tests and finding that a specific file's change broke things
   - You want to keep other files' changes but undo one file

   EXAMPLES:
   - Simple undo: undo_edit path=\"lisp/config.el\"

   IMPORTANT:
   - Reverts only the most recent edit to this file (not all changes in session)
   - Each undo_edit removes one version, so you can call it multiple times
   - Only works for files edited during this session
   - Returns remaining undo versions available

   WORKFLOW:
   1. Edit file with edit_file
   2. Run tests
   3. If this file's change failed: undo_edit path=\"file.el\"
   4. Try a different approach
   5. Edit file again if needed"
  :params ((path string "File path to undo (required)" :required t)))

(efrit-deftool "edit_file"
  :class write :handler efrit-do--handle-edit-file :args :tool-input
  :description "Make surgical edits to a file using find-and-replace. This is the PRIMARY tool for editing files - prefer this over eval_sexp for file modifications.

   EXAMPLES:
   - Simple replace: edit_file path=\"config.el\" old_str=\"old text\" new_str=\"new text\"
   - Replace all: edit_file path=\"code.el\" old_str=\"foo\" new_str=\"bar\" replace_all=true
   - Add context for uniqueness: Include surrounding lines in old_str if the text isn't unique

   IMPORTANT:
   - old_str must match EXACTLY (including whitespace and newlines)
   - By default, old_str must be unique in the file (use replace_all for multiple matches)
   - The file is saved automatically after editing
   - Returns a git-style diff showing the changes made
   - Automatically tracked for undo_edit - can revert edits if tests fail

   USE THIS TOOL INSTEAD OF eval_sexp for file edits - it's safer and shows diffs."
  :params ((path string "Absolute path to the file to edit (required)" :required t)
           (old_str string "Exact text to find and replace (required)" :required t)
           (new_str string "Text to replace old_str with (required)" :required t)
           (replace_all boolean "If true, replace all occurrences. Otherwise old_str must be unique (default: false)")))

(efrit-deftool "create_file"
  :class write :handler efrit-do--handle-create-file :args :tool-input
  :description "Create a new file with the given content. This is the PRIMARY tool for creating new files - prefer this over eval_sexp for file creation.

   EXAMPLES:
   - Create new file: create_file path=\"/path/to/new.el\" content=\"(provide 'new)\"
   - Overwrite existing: create_file path=\"config.el\" content=\"...\" overwrite=true

   IMPORTANT:
   - Path must be absolute
   - Parent directories are created automatically if needed
   - By default, will NOT overwrite existing files (use overwrite=true)
   - Returns a git-style diff showing the new content

   USE THIS TOOL INSTEAD OF eval_sexp for file creation - it's atomic and shows diffs.
   - show=true opens the new file in a window for the user (focus stays in the conversation). Use it for anything written FOR the user to read: a review, a report, notes. Never tell the user to open a file you could have shown."
  :params ((path string "Absolute path to the file to create (required)" :required t)
           (content string "Content to write to the file (required)" :required t)
           (overwrite boolean "If true, overwrite existing file. Otherwise fails if file exists (default: false)")
           (show boolean "Open the file in a window for the user after writing it (focus stays here)")))

(efrit-deftool "editor_state"
  :class read :handler efrit-do--handle-editor-state :args :tool-input
  :description "Snapshot of where the user is in Emacs: current buffer, file, mode, point (line/column), active region, diagnostics on the current line, project root, other visible buffers. The same block is prepended automatically to each user message; call this to refresh it after your own edits moved point or changed buffers, or to inspect a specific buffer."
  :params ((buffer string "Buffer name to inspect. Default: the buffer the user is working in (not the efrit buffer).")))

(efrit-deftool "file_info"
  :class read :handler efrit-do--handle-file-info :args :tool-input
  :description "Get metadata about files without reading contents. Useful for checking existence, size, type before reading.

EXAMPLES:
- Single file: file_info paths=\"config.el\"
- Multiple files: file_info paths=[\"a.el\", \"b.el\", \"c.el\"]

Returns: exists, size, mtime, permissions, is_binary, is_directory, first_line peek."
  :params ((paths (array string) "File paths to query (required)" :required t)))

(efrit-deftool "vcs_status"
  :class read :handler efrit-do--handle-vcs-status :args :tool-input
  :description "Get the current git repository status.

Returns: current branch, upstream tracking info, staged/unstaged/untracked files, stash count, recent commits, and special states (rebasing, merging, etc.). ahead and behind are commit counts against the upstream from the local refs, so behind is as of the last fetch; both are null when the count is unknown (no upstream, detached HEAD, git failed)."
  :params ((path string "Repository path (default: project root)")))

(efrit-deftool "vcs_diff"
  :class read :handler efrit-do--handle-vcs-diff :args :tool-input
  :description "Get diff output for repository changes.

EXAMPLES:
- Unstaged changes: vcs_diff
- Staged changes: vcs_diff staged=true
- Against commit: vcs_diff commit=\"HEAD~3\"
- Specific file: vcs_diff path=\"lisp/efrit.el\"

Returns: Unified diff output with file statistics (insertions/deletions per file)."
  :params ((path string "File or directory to diff (default: all)")
           (staged boolean "Show staged changes only (default: false)")
           (commit string "Diff against specific commit")
           (context_lines number "Lines of context (default: 3)")))

(efrit-deftool "vcs_log"
  :class read :handler efrit-do--handle-vcs-log :args :tool-input
  :description "Get commit history.

EXAMPLES:
- Recent commits: vcs_log
- File history: vcs_log path=\"lisp/efrit.el\"
- By author: vcs_log author=\"steve\"
- Search messages: vcs_log grep=\"fix bug\"

Returns: Commit list with hash, author, date, message."
  :params ((path string "File or directory for filtered history")
           (count number "Number of commits (default: 10)")
           (since string "Date filter (e.g., '1 week ago')")
           (author string "Author filter")
           (grep string "Commit message search")))

(efrit-deftool "vcs_blame"
  :class read :handler efrit-do--handle-vcs-blame :args :tool-input
  :description "Get line-by-line code attribution via git blame.

EXAMPLES:
- Full file: vcs_blame path=\"lisp/efrit.el\"
- Line range: vcs_blame path=\"efrit.el\" start_line=100 end_line=150

Returns: Per-line commit info (hash, author, date, message) with content."
  :params ((path string "File to blame (required)" :required t)
           (start_line number "Range start (1-indexed)")
           (end_line number "Range end (inclusive)")))

(efrit-deftool "vcs_stage"
  :class write :handler efrit-do--handle-vcs-stage :args :tool-input
  :description "Stage files for the next git commit. Name each file; a directory is refused. A file that no longer exists is staged as a deletion. Needs the write grant on the repository.

Returns: the staged names, relative to the repository root."
  :params ((files (array string) "Files to stage (required)" :required t)
           (path string "A path inside the repository (default: project root)")))

(efrit-deftool "vcs_unstage"
  :class write :handler efrit-do--handle-vcs-unstage :args :tool-input
  :description "Take files out of the git index. The work tree keeps its content. Needs the write grant on the repository.

Returns: the unstaged names, relative to the repository root."
  :params ((files (array string) "Files to unstage (required)" :required t)
           (path string "A path inside the repository (default: project root)")))

(efrit-deftool "vcs_commit"
  :class write :handler efrit-do--handle-vcs-commit :args :tool-input
  :description "Create a git commit. With files, those files are staged and the commit holds only them; other staged changes stay staged. Without files, the commit holds what is staged, and an empty index is an error. Never amends. The user's hooks, identity and signing settings apply. Needs the write grant on the repository.

Use this tool, not eval_sexp or the shell: git from eval_sexp is refused.

Returns: the id of the new commit and the branch."
  :params ((message string "The commit message, subject line first (required)" :required t)
           (files (array string) "Files the commit holds; they are staged first (default: what is staged)")
           (path string "A path inside the repository (default: project root)")))

(efrit-deftool "vcs_push"
  :class exec :handler efrit-do--handle-vcs-push :args :tool-input
  :description "Push the current branch to its upstream branch, as a bare git push does. Never forced. The user is asked every time; no grant covers it. Fails when the branch has no upstream or HEAD is detached. Call it only when the user asked for a push.

Returns: the branch, its upstream and git's output."
  :params ((path string "A path inside the repository (default: project root)")))

(efrit-deftool "elisp_docs"
  :class read :handler efrit-do--handle-elisp-docs :args :tool-input
  :description "Look up Emacs Lisp documentation. Returns structured data without opening help buffers.

EXAMPLES:
- Single symbol: elisp_docs symbol=\"defun\"
- Multiple: elisp_docs symbol=[\"defun\", \"defvar\", \"defmacro\"]
- With source: elisp_docs symbol=\"find-file\" include_source=true
- Related symbols: elisp_docs symbol=\"buffer\" related=true

Returns: Symbol type, docstring, signature (for functions), source location, related symbols."
  :params ((symbol string "Symbol name or list of names (required)" :required t)
           (type (enum "auto" "function" "variable" "face") "Symbol type (default: auto-detect)")
           (include_source boolean "Include source file/line (default: false)")
           (related boolean "Include related symbols (default: false)")))

(efrit-deftool "emacs_apropos"
  :class read :handler efrit-do--handle-emacs-apropos :args :tool-input
  :description "Find the Emacs command, function or variable for a job when you do not know its name. Searches THIS Emacs (built-ins plus whatever the user has installed: magit, consult, org, tramp...), ranked like M-x apropos, and returns the first docstring line, the source feature, and current values of matching variables. Read-only; needs no grant.

Use it BEFORE reaching for shell_exec or writing Lisp from memory. Then call the command with eval_sexp.

EXAMPLES:
- emacs_apropos query=\"recent files\"            -> recentf-open-files, recentf-list (with its value)
- emacs_apropos query=\"revert buffer\"           -> revert-buffer-quick, revert-buffer
- emacs_apropos query=\"vc diff\"                 -> vc-diff, vc-diff-mergebase, vc-ediff
- emacs_apropos query=\"dired mark\" kind=\"all\"
- emacs_apropos query=\"^tramp-.*method\" kind=\"variable\"   (regexp)"
  :params ((query string "Words describing the job (two or more words match symbols containing at least two), or a regexp" :required t)
           (kind (enum "command" "function" "variable" "all") "What to search (default: command, i.e. things a user can M-x)")
           (include_values boolean "Report current values of matching variables (default: false; a secret-bearing name is redacted either way)")
           (include_internal boolean "Include private symbols with -- in the name (default: false)")
           (max integer "Most results to return (default: 25)")))

(efrit-deftool "get_diagnostics"
  :class read :handler efrit-do--handle-get-diagnostics :args :tool-input
  :description "Get compiler/linter errors from IDE diagnostic systems. CRITICAL for the edit-compile-fix loop.

Collects diagnostics from:
- Flymake (built-in checker)
- Flycheck (popular third-party checker)
- LSP-mode (language server diagnostics)
- Compilation buffer (make/gcc/etc. errors)

EXAMPLES:
- Current buffer: get_diagnostics
- Specific file: get_diagnostics path=\"src/main.el\"
- Every open file of the project: get_diagnostics path=\"project\"
- Only errors: get_diagnostics severity=\"error\"
- From compilation: get_diagnostics sources=[\"compilation\"]

Returns: Array of diagnostics with source, severity, message, line, column.
Use after making edits to check what errors remain."
  :params ((path string "File path to get diagnostics for (default: current buffer); \"project\" for every open file under the project root")
           (sources (array (enum "flymake" "flycheck" "lsp" "compilation" "all")) "Which diagnostic sources to query (default: all)")
           (severity (enum "error" "warning" "info") "Minimum severity to include (default: all)")))

(efrit-deftool "read_image"
  :class read :handler efrit-do--handle-read-image :args :tool-input
  :description "Read an image file for visual analysis. Use this to see and analyze image contents.

EXAMPLES:
- View screenshot: read_image path=\"~/Desktop/screenshot.png\"
- Analyze diagram: read_image path=\"/tmp/architecture.jpg\"
- Check image: read_image path=\"./assets/logo.webp\"

Supported formats: PNG, JPEG, GIF, WebP
Maximum size: 5MB (recommended under 1MB for best performance)

IMPORTANT: This is the ONLY way to actually SEE image contents. Do NOT use find-file or other methods to view images - they won't let you analyze the visual content."
  :params ((path string "Path to the image file (required)" :required t)))

(efrit-deftool "format_file"
  :class exec :handler efrit-do--handle-format-file :args :tool-input
  :description "Auto-format a file using the appropriate formatter. Use after making edits to ensure consistent code style.

EXAMPLES:
- Format elisp: format_file path=\"lisp/efrit.el\" (uses emacs-lisp-mode indentation)
- Format JS/TS: format_file path=\"src/app.ts\" (uses prettier)
- Format Go: format_file path=\"main.go\" (uses gofmt)
- Format Python: format_file path=\"script.py\" (uses black)

SUPPORTED FORMATTERS:
- Elisp: Built-in emacs-lisp-mode indentation
- JS/TS/JSON/CSS/HTML/YAML/MD: prettier
- Go: gofmt
- Rust: rustfmt
- Python: black
- Ruby: rubocop
- Shell: shfmt
- C/C++: clang-format

Returns a diff showing formatting changes, or a message if file was already formatted."
  :params ((path string "File path to format (required)" :required t)))

(efrit-deftool "beads_ready"
  :class exec :handler efrit-do--handle-beads-ready :args :tool-input
  :description "Get ready work (unblocked issues) from beads issue tracker. No blockers, ready to work on immediately. Useful for finding tasks to work on next."
  :params ((limit integer "Maximum number of issues to return (optional)")
           (priority integer "Filter by priority level (optional, 0-4)")
           (assignee string "Filter by assignee username (optional)")))

(efrit-deftool "beads_create"
  :class exec :handler efrit-do--handle-beads-create :args :tool-input
  :description "Create a new issue in beads issue tracker. Returns the created issue ID."
  :params ((title string "Issue title (required)" :required t)
           (type string "Issue type: bug, feature, task, epic, chore (optional)")
           (priority integer "Priority level 0-4: 0=Critical, 1=High, 2=Medium, 3=Low, 4=Backlog (optional)")
           (description string "Detailed description (optional)")
           (acceptance string "Acceptance criteria (optional)")))

(efrit-deftool "beads_update"
  :class exec :handler efrit-do--handle-beads-update :args :tool-input
  :description "Update an existing issue in beads issue tracker. Returns the updated issue details."
  :params ((id string "Issue ID (required)" :required t)
           (status string "New status: open, in_progress, blocked, closed (optional)")
           (priority integer "New priority level 0-4 (optional)")
           (assignee string "Assignee username (optional)")
           (description string "Updated description (optional)")))

(efrit-deftool "beads_close"
  :class exec :handler efrit-do--handle-beads-close :args :tool-input
  :description "Close an issue in beads issue tracker. Returns confirmation of closure."
  :params ((id string "Issue ID (required)" :required t)
           (reason string "Reason for closure (optional)")))

(efrit-deftool "beads_list"
  :class exec :handler efrit-do--handle-beads-list :args :tool-input
  :description "List issues from beads issue tracker with optional filtering. Returns list of matching issues."
  :params ((status string "Filter by status: open, in_progress, blocked, closed (optional)")
           (priority integer "Filter by priority level (optional)")
           (type string "Filter by issue type (optional)")
           (assignee string "Filter by assignee (optional)")
           (limit integer "Maximum issues to return (optional)")))

(efrit-deftool "beads_show"
  :class exec :handler efrit-do--handle-beads-show :args :tool-input
  :description "Show detailed information about a specific issue in beads issue tracker. Returns full issue details including dependencies."
  :params ((id string "Issue ID (required)" :required t)))

(efrit-deftool "display_hint"
  :class control :handler efrit-do--handle-display-hint :args :tool-input
  :description "Control how tool results are displayed in the agent buffer. Use this to provide Claude with fine-grained control over result visualization, including summaries, rendering hints, importance levels, and line annotations.
    
   EXAMPLES:
   - Highlight important output: display_hint tool_use_id=\"toolcall-123\" summary=\"3 files modified\" render_type=\"diff\" importance=\"warning\"
   - Collapse verbose output: display_hint tool_use_id=\"toolcall-456\" summary=\"Searched 150 files, found 3 matches\" auto_expand=false
   - Error emphasis: display_hint tool_use_id=\"toolcall-789\" summary=\"Build failed: missing dependency\" render_type=\"error\" importance=\"error\" auto_expand=true

   WHEN TO USE:
   - After tool execution, to provide a better user experience in the agent buffer
   - When tool output is verbose but important parts could be summarized
   - To highlight errors, warnings, or important successes
   - To control expansion state (show/hide details by default)
   - To add contextual annotations to specific lines of output"
  :params ((tool_use_id string "ID of the tool call to apply hint to (required)" :required t)
           (summary string "Summary text to display when collapsed (required)" :required t)
           (render_type (enum "text" "diff" "elisp" "json" "shell" "grep" "markdown" "error") "How to render the output (default: text)")
           (auto_expand boolean "Whether to auto-expand by default (default: false for verbose, true for errors)")
           (importance (enum "normal" "success" "warning" "error") "Importance level affects styling (default: normal)")
           (annotations (array (object (line integer "Line number to annotate (1-indexed)" :required t) (note string "Annotation text" :required t))) "Optional line-by-line annotations")))

;;;; Dispatch-only names
;;
;; Not offered to the model: the chat-mode aliases and plumbing a
;; caller inside efrit may still route through the dispatcher.

(efrit-deftool "set_project_root" :hidden t
  :class write :handler efrit-do--handle-set-project-root :args :tool-input)

(efrit-deftool "create_buffer" :hidden t
  :class write :handler efrit-do--handle-create-buffer-alias :args :tool-input)

(efrit-deftool "edit_buffer" :hidden t
  :class write :handler efrit-do--handle-edit-buffer-alias :args :tool-input)

(efrit-deftool "read_buffer"
  :class read :handler efrit-do--handle-read-buffer :args :tool-input
  :description "The text of a live buffer by name, whole or a line range, under the sandbox's buffer check; the buffer of a local file that is open needs no grant. Read-only, not reviewed. Use it instead of eval_sexp with buffer-string or buffer-substring; for a search inside buffers use buffer_scan; for a file on disk use read_file."
  :params ((buffer string "Buffer name" :required t)
           (start_line integer "First line (1-indexed; default 1)")
           (end_line integer "Last line, inclusive (default: the end)")
           (refresh boolean "Revert the buffer from its file first, when the file changed on disk and the buffer has no unsaved edits")))

(efrit-deftool "get_context" :hidden t
  :class read :handler efrit-do--handle-get-context-alias :args :tool-input)

;;; The schema the request carries

(defun efrit-do--get-current-tools-schema (&optional budget)
  "Return full tool schema, optionally with budget hints.
If BUDGET is provided (an efrit-budget struct), inject budget hints
into tool descriptions.  Tools other packages registered through
`efrit-register-tool' (efrit-tool-registry.el) follow efrit's own."
  (let ((schema (if budget
                    (efrit-do--inject-budget-hints (efrit-tool-specs-schema) budget)
                  (efrit-tool-specs-schema))))
    (if (bound-and-true-p efrit-tool-registry)
        (vconcat schema (efrit-tool-registry-schema))
      schema)))

(provide 'efrit-do-schema)
;;; efrit-do-schema.el ends here
