;;; efrit-do-dispatch.el --- Tool dispatch for efrit-do -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Free Software Foundation, Inc.

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai
;; URL: https://github.com/stevey/efrit

;;; Commentary:
;; This file contains the tool dispatch table and execution runtime for efrit-do.
;; Extracted from efrit-do.el to allow other modules (the loop engine,
;; efrit-executor.el) to access tool execution without depending on efrit-do.el.

;;; Code:

(require 'efrit-log)
(require 'efrit-do-circuit-breaker)
(require 'efrit-permissions)
(require 'efrit-diagnostics-baseline)
(require 'efrit-session-diff)
(require 'efrit-tool-defs)
(require 'efrit-sandbox)
(require 'efrit-result-struct)
(require 'efrit-tool-registry)

(defvar efrit-repl-loop--tool-session)
(declare-function efrit-repl-session-id "efrit-repl-session")
(declare-function efrit-session-active "efrit-session")
(declare-function efrit-session-id "efrit-session")

;; Forward declarations for handler functions (defined in efrit-do-handlers.el)
(declare-function efrit-do--handle-eval-sexp "efrit-do-handlers")
(declare-function efrit-do--handle-shell-exec "efrit-do-handlers")
(declare-function efrit-do--handle-todo-write "efrit-do-handlers")
(declare-function efrit-do--handle-buffer-create "efrit-do-handlers")
(declare-function efrit-do--handle-format-file-list "efrit-do-handlers")
(declare-function efrit-do--handle-format-todo-list "efrit-do-handlers")
(declare-function efrit-do--handle-display-in-buffer "efrit-do-handlers")
(declare-function efrit-do--handle-session-complete "efrit-do-handlers")
(declare-function efrit-do--handle-glob-files "efrit-do-handlers")
(declare-function efrit-do--handle-request-user-input "efrit-do-handlers")
(declare-function efrit-do--handle-confirm-action "efrit-do-handlers")
(declare-function efrit-do--handle-checkpoint "efrit-do-handlers")
(declare-function efrit-do--handle-restore-checkpoint "efrit-do-handlers")
(declare-function efrit-do--handle-list-checkpoints "efrit-do-handlers")
(declare-function efrit-do--handle-delete-checkpoint "efrit-do-handlers")
(declare-function efrit-do--handle-show-diff-preview "efrit-do-handlers")
(declare-function efrit-do--handle-web-search "efrit-do-handlers")
(declare-function efrit-do--handle-fetch-url "efrit-do-handlers")
(declare-function efrit-do--handle-project-files "efrit-do-handlers")
(declare-function efrit-do--handle-search-content "efrit-do-handlers")
(declare-function efrit-do--handle-read-file "efrit-do-handlers")
(declare-function efrit-do--handle-undo-edit "efrit-do-handlers")
(declare-function efrit-do--handle-edit-file "efrit-do-handlers")
(declare-function efrit-do--handle-create-file "efrit-do-handlers")
(declare-function efrit-do--handle-file-info "efrit-do-handlers")
(declare-function efrit-do--handle-vcs-status "efrit-do-handlers")
(declare-function efrit-do--handle-vcs-diff "efrit-do-handlers")
(declare-function efrit-do--handle-vcs-log "efrit-do-handlers")
(declare-function efrit-do--handle-vcs-blame "efrit-do-handlers")
(declare-function efrit-do--handle-elisp-docs "efrit-do-handlers")
(declare-function efrit-do--handle-emacs-apropos "efrit-do-handlers")
(declare-function efrit-do--handle-set-project-root "efrit-do-handlers")
(declare-function efrit-do--handle-get-diagnostics "efrit-do-handlers")
(declare-function efrit-do--handle-read-image "efrit-do-handlers")
(declare-function efrit-do--handle-format-file "efrit-do-handlers")
(declare-function efrit-do--handle-beads-ready "efrit-do-handlers")
(declare-function efrit-do--handle-beads-create "efrit-do-handlers")
(declare-function efrit-do--handle-beads-update "efrit-do-handlers")
(declare-function efrit-do--handle-beads-close "efrit-do-handlers")
(declare-function efrit-do--handle-beads-list "efrit-do-handlers")
(declare-function efrit-do--handle-beads-show "efrit-do-handlers")
(declare-function efrit-do--handle-display-hint "efrit-do-handlers")
;; Alias handlers for chat-mode tool names
(declare-function efrit-do--handle-create-buffer-alias "efrit-do-handlers")
(declare-function efrit-do--handle-edit-buffer-alias "efrit-do-handlers")
(declare-function efrit-do--handle-read-buffer-alias "efrit-do-handlers")
(declare-function efrit-do--handle-buffer-info-alias "efrit-do-handlers")
(declare-function efrit-do--handle-get-context-alias "efrit-do-handlers")

;; Forward declarations for session tracking
(declare-function efrit-session-active "efrit-session")
(declare-function efrit-session-add-work "efrit-session")
(declare-function efrit-session-track-error "efrit-session")

;; External variables
(defvar efrit-do-show-tool-execution)

;;; Tool Dispatch Table
;; Maps tool names to (HANDLER-FN . ARG-TYPE) where ARG-TYPE is:
;;   :input-str - handler takes extracted input string
;;   :tool-input - handler takes raw tool-input hash table
;;   :both - handler takes (tool-input, input-str)
;;   :none - handler takes no arguments
(defconst efrit-do--tool-dispatch-table
  '(;; Core execution tools
    ("eval_sexp"          . (efrit-do--handle-eval-sexp . :input-str))
    ("shell_exec"         . (efrit-do--handle-shell-exec . :input-str))
    ("run_program"        . (efrit-do--handle-run-program . :tool-input))
    ;; TODO management tool
    ("todo_write" . (efrit-do--handle-todo-write . :tool-input))
    ;; Buffer and display tools
    ("buffer_create"      . (efrit-do--handle-buffer-create . :both))
    ("format_file_list"   . (efrit-do--handle-format-file-list . :input-str))
    ("format_todo_list"   . (efrit-do--handle-format-todo-list . :tool-input))
    ("display_in_buffer"  . (efrit-do--handle-display-in-buffer . :both))
    ;; Session tools
    ("session_complete"   . (efrit-do--handle-session-complete . :tool-input))
    ("glob_files"         . (efrit-do--handle-glob-files . :tool-input))
    ("request_user_input" . (efrit-do--handle-request-user-input . :tool-input))
    ("confirm_action"     . (efrit-do--handle-confirm-action . :tool-input))
    ;; Checkpoint tools (Phase 3)
    ("checkpoint"         . (efrit-do--handle-checkpoint . :tool-input))
    ("restore_checkpoint" . (efrit-do--handle-restore-checkpoint . :tool-input))
    ("list_checkpoints"   . (efrit-do--handle-list-checkpoints . :none))
    ("delete_checkpoint"  . (efrit-do--handle-delete-checkpoint . :tool-input))
    ("show_diff_preview"  . (efrit-do--handle-show-diff-preview . :tool-input))
    ;; External knowledge tools (Phase 4)
    ("web_search"         . (efrit-do--handle-web-search . :tool-input))
    ("fetch_url"          . (efrit-do--handle-fetch-url . :tool-input))
    ;; Codebase exploration tools (Phase 1/2)
    ("project_files"      . (efrit-do--handle-project-files . :tool-input))
    ("search_content"     . (efrit-do--handle-search-content . :tool-input))
    ("read_file"          . (efrit-do--handle-read-file . :tool-input))
    ("undo_edit"          . (efrit-do--handle-undo-edit . :tool-input))
    ("edit_file"          . (efrit-do--handle-edit-file . :tool-input))
    ("create_file"        . (efrit-do--handle-create-file . :tool-input))
    ("editor_state"       . (efrit-do--handle-editor-state . :tool-input))
    ("file_info"          . (efrit-do--handle-file-info . :tool-input))
    ("vcs_status"         . (efrit-do--handle-vcs-status . :tool-input))
    ("vcs_diff"           . (efrit-do--handle-vcs-diff . :tool-input))
    ("vcs_log"            . (efrit-do--handle-vcs-log . :tool-input))
    ("vcs_blame"          . (efrit-do--handle-vcs-blame . :tool-input))
    ("elisp_docs"         . (efrit-do--handle-elisp-docs . :tool-input))
    ("emacs_apropos"      . (efrit-do--handle-emacs-apropos . :tool-input))
    ("set_project_root"   . (efrit-do--handle-set-project-root . :tool-input))
    ("get_diagnostics"    . (efrit-do--handle-get-diagnostics . :tool-input))
    ("xref_references"    . (efrit-do--handle-xref-references . :tool-input))
    ("xref_apropos"       . (efrit-do--handle-xref-apropos . :tool-input))
    ("imenu_symbols"      . (efrit-do--handle-imenu-symbols . :tool-input))
    ("project_outline"    . (efrit-do--handle-project-outline . :tool-input))
    ("symbol_info"        . (efrit-do--handle-symbol-info . :tool-input))
    ("library_contract"   . (efrit-do--handle-library-contract . :tool-input))
    ("library_profile"    . (efrit-do--handle-library-profile . :tool-input))
    ("info_lookup"        . (efrit-do--handle-info-lookup . :tool-input))
    ("live_state"         . (efrit-do--handle-live-state . :tool-input))
    ("mode_line_report"   . (efrit-do--handle-mode-line-report . :tool-input))
    ("buffer_scan"        . (efrit-do--handle-buffer-scan . :tool-input))
    ("buffer_list"        . (efrit-do--handle-buffer-list . :tool-input))
    ("load_project_file"  . (efrit-do--handle-load-project-file . :tool-input))
    ("run_ert"            . (efrit-do--handle-run-ert . :tool-input))
    ("reproduce_command"  . (efrit-do--handle-reproduce-command . :tool-input))
    ("probe_command"      . (efrit-do--handle-probe-command . :tool-input))
    ("define_tool"        . (efrit-tool-defs-handle-define . :tool-input))
    ("undefine_tool"      . (efrit-tool-defs-handle-undefine . :tool-input))
    ("list_tools"         . (efrit-tool-defs-handle-list . :tool-input))
    ("treesit_info"       . (efrit-do--handle-treesit-info . :tool-input))
    ("surrounding_context" . (efrit-do--handle-surrounding-context . :tool-input))
    ("show_location"      . (efrit-do--handle-show-location . :tool-input))
    ("show_ui_element"    . (efrit-do--handle-show-ui-element . :tool-input))
    ("get_last_error"     . (efrit-do--handle-get-last-error . :tool-input))
    ("read_image"         . (efrit-do--handle-read-image . :tool-input))
    ("format_file"        . (efrit-do--handle-format-file . :tool-input))
    ;; Issue tracking tools (beads)
    ("beads_ready"        . (efrit-do--handle-beads-ready . :tool-input))
    ("beads_create"       . (efrit-do--handle-beads-create . :tool-input))
    ("beads_update"       . (efrit-do--handle-beads-update . :tool-input))
    ("beads_close"        . (efrit-do--handle-beads-close . :tool-input))
    ("beads_list"         . (efrit-do--handle-beads-list . :tool-input))
    ("beads_show"         . (efrit-do--handle-beads-show . :tool-input))
    ;; Display hint tool (agent buffer visualization control)
    ("display_hint"       . (efrit-do--handle-display-hint . :tool-input))
    ;; Aliases for chat-mode tool names (maps to same handlers)
    ;; Canonical naming: verb_noun (buffer_create), aliases: noun_verb (create_buffer)
    ("create_buffer"      . (efrit-do--handle-create-buffer-alias . :tool-input))
    ("edit_buffer"        . (efrit-do--handle-edit-buffer-alias . :tool-input))
    ("read_buffer"        . (efrit-do--handle-read-buffer-alias . :tool-input))
    ("buffer_info"        . (efrit-do--handle-buffer-info-alias . :tool-input))
    ("get_context"        . (efrit-do--handle-get-context-alias . :tool-input)))
  "Dispatch table mapping tool names to handlers and argument types.")

(defun efrit-do--sanitize-elisp-string (str)
  "Sanitize potentially over-escaped elisp string from JSON.
This handles cases where JSON escaping has been applied multiple times."
  (when str
    ;; Try to detect and fix over-escaped strings
    (let ((cleaned str))
      ;; If we see patterns like \\\\b, it's likely over-escaped
      (when (string-match-p "\\\\\\\\\\\\b\\|\\\\\\\\\\\\(" cleaned)
        (setq cleaned (replace-regexp-in-string "\\\\\\\\\\\\b" "\\\\b" cleaned))
        (setq cleaned (replace-regexp-in-string "\\\\\\\\\\\\(" "\\\\(" cleaned))
        (setq cleaned (replace-regexp-in-string "\\\\\\\\\\\\)" "\\\\)" cleaned))
        (setq cleaned (replace-regexp-in-string "\\\\\\\\\\\\|" "\\\\|" cleaned)))
      cleaned)))

(defun efrit-do--dispatch-tool (tool-name tool-input input-str)
  "Dispatch TOOL-NAME to its handler with appropriate arguments.
TOOL-INPUT is the raw hash table, INPUT-STR is the extracted string.
Uses `efrit-do--tool-dispatch-table' for lookup."
  (if-let* ((entry (assoc tool-name efrit-do--tool-dispatch-table))
            (handler-info (cdr entry))
            (handler (car handler-info))
            (arg-type (cdr handler-info)))
      (pcase arg-type
        (:input-str
         (if input-str
             (funcall handler input-str)
           (format "\n[Error: %s requires input parameter]" tool-name)))
        (:tool-input
         (funcall handler tool-input))
        (:both
         (funcall handler tool-input input-str))
        (:none
         (funcall handler))
        (_
         (efrit-log 'error "Invalid arg-type %s for tool %s" arg-type tool-name)
         (format "\n[Internal error: invalid dispatch for %s]" tool-name)))
    ;; Not one of ours: a tool another package registered, else unknown.
    (or (efrit-tool-registry-dispatch tool-name tool-input)
        (progn
          (efrit-log 'warn "Unknown tool: %s with input: %S" tool-name tool-input)
          (format "\n[Unknown tool: %s]" tool-name)))))

;;; Room for notices
;;
;; A tool's text is followed by notices efrit appends: the new
;; diagnostics of an edited file, the error-loop warning, the routine
;; note.  Those are the part the model must read; the tool's own text
;; is the part it can ask for again.  So the text is cut first, to a
;; room that leaves the notices space under the cap (superchat's
;; "room", 0.33.0).

(defcustom efrit-do-tool-result-max-chars 120000
  "Longest text one tool result carries to the model, notices included.
The tool's own text is cut to `efrit-do--tool-result-room' so the
notices appended after it (new diagnostics, the error-loop warning,
the routine note) fit under this cap.  The tools' own limits
\(`efrit-do-shell-output-max', `efrit-tool-read-file-max-size',
`efrit-fetch-url-max-length', …) apply first and are smaller; this is
the backstop for the rest.  0 disables the cut."
  :type 'integer
  :group 'efrit-do)

(defconst efrit-do--tool-result-reserve-max 1000
  "Most characters kept back for the notices after a tool's text.")

(defun efrit-do--tool-result-room ()
  "Characters a tool's own text may take under `efrit-do-tool-result-max-chars', or nil.
A quarter of the cap, at most `efrit-do--tool-result-reserve-max', is
kept for the notices."
  (when (> efrit-do-tool-result-max-chars 0)
    (max 1 (- efrit-do-tool-result-max-chars
              (min efrit-do--tool-result-reserve-max
                   (/ efrit-do-tool-result-max-chars 4))))))

(defun efrit-do--fit-tool-result (text)
  "TEXT cut to the room, with a line that says how much was left out.
The head is kept: a tool whose tail matters (shell output) already
kept its tail under its own, smaller limit."
  (let ((room (efrit-do--tool-result-room)))
    (if (or (null room) (not (stringp text)) (<= (length text) room))
        text
      (format "%s\n[%d more characters left out: this result is longer than %d. Narrow the call (a line range, a pattern, a smaller max) to read the rest.]"
              (substring text 0 room) (- (length text) room) room))))

(defconst efrit-do--session-complete-marker "[SESSION-COMPLETE: "
  "How `efrit-do--handle-session-complete' begins its string (after whitespace).")

(defconst efrit-do--waiting-marker "[WAITING-FOR-USER]"
  "How `efrit-do--waiting-for-user-marker' begins its string (after whitespace).")

(defun efrit-do--marked-p (text marker)
  "Non-nil if TEXT, after leading whitespace, starts with MARKER.
Leading whitespace: the handlers start their strings with a newline,
and the circuit breaker may prepend a warning line."
  (and (stringp text)
       (string-prefix-p marker (string-trim-left text))))

(defun efrit-do-completion-message (text)
  "The user-facing message in a session_complete TEXT, or nil.
The text between the marker and the closing bracket the handler
appended: the LAST bracket, so a bracket inside the message survives
\(the old greedy regexp ate a trailing bracket of the message)."
  (when (efrit-do--marked-p text efrit-do--session-complete-marker)
    (let* ((body (string-trim (string-trim-left text)))
           (start (length efrit-do--session-complete-marker))
           (end (if (string-suffix-p "]" body) (1- (length body)) (length body))))
      (string-trim (substring body start (max start end))))))

(defun efrit-do--classify-result (tool-name text)
  "Turn handler TEXT for TOOL-NAME into an `efrit-tool-result'.
The one place the handler strings are interpreted.  Control signals
are keyed on the tool, not on the text: only session_complete
completes and only request_user_input waits, so a file whose content
contains the marker cannot end the turn.  A denial is recognised by
the prefixes the sandbox and the permission layer stamp."
  (cond
   ((string-prefix-p efrit-sandbox-denied-prefix text)
    (efrit-tool-result-create :status 'denied :text text))
   ((string-prefix-p efrit-deferred-prefix text)
    (efrit-tool-result-create :status 'denied :text text))
   ((string-prefix-p efrit-permission-denied-result text)
    (efrit-tool-result-create :status 'denied :text text))
   ((and (equal tool-name "session_complete")
         (efrit-do--marked-p text efrit-do--session-complete-marker))
    ;; the message is everything between the prefix and the closing
    ;; bracket the handler itself appended: the last one, not the
    ;; first, so a bracket inside the message survives
    (efrit-tool-result-create :status 'ok :signal 'complete :text text
                              :message (efrit-do-completion-message text)))
   ((and (equal tool-name "request_user_input")
         (efrit-do--marked-p text efrit-do--waiting-marker))
    (efrit-tool-result-create :status 'ok :signal 'waiting :text text
                              :message (and (string-match "\nQuestion: \\(.*\\)" text)
                                            (match-string 1 text))))
   ;; the handlers' own failure spellings
   ((or (string-match-p "\\`\\(?:\n\\)?\\[\\(?:Error\\|Syntax Error\\|Efrit internal error\\|Unknown tool\\|Internal error\\)" text)
        (string-match-p "\\`Error[: ]" text)
        (string-match-p "\\`API Error (" text))
    (efrit-tool-result-create :status 'error :text text))
   (t (efrit-tool-result-create :status 'ok :text text))))

(defun efrit-do--execute-tool (tool-item)
  "Execute a tool specified by TOOL-ITEM hash table.
TOOL-ITEM should contain \\='name\\=' and \\='input\\=' keys.
Returns an `efrit-tool-result' (see efrit-result-struct.el).
Applies circuit breaker limits to prevent infinite loops."
  (efrit-do--classify-result
   (and tool-item (gethash "name" tool-item))
   (efrit-do--execute-tool-string tool-item)))

(defun efrit-do--execute-tool-string (tool-item)
  "The handler string for TOOL-ITEM; see `efrit-do--execute-tool'."
  (if (null tool-item)
      "\n[Error: Tool input cannot be nil]"
    (let* ((tool-name (gethash "name" tool-item))
           (tool-input (gethash "input" tool-item))
           (input-str (cond
                       ((stringp tool-input) tool-input)
                       ((hash-table-p tool-input)
                        (seq-some (lambda (key) (gethash key tool-input))
                                  '("expr" "expression" "code" "command")))
                       (t (format "%S" tool-input)))))
      ;; Sanitize potentially over-escaped strings
      (when input-str
        (setq input-str (efrit-do--sanitize-elisp-string input-str)))

      (efrit-log 'debug "Tool use: %s with input: %S (extracted: %S)"
                 tool-name tool-input input-str)

      ;; Show user-visible feedback for tool execution if enabled
      (when (bound-and-true-p efrit-do-show-tool-execution)
        (message "Efrit: Executing tool '%s'..." tool-name))

      ;; CIRCUIT BREAKER: Check limits before executing
      (let ((breaker-check (efrit-do--circuit-breaker-check-limits tool-name tool-input)))
        (cond
         ((not (car breaker-check))
          ;; Circuit breaker blocked execution
          (efrit-log 'error "Circuit breaker blocked tool: %s" tool-name)
          (when (fboundp 'efrit-session-track-error)
            (efrit-session-track-error (format "Circuit breaker: %s" (cdr breaker-check))))
          ;; a blocked call is a failed tool result, not output
          (concat "Error " (cdr breaker-check)))

         ;; PERMISSION: mutating tools need consent (efrit-permissions).
         ;; A denial is returned as a distinguished tool result; the
         ;; loop engine recognises it and ends the turn.
         ((eq (efrit-permission-check tool-name tool-input
                                      (efrit-do--dispatch-session-id))
              'deny)
          (efrit-log 'info "Permission denied for tool: %s" tool-name)
          efrit-permission-denied-result)

         (t
          ;; The user may have edited the input at the prompt
          (unless (eq efrit-permission-last-input tool-input)
            (setq tool-input efrit-permission-last-input
                  input-str (cond
                             ((stringp tool-input) tool-input)
                             ((hash-table-p tool-input)
                              (seq-some (lambda (key) (gethash key tool-input))
                                        '("expr" "expression" "code" "command")))
                             (t input-str)))
            (when input-str
              (setq input-str (efrit-do--sanitize-elisp-string input-str)))
            (efrit-log 'info "Tool %s input edited by user before running" tool-name))

          ;; Circuit breaker allows execution - record the call
          (efrit-do--circuit-breaker-record-call tool-name tool-input)
          ;; A write: remember the file's diagnostics before it, so the
          ;; result can say what the edit broke (efrit-diagnostics-baseline)
          (efrit-diagnostics-baseline-before-tool tool-name tool-input)
          ;; and where the file starts from, for the session's one diff
          (efrit-session-diff-before-tool tool-name tool-input)

          ;; If there's a warning message, prepend it to the result
          (let* ((warning (cdr breaker-check))
                 (result (efrit-diagnostics-baseline-after-tool
                          tool-name tool-input
                          ;; the tool's own text is cut to the room
                          ;; first, so the notices appended below it
                          ;; (diagnostics, the loop warning, the
                          ;; routine note) survive the cap
                          (efrit-do--fit-tool-result
                           (condition-case err
                               (efrit-do--dispatch-tool tool-name tool-input input-str)
                             ;; The scope sandbox refused and the user
                             ;; declined to widen it: a distinguished
                             ;; result the loop engine recognises to end
                             ;; the turn (like a permission denial)
                             (efrit-sandbox-denied
                              (efrit-log 'info "Sandbox denied %s" tool-name)
                              ;; a request kept for the user (efrit-deferred)
                              ;; has its own prefix: the row says it waits,
                              ;; not that the user declined
                              (concat (if (efrit-sandbox-request-deferred (cadr err))
                                          efrit-deferred-prefix
                                        efrit-sandbox-denied-prefix)
                                      (efrit-sandbox-denied-tool-result (cadr err))))))))
                 ;; Check result for error loops and inject warnings if needed
                 (loop-check (efrit-do--error-loop-check-result result))
                 ;; the same short call sequence for the third time: say
                 ;; so once, define_tool can make it one call
                 (repeat-note (and (stringp (cdr loop-check))
                                   (efrit-tool-defs-watch tool-name tool-input)))
                 (final-result (if repeat-note (concat (cdr loop-check) repeat-note) (cdr loop-check)))
                 (return-value (if warning
                                   (concat "\n" warning "\n" final-result)
                                 final-result)))
            ;; Log tool call to active session's work_log (if session
            ;; exists). Prefer the extracted input string over the raw
            ;; hash table, which prints as unreadable #s(hash-table ...)
            (when-let* ((session (efrit-session-active)))
              (efrit-session-add-work session
                                      return-value
                                      (format "(%s %S)" tool-name
                                              (or input-str tool-input))
                                      nil  ; no todo-snapshot
                                      tool-name))
            return-value)))))))

(defun efrit-do--dispatch-session-id ()
  "Best-effort ID of the session whose tool is being dispatched, or nil.
The REPL loop binds `efrit-repl-loop--tool-session' around dispatch;
efrit-do sessions are found via `efrit-session-active'."
  (cond
   ((and (boundp 'efrit-repl-loop--tool-session)
         efrit-repl-loop--tool-session
         (fboundp 'efrit-repl-session-id))
    (efrit-repl-session-id efrit-repl-loop--tool-session))
   ((and (fboundp 'efrit-session-active) (fboundp 'efrit-session-id))
    (when-let* ((s (efrit-session-active))) (efrit-session-id s)))))

(provide 'efrit-do-dispatch)
;;; efrit-do-dispatch.el ends here
