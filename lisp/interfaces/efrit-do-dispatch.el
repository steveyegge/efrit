;;; efrit-do-dispatch.el --- Tool dispatch for efrit-do -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Free Software Foundation, Inc.

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai
;; URL: https://github.com/stevey/efrit

;;; Commentary:
;; This file contains the tool execution runtime for efrit-do.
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
(require 'efrit-do-schema)
(require 'efrit-tool-utils)   ; efrit-json-bool
(require 'efrit-tools)   ; efrit-tools--reset-rate-limits

(defvar efrit-repl-loop--tool-session)
(declare-function efrit-repl-session-id "efrit-repl-session")
(declare-function efrit-session-active "efrit-session")
(declare-function efrit-session-id "efrit-session")

;; Forward declarations for session tracking
(declare-function efrit-session-active "efrit-session")
(declare-function efrit-session-add-work "efrit-session")
(declare-function efrit-session-track-error "efrit-session")

;; External variables
(defvar efrit-do-show-tool-execution)

;;; Tool dispatch
;;
;; The handler of each built-in tool and the shape it takes its input
;; in come from the tool's definition (`efrit-deftool' in
;; efrit-do-schema.el, the catalog).  ARGS is one of:
;;   :input-str - handler takes extracted input string
;;   :tool-input - handler takes raw tool-input hash table
;;   :both - handler takes (tool-input, input-str)
;;   :none - handler takes no arguments

(defconst efrit-do--input-string-keys '("expr" "expression" "code" "command")
  "The fields an `:input-str' handler's string is taken from, in order.")

(defun efrit-do--input-string (tool-input)
  "The string an `:input-str' handler takes from TOOL-INPUT, or nil.
A bare string is the input itself; from a hash table the first of
`efrit-do--input-string-keys' that is present."
  (cond ((stringp tool-input) tool-input)
        ((hash-table-p tool-input)
         (seq-some (lambda (key) (gethash key tool-input)) efrit-do--input-string-keys))))

;;; Input normalisation
;;
;; The two transports parse JSON differently (`:false'/`:null' from
;; json-parse-string, `:json-false'/nil from json.el), the model
;; sometimes sends a boolean as the word "false", and a field of the
;; wrong type used to signal out of a handler, which the loop then
;; reported as an error inside efrit.  Every built-in tool's input
;; passes through here before the breaker, the prompt and the handler
;; see it, checked against the parameters its `efrit-deftool' declares.

(defun efrit-do--check-param (name type value)
  "VALUE of parameter NAME against its declared TYPE.
Returns (VALUE . nil) with VALUE as the handler takes it, or
\(nil . PROBLEM) naming the field.  A boolean becomes t or nil; an
integer sent as a whole float becomes an integer; an array's elements
are checked against the item type and come back checked, in the
container they were sent in; an object with declared members has each
member checked the same way (`efrit-do--check-members')."
  (pcase type
    ('boolean (cons (efrit-json-bool value) nil))
    ('string (if (stringp value) (cons value nil) (cons nil (format "%s must be a string" name))))
    ('integer (cond ((integerp value) (cons value nil))
                    ((and (floatp value) (= value (ftruncate value))) (cons (truncate value) nil))
                    (t (cons nil (format "%s must be an integer" name)))))
    ('number (if (numberp value) (cons value nil) (cons nil (format "%s must be a number" name))))
    ('object (if (hash-table-p value) (cons value nil) (cons nil (format "%s must be an object" name))))
    (`(enum . ,_) (if (stringp value) (cons value nil) (cons nil (format "%s must be a string" name))))
    (`(object . ,members)
     (if (hash-table-p value)
         (efrit-do--check-members name members value)
       (cons nil (format "%s must be an object" name))))
    (`(array ,item)
     (if (not (or (vectorp value) (proper-list-p value)))
         (cons nil (format "%s must be an array" name))
       (let ((checked-elements nil) (problem nil))
         (seq-doseq (element value)
           (unless problem
             (let ((checked (efrit-do--check-param (format "%s[]" name) item element)))
               (if (cdr checked)
                   (setq problem (cdr checked))
                 (push (car checked) checked-elements)))))
         (cond (problem (cons nil problem))
               ;; the handler sees the container type it was sent
               ((vectorp value) (cons (vconcat (nreverse checked-elements)) nil))
               (t (cons (nreverse checked-elements) nil))))))
    (_ (cons value nil))))

(defun efrit-do--check-members (name members table)
  "TABLE, an object sent for parameter NAME, against its declared MEMBERS.
MEMBERS are parameter forms as `efrit-deftool' takes them.  Returns
\(COPY . nil), COPY a copy of TABLE in which each declared member holds
what its type's check returned and a member sent as JSON null is
absent, or (nil . PROBLEM) when a member has the wrong type or a
required member is missing.  Members the definition does not declare
are left as sent."
  (let ((copy (copy-hash-table table))
        (required (append (efrit-tool-spec--required members) nil))
        (problem nil))
    (dolist (member members)
      (pcase-let* ((`(,member-name ,member-type . ,_) member)
                   (key (if (symbolp member-name) (symbol-name member-name) member-name))
                   (field (format "%s.%s" name key))
                   (value (gethash key copy 'absent)))
        (cond
         (problem)
         ((or (eq value 'absent) (memq value '(nil :null)))
          (remhash key copy)
          (when (member key required)
            (setq problem (format "%s is required" field))))
         (t (let ((checked (efrit-do--check-param field member-type value)))
              (if (cdr checked)
                  (setq problem (cdr checked))
                (puthash key (car checked) copy)))))))
    (if problem (cons nil problem) (cons copy nil))))

(defun efrit-do--normalize-tool-input (tool-name tool-input)
  "TOOL-INPUT checked against the parameters TOOL-NAME declares.
Returns (INPUT . nil), INPUT a copy of the hash table in which a
boolean parameter holds t or nil and a parameter the model sent as
JSON null is absent; or (nil . TEXT) when a value has the wrong Lisp
type for its declared type (a number for a string, a string for an
array, a wrong or missing member inside todos[]), TEXT the tool error
naming the field.  The model's own table
is left as it was: it is part of the conversation history.  An input
that is not a hash table, or a tool with no `efrit-deftool' (one
another package registered), is returned as it is."
  (let ((spec (efrit-tool-spec-get tool-name)))
    (if (not (and spec (hash-table-p tool-input)))
        (cons tool-input nil)
      (let ((copy (copy-hash-table tool-input))
            (problem nil))
        (dolist (param (efrit-tool-spec-params spec))
          (pcase-let* ((`(,name ,type . ,_) param)
                       (key (if (symbolp name) (symbol-name name) name))
                       (value (gethash key copy 'absent)))
            (cond
             (problem)
             ((eq value 'absent))
             ((memq value '(nil :null)) (remhash key copy))
             (t (let ((checked (efrit-do--check-param key type value)))
                  (if (cdr checked)
                      (setq problem (cdr checked))
                    (puthash key (car checked) copy)))))))
        (if problem
            (cons nil (format "\n[Error: %s: %s]" tool-name problem))
          (cons copy nil))))))

(defun efrit-do--dispatch-tool (tool-name tool-input input-str)
  "Dispatch TOOL-NAME to its handler with appropriate arguments.
TOOL-INPUT is the raw hash table, INPUT-STR is the extracted string.
The handler and its argument shape come from the tool's `efrit-deftool'."
  (if-let* ((spec (efrit-tool-spec-get tool-name))
            (handler (efrit-tool-spec-handler spec))
            (arg-type (efrit-tool-spec-args spec)))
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

(defvar efrit-do--denied-by-dispatch nil
  "Non-nil once `efrit-do--execute-tool-string' refused the call itself.
Bound per call by `efrit-do--execute-tool'.  The sandbox's and the
permission layer's refusals are recorded here, so a denial's status
does not rest on how the text begins: a tool another package
registered may return text that starts like one.")

(defun efrit-do--classify-result (tool-name text &optional denied)
  "Turn handler TEXT for TOOL-NAME into an `efrit-tool-result'.
The one place the handler strings are interpreted.  Control signals
are keyed on the tool, not on the text: only session_complete
completes and only request_user_input waits, so a file whose content
contains the marker cannot end the turn.  DENIED non-nil says the
dispatcher refused the call (`efrit-do--denied-by-dispatch'); for a
built-in tool a denial is also recognised by the prefixes the sandbox
and the permission layer stamp, which a registered tool's raw text is
never read as."
  (cond
   (denied
    (efrit-tool-result-create :status 'denied :text text))
   ((and (efrit-tool-spec-get tool-name)
         (or (string-prefix-p efrit-sandbox-denied-prefix text)
             (string-prefix-p efrit-deferred-prefix text)
             (string-prefix-p efrit-permission-denied-result text)))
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
Applies circuit breaker limits to prevent infinite loops.
The content blocks that the handler attached
\(`efrit-tool-result-attach-block') go in the result's `blocks' slot,
unless the call failed."
  (let ((efrit-do--denied-by-dispatch nil)
        (efrit-tool-result-attached-blocks nil))
    (let* ((text (efrit-do--execute-tool-string tool-item))
           (result (efrit-do--classify-result
                    (and tool-item (gethash "name" tool-item))
                    text efrit-do--denied-by-dispatch)))
      (unless (efrit-tool-result-error-p result)
        (setf (efrit-tool-result-blocks result) (reverse efrit-tool-result-attached-blocks)))
      result)))

;;; One tool call from outside a model loop
;;
;; bin/efrit's channel runs Lisp an external agent sends.  Until it
;; took this path it evaluated the form bare, next to the guarded
;; eval_sexp: no catalog, no eval walker, no prompt, no breaker, no
;; audit.  The call now comes through here and is treated as the
;; model's would be.  There is no loop around it, so what a loop does
;; per turn is done per call.

(defvar efrit-deferred-supported)
(defvar efrit-session--active)

(defun efrit-do-execute-tool-as-turn (session-id tool-name tool-input origin)
  "Run TOOL-NAME on TOOL-INPUT as the only call of a turn of SESSION-ID.
For a caller outside a model loop; ORIGIN names it (\"bin/efrit\") in
the log and in the transcript note written before the call.  The call
takes the model's path (`efrit-do--execute-tool': catalog, input
check, circuit breaker, permission check, sandbox with its prompt,
audit) and returns its `efrit-tool-result'.

SESSION-ID keys the per-turn state and the session-local counters, so
the call shares neither with a loop's session, and the turn begins and
ends here as it does in the loops (`efrit-sandbox-begin-turn', the
breaker and the tool counters reset): a standing N or q, a once grant,
a tripped breaker or a spent eval budget from an earlier call does not
reach the next one.  The call never pauses on a deferred question
\(`efrit-deferred-supported' nil): nothing would resume it, so such a
request is denied with a result that says why.  An efrit-do command in
flight is not this call's session either: the dispatcher reads the
active efrit-do session (`efrit-session-active') for the permission
check's session id and the work log, so it is nil for the call, as it
is for every caller outside efrit-do."
  (efrit-with-session session-id
    (let ((efrit-deferred-supported nil)
          (efrit-repl-loop--tool-session nil)
          (efrit-session--active nil)
          (efrit-sandbox-request-origin origin)
          (item (make-hash-table :test 'equal)))
      (puthash "name" tool-name item)
      (puthash "input" tool-input item)
      (efrit-log 'info "Tool %s called by %s, outside a model loop" tool-name origin)
      (efrit-publish 'note `((:text . ,(format "⛨ %s: called by %s, not by the model" tool-name origin))
                             (:face . warning) (:kind . sandbox)))
      (efrit-sandbox-begin-turn)
      (efrit-do--circuit-breaker-reset)
      (efrit-tools--reset-rate-limits)
      (unwind-protect
          (efrit-do--execute-tool item)
        (efrit-sandbox-end-turn)))))

(defun efrit-do--execute-tool-string (tool-item)
  "The handler string for TOOL-ITEM; see `efrit-do--execute-tool'."
  (if (null tool-item)
      "\n[Error: Tool input cannot be nil]"
    (let* ((tool-name (gethash "name" tool-item))
           ;; booleans and nulls normalised, types checked, before the
           ;; breaker, the prompt or the handler see the input
           (checked (efrit-do--normalize-tool-input tool-name (gethash "input" tool-item)))
           (tool-input (car checked))
           (input-str (efrit-do--input-string tool-input)))
      (efrit-log 'debug "Tool use: %s with input: %S (extracted: %S)"
                 tool-name tool-input input-str)

      ;; Show user-visible feedback for tool execution if enabled
      (when (bound-and-true-p efrit-do-show-tool-execution)
        (message "Efrit: Executing tool '%s'..." tool-name))

      ;; CIRCUIT BREAKER: Check limits before executing
      (let ((breaker-check (and (not (cdr checked))
                                (efrit-do--circuit-breaker-check-limits tool-name tool-input))))
        (cond
         ;; a field of the wrong type: the model is told which, and no
         ;; one is asked about a call that cannot run
         ((cdr checked))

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
          (setq efrit-do--denied-by-dispatch t)
          efrit-permission-denied-result)

         (t
          ;; The user may have edited the input at the prompt; the
          ;; edited text is checked as the model's was
          (let ((edit-problem nil))
            (unless (eq efrit-permission-last-input tool-input)
              (let ((rechecked (efrit-do--normalize-tool-input tool-name efrit-permission-last-input)))
                (if (cdr rechecked)
                    (setq edit-problem (cdr rechecked))
                  (setq tool-input (car rechecked)
                        input-str (efrit-do--input-string tool-input))))
              (efrit-log 'info "Tool %s input edited by user before running" tool-name))
            (or edit-problem
                (efrit-do--run-checked-tool tool-name tool-input input-str (cdr breaker-check))))))))))

(defun efrit-do--run-checked-tool (tool-name tool-input input-str warning)
  "Run TOOL-NAME on TOOL-INPUT (INPUT-STR for `:input-str' handlers); the handler string.
The breaker allowed the call and the user consented: record the call,
take the baselines, dispatch, then append the notices.  WARNING is the
breaker's warning line, prepended when non-nil."
  ;; Circuit breaker allows execution - record the call
  (efrit-do--circuit-breaker-record-call tool-name tool-input)
  ;; A write: remember the file's diagnostics before it, so the
  ;; result can say what the edit broke (efrit-diagnostics-baseline)
  (efrit-diagnostics-baseline-before-tool tool-name tool-input)
  ;; and where the file starts from, for the session's one diff
  (efrit-session-diff-before-tool tool-name tool-input)

  ;; If there's a warning message, prepend it to the result
  (let* ((result (efrit-diagnostics-baseline-after-tool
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
                      (setq efrit-do--denied-by-dispatch t)
                      ;; a request kept for the user (efrit-deferred)
                      ;; has its own prefix: the row says it waits,
                      ;; not that the user declined
                      (concat (if (efrit-sandbox-request-deferred (cadr err))
                                  efrit-deferred-prefix
                                efrit-sandbox-denied-prefix)
                              (efrit-sandbox-denied-tool-result (cadr err))))))))
         ;; The error-loop counter reads the status the classifier
         ;; gives the result, not the text: a file the model read whose
         ;; content starts like an error is content, and five such
         ;; reads must not trip the breaker for the turn.  A result
         ;; that is not an error ends a run of the same error.
         (status (efrit-tool-result-status
                  (efrit-do--classify-result tool-name result efrit-do--denied-by-dispatch)))
         (loop-check (if (memq status '(error denied))
                         (efrit-do--error-loop-check-result result)
                       (setq efrit-do--same-error-count 0)
                       (cons nil result)))
         ;; the same short call sequence for the third time: say
         ;; so once, define_tool can make it one call
         (repeat-note (and (stringp (cdr loop-check))
                           (efrit-tool-defs-watch tool-name tool-input)))
         ;; the result of the call that ends the turn is read by
         ;; nobody: a notice around it only breaks the message
         ;; parse (a repetition note after the completion
         ;; message hid its Sources line)
         (ending (equal tool-name "session_complete"))
         (final-result (if (and repeat-note (not ending))
                           (concat (cdr loop-check) repeat-note)
                         (cdr loop-check)))
         (return-value (if (and warning (not ending))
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
    return-value))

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
