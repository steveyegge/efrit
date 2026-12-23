;;; efrit-repl-loop.el --- Async loop for REPL sessions -*- lexical-binding: t -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Async agentic loop for REPL sessions.
;;
;; The loop structure (iteration control, API calls, tool execution)
;; lives in the shared engine `efrit-loop' (ef-0t4); this module
;; configures it with REPL-session semantics.  Unlike
;; `efrit-do-async-loop' which "completes" sessions after each command,
;; this loop transitions back to idle state, allowing the conversation
;; to continue with accumulated context.
;;
;; Usage:
;;   (efrit-repl-continue session "user input")
;;
;; The function adds the user message to the session, runs the agentic
;; loop, and returns to idle state when Claude finishes (rather than
;; "completing").

;;; Code:

(require 'cl-lib)
(require 'efrit-log)
(require 'efrit-common)
(require 'efrit-config)
(require 'efrit-repl-session)
(require 'efrit-loop)
(require 'efrit-tools)   ; efrit-tools--reset-rate-limits
(require 'efrit-sandbox)
(require 'efrit-diagnostics-baseline)
(require 'efrit-tool-defs)
(require 'efrit-do-circuit-breaker)   ; efrit-do--circuit-breaker-reset
(require 'efrit-do-prompt)            ; efrit-do--command-system-prompt
(require 'efrit-do-schema)            ; efrit-do--get-current-tools-schema
(require 'efrit-do-dispatch)          ; efrit-do--execute-tool
(require 'efrit-do-handlers)          ; the handlers efrit-do-dispatch declares
(require 'efrit-context-sources)
(require 'efrit-events)
(require 'efrit-api-stream)        ; efrit-api-stream-active-p
(defvar efrit-project-root)
(require 'efrit-models)

(defvar efrit-default-model)

;;; Customization

(defgroup efrit-repl-loop nil
  "Async loop for REPL sessions."
  :group 'efrit-repl
  :prefix "efrit-repl-loop-")

(defcustom efrit-repl-loop-max-iterations 100
  "Maximum iterations (API calls) per turn before stopping.
Prevents runaway loops. Set to 0 for unlimited.  A session at an
approval level in `efrit-limits-max-iterations-by-level' has the limit
of that level in place of this one."
  :type 'integer
  :group 'efrit-repl-loop)

;;; Loop State

(defvar efrit-repl-loop--active (make-hash-table :test 'equal)
  "Hash table of active REPL loops by session ID.
Each entry contains: (session callback iteration-count)")

(defvar efrit-repl-loop--tool-session nil
  "The REPL session whose tool call is currently executing, if any.
Dynamically bound around tool dispatch so session-aware tool handlers
\(like request_user_input) can target the REPL session instead of
requiring an active efrit-do session (ef-dcn).")

;;; Engine Adapter

(defun efrit-repl-loop--system-prompt (session-id)
  "The command system prompt for SESSION-ID.
Without the project notes and the TODO list: the adapter sends them
with the last message of each request (`efrit-do--request-state-block')."
  (efrit-do--command-system-prompt nil nil nil session-id nil t))

;; A defconst, not a defvar: the adapter is an instance of the
;; `efrit-loop-adapter' struct, and when a reload adds a slot to the
;; struct a defvar would keep the old, shorter instance while the new
;; accessors index past it (an efrit-reload after adding
;; system-prompt-fn produced "wrong number of arguments" from the
;; wrong slot).  A defconst is re-evaluated on every load.
(defconst efrit-repl-loop--adapter
  (efrit-loop-adapter-create
   :name "REPL session"
   :state-hash efrit-repl-loop--active
   :id-fn #'efrit-repl-session-id
   :messages-fn (lambda (session)
                  (vconcat (efrit-repl-session-get-api-messages session)))
   :add-assistant-fn #'efrit-repl-session-add-assistant-message
   :add-tool-results-fn
   (lambda (session blocks)
     (setf (efrit-repl-session-api-messages session)
           (append (efrit-repl-session-api-messages session)
                   (list `((role . "user")
                           (content . ,(vconcat blocks)))))))
   :interrupt-p-fn #'efrit-repl-session-should-interrupt-p
   :on-interrupt-fn (lambda (_session) "paused")
   :max-iterations-fn (lambda () efrit-repl-loop-max-iterations)
   ;; Wall-clock timeout (ef-5o5) measured over the current turn: the
   ;; session itself is long-lived, so session age would be meaningless.
   :elapsed-fn (lambda (session)
                 (when-let* ((start (efrit-repl-session-current-turn-start
                                     session)))
                   ;; Minus the time the user spent on prompts and
                   ;; questions: a slow answer is not a slow turn
                   (efrit-elapsed-working
                    start (efrit-repl-session-turn-waiting-mark session)
                    (efrit-repl-session-id session))))
   :timeout-fn (lambda () efrit-session-timeout)
   :record-tool-fn #'efrit-repl-session-record-tool
   :wrap-dispatch-fn (lambda (session thunk)
                       (let ((efrit-repl-loop--tool-session session))
                         (efrit-repl-loop--with-session session thunk)))
   ;; The prompt, the schema and the dispatcher are the efrit-do
   ;; interface's; the engine only sees these three functions
   :system-prompt-fn #'efrit-repl-loop--system-prompt
   :request-state-fn #'efrit-do--request-state-block
   :tools-fn #'efrit-do--get-current-tools-schema
   :dispatch-fn #'efrit-do--execute-tool
   ;; The agent buffer is this loop's surface: show the activity
   ;; indicator while a request is in flight.
   :thinking-p t
   :handles-waiting-p t
   :set-pending-question-fn (lambda (session question options meta)
                              (setf (efrit-repl-session-pending-question session)
                                    (list question options (current-time) meta)))
   ;; a tool batch run again after a deferred permission edits the
   ;; history (efrit-deferred, 0.33.0)
   :rewrite-tool-result-fn #'efrit-repl-session-rewrite-tool-result
   :shrink-history-fn #'efrit-repl-session-shrink-after-overflow
   ;; Store Claude's final message so the conversation context carries
   ;; into the next turn
   :on-end-turn-fn #'efrit-repl-session-add-assistant-message
   :before-request-fn #'efrit-repl-loop--deliver-steering
   :api-call-fn 'efrit-repl-loop--api-call
   :continue-fn 'efrit-repl-loop--continue-iteration
   :execute-tools-fn 'efrit-repl-loop--execute-tools
   :on-api-error-fn 'efrit-repl-loop--on-api-error
   :finish-fn #'efrit-repl-loop--finish)
  "Engine adapter binding `efrit-loop' to REPL sessions.")

;;; Public API

(defun efrit-repl-continue (session user-input &optional on-turn-complete api-input)
  "Continue REPL SESSION with USER-INPUT.
Adds the user message to the session and runs the agentic loop.
Optional ON-TURN-COMPLETE callback is called when Claude finishes the turn.

An editor-context snapshot (`efrit-context-sources') of the buffer
the user is working in is taken now, at submit time, and prepended to
the copy of USER-INPUT sent to the API; the conversation shows the
plain input.  A caller that has already prepared what the model
should see passes it as API-INPUT (a string); then USER-INPUT is only
what the conversation shows and the snapshot is prepended to API-INPUT
instead.  That is how a package hands efrit a prompt over data it
gathered itself (see `efrit-submit').

Unlike \\='efrit-do-async-loop\\=', this does not complete the session.
Instead, it transitions to idle state, preserving conversation context
for the next input.

Returns the session ID."
  (when (and session user-input (not (string-empty-p user-input)))
    (let ((session-id (efrit-repl-session-id session)))
      ;; Check if already processing
      (when (eq (efrit-repl-session-status session) 'working)
        (efrit-log 'warn "REPL session %s already working, ignoring input" session-id)
        (user-error "Session is already processing a request"))

      ;; Begin the turn.  The per-turn tool counters live in
      ;; efrit-tools and were never reset, so after ~100 tool calls in
      ;; an Emacs session every eval_sexp failed with "rate limit
      ;; exceeded" -- the "tool limit reached" the model then reported.
      ;; As this session's code: the counters and the sandbox's
      ;; standing answer are per session.  Before the user message is
      ;; added: one of these signalling (a tool definition that does
      ;; not parse) must not leave a user message in the history with
      ;; no turn behind it
      (efrit-repl-loop--with-session
       session
       (lambda ()
         (efrit-tools--reset-rate-limits)
         ;; Same for the circuit breaker's counters (30 tool calls per
         ;; *turn*, not per Emacs session)
         (efrit-do--circuit-breaker-reset)
         (efrit-sandbox-begin-turn (or api-input user-input))
         ;; rejections count per turn, not per session
         (efrit-review-forget-session session-id)
         (efrit-loop-stall-reset session-id)
         (efrit-guard-reset session-id)
         (efrit-lookback-reset session-id)
         ;; a new turn never inherits a limit question an earlier one
         ;; paused on (an input that was not routed as its answer)
         (efrit-loop-limits-forget session-id)
         ;; Not every end of a turn passes `efrit-loop--finish' (an API
         ;; error, an abort at the connection question).  The new turn
         ;; may send its first request that is too long again.
         (efrit-loop-overflow-forget session-id)
         ;; result ids continue from where the history left them
         (efrit-provenance-begin-turn session-id (efrit-repl-session-api-messages session))
         (efrit-diagnostics-baseline-begin-turn)
         ;; the user's and the model's own tools, re-read when their
         ;; JSON changed (efrit-tool-defs)
         (efrit-tool-defs-load)))

      ;; Add user message to session, with the editor snapshot for the API
      ;; The snapshot describes the user's buffer, but the project is
      ;; the session's: an agent bound to a directory must not report
      ;; the directory of whatever window was selected (tzz, 2026-10-15:
      ;; "a new efrit agent with a bound directory should change the
      ;; working directory to it")
      (efrit-repl-session-add-user-message
       session user-input
       (condition-case err
           (efrit-repl-loop--with-session
            session (lambda () (efrit-context-wrap-user-input (or api-input user-input))))
         (error
          (efrit-log 'warn "REPL session %s: context snapshot failed: %s"
                     session-id (error-message-string err))
          api-input)))
      (efrit-repl-session-begin-turn session)
      (efrit-publish 'turn-start `((:session-id . ,session-id)
                                   (:input . ,user-input)))

      (efrit-publish 'status `((:session-id . ,session-id) (:status . working)))

      ;; Store loop state
      (puthash session-id
               (list session on-turn-complete 0)
               efrit-repl-loop--active)

      (efrit-log 'info "REPL session %s: continuing with user input (%d chars)"
                 session-id (length user-input))

      ;; Start the loop
      (efrit-repl-loop--continue-iteration session)

      session-id)))

;;; Steering: talking to a running turn
;;
;; The agent buffer publishes a `steer' event when the user submits
;; while a turn runs and chose to steer rather than queue.  The loop
;; keeps the text on the session and hands it to the model together
;; with the next tool results.  There is no other seam: a request in
;; flight cannot be changed, and the model only reads new input as a
;; user message.  Text that arrives after the last tool round is not
;; lost: `efrit-repl-loop--flush-steering' turns it into the next input
;; when the turn ends.

(declare-function efrit-review-forget-session "efrit-review")
(declare-function efrit-review-pending-p "efrit-review")

(defun efrit-repl-loop--session-for-event (event)
  "The working REPL session EVENT's :session-id names, or nil."
  (when-let* ((id (alist-get :session-id event))
              (state (gethash id efrit-repl-loop--active)))
    (nth 0 state)))

(defun efrit-repl-loop--on-steer (event)
  "Subscriber: keep EVENT's text for the running turn of its session.
The agent buffer publishes `:api-text' (mentions expanded) beside the
shown `:text'; the model gets the former.  An event relayed from
another Emacs (`:remote') is that host's steer, already applied there."
  (when-let* ((session (and (not (alist-get :remote event))
                            (efrit-repl-loop--session-for-event event)))
              (text (or (alist-get :api-text event) (alist-get :text event))))
    (efrit-repl-session-steer session text)
    (efrit-log 'info "REPL session %s: steering text pending (%d chars)"
               (efrit-repl-session-id session) (length text))))

(defvar efrit-loop--mark-waiting-function)
(declare-function efrit-reconnect-answer "efrit-reconnect")
(efrit-subscribe 'steer #'efrit-repl-loop--on-steer)

(defun efrit-repl-loop--mark-waiting (session)
  "SESSION waits on the connectivity question; its loop entry stays so
the retry re-enters the same turn (efrit-reconnect, 0.12.12)."
  (efrit-repl-session-set-status session 'waiting)
  (efrit-publish 'thinking-stop `((:session-id . ,(efrit-repl-session-id session)))))

(setq efrit-loop--mark-waiting-function #'efrit-repl-loop--mark-waiting)

(defun efrit-repl-loop-resume-after-deferred-answer (session deferred answer &optional on-turn-complete)
  "Act on ANSWER to the deferred-permission question of SESSION; DEFERRED is the `efrit-deferred'.
`allow' and `deny' resume the paused turn under a fresh loop entry
\(the rest of the batch runs again, or the model reads the denial),
with ON-TURN-COMPLETE as the turn's callback; `stop' ends it as
interrupted, the results reading as denied.  Returns the answer's
kind.  The turn's own state (the sandbox's mentioned paths from the
user's text, the result ids) is set up again from the history, as a
restart may have cleared it."
  (require 'efrit-deferred)
  (let ((kind (efrit-deferred-answer-kind answer))
        (session-id (efrit-repl-session-id session)))
    (if (eq kind 'stop)
        (progn
          (efrit-loop-answer-deferred session efrit-repl-loop--adapter deferred answer)
          (efrit-publish 'turn-complete `((:session-id . ,session-id) (:stop-reason . "interrupted")))
          (efrit-repl-loop--end-turn session "interrupted")
          (when on-turn-complete (funcall on-turn-complete session "interrupted")))
      ;; the turn's loop entry went with the pause: a new one, as a
      ;; continued turn (no new user message; the clock restarts)
      (efrit-repl-loop--with-session
       session
       (lambda ()
         (efrit-tools--reset-rate-limits)
         (efrit-do--circuit-breaker-reset)
         ;; the paths and hosts the user named are expected, as in the
         ;; turn that paused: the replay must not defer on one of them
         (efrit-sandbox-begin-turn (efrit-repl-session-last-user-text session))))
      (efrit-repl-session-begin-turn session)
      (efrit-provenance-begin-turn session-id (efrit-repl-session-api-messages session))
      (efrit-publish 'status `((:session-id . ,session-id) (:status . working)))
      (puthash session-id (list session on-turn-complete 0) efrit-repl-loop--active)
      (efrit-loop-answer-deferred session efrit-repl-loop--adapter deferred answer))
    kind))

(defun efrit-repl-loop-resume-after-reconnect-answer (session answer)
  "Act on ANSWER to the connectivity question; non-nil when the turn resumes here.
`wait' and `retry' continue the paused turn (status back to working);
`abort' ends it as interrupted and returns nil so the caller treats
the input as a fresh turn only if it was not one of the options."
  (require 'efrit-reconnect)
  (let ((outcome (efrit-reconnect-answer (efrit-repl-session-id session) answer)))
    (pcase outcome
      ((or 'wait 'retry)
       (efrit-repl-session-set-status session 'working)
       (efrit-publish 'status `((:session-id . ,(efrit-repl-session-id session)) (:status . working)))
       (efrit-publish 'thinking-start `((:session-id . ,(efrit-repl-session-id session))
                                        (:label . ,(if (eq outcome 'wait) "waiting for the connection..." "retrying..."))))
       t)
      (_
       (efrit-publish 'turn-complete `((:session-id . ,(efrit-repl-session-id session))
                                       (:stop-reason . "interrupted")))
       (efrit-repl-loop--end-turn session "interrupted")
       'aborted))))

(defun efrit-repl-loop-resume-after-limits-answer (session answer)
  "Act on ANSWER to the limit question SESSION's turn paused on.
The raise (or the stop) is applied and the paused iteration runs
again: a raised limit lets the next request go out, a stop ends the
turn at the limit as the menu's `n' would.  Returns `resumed' or
`stopped', or nil when no limit question was pending or the turn's
loop entry is gone (cancelled meanwhile): the caller then treats
ANSWER as a new input."
  (let ((session-id (efrit-repl-session-id session)))
    (cond
     ((not (efrit-loop-limits-paused-p session-id)) nil)
     ((not (gethash session-id efrit-repl-loop--active))
      (efrit-loop-limits-forget session-id)
      nil)
     (t
      (let ((raised (efrit-loop-answer-limits session efrit-repl-loop--adapter answer)))
        (efrit-repl-session-set-status session 'working)
        (efrit-publish 'status `((:session-id . ,session-id) (:status . working)))
        (efrit-repl-loop--with-session
         session (lambda () (efrit-loop-continue-iteration session efrit-repl-loop--adapter)))
        (if raised 'resumed 'stopped))))))

(defun efrit-repl-loop--deliver-steering (session)
  "Fold SESSION's pending steering into the message the model reads next.
The adapter's before-request hook."
  (when-let* ((texts (efrit-repl-session-take-steering session)))
    (efrit-repl-session-add-steering-blocks session texts)
    (dolist (text texts)
      (efrit-publish 'steered `((:session-id . ,(efrit-repl-session-id session))
                                (:text . ,text))))))

(defun efrit-repl-loop--flush-steering (session)
  "Steering that never found a tool round becomes queued input.
Called when a turn ends: a turn that answered without tools had no
seam, so the text starts the next turn instead of vanishing."
  (when-let* ((texts (efrit-repl-session-take-steering session)))
    (dolist (text texts)
      (efrit-repl-session-enqueue session text)
      ;; say so: the steer line in the transcript otherwise sits there
      ;; and a turn with the same text starts with no explanation
      (efrit-publish 'steer-queued `((:session-id . ,(efrit-repl-session-id session))
                                     (:text . ,text))))
    (efrit-log 'info "REPL session %s: %d steering text(s) had no seam; queued"
               (efrit-repl-session-id session) (length texts))))

;;; Internal Loop Implementation

(defun efrit-repl-loop--continue-iteration (session)
  "Continue async loop for REPL SESSION, sending next request to Claude."
  (efrit-loop-continue-iteration session efrit-repl-loop--adapter))

(defun efrit-repl-loop--with-session (session thunk)
  "Call THUNK as SESSION's code: its id is the current session and its
project root is `default-directory' and `efrit-project-root'.
Tools and API callbacks run from process sentinels, in whatever
buffer happened to be current; without this the sandbox, the limits,
the settings and shell commands would take the root of that
bystander (multi-session audit, 2026-09-28).  The current buffer is
left alone: tools that act on \"the current buffer\" mean the user's."
  ;; One directory, not two: the session's root is both the project
  ;; and the working directory for everything the turn does.  A
  ;; session without one (old saves) adopts the agent buffer's
  ;; `default-directory' now (tzz, 2026-10-16: "why have a separate
  ;; project root and current working directory?")
  (let* ((root (or (let ((r (efrit-repl-session-project-root session)))
                     (and r (file-directory-p r) r))
                   (let ((buf (efrit-repl-session-buffer session)))
                     (and (buffer-live-p buf)
                          (setf (efrit-repl-session-project-root session)
                                (buffer-local-value 'default-directory buf))))
                   default-directory))
         (root (file-name-as-directory (expand-file-name root)))
         (efrit-project-root root)
         (default-directory root))
    (efrit-with-session (efrit-repl-session-id session)
      (funcall thunk))))

(defun efrit-repl-loop--api-call (session messages callback)
  "Make async API call to Claude with MESSAGES for REPL SESSION.
CALLBACK is (lambda (response error) ...) called when complete, as
SESSION's code (`efrit-repl-loop--with-session')."
  (efrit-repl-loop--with-session
   session
   (lambda ()
     (efrit-loop-api-call (efrit-repl-session-id session) messages
                          (lambda (response error)
                            (efrit-repl-loop--with-session
                             session (lambda () (funcall callback response error))))
                          efrit-repl-loop--adapter))))

(defun efrit-repl-loop--execute-tools (session content)
  "Execute tools requested in Claude's CONTENT for REPL SESSION."
  (efrit-loop-execute-tools session efrit-repl-loop--adapter content))

(defun efrit-repl-loop--display-error (session message)
  "Display MESSAGE as an error in SESSION's agent buffer, if it is live."
  (let ((session-id (efrit-repl-session-id session))
        (buffer (efrit-repl-session-buffer session)))
    (when buffer
      (if (buffer-live-p buffer)
          ;; Buffer exists and is live - try to display error
          (efrit-publish 'error `((:session-id . ,session-id) (:message . ,message)
                                  (:buffer . ,buffer)))
        ;; Buffer reference is stale - clear it
        (setf (efrit-repl-session-buffer session) nil)))))

(defun efrit-repl-loop--on-api-error (session error)
  "Handle API ERROR for REPL SESSION: the engine's api-error exit.
A cancelled streaming request arrives here as \"interrupted\" and is
a user action, not a failure.  This path skips `efrit-loop--finish',
which is what publishes turn-complete; subscribers (the test drive,
efrit-gnus's batch driver, efrit-live) must still hear that the turn
ended.  The failed turn published none until 0.35.11: a route
refusal left the live harness waiting out its timeout for an end that
had come."
  (if (equal error "interrupted")
      (progn
        (efrit-log 'info "REPL session %s: request cancelled by user"
                   (efrit-repl-session-id session))
        (efrit-publish 'turn-complete
                       `((:session-id . ,(efrit-repl-session-id session))
                         (:stop-reason . "interrupted")))
        (efrit-repl-loop--end-turn session "interrupted"))
    (efrit-publish 'turn-complete
                   `((:session-id . ,(efrit-repl-session-id session))
                     (:stop-reason . "api-error")
                     (:error-message . ,(format "%s" error))))
    (efrit-repl-loop--fail-turn session error)))

(defun efrit-repl-loop--fail-turn (session error)
  "End REPL SESSION's turn as failed with ERROR shown in its buffer.
The turn-complete event is the caller's: the engine published it
before an elisp-error finish, `efrit-repl-loop--on-api-error' does
for an API error."
  (efrit-log 'error "REPL session %s: API error: %s"
             (efrit-repl-session-id session) error)
  (efrit-repl-loop--display-error session (efrit-repl-loop--explain-api-error error))
  (efrit-repl-loop--end-turn session "api-error"))

(defun efrit-repl-loop--explain-api-error (error)
  "Return ERROR as a string, with a next step appended when we know one."
  (let ((msg (format "%s" error)))
    (cond
     ((efrit-models-model-error-p msg)
      (format "%s\n\nThe endpoint does not serve model %s.  Run M-x efrit-select-model (C-u to probe candidates) or C-u M-x efrit-doctor."
              msg efrit-default-model))
     ;; before the credentials case: its "401" also matches the digits
     ;; of a token count ("1040123 tokens")
     ((string-match-p "prompt is too long" msg)
      (format "%s\n\nThe request is larger than the model accepts, and eliding old tool results did not make it fit.  Type /handoff to continue from a summary of this conversation." msg))
     ((string-match-p "401\\|authentication\\|Unauthorized" msg)
      (format "%s\n\nCredentials were rejected.  If the key is minted per session it may have expired; refresh it and run M-x efrit-doctor." msg))
     (t msg))))

(defun efrit-repl-loop--finish (session stop-reason error-message
                                        _completion-message)
  "Engine finish hook: end SESSION's turn with STOP-REASON.
Translates the engine's canonical reason to this module's historical
strings, which callers and tests match on.  ERROR-MESSAGE, when
non-nil, is shown in the agent buffer."
  (pcase stop-reason
    ;; Internal response-handling errors take the API-error path: the
    ;; message (already labeled as an efrit bug, ef-jz6) is displayed
    ;; and the turn ends as failed.
    ("elisp-error"
     (efrit-repl-loop--fail-turn session error-message))
    ;; "unknown" means Claude finished but with unrecognized
    ;; stop_reason; downstream treats it as idle, not failed.
    ("unknown-stop-reason"
     (efrit-repl-loop--end-turn session "unknown"))
    (_
     (when error-message
       (efrit-repl-loop--display-error session error-message))
     (efrit-repl-loop--end-turn session stop-reason))))

(defun efrit-repl-loop--end-turn (session stop-reason)
  "End the current turn for REPL SESSION with STOP-REASON.
Unlike efrit-do-async--stop-loop, this transitions to idle, not complete."
  ;; as the session's code: the question mark it drops is per session
  (efrit-repl-loop--with-session session #'efrit-sandbox-end-turn)
  (let* ((session-id (efrit-repl-session-id session))
         (loop-state (gethash session-id efrit-repl-loop--active))
         (on-turn-complete (nth 1 loop-state))
         (iteration-count (or (nth 2 loop-state) 0)))

    ;; End the turn (transitions to idle, NOT complete)
    (efrit-repl-session-end-turn session)
    (efrit-repl-loop--flush-steering session)
    ;; a turn that ended while its look-back request was out (a
    ;; cancel, an API error, a timeout) must not leave the `looking'
    ;; phase behind: the next turn's first response would be read as a
    ;; look-back and its request sent with no tools (efrit-lookback,
    ;; 0.33.2).  Every exit of a REPL turn passes here.
    (efrit-lookback-reset session-id)
    ;; Whatever path ended the turn (a response, an error, a cancel
    ;; during review), the activity indicator stops with it.  The
    ;; cancel path did not publish this and left the spinner turning.
    (efrit-publish 'thinking-stop `((:session-id . ,session-id)))

    ;; A turn paused on request_user_input stays in waiting state so the
    ;; next input is routed as the answer (ef-dcn).
    (when (equal stop-reason "waiting-for-user")
      (efrit-repl-session-set-status session 'waiting))

    ;; Update agent buffer status
    ;; Note: "unknown" means Claude finished but with unrecognized stop_reason
    ;; This is normal - treat it as idle, not failed.
    (efrit-publish 'status
                   `((:session-id . ,session-id)
                     (:status . ,(cond
                                  ((equal stop-reason "waiting-for-user") 'waiting)
                                  ((member stop-reason '("end_turn" "session-complete" "unknown")) 'idle)
                                  ((equal stop-reason "interrupted") 'interrupted)
                                  (t 'failed)))))

    ;; Remove from active loops
    (remhash session-id efrit-repl-loop--active)

    ;; Call completion callback if provided
    (when on-turn-complete
      (funcall on-turn-complete session stop-reason))

    (efrit-log 'info "REPL session %s: turn ended (%s, %d iterations)"
               session-id stop-reason iteration-count)))

(defun efrit-repl-loop-abandon-turn (session)
  "End SESSION's turn that waits on the user, as interrupted.
For a turn paused on a question: nothing is in flight, so this is the
whole cancel.  The next input starts a new turn."
  (efrit-publish 'turn-complete
                 `((:session-id . ,(efrit-repl-session-id session))
                   (:stop-reason . "interrupted")))
  (efrit-repl-loop--end-turn session "interrupted"))

;;; Query Functions

(defun efrit-repl-loop-active-p (session)
  "Return non-nil if SESSION has an active loop running."
  (when session
    (gethash (efrit-repl-session-id session) efrit-repl-loop--active)))

(defun efrit-repl-loop-hold (session)
  "Mark SESSION working with a placeholder loop entry, so it reads as busy.
For tests and the test drive, which pretend a turn runs without
starting one; without the entry `efrit-repl-loop-recover-stale' would
end the pretend turn at once.  `efrit-repl-loop-release' undoes it."
  (puthash (efrit-repl-session-id session) (list session nil 0 'held) efrit-repl-loop--active)
  (efrit-repl-session-set-status session 'working))

(defun efrit-repl-loop-release (session)
  "Undo `efrit-repl-loop-hold' on SESSION: idle, no loop entry."
  (remhash (efrit-repl-session-id session) efrit-repl-loop--active)
  (efrit-repl-session-set-status session 'idle))

(defun efrit-repl-loop--entry-dead-p (session)
  "Non-nil when SESSION's loop entry cannot be driving a turn.
An entry with no request ever sent (iteration 0), no stream of this
session in flight and no tool running is a turn that never started or
whose start died: 2026-10-21 a session sat `working' with entry
\(SESSION nil 0) for an hour, every RET steered into it, cancel said
\"no active session\".  A held entry (`efrit-repl-loop-hold', tests)
carries `held' as its fourth element and is left alone."
  (when-let* ((entry (efrit-repl-loop-active-p session)))
    (and (zerop (or (nth 2 entry) 0))
         (not (eq (nth 3 entry) 'held))
         (not (efrit-api-stream-active-p (efrit-repl-session-id session)))
         (not (efrit-repl-session-current-turn-tools session)))))

(defun efrit-repl-loop-idle-between-requests-p (session)
  "Non-nil when SESSION's turn has nothing in flight that will call back.
No stream of this session, no tool running (`efrit-repl-loop--tool-session'
is not this session): the loop is between its own steps, which is
where a cancel flag would otherwise wait forever.  How a turn gets
there: a callback died between the model's response and the next
request, for example a `C-g' inside the reviewer's synchronous
preparation (2026-11-10, a remote-rooted review).  A held entry is
never idle, nor is a turn whose review is still out: that request
goes through `efrit-api-request-async', which the stream check does
not see, and its verdict will call back."
  (when-let* ((entry (efrit-repl-loop-active-p session)))
    (and (not (eq (nth 3 entry) 'held))
         (not (efrit-api-stream-active-p (efrit-repl-session-id session)))
         (not (eq efrit-repl-loop--tool-session session))
         (not (and (fboundp 'efrit-review-pending-p)
                   (efrit-review-pending-p (efrit-repl-session-id session)))))))

(defun efrit-repl-loop-recover-stale (session)
  "End SESSION's turn when it says `working' but nothing is running it.
Returns non-nil when it did.  How a session gets there: a reload
replaced `efrit-repl-loop--active' with an empty table (or a request
died without its callback) while a turn was in flight, so nothing was
left to call `efrit-repl-loop--end-turn' and every later submit was
refused with \"busy\" (2026-09-27); or the entry exists but never
sent a request (`efrit-repl-loop--entry-dead-p', 2026-10-21).  Ending
the turn publishes `status' and `turn-complete' as an interruption,
so subscribers (a batch driver) hear it too.  Steering that was never
delivered becomes queued input, as at a normal turn end.  A tool call
the dead turn left without a result is answered now
\(`efrit-repl-session-repair-tool-results'): the model reads that it
may have had effects, and the note names it, before anyone sends the
next input (0.33.0)."
  (when (and session
             (eq (efrit-repl-session-status session) 'working)
             (or (not (efrit-repl-loop-active-p session))
                 (efrit-repl-loop--entry-dead-p session)))
    (efrit-log 'warn "REPL session %s: working with no live loop; ending the stale turn"
               (efrit-repl-session-id session))
    (efrit-repl-loop-abandon-turn session)
    (efrit-repl-session-repair-tool-results session)
    t))

(provide 'efrit-repl-loop)

;;; efrit-repl-loop.el ends here
