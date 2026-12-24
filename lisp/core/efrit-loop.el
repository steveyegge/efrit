;;; efrit-loop.el --- Shared agentic loop engine -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; The single agentic loop engine behind Efrit's async execution paths
;; (ef-0t4).  Previously `efrit-do-async-loop' and `efrit-repl-loop'
;; were structural clones of the same Claude loop, and fixes landed in
;; one but not the other (ef-5o5, ef-2qx, 098182c, ef-hn6, ef-ter, all
;; fixed in do-async only).  This engine owns the shared structure:
;;
;; 1. Iteration control: interrupt check, wall-clock timeout,
;;    iteration cap
;; 2. Request construction and the async API call
;; 3. Response handling: streaming text to the agent buffer,
;;    dispatching on stop_reason
;; 4. Tool execution: SESSION-COMPLETE / WAITING-FOR-USER / error
;;    detection, result collection, completion-message extraction
;;
;; Everything session-shaped or end-of-turn-shaped is parameterized
;; through an `efrit-loop-adapter' struct.  The do-async path completes
;; its session per command; the REPL path transitions back to idle and
;; keeps conversation context.  Both are now thin configurations over
;; this engine.
;;
;; The adapter's api-call-fn / continue-fn / execute-tools-fn /
;; on-api-error-fn slots hold the *symbols* of per-module functions
;; rather than closures: tests advice-override those names
;; (e.g. test-agent-mock overrides `efrit-do-async--api-call'), so the
;; engine must call through the symbols for advice to take effect.
;;
;; The blocking `efrit-executor--sync-loop' remains separate: it is a
;; synchronous while-loop with different accumulation semantics, and
;; wrapping it over an async engine would buy little.

;;; Code:

(require 'cl-lib)
(require 'efrit-log)
(require 'efrit-api)
(require 'efrit-chat-response)
(require 'efrit-permissions)
(require 'efrit-sandbox)
(require 'efrit-review)
(require 'efrit-questions)
(require 'efrit-limits)
(require 'efrit-approval)   ; efrit-session-model
(declare-function efrit-sandbox--turn-set "efrit-sandbox")
(defvar efrit-review-auto-grant-threshold)
(declare-function efrit-review-confidence-remember-grant "efrit-review-confidence")
(require 'efrit-events)
(require 'efrit-result-struct)
(require 'efrit-guard)
(require 'efrit-provenance)
(require 'efrit-lookback)
(require 'efrit-deferred)

(declare-function efrit-api-stream-request "efrit-api-stream")
(defvar efrit-api-streaming)
(defvar efrit-default-model)
(defvar efrit-default-max-tokens)

(defvar efrit-loop--streamed-text nil
  "Dynamically non-nil while handling a response whose text was already streamed.")

;;; Adapter

(cl-defstruct (efrit-loop-adapter
               (:constructor efrit-loop-adapter-create))
  "Configuration adapting the loop engine to a session type.

Loop state lives in STATE-HASH keyed by session ID; each value is a
list (SESSION CALLBACK ITERATION-COUNT . REST).  The engine reads and
increments ITERATION-COUNT and preserves any trailing elements; the
owning module creates and removes entries (its finish function calls
CALLBACK and does the remhash)."
  name                ; String naming the session kind in log messages.
  state-hash          ; Hash table of session-id -> loop-state list.
  id-fn               ; (session) -> session ID string.
  messages-fn         ; (session) -> messages vector for the API request.
  add-assistant-fn    ; (session content) store assistant response.
  add-tool-results-fn ; (session blocks) store tool_result blocks (in order).
  interrupt-p-fn      ; (session) -> non-nil if an interrupt is pending.
  on-interrupt-fn     ; (session) -> stop-reason string; do any pre-stop work.
  max-iterations-fn   ; () -> iteration cap (0 = unlimited).
  elapsed-fn          ; (session) -> seconds elapsed, or nil if unknown.
  timeout-fn          ; () -> wall-clock limit in seconds (0 = disabled).
  record-tool-fn      ; (session tool-name) per-tool bookkeeping, or nil.
  wrap-dispatch-fn    ; (session thunk) -> result; wraps tool dispatch, or nil.
  on-tool-error-fn    ; (session tool-result tool-name) on dispatch error, or nil.
  event-fn            ; (session-id type data) progress-event sink, or nil.
  thinking-p          ; Non-nil to drive the agent thinking indicator.
  handles-waiting-p   ; Non-nil if WAITING-FOR-USER pauses the turn.
  on-end-turn-fn      ; (session content) called on end_turn before finish, or nil.
  before-request-fn   ; (session) called after tool results are stored, before the
                      ; next request goes out: the seam for steering text, or nil.
  system-prompt-fn    ; (session-id) -> system prompt string.
  tools-fn            ; () -> tools schema for the request.
  dispatch-fn         ; (tool-item) -> result string; runs one tool.
  api-call-fn         ; Symbol: (session messages callback) async API call.
  continue-fn         ; Symbol: (session) re-enter the iteration loop.
  execute-tools-fn    ; Symbol: (session content) execute requested tools.
  on-api-error-fn     ; Symbol: (session error) terminal API-error path.
  finish-fn           ; (session reason error-message completion-message) terminal.
  set-pending-question-fn ; (session question options meta) record a question the
                          ; loop itself asks (review escalation), or nil.
  rewrite-tool-result-fn  ; (session tool-id text &optional error-p) replace one
                          ; tool_result's text in the history, or nil.  A deferred
                          ; permission needs it (efrit-deferred): the replayed
                          ; calls' results and the user's denial go in place of
                          ; the results that said the calls waited.
  shrink-history-fn       ; (session tokens maximum) -> number of messages made
                          ; smaller, or nil.  Called when the API refused a request
                          ; of TOKENS tokens because it accepts MAXIMUM.
  request-state-fn)       ; () -> text that changes during a turn (the notes, the
                          ; TODO list), or nil.  It goes at the end of the last
                          ; message of each request and is not stored.

;;; Helpers

(defun efrit-loop--event (adapter session-id type data)
  "Send progress event TYPE with DATA for SESSION-ID via ADAPTER's sink."
  (when-let* ((fn (efrit-loop-adapter-event-fn adapter)))
    (funcall fn session-id type data)))

(defun efrit-loop--finish (session adapter reason
                                   &optional error-message completion-message)
  "End SESSION's loop via ADAPTER's finish function.
REASON is the engine's stop reason; the adapter translates it to its
own conventions.  ERROR-MESSAGE and COMPLETION-MESSAGE are surfaced to
the user where the session type supports it."
  ;; A "continue once" raise of a limit lasts for this turn only.
  ;; This session's only: another session's raise stands, even on the
  ;; same checkout.
  (efrit-limits-reset-once (efrit-limits-project-root)
                           (funcall (efrit-loop-adapter-id-fn adapter) session))
  ;; a turn that ends while paused on a limit question (a cancel)
  ;; must not hand its stop answer to the next turn
  (efrit-loop-limits-forget (funcall (efrit-loop-adapter-id-fn adapter) session))
  (efrit-loop-cut-answers-forget (funcall (efrit-loop-adapter-id-fn adapter) session))
  (efrit-loop-overflow-forget (funcall (efrit-loop-adapter-id-fn adapter) session))
  (when (fboundp 'efrit-reconnect-reset)
    (efrit-reconnect-reset (funcall (efrit-loop-adapter-id-fn adapter) session)))
  (efrit-publish 'turn-complete
                 `((:session-id . ,(funcall (efrit-loop-adapter-id-fn adapter) session))
                   (:stop-reason . ,reason)
                   (:error-message . ,error-message)
                   (:completion-message . ,completion-message)))
  (funcall (efrit-loop-adapter-finish-fn adapter)
           session reason error-message completion-message))

;;; Iteration Control

(defun efrit-loop-continue-iteration (session adapter)
  "Run one iteration of the agentic loop for SESSION using ADAPTER.
The iteration runs as SESSION's code (`efrit-loop--run-as-session').
The limits in force depend on the approval level and the project of
the session.  A caller outside the session (the first iteration of a
turn, a timer) would read the limits of a bystander, and a raise made
there would be kept under another owner than the one that reads it."
  (efrit-loop--run-as-session
   session adapter
   (lambda () (efrit-loop--continue-iteration-1 session adapter))))

(defun efrit-loop--continue-iteration-1 (session adapter)
  "Check SESSION's interrupt, wall-clock timeout and iteration cap, then send the next API request.
The body of `efrit-loop-continue-iteration', which see."
  (let* ((name (efrit-loop-adapter-name adapter))
         (session-id (funcall (efrit-loop-adapter-id-fn adapter) session)))
    (if (funcall (efrit-loop-adapter-interrupt-p-fn adapter) session)
        (let ((reason (funcall (efrit-loop-adapter-on-interrupt-fn adapter)
                               session)))
          (efrit-log 'info "%s %s: interrupt requested, stopping loop"
                     name session-id)
          (efrit-loop--finish session adapter reason))
      (let* ((loop-state (gethash session-id
                                  (efrit-loop-adapter-state-hash adapter)))
             (iteration-count (or (nth 2 loop-state) 0))
             (timeout (efrit-limits-effective
                       'session-timeout (funcall (efrit-loop-adapter-timeout-fn adapter))))
             (elapsed (funcall (efrit-loop-adapter-elapsed-fn adapter) session))
             (max-iterations (efrit-limits-effective
                              'max-iterations
                              (or (car (efrit-limits-level-default 'max-iterations))
                                  (funcall (efrit-loop-adapter-max-iterations-fn adapter)))))
             ;; the limit question could not open (another session's
             ;; prompt is up) and the turn paused on it instead: the
             ;; answer re-enters here (`efrit-loop-answer-limits')
             (paused nil))
        ;; At the cap, ask before giving up: a long task is not a
        ;; runaway loop.  A raise (once / session / project) changes
        ;; the effective limit and the check below then passes.
        (when (and (> max-iterations 0) (>= iteration-count max-iterations))
          (let ((raised (efrit-loop--limit-reached session adapter 'max-iterations max-iterations nil)))
            (cond
             ((eq raised 'paused) (setq paused t))
             (raised
              (efrit-log 'info "%s %s: iteration limit raised to %d" name session-id raised)
              (setq max-iterations raised)))))
        ;; The wall clock asks the same way (2026-10-01: a hard stop at
        ;; 300 s ended turns that were making progress).  It is read
        ;; between iterations only, so one long tool can carry the turn
        ;; past the limit by more than a step: the raise counts from the
        ;; time used, or "continue" ended the turn at once (0.22.2:
        ;; 5775 s used, raised to 3600, stopped)
        (when (and (not paused) timeout (> timeout 0) elapsed (>= elapsed timeout))
          (let ((raised (efrit-loop--limit-reached session adapter 'session-timeout
                                                   (max timeout (ceiling elapsed)) timeout)))
            (cond
             ((eq raised 'paused) (setq paused t))
             (raised
              (efrit-log 'info "%s %s: time limit raised to %d s" name session-id raised)
              (setq timeout raised)))))
        (cond
         ;; the turn waits for the user's answer to the limit question;
         ;; the loop entry stays, the answer comes back through here
         (paused nil)
         ;; Wall-clock timeout (ef-5o5).  Checked between iterations,
         ;; so an in-flight API call still completes before the stop.
         ((and timeout (> timeout 0) elapsed (>= elapsed timeout))
          (efrit-log 'warn "%s %s hit wall-clock timeout (%.0fs, limit: %ds)"
                     name session-id elapsed timeout)
          (efrit-loop--finish
           session adapter "session-timeout"
           (format "Session timed out after %.0fs (limit: %ds, see efrit-session-timeout)"
                   elapsed timeout)))
         ;; At the cap and nobody raised it: one request more, with no
         ;; tools, for a look-back (efrit-lookback, 0.33.0); the
         ;; response handler reads its status.  The turn's last request
         ;; of all is not followed by another.
         ;; The same for a tool call that the circuit breaker refused
         ;; at the tool-call cap (`efrit-lookback-note-limit').
         ((and (efrit-lookback-wanted-p session-id)
               (or (and (> max-iterations 0) (>= iteration-count max-iterations))
                   (efrit-lookback-pending-limit session-id)))
          (efrit-log 'warn "%s %s hit the limit of %s; asking for a look-back"
                     name session-id (efrit-lookback-limit-words session-id))
          (efrit-lookback-begin session-id
                                (efrit-lookback-task-text (funcall (efrit-loop-adapter-messages-fn adapter) session)))
          (puthash session-id
                   (append (list session (nth 1 loop-state) (1+ iteration-count))
                           (nthcdr 3 loop-state))
                   (efrit-loop-adapter-state-hash adapter))
          (efrit-publish 'api-request `((:session-id . ,session-id)
                                        (:iteration . ,(1+ iteration-count))))
          (efrit-loop--send-request session adapter))
         ((and (> max-iterations 0) (>= iteration-count max-iterations))
          (efrit-log 'warn "%s %s hit iteration limit (%d)"
                     name session-id max-iterations)
          (efrit-loop--finish session adapter "iteration-limit"))
         (t
          ;; Increment iteration count, preserving any extra state
          ;; elements the owning module keeps in the list.
          (puthash session-id
                   (append (list session (nth 1 loop-state)
                                 (1+ iteration-count))
                           (nthcdr 3 loop-state))
                   (efrit-loop-adapter-state-hash adapter))
          (efrit-log 'debug "%s %s: sending request (iteration %d)"
                     name session-id (1+ iteration-count))
          (efrit-publish 'api-request `((:session-id . ,session-id)
                                        (:iteration . ,(1+ iteration-count))))
          (efrit-loop--send-request session adapter)))))))

;;; Request / Response

(defun efrit-loop--send-request (session adapter)
  "Send the next API request for SESSION via ADAPTER's api-call function."
  (let ((messages (funcall (efrit-loop-adapter-messages-fn adapter) session)))
    ;; Animated indicator while the API call is in flight
    (when (efrit-loop-adapter-thinking-p adapter)
      (efrit-publish 'thinking-start
                     `((:session-id . ,(funcall (efrit-loop-adapter-id-fn adapter) session))
                       (:label . "waiting for Claude..."))))
    ;; An error while building the request (system prompt, tools
    ;; schema) used to escape here after thinking-start was published:
    ;; the buffer showed a frozen spinner and the session stayed
    ;; `working' for good.  Fail the turn visibly instead.
    (condition-case err
        (efrit-loop--call-api session adapter messages)
      (error
       (let ((msg (format "Internal error building the request (efrit bug, not an API failure): %s"
                          (error-message-string err))))
         (efrit-log 'error "%s %s: %s" (efrit-loop-adapter-name adapter)
                    (funcall (efrit-loop-adapter-id-fn adapter) session) msg)
         (efrit-loop--finish session adapter "elisp-error" msg))))))

(defconst efrit-loop-empty-response-error
  "empty response: the model returned no content (no text, no tool call); connection ended"
  "The error text an empty response is turned into.
Worded so `efrit-reconnect-transient-p' matches it: a gateway that
dropped the stream mid-way answers this way, and the request is worth
sending again (superchat's `empty' failure kind, 0.33.0).")

(defconst efrit-loop-refusal-error
  "the route refused this request before generating anything (stop_reason refusal): its content filter judged the conversation, not efrit. Rephrase the request, or start a new session; the same request would be refused again"
  "The error text a pre-generation refusal is turned into.
Worded to miss `efrit-reconnect-transient-p': the same request gets
the same answer, so it is not retried.  `efrit-api' already retries
once with the system prompt inlined for routes that refuse any
request carrying one (`efrit-api-inline-system-on-refusal'); this is
the refusal that remains after that.")

(defconst efrit-loop-empty-cut-answer-error
  "the answer reached the output-token limit (%s, efrit-default-max-tokens) before any text or tool call. The same request would spend the whole limit again, so it was not sent again. Ask for a smaller step, or raise the limit"
  "The error text for an answer that the output-token limit cut before any content.
A format string for the limit.  Worded to miss
`efrit-reconnect-transient-p': the model spent the whole limit and
produced nothing to keep, so a second try costs the same and brings
the same.")

(defconst efrit-loop-empty-response-limit 3
  "Consecutive empty responses to one session's request before the turn ends.
The first two are retried as failures in transit (a gateway that drops
a stream recovers on the next try); the third identical empty answer
to the identical request is the model's answer, and the turn ends with
it said.  The 2026-12-09 live drive re-sent a look-back request four
times over two minutes, each answered empty from cache, until the
harness cancelled.")

(defvar efrit-loop--empty-responses (make-hash-table :test 'equal)
  "Session id -> consecutive empty responses to its current request.")

(defun efrit-loop--note-empty-response (session-id)
  "Count an empty response for SESSION-ID; non-nil when the limit is reached."
  (let ((n (1+ (gethash session-id efrit-loop--empty-responses 0))))
    (puthash session-id n efrit-loop--empty-responses)
    (>= n efrit-loop-empty-response-limit)))

(defun efrit-loop--forget-empty-responses (session-id)
  "A real answer came for SESSION-ID (or its turn ended): the count starts over."
  (remhash session-id efrit-loop--empty-responses))

(defun efrit-loop--empty-response-p (response)
  "Non-nil when RESPONSE is well-formed but carries nothing at all.
A cancelled or partial stream is not empty: what arrived is kept."
  (and (hash-table-p response)
       (not (efrit-response-partial-p response))
       (let ((content (efrit-response-content response)))
         (or (null content) (zerop (length content))
             (cl-every (lambda (item)
                         (and (hash-table-p item)
                              (equal (gethash "type" item) "text")
                              (string-empty-p (string-trim (or (gethash "text" item) "")))))
                       (append content nil))))))

;;; A request that the API refuses as too long
;;
;; The context guard of the session keeps a request under the model's
;; window by an estimate.  When the estimate was low, the API refuses
;; the request and states its own count.  The same history fails again
;; on every later request, so the loop has the session elide with that
;; count and sends the request again.

(defvar efrit-loop--overflow-resent (make-hash-table :test 'equal)
  "Session id -> t after its request was sent again because the API refused it as too long.")

(defun efrit-loop-overflow-forget (session-id)
  "Let the next request of SESSION-ID that is too long be made smaller and sent again."
  (remhash session-id efrit-loop--overflow-resent))

(add-hook 'efrit-session-forget-functions #'efrit-loop-overflow-forget)

(defun efrit-loop--overflow-counts (error)
  "The (TOKENS . MAXIMUM) that ERROR states, or nil.
Non-nil when ERROR is the API's refusal of a request as too long:
TOKENS is its count of the request and MAXIMUM the most it accepts."
  (and (stringp error)
       (string-match "prompt is too long: \\([0-9]+\\) tokens > \\([0-9]+\\) maximum" error)
       (cons (string-to-number (match-string 1 error))
             (string-to-number (match-string 2 error)))))

(defun efrit-loop--resend-after-overflow (session adapter error)
  "Make SESSION's history smaller and send its request again, when ERROR asks for it.
ERROR asks for it when the API refused the request as too long
\(`efrit-loop--overflow-counts') and ADAPTER can make the history
smaller.  One request in a row is sent again: a second refusal ends
the turn with the error.  A turn that ended meanwhile sends nothing.
Returns non-nil when the request went out again."
  (when-let* ((shrink (efrit-loop-adapter-shrink-history-fn adapter))
              (counts (efrit-loop--overflow-counts error))
              (session-id (funcall (efrit-loop-adapter-id-fn adapter) session)))
    (unless (or (gethash session-id efrit-loop--overflow-resent)
                (not (efrit-loop--session-active-p session adapter)))
      (let ((changed (funcall shrink session (car counts) (cdr counts))))
        (when (> changed 0)
          (puthash session-id t efrit-loop--overflow-resent)
          (efrit-log 'warn "%s %s: the API refused the request as too long (%d tokens, maximum %d); %d old message bodies elided, sending it again"
                     (efrit-loop-adapter-name adapter) session-id (car counts) (cdr counts) changed)
          (efrit-publish 'note
                         `((:session-id . ,session-id) (:kind . limits) (:face . warning)
                           (:text . ,(format "⏱ the API refused the request as too long (%d tokens, maximum %d); elided %d old message bodies and sent it again; ask again for anything you still need"
                                             (car counts) (cdr counts) changed))))
          (efrit-loop--send-request session adapter)
          t)))))

(defun efrit-loop--call-api (session adapter messages)
  "Call ADAPTER's api-call function for SESSION with MESSAGES.
A failure in transit is handed to efrit-reconnect, which retries the
same request after a pause and asks the user when its budget is spent;
the turn's work stays in the session.  Other errors end the turn.  An
empty response counts as a failure in transit (0.33.0), except one
that stopped at the output-token limit: that answer ends the turn
\(`efrit-loop-empty-cut-answer-error')."
  (funcall (efrit-loop-adapter-api-call-fn adapter)
     session
     messages
     (lambda (response error)
       (let ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session)))
         (cond
          ;; A refusal before generation (stop_reason "refusal", no
          ;; content, back in a second) is the route's content filter
          ;; judging the conversation; the same request gets the same
          ;; answer, so it is not retried as an empty reply was (2026-12-10
          ;; live, phase 2: three identical refusals and a 180 s wait for
          ;; nothing).  The message names it; "refused" misses the
          ;; reconnect classifier.
          ((and (not error) (efrit-api--refused-p response))
           (efrit-log 'warn "%s %s: the route refused the request before generating (stop_reason refusal); the turn ends"
                      (efrit-loop-adapter-name adapter) session-id)
           (efrit-loop--forget-empty-responses session-id)
           (setq error efrit-loop-refusal-error response nil))
          ;; Before the empty test: an answer with nothing in it that
          ;; stopped at the output-token limit did arrive.  The model
          ;; used the whole limit, and the same request does so again.
          ((and (not error) (efrit-loop--empty-response-p response)
                (equal (efrit-response-stop-reason response) "max_tokens"))
           (efrit-log 'warn "%s %s: answer cut at max_tokens (%s) with no text and no tool call; not sent again, the turn ends"
                      (efrit-loop-adapter-name adapter) session-id efrit-default-max-tokens)
           (efrit-loop--forget-empty-responses session-id)
           (setq error (format efrit-loop-empty-cut-answer-error efrit-default-max-tokens)
                 response nil))
          ((and (not error) (efrit-loop--empty-response-p response))
           (if (efrit-loop--note-empty-response session-id)
               ;; the same request answered empty again: ending the turn
               ;; beats a third identical try (it is not in transit)
               (progn
                 (efrit-log 'warn "%s %s: empty response again; the turn ends"
                            (efrit-loop-adapter-name adapter) session-id)
                 (efrit-loop--forget-empty-responses session-id)
                 ;; worded to miss `efrit-reconnect-transient-p': not "empty
                 ;; response", not "connection ended"
                 (setq error (format "the model returned nothing %d times in a row for the same request; the turn ends instead of a third try"
                                     efrit-loop-empty-response-limit)
                       response nil))
             (efrit-log 'warn "%s %s: empty response; treated as a transport failure"
                        (efrit-loop-adapter-name adapter) session-id)
             (setq error efrit-loop-empty-response-error response nil)))
          ((not error) (efrit-loop--forget-empty-responses session-id))))
       (if error
           (let ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session)))
             (unless (or (efrit-loop--resend-after-overflow session adapter error)
                         (and (require 'efrit-reconnect nil t)
                              (efrit-reconnect-handle-failure
                               session-id error
                               ;; retry: the same messages, under the session's bindings
                               (lambda ()
                                 (when (efrit-loop--session-active-p session adapter)
                                   (efrit-loop--run-as-session
                                    session adapter
                                    (lambda () (efrit-loop--send-request session adapter)))))
                               ;; ask: pause the turn on the connectivity question
                               (lambda () (efrit-loop--ask-about-connection session adapter error)))))
               (efrit-reconnect-reset session-id)
               (funcall (efrit-loop-adapter-on-api-error-fn adapter) session error)))
         ;; An uncaught elisp error here would silently kill the loop
         ;; (see 098182c): catch it and fail the turn visibly.  Label
         ;; it as a client-side bug, not an API failure -- relabeling
         ;; these as API errors sent debugging down the wrong path
         ;; (ef-jz6).
         (when (fboundp 'efrit-reconnect-reset)
           (efrit-reconnect-reset (funcall (efrit-loop-adapter-id-fn adapter) session)))
         (efrit-loop-overflow-forget (funcall (efrit-loop-adapter-id-fn adapter) session))
         (condition-case err
             (efrit-loop-handle-response session adapter response)
           (error
            (let ((msg (format "Internal error handling response (efrit bug, not an API failure): %s"
                               (error-message-string err))))
              (efrit-log 'error "%s %s: %s"
                         (efrit-loop-adapter-name adapter)
                         (funcall (efrit-loop-adapter-id-fn adapter) session)
                         msg)
              (efrit-loop--finish session adapter "elisp-error" msg))))))))

(defvar efrit-loop--mark-waiting-function nil
  "Function (SESSION) that puts SESSION in the waiting state without ending its loop.
Set by the REPL adapter; nil for adapters that cannot pause.")

(declare-function efrit-reconnect-handle-failure "efrit-reconnect")
(declare-function efrit-reconnect-reset "efrit-reconnect")
(declare-function efrit-reconnect--short "efrit-reconnect")
(declare-function efrit-reconnect-answer "efrit-reconnect")
(defvar efrit-reconnect-question-options)

(defun efrit-loop--session-active-p (session adapter)
  "Non-nil while SESSION's loop entry still exists (the turn was not ended)."
  (gethash (funcall (efrit-loop-adapter-id-fn adapter) session)
           (efrit-loop-adapter-state-hash adapter)))

(defun efrit-loop--run-as-session (session adapter thunk)
  "Run THUNK as SESSION's code when ADAPTER wraps dispatch, else plainly."
  (if-let* ((wrap (efrit-loop-adapter-wrap-dispatch-fn adapter)))
      (funcall wrap session thunk)
    (funcall thunk)))

(defun efrit-loop--ask-about-connection (session adapter error)
  "Pause SESSION's turn on the keep-waiting / retry / abort question.
Through the `question' path, so the agent buffer shows the menu and
the answer is routed by `efrit-reconnect-answer'; nothing but the
user's key (or unattended mode) answers it."
  (let* ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session))
         (question (format "The connection to the model keeps failing (%s).\nThe turn's work so far is kept. What now?"
                           (efrit-reconnect--short error)))
         (options efrit-reconnect-question-options))
    (cond
     ;; away: keep waiting, as the user would answer; the turn resumes alone
     ((efrit-prompt-unattended-p)
      (efrit-publish 'prompt-answered-unattended
                     `((:label . "the connection question") (:answer . "wait")
                       (:why . "unattended: waiting for the connection; the turn resumes when it is back")))
      (efrit-reconnect-answer session-id "Keep waiting"))
     ((and (efrit-loop-adapter-handles-waiting-p adapter) efrit-loop--mark-waiting-function)
      (when-let* ((fn (efrit-loop-adapter-set-pending-question-fn adapter)))
        (funcall fn session question options (list :kind 'reconnect :error error)))
      (efrit-publish 'question `((:session-id . ,session-id) (:question . ,question)
                                 (:options . ,options) (:kind . reconnect)))
      ;; the loop entry stays: the retry thunk re-enters this turn
      (efrit-publish 'turn-complete `((:session-id . ,session-id) (:stop-reason . "waiting-for-user")))
      (efrit-publish 'status `((:session-id . ,session-id) (:status . waiting)))
      (funcall efrit-loop--mark-waiting-function session))
     ;; an adapter that cannot pause (efrit-do): end as before
     (t (efrit-reconnect-reset session-id)
        (efrit-loop--finish session adapter "api-error"
                            (format "the connection to the model failed repeatedly: %s" error))))))

;;; A limit reached while another session's prompt is open
;;
;; The limits menu is a modal prompt; while another session's is up
;; it cannot open, and `efrit-limits-ask-to-raise' would wait for
;; that prompt on its own command loop (the iteration runs from the
;; API callback, a timer inside the other menu's recursive edit) and
;; freeze it.  A loop that can pause its turn asks through the agent
;; buffer instead, the way the connection question does: the turn
;; ends waiting-for-user with a pending question of kind `limits', the
;; loop entry stays, and the answer applies the raise (or not) and
;; re-enters `efrit-loop-continue-iteration'.  The question is kept
;; here per session, so the answer needs only the session.  A loop
;; that cannot pause waits as before.

(defvar efrit-loop--limits-paused (make-hash-table :test 'equal)
  "Session id -> plist (:name :current :limit :root :options :paused-at) of the limit question its turn waits on.")

(defvar efrit-loop--limits-stopped (make-hash-table :test 'equal)
  "Session id -> the limit name the user answered \"stop\" to while paused.
Read once by `efrit-loop--limit-reached' when the iteration runs
again: the limit is still reached, and the user's answer stands in
for the prompt.")

(defun efrit-loop-limits-forget (session-id)
  "Drop SESSION-ID's paused limit question and stop answer."
  (remhash session-id efrit-loop--limits-paused)
  (remhash session-id efrit-loop--limits-stopped))

(add-hook 'efrit-session-forget-functions #'efrit-loop-limits-forget)

(defun efrit-loop-limits-paused-p (session-id)
  "Non-nil when SESSION-ID's turn waits on a limit question."
  (and (gethash session-id efrit-loop--limits-paused) t))

(defun efrit-loop--limit-reached (session adapter name current limit)
  "Decide what happens at limit NAME, reached at CURRENT (LIMIT in force), for SESSION.
Returns the new effective limit when the user raised it, nil when
they stopped (or nothing can ask), or `paused' when the turn paused
on the question (`efrit-loop--pause-on-limit').  The user's earlier
\"stop\" to the paused question is read here, once, in place of a
prompt: the limit is still reached when the iteration runs again."
  (let ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session)))
    (cond
     ((eq (gethash session-id efrit-loop--limits-stopped) name)
      (remhash session-id efrit-loop--limits-stopped)
      nil)
     ;; the reviewer decides: no question, the look-back that follows
     ;; is the proposal (`efrit-loop--handle-look-back')
     ((and (eq name 'max-iterations) (efrit-lookback-reviewer-decides-p session-id))
      nil)
     ((and (efrit-limits-asks-p)
           (efrit-prompt-held-by-other-p)
           ;; a raise made without asking needs no menu and no pause
           (not (efrit-limits-auto-raise-p name))
           ;; a policy answer needs no menu: the prompt path answers it
           (not (efrit-prompt-unattended-p))
           (efrit-loop-adapter-handles-waiting-p adapter)
           efrit-loop--mark-waiting-function)
      (efrit-loop--pause-on-limit session adapter name current limit)
      'paused)
     (t (efrit-limits-ask-to-raise name current nil limit)))))

(defun efrit-loop--pause-on-limit (session adapter name current limit)
  "Pause SESSION's turn on the question for limit NAME reached at CURRENT (LIMIT in force).
The question and its options go to the adapter's pending question
and out as a `question' event of kind `limits'; the loop entry stays."
  (let* ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session))
         (root (efrit-limits-project-root))
         (question (efrit-limits-question name current root limit)))
    (efrit-log 'info "%s %s: the %s limit is reached while another session's prompt is open; the turn pauses on the question"
               (efrit-loop-adapter-name adapter) session-id name)
    (puthash session-id (list :name name :current current :limit limit :root root
                              :options (cdr question) :paused-at (float-time))
             efrit-loop--limits-paused)
    (when-let* ((fn (efrit-loop-adapter-set-pending-question-fn adapter)))
      (funcall fn session (car question) (cdr question)
               (list :kind 'limits :name name :current current :limit limit)))
    (efrit-publish 'question `((:session-id . ,session-id) (:question . ,(car question))
                               (:options . ,(cdr question)) (:kind . limits)))
    (efrit-publish 'turn-complete `((:session-id . ,session-id) (:stop-reason . "waiting-for-user")))
    (efrit-publish 'status `((:session-id . ,session-id) (:status . waiting)))
    (funcall efrit-loop--mark-waiting-function session)))

(defun efrit-loop-answer-limits (session adapter answer)
  "Apply the user's ANSWER to the limit question SESSION's turn paused on.
Returns the new effective limit, or nil when the user stopped; the
caller re-enters `efrit-loop-continue-iteration' either way (a stop is
read there and ends the turn at the limit).  The time the question
waited is booked as the user's, not the turn's.  Nil as well, with
nothing done, when no limit question is pending."
  (let* ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session))
         (paused (gethash session-id efrit-loop--limits-paused)))
    (when paused
      (remhash session-id efrit-loop--limits-paused)
      (efrit-loop--run-as-session
       session adapter
       (lambda ()
         (cl-incf efrit-user-waiting-seconds (- (float-time) (plist-get paused :paused-at)))
         (let ((raised (efrit-limits-answer (plist-get paused :name) (plist-get paused :current)
                                            answer (plist-get paused :options)
                                            (plist-get paused :root) (plist-get paused :limit))))
           (efrit-log 'info "%s %s: limit question answered %S: %s" (efrit-loop-adapter-name adapter)
                      session-id answer (if raised (format "raised to %d" raised) "stop"))
           (unless raised
             (puthash session-id (plist-get paused :name) efrit-loop--limits-stopped))
           raised))))))



(declare-function efrit-reconnect-transient-p "efrit-reconnect")

(defun efrit-loop--log-api-failure (error)
  "Log ERROR, the failure of an API request, at the level its handling needs.
A failure in transit is retried (`efrit-loop--call-api'), and
efrit-reconnect shows it when the retries run out, so it is logged at
level info: level error also writes to the echo area, once per try.
Any other failure ends the turn and is logged as an error."
  (efrit-log (if (and (require 'efrit-reconnect nil t)
                      (efrit-reconnect-transient-p error))
                 'info
               'error)
             "API request failed: %s" error))

(defun efrit-loop-api-call (session-id messages callback adapter)
  "Make the canonical async Claude API call for SESSION-ID with MESSAGES.
CALLBACK is (lambda (response error) ...) called when complete.
The system prompt and the tools schema come from ADAPTER, so this
engine has no view of which interface owns them."
  (efrit-log 'debug "API call sending %d messages" (length messages))
  (let* ((efrit-api-request-purpose
          (format "the model's next turn (session %s, %d messages)"
                  (truncate-string-to-width (format "%s" session-id) 12 nil nil "…")
                  (length messages)))
         (base-system-prompt (funcall (efrit-loop-adapter-system-prompt-fn adapter) session-id))
         ;; Text that changes during a turn goes after the cache
         ;; breakpoint of the conversation.  The system prompt is
         ;; before every message in the cached prefix, so a change
         ;; there made the API write the whole conversation again.
         (state (when-let* ((fn (efrit-loop-adapter-request-state-fn adapter)))
                  (funcall fn)))
         (marked-messages (efrit-api-cacheable-messages messages))
         (messages-with-state (and state (efrit-api-messages-with-trailing-text
                                          marked-messages state)))
         ;; no user message at the end to carry the text: the system
         ;; prompt carries it
         (system-prompt (if (and state (not messages-with-state))
                            (concat base-system-prompt "\n\n" state)
                          base-system-prompt))
         ;; the look-back request must be answered in text (efrit-lookback,
         ;; 0.33.0).  The tools stay in the request and `tool_choice'
         ;; forbids their use: a request that carries tool_use and
         ;; tool_result blocks in its history but defines no tools is
         ;; one the API rejects, and a route that lets it through
         ;; answered it with one token and end_turn, three times over;
         ;; dropping the tools also moved the cached prefix
         (looking (eq (efrit-lookback-phase session-id) 'looking))
         (tools (funcall (efrit-loop-adapter-tools-fn adapter)))
         (request-data
          ;; the session's own model when it chose one (the header's
          ;; model button, /model), else the default (0.23.0)
          `(("model" . ,(efrit-session-model))
            ("max_tokens" . ,efrit-default-max-tokens)
            ("messages" . ,(or messages-with-state marked-messages))
            ("system" . ,(efrit-api-cacheable-system system-prompt))
            ,@(when (and tools (> (length tools) 0))
                `(("tools" . ,(efrit-api-cacheable-tools tools))
                  ,@(when looking
                      '(("tool_choice" . (("type" . "none"))))))))))
    ;; Call efrit-api-request-async directly rather than via
    ;; efrit-executor--api-request: the executor's error handler ends
    ;; the progress session generically and invokes the success
    ;; callback with a plain string, which misreported every API
    ;; failure (ef-2qx in the do-async loop, ef-ywc in the REPL loop).
    ;; The loop owns the session lifecycle.
    (if (and (bound-and-true-p efrit-api-streaming)
             (require 'efrit-api-stream nil t))
        ;; Streaming transport: text deltas go straight to the agent
        ;; buffer; the assembled response then takes the normal path.
        ;; efrit-loop--streamed-text remembers what was already shown
        ;; so efrit-loop-handle-response doesn't render it twice.
        (let ((shown nil))
          (efrit-api-stream-request
           request-data
           (lambda (response error)
             (when (and response (efrit-response-error response))
               (setq error (efrit-error-message (efrit-response-error response))
                     response nil))
             (when error (efrit-loop--log-api-failure error))
             (let ((efrit-loop--streamed-text shown))
               (funcall callback response error)))
           (lambda (text)
             (setq shown t)
             (efrit-publish 'thinking-stop `((:session-id . ,session-id)))
             (efrit-publish 'text-delta `((:session-id . ,session-id) (:text . ,text))))))
      (efrit-api-request-async
       request-data
       (lambda (response)
         (if (and response (efrit-response-error response))
             (funcall callback nil (efrit-error-message
                                    (efrit-response-error response)))
           (funcall callback response nil)))
       (lambda (error-msg)
         (efrit-loop--log-api-failure error-msg)
         (funcall callback nil error-msg))))))

(defun efrit-loop--mark-partial (content)
  "CONTENT with a trailing note in its last text block: the answer was cut.
The model reads its own history next turn; without the note it would
continue as if it had finished."
  (let ((out (copy-sequence content)) (marked nil))
    (cl-loop for i from (1- (length out)) downto 0
             for item = (aref out i)
             when (and (not marked) (hash-table-p item) (equal (gethash "type" item) "text"))
             do (let ((blk (copy-hash-table item)))
                  (puthash "text" (concat (gethash "text" blk) "\n[answer cut short here]") blk)
                  (aset out i blk)
                  (setq marked t)))
    out))

;;; Stall detection
;;
;; A turn that keeps calling the model and getting the same thing back
;; is stuck; a turn that keeps running tools and producing new text is
;; working, however long it takes.  Progress, not wall-clock time, is
;; the signal (tzz, 2026-10-01).  A round counts as progress when it
;; carries a tool call or text the turn has not produced before.

(defcustom efrit-loop-stall-rounds 4
  "API rounds in a row without a tool call or new text before the turn is stalled.
0 disables.  Identical tool calls are the circuit breaker's business."
  :type 'integer
  :group 'efrit)

(defvar efrit-loop--stall (make-hash-table :test 'equal)
  "Session id -> (ROUNDS-WITHOUT-PROGRESS . SEEN-TEXTS) for the current turn.")

(defun efrit-loop-stall-reset (session-id)
  "Forget SESSION-ID's stall record (a turn begins or ends, or the session is gone)."
  (remhash session-id efrit-loop--stall))

(add-hook 'efrit-session-forget-functions #'efrit-loop-stall-reset)

(defun efrit-loop--note-progress (session-id content)
  "Record what CONTENT brought for SESSION-ID; return rounds without progress."
  (let* ((rec (or (gethash session-id efrit-loop--stall)
                  (puthash session-id (cons 0 nil) efrit-loop--stall)))
         (tool nil) (new-text nil))
    (dotimes (i (length content))
      (let ((item (aref content i)))
        (when (hash-table-p item)
          (pcase (gethash "type" item)
            ("tool_use" (setq tool t))
            ("text" (let ((text (string-trim (or (gethash "text" item) ""))))
                      (when (and (not (string-empty-p text))
                                 (not (member text (cdr rec))))
                        (setq new-text t)
                        (push text (cdr rec)))))))))
    (if (or tool new-text)
        (setcar rec 0)
      (setcar rec (1+ (car rec))))
    (car rec)))

(defun efrit-loop--stalled-p (session-id content)
  "Non-nil when CONTENT makes `efrit-loop-stall-rounds' rounds without progress."
  (and (> efrit-loop-stall-rounds 0)
       (>= (efrit-loop--note-progress session-id content) efrit-loop-stall-rounds)))

;;; An answer cut at the output-token limit inside a tool call

(defcustom efrit-loop-cut-answer-limit 3
  "Answers in a row cut at the output-token limit before the turn ends.
An answer that reaches `efrit-default-max-tokens' inside a tool call
is not the end of the work.  The calls that arrived whole run, the cut
call is answered as not run, and the model sends it again in a smaller
form.  A model that is cut again and again makes no progress, and each
such answer costs the whole output limit, so the turn ends at this
count.  1 ends the turn at the first cut answer."
  :type 'integer
  :group 'efrit)

(defvar efrit-loop--cut-answers (make-hash-table :test 'equal)
  "Session id -> answers in a row that the output-token limit cut inside a tool call.")

(defun efrit-loop-cut-answers-forget (session-id)
  "Start SESSION-ID's count of cut answers over."
  (remhash session-id efrit-loop--cut-answers))

(add-hook 'efrit-session-forget-functions #'efrit-loop-cut-answers-forget)

(defun efrit-loop--mark-cut-calls (content)
  "Say in each unparsed tool call of CONTENT that the output-token limit cut it.
The text becomes the result of the call (`efrit-loop-execute-tools'),
so the model reads why the call did not run and what to send.  Returns
the names of the marked calls."
  (let ((names nil))
    (dotimes (i (length content))
      (let ((item (aref content i)))
        (when-let* ((problem (efrit-tool-use-bad-input item)))
          (puthash efrit-tool-use-bad-input-key
                   (format "%s; the answer reached the output-token limit (%s) before the call was complete, so make the call smaller: write a long file in parts, send a long list in two calls"
                           problem efrit-default-max-tokens)
                   (efrit-tool-use-input item))
          (push (gethash "name" item) names))))
    (nreverse names)))

(defun efrit-loop--effective-stop-reason (session-id name stop-reason content)
  "The stop reason to act on for an answer that ended with STOP-REASON.
CONTENT is the answer, NAME the adapter's name for the log.  An answer
that the output-token limit cut inside a tool call is acted
on as \"tool_use\": the turn goes on, up to
`efrit-loop-cut-answer-limit' such answers in a row for SESSION-ID.
Every other answer keeps its stop reason."
  (cond
   ((not (equal stop-reason "max_tokens"))
    (efrit-loop-cut-answers-forget session-id)
    stop-reason)
   ;; Only the streaming transport marks the call that was cut.  With
   ;; no mark, the last call can be incomplete and still parse, and it
   ;; would run with part of its input.  Such an answer ends the turn.
   ((not (cl-some #'efrit-tool-use-bad-input (append content nil))) stop-reason)
   (t
    (let ((count (1+ (gethash session-id efrit-loop--cut-answers 0))))
      (puthash session-id count efrit-loop--cut-answers)
      (if (>= count efrit-loop-cut-answer-limit)
          (progn
            (efrit-publish 'note
                           `((:session-id . ,session-id) (:kind . limits) (:face . warning)
                             (:text . ,(format "⏱ %d answers in a row were cut at the output-token limit inside a tool call (efrit-loop-cut-answer-limit); the turn ends"
                                               count))))
            stop-reason)
        (let* ((names (efrit-loop--mark-cut-calls content))
               (where (format "inside a tool call (%s)" (string-join names ", "))))
          (efrit-log 'warn "%s %s: answer cut at max_tokens (%s) %s; the turn goes on (%d of %d in a row)"
                     name session-id efrit-default-max-tokens where count efrit-loop-cut-answer-limit)
          (efrit-publish 'note
                         `((:session-id . ,session-id) (:kind . limits) (:face . warning)
                           (:text . ,(format "⏱ the answer was cut at %s output tokens %s; the whole calls run and the model sends the cut call again, smaller"
                                             efrit-default-max-tokens where))))
          "tool_use"))))))

(defun efrit-loop-handle-response (session adapter response)
  "Handle API RESPONSE for SESSION using ADAPTER.
Streams text content to the agent buffer, then dispatches on the
response's stop_reason."
  (let* ((name (efrit-loop-adapter-name adapter))
         (session-id (funcall (efrit-loop-adapter-id-fn adapter) session)))
    (efrit-log 'debug "%s %s: received response" name session-id)
    ;; Content has arrived; stop the thinking indicator
    (when (efrit-loop-adapter-thinking-p adapter)
      (efrit-publish 'thinking-stop `((:session-id . ,session-id))))
    (when-let* ((usage (efrit-response-usage response)))
      (efrit-log 'debug "%s %s: usage in=%s out=%s cache_write=%s cache_read=%s"
                 name session-id
                 (gethash "input_tokens" usage)
                 (gethash "output_tokens" usage)
                 (gethash "cache_creation_input_tokens" usage)
                 (gethash "cache_read_input_tokens" usage)))
    (efrit-publish 'api-response
                   `((:session-id . ,session-id)
                     (:usage . ,(efrit-response-usage response))
                     (:stop-reason . ,(efrit-response-stop-reason response))))
    (let* ((content (efrit-response-content response))
           (stop-reason (efrit-loop--effective-stop-reason
                         session-id name (efrit-response-stop-reason response) content)))
      (when content
        (efrit-loop--event adapter session-id 'message
                           `((:text . ,(format "%S" content))
                             (:role . "assistant")))
        ;; Render text content in the agent buffer -- unless the
        ;; streaming transport already did, delta by delta
        (unless efrit-loop--streamed-text
          (dotimes (i (length content))
            (let ((item (aref content i)))
              (when (and (hash-table-p item)
                         (string= (gethash "type" item) "text"))
                (efrit-publish 'text-delta `((:session-id . ,session-id)
                                             (:text . ,(gethash "text" item))))))))
        (efrit-publish 'text-end `((:session-id . ,session-id))))
      (pcase stop-reason
        ;; the look-back at the round limit came back (efrit-lookback,
        ;; 0.33.0): its status ends the turn, or a judge decides
        ;; whether it goes on when nobody is there
        ((guard (eq (efrit-lookback-phase session-id) 'looking))
         (efrit-loop--handle-look-back session adapter content))
        ;; no tool call and nothing new said, several rounds running:
        ;; the model is going round in circles; stop and say so
        ((guard (and content (efrit-loop--stalled-p session-id content)))
         (efrit-log 'warn "%s %s: no progress in %d rounds; stalled"
                    (efrit-loop-adapter-name adapter) session-id efrit-loop-stall-rounds)
         (funcall (efrit-loop-adapter-add-assistant-fn adapter) session content)
         (efrit-loop--finish session adapter "stalled"
                             (format "No progress in %d API rounds (no tool call, no new text); the turn was stopped. Say how to proceed."
                                     efrit-loop-stall-rounds)))
        ("tool_use"
         (cond
          ;; The user answered a question with a question; the model
          ;; asks again without a word.  Refuse the re-ask: the tool
          ;; result tells it to answer in text first (2026-10-20).
          ((efrit-questions-answer-first-p
            (funcall (efrit-loop-adapter-messages-fn adapter) session) content)
           (efrit-log 'info "%s %s: request_user_input without answering the user's question; refused" name session-id)
           (efrit-publish 'note `((:session-id . ,session-id) (:kind . question) (:face . warning)
                                  (:text . "⚖ asked again without answering your question; told the model to answer first")))
           (funcall (efrit-loop-adapter-add-assistant-fn adapter) session content)
           (let ((text (efrit-questions-answer-first-result
                        (funcall (efrit-loop-adapter-messages-fn adapter) session))))
             (funcall (efrit-loop-adapter-add-tool-results-fn adapter) session
                      (mapcar (lambda (use) (efrit-api-build-tool-result (nth 0 use) text t))
                              (efrit-review--tool-uses content))))
           (funcall (efrit-loop-adapter-continue-fn adapter) session))
          ((efrit-review-applies-p content (funcall (efrit-loop-adapter-id-fn adapter) session))
           (efrit-loop--review-then-execute session adapter content))
          (t
           ;; Say why there is no review row, so a missing one is
           ;; never mistaken for a missed review
           (when-let* ((why (efrit-review-skip-reason content session-id)))
             (efrit-publish 'review-skipped `((:session-id . ,session-id) (:reason . ,why))))
           (funcall (efrit-loop-adapter-execute-tools-fn adapter)
                    session content))))
        ("end_turn"
         (cond
          ;; The user cancelled mid-answer: what arrived is kept in
          ;; the history, marked, and the turn ends as interrupted
          ((efrit-response-cancelled-p response)
           (efrit-log 'info "%s %s: turn cancelled; partial answer kept" name session-id)
           (efrit-publish 'note
                          `((:session-id . ,session-id)
                            (:kind . interrupted) (:face . warning)
                            (:text . "⏹ cancelled; the answer above is incomplete")))
           (when-let* ((fn (efrit-loop-adapter-on-end-turn-fn adapter)))
             (funcall fn session (efrit-loop--mark-partial content)))
           (efrit-loop--finish session adapter "interrupted"))
          ((efrit-response-partial-p response)
           (efrit-log 'warn "%s %s: stream ended early; partial answer kept" name session-id)
           (efrit-publish 'note
                          `((:session-id . ,session-id)
                            (:kind . interrupted) (:face . warning)
                            (:text . "⏹ the stream ended early; the answer above is incomplete")))
           (when-let* ((fn (efrit-loop-adapter-on-end-turn-fn adapter)))
             (funcall fn session (efrit-loop--mark-partial content)))
           (efrit-loop--finish session adapter "end_turn"))
          (t
           (efrit-log 'info "%s %s: Claude ended turn" name session-id)
           ;; the answer's Sources line names the results it rests on
           ;; (efrit-provenance, 0.33.0)
           (efrit-provenance-note-answer session-id content)
           (when-let* ((fn (efrit-loop-adapter-on-end-turn-fn adapter)))
             (funcall fn session content))
           (efrit-loop--finish session adapter "end_turn"))))
        ;; The answer was cut at `efrit-default-max-tokens'.  It is
        ;; still an answer: end the turn as usual and say what happened,
        ;; so the user can ask for the rest or raise the limit.
        ("max_tokens"
         (efrit-log 'warn "%s %s: answer cut at max_tokens (%s)"
                    name session-id efrit-default-max-tokens)
         (efrit-publish 'note
                        `((:session-id . ,session-id)
                          (:kind . limits) (:face . warning)
                          (:text . ,(format "⏱ the answer was cut at %s output tokens (efrit-default-max-tokens); ask for the rest, or raise the limit"
                                            efrit-default-max-tokens))))
         (when-let* ((fn (efrit-loop-adapter-on-end-turn-fn adapter)))
           (funcall fn session content))
         (efrit-loop--finish session adapter "end_turn"))
        (_
         (efrit-log 'warn "%s %s: unknown stop reason: %s"
                    name session-id stop-reason)
         (efrit-loop--finish session adapter "unknown-stop-reason"
                             (format "API returned unrecognized stop reason: %S"
                                     stop-reason)))))))

;;; The round limit: look-back and judge (efrit-lookback)

(defun efrit-loop--handle-look-back (session adapter content)
  "SESSION's look-back CONTENT arrived: end the turn by its status, or ask the judge.
`finished' and `blocked' end the turn with the look-back as the answer
\(end_turn; blocked also asks the user through the adapter's question
seam when it has one).  `continue' or no status: with somebody there,
the turn ends and the user decides; with prompts answered by policy,
the judge decides, and CONTINUE lets the turn go on with the cap raised
by one step."
  (let* ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session))
         (text (efrit-lookback-content-text content))
         (status (efrit-lookback-note-answer session-id text)))
    ;; the look-back is the answer: it goes into the history as the
    ;; model's message either way
    (when-let* ((fn (efrit-loop-adapter-on-end-turn-fn adapter)))
      (funcall fn session content))
    (cond
     ((memq status '(finished blocked))
      (efrit-loop--finish session adapter "end_turn"))
     ((efrit-lookback-judge-wanted-p session-id)
      (when (efrit-loop-adapter-thinking-p adapter)
        (efrit-publish 'thinking-start `((:session-id . ,session-id) (:label . "judging..."))))
      (efrit-lookback-ask-judge
       session-id
       (lambda (verdict why)
         (efrit-loop--run-as-session
          session adapter
          (lambda ()
            (when (efrit-loop-adapter-thinking-p adapter)
              (efrit-publish 'thinking-stop `((:session-id . ,session-id))))
            (when (efrit-loop--session-active-p session adapter)
              (efrit-lookback-note-verdict session-id verdict why)
              (if (eq verdict 'continue)
                  (let* ((pending (efrit-lookback-pending-limit session-id))
                         (limit (efrit-lookback-limit-name session-id))
                         ;; the raise counts from what was used.  The
                         ;; look-back itself used an iteration past the
                         ;; cap, so a raise from the cap is reached at once
                         (used (if pending
                                   (cdr pending)
                                 (or (nth 2 (gethash session-id (efrit-loop-adapter-state-hash adapter))) 0)))
                         (granted (efrit-lookback-granted-calls
                                   session-id (car (efrit-limits-default limit))))
                         ;; clears the pending limit: read it first
                         (note (efrit-lookback-go-on session-id)))
                    ;; this turn only; the next cap asks (or judges) again
                    (efrit-limits-set limit (+ used granted) 'once
                                      (efrit-limits-project-root))
                    (funcall (efrit-loop-adapter-add-tool-results-fn adapter) session
                             (list `((type . "text") (text . ,note))))
                    (funcall (efrit-loop-adapter-continue-fn adapter) session))
                (efrit-loop--finish session adapter "end_turn"))))))))
     (t
      ;; somebody is there: the look-back says what is left, they decide
      (efrit-loop--finish session adapter "end_turn")))))

;;; Review before execution

(defun efrit-loop--review-then-execute (session adapter content)
  "Have the reviewer judge CONTENT's mutating tool calls, then act on the verdict.
On approve, execute the tools as usual.  On reject, record the
assistant turn and a rejection tool_result for every tool_use in it
\(the API needs one per call), then continue the loop so the proposer
can revise; after `efrit-review-max-rejections' consecutive rejections
the turn is handed to the user instead."
  (let* ((name (efrit-loop-adapter-name adapter))
         (session-id (funcall (efrit-loop-adapter-id-fn adapter) session))
         (messages (funcall (efrit-loop-adapter-messages-fn adapter) session)))
    (when (efrit-loop-adapter-thinking-p adapter)
      (efrit-publish 'thinking-start `((:session-id . ,session-id) (:label . "reviewing..."))))
    (efrit-review-turn
     session-id messages content
     (lambda (verdict)
      ;; The verdict arrives from a timer, outside the session.  Run
      ;; what follows as the session's code: the next iteration's clock,
      ;; its limits prompt and its project root are the session's
      ;; (0.22.2: from here the turn clock missed a 66-minute prompt)
      (efrit-loop--run-as-session
       session adapter
       (lambda ()
       (when (efrit-loop-adapter-thinking-p adapter)
         (efrit-publish 'thinking-stop `((:session-id . ,session-id))))
       (cond
        ;; the user cancelled while the reviewer was out: the turn is
        ;; gone (or about to be), nothing of the batch runs
        ((not (efrit-loop--session-active-p session adapter))
         (efrit-log 'info "%s %s: review verdict %s arrived after the turn ended; dropped"
                    name session-id (efrit-review-verdict-decision verdict)))
        ((funcall (efrit-loop-adapter-interrupt-p-fn adapter) session)
         (efrit-log 'info "%s %s: review verdict %s arrived after a cancel; the batch does not run"
                    name session-id (efrit-review-verdict-decision verdict))
         (efrit-loop--finish session adapter
                             (funcall (efrit-loop-adapter-on-interrupt-fn adapter) session)))
        (t
       (let ((count (efrit-review-note-verdict session-id (efrit-review-verdict-decision verdict)
                                               (efrit-review-batch-signature content))))
         (pcase (efrit-review-verdict-decision verdict)
           ;; the review call itself failed and the policy let the batch
           ;; through: no cover for later edits, no vouch read, the
           ;; transcript must not say a reviewer approved anything
           ((guard (efrit-review-verdict-unreviewed verdict))
            (efrit-log 'info "%s %s: batch runs unreviewed by policy (%s)" name session-id
                       (efrit-review-verdict-unreviewed verdict))
            (funcall (efrit-loop-adapter-execute-tools-fn adapter) session content))
           ('approve
            ;; later plain edits to these files this turn need no new
            ;; review (docs/designs/review-per-file.md)
            (efrit-review-remember-approved session-id content)
            ;; the reviewer may have vouched for requests the sandbox
            ;; would otherwise ask the user about (0.12.12)
            (when-let* ((vouch (efrit-review-verdict-vouch verdict)))
              ;; the reviewer judged an external Emacs to be for testing
              ;; with no alternative: the eval guard may ask the user
              ;; this turn instead of refusing (tzz, 2026-10-15).  The
              ;; level's "may vouch" gates this as it gates the sandbox
              ;; grants: a manual session hears no reviewer
              (when (and (efrit-review-vouch-emacs vouch)
                         (boundp 'efrit-review-auto-grant-threshold) efrit-review-auto-grant-threshold
                         (>= (efrit-review-vouch-confidence vouch) efrit-review-auto-grant-threshold)
                         (or (not (efrit-approval--session)) (efrit-approval-vouch-p))
                         (fboundp 'efrit-sandbox--turn-set))
                (efrit-log 'info "%s %s: reviewer allows an external Emacs this turn to be asked about (%.2f: %s)"
                           name session-id (efrit-review-vouch-confidence vouch) (efrit-review-vouch-emacs vouch))
                (efrit-sandbox--turn-set :emacs-vouched (efrit-review-vouch-emacs vouch)))
              (when (require 'efrit-review-confidence nil t)
                (dotimes (i (length content))
                  (when-let* ((use (efrit-content-item-as-tool-use (aref content i))))
                    (efrit-review-confidence-remember-grant
                     use (efrit-review-vouch-confidence vouch) (efrit-review-vouch-grant vouch))))))
            (funcall (efrit-loop-adapter-execute-tools-fn adapter) session content))
           ('reject
            (let ((reason (efrit-review-verdict-reason verdict))
                  (results nil))
              (efrit-log 'info "%s %s: reviewer rejected turn (%d consecutive)"
                         name session-id count)
              (funcall (efrit-loop-adapter-add-assistant-fn adapter) session content)
              (dotimes (i (length content))
                (when-let* ((use (efrit-content-item-as-tool-use (aref content i))))
                  (let ((text (if (efrit-review--reviewable-p (nth 1 use))
                                  (efrit-review-rejected-tool-result reason)
                                (concat efrit-review-rejected-prefix
                                        "not run: another call in this batch was rejected."))))
                    (efrit-loop--event adapter session-id 'tool_result
                                       `((:tool . ,(nth 1 use)) (:result . ,text)
                                         (:success . nil)))
                    ;; the rejected call shows as a failed tool row
                    (efrit-publish 'tool-start `((:session-id . ,session-id)
                                                 (:tool-id . ,(nth 0 use))
                                                 (:tool . ,(nth 1 use)) (:input . ,(nth 2 use))))
                    (efrit-publish 'tool-result `((:session-id . ,session-id)
                                                  (:tool-id . ,(nth 0 use))
                                                  (:tool . ,(nth 1 use)) (:result . ,text)
                                                  (:success . nil) (:elapsed . 0)))
                    (push (efrit-api-build-tool-result (nth 0 use) text t) results))))
              (funcall (efrit-loop-adapter-add-tool-results-fn adapter)
                       session (nreverse results))
              (cond
               ;; The model keeps proposing what the reviewer keeps
               ;; rejecting: it is not taking the advice.  Hand the
               ;; disagreement to the user as a question, the way
               ;; request_user_input does, and pause; the answer is the
               ;; model's next input.  Ending the turn here threw away
               ;; the work in progress (tzz, 2026-10-01: "advise the
               ;; model, don't kill the whole job").
               ;; away: drop it and go on, as the user would answer
               ((and (>= count efrit-review-max-rejections)
                     (efrit-prompt-unattended-p))
                (efrit-log 'info "%s %s: review disagreement after %d rejections; unattended, dropping it"
                           name session-id count)
                (efrit-publish 'prompt-answered-unattended
                               `((:label . "the review escalation") (:answer . "drop")
                                 (:why . ,(format "unattended: the reviewer rejected the same proposal %d times; dropped, the task goes on" count))))
                (efrit-review-forget-session session-id)
                (funcall (efrit-loop-adapter-continue-fn adapter) session))
               ((and (>= count efrit-review-max-rejections)
                     (efrit-loop-adapter-handles-waiting-p adapter))
                (efrit-loop--escalate-review session adapter content count reason))
               ;; an adapter that cannot pause (efrit-do): the old end
               ((>= count efrit-review-max-rejections)
                (efrit-loop--finish
                 session adapter "review-rejected"
                 (format "The reviewer rejected the same proposal %d times this turn. Last reason: %s"
                         count (or reason "none given"))))
               (t (funcall (efrit-loop-adapter-continue-fn adapter) session)))))))))))))))

(declare-function efrit-review-describe-batch "efrit-review")
(declare-function efrit-review-batch-signature "efrit-review")
(declare-function efrit-review-batch-allowance-key "efrit-review")
(defvar efrit-review-escalation-options)
(defvar efrit-unattended-mode)

(defun efrit-loop--escalate-review (session adapter content count reason)
  "Ask the user about a proposal the reviewer rejected COUNT times; pause the turn.
The question names the batch and the last REASON; the options let the
user allow it once, tell the model to drop it, or type their own
steer.  Delivered through the `question' path the REPL already has,
so the agent buffer shows the menu and the next input is the answer."
  (let* ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session))
         (batch (efrit-review-describe-batch content))
         (question (format "The reviewer rejected this %d times: %s\nLast reason: %s\nWhat should the model do?"
                           count (string-trim batch) (or reason "none given")))
         (options efrit-review-escalation-options))
    (efrit-log 'info "%s %s: review disagreement escalated to the user after %d rejections"
               (efrit-loop-adapter-name adapter) session-id count)
    ;; the REPL session remembers what was asked, so the answer can
    ;; be turned into an allow (see `efrit-review-answer-escalation');
    ;; the allowance is for these exact inputs, not any edit to the files
    (when-let* ((fn (efrit-loop-adapter-set-pending-question-fn adapter)))
      (funcall fn session question options
               (list :kind 'review :signature (efrit-review-batch-allowance-key content)
                     :count count :reason reason)))
    (efrit-publish 'question `((:session-id . ,session-id) (:question . ,question)
                               (:options . ,options) (:kind . review)))
    (efrit-publish 'review-escalated `((:session-id . ,session-id) (:count . ,count)
                                       (:reason . ,reason) (:batch . ,batch)))
    (efrit-loop--finish session adapter "waiting-for-user")))

;;; A permission nobody could grant (efrit-deferred)
;;
;; The sandbox, with prompts answered by policy, kept a request for
;; the user instead of denying it.  The batch's results are recorded
;; (the deferred call says it waits, the calls after it say they were
;; not run), the turn pauses as it does on the model's question, and
;; the user's answer runs the batch again: allow once, or deny and let
;; the model go on, or stop.

(defvar efrit-loop--replaying (make-hash-table :test 'equal)
  "Session ids whose tool batch is being run again after a deferred permission.
The assistant message is already in the history; the results of the
calls run again replace the ones their first run recorded (which said
they waited), the results of the calls before the deferred one stay.
Set for the one `efrit-loop-execute-tools' of the replay and cleared
by it, whatever happens inside.")

(defun efrit-loop--replaying-p (session-id)
  (gethash session-id efrit-loop--replaying))

(defun efrit-loop--set-replaying (session-id value)
  (if value (puthash session-id t efrit-loop--replaying)
    (remhash session-id efrit-loop--replaying)))

(add-hook 'efrit-session-forget-functions (lambda (session-id) (efrit-loop--set-replaying session-id nil)))

(defun efrit-loop--rewrite-tool-result (session adapter tool-id text error-p)
  "Replace TOOL-ID's result in SESSION's history with TEXT (ERROR-P as the flag).
Through ADAPTER's `rewrite-tool-result-fn'; an adapter without one
cannot pause on a deferred permission (`handles-waiting-p' nil), so
this is reached only by a bug, logged."
  (if-let* ((fn (efrit-loop-adapter-rewrite-tool-result-fn adapter)))
      (funcall fn session tool-id text error-p)
    (efrit-log 'warn "%s: no way to rewrite a tool result; the history keeps the old one"
               (efrit-loop-adapter-name adapter))))

(defun efrit-loop--pause-on-deferred (session adapter deferred)
  "Pause SESSION's turn on DEFERRED, an `efrit-deferred': a question for the user.
The question is kept on the session with the batch (it survives a
restart with the session file), published for the agent buffer and
any watcher, and the turn ends waiting-for-user."
  (let* ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session))
         (question (efrit-deferred-question deferred))
         (options (efrit-deferred-options-for deferred))
         (cap (efrit-deferred-cap deferred)))
    (efrit-log 'info "%s %s: pausing on a deferred %s (%s %s, on allow: %s)"
               (efrit-loop-adapter-name adapter) session-id
               (if cap "permission" "question")
               (or cap (efrit-deferred-tool deferred)) (efrit-deferred-target deferred)
               (efrit-deferred-on-allow deferred))
    (when-let* ((fn (efrit-loop-adapter-set-pending-question-fn adapter)))
      (funcall fn session question options (efrit-deferred-meta deferred)))
    (efrit-publish 'question `((:session-id . ,session-id) (:question . ,question)
                               (:options . ,options) (:kind . permission)))
    (efrit-publish 'permission-deferred `((:session-id . ,session-id)
                                          (:cap . ,(and cap (symbol-name cap)))
                                          (:target . ,(and (efrit-deferred-target deferred)
                                                           (format "%s" (efrit-deferred-target deferred))))
                                          (:tool . ,(efrit-deferred-tool deferred))))
    (efrit-loop--finish session adapter "waiting-for-user")))

(defun efrit-loop-answer-deferred (session adapter deferred answer)
  "Act on the user's ANSWER to DEFERRED for SESSION: run the rest of the batch again, or not.
`allow': the deferred call and the ones after it run again through
the adapter's execute function (the loop entry must exist); the calls
before it ran already and keep their results.  When DEFERRED's
`on-allow' is `grant', a one-time grant for the exact request comes
first; when it is `ask', nothing is granted and the replayed call puts
its own question to the user.  `deny': the deferred call's result now
reads as denied (or, for a question, skipped) by the user and the
skipped ones as not run; the loop goes on to the next request so the
model reads them.  `stop': nothing runs and the results read as under
`deny'; the caller ends the turn.  Returns the kind of the answer."
  (let* ((session-id (funcall (efrit-loop-adapter-id-fn adapter) session))
         (kind (efrit-deferred-answer-kind answer))
         (grants (eq (efrit-deferred-on-allow deferred) 'grant)))
    ;; a target the session file could not describe (an older format,
    ;; a hand edit) cannot be granted as "the exact request the user
    ;; saw": the answer is read as a denial and the user is told
    (when (and (eq kind 'allow) grants (null (efrit-deferred-target deferred)))
      (efrit-log 'warn "%s %s: deferred permission has no usable target; allow read as deny"
                 (efrit-loop-adapter-name adapter) session-id)
      (efrit-publish 'note `((:session-id . ,session-id) (:kind . sandbox) (:face . warning)
                             (:text . ,(format "⛨ %s: the deferred request's target could not be read back from the session; not granted, the call is denied"
                                               (or (efrit-deferred-tool deferred) "a tool")))))
      (setq kind 'deny))
    (efrit-log 'info "%s %s: deferred %s answered %s" (efrit-loop-adapter-name adapter) session-id
               (if grants "permission" "question") kind)
    (efrit-publish 'permission-answered `((:session-id . ,session-id) (:answer . ,(symbol-name kind))
                                          (:tool . ,(efrit-deferred-tool deferred))))
    (pcase kind
      ('allow
       (efrit-loop--run-as-session
        session adapter
        (lambda ()
          (when grants
            (efrit-sandbox-grant (efrit-deferred-cap deferred) (efrit-deferred-target deferred) 'once)
            (when (fboundp 'efrit-grant-history-record)
              (ignore-errors (efrit-grant-history-record (efrit-deferred-cap deferred)
                                                         (efrit-deferred-target deferred) 'once))))
          (efrit-loop--set-replaying session-id t)
          (funcall (efrit-loop-adapter-execute-tools-fn adapter) session
                   (efrit-deferred-content deferred)))))
      ('deny
       (efrit-loop--run-as-session
        session adapter
        (lambda ()
          (efrit-loop--rewrite-deferred-results session adapter deferred)
          (funcall (efrit-loop-adapter-continue-fn adapter) session))))
      (_
       (efrit-loop--run-as-session
        session adapter
        (lambda () (efrit-loop--rewrite-deferred-results session adapter deferred)))))
    kind))

(defun efrit-loop--rewrite-deferred-results (session adapter deferred)
  "In SESSION's history, make DEFERRED's call read as denied by the user and the skipped ones as not run.
A call whose allow would only have asked again (`on-allow' `ask')
reads as skipped, not denied: its own prompt was never answered.  The
rewrite keeps the `#N ' stamp each result carried, so the ids stay
unique and the next turn continues after them."
  (let ((denied (if (eq (efrit-deferred-on-allow deferred) 'grant)
                    (concat efrit-sandbox-denied-prefix
                            (efrit-sandbox-denied-tool-result
                             (efrit-sandbox-request-create
                              :cap (efrit-deferred-cap deferred) :target (efrit-deferred-target deferred)
                              :tool (efrit-deferred-tool deferred) :detail (efrit-deferred-detail deferred)
                              :asked t)))
                  (format efrit-deferred-question-skipped-result
                          (or (efrit-deferred-tool deferred) "the tool")))))
    (dolist (use (efrit-deferred-uses-from deferred))
      (let ((id (car use)))
        (efrit-loop--rewrite-tool-result
         session adapter id
         (if (equal id (efrit-deferred-tool-id deferred)) denied efrit-deferred-skipped-after-deny)
         t)))))

(declare-function efrit-grant-history-record "efrit-grant-history")

;;; Tool Execution

(defconst efrit-loop--interrupt-result
  "Error tool execution interrupted by user (C-g)"
  "Text of the tool_result recorded when C-g aborts a tool (ef-lx4c).
The API conversation stays well-formed; the result's status is
`interrupted' and the loop ends the turn instead of continuing.")

(defun efrit-loop-execute-tools (session adapter content)
  "Execute the tools Claude requested in CONTENT for SESSION via ADAPTER.
CONTENT is a vector of content blocks.  Stores the assistant response,
executes each tool_use block, collects tool_result blocks, and either
finishes the turn (session_complete, waiting-for-user, user C-g) or
continues the loop."
  (let* ((name (efrit-loop-adapter-name adapter))
         (session-id (funcall (efrit-loop-adapter-id-fn adapter) session))
         (results nil)
         (session-complete-requested nil)
         (completion-message nil)
         (waiting-for-user nil)
         (user-interrupted nil)
         (deferred nil)
         ;; a replay of part of a batch after a deferred permission
         ;; (efrit-deferred): the assistant message is in the history
         ;; and the calls run here have results there to replace.  The
         ;; flag is for this one call of the function, whatever happens
         (replaying (prog1 (efrit-loop--replaying-p session-id)
                      (efrit-loop--set-replaying session-id nil)))
         ;; the sandbox defers a request only under a loop that can
         ;; pause its turn on a question; efrit-do's one-shot loop
         ;; cannot, and denies as before
         (efrit-deferred-supported (efrit-loop-adapter-handles-waiting-p adapter)))
    ;; CRITICAL: Store Claude's full response BEFORE executing tools
    ;; This maintains proper message order for API continuation.
    (unless replaying
      (funcall (efrit-loop-adapter-add-assistant-fn adapter) session content))
    (efrit-deferred-take session-id)
    (dotimes (i (length content))
      (let* ((item (aref content i))
             (tool-use-info (efrit-content-item-as-tool-use item)))
        ;; Execute tool_use blocks only (returns nil if not a tool_use)
        (when tool-use-info
          (cond
           (user-interrupted
            ;; A C-g already aborted this turn: don't run further
            ;; tools, but still emit a tool_result for every
            ;; remaining tool_use so the conversation stays valid.
            (push (efrit-api-build-tool-result
                   (nth 0 tool-use-info)
                   "Error skipped: the turn was ended by the user (C-g)" t)
                  results))
           ;; an earlier call of this batch waits for the user: the
           ;; rest is not run now; it runs when they allow that call
           ;; (efrit-deferred, 0.33.0)
           (deferred
            (push (efrit-api-build-tool-result
                   (nth 0 tool-use-info)
                   (efrit-provenance-stamp session-id (nth 0 tool-use-info) (nth 1 tool-use-info)
                                           (nth 2 tool-use-info) efrit-deferred-skipped-result nil)
                   t)
                  results))
           ;; the stream could not parse this call's input and marked it
           ;; (efrit-api-stream--tool-input): answer the id, run nothing
           ((efrit-tool-use-bad-input item)
            (efrit-log 'warn "%s %s: tool %s (id: %s) not run: %s"
                       name session-id (nth 1 tool-use-info) (nth 0 tool-use-info)
                       (efrit-tool-use-bad-input item))
            (push (efrit-api-build-tool-result
                   (nth 0 tool-use-info)
                   (format "Error: this call was not run. %s. Send it again with complete JSON input."
                           (efrit-tool-use-bad-input item))
                   t)
                  results))
           (t
            (let* ((tool-id (nth 0 tool-use-info))
                 (tool-name (nth 1 tool-use-info))
                 (input (nth 2 tool-use-info)))
            (efrit-log 'debug "%s %s: executing tool %s (id: %s)"
                       name session-id tool-name tool-id)
            (when-let* ((fn (efrit-loop-adapter-record-tool-fn adapter)))
              (funcall fn session tool-name))
            (efrit-loop--event adapter session-id 'tool_started
                               `((:tool . ,tool-name) (:input . ,input)))
            (efrit-publish 'tool-start `((:session-id . ,session-id)
                                         (:tool-id . ,tool-id)
                                         (:tool . ,tool-name) (:input . ,input)))
            (let ((tool-start-time (current-time)))
              (let* ((result (efrit-loop--execute-single-tool
                              session adapter tool-id tool-name input))
                     (tool-result (efrit-tool-result-text result))
                     (is-session-complete (efrit-tool-result-complete-p result))
                     (is-waiting (and (efrit-loop-adapter-handles-waiting-p adapter)
                                      (efrit-tool-result-waiting-p result)))
                     (is-error (efrit-tool-result-error-p result))
                     (elapsed-secs (float-time (time-subtract (current-time)
                                                              tool-start-time))))
                (efrit-loop--event adapter session-id 'tool_result
                                   `((:tool . ,tool-name)
                                     (:result . ,tool-result)
                                     (:success . ,(not is-error))))
                (efrit-publish 'tool-result `((:session-id . ,session-id)
                                              (:tool-id . ,tool-id)
                                              (:tool . ,tool-name)
                                              (:result . ,tool-result)
                                              (:success . ,(not is-error))
                                              (:elapsed . ,elapsed-secs)))
                ;; the guard counts every call: failures by signature,
                ;; edits by file (efrit-guard, 0.33.0)
                (efrit-guard-note-call session-id tool-name input tool-result is-error)
                ;; Successful dispatches are already work-logged with
                ;; their full input by efrit-do--execute-tool; logging
                ;; here too double-counted every step (ef-c1h).  Only
                ;; dispatch failures, which never reach that point.
                (when is-error
                  (when-let* ((fn (efrit-loop-adapter-on-tool-error-fn adapter)))
                    (funcall fn session tool-result tool-name)))
                ;; Collect result for API call with error flag.  The
                ;; text the model reads carries its id (#12 …), so the
                ;; answer's Sources line can name it (efrit-provenance,
                ;; 0.33.0); the buffer row above shows the plain text
                (push (efrit-api-build-tool-result
                       tool-id
                       (efrit-provenance-stamp session-id tool-id tool-name input tool-result (not is-error))
                       is-error
                       (efrit-tool-result-blocks result))
                      results)
                ;; session_complete keeps Claude's final message for
                ;; the user (ef-ter); the dispatcher extracted it
                (when is-session-complete
                  (setq session-complete-requested t
                        completion-message (efrit-tool-result-message result)))
                ;; Only a C-g mid-tool hands control back to the user.
                ;; A sandbox or permission denial is an ordinary failed
                ;; tool result: the model reads it and carries on, as
                ;; it would after a failed command.
                (when (efrit-tool-result-interrupted-p result)
                  (setq user-interrupted t))
                (when is-waiting
                  (setq waiting-for-user t))
                ;; the sandbox kept a question for the user instead of
                ;; saying no: this batch pauses here
                (when-let* ((d (efrit-deferred-take session-id)))
                  (setf (efrit-deferred-tool-id d) tool-id)
                  (setq deferred (efrit-deferred-record d content)))))))))))
    (efrit-log 'info "%s %s: executed %d tools" name session-id (length results))
    ;; Send results back to Claude if any tools were executed.  The
    ;; replayed part of a batch replaces, call by call, the results
    ;; its first run recorded (the deferred and skipped ones), so one
    ;; tool_use has one result and the earlier calls keep theirs
    (when results
      (setq results (nreverse results))
      (if replaying
          (dolist (r results)
            ;; `efrit-api-build-tool-result' blocks: alists with symbol keys
            (efrit-loop--rewrite-tool-result session adapter
                                             (alist-get 'tool_use_id r)
                                             (alist-get 'content r)
                                             (alist-get 'is_error r)))
        (funcall (efrit-loop-adapter-add-tool-results-fn adapter) session results)))
    ;; A turn going round is told once, in the system prompt of its
    ;; next request (efrit-guard, 0.33.0); the check runs here, where
    ;; the counts are complete for this round.  The resume note of a
    ;; continued turn was delivered with this round's request.
    (unless (or user-interrupted session-complete-requested)
      (efrit-guard-check session-id)
      (efrit-lookback-after-tools session-id))
    ;; Steering: what the user said while the tools ran goes out with
    ;; their results, so the model reads it before its next step.
    (when-let* ((fn (efrit-loop-adapter-before-request-fn adapter)))
      (funcall fn session))
    (cond
     ;; A C-g mid-tool ends the turn cleanly (ef-lx4c): tool_results
     ;; are already recorded above, so the next user input can
     ;; continue the session.
     (user-interrupted
      (efrit-log 'info "%s %s: turn interrupted by user during tool execution"
                 name session-id)
      (efrit-loop--finish session adapter "interrupted"))
     ;; A permission nobody could grant: the turn pauses as on a
     ;; question; the answer runs this batch again (efrit-deferred)
     ((and deferred (efrit-loop-adapter-handles-waiting-p adapter))
      (efrit-loop--pause-on-deferred session adapter deferred))
     (session-complete-requested
      (efrit-log 'info "%s %s: session_complete signal detected, stopping loop"
                 name session-id)
      ;; the completion message is the answer: its Sources line counts;
      ;; a model that writes the answer as text and then calls
      ;; session_complete with a bare summary (Opus 5 on the direct
      ;; API, 2026-12-10 live) has the line in the text block of the
      ;; same response
      (unless (efrit-provenance-note-answer session-id nil completion-message)
        (efrit-provenance-note-answer session-id content))
      (efrit-loop--finish session adapter "session-complete"
                          nil completion-message))
     ;; request_user_input pauses the turn; the user's answer arrives
     ;; via the next continue call (ef-dcn).
     (waiting-for-user
      (efrit-loop--finish session adapter "waiting-for-user"))
     (t
      (funcall (efrit-loop-adapter-continue-fn adapter) session)))))

(defun efrit-loop--execute-single-tool (session adapter tool-id tool-name input)
  "Execute single TOOL-NAME with INPUT for SESSION via ADAPTER.
TOOL-ID is the tool use ID from Claude's response.  Wraps execution
with error handling and validation.  Returns an `efrit-tool-result';
a dispatcher that still returns a string gets it wrapped as ok."
  (let ((name (efrit-loop-adapter-name adapter))
        (session-id (funcall (efrit-loop-adapter-id-fn adapter) session)))
    (condition-case err
        (progn
          ;; Validate input structure
          (unless (hash-table-p input)
            (error "Tool input must be a hash table, got %s" (type-of input)))
          (let ((tool-item (make-hash-table :test 'equal)))
            (puthash "id" tool-id tool-item)
            (puthash "name" tool-name tool-item)
            (puthash "input" input tool-item)
            ;; Execute the tool, letting the adapter establish dynamic
            ;; context around dispatch (e.g. the REPL tool session)
            (let* ((wrap (efrit-loop-adapter-wrap-dispatch-fn adapter))
                   (run (efrit-loop-adapter-dispatch-fn adapter))
                   (dispatch (lambda () (funcall run tool-item)))
                   ;; both transports deliver the response from a
                   ;; process sentinel or a timer, where Emacs binds
                   ;; `inhibit-quit' to t: without this binding a C-g
                   ;; during a tool was never a `quit' here, it waited
                   ;; and landed in the next prompt
                   (result (let ((inhibit-quit nil))
                             (if wrap
                                 (funcall wrap session dispatch)
                               (funcall dispatch)))))
              (unless (efrit-tool-result-p result)
                (error "Dispatcher for %s returned %s, not an efrit-tool-result"
                       tool-name (type-of result)))
              (efrit-log 'debug "%s %s: tool %s returned %d chars (%s%s)"
                         name session-id tool-name (length (efrit-tool-result-text result))
                         (efrit-tool-result-status result)
                         (if (efrit-tool-result-signal result)
                             (format ", %s" (efrit-tool-result-signal result)) ""))
              result)))
      ;; C-g signals `quit', which an (error ...) handler does NOT
      ;; catch: it used to unwind the entire turn, leaving the UI
      ;; stuck on a running spinner and the session silently dead
      ;; (ef-lx4c).  Convert it into a distinguished tool result so
      ;; efrit-loop-execute-tools can end the turn cleanly.
      (quit
       (efrit-log 'warn "%s %s: user interrupted (C-g) during tool %s"
                  name session-id tool-name)
       (efrit-tool-result-fail efrit-loop--interrupt-result 'interrupted))
      ;; An error signal escaping the dispatch means efrit's own
      ;; machinery failed, not the model's tool input — say so, or the
      ;; model burns turns debugging efrit (ef-hn6).  The message is
      ;; not read for an interrupt: `quit' above is the only one.
      (error
       (let ((formatted-error (format "Error inside efrit's dispatch of %s (not caused by your tool input): %s. Do not debug efrit internals. Retry the tool call once; if the error persists, stop and report it to the user."
                                      tool-name (error-message-string err))))
         (efrit-log 'error "%s %s: %s" name session-id formatted-error)
         (efrit-tool-result-fail formatted-error 'error))))))

(provide 'efrit-loop)

;;; efrit-loop.el ends here
