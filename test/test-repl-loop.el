;;; test-repl-loop.el --- Tests for efrit-repl-loop -*- lexical-binding: t; -*-

;;; Commentary:
;; Mocked tests for the REPL agentic loop over the shared engine
;; (efrit-loop, ef-0t4).  The API call and tool dispatch are stubbed,
;; so these run without network access and verify the wiring: turn
;; lifecycle, message accumulation, waiting-for-user pause, and the
;; API error path.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-do)

;;; Mock Helpers

(defun test-repl-loop--make-text (text)
  "Create a text content block with TEXT."
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "type" "text" ht)
    (puthash "text" text ht)
    ht))

(defun test-repl-loop--make-tool-use (id name input-alist)
  "Create a tool_use content block with ID, NAME, and INPUT-ALIST."
  (let ((ht (make-hash-table :test 'equal))
        (input (make-hash-table :test 'equal)))
    (dolist (pair input-alist)
      (puthash (car pair) (cdr pair) input))
    (puthash "type" "tool_use" ht)
    (puthash "id" id ht)
    (puthash "name" name ht)
    (puthash "input" input ht)
    ht))

(defun test-repl-loop--make-response (content stop-reason)
  "Create a mock API response with CONTENT vector and STOP-REASON."
  (let ((response (make-hash-table :test 'equal)))
    (puthash "content" content response)
    (puthash "stop_reason" stop-reason response)
    response))

(defmacro test-repl-loop--with-mocks (responses tool-result &rest body)
  "Run BODY with the REPL API and tool dispatch stubbed.
RESPONSES is a form evaluating to a list of mock responses, returned
in order by the stubbed API call (synchronously).  A string in
RESPONSES is delivered as an API error.  TOOL-RESULT is the string
every stubbed tool dispatch returns."
  (declare (indent 2) (debug t))
  `(let ((test-responses ,responses)
         ;; These tests exercise the loop, not the reviewer (on by
         ;; default); test-review covers the review path with its own
         ;; stub.  Left on, the reviewer's unstubbed API call would
         ;; fail and be approved by policy -- passing, for the wrong
         ;; reason.
         (efrit-review-enabled nil))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (_session _messages callback)
                  (let ((response (pop test-responses)))
                    (cond ((stringp response) (funcall callback nil response))
                          (response (funcall callback response nil))
                          (t (funcall callback nil "mock response queue empty"))))))
               ((symbol-function 'efrit-do--execute-tool-string)
                (lambda (_tool-item) ,tool-result))
               ;; Agent buffer rendering is irrelevant here
               ((symbol-function 'efrit-agent-set-status) #'ignore))
       (unwind-protect
           (progn ,@body)
         (clrhash efrit-repl-loop--active)))))

;;; Tests

(ert-deftest test-repl-loop-cancelled-answer-is-kept-and-marked ()
  "A response marked cancelled (text arrived, then C-g) ends the turn
as interrupted but the text stays in the history with a cut note; a
stream that ended early is kept the same way and ends as end_turn."
  (let ((session (efrit-repl-session-create))
        (turn-reason nil) (notes nil))
    (test-repl-loop--with-mocks
        (list (let ((r (test-repl-loop--make-response
                        (vector (test-repl-loop--make-text "Half an ans")) "end_turn")))
                (puthash "efrit_cancelled" t r) r)
              (let ((r (test-repl-loop--make-response
                        (vector (test-repl-loop--make-text "Cut by the network")) "end_turn")))
                (puthash "efrit_partial" t r) r))
        "unused"
      (let ((sub (lambda (e) (push (alist-get :text e) notes))))
        (efrit-subscribe 'note sub)
        (unwind-protect
            (progn
              (efrit-repl-continue session "q1" (lambda (_s reason) (setq turn-reason reason)))
              (should (equal turn-reason "interrupted"))
              (should (eq (efrit-repl-session-status session) 'idle))
              (let ((last (car (last (efrit-repl-session-api-messages session)))))
                (should (equal "assistant" (alist-get 'role last)))
                (should (equal "Half an ans\n[answer cut short here]"
                               (gethash "text" (aref (alist-get 'content last) 0)))))
              (should (cl-some (lambda (n) (string-match-p "cancelled" n)) notes))
              (efrit-repl-continue session "q2" (lambda (_s reason) (setq turn-reason reason)))
              (should (equal turn-reason "end_turn"))
              (should (cl-some (lambda (n) (string-match-p "ended early" n)) notes))
              (should (= 4 (length (efrit-repl-session-api-messages session)))))
          (efrit-unsubscribe 'note sub))))))

(ert-deftest test-repl-loop-tool-round-trip-ends-idle ()
  "A turn with one tool call accumulates messages and returns to idle."
  (let ((session (efrit-repl-session-create))
        (turn-reason nil))
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-text "Computing.")
                       (test-repl-loop--make-tool-use
                        "tool-1" "eval_sexp" '(("expr" . "(+ 2 2)"))))
               "tool_use")
              (test-repl-loop--make-response
               (vector (test-repl-loop--make-text "The answer is 4."))
               "end_turn"))
        "4"
      (efrit-repl-continue session "what is 2+2?"
                           (lambda (_s reason) (setq turn-reason reason)))
      (should (equal turn-reason "end_turn"))
      (should (eq (efrit-repl-session-status session) 'idle))
      (should-not (efrit-repl-loop-active-p session))
      ;; user, assistant tool_use, user tool_result, assistant final
      (let ((messages (efrit-repl-session-api-messages session)))
        (should (= (length messages) 4))
        (should (equal (mapcar (lambda (m) (alist-get 'role m)) messages)
                       '("user" "assistant" "user" "assistant")))))))

(ert-deftest test-repl-loop-sandbox-denial-continues-turn ()
  "A sandbox denial is a failed tool result: the model answers after it.
The turn does not end at the denial (it used to), and the model's
follow-up response is delivered."
  (require 'efrit-sandbox)
  (let ((session (efrit-repl-session-create))
        (turn-reason nil))
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-tool-use
                        "tool-1" "shell_exec" '(("command" . "cat ~/x"))))
               "tool_use")
              (test-repl-loop--make-response
               (vector (test-repl-loop--make-text "No access to that file; here is what I can do."))
               "end_turn"))
        (concat efrit-sandbox-denied-prefix "run shell commands. The user declined.")
      (efrit-repl-continue session "read my notes"
                           (lambda (_s reason) (setq turn-reason reason)))
      (should (equal turn-reason "end_turn"))
      (should (eq (efrit-repl-session-status session) 'idle))
      (let ((messages (efrit-repl-session-api-messages session)))
        (should (= (length messages) 4))
        ;; the denial went back as an is_error tool_result (behind its
        ;; result id, efrit-provenance 0.33.0)
        (let* ((tr (nth 2 messages))
               (block (aref (alist-get 'content tr) 0)))
          (should (eq (alist-get 'is_error block) t))
          (should (string-prefix-p efrit-sandbox-denied-prefix
                                   (efrit-provenance-strip (alist-get 'content block)))))))))

(ert-deftest test-repl-loop-steer-delivered-with-tool-results ()
  "A `steer' event during a turn puts its text into the user message
that carries the next tool results, as a text block after them; a
`steered' event says so.  Steering that finds no tool round is queued
when the turn ends."
  (let* ((session (efrit-repl-session-create))
         (turn-reason nil) (steered nil) (queued-steers nil)
         (listener (lambda (e) (push (alist-get :text e) steered)))
         (queued-listener (lambda (e) (push (alist-get :text e) queued-steers))))
    (efrit-subscribe 'steered listener)
    (efrit-subscribe 'steer-queued queued-listener)
    (unwind-protect
        (test-repl-loop--with-mocks
            (list (test-repl-loop--make-response
                   (vector (test-repl-loop--make-tool-use
                            "tool-1" "eval_sexp" '(("expr" . "(+ 2 2)"))))
                   "tool_use")
                  (test-repl-loop--make-response
                   (vector (test-repl-loop--make-text "Done, in French."))
                   "end_turn"))
            "4"
          ;; The mock API is synchronous, so steer before the turn: the
          ;; event lands on the working session as soon as it exists.
          (cl-letf* ((orig (symbol-function 'efrit-repl-loop--api-call))
                     ((symbol-function 'efrit-repl-loop--api-call)
                      (lambda (s messages callback)
                        (when (= 1 (length messages))
                          (efrit-publish 'steer `((:session-id . ,(efrit-repl-session-id s))
                                                  (:text . "answer in French"))))
                        (funcall orig s messages callback))))
            (efrit-repl-continue session "what is 2+2?"
                                 (lambda (_s reason) (setq turn-reason reason))))
          (should (equal turn-reason "end_turn"))
          (should (equal '("answer in French") steered))
          (let* ((messages (efrit-repl-session-api-messages session))
                 (results (nth 2 messages))
                 (blocks (append (alist-get 'content results) nil)))
            (should (= 4 (length messages)))
            (should (equal "user" (alist-get 'role results)))
            (should (= 2 (length blocks)))
            (should (equal "tool_result" (alist-get 'type (nth 0 blocks))))
            (should (equal "text" (alist-get 'type (nth 1 blocks))))
            (should (string-prefix-p efrit-repl-steering-frame (alist-get 'text (nth 1 blocks))))
            (should (string-suffix-p "answer in French" (alist-get 'text (nth 1 blocks)))))
          (should-not (efrit-repl-session-steering session))
          ;; A steer with no tool round left: queued at turn end
          (efrit-repl-session-steer session "and shorter")
          (efrit-repl-loop--end-turn session "end_turn")
          (should (equal '("and shorter") (efrit-repl-session-queue session)))
          ;; and it is announced, so the transcript can say so under the line
          (should (equal '("and shorter") queued-steers))
          (should-not (efrit-repl-session-steering session)))
      (efrit-unsubscribe 'steered listener)
      (efrit-unsubscribe 'steer-queued queued-listener))))

(ert-deftest test-repl-loop-cancelled-request-publishes-turn-complete ()
  "A stream cancelled by the user ends the turn as interrupted AND
publishes turn-complete, like every other ending."
  (let* ((session (efrit-repl-session-create))
         (seen nil)
         (listener (lambda (e) (push (alist-get :stop-reason e) seen))))
    (efrit-subscribe 'turn-complete listener)
    (unwind-protect
        (progn
          (puthash (efrit-repl-session-id session) (list session nil 1) efrit-repl-loop--active)
          (efrit-repl-session-set-status session 'working)
          (efrit-repl-loop--on-api-error session "interrupted")
          (should (equal '("interrupted") seen))
          (should (eq 'idle (efrit-repl-session-status session))))
      (efrit-unsubscribe 'turn-complete listener)
      (clrhash efrit-repl-loop--active))))

(ert-deftest test-repl-loop-c-g-ends-turn ()
  "C-g during a tool still ends the turn as interrupted."
  (let ((session (efrit-repl-session-create))
        (turn-reason nil))
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-tool-use
                        "tool-1" "eval_sexp" '(("expr" . "(sleep-for 9)"))))
               "tool_use"))
        (signal 'quit nil)
      (efrit-repl-continue session "wait"
                           (lambda (_s reason) (setq turn-reason reason)))
      (should (equal turn-reason "interrupted")))))

(ert-deftest test-repl-loop-waiting-for-user-pauses-turn ()
  "A request_user_input result pauses the turn in waiting status."
  (let ((session (efrit-repl-session-create))
        (turn-reason nil))
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-tool-use
                        "tool-1" "request_user_input" '(("prompt" . "Which?"))))
               "tool_use"))
        "[WAITING-FOR-USER] Which?"
      (efrit-repl-continue session "do the thing"
                           (lambda (_s reason) (setq turn-reason reason)))
      (should (equal turn-reason "waiting-for-user"))
      (should (eq (efrit-repl-session-status session) 'waiting))
      (should-not (efrit-repl-loop-active-p session)))))

(ert-deftest test-repl-loop-recovers-a-stale-working-session ()
  "A session left `working' with no loop (a reload dropped the loop
table) is ended as interrupted the next time something asks whether
it is busy; a held (pretend-busy) session is left alone."
  (let ((session (efrit-repl-session-create)) (seen nil))
    (cl-letf (((symbol-function 'efrit-agent-set-status) #'ignore))
      (let ((listener (lambda (e) (push (alist-get :stop-reason e) seen))))
        (efrit-subscribe 'turn-complete listener)
        (unwind-protect
            (progn
              (efrit-repl-session-set-status session 'working)
              (should (efrit-repl-loop-recover-stale session))
              (should (eq 'idle (efrit-repl-session-status session)))
              (should (equal '("interrupted") seen))
              ;; a call the dead turn left open is answered at once, as
              ;; one that may have had effects (0.33.0)
              (setf (efrit-repl-session-api-messages session)
                    (list '((role . "user") (content . "go"))
                          `((role . "assistant") (content . ,(vector (test-repl-loop--make-tool-use "t1" "shell_exec" nil))))))
              (efrit-repl-session-set-status session 'working)
              (should (efrit-repl-loop-recover-stale session))
              (should (= 3 (length (efrit-repl-session-api-messages session))))
              (should (string-match-p "may have had effects"
                                      (alist-get 'content (aref (alist-get 'content (nth 2 (efrit-repl-session-api-messages session))) 0))))
              ;; held: not stale
              (efrit-repl-loop-hold session)
              (should-not (efrit-repl-loop-recover-stale session))
              (should (eq 'working (efrit-repl-session-status session)))
              (efrit-repl-loop-release session)
              (should (eq 'idle (efrit-repl-session-status session))))
          (efrit-unsubscribe 'turn-complete listener))))))

(ert-deftest test-repl-loop-recovers-a-dead-loop-entry ()
  "A loop entry that never sent a request (iteration 0, no stream, no
tool) is stale even though it exists: 2026-10-21 such an entry kept
a session `working' for an hour and every RET steered into it.  Its
undelivered steering becomes queued input.  An entry at iteration 1,
or with a stream in flight, is not touched."
  (let ((session (efrit-repl-session-create)) (seen nil))
    (cl-letf (((symbol-function 'efrit-agent-set-status) #'ignore))
      (let ((listener (lambda (e) (push (alist-get :stop-reason e) seen)))
            (id (efrit-repl-session-id session)))
        (efrit-subscribe 'turn-complete listener)
        (unwind-protect
            (progn
              (efrit-repl-session-set-status session 'working)
              (puthash id (list session nil 0) efrit-repl-loop--active)
              (setf (efrit-repl-session-steering session) '("ping"))
              (should (efrit-repl-loop--entry-dead-p session))
              (should (efrit-repl-loop-recover-stale session))
              (should (eq 'idle (efrit-repl-session-status session)))
              (should-not (efrit-repl-loop-active-p session))
              (should (equal '("interrupted") seen))
              (should (equal '("ping") (efrit-repl-session-queue session)))
              ;; iteration 1: a request went out, not dead
              (efrit-repl-session-set-status session 'working)
              (puthash id (list session nil 1) efrit-repl-loop--active)
              (should-not (efrit-repl-loop--entry-dead-p session))
              (should-not (efrit-repl-loop-recover-stale session))
              ;; iteration 0 with a stream of this session in flight: not dead
              (puthash id (list session nil 0) efrit-repl-loop--active)
              (cl-letf (((symbol-function 'efrit-api-stream-active-p)
                         (lambda (sid) (equal sid id))))
                (should-not (efrit-repl-loop--entry-dead-p session))))
          (remhash id efrit-repl-loop--active)
          (efrit-unsubscribe 'turn-complete listener))))))

(ert-deftest test-repl-loop-empty-response-is-a-transport-failure ()
  "A response with no content (or only blank text) goes to efrit-reconnect
as a failure in transit: the same request is sent again and the turn
goes on with the real answer (0.33.0)."
  (require 'efrit-reconnect)
  (should (efrit-reconnect-transient-p efrit-loop-empty-response-error))
  (let ((session (efrit-repl-session-create)) (reason nil) (retries nil))
    (cl-letf (((symbol-function 'efrit-reconnect-handle-failure)
               (lambda (_id error retry _ask)
                 (push error retries)
                 ;; retry at once, as the probe would after its pause
                 (funcall retry)
                 t)))
      (test-repl-loop--with-mocks
          (list (test-repl-loop--make-response (vector) "end_turn")
                (test-repl-loop--make-response (vector (test-repl-loop--make-text "   ")) "end_turn")
                (test-repl-loop--make-response (vector (test-repl-loop--make-text "real answer")) "end_turn"))
          "ok"
        (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
        (should (equal reason "end_turn"))
        (should (= 2 (length retries)))
        (should (cl-every (lambda (e) (string-prefix-p "empty response" e)) retries))
        (should (equal "real answer" (efrit-repl-session-last-answer session)))))))

(ert-deftest test-repl-loop-empty-response-three-times-ends-the-turn ()
  "The same request answered empty `efrit-loop-empty-response-limit' times in
a row ends the turn as an API error instead of another retry: the live
drive of 2026-12-09 re-sent a look-back four times over two minutes.
The error text must not read as transient to efrit-reconnect."
  (require 'efrit-reconnect)
  (let ((session (efrit-repl-session-create)) (reason nil) (retries nil) (final nil))
    (cl-letf (((symbol-function 'efrit-reconnect-handle-failure)
               (lambda (_id error retry _ask)
                 (if (efrit-reconnect-transient-p error)
                     (progn (push error retries) (funcall retry) t)
                   (setq final error)
                   nil))))
      (test-repl-loop--with-mocks
          (list (test-repl-loop--make-response (vector) "end_turn")
                (test-repl-loop--make-response (vector) "end_turn")
                (test-repl-loop--make-response (vector) "end_turn")
                (test-repl-loop--make-response (vector (test-repl-loop--make-text "never sent")) "end_turn"))
          "ok"
        (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
        (should (equal reason "api-error"))
        (should (= (1- efrit-loop-empty-response-limit) (length retries)))
        (should (string-match-p "returned nothing 3 times" final))
        (should-not (efrit-reconnect-transient-p final))
        (should-not (equal "never sent" (efrit-repl-session-last-answer session)))))))

(ert-deftest test-repl-loop-empty-max-tokens-answer-is-not-sent-again ()
  "An answer that stops at the output-token limit with no text and no
tool call ends the turn at once.  The same request spends the whole
limit again: on 2026-12-16 five such answers were each sent again
\(163,840 output tokens, 28.6 minutes).  The error names the limit and
does not read as transient to efrit-reconnect."
  (require 'efrit-reconnect)
  (dolist (content (list (vector) (vector (test-repl-loop--make-text "  "))))
    (let ((session (efrit-repl-session-create)) (reason nil) (retries nil) (final nil))
      (cl-letf (((symbol-function 'efrit-reconnect-handle-failure)
                 (lambda (_id error retry _ask)
                   (if (efrit-reconnect-transient-p error)
                       (progn (push error retries) (funcall retry) t)
                     (setq final error)
                     nil))))
        (test-repl-loop--with-mocks
            (list (test-repl-loop--make-response content "max_tokens")
                  (test-repl-loop--make-response (vector (test-repl-loop--make-text "never sent")) "end_turn"))
            "ok"
          (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
          (message "content %S: reason %S, retries %S, final %S" content reason retries final)
          (should (equal reason "api-error"))
          (should (null retries))
          (should (stringp final))
          (should (string-match-p "output-token limit" final))
          (should (string-match-p "efrit-default-max-tokens" final))
          (should-not (efrit-reconnect-transient-p final))
          (should-not (equal "never sent" (efrit-repl-session-last-answer session))))))))

(ert-deftest test-repl-loop-thinking-only-max-tokens-answer-ends-the-turn ()
  "An answer cut at the output-token limit that holds only a signed
thinking block is not empty.  It ends the turn with the note about the
limit, and the request is not sent again."
  (require 'efrit-reconnect)
  (let ((session (efrit-repl-session-create)) (reason nil) (retries 0) (notes nil)
        (thinking (make-hash-table :test 'equal)))
    (puthash "type" "thinking" thinking)
    (puthash "thinking" "a long plan" thinking)
    (puthash "signature" "sig" thinking)
    (cl-letf (((symbol-function 'efrit-reconnect-handle-failure)
               (lambda (_id _error retry _ask) (cl-incf retries) (funcall retry) t)))
      (test-repl-loop--with-mocks
          (list (test-repl-loop--make-response (vector thinking) "max_tokens")
                (test-repl-loop--make-response (vector (test-repl-loop--make-text "never sent")) "end_turn"))
          "ok"
        (let ((fn (lambda (event) (push (alist-get :text event) notes))))
          (efrit-subscribe 'note fn)
          (unwind-protect
              (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
            (efrit-unsubscribe 'note fn)))
        (message "reason %S, retries %d, notes %S" reason retries notes)
        (should (equal reason "end_turn"))
        (should (= 0 retries))
        (should (cl-some (lambda (n) (string-match-p "cut at [0-9]+ output tokens" n)) notes))))))

(ert-deftest test-repl-loop-refusal-ends-the-turn-at-once ()
  "A response with stop_reason refusal and no content is the route's
content filter, not transit: no retry, the turn ends as an API error
whose text names the refusal (2026-12-10 live, phase 2: three identical
refusals, then a 180 s wait for a prompt that could not come)."
  (require 'efrit-reconnect)
  (let ((session (efrit-repl-session-create)) (reason nil) (retries nil) (final nil))
    (cl-letf (((symbol-function 'efrit-reconnect-handle-failure)
               (lambda (_id error retry _ask)
                 (if (efrit-reconnect-transient-p error)
                     (progn (push error retries) (funcall retry) t)
                   (setq final error)
                   nil))))
      (test-repl-loop--with-mocks
          (list (test-repl-loop--make-response (vector) "refusal")
                (test-repl-loop--make-response (vector (test-repl-loop--make-text "never sent")) "end_turn"))
          "ok"
        (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
        (should (equal reason "api-error"))
        (should (= 0 (length retries)))
        (should (string-match-p "stop_reason refusal" final))
        (should-not (efrit-reconnect-transient-p final))
        (should-not (equal "never sent" (efrit-repl-session-last-answer session)))))))

(ert-deftest test-repl-loop-tool-call-cut-at-max-tokens-continues-the-turn ()
  "An answer cut at the output-token limit inside a tool call does not end the turn.
The complete call of the batch runs, the cut call is answered as not
run with the reason, and the next request goes out (2026-12-16 and
2026-12-17: three answers were cut inside an edit_file, a todo_write
and a create_file call, each turn ended there, and the user had to
type \"keep going\")."
  (let ((session (efrit-repl-session-create)) (reason nil))
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-tool-use "t1" "eval_sexp" '(("expr" . "1")))
                       (test-repl-loop--make-tool-use
                        "t2" "create_file"
                        `((,efrit-tool-use-bad-input-key
                           . "the input JSON of this tool call did not parse (End of file while parsing JSON; 41 characters received)"))))
               "max_tokens")
              (test-repl-loop--make-response (vector (test-repl-loop--make-text "done")) "end_turn"))
        "ok"
      (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
      (let ((history (format "%S" (efrit-repl-session-api-messages session))))
        (message "reason %S, responses left %d, history: %s" reason (length test-responses) history)
        (should (null test-responses))
        (should (equal reason "end_turn"))
        (should (equal "done" (efrit-repl-session-last-answer session)))
        (should (string-match-p "this call was not run" history))
        (should (string-match-p "output-token limit" history))))))

(ert-deftest test-repl-loop-unmarked-call-in-a-cut-answer-does-not-run ()
  "An answer cut at the output-token limit whose calls carry no cut mark ends the turn.
Only the streaming transport marks the call that was cut.  Without
the mark the last call can be incomplete and still parse, and it must
not run with part of its input."
  (let ((session (efrit-repl-session-create)) (reason nil) (ran 0))
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-tool-use "t1" "create_file" '(("path" . "x.txt"))))
               "max_tokens")
              (test-repl-loop--make-response (vector (test-repl-loop--make-text "never sent")) "end_turn"))
        (progn (setq ran (1+ ran)) "ok")
      (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
      (message "reason %S, tools run %d, responses left %d" reason ran (length test-responses))
      (should (equal reason "end_turn"))
      (should (= 0 ran))
      (should (= 1 (length test-responses))))))

(defconst test-repl-loop--overflow-error
  "API Error: {\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\",\"message\":\"prompt is too long: 1200 tokens > 1000 maximum\"}}curl: (22) The requested URL returned error: 400"
  "The error of a request over the context window, as the streaming transport reports it.")

(defun test-repl-loop--tool-heavy-session ()
  "A session whose history holds three tool results of 700 characters."
  (let ((session (efrit-repl-session-create)))
    (efrit-repl-session-add-user-message session "q")
    (dotimes (i 3)
      (let ((id (format "old-%d" i)))
        (efrit-repl-session-add-assistant-message
         session (vector (test-repl-loop--make-tool-use id "read_file" '(("path" . "a")))))
        (efrit-repl-session-add-tool-result session id (make-string 700 ?r))))
    (efrit-repl-session-add-assistant-message session (vector (test-repl-loop--make-text "a")))
    session))

(defun test-repl-loop--tool-result-texts (session)
  "The text of each tool result in SESSION's history, oldest first."
  (cl-loop for message in (efrit-repl-session-api-messages session)
           when (efrit-repl-session-tool-result-message-p message)
           collect (alist-get 'content (aref (alist-get 'content message) 0))))

(ert-deftest test-repl-loop-prompt-too-long-elides-and-sends-again-once ()
  "A request that the API refuses as too long does not end the turn.
The history is elided with the count that the error states, and the
request goes out again.  A session stopped on \"prompt is too long:
1002399 tokens > 1000000 maximum\", and every later input failed the
same way, because it sent the same history (2026-12-18)."
  (let ((efrit-repl-context-budget nil)
        (efrit-repl-context-headroom 0.15)
        (efrit-usage-context-window 1000000)
        (efrit-usage-context-windows nil)
        ;; this test counts the elisions that make the request fit
        (efrit-repl-context-compress-to nil)
        (session (test-repl-loop--tool-heavy-session))
        (reason nil) (notes nil))
    (test-repl-loop--with-mocks
        (list test-repl-loop--overflow-error
              (test-repl-loop--make-response (vector (test-repl-loop--make-text "done")) "end_turn"))
        "unused"
      (let ((sub (lambda (e) (push (alist-get :text e) notes))))
        (efrit-subscribe 'note sub)
        (unwind-protect
            (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
          (efrit-unsubscribe 'note sub)))
      (let ((results (test-repl-loop--tool-result-texts session)))
        (message "reason %S, responses left %d, notes %S, result lengths %S"
                 reason (length test-responses) notes (mapcar #'length results))
        (should (equal reason "end_turn"))
        (should (null test-responses))
        (should (equal "done" (efrit-repl-session-last-answer session)))
        ;; 1200 counted, 1000 allowed: down to 850 takes the two oldest results
        (should (string-prefix-p "[elided: " (nth 0 results)))
        (should (string-prefix-p "[elided: " (nth 1 results)))
        (should (= 700 (length (nth 2 results))))
        (should (cl-some (lambda (note) (string-match-p "1200 tokens" note)) notes))))))

(ert-deftest test-repl-loop-prompt-too-long-twice-ends-the-turn ()
  "The refused request is sent again once.  A second refusal ends the turn
with the error.  The next turn sends again once more."
  (let ((efrit-repl-context-budget nil)
        (efrit-repl-context-headroom 0.15)
        (efrit-usage-context-window 1000000)
        (efrit-usage-context-windows nil)
        (session (test-repl-loop--tool-heavy-session))
        (reason nil))
    (test-repl-loop--with-mocks
        (list test-repl-loop--overflow-error
              test-repl-loop--overflow-error
              (test-repl-loop--make-response (vector (test-repl-loop--make-text "never sent")) "end_turn"))
        "unused"
      (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
      (message "first turn: reason %S, responses left %d" reason (length test-responses))
      (should (equal reason "api-error"))
      (should (= 1 (length test-responses)))
      (setq test-responses
            (list test-repl-loop--overflow-error
                  (test-repl-loop--make-response (vector (test-repl-loop--make-text "second turn")) "end_turn")))
      (efrit-repl-continue session "again" (lambda (_s r) (setq reason r)))
      (message "second turn: reason %S, responses left %d, result lengths %S"
               reason (length test-responses)
               (mapcar #'length (test-repl-loop--tool-result-texts session)))
      (should (equal reason "end_turn"))
      (should (equal "second turn" (efrit-repl-session-last-answer session))))))

(ert-deftest test-repl-loop-todos-and-notes-stay-out-of-the-system-prompt ()
  "The TODO list and the project notes go at the end of the last message
of a request, after the cache breakpoint.  The system prompt does not
hold them, so a todo_write leaves the system prompt as it was.  In the
system prompt, a change of the list made the API write the whole
conversation to the cache again: after one todo_write a request read
26,743 cached tokens and wrote 267,397 (`*efrit-log*', 2026-12-16)."
  (require 'efrit-todo)
  (let* ((efrit-api-prompt-caching t)
         (efrit-notes-enabled nil)
         (session (efrit-repl-session-create))
         (id (efrit-repl-session-id session))
         (captured nil)
         (send (lambda ()
                 (efrit-loop-api-call id (vconcat (efrit-repl-session-get-api-messages session))
                                      #'ignore efrit-repl-loop--adapter)
                 (let ((messages (cdr (assoc "messages" captured))))
                   (efrit-api--block-get (aref messages (1- (length messages))) "content")))))
    (efrit-repl-session-add-user-message session "go")
    (cl-letf (((symbol-function 'efrit-api-stream-request)
               (lambda (data &rest _) (setq captured data)))
              ((symbol-function 'efrit-api-request-async)
               (lambda (data &rest _) (setq captured data))))
      (efrit-with-session id
        (efrit-todo-clear)
        (let ((before (efrit-repl-loop--system-prompt id)))
          (efrit-todo-add "write the S2 test")
          ;; `null', `eq' and `integerp' around the tests: a failed `should'
          ;; prints the arguments of its form, and a system prompt has
          ;; over 100,000 characters
          (should (null (string-match-p "write the S2 test" before)))
          (should (eq t (string= before (efrit-repl-loop--system-prompt id))))
          (let* ((content (funcall send))
                 (system (cdr (assoc "system" captured)))
                 (system-text (cdr (assoc "text" (aref system 0))))
                 (state (aref content (1- (length content))))
                 (state-text (efrit-api--block-get state "text")))
            (message "system prompt: %d characters; blocks of the last message: %d; the last block: %s"
                     (length system-text) (length content) state-text)
            (should (null (string-match-p "CURRENT TODOs" system-text)))
            (should (= 2 (length content)))
            (should (efrit-api--block-get (aref content 0) "cache_control"))
            (should-not (efrit-api--block-get state "cache_control"))
            (should (string-prefix-p "<efrit-state>" state-text))
            (should (string-match-p "CURRENT TODOs:\n.*write the S2 test" state-text))
            ;; the system prompt says what the block is
            (should (integerp (string-match-p "<efrit-state>" system-text))))
          ;; the stored history does not keep the block
          (should (equal "go" (alist-get 'content (car (last (efrit-repl-session-api-messages session))))))
          ;; nothing to say: no block
          (efrit-todo-clear)
          (should-not (efrit-do--request-state-block))
          (should (= 1 (length (funcall send)))))))))

(ert-deftest test-repl-loop-prompt-too-long-error-names-the-handoff ()
  "The error of a request that stays too long names /handoff as the next step.
A token count can hold the digits 401, and the text must not read as
rejected credentials."
  (let ((shown (efrit-repl-loop--explain-api-error
                "API Error: {\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\",\"message\":\"prompt is too long: 1040123 tokens > 1000000 maximum\"}}")))
    (message "shown: %s" shown)
    (should (string-match-p "/handoff" shown))
    (should-not (string-match-p "Credentials" shown))))

(ert-deftest test-repl-loop-api-error-fails-turn ()
  "An API error ends the turn with the api-error reason, and publishes
one turn-complete that carries the error (subscribers waited for it
in vain before 0.35.11)."
  (let* ((session (efrit-repl-session-create))
         (turn-reason nil)
         (seen nil)
         (listener (lambda (e) (when (equal (alist-get :session-id e) (efrit-repl-session-id session))
                                 (push e seen)))))
    (efrit-subscribe 'turn-complete listener)
    (unwind-protect
        (test-repl-loop--with-mocks (list) "unused"
          ;; Empty queue makes the stubbed API call report an error
          (efrit-repl-continue session "hello"
                               (lambda (_s reason) (setq turn-reason reason)))
          (should (equal turn-reason "api-error"))
          (should-not (efrit-repl-loop-active-p session))
          (should (= 1 (length seen)))
          (should (equal "api-error" (alist-get :stop-reason (car seen))))
          (should (stringp (alist-get :error-message (car seen)))))
      (efrit-unsubscribe 'turn-complete listener))))

(ert-deftest test-repl-loop-session-complete-ends-turn ()
  "A session_complete tool result ends the turn with its reason."
  (let ((session (efrit-repl-session-create))
        (turn-reason nil))
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-tool-use
                        "tool-1" "session_complete" '(("summary" . "done"))))
               "tool_use"))
        "[SESSION-COMPLETE: All done]"
      (efrit-repl-continue session "finish up"
                           (lambda (_s reason) (setq turn-reason reason)))
      (should (equal turn-reason "session-complete"))
      (should (eq (efrit-repl-session-status session) 'idle)))))

(ert-deftest test-repl-loop-max-tokens-ends-turn-with-note ()
  "An answer cut at max_tokens ends the turn like end_turn, keeps the
text, and publishes a note naming the limit."
  (let ((session (efrit-repl-session-create))
        (turn-reason nil) (notes nil))
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-text "the first half of a long briefing"))
               "max_tokens"))
        "unused"
      (let ((fn (lambda (event) (push (alist-get :text event) notes))))
        (efrit-subscribe 'note fn)
        (unwind-protect
            (efrit-repl-continue session "brief me"
                                 (lambda (_s reason) (setq turn-reason reason)))
          (efrit-unsubscribe 'note fn)))
      (should (equal turn-reason "end_turn"))
      (should (eq (efrit-repl-session-status session) 'idle))
      (should (= 1 (length notes)))
      (should (string-match-p "cut at [0-9]+ output tokens" (car notes)))
      (should (string-match-p "efrit-default-max-tokens" (car notes)))
      ;; The request asked for the configured limit, not a literal.
      (should (integerp efrit-default-max-tokens))
      (should (> efrit-default-max-tokens 8192)))))

(ert-deftest test-repl-loop-turn-resets-tool-counters ()
  "Each turn starts with fresh tool counters; they used to span the Emacs process."
  (require 'efrit-tools)
  (let ((session (efrit-repl-session-create)))
    (setq efrit-tools--eval-count 99 efrit-tools--total-call-count 99)
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-text "ok")) "end_turn"))
        "unused"
      (efrit-repl-continue session "hello" #'ignore)
      ;; the counters are the session's now: read them as its code
      (efrit-with-session (efrit-repl-session-id session)
        (should (= efrit-tools--eval-count 0))
        (should (= efrit-tools--total-call-count 0))))))

(ert-deftest test-repl-loop-turn-resets-circuit-breaker ()
  "A tripped breaker from an earlier turn does not block the next one."
  (require 'efrit-do-circuit-breaker)
  (let ((session (efrit-repl-session-create)))
    (setq efrit-do--session-tool-count 30
          efrit-do--circuit-breaker-tripped "Session limit reached: 30/30")
    (test-repl-loop--with-mocks
        (list (test-repl-loop--make-response
               (vector (test-repl-loop--make-text "ok")) "end_turn"))
        "unused"
      (efrit-repl-continue session "hello" #'ignore)
      (efrit-with-session (efrit-repl-session-id session)
        (should (= efrit-do--session-tool-count 0))
        (should-not efrit-do--circuit-breaker-tripped)
        (should (car (efrit-do--circuit-breaker-check-limits "read_file" nil)))))))

(provide 'test-repl-loop)

;;; test-repl-loop.el ends here
