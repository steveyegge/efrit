;;; test-followup-R.el --- review verdicts, reconnect cap, dispatch errors -*- lexical-binding: t; -*-

;;; Commentary:

;; B9 items of the 2026-12 adversarial review built by fixer R:
;; B15 (the vouch travels inside the verdict, no global), B16 (only the
;; object that opens the reviewer's text is the verdict, tested in
;; test-review.el), C7 (a cap on requests that fail while waiting with
;; the endpoint up), C14 (no "Quit" string test on a dispatch error),
;; B18 (the advisor line survives a null probability).  Fixtures: the
;; REPL mock harness as test-review.el uses it, stubbed probes and API
;; calls, no network, no files of the user's.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-review)
(require 'efrit-review-confidence)
(require 'efrit-review-advisor)
(require 'efrit-decisions)
(require 'efrit-reconnect)
(require 'efrit-loop)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-do)

(defvar efrit-unattended-mode)

;;; Helpers (content blocks as the API delivers them: hash tables)

(defun test-followup-r--text (text)
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "type" "text" ht) (puthash "text" text ht) ht))

(defun test-followup-r--tool-use (id name input-alist)
  (let ((ht (make-hash-table :test 'equal))
        (input (make-hash-table :test 'equal)))
    (dolist (pair input-alist) (puthash (car pair) (cdr pair) input))
    (puthash "type" "tool_use" ht) (puthash "id" id ht)
    (puthash "name" name ht) (puthash "input" input ht)
    ht))

(defun test-followup-r--response (content stop-reason)
  (let ((r (make-hash-table :test 'equal)))
    (puthash "content" content r) (puthash "stop_reason" stop-reason r) r))

(defun test-followup-r--edit-turn ()
  "Proposer responses for one turn: an edit_file call, then a closing text."
  (list (test-followup-r--response
         (vector (test-followup-r--text "Editing.")
                 (test-followup-r--tool-use "t1" "edit_file" '(("path" . "a.el") ("old_str" . "a") ("new_str" . "b"))))
         "tool_use")
        (test-followup-r--response (vector (test-followup-r--text "Done.")) "end_turn")))

(defun test-followup-r--drain (seconds)
  "Let timers run for SECONDS."
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end)
      (accept-process-output nil 0.05)
      (sit-for 0.01))))

(defun test-followup-r--run-reviewed-turn (session reviewer-text)
  "Run one edit turn of SESSION with the reviewer answering REVIEWER-TEXT.
The reviewer answers from a timer, as the real transport does; the
proposer answers at once.  Returns the turn's end reason, or nil when
the turn did not end within the drain (its loop entry is then dropped)."
  (let ((responses (test-followup-r--edit-turn))
        (reason nil))
    (cl-letf (((symbol-function 'efrit-api-request-async)
               (lambda (_request callback &optional _error-callback)
                 (run-at-time 0 nil callback
                              (test-followup-r--response
                               (vector (test-followup-r--text reviewer-text)) "end_turn"))))
              ((symbol-function 'efrit-repl-loop--api-call)
               (lambda (_session _messages callback)
                 (let ((response (pop responses)))
                   (if response
                       (funcall callback response nil)
                     (funcall callback nil "mock response queue empty")))))
              ((symbol-function 'efrit-do--execute-tool-string)
               (lambda (_tool-item) "edited"))
              ((symbol-function 'efrit-agent-set-status) #'ignore))
      (unwind-protect
          (progn
            (efrit-repl-continue session "fix a.el" (lambda (_s r) (setq reason r)))
            (test-followup-r--drain 0.3)
            reason)
        (unless reason (efrit-repl-loop-abandon-turn session))
        (clrhash efrit-repl-loop--active)))))

;;;; B15: the vouch travels inside the verdict

(ert-deftest test-followup-r-vouch-stays-with-its-verdict ()
  "A reviewer's confidence is read from the verdict it came with and
nowhere else.  Session A's approve carries a vouch; the loop's approve
branch signals before it can act on it (the cover bookkeeping fails,
the verdict's timer errors out, A's turn never ends).  Session B's
reviewer then approves with no confidence: nothing may be remembered
for B.  The old global `efrit-review--last-vouch' was set by the parser
and cleared only on the happy path, so B consumed A's 0.97."
  (let* ((efrit-review-enabled t)
         (efrit-review-classes '(write exec))
         (efrit-review-auto-grant-threshold 0.95)
         (efrit-review--covered (make-hash-table :test 'equal))
         (remembered nil)
         (a (efrit-repl-session-create))
         (b (efrit-repl-session-create)))
    (should-not (boundp 'efrit-review--last-vouch))
    (cl-letf (((symbol-function 'efrit-review-confidence-remember-grant)
               (lambda (use confidence scope)
                 (push (list (nth 1 use) confidence scope) remembered))))
      ;; A: the vouch arrives, the approve branch signals before it is used
      (cl-letf (((symbol-function 'efrit-review-remember-approved)
                 (lambda (&rest _) (error "cover bookkeeping failed"))))
        (should-not (test-followup-r--run-reviewed-turn
                     a "{\"verdict\": \"approve\", \"confidence\": 0.97, \"grant\": \"session\"}")))
      (should-not remembered)
      ;; B: a plain approve; A's confidence must not be read here
      (should (equal "end_turn" (test-followup-r--run-reviewed-turn b "{\"verdict\": \"approve\"}")))
      (should-not remembered)
      ;; B again, with its own vouch: that one is remembered, once per call
      (should (equal "end_turn"
                     (test-followup-r--run-reviewed-turn
                      b "{\"verdict\": \"approve\", \"confidence\": 0.98, \"grant\": \"once\"}")))
      (should (equal '(("edit_file" 0.98 once)) remembered)))
    (message "remembered grants: %S" remembered)))

(ert-deftest test-followup-r-emacs-vouch-needs-a-level-that-lets-the-reviewer-vouch ()
  "The reviewer's \"emacs\": \"testing\" vouch opens the eval guard's
prompt only at a level where the reviewer may vouch, as the sandbox
grants already require (`efrit-approval-vouch-p').  At `manual' the
reviewer judges but never stands in for the user."
  (let* ((efrit-review-enabled t)
         (efrit-review-classes '(write exec))
         (efrit-review-auto-grant-threshold 0.95)
         (efrit-review--covered (make-hash-table :test 'equal))
         (vouched nil)
         (turn-set (symbol-function 'efrit-sandbox--turn-set))
         (text "{\"verdict\": \"approve\", \"confidence\": 0.99, \"emacs\": \"testing\", \"emacs_reason\": \"ERT in emacs -Q\"}"))
    (cl-letf (((symbol-function 'efrit-sandbox--turn-set)
               (lambda (key value &rest rest)
                 (when (eq key :emacs-vouched) (push value vouched))
                 (apply turn-set key value rest)))
              ((symbol-function 'efrit-review-confidence-remember-grant) #'ignore))
      (let ((manual (efrit-repl-session-create)))
        (efrit-repl-session-meta-put manual :approval "manual")
        (should (equal "end_turn" (test-followup-r--run-reviewed-turn manual text)))
        (should-not vouched))
      (let ((verify (efrit-repl-session-create)))
        (efrit-repl-session-meta-put verify :approval "verify")
        (should (equal "end_turn" (test-followup-r--run-reviewed-turn verify text)))
        (should (equal '("ERT in emacs -Q") vouched))))))

;;;; C7: a cap on failures while waiting with the endpoint up

(ert-deftest test-followup-r-reconnect-waiting-failures-are-capped ()
  "While the user waits, each failure after a probe that said up counts;
at `efrit-reconnect-waiting-max-failures' the failure is final (the
handler returns nil, the state is gone).  A probe that says down starts
the count over.  nil means no cap."
  (let* ((id "rc-wait-cap")
         (efrit-reconnect-backoff-seconds '(0.02))
         (efrit-reconnect-max-retries 0)
         (efrit-reconnect-wait-poll-seconds 0.02)
         (efrit-reconnect-waiting-max-failures 3)
         (up t)
         (efrit-reconnect-probe-function (lambda (cb) (funcall cb up)))
         (retries 0) (asked 0) (notes nil)
         (retry (lambda () (cl-incf retries)))
         (ask (lambda () (cl-incf asked)))
         (sub (lambda (e) (push (alist-get :text e) notes))))
    (efrit-subscribe 'note sub)
    (unwind-protect
        (progn
          (efrit-reconnect-reset id)
          ;; budget 0: the first failure asks; the user keeps waiting
          (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (should (= 1 asked))
          (should (eq 'wait (efrit-reconnect-answer id "Keep waiting and resume when it is back")))
          (test-followup-r--drain 0.2)
          (should (= 1 retries))
          ;; two failures with the endpoint up: still waiting, retried each time
          (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (test-followup-r--drain 0.2)
          (should (= 2 retries))
          (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (test-followup-r--drain 0.2)
          (should (= 3 retries))
          ;; the endpoint goes down for one poll: the count starts over
          (setq up nil)
          (efrit-reconnect--schedule-probe id 0.01 t)
          (test-followup-r--drain 0.1)
          (should (= 0 (efrit-reconnect--get id :waiting-failures)))
          (setq up t)
          (test-followup-r--drain 0.2)
          (should (= 4 retries))
          ;; three more in a row: the third is final
          (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (test-followup-r--drain 0.2)
          (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (test-followup-r--drain 0.2)
          (should (= 6 retries))
          (should-not (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (should (= 1 asked))
          (should (cl-some (lambda (n) (string-match-p "failed 3 times in a row" n)) notes))
          ;; the caller resets on nil; nothing is scheduled past the cap
          (efrit-reconnect-reset id)
          (test-followup-r--drain 0.1)
          (should (= 6 retries))
          ;; no cap: the fourth failure while waiting is taken over as before
          (let ((efrit-reconnect-waiting-max-failures nil))
            (efrit-reconnect-answer id "Keep waiting")
            (test-followup-r--drain 0.1)
            (dotimes (_ 4)
              (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
              (test-followup-r--drain 0.1))
            (should (= 4 (efrit-reconnect--get id :waiting-failures)))))
      (efrit-unsubscribe 'note sub)
      (efrit-reconnect-reset id))
    (message "notes: %S" (reverse notes))))

(ert-deftest test-followup-r-reconnect-unattended-wait-ends-at-the-cap ()
  "Through the REPL loop in unattended mode: the budget runs out, the
connection question is answered \"keep waiting\" by policy, and a
request the endpoint fails every time ends the turn as an API error
after `efrit-reconnect-waiting-max-failures' tries instead of being
re-sent forever.  The ask path is not re-entered."
  (let* ((calls 0) (asked 0) (done nil)
         (session (efrit-repl-session-create default-directory))
         (efrit-unattended-mode t)
         (efrit-reconnect-backoff-seconds '(0.02))
         (efrit-reconnect-max-retries 1)
         (efrit-reconnect-wait-poll-seconds 0.02)
         (efrit-reconnect-waiting-max-failures 3)
         (efrit-reconnect-probe-function (lambda (cb) (funcall cb t)))
         (answered nil)
         (sub (lambda (e) (push (alist-get :label e) answered)))
         (fake (lambda (_session _messages callback)
                 (cl-incf calls)
                 (run-at-time 0 nil callback nil "API Error (api_error): Internal server error"))))
    (efrit-subscribe 'prompt-answered-unattended sub)
    (unwind-protect
        (cl-letf (((efrit-loop-adapter-api-call-fn efrit-repl-loop--adapter) fake)
                  ((symbol-function 'efrit-loop--ask-about-connection)
                   (let ((orig (symbol-function 'efrit-loop--ask-about-connection)))
                     (lambda (&rest args) (cl-incf asked) (apply orig args)))))
          (efrit-repl-continue session "hello" (lambda (_s reason) (setq done reason)))
          (test-followup-r--drain 1.5))
      (efrit-unsubscribe 'prompt-answered-unattended sub)
      (clrhash efrit-repl-loop--active))
    (message "calls %d asked %d done %S answered %S" calls asked done answered)
    (should (equal done "api-error"))
    ;; the first call, one retry within the budget, then three while waiting
    (should (= 5 calls))
    (should (= 1 asked))
    (should (equal '("the connection question") answered))
    (should (eq 'idle (efrit-repl-session-status session)))
    (should (= 0 (efrit-reconnect-attempts (efrit-repl-session-id session))))))

;;;; C14: a dispatch error is an error whatever its message says

(ert-deftest test-followup-r-dispatch-error-mentioning-quit-is-an-error-not-an-interrupt ()
  "Only a `quit' signal ends a tool as interrupted.  An error whose
message holds \"Quit\" (a file or buffer so named) is a dispatch error:
the turn goes on and the model reads it."
  (let ((adapter (efrit-loop-adapter-create
                  :name "followup-r" :state-hash (make-hash-table :test 'equal)
                  :id-fn (lambda (_s) "followup-r-quit")
                  :dispatch-fn (lambda (_item)
                                 (error "Opening input file: No such file or directory, /tmp/Quit.log")))))
    (let ((result (efrit-loop--execute-single-tool 'session adapter "t1" "read_file"
                                                   (make-hash-table :test 'equal))))
      (should (eq 'error (efrit-tool-result-status result)))
      (should (string-match-p "/tmp/Quit.log" (efrit-tool-result-text result)))
      (should (string-match-p "not caused by your tool input" (efrit-tool-result-text result))))
    ;; the real thing still is
    (setf (efrit-loop-adapter-dispatch-fn adapter) (lambda (_item) (signal 'quit nil)))
    (should (eq 'interrupted
                (efrit-tool-result-status
                 (efrit-loop--execute-single-tool 'session adapter "t2" "read_file"
                                                  (make-hash-table :test 'equal)))))))

;;;; B18: the advisor line survives a null probability or score

(ert-deftest test-followup-r-advisor-line-survives-null-numbers ()
  "A `:null' probability, score or level from the decision backend
formats as 0 / unknown; an answer shape the formatter cannot read
yields an unavailable line rather than an error that loses the line."
  (should (equal "[ADVISOR: asked 0.00, risk ? 0.0]"
                 (efrit-review-advisor-format
                  (list '((name . "asked") (type . predicate) (probability . :null) (value . :null))
                        '((name . "risk") (type . score) (score . :null) (level . :null)))
                  nil)))
  (should (equal "[ADVISOR: asked 0.00, risk ? 0.0]" (efrit-review-advisor-format nil nil)))
  ;; a real low probability still warns
  (should (equal "[ADVISOR: asked 0.10, risk high 3.0 — the request does not seem to cover this and it could hurt; look closely]"
                 (efrit-review-advisor-format
                  (list '((name . "asked") (type . predicate) (probability . 0.1))
                        '((name . "risk") (type . score) (score . 3.0) (level . "high")))
                  nil)))
  (should (equal "[ADVISOR: unavailable (down)]" (efrit-review-advisor-format nil "down")))
  (let ((line (efrit-review-advisor-format 42 nil)))
    (should (string-prefix-p "[ADVISOR: unavailable (" line))
    (message "unreadable answers: %s" line)))

(provide 'test-followup-R)
;;; test-followup-R.el ends here
