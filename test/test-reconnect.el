;;; test-reconnect.el --- Riding out a lost connection -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'efrit-reconnect)
(require 'efrit-loop)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)

(defun test-rc--drain (seconds)
  "Let timers run for SECONDS."
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end)
      (accept-process-output nil 0.05)
      (sit-for 0.01))))

(ert-deftest test-reconnect-classifies-errors ()
  "Transport failures are retried; the server's verdicts on the request are not."
  (should (efrit-reconnect-transient-p "… failed.\nNo response within 300s (the connection stalled; the transfer was dropped)"))
  (should (efrit-reconnect-transient-p "curl: (28) Operation timed out"))
  (should (efrit-reconnect-transient-p "HTTP error: (error http 502)"))
  ;; both transports reformat the API's error object before it gets
  ;; here; the raw JSON shape survives only when the body did not parse
  (should (efrit-reconnect-transient-p "API Error (overloaded_error): Overloaded"))
  (should (efrit-reconnect-transient-p "API Error (api_error): Internal server error"))
  (should (efrit-reconnect-transient-p "{\"type\":\"error\",\"error\":{\"type\":\"overloaded_error\"}}"))
  (should-not (efrit-reconnect-transient-p "API Error (invalid_request_error): the server timed out reading the overloaded_error field"))
  (should (efrit-reconnect-transient-p "Could not resolve host"))
  ;; the streaming transport's own wording of a stall and a reset
  (should (efrit-reconnect-transient-p "curl exit 28 (no data for 300s)"))
  (should (efrit-reconnect-transient-p "curl exit 56 (connection reset)"))
  (should (efrit-reconnect-transient-p "stream ended before a complete answer arrived (no message_stop)"))
  ;; 2026-11-11: a gateway closed the stream mid-answer; the turn ended
  ;; as a hard failure and the user had to resend by hand
  (should (efrit-reconnect-transient-p "API Error (provider_connection_failed): provider closed the stream before sending a completion marker (upstream connection ended mid-stream)"))
  (should-not (efrit-reconnect-transient-p "API Error: {\"type\":\"invalid_request_error\",\"message\":\"Output blocked by content filtering policy\"} 400"))
  (should-not (efrit-reconnect-transient-p "HTTP error: (error http 401)"))
  (should-not (efrit-reconnect-transient-p "interrupted"))
  (should (= 5 (efrit-reconnect-backoff 1)))
  (should (= 90 (efrit-reconnect-backoff 9))))

(ert-deftest test-reconnect-classifies-the-error-not-the-request-line ()
  "The failure text starts with `efrit-api-describe-failure's request
line: purpose (with the message count), URL, model.  Only the error
after it is classified: 400 messages are not an HTTP 400, and a 429 in
the path does not make a permanent error transient."
  (let ((efrit-default-model "m"))
    (should (efrit-reconnect-transient-p
             (efrit-api-describe-failure "connection stalled"
                                         "https://gw.example.com/v1/messages" "m-1" "curl (streaming)"
                                         "the model's next turn (session repl-20261212, 400 messages)")))
    (should (efrit-reconnect-transient-p
             (efrit-api-describe-failure "curl exit 28 (no data for 300s)"
                                         "https://gw.example.com/v1/messages" "claude-401" "curl (streaming)"
                                         "the model's next turn (session s, 403 messages)")))
    (should-not (efrit-reconnect-transient-p
                 (efrit-api-describe-failure "API Error (invalid_request_error): bad field"
                                             "https://gw.example.com/429/messages" "m-529" "curl (streaming)"
                                             "the model's next turn (session s, 529 messages)")))
    ;; the url path's wording for a 529 with a JSON body
    (should (efrit-reconnect-transient-p
             (efrit-api-describe-failure "API Error (overloaded_error): Overloaded"
                                         "https://api.example.com/v1/messages" "m" "url-retrieve"
                                         "the model's next turn (session s, 401 messages)")))))

(ert-deftest test-reconnect-late-retry-timer-starts-the-budget-over ()
  "A retry timer that fires long after it was due does not spend the budget.
Emacs did not run in that time, so the failures before the timer belong
to the pause.  On 2026-12-22, under a locked screen, the retry waits of
45 s and 90 s each took about 16 minutes (`*efrit-log*'), the four
retries were spent, and the turn stopped on the connection question."
  (let* ((id "reconnect-late-timer")
         (efrit-reconnect-max-retries 4)
         (efrit-reconnect-backoff-seconds '(5 15 45 90))
         (efrit-reconnect-late-timer-seconds 30)
         (efrit-reconnect-probe-function (lambda (callback) (funcall callback nil)))
         (timers nil) (asked 0) (retried 0))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (delay _repeat function &rest args)
                 (push (cons delay (lambda () (apply function args))) timers)
                 'not-a-timer)))
      (unwind-protect
          (progn
            (efrit-reconnect-handle-failure id "curl exit 28 (no data for 300s)"
                                            (lambda () (cl-incf retried))
                                            (lambda () (cl-incf asked)))
            ;; three dead probes, each on time: tries 2, 3 and 4
            (dotimes (_ 3) (funcall (cdr (pop timers))))
            (should (= 4 (efrit-reconnect-attempts id)))
            (should (= 0 asked))
            ;; the timer of the fourth try fires 15 minutes late
            (efrit-reconnect--set id :due (- (float-time) 900))
            (efrit-reconnect--set id :waiting-failures 3)
            (funcall (cdr (pop timers)))
            (message "after the late timer: asked %d, attempts %d, next wait %S, retried %d"
                     asked (efrit-reconnect-attempts id) (car (car timers)) retried)
            (should (= 0 asked))
            (should (= 1 (efrit-reconnect-attempts id)))
            (should (= 0 (efrit-reconnect--get id :waiting-failures)))
            ;; the waits start again from the first one
            (should (= 5 (car (car timers)))))
        (efrit-reconnect-reset id)))))

(ert-deftest test-reconnect-dead-probes-spend-the-budget-and-ask ()
  "With the endpoint down from the start, each retry pause ends in a dead
probe, each dead probe counts as an attempt, and past the budget the
question is asked with no request ever re-sent.  The dead probe's own
failure text went unclassified and the process stopped dead after the
first pause (2026-12-09 live drive)."
  (should (efrit-reconnect-transient-p efrit-reconnect-probe-failure-text))
  (let* ((id "rc-dead")
         (efrit-reconnect-backoff-seconds '(0.05))
         (efrit-reconnect-max-retries 2)
         (efrit-reconnect-probe-function (lambda (cb) (funcall cb nil)))
         (retries 0) (asked 0)
         (retry (lambda () (cl-incf retries)))
         (ask (lambda () (cl-incf asked))))
    (unwind-protect
        (progn
          (efrit-reconnect-reset id)
          (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (test-rc--drain 0.5)
          (should (= 0 retries))
          (should (= 1 asked))
          (should (= 3 (efrit-reconnect-attempts id))))
      (efrit-reconnect-reset id))))

(ert-deftest test-reconnect-retries-then-asks-then-waits ()
  "Two failures → two retries after the probe says up; past the budget the
ask thunk runs; `keep waiting' polls and retries when the probe comes back;
an answer of abort clears the state."
  (let* ((id "rc-1")
         (efrit-reconnect-backoff-seconds '(0.05 0.05 0.05))
         (efrit-reconnect-max-retries 2)
         (efrit-reconnect-wait-poll-seconds 0.05)
         (up t)
         (efrit-reconnect-probe-function (lambda (cb) (funcall cb up)))
         (retries 0) (asked 0)
         (retry (lambda () (cl-incf retries)))
         (ask (lambda () (cl-incf asked)))
         (notes nil)
         (sub (lambda (e) (push (alist-get :text e) notes))))
    (efrit-subscribe 'note sub)
    (unwind-protect
        (progn
          (efrit-reconnect-reset id)
          ;; a permanent error is not taken over
          (should-not (efrit-reconnect-handle-failure id "HTTP error: (error http 400)" retry ask))
          ;; first two transient failures: retried once each
          (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (test-rc--drain 0.3)
          (should (= 1 retries))
          (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (test-rc--drain 0.3)
          (should (= 2 retries))
          ;; third: over the budget, the question
          (should (efrit-reconnect-handle-failure id "connection stalled" retry ask))
          (should (= 1 asked))
          (should (cl-some (lambda (n) (string-match-p "asking what to do" n)) notes))
          ;; the user keeps waiting while the endpoint is down: polls, no retry, no second question
          (setq up nil)
          (should (eq 'wait (efrit-reconnect-answer id "Keep waiting and resume when it is back")))
          (test-rc--drain 0.4)
          (should (= 2 retries))
          (should (= 1 asked))
          (should (cl-some (lambda (n) (string-match-p "still no answer" n)) notes))
          ;; it comes back: one retry, by itself
          (setq up t)
          (test-rc--drain 0.3)
          (should (= 3 retries))
          ;; abort clears
          (should (eq 'abort (efrit-reconnect-answer id "Abort the turn")))
          (should (= 0 (efrit-reconnect-attempts id))))
      (efrit-unsubscribe 'note sub)
      (efrit-reconnect-reset id))))

(ert-deftest test-reconnect-retry-inside-the-budget-is-quiet ()
  "A request that fails in transit and gets through on a retry inside the
budget leaves no note in the transcript, and its log lines are at level
info, which the echo area does not show (tzz, 2026-12-16: \"these
network errors are super annoying\"; three failures that day each
recovered on the first retry).  When the budget is spent the failure is
shown with the count of tries.  A failure the server would repeat is
logged as an error at once.  With no budget every try is shown."
  (let* ((id "rc-quiet")
         (efrit-reconnect-backoff-seconds '(0.05))
         (efrit-reconnect-max-retries 2)
         (efrit-reconnect-probe-function (lambda (cb) (funcall cb t)))
         (efrit-log-buffer " *test-rc-quiet-log*")
         (efrit-log-level 'info)
         (case-fold-search nil)
         (retries 0) (asked 0)
         (retry (lambda () (cl-incf retries)))
         (ask (lambda () (cl-incf asked)))
         (notes nil)
         (sub (lambda (e) (push (alist-get :text e) notes)))
         (log (lambda () (with-current-buffer efrit-log-buffer (buffer-string))))
         (text "API Error (provider_connection_failed): provider closed the stream before sending a completion marker (upstream connection ended mid-stream)"))
    (efrit-subscribe 'note sub)
    (unwind-protect
        (progn
          (efrit-reconnect-reset id)
          ;; the first failure: logged by the loop, taken over, retried
          (efrit-loop--log-api-failure text)
          (should (efrit-reconnect-handle-failure id text retry ask))
          (test-rc--drain 0.3)
          (message "log after one quiet retry:\n%s" (funcall log))
          (should (= 1 retries))
          (should (null notes))
          (should (string-match-p "INFO: API request failed: API Error (provider_connection_failed)" (funcall log)))
          (should (string-match-p "INFO: reconnect rc-quiet: request failed in transit (.*); retry 1 of 2 in 0.05s" (funcall log)))
          (should (string-match-p "INFO: reconnect rc-quiet: the endpoint answers again; retrying the request" (funcall log)))
          (should-not (string-match-p "\\] \\(?:WARN\\|ERROR\\): " (funcall log)))
          ;; the second: quiet too
          (should (efrit-reconnect-handle-failure id text retry ask))
          (test-rc--drain 0.3)
          (should (= 2 retries))
          (should (null notes))
          ;; the third is past the budget: shown, with the count, and asked
          (should (efrit-reconnect-handle-failure id text retry ask))
          (message "notes when the budget is spent: %S" notes)
          (should (= 1 asked))
          (should (= 1 (length notes)))
          (should (string-match-p "the connection failed 2 times (.*provider_connection_failed.*); asking what to do"
                                  (car notes)))
          ;; a failure the server would repeat is an error at once
          (efrit-loop--log-api-failure "API Error (invalid_request_error): bad field")
          (should (string-match-p "ERROR: API request failed: API Error (invalid_request_error)" (funcall log)))
          ;; no budget: no question ever follows, so each try is shown
          (efrit-reconnect-reset id)
          (setq notes nil)
          (let ((efrit-reconnect-max-retries nil))
            (should (efrit-reconnect-handle-failure id text retry ask))
            (test-rc--drain 0.3)
            (message "notes with no budget: %S" notes)
            (should (= 3 retries))
            (should (cl-some (lambda (n) (string-match-p "failed in transit" n)) notes))
            (should (cl-some (lambda (n) (string-match-p "answers again" n)) notes))))
      (efrit-unsubscribe 'note sub)
      (efrit-reconnect-reset id)
      (when (get-buffer efrit-log-buffer) (kill-buffer efrit-log-buffer)))))

(ert-deftest test-reconnect-answer-through-the-repl-publishes-a-string-label ()
  "`efrit-repl-loop-resume-after-reconnect-answer' tells the UI what it waits
for; the label must be a string, not the form that computes one (2026-12-09
live drive: `efrit-agent--on-thinking-start' failed on the quoted `if')."
  (let* ((session (efrit-repl-session-create default-directory))
         (id (efrit-repl-session-id session))
         (efrit-reconnect-wait-poll-seconds 60)
         (efrit-reconnect-probe-function (lambda (cb) (funcall cb nil)))
         (labels nil)
         (sub (lambda (e) (when (equal (alist-get :session-id e) id)
                            (push (alist-get :label e) labels)))))
    (efrit-subscribe 'thinking-start sub)
    (unwind-protect
        (progn
          (efrit-reconnect-reset id)
          (should (eq t (efrit-repl-loop-resume-after-reconnect-answer session "Keep waiting")))
          (should (equal labels '("waiting for the connection...")))
          (should (eq t (efrit-repl-loop-resume-after-reconnect-answer session "Retry now")))
          (should (equal (car labels) "retrying..."))
          (should (cl-every #'stringp labels))
          (message "thinking-start labels: %S" labels))
      (efrit-unsubscribe 'thinking-start sub)
      (efrit-reconnect-reset id))))

(ert-deftest test-reconnect-loop-keeps-the-turn-and-resends ()
  "Through the REPL loop: an api-call-fn that fails twice in transit then
answers sees three calls with the same messages, the turn ends normally,
and the session's history is intact."
  (let* ((calls 0) (seen nil)
         (session (efrit-repl-session-create default-directory))
         (efrit-reconnect-backoff-seconds '(0.05))
         (efrit-reconnect-max-retries 5)
         (efrit-reconnect-probe-function (lambda (cb) (funcall cb t)))
         (done nil)
         (fake (lambda (_session messages callback)
                 (cl-incf calls)
                 (push (length messages) seen)
                 (if (< calls 3)
                     (run-at-time 0 nil callback nil "No response within 300s (the connection stalled; the transfer was dropped)")
                   (run-at-time 0 nil callback
                                (let ((r (make-hash-table :test 'equal))
                                      (c (make-hash-table :test 'equal)))
                                  (puthash "type" "text" c) (puthash "text" "done" c)
                                  (puthash "content" (vector c) r) (puthash "stop_reason" "end_turn" r)
                                  (puthash "role" "assistant" r) r)
                                nil)))))
    (cl-letf (((efrit-loop-adapter-api-call-fn efrit-repl-loop--adapter) fake))
      (efrit-repl-continue session "hello" (lambda (_s reason) (setq done reason)))
      (test-rc--drain 1.5))
    (should (equal done "end_turn"))
    (should (= 3 calls))
    ;; the same conversation each time: nothing was dropped or doubled
    (should (= 1 (length (delete-dups seen))))
    (should (eq 'idle (efrit-repl-session-status session)))
    (should (= 0 (efrit-reconnect-attempts (efrit-repl-session-id session))))))

(provide 'test-reconnect)
;;; test-reconnect.el ends here
