;;; test-lookback.el --- the round limit: look-back and judge -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-lookback)
(require 'efrit-limits)
(require 'efrit-unattended)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-do)

(defun test-lookback--text (s)
  (let ((h (make-hash-table :test 'equal)))
    (puthash "type" "text" h) (puthash "text" s h) h))

(defun test-lookback--use (n)
  (let ((h (make-hash-table :test 'equal)) (in (make-hash-table :test 'equal)))
    (puthash "expr" "1" in)
    (puthash "type" "tool_use" h) (puthash "id" (format "t%d" n) h)
    (puthash "name" "eval_sexp" h) (puthash "input" in h) h))

(defun test-lookback--response (content stop)
  (let ((r (make-hash-table :test 'equal)))
    (puthash "content" content r) (puthash "stop_reason" stop r) r))

(defmacro test-lookback--with-loop (responses judge &rest body)
  "Run BODY with the API stubbed to RESPONSES (in order) and the judge to JUDGE.
JUDGE is a function of no arguments returning the judge's text, or nil
to fail the judge's request.  Each request's system prompt and whether
it offered tools are kept in `prompts' and `tooled'."
  (declare (indent 2))
  `(let ((test-responses ,responses) (efrit-review-enabled nil) (efrit-limits-ask nil)
         ;; the tests set the plain option of the loop, not the limit of a level
         (efrit-limits-max-iterations-by-level nil)
         ;; the reviewer decides a raise only where a test says so
         (efrit-limits-reviewer-raise-levels nil)
         (prompts nil) (tooled nil) (judged 0) (judge-models nil) (judge-prompts nil))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (session _messages callback)
                  (let ((id (efrit-repl-session-id session)))
                    (push (efrit-repl-loop--system-prompt id) prompts)
                    (push (not (eq (efrit-lookback-phase id) 'looking)) tooled))
                  (let ((r (pop test-responses)))
                    (if r (funcall callback r nil) (funcall callback nil "queue empty")))))
               ((symbol-function 'efrit-ask-once)
                (lambda (prompt callback &rest keys)
                  (cl-incf judged)
                  (push prompt judge-prompts)
                  (push (plist-get keys :model) judge-models)
                  (let ((text (funcall ,judge)))
                    (if text (funcall callback text nil) (funcall callback nil "boom")))
                  nil))
               ((symbol-function 'efrit-do--execute-tool-string) (lambda (_i) "1"))
               ((symbol-function 'efrit-agent-set-status) #'ignore))
       (unwind-protect (progn ,@body)
         (clrhash efrit-repl-loop--active)
         (efrit-limits-reset-once)))))

(ert-deftest test-lookback-parses-status-and-verdict ()
  (should (equal '(finished . "All done.") (efrit-lookback-parse-status "Status: finished\nAll done.")))
  (should (equal '(continue . "More.") (efrit-lookback-parse-status "**Status: continue**\n\nMore.")))
  (should (equal '(blocked . "") (efrit-lookback-parse-status "status blocked")))
  ;; text after the word on the same line: the word decides, the rest stays
  (should (equal '(blocked . "— I need the file name\nDetails.")
                 (efrit-lookback-parse-status "Status: blocked — I need the file name\nDetails.")))
  (should (equal '(nil . "No status here.") (efrit-lookback-parse-status "No status here.")))
  ;; "continued" is not "continue"
  (should (equal '(nil . "Status: continued work on x") (efrit-lookback-parse-status "Status: continued work on x")))
  (should (eq 'done (efrit-lookback-parse-verdict "DONE\nthe tests pass")))
  (should (eq 'blocked (efrit-lookback-parse-verdict "**Blocked** - needs a key")))
  (should (eq 'continue (efrit-lookback-parse-verdict "continue: b.el is broken")))
  ;; no agreed word: not a CONTINUE
  (should (eq 'unclear (efrit-lookback-parse-verdict "it could go on")))
  (should (eq 'unclear (efrit-lookback-parse-verdict nil))))

(ert-deftest test-lookback-task-text-skips-frames-and-context ()
  (let ((msgs (list `((role . "user") (content . ,(concat "<editor-context>x</editor-context>\nfix the bug")))
                    '((role . "assistant") (content . "ok"))
                    `((role . "user") (content . ,(concat efrit-lookback-resume-frame "go on"))))))
    (should (equal "fix the bug" (efrit-lookback-task-text msgs)))
    (should (equal "go on" (efrit-lookback-task-text (list (nth 2 msgs) '((role . "user") (content . "go on"))))))))

(ert-deftest test-lookback-at-the-cap-asks-for-a-look-back-without-tools ()
  "At the cap with nobody raising it, one more request goes out in the
`looking' phase (tool use forbidden, see the request test below) with
the ROUND LIMIT section; `Status: finished' ends the turn as end_turn
with the look-back as the answer."
  (let ((efrit-repl-loop-max-iterations 2)
        (session (efrit-repl-session-create)) (reason nil) (notes nil))
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              (test-lookback--response (vector (test-lookback--use 2)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "Status: finished\nThe file is fixed; run the tests.")) "end_turn"))
        (lambda () "DONE\nnot asked")
      (let ((l (lambda (e) (push (alist-get :text e) notes))))
        (efrit-subscribe 'note l)
        (unwind-protect
            (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
          (efrit-unsubscribe 'note l)))
      (should (equal reason "end_turn"))
      (should (eq 'idle (efrit-repl-session-status session)))
      (setq prompts (nreverse prompts) tooled (nreverse tooled))
      (should (= 3 (length prompts)))
      (should (equal '(t t nil) tooled))
      (should (string-match-p "ROUND LIMIT:" (nth 2 prompts)))
      (should (string-match-p "eval_sexp 2" (nth 2 prompts)))
      (should-not (string-match-p "ROUND LIMIT" (nth 1 prompts)))
      (should (= 0 judged))
      (should (cl-some (lambda (n) (string-match-p "task is finished" n)) notes))
      ;; the look-back is the answer in the history
      (should (string-match-p "run the tests" (efrit-repl-session-last-answer session))))))

(defun test-lookback--request-for (session-id)
  "The request alist `efrit-loop-api-call' builds for SESSION-ID, transport stubbed."
  (let ((captured nil)
        (adapter (efrit-loop-adapter-create
                  :name "test" :state-hash (make-hash-table :test 'equal)
                  :system-prompt-fn (lambda (_id) "system")
                  :tools-fn (lambda () (vector (let ((h (make-hash-table :test 'equal)))
                                                 (puthash "name" "eval_sexp" h) h))))))
    (cl-letf (((symbol-function 'efrit-api-stream-request)
               (lambda (data &rest _) (setq captured data)))
              ((symbol-function 'efrit-api-request-async)
               (lambda (data &rest _) (setq captured data))))
      (efrit-loop-api-call session-id '((("role" . "user") ("content" . "hi"))) #'ignore adapter))
    captured))

(ert-deftest test-lookback-request-keeps-the-tools-and-forbids-their-use ()
  "The look-back request carries the tools with `tool_choice' none, so
the history's tool_use and tool_result blocks stay valid for the API and
the cached prefix stays the same; an ordinary request has no
`tool_choice'.  The request without tools came back from the route as
one token and end_turn, three times, in two live drives."
  (let ((id "lookback-request-test"))
    (unwind-protect
        (progn
          (efrit-lookback-reset id)
          (let ((plain (test-lookback--request-for id)))
            (should (assoc "tools" plain))
            (should-not (assoc "tool_choice" plain)))
          (efrit-lookback-begin id "the task")
          (let ((looking (test-lookback--request-for id)))
            (should (assoc "tools" looking))
            (should (equal '(("type" . "none")) (cdr (assoc "tool_choice" looking))))
            ;; the same tool list as an ordinary request: one entry, eval_sexp
            (should (equal "eval_sexp" (gethash "name" (aref (cdr (assoc "tools" looking)) 0))))))
      (efrit-lookback-reset id))))

(ert-deftest test-lookback-continue-with-somebody-there-ends-the-turn ()
  "Attended, `Status: continue' ends the turn: the user reads the plan and decides."
  (let ((efrit-repl-loop-max-iterations 1)
        (session (efrit-repl-session-create)) (reason nil))
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "Status: continue\nNext: edit b.el.")) "end_turn")
              (test-lookback--response (vector (test-lookback--text "unreached")) "end_turn"))
        (lambda () "CONTINUE\nnot asked")
      (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
      (should (equal reason "end_turn"))
      (should (= 2 (length prompts)))
      (should (= 0 judged)))))

(ert-deftest test-lookback-unattended-judge-continues-then-stops ()
  "Unattended, `continue' goes to the judge.  CONTINUE raises the cap by
one step and the turn goes on with the resume note in the prompt and a
framed user message in the history; DONE at the next cap ends it.  The
judge decides at most `efrit-lookback-max-continues' times."
  (let ((efrit-repl-loop-max-iterations 1) (efrit-limits-continue-step 1)
        (efrit-lookback-max-continues 2)
        (session (efrit-repl-session-create)) (reason nil) (verdicts nil))
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              ;; cap 1: look-back, judge says CONTINUE
              (test-lookback--response (vector (test-lookback--text "Status: continue\nNext: b.el.")) "end_turn")
              ;; one more round under the raised cap
              (test-lookback--response (vector (test-lookback--use 2)) "tool_use")
              ;; cap 2: look-back, judge says DONE
              (test-lookback--response (vector (test-lookback--text "Status: continue\nMaybe more.")) "end_turn")
              (test-lookback--response (vector (test-lookback--text "unreached")) "end_turn"))
        (lambda () (if (= judged 1) "CONTINUE\nb.el is still broken" "DONE\nthe facts show it is done"))
      (let ((l (lambda (e) (push (alist-get :verdict e) verdicts))))
        (efrit-subscribe 'look-back-verdict l)
        (unwind-protect
            (progn
              (efrit-unattended-mode 1)
              (efrit-repl-continue session "go" (lambda (_s r) (setq reason r))))
          (efrit-unattended-mode -1)
          (efrit-unsubscribe 'look-back-verdict l)))
      (should (equal reason "end_turn"))
      (should (= 2 judged))
      (should (equal '(done continue) verdicts))
      (setq prompts (nreverse prompts) tooled (nreverse tooled))
      (should (= 4 (length prompts)))
      (should (equal '(t nil t nil) tooled))
      ;; the request after the judge let it go on carries the resume note
      (should (string-match-p "ROUND LIMIT, CONTINUED" (nth 2 prompts)))
      (should (string-match-p "The judge said CONTINUE: CONTINUE\nb.el is still broken" (nth 2 prompts)))
      (should-not (string-match-p "ROUND LIMIT, CONTINUED" (nth 3 prompts)))
      ;; the framed user message sits between the two model messages
      (let ((frames (cl-count-if (lambda (m) (and (equal (alist-get 'role m) "user")
                                                   (let ((c (alist-get 'content m)))
                                                     (and (vectorp c)
                                                          (efrit-lookback-frame-p
                                                           (alist-get 'text (aref c 0)))))))
                                 (efrit-repl-session-api-messages session))))
        (should (= 1 frames)))
      ;; a framed message is not the user's request, for the reviewer
      (should (equal "go" (efrit-review-user-intent (efrit-repl-session-api-messages session)))))))

(ert-deftest test-lookback-reviewer-decides-a-raise-at-a-listed-level ()
  "At a level in `efrit-limits-reviewer-raise-levels' the look-back at
the limit is the proposal, and the reviewer's model judges it with a
person there too.  No limit question opens.  CONTINUE lets the turn go
on for the calls that the look-back asks for."
  (let ((efrit-repl-loop-max-iterations 1)
        (session (efrit-repl-session-create)) (reason nil) (asked 0))
    (efrit-approval-set 'verify session)
    (efrit-session-set-review-model "reviewer-model" session)
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              (test-lookback--response
               (vector (test-lookback--text "Status: continue\nMore calls: 2\nNext: b.el.")) "end_turn")
              (test-lookback--response (vector (test-lookback--use 2)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "done")) "end_turn"))
        (lambda () "CONTINUE\nthe plan is sound")
      (let ((efrit-limits-reviewer-raise-levels '(verify))
            (efrit-limits-ask t) (noninteractive nil))
        (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                  ((symbol-function 'efrit-limits--ask-in-echo-area)
                   (lambda () (cl-incf asked) nil)))
          (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))))
      (message "reason %S, limit questions %d, judged %d by %S, requests %d"
               reason asked judged judge-models (length prompts))
      (should (equal reason "end_turn"))
      (should (= 0 asked))
      (should (= 1 judged))
      (should (equal '("reviewer-model") judge-models))
      (should (= 4 (length prompts)))
      ;; the look-back request tells the model how to ask
      (should (string-match-p "More calls: N" (nth 1 (reverse prompts))))
      ;; the judge reads how many calls its CONTINUE gives
      (should (string-match-p "CONTINUE gives the agent 2 more API calls" (car judge-prompts)))
      (should (equal "done" (efrit-repl-session-last-answer session))))))

(ert-deftest test-lookback-granted-calls-follow-the-look-back-under-a-cap ()
  "The line \"More calls: N\" of a look-back names the raise.  The raise
is at least 1 and at most the default limit of the session.  A
look-back with no number gets `efrit-limits-continue-step'.  The
request says \"More calls\" only when the reviewer decides."
  (let ((id "lookback-granted-test") (efrit-limits-continue-step 50))
    (unwind-protect
        (progn
          (should (= 12 (efrit-lookback-requested-calls "Done: a.\nMore calls: 12\nNext: b.")))
          (should (= 7 (efrit-lookback-requested-calls "**More calls:** 7")))
          (should-not (efrit-lookback-requested-calls "many more calls are needed"))
          (pcase-dolist (`(,text ,default ,granted)
                         '(("More calls: 12" 1000 12) ("More calls: 9000" 1000 1000)
                           ("More calls: 0" 1000 1) ("no number" 1000 50)
                           ("More calls: 80" 10 50)))
            (efrit-lookback-reset id)
            (efrit-lookback-note-answer id (concat "Status: continue\n" text))
            (ert-info ((format "%S with default limit %d" text default))
              (should (= granted (efrit-lookback-granted-calls id default)))))
          (efrit-lookback-reset id)
          (efrit-lookback-begin id "the task")
          (let ((efrit-limits-reviewer-raise-levels nil))
            (should-not (string-match-p "More calls" (efrit-lookback-prompt-section id)))))
      (efrit-lookback-reset id))))

(ert-deftest test-lookback-reviewer-raises-are-counted-then-the-limit-asks ()
  "The reviewer lets one turn go on `efrit-lookback-max-continues' times.
At the next limit the question opens, as at level manual."
  (let ((efrit-repl-loop-max-iterations 1) (efrit-lookback-max-continues 1)
        (session (efrit-repl-session-create)) (reason nil) (asked 0))
    (efrit-approval-set 'verify session)
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "Status: continue\nMore calls: 1")) "end_turn")
              (test-lookback--response (vector (test-lookback--use 2)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "Status: continue\nMore calls: 1")) "end_turn")
              (test-lookback--response (vector (test-lookback--text "unreached")) "end_turn"))
        (lambda () "CONTINUE\nfine")
      (let ((efrit-limits-reviewer-raise-levels '(verify))
            (efrit-limits-ask t) (noninteractive nil))
        (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                  ((symbol-function 'efrit-limits--ask-in-echo-area)
                   (lambda () (cl-incf asked) nil)))
          (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))))
      (message "reason %S, limit questions %d, judged %d, requests %d"
               reason asked judged (length prompts))
      (should (= 1 judged))
      (should (= 1 asked))
      (should (= 4 (length prompts)))
      (should (equal reason "end_turn")))))

(ert-deftest test-lookback-tool-call-cap-goes-to-the-reviewer ()
  "At a level in `efrit-limits-reviewer-raise-levels' the circuit breaker
asks nobody at the tool-call cap.  It refuses the call, does not trip,
and records that the cap waits for a look-back."
  (let* ((session (efrit-repl-session-create))
         (id (efrit-repl-session-id session))
         (efrit-limits-reviewer-raise-levels '(verify))
         (efrit-do-max-tool-calls-by-level '((verify . 3)))
         (efrit-do-circuit-breaker-enabled t)
         (efrit-limits-ask t) (noninteractive nil) (asked 0))
    (efrit-approval-set 'verify session)
    (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
              ((symbol-function 'efrit-limits--ask-in-echo-area)
               (lambda () (cl-incf asked) nil)))
      (efrit-with-session id
        (efrit-do--circuit-breaker-reset)
        (efrit-lookback-reset id)
        (setq efrit-do--session-tool-count 3)
        (unwind-protect
            (let ((r (efrit-do--circuit-breaker-check-limits "read_file" nil)))
              (message "check %S, asked %d, tripped %S" r asked efrit-do--circuit-breaker-tripped)
              (should-not (car r))
              (should (= 0 asked))
              (should-not efrit-do--circuit-breaker-tripped)
              (should (string-match-p "look back" (cdr r)))
              (should (equal '(max-tool-calls . 3) (efrit-lookback-pending-limit id))))
          (efrit-do--circuit-breaker-reset)
          (efrit-lookback-reset id))))))

(ert-deftest test-lookback-tool-call-cap-reviewer-lets-the-turn-go-on ()
  "A call refused at the tool-call cap starts a look-back.  The reviewer's
CONTINUE raises the cap by the calls that the look-back asks for, and
the next tool call runs."
  (let ((session (efrit-repl-session-create)) (reason nil) (ran 0))
    (efrit-approval-set 'verify session)
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              (test-lookback--response (vector (test-lookback--use 2)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "Status: continue\nMore calls: 3")) "end_turn")
              (test-lookback--response (vector (test-lookback--use 3)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "done")) "end_turn"))
        (lambda () "CONTINUE\nfine")
      (let ((efrit-limits-reviewer-raise-levels '(verify))
            (efrit-do-max-tool-calls-by-level '((verify . 1)))
            (efrit-do-circuit-breaker-enabled t))
        ;; the stub of the macro goes around the dispatcher; this one
        ;; checks and counts as the dispatcher does
        (cl-letf (((symbol-function 'efrit-do--execute-tool-string)
                   (lambda (item)
                     (let* ((name (gethash "name" item)) (input (gethash "input" item))
                            (check (efrit-do--circuit-breaker-check-limits name input)))
                       (if (not (car check))
                           (concat "Error " (cdr check))
                         (efrit-do--circuit-breaker-record-call name input)
                         (cl-incf ran)
                         "1")))))
          (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))))
      (message "reason %S, tools run %d, judged %d, requests %d" reason ran judged (length prompts))
      (should (equal reason "end_turn"))
      (should (= 2 ran))
      (should (= 1 judged))
      (should (string-match-p "limit of tool calls" (nth 2 (reverse prompts))))
      (should (equal "done" (efrit-repl-session-last-answer session))))))

(ert-deftest test-lookback-judge-failure-ends-the-turn ()
  "A failed judge request ends the turn with the look-back as the
answer: nobody said CONTINUE, so the turn does not go on by itself."
  (let ((efrit-repl-loop-max-iterations 1) (efrit-limits-continue-step 1)
        (session (efrit-repl-session-create)) (reason nil) (verdicts nil) (notes nil))
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "Status: continue\nmore")) "end_turn")
              (test-lookback--response (vector (test-lookback--text "unreached")) "end_turn"))
        (lambda () nil)
      (let ((l (lambda (e) (push (cons (alist-get :verdict e) (alist-get :why e)) verdicts)))
            (n (lambda (e) (push (alist-get :text e) notes))))
        (efrit-subscribe 'look-back-verdict l)
        (efrit-subscribe 'note n)
        (unwind-protect
            (progn (efrit-unattended-mode 1)
                   (efrit-repl-continue session "go" (lambda (_s r) (setq reason r))))
          (efrit-unattended-mode -1)
          (efrit-unsubscribe 'look-back-verdict l)
          (efrit-unsubscribe 'note n)))
      (should (equal reason "end_turn"))
      (should (= 1 judged))
      (should (= 2 (length prompts)))
      (should (eq 'failed (car (nth 0 verdicts))))
      (should (string-match-p "boom" (cdr (nth 0 verdicts))))
      (should (cl-some (lambda (n) (string-match-p "no verdict, the turn ends here" n)) notes))
      (should (string-match-p "more" (efrit-repl-session-last-answer session)))
      ;; the state is clean for the next turn
      (should-not (efrit-lookback-phase (efrit-repl-session-id session))))))

(ert-deftest test-lookback-judge-unclear-and-blocked-end-the-turn ()
  "A judge answer in no agreed shape is `unclear' and ends the turn, as BLOCKED does."
  (dolist (case '(("it could go on, maybe" . unclear) ("BLOCKED\nneeds a password" . blocked)))
    (let ((efrit-repl-loop-max-iterations 1) (efrit-limits-continue-step 1)
          (session (efrit-repl-session-create)) (reason nil) (verdicts nil))
      (test-lookback--with-loop
          (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
                (test-lookback--response (vector (test-lookback--text "no status, blocked maybe")) "end_turn")
                (test-lookback--response (vector (test-lookback--text "unreached")) "end_turn"))
          (lambda () (car case))
        (let ((l (lambda (e) (push (alist-get :verdict e) verdicts))))
          (efrit-subscribe 'look-back-verdict l)
          (unwind-protect
              (progn (efrit-unattended-mode 1)
                     (efrit-repl-continue session "go" (lambda (_s r) (setq reason r))))
            (efrit-unattended-mode -1)
            (efrit-unsubscribe 'look-back-verdict l)))
        (should (equal reason "end_turn"))
        (should (= 1 judged))
        (should (= 2 (length prompts)))
        (should (equal (list (cdr case)) verdicts))))))

(ert-deftest test-lookback-request-failure-clears-the-looking-phase ()
  "The look-back request itself fails (API error): the turn ends and the
`looking' phase does not survive into the next turn, which gets tools."
  (let ((efrit-repl-loop-max-iterations 1)
        (session (efrit-repl-session-create)) (reasons nil))
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              ;; the queue is empty for the look-back: "queue empty" error
              )
        (lambda () "DONE")
      (efrit-repl-continue session "go" (lambda (_s r) (push r reasons)))
      (should-not (equal '("end_turn") reasons))
      (should-not (efrit-lookback-phase (efrit-repl-session-id session)))
      ;; the next turn is an ordinary one, with tools
      (setq test-responses (list (test-lookback--response (vector (test-lookback--text "hi")) "end_turn")))
      (efrit-repl-continue session "again" (lambda (_s r) (push r reasons)))
      (should (equal "end_turn" (car reasons)))
      (should (car (last tooled 1))))))

(ert-deftest test-lookback-frame-is-not-the-users-answer ()
  "The note efrit adds to carry a turn past the round limit is not the
user's text for the answer-first guard: it neither answers the model's
question nor starts a new refusal count."
  (require 'efrit-questions)
  (let* ((ask (lambda () '((role . "assistant")
                           (content . [((type . "tool_use") (id . "q1") (name . "request_user_input")
                                        (input . ((prompt . "which?"))))]))))
         (frame `((role . "user") (content . [((type . "text") (text . ,(concat efrit-lookback-resume-frame "go on")))])))
         (refusal `((role . "user") (content . [((type . "tool_result") (tool_use_id . "q1")
                                                 (content . ,(concat "#3 " efrit-questions-answer-first-message " x")))]))))
    ;; question, then only efrit's frame: no user answer to protect
    (should-not (efrit-questions--user-text-answers-a-question-p (list '((role . "user") (content . "go")) (funcall ask) frame)))
    ;; a real reply after the question: protected
    (should (efrit-questions--user-text-answers-a-question-p
             (list '((role . "user") (content . "go")) (funcall ask) '((role . "user") (content . "why?")))))
    ;; a refusal, then efrit's frame: still refused (no new user message)
    (should (efrit-questions--already-refused-p (list '((role . "user") (content . "why?")) (funcall ask) refusal frame)))
    ;; a refusal, then the user's own words: the count starts again
    (should-not (efrit-questions--already-refused-p
                 (list '((role . "user") (content . "why?")) (funcall ask) refusal '((role . "user") (content . "because")))))))

(ert-deftest test-lookback-disabled-stops-at-the-cap-as-before ()
  (let ((efrit-repl-loop-max-iterations 1) (efrit-lookback-enabled nil)
        (session (efrit-repl-session-create)) (reason nil))
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "unreached")) "end_turn"))
        (lambda () "DONE")
      (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
      (should (equal reason "iteration-limit"))
      (should (= 1 (length prompts))))))

(provide 'test-lookback)
;;; test-lookback.el ends here
