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
         (prompts nil) (tooled nil) (judged 0))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (session _messages callback)
                  (let ((id (efrit-repl-session-id session)))
                    (push (efrit-repl-loop--system-prompt id) prompts)
                    (push (not (eq (efrit-lookback-phase id) 'looking)) tooled))
                  (let ((r (pop test-responses)))
                    (if r (funcall callback r nil) (funcall callback nil "queue empty")))))
               ((symbol-function 'efrit-ask-once)
                (lambda (_prompt callback &rest _)
                  (cl-incf judged)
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
  (should (equal '(nil . "No status here.") (efrit-lookback-parse-status "No status here.")))
  (should (eq 'done (efrit-lookback-parse-verdict "DONE\nthe tests pass")))
  (should (eq 'blocked (efrit-lookback-parse-verdict "**Blocked** - needs a key")))
  (should (eq 'continue (efrit-lookback-parse-verdict "it could go on")))
  (should (eq 'continue (efrit-lookback-parse-verdict nil))))

(ert-deftest test-lookback-task-text-skips-frames-and-context ()
  (let ((msgs (list `((role . "user") (content . ,(concat "<editor-context>x</editor-context>\nfix the bug")))
                    '((role . "assistant") (content . "ok"))
                    `((role . "user") (content . ,(concat efrit-lookback-resume-frame "go on"))))))
    (should (equal "fix the bug" (efrit-lookback-task-text msgs)))
    (should (equal "go on" (efrit-lookback-task-text (list (nth 2 msgs) '((role . "user") (content . "go on"))))))))

(ert-deftest test-lookback-at-the-cap-asks-for-a-look-back-without-tools ()
  "At the cap with nobody raising it, one more request goes out with no
tools and the ROUND LIMIT section; `Status: finished' ends the turn
as end_turn with the look-back as the answer."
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

(ert-deftest test-lookback-judge-failure-counts-as-continue-and-blocked-stops ()
  "A failed judge request is `continue' (the turn goes on once); BLOCKED ends the turn."
  (let ((efrit-repl-loop-max-iterations 1) (efrit-limits-continue-step 1)
        (session (efrit-repl-session-create)) (reason nil) (verdicts nil))
    (test-lookback--with-loop
        (list (test-lookback--response (vector (test-lookback--use 1)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "Status: continue\nmore")) "end_turn")
              (test-lookback--response (vector (test-lookback--use 2)) "tool_use")
              (test-lookback--response (vector (test-lookback--text "no status, blocked maybe")) "end_turn"))
        (lambda () (if (= judged 1) nil "BLOCKED\nneeds a password"))
      (let ((l (lambda (e) (push (cons (alist-get :verdict e) (alist-get :why e)) verdicts))))
        (efrit-subscribe 'look-back-verdict l)
        (unwind-protect
            (progn (efrit-unattended-mode 1)
                   (efrit-repl-continue session "go" (lambda (_s r) (setq reason r))))
          (efrit-unattended-mode -1)
          (efrit-unsubscribe 'look-back-verdict l)))
      (should (equal reason "end_turn"))
      (should (= 2 judged))
      (should (eq 'continue (car (nth 1 verdicts))))
      (should (string-match-p "boom" (cdr (nth 1 verdicts))))
      (should (eq 'blocked (car (nth 0 verdicts)))))))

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
