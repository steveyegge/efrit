;;; test-followup-Y.el --- the other prompts under another session's menu -*- lexical-binding: t; -*-

;;; Commentary:

;; B9.32 and B9.33 of the adversarial review follow-up.  While session
;; A's modal prompt is open, session B's prompts must not wait on A's
;; command loop (the wait froze A's menu): `efrit-sandbox-approve-once'
;; (define_tool) and confirm_action defer with a record whose allow
;; only asks again, the limits question pauses the turn from the loop,
;; and the `.efrit/' file confirmation is skipped for the read.  Every
;; two-session test stubs `efrit-prompt--wait-for-turn' to record that
;; it was reached: the old code reached it, the new code must not.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'efrit-events)
(require 'efrit-deferred)
(require 'efrit-sandbox)
(require 'efrit-settings)
(require 'efrit-limits)
(require 'efrit-tool-defs)
(require 'efrit-tool-confirm-action)
(require 'efrit-choice)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-do)
(require 'efrit-do-handlers)

;;;; Helpers

(defun test-followup-y--use (id name &rest pairs)
  (let ((h (make-hash-table :test 'equal)) (in (make-hash-table :test 'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) in))
    (puthash "type" "tool_use" h) (puthash "id" id h)
    (puthash "name" name h) (puthash "input" in h) h))

(defun test-followup-y--text (s)
  (let ((h (make-hash-table :test 'equal)))
    (puthash "type" "text" h) (puthash "text" s h) h))

(defun test-followup-y--response (content stop)
  (let ((r (make-hash-table :test 'equal)))
    (puthash "content" content r) (puthash "stop_reason" stop r) r))

(defun test-followup-y--result-texts (session)
  "The tool_result texts of SESSION's history, in order, without result ids."
  (cl-loop for m in (efrit-repl-session-api-messages session)
           when (efrit-repl-session-tool-result-message-p m)
           append (mapcar (lambda (b) (efrit-provenance-strip (alist-get 'content b)))
                          (append (alist-get 'content m) nil))))

(defun test-followup-y--definition ()
  "A valid global tool definition as define_tool's input carries it."
  (let ((def (make-hash-table :test 'equal)) (body (make-hash-table :test 'equal)))
    (puthash "kind" "elisp" body) (puthash "source" "(+ 1 2)" body)
    (puthash "name" "followup_y_tool" def) (puthash "description" "adds" def)
    (puthash "class" "read" def) (puthash "body" body def)
    def))

(defun test-followup-y--dispatcher (prompt-reached)
  "A dispatcher stub: define_tool and confirm_action run their real handlers, the rest say ok.
A sandbox denial becomes the text the real dispatcher would record.
PROMPT-REACHED is a cons whose car counts calls of the chooser's
plain fallback, the prompt confirm_action opens in batch."
  (lambda (item)
    (let ((name (gethash "name" item)) (input (gethash "input" item)))
      (condition-case err
          (pcase name
            ("define_tool" (efrit-tool-defs-handle-define input))
            ("confirm_action"
             (cl-letf (((symbol-function 'efrit-choice--read-plain)
                        (lambda (&rest _) (cl-incf (car prompt-reached)) "Yes")))
               (efrit-do--handle-confirm-action input)))
            (_ "ok"))
        (efrit-sandbox-denied
         (concat (if (efrit-sandbox-request-deferred (cadr err)) efrit-deferred-prefix efrit-sandbox-denied-prefix)
                 (efrit-sandbox-denied-tool-result (cadr err))))))))

(defmacro test-followup-y--with-loop (responses tool-fn prompt-fn &rest body)
  "Run BODY with the API stubbed to RESPONSES, the dispatcher to TOOL-FN and the sandbox prompt to PROMPT-FN.
Throwaway data directory and project root; the review and the limits
are off unless BODY binds them; `efrit-prompt--wait-for-turn' records
in `waited' instead of waiting."
  (declare (indent 3))
  `(let* ((test-responses ,responses) (efrit-review-enabled nil) (efrit-limits-ask nil)
          (efrit-lookback-enabled nil)
          ;; the tests set the plain option of the loop, not the limit of a level
          (efrit-limits-max-iterations-by-level nil)
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-followup-y-" t)))
          (root (file-name-as-directory (make-temp-file "efrit-followup-y-root-" t)))
          (efrit-session-persist-dir (expand-file-name "sessions" efrit-data-directory))
          (efrit-sandbox-enabled t)
          (efrit-unattended-mode nil)
          (efrit-prompt-turn-unattended nil)
          (efrit-prompt-session-policy-function nil)
          (efrit-prompt-policy-function nil)
          (efrit-sandbox-request-function ,prompt-fn)
          (efrit-tool-registry nil)
          (efrit-tool-defs--active-by-root (make-hash-table :test 'equal))
          (efrit-tool-defs--loaded-by-root (make-hash-table :test 'equal))
          (efrit-tool-defs--recent (make-hash-table :test 'equal))
          (efrit-tool-defs--noted (make-hash-table :test 'equal))
          (efrit-tool-defs--history nil)
          (efrit-tool-defs--history-dirty nil)
          (efrit-tool-defs--history-idle-timer nil)
          (efrit-tool-defs-history-idle-seconds nil)
          (efrit-tool-defs-enabled t)
          (efrit-settings--declined nil)
          (efrit-confirm-enable-logging nil)
          (efrit-deferred--pending (make-hash-table :test 'equal))
          (waited nil))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (_session _messages callback)
                  (let ((r (pop test-responses)))
                    (if r (funcall callback r nil) (funcall callback nil "queue empty")))))
               ((symbol-function 'efrit-do--execute-tool-string) ,tool-fn)
               ;; the old code reached the wait while held; it is recorded
               ;; and left as a C-g at the prompt, never waited for
               ((symbol-function 'efrit-prompt--wait-for-turn)
                (lambda (me label)
                  (when (efrit-prompt-held-by-other-p me)
                    (push (cons me label) waited) (signal 'quit nil)))))
       (unwind-protect (progn ,@body)
         (clrhash efrit-repl-loop--active)
         (clrhash efrit-sandbox--turn-state)
         (clrhash efrit-loop--limits-paused)
         (clrhash efrit-loop--limits-stopped)
         (delete-directory efrit-data-directory t)
         (delete-directory root t)))))

(defun test-followup-y--session (root)
  "A REPL session working in ROOT."
  (let ((session (efrit-repl-session-create root)))
    (setf (efrit-repl-session-project-root session) root)
    session))

;;;; The prompt turn

(ert-deftest test-followup-y-prompt-turn-signals-busy-when-asked-to ()
  "With `efrit-prompt-when-busy' `signal' and another session's prompt open,
`efrit-with-prompt-turn' signals `efrit-prompt-busy' (label and owner as
data) before the wait and before BODY; with `wait' it waits as before;
the owner's own nested prompt is not held either way."
  (let* ((efrit-prompt--owner "A") (efrit-current-session-id nil)
         (efrit-prompt-policy-function nil) (efrit-prompt-session-policy-function nil)
         (efrit-prompt-turn-unattended nil) (efrit-unattended-mode nil)
         (waited nil) (ran nil))
    (cl-letf (((symbol-function 'efrit-publish) #'ignore)
              ((symbol-function 'efrit-prompt--wait-for-turn)
               (lambda (me label)
                 (when (efrit-prompt-held-by-other-p me)
                   (push (cons me label) waited) (setq efrit-prompt--owner nil)))))
      (let ((err (efrit-with-session "B"
                   (let ((efrit-prompt-when-busy 'signal))
                     (should-error (efrit-with-prompt-turn "a confirmation" nil (setq ran t) 'asked)
                                   :type 'efrit-prompt-busy)))))
        (should (equal '("a confirmation" "A") (cdr err))))
      (should-not ran)
      (should-not waited)
      (should (equal "A" efrit-prompt--owner))
      ;; the owner's own prompt opens at once
      (should (eq 'asked (efrit-with-session "A"
                           (let ((efrit-prompt-when-busy 'signal))
                             (efrit-with-prompt-turn "a nested prompt" nil 'asked)))))
      (should-not waited)
      ;; the default still waits its turn
      (should (eq 'asked (efrit-with-session "B" (efrit-with-prompt-turn "the limits prompt" nil 'asked))))
      (should (equal '(("B" . "the limits prompt")) waited)))))

(ert-deftest test-followup-y-prompt-turn-policy-answers-before-the-wait ()
  "A policy answer (unattended mode) needs no menu: it is read before the
wait for another session's prompt, so an unattended session's prompt
is never held by one."
  (let* ((efrit-prompt--owner "A") (efrit-current-session-id nil)
         (efrit-prompt-policy-function (lambda (_label _default) (cons 'policy-said "unattended")))
         (waited nil) (ran nil))
    (cl-letf (((symbol-function 'efrit-publish) #'ignore)
              ((symbol-function 'efrit-prompt--wait-for-turn)
               (lambda (me label) (push (cons me label) waited))))
      (should (eq 'policy-said (efrit-with-session "B" (efrit-with-prompt-turn "a prompt" nil (setq ran t) 'asked))))
      (should-not ran)
      (should-not waited))))

;;;; B9.32: approve-once (define_tool, undefine_tool)

(ert-deftest test-followup-y-approve-once-defers-with-nothing-to-grant ()
  "A's prompt is open.  B's `efrit-sandbox-approve-once' under a loop that
can pause keeps the request (reason `prompt-busy') with `on-allow' `ask'
and the exact file as target, never calls the prompt, and publishes
`sandbox-deferred'.  A's own call reaches the prompt.  A standing N for
B denies without a prompt and keeps nothing."
  (let* ((calls nil) (events nil)
         (efrit-prompt--owner "A") (efrit-current-session-id nil)
         (efrit-sandbox-request-function (lambda (req) (push (efrit-sandbox-request-tool req) calls) 'once))
         (efrit-sandbox-enabled t) (efrit-unattended-mode nil)
         (efrit-prompt-session-policy-function nil) (efrit-prompt-turn-unattended nil)
         (efrit-deferred-supported t)
         (efrit-deferred--pending (make-hash-table :test 'equal))
         (file "/nowhere/project/.efrit/tools.json")
         (sub (lambda (e) (push e events))))
    (clrhash efrit-sandbox--turn-state)
    (efrit-subscribe 'sandbox-deferred sub)
    (unwind-protect
        (progn
          (let ((err (efrit-with-session "B"
                       (should-error (efrit-sandbox-approve-once 'write file "define_tool" "{\"name\": \"x\"}")
                                     :type 'efrit-sandbox-denied))))
            (should (eq 'prompt-busy (efrit-sandbox-request-deferred (cadr err))))
            (should (equal file (efrit-sandbox-request-target (cadr err))))
            (should (string-match-p "another session's prompt" (efrit-sandbox-denied-tool-result (cadr err)))))
          (should (null calls))
          (let ((d (efrit-deferred-take "B")))
            (should d)
            (should (eq 'ask (efrit-deferred-on-allow d)))
            (should (eq 'write (efrit-deferred-cap d)))
            (should (equal file (efrit-deferred-target d)))
            (should (equal "define_tool" (efrit-deferred-tool d)))
            (should (eq 'prompt-busy (efrit-deferred-why d)))
            (should (equal efrit-deferred-ask-options (efrit-deferred-options-for d)))
            (should (string-match-p "define_tool asked to write under /nowhere/project/.efrit/tools.json"
                                    (efrit-deferred-question d))))
          (let ((ev (cl-find 'sandbox-deferred events :key (lambda (e) (alist-get :type e)))))
            (should ev)
            (should (equal "B" (alist-get :session-id ev)))
            (should (eq 'prompt-busy (alist-get :why ev))))
          ;; the owner's own approval reaches the prompt
          (should (eq t (efrit-with-session "A" (efrit-sandbox-approve-once 'write file "define_tool" "{}"))))
          (should (equal '("define_tool") calls))
          (should-not (efrit-deferred-take "A"))
          ;; B's standing N: denied at once, nothing kept
          (efrit-with-session "B"
            (efrit-sandbox-deny-rest-of-turn)
            (let ((err (should-error (efrit-sandbox-approve-once 'write file "undefine_tool" "remove x")
                                     :type 'efrit-sandbox-denied)))
              (should-not (efrit-sandbox-request-deferred (cadr err)))))
          (should (equal '("define_tool") calls))
          (should-not (efrit-deferred-take "B")))
      (efrit-unsubscribe 'sandbox-deferred sub)
      (clrhash efrit-sandbox--turn-state))))

(ert-deftest test-followup-y-approve-once-denied-when-the-loop-cannot-pause ()
  "Under a loop that cannot pause (efrit-do) B's approve-once is denied with
the words `efrit-sandbox-check' uses, without a prompt and with nothing
kept."
  (let* ((calls nil)
         (efrit-prompt--owner "A") (efrit-current-session-id nil)
         (efrit-sandbox-request-function (lambda (req) (push (efrit-sandbox-request-tool req) calls) 'once))
         (efrit-sandbox-enabled t) (efrit-unattended-mode nil)
         (efrit-prompt-session-policy-function nil) (efrit-prompt-turn-unattended nil)
         (efrit-deferred-supported nil)
         (efrit-deferred--pending (make-hash-table :test 'equal)))
    (clrhash efrit-sandbox--turn-state)
    (unwind-protect
        (let* ((err (efrit-with-session "B"
                      (should-error (efrit-sandbox-approve-once 'write "/nowhere/p/.efrit/tools.json" "define_tool" "{}")
                                    :type 'efrit-sandbox-denied)))
               (text (efrit-sandbox-denied-tool-result (cadr err))))
          (should-not (efrit-sandbox-request-deferred (cadr err)))
          (should (string-match-p "another session's prompt is open and this turn cannot pause until it closes, so the user was not asked" text))
          (should (string-match-p (regexp-quote efrit-sandbox-refused-by-rule) text))
          (should (null calls))
          (should-not (efrit-deferred-take "B")))
      (clrhash efrit-sandbox--turn-state))))

(ert-deftest test-followup-y-define-tool-replay-reaches-the-approve-once-prompt ()
  "Through the REPL loop: B's define_tool while A's prompt is open pauses
the turn with a permission question whose allow asks again (meta
:on-allow \"ask\"); the prompt function is not called and no once grant
exists.  After A's prompt closes, `Ask me now and go on' replays the
call: approve-once opens its prompt (the recording prompt function is
called once), the user's yes lands the definition, and still no grant
was made."
  (let* ((calls nil) (reasons nil) (events nil)
         (efrit-prompt--owner "followup-y-A")
         (listener (lambda (e) (push (cons (alist-get :type e) (alist-get :kind e)) events)))
         (prompt-reached (list 0)))
    (test-followup-y--with-loop
        (list (test-followup-y--response
               (vector (test-followup-y--use "t1" "read_file" "path" "a")
                       (test-followup-y--use "t2" "define_tool" "definition" (test-followup-y--definition) "scope" "global"))
               "tool_use")
              (test-followup-y--response (vector (test-followup-y--text "done")) "end_turn"))
        (test-followup-y--dispatcher prompt-reached)
        (lambda (req) (push (efrit-sandbox-request-tool req) calls) 'once)
      (let ((session (test-followup-y--session root)))
        (efrit-subscribe 'question listener)
        (unwind-protect
            (progn
              (efrit-repl-continue session "define it" (lambda (_s r) (push r reasons)))
              (should (equal '("waiting-for-user") reasons))
              (should (eq 'waiting (efrit-repl-session-status session)))
              (should (null calls))
              (should (null waited))
              (should-not (file-exists-p (efrit-tool-defs-global-file)))
              (let* ((pending (efrit-repl-session-pending-question session))
                     (meta (nth 3 pending)))
                (should pending)
                (should (eq 'permission (plist-get meta :kind)))
                (should (equal "ask" (plist-get meta :on-allow)))
                (should (equal "write" (plist-get meta :cap)))
                (should (equal (efrit-tool-defs-global-file) (plist-get meta :target)))
                (should (equal "t2" (plist-get meta :tool-id)))
                (should (equal efrit-deferred-ask-options (nth 1 pending)))
                (should (string-match-p "define_tool asked to write under" (nth 0 pending))))
              (should (member (cons 'question 'permission) events))
              (let ((texts (test-followup-y--result-texts session)))
                (should (= 2 (length texts)))
                (should (string-prefix-p efrit-deferred-prefix (nth 1 texts)))
                (should (string-match-p "another session's prompt" (nth 1 texts))))
              (efrit-with-session (efrit-repl-session-id session)
                (should-not (efrit-sandbox--turn-get :once)))
              ;; A's prompt closes; the user says ask me now
              (setq efrit-prompt--owner nil)
              (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
                     (deferred (efrit-deferred-from-meta meta)))
                (should (eq 'ask (efrit-deferred-on-allow deferred)))
                (setf (efrit-repl-session-pending-question session) nil)
                (should (eq 'allow (efrit-repl-loop-resume-after-deferred-answer
                                    session deferred (car efrit-deferred-ask-options) (lambda (_s r) (push r reasons))))))
              (should (equal '("end_turn" "waiting-for-user") reasons))
              (should (eq 'idle (efrit-repl-session-status session)))
              ;; the real prompt was asked once, on the replay
              (should (equal '("define_tool") calls))
              (should (file-exists-p (efrit-tool-defs-global-file)))
              (should (string-match-p "Defined followup_y_tool" (nth 1 (test-followup-y--result-texts session))))
              (efrit-with-session (efrit-repl-session-id session)
                (should-not (efrit-sandbox--turn-get :once))))
          (efrit-unsubscribe 'question listener))))))

(ert-deftest test-followup-y-define-tool-replay-can-still-be-refused ()
  "The deferred answer is not the approval: a no at approve-once's prompt
on the replay denies the definition and nothing is written."
  (let* ((calls nil) (reasons nil)
         (efrit-prompt--owner "followup-y-A")
         (prompt-reached (list 0)))
    (test-followup-y--with-loop
        (list (test-followup-y--response
               (vector (test-followup-y--use "t1" "define_tool" "definition" (test-followup-y--definition) "scope" "global"))
               "tool_use")
              (test-followup-y--response (vector (test-followup-y--text "done")) "end_turn"))
        (test-followup-y--dispatcher prompt-reached)
        (lambda (req) (push (efrit-sandbox-request-tool req) calls) nil)
      (let ((session (test-followup-y--session root)))
        (efrit-repl-continue session "define it" (lambda (_s r) (push r reasons)))
        (should (eq 'waiting (efrit-repl-session-status session)))
        (should (null calls))
        (setq efrit-prompt--owner nil)
        (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
               (deferred (efrit-deferred-from-meta meta)))
          (setf (efrit-repl-session-pending-question session) nil)
          (should (eq 'allow (efrit-repl-loop-resume-after-deferred-answer
                              session deferred "ask" (lambda (_s r) (push r reasons))))))
        (should (equal '("end_turn" "waiting-for-user") reasons))
        (should (equal '("define_tool") calls))
        (should-not (file-exists-p (efrit-tool-defs-global-file)))
        (let ((text (car (test-followup-y--result-texts session))))
          (should (string-prefix-p efrit-sandbox-denied-prefix text))
          (should (string-match-p "The user declined" text)))))))

;;;; B9.33a: confirm_action

(ert-deftest test-followup-y-confirm-action-defers-under-another-prompt ()
  "B's confirm_action while A's prompt is open does not wait and does not
open the chooser: the turn pauses on a question record with no
capability and `on-allow' `ask'; the result says the call waits.  The
`skip' answer makes the call read as skipped.  A second run with the
prompt free asks as usual."
  (let* ((reasons nil) (efrit-prompt--owner "followup-y-A") (prompt-reached (list 0)))
    (test-followup-y--with-loop
        (list (test-followup-y--response
               (vector (test-followup-y--use "t1" "confirm_action" "action" "Delete the scratch files" "severity" "warning")
                       (test-followup-y--use "t2" "read_file" "path" "b"))
               "tool_use")
              (test-followup-y--response (vector (test-followup-y--text "done")) "end_turn"))
        (test-followup-y--dispatcher prompt-reached)
        (lambda (_req) nil)
      (let ((session (test-followup-y--session root)))
        (efrit-repl-continue session "clean up" (lambda (_s r) (push r reasons)))
        (should (equal '("waiting-for-user") reasons))
        (should (eq 'waiting (efrit-repl-session-status session)))
        (should (null waited))
        (should (= 0 (car prompt-reached)))
        (let* ((pending (efrit-repl-session-pending-question session))
               (meta (nth 3 pending)))
          (should pending)
          (should (eq 'permission (plist-get meta :kind)))
          (should (equal "ask" (plist-get meta :on-allow)))
          (should (null (plist-get meta :cap)))
          (should (equal "confirm_action" (plist-get meta :tool)))
          (should (equal "Delete the scratch files" (plist-get meta :detail)))
          (should (equal efrit-deferred-ask-options (nth 1 pending)))
          (should (string-match-p (regexp-quote "confirm_action asked to put a question to you (Delete the scratch files)")
                                  (nth 0 pending))))
        (let ((texts (test-followup-y--result-texts session)))
          (should (= 2 (length texts)))
          (should (string-prefix-p efrit-deferred-prefix (nth 0 texts)))
          (should (string-match-p "another session's prompt" (nth 0 texts)))
          (should (string-match-p "not run" (nth 1 texts))))
        ;; skip it: the call reads as skipped, the model goes on
        (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
               (deferred (efrit-deferred-from-meta meta)))
          (should (null (efrit-deferred-cap deferred)))
          (setf (efrit-repl-session-pending-question session) nil)
          (should (eq 'deny (efrit-repl-loop-resume-after-deferred-answer
                             session deferred (nth 1 efrit-deferred-ask-options) (lambda (_s r) (push r reasons))))))
        (should (equal '("end_turn" "waiting-for-user") reasons))
        (should (= 0 (car prompt-reached)))
        (let ((texts (test-followup-y--result-texts session)))
          (should (string-match-p "the user chose not to be asked by confirm_action now" (nth 0 texts)))
          (should (string-match-p "denied an earlier call" (nth 1 texts))))))))

(ert-deftest test-followup-y-confirm-action-replay-asks-when-the-prompt-is-free ()
  "After A's prompt closes, `Ask me now and go on' replays confirm_action,
which opens its chooser then (the plain fallback in batch) and the
user's yes confirms."
  (let* ((reasons nil) (efrit-prompt--owner "followup-y-A") (prompt-reached (list 0)))
    (test-followup-y--with-loop
        (list (test-followup-y--response
               (vector (test-followup-y--use "t1" "confirm_action" "action" "Delete the scratch files"))
               "tool_use")
              (test-followup-y--response (vector (test-followup-y--text "done")) "end_turn"))
        (test-followup-y--dispatcher prompt-reached)
        (lambda (_req) nil)
      (let ((session (test-followup-y--session root)))
        (efrit-repl-continue session "clean up" (lambda (_s r) (push r reasons)))
        (should (eq 'waiting (efrit-repl-session-status session)))
        (should (= 0 (car prompt-reached)))
        (setq efrit-prompt--owner nil)
        (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
               (deferred (efrit-deferred-from-meta meta)))
          (setf (efrit-repl-session-pending-question session) nil)
          (should (eq 'allow (efrit-repl-loop-resume-after-deferred-answer
                              session deferred (car efrit-deferred-ask-options) (lambda (_s r) (push r reasons))))))
        (should (equal '("end_turn" "waiting-for-user") reasons))
        (should (= 1 (car prompt-reached)))
        (should (null waited))
        (let ((text (car (test-followup-y--result-texts session))))
          (should (string-match-p "\"confirmed\":true" text)))))))

(ert-deftest test-followup-y-confirm-action-tells-the-model-when-the-loop-cannot-pause ()
  "Under a loop that cannot pause, confirm_action neither waits nor asks:
the result says the user could not be asked (reason prompt_busy), not
that they declined, and the audit line says NOT ASKED."
  (let* ((efrit-prompt--owner "A") (efrit-current-session-id nil)
         (efrit-deferred-supported nil) (efrit-sandbox-enabled t)
         (efrit-unattended-mode nil) (efrit-prompt-policy-function nil)
         (efrit-prompt-session-policy-function nil) (efrit-prompt-turn-unattended nil)
         (efrit-deferred--pending (make-hash-table :test 'equal))
         (efrit-confirm-log-file (make-temp-file "efrit-followup-y-confirm-" nil ".log"))
         (efrit-confirm-enable-logging t)
         (waited nil) (asked nil))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-prompt--wait-for-turn)
                   (lambda (me label) (push (cons me label) waited) (signal 'quit nil)))
                  ((symbol-function 'efrit-choice--read-plain) (lambda (&rest _) (setq asked t) "Yes")))
          (let ((result (efrit-with-session "B"
                          (efrit-tool-confirm-action '((action . "Delete it") (severity . "warning"))))))
            (should (eq t (alist-get 'success result)))
            (let ((r (alist-get 'result result)))
              (should (eq :json-false (alist-get 'confirmed r)))
              (should (equal efrit-confirm-prompt-busy-reason (alist-get 'reason r)))
              (should (string-match-p "cannot pause" (alist-get 'note r)))
              (should-not (string-match-p "declined" (alist-get 'note r)))))
          (should-not waited)
          (should-not asked)
          (should-not (efrit-deferred-take "B"))
          (with-temp-buffer
            (insert-file-contents efrit-confirm-log-file)
            (should (string-match-p "NOT ASKED" (buffer-string)))
            (should (string-match-p "reason=prompt_busy" (buffer-string)))))
      (delete-file efrit-confirm-log-file))))

;;;; B9.33c: the limits question

(ert-deftest test-followup-y-limits-answer-scope-reads-options-and-words ()
  "The paused question's options map by position; plain words map by name;
anything else stops."
  (let* ((q (let ((efrit-limits-continue-step 50))
              (efrit-limits-question 'max-iterations 100 "/nowhere/p/" 100)))
         (options (cdr q)))
    (should (string-match-p "reached 100 API calls" (car q)))
    (should (= 4 (length options)))
    (should (cl-every #'stringp options))
    (should (string-match-p "continue for 50 more" (nth 0 options)))
    (should (eq 'once (efrit-limits-answer-scope (nth 0 options) options)))
    (should (eq 'session (efrit-limits-answer-scope (upcase (nth 1 options)) options)))
    (should (eq 'project (efrit-limits-answer-scope (nth 2 options) options)))
    (should (null (efrit-limits-answer-scope (nth 3 options) options)))
    (should (eq 'once (efrit-limits-answer-scope "continue" options)))
    (should (eq 'session (efrit-limits-answer-scope " s " options)))
    (should (eq 'project (efrit-limits-answer-scope "Project" options)))
    (should (null (efrit-limits-answer-scope "yes please keep going" options)))
    (should (null (efrit-limits-answer-scope "" options)))))

(ert-deftest test-followup-y-limits-question-pauses-the-turn-under-another-prompt ()
  "B reaches its iteration cap while A's prompt is open.  The limits menu
is not waited for: B's turn pauses with a pending question of kind
`limits', the `question' event carries the options, the status is
waiting and the loop entry stays.  The answer `continue' raises the
limit once and the turn goes on to its end; the pause is booked as
waiting time."
  (let* ((reasons nil) (events nil) (statuses nil)
         (efrit-prompt--owner "followup-y-A")
         (listener (lambda (e) (push e events)))
         (status-listener (lambda (e) (push (alist-get :status e) statuses)))
         (notes nil)
         (note-listener (lambda (e) (when (eq (alist-get :kind e) 'limits) (push (alist-get :text e) notes)))))
    (test-followup-y--with-loop
        (list (test-followup-y--response
               (vector (test-followup-y--use "t1" "read_file" "path" "a"))
               "tool_use")
              (test-followup-y--response (vector (test-followup-y--text "done")) "end_turn"))
        (test-followup-y--dispatcher (list 0))
        (lambda (_req) nil)
      (let ((session (test-followup-y--session root))
            (efrit-limits-ask t) (noninteractive nil)
            (efrit-repl-loop-max-iterations 1)
            (efrit-limits-continue-step 50))
        (efrit-limits-reset-session)
        (efrit-subscribe 'question listener)
        (efrit-subscribe 'status status-listener)
        (efrit-subscribe 'note note-listener)
        (unwind-protect
            (progn
              (efrit-repl-continue session "go" (lambda (_s r) (push r reasons)))
              ;; paused: no finish, no wait on A's menu
              (should (null reasons))
              (should (null waited))
              (should (eq 'waiting (efrit-repl-session-status session)))
              (should (gethash (efrit-repl-session-id session) efrit-repl-loop--active))
              (should (efrit-loop-limits-paused-p (efrit-repl-session-id session)))
              (let* ((pending (efrit-repl-session-pending-question session))
                     (meta (nth 3 pending)))
                (should pending)
                (should (eq 'limits (plist-get meta :kind)))
                (should (eq 'max-iterations (plist-get meta :name)))
                (should (= 1 (plist-get meta :current)))
                (should (string-match-p "reached 1 API call" (nth 0 pending)))
                (should (= 4 (length (nth 1 pending)))))
              (let ((ev (cl-find 'limits events :key (lambda (e) (alist-get :kind e)))))
                (should ev)
                (should (equal (efrit-repl-session-id session) (alist-get :session-id ev)))
                (should (= 4 (length (alist-get :options ev)))))
              (should (eq 'waiting (car statuses)))
              ;; the user continues once: the turn resumes and ends
              (let ((before (efrit-user-waiting-seconds-of (efrit-repl-session-id session))))
                (should (eq 'resumed (efrit-repl-loop-resume-after-limits-answer
                                      session (nth 0 (nth 1 (efrit-repl-session-pending-question session))))))
                (should (>= (efrit-user-waiting-seconds-of (efrit-repl-session-id session)) before)))
              (should (equal '("end_turn") reasons))
              (should (eq 'idle (efrit-repl-session-status session)))
              (should-not (efrit-loop-limits-paused-p (efrit-repl-session-id session)))
              (should (cl-some (lambda (n) (string-match-p "continuing for 50 more" n)) notes))
              (should (null waited)))
          (efrit-unsubscribe 'question listener)
          (efrit-unsubscribe 'status status-listener)
          (efrit-unsubscribe 'note note-listener)
          (efrit-limits-reset-session))))))

(ert-deftest test-followup-y-limits-question-stop-ends-the-turn-at-the-limit ()
  "The answer `stop' to the paused limits question ends the turn as the
menu's `n' would (iteration-limit), without asking again even though
A's prompt is still open."
  (let* ((reasons nil) (efrit-prompt--owner "followup-y-A"))
    (test-followup-y--with-loop
        (list (test-followup-y--response
               (vector (test-followup-y--use "t1" "read_file" "path" "a"))
               "tool_use"))
        (test-followup-y--dispatcher (list 0))
        (lambda (_req) nil)
      (let ((session (test-followup-y--session root))
            (efrit-limits-ask t) (noninteractive nil)
            (efrit-repl-loop-max-iterations 1))
        (efrit-limits-reset-session)
        (unwind-protect
            (progn
              (efrit-repl-continue session "go" (lambda (_s r) (push r reasons)))
              (should (eq 'waiting (efrit-repl-session-status session)))
              (let ((options (nth 1 (efrit-repl-session-pending-question session))))
                (should (eq 'stopped (efrit-repl-loop-resume-after-limits-answer session (nth 3 options)))))
              (should (equal '("iteration-limit") reasons))
              (should (eq 'idle (efrit-repl-session-status session)))
              (should (null waited))
              (should-not (efrit-loop-limits-paused-p (efrit-repl-session-id session)))
              (should-not (gethash (efrit-repl-session-id session) efrit-loop--limits-stopped))
              ;; nothing pending: an answer now is not one to a limit question
              (should-not (efrit-repl-loop-resume-after-limits-answer session "continue")))
          (efrit-limits-reset-session))))))

(ert-deftest test-followup-y-limits-prompt-still-waits-when-the-loop-cannot-pause ()
  "With no way to pause (`efrit-loop--mark-waiting-function' nil, as under
efrit-do) the limits prompt waits for the other session's prompt as
before: `efrit-prompt--wait-for-turn' is reached."
  (let* ((efrit-prompt--owner "A") (efrit-current-session-id nil)
         (efrit-limits-ask t) (noninteractive nil)
         (efrit-loop--mark-waiting-function nil)
         (waited nil) (asked nil))
    (efrit-limits-reset-session)
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-publish) #'ignore)
                  ((symbol-function 'efrit-prompt--wait-for-turn)
                   (lambda (me label) (push (cons me label) waited) (setq efrit-prompt--owner nil)))
                  ;; the menu itself is not under test: the echo-area fallback answers no
                  ((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                  ((symbol-function 'efrit-limits--ask-in-echo-area) (lambda () (setq asked t) nil)))
          (should-not (efrit-with-session "B" (efrit-limits-ask-to-raise 'max-iterations 100 "/nowhere/p/")))
          (should (equal '(("B" . "the max-iterations limit prompt")) waited))
          (should asked))
      (efrit-limits-reset-session))))

;;;; B9.33d: the .efrit/ file confirmation

(ert-deftest test-followup-y-settings-confirm-skips-under-another-prompt ()
  "While A's prompt is open, B's read of an unconfirmed `.efrit/' file does
not ask and remembers nothing: the file is not honoured for this read,
and the next read, with the prompt free, asks."
  (let* ((efrit-data-directory (file-name-as-directory (make-temp-file "efrit-followup-y-data-" t)))
         (root (file-name-as-directory (make-temp-file "efrit-followup-y-root-" t)))
         (efrit-settings--declined nil)
         (efrit-settings-confirm-inhibited nil)
         (efrit-prompt--owner "A") (efrit-current-session-id nil)
         (noninteractive nil)
         (asked nil)
         (efrit-settings-confirm-function (lambda (&rest args) (push args asked) nil)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".efrit" root) t)
          (with-temp-file (expand-file-name ".efrit/settings.json" root) (insert "{\"version\": 1}"))
          (cl-letf (((symbol-function 'efrit-publish) #'ignore))
            (should-not (efrit-with-session "B" (efrit-settings--confirm root efrit-settings-file-name)))
            (should-not asked)
            (should (null efrit-settings--declined))
            ;; the prompt is free: the same read asks
            (setq efrit-prompt--owner nil)
            (should-not (efrit-with-session "B" (efrit-settings--confirm root efrit-settings-file-name)))
            (should (= 1 (length asked)))
            (should (= 1 (length efrit-settings--declined)))))
      (delete-directory efrit-data-directory t)
      (delete-directory root t))))

;;;; The record and its meta

(ert-deftest test-followup-y-deferred-meta-round-trips-on-allow ()
  "The meta keeps what the allow does; a meta without it (written before
the slot existed) reads as `grant', an unknown value as `ask'; a
question with no capability keeps its nil cap."
  (let ((grant (efrit-deferred-create :cap 'write :target "/x" :tool "edit_file" :on-allow 'grant))
        (ask (efrit-deferred-create :cap 'write :target "/p/.efrit/tools.json" :tool "define_tool" :on-allow 'ask))
        (question (efrit-deferred-create :tool "confirm_action" :detail "Delete?" :on-allow 'ask)))
    (should (equal "grant" (plist-get (efrit-deferred-meta grant) :on-allow)))
    (should (eq 'grant (efrit-deferred-on-allow (efrit-deferred-from-meta (efrit-deferred-meta grant)))))
    (should (eq 'ask (efrit-deferred-on-allow (efrit-deferred-from-meta (efrit-deferred-meta ask)))))
    (let ((back (efrit-deferred-from-meta (efrit-deferred-meta question))))
      (should (null (efrit-deferred-cap back)))
      (should (null (plist-get (efrit-deferred-meta question) :cap)))
      (should (eq 'ask (efrit-deferred-on-allow back)))
      (should (equal efrit-deferred-ask-options (efrit-deferred-options-for back)))
      (should (string-match-p (regexp-quote "confirm_action asked to put a question to you (Delete?)")
                              (efrit-deferred-question back))))
    (should (eq 'grant (efrit-deferred-on-allow (efrit-deferred-from-meta '(:kind permission :cap "write" :target "/x")))))
    (should (eq 'ask (efrit-deferred-on-allow (efrit-deferred-from-meta '(:kind permission :cap "write" :target "/x" :on-allow "whatever")))))
    (should (equal efrit-deferred-options (efrit-deferred-options-for grant)))
    ;; a question that would grant is a programming error
    (should-error (efrit-deferred-note "S" nil nil "tool" "d" 'prompt-busy 'grant))))

(ert-deftest test-followup-y-answer-kind-reads-both-option-sets ()
  (should (eq 'allow (efrit-deferred-answer-kind "Ask me now and go on")))
  (should (eq 'allow (efrit-deferred-answer-kind "ask")))
  (should (eq 'deny (efrit-deferred-answer-kind "Skip it and go on")))
  (should (eq 'stop (efrit-deferred-answer-kind "Stop here")))
  (should (eq 'allow (efrit-deferred-answer-kind "Allow it once and go on")))
  (should (eq 'deny (efrit-deferred-answer-kind "ask me something else entirely"))))

(provide 'test-followup-Y)
;;; test-followup-Y.el ends here
