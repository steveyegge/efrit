;;; test-limits.el --- per-project loop limits and the raise prompt -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-limits)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-do)

(defvar efrit-project-root)

(defmacro test-limits--in-project (&rest body)
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-lim-" t)))
          (efrit-project-root root)
          (efrit-data-directory (expand-file-name "data" root))
          (efrit-limits--session (make-hash-table :test 'equal))
          (efrit-settings--cache (make-hash-table :test 'equal))
          (efrit-limits--once (make-hash-table :test 'equal)))
     (unwind-protect (progn ,@body)
       (delete-directory root t))))

(ert-deftest test-limits-effective-precedence ()
  (test-limits--in-project
    (should (= 100 (efrit-limits-effective 'max-iterations 100)))
    (efrit-limits-set 'max-iterations 150 'project)
    (should (= 150 (efrit-limits-effective 'max-iterations 100)))
    (efrit-limits-set 'max-iterations 200 'session)
    (should (= 200 (efrit-limits-effective 'max-iterations 100)))
    (efrit-limits-set 'max-iterations 260 'once)
    (should (= 260 (efrit-limits-effective 'max-iterations 100)))
    (efrit-limits-reset-once)
    (should (= 200 (efrit-limits-effective 'max-iterations 100)))))

(ert-deftest test-limits-project-persists-0600-and-reloads ()
  (test-limits--in-project
    (efrit-limits-set 'max-iterations 150 'project)
    (let ((file (efrit-limits-file root)))
      (should (file-exists-p file))
      (should (= 0 (logand (file-modes file) #o077)))
      (efrit-settings-forget)
      (should (= 150 (efrit-limits-effective 'max-iterations 100)))
      ;; another section in the same file survives a limits save
      (efrit-settings-put root "review" (let ((h (make-hash-table :test 'equal))) (puthash "enabled" :false h) h))
      (efrit-limits-set 'max-tool-calls 60 'project)
      (efrit-settings-forget)
      (should (hash-table-p (efrit-settings-get root "review")))
      (should (= 60 (efrit-limits-effective 'max-tool-calls 30)))
      ;; removing the last override removes the section, not the file
      (efrit-limits-set 'max-iterations nil 'project)
      (efrit-limits-set 'max-tool-calls nil 'project)
      (efrit-settings-forget)
      (should-not (efrit-settings-get root "limits"))
      (should (file-exists-p file)))))

(ert-deftest test-limits-bad-file-is-ignored ()
  (test-limits--in-project
    (let ((file (efrit-limits-file root)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert "{\"limits\": {\"max-iterations\": \"lots\", \"evil\": 1}}"))
      (should (= 100 (efrit-limits-effective 'max-iterations 100))))
    (let ((file (efrit-limits-file root)))
      (with-temp-file file (insert "not json"))
      (efrit-settings-forget)
      (should (= 100 (efrit-limits-effective 'max-iterations 100))))))

(ert-deftest test-limits-ask-noninteractive-stops ()
  "With no way to ask, the answer is stop: the old behaviour."
  (test-limits--in-project
    (let ((noninteractive t) (efrit-limits-ask t))
      (should-not (efrit-limits-ask-to-raise 'max-iterations 100)))
    (let ((efrit-limits-ask nil))
      (should-not (efrit-limits-ask-to-raise 'max-iterations 100)))))

(ert-deftest test-limits-ask-answers-apply ()
  (test-limits--in-project
    (let ((efrit-limits-continue-step 50) (noninteractive nil))
      (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                ((symbol-function 'efrit-limits--ask-in-echo-area) (lambda () 'once)))
        (should (= 150 (efrit-limits-ask-to-raise 'max-iterations 100)))
        (should (= 150 (efrit-limits-effective 'max-iterations 100)))
        (efrit-limits-reset-once)
        (should (= 100 (efrit-limits-effective 'max-iterations 100))))
      (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                ((symbol-function 'efrit-limits--ask-in-echo-area) (lambda () 'project)))
        ;; 100+50 rounded up to a multiple of 50 = 150
        (should (= 150 (efrit-limits-ask-to-raise 'max-iterations 100)))
        (should (file-exists-p (efrit-limits-file root))))
      (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                ((symbol-function 'efrit-limits--ask-in-echo-area) (lambda () nil)))
        (should-not (efrit-limits-ask-to-raise 'max-iterations 150))))))

;;; Loop integration: the cap asks, a raise continues, stop ends the turn

(defun test-limits--text (text)
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "type" "text" ht) (puthash "text" text ht) ht))
(defun test-limits--tool-use (id)
  (let ((ht (make-hash-table :test 'equal)) (in (make-hash-table :test 'equal)))
    (puthash "expr" "1" in)
    (puthash "type" "tool_use" ht) (puthash "id" id ht) (puthash "name" "eval_sexp" ht) (puthash "input" in ht) ht))
(defun test-limits--response (content stop)
  (let ((r (make-hash-table :test 'equal)))
    (puthash "content" content r) (puthash "stop_reason" stop r) r))

(defmacro test-limits--with-loop (responses &rest body)
  (declare (indent 1))
  `(let ((test-responses ,responses) (efrit-review-enabled nil)
         ;; these tests are about the limit question; with the reviewer
         ;; deciding, a look-back and an unstubbed judge request follow
         (efrit-limits-reviewer-raise-levels nil))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (_s _m cb)
                  (let ((r (pop test-responses)))
                    (if r (funcall cb r nil) (funcall cb nil "queue empty")))))
               ((symbol-function 'efrit-do--execute-tool-string) (lambda (_i) "1"))
               ((symbol-function 'efrit-agent-set-status) #'ignore))
       (unwind-protect (progn ,@body) (clrhash efrit-repl-loop--active)))))

(ert-deftest test-limits-loop-stops-at-cap-when-declined ()
  "Declined at the cap, with the look-back off, the turn stops as before.
With it on (the default) the cap asks for a look-back first: test-lookback."
  (test-limits--in-project
    (let ((efrit-repl-loop-max-iterations 2) (efrit-limits-ask nil)
          ;; the plain option is under test, not the limit of a level
          (efrit-limits-max-iterations-by-level nil)
          (efrit-lookback-enabled nil)
          (session (efrit-repl-session-create)) (reason nil))
      (test-limits--with-loop
          (list (test-limits--response (vector (test-limits--tool-use "a")) "tool_use")
                (test-limits--response (vector (test-limits--tool-use "b")) "tool_use")
                (test-limits--response (vector (test-limits--text "unreached")) "end_turn"))
        (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
        (should (equal reason "iteration-limit"))))))

(ert-deftest test-limits-loop-raise-once-continues ()
  (test-limits--in-project
    (let ((efrit-repl-loop-max-iterations 2) (efrit-limits-ask t) (noninteractive nil)
          (efrit-limits-max-iterations-by-level nil)
          (efrit-limits-continue-step 5)
          (session (efrit-repl-session-create)) (reason nil) (asked 0))
      (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                ((symbol-function 'efrit-limits--ask-in-echo-area)
                 (lambda () (cl-incf asked) 'once)))
        (test-limits--with-loop
            (list (test-limits--response (vector (test-limits--tool-use "a")) "tool_use")
                  (test-limits--response (vector (test-limits--tool-use "b")) "tool_use")
                  (test-limits--response (vector (test-limits--text "done")) "end_turn"))
          (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
          (should (equal reason "end_turn"))
          (should (= asked 1))
          ;; the once-raise is gone after the turn
          (should (= 2 (efrit-limits-effective 'max-iterations 2))))))))

(ert-deftest test-limits-timeout-asks-like-the-iteration-cap ()
  "The wall clock is a limit like the others: at the cap the menu asks,
a once-raise adds its step and the turn goes on; declined, the turn
ends with session-timeout.  Default 1800 s (2026-10-01).  The question
is the subject, so no level raises unasked here; that case is
`test-limits-timeout-is-raised-unasked-by-level'."
  (should (= 1800 (default-value 'efrit-session-timeout)))
  (test-limits--in-project
    (let ((efrit-session-timeout 10) (efrit-limits-ask t) (noninteractive nil)
          (efrit-limits-time-auto-raise-levels nil)
          (session (efrit-repl-session-create)) (reason nil) (asked nil))
      (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                ((symbol-function 'efrit-limits--ask-in-echo-area)
                 (lambda () (push (efrit-limits--name) asked) 'once))
                ;; every turn looks 20 s old
                ((symbol-function 'efrit-elapsed-working) (lambda (&rest _) 20)))
        (test-limits--with-loop
            (list (test-limits--response (vector (test-limits--tool-use "a")) "tool_use")
                  (test-limits--response (vector (test-limits--text "done")) "end_turn"))
          (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
          (should (equal reason "end_turn"))
          (should (equal '(session-timeout) (delete-dups asked)))
          ;; the raise was 10 + 1800 for this turn only
          (should (= 10 (efrit-limits-effective 'session-timeout 10)))))
      ;; declined: the old ending
      (let ((session (efrit-repl-session-create)) (reason nil))
        (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                  ((symbol-function 'efrit-limits--ask-in-echo-area) (lambda () nil))
                  ((symbol-function 'efrit-elapsed-working) (lambda (&rest _) 20)))
          (test-limits--with-loop
              (list (test-limits--response (vector (test-limits--tool-use "a")) "tool_use")
                    (test-limits--response (vector (test-limits--text "unreached")) "end_turn"))
            (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
            (should (equal reason "session-timeout"))))))))

(ert-deftest test-limits-timeout-raise-counts-from-the-time-used ()
  "The clock is read between iterations, so a long tool can carry the
turn past the limit by more than a step.  A once-raise then counts from
the time used, not from the old limit; before 0.22.2 \"continue\" set
3600 with 5775 s used and the turn ended at once.  The menu shows both
numbers."
  (test-limits--in-project
    (let ((efrit-session-timeout 1800) (efrit-limits-ask t) (noninteractive nil)
          (efrit-limits-time-auto-raise-levels nil)
          (session (efrit-repl-session-create)) (reason nil) (heading nil))
      (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                ((symbol-function 'efrit-limits--ask-in-echo-area)
                 (lambda ()
                   (setq heading (substring-no-properties (efrit-limits--menu-description)))
                   'once))
                ((symbol-function 'efrit-elapsed-working) (lambda (&rest _) 5775)))
        (test-limits--with-loop
            (list (test-limits--response (vector (test-limits--tool-use "a")) "tool_use")
                  (test-limits--response (vector (test-limits--text "done")) "end_turn"))
          (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
          (message "timeout raise: reason %S, heading %S" reason heading)
          (should (equal reason "end_turn"))
          (should (string-match-p "reached 5775 working seconds" heading))
          (should (string-match-p "is 1800" heading)))))
    ;; the arithmetic itself, for every answer
    (let ((noninteractive nil) (efrit-limits-ask t))
      (dolist (case '((once . 7575) (session . 9000)))
        (efrit-limits-reset-session)
        (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                  ((symbol-function 'efrit-limits--ask-in-echo-area) (lambda () (car case))))
          (should (= (cdr case) (efrit-limits-ask-to-raise 'session-timeout 5775 nil 1800))))))))

(ert-deftest test-limits-timeout-is-raised-unasked-by-level ()
  "At level verify, auto or YOLO a turn that reaches the working-seconds
limit goes on with no question (tzz, 2026-12-16), and the transcript
note names the level.  At level manual the question opens.  The caps
on API calls and tool calls ask at every level, and so does code that
runs outside any session."
  (test-limits--in-project
    (dolist (case '((manual . nil) (verify . t) (auto . t) (YOLO . t)))
      (let* ((level (car case)) (raised-unasked (cdr case))
             (efrit-session-timeout 10) (efrit-limits-ask t) (noninteractive nil)
             (session (efrit-repl-session-create)) (reason nil) (asked 0) (notes nil)
             (listener (lambda (e) (push (alist-get :text e) notes))))
        (efrit-approval-set level session)
        (efrit-subscribe 'note listener)
        (unwind-protect
            (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                      ((symbol-function 'efrit-limits--ask-in-echo-area)
                       (lambda () (cl-incf asked) nil))
                      ((symbol-function 'efrit-elapsed-working) (lambda (&rest _) 20)))
              (test-limits--with-loop
                  (list (test-limits--response (vector (test-limits--tool-use "a")) "tool_use")
                        (test-limits--response (vector (test-limits--text "done")) "end_turn"))
                ;; As the session's code, the way a turn's iterations
                ;; run: `efrit-repl-loop--api-call' binds the session
                ;; around each answer and this harness replaces it.  The
                ;; level read at the limit is that of the running session.
                (efrit-with-session (efrit-repl-session-id session)
                  (efrit-repl-continue session "go" (lambda (_s r) (setq reason r))))
                (message "level %s: reason %S, asked %d, notes %S" level reason asked notes)
                (if raised-unasked
                    (progn
                      (should (equal reason "end_turn"))
                      (should (= 0 asked))
                      (should (cl-some (lambda (n)
                                         (string-match-p
                                          (format "continuing for 1800 more (not asked at level %s:" level) n))
                                       notes)))
                  (should (equal reason "session-timeout"))
                  (should (> asked 0)))
                ;; the raise was for this turn only
                (should (= 10 (efrit-limits-effective 'session-timeout 10)))))
          (efrit-unsubscribe 'note listener))))
    ;; the predicate: the time limit only, a session's code only, and
    ;; only where a question would open
    (let* ((noninteractive nil) (efrit-limits-ask t)
           (session (efrit-repl-session-create))
           (id (efrit-repl-session-id session)))
      (efrit-approval-set 'auto session)
      (should (efrit-with-session id (efrit-limits-auto-raise-p 'session-timeout)))
      (should-not (efrit-with-session id (efrit-limits-auto-raise-p 'max-iterations)))
      (should-not (efrit-with-session id (efrit-limits-auto-raise-p 'max-tool-calls)))
      (should-not (let ((efrit-current-session-id nil)) (efrit-limits-auto-raise-p 'session-timeout)))
      (should-not (efrit-with-session id
                    (let ((efrit-limits-ask nil)) (efrit-limits-auto-raise-p 'session-timeout))))
      (should-not (efrit-with-session id
                    (let ((efrit-limits-time-auto-raise-levels '(YOLO)))
                      (efrit-limits-auto-raise-p 'session-timeout)))))))

(ert-deftest test-limits-project-time-limit-is-read-back ()
  "A project raise of the time limit is saved and used.  Until 0.22.2
`efrit-limits-known' lacked session-timeout: the file had the value and
the loop never saw it."
  (test-limits--in-project
    (efrit-limits-set 'session-timeout 5400 'project)
    (efrit-settings-forget)
    (should (= 5400 (efrit-limits-effective 'session-timeout 1800)))))

(ert-deftest test-limits-project-raise-from-a-subdirectory-goes-to-the-checkout ()
  "A session rooted in a subdirectory of a checkout saves a limit, and the
sandbox's default grants, in the checkout's settings file, where its
project grants go (a raise \"for this project\" from files/ went to
files/.efrit/settings.json).  A settings file below the
checkout root is not read, even a confirmed one."
  (skip-unless (executable-find "git"))
  (test-limits--in-project
    (let* ((repo (file-name-as-directory (file-truename (make-temp-file "efrit-lim-repo-" t))))
           (sub (file-name-as-directory (expand-file-name "sub" repo)))
           (efrit-project-root sub)
           (efrit-sandbox-default-project-grants '(read)))
      (unwind-protect
          (progn
            (make-directory sub)
            (let ((default-directory repo))
              (should (eq 0 (call-process "git" nil nil nil "init" "-q"))))
            (efrit-sandbox-forget-git-toplevels)
            (message "settings root for %s: %s" sub (efrit-settings-project-root))
            (should (equal repo (efrit-settings-project-root)))
            (efrit-limits-set 'max-tool-calls 60 'project)
            (efrit-sandbox-set-project-default-grants '(read write) sub)
            (should (file-exists-p (expand-file-name ".efrit/settings.json" repo)))
            (should-not (file-exists-p (expand-file-name ".efrit" sub)))
            (efrit-settings-forget)
            (should (= 60 (efrit-limits-effective 'max-tool-calls 30)))
            (should (equal '(read write) (efrit-sandbox-project-default-grants sub)))
            ;; no fallback below the checkout root
            (make-directory (expand-file-name ".efrit" sub))
            (with-temp-file (expand-file-name ".efrit/settings.json" sub)
              (insert "{\"version\":1,\"limits\":{\"max-tool-calls\":99}}"))
            (efrit-settings-record-file sub efrit-settings-file-name)
            (efrit-settings-forget)
            (should (= 60 (efrit-limits-effective 'max-tool-calls 30))))
        (efrit-sandbox-forget-git-toplevels)
        (delete-directory repo t)))))

(ert-deftest test-limits-turn-clock-uses-the-sessions-waiting-time ()
  "The turn clock subtracts the prompt time of its own session, wherever
it is read.  Prompts are booked inside the session (tools run there);
the turn begins in a command and the reviewer's verdict arrives from a
timer, both outside.  Before 0.22.2 a 66-minute confirm_action counted
as working time and the turn timed out the moment it was answered;
and prompt time booked outside any session inflated every turn."
  (let* ((efrit-session--locals (make-hash-table :test 'equal))
         (efrit-current-session-id nil)
         (efrit-user-waiting-seconds 4000) ; global: prompts of other code
         (session (efrit-repl-session-create default-directory))
         (id (efrit-repl-session-id session))
         (clock (efrit-loop-adapter-elapsed-fn efrit-repl-loop--adapter)))
    (efrit-repl-session-begin-turn session)
    (aset session (cl-struct-slot-offset 'efrit-repl-session 'current-turn-start)
          (time-subtract (current-time) 4010))
    ;; a tool's prompt: 4000 s booked to the session
    (efrit-with-session id (cl-incf efrit-user-waiting-seconds 4000))
    (let ((outside (funcall clock session))
          (inside (efrit-with-session id (funcall clock session))))
      (message "turn clock after 10 s of work and a 4000 s prompt: outside %.0f, inside %.0f"
               outside inside)
      (should (< outside 15))
      (should (< inside 15)))))

(ert-deftest test-limits-eval-cannot-raise-cap ()
  (require 'efrit-sandbox-eval)
  (should (efrit-sandbox-eval-inspect '(efrit-limits-set 'max-iterations 9999 'session)))
  (should (efrit-sandbox-eval-inspect '(setq efrit-limits-ask nil))))

(ert-deftest test-limits-eval-cannot-set-the-option-behind-a-limit ()
  "A form may not set the user option that a limit's default comes from,
nor switch the circuit breaker off: either one raises the form's own
cap with no question to the user.  The same holds for each alias of
such an option, which is a second name for the same cell."
  (require 'efrit-sandbox-eval)
  (require 'efrit-do-circuit-breaker)
  (require 'efrit-do-async-loop)
  (require 'efrit-executor)
  (let* ((options (append (mapcar #'efrit-limits--variable efrit-limits-known)
                          '(efrit-do-async-max-iterations
                            efrit-do-max-tool-calls-by-level
                            efrit-limits-max-iterations-by-level
                            efrit-do-circuit-breaker-enabled)))
         (aliases nil)
         (passed nil))
    (mapatoms (lambda (symbol)
                (when (and (not (memq symbol options))
                           (memq (indirect-variable symbol) options))
                  (push symbol aliases))))
    (message "options: %S, aliases found: %S" options aliases)
    (should (memq 'efrit-executor-session-timeout aliases))
    (dolist (variable (append options aliases))
      (dolist (form `((setq ,variable 9999)
                      (let ((,variable 9999)) (ignore))
                      (set ',variable 9999)))
        (unless (efrit-sandbox-eval-inspect form)
          (push form passed))))
    (ert-info ((format "forms that passed the inspection: %S" (reverse passed)))
      (should-not passed))))

(ert-deftest test-limits-circuit-breaker-cap-asks-and-raises ()
  "At the tool-call cap the breaker asks; a raise lets the call through."
  (require 'efrit-do-circuit-breaker)
  (test-limits--in-project
    (let ((efrit-do-max-tool-calls-per-session 3)
          (efrit-do-circuit-breaker-enabled t)
          (efrit-limits-ask t) (noninteractive nil)
          (efrit-limits-continue-step 5)
          (answers (list 'once nil)))
      (efrit-do--circuit-breaker-reset)
      (setq efrit-do--session-tool-count 3)
      (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                ((symbol-function 'efrit-limits--ask-in-echo-area) (lambda () (pop answers))))
        ;; first: user says continue once -> allowed, cap now 8
        (should (car (efrit-do--circuit-breaker-check-limits "read_file" nil)))
        (should (= 8 (efrit-do--tool-call-cap)))
        (should-not efrit-do--circuit-breaker-tripped)
        ;; at the raised cap the user says no -> tripped, message names the variable
        (setq efrit-do--session-tool-count 8)
        (let ((r (efrit-do--circuit-breaker-check-limits "read_file" nil)))
          (should-not (car r))
          (should (string-match-p "efrit-do-max-tool-calls-per-session" (cdr r))))
        (should efrit-do--circuit-breaker-tripped))
      (efrit-do--circuit-breaker-reset))))

(ert-deftest test-limits-tool-call-cap-follows-the-approval-level ()
  "A session at a level in `efrit-do-max-tool-calls-by-level' has that
cap.  A session at another level, and code outside any session, keep
`efrit-do-max-tool-calls-per-session'.  The limit prompt shows the cap
of the level and names the option that it comes from.  A limit saved
for the project replaces the cap of the level, a lower one too."
  (require 'efrit-do-circuit-breaker)
  (test-limits--in-project
    (let ((efrit-do-max-tool-calls-per-session 30)
          (efrit-do-max-tool-calls-by-level '((auto . 100) (YOLO . 120))))
      (pcase-dolist (`(,level ,cap ,variable)
                     '((manual 30 efrit-do-max-tool-calls-per-session)
                       (verify 30 efrit-do-max-tool-calls-per-session)
                       (auto 100 efrit-do-max-tool-calls-by-level)
                       (YOLO 120 efrit-do-max-tool-calls-by-level)))
        (let ((session (efrit-repl-session-create)))
          (efrit-approval-set level session)
          (efrit-with-session (efrit-repl-session-id session)
            (let ((efrit-limits--context
                   (list :name 'max-tool-calls :current cap :step 50 :root root)))
              (message "level %s: default %S, cap %s" level
                       (efrit-limits-default 'max-tool-calls) (efrit-do--tool-call-cap))
              (should (equal (cons cap variable) (efrit-limits-default 'max-tool-calls)))
              (should (= cap (efrit-do--tool-call-cap)))
              (should (string-match-p (format "(%s)" variable) (efrit-limits--menu-description)))
              (should (string-match-p (format "^max-tool-calls +default %d +session" cap)
                                      (efrit-limits--details-text)))))))
      ;; code outside any session has no level: the default level does not count
      (let ((efrit-current-session-id nil) (efrit-approval-default 'auto))
        (should (= 30 (efrit-do--tool-call-cap))))
      (efrit-limits-set 'max-tool-calls 60 'project)
      (let ((session (efrit-repl-session-create)))
        (efrit-approval-set 'auto session)
        (efrit-with-session (efrit-repl-session-id session)
          (should (= 60 (efrit-do--tool-call-cap))))))))

(ert-deftest test-limits-circuit-breaker-asks-at-the-cap-of-the-level ()
  "A session at level auto passes the plain cap with no question and is
asked at the cap of its level.  The debug line of each call and the
message of the stopped turn show the cap in force: the debug line
said 15/30 for a session whose cap was 100 (2026-12-16)."
  (require 'efrit-do-circuit-breaker)
  (test-limits--in-project
    (let* ((efrit-do-max-tool-calls-per-session 30)
           (efrit-do-max-tool-calls-by-level '((auto . 100)))
           ;; the question is under test, not the reviewer's decision
           (efrit-limits-reviewer-raise-levels nil)
           (efrit-do-circuit-breaker-enabled t)
           (efrit-limits-ask t) (noninteractive nil)
           (session (efrit-repl-session-create))
           (asked 0) (logged nil))
      (efrit-approval-set 'auto session)
      (efrit-with-session (efrit-repl-session-id session)
        (efrit-do--circuit-breaker-reset)
        (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () nil))
                  ((symbol-function 'efrit-limits--ask-in-echo-area)
                   (lambda () (cl-incf asked) nil))
                  ((symbol-function 'efrit-log)
                   (lambda (level fmt &rest args)
                     (when (eq level 'debug) (push (apply #'format fmt args) logged)))))
          (setq efrit-do--session-tool-count 30)
          (should (car (efrit-do--circuit-breaker-check-limits "read_file" nil)))
          (should (= 0 asked))
          (efrit-do--circuit-breaker-record-call "read_file")
          (ert-info ((format "debug lines: %S" logged))
            (should (cl-some (lambda (line) (string-match-p "count=31/100 " line)) logged)))
          (setq efrit-do--session-tool-count 100)
          (let ((result (efrit-do--circuit-breaker-check-limits "read_file" nil)))
            (ert-info ((format "result at the cap: %S, asked %d" result asked))
              (should-not (car result))
              (should (= 1 asked))
              (should (string-match-p "100/100 (efrit-do-max-tool-calls-by-level)"
                                      (cdr result))))))
        (efrit-do--circuit-breaker-reset)))))

(ert-deftest test-limits-menu-details-toggle-and-yank ()
  (test-limits--in-project
    (let ((efrit-limits--context (list :name 'max-tool-calls :current 30 :step 50 :root root))
          (efrit-limits--details-shown nil)
          (kill-ring nil))
      (should (equal (efrit-limits--toggle-label) "show limits in force"))
      (should-not (string-match-p "max-iterations" (efrit-limits--menu-description)))
      (efrit-limits-toggle-details)
      (should (equal (efrit-limits--toggle-label) "hide limits in force"))
      (should (string-match-p "max-iterations .*default" (efrit-limits--menu-description)))
      (efrit-limits-yank-details)
      (should (string-match-p "Settings: " (car kill-ring))))))

(ert-deftest test-limits-hard-cap-follows-a-raise-of-the-tool-call-limit ()
  "A hard cap is never below a raise of `max-tool-calls' that is in force.
A raise below the cap does not lower it, and a cap of 0 stays no cap."
  (test-limits--in-project
    (should (= 100 (efrit-limits-hard-cap 100)))
    (efrit-limits-set 'max-tool-calls 150 'session)
    (should (= 150 (efrit-limits-hard-cap 100)))
    (efrit-limits-set 'max-tool-calls 60 'session)
    (should (= 100 (efrit-limits-hard-cap 100)))
    (efrit-limits-set 'max-tool-calls 150 'session)
    (should (= 0 (efrit-limits-hard-cap 0)))))

(ert-deftest test-limits-eval-rate-limit-follows-a-raised-tool-call-limit ()
  "The eval counters of efrit-tools stop a turn at 100 with no question.
After the user raises the tool-call limit past 100, they stop it at
the raised limit: the raise that the limit prompt offers must not end
at a second cap that the prompt does not know."
  (require 'efrit-tools)
  (test-limits--in-project
    (let ((efrit-max-tool-calls-per-session 100)
          (efrit-max-eval-per-session 100)
          (efrit-tools--eval-count 100)
          (efrit-tools--total-call-count 100))
      (should-error (efrit-tools--check-rate-limit "eval_sexp"))
      (should-error (efrit-tools--check-rate-limit "get_context"))
      (efrit-limits-set 'max-tool-calls 150 'once)
      (efrit-tools--check-rate-limit "eval_sexp")
      (efrit-tools--check-rate-limit "get_context")
      (setq efrit-tools--eval-count 150 efrit-tools--total-call-count 150)
      (let ((err (should-error (efrit-tools--check-rate-limit "eval_sexp"))))
        (message "at the raised limit: %s" (error-message-string err))
        (should (string-match-p "150" (error-message-string err))))
      ;; 0 switches a cap off, raised limit or not
      (let ((efrit-max-tool-calls-per-session 0)
            (efrit-max-eval-per-session 0))
        (efrit-tools--check-rate-limit "eval_sexp")))))

(ert-deftest test-limits-executor-safety-limit-follows-a-raised-tool-call-limit ()
  "The executor ends a session whose work log holds more than 100 entries.
A raised tool-call limit moves that stop too."
  (require 'efrit-executor)
  (test-limits--in-project
    (let ((efrit-max-tool-calls-per-session 100)
          (session (make-efrit-session :id "lim-exec" :work-log (make-list 101 '("r" "c"))))
          (item (make-hash-table :test 'equal))
          (ran 0))
      (puthash "name" "read_file" item)
      (puthash "input" (make-hash-table :test 'equal) item)
      (cl-letf (((symbol-function 'efrit-do--execute-tool)
                 (lambda (_item) (cl-incf ran) (efrit-tool-result-create :status 'ok :text "ok")))
                ((symbol-function 'efrit-progress-show-tool-start) #'ignore)
                ((symbol-function 'efrit-progress-show-tool-result) #'ignore)
                ((symbol-function 'efrit-session-track-tool) #'ignore))
        (should-error (efrit-executor--execute-tool item session))
        (should (= 0 ran))
        (efrit-limits-set 'max-tool-calls 150 'session)
        (efrit-executor--execute-tool item session)
        (should (= 1 ran))))))

(ert-deftest test-limits-defaults-follow-the-approval-level ()
  "The default limits of tool calls and of API calls for one turn depend
on the approval level: verify 1000, auto 1000, YOLO 5000.  Level manual
and code outside any session keep the plain options.  The hard caps of
100 follow the level, or a turn at level verify stops at 100 tool calls
with no question."
  (require 'efrit-do-circuit-breaker)
  (test-limits--in-project
    (pcase-dolist (`(,level ,tool-calls ,api-calls)
                   '((manual 30 100) (verify 1000 1000) (auto 1000 1000) (YOLO 5000 5000)))
      (let ((session (efrit-repl-session-create)))
        (efrit-approval-set level session)
        (efrit-with-session (efrit-repl-session-id session)
          (message "level %s: tool calls %S, API calls %S, hard cap %S" level
                   (efrit-limits-default 'max-tool-calls) (efrit-limits-default 'max-iterations)
                   (efrit-limits-hard-cap 100))
          (should (= tool-calls (efrit-do--tool-call-cap)))
          (should (= api-calls (car (efrit-limits-default 'max-iterations))))
          (should (= (max 100 tool-calls) (efrit-limits-hard-cap 100))))))
    (let ((efrit-current-session-id nil))
      (should (= 30 (efrit-do--tool-call-cap)))
      (should (= 100 (car (efrit-limits-default 'max-iterations))))
      (should (= 100 (efrit-limits-hard-cap 100))))
    ;; a level with no cap on tool calls has no hard cap
    (let ((efrit-do-max-tool-calls-by-level '((auto . 0)))
          (session (efrit-repl-session-create)))
      (efrit-approval-set 'auto session)
      (efrit-with-session (efrit-repl-session-id session)
        (should (= 0 (efrit-limits-hard-cap 100)))))))

(ert-deftest test-limits-loop-uses-the-cap-of-the-level ()
  "A turn of a session at a level in `efrit-limits-max-iterations-by-level'
runs to the cap of that level, past the plain option of the loop."
  (test-limits--in-project
    (let ((efrit-repl-loop-max-iterations 1) (efrit-limits-ask nil)
          (efrit-lookback-enabled nil)
          (efrit-limits-max-iterations-by-level '((verify . 4))))
      (pcase-dolist (`(,tool-rounds ,expected) '((3 "end_turn") (4 "iteration-limit")))
        (let ((session (efrit-repl-session-create)) (reason nil))
          (efrit-approval-set 'verify session)
          (test-limits--with-loop
              (append (cl-loop for n from 1 to tool-rounds
                               collect (test-limits--response
                                        (vector (test-limits--tool-use (format "t%d" n))) "tool_use"))
                      (list (test-limits--response (vector (test-limits--text "done")) "end_turn")))
            (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
            (message "%d tool rounds: %s" tool-rounds reason)
            (should (equal reason expected))))))))

(provide 'test-limits)
;;; test-limits.el ends here

(ert-deftest test-loop-stall-is-no-progress-not-wall-clock ()
  "Rounds that bring a tool call or new text are progress; the same text
repeated with no tool call `efrit-loop-stall-rounds' times ends the
turn as stalled.  A long turn that keeps working is never stalled."
  (test-limits--in-project
    (let ((efrit-loop-stall-rounds 3) (efrit-limits-ask nil)
          (efrit-repl-loop-max-iterations 50)
          (session (efrit-repl-session-create)) (reason nil))
      ;; the bookkeeping itself
      (efrit-loop-stall-reset "x")
      (should (= 0 (efrit-loop--note-progress "x" (vector (test-limits--text "thinking")))))
      (should (= 1 (efrit-loop--note-progress "x" (vector (test-limits--text "thinking")))))
      (should (= 0 (efrit-loop--note-progress "x" (vector (test-limits--tool-use "a")))))
      (should (= 0 (efrit-loop--note-progress "x" (vector (test-limits--text "something new")))))
      (efrit-loop-stall-reset "x")
      ;; a turn: three identical no-tool rounds in a row stall it.  The
      ;; harness's responses stop at end_turn normally; here each round
      ;; ends with tool_use-less content the loop re-asks about
      (test-limits--with-loop
          (list (test-limits--response (vector (test-limits--tool-use "a")) "tool_use")
                (test-limits--response (vector (test-limits--text "hmm")) "tool_use")
                (test-limits--response (vector (test-limits--text "hmm")) "tool_use")
                (test-limits--response (vector (test-limits--text "hmm")) "tool_use")
                (test-limits--response (vector (test-limits--text "hmm")) "tool_use")
                (test-limits--response (vector (test-limits--text "unreached")) "end_turn"))
        (efrit-repl-continue session "go" (lambda (_s r) (setq reason r)))
        (should (equal reason "stalled"))))))
