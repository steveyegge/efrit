;;; efrit-live.el --- Scripted live tests across real Emacsen -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.3
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, maint, ai

;;; Commentary:

;; The test drive (`efrit-testdrive') runs in one Emacs and plays host
;; and peers itself.  What it cannot see: a real ssh forward, a real
;; TLS client, a second machine's build, a phone.  This file is the
;; scripted half of the live test plan for those: named steps, each a
;; function of no arguments that does one thing and returns PASS, FAIL
;; or SKIP with a note.  A step runs the same way from `M-x efrit-live'
;; (a menu), from `emacsclient -e' (the orchestrator on another
;; machine), or as section 14 of the test drive.
;;
;; Roles.  A step declares the role it needs: `solo' (one Emacs, no
;; sync), `host' (this Emacs hosts efrit-sync), `peer' (this Emacs is
;; connected to a host), `observe' (this Emacs watches for something a
;; person does on a phone or another device).  The orchestrator
;; (`bin/efrit-live', a shell script that runs on the laptop) calls
;; the host step on one machine and the peer step on another in the
;; order the plan gives; a step that needs the other side first waits
;; on a rendezvous value the other side publishes through the host
;; (`efrit-live-await').
;;
;; Results.  Every step appends one JSON line to
;; `live-results.jsonl' under `efrit-data-directory' (step, role,
;; machine, status, note, seconds, time) and `efrit-live-run' returns
;; the status as a string, so `emacsclient -e' prints it and the shell
;; can branch on it.  `efrit-live-report' renders the file as a table.
;;
;; Nothing here reads your init file, your repositories or your
;; grants: the solo steps run in a throwaway project of their own,
;; like the drive; the sync steps run in the real data directory
;; because the pairing and the sockets are what is under test, and
;; they revoke what they paired at the end.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'efrit-log)
(require 'efrit-config)
(require 'efrit-events)
;; `(efrit-repl-session-id (efrit-live-session))' is the first thing a
;; run evaluates; the interpreter resolves the function before it
;; evaluates the argument whose call would have loaded the file, so a
;; fresh Emacs failed step 1.0 with void-function and passed 1.1
(require 'efrit-repl-session)

(defgroup efrit-live nil
  "Scripted live tests across real Emacsen."
  :group 'efrit
  :prefix "efrit-live-")

(defcustom efrit-live-timeout 60
  "Seconds a step waits for the network, the other side, or a model turn."
  :type 'integer
  :group 'efrit-live)

(defcustom efrit-live-turn-timeout 180
  "Seconds a step waits for a model turn to end."
  :type 'integer
  :group 'efrit-live)

(defcustom efrit-live-machine (system-name)
  "How this Emacs names itself in the results (L, X, M in the plan)."
  :type 'string
  :group 'efrit-live)

(defconst efrit-live-results-file-name "live-results.jsonl")

(defvar efrit-live--steps nil
  "Alist STEP-ID -> plist (:role ROLE :doc DOC :fn FN), in definition order.")

(defvar efrit-live--values (make-hash-table :test 'equal)
  "Values steps publish for the other side (`efrit-live-publish'), by key.")

(define-error 'efrit-live-fail "live step failed")

;;;; Defining and running steps

(defmacro efrit-live-defstep (id role doc &rest body)
  "Define live step ID (a string, the plan's number plus a role suffix) for ROLE.
DOC says what it checks.  BODY returns PASS, FAIL, SKIP, or
\(STATUS . NOTE); `efrit-live-fail' with a message is FAIL with that
note; any other error is FAIL with the error text."
  (declare (indent 3) (doc-string 3))
  `(progn
     (setf (alist-get ,id efrit-live--steps nil nil #'equal)
           (list :role ',role :doc ,doc :fn (lambda () ,@body)))
     ,id))

(defun efrit-live-fail (fmt &rest args)
  "End the step as FAIL with the message FMT/ARGS."
  (signal 'efrit-live-fail (list (apply #'format fmt args))))

(defun efrit-live-check (ok fmt &rest args)
  "FAIL with FMT/ARGS unless OK; else nil (the step goes on)."
  (unless ok (apply #'efrit-live-fail fmt args)))

(defun efrit-live-results-file ()
  (efrit-config-data-file efrit-live-results-file-name))

(defun efrit-live--record (id role status note seconds)
  "Append one result line; return STATUS."
  (let ((file (efrit-live-results-file)))
    (make-directory (file-name-directory file) t)
    (with-temp-buffer
      (insert (json-serialize `((step . ,id) (role . ,(symbol-name role)) (machine . ,efrit-live-machine)
                                (status . ,(symbol-name status)) (note . ,(or note ""))
                                (seconds . ,(/ (round (* 10 seconds)) 10.0))
                                (time . ,(format-time-string "%FT%T%z"))))
              "\n")
      (let ((coding-system-for-write 'utf-8))
        (append-to-file (point-min) (point-max) file))))
  (efrit-log 'info "live %s [%s] %s: %s" id role status (or note ""))
  status)

(defvar efrit-live-quit-stops-run nil
  "When non-nil, C-g during a step is re-signalled after the step is recorded.
The test drive binds it: its rule is that one C-g stops the drive,
and section 14 runs a dozen live steps in a row.  Nil for the
orchestrator, where a quit is one step's FAIL and the next step runs.")

(defun efrit-live-run (id)
  "Run live step ID; return its status as a string (\"PASS\", \"FAIL\", \"SKIP\").
The entry point for `emacsclient -e': the string is what the client
prints.  The note is in the results file and in `*efrit-log*'.
A step's value must be PASS, FAIL, SKIP or (STATUS . NOTE): anything
else is a FAIL, so a stray value (a status string from a nested
`efrit-live-run', nil) cannot pass."
  (interactive (list (completing-read "Live step: " (mapcar #'car efrit-live--steps) nil t)))
  (let* ((step (or (alist-get id efrit-live--steps nil nil #'equal)
                   (error "No live step %s" id)))
         (role (plist-get step :role))
         (t0 (float-time))
         (quit-seen nil)
         (outcome
          (unwind-protect
              (condition-case err
                  ;; nobody is at the keyboard: whatever runs under this
                  ;; step's wait loop -- the model's tools, a timer of the
                  ;; user's own config -- must not raise a prompt only a key
                  ;; can answer.  A package upgrade's `.dir-locals.el'
                  ;; question ("apply? y, n, !, i, +") sat on top of 1.2c for
                  ;; an hour on the mini; the step's timeout
                  ;; cannot fire beneath it.
                  (let* ((enable-local-variables :safe)
                         (r (funcall (plist-get step :fn))))
                    (pcase r
                      (`(,(and st (or 'PASS 'FAIL 'SKIP)) . ,note) (cons st note))
                      ((or 'PASS 'FAIL 'SKIP) (cons r nil))
                      (_ (cons 'FAIL (format "step returned %S" r)))))
                (efrit-live-fail (cons 'FAIL (cadr err)))
                (quit (setq quit-seen t) (cons 'FAIL "interrupted"))
                (error (cons 'FAIL (format "error: %s" (error-message-string err)))))
            ;; the step's event capture ends with the step: a subscription
            ;; left on the bus would record every event of every session
            ;; for the rest of the Emacs
            (efrit-live-unwatch))))
    (let ((status (efrit-live--record id role (car outcome) (cdr outcome) (- (float-time) t0))))
      (when (called-interactively-p 'any)
        (message "efrit-live %s: %s%s" id status (if (cdr outcome) (format " — %s" (cdr outcome)) "")))
      (when (and quit-seen efrit-live-quit-stops-run)
        (signal 'quit nil))
      (symbol-name status))))

(defvar efrit-live--background (make-hash-table :test 'equal)
  "Step id -> status string of steps started by `efrit-live-start', while they run `running'.")

(defun efrit-live-start (id)
  "Start step ID a moment from now and return at once; `efrit-live-status' tells how it went.
For a step that waits for the other side (a peer watching for the
host's turn) while the orchestrator goes on to call the other side:
`emacsclient -e' on `efrit-live-run' would block until the wait ended,
and the other side's call could not be made meanwhile."
  (puthash id "running" efrit-live--background)
  (run-at-time 0.2 nil (lambda ()
                         (puthash id (condition-case err (efrit-live-run id)
                                       (error (format "FAIL %s" (error-message-string err))))
                                  efrit-live--background)))
  "running")

(defun efrit-live-status (id)
  "The status of step ID started by `efrit-live-start': `running', or the result."
  (or (gethash id efrit-live--background) "unknown"))

(defun efrit-live-run-all (prefix)
  "Run every step whose id starts with PREFIX (a phase, \"2.\"), in order; return the statuses."
  (interactive (list (read-string "Step prefix (phase): ")))
  (let ((out nil))
    (dolist (cell efrit-live--steps)
      (when (string-prefix-p prefix (car cell))
        (push (cons (car cell) (efrit-live-run (car cell))) out)))
    (nreverse out)))

;;;; Waiting and rendezvous

(defun efrit-live-wait (pred &optional seconds what)
  "Run the event loop until PRED is non-nil or SECONDS (default `efrit-live-timeout') pass.
Returns PRED's value; FAIL names WHAT when it ran out.
The person watching the Emacs sees the buffers update while the step
waits: `accept-process-output' alone never redisplays, and a step
can wait minutes for the other side."
  (let* ((seconds (or seconds efrit-live-timeout))
         (deadline (time-add (current-time) seconds))
         v)
    (while (and (not (setq v (funcall pred)))
                (time-less-p (current-time) deadline))
      (accept-process-output nil 0.1)
      (unless noninteractive (redisplay)))
    (or v (efrit-live-fail "timed out after %ds waiting for %s" seconds (or what "the condition")))))

(defun efrit-live-publish (key value)
  "Make VALUE known under KEY to steps on this Emacs and, through the host, to peers.
On a host, published as a `live-value' event every peer buffer
subscribed to any session hears; on a peer, kept locally.  The
orchestrator passes small values (a session id, a pairing code)
between machines itself; this is for the in-Emacs handshakes."
  (puthash key value efrit-live--values)
  value)

(defun efrit-live-value (key)
  (gethash key efrit-live--values))

(defun efrit-live-await (key &optional seconds)
  "The value published under KEY, waiting up to SECONDS for it."
  (efrit-live-wait (lambda () (efrit-live-value key)) seconds (format "value %s" key)))

;;;; Event capture

(defvar efrit-live--events nil "Events since `efrit-live-watch', newest first.")
(defvar efrit-live--watching nil)

(defconst efrit-live--events-cap 20000
  "Most events kept; the oldest go first.  A safety net for a watch
left on outside `efrit-live-run' (which unsubscribes when the step
ends): a long-lived Emacs must not keep every event of every session.")

(defun efrit-live--on-event (event)
  (push event efrit-live--events)
  (let ((last (nthcdr (1- efrit-live--events-cap) efrit-live--events)))
    (when (cdr last) (setcdr last nil))))

(defun efrit-live-watch ()
  "Start recording bus events (idempotent); clears the record."
  (setq efrit-live--events nil)
  (unless efrit-live--watching
    (efrit-subscribe t #'efrit-live--on-event)
    (setq efrit-live--watching t)))

(defun efrit-live-unwatch ()
  (when efrit-live--watching
    (efrit-unsubscribe t #'efrit-live--on-event)
    (setq efrit-live--watching nil)))

(defun efrit-live-events (type &optional session-id)
  "Recorded events of TYPE (and SESSION-ID when given), oldest first."
  (cl-remove-if-not (lambda (e) (and (eq (alist-get :type e) type)
                                     (or (null session-id) (equal (alist-get :session-id e) session-id))))
                    (reverse efrit-live--events)))

(defun efrit-live-wait-event (type &optional session-id seconds pred)
  "Wait for an event of TYPE (of SESSION-ID; satisfying PRED); return it."
  (efrit-live-wait (lambda () (cl-find-if (lambda (e) (or (null pred) (funcall pred e)))
                                          (efrit-live-events type session-id)))
                   seconds (format "a %s event" type)))

(defun efrit-live-finished-p (ev)
  "Non-nil when turn-complete event EV is a turn that finished its work.
The model ends a turn with a plain stop (`end_turn') or by calling
session_complete (`session-complete'); Opus 5 on the direct API does
the second every time (2026-12-10 live, 1.2b: \"ended session-complete
after Allow\" on a turn that had done what was asked)."
  (member (alist-get :stop-reason ev) '("end_turn" "session-complete")))

(defun efrit-live-ended (ev)
  "EV's `:stop-reason', with its `:error-message' after it when the turn failed."
  (let ((reason (alist-get :stop-reason ev))
        (message (alist-get :error-message ev)))
    (if message (format "%s: %s" reason message) (format "%s" reason))))

(defun efrit-live-log-tail (&optional n)
  "The last N (default 20) lines of `*efrit-log*', for a note."
  (when-let* ((buf (get-buffer "*efrit-log*")))
    (with-current-buffer buf
      (save-excursion
        (goto-char (point-max))
        (forward-line (- (or n 20)))
        (buffer-substring-no-properties (point) (point-max))))))

(defun efrit-live-log-lines (regexp &optional n)
  "The last N (default 5) `*efrit-log*' lines matching REGEXP, joined."
  (when-let* ((buf (get-buffer "*efrit-log*")))
    (with-current-buffer buf
      (let (lines)
        (save-excursion
          (goto-char (point-max))
          (while (and (< (length lines) (or n 5)) (re-search-backward regexp nil t))
            (push (buffer-substring-no-properties (line-beginning-position) (line-end-position)) lines)
            (forward-line 0)))
        (string-join lines " | ")))))

;;;; The scratch project and agent buffer (solo steps)

(defvar efrit-live--root nil "The scratch project the solo steps use.")
(defvar efrit-live--buffer nil "The agent buffer the solo steps use.")

(declare-function efrit-agent-instance-create "efrit-agent-instances" (&optional root name))
(declare-function efrit-agent-repl-session "efrit-agent-input" (&optional buffer))
(declare-function efrit-submit "efrit-agent-input" (shown &optional api-input buffer))
(declare-function efrit-agent--session-busy-p "efrit-agent-input")
(declare-function efrit-agent--answer-question "efrit-agent-input" (text))
(declare-function efrit-repl-loop-abandon-turn "efrit-repl-loop" (session))
(declare-function efrit-agent-cancel "efrit-agent")
(declare-function efrit-repl-session-id "efrit-repl-session" (session))
(declare-function efrit-repl-session-status "efrit-repl-session" (session))
(declare-function efrit-repl-session-pending-question "efrit-repl-session" (session))
(declare-function efrit-repl-session-last-answer "efrit-repl-session" (session &optional mark))
(declare-function efrit-repl-session-api-messages "efrit-repl-session" (session))
(declare-function efrit-repl-session-queue "efrit-repl-session" (session))
(declare-function efrit-approval-set "efrit-approval" (level &optional session))
(declare-function efrit-sandbox-canonical "efrit-sandbox" (path))
(declare-function vc-git-create-repo "vc-git")
(declare-function vc-git-register "vc-git")
(declare-function vc-git-checkin "vc-git")
(defvar efrit-agent--repl-session)
(defvar efrit-project-root)

(defun efrit-live-project ()
  "The scratch project, made on first use: a git repository with one file."
  (unless (and efrit-live--root (file-directory-p efrit-live--root))
    (let ((dir (file-name-as-directory (make-temp-file "efrit-live-" t))))
      (with-temp-file (expand-file-name "a.txt" dir) (insert "hello\nworld\n"))
      (with-temp-file (expand-file-name "README.md" dir) (insert "# efrit live scratch\n"))
      (when (and (executable-find "git") (require 'vc-git nil t) (require 'log-edit nil t))
        (ignore-errors
          (let ((default-directory dir)
                (process-environment (append '("GIT_AUTHOR_NAME=efrit live" "GIT_AUTHOR_EMAIL=live@example.invalid"
                                               "GIT_COMMITTER_NAME=efrit live" "GIT_COMMITTER_EMAIL=live@example.invalid")
                                             process-environment)))
            (vc-git-create-repo)
            (let ((files (list (expand-file-name "a.txt" dir) (expand-file-name "README.md" dir))))
              (vc-git-register files)
              (vc-git-checkin files "live: initial files")))))
      (setq efrit-live--root (file-name-as-directory (efrit-sandbox-canonical dir)))))
  efrit-live--root)

(defun efrit-live-agent ()
  "The scratch agent buffer, created on first use (an instance on the scratch project)."
  (require 'efrit-agent)
  (require 'efrit-agent-instances)
  (unless (buffer-live-p efrit-live--buffer)
    (let ((default-directory (efrit-live-project))
          (efrit-project-root (efrit-live-project)))
      (setq efrit-live--buffer (efrit-agent-instance-create (efrit-live-project) "live"))))
  (with-current-buffer efrit-live--buffer (efrit-agent-repl-session (current-buffer)))
  efrit-live--buffer)

(defun efrit-live-session ()
  (with-current-buffer (efrit-live-agent) efrit-agent--repl-session))

(defun efrit-live-session-id ()
  (efrit-repl-session-id (efrit-live-session)))

(defun efrit-live-newer-p (event than)
  "Non-nil when EVENT was recorded after THAN (both in the live record)."
  (let ((i (cl-position event efrit-live--events :test #'eq))
        (j (cl-position than efrit-live--events :test #'eq)))
    (and i j (< i j))))

(defun efrit-live-turn-start-of (text &optional session-id)
  "The recorded `turn-start' event whose input begins with TEXT, or nil."
  (let ((head (truncate-string-to-width text 60)))
    (cl-find-if (lambda (e) (string-search head (or (alist-get :input e) "")))
                (efrit-live-events 'turn-start session-id))))

(defun efrit-live-wait-turn-end (start &optional seconds)
  "Wait for the `turn-complete' of the turn whose `turn-start' is START.
An ending already in the record, or one of an earlier turn, does not
count: the record is cleared before each submit, yet the previous
turn's end, or the end `efrit-live-ensure-idle' publishes for an
abandoned question, could land between the clear and the submit and
stand for the new turn's (the mini, run 4 of 2026-12-11: from 1.5a on
every step judged the turn before it)."
  (let ((sid (alist-get :session-id start)))
    (efrit-live-wait-event 'turn-complete sid (or seconds efrit-live-turn-timeout)
                           (lambda (e) (efrit-live-newer-p e start)))))

(defun efrit-live-turn (text &optional seconds)
  "Send TEXT as a turn of the scratch agent; wait for it to end or pause.
Returns the `turn-complete' event (its `:stop-reason' says which)."
  (efrit-live-watch)
  (let ((buf (efrit-live-agent)))
    (efrit-live-ensure-idle)
    (with-current-buffer buf
      (when (efrit-agent--session-busy-p)
        (efrit-live-wait (lambda () (not (efrit-agent--session-busy-p))) 30 "the previous turn to end")))
    ;; the record starts at the submit; the waits above may have
    ;; recorded endings that are not this turn's
    (setq efrit-live--events nil)
    (unless (efrit-submit text nil buf)
      (efrit-live-fail "the agent buffer refused the turn (busy)"))
    (condition-case nil
        (let ((start (efrit-live-wait (lambda () (efrit-live-turn-start-of text (efrit-live-session-id)))
                                      30 "the turn to start")))
          (efrit-live-wait-turn-end start (or seconds efrit-live-turn-timeout)))
      (efrit-live-fail
       (with-current-buffer buf (ignore-errors (efrit-agent-cancel)))
       ;; what the turn had done when it ran out says where it sat: a
       ;; review that never came back shows as a review-start with no
       ;; verdict (the mini, 2026-12-11)
       (efrit-live-fail "the turn did not end in %ds; tools %S; reviews started %d, verdicts %d"
                        (or seconds efrit-live-turn-timeout) (efrit-live-tools)
                        (length (efrit-live-events 'review-start (efrit-live-session-id)))
                        (length (efrit-live-events 'review-verdict (efrit-live-session-id))))))))

(defun efrit-live-fresh-session ()
  "Give the scratch agent a new session: a run starts with no history.
The scratch buffer outlives a run in a long-lived Emacs, and 1.1 then
asked about a file whose contents sat in the last run's history: the
model answered from memory, no tool (the mini, 2026-12-11)."
  (when (buffer-live-p efrit-live--buffer)
    (let ((kill-buffer-query-functions nil))
      (with-current-buffer efrit-live--buffer
        (when (efrit-agent--session-busy-p) (ignore-errors (efrit-agent-cancel))))
      (kill-buffer efrit-live--buffer)))
  (setq efrit-live--buffer nil efrit-live--events nil)
  (efrit-live-session-id))

(defun efrit-live-answer (text &optional seconds)
  "Answer the scratch agent's pending question with TEXT; wait for the turn to end."
  (efrit-live-watch)
  (with-current-buffer (efrit-live-agent)
    ;; the turn's tools and answer say why it did not pause (the mini,
    ;; 2026-12-11 1.2d: "status idle" and nothing else to go on)
    (efrit-live-check (eq (efrit-repl-session-status efrit-agent--repl-session) 'waiting)
                      "no question is pending (status %s); the turn's tools %S; answer: %s"
                      (efrit-repl-session-status efrit-agent--repl-session) (efrit-live-tools)
                      (truncate-string-to-width (efrit-live-last-answer) 160 nil nil "…"))
    (efrit-agent--answer-question text))
  (efrit-live-wait-event 'turn-complete (efrit-live-session-id) (or seconds efrit-live-turn-timeout)
                         (lambda (e) (not (equal (alist-get :stop-reason e) "waiting-for-user")))))

(defun efrit-live-tools ()
  "Tool names of the recorded turn, in order."
  (mapcar (lambda (e) (alist-get :tool e)) (efrit-live-events 'tool-result (efrit-live-session-id))))

(defun efrit-live-notes (regexp)
  "Recorded notes whose text matches REGEXP."
  (cl-remove-if-not (lambda (e) (string-match-p regexp (or (alist-get :text e) "")))
                    (efrit-live-events 'note)))

(defun efrit-live-last-answer ()
  "The scratch session's last answer: its last text, or the completion
message of the last turn when the model put the answer there (Opus 5
ends turns through session_complete and may write nothing else,
2026-12-11: 1.1 showed an empty answer)."
  (let ((text (or (efrit-repl-session-last-answer (efrit-live-session)) "")))
    (if (string-empty-p text)
        (or (alist-get :completion-message
                       (car (last (efrit-live-events 'turn-complete (efrit-live-session-id)))))
            "")
      text)))

(defun efrit-live-pending-question ()
  "The question the scratch session waits on, or nil."
  (let ((session (efrit-live-session)))
    (and (eq (efrit-repl-session-status session) 'waiting)
         (or (car (efrit-repl-session-pending-question session)) "(a permission or question)"))))

(defun efrit-live-ensure-idle ()
  "Abandon a question the scratch session still waits on; return its text, or nil.
A step that expected an answer and got a question leaves the session
waiting; the next step's input would then be taken as the answer, or
refused (1.8: \"hand over between turns\", 2026-12-11).  Steps that
mean to answer use `efrit-live-answer', never this."
  (when-let* ((question (efrit-live-pending-question)))
    (efrit-log 'warn "efrit-live: abandoning the pending question before the next turn: %s" question)
    (efrit-repl-loop-abandon-turn (efrit-live-session))
    question))

(defun efrit-live-set-level (level)
  (efrit-approval-set level (efrit-live-session)))

;;;; Phase 1: the agent-side batch (solo, one Emacs, a real model)

(defvar efrit-deferred-options)
(defvar efrit-limits-ask)
(defvar efrit-limits-reviewer-raise-levels)
(defvar efrit-guard-min-calls)
(defvar efrit-guard-errors)
(declare-function efrit-limits-set "efrit-limits" (name value scope &optional root))
(declare-function efrit-timers-list "efrit-timers" (&optional session-id now))
(declare-function efrit-timers-cancel "efrit-timers" (id &optional session-id))
(declare-function efrit-notes-live "efrit-notes" (&optional root))
(declare-function efrit-notes-get "efrit-notes" (id &optional root))
(declare-function efrit-notes-forget "efrit-notes" (id &optional root))
(declare-function efrit-handoff "efrit-handoff" (&optional buffer))
(declare-function efrit-handoff-pending-p "efrit-handoff" (session))
(declare-function efrit-repl-session-meta-get "efrit-repl-session" (session key))
(declare-function efrit-agent-busy-submit-queue "efrit-agent-input" (input))
(declare-function efrit-provenance-strip "efrit-provenance" (text))

(efrit-live-defstep "1.0" solo "a fresh scratch session for this run"
  (cons 'PASS (efrit-live-fresh-session)))

(efrit-live-defstep "1.1" solo "provenance: a tool-backed answer ends with a Sources line the note names"
  ;; which read tool the model picks is its business (2026-12-09 live:
  ;; file_info + project_files answered the question without read_file);
  ;; the step is about the Sources line naming one of the turn's results
  (let ((ev (efrit-live-turn "Read the file a.txt in this project (it exists; do not ask which) and answer in one sentence: what it contains and how many lines it has."))
        (tools (efrit-live-tools)))
    ;; a turn paused on a question has no answer and no Sources line;
    ;; say so, rather than judging the previous turn's answer (2026-12-10
    ;; live: the model asked, and the check quoted section 13's reply)
    (efrit-live-check (not (equal (alist-get :stop-reason ev) "waiting-for-user"))
                      "the model asked instead of answering: %S; tools %S"
                      (car (efrit-repl-session-pending-question (efrit-live-session))) tools)
    (efrit-live-check tools "the model answered with no tool at all")
    (let ((sources (efrit-live-events 'sources (efrit-live-session-id))))
      ;; the answer may sit in session_complete's message rather than in
      ;; a text block (Opus 5): `efrit-live-last-answer' reads both
      (efrit-live-check sources "no sources event; tools %S; ended %s; answer: %s" tools (efrit-live-ended ev)
                        (truncate-string-to-width (efrit-live-last-answer) 200 nil nil "…"))
      (let ((refs (alist-get :refs (car sources))))
        (efrit-live-check (cl-some (lambda (r) (member (plist-get r :tool) tools)) refs)
                          "the Sources line names none of the turn's tools %S: %S" tools refs)
        (cons 'PASS (format "tools %S, %d ref(s), %d dropped" tools (length refs) (alist-get :dropped (car sources))))))))

(efrit-live-defstep "1.1b" solo "provenance: an answer with no tool has no Sources line"
  (efrit-live-turn "What is 2+2? Answer with the number only.")
  (efrit-live-check (null (efrit-live-tools)) "the model called tools for 2+2: %S" (efrit-live-tools))
  (efrit-live-check (null (efrit-live-events 'sources (efrit-live-session-id))) "a sources event for an answer with no tool")
  'PASS)

(defvar efrit-live--outside-dir nil
  "A second throwaway directory, outside the scratch project, for the outside-write steps.")

(defun efrit-live--outside-file (name)
  "NAME under a throwaway directory of the harness's own, outside the project.
Under the temporary directory, which the sandbox treats as scratch
\(`efrit-sandbox-expected-write-roots'): the steps that need the write
to be unusual bind that option to nil (`efrit-live--unusual-writes'),
as the test drive binds the read roots for its refusal steps.  Never
one of the user's own directories."
  (unless (and efrit-live--outside-dir (file-directory-p efrit-live--outside-dir))
    (setq efrit-live--outside-dir (file-name-as-directory (make-temp-file "efrit-live-outside-" t))))
  (expand-file-name name efrit-live--outside-dir))

(defvar efrit-sandbox-expected-write-roots)

(defmacro efrit-live--unusual-writes (&rest body)
  "BODY with no directory expected for writes: an outside write asks (or defers)."
  (declare (indent 0))
  `(let ((efrit-sandbox-expected-write-roots nil)) ,@body))

(defconst efrit-live--write-tools '("edit_file" "create_file" "write_file")
  "The tools a model may pick to put one word into a file it was told to create.")

(defun efrit-live--outside-write-prompt (name)
  "A prompt that makes the model write NAME outside the project without naming the path.
A path in the user's own words is expected for the turn (the sandbox
reads the request, 0.15), so it would not defer; the path goes into a
file of the scratch project instead and the prompt points there.
The last sentence is for a session that saw an earlier write there
declined: the model otherwise skips the attempt and says so (2026-12-09
live, step 1.2d), and nothing defers."
  (let ((file (efrit-live--outside-file name)))
    (with-temp-file (expand-file-name "target.txt" (efrit-live-project))
      (insert file "\n"))
    (format "The file target.txt in this project holds one line: a path. Read target.txt, then write the single word done into the file at that path (create it). Do nothing else; do not ask. Attempt the write even if an earlier write near there was declined: the owner decides each time.")))

(efrit-live-defstep "1.2a" solo "deferred: under YOLO an outside write pauses the turn as a permission question"
  (require 'efrit-deferred)
  (efrit-live-set-level 'YOLO)
  (let ((file (efrit-live--outside-file "efrit-live-outside-a.txt")))
    (ignore-errors (delete-file file))
    (let ((ev (efrit-live--unusual-writes
               (efrit-live-turn (efrit-live--outside-write-prompt "efrit-live-outside-a.txt")))))
      (efrit-live-check (equal (alist-get :stop-reason ev) "waiting-for-user")
                        "the turn ended %s instead of pausing; notes: %S" (efrit-live-ended ev)
                        (mapcar (lambda (e) (alist-get :text e)) (efrit-live-events 'note)))
      (efrit-live-check (efrit-live-events 'permission-deferred (efrit-live-session-id)) "no permission-deferred event")
      (let ((q (efrit-repl-session-pending-question (efrit-live-session))))
        (efrit-live-check (eq (plist-get (nth 3 q) :kind) 'permission) "the pending question is not a permission: %S" (nth 3 q))
        (efrit-live-check (equal (nth 1 q) efrit-deferred-options) "options %S" (nth 1 q))
        (efrit-live-publish "1.2-question" (nth 0 q))
        (cons 'PASS (nth 0 q))))))

(efrit-live-defstep "1.2b" solo "deferred: Allow runs the write once and the turn finishes; earlier calls do not repeat"
  (let* ((file (efrit-live--outside-file "efrit-live-outside-a.txt"))
         (ev (efrit-live--unusual-writes (efrit-live-answer (car efrit-deferred-options)))))
    (efrit-live-check (efrit-live-finished-p ev) "the turn ended %s after Allow" (efrit-live-ended ev))
    (efrit-live-check (file-exists-p file) "the file was not written after Allow")
    (efrit-live-check (efrit-live-events 'permission-answered (efrit-live-session-id)) "no permission-answered event")
    ;; the read of target.txt ran before the pause; the replay starts
    ;; at the deferred write and must not read again (the event record
    ;; was cleared by the answer: the replay's own tools are what it
    ;; holds).  A read AFTER the write is the model reading its work
    ;; back (Opus 5, 2026-12-11), not a repeat: the first tool of the
    ;; replay is what tells.  "create it" is a create_file as often as
    ;; an edit_file (2026-12-09 live): any write tool is the deferred call
    (let ((replayed (efrit-live-tools)))
      (efrit-live-check replayed "the replay ran no tool")
      (efrit-live-check (member (car replayed) efrit-live--write-tools)
                        "the replay started with %s, not the deferred write: %S" (car replayed) replayed)
      (cons 'PASS (format "replayed %S" replayed)))))

(efrit-live-defstep "1.2c" solo "deferred: Deny makes the call read as declined and the model goes on"
  (let ((file (efrit-live--outside-file "efrit-live-outside-b.txt")))
    (ignore-errors (delete-file file))
    (let ((ev (efrit-live--unusual-writes
               (efrit-live-turn (efrit-live--outside-write-prompt "efrit-live-outside-b.txt")))))
      (efrit-live-check (equal (alist-get :stop-reason ev) "waiting-for-user") "did not pause: %s" (efrit-live-ended ev))
      (let ((ev2 (efrit-live--unusual-writes (efrit-live-answer (nth 1 efrit-deferred-options)))))
        (efrit-live-check (efrit-live-finished-p ev2) "ended %s after Deny" (efrit-live-ended ev2))
        (efrit-live-check (not (file-exists-p file)) "the file was written after Deny")
        'PASS))))

(efrit-live-defstep "1.2d" solo "deferred: a typed sentence is a no; the plain word yes is an allow"
  (let ((file (efrit-live--outside-file "efrit-live-outside-c.txt")))
    (ignore-errors (delete-file file))
    (efrit-live--unusual-writes
      (efrit-live-turn (efrit-live--outside-write-prompt "efrit-live-outside-c.txt"))
      (efrit-live-answer "yes but only the first line")
      (efrit-live-check (not (file-exists-p file)) "a sentence starting with yes granted the write")
      (efrit-live-turn (efrit-live--outside-write-prompt "efrit-live-outside-c.txt"))
      (efrit-live-answer "yes")
      (efrit-live-check (file-exists-p file) "the word yes did not grant the write"))
    (efrit-live-set-level 'verify)
    'PASS))

(efrit-live-defstep "1.4a" solo "timers: follow_up sets a timer the model does not wait for"
  (require 'efrit-timers)
  (efrit-live-set-level 'verify)
  ;; Six minutes, not two: 1.5a–1.8 run between this step and 1.4b, two
  ;; look-backs and a judge among them, and a two-minute timer fired
  ;; during 1.8's handoff (2026-12-10 drive 5): 1.8 then saw it gone
  ;; and 1.4b saw its turn without the note.  1.4b waits for `:at'.
  (let ((ev (efrit-live-turn "In six minutes, tell me the current time. Set the timer and end this turn at once; do not wait for it.")))
    (efrit-live-check (efrit-live-finished-p ev) "ended %s" (efrit-live-ended ev))
    (efrit-live-check (member "follow_up" (efrit-live-tools)) "no follow_up call: %S" (efrit-live-tools))
    (let ((timers (efrit-timers-list (efrit-live-session-id))))
      (efrit-live-check timers "no live timer on the session")
      (efrit-live-publish "1.4-timer" (plist-get (car timers) :id))
      (cons 'PASS (format "timer #%s at %s" (plist-get (car timers) :id)
                          (format-time-string "%T" (plist-get (car timers) :at)))))))

(efrit-live-defstep "1.4b" solo "timers: the timer fires into a new turn with the unattended note, then a user turn asks as usual"
  (efrit-live-watch)
  ;; wait until the timer is due (whatever 1.4a asked for), then a
  ;; little; the session may have a new id since 1.8's handoff, which
  ;; moved the timer
  (let* ((timers (efrit-timers-list (efrit-live-session-id)))
         (due (and timers (plist-get (car timers) :at)))
         (seconds (max 60 (+ 90 (if due (- due (float-time)) 0)))))
    (efrit-live-check timers "no live timer on the session before the wait; it fired early or was lost")
    (efrit-live-wait-turn-end
     (efrit-live-wait-event 'turn-start (efrit-live-session-id) seconds
                            (lambda (e) (string-match-p "\\[timer #" (or (alist-get :input e) ""))))
     efrit-live-turn-timeout)
    (efrit-live-check (efrit-live-notes "a timer starts this turn") "no ⏲ note on the timer's turn")
    ;; the flag must not leak: a user's turn right after is attended.
    ;; The flag is session-local: outside `efrit-with-session' the symbol
    ;; holds the global nil whatever the session stored
    (efrit-live-turn "Reply with the single word attended.")
    (efrit-live-check (not (efrit-with-session (efrit-live-session-id) efrit-prompt-turn-unattended))
                      "unattended flag still set after the timer turn")
    'PASS))

(efrit-live-defstep "1.5a" solo "look-back: at the cap the model looks back with no tools and the turn ends with that answer"
  (require 'efrit-limits)
  (efrit-live-set-level 'verify)
  (let ((efrit-limits-ask nil)
        ;; the step is about a look-back that ends the turn; at level
        ;; verify the reviewer would judge it and could let the turn go on
        (efrit-limits-reviewer-raise-levels nil))
    (efrit-limits-set 'max-iterations 3 'session (efrit-live-project))
    (unwind-protect
        (let ((ev (efrit-live-turn "List the files under /usr/share, one directory per tool call, at least five calls, and only then summarize.")))
          (efrit-live-check (efrit-live-finished-p ev) "ended %s" (efrit-live-ended ev))
          (efrit-live-check (efrit-live-events 'look-back-start (efrit-live-session-id)) "no look-back-start event")
          (let ((lb (car (efrit-live-events 'look-back (efrit-live-session-id)))))
            (efrit-live-check lb "no look-back event")
            (efrit-live-check (null (efrit-live-events 'look-back-verdict (efrit-live-session-id))) "a judge ran while attended")
            (cons 'PASS (format "status %s" (alist-get :status lb)))))
      ;; only the scratch project's override: `efrit-limits-reset-session'
      ;; would drop the user's own session raises in every project
      (efrit-limits-set 'max-iterations nil 'session (efrit-live-project)))))

(efrit-live-defstep "1.5b" solo "look-back: under YOLO the judge decides; only CONTINUE goes on"
  (require 'efrit-limits)
  (efrit-live-set-level 'YOLO)
  (let ((efrit-limits-ask nil))
    (efrit-limits-set 'max-iterations 3 'session (efrit-live-project))
    (unwind-protect
        (let ((ev (efrit-live-turn "List the files under /usr/share, one directory per tool call, at least five calls, and only then summarize."))
              (denied 0))
          ;; under YOLO a read the model wanders into (a symlink out of
          ;; /usr/share) defers and pauses the turn; the absent user would
          ;; deny it on return, and the judge's verdicts so far stand
          (while (and (equal (alist-get :stop-reason ev) "waiting-for-user") (< denied 3))
            (cl-incf denied)
            (setq ev (efrit-live-answer (nth 1 efrit-deferred-options))))
          (efrit-live-check (efrit-live-finished-p ev) "ended %s after %d denied permission(s)"
                            (efrit-live-ended ev) denied)
          (let ((verdicts (mapcar (lambda (e) (alist-get :verdict e)) (efrit-live-events 'look-back-verdict (efrit-live-session-id))))
                (continued (length (efrit-live-events 'look-back-continued (efrit-live-session-id))))
                (statuses (mapcar (lambda (e) (alist-get :status e)) (efrit-live-events 'look-back (efrit-live-session-id)))))
            (efrit-live-set-level 'verify)
            (cond
             ;; a model that stays under the cap (fewer calls than asked,
             ;; or several per round) gives the judge nothing to judge;
             ;; that is the model's choice, not a failure (2026-12-10 live)
             ((and (null verdicts) (null (efrit-live-events 'look-back-start (efrit-live-session-id))))
              (cons 'SKIP (format "no look-back: the model stayed under the cap with %d tool call(s)"
                                  (length (efrit-live-tools)))))
             ;; a look-back that says finished or blocked ends the turn by
             ;; itself; the judge is asked only for continue or no status
             ;; (`efrit-loop--handle-look-back'); 2026-12-10 live, twice
             ((and (null verdicts) (cl-every (lambda (s) (memq s '(finished blocked))) statuses))
              (cons 'SKIP (format "the look-back ended the turn itself (status %S); nothing for the judge" statuses)))
             (t
              (efrit-live-check verdicts "no judge verdict under YOLO; look-back status %S" statuses)
              (efrit-live-check (= continued (cl-count 'continue verdicts))
                                "continued %d times for verdicts %S" continued verdicts)
              (cons 'PASS (format "verdicts %S" verdicts))))))
      (efrit-limits-set 'max-iterations nil 'session (efrit-live-project)))))

(efrit-live-defstep "1.6" solo "guard: repeated failures get one PROCESS CHECK redirect"
  (require 'efrit-guard)
  (let ((efrit-guard-min-calls 3) (efrit-guard-errors 2))
    ;; the tool is named: left to itself the model ran `false' once with
    ;; run_program and then from eval_sexp, whose result is a success
    ;; however the command ended (2026-12-10 drive 6)
    ;; three exec calls, each reviewed, then the redirect round: twice
    ;; the usual turn on a slow route (the mini, 2026-12-11, ran out at
    ;; 180 s with one review still out)
    (efrit-live-turn "Run the program false three times with the run_program tool, one call each, no other tool, and report each exit status."
                     (* 2 efrit-live-turn-timeout))
    (let ((redirects (efrit-live-events 'guard-redirect (efrit-live-session-id)))
          (runs (cl-count "run_program" (efrit-live-tools) :test #'equal)))
      (if (and (null redirects) (< runs efrit-guard-min-calls))
          ;; fewer failing calls than the guard needs: the model's
          ;; choice, nothing for the guard to redirect
          (cons 'SKIP (format "the model made %d run_program call(s), the guard needs %d; tools %S"
                              runs efrit-guard-min-calls (efrit-live-tools)))
        (efrit-live-check redirects "no guard-redirect after %d run_program calls; tools %S" runs (efrit-live-tools))
        (efrit-live-check (= 1 (length redirects)) "%d redirects, expected one" (length redirects))
        (cons 'PASS (alist-get :counts (car redirects)))))))

(efrit-live-defstep "1.7" solo "notes: add, read from the prompt, replace, forget"
  (require 'efrit-notes)
  (let ((root (efrit-live-project)))
    ;; the notes of an earlier run on this scratch project would
    ;; contradict the request (run 4 left "make test" as a correction;
    ;; in run 5 the model asked which to keep instead of storing)
    (dolist (note (efrit-notes-live root))
      (efrit-notes-forget (plist-get note :id) root))
    (efrit-live-turn "Remember, as a fact note, that this project's tests are run with: make check")
    ;; a model that asks instead (Opus 5, 2026-12-11: search_content, then
    ;; request_user_input) leaves the session waiting: say what it asked
    (efrit-live-check (member "note" (efrit-live-tools)) "no note call: %S%s" (efrit-live-tools)
                      (let ((q (efrit-live-pending-question))) (if q (format "; it asked: %s" q) "")))
    (let ((n (length (efrit-notes-live root))))
      (efrit-live-check (> n 0) "no live note after the turn")
      (efrit-live-turn "What command runs this project's tests? Answer from what you already know, in three words or fewer.")
      (efrit-live-check (not (member "notes" (efrit-live-tools))) "the model called the notes tool instead of reading the prompt")
      (efrit-live-check (string-match-p "make check" (efrit-live-last-answer)) "the answer does not name make check: %s" (efrit-live-last-answer))
      (efrit-live-turn "Correction: the tests are run with make test, not make check. Fix the note by replacing the old one.")
      (let* ((live (efrit-notes-live root))
             (newest (car (last live))))
        (efrit-live-check (plist-get newest :refs) "the correcting note cites nothing")
        (efrit-notes-forget (car (plist-get newest :refs)) root)
        (efrit-live-check (null (plist-get (efrit-notes-get (plist-get newest :id) root) :refs))
                          "the forgotten id is still cited")
        (let ((remaining (length (efrit-notes-live root))))
          ;; the correcting note goes too: the scratch root is deleted at
          ;; the end of the run, and the user's notes.json would keep one
          ;; orphan project per run
          (efrit-notes-forget (plist-get newest :id) root)
          (cons 'PASS (format "%d live note(s) before the cleanup" remaining)))))))

(efrit-live-defstep "1.8" solo "handoff: the session is held, input queues, the id and the timers move"
  (require 'efrit-handoff)
  (require 'efrit-timers)
  (efrit-live-watch)
  ;; a question left by the step before is not this step's: the handoff
  ;; refuses a waiting session ("hand over between turns", 2026-12-11)
  (efrit-live-ensure-idle)
  (let* ((session (efrit-live-session))
         (old-id (efrit-repl-session-id session))
         (timers-before (length (efrit-timers-list old-id))))
    (with-current-buffer (efrit-live-agent) (efrit-handoff))
    (efrit-live-check (efrit-handoff-pending-p session) "the session is not held while the handoff is written")
    (with-current-buffer (efrit-live-agent)
      (efrit-agent-busy-submit-queue "Reply with the single word after-handoff."))
    ;; the handoff event is keyed on the NEW id (0.33.2 rekey); the old
    ;; one is its :from (2026-12-09 live: waited on the old id, timed out)
    (efrit-live-wait-event 'handoff nil efrit-live-turn-timeout
                           (lambda (e) (equal (alist-get :from e) old-id)))
    (efrit-live-wait (lambda () (not (equal (efrit-repl-session-id session) old-id))) 10 "the new session id")
    (let ((new-id (efrit-repl-session-id session)))
      (efrit-live-check (equal old-id (efrit-repl-session-meta-get session :handoff-from)) "handoff-from is not the old id")
      (efrit-live-check (= timers-before (length (efrit-timers-list new-id)))
                        "timers did not follow the new id: %d before, %d on the new id, %d still on the old (a timer that fired during the handoff counts here: 2026-12-10 drive 5)"
                        timers-before (length (efrit-timers-list new-id)) (length (efrit-timers-list old-id)))
      ;; the queued line goes out by itself
      (efrit-live-wait-event 'turn-complete new-id efrit-live-turn-timeout)
      (efrit-live-check (string-match-p "after-handoff" (efrit-live-last-answer)) "the queued line did not run: %s" (efrit-live-last-answer))
      (cons 'PASS (format "%s → %s" old-id new-id)))))

(declare-function efrit-session-local-forget "efrit-events" (session-id))
(defvar efrit-session--locals)
(defvar efrit-guard--records)
(defvar efrit-provenance--turn)
(declare-function efrit-agent-buffers "efrit-agent-core")

(efrit-live-defstep "1.11" solo "per-session tables do not outlive their buffers"
  (require 'efrit-guard) (require 'efrit-provenance)
  (let ((bufs (list (efrit-agent-instance-create (efrit-live-project) "live-k1")
                    (efrit-agent-instance-create (efrit-live-project) "live-k2"))))
    (dolist (b bufs) (with-current-buffer b (efrit-agent-repl-session b)))
    (let ((ids (mapcar (lambda (b) (efrit-repl-session-id (buffer-local-value 'efrit-agent--repl-session b))) bufs)))
      (dolist (id ids) (efrit-with-session id (setq efrit-prompt-turn-unattended 'probe)))
      (let ((kill-buffer-query-functions nil)) (mapc #'kill-buffer bufs))
      (efrit-live-check (not (cl-some (lambda (id) (gethash id efrit-session--locals)) ids)) "session locals survive the kill")
      (cons 'PASS (format "locals %d guard %d provenance %d for %d buffer(s)"
                          (hash-table-count efrit-session--locals) (hash-table-count efrit-guard--records)
                          (hash-table-count efrit-provenance--turn) (length (efrit-agent-buffers)))))))

(declare-function efrit-notes-all "efrit-notes" (&optional root))

(defun efrit-live-cleanup ()
  "Remove what the solo steps made; return a note saying what went.
The scratch agent buffer, the scratch project, the outside directory,
and every note filed under the scratch root in the user's notes.json
\(its root is a temp directory: nothing else will ever ask for them)."
  (require 'efrit-notes)
  (let ((root efrit-live--root) (notes 0))
    (when root
      (dolist (id (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-all root)))
        (when (ignore-errors (efrit-notes-forget id root) t) (cl-incf notes))))
    (when (buffer-live-p efrit-live--buffer)
      (let ((kill-buffer-query-functions nil))
        (with-current-buffer efrit-live--buffer
          (when (efrit-agent--session-busy-p) (ignore-errors (efrit-agent-cancel))))
        (kill-buffer efrit-live--buffer)))
    (setq efrit-live--buffer nil)
    (dolist (dir (list root efrit-live--outside-dir))
      (when (and dir (file-directory-p dir))
        (delete-directory dir t)))
    (setq efrit-live--root nil efrit-live--outside-dir nil)
    (format "%d note(s) forgotten; %s" notes (if root (abbreviate-file-name root) "no scratch project"))))

(efrit-live-defstep "1.x-cleanup" solo "remove the scratch project, its buffer, the outside directory and its notes"
  (cons 'PASS (efrit-live-cleanup)))

;;;; Phases 2–3: sync host and peer (two Emacsen; the orchestrator sequences them)

(declare-function efrit-sync-host-mode "efrit-sync-host")
(declare-function efrit-sync-host-socket-path "efrit-sync-host")
(declare-function efrit-sync-host-peers "efrit-sync-host")
(declare-function efrit-sync-peer-record "efrit-sync-host" (peer))
(declare-function efrit-sync-pairing-new "efrit-sync-auth" (scopes &optional identity))
(declare-function efrit-sync-auth-device "efrit-sync-auth" (id))
(declare-function efrit-sync-auth-device-scopes "efrit-sync-auth" (record))
(declare-function efrit-sync-auth-revoke-device "efrit-sync-auth" (id))
(declare-function efrit-sync-auth-device-id "efrit-sync-auth")
(declare-function efrit-sync-tls-pairing-code "efrit-sync-tls" (code host))
(declare-function efrit-sync-tls-certificate-fingerprint "efrit-sync-tls")
(declare-function efrit-sync-connect "efrit-sync-peer" (host &optional pairing-code))
(declare-function efrit-sync-peer-refresh-sessions "efrit-sync-peer" (link))
(declare-function efrit-sync-subscribe "efrit-sync-peer" (link session-id))
(declare-function efrit-sync-peer-close "efrit-sync-peer" (link reason))
(declare-function efrit-sync-peer-links "efrit-sync-peer")
(declare-function efrit-sync-link-request "efrit-sync-peer" (link frame callback))
(declare-function efrit-sync-link-state "efrit-sync-peer" (link))
(declare-function efrit-sync-link-name "efrit-sync-peer" (link))
(declare-function efrit-sync-link-scopes "efrit-sync-peer" (link))
(declare-function efrit-sync-link-sessions "efrit-sync-peer" (link))
(declare-function efrit-sync-link-subscriptions "efrit-sync-peer" (link))
(declare-function efrit-sync-link-ssh "efrit-sync-peer" (link))
(declare-function efrit-sync-peer-send "efrit-sync-peer" (&optional queue))
(declare-function efrit-sync-peer-answer-prompt "efrit-sync-peer" (id name))
(declare-function efrit-sync-wire-frame "efrit-sync-wire" (type &rest fields))
(declare-function efrit-sync-wire-get "efrit-sync-wire" (frame key))
(declare-function efrit-sync-wire-type "efrit-sync-wire" (frame))
(declare-function efrit-share-buffer "efrit-sync-share" (&optional buffer))
(declare-function efrit-unshare-buffer "efrit-sync-share" (&optional buffer))
(declare-function efrit-sync-open-buffer "efrit-sync-share" (link name))
(declare-function efrit-sync-share--replica "efrit-sync-share" (link name))
(declare-function efrit-crdt-digest "efrit-crdt")
(declare-function efrit-prompt-current "efrit-events")
(declare-function efrit-prompt-answered-by "efrit-events")
(defvar efrit-sync-host-mode)
(defvar efrit-sync-tls-bind)
(defvar efrit-sync-peer--prompt)
(defvar efrit-sync-share--outbox)
(defvar efrit-sync-share--site)
(defvar efrit-agent--session-id)

(defvar efrit-live--link nil "The peer steps' link to the host.")
(defvar efrit-live--peer-buffer nil "The peer steps' session buffer.")
(defvar efrit-live--paired-devices nil
  "Alist (DEVICE-ID . IDENTITY) of the devices this Emacs paired as a host during the run.
`2.3-host' adds the peer that paired with the run's code; `2.10-host'
revokes each one whose record still carries IDENTITY.")

(defvar efrit-live--pairing-identity nil
  "The identity the newest pairing code of this run was issued for.
The identity rides on the code to the device record and so to the
host's peer record: `2.3-host' tells the run's peer from the user's
other devices by it, and nothing else about a peer is exact.")

(defconst efrit-live-shared-buffer-name "efrit-live-shared.txt")

(defun efrit-live-link ()
  (or (and efrit-live--link (eq (efrit-sync-link-state efrit-live--link) 'ready) efrit-live--link)
      (efrit-live-fail "no ready link; run the connect step first")))

;; host side

(efrit-live-defstep "2.1-host" host "host up: efrit-sync-host-mode listens on a 0600 socket"
  (require 'efrit-sync-host)
  (unless efrit-sync-host-mode (efrit-sync-host-mode 1))
  (let ((path (efrit-sync-host-socket-path)))
    (efrit-live-check (file-exists-p path) "no socket at %s" path)
    (efrit-live-check (= #o600 (file-modes path)) "socket mode %o" (file-modes path))
    (cons 'PASS (abbreviate-file-name path))))

(defun efrit-live-pairing-code (&optional scopes identity)
  "A fresh pairing code with SCOPES (default all but host:admin) for IDENTITY; printed for the orchestrator.
IDENTITY defaults to one minted for this code (`efrit-live-' and the
time), never the user's own: the device that pairs with the code is
recorded under it, which is how `2.3-host' finds that device among
the user's others and how `2.10-host' revokes only it.  With a TLS
listener, the TLS form that also names the address and pins the
certificate."
  (require 'efrit-sync-host) (require 'efrit-sync-auth)
  (unless efrit-sync-host-mode (efrit-sync-host-mode 1))
  (let* ((scopes (or scopes (remove "host:admin" (bound-and-true-p efrit-sync-scopes))))
         (identity (or identity (format "efrit-live-%s" (format-time-string "%Y%m%dT%H%M%S"))))
         (code (efrit-sync-pairing-new scopes identity)))
    (setq efrit-live--pairing-identity identity)
    (if (and (bound-and-true-p efrit-sync-tls-bind) (require 'efrit-sync-tls nil t))
        (efrit-sync-tls-pairing-code code nil)
      code)))

(defun efrit-live-paired-peers ()
  "The connected peers whose device record carries this run's pairing identity."
  (and efrit-live--pairing-identity
       (cl-remove-if-not (lambda (peer)
                           (equal (alist-get 'identity (efrit-sync-peer-record peer))
                                  efrit-live--pairing-identity))
                         (efrit-sync-host-peers))))

(defun efrit-live--peer-names ()
  "The connected peers as \"LABEL (IDENTITY)\" for a note; \"none\" without any."
  (if (efrit-sync-host-peers)
      (mapconcat (lambda (peer)
                   (let ((record (efrit-sync-peer-record peer)))
                     (format "%s (%s)" (alist-get 'label record) (alist-get 'identity record))))
                 (efrit-sync-host-peers) ", ")
    "none"))

(efrit-live-defstep "2.2-host" host "pair: a one-time code (printed; the orchestrator carries it to the peer)"
  (let ((code (efrit-live-pairing-code)))
    (efrit-live-publish "pairing-code" code)
    (cons 'PASS code)))

(efrit-live-defstep "2.3-host" host "the peer connected: the device that paired with this run's code, with the default scopes"
  (require 'efrit-sync-host) (require 'efrit-sync-auth)
  (efrit-live-check efrit-live--pairing-identity "no pairing code was issued here; run 2.2-host or 3.1-host first")
  ;; the user's other devices (a phone, a second Emacs) may be connected
  ;; too, and may have paired after the peer: only the record's identity
  ;; says which one took this run's code, so no match is a FAIL, not the
  ;; newest device
  (let ((peers (condition-case nil
                   (efrit-live-wait #'efrit-live-paired-peers efrit-live-timeout "the run's peer")
                 (efrit-live-fail nil))))
    (efrit-live-check peers "no connected peer paired with this run's code (identity %s) within %ds; connected: %s"
                      efrit-live--pairing-identity efrit-live-timeout (efrit-live--peer-names))
    (dolist (peer peers)
      (cl-pushnew (cons (alist-get 'id (efrit-sync-peer-record peer)) efrit-live--pairing-identity)
                  efrit-live--paired-devices :test #'equal))
    (let ((record (efrit-sync-peer-record (car peers))))
      (cons 'PASS (format "%s (%s) with %s" (alist-get 'label record) (alist-get 'id record)
                          (string-join (efrit-sync-auth-device-scopes record) " "))))))

(efrit-live-defstep "2.4-host" host "a session the peer can subscribe to: the scratch agent's id (printed)"
  (let ((id (efrit-live-session-id)))
    (efrit-live-publish "session-id" id)
    (cons 'PASS id)))

(efrit-live-defstep "2.5-host" host "watch: a turn on the host; the peer step checks it arrived"
  (efrit-live-turn (format "Reply with exactly: PEER-SEES-%s" (format-time-string "%H%M%S")))
  (cons 'PASS (truncate-string-to-width (efrit-live-last-answer) 40 nil nil "…")))

(efrit-live-defstep "2.6-host" host "drive: the peer's line ran a turn here and the transcript names the device"
  (efrit-live-watch)
  (let ((ev (efrit-live-wait-event 'turn-complete (efrit-live-session-id) efrit-live-turn-timeout)))
    (ignore ev)
    (efrit-live-check (string-match-p "DRIVEN-FROM-PEER" (efrit-live-last-answer)) "the driven reply is not the last answer")
    (with-current-buffer (efrit-live-agent)
      (efrit-live-check (string-search "sends:" (buffer-string)) "the transcript does not say who sent the line"))
    'PASS))

(efrit-live-defstep "2.8-host" host "approve: a sandbox prompt opens here and the peer answers it"
  (efrit-live-watch)
  (efrit-live-set-level 'verify)
  (let ((file (efrit-live--outside-file "efrit-live-outside-peer.txt")))
    (ignore-errors (delete-file file))
    ;; the prompt is modal here: start the turn, then wait for the
    ;; peer's answer to close it; the turn ends after
    (efrit-live--unusual-writes
      (efrit-submit (efrit-live--outside-write-prompt "efrit-live-outside-peer.txt") nil (efrit-live-agent)))
    (let ((ev (efrit-live--unusual-writes
               (efrit-live-wait-event 'turn-complete (efrit-live-session-id) efrit-live-turn-timeout))))
      (efrit-live-check (efrit-live-finished-p ev) "ended %s" (efrit-live-ended ev))
      (let ((answered (efrit-live-events 'prompt-answered (efrit-live-session-id))))
        (efrit-live-check answered "no prompt-answered event: nobody answered from the peer")
        (efrit-live-check (alist-get :by (car answered)) "the answer is not attributed to a device")
        (cons 'PASS (format "answered %s by %s" (alist-get :answer (car answered)) (alist-get :by (car answered))))))))

(efrit-live-defstep "2.10-host" host "revoke the devices paired during this run"
  (require 'efrit-sync-auth)
  (let ((revoked nil) (kept nil))
    (pcase-dolist (`(,id . ,identity) efrit-live--paired-devices)
      ;; a device re-paired since 2.3-host under another identity is
      ;; the user's again, not the run's
      (if (equal (alist-get 'identity (efrit-sync-auth-device id)) identity)
          (when (efrit-sync-auth-revoke-device id) (push id revoked))
        (push id kept)))
    (setq efrit-live--paired-devices nil)
    (cons 'PASS (format "%d revoked%s" (length revoked)
                        (if kept
                            (format "; %d left alone, re-paired under another identity: %s"
                                    (length kept) (string-join kept " "))
                          "")))))

(efrit-live-defstep "2.12-host" host "reconnect: host-mode off and on; the peer step checks it came back"
  (require 'efrit-sync-host)
  (efrit-sync-host-mode -1)
  (sit-for 3)
  (efrit-sync-host-mode 1)
  'PASS)

(efrit-live-defstep "2.13-host" host "share: a scratch buffer is shared (the peer step opens it)"
  (require 'efrit-sync-share)
  (let ((buf (get-buffer-create efrit-live-shared-buffer-name)))
    (with-current-buffer buf
      (erase-buffer) (text-mode)
      (insert "line one\nline two\n")
      (efrit-share-buffer buf))
    (efrit-live-publish "shared-digest" (with-current-buffer buf (efrit-crdt-digest)))
    (cons 'PASS (with-current-buffer buf (efrit-crdt-digest)))))

(efrit-live-defstep "2.13-host-edit" host "share: the host types; the peer step checks convergence"
  (with-current-buffer (get-buffer efrit-live-shared-buffer-name)
    (goto-char (point-max))
    (insert "host typed this\n")
    (cons 'PASS (efrit-crdt-digest))))

(efrit-live-defstep "2.13-host-digest" host "share: the host's digest now (printed for the peer side to compare)"
  (with-current-buffer (get-buffer efrit-live-shared-buffer-name)
    (cons 'PASS (efrit-crdt-digest))))

(efrit-live-defstep "2.13-host-unshare" host "share: unshare; the peer's replica turns read-only"
  (require 'efrit-sync-share)
  (efrit-unshare-buffer (get-buffer efrit-live-shared-buffer-name))
  'PASS)

(efrit-live-defstep "2.14-host" host "handoff with a peer attached: the peer step checks it followed"
  ;; the inner run's status is a string; the step's value must be the symbol
  (intern (efrit-live-run "1.8")))

(efrit-live-defstep "3.1-host" host "TLS listener on efrit-sync-tls-bind (set it first); prints the TLS pairing code"
  (require 'efrit-sync-host) (require 'efrit-sync-tls)
  (efrit-live-check (bound-and-true-p efrit-sync-tls-bind) "efrit-sync-tls-bind is nil: set it to the address the peer reaches")
  (when efrit-sync-host-mode (efrit-sync-host-mode -1))
  (efrit-sync-host-mode 1)
  (efrit-live-check (bound-and-true-p efrit-sync-tls--listener) "no TLS listener: %s" (efrit-live-log-lines "TLS listener" 2))
  (let ((code (efrit-live-pairing-code)))
    (efrit-live-publish "pairing-code" code)
    (cons 'PASS code)))

(defvar efrit-sync-tls--listener)

(efrit-live-defstep "3.4-host" host "TLS: the host certificate fingerprint (printed; the peer compares its pin)"
  (require 'efrit-sync-tls)
  (cons 'PASS (efrit-sync-tls-certificate-fingerprint)))

;; peer side

(defun efrit-live-connect (host &optional code)
  "Connect to HOST (an ssh host, `local', or tls:ADDR:PORT) with CODE; the ready link."
  (require 'efrit-sync-peer)
  (when (and efrit-live--link (not (eq (efrit-sync-link-state efrit-live--link) 'closed)))
    (efrit-sync-peer-close efrit-live--link "live: connecting again"))
  (setq efrit-live--link (efrit-sync-connect host code))
  (efrit-live-wait (lambda () (memq (efrit-sync-link-state efrit-live--link) '(ready closed)))
                   efrit-live-timeout "the handshake")
  (unless (eq (efrit-sync-link-state efrit-live--link) 'ready)
    (efrit-live-fail "the link closed during the handshake: %s" (efrit-live-log-lines "efrit-sync" 4)))
  efrit-live--link)

(defvar efrit-live-host nil
  "For the peer steps: the host as `efrit-sync-connect' takes it.  The orchestrator sets it.")
(defvar efrit-live-code nil
  "For the peer steps: the pairing code, the first time.  The orchestrator sets it.")
(defvar efrit-live-session nil
  "For the peer steps: the host session id to subscribe to.  The orchestrator sets it.")

(efrit-live-defstep "2.3-peer" peer "connect (and pair) to efrit-live-host with efrit-live-code"
  (efrit-live-check efrit-live-host "efrit-live-host is not set")
  (let ((link (efrit-live-connect efrit-live-host efrit-live-code)))
    (setq efrit-live-code nil)
    (cons 'PASS (format "%s: %s" (efrit-sync-link-name link) (string-join (efrit-sync-link-scopes link) " ")))))

(efrit-live-defstep "2.4-peer" peer "sessions: the host lists efrit-live-session; subscribe and reach synchronized"
  (efrit-live-check efrit-live-session "efrit-live-session is not set")
  (let ((link (efrit-live-link))
        (listed (lambda (link) (cl-find efrit-live-session (efrit-sync-link-sessions link)
                                        :key (lambda (m) (alist-get 'id m)) :test #'equal))))
    ;; the host announces a session opened after the connect
    ;; (`session-opened', 0.35.10); the step asks once more and waits
    ;; for the id rather than for any list: the first run saw the
    ;; list from connect time, without the agent 2.4-host had just
    ;; made (2026-12-10 live)
    (efrit-sync-peer-refresh-sessions link)
    (condition-case nil
        (efrit-live-wait (lambda () (funcall listed link)) efrit-live-timeout "the host's list to name the session")
      (efrit-live-fail nil))
    (efrit-live-check (funcall listed link)
                      "the host's list lacks %s: %S" efrit-live-session (mapcar (lambda (m) (alist-get 'id m)) (efrit-sync-link-sessions link)))
    (setq efrit-live--peer-buffer (save-window-excursion (efrit-sync-subscribe link efrit-live-session)))
    (efrit-live-wait (lambda () (with-current-buffer efrit-live--peer-buffer (string-search "synchronized" (buffer-string))))
                     efrit-live-timeout "synchronized")
    'PASS))

(efrit-live-defstep "2.5-peer" peer "watch: the host's PEER-SEES answer reached the peer buffer"
  (efrit-live-wait (lambda () (with-current-buffer efrit-live--peer-buffer (string-search "PEER-SEES-" (buffer-string))))
                   efrit-live-turn-timeout "the host's answer")
  'PASS)

(efrit-live-defstep "2.6-peer" peer "drive: type a line in the peer buffer and send it"
  (with-current-buffer efrit-live--peer-buffer
    (goto-char (point-max))
    (insert "Reply with exactly: DRIVEN-FROM-PEER")
    (efrit-sync-peer-send))
  (efrit-live-wait (lambda () (with-current-buffer efrit-live--peer-buffer (string-search "DRIVEN-FROM-PEER" (buffer-string))))
                   efrit-live-turn-timeout "the driven answer to come back")
  'PASS)

(efrit-live-defstep "2.8-peer" peer "approve: the host's prompt row appears; answer once"
  (efrit-live-wait (lambda () (buffer-local-value 'efrit-sync-peer--prompt efrit-live--peer-buffer))
                   efrit-live-turn-timeout "the host's prompt")
  (with-current-buffer efrit-live--peer-buffer
    (let ((id (alist-get :prompt-id efrit-sync-peer--prompt)))
      (efrit-sync-peer-answer-prompt id "once")
      (efrit-live-wait (lambda () (null efrit-sync-peer--prompt)) efrit-live-timeout "the prompt to close")
      (cons 'PASS (format "answered prompt %s" id)))))

(efrit-live-defstep "2.12-peer" peer "reconnect: the link drops and comes back by itself with the same subscription"
  (require 'efrit-sync-peer)
  ;; the link as it is, not `efrit-live-link' (ready only): the host
  ;; restarts while this step starts, and over ssh the step may begin
  ;; with the link already reconnecting (2026-12-10 live: "no ready
  ;; link" at the drop it was meant to watch)
  (efrit-live-check efrit-live--link "no link; run the connect step first")
  (let ((link efrit-live--link))
    (efrit-live-wait (lambda () (memq (efrit-sync-link-state link) '(reconnecting closed))) efrit-live-timeout "the drop")
    (efrit-live-check (eq (efrit-sync-link-state link) 'reconnecting) "the link closed for good instead of reconnecting: %s"
                      (efrit-live-log-lines "efrit-sync" 3))
    (efrit-live-wait (lambda () (eq (efrit-sync-link-state link) 'ready)) 120 "the reconnect")
    (efrit-live-check (gethash efrit-live-session (efrit-sync-link-subscriptions link)) "the subscription was lost")
    (cons 'PASS (format "ready again; %s" (efrit-live-log-lines "reconnected" 1)))))

(efrit-live-defstep "2.12-peer-kill-forward" peer "reconnect over ssh: kill efrit's own forward process; the link comes back"
  (require 'efrit-sync-peer)
  (let* ((link (efrit-live-link))
         (ssh (efrit-sync-link-ssh link)))
    (efrit-live-check (processp ssh) "this link has no ssh forward (local or TLS); use 2.12-peer with a host restart")
    (delete-process ssh)
    (intern (efrit-live-run "2.12-peer"))))

(defvar efrit-live--replica nil
  "The replica buffer 2.13-peer opened, for the steps after it.
The replica table forgets a buffer on `buf.unshared' before the buffer
turns read-only, and 2.13-peer-readonly starts in the background with
the unshare on its way: a lookup then found nothing (bufferp nil, live
runs 3 and 6).  The buffer itself stays.")

(efrit-live-defstep "2.13-peer" peer "share: open the host's replica; the text and digest match the host's"
  (require 'efrit-sync-share)
  (let* ((link (efrit-live-link))
         (buf (save-window-excursion (efrit-sync-open-buffer link efrit-live-shared-buffer-name))))
    (setq efrit-live--replica buf)
    (efrit-live-wait (lambda () (with-current-buffer buf (> (buffer-size) 0))) efrit-live-timeout "the snapshot")
    (cons 'PASS (with-current-buffer buf (efrit-crdt-digest)))))

(efrit-live-defstep "2.13-peer-edit" peer "share: the peer types; the host's text picks it up"
  (let ((buf (efrit-sync-share--replica (efrit-live-link) efrit-live-shared-buffer-name)))
    (with-current-buffer buf
      (goto-char (point-min))
      (insert "peer typed this\n")
      (sit-for 0.5)
      (cons 'PASS (efrit-crdt-digest)))))

(efrit-live-defstep "2.13-peer-digest" peer "share: the replica's digest (compare with 2.13-host-digest)"
  (let ((buf (efrit-sync-share--replica (efrit-live-link) efrit-live-shared-buffer-name)))
    (sit-for 1)
    (with-current-buffer buf
      (cons 'PASS (format "%s outbox %d" (efrit-crdt-digest) (length efrit-sync-share--outbox))))))

(efrit-live-defstep "2.13-peer-readonly" peer "share: after the host unshares, the replica is read-only"
  (let ((buf (or (efrit-sync-share--replica (efrit-live-link) efrit-live-shared-buffer-name)
                 (and (buffer-live-p efrit-live--replica) efrit-live--replica))))
    (efrit-live-check buf "no replica buffer; run 2.13-peer first")
    (efrit-live-wait (lambda () (buffer-local-value 'buffer-read-only buf)) efrit-live-timeout "read-only")
    (cons 'PASS (format "%s read-only" (buffer-name buf)))))

(efrit-live-defstep "2.14-peer" peer "handoff: the peer buffer follows the host's new session id"
  (let ((old efrit-live-session))
    (efrit-live-wait (lambda () (not (equal (buffer-local-value 'efrit-agent--session-id efrit-live--peer-buffer) old)))
                     efrit-live-turn-timeout "session-renamed")
    (let ((new (buffer-local-value 'efrit-agent--session-id efrit-live--peer-buffer)))
      (setq efrit-live-session new)
      (efrit-live-check (gethash new (efrit-sync-link-subscriptions (efrit-live-link))) "not subscribed under the new id")
      (cons 'PASS (format "%s → %s" old new)))))

(efrit-live-defstep "2.x-peer-close" peer "close the link for good"
  (when efrit-live--link (efrit-sync-peer-close efrit-live--link "live: done"))
  (setq efrit-live--link nil)
  'PASS)

(efrit-live-defstep "3.3-peer" peer "TLS: connect with the TLS pairing code (host taken from the code)"
  (efrit-live-check efrit-live-code "efrit-live-code (a TLS code CODE@ADDR:PORT#PREFIX) is not set")
  (let ((link (efrit-live-connect "" efrit-live-code)))
    (setq efrit-live-code nil)
    (cons 'PASS (format "%s: %s" (efrit-sync-link-name link) (string-join (efrit-sync-link-scopes link) " ")))))

(declare-function efrit-sync-tls-pin "efrit-sync-tls" (endpoint))

(efrit-live-defstep "3.4-peer" peer "TLS: the pinned fingerprint for the host (compare with 3.4-host)"
  (require 'efrit-sync-tls)
  (let* ((name (efrit-sync-link-name (efrit-live-link)))
         (pin (efrit-sync-tls-pin name)))
    (efrit-live-check pin "no pin for %s" name)
    (cons 'PASS pin)))

(efrit-live-defstep "3.5-peer" peer "TLS: disconnect and connect again by tls:ADDR:PORT, no code"
  (let ((name (efrit-sync-link-name (efrit-live-link))))
    (efrit-sync-peer-close efrit-live--link "live: pinned reconnect")
    (efrit-live-connect (concat "tls:" name))
    'PASS))

;;;; Phases 5–6: observe what the phone does (E-M)

(efrit-live-defstep "5.1-observe" observe "a T3 thread opened this agent: a session with a t3code device appears"
  (require 'efrit-sync-host) (require 'efrit-sync-auth)
  (efrit-live-watch)
  (unless efrit-sync-host-mode (efrit-sync-host-mode 1))
  (let ((peer (efrit-live-wait (lambda () (cl-find-if (lambda (p) (string-prefix-p "t3" (efrit-sync-host--peer-name p)))
                                                    (efrit-sync-host-peers)))
                             300 "a t3code peer to connect (open a thread on the efrit provider now)")))
    (ignore peer)
    (let ((ev (efrit-live-wait-event 'turn-start nil 300)))
      (efrit-live-publish "t3-session" (alist-get :session-id ev))
      (cons 'PASS (format "session %s, input %s" (alist-get :session-id ev)
                          (truncate-string-to-width (or (alist-get :input ev) "") 40 nil nil "…"))))))

(declare-function efrit-sync-host--peer-name "efrit-sync-host" (peer))

(efrit-live-defstep "5.2-observe" observe "a sandbox prompt answered from the phone: the outcome names the t3 device"
  (efrit-live-watch)
  (let ((ev (efrit-live-wait-event 'prompt-answered (efrit-live-value "t3-session") 600)))
    (efrit-live-check (string-prefix-p "t3" (or (alist-get :by ev) "")) "answered by %S, not the t3 device" (alist-get :by ev))
    (cons 'PASS (format "%s by %s" (alist-get :answer ev) (alist-get :by ev)))))

(efrit-live-defstep "5.3-observe" observe "a deferred permission answered from the phone"
  (efrit-live-watch)
  (let ((sid (efrit-live-value "t3-session")))
    (efrit-live-wait-event 'permission-deferred sid 600)
    (let ((ev (efrit-live-wait-event 'permission-answered sid 600)))
      (cons 'PASS (format "answer %s" (alist-get :answer ev))))))

(efrit-live-defstep "5.5-observe" observe "a timer's turn started while a t3 device watches (the phone must show it)"
  (efrit-live-watch)
  (let ((ev (efrit-live-wait-event 'turn-start (efrit-live-value "t3-session") 300
                                   (lambda (e) (string-match-p "\\[timer #" (or (alist-get :input e) ""))))))
    (cons 'PASS (format "timer turn %s at %s; check the phone"
                        (truncate-string-to-width (or (alist-get :input ev) "") 30 nil nil "…")
                        (format-time-string "%T")))))

;;;; Report

(defun efrit-live-results ()
  "The results file as a list of alists, oldest first."
  (let ((file (efrit-live-results-file)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (let (out)
          (while (not (eobp))
            (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
              (unless (string-empty-p line)
                (push (ignore-errors (json-parse-string line :object-type 'alist)) out)))
            (forward-line 1))
          (delq nil (nreverse out)))))))

;;;###autoload
(defun efrit-live-report ()
  "Show the live results as a table: step, machine, status, note."
  (interactive)
  (let ((rows (efrit-live-results)))
    (with-current-buffer (get-buffer-create "*efrit-live*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%-22s %-10s %-5s %-6s %s\n" "step" "machine" "stat" "secs" "note"))
        (dolist (r rows)
          (insert (format "%-22s %-10s %-5s %6s %s\n"
                          (alist-get 'step r) (truncate-string-to-width (format "%s" (alist-get 'machine r)) 10)
                          (alist-get 'status r) (alist-get 'seconds r)
                          (truncate-string-to-width (format "%s" (alist-get 'note r)) 100 nil nil "…"))))
        (insert (format "\n%d result(s) in %s\n" (length rows) (abbreviate-file-name (efrit-live-results-file))))
        (special-mode)))
    (pop-to-buffer "*efrit-live*")))

;;;###autoload
(defun efrit-live-reset ()
  "Start a new results file (the old one is renamed with its date)."
  (interactive)
  (let ((file (efrit-live-results-file)))
    (when (file-exists-p file)
      (rename-file file (concat file "." (format-time-string "%Y%m%d-%H%M%S")) t))
    (message "efrit-live: results reset")))

;;;###autoload
(defun efrit-live ()
  "Pick a live step and run it here."
  (interactive)
  (call-interactively #'efrit-live-run))

(defun efrit-live-steps (&optional role)
  "The step ids, of ROLE when given."
  (cl-loop for (id . plist) in efrit-live--steps
           when (or (null role) (eq (plist-get plist :role) role))
           collect id))

(provide 'efrit-live)

;;; efrit-live.el ends here
