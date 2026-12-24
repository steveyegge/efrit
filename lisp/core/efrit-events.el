;;; efrit-events.el --- Publish/subscribe bus for session events -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; One public hook instead of advice.  `efrit-agent-integration.el'
;; wires the agent buffer to the loop with nine `advice-add's on
;; progress and session functions, the REPL adapter passes no
;; `event-fn' at all, and `efrit-event.el' (singular) is only a
;; formatter for the progress buffer.  Anyone wanting a desktop
;; notification when a turn finishes, or a mode-line token count, has
;; nowhere to hook in.
;;
;; This module is deliberately tiny (after agent-shell's
;; `agent-shell-subscribe-to'):
;;
;;   (efrit-subscribe 'turn-complete
;;                    (lambda (ev) (notify (alist-get :session-id ev))))
;;   (efrit-publish 'turn-complete `((:session-id . ,id) (:stop-reason . ,r)))
;;
;; Every subscriber runs inside `condition-case': a broken subscriber
;; is logged and cannot take the loop down.  Subscribing to `t' gets
;; every event.
;;
;; Event vocabulary (all carry :session-id and :time):
;;
;;   turn-start        :input
;;   sandbox-reviewer-grant :cap :target :confidence   (the reviewer vouched; no prompt)
;;   reconnect-failure :attempt :error     (a request failed in transit; a retry is scheduled)
;;   reconnect-retry   :attempt            (the endpoint answers; the same request goes again)
;;   api-request       :iteration
;;   api-response      :usage (hash: input_tokens output_tokens
;;                             cache_read_input_tokens
;;                             cache_creation_input_tokens) :stop-reason
;;   tool-start        :tool :input
;;   tool-result       :tool :result :success :elapsed
;;   permission        :tool :decision
;;   steer             :text -- the user spoke to a running turn; the
;;                     REPL loop stores the text and delivers it with
;;                     the next tool results (`efrit-repl-loop--steer')
;;   steered           :text -- the text was delivered to the model
;;   steer-queued      :text -- no tool round was left; the text starts the next turn
;;   prompt-open       :label :session-id -- a modal prompt is about to wait for the user
;;   prompt-closed     :label :session-id -- that prompt is answered or abandoned
;;   attention-changed :buffer -- an agent buffer's unread/waiting mark changed
;;   prompt-answered-unattended :label :answer :why -- unattended mode answered it
;;   queued            :text :count -- an input waits for the turn to end
;;   turn-complete     :stop-reason :completion-message
;;   idle              :idle-event (the event that started the idle
;;                     timer, e.g. turn-complete) -- fires after
;;                     `efrit-idle-delay' seconds with no new activity,
;;                     the hook for "ping me when it's done and I've
;;                     wandered off".

;;; Code:

(require 'cl-lib)
(require 'efrit-log)

(defgroup efrit-events nil
  "Session event bus."
  :group 'efrit
  :prefix "efrit-events-")

(defcustom efrit-idle-delay 30
  "Seconds after `turn-complete' with no activity before `idle' is published.
nil disables the idle event."
  :type '(choice (const nil) number)
  :group 'efrit-events)

(defvar efrit-events--subscribers nil
  "Alist of (EVENT-TYPE . (FN ...)).  EVENT-TYPE `t' means all events.")

(defvar efrit-current-session-id nil
  "The session on whose behalf the current code runs, or nil.
The loops bind it around tool dispatch and API callbacks
\(`efrit-with-session').  `efrit-publish' stamps it on an event that
carries no :session-id of its own (sandbox and limits notes, todo
changes), so subscribers can route to the right agent buffer when
several sessions run.")

(defvar efrit-session-local-variables nil
  "Variables that hold per-turn state and must be kept per session.
Each entry is (SYMBOL . INITIAL-VALUE).  `efrit-with-session' sets
every one of them from the session's store on entry (INITIAL-VALUE
for a new session) and saves them back on exit, so the code that uses
them with plain `setq' stays as it is while two sessions no longer
share counters or standing answers.  Modules register theirs with
`efrit-session-local'.")

(defvar efrit-session--locals (make-hash-table :test 'equal)
  "Session id -> alist (SYMBOL . VALUE) of its session-local variables.")

(defun efrit-session-local (&rest symbols)
  "Declare SYMBOLS session-local (see `efrit-session-local-variables').
Their value at this call (normally the defvar's) is what a new
session starts with."
  (dolist (sym symbols)
    (unless (assq sym efrit-session-local-variables)
      (push (cons sym (and (boundp sym) (symbol-value sym)))
            efrit-session-local-variables))))

(defun efrit-session-local-forget (session-id)
  "Drop SESSION-ID's stored session-local values."
  (remhash session-id efrit-session--locals))

(defvar efrit-session-forget-functions nil
  "Functions called with a session id when that session is gone for good.
Its agent buffer was killed, or a handoff moved its state to a new
id.  Each module that keeps a table keyed by session id adds its
`forget' function here (`efrit-session-local-forget' is called by
`efrit-session-forget' itself), so the tables do not grow with every
session opened and closed in one Emacs (0.33.2).")

(defun efrit-session-forget (session-id)
  "Drop everything kept in memory for SESSION-ID.
Runs `efrit-session-forget-functions'; one that fails is logged and
the rest still run.  Nothing on disk is touched."
  (when session-id
    (efrit-session-local-forget session-id)
    (dolist (fn efrit-session-forget-functions)
      (condition-case err
          (funcall fn session-id)
        (error (efrit-log 'warn "session %s: %s failed to forget it: %s"
                          session-id fn (error-message-string err)))))))

(defun efrit-session--locals-enter (session-id)
  "Set every session-local variable from SESSION-ID's store.
Returns the values the variables had, to restore on exit."
  (let ((stored (gethash session-id efrit-session--locals))
        (saved nil))
    (pcase-dolist (`(,sym . ,initial) efrit-session-local-variables)
      (when (boundp sym)
        (push (cons sym (symbol-value sym)) saved)
        (let ((cell (assq sym stored)))
          (set sym (if cell (cdr cell) initial)))))
    saved))

(defun efrit-session--locals-exit (session-id saved)
  "Store the session-local variables for SESSION-ID and restore SAVED."
  (let ((stored nil))
    (pcase-dolist (`(,sym . ,_) efrit-session-local-variables)
      (when (boundp sym)
        (push (cons sym (symbol-value sym)) stored)))
    (puthash session-id stored efrit-session--locals))
  (dolist (cell saved) (set (car cell) (cdr cell))))

(defmacro efrit-with-session (session-id &rest body)
  "Run BODY as SESSION-ID's code.
`efrit-current-session-id' is bound to it and the session-local
variables hold its values (`efrit-session-local-variables').
Re-entrant: nested with the same id it does nothing extra; nested
with another id (one session's tools running inside another
session's prompt) it swaps the values in and back out."
  (declare (indent 1))
  (let ((id (make-symbol "id")) (saved (make-symbol "saved")) (swap (make-symbol "swap")))
    `(let* ((,id ,session-id)
            ;; Same id as the enclosing form: the locals are already
            ;; this session's, so nothing is swapped.  Swapping anyway
            ;; restored the outer values on exit and threw away what
            ;; BODY changed: every prompt (nested callback -> dispatch
            ;; -> tool) lost its `efrit-user-waiting-seconds', so a
            ;; 93-minute sandbox prompt counted as working time and
            ;; the turn hit efrit-session-timeout (2026-10-22).
            (,swap (and ,id (not (equal ,id efrit-current-session-id))))
            (efrit-current-session-id ,id)
            (,saved (and ,swap (efrit-session--locals-enter ,id))))
       (unwind-protect
           (progn ,@body)
         (when ,swap (efrit-session--locals-exit ,id ,saved))))))

(defun efrit-subscribe (type fn)
  "Call FN with an event alist whenever an event of TYPE is published.
TYPE is a symbol from the vocabulary in the Commentary, or `t' for
every event.  FN is added at most once per TYPE.  Returns FN."
  (let ((cell (assq type efrit-events--subscribers)))
    (if cell
        (unless (memq fn (cdr cell))
          ;; Append so subscribers run in registration order
          (setcdr cell (append (cdr cell) (list fn))))
      (push (cons type (list fn)) efrit-events--subscribers)))
  fn)

(defun efrit-unsubscribe (type fn)
  "Stop calling FN for events of TYPE."
  (when-let* ((cell (assq type efrit-events--subscribers)))
    (setcdr cell (delq fn (cdr cell)))))

(defun efrit-events--brief (data)
  "DATA for the debug log: keys with short values, long strings cut."
  (mapconcat (lambda (cell)
               (let ((v (cdr cell)))
                 (format "%s=%s" (car cell)
                         (cond ((stringp v)
                                (let ((one (replace-regexp-in-string "\n" "⏎" v)))
                                  (if (> (length one) 60) (concat (substring one 0 60) "…") one)))
                               ((hash-table-p v) (format "#<hash %d>" (hash-table-count v)))
                               ((bufferp v) (buffer-name v))
                               ((and (consp v) (proper-list-p v) (> (length v) 5))
                                (format "(%d items)" (length v)))
                               (t (let ((s (format "%S" v)))
                                    (if (> (length s) 60) (concat (substring s 0 60) "…") s)))))))
             data " "))

;;; Time spent waiting on the user
;;
;; Every prompt (sandbox, permission, limits, confirm_action, the
;; diff preview, a question) goes through `efrit-with-user-waiting'.
;; The time inside is recorded, and every deadline that measures a
;; turn or a tool subtracts it: reading a prompt for ten minutes must
;; not time out the turn, or the tool, the moment it is answered
;; (2026-09-27).  Tool `with-timeout's are suspended as well, the way
;; the debugger does it.

(defvar efrit-user-waiting-seconds 0
  "Seconds spent inside `efrit-with-user-waiting' so far in this Emacs.
Clocks take a reading at their start and subtract the difference.")

(defvar efrit-user-waiting-depth 0
  "How many `efrit-with-user-waiting' forms are active.")

;; Waiting is booked to the session whose prompt it was: a prompt of
;; A must not shorten B's turn clock.  Outside any session the plain
;; global value is used.
(efrit-session-local 'efrit-user-waiting-seconds 'efrit-user-waiting-depth)

(defvar efrit-tools-input-allowed nil
  "Non-nil while efrit itself asks the user from inside an eval.
The stubs `efrit-tools--call-with-input-blocked' installs are global:
they replace `read-string' for everyone until the eval returns, and
efrit's own prompts run inside the eval (the sandbox menu's `w' and
`e', a y-or-n-p from the ediff path).  Bound to t by
`efrit-with-user-waiting', the stubs call the real function then
\(2026-10-16: `w' at a prompt raised by eval_sexp failed with the
blocked-input error).")

(defmacro efrit-with-user-waiting (&rest body)
  "Run BODY, a prompt to the user, with efrit's clocks paused.
Adds the time BODY takes to `efrit-user-waiting-seconds' and suspends
any enclosing `with-timeout'.  Nested uses count the time once."
  (declare (indent 0) (debug t))
  (let ((start (make-symbol "start")) (suspended (make-symbol "suspended")))
    `(let ((,start (float-time))
           (,suspended (with-timeout-suspend))
           ;; a prompt of efrit's own may read from the user even while
           ;; an eval has the model's input functions stubbed out
           (efrit-tools-input-allowed t))
       (cl-incf efrit-user-waiting-depth)
       (unwind-protect
           (progn ,@body)
         (cl-decf efrit-user-waiting-depth)
         (when (zerop efrit-user-waiting-depth)
           (cl-incf efrit-user-waiting-seconds (- (float-time) ,start)))
         (with-timeout-unsuspend ,suspended)))))

;;; One modal prompt at a time
;;
;; The sandbox and the limits ask the user through a menu over a
;; `recursive-edit'.  Process sentinels keep running inside it, so a
;; second session's tool can want its own prompt while the first is
;; still up; the two would share the menu's state, and the second
;; runs inside the first's command loop.  A sandbox request does not
;; wait there: the sandbox keeps the question for the user
;; (efrit-deferred) and the turn pauses until the first prompt is
;; closed, see `efrit-prompt-held-by-other-p'.  A tool's own prompt
;; (confirm_action, the diff preview) binds `efrit-prompt-when-busy'
;; to `signal' and is told at once, so the tool can keep its question
;; the same way; the limits question pauses the turn from the loop.
;; A prompt that still waits does so with a poll: a remote answer to
;; the first prompt ends the wait, a key on this keyboard cannot reach
;; the first menu meanwhile.  Until 2026-10-03 the second was refused
;; with DEFAULT instead; tzz: a prompt is answered by the user or not
;; at all.

(defvar efrit-prompt--owner nil
  "The session id (or t) whose modal prompt is up, or nil.")

(define-error 'efrit-prompt-busy "Another session's prompt is open")

(defvar efrit-prompt-when-busy 'wait
  "What a prompt does while another session's prompt is open: `wait' or `signal'.
`wait': `efrit-with-prompt-turn' polls until the other prompt closes.
`signal': it signals `efrit-prompt-busy' at once, with the prompt's
label and the owner as data, and opens nothing.  A tool binds this to
`signal' around its prompt: its call runs inside the other prompt's
command loop, where a wait freezes that menu, so it keeps the question
for the user instead (efrit-deferred) or tells the model the user
could not be asked.  A policy answer (unattended mode) comes first
either way: it needs no menu.")

(defun efrit-prompt-held-by-other-p (&optional me)
  "Non-nil when a modal prompt is open and it is not ME's.
ME is the id `efrit-with-prompt-turn' would use for this code: the
current session's, or t outside any session; nil means that.  A
nested prompt of the same session is not held (it opens at once)."
  (and efrit-prompt--owner
       (not (equal efrit-prompt--owner (or me efrit-current-session-id t)))))

(defvar efrit-prompt-policy-function nil
  "When non-nil, a function (LABEL DEFAULT) that may answer a prompt unattended.
Called before a modal prompt opens.  It returns a cons (ANSWER . WHY)
to use ANSWER without asking (the note says WHY), or nil to let the
prompt open.  `efrit-unattended-mode' installs one; see
`efrit-unattended-answer'.")

(defvar efrit-prompt-session-policy-function nil
  "When non-nil, a function of no arguments: non-nil means the current
session answers prompts by policy even with `efrit-unattended-mode' off.
efrit-approval installs one (the YOLO level); the policy itself is
`efrit-unattended-answer', loaded on demand.")

(defvar efrit-prompt-turn-unattended nil
  "Non-nil while the current turn runs with nobody watching, whatever the level.
A timer's turn (efrit-timers) sets it: the user is away by
definition.  Session-local, so one session's timer turn does not
answer another's prompts by policy.")

(efrit-session-local 'efrit-prompt-turn-unattended)

(defun efrit-prompt-unattended-p ()
  "Whether prompts are answered by policy here: the global mode, the session's level, or a timer's turn."
  (or (bound-and-true-p efrit-unattended-mode)
      efrit-prompt-turn-unattended
      (and efrit-prompt-session-policy-function
           (ignore-errors (funcall efrit-prompt-session-policy-function)))))

(defun efrit-prompt--policy ()
  "The policy function to consult for a prompt now, or nil.
`efrit-prompt-policy-function' when set (the global mode installs
`efrit-unattended-answer'); else, for a session whose level is
unattended or whose turn a timer started, that same answer function,
loaded for the purpose."
  (or efrit-prompt-policy-function
      (and (or efrit-prompt-turn-unattended
               (and efrit-prompt-session-policy-function
                    (ignore-errors (funcall efrit-prompt-session-policy-function))))
           (require 'efrit-unattended nil t)
           (fboundp 'efrit-unattended-answer)
           #'efrit-unattended-answer)))

(defcustom efrit-prompt-queue-poll-seconds 0.5
  "How often a session whose prompt must wait for another's checks again."
  :type 'number
  :group 'efrit-events)

(defun efrit-prompt--wait-for-turn (me label)
  "Block until no other session's prompt is open; ME is this session's id.
Called from a tool, so the wait is user-waiting time, and C-g here
quits the waiting tool as it would at the prompt itself.

`sit-for' returns at once, without reading anything, while input is
pending: this wait runs on top of the first prompt's command loop
\(the second session's tool arrived through a timer), so a key pressed
for the first menu stays unread and the loop would spin on it.  With
input pending the poll yields to process output and timers instead,
which is where a remote answer to the first prompt arrives.  A sandbox
request never gets here while another session's prompt is open: the
sandbox defers it instead (`efrit-prompt-held-by-other-p')."
  (let ((said nil))
    (while (efrit-prompt-held-by-other-p me)
      (unless said
        (setq said t)
        (efrit-log 'info "prompt for %s waits: another session's prompt is open" label)
        (efrit-publish 'note
                       (list (cons :text (format "⛨ %s waits for the other session's prompt to be answered" label))
                             (cons :face 'shadow) (cons :kind 'sandbox))))
      (efrit-with-user-waiting
        (if (input-pending-p t)
            (accept-process-output nil 0.05)
          (sit-for efrit-prompt-queue-poll-seconds))))))

;;; Prompts answered from elsewhere
;;
;; A modal prompt (the sandbox menu, the limits menu, a question menu,
;; the diff preview) waits in a `recursive-edit' until a key answers
;; it.  Another Emacs watching the session (efrit-sync) may answer
;; instead: the prompt publishes itself with an id and its options
;; (`prompt' event); the prompt's body registers the function that
;; applies an answer the way its keys do (`efrit-prompt-register-
;; answerer'); a remote answer arrives through `efrit-prompt-answer-
;; remote', which runs that function from a timer, i.e. from the
;; command loop, exactly where a key would have run it.  The first
;; answer wins; the answer is attributed (`:by') in the
;; `prompt-answered' event so the transcript and the grant history
;; say who decided.  Nothing here times out or answers by itself.

(defvar efrit-prompt--open nil
  "The open prompt: plist (:id :label :kind :options :session-id :answerer), or nil.
One at a time, as `efrit-prompt--owner' enforces.")

(defvar efrit-prompt--last-by nil
  "The device label that answered the latest prompt from outside, or nil.
Cleared when a prompt opens; read by the prompt's caller after the
prompt turn returns, to attribute the outcome.")

(defvar efrit-prompt--counter 0)

(defun efrit-prompt-open-p (&optional id)
  "Non-nil when a prompt is open (and, with ID, when it is that one)."
  (and efrit-prompt--open
       (or (null id) (equal id (plist-get efrit-prompt--open :id)))))

(defun efrit-prompt-current-id ()
  "The id of the open prompt, or nil."
  (plist-get efrit-prompt--open :id))

(defun efrit-prompt-current ()
  "The open prompt's public description: plist (:id :label :kind :detail :options :session-id), or nil.
OPTIONS are (NAME LABEL) pairs with string names, as the `prompt'
event carries them.  A host sends this to a peer that subscribes
while the prompt is up."
  (when efrit-prompt--open
    (list :id (plist-get efrit-prompt--open :id)
          :label (plist-get efrit-prompt--open :label)
          :kind (plist-get efrit-prompt--open :kind)
          :detail (plist-get efrit-prompt--open :detail)
          :options (efrit-prompt--options-for-wire (plist-get efrit-prompt--open :options))
          :session-id (plist-get efrit-prompt--open :session-id))))

(defun efrit-prompt--options-for-wire (options)
  "OPTIONS, (VALUE . LABEL) pairs, as (NAME LABEL) lists with string names."
  (mapcar (lambda (o) (list (format "%s" (car o)) (cdr o))) options))

(defun efrit-prompt-register-answerer (fn &optional options kind detail)
  "Register FN to apply an answer to the open prompt from outside.
FN is called with the answer (one of OPTIONS' values, or whatever
the prompt's keys would set) in the command loop, and must do what
the key does: record the answer and leave the wait.  OPTIONS is a
list of (VALUE . LABEL) a remote menu may show; KIND names the prompt
family (`sandbox', `limits', `question', `preview'); DETAIL is text.
Publishes the `prompt' event with it all, so a watcher can render the
prompt.  A prompt that never registers can be seen but not answered
remotely."
  (when efrit-prompt--open
    (setq efrit-prompt--open
          (plist-put (plist-put (plist-put (plist-put efrit-prompt--open :answerer fn)
                                           :options options)
                                :kind kind)
                     :detail detail))
    (efrit-publish 'prompt
                   (list (cons :prompt-id (plist-get efrit-prompt--open :id))
                         (cons :label (plist-get efrit-prompt--open :label))
                         (cons :kind kind)
                         (cons :detail detail)
                         (cons :options (efrit-prompt--options-for-wire options))
                         (cons :session-id (plist-get efrit-prompt--open :session-id))))))

(defun efrit-prompt--option-value (name options)
  "The value whose NAME (a string) is in OPTIONS, or the symbol `efrit-prompt--unknown'."
  (let ((cell (cl-find name options :key (lambda (o) (format "%s" (car o))) :test #'equal)))
    (if cell (car cell) 'efrit-prompt--unknown)))

(defun efrit-prompt--apply-later (fn value id)
  "Call FN with VALUE from the command loop (a timer), logging an error.
Tests stub this to apply at once."
  (run-at-time 0 nil (lambda ()
                       (condition-case err (funcall fn value)
                         (error (efrit-log 'warn "remote answer to %s failed: %s" id (error-message-string err)))))))

(defun efrit-prompt-answer-remote (id answer by)
  "Answer the open prompt ID with ANSWER on behalf of BY (a device label).
ANSWER names one of the registered options (a string), or is a list
of such names for a multiple choice; without registered options it is
passed to the answerer as it is.  Returns `ok' when the answer was
handed to the prompt, `stale' when ID is not the open prompt (someone
answered first, or it closed), `unanswerable' when the prompt
registered no answerer, `unknown-option' when ANSWER names nothing
offered.  The answer is applied from a timer so the prompt's own code
runs in the command loop, as it does for a key.  First answer wins:
the prompt is marked answered here, so a second remote answer is
stale even before the timer runs."
  (cond
   ((not (efrit-prompt-open-p id)) 'stale)
   ((plist-get efrit-prompt--open :answered-by) 'stale)
   ((null (plist-get efrit-prompt--open :answerer)) 'unanswerable)
   (t
    (let* ((options (plist-get efrit-prompt--open :options))
           (value (cond ((null options) answer)
                        ((stringp answer) (efrit-prompt--option-value answer options))
                        ;; several names: a multiple choice; an empty
                        ;; list names nothing and is refused, not a
                        ;; silent "no"
                        ((and (consp answer) (cl-every #'stringp answer))
                         (mapcar (lambda (a) (efrit-prompt--option-value a options)) answer))
                        (t 'efrit-prompt--unknown)))
           (fn (plist-get efrit-prompt--open :answerer)))
      (if (or (eq value 'efrit-prompt--unknown)
              (and (listp value) (memq 'efrit-prompt--unknown value)))
          'unknown-option
        (setq efrit-prompt--open (plist-put efrit-prompt--open :answered-by by)
              efrit-prompt--last-by by)
        (efrit-log 'info "prompt %s answered by %s: %S" id by value)
        (efrit-publish 'prompt-answered
                       (list (cons :prompt-id id) (cons :answer (format "%s" value)) (cons :by by)
                             (cons :label (plist-get efrit-prompt--open :label))
                             (cons :session-id (plist-get efrit-prompt--open :session-id))))
        (efrit-publish 'note
                       (list (cons :text (format "⇄ %s answered %s: %s" by (plist-get efrit-prompt--open :label) value))
                             (cons :face 'shadow) (cons :kind 'sync)
                             (cons :session-id (plist-get efrit-prompt--open :session-id))))
        (efrit-prompt--apply-later fn value id)
        'ok)))))

(defun efrit-prompt-answered-by ()
  "The device label that answered the latest prompt from outside, or nil when a key did.
Valid right after `efrit-with-prompt-turn' returns; the next prompt clears it."
  efrit-prompt--last-by)

(defmacro efrit-with-prompt-turn (label default &rest body)
  "Run BODY, a modal prompt, one session at a time.
While another session's prompt is up, this one waits its turn (it is
not refused: a prompt is answered by the user or not at all; tzz,
2026-10-03), unless `efrit-prompt-when-busy' is `signal': then
`efrit-prompt-busy' is signalled before anything opens, and the
caller keeps the question for the user.  Nested prompts of the same
session run at once (a prompt that asks another question, the
details popup).  DEFAULT is returned only when BODY itself returns it.

Before BODY opens, `efrit-prompt-policy-function' may answer in the
user's stead (unattended mode); that answer needs no menu, so it is
read before the wait for another session's prompt.  Otherwise a
`prompt-open' event is published so a desktop notification can say
that efrit is waiting (tzz, 2026-10-01: walking away must not mean a
menu waits for hours).  While BODY runs the prompt is the open one
\(`efrit-prompt--open'): BODY may register an answerer so another
Emacs can answer it."
  (declare (indent 2))
  (let ((me (make-symbol "me")) (policy (make-symbol "policy")) (outer-open (make-symbol "outer-open")))
    `(let ((,me (or efrit-current-session-id t)))
      (catch 'efrit-prompt-answered
       (cond
        ((let ((,policy (when-let* ((fn (efrit-prompt--policy)))
                          (ignore-errors (funcall fn ,label ,default)))))
           ;; a cons (ANSWER . WHY) answers; the cond clause's value is
           ;; the answer itself, so a nil answer still counts as answered
           (when ,policy
             (efrit-log 'info "prompt for %s answered unattended: %S (%s)" ,label (car ,policy) (cdr ,policy))
             (efrit-publish 'prompt-answered-unattended
                            (list (cons :label ,label) (cons :answer (car ,policy)) (cons :why (cdr ,policy))))
             (throw 'efrit-prompt-answered (car ,policy)))))
        (t
         (when (and (eq efrit-prompt-when-busy 'signal) (efrit-prompt-held-by-other-p ,me))
           (efrit-log 'info "prompt for %s not opened: another session's prompt is open" ,label)
           (signal 'efrit-prompt-busy (list ,label efrit-prompt--owner)))
         (efrit-prompt--wait-for-turn ,me ,label)
         (efrit-publish 'prompt-open (list (cons :label ,label) (cons :session-id efrit-current-session-id)))
         (let ((outer efrit-prompt--owner)
               (,outer-open efrit-prompt--open))
           (setq efrit-prompt--owner ,me
                 efrit-prompt--last-by nil
                 efrit-prompt--open (list :id (format "p-%d-%d" (float-time) (cl-incf efrit-prompt--counter))
                                          :label ,label :session-id efrit-current-session-id))
           ;; the caller's `signal' choice was about THIS prompt; a
           ;; prompt another session's tool opens from inside BODY's
           ;; recursive edit (a sentinel's limits menu, a chooser whose
           ;; caller never bound the variable) must wait as it always did,
           ;; not inherit a signal it does not handle
           (unwind-protect (let ((efrit-prompt-when-busy 'wait)) ,@body)
             (setq efrit-prompt--owner outer
                   efrit-prompt--open ,outer-open)
             (efrit-publish 'prompt-closed (list (cons :label ,label) (cons :session-id efrit-current-session-id)))))))))))

(defun efrit-user-waiting-seconds-of (session-id)
  "SESSION-ID's `efrit-user-waiting-seconds', wherever this runs.
The variable is session-local: outside `efrit-with-session' it holds
the global value.  The turn clock took its readings in whatever
context it ran: the turn began in a command (global counter), tool
prompts were booked inside the session (its counter), and the clock
was read from a reviewer's timer (global again).  A 66-minute
confirm_action wait was never subtracted and the turn timed out the
moment it was answered (2026-11-13, 0.22.2)."
  (efrit-with-session session-id efrit-user-waiting-seconds))

(defun efrit-elapsed-working (since &optional waiting-at-start session-id)
  "Seconds since SINCE (a time value) minus time spent waiting on the user.
WAITING-AT-START is the waiting counter when the clock started; nil
means all waiting so far is subtracted, which is right for a clock
that started before any prompt of its own.  SESSION-ID names the
session whose counter both readings use (`efrit-user-waiting-seconds-of');
nil means the counter in force here."
  (max 0 (- (float-time (time-since since))
            (- (if session-id (efrit-user-waiting-seconds-of session-id) efrit-user-waiting-seconds)
               (or waiting-at-start 0)))))

(defun efrit-publish (type &optional data)
  "Publish an event of TYPE with DATA (an alist of :keyword . value).
:type and :time are added.  Subscribers to TYPE and to `t' are called
in registration order; errors are logged and swallowed.  Returns the
event alist."
  (let ((event (append `((:type . ,type) (:time . ,(current-time)))
                       (if (or (assq :session-id data) (null efrit-current-session-id))
                           data
                         (cons (cons :session-id efrit-current-session-id) data)))))
    (efrit-log 'debug "event %s %s" type (efrit-events--brief data))
    (dolist (fn (append (cdr (assq type efrit-events--subscribers))
                        (cdr (assq t efrit-events--subscribers))))
      ;; the frames are logged at the signal (Emacs 30+); the handler
      ;; below only keeps one subscriber's failure from the others
      (condition-case nil
          (efrit-log-errors-with-backtrace (format "efrit event subscriber %S failed on %s" fn type)
            (funcall fn event))
        (error nil)))
    (efrit-events--track-idle event)
    event))

;;; Idle timer

(defvar efrit-events--idle-timers (make-hash-table :test 'equal)
  "Session id -> the timer that will publish its `idle' event.")

(defun efrit-events--track-idle (event)
  "Arm or cancel the idle timer of EVENT's session based on EVENT.
One timer per session: another session's traffic does not suppress
this one's idle event."
  (let ((id (alist-get :session-id event)))
    (when-let* ((timer (gethash id efrit-events--idle-timers)))
      (when (timerp timer) (cancel-timer timer))
      (remhash id efrit-events--idle-timers))
    (when (and efrit-idle-delay
               (memq (alist-get :type event) '(turn-complete permission)))
      (puthash id
               (run-with-timer efrit-idle-delay nil
                               (lambda ()
                                 (remhash id efrit-events--idle-timers)
                                 (efrit-publish
                                  'idle
                                  `((:session-id . ,id)
                                    (:idle-event . ,(alist-get :type event))))))
               efrit-events--idle-timers))))

;;; Convenience: notify when the agent buffer isn't visible

(defun efrit-events-notify-when-hidden (event)
  "Example subscriber: `message' about EVENT if no efrit buffer is visible.
Add with (efrit-subscribe \\='turn-complete #\\='efrit-events-notify-when-hidden).
Replace `message' with `notifications-notify' or `alert' to taste."
  (unless (cl-some (lambda (w)
                     (with-current-buffer (window-buffer w)
                       (derived-mode-p 'efrit-agent-mode)))
                   (window-list nil 'no-minibuf))
    (message "Efrit: turn finished (%s)"
             (or (alist-get :stop-reason event) (alist-get :type event)))))

(provide 'efrit-events)

;;; efrit-events.el ends here
