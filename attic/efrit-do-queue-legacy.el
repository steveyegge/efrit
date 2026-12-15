;;; efrit-do-queue-legacy.el --- The queue's unwired processing hooks -*- lexical-binding: t; -*-

;; Parked 2026-12-14 (adversarial review, finding F9).  Nothing in
;; lisp/ called `efrit-do-queue-process-next' or
;; `efrit-do-queue-on-session-complete', and nothing read
;; `efrit-do-queue--processing'.  Both functions only popped a command
;; and logged it; the second compared the stop reason, a string on the
;; live path, with the symbol `end_turn', so it could never fire.  The
;; live auto-process path is `efrit-do--on-async-complete' in
;; lisp/interfaces/efrit-do.el: it pops the global queue and calls
;; `efrit-do' when the stop reason is "end_turn" or "session-complete".
;; `efrit-do-next' in lisp/interfaces/efrit-do-queue.el runs the next
;; queued command by hand.  See attic/README.md.

;;; Code:

(require 'efrit-log)
(require 'efrit-common)
(require 'efrit-session)
(require 'efrit-do-queue)

(defvar efrit-do-queue--processing nil
  "Flag indicating if a queued command is being processed.")

(defun efrit-do-queue-process-next (&optional session)
  "Process next queued command for SESSION (or global if nil).
Called automatically after session completes.
Returns t if a command was started, nil if queue is empty."
  (when efrit-do-queue-auto-process
    (let ((cmd (efrit-do-queue-pop-command session)))
      (if cmd
          (progn
            (efrit-log 'info "Processing queued command: %s"
                       (efrit-truncate-string cmd 60))
            ;; This would integrate with efrit-do to execute the command
            ;; The actual execution is deferred to whoever calls this function
            t)
        nil))))

(defun efrit-do-queue-on-session-complete (session stop-reason)
  "Hook called when SESSION completes.
Automatically processes next queued command if available.
STOP-REASON indicates why the session ended."
  (when (eq stop-reason 'end_turn)
    ;; Only auto-process on normal completion, not on errors/interrupts
    (efrit-log 'debug "Session %s completed, checking for queued commands"
               (efrit-session-id session))
    (efrit-do-queue-process-next session)))

(provide 'efrit-do-queue-legacy)

;;; efrit-do-queue-legacy.el ends here
