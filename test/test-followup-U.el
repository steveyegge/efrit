;;; test-followup-U.el --- B9.11, B9.12, B9.13, B9.20, B9.25 -*- lexical-binding: t; -*-

;;; Commentary:

;; The agent-buffer group of the review's B9 list: `efrit-do-next' runs
;; the command it pops (F9); efrit-session-history is parked (N7); one
;; `efrit-resume-session', the agent's (N6); a peer buffer redraws a
;; message where it was, not at the end (J14); one rule for where a
;; turn starts, shared by narrowing, folding and the attention ring
;; (K13).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-do-queue)
(require 'efrit-session-transcript)
(require 'efrit-agent)
(require 'efrit-agent-fold)
(require 'efrit-agent-ring)
(require 'efrit-sync-peer)

(defconst test-followup-U--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The checkout root, resolved while this file loads.")

(defmacro test-followup-U--with-agent-buffer (&rest body)
  "Run BODY in a fresh agent buffer with no session (as a peer buffer has)."
  (declare (indent 0) (debug t))
  `(let ((efrit-agent-auto-show nil)
         (efrit-agent-stream-flush-seconds nil)
         (buf (generate-new-buffer " *followup-U*")))
     (unwind-protect
         (with-current-buffer buf
           (efrit-agent-mode)
           (setq efrit-agent--repl-session nil)
           (efrit-agent--init-regions)
           (efrit-agent--setup-regions)
           ,@body)
       (let ((kill-buffer-query-functions nil)) (kill-buffer buf)))))

(defun test-followup-U--text ()
  (buffer-substring-no-properties (point-min) (point-max)))

(defun test-followup-U--fresh-emacs (forms)
  "Run FORMS in a fresh batch Emacs on the checkout's `load-path'; (STATUS . OUTPUT)."
  (let* ((dirs (mapcar (lambda (d) (expand-file-name d test-followup-U--root))
                       '("lisp" "lisp/core" "lisp/support" "lisp/interfaces" "lisp/tools")))
         (args (append (list "--batch" "-Q")
                       (mapcan (lambda (d) (list "-L" d)) dirs)
                       (mapcan (lambda (form) (list "--eval" (prin1-to-string form))) forms)))
         (emacs (concat invocation-directory invocation-name)))
    (with-temp-buffer
      (cons (apply #'call-process emacs nil t nil args) (buffer-string)))))

;;;; B9.11 (F9): efrit-do-next runs the command

(ert-deftest test-followup-U-do-next-runs-the-front-command-or-leaves-the-queue ()
  "`efrit-do-next' pops the front command and hands it to `efrit-do' when
no session runs.  While one runs it pops nothing and says so, because
`efrit-do' would only queue the command again, at the back."
  (let ((efrit-do-queue--global-queue nil) (ran nil) (said nil))
    (cl-letf (((symbol-function 'efrit-do) (lambda (cmd) (push cmd ran)))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
      (efrit-do-next)
      (should (equal "No queued commands" said))
      (efrit-do-queue-add-command "first")
      (efrit-do-queue-add-command "second")
      (cl-letf (((symbol-function 'efrit-session-active) (lambda () 'running)))
        (efrit-do-next))
      (should (null ran))
      (should (equal '("first" "second") efrit-do-queue--global-queue))
      (should (string-match-p "session is running; 2 commands stay queued" said))
      (cl-letf (((symbol-function 'efrit-session-active) #'ignore))
        (efrit-do-next))
      (should (equal '("first") ran))
      (should (equal '("second") efrit-do-queue--global-queue)))))

(ert-deftest test-followup-U-queue-processing-hooks-are-parked ()
  "The unwired processing hooks left efrit-do-queue.el for attic/."
  (should-not (fboundp 'efrit-do-queue-process-next))
  (should-not (fboundp 'efrit-do-queue-on-session-complete))
  (should-not (boundp 'efrit-do-queue--processing))
  (should (file-exists-p (expand-file-name "attic/efrit-do-queue-legacy.el" test-followup-U--root)))
  (should (file-exists-p (expand-file-name "attic/test/test-efrit-do-queue-legacy.el"
                                           test-followup-U--root))))

;;;; B9.12 (N7): efrit-session-history is parked

(ert-deftest test-followup-U-session-history-is-parked ()
  "The efrit-do session browser left lisp/interfaces for attic/.
test-followup-K checks that nothing live names it and that it is off
`load-path'."
  (should-not (file-exists-p (expand-file-name "lisp/interfaces/efrit-session-history.el"
                                               test-followup-U--root)))
  (should (file-exists-p (expand-file-name "attic/efrit-session-history.el" test-followup-U--root))))

;;;; B9.13 (N6): one efrit-resume-session

(ert-deftest test-followup-U-resume-session-is-the-agent-command ()
  "efrit-session-transcript alone defines `efrit-do-resume-session' and
not `efrit-resume-session'; efrit-agent defines the latter, autoloaded;
lisp/efrit.el autoloads it from efrit-agent."
  (let ((result (test-followup-U--fresh-emacs
                 '((require 'efrit-session-transcript)
                   (princ (format "%S\n" (list (fboundp 'efrit-resume-session)
                                               (fboundp 'efrit-do-resume-session)
                                               (commandp 'efrit-do-resume-session))))))))
    (should (= 0 (car result)))
    (should (equal '(nil t t)
                   (car (read-from-string (car (last (split-string (cdr result) "\n" t))))))))
  (should (string-match-p "efrit-agent\\.elc?\\'" (or (symbol-file 'efrit-resume-session 'defun) "")))
  (should (commandp 'efrit-resume-session))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "lisp/efrit.el" test-followup-U--root))
    (should (re-search-forward "(autoload 'efrit-resume-session \"efrit-agent\"" nil t)))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "lisp/interfaces/efrit-agent.el" test-followup-U--root))
    (should (re-search-forward ";;;###autoload\n(defun efrit-resume-session " nil t)))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "lisp/core/efrit-session-transcript.el" test-followup-U--root))
    (should-not (re-search-forward "(defun efrit-resume-session " nil t))))

;;;; B9.20 (J14): a peer redraws a message where it was

(ert-deftest test-followup-U-peer-redraw-keeps-the-message-above-later-rows ()
  "A `message.updated' for a message the peer already drew replaces it
in place: a tool row drawn after the message stays below it, the
conversation end stays after the row, and streaming redraws of the
open message leave no blank lines behind."
  (test-followup-U--with-agent-buffer
    (setq efrit-sync-peer--messages (make-hash-table :test 'equal))
    ;; three streaming redraws of the open message: one copy, no leaked newlines
    (efrit-sync-peer--render-message "m1" "The answer" t)
    (efrit-sync-peer--render-message "m1" "The answer is" t)
    (efrit-sync-peer--render-message "m1" "The answer is 4" t)
    (let ((text (test-followup-U--text)))
      (should (= 1 (cl-count-if (lambda (line) (string-prefix-p "The answer" line))
                                (split-string text "\n"))))
      (should-not (string-match-p "\n\n\n" text)))
    ;; a tool row lands after the message and closes it
    (efrit-agent--add-tool-call "read_file" nil "t1")
    (should-not efrit-agent--streaming-message)
    (let ((row (text-property-any (point-min) (point-max) 'efrit-type 'tool-call)))
      (should row)
      ;; the final update: the message stays above the row
      (efrit-sync-peer--render-message "m1" "The answer is **42**." nil)
      (let* ((text (test-followup-U--text))
             (message-at (string-search "The answer is" text))
             (row-at (text-property-any (point-min) (point-max) 'efrit-type 'tool-call)))
        (should message-at)
        (should row-at)
        (should (< (1+ message-at) row-at))
        (should (= 1 (cl-count-if (lambda (line) (string-prefix-p "The answer" line))
                                  (split-string text "\n"))))
        ;; the conversation end is still after the row, not pulled back to the message
        (should (> (marker-position efrit-agent--conversation-end) row-at))
        (should-not efrit-agent--streaming-message)
        ;; the table points at the new text, and the region stops before the row
        (let* ((entry (gethash "m1" efrit-sync-peer--messages))
               (region (efrit-sync-peer--message-region entry)))
          (should (= message-at (1- (marker-position (car entry)))))
          (should (string-prefix-p "The answer is"
                                   (buffer-substring-no-properties (car region) (cdr region))))
          (should (<= (cdr region) row-at)))))))

(ert-deftest test-followup-U-stream-start-message-takes-a-position ()
  "`efrit-agent--stream-start-message' inserts at POSITION when given and
leaves the conversation end where it was."
  (test-followup-U--with-agent-buffer
    (efrit-agent--append-to-conversation "first row\n" '(efrit-type system-note))
    (let ((before (copy-marker efrit-agent--conversation-end)))
      (efrit-agent--stream-start-message "inserted" (point-min))
      (should (string-prefix-p "inserted" (test-followup-U--text)))
      (should (= (marker-position before) (marker-position efrit-agent--conversation-end)))
      (efrit-agent--stream-end-message)
      (should (= (marker-position before) (marker-position efrit-agent--conversation-end)))
      (should (string-search "first row" (test-followup-U--text))))))

;;;; B9.25 (K13): one rule for turn starts

(ert-deftest test-followup-U-turn-starts-one-rule-for-ring-fold-and-narrow ()
  "A turn starts at a user line whose id differs from the previous user
line's: a queued line drawn right after a turn is its own turn.  The
attention ring, the fold and the narrowing command all read the same
list, so the ring's last turn is the queued line (it was the line
before it, by `efrit-type'), the fold's last turn starts there, and
narrowing to one turn shows only it."
  (test-followup-U--with-agent-buffer
    (cl-letf (((symbol-function 'efrit-agent--auto-save-session) #'ignore))
      (efrit-agent--add-user-message "alpha question")
      (efrit-agent--add-claude-message "alpha answer")
      (efrit-agent--stream-end-message)
      (efrit-agent--add-user-message "beta question")
      (efrit-agent--add-user-message "gamma queued" 'queued)
      (efrit-agent--add-claude-message "beta answer")
      (efrit-agent--stream-end-message))
    (let* ((starts (efrit-agent-turn-starts))
           (end (marker-position efrit-agent--conversation-end))
           (gamma (string-search "gamma queued" (test-followup-U--text))))
      (should (= 3 (length starts)))
      (should (equal starts (efrit-agent-turn-starts end)))
      (should (equal starts (efrit-agent-fold--turn-starts)))
      ;; the queued line is a turn start, and it is the last one
      (should (= (1+ gamma) (+ 2 (car (last starts)))))
      (should (= (car (last starts)) (efrit-agent-ring--last-turn-start (current-buffer))))
      ;; the fold's last turn: from the queued line's end to the conversation end
      (let ((bounds (efrit-agent-fold--last-turn-bounds)))
        (should (> (car bounds) gamma))
        (should (= (cdr bounds) end)))
      ;; narrowing to one turn shows the queued line and the answer, not beta
      (efrit-agent-narrow-to-turns 1)
      (let ((shown (test-followup-U--text)))
        (should (string-search "gamma queued" shown))
        (should (string-search "beta answer" shown))
        (should-not (string-search "beta question" shown)))
      (efrit-agent-widen)
      ;; a narrowed buffer reports the turns it shows
      (efrit-agent-narrow-to-turns 2)
      (should (= 2 (length (efrit-agent-turn-starts))))
      (efrit-agent-widen))))

(ert-deftest test-followup-U-turn-starts-ignores-the-input-and-clamps-end ()
  "Text in the input region is not a turn; END past `point-max' is clamped."
  (test-followup-U--with-agent-buffer
    (efrit-agent--add-user-message "only turn")
    (goto-char (point-max))
    (insert "typed, not sent")
    (should (= 1 (length (efrit-agent-turn-starts))))
    (should (= 1 (length (efrit-agent-turn-starts (+ 100 (point-max))))))
    (should (null (efrit-agent-turn-starts (point-min))))))

(provide 'test-followup-U)

;;; test-followup-U.el ends here
