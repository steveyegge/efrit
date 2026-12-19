;;; test-handoff.el --- handoff and fork, ghost completion -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-agent)
(require 'efrit-agent-instances)
(require 'efrit-handoff)
(require 'efrit-complete)
(require 'efrit-session-persist)

(defun test-handoff--use (id name)
  (let ((h (make-hash-table :test 'equal)) (in (make-hash-table :test 'equal)))
    (puthash "path" "a.el" in)
    (puthash "type" "tool_use" h) (puthash "id" id h) (puthash "name" name h) (puthash "input" in h) h))

(defun test-handoff--session-with-history ()
  "An agent buffer whose session has a short history; returns the buffer."
  (let* ((root (file-name-as-directory (make-temp-file "efrit-handoff" t)))
         (buf (efrit-agent-instance-create root "orig"))
         (session (buffer-local-value 'efrit-agent--repl-session buf)))
    (efrit-repl-session-add-user-message session "fix the bug in a.el" "<editor-context>x</editor-context>\nfix the bug in a.el")
    (efrit-repl-session-add-assistant-message session (vector (test-handoff--use "t1" "read_file")))
    (setf (efrit-repl-session-api-messages session)
          (append (efrit-repl-session-api-messages session)
                  (list `((role . "user") (content . ,(vector '((type . "tool_result") (tool_use_id . "t1") (content . "#1 (defun a ())"))))))))
    (efrit-repl-session-add-assistant-message session "I read it; the bug is in a.")
    buf))

(ert-deftest test-handoff-transcript-marks-roles-and-cuts-context ()
  (let* ((buf (test-handoff--session-with-history))
         (session (buffer-local-value 'efrit-agent--repl-session buf))
         (text (efrit-handoff-transcript session)))
    (unwind-protect
        (progn
          (should (string-match-p "\\`USER:\nfix the bug in a.el" text))
          (should-not (string-match-p "editor-context" text))
          (should (string-match-p "\\[call read_file" text))
          (should (string-match-p "\\[result: #1 (defun a ())\\]" text))
          (should (string-match-p "AGENT:\nI read it" text))
          (let ((efrit-handoff-max-chars 30))
            (should (string-match-p "\\`\\[[0-9]+ earlier characters cut\\]" (efrit-handoff-transcript session)))))
      (kill-buffer buf))))

(ert-deftest test-handoff-replaces-the-history-and-keeps-the-old-one ()
  "The handoff text becomes the single opening user message under a new
session id; the old history is saved under the old id; the turn's
reviewer-facing request text is the handoff."
  (let* ((efrit-session-persist-dir (make-temp-file "efrit-handoff-persist" t))
         (buf (test-handoff--session-with-history))
         (session (buffer-local-value 'efrit-agent--repl-session buf))
         (old-id (efrit-repl-session-id session))
         (asked nil) (events nil))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-ask-once)
                   (lambda (prompt callback &rest _)
                     (setq asked prompt)
                     (funcall callback "Task: fix a.el\nDone: read it\nLeft: the fix\nNext: edit a" nil)
                     nil)))
          ;; what the API counted for the old history
          (setf (efrit-repl-session-context-offset session) 400000)
          (let ((l (lambda (e) (push e events))))
            (efrit-subscribe 'handoff l)
            (unwind-protect
                (with-current-buffer buf (efrit-handoff))
              (efrit-unsubscribe 'handoff l)))
          (should (string-match-p "USER:" asked))
          ;; the count belonged to the old history: the context guard
          ;; must not add it to the handoff text
          (should-not (efrit-repl-session-context-offset session))
          (should-not (equal old-id (efrit-repl-session-id session)))
          (should (equal old-id (efrit-repl-session-meta-get session :handoff-from)))
          (let ((msgs (efrit-repl-session-api-messages session)))
            (should (= 1 (length msgs)))
            (should (equal "user" (alist-get 'role (car msgs))))
            (should (string-match-p (concat "\\`HANDOFF from the earlier conversation " (regexp-quote old-id))
                                    (alist-get 'content (car msgs))))
            (should (string-match-p "Next: edit a" (alist-get 'content (car msgs)))))
          ;; the old history on disk, whole
          (let ((old (efrit-session-persist-load old-id)))
            (should old)
            (should (= 4 (length (efrit-repl-session-api-messages old)))))
          ;; the registry knows the new id, not the old
          (should (eq session (efrit-repl-session-get (efrit-repl-session-id session))))
          (should-not (efrit-repl-session-get old-id))
          (should (= 1 (length events)))
          (should (equal old-id (alist-get :from (car events))))
          ;; the buffer shows the divider
          (with-current-buffer buf
            (should (string-match-p "handoff: the history now starts here" (buffer-string))))
          ;; busy: refused
          (efrit-repl-session-set-status session 'working)
          (should-error (with-current-buffer buf (efrit-handoff)) :type 'user-error)
          (efrit-repl-session-set-status session 'idle))
      (let ((kill-buffer-query-functions nil)) (kill-buffer buf))
      (delete-directory efrit-session-persist-dir t))))

(ert-deftest test-handoff-rekeys-state-and-holds-the-session ()
  "While the handoff is written the session is busy (input queues, a
second /handoff is refused); when it is applied the session-local
values and the timers follow the new id, the old id's tables are
dropped, peers hear `session-renamed', and the queue goes out."
  (let* ((efrit-session-persist-dir (make-temp-file "efrit-handoff-persist" t))
         (efrit-data-directory (make-temp-file "efrit-handoff-data" t))
         (efrit-timers--list nil) (efrit-timers--loaded nil) (efrit-timers--file-mtime nil)
         (efrit-timers--base-ids nil) (efrit-timers--removed nil) (efrit-timers--poll nil)
         (buf (test-handoff--session-with-history))
         (session (buffer-local-value 'efrit-agent--repl-session buf))
         (old-id (efrit-repl-session-id session))
         (callback nil) (renamed nil) (sent nil))
    (require 'efrit-timers)
    (require 'efrit-guard)
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-ask-once)
                   (lambda (_prompt cb &rest _) (setq callback cb) nil))
                  ;; the queued input would start a real turn: record it
                  ((symbol-function 'efrit-agent--repl-send)
                   (lambda (input &optional _api) (push input sent) t)))
          ;; state under the old id
          (efrit-with-session old-id (setq efrit-prompt-turn-unattended 'kept))
          (efrit-timers-set old-id "later" (list :at (+ (float-time) 600)))
          (efrit-guard-note-call old-id "shell_exec" '(("command" . "make")) "Error: x" t)
          (let ((l (lambda (e) (push e renamed))))
            (efrit-subscribe 'session-renamed l)
            (unwind-protect
                (progn
                  (with-current-buffer buf (efrit-handoff))
                  (should callback)
                  (should (efrit-handoff-pending-p session))
                  ;; busy meanwhile: a second handoff is refused, input queues
                  (should-error (with-current-buffer buf (efrit-handoff)) :type 'user-error)
                  (with-current-buffer buf
                    (should (efrit-agent--session-busy-p))
                    (efrit-agent-busy-submit-queue "and then this"))
                  (should (equal '("and then this") (efrit-repl-session-queue session)))
                  ;; the handoff arrives
                  (funcall callback "Task: x
Next: y" nil)
                  (should-not (efrit-handoff-pending-p session))
                  (let ((new-id (efrit-repl-session-id session)))
                    (should-not (equal old-id new-id))
                    (should (= 1 (length renamed)))
                    (should (equal old-id (alist-get :session-id (car renamed))))
                    (should (equal new-id (alist-get :new-id (car renamed))))
                    ;; the standing answer and the timer moved
                    (should (eq 'kept (efrit-with-session new-id efrit-prompt-turn-unattended)))
                    (should (= 1 (length (efrit-timers-list new-id))))
                    (should (null (efrit-timers-list old-id)))
                    ;; the old id's tables are gone
                    (should (= 0 (plist-get (efrit-guard-signals old-id) :calls)))
                    (should-not (gethash old-id efrit-session--locals)))
                  ;; the queued input goes out once the handoff is applied
                  (let ((deadline (+ (float-time) 2)))
                    (while (and (null sent) (< (float-time) deadline))
                      (accept-process-output nil 0.05)))
                  (should (equal '("and then this") sent)))
              (efrit-unsubscribe 'session-renamed l))))
      (efrit-guard-reset old-id)
      (efrit-timers-stop-poll)
      (let ((kill-buffer-query-functions nil)) (kill-buffer buf))
      (delete-directory efrit-session-persist-dir t)
      (delete-directory efrit-data-directory t))))

(ert-deftest test-handoff-not-applied-when-a-turn-started-meanwhile ()
  "A turn that started while the handoff was written keeps its history."
  (let* ((efrit-session-persist-dir (make-temp-file "efrit-handoff-persist" t))
         (buf (test-handoff--session-with-history))
         (session (buffer-local-value 'efrit-agent--repl-session buf))
         (old-id (efrit-repl-session-id session))
         (callback nil))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-ask-once)
                   (lambda (_prompt cb &rest _) (setq callback cb) nil)))
          (with-current-buffer buf (efrit-handoff))
          (efrit-repl-session-set-status session 'working)
          (funcall callback "Task: x" nil)
          (should (equal old-id (efrit-repl-session-id session)))
          (should (= 4 (length (efrit-repl-session-api-messages session))))
          (should-not (efrit-handoff-pending-p session))
          (efrit-repl-session-set-status session 'idle))
      (let ((kill-buffer-query-functions nil)) (kill-buffer buf))
      (delete-directory efrit-session-persist-dir t))))

(ert-deftest test-handoff-fork-copies-the-history-into-a-new-agent ()
  (let* ((efrit-session-persist-dir (make-temp-file "efrit-handoff-persist" t))
         (buf (test-handoff--session-with-history))
         (session (buffer-local-value 'efrit-agent--repl-session buf))
         (new nil))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-agent-display) #'ignore))
          (setf (efrit-repl-session-context-offset session) 1234)
          (setq new (with-current-buffer buf (efrit-fork "try-b")))
          ;; the copy counts the copied history as the original does
          (should (= 1234 (efrit-repl-session-context-offset
                           (buffer-local-value 'efrit-agent--repl-session new))))
          (should (buffer-live-p new))
          (should-not (eq new buf))
          (let ((copy (buffer-local-value 'efrit-agent--repl-session new)))
            (should-not (eq copy session))
            (should-not (equal (efrit-repl-session-id copy) (efrit-repl-session-id session)))
            (should (equal (efrit-repl-session-id session) (efrit-repl-session-meta-get copy :forked-from)))
            (should (= 4 (length (efrit-repl-session-api-messages copy))))
            ;; a copy, not shared structure
            (efrit-repl-session-add-user-message copy "go on" "go on")
            (should (= 4 (length (efrit-repl-session-api-messages session))))
            (should (string-match-p "fork of" (efrit-repl-session-title copy))))
          (with-current-buffer new
            (should (string-match-p "forked from" (buffer-string)))
            (should (string-match-p "fix the bug in a.el" (buffer-string))))
          ;; the fork has its own file from the start
          (should (efrit-session-persist-load (efrit-repl-session-id (buffer-local-value 'efrit-agent--repl-session new)))))
      (when (buffer-live-p new) (kill-buffer new))
      (kill-buffer buf)
      (delete-directory efrit-session-persist-dir t))))

(ert-deftest test-handoff-kill-buffer-forgets-the-session ()
  "Killing an agent buffer drops what the modules keep for its session."
  (require 'efrit-guard)
  (let* ((efrit-session-persist-dir (make-temp-file "efrit-handoff-persist" t))
         (buf (test-handoff--session-with-history))
         (session (buffer-local-value 'efrit-agent--repl-session buf))
         (id (efrit-repl-session-id session)))
    (unwind-protect
        (progn
          (efrit-with-session id (setq efrit-prompt-turn-unattended 'kept))
          (efrit-guard-note-call id "shell_exec" '(("command" . "make")) "Error: x" t)
          (should (gethash id efrit-session--locals))
          (let ((kill-buffer-query-functions nil)) (kill-buffer buf))
          (should-not (gethash id efrit-session--locals))
          (should (= 0 (plist-get (efrit-guard-signals id) :calls))))
      (efrit-guard-reset id)
      (when (buffer-live-p buf) (let ((kill-buffer-query-functions nil)) (kill-buffer buf)))
      (delete-directory efrit-session-persist-dir t))))

(ert-deftest test-complete-clean-and-region ()
  "A fenced answer is unfenced, a repeat of the typed line is cut, the
marker is removed; the Lisp region covers three top-level forms."
  (should (equal "foo)" (efrit-complete--clean "```elisp\nfoo)\n```" "(bar ")))
  (should (equal "bar" (efrit-complete--clean "(defun bar" "(defun ")))
  (should (equal "x" (efrit-complete--clean "<CURSOR>x  " "")))
  (should (equal "y" (efrit-complete--clean "  y" "(a ")))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun a ())\n\n(defun b ())\n\n(defun c ())\n\n(defun d (x)\n  (let ((y ")
    (let ((region (efrit-complete--region)))
      ;; from the third form before point to the end
      (should (= (car region) (save-excursion (goto-char (point-min)) (search-forward "(defun b") (line-beginning-position))))
      (should (= (cdr region) (point-max))))))

(ert-deftest test-complete-shows-ghost-text-and-accepts-or-types-through ()
  "The answer shows as an overlay after point; TAB inserts it; typing the
next character keeps the rest; an answer for a moved point is dropped."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun a ")
    (let ((callback nil))
      (cl-letf (((symbol-function 'efrit-ask-once)
                 (lambda (_prompt cb &rest _) (setq callback cb) 'handle)))
        (efrit-complete)
        (should callback)
        (funcall callback "(x) x)" nil)
        (should (equal "(x) x)" efrit-complete--text))
        (should (overlayp efrit-complete--overlay))
        (should (equal "(x) x)" (substring-no-properties (overlay-get efrit-complete--overlay 'after-string))))
        ;; typing the next character: the suggestion shortens
        (insert "(")
        (efrit-complete--typed-through-p t)
        (should (equal "x) x)" efrit-complete--text))
        ;; TAB inserts the rest
        (efrit-complete-accept)
        (should (equal "(defun a (x) x)" (buffer-string)))
        (should-not efrit-complete--text)
        ;; an answer for a moved point is dropped
        (efrit-complete)
        (insert "\n")
        (funcall callback "late" nil)
        (should-not efrit-complete--text)))))

(ert-deftest test-complete-one-off-is-dropped-by-the-next-command ()
  "Outside the mode, `efrit-complete' puts the post-command hook on for
its one suggestion; the next command drops the ghost text and the hook;
no new request is asked.  A read-only buffer is refused."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun a ")
    (let ((callback nil) (asks 0))
      (cl-letf (((symbol-function 'efrit-ask-once)
                 (lambda (_prompt cb &rest _) (cl-incf asks) (setq callback cb) 'handle)))
        (should-not efrit-complete-mode)
        (efrit-complete)
        (should (memq #'efrit-complete--post-command post-command-hook))
        (funcall callback "(x) x)" nil)
        (should (equal "(x) x)" efrit-complete--text))
        ;; another command: dropped, hook gone, nothing asked again
        (let ((this-command 'forward-char))
          (insert "z")
          (efrit-complete--post-command))
        (should-not efrit-complete--text)
        (should-not (memq #'efrit-complete--post-command post-command-hook))
        (should-not efrit-complete--timer)
        (should (= 1 asks))
        (let ((buffer-read-only t))
          (should-error (efrit-complete) :type 'user-error))))))

(provide 'test-handoff)
;;; test-handoff.el ends here
