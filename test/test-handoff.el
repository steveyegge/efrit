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
          (let ((l (lambda (e) (push e events))))
            (efrit-subscribe 'handoff l)
            (unwind-protect
                (with-current-buffer buf (efrit-handoff))
              (efrit-unsubscribe 'handoff l)))
          (should (string-match-p "USER:" asked))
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

(ert-deftest test-handoff-fork-copies-the-history-into-a-new-agent ()
  (let* ((buf (test-handoff--session-with-history))
         (session (buffer-local-value 'efrit-agent--repl-session buf))
         (new nil))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-agent-display) #'ignore))
          (setq new (with-current-buffer buf (efrit-fork "try-b")))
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
            (should (string-match-p "fix the bug in a.el" (buffer-string)))))
      (when (buffer-live-p new) (kill-buffer new))
      (kill-buffer buf))))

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

(provide 'test-handoff)
;;; test-handoff.el ends here
