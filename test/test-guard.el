;;; test-guard.el --- a turn going round is told once -*- lexical-binding: t; -*-

;;; Commentary:
;; efrit-guard counts a turn's tool calls (failures by signature, edits
;; by file) and arms one redirect when the counts say the turn is going
;; round.  These tests drive the counter directly and through the loop
;; engine with stubbed API and tools.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-guard)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-do)

(defun test-guard--input (&rest pairs)
  (let ((h (make-hash-table :test 'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) h))
    h))

(ert-deftest test-guard-signature-forgets-positions-and-paths ()
  "Two failures that differ only in a line number or a path share a
signature; two that differ in another number (an exit status, a
count) do not."
  (should (equal (efrit-guard-signature "[Error executing (foo): void-variable nme at /tmp/a.el line 12]")
                 (efrit-guard-signature "[Error executing (foo): void-variable nme at /home/x/b.el line 40]")))
  (should (equal (efrit-guard-signature "a.el:12:3: Error: unbalanced parens")
                 (efrit-guard-signature "b.el:40:1: Error: unbalanced parens")))
  (should-not (equal (efrit-guard-signature "Error: void-variable nme")
                     (efrit-guard-signature "Error: wrong-type-argument stringp")))
  ;; other numbers stay: exit codes and counts tell failures apart
  (should-not (equal (efrit-guard-signature "Error: exit status 2")
                     (efrit-guard-signature "Error: exit status 127")))
  (should-not (equal (efrit-guard-signature "FAIL test-x: expected 3, got 4")
                     (efrit-guard-signature "FAIL test-x: expected 3, got 5")))
  ;; the failure line is found below a success line
  (should (string-match-p "FAIL" (efrit-guard-signature "ran 3 tests\nFAIL test-x: expected 1"))))

(ert-deftest test-guard-file-expands-relative-paths ()
  "A relative path and its absolute form count as one file; a buffer
counts by name; a read is not an edit."
  (let ((root (make-temp-file "efrit-guard-root" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-tool--get-project-root) (lambda () root)))
          (let ((id "guard-files"))
            (efrit-guard-reset id)
            (efrit-guard-note-call id "edit_file" (test-guard--input "path" "a.el") "ok" nil)
            (efrit-guard-note-call id "edit_file" (test-guard--input "path" (expand-file-name "a.el" root)) "ok" nil)
            (efrit-guard-note-call id "edit_buffer" (test-guard--input "buffer" "*scratch*") "ok" nil)
            (efrit-guard-note-call id "read_file" (test-guard--input "path" "a.el") "text" nil)
            (let ((s (efrit-guard-signals id)))
              (should (= 2 (plist-get s :churn)))
              (should (equal (expand-file-name "a.el" root) (plist-get s :file))))
            (efrit-guard-reset id)))
      (delete-directory root t))))

(ert-deftest test-guard-signals-count-repeats-and-churn ()
  "Calls, failures, repeated failures and the most-edited file are counted."
  (let ((id "guard-1"))
    (efrit-guard-reset id)
    (dotimes (_ 3) (efrit-guard-note-call id "read_file" (test-guard--input "path" "a.el") "text" nil))
    (dotimes (_ 4) (efrit-guard-note-call id "edit_file" (test-guard--input "path" "/p/a.el") "ok" nil))
    (efrit-guard-note-call id "edit_file" (test-guard--input "path" "/p/b.el") "ok" nil)
    (efrit-guard-note-call id "run_ert" (test-guard--input "pattern" "x") "FAIL test-x line 3" t)
    (efrit-guard-note-call id "run_ert" (test-guard--input "pattern" "x") "FAIL test-x line 9" t)
    (efrit-guard-note-call id "shell_exec" (test-guard--input "command" "make") "Error: exit status 2" t)
    (let ((s (efrit-guard-signals id)))
      (should (= 11 (plist-get s :calls)))
      (should (= 3 (plist-get s :errors)))
      (should (= 1 (plist-get s :repeats)))
      (should (= 4 (plist-get s :churn)))
      (should (equal "/p/a.el" (plist-get s :file))))
    (let ((digest (efrit-guard-digest id)))
      (should (string-match-p "run_ert 2 (2 failed)" digest))
      (should (string-match-p "/p/a.el 4 times" digest))
      (should (string-match-p "run_ert x, 2 times" digest))
      (should (string-match-p "Last failures:" digest)))
    (efrit-guard-reset id)
    (should (equal "No tool calls." (efrit-guard-digest id)))))

(ert-deftest test-guard-nonzero-exit-is-a-failure ()
  "run_program reports a program that ran and exited non-zero as an ok
result; to the loop detector that call failed, and three of the same
line are one repeat (2026-12-09 live: `false' x3 counted as successes)."
  (let ((id "guard-exit"))
    (efrit-guard-reset id)
    (dotimes (_ 3)
      (efrit-guard-note-call id "run_program" (test-guard--input "program" "false")
                             "\n[Ran: false]\n[Exit: 1]\n[Duration: 0.01s]\n[Output: \nProcess efrit-run exited abnormally with code 1\n]" nil))
    (efrit-guard-note-call id "run_program" (test-guard--input "program" "true")
                           "\n[Ran: true]\n[Exit: 0]\n[Duration: 0.01s]\n[Output: ]" nil)
    (let ((s (efrit-guard-signals id)))
      (should (= 4 (plist-get s :calls)))
      (should (= 3 (plist-get s :errors)))
      (should (= 2 (plist-get s :repeats))))
    (should (string-match-p "run_program 4 (3 failed)" (efrit-guard-digest id)))
    (efrit-guard-reset id)))

(ert-deftest test-guard-going-round-needs-min-calls-then-one-signal ()
  "Under `efrit-guard-min-calls' nothing is going round; past it, one
repeated failure, `efrit-guard-errors' failures, or `efrit-guard-churn'
edits to one file each mean it is."
  (let ((efrit-guard-min-calls 18) (efrit-guard-errors 8) (efrit-guard-churn 4))
    (should-not (efrit-guard-going-round-p '(:calls 17 :errors 17 :repeats 10 :churn 9)))
    (should-not (efrit-guard-going-round-p '(:calls 30 :errors 2 :repeats 0 :churn 3)))
    (should (efrit-guard-going-round-p '(:calls 18 :errors 2 :repeats 1 :churn 0)))
    (should (efrit-guard-going-round-p '(:calls 18 :errors 8 :repeats 0 :churn 0)))
    (should (efrit-guard-going-round-p '(:calls 18 :errors 0 :repeats 0 :churn 4 :file "a")))))

(ert-deftest test-guard-redirect-is-armed-once-and-rides-the-prompt ()
  "The check arms the redirect once: it is in the prompt section until
the next check, which takes it down; a second going-round round does
not arm it again.  A note and an event say so."
  (let ((id "guard-2") (events nil) (notes nil)
        (efrit-guard-min-calls 3) (efrit-guard-errors 2))
    (efrit-guard-reset id)
    (let ((l1 (lambda (e) (push (alist-get :counts e) events)))
          (l2 (lambda (e) (push (alist-get :text e) notes))))
      (efrit-subscribe 'guard-redirect l1)
      (efrit-subscribe 'note l2)
      (unwind-protect
          (progn
            (should-not (efrit-guard-check id))
            (should-not (efrit-guard-prompt-section id))
            (dotimes (_ 3) (efrit-guard-note-call id "shell_exec" (test-guard--input "command" "make") "Error: exit status 2" t))
            (let ((text (efrit-guard-check id)))
              (should (string-match-p "3 calls; 3 failed, 2 of them the same failure again" text))
              (should (string-match-p "Do not stop" text)))
            (should (string-match-p "PROCESS CHECK" (efrit-guard-prompt-section id)))
            (should (= 1 (length events)))
            (should (cl-some (lambda (n) (string-match-p "going round" n)) notes))
            ;; the next round: delivered, taken down, not armed again
            (dotimes (_ 3) (efrit-guard-note-call id "shell_exec" (test-guard--input "command" "make") "Error: exit status 2" t))
            (should-not (efrit-guard-check id))
            (should-not (efrit-guard-prompt-section id))
            (should (= 1 (length events)))
            ;; a new turn starts clean
            (efrit-guard-reset id)
            (should-not (efrit-guard-prompt-section id)))
        (efrit-unsubscribe 'guard-redirect l1)
        (efrit-unsubscribe 'note l2)))))

(ert-deftest test-guard-disabled-arms-nothing ()
  (let ((id "guard-3") (efrit-guard-enabled nil) (efrit-guard-min-calls 1))
    (efrit-guard-reset id)
    (efrit-guard-note-call id "shell_exec" (test-guard--input "command" "make") "Error: x" t)
    (efrit-guard-note-call id "shell_exec" (test-guard--input "command" "make") "Error: x" t)
    (should-not (efrit-guard-check id))
    (should-not (efrit-guard-prompt-section id))))

(ert-deftest test-guard-loop-counts-tool-results-and-prompts-the-redirect ()
  "Through the REPL loop: every executed tool is counted; past the
threshold the system prompt of the next request carries the redirect,
and the one after does not."
  (let* ((session (efrit-repl-session-create))
         (id (efrit-repl-session-id session))
         (efrit-review-enabled nil)
         (efrit-guard-min-calls 2) (efrit-guard-errors 2)
         (prompts nil)
         (uses (lambda (n)
                 (let ((h (make-hash-table :test 'equal)) (in (make-hash-table :test 'equal)))
                   (puthash "command" "make" in)
                   (puthash "type" "tool_use" h) (puthash "id" (format "t%d" n) h)
                   (puthash "name" "shell_exec" h) (puthash "input" in h) h)))
         (text (lambda (s) (let ((h (make-hash-table :test 'equal)))
                             (puthash "type" "text" h) (puthash "text" s h) h)))
         (response (lambda (content stop)
                     (let ((r (make-hash-table :test 'equal)))
                       (puthash "content" content r) (puthash "stop_reason" stop r) r)))
         (responses (list (funcall response (vector (funcall uses 1) (funcall uses 2)) "tool_use")
                          (funcall response (vector (funcall uses 3)) "tool_use")
                          (funcall response (vector (funcall text "done")) "end_turn"))))
    (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
               (lambda (_session _messages callback)
                 (push (efrit-repl-loop--system-prompt id) prompts)
                 (funcall callback (pop responses) nil)))
              ((symbol-function 'efrit-do--execute-tool-string)
               (lambda (_item) "Error: exit status 2"))
              ((symbol-function 'efrit-agent-set-status) #'ignore))
      (unwind-protect
          (progn
            (efrit-repl-continue session "go")
            (should (eq 'idle (efrit-repl-session-status session)))
            (setq prompts (nreverse prompts))
            (should (= 3 (length prompts)))
            ;; request 1: nothing counted yet; request 2: after two
            ;; failed calls, the redirect; request 3: taken down again
            (should-not (string-match-p "PROCESS CHECK" (nth 0 prompts)))
            (should (string-match-p "PROCESS CHECK" (nth 1 prompts)))
            (should (string-match-p "2 calls; 2 failed, 1 of them the same failure again" (nth 1 prompts)))
            (should-not (string-match-p "PROCESS CHECK" (nth 2 prompts)))
            (should (= 3 (plist-get (efrit-guard-signals id) :calls))))
        (clrhash efrit-repl-loop--active)
        (efrit-guard-reset id)))))

(provide 'test-guard)
;;; test-guard.el ends here
