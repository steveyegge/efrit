;;; test-do-handlers.el --- Tests for efrit-do-handlers -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;;; Commentary:
;; Tests for efrit-do-handlers.el tool handler functions.
;; Covers critical handlers: eval_sexp, shell_exec, todo_write, glob_files.

;;; Code:

(require 'ert)
(require 'efrit-test-sandbox-helpers)
(require 'json)

;; Add load paths for test
(add-to-list 'load-path (expand-file-name "../lisp" (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "../lisp/core" (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "../lisp/interfaces" (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "../lisp/tools" (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "../lisp/support" (file-name-directory load-file-name)))

(require 'efrit-common)
(require 'efrit-tool-inputs)
(require 'efrit-do-handlers)

;; The TODO struct, its efrit-do-todo-item-* aliases and the
;; efrit-do--current-todos alias all come from efrit-todo.el, loaded
;; by efrit-do-handlers.  A "mock" struct once defined here inside an
;; `unless' was still expanded at load time (cl-defstruct is a macro),
;; so it redefined the accessors as record accessors and the three
;; todo_write tests failed for days (found 2026-09-30).

;;; ============================================================
;;; Tests for efrit-do--validate-elisp
;;; ============================================================

(ert-deftest test-validate-elisp-valid-simple ()
  "Test validation of simple valid elisp."
  (let ((result (efrit-do--validate-elisp "(+ 1 2)")))
    (should (car result))
    (should (null (cdr result)))))

(ert-deftest test-validate-elisp-valid-complex ()
  "Test validation of complex valid elisp."
  (let ((result (efrit-do--validate-elisp "(let ((x 1)) (+ x 2))")))
    (should (car result))
    (should (null (cdr result)))))

(ert-deftest test-validate-elisp-invalid-unbalanced ()
  "Test validation catches unbalanced parens."
  (let ((result (efrit-do--validate-elisp "(+ 1 2")))
    (should-not (car result))
    (should (stringp (cdr result)))))

(ert-deftest test-validate-elisp-valid-with-trailing-chars ()
  "Test validation succeeds for expression with trailing chars.
Note: read-from-string only reads the first complete sexp,
so extra chars after are ignored (not a syntax error)."
  (let ((result (efrit-do--validate-elisp "(+ 1 2))")))
    (should (car result))))

(ert-deftest test-validate-elisp-nil-input ()
  "Test validation handles nil input."
  (let ((result (efrit-do--validate-elisp nil)))
    (should (null result))))

(ert-deftest test-validate-elisp-empty-string ()
  "Test validation of empty string."
  (let ((result (efrit-do--validate-elisp "")))
    (should-not (car result))))

;;; ============================================================
;;; Tests for efrit-do--handle-eval-sexp
;;; ============================================================

(ert-deftest test-handle-eval-sexp-valid-arithmetic ()
  "Test eval-sexp with valid arithmetic."
  (let ((result (efrit-do--handle-eval-sexp "(+ 1 2)")))
    (should (stringp result))
    (should (string-match-p "Executed" result))
    (should (string-match-p "Result" result))
    (should (string-match-p "3" result))))

(ert-deftest test-handle-eval-sexp-valid-string ()
  "Test eval-sexp returning a string."
  (let ((result (efrit-do--handle-eval-sexp "(format \"hello %s\" \"world\")")))
    (should (stringp result))
    (should (string-match-p "hello world" result))))

(ert-deftest test-handle-eval-sexp-syntax-error ()
  "Test eval-sexp with syntax error."
  (let ((result (efrit-do--handle-eval-sexp "(+ 1")))
    (should (stringp result))
    (should (string-match-p "Syntax Error" result))))

(ert-deftest test-handle-eval-sexp-runtime-error ()
  "Test eval-sexp with runtime error."
  (let ((result (efrit-do--handle-eval-sexp "(/ 1 0)")))
    (should (stringp result))
    (should (string-match-p "Error" result))))

(ert-deftest test-handle-eval-sexp-list-result ()
  "Test eval-sexp with list result."
  (let ((result (efrit-do--handle-eval-sexp "'(a b c)")))
    (should (stringp result))
    (should (string-match-p "Result" result))))

;;; ============================================================
;;; Tests for efrit-do--validate-shell-command
;;; ============================================================

(ert-deftest test-validate-shell-allowed-command ()
  "Test validation allows whitelisted commands."
  (let ((efrit-do-shell-security-enabled t))
    (dolist (cmd '("ls" "pwd" "date" "whoami" "echo hello" "git status"))
      (let ((result (efrit-do--validate-shell-command cmd)))
        (should (car result))))))

(ert-deftest test-validate-shell-blocked-command ()
  "Test validation blocks dangerous commands."
  (let ((efrit-do-shell-security-enabled t))
    (dolist (cmd '("rm file.txt" "sudo ls" "rmdir test" "chmod 777 file"))
      (let ((result (efrit-do--validate-shell-command cmd)))
        (should-not (car result))
        (should (stringp (cdr result)))))))

(ert-deftest test-validate-shell-blocked-patterns ()
  "Test validation blocks forbidden patterns.
Command substitution is blocked; plain chaining (&&, ;, |) is allowed
by design (see `efrit-do-forbidden-shell-patterns')."
  (let ((efrit-do-shell-security-enabled t))
    (dolist (cmd '("echo $(whoami)" "echo `date`" "echo ${HOME}"))
      (let ((result (efrit-do--validate-shell-command cmd)))
        (should-not (car result))))
    (dolist (cmd '("ls && echo ok" "ls ; echo ok" "ls | wc -l"))
      (should (car (efrit-do--validate-shell-command cmd))))))

(ert-deftest test-validate-shell-empty-command ()
  "Test validation rejects empty command."
  (let ((efrit-do-shell-security-enabled t))
    (let ((result (efrit-do--validate-shell-command "")))
      (should-not (car result))
      (should (string-match-p "Empty" (cdr result))))))

(ert-deftest test-validate-shell-long-command-allowed ()
  "There is no length cap; a long but whitelisted command passes."
  (let ((efrit-do-shell-security-enabled t))
    (should (car (efrit-do--validate-shell-command
                  (concat "echo " (make-string 250 ?a)))))))

(ert-deftest test-validate-shell-security-disabled ()
  "Test all commands allowed when security disabled."
  (let ((efrit-do-shell-security-enabled nil))
    (let ((result (efrit-do--validate-shell-command "rm -rf /")))
      (should (car result)))))

;;; ============================================================
;;; Tests for efrit-do--handle-shell-exec
;;; ============================================================

(ert-deftest test-handle-shell-exec-allowed ()
  "Test shell-exec with allowed command."
  (let ((efrit-do-shell-security-enabled t))
    (let ((result (efrit-do--handle-shell-exec "echo hello")))
      (should (stringp result))
      (should (string-match-p "Executed" result))
      (should (string-match-p "hello" result)))))

(ert-deftest test-handle-shell-exec-blocked ()
  "Without a shell grant the sandbox denies; with the sandbox off the
legacy whitelist blocks rm."
  (let ((efrit-sandbox-request-function nil)
        (efrit-sandbox--session-grants (make-hash-table :test 'equal))
        (efrit-sandbox--project-grants (make-hash-table :test 'equal))
        (efrit-sandbox--turn-state (make-hash-table :test (quote equal))))
    (should-error (efrit-do--handle-shell-exec "rm important.txt")
                  :type 'efrit-sandbox-denied))
  (let ((efrit-sandbox-enabled nil) (efrit-do-shell-security-enabled t))
    (let ((result (efrit-do--handle-shell-exec "rm important.txt")))
      (should (stringp result))
      (should (string-match-p "SECURITY" result))
      (should (string-match-p "blocked" result)))))

(ert-deftest test-handle-shell-exec-output-truncation ()
  "Test shell-exec truncates long output."
  (let ((efrit-do-shell-security-enabled t))
    ;; Generate output longer than 1000 chars
    (let ((result (efrit-do--handle-shell-exec "cat CLAUDE.md")))
      (should (stringp result))
      (when (> (length result) 1200)
        (should (string-match-p "truncated" result))))))

;;; ============================================================
;;; Tests for efrit-do--handle-run-program
;;; ============================================================

(defun test-run-program--input (&rest kv)
  (let ((h (make-hash-table :test 'equal)))
    (while kv (puthash (pop kv) (pop kv) h))
    h))

(ert-deftest test-handle-run-program-argv-stdin-exit-and-grant ()
  "run_program runs one program with an argv (no shell: `$x' stays
literal), feeds stdin, reports the exit code; the sandbox is asked about
the program name alone, so a grant on it covers the next call; a missing
program is an error result, not a signal."
  (skip-unless (executable-find "sh"))
  (let ((efrit-sandbox-request-function (lambda (_req) 'session))
        (efrit-sandbox--session-grants (make-hash-table :test 'equal))
        (efrit-sandbox--project-grants (make-hash-table :test 'equal))
        (efrit-sandbox--turn-state (make-hash-table :test 'equal))
        (efrit-sandbox-shell-refuse-emacs-equivalents nil)
        (asked nil))
    (progn
      (let ((efrit-sandbox-request-function (lambda (req) (push (efrit-sandbox-request-target req) asked) 'session)))
        (let ((result (efrit-do--handle-run-program
                       (test-run-program--input "program" "sh" "args" ["-c" "cat; echo \"$1\"; exit 3" "x" "$HOME"]
                                                "stdin" "from-stdin\n"))))
          (should (string-match-p "\\[Exit: 3\\]" result))
          (should (string-match-p "from-stdin" result))
          ;; the argv literal `$HOME' reached sh as the text, printed unexpanded
          (should (string-match-p "\n\\$HOME\n" result))
          (should (equal '((shell "sh")) asked)))
        ;; second call: the grant covers sh, no new prompt
        (setq asked nil)
        (efrit-do--handle-run-program (test-run-program--input "program" "sh" "args" ["-c" "true"]))
        (should (null asked))))
    (should (string-match-p "requires 'program'" (efrit-do--handle-run-program (test-run-program--input "args" ["x"]))))
    (should (string-match-p "array of strings" (efrit-do--handle-run-program (test-run-program--input "program" "sh" "args" [1]))))
    (should (string-match-p "not found" (efrit-do--handle-run-program
                                         (test-run-program--input "program" "efrit-no-such-program-xyz"))))
    ;; refused without a prompt when the sandbox denies
    (let ((efrit-sandbox-request-function nil))
      (clrhash efrit-sandbox--session-grants)
      (should-error (efrit-do--handle-run-program (test-run-program--input "program" "sh" "args" ["-c" "true"]))
                    :type 'efrit-sandbox-denied))))

;;; ============================================================
;;; Tests for efrit-do--handle-todo-write
;;; ============================================================

(ert-deftest test-handle-todo-write-basic ()
  "Test todo_write with basic todo list."
  (setq efrit-do--current-todos nil)
  (setq efrit-do--todo-counter 0)
  (let* ((todo1 (make-hash-table :test 'equal))
         (todo2 (make-hash-table :test 'equal))
         (input (make-hash-table :test 'equal)))
    (puthash "content" "First task" todo1)
    (puthash "status" "pending" todo1)
    (puthash "content" "Second task" todo2)
    (puthash "status" "in_progress" todo2)
    (puthash "todos" (vector todo1 todo2) input)
    (let ((result (efrit-do--handle-todo-write input)))
      (should (stringp result))
      (should (string-match-p "2 total" result))
      (should (= (length efrit-do--current-todos) 2)))))

(ert-deftest test-handle-todo-write-status-mapping ()
  "Test todo_write correctly maps status strings."
  (setq efrit-do--current-todos nil)
  (setq efrit-do--todo-counter 0)
  (let* ((todo1 (make-hash-table :test 'equal))
         (todo2 (make-hash-table :test 'equal))
         (todo3 (make-hash-table :test 'equal))
         (input (make-hash-table :test 'equal)))
    (puthash "content" "Pending task" todo1)
    (puthash "status" "pending" todo1)
    (puthash "content" "In progress task" todo2)
    (puthash "status" "in_progress" todo2)
    (puthash "content" "Completed task" todo3)
    (puthash "status" "completed" todo3)
    (puthash "todos" (vector todo1 todo2 todo3) input)
    (efrit-do--handle-todo-write input)
    (should (= (length efrit-do--current-todos) 3))
    ;; Check status mapping
    (let ((statuses (mapcar #'efrit-do-todo-item-status efrit-do--current-todos)))
      (should (member 'todo statuses))
      (should (member 'in-progress statuses))
      (should (member 'completed statuses)))))

(ert-deftest test-handle-todo-write-empty ()
  "Test todo_write with empty list."
  (setq efrit-do--current-todos '(dummy))  ; Start with something
  (setq efrit-do--todo-counter 1)
  (let ((input (make-hash-table :test 'equal)))
    (puthash "todos" (vector) input)
    (let ((result (efrit-do--handle-todo-write input)))
      (should (stringp result))
      (should (string-match-p "0 total" result))
      (should (= (length efrit-do--current-todos) 0)))))

(ert-deftest test-handle-todo-write-replaces-list ()
  "Test todo_write completely replaces existing list."
  (setq efrit-do--current-todos nil)
  (setq efrit-do--todo-counter 0)
  ;; First, create initial list
  (let* ((todo1 (make-hash-table :test 'equal))
         (input1 (make-hash-table :test 'equal)))
    (puthash "content" "Initial task" todo1)
    (puthash "status" "pending" todo1)
    (puthash "todos" (vector todo1) input1)
    (efrit-do--handle-todo-write input1))
  (should (= (length efrit-do--current-todos) 1))
  ;; Now replace with new list
  (let* ((todo2 (make-hash-table :test 'equal))
         (todo3 (make-hash-table :test 'equal))
         (input2 (make-hash-table :test 'equal)))
    (puthash "content" "New task 1" todo2)
    (puthash "status" "pending" todo2)
    (puthash "content" "New task 2" todo3)
    (puthash "status" "completed" todo3)
    (puthash "todos" (vector todo2 todo3) input2)
    (efrit-do--handle-todo-write input2))
  (should (= (length efrit-do--current-todos) 2))
  ;; Check content is from new list
  (let ((contents (mapcar #'efrit-do-todo-item-content efrit-do--current-todos)))
    (should (member "New task 1" contents))
    (should (member "New task 2" contents))
    (should-not (member "Initial task" contents))))

(ert-deftest test-handle-todo-write-current-task-reported ()
  "Test todo_write reports current in-progress task."
  (setq efrit-do--current-todos nil)
  (setq efrit-do--todo-counter 0)
  (let* ((todo1 (make-hash-table :test 'equal))
         (todo2 (make-hash-table :test 'equal))
         (input (make-hash-table :test 'equal)))
    (puthash "content" "Done task" todo1)
    (puthash "status" "completed" todo1)
    (puthash "content" "Working on this" todo2)
    (puthash "status" "in_progress" todo2)
    (puthash "todos" (vector todo1 todo2) input)
    (let ((result (efrit-do--handle-todo-write input)))
      (should (string-match-p "Current task" result))
      (should (string-match-p "Working on this" result)))))

;;; ============================================================
;;; Tests for efrit-do--handle-glob-files
;;; ============================================================

(defconst test-do-handlers--checkout
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The checkout: glob_files resolves a relative pattern against the project root.")

(ert-deftest test-handle-glob-files-returns-string ()
  "Test glob_files returns a string, not a symbol.
This is a regression test for ef-lwj where paren imbalance caused
the function to return 'efrit-do--handle-request-user-input instead."
  (let* ((efrit-project-root test-do-handlers--checkout)
         (input (make-hash-table :test 'equal)))
    (puthash "pattern" "lisp/core" input)
    (puthash "extension" "el" input)
    (let ((result (efrit-do--handle-glob-files input)))
      (should (stringp result))
      (should-not (symbolp result))
      (should (string-match-p "\\[Found" result)))))

(ert-deftest test-handle-glob-files-missing-pattern ()
  "Test glob_files error on missing pattern."
  (let* ((input (make-hash-table :test 'equal)))
    (puthash "extension" "el" input)
    (let ((result (efrit-do--handle-glob-files input)))
      (should (stringp result))
      (should (string-match-p "Error" result)))))

(ert-deftest test-handle-glob-files-defaults-extension ()
  "Test glob_files defaults extension to '*' (all files)."
  (let* ((efrit-project-root test-do-handlers--checkout)
         (input (make-hash-table :test 'equal)))
    (puthash "pattern" "lisp/core" input)
    ;; No extension provided - should default to "*"
    (let ((result (efrit-do--handle-glob-files input)))
      (should (stringp result))
      (should (string-match-p "\\[Found" result)))))

;;; ============================================================
;;; Tests for helper functions
;;; ============================================================

(ert-deftest test-validate-hash-table-valid ()
  "Test validate-hash-table with valid input."
  (let ((ht (make-hash-table :test 'equal)))
    (should (null (efrit-do--validate-hash-table ht "test_tool")))))

(ert-deftest test-validate-hash-table-invalid ()
  "Test validate-hash-table with invalid input."
  (should (stringp (efrit-do--validate-hash-table nil "test_tool")))
  (should (stringp (efrit-do--validate-hash-table "string" "test_tool")))
  (should (stringp (efrit-do--validate-hash-table '(a b) "test_tool"))))

(ert-deftest test-validate-required-present ()
  "Test validate-required with present field."
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "field" "value" ht)
    (should (null (efrit-do--validate-required ht "test_tool" "field")))))

(ert-deftest test-validate-required-missing ()
  "Test validate-required with missing field."
  (let ((ht (make-hash-table :test 'equal)))
    (should (stringp (efrit-do--validate-required ht "test_tool" "field")))))

(ert-deftest test-validate-required-empty-string ()
  "Test validate-required with empty string value."
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "field" "" ht)
    (should (stringp (efrit-do--validate-required ht "test_tool" "field")))))

(ert-deftest test-extract-fields-basic ()
  "Test extract-fields with basic fields."
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "name" "value1" ht)
    (puthash "count" 42 ht)
    (let ((result (efrit-do--extract-fields ht '("name" "count"))))
      (should (= (length result) 2))
      (should (equal (alist-get 'name result) "value1"))
      (should (equal (alist-get 'count result) 42)))))

(ert-deftest test-extract-fields-with-transform ()
  "Test extract-fields with transformation function."
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "items" [1 2 3] ht)
    (let ((result (efrit-do--extract-fields
                   ht `(("items" . ,#'efrit-do--vector-to-list)))))
      (should (equal (alist-get 'items result) '(1 2 3))))))

(ert-deftest test-extract-fields-skips-nil ()
  "Test extract-fields skips nil values."
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "present" "value" ht)
    ;; "missing" is not in hash table
    (let ((result (efrit-do--extract-fields ht '("present" "missing"))))
      (should (= (length result) 1))
      (should (null (alist-get 'missing result))))))

(ert-deftest test-vector-to-list ()
  "Test vector-to-list conversion."
  (should (equal (efrit-do--vector-to-list [1 2 3]) '(1 2 3)))
  (should (equal (efrit-do--vector-to-list '(a b c)) '(a b c)))
  (should (equal (efrit-do--vector-to-list []) nil)))

;;; ============================================================
;;; Tests for efrit-do--handle-request-user-input (ef-dcn)
;;; ============================================================

(require 'efrit-repl-session)
(require 'efrit-repl-loop)

(ert-deftest test-request-user-input-repl-path ()
  "Test request_user_input works in the REPL loop path (ef-dcn).
The REPL loop binds `efrit-repl-loop--tool-session' around tool
dispatch; the handler must store the question on the REPL session
instead of requiring an active efrit-do session."
  (let* ((session (efrit-repl-session-create temporary-file-directory))
         (input (make-hash-table :test 'equal)))
    (puthash "question" "Which file?" input)
    (puthash "options" ["a.el" "b.el"] input)
    (let ((result (let ((efrit-repl-loop--tool-session session))
                    (efrit-do--handle-request-user-input input))))
      (should (string-match-p "\\[WAITING-FOR-USER\\]" result))
      (should (string-match-p "Which file\\?" result))
      (let ((pending (efrit-repl-session-pending-question session)))
        (should pending)
        (should (equal (car pending) "Which file?"))
        (should (equal (cadr pending) '("a.el" "b.el")))))))

(ert-deftest test-request-user-input-no-session-errors ()
  "Test request_user_input still errors without any session."
  (let ((input (make-hash-table :test 'equal)))
    (puthash "question" "Q?" input)
    (let ((result (efrit-do--handle-request-user-input input)))
      (should (string-match-p "requires an active session" result)))))

(ert-deftest test-repl-loop-end-turn-waiting-for-user ()
  "Test the REPL loop leaves the session in waiting state (ef-dcn).
A turn that pauses on request_user_input must end in `waiting', not
`idle', so the next input is routed as the answer."
  (let ((session (efrit-repl-session-create temporary-file-directory)))
    (puthash (efrit-repl-session-id session) (list session nil 1)
             efrit-repl-loop--active)
    (efrit-repl-loop--end-turn session "waiting-for-user")
    (should (eq (efrit-repl-session-status session) 'waiting))))

;;; ============================================================
;;; Tests for the eval_sexp synchronous-input guard (ef-bdg)
;;; ============================================================

(ert-deftest test-eval-sexp-blocks-read-string ()
  "Test eval_sexp rejects read-string instead of freezing Emacs (ef-bdg)."
  (let ((efrit-tools-block-interactive-input t))
    (let ((result (efrit-tools-eval-sexp "(read-string \"color? \")")))
      (should (string-match-p "blocked in eval_sexp" result))
      (should (string-match-p "request_user_input" result)))))

(ert-deftest test-eval-sexp-blocks-y-or-n-p ()
  "Test eval_sexp rejects y-or-n-p instead of freezing Emacs (ef-bdg)."
  (let ((efrit-tools-block-interactive-input t))
    (let ((result (efrit-tools-eval-sexp "(y-or-n-p \"proceed? \")")))
      (should (string-match-p "blocked in eval_sexp" result)))))

(ert-deftest test-eval-sexp-guard-restores-functions ()
  "Test the input guard restores original definitions after eval."
  (let ((efrit-tools-block-interactive-input t)
        (orig (symbol-function 'read-string)))
    (efrit-tools-eval-sexp "(read-string \"x\")")
    (should (eq (symbol-function 'read-string) orig))
    ;; Also restored after a non-input error mid-eval
    (efrit-tools-eval-sexp "(error \"boom\")")
    (should (eq (symbol-function 'read-string) orig))))

(ert-deftest test-eval-sexp-guard-allows-normal-eval ()
  "Test normal evaluation is unaffected by the input guard."
  (let ((efrit-tools-block-interactive-input t))
    (should (equal (efrit-tools-eval-sexp "(+ 1 2)") "3"))))

(ert-deftest test-eval-sexp-guard-lets-timed-waits-through ()
  "A read bounded by a timeout is a pause, not a prompt: `sit-for' (which
is `read-event' with SECONDS) runs under the guard; a bare `read-event'
is still refused.  2026-11-12: `(sit-for 2)' in a use-package :config
reached by a reload from an eval was refused, and the block aborted."
  (let ((efrit-tools-block-interactive-input t)
        (calls nil))
    ;; in batch, sit-for sleeps; stub read-event's real definition under
    ;; the guard's to see the arguments reach it
    (cl-letf* ((real (symbol-function 'read-event))
               ((symbol-function 'read-event)
                (lambda (&rest args) (push args calls) nil)))
      (ignore real)
      (should (equal "t" (efrit-tools-eval-sexp "(progn (read-event nil t 0.01) t)")))
      (should (equal '(nil t 0.01) (car calls)))
      (should (string-match-p "blocked in eval_sexp" (efrit-tools-eval-sexp "(read-event)")))
      (should (string-match-p "blocked in eval_sexp" (efrit-tools-eval-sexp "(read-event \"key? \")")))
      (should (string-match-p "blocked in eval_sexp" (efrit-tools-eval-sexp "(read-char nil nil 0)")))
      (should (= 1 (length calls))))
    ;; the real thing: sit-for itself completes
    (should (equal "\"done\"" (efrit-tools-eval-sexp "(progn (sit-for 0.01) \"done\")")))))

(ert-deftest test-format-file-list-reaches-the-handler-through-dispatch ()
  "format_file_list takes its input as `content'.  Dispatched as an input
string until 0.34.1, which the dispatcher extracts only from
expr/expression/code/command, every call failed with \"requires input
parameter\".  The whole path, as the model's call takes it."
  (require 'efrit-do-dispatch)
  (let ((input (make-hash-table :test 'equal)))
    (puthash "content" "lisp/a.el\nlisp/b.el" input)
    (let ((out (efrit-do--dispatch-tool "format_file_list" input nil)))
      (should (string-match-p "Formatted file list" out))
      (should (string-match-p "lisp/a.el" out))
      (should (string-match-p "lisp/b.el" out))
      (should-not (string-match-p "requires input parameter" out))))
  ;; a bare string still works; a missing content is a plain error text
  (should (string-match-p "x.el" (efrit-do--handle-format-file-list "x.el")))
  (should (string-match-p "needs content" (efrit-do--handle-format-file-list (make-hash-table :test 'equal)))))

(ert-deftest test-read-buffer-is-a-visible-tool-with-line-ranges ()
  "read_buffer is offered to the model and takes a line range; the whole
buffer when none; the text goes through the sandbox's buffer check."
  (require 'efrit-do-dispatch)
  (require 'efrit-tool-spec)
  (should-not (efrit-tool-spec-hidden (efrit-tool-spec-get "read_buffer")))
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\n")
    (let ((efrit-sandbox-enabled nil)
          (input (make-hash-table :test 'equal)))
      (puthash "buffer" (buffer-name) input)
      (puthash "start_line" 2 input)
      (puthash "end_line" 3 input)
      (let ((out (efrit-do--dispatch-tool "read_buffer" input nil)))
        (should (string-match-p "lines 2-3 of 4" out))
        (should (string-match-p "two\ntwo\\|two\nthree" out))
        (should-not (string-match-p "one" out))
        (should-not (string-match-p "four" out)))
      (remhash "start_line" input) (remhash "end_line" input)
      (should (string-match-p "lines 1-4 of 4" (efrit-do--dispatch-tool "read_buffer" input nil)))
      (puthash "buffer" "*no such buffer zz*" input)
      (should (string-match-p "no buffer named" (efrit-do--dispatch-tool "read_buffer" input nil))))))

(ert-deftest test-read-buffer-refresh-reverts-a-buffer-with-no-edits ()
  "With refresh, read_buffer reverts the buffer from its file when the file
changed on disk and the buffer holds no unsaved edits.  A buffer with
unsaved edits is left as it is, and the header says so."
  (require 'efrit-do-dispatch)
  (let* ((create-lockfiles nil)
         (file (make-temp-file "efrit-refresh-" nil ".txt" "old text\n"))
         (buf (find-file-noselect file))
         (efrit-sandbox-enabled nil)
         (input (make-hash-table :test 'equal))
         (change (lambda (text seconds)
                   (write-region text nil file nil 'silent)
                   (set-file-times file (time-add (current-time) seconds)))))
    (unwind-protect
        (progn
          (puthash "buffer" (buffer-name buf) input)
          (puthash "refresh" t input)
          (funcall change "new text\n" 5)
          (let ((out (efrit-do--dispatch-tool "read_buffer" input nil)))
            (message "after a change on disk: %s" out)
            (should (string-match-p "new text" out))
            (should (string-match-p "refreshed from the file" out)))
          (with-current-buffer buf (goto-char (point-max)) (insert "my edit\n"))
          (funcall change "newer text\n" 10)
          (let ((out (efrit-do--dispatch-tool "read_buffer" input nil)))
            (message "with unsaved edits: %s" out)
            (should (string-match-p "my edit" out))
            (should-not (string-match-p "newer text" out))
            (should (string-match-p "unsaved edits" out))))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf)
      (delete-file file))))

(provide 'test-do-handlers)

;;; test-do-handlers.el ends here
