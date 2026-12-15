;;; test-followup-E.el --- B9 items: eval tool name, whole form in the prompt, nested members, json-bool -*- lexical-binding: t; -*-

;;; Commentary:

;; One test per behaviour change of fix batch 3, group E:
;;
;; - B9.3  `efrit-sandbox-eval-form' takes the calling tool's name; the
;;         prompt and the edited-input key carry it; the lisp-dev tools
;;         pass theirs.
;; - B9.19 the sandbox menu edits and shows the whole form when the
;;         request carries it in its `input' slot; the heading still
;;         shows the cut detail.
;; - B9.4  the dispatcher checks the declared members of each element
;;         of an object array (todos[], changes[], stubs[], annotations[]).
;; - B9.31 info_lookup's `exact' and buffer_info's `commands' read every
;;         JSON false the transports and the model produce.
;;
;; Every test fails on the code before the change.  Temp directories
;; stand in for the project and the data directory; no network, no
;; user files.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sandbox)
(require 'efrit-sandbox-eval)
(require 'efrit-sandbox-ui)
(require 'efrit-tool-lisp-dev)
(require 'efrit-do-dispatch)
(require 'efrit-do-handlers)
(require 'efrit-tool-contract)
(require 'efrit-tool-edit-buffer)
(require 'efrit-emacs-index)

(defvar efrit-project-root)
(defvar efrit-data-directory)

;;;; Harness

(defmacro test-fe--in-project (&rest body)
  "BODY with a fresh temp project as the sandbox root and clean tables.
The sandbox is on; the prompt function is nil (deny) until a test binds
its own."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "efrit-fe-" t))))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-fe-data-" t)))
          (efrit-project-root root)
          (default-directory root)
          (efrit-sandbox-enabled t)
          (efrit-sandbox-default-project-grants '(read))
          (efrit-sandbox-request-function nil)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal)))
     (unwind-protect (progn ,@body)
       (ignore-errors (delete-directory efrit-data-directory t))
       (ignore-errors (delete-directory root t)))))

(defun test-fe--request (cap target tool detail &optional input)
  "A sandbox request for the UI tests; INPUT is the whole form when DETAIL is cut."
  (efrit-sandbox-request-create :cap cap :target target :tool tool :detail detail :input input))

(defun test-fe--hash (&rest kv)
  "A string-keyed hash table from the KEY VALUE pairs KV."
  (let ((h (make-hash-table :test 'equal)))
    (while kv (puthash (pop kv) (pop kv) h))
    h))

(defun test-fe--tool-item (name &rest kv)
  "A tool_use item for tool NAME whose input holds KV."
  (test-fe--hash "id" (format "t-%s" name) "name" name "input" (apply #'test-fe--hash kv)))

(defun test-fe--problem (tool &rest kv)
  "The error text `efrit-do--normalize-tool-input' gives TOOL's input KV, or nil."
  (cdr (efrit-do--normalize-tool-input tool (apply #'test-fe--hash kv))))

(defvar test-fe-ran nil
  "Set by the command below when it ran.")

(defun test-fe-set-ran ()
  "A command whose only effect is observable."
  (interactive)
  (setq test-fe-ran t))

;;;; B9.3: the eval names the calling tool

(ert-deftest test-followup-e-eval-form-names-the-calling-tool-at-the-prompt ()
  "The request the prompt sees carries the tool `efrit-sandbox-eval-form'
was called for, \"eval_sexp\" when none; so does the denial of a form
the inspector refuses."
  (test-fe--in-project
    (let* ((seen nil)
           (efrit-sandbox-request-function (lambda (req) (push req seen) nil)))
      (should-error (efrit-sandbox-eval-form '(+ 1 2) nil "run_ert") :type 'efrit-sandbox-denied)
      (should (equal "run_ert" (efrit-sandbox-request-tool (car seen))))
      (should (eq 'elisp (efrit-sandbox-request-cap (car seen))))
      (should-error (efrit-sandbox-eval-form '(+ 1 2)) :type 'efrit-sandbox-denied)
      (should (equal "eval_sexp" (efrit-sandbox-request-tool (car seen)))))
    ;; the inspector's refusal names the tool too
    (let* ((efrit-sandbox-request-function (lambda (_req) 'session))
           (err (should-error (efrit-sandbox-eval-form '(load "x.el") nil "probe_command")
                              :type 'efrit-sandbox-denied)))
      (should (equal "probe_command" (efrit-sandbox-request-tool (cadr err)))))))

(ert-deftest test-followup-e-eval-form-reads-the-edited-form-under-the-same-tool ()
  "An edited form is stored under the request's tool and read back
under the same name: the edit is what runs, once, and not the model's
form.  A mismatch between the two names would run the model's form and
ignore the user's edit without a word."
  (test-fe--in-project
    (let ((efrit-sandbox-request-function
           (lambda (req)
             (setf (efrit-sandbox-request-edited req) "(* 6 7)")
             'session)))
      (should (= 42 (efrit-sandbox-eval-form '(+ 1 1) nil "run_ert")))
      ;; the edit applied to that run only: the grant was narrowed to once
      (should-not (efrit-sandbox-allowed-p 'elisp t efrit-project-root))
      ;; nothing is left over for the next call of another tool
      (should-not (efrit-sandbox-take-edited-input "run_ert"))
      (should-not (efrit-sandbox-take-edited-input "eval_sexp")))))

(ert-deftest test-followup-e-lisp-dev-tools-ask-under-their-own-names ()
  "load_project_file, run_ert, reproduce_command and probe_command ask
for the `elisp' capability as themselves, not as eval_sexp."
  (test-fe--in-project
    (with-temp-file (expand-file-name "fe-lib.el" root)
      (insert ";;; fe-lib.el -*- lexical-binding: t; -*-\n(provide 'fe-lib)\n"))
    (eval '(ert-deftest test-fe-ert-fixture () (should t)) t)
    (setq test-fe-ran nil)
    (unwind-protect
        (let* ((asked nil)
               (efrit-sandbox-request-function
                (lambda (req) (push (efrit-sandbox-request-tool req) asked) nil)))
          (cl-letf (((symbol-function 'efrit-sandbox-check-buffer) #'ignore))
            (should-error (efrit-tool-load-project-file '((path . "fe-lib.el")))
                          :type 'efrit-sandbox-denied)
            (should-error (efrit-tool-run-ert '((selector . "\\`test-fe-ert-fixture\\'")))
                          :type 'efrit-sandbox-denied)
            (should-error (efrit-tool-reproduce-command '((command . "test-fe-set-ran")))
                          :type 'efrit-sandbox-denied)
            (should-error (efrit-tool-probe-command '((command . "test-fe-set-ran") (text . "")))
                          :type 'efrit-sandbox-denied))
          (should (equal '("load_project_file" "run_ert" "reproduce_command" "probe_command")
                         (reverse asked)))
          (should-not test-fe-ran)
          (should-not (featurep 'fe-lib)))
      (ert-delete-test 'test-fe-ert-fixture)
      (setq features (delq 'fe-lib features)))))

;;;; B9.19: the whole form reaches the prompt's edit and details views

(ert-deftest test-followup-e-sandbox-ui-edits-the-whole-form-when-the-request-carries-it ()
  "With the whole form in the request's `input', `e' is offered on a cut
detail and the editor opens on the whole form; what the user keeps is
the request's edited text.  Without the input, a cut detail still
cannot be edited."
  (let* ((whole "(progn\n  (foo)\n  (bar)\n  (baz))")
         (cut (concat "(progn\n  (foo)" "\n… [19 more chars]"))
         (req (test-fe--request 'elisp t "eval_sexp" cut whole))
         (efrit-sandbox-ui--request req)
         (efrit-sandbox-ui--answer 'pending)
         (efrit-sandbox-ui--depth nil)
         (edits nil) (chosen 'none))
    (should (efrit-sandbox-ui--editable-p))
    (should-not (efrit-sandbox-ui--open-detail-cut-p))
    (should-not (string-match-p "cut short" (efrit-sandbox-ui--edit-label)))
    (cl-letf (((symbol-function 'efrit-edit-in-buffer)
               (lambda (text &rest _) (push text edits) (concat text " ; edited")))
              ((symbol-function 'efrit-sandbox-ui--choose) (lambda (answer) (setq chosen answer))))
      (efrit-sandbox-ui-edit-then-allow)
      (should (equal (list whole) edits))
      (should (eq 'once chosen))
      (should (equal (concat whole " ; edited") (efrit-sandbox-request-edited req))))
    ;; the same cut detail with nothing behind it: still no edit
    (let ((efrit-sandbox-ui--request (test-fe--request 'elisp t "eval_sexp" cut)))
      (should (efrit-sandbox-ui--open-detail-cut-p))
      (should (string-match-p "cut short" (efrit-sandbox-ui--edit-label))))))

(ert-deftest test-followup-e-sandbox-ui-details-show-the-whole-form-and-the-heading-the-cut ()
  "`?', `y' and `b' work on the whole form; the menu heading keeps the
cut detail with its note; the in-menu `?' view is capped at
`efrit-sandbox-ui-details-view-lines' and points at `b'."
  (let* ((lines (cl-loop for i from 1 to 40 collect (format "  (step-%d)" i)))
         (whole (concat "(progn\n" (string-join lines "\n") ")"))
         (cut (concat "(progn\n  (step-1)" "\n… [500 more chars]"))
         (req (test-fe--request 'elisp t "eval_sexp" cut whole))
         (efrit-sandbox-ui--request req)
         (efrit-sandbox-ui--details-shown nil)
         (efrit-sandbox-ui-details-view-lines 5)
         (root (file-name-as-directory (make-temp-file "efrit-fe-ui-" t))))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-sandbox-project-root) (lambda () root))
                  ((symbol-function 'efrit-sandbox-grants) (lambda (&rest _) nil)))
          (let ((full (substring-no-properties (efrit-sandbox-ui--details-text req))))
            (should (string-match-p "(step-40)" full))
            (should-not (string-match-p "more chars" full))
            (should-not (string-match-p "more lines" full)))
          (let ((capped (substring-no-properties
                         (efrit-sandbox-ui--details-text req t efrit-sandbox-ui-details-view-lines))))
            (should (string-match-p "(step-4)" capped))
            (should-not (string-match-p "(step-40)" capped))
            (should (string-match-p "36 more lines (b opens the whole request in a buffer)" capped)))
          ;; the heading: cut detail and its note before ?, the capped whole form after
          (let ((heading (substring-no-properties (efrit-sandbox-ui--menu-description))))
            (should (string-match-p "500 more chars" heading))
            (should-not (string-match-p "(step-2)" heading)))
          (let* ((efrit-sandbox-ui--details-shown t)
                 (heading (substring-no-properties (efrit-sandbox-ui--menu-description))))
            (should (string-match-p "(step-4)" heading))
            (should-not (string-match-p "(step-40)" heading))
            (should (string-match-p "36 more lines" heading))))
      (delete-directory root t))))

(defun test-fe--check-takes-input-p ()
  "Non-nil when `efrit-sandbox-check' accepts the request's whole input as an argument.
The call goes through `apply' so the byte compiler does not reject the
arity before the probe runs."
  (let ((efrit-sandbox-enabled nil)
        (arguments (list 'elisp t "eval_sexp" "detail" "input")))
    (condition-case nil
        (progn (apply #'efrit-sandbox-check arguments) t)
      (wrong-number-of-arguments nil))))

(ert-deftest test-followup-e-eval-form-request-carries-the-whole-form-when-cut ()
  "The request the prompt sees holds the whole pretty-printed form in
its `input' slot when the detail was cut, and nil when the detail is
the whole form.  Skipped until `efrit-sandbox-check' takes the input
\(core/efrit-sandbox.el, see fix3-E.md): the eval side cannot set a slot
of a request the check creates."
  (skip-unless (test-fe--check-takes-input-p))
  (test-fe--in-project
    (let* ((seen nil)
           (efrit-sandbox-request-function (lambda (req) (setq seen req) nil))
           (efrit-sandbox-eval-detail-max-chars 80)
           (form `(list ,@(number-sequence 1 200))))
      (should-error (efrit-sandbox-eval-form form) :type 'efrit-sandbox-denied)
      (should (string-match-p "more chars\\]\\'" (efrit-sandbox-request-detail seen)))
      (should (equal (efrit-sandbox-eval--form-text form) (efrit-sandbox-request-input seen)))
      (should-error (efrit-sandbox-eval-form '(+ 1 2)) :type 'efrit-sandbox-denied)
      (should (equal "(+ 1 2)" (efrit-sandbox-request-detail seen)))
      (should-not (efrit-sandbox-request-input seen)))))

;;;; B9.4: nested object members are checked

(ert-deftest test-followup-e-dispatch-checks-nested-object-members ()
  "A wrong type, a missing required member or a null required member
inside todos[], changes[], stubs[] or annotations[] is a tool error
naming the member; a whole float stands for an integer there too; a
null optional member is absent; the model's own table is left as sent."
  ;; wrong types, named by path
  (should (equal "\n[Error: todo_write: todos[].status must be a string]"
                 (test-fe--problem "todo_write" "todos"
                                   (vector (test-fe--hash "content" "x" "status" 3 "activeForm" "y")))))
  (should (equal "\n[Error: show_diff_preview: changes[].file must be a string]"
                 (test-fe--problem "show_diff_preview" "changes"
                                   (vector (test-fe--hash "file" 5 "old_content" "a" "new_content" "b")))))
  (should (equal "\n[Error: probe_command: stubs[].lambda must be a string]"
                 (test-fe--problem "probe_command" "command" "forward-char" "stubs"
                                   (vector (test-fe--hash "symbol" "f" "lambda" 7)))))
  (should (equal "\n[Error: display_hint: annotations[].line must be an integer]"
                 (test-fe--problem "display_hint" "tool_use_id" "t1" "summary" "s" "annotations"
                                   (vector (test-fe--hash "line" "12" "note" "n")))))
  (should (equal "\n[Error: display_hint: annotations[].line must be an integer]"
                 (test-fe--problem "display_hint" "tool_use_id" "t1" "summary" "s" "annotations"
                                   (vector (test-fe--hash "line" 2.5 "note" "n")))))
  ;; a required member missing, or sent as null
  (should (equal "\n[Error: todo_write: todos[].activeForm is required]"
                 (test-fe--problem "todo_write" "todos"
                                   (vector (test-fe--hash "content" "x" "status" "pending")))))
  (should (equal "\n[Error: todo_write: todos[].status is required]"
                 (test-fe--problem "todo_write" "todos"
                                   (vector (test-fe--hash "content" "x" "status" :null "activeForm" "y")))))
  ;; the second element is checked too
  (should (equal "\n[Error: todo_write: todos[].content must be a string]"
                 (test-fe--problem "todo_write" "todos"
                                   (vector (test-fe--hash "content" "x" "status" "pending" "activeForm" "y")
                                           (test-fe--hash "content" 1 "status" "pending" "activeForm" "y")))))
  ;; good input: a whole float becomes an integer, a null optional
  ;; member is absent, the container type is kept, the original is untouched
  (let* ((change (test-fe--hash "file" "a.el" "old_content" :null "new_content" "b"))
         (checked (efrit-do--normalize-tool-input
                   "show_diff_preview" (test-fe--hash "changes" (vector change))))
         (changes (gethash "changes" (car checked))))
    (should-not (cdr checked))
    (should (vectorp changes))
    (should (eq 'absent (gethash "old_content" (aref changes 0) 'absent)))
    (should (equal "b" (gethash "new_content" (aref changes 0))))
    (should (eq :null (gethash "old_content" change))))
  (let* ((checked (efrit-do--normalize-tool-input
                   "display_hint" (test-fe--hash "tool_use_id" "t1" "summary" "s" "annotations"
                                                 (list (test-fe--hash "line" 3.0 "note" "n")))))
         (annotations (gethash "annotations" (car checked))))
    (should-not (cdr checked))
    (should (listp annotations))
    (should (equal 3 (gethash "line" (car annotations)))))
  ;; a member the definition does not declare is left as sent
  (let* ((checked (efrit-do--normalize-tool-input
                   "todo_write" (test-fe--hash "todos" (vector (test-fe--hash "content" "x" "status" "pending"
                                                                              "activeForm" "y" "extra" 9))))))
    (should-not (cdr checked))
    (should (equal 9 (gethash "extra" (aref (gethash "todos" (car checked)) 0))))))

(ert-deftest test-followup-e-dispatch-nested-member-error-does-not-reach-the-handler ()
  "End to end: a todo with a numeric status is refused before
`efrit-do--handle-todo-write' runs; the result's status is `error', its
text names the member."
  (let ((efrit-sandbox-enabled nil)
        (efrit-permission-policy nil)
        (efrit-permission-responder-function nil)
        (efrit-permission--session-grants (make-hash-table :test 'equal))
        (efrit-do--same-error-count 0)
        (efrit-do--circuit-breaker-tripped nil)
        (ran nil))
    (efrit-do--circuit-breaker-reset)
    (cl-letf (((symbol-function 'efrit-do--handle-todo-write)
               (lambda (&rest _) (setq ran t) "ran")))
      (let ((result (efrit-do--execute-tool
                     (test-fe--tool-item "todo_write" "todos"
                                         (vector (test-fe--hash "content" "x" "status" 3 "activeForm" "y"))))))
        (should-not ran)
        (should (eq 'error (efrit-tool-result-status result)))
        (should (string-match-p "todos\\[\\]\\.status must be a string" (efrit-tool-result-text result)))))))

;;;; B9.31: the last two direct :json-false tests

(ert-deftest test-followup-e-info-lookup-exact-reads-every-json-false ()
  "info_lookup's `exact' is nil for `:false', `:json-false' and the word
\"false\", and t for t: the index is asked the way the model meant."
  (let ((seen nil))
    (cl-letf (((symbol-function 'efrit-emacs-index-available-p) (lambda () t))
              ((symbol-function 'efrit-emacs-index-manual-hits)
               (lambda (_term _kind exact) (push exact seen) nil)))
      (dolist (false '(:false :json-false "false"))
        (efrit-tool-info-lookup `((term . "car") (exact . ,false))))
      (efrit-tool-info-lookup '((term . "car") (exact . t)))
      (should (equal '(nil nil nil t) (reverse seen))))))

(ert-deftest test-followup-e-buffer-info-commands-reads-every-json-false ()
  "buffer_info lists commands only when `commands' is a JSON true: the
stream parser's `:false' and the word \"false\" are false."
  (let ((efrit-sandbox-enabled nil))
    (with-temp-buffer
      (emacs-lisp-mode)
      (dolist (false '(:false :json-false "false"))
        (let ((info (efrit-tool-buffer-info `((buffer . ,(current-buffer)) (commands . ,false)))))
          (should (listp info))
          (should-not (assq 'commands info))))
      (let ((info (efrit-tool-buffer-info `((buffer . ,(current-buffer)) (commands . t)))))
        (should (assq 'commands info))))))

(provide 'test-followup-E)

;;; test-followup-E.el ends here
