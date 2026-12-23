;;; test-followup-X.el --- leftovers of the B9 fixers: efrit-do persist hooks, shared ids, scan budget, guard names, editable elisp, out-of-loop session, trust-project prompts -*- lexical-binding: t; -*-

;;; Commentary:

;; One test per behaviour change of fix batch 4, group X:
;;
;; - efrit-do's command session installs the persist hooks before the
;;   command's first tool runs (`efrit-session-ensure').
;; - the per-writer id helpers live in efrit-settings; efrit-notes no
;;   longer loads efrit-timers for them.
;; - buffer_scan has a time budget of its own
;;   (`efrit-tool-introspect-scan-max-seconds').
;; - the guards that fire while a lisp-dev tool's form runs name that
;;   tool (`efrit-sandbox-eval--tool'), not eval_sexp.
;; - every `elisp' request is editable at the prompt.
;; - a tool call from outside a model loop does not log into an efrit-do
;;   session in flight.
;; - `efrit-settings-trust-project' with CONFIRM asks per file; the
;;   doctor's register button is that call.
;;
;; The always-deny event (test-followup-A) and the parked status-line
;; functions (test-followup-K) are asserted in those files.  Temp
;; directories stand in for the project and the data directory; no
;; network, no user files.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-settings)
(require 'efrit-notes)
(require 'efrit-timers)
(require 'efrit-session)
(require 'efrit-sandbox)
(require 'efrit-sandbox-eval)
(require 'efrit-tool-introspect)
(require 'efrit-do)
(require 'efrit-do-dispatch)
(require 'efrit-do-handlers)
(require 'efrit-doctor)

(defvar efrit-project-root)
(defvar efrit-data-directory)

;;;; Harness

(defconst test-followup-x--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The checkout root, resolved while this file loads.")

(defmacro test-followup-x--in-project (&rest body)
  "BODY with a fresh temp project as the sandbox root and clean tables.
The sandbox is on with the default read grant; the prompt function is
nil (deny) until a test binds its own.  Paths under the temporary
directory are not waved through as expected."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "efrit-x-" t))))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-x-data-" t)))
          (efrit-project-root root)
          (default-directory root)
          (efrit-sandbox-enabled t)
          (efrit-sandbox-default-project-grants '(read))
          (efrit-sandbox-request-function nil)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal))
          (efrit-sandbox-expected-read-roots nil)
          (efrit-sandbox-expected-write-roots nil))
     (unwind-protect (progn ,@body)
       (ignore-errors (delete-directory efrit-data-directory t))
       (ignore-errors (delete-directory root t)))))

(defmacro test-followup-x--with-project (&rest body)
  "BODY with a temp project ROOT, a temp data directory and fresh settings state.
Events are swallowed."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-x-root-" t)))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-x-data-" t)))
          (efrit-project-root root)
          (default-directory root)
          (efrit-settings--cache (make-hash-table :test 'equal))
          (efrit-settings--declined nil)
          (efrit-settings--untrusted-warned nil)
          (efrit-settings-confirm-function nil)
          (efrit-settings-confirm-inhibited nil))
     (cl-letf (((symbol-function 'efrit-publish) (lambda (&rest _) nil)))
       (unwind-protect (progn ,@body)
         (ignore-errors (delete-directory root t))
         (ignore-errors (delete-directory efrit-data-directory t))))))

(defun test-followup-x--write (root name text)
  "Put TEXT into ROOT's `.efrit/NAME', as a checkout would bring it."
  (let ((file (efrit-settings-project-file root name)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert text))
    file))

(defun test-followup-x--fresh-emacs (forms)
  "Run FORMS in a fresh batch Emacs with the checkout's `load-path'.
Returns (EXIT-STATUS . OUTPUT)."
  (let* ((dirs (mapcar (lambda (d) (expand-file-name d test-followup-x--root))
                       '("lisp" "lisp/core" "lisp/interfaces" "lisp/support" "lisp/tools" "lisp/dev")))
         (args (append (list "--batch" "-Q")
                       (mapcan (lambda (d) (list "-L" d)) dirs)
                       (mapcan (lambda (form) (list "--eval" (prin1-to-string form))) forms)))
         (emacs (concat invocation-directory invocation-name)))
    (with-temp-buffer
      (let ((status (apply #'call-process emacs nil t nil args)))
        (cons status (buffer-string))))))

;;;; efrit-do: the persist hooks go in with the command's session

(ert-deftest test-followup-x-efrit-do-command-session-installs-the-persist-hooks ()
  "Creating the session of an efrit-do command enables the session
subsystem: `efrit-session-end' is on `kill-emacs-hook' and the context
was read before the command's first tool runs, so an Emacs killed
during the first command still persists its context.  A second command
adds nothing."
  (let ((saved-kill (default-value 'kill-emacs-hook))
        (saved-mode (default-value 'after-change-major-mode-hook))
        (efrit-session--context-restored nil)
        (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-x-data-" t)))
        (efrit-do--session-counter 0)
        (inits 0))
    (unwind-protect
        (progn
          (efrit-session-disable)
          (should (= 0 (cl-count #'efrit-session-end (default-value 'kill-emacs-hook))))
          (cl-letf (((symbol-function 'efrit-context-init) (lambda () (cl-incf inits)))
                    ((symbol-function 'efrit-session-create) (lambda (id _command) (list :id id)))
                    ((symbol-function 'efrit-session-set-active) #'ignore)
                    ((symbol-function 'efrit-do--circuit-breaker-reset) #'ignore))
            (efrit-do--create-session-for-command "first")
            (should (= 1 (cl-count #'efrit-session-end (default-value 'kill-emacs-hook))))
            (should (= 1 inits))
            (efrit-do--create-session-for-command "second")
            (should (= 1 (cl-count #'efrit-session-end (default-value 'kill-emacs-hook))))
            (should (= 1 inits))))
      (efrit-session-disable)
      (set-default 'kill-emacs-hook saved-kill)
      (set-default 'after-change-major-mode-hook saved-mode)
      (ignore-errors (delete-directory efrit-data-directory t)))))

;;;; Shared ids live in efrit-settings

(ert-deftest test-followup-x-shared-ids-live-in-efrit-settings ()
  "The per-writer id helpers are defined by efrit-settings, the
shared-file layer timers and notes both require, with the behaviour
they had; a fresh Emacs loads efrit-notes without efrit-timers."
  (dolist (fn '(efrit-shared-id-new efrit-shared-id-floor efrit-shared-id-normalize))
    (should (equal "efrit-settings" (file-name-base (symbol-file fn 'defun)))))
  (should (equal "efrit-settings" (file-name-base (symbol-file 'efrit-shared-id-prefix 'defvar))))
  (let ((efrit-shared-id-prefix "x9z2q"))
    (should (equal "x9z2q-4" (efrit-shared-id-new 4)))
    (should (= 4 (efrit-shared-id-floor '("x9z2q-4" "other-9" "7"))))
    (should (equal "x9z2q-4" (efrit-shared-id-normalize " #x9z2q-4 "))))
  (let* ((probe '(progn (require 'efrit-notes)
                        (prin1 (list (featurep 'efrit-timers) (fboundp 'efrit-shared-id-new)))))
         (result (test-followup-x--fresh-emacs (list probe))))
    (message "fresh efrit-notes load: %s" (cdr result))
    (should (= 0 (car result)))
    (should (equal '(nil t)
                   (car (read-from-string (car (last (split-string (cdr result) "\n" t)))))))))

;;;; buffer_scan's own time budget

(ert-deftest test-followup-x-buffer-scan-stops-at-its-time-budget ()
  "A slow pattern over big buffers returns at
`efrit-tool-introspect-scan-max-seconds' with what it found, `truncated'
set and a warning that says how many of the buffers were scanned; the
buffers after the budget are not entered."
  (let ((a (generate-new-buffer "*x-slow-a*"))
        (b (generate-new-buffer "*x-slow-b*"))
        (efrit-sandbox-enabled nil)
        (efrit-tool-introspect-scan-max-seconds 1))
    (unwind-protect
        (progn
          ;; 2^27 backtracking steps per line; 600 lines per buffer
          (dolist (buf (list a b))
            (with-current-buffer buf
              (dotimes (_ 600) (insert (make-string 27 ?a) "\n"))))
          (let* ((t0 (float-time))
                 (r (efrit-tool-buffer-scan '((pattern . "\\(a\\|aa\\)*c") (buffer_regexp . "x-slow-"))))
                 (elapsed (- (float-time) t0))
                 (res (alist-get 'result r)))
            (message "buffer_scan slow pattern: %.2fs, warnings %S" elapsed (alist-get 'warnings r))
            (should (eq t (alist-get 'success r)))
            (should (< elapsed 5))
            (should (eq t (alist-get 'truncated res)))
            (should (= 1 (alist-get 'buffers_scanned res)))
            (should (= 0 (alist-get 'total_matches res)))
            (should (cl-some (lambda (w) (string-match-p "time budget (1 of 2 buffers scanned)" w))
                             (alist-get 'warnings r)))))
      (kill-buffer a) (kill-buffer b))))

;;;; The guards inside an eval name the calling tool

(ert-deftest test-followup-x-nested-guards-name-the-calling-tool ()
  "A guard that fires while a run_ert form runs makes its request as
run_ert: the file read outside the project reaches the prompt under
that name; the same form as eval_sexp says eval_sexp.  A refusal that
never reaches a prompt (the advice guard) carries the name too, and
eval_sexp when no tool is bound."
  (test-followup-x--in-project
    (efrit-sandbox-grant 'elisp t 'session)
    ;; one file per call: a path refused at the prompt is not asked
    ;; about again this turn
    (let ((outside-a (make-temp-file "efrit-x-outside-a-"))
          (outside-b (make-temp-file "efrit-x-outside-b-")))
      (unwind-protect
          (let* ((seen nil)
                 (efrit-sandbox-request-function
                  (lambda (req)
                    (push (cons (efrit-sandbox-request-cap req) (efrit-sandbox-request-tool req)) seen)
                    nil)))
            (should-error (efrit-sandbox-eval-form
                           `(with-temp-buffer (insert-file-contents ,outside-a) (buffer-string))
                           nil "run_ert")
                          :type 'efrit-sandbox-denied)
            (should (equal '((read . "run_ert")) seen))
            (setq seen nil)
            (should-error (efrit-sandbox-eval-form
                           `(with-temp-buffer (insert-file-contents ,outside-b) (buffer-string)))
                          :type 'efrit-sandbox-denied)
            (should (equal '((read . "eval_sexp")) seen)))
        (ignore-errors (delete-file outside-a))
        (ignore-errors (delete-file outside-b)))))
  (dolist (case '(("probe_command" . "probe_command") (nil . "eval_sexp")))
    (let* ((efrit-sandbox-eval--active t)
           (efrit-sandbox-eval--in-guard nil)
           (efrit-sandbox-eval--loading nil)
           (efrit-sandbox-eval--denied nil)
           (efrit-sandbox-eval--tool (car case))
           (err (should-error (efrit-sandbox-eval--guard-advice 'advice-add #'ignore 'car :around #'ignore)
                              :type 'efrit-sandbox-denied)))
      (should (equal (cdr case) (efrit-sandbox-request-tool (cadr err))))
      (should (string-match-p (concat (cdr case) " may not install advice")
                              (efrit-sandbox-request-detail (cadr err)))))))

;;;; The refusal of an advice installer names who called it

;; The two names start with "efrit-": the refusal names efrit's
;; functions on the stack, and no other frame.
(defun efrit-test-followup-x-inner-setup ()
  "Reach the guard of an advice installer, as setup code of efrit does."
  (efrit-sandbox-eval--guard-advice 'advice-add #'ignore 'car :around #'ignore))

(defun efrit-test-followup-x-outer-setup ()
  "Call `efrit-test-followup-x-inner-setup', as a command of efrit calls its setup."
  (efrit-test-followup-x-inner-setup))

(ert-deftest test-followup-x-advice-refusal-names-the-efrit-callers ()
  "The refusal of an advice installer names the efrit functions between
the form and the installer, innermost first, in the request and in the
log.  On 2026-12-16 an eval of (efrit-agent-new-instance DIR NAME) was
refused with \"the form reached `advice-add' at run time\".  The form
held no `advice-add', and the text did not say which function did."
  (let ((efrit-sandbox-eval--active t)
        (efrit-sandbox-eval--in-guard nil)
        (efrit-sandbox-eval--loading nil)
        (efrit-sandbox-eval--denied nil)
        (efrit-sandbox-eval--tool nil)
        (logged nil))
    (cl-letf (((symbol-function 'efrit-log)
               (lambda (_level format-string &rest args)
                 (push (apply #'format format-string args) logged))))
      (let* ((err (should-error (efrit-test-followup-x-outer-setup) :type 'efrit-sandbox-denied))
             (detail (efrit-sandbox-request-detail (cadr err))))
        (message "detail: %s\nlog: %S" detail logged)
        (should (string-match-p
                 "through efrit-test-followup-x-inner-setup < efrit-test-followup-x-outer-setup"
                 detail))
        (should (string-match-p "eval_sexp may not install advice" detail))
        (should (cl-some (lambda (line)
                           (string-match-p "efrit-test-followup-x-inner-setup" line))
                         logged)))
      ;; the form called the installer itself: no chain to name
      (let ((err (should-error (efrit-sandbox-eval--guard-advice 'advice-add #'ignore 'car :around #'ignore)
                               :type 'efrit-sandbox-denied)))
        (should-not (string-match-p "through" (efrit-sandbox-request-detail (cadr err))))))))

;;;; Every elisp request is editable

(ert-deftest test-followup-x-every-elisp-request-is-editable ()
  "An `elisp' request is editable whichever lisp-dev tool asks (the eval
reads the edit back under the request's tool); a shell request is
editable for shell_exec only, define_tool's write stays editable, a
read is not, and an empty detail is never editable."
  (cl-flet ((req (cap tool detail)
              (efrit-sandbox-request-create :cap cap :target t :tool tool :detail detail)))
    (dolist (tool '("eval_sexp" "run_ert" "reproduce_command" "probe_command" "load_project_file"))
      (should (efrit-sandbox-request-editable-p (req 'elisp tool "(foo)"))))
    (should-not (efrit-sandbox-request-editable-p (req 'elisp "run_ert" "")))
    (should (efrit-sandbox-request-editable-p (req 'shell "shell_exec" "ls")))
    (should-not (efrit-sandbox-request-editable-p (req 'shell "run_program" "ls")))
    (should (efrit-sandbox-request-editable-p (req 'write "define_tool" "{}")))
    (should-not (efrit-sandbox-request-editable-p (req 'read "read_file" "/x")))))

;;;; A tool call from outside a loop stays out of the efrit-do session

(ert-deftest test-followup-x-out-of-loop-tool-call-stays-out-of-the-efrit-do-session ()
  "A tool call from outside a model loop (bin/efrit, the MCP queue) while
an efrit-do command is in flight sees no active efrit-do session, so
neither the permission check nor the work log attach it to that
command; outside the call the active session is as it was."
  (test-followup-x--in-project
    (let* ((session (efrit-session-create "x-do-session" "the user's command"))
           (efrit-session--active session)
           (saw nil))
      (unwind-protect
          (cl-letf (((symbol-function 'efrit-publish) (lambda (&rest _) nil)))
            (cl-letf (((symbol-function 'efrit-do--execute-tool)
                       (lambda (_item) (push (efrit-session-active) saw) nil)))
              (efrit-do-execute-tool-as-turn "x-channel" "get_last_error"
                                             (make-hash-table :test 'equal) "bin/efrit"))
            (should (equal '(nil) saw))
            ;; the real path: a read tool runs, the command's work log stays empty
            (let ((result (efrit-do-execute-tool-as-turn "x-channel" "get_last_error"
                                                         (make-hash-table :test 'equal) "bin/efrit")))
              (should (efrit-tool-result-p result))
              (should (null (efrit-session-work-log session))))
            (should (eq session (efrit-session-active))))
        (remhash "x-do-session" efrit-session--registry)))))

;;;; trust-project asks per file when confirming

(ert-deftest test-followup-x-trust-project-asks-per-file-when-confirming ()
  "`efrit-settings-trust-project' with CONFIRM (the interactive call, the
doctor's button) registers the root and asks about each `.efrit/' file
present, recording only the ones the user accepts; a file already
confirmed is not asked about again.  From Lisp without CONFIRM it
records them all, as before."
  (test-followup-x--with-project
    (test-followup-x--write root efrit-settings-file-name "{\"version\":1,\"review\":{\"enabled\":false}}")
    (test-followup-x--write root efrit-settings-tools-file-name "{\"version\":1,\"tools\":[]}")
    (let* ((asked nil)
           (noninteractive nil)
           (efrit-settings-confirm-function
            (lambda (_root _file kind &rest _)
              (push kind asked)
              (equal kind efrit-settings-file-name))))
      (should (equal (list efrit-settings-file-name) (efrit-settings-trust-project root t)))
      (should (equal (list efrit-settings-file-name efrit-settings-tools-file-name) (reverse asked)))
      (should (efrit-settings-trusted-p root))
      (should (eq 'confirmed (efrit-settings-file-status root efrit-settings-file-name)))
      (should (eq 'unconfirmed (efrit-settings-file-status root efrit-settings-tools-file-name)))
      (should (eq 'absent (efrit-settings-file-status root efrit-settings-grants-file-name)))
      ;; the interactive call confirms: the confirmed file counts
      ;; without a question, the declined one is asked about again
      (setq asked nil)
      (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) root)))
        (should (equal (list efrit-settings-file-name)
                       (call-interactively #'efrit-settings-trust-project))))
      (should (equal (list efrit-settings-tools-file-name) asked))
      (should (eq 'unconfirmed (efrit-settings-file-status root efrit-settings-tools-file-name)))
      ;; from Lisp: recorded as they are, nobody asked
      (setq asked nil)
      (should (equal (list efrit-settings-file-name efrit-settings-tools-file-name)
                     (efrit-settings-trust-project root)))
      (should (null asked))
      (should (eq 'confirmed (efrit-settings-file-status root efrit-settings-tools-file-name))))))

(ert-deftest test-followup-x-trust-project-with-confirm-and-nobody-to-ask-records-nothing ()
  "With CONFIRM and no one to ask (no confirm function, or batch), the
confirmation gate records nothing: the root is registered and the
files stay unconfirmed, as the doctor's button always behaved."
  (test-followup-x--with-project
    (test-followup-x--write root efrit-settings-file-name "{\"version\":1,\"review\":{\"enabled\":false}}")
    (let ((noninteractive nil)
          (efrit-settings-confirm-function nil))
      (should (null (efrit-settings-trust-project root t))))
    (should (efrit-settings-trusted-p root))
    (should (eq 'unconfirmed (efrit-settings-file-status root efrit-settings-file-name)))))

(ert-deftest test-followup-x-doctor-register-button-is-the-confirming-trust-call ()
  "The doctor's \"Register this project and confirm its files\" fix is
one call of `efrit-settings-trust-project' with CONFIRM, and it makes
the readers of the files that call recorded read them again."
  (test-followup-x--with-project
    (test-followup-x--write root efrit-settings-file-name "{\"version\":1,\"review\":{\"enabled\":false}}")
    (let ((efrit-doctor--findings nil) (calls nil) (refreshed nil))
      (efrit-doctor--check-project-files root)
      (let ((fix (cl-some (lambda (f) (and (equal (nth 3 f) "Register this project and confirm its files")
                                           (nth 4 f)))
                          efrit-doctor--findings)))
        (should fix)
        (cl-letf (((symbol-function 'efrit-settings-trust-project)
                   (lambda (r &optional confirm)
                     (push (list r confirm) calls)
                     (list efrit-settings-file-name)))
                  ((symbol-function 'efrit-doctor--refresh-project-file)
                   (lambda (_r name) (push name refreshed))))
          (funcall fix))
        (should (equal (list (list root t)) calls))
        (should (equal (list efrit-settings-file-name) refreshed))))))

(provide 'test-followup-X)
;;; test-followup-X.el ends here
