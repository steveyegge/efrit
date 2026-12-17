;;; efrit-run-tests.el --- Run each ERT file in its own Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, maint

;;; Commentary:

;; `make test-unit' used to load every test/test-*.el into one Emacs.
;; State from one file leaked into the next (a struct redefined by a
;; "mock" broke three todo_write tests for days, 2026-09-30), and the
;; files that are live scripts rather than suites were excluded by a
;; comment, not by a rule.
;;
;; This runner selects the files that contain an `ert-deftest' (or the
;; ones named on the command line), starts a fresh batch Emacs for
;; each, and prints one line per file plus a total.  A file that
;; exits non-zero, or whose output has no "Ran N tests" line, counts
;; as failed.  The report after the total holds, for each failed
;; suite, what every failed test printed: its messages, its backtrace
;; and its condition.  The exit status is the number of failed files
;; (capped at 125).
;;
;;   make test-unit                                   all suites
;;   make test-unit TEST_FILES="test/test-api.el"     the suites named
;;   make test-unit TEST_SELECTOR="test-api-retry"    the tests whose name matches
;;
;; `efrit-run-tests-main' is the entry point.  Loading this file runs
;; nothing, so a test file can require it (test/test-run-tests.el):
;;
;;   emacs -Q --batch -l lisp/dev/efrit-run-tests.el -f efrit-run-tests-main [FILE ...]
;;
;; Environment: EFRIT_TEST_EMACS names the Emacs to run the suites
;; with (default: the one running this script); EFRIT_TEST_JOBS is
;; how many run at once (default 4); EFRIT_TEST_SELECTOR is a regexp
;; on test names (default: every test).
;;
;; Each suite runs with a throwaway `user-emacs-directory' (0.33.2):
;; a suite that drives a real turn records grants, transcripts and
;; sessions under efrit's data directory, and those landed in the
;; developer's ~/.emacs.d (3391 fake grant-history entries).

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst efrit-run-tests--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The lisp/ directory; the repository root is one up.")

(defconst efrit-run-tests--repo (expand-file-name ".." efrit-run-tests--root))

(defconst efrit-run-tests--load-path
  '("lisp" "lisp/core" "lisp/interfaces" "lisp/support" "lisp/tools" "lisp/dev" "test")
  "Directories under the repository root put on `load-path' for a suite.")

(defconst efrit-run-tests--status-cap 125
  "Highest exit status used: above it the shell reads a signal.")

(defun efrit-run-tests--ert-file-p (file)
  "Non-nil when FILE defines at least one ERT test."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (re-search-forward "^(ert-deftest " nil t)))

(defun efrit-run-tests--files (args)
  "The suite files: ARGS when given, else every ERT file under test/."
  (or (mapcar #'expand-file-name args)
      (cl-remove-if-not #'efrit-run-tests--ert-file-p
                        (directory-files (expand-file-name "test" efrit-run-tests--repo)
                                         t "\\`test-.*\\.el\\'"))))

(defun efrit-run-tests--selector ()
  "The regexp on test names from EFRIT_TEST_SELECTOR, or nil for every test.
`make test-unit' sets the variable to the empty string when no
TEST_SELECTOR is given."
  (let ((selector (getenv "EFRIT_TEST_SELECTOR")))
    (and selector (not (string-empty-p selector)) selector)))

(defun efrit-run-tests--command (file emacs-directory selector)
  "The command line that runs FILE's suite in a fresh Emacs.
EMACS-DIRECTORY is its `user-emacs-directory': a throwaway, so the
grants, transcripts, sessions and timers a suite records never land
in the user's own `~/.emacs.d' (`efrit-data-directory' and the
session store are derived from it when efrit loads).

SELECTOR is a regexp on test names, or nil for every test of FILE.
ERT gets it as a string in an `--eval' form, so no shell and no
second reader sees its backslashes.

The suite's `temporary-file-directory' is the truename of the real
one.  Fixtures are built with `make-temp-file' and compared against
what the sandbox hands back, and the sandbox canonicalizes; on macOS
the temporary directory sits under /var, a symlink to /private/var,
and 26 tests in six suites failed on that alone (2026-12-09).  A
suite that wants a symlink builds its own."
  (append (list (or (getenv "EFRIT_TEST_EMACS")
                    (expand-file-name invocation-name invocation-directory))
                "-Q" "--batch"
                "--eval" "(setq temporary-file-directory (file-truename temporary-file-directory))"
                "--eval" (format "(setq user-emacs-directory %S)"
                                 (file-name-as-directory (file-truename emacs-directory))))
          (cl-mapcan (lambda (d) (list "-L" (expand-file-name d efrit-run-tests--repo)))
                     efrit-run-tests--load-path)
          (list "-l" "ert" "-l" file
                "--eval" (format "(ert-run-tests-batch-and-exit %S)" (or selector t)))))

(defun efrit-run-tests--summary-line (output)
  "The \"Ran N tests …\" line of OUTPUT, or nil."
  (and (string-match "^Ran [0-9]+ tests?.*$" output) (match-string 0 output)))

(defconst efrit-run-tests--tail-lines 12
  "Lines of a suite's output kept when it ends without an ERT summary.")

(defun efrit-run-tests--tail (output)
  "The last `efrit-run-tests--tail-lines' non-blank lines of OUTPUT."
  (string-join (last (seq-remove #'string-blank-p (split-string output "\n"))
                     efrit-run-tests--tail-lines)
               "\n"))

(defun efrit-run-tests--indent (text prefix)
  "TEXT with PREFIX in front of each of its lines."
  (mapconcat (lambda (line) (concat prefix line)) (split-string text "\n") "\n"))

(defconst efrit-run-tests--failure-lines 40
  "Most lines of one failed test's output that the report holds.
A longer output loses its middle, which is the outer frames of the
backtrace: ERT, the command line, the top level.")

(defconst efrit-run-tests--failure-head-lines 8
  "Lines kept from the start of a failed test's output over the limit.
ERT prints the backtrace with the innermost frame first and the
condition last.  The start says where the error was signaled; the
rest of `efrit-run-tests--failure-lines' goes to the end, because a
condition with a long `should' form takes many lines.")

(defun efrit-run-tests--clip (text)
  "TEXT without the blank lines at its ends, clipped to the line limit.
The limit is `efrit-run-tests--failure-lines'.  One line with their
count replaces the lines left out of the middle."
  (let* ((lines (split-string (string-trim text "\n+" "[ \t\n]+") "\n"))
         (extra (- (length lines) efrit-run-tests--failure-lines)))
    (string-join
     (if (<= extra 0)
         lines
       (append (take efrit-run-tests--failure-head-lines lines)
               (list (format "[%d lines left out]" extra))
               (last lines (- efrit-run-tests--failure-lines
                              efrit-run-tests--failure-head-lines))))
     "\n")))

(defconst efrit-run-tests--test-boundary-regexp
  (concat "^Running [0-9]+ tests (\\|"
          "^ *\\([A-Za-z]+\\) +[0-9]+/[0-9]+ +\\([^ \n]+\\) ([0-9.]+ sec)")
  "A line of ERT's batch output after which the next test's output starts.
Either the \"Running N tests\" line, or the line a test ends with:
result word (group 1), position, name (group 2), duration.  The
list of unexpected results after the summary has no position and
does not match.")

(defun efrit-run-tests--failures (output)
  "The tests of OUTPUT with an unexpected result, as (NAME . TEXT) in run order.
TEXT is what the suite printed while that test ran, from the line
after the test before it to the line before its own result line:
the test's messages, its backtrace and its condition, clipped by
`efrit-run-tests--clip'.  ERT writes the result word in capitals
when the result is not the expected one (FAILED, also PASSED for a
test that `:expected-result' said fails), so a known failure is not
in the list."
  (with-temp-buffer
    (insert output)
    (goto-char (point-min))
    (let ((case-fold-search nil)
          (start (point))
          (failures nil))
      (while (re-search-forward efrit-run-tests--test-boundary-regexp nil t)
        (let ((word (match-string 1))
              (name (match-string 2))
              (line-start (match-beginning 0)))
          (when (and word (string-match-p "\\`[A-Z]+\\'" word))
            (push (cons name (efrit-run-tests--clip (buffer-substring start line-start)))
                  failures))
          (forward-line 1)
          (setq start (point))))
      (nreverse failures))))

(defun efrit-run-tests--ending (status code)
  "How a suite's Emacs ended, in words.
STATUS is its `process-status' (`exit' or `signal') and CODE its
`process-exit-status'.  After a signal CODE is the signal number,
which reads like an exit code when STATUS is not looked at."
  (format (if (eq status 'signal) "killed by signal %d" "exit %d") code))

(cl-defstruct (efrit-run-tests--result (:constructor efrit-run-tests--result-create))
  "What the Emacs of one suite left behind."
  file ok summary failures ending tail)

(defun efrit-run-tests--result-of (file status code output)
  "The result of FILE's suite from how its Emacs ended and its OUTPUT.
STATUS and CODE are as for `efrit-run-tests--ending'.  A suite is ok
when its Emacs exited with 0 and ERT's summary has no unexpected
result; without a summary the tail of OUTPUT is kept."
  (let ((summary (efrit-run-tests--summary-line output)))
    (efrit-run-tests--result-create
     :file file
     :ok (and summary (eq status 'exit) (zerop code)
              (string-match-p ", 0 unexpected" summary) t)
     :summary summary
     :failures (efrit-run-tests--failures output)
     :ending (efrit-run-tests--ending status code)
     :tail (unless summary (efrit-run-tests--tail output)))))

(defun efrit-run-tests--result-name (result)
  "The file of RESULT, relative to the repository root."
  (file-relative-name (efrit-run-tests--result-file result) efrit-run-tests--repo))

(defun efrit-run-tests--report (result)
  "The final report's text for RESULT, a failed suite.
One line with the summary and how the Emacs ended, then the output
of each failed test under its name, then the last output when ERT
never printed a summary."
  (concat
   (format "  %s: %s (%s)"
           (efrit-run-tests--result-name result)
           (or (efrit-run-tests--result-summary result) "no ERT summary")
           (efrit-run-tests--result-ending result))
   (mapconcat (lambda (failure)
                (format "\n    %s:\n%s" (car failure)
                        (efrit-run-tests--indent (cdr failure) "      ")))
              (efrit-run-tests--result-failures result) "")
   (if-let* ((tail (efrit-run-tests--result-tail result)))
       (format "\n    last output:\n%s" (efrit-run-tests--indent tail "      "))
     "")))

(defun efrit-run-tests--start (file selector done)
  "Run FILE's suite in its own throwaway `user-emacs-directory'.
SELECTOR is as for `efrit-run-tests--command'.  DONE is called with
the `efrit-run-tests--result' when the Emacs ends; the directory is
deleted then."
  (let* ((buf (generate-new-buffer (format " *efrit-test %s*" (file-name-nondirectory file))))
         (emacs-directory (make-temp-file "efrit-test-emacs-" t))
         (command (efrit-run-tests--command file emacs-directory selector))
         (default-directory efrit-run-tests--repo))
    (make-process
     :name (file-name-nondirectory file)
     :buffer buf
     :command command
     :noquery t
     :sentinel (lambda (proc _event)
                 (unless (process-live-p proc)
                   (let ((output (with-current-buffer buf (buffer-string))))
                     (kill-buffer buf)
                     (ignore-errors (delete-directory emacs-directory t))
                     (funcall done (efrit-run-tests--result-of
                                    file (process-status proc)
                                    (process-exit-status proc) output))))))))

(defun efrit-run-tests-main ()
  "Run the suites named in `command-line-args-left' (or all) and exit.
Each suite runs the tests `efrit-run-tests--selector' names.  The
exit status is the number of failed suites, capped at
`efrit-run-tests--status-cap'."
  (let* ((files (efrit-run-tests--files command-line-args-left))
         (selector (efrit-run-tests--selector))
         (jobs (max 1 (string-to-number (or (getenv "EFRIT_TEST_JOBS") "4"))))
         (pending (copy-sequence files))
         (running 0)
         (results nil)
         (started (float-time)))
    (setq command-line-args-left nil)
    (message "efrit tests: %d suite(s), %d at a time%s" (length files) jobs
             (if selector (format ", tests matching %S" selector) ""))
    (cl-labels ((launch ()
                  (while (and pending (< running jobs))
                    (cl-incf running)
                    (efrit-run-tests--start (pop pending) selector #'finished)))
                (finished (result)
                  (cl-decf running)
                  (push result results)
                  (message "%s %s: %s%s"
                           (if (efrit-run-tests--result-ok result) "ok  " "FAIL")
                           (efrit-run-tests--result-name result)
                           (or (efrit-run-tests--result-summary result)
                               (format "no ERT summary (%s)"
                                       (efrit-run-tests--result-ending result)))
                           (if-let* ((failures (efrit-run-tests--result-failures result)))
                               (format "  [%s]" (mapconcat #'car failures " "))
                             ""))
                  (launch)))
      (launch)
      (while (or pending (> running 0))
        (accept-process-output nil 0.2)))
    (let* ((bad (cl-remove-if #'efrit-run-tests--result-ok results))
           (tests (cl-loop for result in results
                           for summary = (efrit-run-tests--result-summary result)
                           when (and summary (string-match "Ran \\([0-9]+\\)" summary))
                           sum (string-to-number (match-string 1 summary)))))
      (message "\n%d suite(s), %d test(s), %d suite(s) failed, %.0fs"
               (length results) tests (length bad) (- (float-time) started))
      (dolist (result (reverse bad))
        (message "%s" (efrit-run-tests--report result)))
      (kill-emacs (min efrit-run-tests--status-cap (length bad))))))

(provide 'efrit-run-tests)

;;; efrit-run-tests.el ends here
