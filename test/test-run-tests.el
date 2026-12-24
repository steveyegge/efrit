;;; test-run-tests.el --- The suite runner's report and command line -*- lexical-binding: t; -*-

;;; Commentary:

;; lisp/dev/efrit-run-tests.el starts one batch Emacs for each suite
;; and builds its report from the text that ERT printed.  These tests
;; give the report functions fixed ERT output and read the command
;; line as data, so no second Emacs starts.
;;
;; The `require' below is a test too: a runner that starts the suites
;; when it is loaded in batch never lets this file reach ERT.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-run-tests)

(defconst test-run-tests--two-failures
  "Running 3 tests (2026-12-17 16:40:01-0500, selector `t')
fixture message from test-fixture-one
Test test-fixture-one backtrace:
  signal(ert-test-failed (((should (= 1 2)) :form (= 1 2) :value nil)))
  ert-fail(((should (= 1 2)) :form (= 1 2) :value nil))
  ert-run-test(#s(ert-test :name test-fixture-one))
  ert-run-tests-batch-and-exit(t)
  command-line()
  normal-top-level()
Test test-fixture-one condition:
    (ert-test-failed
     ((should (= 1 2)) :form (= 1 2) :value nil))
   FAILED  1/3  test-fixture-one (0.000102 sec) at test/test-fixture.el:5
fixture message from test-fixture-two
   passed  2/3  test-fixture-two (0.000041 sec)
Test test-fixture-three backtrace:
  error(\"boom\")
  ert-run-test(#s(ert-test :name test-fixture-three))
  normal-top-level()
Test test-fixture-three condition:
    (error \"boom\")
   FAILED  3/3  test-fixture-three (0.000085 sec) at test/test-fixture.el:11

Ran 3 tests, 1 results as expected, 2 unexpected (2026-12-17 16:40:01-0500, 0.104211 sec)

2 unexpected results:
   FAILED  test-fixture-one
   FAILED  test-fixture-three

"
  "What `ert-run-tests-batch' prints for two failed tests around a passed one.")

(defun test-run-tests--lines (text)
  "The lines of TEXT."
  (split-string text "\n"))

(ert-deftest test-run-tests-failures-hold-the-text-of-each-failed-test ()
  "Each failed test comes with its own messages, backtrace and condition,
and with nothing that another test printed."
  (let* ((failures (efrit-run-tests--failures test-run-tests--two-failures))
         (one (cdr (assoc "test-fixture-one" failures)))
         (three (cdr (assoc "test-fixture-three" failures))))
    (should (equal '("test-fixture-one" "test-fixture-three") (mapcar #'car failures)))
    (ert-info ((format "text of test-fixture-one:\n%s" one))
      (should (string-match-p "fixture message from test-fixture-one" one))
      (should (string-match-p "Test test-fixture-one condition:" one))
      (should (string-match-p (regexp-quote "((should (= 1 2)) :form (= 1 2) :value nil))") one))
      (should-not (string-match-p "Running 3 tests" one))
      (should-not (string-match-p "boom" one)))
    (ert-info ((format "text of test-fixture-three:\n%s" three))
      (should (string-match-p (regexp-quote "(error \"boom\")") three))
      (should-not (string-match-p "test-fixture-two" three))
      (should-not (string-match-p "(= 1 2)" three)))))

(ert-deftest test-run-tests-failures-are-the-unexpected-results-only ()
  "ERT writes an unexpected result in capitals.  A test that failed as
its `:expected-result' said is not a failure; a test that passed
against it is."
  (let ((failures
         (efrit-run-tests--failures
          "Running 3 tests (2026-12-17 16:40:01-0500, selector `t')
   failed  1/3  test-fixture-known-bug (0.000102 sec)
Test test-fixture-fixed-bug passed unexpectedly
   PASSED  2/3  test-fixture-fixed-bug (0.000041 sec) at test/test-fixture.el:9
  skipped  3/3  test-fixture-needs-git (0.000020 sec)

Ran 3 tests, 2 results as expected, 1 unexpected, 1 skipped (2026-12-17 16:40:01-0500, 0.1 sec)
")))
    (should (equal '("test-fixture-fixed-bug") (mapcar #'car failures)))
    (should (equal "Test test-fixture-fixed-bug passed unexpectedly" (cdar failures)))))

(ert-deftest test-run-tests-a-long-failure-keeps-its-first-and-last-lines ()
  "The innermost frames are at the start of a failure's text and the
condition is at the end.  A text over the limit loses its middle and
says how many lines went."
  (let* ((frames (* 3 efrit-run-tests--failure-lines))
         (output (concat "Running 1 tests (2026-12-17 16:40:01-0500, selector `t')\n"
                         "Test test-fixture-deep backtrace:\n"
                         (mapconcat (lambda (n) (format "  frame-%d()" n))
                                    (number-sequence 1 frames) "\n")
                         "\nTest test-fixture-deep condition:\n"
                         "    (error \"deep\")\n"
                         "   FAILED  1/1  test-fixture-deep (0.000085 sec) at test/test-fixture.el:3\n"))
         (text (cdar (efrit-run-tests--failures output)))
         (lines (test-run-tests--lines text)))
    (ert-info ((format "text:\n%s" text))
      (should (equal "Test test-fixture-deep backtrace:" (car lines)))
      (should (equal "  frame-1()" (cadr lines)))
      (should (equal "    (error \"deep\")" (car (last lines))))
      (should (= (1+ efrit-run-tests--failure-lines) (length lines)))
      (should (member (format "[%d lines left out]"
                              (- (+ frames 3) efrit-run-tests--failure-lines))
                      lines)))))

(defconst test-run-tests--suite-file
  (expand-file-name "test/test-fixture.el" efrit-run-tests--repo)
  "A suite file name under the checkout; nothing reads the file.")

(ert-deftest test-run-tests-report-of-a-failed-suite-holds-each-failure-text ()
  "A suite with failed tests is not ok, and its report puts the output
of each failed test under the name of the test."
  (let* ((result (efrit-run-tests--result-of test-run-tests--suite-file 'exit 1
                                             test-run-tests--two-failures))
         (report (efrit-run-tests--report result)))
    (ert-info ((format "report:\n%s" report))
      (should-not (efrit-run-tests--result-ok result))
      (should (string-prefix-p "  test/test-fixture.el: Ran 3 tests, " report))
      (should (string-match-p "unexpected (.*) (exit 1)$" report))
      (should (string-match-p "^    test-fixture-one:$" report))
      (should (string-match-p
               (regexp-quote "\n      Test test-fixture-three condition:\n          (error \"boom\")")
               report))
      (should-not (string-match-p "last output" report)))))

(ert-deftest test-run-tests-report-of-a-killed-suite-names-the-signal-and-the-last-output ()
  "A suite whose Emacs a signal killed has no ERT summary.  It is not
ok, and its report says the signal and what the suite printed last."
  (let* ((result (efrit-run-tests--result-of
                  test-run-tests--suite-file 'signal 13
                  (concat "Running 2 tests (2026-12-17 16:40:01-0500, selector `t')\n"
                          "   passed  1/2  test-fixture-one (0.000041 sec)\n"
                          "last words of test-fixture-two\n")))
         (report (efrit-run-tests--report result)))
    (ert-info ((format "report:\n%s" report))
      (should-not (efrit-run-tests--result-ok result))
      (should (string-prefix-p
               "  test/test-fixture.el: no ERT summary (killed by signal 13)\n" report))
      (should (string-match-p "^    last output:\n      Running 2 tests" report))
      (should (string-suffix-p "\n      last words of test-fixture-two" report)))))

(ert-deftest test-run-tests-a-suite-is-ok-on-exit-0-with-no-unexpected-result ()
  "The same summary is not ok when the Emacs ended any other way."
  (let ((output (concat "   passed  1/1  test-fixture-one (0.000041 sec)\n\n"
                        "Ran 1 tests, 1 results as expected, 0 unexpected"
                        " (2026-12-17 16:40:01-0500, 0.1 sec)\n")))
    (should (efrit-run-tests--result-ok
             (efrit-run-tests--result-of test-run-tests--suite-file 'exit 0 output)))
    (should-not (efrit-run-tests--result-ok
                 (efrit-run-tests--result-of test-run-tests--suite-file 'exit 1 output)))
    (should-not (efrit-run-tests--result-ok
                 (efrit-run-tests--result-of test-run-tests--suite-file 'signal 9 output)))))

(ert-deftest test-run-tests-command-runs-every-test-without-a-selector ()
  "With no selector the suite's Emacs loads the file and runs all of it."
  (let ((command (efrit-run-tests--command "/repo/test/test-fixture.el"
                                           temporary-file-directory nil)))
    (should (equal '("-l" "/repo/test/test-fixture.el"
                     "--eval" "(ert-run-tests-batch-and-exit t)")
                   (last command 4)))))

(ert-deftest test-run-tests-command-hands-the-selector-to-ert-as-a-string ()
  "The selector is a regexp on test names.  ERT reads back the same
string, backslashes and quotes included."
  (dolist (selector '("test-markdown-image-fetch" "\\`test-\\(vcs\\|api\\)-" "a\"b"))
    (let ((command (efrit-run-tests--command "/repo/test/test-fixture.el"
                                             temporary-file-directory selector)))
      (ert-info ((format "command: %S" command))
        (should (equal '("-l" "/repo/test/test-fixture.el" "--eval")
                       (butlast (last command 4))))
        (should (equal `(ert-run-tests-batch-and-exit ,selector)
                       (read (car (last command)))))))))

(ert-deftest test-run-tests-selector-comes-from-the-environment ()
  "`make test-unit' always sets EFRIT_TEST_SELECTOR, to the empty string
when TEST_SELECTOR is not given; the empty string selects every test."
  (let ((process-environment (cons "EFRIT_TEST_SELECTOR=test-vcs-ahead" process-environment)))
    (should (equal "test-vcs-ahead" (efrit-run-tests--selector))))
  (let ((process-environment (cons "EFRIT_TEST_SELECTOR=" process-environment)))
    (should-not (efrit-run-tests--selector))))

(ert-deftest test-run-tests-make-hands-the-selector-to-the-runner-unchanged ()
  "`make test-unit TEST_SELECTOR=REGEXP' puts REGEXP in the runner's
environment as it was given.  To make, a `$' starts a variable
reference: the selector \"exit-code$\" reached the runner as
\"exit-code\" (2026-12-17).  The recipe's Emacs is replaced here by a
command that prints the variable, so no suite runs."
  (skip-unless (executable-find "make"))
  (let ((default-directory efrit-run-tests--repo)
        ;; this suite runs under `make test-unit', whose own variables
        ;; and flags must not reach the make that is tested
        (process-environment
         (cl-remove-if (lambda (entry)
                         (string-match-p
                          "\\`\\(?:MAKEFLAGS\\|MFLAGS\\|MAKELEVEL\\|TEST_SELECTOR\\|EFRIT_TEST_SELECTOR\\)="
                          entry))
                       process-environment)))
    (dolist (selector '("test-vcs-ahead" "exit-code$" "a$b" "\\`test-\\(vcs\\|api\\)-"))
      (with-temp-buffer
        (let ((status (call-process "make" nil t nil "test-unit"
                                    "EMACS_BATCH=printenv EFRIT_TEST_SELECTOR; :"
                                    (concat "TEST_SELECTOR=" selector))))
          (ert-info ((format "selector %S, make exit %s, output:\n%s"
                             selector status (buffer-string)))
            (should (equal 0 status))
            (should (equal (concat selector "\n") (buffer-string)))))))))

(ert-deftest test-run-tests-ending-tells-a-signal-from-an-exit-code ()
  "`process-exit-status' is the signal number for a killed process, so
the number alone does not say which of the two happened."
  (should (equal "exit 13" (efrit-run-tests--ending 'exit 13)))
  (should (equal "killed by signal 13" (efrit-run-tests--ending 'signal 13))))

(provide 'test-run-tests)
;;; test-run-tests.el ends here
