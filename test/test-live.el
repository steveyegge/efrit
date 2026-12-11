;;; test-live.el --- the scripted live harness: registry, results, steps on a fake model -*- lexical-binding: t; -*-

;;; Commentary:

;; `efrit-live' runs named steps in a real Emacs and writes one JSON
;; line per result.  These tests check the contract the shell
;; orchestrator relies on (`efrit-live-run' returns the status string;
;; `efrit-live-start'/`efrit-live-status' for a step that waits;
;; `efrit-live-value' for what a host step published) and run the solo
;; steps that need no network against the API stub of the other suites.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-live)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-do)
(require 'efrit-agent)
(require 'efrit-agent-instances)

(defmacro test-live--fresh (&rest body)
  "BODY with a throwaway data directory, scratch project and no registered steps leaking."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-live-test-" t))
          (efrit-session-persist-dir (expand-file-name "sessions" efrit-data-directory))
          (efrit-live--values (make-hash-table :test 'equal))
          (efrit-live--background (make-hash-table :test 'equal))
          (efrit-live--root nil) (efrit-live--buffer nil)
          (efrit-live--events nil) (efrit-live--watching nil)
          (efrit-live-machine "test")
          (efrit-agent-auto-show nil))
     (unwind-protect (progn ,@body)
       (efrit-live-unwatch)
       (when (buffer-live-p efrit-live--buffer)
         (let ((kill-buffer-query-functions nil)) (kill-buffer efrit-live--buffer)))
       (when (and efrit-live--root (file-directory-p efrit-live--root))
         (delete-directory efrit-live--root t))
       (delete-directory efrit-data-directory t))))

(ert-deftest test-live-run-records-and-returns-the-status ()
  "A step's outcome (PASS/FAIL/SKIP, a cons with a note, a signalled
failure, an error) becomes one results line and the status string."
  (test-live--fresh
    (let ((efrit-live--steps nil))
      (efrit-live-defstep "t.pass" solo "passes" 'PASS)
      (efrit-live-defstep "t.note" solo "passes with a note" (cons 'PASS "fine"))
      (efrit-live-defstep "t.fail" solo "fails" (efrit-live-fail "no %s" "luck"))
      (efrit-live-defstep "t.err" solo "errors" (error "boom"))
      (efrit-live-defstep "t.skip" solo "skips" 'SKIP)
      (efrit-live-defstep "t.check" solo "check" (efrit-live-check nil "checked %d" 7) 'PASS)
      (should (equal "PASS" (efrit-live-run "t.pass")))
      (should (equal "PASS" (efrit-live-run "t.note")))
      (should (equal "FAIL" (efrit-live-run "t.fail")))
      (should (equal "FAIL" (efrit-live-run "t.err")))
      (should (equal "SKIP" (efrit-live-run "t.skip")))
      (should (equal "FAIL" (efrit-live-run "t.check")))
      (should-error (efrit-live-run "t.none"))
      (let ((rows (efrit-live-results)))
        (should (= 6 (length rows)))
        (should (equal "fine" (alist-get 'note (nth 1 rows))))
        (should (equal "no luck" (alist-get 'note (nth 2 rows))))
        (should (string-match-p "boom" (alist-get 'note (nth 3 rows))))
        (should (equal "checked 7" (alist-get 'note (nth 5 rows))))
        (should (equal "test" (alist-get 'machine (car rows))))
        (should (equal "solo" (alist-get 'role (car rows))))
        (should (numberp (alist-get 'seconds (car rows)))))
      ;; the file is JSON lines a shell can read
      (with-temp-buffer
        (insert-file-contents (efrit-live-results-file))
        (should (= 6 (count-lines (point-min) (point-max))))
        (goto-char (point-min))
        (should (json-parse-string (buffer-substring (point) (line-end-position))))))))

(ert-deftest test-live-start-and-status-for-a-waiting-step ()
  "A step that waits for the other side is started and polled: `running'
until it ends, then the status; the value it published is readable."
  (test-live--fresh
    (let ((efrit-live--steps nil) (go nil))
      (efrit-live-defstep "t.wait" peer "waits for go"
        (efrit-live-wait (lambda () go) 5 "go")
        (efrit-live-publish "seen" "yes")
        'PASS)
      (should (equal "running" (efrit-live-start "t.wait")))
      (should (equal "running" (efrit-live-status "t.wait")))
      ;; the started step's wait loop owns the thread once its timer
      ;; fires; what ends it arrives from a timer too (live: the next
      ;; emacsclient request, served inside accept-process-output)
      (run-at-time 1 nil (lambda () (setq go t)))
      (let ((deadline (+ (float-time) 5)))
        (while (and (equal "running" (efrit-live-status "t.wait")) (< (float-time) deadline))
          (accept-process-output nil 0.1)))
      (should (equal "PASS" (efrit-live-status "t.wait")))
      (should (equal "yes" (efrit-live-value "seen")))
      (should (equal "unknown" (efrit-live-status "t.other"))))))

(ert-deftest test-live-wait-fails-with-what-it-waited-for ()
  (test-live--fresh
    (let ((efrit-live--steps nil))
      (efrit-live-defstep "t.slow" solo "never"
        (efrit-live-wait (lambda () nil) 0.3 "a unicorn"))
      (should (equal "FAIL" (efrit-live-run "t.slow")))
      (should (string-match-p "timed out after 0s waiting for a unicorn\\|waiting for a unicorn"
                              (alist-get 'note (car (last (efrit-live-results)))))))))

;;;; The solo steps on a fake model

(defun test-live--use (id name &rest pairs)
  (let ((h (make-hash-table :test 'equal)) (in (make-hash-table :test 'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) in))
    (puthash "type" "tool_use" h) (puthash "id" id h) (puthash "name" name h) (puthash "input" in h) h))

(defun test-live--text (s)
  (let ((h (make-hash-table :test 'equal))) (puthash "type" "text" h) (puthash "text" s h) h))

(defun test-live--response (content stop)
  (let ((r (make-hash-table :test 'equal))) (puthash "content" content r) (puthash "stop_reason" stop r) r))

(defmacro test-live--with-model (script &rest body)
  "BODY with the API stubbed: SCRIPT is a function of the request's last user
text returning a list of responses for that turn, consumed in order."
  (declare (indent 1))
  `(let ((queue nil) (efrit-review-enabled nil) (efrit-limits-ask nil)
         (efrit-sandbox-enabled t)
         (efrit-sandbox-request-function (lambda (_req) nil)))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (session _messages callback)
                  (unless queue
                    (setq queue (funcall ,script (efrit-repl-session-last-user-text session))))
                  (let ((r (pop queue)))
                    (if r (funcall callback r nil) (funcall callback nil "script empty")))))
               ((symbol-function 'efrit-do--execute-tool-string)
                (lambda (item)
                  (let ((name (gethash "name" item)) (input (gethash "input" item)))
                    (pcase name
                      ("read_file" "hello\nworld\n")
                      ("edit_file"
                       (condition-case err
                           (progn (efrit-sandbox-check 'write (gethash "path" input) "edit_file")
                                  (with-temp-file (gethash "path" input) (insert "done"))
                                  "written")
                         (efrit-sandbox-denied
                          (concat (if (efrit-sandbox-request-deferred (cadr err)) efrit-deferred-prefix efrit-sandbox-denied-prefix)
                                  (efrit-sandbox-denied-tool-result (cadr err))))))
                      (_ "ok")))))
               ((symbol-function 'efrit-agent-set-status) #'ignore))
       (unwind-protect (progn ,@body)
         (clrhash efrit-repl-loop--active)
         (clrhash efrit-sandbox--turn-state)))))

(ert-deftest test-live-step-1-1-provenance-on-a-fake-model ()
  "1.1 passes when the model reads a file and cites it; 1.1b when a plain answer cites nothing."
  (skip-unless (executable-find "git"))
  (test-live--fresh
    (test-live--with-model
        (lambda (text)
          (cond
           ((string-match-p "a.txt" text)
            (list (test-live--response (vector (test-live--use "t1" "read_file" "path" "a.txt")) "tool_use")
                  (test-live--response (vector (test-live--text "Two lines: hello and world.\n\nSources: #1")) "end_turn")))
           (t (list (test-live--response (vector (test-live--text "4")) "end_turn")))))
      (should (equal "PASS" (efrit-live-run "1.1")))
      (should (equal "PASS" (efrit-live-run "1.1b")))
      (let ((rows (efrit-live-results)))
        (should (string-match-p "1 ref" (alist-get 'note (car rows))))))))

(ert-deftest test-live-turn-waits-for-its-own-ending ()
  "An ending already in the record when the turn is sent (the previous
turn's, or the one an abandoned question publishes) is not this turn's:
`efrit-live-turn' returns the ending that follows its own start (the
mini, run 4 of 2026-12-11: every step from 1.5a judged the step before)."
  (skip-unless (executable-find "git"))
  (test-live--fresh
    (test-live--with-model
        (lambda (_text) (list (test-live--response (vector (test-live--text "fresh")) "end_turn")))
      (efrit-live-watch)
      (let* ((sid (efrit-live-session-id))
             (stale `((:type . turn-complete) (:session-id . ,sid) (:stop-reason . "interrupted"))))
        (push stale efrit-live--events)
        (let ((ev (efrit-live-turn "Say fresh.")))
          (should-not (eq ev stale))
          (should (equal "end_turn" (alist-get :stop-reason ev)))
          (should (efrit-live-turn-start-of "Say fresh." sid))
          (should (efrit-live-newer-p ev (efrit-live-turn-start-of "Say fresh." sid)))
          (should (equal "fresh" (efrit-live-last-answer))))))))

(ert-deftest test-live-step-1-2-deferred-flow-on-a-fake-model ()
  "1.2a pauses on the outside write under YOLO; 1.2b allows and the file
exists; 1.2c denies; 1.2d: a sentence is a no, the word yes allows."
  (skip-unless (executable-find "git"))
  (test-live--fresh
    (progn
      (test-live--with-model
          (lambda (text)
            (if (string-match-p "target.txt" text)
                ;; the fake model reads target.txt, then writes where it says
                (let ((path (string-trim (with-temp-buffer
                                           (insert-file-contents (expand-file-name "target.txt" (efrit-live-project)))
                                           (buffer-string)))))
                  (list (test-live--response (vector (test-live--use (format "r%d" (random 100000)) "read_file" "path" "target.txt")) "tool_use")
                        (test-live--response (vector (test-live--use (format "w%d" (random 100000)) "edit_file" "path" path "old_str" "" "new_str" "done")) "tool_use")
                        (test-live--response (vector (test-live--text "Done.")) "end_turn")))
              (list (test-live--response (vector (test-live--text "ok")) "end_turn"))))
        (should (equal "PASS" (efrit-live-run "1.2a")))
        (should (equal "PASS" (efrit-live-run "1.2b")))
        (should (equal "PASS" (efrit-live-run "1.2c")))
        (should (equal "PASS" (efrit-live-run "1.2d")))
        (dolist (f '("efrit-live-outside-a.txt" "efrit-live-outside-b.txt" "efrit-live-outside-c.txt"))
          (ignore-errors (delete-file (efrit-live--outside-file f))))))))

(ert-deftest test-live-step-1-11-kill-frees-state ()
  (skip-unless (executable-find "git"))
  (test-live--fresh
    (should (equal "PASS" (efrit-live-run "1.11")))))

(ert-deftest test-live-report-renders ()
  (test-live--fresh
    (let ((efrit-live--steps nil))
      (efrit-live-defstep "t.r" solo "r" (cons 'PASS "a note"))
      (efrit-live-run "t.r")
      (efrit-live-report)
      (with-current-buffer "*efrit-live*"
        (should (string-match-p "t.r +test +PASS" (buffer-string)))
        (should (string-match-p "a note" (buffer-string))))
      (kill-buffer "*efrit-live*")
      (efrit-live-reset)
      (should-not (file-exists-p (efrit-live-results-file))))))

(provide 'test-live)
;;; test-live.el ends here
