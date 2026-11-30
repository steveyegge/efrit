;;; test-t3.el --- efrit-t3 viewer against the fake T3 server -*- lexical-binding: t; -*-

;;; Commentary:

;; The fake server (test/fixtures/t3-fake-server.py) has two threads;
;; thread-a waits on an approval.  These tests drive the thread list
;; and a thread buffer the way a user would: open, press a button,
;; type and RET, C-c C-k; and read what the server recorded.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-t3)
(require 'efrit-agent)

(defvar test-t3v--server nil)
(defvar test-t3v--port nil)

(defun test-t3v--script ()
  (expand-file-name "fixtures/t3-fake-server.py"
                    (file-name-directory (or load-file-name buffer-file-name (locate-library "test-t3")))))

(defun test-t3v--start-server ()
  "Start the fake server once per Emacs; return its base URL."
  (unless (and test-t3v--server (process-live-p test-t3v--server))
    (let ((out ""))
      (setq test-t3v--server
            (make-process :name "t3-fake-server" :noquery t
                          :command (list "python3" "-I" (test-t3v--script))
                          :filter (lambda (_p s) (setq out (concat out s)))))
      (let ((deadline (time-add (current-time) 10)))
        (while (and (not (string-match "\\([0-9]+\\)\n" out)) (time-less-p (current-time) deadline))
          (accept-process-output nil 0.05)))
      (unless (string-match "\\([0-9]+\\)\n" out) (error "t3 fake server did not start: %s" out))
      (setq test-t3v--port (string-to-number (match-string 1 out)))
      (set-process-filter test-t3v--server nil)))
  (format "http://127.0.0.1:%d" test-t3v--port))

(defun test-t3v--pump (pred &optional seconds)
  (let ((deadline (time-add (current-time) (or seconds 8))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun test-t3v--text (buf)
  (with-current-buffer buf (buffer-substring-no-properties (point-min) (point-max))))

(defun test-t3v--press-button (buf text)
  "In BUF press the first widget button whose label contains TEXT; non-nil when found."
  (with-current-buffer buf
    (catch 'pressed
      (dolist (ov (sort (overlays-in (point-min) (point-max)) (lambda (a b) (< (overlay-start a) (overlay-start b)))))
        (when-let* ((w (overlay-get ov 'button)))
          (when (and (eq (car w) 'push-button)
                     (string-search text (format "%s" (widget-get w :value))))
            (widget-apply w :notify w)
            (throw 'pressed t))))
      nil)))

(defun test-t3v--dump (env)
  "What the server recorded: an alist with `commands' and `acks'."
  (let ((dump nil) (rpc (efrit-t3-env-rpc env)))
    (efrit-websocket-send-text (efrit-t3-rpc-websocket rpc) "__dump__")
    (cl-letf (((symbol-function 'efrit-t3-rpc--on-frame)
               (lambda (_r text) (setq dump (json-parse-string text :object-type 'alist :array-type 'list)))))
      (test-t3v--pump (lambda () dump)))
    dump))

(defun test-t3v--type-and-send (buf text &optional queue)
  (with-current-buffer buf
    (goto-char (point-max))
    (insert text)
    (if queue (efrit-t3-send-queue) (efrit-t3-send))))

(defmacro test-t3v--connected (var &rest body)
  "Connect to the fake server as VAR (an env) with a fresh data directory; run BODY; disconnect."
  (declare (indent 1))
  `(let ((efrit-data-directory (make-temp-file "efrit-t3v-" t))
         (efrit-t3--envs nil)
         (,var nil))
     (unwind-protect
         (let ((base (test-t3v--start-server)))
           (efrit-t3-save-credential base "T3TOKEN" "orchestration:read orchestration:operate")
           (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b))))
             (setq ,var (efrit-t3-connect base))
             (should (test-t3v--pump (lambda () (memq (efrit-t3-env-state ,var) '(ready closed)))))
             (should (eq 'ready (efrit-t3-env-state ,var)))
             ,@body))
       (when ,var
         (ignore-errors (efrit-t3-disconnect ,var))
         (maphash (lambda (_id b) (when (buffer-live-p b) (kill-buffer b))) (efrit-t3-env-buffers ,var))
         (when (buffer-live-p (efrit-t3-env-list-buffer ,var)) (kill-buffer (efrit-t3-env-list-buffer ,var))))
       (delete-directory efrit-data-directory t))))

(ert-deftest test-t3-thread-list-shows-threads-with-pending-mark ()
  "After connecting, the shell snapshot fills the list: thread-a first
with ⛨ (it waits on an approval), thread-b idle; the project title
resolves from the snapshot's projects."
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3v--connected env
    (should (test-t3v--pump (lambda () (= 2 (hash-table-count (efrit-t3-env-threads env))))))
    (let ((buf (efrit-t3-env-list-buffer env)))
      (should (buffer-live-p buf))
      (should (test-t3v--pump (lambda () (string-search "Fix the flaky test" (test-t3v--text buf)))))
      (let ((text (test-t3v--text buf)))
        (should (string-search "Write release notes" text))
        (should (string-search "demo project" text))
        (should (string-search "⛨ command" text))
        ;; pending first
        (should (< (string-search "Fix the flaky test" text) (string-search "Write release notes" text))))
      (with-current-buffer buf
        (goto-char (point-min))
        (forward-line 0)
        (should (equal "thread-a" (tabulated-list-get-id)))))))

(ert-deftest test-t3-thread-buffer-renders-projection-and-approval-buttons ()
  "Opening thread-a draws the projection: the ❯ user line, the assistant
text, a command row with its failed output, and the approval request
with one button per option; the status is waiting."
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3v--connected env
    (should (test-t3v--pump (lambda () (= 2 (hash-table-count (efrit-t3-env-threads env))))))
    (let ((buf (efrit-t3-open-thread env "thread-a")))
      (should (buffer-live-p buf))
      (should (test-t3v--pump (lambda () (string-search "synchronized" (test-t3v--text buf)))))
      (let ((text (test-t3v--text buf)))
        (should (string-search "please fix test_foo" text))
        (should (string-search "I will run the suite first." text))
        (should (string-search "pytest -x" text))
        (should (string-search "Run `rm -rf build && make`?" text))
        (should (string-search "rebuild from scratch" text))
        (should (string-search "accept  Allow once" text))
        (should (string-search "acceptForSession  Allow for this session" text))
        (should (string-search "decline  Deny" text))
        ;; the header note names the thread and its mode
        (should (string-search "Fix the flaky test · approval-required · main" text)))
      (with-current-buffer buf
        (should (eq 'waiting efrit-agent--status))
        (should efrit-t3-thread-mode)
        (should (equal "t3:thread-a" efrit-agent--session-id))
        (should (string-prefix-p "t3 Fix the flaky test>" (efrit-t3--prompt-text)))
        ;; the header's buttons read the shell row
        (let ((meta (efrit-t3--meta)))
          (should (equal "approval-required" (alist-get 'approval meta)))
          (should (equal "Fix the flaky test" (alist-get 'title meta))))
        ;; the command row is a tool row that failed (exit code 1)
        (let* ((tool-id (car (gethash "ti-3" efrit-t3--drawn)))
               (region (efrit-agent--find-tool-region tool-id)))
          (should (stringp tool-id))
          (should region)
          (should (equal "command" (get-text-property (car region) 'efrit-tool-name)))
          (should-not (get-text-property (car region) 'efrit-tool-running))
          (should-not (get-text-property (car region) 'efrit-tool-success)))))))

(ert-deftest test-t3-approval-button-sends-respond-and-row-folds ()
  "Pressing the accept button dispatches runtime-request.respond with the
request id; the server's runtime-request.updated event redraws the row
as its outcome (no buttons left), the status leaves waiting, and the
list's ⛨ goes away."
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3v--connected env
    (should (test-t3v--pump (lambda () (= 2 (hash-table-count (efrit-t3-env-threads env))))))
    (let ((buf (efrit-t3-open-thread env "thread-a")))
      (should (test-t3v--pump (lambda () (string-search "accept  Allow once" (test-t3v--text buf)))))
      (should (test-t3v--press-button buf "Allow once"))
      (should (test-t3v--pump (lambda () (string-search "Run `rm -rf build && make`? — accept" (test-t3v--text buf)))))
      (should-not (string-search "Allow once" (test-t3v--text buf)))
      (should-not (test-t3v--press-button buf "Allow once"))
      (with-current-buffer buf
        (should-not (eq 'waiting efrit-agent--status)))
      (let* ((dump (test-t3v--dump env))
             (cmd (car (last (alist-get 'commands dump)))))
        (should (equal "runtime-request.respond" (alist-get 'type cmd)))
        (should (equal "req-1" (alist-get 'requestId cmd)))
        (should (equal "accept" (alist-get 'decision cmd)))
        (should (equal "thread-a" (alist-get 'threadId cmd)))
        (should (string-match-p "\\`[0-9a-f-]\\{36\\}\\'" (alist-get 'commandId cmd))))
      ;; the shell's thread.updated cleared the pending mark
      (should (test-t3v--pump (lambda () (not (string-search "⛨" (test-t3v--text (efrit-t3-env-list-buffer env)))))))
      (should (string-search "running" (test-t3v--text (efrit-t3-env-list-buffer env)))))))

(ert-deftest test-t3-send-dispatches-message-and-event-draws-it ()
  "RET in the input sends message.dispatch (commandId = messageId, a
UUID; steer_active while run-1 is live, start_immediately once it is
over); the input clears; the server's turn-item event draws the ❯ line.
C-c C-k sends run.interrupt for the active run; after the run.updated
the next message starts a new run."
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3v--connected env
    (should (test-t3v--pump (lambda () (= 2 (hash-table-count (efrit-t3-env-threads env))))))
    (let ((buf (efrit-t3-open-thread env "thread-a")))
      (should (test-t3v--pump (lambda () (string-search "synchronized" (test-t3v--text buf)))))
      ;; run-1 is waiting → a steer
      (test-t3v--type-and-send buf "also check test_bar")
      (should (test-t3v--pump (lambda () (string-search "❯ also check test_bar" (test-t3v--text buf)))))
      (with-current-buffer buf
        (should (equal "" (efrit-agent--get-input))))
      (let* ((cmd (car (last (alist-get 'commands (test-t3v--dump env))))))
        (should (equal "message.dispatch" (alist-get 'type cmd)))
        (should (equal (alist-get 'commandId cmd) (alist-get 'messageId cmd)))
        (should (equal "user" (alist-get 'createdBy cmd)))
        (should (equal "steer_active" (alist-get 'type (alist-get 'dispatchMode cmd))))
        (should (equal "run-1" (alist-get 'targetRunId (alist-get 'dispatchMode cmd)))))
      ;; M-RET queues
      (test-t3v--type-and-send buf "and the docs" t)
      (should (test-t3v--pump (lambda () (string-search "❯ and the docs" (test-t3v--text buf)))))
      (should (equal "queue_after_active"
                     (alist-get 'type (alist-get 'dispatchMode (car (last (alist-get 'commands (test-t3v--dump env))))))))
      ;; interrupt the active run
      (with-current-buffer buf (efrit-t3-interrupt))
      (should (test-t3v--pump (lambda () (not (with-current-buffer buf (efrit-t3--active-run))))))
      (let ((cmd (car (last (alist-get 'commands (test-t3v--dump env))))))
        (should (equal "run.interrupt" (alist-get 'type cmd)))
        (should (equal "run-1" (alist-get 'runId cmd)))
        (should (eq t (alist-get 'holdQueue cmd))))
      ;; no run → start_immediately
      (test-t3v--type-and-send buf "start over")
      (should (test-t3v--pump (lambda () (string-search "❯ start over" (test-t3v--text buf)))))
      (should (equal "start_immediately"
                     (alist-get 'type (alist-get 'dispatchMode (car (last (alist-get 'commands (test-t3v--dump env)))))))))))

(ert-deftest test-t3-empty-input-and-no-run-are-user-errors ()
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3v--connected env
    (should (test-t3v--pump (lambda () (= 2 (hash-table-count (efrit-t3-env-threads env))))))
    (let ((buf (efrit-t3-open-thread env "thread-a")))
      (should (test-t3v--pump (lambda () (string-search "synchronized" (test-t3v--text buf)))))
      (with-current-buffer buf
        (should-error (efrit-t3-send) :type 'user-error)
        ;; a thread with no live run cannot be interrupted
        (clrhash efrit-t3--runs)
        (should-error (efrit-t3-interrupt) :type 'user-error)))))

(ert-deftest test-t3-unknown-thread-ends-subscription-with-a-note ()
  "Opening a thread the server does not have: the subscription fails and
the buffer says so instead of hanging."
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3v--connected env
    (should (test-t3v--pump (lambda () (= 2 (hash-table-count (efrit-t3-env-threads env))))))
    (let ((buf (efrit-t3-open-thread env "thread-b")))
      (should (test-t3v--pump (lambda () (string-search "subscription ended: no thread thread-b" (test-t3v--text buf)))))
      (with-current-buffer buf
        (should-not efrit-t3--subscription)))))

(ert-deftest test-t3-disconnect-marks-buffers-and-list ()
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3v--connected env
    (should (test-t3v--pump (lambda () (= 2 (hash-table-count (efrit-t3-env-threads env))))))
    (let ((buf (efrit-t3-open-thread env "thread-a")))
      (should (test-t3v--pump (lambda () (string-search "synchronized" (test-t3v--text buf)))))
      (efrit-t3-disconnect env)
      (should (test-t3v--pump (lambda () (string-search "connection closed" (test-t3v--text buf)))))
      (with-current-buffer buf
        (should (equal "disconnected " (efrit-t3--prompt-text)))
        (should-error (efrit-t3-respond "req-1" "accept") :type 'user-error))
      (should-not (efrit-t3-envs))
      (with-current-buffer (efrit-t3-env-list-buffer env)
        (should (equal ":closed" mode-line-process))))))

(ert-deftest test-t3-reconnect-resumes-thread-after-last-sequence ()
  "After a disconnect, `efrit-t3-reconnect' opens the socket again with
the saved token; the open thread buffer subscribes with afterSequence
(the server then sends no snapshot, only synchronized), keeps its
transcript, and events flow again."
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3v--connected env
    (should (test-t3v--pump (lambda () (= 2 (hash-table-count (efrit-t3-env-threads env))))))
    (let ((buf (efrit-t3-open-thread env "thread-a")))
      (should (test-t3v--pump (lambda () (string-search "synchronized" (test-t3v--text buf)))))
      (efrit-t3-disconnect env)
      (should (test-t3v--pump (lambda () (string-search "connection closed" (test-t3v--text buf)))))
      (let ((requests nil))
        ;; watch what the resume asks for
        (advice-add 'efrit-t3-rpc-subscribe :before
                    (lambda (_rpc tag payload &rest _) (push (cons tag payload) requests))
                    '((name . test-t3v-watch)))
        (unwind-protect
            (progn
              (efrit-t3-reconnect env)
              (should (test-t3v--pump (lambda () (eq 'ready (efrit-t3-env-state env)))))
              (should (test-t3v--pump (lambda () (string-search "connected again; resuming" (test-t3v--text buf)))))
              (let ((sub (assoc "orchestration.subscribeThread" requests)))
                (should sub)
                (should (equal 100 (alist-get 'afterSequence (cdr sub))))))
          (advice-remove 'efrit-t3-rpc-subscribe 'test-t3v-watch)))
      ;; the transcript survived (no second snapshot redraw), the ❯ line still there
      (should (= 1 (cl-count "please fix test_foo" (split-string (test-t3v--text buf) "\n") :test #'string-search)))
      ;; and a command round-trips again: its event lands in the same buffer
      (test-t3v--type-and-send buf "after the resume")
      (should (test-t3v--pump (lambda () (string-search "❯ after the resume" (test-t3v--text buf))))))))

(ert-deftest test-t3-uuid-shape ()
  (let ((u (efrit-t3--uuid)))
    (should (string-match-p "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'" u))
    (should-not (equal u (efrit-t3--uuid)))))

(provide 'test-t3)
;;; test-t3.el ends here
