;;; test-agent-consult.el --- list_sessions and ask_session -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'efrit-agent)
(require 'efrit-agent-consult)
(require 'efrit-repl-session)
(require 'efrit-tool-registry)

(defun test-consult--buffer (name)
  (let ((buf (get-buffer-create name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t)) (erase-buffer))
      (efrit-agent-mode)
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (setq default-directory temporary-file-directory)
      (setq efrit-agent--repl-session (efrit-repl-session-create temporary-file-directory))
      (setf (efrit-repl-session-buffer efrit-agent--repl-session) buf))
    buf))

(defun test-consult--hash (&rest kv)
  (let ((h (make-hash-table :test 'equal)))
    (while kv (puthash (pop kv) (pop kv) h))
    h))

(ert-deftest test-consult-lists-peers-and-answers-from-their-conversation ()
  (let* ((efrit-agent-auto-show nil)
         (efrit-sandbox-enabled nil)
         (a (test-consult--buffer "*efrit[alpha]*"))
         (b (test-consult--buffer "*efrit[beta:fix]*"))
         (sb (buffer-local-value 'efrit-agent--repl-session b))
         (efrit-current-session-id (efrit-repl-session-id (buffer-local-value 'efrit-agent--repl-session a)))
         (sent nil) (notes nil))
    (unwind-protect
        (progn
          ;; oldest first, as the session keeps it
          (setf (efrit-repl-session-conversation sb)
                (list (list :role 'user :content "Add tests for the retry queue consumer")
                      (list :role 'assistant :content "Added six retry tests in test/queue; shutdown is covered by two.")))
          ;; list: the asking session is not a peer of itself
          (let ((listing (efrit-tool-registry-dispatch "list_sessions" (test-consult--hash))))
            (should (string-match-p "beta:fix" listing))
            (should-not (string-match-p "alpha" listing))
            (should (string-match-p "last asked: Add tests" listing)))
          ;; ask: a side request carrying the peer's conversation; the peer is noted
          (efrit-subscribe 'note (lambda (e) (push (alist-get :text e) notes)))
          (cl-letf (((symbol-function 'efrit-api-request-sync)
                     (lambda (request &optional _timeout)
                       (setq sent request)
                       (test-consult--hash "stop_reason" "end_turn"
                                           "content" (vector (test-consult--hash "type" "text" "text" "Yes, two of six cover shutdown."))))))
            (let ((answer (efrit-tool-registry-dispatch
                           "ask_session" (test-consult--hash "session" "beta:fix" "question" "Do the tests cover shutdown?"))))
              (should (string-match-p "Yes, two of six" answer))
              (should (string-match-p "Answer about beta:fix" answer))
              (let ((prompt (alist-get "content" (aref (alist-get "messages" sent nil nil #'equal) 0) nil nil #'equal)))
                (should (string-match-p "USER: Add tests for the retry queue" prompt))
                (should (string-match-p "ASSISTANT: Added six retry tests" prompt))
                ;; in reading order
                (should (< (string-match "USER: Add tests" prompt) (string-match "ASSISTANT: Added" prompt)))
                (should (string-match-p "Question from a peer agent: Do the tests cover shutdown" prompt)))
              (should (seq-some (lambda (n) (string-match-p "consulted by" n)) notes))
              ;; the peer's own state is untouched
              (should (= 2 (length (efrit-repl-session-conversation sb))))
              (should (null (efrit-repl-session-queue sb)))))
          ;; an unknown peer is an error that lists the choices
          (should (string-match-p "\\`Error: no other agent session named \"nope\""
                                  (efrit-tool-registry-dispatch "ask_session" (test-consult--hash "session" "nope" "question" "x")))))
      (kill-buffer a) (kill-buffer b))))

;;;; start_session

(require 'efrit-sandbox)
(require 'efrit-agent-instances)

(defvar efrit-project-root)
(defvar efrit-data-directory)
(defvar efrit-prompt-turn-unattended)

(defmacro test-consult--with-start-session (&rest body)
  "Run BODY with the sandbox on, nothing granted, and a fresh directory DIR.
ASKED collects the requests that reach the prompt, newest first, and
ANSWER is what the prompt answers.  SENT collects (SHOWN . API-INPUT)
of each first turn, and STARTED is what the send returns.  MADE is a
function that lists the agent buffers of DIR; they are killed after."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (file-truename (make-temp-file "efrit-consult-" t))))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-consult-data-" t)))
          (efrit-project-root dir)
          (efrit-agent-auto-show nil)
          (efrit-sandbox-enabled t)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal))
          (asked nil) (answer 'once) (sent nil) (started t)
          (efrit-sandbox-request-function (lambda (request) (push request asked) answer))
          (made (lambda ()
                  (cl-remove-if-not
                   (lambda (b) (and (eq (buffer-local-value 'major-mode b) 'efrit-agent-mode)
                                    (equal (buffer-local-value 'default-directory b) dir)))
                   (buffer-list)))))
     (unwind-protect
         (cl-letf (((symbol-function 'efrit-agent--repl-send)
                    (lambda (shown &optional api) (push (cons shown api) sent) started))
                   ((symbol-function 'efrit-agent-display) #'ignore))
           ,@body)
       (dolist (b (funcall made))
         ;; the query hook of an agent buffer is buffer-local: the
         ;; binding that turns it off is made in that buffer
         (with-current-buffer b
           (let ((kill-buffer-query-functions nil)) (kill-buffer b))))
       (delete-directory dir t)
       (delete-directory efrit-data-directory t))))

(ert-deftest test-consult-start-session-asks-each-time-then-starts ()
  "start_session asks the user at each call, with the directory and the
first message in view, and records no grant.  A yes makes an agent
buffer for the directory and starts its first turn with the message.
A no makes no buffer."
  (test-consult--with-start-session
    (let* ((efrit-current-session-id "asking-session")
           (result (efrit-tool-registry-dispatch
                    "start_session"
                    (test-consult--hash "directory" dir "name" "helper" "text" "Run the queue tests"))))
      (message "result: %s\nasked: %S\nsent: %S" result
               (mapcar #'efrit-sandbox-request-detail asked) sent)
      (should (= 1 (length asked)))
      (let ((request (car asked)))
        (should (equal "start_session" (efrit-sandbox-request-tool request)))
        (should (string-match-p (regexp-quote (abbreviate-file-name (directory-file-name dir)))
                                (efrit-sandbox-request-detail request)))
        (should (string-match-p "Run the queue tests" (efrit-sandbox-request-detail request)))
        ;; the prompt offers "once" only
        (should (efrit-sandbox-request-once-only-p request)))
      (let ((buffer (get-buffer (efrit-agent-instance-buffer-name dir "helper"))))
        (should (buffer-live-p buffer))
        (should (eq 'efrit-agent-mode (buffer-local-value 'major-mode buffer)))
        (should (equal dir (buffer-local-value 'default-directory buffer))))
      (should (= 1 (length sent)))
      (let ((turn (format "%s\n%s" (car (car sent)) (cdr (car sent)))))
        (should (string-match-p "Run the queue tests" turn))
        ;; the new session reads who asked: the user did not type this
        (should (string-match-p "asking-session" turn)))
      (should (string-match-p "helper" result))
      (should-not (string-match-p "Error" result))
      ;; no grant was recorded: the next call asks again
      (efrit-tool-registry-dispatch
       "start_session" (test-consult--hash "directory" dir "name" "second" "text" "x"))
      (should (= 2 (length asked)))
      (should (= 2 (length (funcall made))))
      ;; a no: no buffer, and the denial goes to the dispatcher
      (setq answer nil)
      (should-error (efrit-tool-registry-dispatch
                     "start_session" (test-consult--hash "directory" dir "name" "third" "text" "x"))
                    :type 'efrit-sandbox-denied)
      (should (= 3 (length asked)))
      (should (= 2 (length (funcall made)))))))

(ert-deftest test-consult-start-session-unattended-is-refused-unasked ()
  "With nobody at the keyboard start_session is refused and nobody is
asked.  A turn that a timer started, or a session that answers prompts
by policy, does not start a second session."
  (test-consult--with-start-session
    (let* ((efrit-prompt-turn-unattended t)
           (err (should-error (efrit-tool-registry-dispatch
                               "start_session" (test-consult--hash "directory" dir "text" "x"))
                              :type 'efrit-sandbox-denied))
           (request (cadr err)))
      (message "refusal: %s" (efrit-sandbox-request-detail request))
      (should-not asked)
      (should-not (efrit-sandbox-request-asked request))
      (should (string-match-p "nobody" (efrit-sandbox-request-detail request)))
      (should-not (funcall made)))))

(ert-deftest test-consult-start-session-checks-its-input-before-it-asks ()
  "A directory that does not exist, or no first message, is an error
result, and nobody is asked about a call that cannot run.  When the
first turn does not start, the new buffer is killed."
  (test-consult--with-start-session
    (let ((missing (expand-file-name "no-such-directory" dir)))
      (should (string-match-p "does not exist"
                              (efrit-tool-registry-dispatch
                               "start_session" (test-consult--hash "directory" missing "text" "x"))))
      (should (string-match-p "text"
                              (efrit-tool-registry-dispatch
                               "start_session" (test-consult--hash "directory" dir "text" "  "))))
      (should-not asked)
      (setq started nil)
      (let ((result (efrit-tool-registry-dispatch
                     "start_session" (test-consult--hash "directory" dir "name" "stuck" "text" "x"))))
        (message "the turn did not start: %s" result)
        (should (= 1 (length asked)))
        (should (string-match-p "Error" result))
        (should-not (funcall made))))))

(defvar efrit-repl-loop--active)
(defvar efrit-do--session-tool-count)

(ert-deftest test-consult-start-session-failed-first-turn-leaves-no-buffer-unasked ()
  "When the first turn of a started session fails after it began, the new
buffer is killed and nobody is asked.  The session is `working' then,
and an agent buffer with a turn that runs asks before a kill.  The
question would open inside a tool call of the asking session, about a
buffer that the user did not open."
  (require 'efrit-repl-loop)
  (test-consult--with-start-session
    (let ((questions nil) (held nil))
      (cl-letf (((symbol-function 'efrit-agent--repl-send)
                 (lambda (&rest _)
                   (setq held efrit-agent--repl-session)
                   (efrit-repl-loop-hold held)
                   (error "The first request could not be built")))
                ;; a question would read stdin in batch: the stub
                ;; records it and says no
                ((symbol-function 'yes-or-no-p)
                 (lambda (prompt) (push prompt questions) nil)))
        (unwind-protect
            (let ((result (efrit-tool-registry-dispatch
                           "start_session"
                           (test-consult--hash "directory" dir "name" "broken" "text" "x"))))
              (message "result: %s\nquestions: %S" result questions)
              (should (string-match-p "could not be built" result))
              (should-not questions)
              (should-not (funcall made)))
          (when held
            (remhash (efrit-repl-session-id held) efrit-repl-loop--active)
            (efrit-repl-session-set-status held 'idle)))))))

(ert-deftest test-consult-start-session-first-turn-runs-as-the-new-session ()
  "The first request of a started session goes out as that session's code.
start_session runs inside a tool call of the asking session, so the id
of the asking session is current when the new turn starts.  The new
turn must not run under that id: it would reset the tool-call count of
the asking turn and read its limits.  The API call of the loop is a
stub, so no request is built."
  (require 'efrit-repl-loop)
  (require 'efrit-do-circuit-breaker)
  (require 'efrit-agent-tools)
  ;; each start is its own decision: its rows do not merge
  (should (member "start_session" efrit-agent--never-merge-tools))
  (let ((real-send (symbol-function 'efrit-agent--repl-send)))
    (test-consult--with-start-session
      (let ((request-ids nil) (new-id nil))
        (cl-letf (((symbol-function 'efrit-agent--repl-send) real-send)
                  ;; the seam that the loop tests stub: no request is built
                  ((symbol-function 'efrit-repl-loop--api-call)
                   (lambda (&rest _) (push efrit-current-session-id request-ids) nil))
                  ;; a question to the user reads stdin in batch and the
                  ;; run hangs; here it is a failure
                  ((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (error "The test reached a question: %s" prompt))))
          (unwind-protect
              (efrit-with-session "asking-session"
                (setq efrit-do--session-tool-count 7)
                (let ((result (efrit-tool-registry-dispatch
                               "start_session"
                               (test-consult--hash "directory" dir "name" "live"
                                                   "text" "Run the queue tests"))))
                  (message "result: %s\nrequests sent as: %S" result request-ids)
                  (should-not (string-match-p "Error" result)))
                (let ((buffer (get-buffer (efrit-agent-instance-buffer-name dir "live"))))
                  (should (buffer-live-p buffer))
                  (setq new-id (efrit-repl-session-id
                                (buffer-local-value 'efrit-agent--repl-session buffer))))
                (should (equal (list new-id) request-ids))
                (should (gethash new-id efrit-repl-loop--active))
                ;; the asking turn has its own count and its own id
                (should (= 7 efrit-do--session-tool-count))
                (should (equal "asking-session" efrit-current-session-id)))
            ;; The API call is a stub, so the turn never ends.  An agent
            ;; buffer with a turn that runs asks before it is killed
            (when-let* ((buffer (get-buffer (efrit-agent-instance-buffer-name dir "live")))
                        (session (buffer-local-value 'efrit-agent--repl-session buffer)))
              (efrit-repl-session-set-status session 'idle))
            (when new-id (remhash new-id efrit-repl-loop--active))
            (efrit-session-forget "asking-session")))))))

(provide 'test-agent-consult)

;;; test-agent-consult.el ends here
