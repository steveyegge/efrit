;;; test-acp.el --- bin/efrit-acp against a real efrit-sync host -*- lexical-binding: t; -*-

;;; Commentary:

;; This Emacs hosts efrit-sync on a socket in a temp directory with the
;; real `ssh-keygen -Y' verifier.  The shim (`bin/efrit-acp', Python)
;; pairs with a code, signs with its own key, opens an agent instance
;; with `session.new' and follows it.  A fake ACP client
;; (test/fixtures/acp-fake-client.py) plays T3 Code: initialize,
;; session/new, session/prompt; the turn itself is simulated here
;; (`efrit-repl-continue' stubbed) by publishing the events a real one
;; would, and what the client received is read from its log.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-agent)
(require 'efrit-agent-input)
(require 'efrit-agent-instances)
(require 'efrit-repl-session)
(require 'efrit-sync-host)

(defun test-acp--root ()
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name (locate-library "test-acp")))))

(defun test-acp--shim ()
  "The shim's path; nil when it is not in this checkout.
`bin/efrit-acp' is not committed (it lives outside the repository),
so these tests skip without it."
  (let ((shim (expand-file-name "bin/efrit-acp" (test-acp--root))))
    (and (file-executable-p shim) shim)))

(defun test-acp--ready-p ()
  (and (executable-find "python3") (executable-find "ssh-keygen") (test-acp--shim)))

(defun test-acp--pump (pred &optional seconds)
  (let ((deadline (time-add (current-time) (or seconds 10))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun test-acp--log-entries (log)
  "The fake client's log LOG as a list of alists (oldest first)."
  (when (file-exists-p log)
    (with-temp-buffer
      (insert-file-contents log)
      (let (out)
        (dolist (line (split-string (buffer-string) "\n" t))
          (push (json-parse-string line :object-type 'alist :array-type 'list :null-object nil :false-object nil) out))
        (nreverse out)))))

(defun test-acp--updates (log kind)
  "The `session/update' params of KIND the client received."
  (cl-loop for e in (test-acp--log-entries log)
           for params = (and (equal (alist-get 'dir e) "in") (equal (alist-get 'method e) "session/update")
                             (alist-get 'params e))
           when (and params (equal (alist-get 'sessionUpdate (alist-get 'update params)) kind))
           collect (alist-get 'update params)))

(defun test-acp--requests-in (log method)
  (cl-loop for e in (test-acp--log-entries log)
           when (and (equal (alist-get 'dir e) "in") (equal (alist-get 'method e) method))
           collect e))

(defun test-acp--results (log)
  "The results the client got, by request id."
  (cl-loop for e in (test-acp--log-entries log)
           when (and (equal (alist-get 'dir e) "in") (alist-get 'id e) (not (alist-get 'method e)))
           collect e))

(defmacro test-acp--with-host (&rest body)
  "BODY with this Emacs hosting efrit-sync in a temp data directory, real signer."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-acp-" t))
          (efrit-sync-auth--devices nil) (efrit-sync-auth--devices-loaded nil)
          (efrit-sync-auth--pairings nil)
          (efrit-sync-host--peers nil)
          (efrit-sync-host--logs (make-hash-table :test 'equal))
          (efrit-sync-host--streams (make-hash-table :test 'equal))
          (efrit-sync-message-flush-seconds 0.05)
          (efrit-agent-auto-show nil)
          (efrit-agent-question-menu nil)
          (root (file-name-as-directory (make-temp-file "efrit-acp-root-" t)))
          (efrit-agent--projects (list root))
          (state (make-temp-file "efrit-acp-state-" t))
          (log (make-temp-file "efrit-acp-log-")))
     (unwind-protect
         (progn ,@body)
       (when efrit-sync-host-mode (efrit-sync-host-mode -1))
       (dolist (b (efrit-agent-buffers)) (when (buffer-live-p b) (kill-buffer b)))
       (ignore-errors (delete-directory efrit-data-directory t))
       (ignore-errors (delete-directory root t))
       (ignore-errors (delete-directory state t))
       (ignore-errors (delete-file log)))))

(defun test-acp--run-client (script shim-args log state)
  "Start the fake client on SCRIPT (a list of steps) driving the shim; return the process."
  (let ((script-file (make-temp-file "efrit-acp-script-" nil ".json"))
        (process-environment (cons (concat "ACP_FAKE_LOG=" log) process-environment)))
    (with-temp-file script-file (insert (json-serialize (vconcat script))))
    (make-process :name "acp-fake-client" :noquery t
                  :command (append (list "python3" "-I" (expand-file-name "test/fixtures/acp-fake-client.py" (test-acp--root))
                                         "python3" "-I" (test-acp--shim)
                                         "--state" state "--log-level" "debug")
                                   shim-args
                                   (list "--" script-file))
                  :buffer (generate-new-buffer " *acp-client-stderr*")
                  :stderr (generate-new-buffer " *acp-client-stderr*")
                  :sentinel (lambda (_p _e) (ignore-errors (delete-file script-file))))))

(ert-deftest test-acp-shim-pairs-opens-a-session-and-relays-a-turn ()
  "End to end: the shim pairs with a real code and a real ssh-keygen
signature, initialize answers in the v1 shape, session/new opens an
agent instance on the host (session.new), session/prompt sends the
line as the user's and returns end_turn when the turn completes; the
turn's text, tool row and note reach the client as session/update."
  (skip-unless (test-acp--ready-p))
  (test-acp--with-host
    (efrit-sync-host-mode 1)
    (should (process-live-p efrit-sync-host--server))
    (let* ((code (efrit-sync-pairing-new '("session:read" "session:drive" "session:approve")))
           (sent nil)
           (script `(((call . "initialize") (params . ((protocolVersion . 2) (clientInfo . ((name . "fake-t3"))))))
                     ((call . "session/new") (params . ((cwd . "/tmp") (mcpServers . []))))
                     ((call . "session/prompt") (params . ((sessionId . "$SESSION") (prompt . [((type . "text") (text . "fix the test"))]))) (timeout . 40))
                     ((sleep . 0.3))))
           (client nil))
      (cl-letf (((symbol-function 'efrit-repl-continue)
                 (lambda (_s input &rest _) (push input sent) t)))
        (setq client (test-acp--run-client script (list "--host" (efrit-sync-host-socket-path) "--pair" code
                                                        "--label" "t3code@test" "--directory"
                                                        (car (car (efrit-sync-host-directories))))
                                           log state))
        (should (process-live-p client))
        ;; the shim paired as a device with the real verifier
        (should (test-acp--pump (lambda () (efrit-sync-auth-devices)) 20))
        (should (equal "t3code@test" (alist-get 'label (car (efrit-sync-auth-devices)))))
        ;; session/new opened an agent instance whose root is ours
        (should (test-acp--pump (lambda () (cl-some (lambda (b) (string-search "opened this agent" (with-current-buffer b (buffer-string))))
                                                     (efrit-agent-buffers)))
                                20))
        (let* ((buf (cl-find-if (lambda (b) (string-search "opened this agent" (with-current-buffer b (buffer-string))))
                                (efrit-agent-buffers)))
               (session (buffer-local-value 'efrit-agent--repl-session buf))
               (sid (efrit-repl-session-id session)))
          (should (equal root (file-name-as-directory (efrit-repl-session-project-root session))))
          ;; the prompt arrived as the user's line (the stub records it)
          (should (test-acp--pump (lambda () (equal sent '("fix the test"))) 20))
          (should (string-search "❯ fix the test" (with-current-buffer buf (buffer-string))))
          (should (string-search "t3code@test sends" (with-current-buffer buf (buffer-string))))
          ;; simulate the turn: text, a tool, a note, done
          (efrit-publish 'text-delta `((:session-id . ,sid) (:text . "Looking at ")))
          (efrit-publish 'text-delta `((:session-id . ,sid) (:text . "the test.")))
          (efrit-publish 'text-end `((:session-id . ,sid)))
          (efrit-publish 'tool-start `((:session-id . ,sid) (:tool . "read_file") (:tool-id . "t1")
                                       (:input . ,(let ((h (make-hash-table :test 'equal))) (puthash "path" "test_foo.py" h) h))))
          (efrit-publish 'tool-result `((:session-id . ,sid) (:tool . "read_file") (:tool-id . "t1")
                                        (:result . "def test_foo(): assert 1") (:success . t) (:elapsed . 0.1)))
          (efrit-publish 'note `((:session-id . ,sid) (:kind . sandbox) (:face . warning) (:text . "⛨ allowed read")))
          (should (test-acp--pump (lambda () (test-acp--updates log "tool_call_update")) 20))
          (efrit-publish 'turn-complete `((:session-id . ,sid) (:stop-reason . "end_turn")))
          ;; the client finished its script
          (should (test-acp--pump (lambda () (not (process-live-p client))) 30))
          (should (eq 0 (process-exit-status client)))
          ;; what the client saw
          (let* ((results (test-acp--results log))
                 (init (alist-get 'result (nth 0 results)))
                 (new (alist-get 'result (nth 1 results)))
                 (prompt (alist-get 'result (nth 2 results))))
            (should (eql 1 (alist-get 'protocolVersion init)))
            (should (eq nil (alist-get 'loadSession (alist-get 'agentCapabilities init))))
            (should (equal "efrit-acp" (alist-get 'name (alist-get 'agentInfo init))))
            (should (stringp (alist-get 'sessionId new)))
            (should (equal "end_turn" (alist-get 'stopReason prompt))))
          (let ((chunks (mapconcat (lambda (u) (alist-get 'text (alist-get 'content u)))
                                   (test-acp--updates log "agent_message_chunk") "")))
            (should (string-search "Looking at the test." chunks))
            (should (string-search "⛨ allowed read" chunks)))
          (let ((call (car (test-acp--updates log "tool_call")))
                (done (car (test-acp--updates log "tool_call_update"))))
            (should (equal "read" (alist-get 'kind call)))
            (should (equal "read_file: test_foo.py" (alist-get 'title call)))
            (should (equal "in_progress" (alist-get 'status call)))
            (should (equal (alist-get 'toolCallId call) (alist-get 'toolCallId done)))
            (should (equal "completed" (alist-get 'status done)))
            (should (string-search "def test_foo" (alist-get 'text (alist-get 'content (car (alist-get 'content done))))))))))))

(ert-deftest test-acp-shim-turns-a-prompt-into-a-permission-request-and-answers-it ()
  "A sandbox prompt on the host becomes session/request_permission with
efrit's option names as optionIds; the client's choice goes back as
prompt.answer and the prompt applies it, attributed to the shim's
label.  A question becomes session/elicitation; the form's answer goes
back as session.answer-question."
  (skip-unless (test-acp--ready-p))
  (test-acp--with-host
    (efrit-sync-host-mode 1)
    (let* ((code (efrit-sync-pairing-new '("session:read" "session:drive" "session:approve")))
           (sent nil)
           (script `(((call . "initialize") (params . ((protocolVersion . 2))))
                     ((call . "session/new") (params . ((cwd . "/tmp") (mcpServers . []))))
                     ((call . "session/prompt") (params . ((sessionId . "$SESSION") (prompt . [((type . "text") (text . "do it"))]))) (timeout . 40))
                     ;; the prompt comes after the turn-complete that ended the first prompt
                     ((wait-request . "session/request_permission") (timeout . 20))
                     ((answer . "session/request_permission") (result . ((outcome . ((outcome . "selected") (optionId . "session"))))))
                     ((wait-request . "session/elicitation") (timeout . 20))
                     ((answer . "session/elicitation") (result . ((action . "accept") (content . ((answer . "b"))))))
                     ((sleep . 0.5))))
           (client nil))
      (cl-letf (((symbol-function 'efrit-repl-continue)
                 (lambda (_s input &rest _) (push input sent) t)))
        (setq client (test-acp--run-client script (list "--host" (efrit-sync-host-socket-path) "--pair" code
                                                        "--label" "phone via t3")
                                           log state))
        (should (test-acp--pump (lambda () (equal sent '("do it"))) 20))
        (let* ((buf (cl-find-if (lambda (b) (buffer-local-value 'efrit-agent--repl-session b)) (efrit-agent-buffers)))
               (session (buffer-local-value 'efrit-agent--repl-session buf))
               (sid (efrit-repl-session-id session)))
          ;; end the first prompt so the client's script moves on
          (efrit-publish 'turn-complete `((:session-id . ,sid) (:stop-reason . "end_turn")))
          (should (test-acp--pump (lambda () (= 3 (length (test-acp--results log)))) 20))
          ;; a modal prompt on the host, the way the sandbox opens one
          (let ((efrit-prompt--owner nil) (efrit-prompt--open nil) (efrit-prompt--last-by nil)
                (efrit-prompt-policy-function nil) (efrit-prompt-session-policy-function nil)
                (applied nil) (outcome nil))
            (cl-letf (((symbol-function 'efrit-prompt--apply-later) (lambda (fn v _) (funcall fn v))))
              (setq outcome
                    (let ((efrit-current-session-id sid))
                      (efrit-with-prompt-turn "shell_exec's sandbox request" nil
                        (efrit-prompt-register-answerer (lambda (v) (setq applied v) v)
                                                        '((once . "once") (session . "for this Emacs session")
                                                          (no . "no") (deny-all . "no to all") (abort . "abort"))
                                                        'sandbox "rm -rf build")
                        ;; the shim asks the client; the client answers "session"
                        (should (test-acp--pump (lambda () applied) 20))
                        applied))))
            (should (eq outcome 'session))
            (should (equal "phone via t3" (efrit-prompt-answered-by))))
          (let* ((req (car (test-acp--requests-in log "session/request_permission")))
                 (params (alist-get 'params req))
                 (options (alist-get 'options params)))
            (should (equal "shell_exec's sandbox request" (alist-get 'title (alist-get 'toolCall params))))
            (should (equal "rm -rf build" (alist-get 'detail (alist-get 'rawInput (alist-get 'toolCall params)))))
            (should (equal '("once" "session" "no" "deny-all") (mapcar (lambda (o) (alist-get 'optionId o)) options)))
            (should (equal '("allow_once" "allow_always" "reject_once" "reject_always") (mapcar (lambda (o) (alist-get 'kind o)) options))))
          ;; a question from the model: an elicitation; the answer lands as the question's answer
          (with-current-buffer buf
            (efrit-publish 'question `((:session-id . ,sid) (:question . "Which one?") (:options . ("a" "b")))))
          (efrit-repl-session-set-status session 'waiting)
          (should (test-acp--pump (lambda () (eq (buffer-local-value 'efrit-agent--status buf) 'waiting))))
          (should (test-acp--pump (lambda () (equal (car sent) "b")) 20))
          (let* ((req (car (test-acp--requests-in log "session/elicitation")))
                 (params (alist-get 'params req))
                 (prop (alist-get 'answer (alist-get 'properties (alist-get 'requestedSchema params)))))
            (should (equal "Which one?" (alist-get 'message params)))
            (should (equal '("a" "b") (mapcar (lambda (o) (alist-get 'const o)) (alist-get 'oneOf prop)))))
          (should (test-acp--pump (lambda () (not (process-live-p client))) 30))
          (should (eq 0 (process-exit-status client))))))))

(ert-deftest test-acp-shim-refuses-without-pairing-and-reports-cancel ()
  "Without a pairing code and no record on the host, session/new fails with
a JSON-RPC error that says to pair; session/cancel while a turn runs
asks the host to cancel and the prompt returns cancelled."
  (skip-unless (test-acp--ready-p))
  (test-acp--with-host
    (efrit-sync-host-mode 1)
    ;; unpaired
    (let ((client (test-acp--run-client `(((call . "initialize") (params . ((protocolVersion . 2))))
                                          ((call . "session/new") (params . ((cwd . "/tmp") (mcpServers . [])))))
                                        (list "--host" (efrit-sync-host-socket-path)) log state)))
      (should (test-acp--pump (lambda () (not (process-live-p client))) 30))
      (let ((new (nth 1 (test-acp--results log))))
        (should (alist-get 'error new))
        (should (string-search "pair" (alist-get 'message (alist-get 'error new))))))
    (delete-file log) (with-temp-file log)
    ;; paired: cancel mid-turn
    (let* ((code (efrit-sync-pairing-new '("session:read" "session:drive")))
           (sent nil)
           (script `(((call . "initialize") (params . ((protocolVersion . 2))))
                     ((call . "session/new") (params . ((cwd . "/tmp") (mcpServers . []))))
                     ((call . "session/prompt") (params . ((sessionId . "$SESSION") (prompt . [((type . "text") (text . "long job"))]))) (timeout . 40))))
           (client nil))
      (cl-letf (((symbol-function 'efrit-repl-continue)
                 (lambda (_s input &rest _) (push input sent) t)))
        (setq client (test-acp--run-client script (list "--host" (efrit-sync-host-socket-path) "--pair" code) log state))
        (should (test-acp--pump (lambda () (equal sent '("long job"))) 20))
        (let* ((buf (cl-find-if (lambda (b) (buffer-local-value 'efrit-agent--repl-session b)) (efrit-agent-buffers)))
               (session (buffer-local-value 'efrit-agent--repl-session buf))
               (sid (efrit-repl-session-id session)))
          ;; the host's own cancel path ends the turn as interrupted
          (efrit-publish 'turn-complete `((:session-id . ,sid) (:stop-reason . "interrupted")))
          (should (test-acp--pump (lambda () (not (process-live-p client))) 30))
          (should (equal "cancelled" (alist-get 'stopReason (alist-get 'result (nth 2 (test-acp--results log)))))))))))

(ert-deftest test-acp-shim-pairs-over-tls-with-the-code-and-pins-the-certificate ()
  "The shim reaches the host's socat TLS listener with a TLS pairing
code (CODE@HOST:PORT#PREFIX): the certificate's fingerprint must start
with the code's prefix, it is pinned, the handshake and session.new
run over TLS; a second start with a changed pin refuses.  This is the
first end-to-end TLS client of the listener (Emacs's own TLS side
cannot run in this build)."
  (skip-unless (and (test-acp--ready-p) (executable-find "socat") (executable-find "openssl")))
  (require 'efrit-sync-tls)
  (test-acp--with-host
    (let ((efrit-sync-tls-bind "127.0.0.1")
          (efrit-sync-tls-port (+ 20000 (random 20000))))
      (efrit-sync-host-mode 1)
      (should (process-live-p efrit-sync-tls--listener))
      (let* ((code (efrit-sync-pair '("session:read" "session:drive" "session:approve")))
             (parsed (efrit-sync-tls-parse-pairing-code code))
             (sent nil)
             (script `(((call . "initialize") (params . ((protocolVersion . 2))))
                       ((call . "session/new") (params . ((cwd . "/tmp") (mcpServers . [])))))))
        (should parsed)
        (cl-letf (((symbol-function 'efrit-repl-continue) (lambda (_s input &rest _) (push input sent) t)))
          ;; the code carries the host and port: no --host needed
          (let ((client (test-acp--run-client script (list "--pair" code "--label" "t3 over tls") log state)))
            (should (test-acp--pump (lambda () (not (process-live-p client))) 40))
            (should (eq 0 (process-exit-status client)))
            (should (stringp (alist-get 'sessionId (alist-get 'result (nth 1 (test-acp--results log))))))
            (should (equal "t3 over tls" (alist-get 'label (car (efrit-sync-auth-devices)))))
            ;; pinned: the full fingerprint of the host's certificate
            (let* ((pins (with-temp-buffer
                           (insert-file-contents (expand-file-name "pins.json" state))
                           (json-parse-string (buffer-string) :object-type 'alist)))
                   (pin (cdr (car pins))))
              (should (equal pin (efrit-sync-tls-certificate-fingerprint)))
              (should (string-prefix-p (plist-get parsed :prefix) pin))
              ;; tamper with the pin: the next connection is refused before any frame
              (with-temp-file (expand-file-name "pins.json" state)
                (insert (json-serialize (list (cons (car (car pins)) (concat "00" (substring pin 2)))))))
              (delete-file log) (with-temp-file log)
              (let ((client2 (test-acp--run-client script (list "--host" (format "tls:127.0.0.1:%d" efrit-sync-tls-port)) log state)))
                (should (test-acp--pump (lambda () (not (process-live-p client2))) 40))
                (let ((new (nth 1 (test-acp--results log))))
                  (should (alist-get 'error new))
                  (should (string-search "changed" (alist-get 'message (alist-get 'error new)))))))))))))

(provide 'test-acp)
;;; test-acp.el ends here
