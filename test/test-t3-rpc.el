;;; test-t3-rpc.el --- efrit-t3-rpc against the fake T3 server -*- lexical-binding: t; -*-

;;; Commentary:

;; test/fixtures/t3-fake-server.py speaks the HTTP auth routes and the
;; RPC envelope on one port.  curl does the HTTP (efrit-http), the
;; WebSocket client the rest.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-t3-rpc)

(defvar test-t3--server nil)
(defvar test-t3--port nil)

(defun test-t3--script ()
  (expand-file-name "fixtures/t3-fake-server.py"
                    (file-name-directory (or load-file-name buffer-file-name (locate-library "test-t3-rpc")))))

(defun test-t3--start-server ()
  "Start the fake server once per Emacs; return its base URL."
  (unless (and test-t3--server (process-live-p test-t3--server))
    (let ((out ""))
      (setq test-t3--server
            (make-process :name "t3-fake-server" :noquery t
                          :command (list "python3" "-I" (test-t3--script))
                          :filter (lambda (_p s) (setq out (concat out s)))))
      (let ((deadline (time-add (current-time) 10)))
        (while (and (not (string-match "\\([0-9]+\\)\n" out)) (time-less-p (current-time) deadline))
          (accept-process-output nil 0.05)))
      (unless (string-match "\\([0-9]+\\)\n" out) (error "t3 fake server did not start: %s" out))
      (setq test-t3--port (string-to-number (match-string 1 out)))
      (set-process-filter test-t3--server nil)))
  (format "http://127.0.0.1:%d" test-t3--port))

(defun test-t3--pump (pred &optional seconds)
  (let ((deadline (time-add (current-time) (or seconds 8))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defmacro test-t3--isolated (&rest body)
  (declare (indent 0))
  `(let ((efrit-data-directory (make-temp-file "efrit-t3-" t)))
     (unwind-protect (progn ,@body)
       (delete-directory efrit-data-directory t))))

(ert-deftest test-t3-rpc-pairing-token-and-base-url-parse ()
  (should (equal "abc" (efrit-t3-pairing-token-of "http://h:3773/pair#token=abc")))
  (should (equal "a b" (efrit-t3-pairing-token-of "http://h:3773/?token=a%20b")))
  (should (equal "raw-code" (efrit-t3-pairing-token-of " raw-code ")))
  (should (equal "http://h:3773" (efrit-t3-base-url-of "http://h:3773/pair#token=abc")))
  (should (equal "https://box.example" (efrit-t3-base-url-of "https://box.example/x?token=1")))
  (should-not (efrit-t3-base-url-of "EFRIT-CODE"))
  (should (equal "ws://h:3773/ws?wsTicket=t%2B1&orchestrationProtocol=2"
                 (efrit-t3-socket-url "http://h:3773" "t+1")))
  (should (string-prefix-p "wss://box.example/ws?" (efrit-t3-socket-url "https://box.example" "t"))))

(ert-deftest test-t3-rpc-token-exchange-ticket-and-credential-file ()
  "A good pairing token becomes a Bearer token (saved 0600); a bad one is
refused; the ticket route needs the token."
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3--isolated
    (let ((base (test-t3--start-server)) (got nil))
      (efrit-t3-exchange-token base "GOODPAIR" (lambda (tok scope err) (setq got (list tok scope err))))
      (should (test-t3--pump (lambda () got)))
      (should (equal "T3TOKEN" (nth 0 got)))
      (should (string-search "orchestration:operate" (nth 1 got)))
      (should-not (nth 2 got))
      (efrit-t3-save-credential base (nth 0 got) (nth 1 got))
      (should (= #o600 (file-modes (efrit-t3--credential-file base))))
      (should (equal "T3TOKEN" (plist-get (efrit-t3-credential base) :token)))
      (setq got nil)
      (efrit-t3-exchange-token base "WRONG" (lambda (tok scope err) (setq got (list tok scope err))))
      (should (test-t3--pump (lambda () got)))
      (should-not (nth 0 got))
      (should (string-search "token exchange failed" (nth 2 got)))
      (setq got nil)
      (efrit-t3-websocket-ticket base "T3TOKEN" (lambda (ticket err) (setq got (list ticket err))))
      (should (test-t3--pump (lambda () got)))
      (should (equal "TICKET1" (nth 0 got)))
      (setq got nil)
      (efrit-t3-websocket-ticket base "nope" (lambda (ticket err) (setq got (list ticket err))))
      (should (test-t3--pump (lambda () got)))
      (should-not (nth 0 got))
      (should (nth 1 got))
      (efrit-t3-forget-credential base)
      (should-not (efrit-t3-credential base)))))

(ert-deftest test-t3-rpc-unary-stream-ack-and-interrupt ()
  "Over the socket: a unary call returns its value; a subscription streams
chunks that are acked; dispatchCommand round-trips; an unknown command
is an error with the server's message; Interrupt ends a subscription."
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3--isolated
    (let* ((base (test-t3--start-server))
           (opened nil) (closed nil) (rpc nil))
      (efrit-t3-save-credential base "T3TOKEN" "x")
      (efrit-t3-rpc-connect-with-credential
       base :on-open (lambda (r) (setq rpc r opened t))
       :on-close (lambda (_r code reason) (setq closed (list code reason))))
      (should (test-t3--pump (lambda () (or opened closed))))
      (should opened)
      (should (efrit-t3-rpc-open-p rpc))
      ;; unary
      (should (equal "Fix the flaky test"
                     (alist-get 'thread-a (efrit-t3-rpc-call-sync rpc "orchestration.getThreadTitles"
                                                                  '((threadIds . ["thread-a" "thread-b"]))))))
      ;; unknown method: the error text names it
      (should-error (efrit-t3-rpc-call-sync rpc "orchestration.nope" nil) :type 'efrit-t3-error)
      ;; a subscription: snapshot + synchronized, then a live chunk after a command
      (let ((items nil) (ended nil) (id nil))
        (setq id (efrit-t3-rpc-subscribe rpc "orchestration.subscribeShell" nil
                                         (lambda (v) (push v items))
                                         (lambda (_v e) (setq ended (or e "ok")))))
        (should (test-t3--pump (lambda () (= 2 (length items)))))
        (should (equal "snapshot" (alist-get 'kind (cadr items))))
        (should (equal "synchronized" (alist-get 'kind (car items))))
        (should (= 2 (length (alist-get 'threads (alist-get 'snapshot (cadr items))))))
        ;; a command the server answers, and which fans a thread.updated to us
        (let ((result (efrit-t3-rpc-call-sync rpc "orchestration.dispatchCommand"
                                              '((type . "runtime-request.respond") (commandId . "c-1")
                                                (threadId . "thread-a") (requestId . "req-1") (decision . "accept")))))
          (should (numberp (alist-get 'sequence result))))
        (should (test-t3--pump (lambda () (= 3 (length items)))))
        (should (equal "thread.updated" (alist-get 'kind (car items))))
        (should (equal "running" (alist-get 'status (alist-get 'thread (car items)))))
        ;; an unknown command type is a failure with the server's message
        (condition-case err
            (progn (efrit-t3-rpc-call-sync rpc "orchestration.dispatchCommand" '((type . "bogus") (commandId . "c-2")))
                   (should nil))
          (efrit-t3-error (should (string-search "unknown command bogus" (cadr err)))))
        ;; interrupt: the handler is forgotten, no end callback runs
        (efrit-t3-rpc-unsubscribe rpc id)
        (accept-process-output nil 0.3)
        (should-not ended)
        ;; the server saw our acks: one per Chunk frame (the snapshot and
        ;; synchronized came in one frame, the thread.updated in another)
        (let ((dump nil))
          (efrit-websocket-send-text (efrit-t3-rpc-websocket rpc) "__dump__")
          ;; the dump comes as a frame our dispatcher logs and ignores; read it raw instead
          (cl-letf (((symbol-function 'efrit-t3-rpc--on-frame)
                     (lambda (_r text) (setq dump (json-parse-string text :object-type 'alist :array-type 'list)))))
            (should (test-t3--pump (lambda () dump))))
          (should (>= (alist-get 'acks dump) 2))
          (should (= 2 (length (alist-get 'commands dump))))))
      (efrit-t3-rpc-close rpc)
      (should (test-t3--pump (lambda () closed)))
      (should-not (efrit-t3-rpc-open-p rpc)))))

(ert-deftest test-t3-rpc-connect-without-credential-fails-through-on-close ()
  (skip-unless (and (executable-find "python3") (executable-find "curl")))
  (test-t3--isolated
    (let ((base (test-t3--start-server)) (closed nil))
      (efrit-t3-rpc-connect-with-credential base :on-close (lambda (_r _c reason) (setq closed reason)))
      (should (test-t3--pump (lambda () closed) 2))
      (should (string-search "no credential" closed)))))

(ert-deftest test-t3-rpc-cause-text ()
  (should (equal "interrupted" (efrit-t3-rpc--cause-text '(((_tag . "Interrupt") (fiberId . :null))))))
  (should (equal "boom" (efrit-t3-rpc--cause-text '(((_tag . "Fail") (error . ((_tag . "X") (message . "boom"))))))))
  (should (equal "failed" (efrit-t3-rpc--cause-text nil))))

(provide 'test-t3-rpc)
;;; test-t3-rpc.el ends here
