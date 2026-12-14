;;; test-adversarial-G.el --- fixes from the adversarial review, batches I and J -*- lexical-binding: t; -*-

;;; Commentary:

;; One test per behaviour change in efrit-sync (host, auth, wire, tls,
;; peer, share), efrit-crdt, efrit-websocket, efrit-t3 and
;; efrit-remote-queue.  The socket tests run the host and its peers in
;; this Emacs over a local socket, with the harness of test-sync-share
;; repeated (requiring that file would run its tests here too).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'efrit-agent)
(require 'efrit-agent-input)
(require 'efrit-repl-session)
(require 'efrit-sync-host)
(require 'efrit-sync-peer)
(require 'efrit-sync-share)
(require 'efrit-sync-tls)
(require 'efrit-crdt)
(require 'efrit-websocket)
(require 'efrit-t3)
(require 'efrit-remote-queue)

;;;; Harness

(defun test-g--pump (pred &optional seconds)
  "Run the event loop until PRED is non-nil or SECONDS (default 5) pass."
  (let ((deadline (time-add (current-time) (or seconds 5))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defmacro test-g--with-host-and-peer (&rest body)
  "BODY with a hosting Emacs state in a temp data directory and a stubbed signer."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-g-" t))
          (efrit-sync-auth--devices nil) (efrit-sync-auth--devices-loaded nil)
          ;; the known-hosts cache exists since the fix for the relayed
          ;; challenge; bound only where it exists, so this file still
          ;; shows the behaviour failures against the code before it
          ,@(and (boundp 'efrit-sync-auth--hosts)
                 '((efrit-sync-auth--hosts nil) (efrit-sync-auth--hosts-loaded nil)))
          (efrit-sync-auth--pairings nil)
          (efrit-sync-host--peers nil) (efrit-sync-peer--links nil)
          (efrit-sync-host--logs (make-hash-table :test 'equal))
          (efrit-sync-host--streams (make-hash-table :test 'equal))
          (efrit-sync-message-flush-seconds 0.05)
          (efrit-agent-auto-show nil)
          (efrit-agent-question-menu nil)
          (test-g--key "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB test")
          (efrit-sync-auth-sign-function
           (lambda (message) (concat "SIG:" test-g--key ":" (secure-hash 'sha256 message))))
          (efrit-sync-auth-verify-function
           (lambda (message signature _identity _key)
             (string-suffix-p (secure-hash 'sha256 message) signature))))
     (unwind-protect
         (progn
           (efrit-sync-auth-directory)
           (with-temp-file (efrit-sync-auth-key-file) (insert "fake"))
           (with-temp-file (concat (efrit-sync-auth-key-file) ".pub") (insert test-g--key "\n"))
           ,@body)
       (when efrit-sync-host-mode (efrit-sync-host-mode -1))
       (dolist (l (copy-sequence efrit-sync-peer--links)) (efrit-sync-peer-close l "test"))
       (delete-directory efrit-data-directory t))))

(defun test-g--fake-key (n)
  (format "ssh-ed25519 %s device%d"
          (base64-encode-string (concat "\0\0\0\vssh-ed25519\0\0\0 " (make-string 32 (+ ?a n))) t) n))

(defun test-g--connect-as (n scopes)
  (let ((key (test-g--fake-key n)))
    (cl-letf (((symbol-function 'efrit-sync-auth-ensure-key) (lambda () key)))
      (efrit-sync-connect "local" (efrit-sync-pairing-new scopes)))))

(defun test-g--connect (n scopes)
  (let ((link (test-g--connect-as n scopes)))
    (should (test-g--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
    link))

(defun test-g--text (buf)
  (with-current-buffer buf (buffer-substring-no-properties (point-min) (point-max))))

(defun test-g--pump-equal (bufs &optional seconds)
  (test-g--pump (lambda ()
                  (let ((texts (mapcar #'test-g--text bufs)))
                    (cl-every (lambda (s) (equal s (car texts))) texts)))
                seconds))

(defun test-g--open (link name)
  (let ((buf (save-window-excursion (efrit-sync-open-buffer link name))))
    (should (test-g--pump (lambda () (with-current-buffer buf (efrit-crdt-attached-p)))))
    buf))

(defun test-g--peer-of-device (n)
  "The host-side peer object of fake device N."
  (cl-find-if (lambda (p) (equal (alist-get 'id (efrit-sync-peer-record p))
                                 (efrit-sync-auth-fingerprint (test-g--fake-key n))))
              (efrit-sync-host-peers)))

(defmacro test-g--with-share (vars text &rest body)
  "BODY with VARS = (HOST-BUF LINK-A REPLICA-A LINK-B REPLICA-B), the host sharing TEXT.
A has buffer:read and buffer:write, B has buffer:read only."
  (declare (indent 2))
  (cl-destructuring-bind (host a-link a b-link b) vars
    `(test-g--with-host-and-peer
       (efrit-sync-host-mode 1)
       (let* ((,host (generate-new-buffer "shared.txt"))
              (efrit-sync-share--shares (make-hash-table :test 'equal))
              (efrit-sync-share--replicas (make-hash-table :test 'equal))
              (efrit-sync-share-digest-seconds 0.2)
              (efrit-sync-share-cursor-seconds 0.05))
         (with-current-buffer ,host (text-mode) (insert ,text))
         (efrit-share-buffer ,host)
         (let* ((shared-name (buffer-local-value 'efrit-sync-share--name ,host))
                (,a-link (test-g--connect 1 '("buffer:read" "buffer:write")))
                (,b-link (test-g--connect 2 '("buffer:read")))
                (,a (test-g--open ,a-link shared-name))
                (,b (test-g--open ,b-link shared-name)))
           (ignore shared-name)
           (unwind-protect
               (progn ,@body)
             (dolist (buf (list ,a ,b)) (when (buffer-live-p buf) (kill-buffer buf)))
             (when (buffer-live-p ,host)
               (when (efrit-sync-share--share-of-buffer ,host) (efrit-unshare-buffer ,host))
               (kill-buffer ,host))))))))

(defun test-g--fake-peer (scopes)
  "A host-side peer object with no process and a record holding SCOPES."
  (efrit-sync-peer--make :process nil
                         :record (list (cons 'id "SHA256:fake") (cons 'key "ssh-ed25519 AAAA")
                                       (cons 'label "fake device") (cons 'identity (user-login-name))
                                       (cons 'scopes (vconcat scopes)) (cons 'revoked :false))))

(defmacro test-g--with-host-session (vars &rest body)
  "BODY with VARS = (HOST-BUF SESSION SENT): an agent buffer with a REPL session,
and `efrit-sync-host--send' recording every frame in SENT (newest first)."
  (declare (indent 1))
  (cl-destructuring-bind (host-buf session sent) vars
    `(test-g--with-host-and-peer
       (let* ((,host-buf (generate-new-buffer "*efrit[gproj]*"))
              (,session nil) (,sent nil))
         (with-current-buffer ,host-buf
           (efrit-agent-mode)
           (efrit-agent--init-regions) (efrit-agent--setup-regions)
           (setq ,session (efrit-agent-repl-session ,host-buf)))
         (unwind-protect
             (cl-letf (((symbol-function 'efrit-sync-host--send)
                        (lambda (_peer frame) (push frame ,sent))))
               ,@body)
           (kill-buffer ,host-buf))))))

;;;; I1, I15, I21: remote queue ids, response path, modes

(ert-deftest test-remote-queue-id-cannot-name-a-file-outside-responses ()
  "An id with path parts fails validation; `--write-response-file' refuses
it and returns nil; a good id writes `responses/resp_ID.json' (0600, in
0700 directories) and returns that path, which `efrit-remote-queue-process'
hands back."
  (let* ((base (make-temp-file "efrit-g-queue-" t))
         (efrit-remote-queue-directory base)
         (efrit-remote-queue-debug nil))
    (unwind-protect
        (progn
          (efrit-remote-queue--ensure-directories)
          (should (= #o700 (file-modes (efrit-remote-queue--get-directory "responses"))))
          (let ((request (make-hash-table :test 'equal)))
            (puthash "id" "/../../escaped" request)
            (puthash "version" efrit-remote-queue-schema-version request)
            (puthash "type" "status" request)
            (puthash "content" "x" request)
            (should-not (car (efrit-remote-queue--validate-request request)))
            (should (string-search "id" (cdr (efrit-remote-queue--validate-request request)))))
          (should-not (efrit-remote-queue--write-response-file "/../../escaped" '((a . 1))))
          (should-not (file-exists-p (expand-file-name "escaped.json" base)))
          (should-not (directory-files base nil "escaped"))
          (let ((path (efrit-remote-queue--write-response-file "ok-id.1" '((a . 1)))))
            (should (stringp path))
            (should (file-in-directory-p path (efrit-remote-queue--get-directory "responses")))
            (should (= #o600 (file-modes path))))
          ;; the public entry point returns the file that was written
          (let ((request-file (expand-file-name "req.json" base)))
            (with-temp-file request-file
              (insert (json-encode `((id . "proc-1") (version . ,efrit-remote-queue-schema-version)
                                     (type . "bogus") (content . "x")))))
            (let ((returned (efrit-remote-queue-process request-file)))
              (should (stringp returned))
              (should (file-exists-p returned))
              (should (string-suffix-p "responses/resp_proc-1.json" returned)))))
      (delete-directory base t))))

;;;; I4: a queue request never borrows a live turn's session

(defvar efrit-repl-loop--tool-session)

(ert-deftest test-remote-queue-request-runs-without-the-repl-loop-tool-session ()
  "`efrit-repl-loop--tool-session' bound (a turn's tool wait) around a queue
request: the handler sees it nil, so the request is not checked
against that session's grants."
  (let ((seen 'unset) (efrit-remote-queue--stats (efrit-remote-queue--fresh-stats)))
    (cl-letf (((symbol-function 'efrit-remote-queue--execute-status)
               (lambda (_content) (setq seen efrit-repl-loop--tool-session) "{}")))
      (let ((request (make-hash-table :test 'equal)))
        (puthash "id" "q1" request)
        (puthash "type" "status" request)
        (puthash "content" "x" request)
        (let ((efrit-repl-loop--tool-session 'some-live-session))
          (efrit-remote-queue--process-request request "/nonexistent/q1.json"))
        (should (null seen))))))

;;;; I17: the stats alist is built, not quoted

(ert-deftest test-remote-queue-stats-are-not-a-shared-literal ()
  (let ((a (efrit-remote-queue--fresh-stats)) (b (efrit-remote-queue--fresh-stats)))
    (should-not (eq a b))
    (cl-incf (alist-get 'requests-processed a))
    (should (= 0 (alist-get 'requests-processed b)))))

;;;; I2: the device refuses a challenge for another host

(defun test-g--roundtrip (frame)
  (car (let ((inbox (generate-new-buffer " *g*")))
         (unwind-protect (efrit-sync-wire-feed inbox (efrit-sync-wire-encode frame))
           (kill-buffer inbox)))))

(ert-deftest test-sync-auth-challenge-for-another-host-is-refused ()
  "A handshake that expects host A gets a challenge naming host B: bye
expected-host, nothing signed.  A welcome naming another host than the
challenge did fails too."
  (test-g--with-host-and-peer
    (let ((signed nil))
      (cl-letf (((symbol-function 'efrit-sync-auth-sign-function) (lambda (_m) (setq signed t) "sig")))
        (let ((efrit-sync-auth-sign-function (lambda (_m) (setq signed t) "sig"))
              (hs (efrit-sync-auth-client-handshake)))
          (setf (efrit-sync-client-handshake-expected-host-id hs) "SHA256:alice")
          (efrit-sync-auth-client-hello hs)
          (let ((reply (efrit-sync-auth-client-step
                        hs (test-g--roundtrip (efrit-sync-wire-frame "challenge" "nonce" (base64-encode-string "0123456789abcdef0123456789abcdef" t)
                                                                     "host" "SHA256:bob" "protocol" 1)))))
            (should (eq 'failed (cdr reply)))
            (should (equal "expected-host" (efrit-sync-wire-get (car reply) "reason")))
            (should-not signed)))))
    ;; no expectation: the challenge's host is taken, and the welcome must repeat it
    (let ((hs (efrit-sync-auth-client-handshake)))
      (efrit-sync-auth-client-hello hs)
      (should (eq 'continue (cdr (efrit-sync-auth-client-step
                                  hs (test-g--roundtrip (efrit-sync-wire-frame "challenge" "nonce" (base64-encode-string "0123456789abcdef0123456789abcdef" t)
                                                                               "host" "SHA256:bob" "protocol" 1))))))
      (let ((reply (efrit-sync-auth-client-step
                    hs (test-g--roundtrip (efrit-sync-wire-frame "welcome" "device" "d" "identity" "u" "scopes" ["session:read"]
                                                                 "host" "SHA256:alice")))))
        (should (eq 'failed (cdr reply)))
        (should (equal "expected-host" (efrit-sync-wire-get (car reply) "reason")))))))

(ert-deftest test-sync-peer-refuses-a-host-whose-id-changed ()
  "The first welcome records the host behind the link name; a later
connection whose challenge names another host is closed for good, and
`efrit-sync-auth-forget-host' lets the new host in."
  (test-g--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((code (efrit-sync-pairing-new '("session:read")))
           (link (efrit-sync-connect "local" code)))
      (should (test-g--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
      (should (equal (efrit-sync-host-id) (efrit-sync-auth-known-host "local")))
      (efrit-sync-peer-close link "test"))
    (cl-letf (((symbol-function 'efrit-sync-host-id) (lambda () "SHA256:impostor")))
      (let ((link (efrit-sync-connect "local")))
        (should (test-g--pump (lambda () (eq (efrit-sync-link-state link) 'closed))))
        (should-not (memq link efrit-sync-peer--links))
        (should (test-g--pump (lambda () (null (efrit-sync-host-peers))))))
      ;; the user says the host's key changed on purpose
      (efrit-sync-auth-forget-host "local")
      (let ((link (efrit-sync-connect "local")))
        (should (test-g--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
        (should (equal "SHA256:impostor" (efrit-sync-auth-known-host "local")))))))

;;;; I10: the hello key is one ed25519 line; the record keeps two tokens

(ert-deftest test-sync-auth-hello-key-must-be-one-ed25519-line ()
  (test-g--with-host-and-peer
    (let* ((blob (nth 1 (split-string test-g--key)))
           (two-lines (format "ssh-ed25519 %s c\n%s ssh-ed25519 %s" blob (user-login-name) blob))
           (hello (lambda (key)
                    (efrit-sync-wire-frame "hello" "protocol" 1 "device" (efrit-sync-auth-fingerprint key)
                                           "key" key "nonce" (base64-encode-string (make-string 32 ?x) t)))))
      (should (eq 'failed (cdr (efrit-sync-auth-host-step (efrit-sync-auth-host-handshake "SHA256:h")
                                                          (test-g--roundtrip (funcall hello two-lines))))))
      (should (eq 'failed (cdr (efrit-sync-auth-host-step (efrit-sync-auth-host-handshake "SHA256:h")
                                                          (test-g--roundtrip (funcall hello (format "ssh-ed25519 %s %s" blob (make-string 600 ?c))))))))
      (should (eq 'failed (cdr (efrit-sync-auth-host-step (efrit-sync-auth-host-handshake "SHA256:h")
                                                          (test-g--roundtrip (funcall hello (format "ssh-rsa %s c" blob)))))))
      (should (eq 'continue (cdr (efrit-sync-auth-host-step (efrit-sync-auth-host-handshake "SHA256:h")
                                                            (test-g--roundtrip (funcall hello test-g--key))))))
      (let ((record (efrit-sync-auth-add-device test-g--key "lbl" '("session:read"))))
        (should (equal (format "ssh-ed25519 %s" blob) (alist-get 'key record)))
        (should (equal (efrit-sync-auth-fingerprint test-g--key) (alist-get 'id record)))))))

;;;; I3: session.send to a waiting session needs session:approve

(ert-deftest test-sync-host-send-to-a-waiting-session-needs-approve ()
  (test-g--with-host-session (host-buf session sent)
    (let ((answered nil)
          (frame (efrit-sync-wire-frame "session.send" "session" (efrit-repl-session-id session) "text" "yes" "ref" "r1")))
      (cl-letf (((symbol-function 'efrit-agent--answer-question) (lambda (text) (push text answered) t)))
        (with-current-buffer host-buf (setq efrit-agent--status 'waiting))
        (efrit-sync-host--cmd-send (test-g--fake-peer '("session:read" "session:drive")) frame)
        (should (equal "denied" (efrit-sync-wire-type (car sent))))
        (should (equal "session:approve" (efrit-sync-wire-get (car sent) "scope")))
        (should-not answered)
        (efrit-sync-host--cmd-send (test-g--fake-peer '("session:read" "session:drive" "session:approve")) frame)
        (should (equal "ok" (efrit-sync-wire-type (car sent))))
        (should (equal "answered" (efrit-sync-wire-get (car sent) "did")))
        (should (equal '("yes") answered))))))

;;;; I6: an empty model list allows nothing

(ert-deftest test-sync-host-empty-model-list-denies-every-model ()
  (test-g--with-host-session (host-buf session sent)
    (require 'efrit-models)
    (let ((set nil))
      (cl-letf (((symbol-function 'efrit-models-candidates) (lambda (&optional _) nil))
                ((symbol-function 'efrit-session-set-model) (lambda (m &optional _) (setq set m))))
        (efrit-sync-host--cmd-set (test-g--fake-peer '("session:read" "session:drive"))
                                  (efrit-sync-wire-frame "session.set" "session" (efrit-repl-session-id session)
                                                         "key" "model" "value" "made-up" "ref" "r1"))
        (should (equal "denied" (efrit-sync-wire-type (car sent))))
        (should (equal "unknown-model" (efrit-sync-wire-get (car sent) "reason")))
        (should-not set)))))

;;;; I5: pre-handshake frames are small and intern nothing

(defun test-g--raw-frame (json)
  "JSON text as wire bytes: the length prefix and the UTF-8; no Lisp symbol is read."
  (let* ((bytes (encode-coding-string json 'utf-8)) (n (length bytes)))
    (concat (unibyte-string (logand (ash n -24) 255) (logand (ash n -16) 255)
                            (logand (ash n -8) 255) (logand n 255))
            bytes)))

(ert-deftest test-sync-wire-handshake-frames-are-capped-and-not-interned ()
  (let ((inbox (generate-new-buffer " *g-inbox*")))
    (unwind-protect
        (progn
          (let* ((frames (efrit-sync-wire-feed
                          inbox (test-g--raw-frame "{\"t\":\"hello\",\"protocol\":1,\"zzz-g-never-a-key-2\":1}") t))
                 (frame (car frames)))
            (should (hash-table-p frame))
            (should (equal "hello" (efrit-sync-wire-type frame)))
            (should (eql 1 (efrit-sync-wire-get frame "protocol")))
            ;; the key is a string in this file and in the frame: never a symbol
            (should-not (intern-soft "zzz-g-never-a-key-2"))
            ;; without the flag (an authenticated peer) the parser interns
            (efrit-sync-wire-feed inbox (test-g--raw-frame "{\"t\":\"hello\",\"zzz-g-never-a-key-3\":1}"))
            (should (intern-soft "zzz-g-never-a-key-3"))
            ;; back to the alist shape once the peer is in
            (let ((alist (efrit-sync-wire-as-alist frame)))
              (should (equal "hello" (alist-get 't alist)))
              (should (eql 1 (alist-get 'protocol alist)))))
          (let ((big (efrit-sync-wire-encode (list (cons 't "hello") (cons 'pad (make-string (* 2 efrit-sync-max-handshake-frame-bytes) ?a))))))
            (should-error (efrit-sync-wire-feed inbox big t) :type 'efrit-sync-protocol-error)
            (with-current-buffer inbox (erase-buffer))
            (should (= 1 (length (efrit-sync-wire-feed inbox big))))))
      (kill-buffer inbox))))

;;;; I11: a frame that cannot be encoded is skipped, not a dropped peer

(ert-deftest test-sync-wire-raw-bytes-in-event-strings-serialize ()
  (should (stringp (json-serialize (list (cons 'a (efrit-sync--json-value "x\377y"))))))
  (should (stringp (json-serialize (list (cons 'a (efrit-sync--json-value (unibyte-string 255 65))))))))

(ert-deftest test-sync-host-unencodable-frame-does-not-drop-the-peer ()
  (let* ((proc (make-process :name "g-sleep" :command '("sleep" "30") :noquery t))
         (peer (efrit-sync-peer--make :process proc :inbox (generate-new-buffer " *g-peer*" t)))
         (efrit-sync-host--peers (list peer))
         (dropped 0))
    (unwind-protect
        (let ((efrit-sync-host-peer-dropped-functions (list (lambda (_p) (cl-incf dropped)))))
          (efrit-sync-host--send peer (list (cons 't "event") (cons 'bad (current-buffer))))
          (should (memq peer efrit-sync-host--peers))
          (should (process-live-p proc))
          (should (= 0 dropped)))
      (when (process-live-p proc) (delete-process proc))
      (when (buffer-live-p (efrit-sync-peer-inbox peer)) (kill-buffer (efrit-sync-peer-inbox peer))))))

;;;; I12: dropping a peer twice is one drop

(ert-deftest test-sync-host-drop-is-idempotent ()
  (let* ((peer (efrit-sync-peer--make :process nil :inbox (generate-new-buffer " *g-peer*" t)))
         (efrit-sync-host--peers (list peer))
         (hooked 0) (left 0))
    (let ((efrit-sync-host-peer-dropped-functions (list (lambda (_p) (cl-incf hooked))))
          (efrit-events--subscribers nil))
      (efrit-subscribe 'sync-peer-left (lambda (_e) (cl-incf left)))
      (efrit-sync-host--drop peer "first")
      (efrit-sync-host--drop peer "second")
      (should (= 1 hooked))
      (should (= 1 left))
      (should-not efrit-sync-host--peers))))

;;;; I13: a forgotten session leaves the log and the stream tables

(ert-deftest test-sync-host-forgets-a-sessions-log-and-stream ()
  (let ((efrit-sync-host--logs (make-hash-table :test 'equal))
        (efrit-sync-host--streams (make-hash-table :test 'equal))
        (efrit-sync-host--server nil))
    (efrit-sync-host--log "s1" '((t . "event")))
    (puthash "s1" (list "txt" (run-with-timer 100 nil #'ignore) "m-1") efrit-sync-host--streams)
    (efrit-sync-host--on-session-forgotten "s1")
    (should-not (gethash "s1" efrit-sync-host--logs))
    (should-not (gethash "s1" efrit-sync-host--streams))
    (efrit-sync-host--log "s2" '((t . "event")))
    (efrit-sync-host--forget-all-sessions)
    (should (= 0 (hash-table-count efrit-sync-host--logs)))))

;;;; I20: enabling the mode twice keeps the listener; a live socket is not stolen

(ert-deftest test-sync-host-mode-enabled-twice-keeps-the-listener ()
  (test-g--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let ((server efrit-sync-host--server) (path (efrit-sync-host-socket-path)))
      (should (process-live-p server))
      (should (efrit-sync-host--socket-answers-p path))
      (efrit-sync-host-mode 1)
      (should (eq server efrit-sync-host--server))
      (should (process-live-p server))
      (efrit-sync-host-mode -1)
      (should-not (efrit-sync-host--socket-answers-p path)))))

;;;; I19: the socat output buffer goes with the listener

(ert-deftest test-sync-tls-stop-listener-kills-its-buffer ()
  (let* ((buffer (generate-new-buffer " *g tls*" t))
         (efrit-sync-tls--listener (make-process :name "g-socat" :command '("sleep" "30") :noquery t :buffer buffer)))
    (efrit-sync-tls-stop-listener)
    (should-not (buffer-live-p buffer))
    (should-not efrit-sync-tls--listener)))

;;;; I7, I14, I18: websocket fragments, log URL, masks

(ert-deftest test-websocket-oversized-message-is-dropped-and-closing-delivers-nothing ()
  (let* ((got nil)
         (efrit-websocket-max-message-bytes 10)
         (ws (efrit-websocket--make :url "ws://example.invalid/ws?wsTicket=secret" :state 'open
                                    :on-message (lambda (_w m _k) (push m got)))))
    (efrit-websocket--on-frame ws nil 1 "12345678")
    (should (= 8 (cadr (efrit-websocket-fragment ws))))
    (efrit-websocket--on-frame ws t 0 "90123")
    (should-not got)
    (should-not (efrit-websocket-fragment ws))
    (should (memq (efrit-websocket-state ws) '(closing closed)))
    ;; nothing after the close started
    (efrit-websocket--on-frame ws t 1 "late")
    (should-not got)))

(ert-deftest test-websocket-log-url-has-no-query ()
  (let ((ws (efrit-websocket--make :url "wss://example.invalid/ws?wsTicket=secret&x=1")))
    (should (equal "wss://example.invalid/ws" (efrit-websocket--display-url ws)))))

(ert-deftest test-websocket-mask-needs-no-process-and-key-bytes-are-checked ()
  (let ((mask (efrit-websocket--mask)))
    (should (= 4 (length mask)))
    (should-not (multibyte-string-p mask)))
  (cl-letf (((symbol-function 'call-process) (lambda (&rest _) 1)))
    (should-error (efrit-websocket--random-bytes 16) :type 'efrit-websocket-error)))

;;;; J2, J9: ids and run lengths from the wire are checked

(ert-deftest test-crdt-rejects-malformed-ids-and-runaway-delete-lengths ()
  (with-temp-buffer
    (insert "abc")
    (efrit-crdt-attach 0)
    (should-error (efrit-crdt-apply '(("op" . "insert") ("id" . [70000 "x" 0]) ("text" . "q") ("hint" . 1)))
                  :type 'efrit-crdt-desync)
    (should-error (efrit-crdt-apply '(("op" . "insert") ("id" . [5]) ("text" . "q") ("hint" . 1)))
                  :type 'efrit-crdt-desync)
    (should-error (efrit-crdt-apply '(("op" . "insert") ("id" . [1 1.5 0]) ("text" . "q") ("hint" . 1)))
                  :type 'efrit-crdt-desync)
    (let ((start (float-time)))
      (should-error (efrit-crdt-apply '(("op" . "delete") ("ids" . [[[1 1 0] 1000000000]]) ("hint" . 1)))
                    :type 'efrit-crdt-desync)
      (should (< (- (float-time) start) 1.0)))
    (should-error (efrit-crdt-apply '(("op" . "delete") ("ids" . [[[1 1 0] 0]]) ("hint" . 1)))
                  :type 'efrit-crdt-desync)
    (should (equal "abc" (buffer-substring-no-properties (point-min) (point-max))))))

(ert-deftest test-sync-share-host-rejects-an-insert-with-another-sites-id ()
  (test-g--with-host-and-peer
    (let* ((efrit-sync-share--shares (make-hash-table :test 'equal))
           (buf (generate-new-buffer "g-share"))
           (share (efrit-sync-share--make :name "g" :buffer buf))
           (victim (test-g--fake-peer '("buffer:read" "buffer:write")))
           (forger (test-g--fake-peer '("buffer:read" "buffer:write")))
           (sent nil))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (insert "abc\n")
              (setq efrit-sync-share--name "g" efrit-sync-share--role 'host efrit-sync-share--site 0)
              (efrit-crdt-attach 0))
            (puthash "g" share efrit-sync-share--shares)
            (puthash victim 1 (efrit-sync-share-sites share))
            (puthash forger 2 (efrit-sync-share-sites share))
            (cl-letf (((symbol-function 'efrit-sync-host--send) (lambda (peer frame) (push (cons peer frame) sent))))
              ;; site word 1 from the peer that is site 2
              (efrit-sync-share--cmd-op forger (efrit-sync-wire-frame "buffer.op" "buffer" "g" "op" "insert"
                                                                      "id" [30000 1 0] "text" "X" "hint" 1))
              (should (cl-some (lambda (c) (and (eq (car c) forger) (equal "buf.reject" (efrit-sync-wire-type (cdr c))))) sent))
              (should (equal "abc\n" (test-g--text buf)))
              ;; its own site word applies
              (setq sent nil)
              (efrit-sync-share--cmd-op forger (efrit-sync-wire-frame "buffer.op" "buffer" "g" "op" "insert"
                                                                      "id" [30000 2 0] "text" "X" "hint" 1))
              (should-not (cl-some (lambda (c) (equal "buf.reject" (efrit-sync-wire-type (cdr c)))) sent))
              ;; where it lands is the id order's business; that it landed is the point
              (should (string-search "X" (test-g--text buf)))))
        (with-current-buffer buf (efrit-sync-share--cancel-timer 'efrit-sync-share--digest-timer))
        (kill-buffer buf)))))

;;;; J3: a narrowed buffer is still one buffer

(ert-deftest test-crdt-narrowing-does-not-change-ids-dump-or-digest ()
  (with-temp-buffer
    (insert "abcdef")
    (efrit-crdt-attach 0)
    (let ((id-3 (efrit-crdt-id-at 3)) (dump (efrit-crdt-dump)) (digest (efrit-crdt-digest)) (ops nil))
      (setq efrit-crdt-op-function (lambda (op) (push op ops)))
      (narrow-to-region 3 5)
      (should (equal id-3 (efrit-crdt-id-at 3)))
      (should (equal dump (efrit-crdt-dump)))
      (should (equal digest (efrit-crdt-digest)))
      (should (equal (cons 3 t) (efrit-crdt-position-of id-3)))
      ;; a delete at the narrowed start names the right id
      (goto-char 3) (delete-char 1)
      (should (= 1 (length ops)))
      (should (equal id-3 (vconcat (aref (aref (cdr (assoc "ids" (car ops))) 0) 0))))
      (widen)
      (should (equal "abdef" (buffer-substring-no-properties (point-min) (point-max)))))))

;;;; J4: a major-mode change keeps the replica alive

(ert-deftest test-crdt-survives-a-major-mode-change ()
  (with-temp-buffer
    (insert "abc")
    (efrit-crdt-attach 0)
    (let ((ops nil))
      (setq efrit-crdt-op-function (lambda (op) (push op ops)))
      (text-mode)
      (should (= 0 efrit-crdt-site))
      (should (memq #'efrit-crdt--after-change after-change-functions))
      (goto-char (point-max)) (insert "d")
      (should (= 1 (length ops)))
      (should (equal "insert" (cdr (assoc "op" (car ops))))))))

;;;; J1: the replica's mode never sees peer text; org-mode is out

(defvar test-g--spy-saw nil)
(define-derived-mode test-g-spy-mode text-mode "spy"
  "Records the buffer text at mode entry."
  (setq test-g--spy-saw (buffer-string)))

(ert-deftest test-sync-share-mode-runs-on-an-empty-replica-at-every-snapshot ()
  (should-not (memq 'org-mode efrit-sync-share-modes))
  (with-temp-buffer
    (efrit-sync-share--set-mode "org-mode")
    (should (eq major-mode 'fundamental-mode)))
  (let ((efrit-sync-share-modes (cons 'test-g-spy-mode efrit-sync-share-modes)))
    (test-g--with-share (host a-link a b-link b) "peer text\n"
      (with-current-buffer host (test-g-spy-mode))
      (let ((share (efrit-sync-share--share-of-buffer host)))
        (setq test-g--spy-saw 'untouched)
        ;; a second snapshot into the replica that already holds the text
        (efrit-sync-share--resync-all share "test")
        (let ((dump (with-current-buffer host (efrit-crdt-dump))))
          (should (test-g--pump (lambda () (with-current-buffer a (equal dump (efrit-crdt-dump)))))))
        (should (eq 'test-g-spy-mode (buffer-local-value 'major-mode a)))
        (should (equal "" test-g--spy-saw))))))

;;;; J5: the owner's buffer is plain again when the host ends the relay

(ert-deftest test-sync-share-owner-buffer-is-plain-again-when-the-host-ends-the-relay ()
  (test-g--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((efrit-sync-share--shares (make-hash-table :test 'equal))
           (efrit-sync-share--replicas (make-hash-table :test 'equal))
           (a-link (test-g--connect 1 '("buffer:read" "buffer:write")))
           (mine (generate-new-buffer "notes.txt")))
      (unwind-protect
          (progn
            (with-current-buffer mine (insert "from the peer\n"))
            (efrit-sync-share-to-host a-link mine)
            (should (test-g--pump (lambda () (buffer-local-value 'efrit-sync-share--name mine))))
            (let* ((name (buffer-local-value 'efrit-sync-share--name mine))
                   (share (gethash name efrit-sync-share--shares)))
              ;; the host's user ends it (C-c C-u in the relay buffer)
              (efrit-sync-share--end share "unshared")
              (should (test-g--pump (lambda () (not (buffer-local-value 'efrit-sync-share--name mine)))))
              (with-current-buffer mine
                (should-not buffer-read-only)
                (should-not (efrit-crdt-attached-p))
                (should-not efrit-sync-share--owned)
                (should (equal "from the peer\n" (buffer-string)))
                (insert "local again"))
              (should-not (efrit-sync-share--replica a-link name))))
        (when (buffer-live-p mine) (kill-buffer mine))))))

;;;; J6: a new site from the host drops the kept edits

(ert-deftest test-sync-share-kept-edits-are-dropped-when-the-host-gives-a-new-site ()
  (test-g--with-share (host a-link a b-link b) "text\n"
    (let ((efrit-sync-reconnect-seconds 0.3)
          (efrit-sync-share-batch-idle-seconds 0.05)
          (share (efrit-sync-share--share-of-buffer host)))
      (should (= 1 (buffer-local-value 'efrit-sync-share--site a)))
      (efrit-sync-host--drop (test-g--peer-of-device 1) "test fault")
      (should (test-g--pump (lambda () (eq (efrit-sync-link-state a-link) 'reconnecting))))
      ;; the host "restarted": it does not remember A's site
      (setf (efrit-sync-share-former-sites share) nil)
      (with-current-buffer a
        (goto-char (point-max)) (insert "A while down\n")
        (should (= 1 (length efrit-sync-share--outbox))))
      (should (test-g--pump (lambda () (eq (efrit-sync-link-state a-link) 'ready)) 3))
      (should (test-g--pump (lambda () (with-current-buffer a
                                         (and (not efrit-sync-share--awaiting-snapshot)
                                              (= 3 (or efrit-sync-share--site 0)))))))
      (accept-process-output nil 0.3)
      (should (equal "text\n" (test-g--text host)))
      (should (equal "text\n" (test-g--text a)))
      (should-not (buffer-local-value 'efrit-sync-share--outbox a)))))

;;;; J10: a bad share is refused before anything changes

(ert-deftest test-sync-share-bad-share-is-denied-and-keeps-the-existing-share ()
  (test-g--with-host-and-peer
    (let* ((efrit-sync-share--shares (make-hash-table :test 'equal))
           (peer (test-g--fake-peer '("buffer:read" "buffer:write")))
           (sent nil)
           (buffers-before (length (buffer-list))))
      (cl-letf (((symbol-function 'efrit-sync-host--send) (lambda (_peer frame) (push frame sent))))
        ;; a good share first
        (efrit-sync-share--cmd-share peer (efrit-sync-wire-frame "buffer.share" "name" "n" "mode" "text-mode"
                                                                 "runs" (vector (vector [1 1 0] 3 t "abc"))))
        (should (equal "ok" (efrit-sync-wire-type (car sent))))
        (let* ((name (efrit-sync-wire-get (car sent) "buffer"))
               (share (gethash name efrit-sync-share--shares))
               (relay (efrit-sync-share-buffer share)))
          (unwind-protect
              (progn
                (setq sent nil)
                ;; the same name again, with runs that do not load
                (efrit-sync-share--cmd-share peer (efrit-sync-wire-frame "buffer.share" "name" "n" "mode" "text-mode"
                                                                         "runs" (vector (vector "not-an-id" 3 t "abc"))))
                (should (equal "denied" (efrit-sync-wire-type (car sent))))
                (should (equal "bad-share" (efrit-sync-wire-get (car sent) "reason")))
                (should (eq share (gethash name efrit-sync-share--shares)))
                (should (buffer-live-p relay))
                (should (equal "abc" (test-g--text relay)))
                ;; no stray relay buffer
                (should (= (1+ buffers-before) (length (buffer-list)))))
            (efrit-sync-share--end share "test")
            (kill-buffer relay)))))))

;;;; J11: a snapshot that changes an owned buffer marks it modified

(ert-deftest test-sync-share-snapshot-into-owned-buffer-sets-the-modified-flag ()
  (test-g--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((efrit-sync-share--shares (make-hash-table :test 'equal))
           (efrit-sync-share--replicas (make-hash-table :test 'equal))
           (efrit-sync-share-digest-seconds 0.2)
           (efrit-sync-share-batch-idle-seconds 0.05)
           (efrit-sync-reconnect-seconds 0.3)
           (efrit-sync-share-owner-grace-seconds 5)
           (a-link (test-g--connect 1 '("buffer:read" "buffer:write")))
           (b-link (test-g--connect 2 '("buffer:read" "buffer:write")))
           (mine (generate-new-buffer "notes.txt"))
           (relay nil) (b nil))
      (unwind-protect
          (progn
            (with-current-buffer mine (insert "from A\n"))
            (efrit-sync-share-to-host a-link mine)
            (should (test-g--pump (lambda () (buffer-local-value 'efrit-sync-share--name mine))))
            (let* ((name (buffer-local-value 'efrit-sync-share--name mine))
                   (share (gethash name efrit-sync-share--shares)))
              (setq relay (efrit-sync-share-buffer share))
              (setq b (test-g--open b-link name))
              (with-current-buffer mine (set-buffer-modified-p nil))
              ;; A's link drops; B edits meanwhile; A comes back and gets the host's copy as a snapshot
              (efrit-sync-host--drop (efrit-sync-share-owner share) "test fault")
              (should (test-g--pump (lambda () (eq (efrit-sync-link-state a-link) 'reconnecting))))
              (with-current-buffer b (goto-char (point-max)) (insert "B meanwhile\n"))
              (should (test-g--pump-equal (list relay b)))
              (should (test-g--pump (lambda () (eq (efrit-sync-link-state a-link) 'ready)) 3))
              (should (test-g--pump-equal (list mine relay b) 5))
              (should (equal "from A\nB meanwhile\n" (test-g--text mine)))
              (should (buffer-modified-p mine))))
        (dolist (buf (list mine relay b)) (when (buffer-live-p buf) (kill-buffer buf)))))))

;;;; J12: the owner's keystrokes before the host's ok are not lost

(ert-deftest test-sync-share-owner-keystrokes-before-the-ok-reach-the-host ()
  (test-g--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((efrit-sync-share--shares (make-hash-table :test 'equal))
           (efrit-sync-share--replicas (make-hash-table :test 'equal))
           (efrit-sync-share-batch-idle-seconds 0.05)
           (a-link (test-g--connect 1 '("buffer:read" "buffer:write")))
           (mine (generate-new-buffer "notes.txt")))
      (unwind-protect
          (progn
            (with-current-buffer mine (insert "line\n"))
            (efrit-sync-share-to-host a-link mine)
            ;; typed before the host answered: no event loop ran yet
            (with-current-buffer mine (goto-char (point-max)) (insert "gap\n"))
            (should (test-g--pump (lambda () (buffer-local-value 'efrit-sync-share--name mine))))
            (let* ((name (buffer-local-value 'efrit-sync-share--name mine))
                   (relay (efrit-sync-share-buffer (gethash name efrit-sync-share--shares))))
              (should (test-g--pump-equal (list mine relay)))
              (should (equal "line\ngap\n" (test-g--text relay)))))
        (when (buffer-live-p mine) (kill-buffer mine))))))

;;;; J13: one bad frame does not cost the frames behind it

(ert-deftest test-sync-peer-filter-handles-each-frame-on-its-own ()
  (let* ((link (efrit-sync-link--make :name "g" :inbox (generate-new-buffer " *g-link*" t) :state 'ready)))
    (with-current-buffer (efrit-sync-link-inbox link) (set-buffer-multibyte nil))
    (unwind-protect
        (progn
          (efrit-sync-peer--filter link (concat (efrit-sync-wire-encode '((t . "sessions") (sessions . 5)))
                                                (efrit-sync-wire-encode '((t . "sessions") (sessions . [((id . "s1"))])))))
          (should (equal "s1" (alist-get 'id (car (efrit-sync-link-sessions link))))))
      (kill-buffer (efrit-sync-link-inbox link)))))

;;;; J16: an earlier connection's close does not mark the environment closed

(ert-deftest test-t3-close-of-an-earlier-rpc-is-ignored ()
  (let* ((current (efrit-t3-rpc--make :base-url "http://example.invalid"))
         (earlier (efrit-t3-rpc--make :base-url "http://example.invalid"))
         (env (efrit-t3-env--make :base-url "http://example.invalid" :rpc current :state 'ready)))
    (efrit-t3--on-closed env 1000 "old socket" earlier)
    (should (eq 'ready (efrit-t3-env-state env)))
    (efrit-t3--on-closed env 1000 "gone" current)
    (should (eq 'closed (efrit-t3-env-state env)))))

;;;; J17: JSON null in optional fields

(ert-deftest test-t3-null-title-status-and-options-take-defaults ()
  (should (equal "idle" (substring-no-properties (efrit-t3--status-text '((status . :null))))))
  (let ((env (efrit-t3-env--make :base-url "http://example.invalid")))
    (puthash "t1" '((id . "t1") (title . :null) (projectId . :null) (status . :null)) (efrit-t3-env-threads env))
    (let ((row (cadr (car (efrit-t3--list-entries env)))))
      (should (equal "(untitled)" (aref row 1)))
      (should (equal "" (aref row 2)))))
  ;; options null: the default buttons, not a dolist over `:null'
  (with-temp-buffer
    (let ((efrit-t3--requests (make-hash-table :test 'equal))
          (efrit-t3--drawn (make-hash-table :test 'equal))
          (drawn nil))
      (cl-letf (((symbol-function 'efrit-t3--insert-block) (lambda (&rest _) (setq drawn t)))
                ((symbol-function 'efrit-t3--request-pending-p) (lambda (_) nil)))
        (efrit-t3--draw-approval '((id . "i1") (requestId . "r1") (options . :null)))
        (should drawn)))))

;;;; J19: a cursor frame with a non-fixnum site is ignored

(ert-deftest test-sync-share-cursor-with-a-non-fixnum-site-is-ignored ()
  (with-temp-buffer
    (insert "abc")
    (efrit-crdt-attach 0)
    (efrit-sync-share--show-cursor 1.5 "x" (efrit-crdt-id-at 1) nil)
    (efrit-sync-share--show-cursor "1" "x" (efrit-crdt-id-at 1) nil)
    (should-not efrit-sync-share--cursors)
    (efrit-sync-share--show-cursor 1 "x" (efrit-crdt-id-at 1) nil)
    (should (= 1 (length efrit-sync-share--cursors)))
    (efrit-sync-share--clear-cursors)))

;;;; J20: a null close reason does not strand the link

(ert-deftest test-sync-peer-close-with-a-null-reason-still-closes ()
  (let* ((efrit-sync-peer--links nil)
         (link (efrit-sync-link--make :name "g" :inbox (generate-new-buffer " *g-link*" t)
                                      :state 'connecting :host-id "SHA256:h" :spec '(:local t))))
    (unwind-protect
        (progn
          (push link efrit-sync-peer--links)
          (efrit-sync-peer--close link :null)
          (should (memq (efrit-sync-link-state link) '(reconnecting closed))))
      (efrit-sync-peer-close link "test")
      (when (buffer-live-p (efrit-sync-link-inbox link)) (kill-buffer (efrit-sync-link-inbox link))))))

(provide 'test-adversarial-G)
;;; test-adversarial-G.el ends here
