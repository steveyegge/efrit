;;; test-followup-N.el --- B9.16: asynchronous TLS and WebSocket opens -*- lexical-binding: t; -*-

;;; Commentary:

;; `efrit-sync-tls-open' and `efrit-websocket-open' open with
;; `:nowait t': the call returns at once, the outcome arrives through
;; callbacks, and a connect clock runs from the call.  The network is
;; mocked at the `make-network-process' / `open-network-stream'
;; boundary with a pipe process whose sentinel the tests feed by hand
;; (`open', `failed with code N'), so no socket is opened and the
;; sandbox Emacs, which has no GnuTLS, can run everything.  The peer's
;; reconnect state machine is driven the same way.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sync-tls)
(require 'efrit-sync-peer)
(require 'efrit-websocket)

(defconst test-n--pem (concat "-----BEGIN CERTIFICATE-----\n" (base64-encode-string "der one") "\n-----END CERTIFICATE-----\n"))
(defconst test-n--pem2 (concat "-----BEGIN CERTIFICATE-----\n" (base64-encode-string "der two") "\n-----END CERTIFICATE-----\n"))
(defconst test-n--fp (secure-hash 'sha256 "der one"))

(defun test-n--pump (pred &optional seconds)
  "Run timers and process output until PRED is non-nil or SECONDS (default 2) pass."
  (let ((deadline (time-add (current-time) (or seconds 2))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.02))
    (funcall pred)))

(defvar test-n--sent nil
  "Strings handed to `process-send-string' while a test runs, newest first.")
(defvar test-n--calls nil
  "Names of the GnuTLS and NSM functions called, newest first.")
(defvar test-n--served nil
  "The PEM the fake `gnutls-peer-status' serves.")

(defmacro test-n--with-fake-network (&rest body)
  "Run BODY with the network, GnuTLS and NSM stubbed.
`make-network-process' and `open-network-stream' return a pipe process
carrying the caller's sentinel; `process-send-string' records instead
of writing; `gnutls-negotiate' and `nsm-verify-connection' record
their calls."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-n-" t))
          (efrit-sync-tls--pins nil) (efrit-sync-tls--pins-loaded nil)
          (test-n--sent nil) (test-n--calls nil) (test-n--served test-n--pem))
     (cl-letf (((symbol-function 'gnutls-available-p) (lambda () t))
               ((symbol-function 'make-network-process)
                (lambda (&rest args)
                  (make-pipe-process :name (plist-get args :name) :noquery t :sentinel (plist-get args :sentinel))))
               ((symbol-function 'open-network-stream)
                (lambda (name &rest _) (make-pipe-process :name name :noquery t)))
               ((symbol-function 'process-send-string)
                (lambda (_process string) (push string test-n--sent) nil))
               ((symbol-function 'gnutls-negotiate)
                (lambda (&rest args) (push 'gnutls-negotiate test-n--calls) (plist-get args :process)))
               ((symbol-function 'gnutls-peer-status)
                (lambda (_p) (push 'gnutls-peer-status test-n--calls) (list :certificate (list :pem test-n--served))))
               ((symbol-function 'nsm-verify-connection)
                (lambda (process &rest _) (push 'nsm-verify-connection test-n--calls) process)))
       (unwind-protect (progn ,@body)
         (delete-directory efrit-data-directory t)))))

(defun test-n--tls-open (&optional prefix)
  "Start a TLS open to box:7865 with PREFIX; return (PROCESS OUTCOME-CELL).
OUTCOME-CELL's car becomes (open . PROCESS) or (fail . ERR)."
  (let* ((outcome (list nil))
         (process (efrit-sync-tls-open "box" 7865 :prefix prefix
                                       :on-open (lambda (p) (setcar outcome (cons 'open p)))
                                       :on-fail (lambda (err) (setcar outcome (cons 'fail err))))))
    (list process outcome)))

(defun test-n--default-filter-p (process)
  "Non-nil when PROCESS still has the filter a process is born with."
  (eq (process-filter process) #'internal-default-process-filter))

;;;; efrit-sync-tls-open

(ert-deftest test-followup-N-tls-open-returns-before-any-outcome ()
  "The open returns a connecting process; no callback, no handshake, no
byte before the sentinel's `open'; then the handshake runs, the pin is
stored from the prefix and ON-OPEN gets the process."
  (test-n--with-fake-network
    (pcase-let ((`(,process ,outcome) (test-n--tls-open (substring test-n--fp 0 16))))
      (should (processp process))
      (should (process-live-p process))
      (should-not (car outcome))
      (should-not test-n--calls)
      (should-not test-n--sent)
      (should (test-n--default-filter-p process))
      (funcall (process-sentinel process) process "open\n")
      (should (equal (car outcome) (cons 'open process)))
      (should (equal (reverse test-n--calls) '(gnutls-negotiate gnutls-peer-status)))
      (should (equal test-n--fp (efrit-sync-tls-pin "box:7865")))
      (should-not test-n--sent)
      (delete-process process))))

(ert-deftest test-followup-N-tls-pin-mismatch-closes-before-anything-is-sent ()
  "A certificate other than the pinned one: the process is deleted,
ON-FAIL gets `certificate-changed', ON-OPEN never runs, no filter was
installed and nothing was written.  A missing pin without a prefix
fails the same way (`no-pin')."
  (test-n--with-fake-network
    (efrit-sync-tls-set-pin "box:7865" test-n--fp)
    (setq test-n--served test-n--pem2)
    (pcase-let ((`(,process ,outcome) (test-n--tls-open)))
      (funcall (process-sentinel process) process "open\n")
      (should (eq 'fail (car (car outcome))))
      (should (equal (seq-take (cdr (car outcome)) 2) '(efrit-sync-protocol-error certificate-changed)))
      (should-not (process-live-p process))
      (should-not test-n--sent)
      (should (test-n--default-filter-p process)))
    (efrit-sync-tls-forget-pin "box:7865")
    (setq test-n--served test-n--pem)
    (pcase-let ((`(,process ,outcome) (test-n--tls-open)))
      (funcall (process-sentinel process) process "open\n")
      (should (equal (seq-take (cdr (car outcome)) 2) '(efrit-sync-protocol-error no-pin)))
      (should-not (process-live-p process))
      (should-not test-n--sent))))

(defmacro test-n--with-silent-failure (process-form &rest body)
  "Run BODY with the process PROCESS-FORM evaluates to reporting status `failed' and no sentinel.
How Emacs leaves a process whose name lookup or route failed: the
status changes, the tick does not, no sentinel runs."
  (declare (indent 1))
  `(let ((victim ,process-form)
         (real-status (symbol-function 'process-status))
         (real-exit-status (symbol-function 'process-exit-status)))
     (cl-letf (((symbol-function 'process-status)
                (lambda (p) (if (eq p victim) 'failed (funcall real-status p))))
               ((symbol-function 'process-exit-status)
                (lambda (p) (if (eq p victim) "Name lookup of box failed" (funcall real-exit-status p)))))
       ,@body)))

(ert-deftest test-followup-N-tls-connect-timeout-and-refusal-report-failed ()
  "No `open' within `efrit-sync-tls-connect-seconds': the process is
deleted and ON-FAIL gets `connect-timeout'.  A `failed' event from the
kernel reports `connect' at once and stops the clock, so the late
timer reports nothing more.  A process Emacs failed without a sentinel
event (a name lookup, a missing route) is reported by the clock within
a poll, before the deadline.  A process its caller already deleted is
not reported."
  (test-n--with-fake-network
    (let ((efrit-sync-tls-connect-seconds 0.05))
      ;; the clock
      (pcase-let ((`(,process ,outcome) (test-n--tls-open)))
        (should (test-n--pump (lambda () (car outcome))))
        (should (equal (seq-take (cdr (car outcome)) 2) '(efrit-sync-protocol-error connect-timeout)))
        (should-not (process-live-p process))))
    (let ((efrit-sync-tls-connect-seconds 30))
      ;; failed without a sentinel: the clock notices within a poll
      (pcase-let ((`(,process ,outcome) (test-n--tls-open)))
        (test-n--with-silent-failure process
          (should (test-n--pump (lambda () (car outcome)) 1)))
        (should (equal (cdr (car outcome))
                       '(efrit-sync-protocol-error connect "box:7865" "connection failed: Name lookup of box failed")))
        (should-not (process-live-p process))))
    (let ((efrit-sync-tls-connect-seconds 0.05))
      ;; the kernel's refusal, then the clock
      (pcase-let ((`(,process ,outcome) (test-n--tls-open))
                  (reports 0))
        (funcall (process-sentinel process) process "failed with code 111\n")
        (should (equal (seq-take (cdr (car outcome)) 2) '(efrit-sync-protocol-error connect)))
        (should (string-search "failed with code 111" (nth 3 (cdr (car outcome)))))
        (should-not (process-live-p process))
        (setcar outcome (cons 'counted (cl-incf reports)))
        (test-n--pump (lambda () nil) 0.15)
        (should (equal (car outcome) '(counted . 1))))
      ;; the caller tore the socket down while connecting
      (pcase-let ((`(,process ,outcome) (test-n--tls-open)))
        (set-process-sentinel process nil)
        (delete-process process)
        (test-n--pump (lambda () nil) 0.15)
        (should-not (car outcome))))))

(ert-deftest test-followup-N-tls-happy-path-hands-over-after-the-pin-and-without-nsm ()
  "ON-OPEN sees a verified process with the default filter and nothing
sent; the caller installs its filter then.  The Network Security
Manager is never consulted: the pin is the check."
  (test-n--with-fake-network
    (efrit-sync-tls-set-pin "box:7865" test-n--fp)
    (let* ((seen nil)
           (process (efrit-sync-tls-open "box" 7865
                                         :on-open (lambda (p)
                                                    (setq seen (list :filter-default (test-n--default-filter-p p)
                                                                     :sent test-n--sent
                                                                     :calls test-n--calls))
                                                    (set-process-filter p #'ignore))
                                         :on-fail (lambda (err) (setq seen (list :fail err))))))
      (funcall (process-sentinel process) process "open\n")
      (should (equal seen (list :filter-default t :sent nil :calls '(gnutls-peer-status gnutls-negotiate))))
      (should (eq (process-filter process) #'ignore))
      (should (process-live-p process))
      (should-not (memq 'nsm-verify-connection test-n--calls))
      (delete-process process))))

;;;; The peer's reconnect state machine

(defun test-n--tls-link ()
  "A link that connected over TLS before (so a failure is retried)."
  (let ((link (efrit-sync-link--make :name "box:7865" :inbox (generate-new-buffer " *n-link*" t)
                                     :handshake (efrit-sync-auth-client-handshake)
                                     :host-id "SHA256:host" :key "ssh-ed25519 AAAA test"
                                     :spec (list :tls (list "box" 7865 nil)))))
    (with-current-buffer (efrit-sync-link-inbox link) (set-buffer-multibyte nil))
    (push link efrit-sync-peer--links)
    link))

(ert-deftest test-followup-N-peer-reconnect-treats-an-async-tls-failure-like-a-sync-one ()
  "A refused connect schedules a reconnect with the backoff and counts the
attempt; a changed certificate is final and closes the link; while the
socket connects it is the link's process, so a disconnect tears it
down and the TLS clock then reports nothing."
  (test-n--with-fake-network
    (let ((efrit-sync-peer--links nil)
          (efrit-sync-reconnect t)
          (efrit-sync-reconnect-seconds 60)
          (efrit-sync-tls-connect-seconds 0.05)
          (efrit-sync-link-state-functions nil))
      (cl-letf (((symbol-function 'efrit-sync-auth-known-host) (lambda (_name) "SHA256:host"))
                ((symbol-function 'efrit-sync-auth-client-hello) (lambda (_hs) (efrit-sync-wire-frame "hello"))))
        ;; refused: retried
        (let ((link (test-n--tls-link)))
          (efrit-sync-peer--open link)
          (should (eq (efrit-sync-link-state link) 'connecting))
          (let ((process (efrit-sync-link-process link)))
            (should (process-live-p process))
            (funcall (process-sentinel process) process "failed with code 111\n")
            (should-not (process-live-p process)))
          (should (eq (efrit-sync-link-state link) 'reconnecting))
          (should (= 1 (efrit-sync-link-attempts link)))
          (should (timerp (efrit-sync-link-reconnect-timer link)))
          (should (memq link efrit-sync-peer--links))
          (efrit-sync-peer-close link "test"))
        ;; the clock ran out: retried the same way
        (let ((link (test-n--tls-link)))
          (efrit-sync-peer--open link)
          (should (test-n--pump (lambda () (eq (efrit-sync-link-state link) 'reconnecting))))
          (should (= 1 (efrit-sync-link-attempts link)))
          (efrit-sync-peer-close link "test"))
        ;; a changed certificate: final
        (efrit-sync-tls-set-pin "box:7865" test-n--fp)
        (setq test-n--served test-n--pem2)
        (let ((link (test-n--tls-link)))
          (efrit-sync-peer--open link)
          (let ((process (efrit-sync-link-process link)))
            (funcall (process-sentinel process) process "open\n")
            (should-not (process-live-p process)))
          (should (eq (efrit-sync-link-state link) 'closed))
          (should-not (efrit-sync-link-reconnect-timer link))
          (should-not (memq link efrit-sync-peer--links))
          (should-not test-n--sent))
        ;; the pinned certificate: the hello goes out, the handshake clock runs
        (setq test-n--served test-n--pem)
        (let ((link (test-n--tls-link)))
          (efrit-sync-peer--open link)
          (let ((process (efrit-sync-link-process link)))
            (funcall (process-sentinel process) process "open\n")
            (should (process-live-p process))
            (should-not (test-n--default-filter-p process)))
          (should (eq (efrit-sync-link-state link) 'connecting))
          (should (= 1 (length test-n--sent)))
          (should (timerp (efrit-sync-link-handshake-timer link)))
          (efrit-sync-peer-close link "test"))
        ;; a disconnect while connecting takes the socket with it
        (let* ((link (test-n--tls-link))
               (closes 0))
          (efrit-sync-peer--open link)
          (let ((process (efrit-sync-link-process link)))
            (efrit-sync-peer-close link "test")
            (should-not (process-live-p process)))
          (cl-letf* ((close (symbol-function 'efrit-sync-peer--close))
                     ((symbol-function 'efrit-sync-peer--close)
                      (lambda (&rest args) (cl-incf closes) (apply close args))))
            (test-n--pump (lambda () nil) 0.15))
          (should (= 0 closes))
          (should (eq (efrit-sync-link-state link) 'closed)))))))

;;;; efrit-websocket-open

(defun test-n--ws-open (url)
  "Open URL; return (WS EVENTS-CELL): the cell's car collects (KIND . DATA), newest first."
  (let* ((events (list nil))
         (ws (efrit-websocket-open url
                                   :on-open (lambda (_w) (push (cons 'open t) (car events)))
                                   :on-error (lambda (_w why) (push (cons 'error why) (car events)))
                                   :on-close (lambda (_w code reason) (push (cons 'close (list code reason)) (car events))))))
    (list ws events)))

(ert-deftest test-followup-N-websocket-open-returns-connecting-and-sends-on-open ()
  "The open returns a `connecting' connection with the clock running and
nothing sent; the sentinel's `open' sends the upgrade request once."
  (test-n--with-fake-network
    (pcase-let ((`(,ws ,events) (test-n--ws-open "ws://box:8080/rpc?wsTicket=secret")))
      (should (eq (efrit-websocket-state ws) 'connecting))
      (should (timerp (efrit-websocket-timer ws)))
      (should-not test-n--sent)
      (should-not (car events))
      (let ((process (efrit-websocket-process ws)))
        (funcall (process-sentinel process) process "open\n")
        (should (= 1 (length test-n--sent)))
        (should (string-prefix-p "GET /rpc?wsTicket=secret HTTP/1.1\r\nHost: box:8080\r\n" (car test-n--sent)))
        (should (string-search (format "Sec-WebSocket-Key: %s\r\n" (efrit-websocket-key ws)) (car test-n--sent)))
        (should (eq (efrit-websocket-state ws) 'connecting))
        ;; a second `open' (none is expected) sends nothing more
        (funcall (process-sentinel process) process "open\n")
        (should (= 1 (length test-n--sent))))
      (efrit-websocket-close ws))))

(ert-deftest test-followup-N-websocket-connect-timeout-and-refusal-report-failed ()
  "No `open' within `efrit-websocket-connect-timeout': ON-ERROR says so,
ON-CLOSE follows, the process is deleted.  A `failed' event reports
the connection failure once; the late clock adds nothing."
  (test-n--with-fake-network
    (let ((efrit-websocket-connect-timeout 0.05))
      (pcase-let ((`(,ws ,events) (test-n--ws-open "ws://box/")))
        (should (test-n--pump (lambda () (assq 'close (car events)))))
        (should (equal (cdr (assq 'error (car events))) "handshake timed out"))
        (should (eq (efrit-websocket-state ws) 'closed))
        (should-not (process-live-p (efrit-websocket-process ws)))
        (should-not test-n--sent))
      (pcase-let ((`(,ws ,events) (test-n--ws-open "ws://box/")))
        (let ((process (efrit-websocket-process ws)))
          (funcall (process-sentinel process) process "failed with code 111\n")
          (should (equal (cdr (assq 'error (car events))) "connection failed with code 111"))
          (should (eq (efrit-websocket-state ws) 'closed))
          (should-not (process-live-p process)))
        (test-n--pump (lambda () nil) 0.15)
        (should (= 1 (cl-count 'error (car events) :key #'car)))
        (should (= 1 (cl-count 'close (car events) :key #'car)))))
    ;; failed without a sentinel event: the clock notices within a poll
    (let ((efrit-websocket-connect-timeout 30))
      (pcase-let ((`(,ws ,events) (test-n--ws-open "ws://box/")))
        (test-n--with-silent-failure (efrit-websocket-process ws)
          (should (test-n--pump (lambda () (assq 'close (car events))) 1)))
        (should (equal (cdr (assq 'error (car events))) "connection failed: Name lookup of box failed"))
        (should (eq (efrit-websocket-state ws) 'closed))))))

(ert-deftest test-followup-N-websocket-open-error-arrives-after-the-return ()
  "An open the kernel refuses before the call returns (a status of
`failed', or a signal from the stream) is reported through the
callbacks after `efrit-websocket-open' returned, never inside it."
  (test-n--with-fake-network
    (cl-letf (((symbol-function 'open-network-stream)
               (lambda (&rest _) (signal 'file-error (list "make client process failed" "Name or service not known")))))
      (pcase-let ((`(,ws ,events) (test-n--ws-open "ws://nowhere.invalid/")))
        (should (eq (efrit-websocket-state ws) 'connecting))
        (should-not (car events))
        (should (test-n--pump (lambda () (assq 'close (car events)))))
        (should (string-prefix-p "connection: " (cdr (assq 'error (car events)))))
        (should (eq (efrit-websocket-state ws) 'closed))))))

(provide 'test-followup-N)
;;; test-followup-N.el ends here
