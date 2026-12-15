;;; efrit-sync-tls.el --- TLS transport for efrit-sync -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.29.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, comm

;;; Commentary:

;; The second transport of efrit-sync, for a device that cannot ssh to
;; the host (a machine without a key there; later the phone's relay).
;;
;; The host side.  Emacs can speak TLS as a client (GnuTLS behind
;; `open-network-stream') but not as a server: `make-network-process
;; :server' accepts plain sockets and `gnutls-boot' only initialises a
;; client state (GNUTLS_CLIENT, src/gnutls.c).  So the host does not
;; terminate TLS itself.  It runs `socat' as a child process:
;; `openssl-listen:PORT,bind=ADDR,cert=…,key=…' on one side and
;; `UNIX-CONNECT:host.sock' on the other.  Every TLS connection becomes
;; a connection to the same Unix socket the ssh peers use; the
;; handshake, scopes and commands are the same code.  socat is argv,
;; no shell.  The bind address is yours to name (`efrit-sync-tls-bind')
;; and `0.0.0.0' / `::' are refused: a VPN address or the loopback.
;;
;; The certificate.  Self-signed, one per host, made once with
;; `openssl' (`efrit-sync-tls-ensure-certificate'), key 0600.  There is
;; no CA and no hostname check.  A peer trusts the certificate by its
;; SHA-256 fingerprint, pinned at pairing: the TLS pairing code is
;; `EFRIT-XXXXX-XXXXX@HOST:PORT#PREFIX', the code the host already
;; prints plus where to connect and the first 16 hex digits of the
;; fingerprint.  On the first connection the peer compares the prefix,
;; then pins the whole fingerprint under the host's name
;; (`pins.json'); every later connection must present the same
;; certificate.  A mismatch closes the connection before a byte of
;; the handshake goes out.  The Network Security Manager never sees
;; these connections: it would ask about every self-signed
;; certificate, and we check the one thing that matters ourselves.
;;
;; The open is asynchronous (`efrit-sync-tls-open').  The TCP connect
;; runs with `:nowait t', so an unreachable host (a VPN that is down)
;; costs a timer, not the kernel's connect timeout with Emacs frozen.
;; The TLS handshake itself runs from the sentinel's `open' event with
;; `gnutls-negotiate' on the connected socket, not through Emacs's own
;; asynchronous TLS (`:tls-parameters'): that path ends in
;; `nsm-verify-connection' from C, at whatever `network-security-level'
;; is global at that moment, which prompts about the self-signed
;; certificate or, in a batch Emacs, refuses it.  The pin is checked in
;; the same sentinel call, before the process reaches the caller: no
;; filter is installed and nothing is sent until the certificate is
;; the pinned one.
;;
;; Threat model, in short: a host's TLS listener is reachable by
;; whatever can reach the bind address.  Without the device key and a
;; record on the host, a connection gets as far as `bye
;; unknown-device'.  Without the pairing code (and its fingerprint
;; prefix) a device cannot pair.  An attacker on the path cannot
;; replace the certificate without the pin failing.  The code and the
;; prefix travel out of band (you read them off the host).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'gnutls)
(require 'puny)
(require 'efrit-log)
(require 'efrit-sync-wire)
(require 'efrit-sync-auth)

(declare-function gnutls-peer-status "gnutls.c" (proc))

(defcustom efrit-sync-tls-bind nil
  "The address the TLS listener binds to; nil means no TLS listener.
An IPv4 or IPv6 address of this machine: the loopback, a VPN
address.  `0.0.0.0' and `::' (every interface) are refused."
  :type '(choice (const :tag "No TLS listener" nil) string)
  :group 'efrit-sync)

(defcustom efrit-sync-tls-port 7865
  "The TCP port of the TLS listener."
  :type 'integer
  :group 'efrit-sync)

(defcustom efrit-sync-socat-program "socat"
  "The socat used to terminate TLS in front of the host's Unix socket."
  :type 'string
  :group 'efrit-sync)

(defcustom efrit-sync-openssl-program "openssl"
  "The openssl used to make the host's self-signed certificate."
  :type 'string
  :group 'efrit-sync)

(defcustom efrit-sync-tls-connect-seconds 15
  "Seconds a TLS open may take to reach a connected, verified socket.
The clock starts when `efrit-sync-tls-open' is called and covers the
TCP connect and the handshake.  A host that does not answer in this
time fails like a refused one; the peer's reconnect backoff decides
what happens next.  Raise it for a slow link, not for a down one."
  :type 'number
  :group 'efrit-sync)

(defconst efrit-sync-tls-fingerprint-prefix-length 16
  "Hex digits of the certificate fingerprint carried in a TLS pairing code.")

;;;; The certificate

(defun efrit-sync-tls-certificate-file ()
  (efrit-sync-auth--file "tls-cert.pem"))

(defun efrit-sync-tls-key-file ()
  (efrit-sync-auth--file "tls-key.pem"))

(defun efrit-sync-tls-ensure-certificate ()
  "Make the host's self-signed certificate if it does not exist; return the cert path.
An EC P-256 key, ten years, CN efrit-sync; the key file 0600."
  (let ((cert (efrit-sync-tls-certificate-file))
        (key (efrit-sync-tls-key-file)))
    (unless (and (file-exists-p cert) (file-exists-p key))
      (with-temp-buffer
        (unless (zerop (call-process efrit-sync-openssl-program nil t nil
                                     "req" "-x509" "-newkey" "ec" "-pkeyopt" "ec_paramgen_curve:prime256v1"
                                     "-nodes" "-days" "3650" "-subj" "/CN=efrit-sync"
                                     "-keyout" key "-out" cert))
          (error "efrit-sync: openssl could not make the certificate: %s" (string-trim (buffer-string)))))
      (set-file-modes key #o600)
      (set-file-modes cert #o644))
    cert))

(defun efrit-sync-tls-pem-fingerprint (pem)
  "SHA-256 of the DER inside PEM (a certificate), as lowercase hex.
The same number `openssl x509 -fingerprint -sha256' prints, without
the colons; computed here so no process is needed on the peer."
  (let* ((lines (split-string pem "\n" t))
         (body (cl-remove-if (lambda (l) (string-prefix-p "-----" l)) lines))
         (der (base64-decode-string (string-join body ""))))
    (secure-hash 'sha256 der)))

(defun efrit-sync-tls-certificate-fingerprint ()
  "The fingerprint of this host's certificate, made first if needed."
  (with-temp-buffer
    (insert-file-contents (efrit-sync-tls-ensure-certificate))
    (efrit-sync-tls-pem-fingerprint (buffer-string))))

;;;; The listener (host side)

(defvar efrit-sync-tls--listener nil
  "The socat process, or nil.")

(defun efrit-sync-tls-bind-allowed-p (address)
  "Non-nil when ADDRESS is one this listener may bind: never every interface."
  (and (stringp address)
       (not (string-empty-p address))
       (not (member address '("0.0.0.0" "::" "*" "[::]")))))

(defun efrit-sync-tls-listener-command (bind port cert key socket)
  "The socat argv: TLS on BIND:PORT with CERT and KEY, each connection to the Unix SOCKET.
`verify=0': peers are not asked for a client certificate; the device
key is the client's proof.  `reuseaddr' so a restart binds at once.
IPv6 binds use `openssl-listen' with `pf=ip6'."
  (list efrit-sync-socat-program
        (format "openssl-listen:%d,bind=%s,reuseaddr,fork,verify=0,cert=%s,key=%s%s"
                port bind cert key (if (string-search ":" bind) ",pf=ip6" ""))
        (format "UNIX-CONNECT:%s" socket)))

(defun efrit-sync-tls-start-listener (socket)
  "Start the TLS listener in front of the host's Unix SOCKET per `efrit-sync-tls-bind'.
Returns the process, or nil when no bind address is set.  Signals
when the address is every interface or socat is missing."
  (when efrit-sync-tls-bind
    (unless (efrit-sync-tls-bind-allowed-p efrit-sync-tls-bind)
      (error "efrit-sync: refusing to listen on every interface (%s); name a VPN or loopback address"
             efrit-sync-tls-bind))
    (unless (executable-find efrit-sync-socat-program)
      (error "efrit-sync: %s not found; the TLS listener needs it" efrit-sync-socat-program))
    (efrit-sync-tls-stop-listener)
    (let* ((cert (efrit-sync-tls-ensure-certificate))
           (cmd (efrit-sync-tls-listener-command efrit-sync-tls-bind efrit-sync-tls-port
                                                 cert (efrit-sync-tls-key-file) socket)))
      (efrit-log 'info "efrit-sync: TLS listener on %s:%d (certificate %s…)"
                 efrit-sync-tls-bind efrit-sync-tls-port
                 (substring (efrit-sync-tls-certificate-fingerprint) 0 efrit-sync-tls-fingerprint-prefix-length))
      (setq efrit-sync-tls--listener
            (make-process :name "efrit-sync-tls" :command cmd :noquery t
                          :buffer (generate-new-buffer " *efrit-sync tls*" t)
                          :sentinel (lambda (_p event)
                                      (unless (string-match-p "run" event)
                                        (efrit-log 'warn "efrit-sync: TLS listener %s" (string-trim event))
                                        (setq efrit-sync-tls--listener nil))))))))

(defun efrit-sync-tls-stop-listener ()
  "Stop the socat listener and drop its output buffer (one per start, else they pile up)."
  (when (processp efrit-sync-tls--listener)
    (let ((buffer (process-buffer efrit-sync-tls--listener)))
      (when (process-live-p efrit-sync-tls--listener)
        (set-process-sentinel efrit-sync-tls--listener nil)
        (delete-process efrit-sync-tls--listener))
      (when (buffer-live-p buffer) (kill-buffer buffer))))
  (setq efrit-sync-tls--listener nil))

;;;; Pairing codes that say where to connect

(defun efrit-sync-tls-pairing-code (code host)
  "CODE (from `efrit-sync-pairing-new') extended with where to connect and the cert prefix.
HOST is the name or address a peer reaches this machine by (default
`efrit-sync-tls-bind').  The form is CODE@HOST:PORT#PREFIX."
  (format "%s@%s:%d#%s" code (or host efrit-sync-tls-bind) efrit-sync-tls-port
          (substring (efrit-sync-tls-certificate-fingerprint) 0 efrit-sync-tls-fingerprint-prefix-length)))

(defun efrit-sync-tls-parse-pairing-code (string)
  "Split a TLS pairing code STRING: plist (:code :host :port :prefix), or nil for a plain code.
IPv6 hosts are written in brackets: CODE@[::1]:7865#PREFIX."
  (when (string-match (concat "\\`\\(EFRIT-[0-9A-Z]+-[0-9A-Z]+\\)@"
                              "\\(?:\\[\\([^]]+\\)\\]\\|\\([^:#]+\\)\\):\\([0-9]+\\)#\\([0-9a-f]+\\)\\'")
                      string)
    (list :code (match-string 1 string)
          :host (or (match-string 2 string) (match-string 3 string))
          :port (string-to-number (match-string 4 string))
          :prefix (downcase (match-string 5 string)))))

;;;; Pins (peer side)

(defun efrit-sync-tls-pins-file ()
  (efrit-sync-auth--file "pins.json"))

(defvar efrit-sync-tls--pins nil
  "Alist \"host:port\" → fingerprint; see `efrit-sync-tls--pins-loaded'.")

(defvar efrit-sync-tls--pins-loaded nil)

(defun efrit-sync-tls--pins ()
  "The pins, read from `efrit-sync-tls-pins-file' once."
  (unless efrit-sync-tls--pins-loaded
    (setq efrit-sync-tls--pins-loaded t
          efrit-sync-tls--pins
          (let ((file (efrit-sync-tls-pins-file)))
            (when (file-readable-p file)
              (condition-case err
                  (with-temp-buffer
                    (insert-file-contents file)
                    (mapcar (lambda (c) (cons (symbol-name (car c)) (cdr c)))
                            (json-parse-buffer :object-type 'alist)))
                (error (efrit-log 'warn "efrit-sync: pins unreadable: %s" (error-message-string err)) nil))))))
  efrit-sync-tls--pins)

(defun efrit-sync-tls--save-pins ()
  (with-file-modes #o600
    (with-temp-file (efrit-sync-tls-pins-file)
      (insert (json-serialize (mapcar (lambda (c) (cons (intern (car c)) (cdr c))) efrit-sync-tls--pins))))))

(defun efrit-sync-tls-pin (endpoint)
  "The pinned certificate fingerprint for ENDPOINT (\"host:port\"), or nil."
  (cdr (assoc endpoint (efrit-sync-tls--pins))))

(defun efrit-sync-tls-set-pin (endpoint fingerprint)
  "Pin FINGERPRINT for ENDPOINT and save (file 0600)."
  (efrit-sync-tls--pins)
  (setq efrit-sync-tls--pins
        (cons (cons endpoint fingerprint)
              (cl-remove-if (lambda (c) (equal (car c) endpoint)) efrit-sync-tls--pins)))
  (efrit-sync-tls--save-pins)
  fingerprint)

(defun efrit-sync-tls-forget-pin (endpoint)
  "Drop ENDPOINT's pin (the host made a new certificate on purpose)."
  (interactive (list (completing-read "Forget the pin of: " (mapcar #'car (efrit-sync-tls--pins)) nil t)))
  (efrit-sync-tls--pins)
  (setq efrit-sync-tls--pins (cl-remove-if (lambda (c) (equal (car c) endpoint)) efrit-sync-tls--pins))
  (efrit-sync-tls--save-pins))

(defun efrit-sync-tls-check-pin (endpoint fingerprint &optional prefix)
  "Decide whether FINGERPRINT (the certificate seen) is the one for ENDPOINT.
Returns `pinned' when it matches the stored pin, `new' when there is
no pin and PREFIX (from a pairing code) matches its start, in which
case the pin is stored; signals `efrit-sync-protocol-error' on a
mismatch or when there is neither a pin nor a prefix.  Comparison is
constant-time, for the habit of it."
  (let ((pin (efrit-sync-tls-pin endpoint)))
    (cond
     ((and pin (efrit-sync-auth-ct-equal pin fingerprint)) 'pinned)
     (pin (signal 'efrit-sync-protocol-error
                  (list 'certificate-changed endpoint
                        (format "pinned %s…, got %s…; `efrit-sync-tls-forget-pin' if the host made a new certificate"
                                (substring pin 0 8) (substring fingerprint 0 8)))))
     ((and prefix (> (length prefix) 0) (<= (length prefix) (length fingerprint))
           (efrit-sync-auth-ct-equal (downcase prefix) (substring fingerprint 0 (length prefix))))
      (efrit-sync-tls-set-pin endpoint fingerprint)
      'new)
     (prefix (signal 'efrit-sync-protocol-error (list 'certificate-mismatch endpoint "the pairing code names another certificate")))
     (t (signal 'efrit-sync-protocol-error (list 'no-pin endpoint "first connection needs a TLS pairing code"))))))

;;;; Connecting (peer side)

(defun efrit-sync-tls-peer-fingerprint (process)
  "The SHA-256 fingerprint of PROCESS's peer certificate, from GnuTLS."
  (let* ((status (gnutls-peer-status process))
         (pem (plist-get (plist-get status :certificate) :pem)))
    (unless (stringp pem)
      (signal 'efrit-sync-protocol-error (list 'no-certificate "the peer sent no certificate")))
    (efrit-sync-tls-pem-fingerprint pem)))

(cl-defstruct (efrit-sync-tls-attempt (:constructor efrit-sync-tls-attempt--make))
  "One TLS open in flight, from `efrit-sync-tls-open' until a callback ran."
  endpoint host prefix
  process              ; the socket, ours until ON-OPEN takes it
  deadline             ; when the connect clock runs out (a time value)
  timer                ; the connect clock, or nil
  on-open on-fail
  (done nil))          ; a callback ran: the sentinel and the timer do nothing more

(defconst efrit-sync-tls--poll-seconds 0.25
  "How often the connect clock looks at a connecting socket.
A lookup or a route failure leaves the process `failed' without a
sentinel event (process.c sets the status and not the tick); the
clock is what notices it.")

(defun efrit-sync-tls--failed-process-text (process)
  "What Emacs recorded about PROCESS's failure, for a message.
The record is a string (a name lookup), an errno, or an error's data
\(ERROR-SYMBOL STRING... . CONTACT): the strings are the message; the
contact plist is not printed, its sentinel closes over the caller's
state.  Call it only when the status is `failed': on a process still
connecting `process-exit-status' reads past the end of the status
list."
  (let ((data (process-exit-status process)))
    (cond ((stringp data) data)
          ((consp data)
           (let ((parts (if (symbolp (car data)) (cdr data) data)))
             (if (stringp (car parts))
                 (string-join (seq-take-while #'stringp parts) ": ")
               (format "%s" (car data)))))
          (t (format "%s" data)))))

(cl-defun efrit-sync-tls-open (host port &key prefix on-open on-fail)
  "Start a TLS connection to HOST:PORT; the verified process arrives in ON-OPEN.
PREFIX (from a pairing code) allows the first connection to pin.
Returns the process at once, still connecting.  Exactly one of the
callbacks runs later, never inside this call: ON-OPEN with the
process once the handshake is done and the certificate is the pinned
one (nothing was sent on it, no filter is installed), or ON-FAIL with
an error condition, a cons (SYMBOL . DATA) as `condition-case' binds
it, after the process was deleted.  A connect that fails at once, a
timeout (`efrit-sync-tls-connect-seconds'), a handshake error, a
missing pin and a changed certificate all go through ON-FAIL.
Signals only when this Emacs has no GnuTLS."
  (unless (gnutls-available-p)
    (error "efrit-sync: this Emacs has no GnuTLS; use the ssh transport"))
  (let* ((endpoint (format "%s:%d" host port))
         (attempt (efrit-sync-tls-attempt--make :endpoint endpoint :host host :prefix prefix
                                                :on-open on-open :on-fail on-fail))
         (process (condition-case err
                      (make-network-process :name (format "efrit-sync tls %s" endpoint)
                                            :host (puny-encode-domain host) :service port
                                            :nowait t :noquery t :coding 'binary
                                            :sentinel (lambda (process event)
                                                        (efrit-sync-tls--sentinel attempt process event)))
                    (error (efrit-sync-tls--fail-later attempt err) nil))))
    (when process
      (setf (efrit-sync-tls-attempt-process attempt) process
            (efrit-sync-tls-attempt-deadline attempt) (time-add (current-time) efrit-sync-tls-connect-seconds)
            (efrit-sync-tls-attempt-timer attempt)
            (run-with-timer efrit-sync-tls--poll-seconds efrit-sync-tls--poll-seconds
                            #'efrit-sync-tls--tick attempt)))
    process))

(defun efrit-sync-tls--settle (attempt)
  "ATTEMPT reached its outcome: stop the clock and keep the other path from reporting."
  (setf (efrit-sync-tls-attempt-done attempt) t)
  (when (timerp (efrit-sync-tls-attempt-timer attempt))
    (cancel-timer (efrit-sync-tls-attempt-timer attempt)))
  (setf (efrit-sync-tls-attempt-timer attempt) nil))

(defun efrit-sync-tls--fail (attempt err)
  "ATTEMPT failed with ERR: delete its socket, then tell ON-FAIL.
Nothing was ever sent on the socket; the caller never saw it."
  (unless (efrit-sync-tls-attempt-done attempt)
    (efrit-sync-tls--settle attempt)
    ;; deleted even when already dead: a `failed' process stays in
    ;; `process-list' until something deletes it
    (let ((process (efrit-sync-tls-attempt-process attempt)))
      (when (processp process)
        (set-process-sentinel process nil)
        (delete-process process)))
    (when-let* ((fn (efrit-sync-tls-attempt-on-fail attempt)))
      (funcall fn err))))

(defun efrit-sync-tls--fail-later (attempt err)
  "Report ERR for ATTEMPT from a timer: a result never arrives inside the open call."
  (run-with-timer 0 nil #'efrit-sync-tls--fail attempt err))

(defun efrit-sync-tls--tick (attempt)
  "The connect clock of ATTEMPT: a socket Emacs failed without a sentinel
event is reported now; one still connecting past the deadline is a
timeout.  A socket already deleted was closed by its caller (a
disconnect while connecting); that is not ours to report."
  (let ((process (efrit-sync-tls-attempt-process attempt))
        (endpoint (efrit-sync-tls-attempt-endpoint attempt)))
    (cond
     ((efrit-sync-tls-attempt-done attempt) nil)
     ((eq (process-status process) 'failed)
      (efrit-sync-tls--fail attempt (list 'efrit-sync-protocol-error 'connect endpoint
                                          (format "connection failed: %s"
                                                  (efrit-sync-tls--failed-process-text process)))))
     ((not (process-live-p process)) (efrit-sync-tls--settle attempt))
     ((time-less-p (efrit-sync-tls-attempt-deadline attempt) (current-time))
      (efrit-sync-tls--fail attempt (list 'efrit-sync-protocol-error 'connect-timeout endpoint
                                          (format "no connection in %s s" efrit-sync-tls-connect-seconds)))))))

(defun efrit-sync-tls--sentinel (attempt process event)
  "The connect stage of ATTEMPT ended: `open' starts the handshake, anything else fails.
Emacs reports a refused or unreachable host here as `failed with code N'."
  (cond
   ((efrit-sync-tls-attempt-done attempt) nil)
   ((string-prefix-p "open" event) (efrit-sync-tls--verify attempt process))
   (t (efrit-sync-tls--fail attempt (list 'efrit-sync-protocol-error 'connect
                                          (efrit-sync-tls-attempt-endpoint attempt)
                                          (format "connection failed: %s" (string-trim event)))))))

(defun efrit-sync-tls--verify (attempt process)
  "PROCESS is connected: negotiate TLS, check the pin, hand PROCESS to ON-OPEN.
The handshake is synchronous on the connected socket (a few round
trips); see the commentary for why Emacs's asynchronous TLS is not
used.  Every failure deletes PROCESS before ON-FAIL hears of it."
  (let* ((endpoint (efrit-sync-tls-attempt-endpoint attempt))
         (verified
          (condition-case err
              (progn
                (gnutls-negotiate :process process :type 'gnutls-x509pki
                                  :hostname (puny-encode-domain (efrit-sync-tls-attempt-host attempt)))
                (let ((fp (efrit-sync-tls-peer-fingerprint process)))
                  (efrit-log 'info "efrit-sync: TLS to %s, certificate %s… (%s)" endpoint (substring fp 0 8)
                             (efrit-sync-tls-check-pin endpoint fp (efrit-sync-tls-attempt-prefix attempt))))
                t)
            (error (efrit-sync-tls--fail attempt err) nil))))
    (when verified
      (efrit-sync-tls--settle attempt)
      (when-let* ((fn (efrit-sync-tls-attempt-on-open attempt)))
        (funcall fn process)))))

(provide 'efrit-sync-tls)

;;; efrit-sync-tls.el ends here
