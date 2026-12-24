;;; test-sync-tls.el --- efrit-sync TLS transport: certificate, pins, codes -*- lexical-binding: t; -*-

;;; Commentary:

;; The sandbox Emacs has no GnuTLS, so the connection itself is not
;; opened here; what is tested is everything around it: the pairing
;; code that carries the endpoint and the certificate prefix, the
;; fingerprint computed from PEM (against openssl's own), the pin
;; store and its decisions, the socat command line and the refusal to
;; bind every interface, and the peer-side fingerprint check with the
;; socket a pipe process and `gnutls-negotiate' and
;; `gnutls-peer-status' stubbed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sync-tls)
(require 'efrit-sync-host)
(require 'efrit-sync-peer)

(defmacro test-tls--isolated (&rest body)
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-tls-" t))
          (efrit-sync-tls--pins nil) (efrit-sync-tls--pins-loaded nil)
          (efrit-sync-tls--listener nil)
          (efrit-sync-tls-bind nil))
     (unwind-protect (progn ,@body)
       (efrit-sync-tls-stop-listener)
       (delete-directory efrit-data-directory t))))

(ert-deftest test-sync-tls-pairing-code-carries-endpoint-and-prefix ()
  "CODE@HOST:PORT#PREFIX round-trips, IPv6 in brackets; a plain code parses to nil."
  (should (equal (efrit-sync-tls-parse-pairing-code "EFRIT-ABCDE-FGHJK@10.0.0.5:7865#0123456789abcdef")
                 '(:code "EFRIT-ABCDE-FGHJK" :host "10.0.0.5" :port 7865 :prefix "0123456789abcdef")))
  (should (equal (plist-get (efrit-sync-tls-parse-pairing-code "EFRIT-ABCDE-FGHJK@[fd00::1]:7865#ABCDEF") :host) "fd00::1"))
  (should (equal (plist-get (efrit-sync-tls-parse-pairing-code "EFRIT-ABCDE-FGHJK@[fd00::1]:7865#ABCDEF") :prefix) "abcdef"))
  (should-not (efrit-sync-tls-parse-pairing-code "EFRIT-ABCDE-FGHJK"))
  (should-not (efrit-sync-tls-parse-pairing-code "EFRIT-ABCDE-FGHJK@host"))
  (should (equal (efrit-sync-peer--parse-tls-host "tls:box.example:7865") '("box.example" 7865 nil)))
  (should (equal (efrit-sync-peer--parse-tls-host "tls:[::1]:1") '("::1" 1 nil)))
  (should-error (efrit-sync-peer--parse-tls-host "tls:box") :type 'user-error))

(ert-deftest test-sync-tls-certificate-made-once-and-fingerprint-matches-openssl ()
  "The host makes an EC certificate once (key 0600); our PEM fingerprint is
openssl's SHA-256 one; the pairing code shows its first 16 hex digits."
  (skip-unless (executable-find "openssl"))
  (test-tls--isolated
    (let ((cert (efrit-sync-tls-ensure-certificate)))
      (should (file-exists-p cert))
      (should (= #o600 (file-modes (efrit-sync-tls-key-file))))
      (let ((mtime (file-attribute-modification-time (file-attributes cert))))
        (efrit-sync-tls-ensure-certificate)
        (should (equal mtime (file-attribute-modification-time (file-attributes cert)))))
      (let* ((ours (efrit-sync-tls-certificate-fingerprint))
             (theirs (with-temp-buffer
                       (call-process "openssl" nil t nil "x509" "-in" cert "-noout" "-fingerprint" "-sha256")
                       (downcase (replace-regexp-in-string ":" "" (cadr (split-string (string-trim (buffer-string)) "=")))))))
        (should (equal ours theirs))
        (should (= 64 (length ours)))
        (let ((efrit-sync-tls-bind "127.0.0.1") (efrit-sync-tls-port 7865))
          (should (equal (efrit-sync-tls-pairing-code "EFRIT-AAAAA-BBBBB" nil)
                         (format "EFRIT-AAAAA-BBBBB@127.0.0.1:7865#%s" (substring ours 0 16)))))))))

(ert-deftest test-sync-tls-pins-decide-new-pinned-changed ()
  "No pin + matching prefix pins and says `new'; the same cert later is
`pinned'; another cert is refused; no pin and no prefix is refused;
a wrong prefix is refused; the pin file is 0600 and reloads."
  (test-tls--isolated
    (let ((fp1 (make-string 64 ?a)) (fp2 (make-string 64 ?b)))
      (should-error (efrit-sync-tls-check-pin "h:1" fp1) :type 'efrit-sync-protocol-error)
      (should-error (efrit-sync-tls-check-pin "h:1" fp1 "bbbb") :type 'efrit-sync-protocol-error)
      (should (eq 'new (efrit-sync-tls-check-pin "h:1" fp1 "AAAAAAAA")))
      (should (= #o600 (file-modes (efrit-sync-tls-pins-file))))
      (should (eq 'pinned (efrit-sync-tls-check-pin "h:1" fp1)))
      ;; a prefix is ignored once pinned: the pin decides
      (should (eq 'pinned (efrit-sync-tls-check-pin "h:1" fp1 "bbbb")))
      (should-error (efrit-sync-tls-check-pin "h:1" fp2 "bbbb") :type 'efrit-sync-protocol-error)
      ;; reload from disk
      (setq efrit-sync-tls--pins nil efrit-sync-tls--pins-loaded nil)
      (should (equal fp1 (efrit-sync-tls-pin "h:1")))
      (efrit-sync-tls-forget-pin "h:1")
      (should-not (efrit-sync-tls-pin "h:1"))
      (setq efrit-sync-tls--pins nil efrit-sync-tls--pins-loaded nil)
      (should-not (efrit-sync-tls-pin "h:1")))))

(ert-deftest test-sync-tls-listener-command-and-bind-refusal ()
  "The socat argv has no shell, binds the named address only, and every-interface binds are refused."
  (test-tls--isolated
    (let ((cmd (efrit-sync-tls-listener-command "10.1.2.3" 7865 "/c.pem" "/k.pem" "/tmp/h.sock")))
      (should (equal "socat" (car cmd)))
      (should (= 3 (length cmd)))
      (should (string-prefix-p "openssl-listen:7865,bind=10.1.2.3," (nth 1 cmd)))
      (should (string-search "verify=0" (nth 1 cmd)))
      (should (string-search "cert=/c.pem,key=/k.pem" (nth 1 cmd)))
      (should-not (string-search "pf=ip6" (nth 1 cmd)))
      (should (equal "UNIX-CONNECT:/tmp/h.sock" (nth 2 cmd))))
    (should (string-search "pf=ip6" (nth 1 (efrit-sync-tls-listener-command "fd00::1" 1 "c" "k" "s"))))
    (dolist (bad '("0.0.0.0" "::" "*" "" nil))
      (should-not (efrit-sync-tls-bind-allowed-p bad)))
    (should (efrit-sync-tls-bind-allowed-p "127.0.0.1"))
    (let ((efrit-sync-tls-bind "0.0.0.0"))
      (should-error (efrit-sync-tls-start-listener "/tmp/x.sock") :type 'error))
    (let ((efrit-sync-tls-bind nil))
      (should-not (efrit-sync-tls-start-listener "/tmp/x.sock")))))

(ert-deftest test-sync-tls-listener-fronts-the-host-socket ()
  "With socat and openssl present: the host mode starts the TLS listener on
the loopback; a TLS client (socat) reaching it gets the host's first
handshake behaviour (a hello is answered with a challenge).  Emacs's
own TLS client is not available in this build."
  (skip-unless (and (executable-find "socat") (executable-find "openssl")))
  (test-tls--isolated
    (let* ((efrit-sync-auth--devices nil) (efrit-sync-auth--devices-loaded nil)
           (efrit-sync-auth--pairings nil)
           (efrit-sync-host--peers nil)
           (efrit-sync-tls-bind "127.0.0.1")
           (efrit-sync-tls-port (+ 20000 (random 20000)))
           (key "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB test"))
      (efrit-sync-auth-directory)
      (with-temp-file (efrit-sync-auth-key-file) (insert "fake"))
      (with-temp-file (concat (efrit-sync-auth-key-file) ".pub") (insert key "\n"))
      (unwind-protect
          (progn
            (efrit-sync-host-mode 1)
            (should (process-live-p efrit-sync-tls--listener))
            ;; the pairing code names the endpoint and the certificate
            (let ((code (efrit-sync-pair '("session:read"))))
              (should (efrit-sync-tls-parse-pairing-code code))
              (should (equal efrit-sync-tls-port (plist-get (efrit-sync-tls-parse-pairing-code code) :port))))
            ;; a raw TLS client (socat, asynchronous so the host's own
            ;; process filter runs meanwhile) sends a hello frame; the
            ;; host answers with a challenge through the TLS listener
            (let* ((hello (efrit-sync-wire-encode
                           (efrit-sync-wire-frame "hello" "protocol" efrit-sync-protocol-version
                                                  "device" (efrit-sync-auth-fingerprint key) "key" key
                                                  "nonce" (base64-encode-string (make-string 32 ?x) t))))
                   (got "")
                   (client nil) (tries 0))
              (while (and (< tries 10) (not (string-search "challenge" got)))
                (cl-incf tries)
                (setq got "")
                (setq client (make-process :name "efrit-tls-client" :noquery t :coding 'binary
                                           :command (list "socat" "-T" "3" "-"
                                                          (format "openssl:127.0.0.1:%d,verify=0" efrit-sync-tls-port))
                                           :filter (lambda (_p bytes) (setq got (concat got bytes)))))
                (process-send-string client hello)
                ;; socat forwards stdin in blocks: the EOF flushes the
                ;; frame; its TLS side stays up until the timeout
                (process-send-eof client)
                (let ((deadline (time-add (current-time) 3)))
                  (while (and (not (string-search "challenge" got)) (time-less-p (current-time) deadline))
                    (accept-process-output nil 0.05)))
                (when (process-live-p client) (delete-process client)))
              (should (string-search "challenge" got))
              (let ((frames (with-temp-buffer (efrit-sync-wire-feed (current-buffer) got))))
                (should (equal "challenge" (efrit-sync-wire-type (car frames))))
                (should (equal (efrit-sync-host-id) (efrit-sync-wire-get (car frames) "host"))))))
        (efrit-sync-host-mode -1)
        (should-not efrit-sync-tls--listener)))))

(defun test-tls--open (host port prefix)
  "Run `efrit-sync-tls-open' to its outcome with the socket's `open' event fed by hand.
Returns (PROCESS . OUTCOME): OUTCOME is (open . PROCESS) or (fail . ERR)."
  (let ((outcome nil))
    (let ((process (efrit-sync-tls-open host port :prefix prefix
                                        :on-open (lambda (p) (setq outcome (cons 'open p)))
                                        :on-fail (lambda (err) (setq outcome (cons 'fail err))))))
      (should-not outcome)
      (funcall (process-sentinel process) process "open\n")
      (cons process outcome))))

(ert-deftest test-sync-tls-open-checks-the-pin-with-the-peer-certificate ()
  "`efrit-sync-tls-open' reads the peer certificate from `gnutls-peer-status',
pins it on the first connection with the code's prefix, and closes the
connection when the certificate is not the pinned one.  The socket is
a pipe process; its `open' event is fed by hand."
  (test-tls--isolated
    (let* ((pem (concat "-----BEGIN CERTIFICATE-----\n" (base64-encode-string "fake der bytes 1") "\n-----END CERTIFICATE-----\n"))
           (pem2 (concat "-----BEGIN CERTIFICATE-----\n" (base64-encode-string "fake der bytes 2") "\n-----END CERTIFICATE-----\n"))
           (fp (secure-hash 'sha256 "fake der bytes 1"))
           (served pem) (deleted nil)
           (real-delete-process (symbol-function 'delete-process)))
      (cl-letf (((symbol-function 'gnutls-available-p) (lambda () t))
                ((symbol-function 'make-network-process)
                 (lambda (&rest args)
                   (make-pipe-process :name (plist-get args :name) :noquery t :sentinel (plist-get args :sentinel))))
                ((symbol-function 'gnutls-negotiate) (lambda (&rest args) (plist-get args :process)))
                ((symbol-function 'gnutls-peer-status)
                 (lambda (_p) (list :certificate (list :pem served))))
                ((symbol-function 'delete-process)
                 (lambda (p) (setq deleted t) (funcall real-delete-process p))))
        (pcase-let ((`(,p . ,outcome) (test-tls--open "box" 7865 (substring fp 0 16))))
          (should (equal outcome (cons 'open p)))
          (should (process-live-p p))
          (should (equal fp (efrit-sync-tls-pin "box:7865")))
          (funcall real-delete-process p))
        ;; same certificate again: fine, no prefix needed
        (pcase-let ((`(,p . ,outcome) (test-tls--open "box" 7865 nil)))
          (should (equal outcome (cons 'open p)))
          (funcall real-delete-process p))
        ;; another certificate: refused and the process closed
        (setq served pem2 deleted nil)
        (pcase-let ((`(,_p . ,outcome) (test-tls--open "box" 7865 nil)))
          (should (eq 'fail (car outcome)))
          (should (eq 'efrit-sync-protocol-error (car (cdr outcome))))
          (should (eq 'certificate-changed (cadr (cdr outcome))))
          (should deleted))))))

(provide 'test-sync-tls)
;;; test-sync-tls.el ends here
