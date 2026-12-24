;;; test-sync-auth.el --- efrit-sync devices, pairing, handshake -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'efrit-sync-auth)
(require 'efrit-sync-wire)

(defmacro test-sa--with-fresh-state (&rest body)
  "Run BODY with a throwaway data directory and no loaded devices.
Signing and verifying are stubbed: the \"signature\" is a SHA-256 of
the transcript tagged with the signer's key, so a wrong transcript, a
wrong key or a tampered signature all fail, and no ssh-keygen runs."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-sa-" t))
          (efrit-sync-auth--devices nil)
          (efrit-sync-auth--devices-loaded nil)
          (efrit-sync-auth--pairings nil)
          (test-sa--key "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB device")
          ;; the record keeps the key's type and blob, not the comment:
          ;; the verifier sees the two tokens, so the signer tags with them
          (efrit-sync-auth-sign-function
           (lambda (message) (concat "SIG:" (efrit-sync-auth-key-tokens test-sa--key) ":" (secure-hash 'sha256 message))))
          (efrit-sync-auth-verify-function
           (lambda (message signature _identity key)
             (equal signature (concat "SIG:" key ":" (secure-hash 'sha256 message))))))
     (unwind-protect
         ;; the device key: a fake .pub so `efrit-sync-auth-public-key' answers
         (progn
           (efrit-sync-auth-directory)
           (with-temp-file (efrit-sync-auth-key-file) (insert "fake private"))
           (with-temp-file (concat (efrit-sync-auth-key-file) ".pub") (insert test-sa--key "\n"))
           ,@body)
       (delete-directory efrit-data-directory t))))

(defun test-sa--roundtrip (frame)
  "FRAME through the wire and back, as the other side sees it."
  (car (let ((inbox (generate-new-buffer " *sa*")))
         (unwind-protect (efrit-sync-wire-feed inbox (efrit-sync-wire-encode frame))
           (kill-buffer inbox)))))

(defun test-sa--run (host-id &optional code label)
  "Drive a full handshake between a device (with CODE to pair) and a host.
Returns (HOST-STATUS CLIENT-STATUS HOST-HS CLIENT-HS)."
  (let* ((host (efrit-sync-auth-host-handshake host-id))
         (client (efrit-sync-auth-client-handshake code label))
         (hello (test-sa--roundtrip (efrit-sync-auth-client-hello client)))
         (h1 (efrit-sync-auth-host-step host hello))
         (hstatus (cdr h1)) (cstatus 'continue))
    (when (eq hstatus 'continue)
      (let* ((c1 (efrit-sync-auth-client-step client (test-sa--roundtrip (car h1)))))
        (setq cstatus (cdr c1))
        (when (and (eq cstatus 'continue) (car c1))
          (let ((h2 (efrit-sync-auth-host-step host (test-sa--roundtrip (car c1)))))
            (setq hstatus (cdr h2))
            (when (car h2)
              (setq cstatus (cdr (efrit-sync-auth-client-step client (test-sa--roundtrip (car h2))))))))))
    (list hstatus cstatus host client)))

(ert-deftest test-sync-auth-fingerprint-and-constant-time-compare ()
  (should (string-prefix-p "SHA256:" (efrit-sync-auth-fingerprint "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB x")))
  ;; 43 chars of base64 without padding, as OpenSSH prints
  (should (= (+ 7 43) (length (efrit-sync-auth-fingerprint "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB x"))))
  (should (efrit-sync-auth-ct-equal "abc" "abc"))
  (should-not (efrit-sync-auth-ct-equal "abc" "abd"))
  (should-not (efrit-sync-auth-ct-equal "abc" "ab"))
  (should (= 32 (length (efrit-sync-auth-random-bytes 32))))
  (should-not (equal (efrit-sync-auth-random-bytes 16) (efrit-sync-auth-random-bytes 16))))

(ert-deftest test-sync-auth-pairing-then-handshake ()
  "A device with a valid code pairs and is welcomed with the code's scopes;
the code is spent; the next connection needs no code; a device without
a record and without a code is refused; an expired code is refused;
a wrong code is refused and leaves the right code usable."
  (test-sa--with-fresh-state
    ;; unknown, no code
    (pcase-let ((`(,h ,c ,_ ,_) (test-sa--run "SHA256:host")))
      (should (eq h 'failed)) (should (eq c 'failed)))
    (should-not (efrit-sync-auth-devices))
    ;; wrong code: refused, nothing recorded
    (let ((good (efrit-sync-pairing-new '("session:read" "session:approve"))))
      (should (string-match-p "\\`EFRIT-[0-9A-HJKMNP-TV-Z]\\{5\\}-[0-9A-HJKMNP-TV-Z]\\{5\\}\\'" good))
      (pcase-let ((`(,h ,c ,_ ,_) (test-sa--run "SHA256:host" "EFRIT-WRONG-CODE0" "lap")))
        (should (eq h 'failed)) (should (eq c 'failed)))
      (should-not (efrit-sync-auth-devices))
      (should (equal (list good) (efrit-sync-pairing-open-codes)))
      ;; the right code pairs; scopes are the code's; label recorded
      (pcase-let ((`(,h ,c ,host ,client) (test-sa--run "SHA256:host" good "laptop emacs")))
        (should (eq h 'done)) (should (eq c 'done))
        (should (equal '("session:read" "session:approve")
                       (efrit-sync-auth-device-scopes (efrit-sync-handshake-record host))))
        (should (equal '("session:read" "session:approve") (efrit-sync-client-handshake-scopes client)))
        (should (equal "SHA256:host" (efrit-sync-client-handshake-host-id client)))
        (should (equal "laptop emacs" (alist-get 'label (efrit-sync-handshake-record host)))))
      ;; spent
      (should-not (efrit-sync-pairing-open-codes))
      ;; the record persisted: reload from disk
      (setq efrit-sync-auth--devices-loaded nil efrit-sync-auth--devices nil)
      (should (= 1 (length (efrit-sync-auth-devices))))
      (should (file-exists-p (expand-file-name "sync/devices.json" efrit-data-directory)))
      (should (= #o600 (file-modes (expand-file-name "sync/devices.json" efrit-data-directory))))
      ;; next time: no code needed
      (pcase-let ((`(,h ,c ,_ ,_) (test-sa--run "SHA256:host")))
        (should (eq h 'done)) (should (eq c 'done)))
      ;; last-seen recorded
      (should (stringp (alist-get 'last-seen (car (efrit-sync-auth-devices))))))
    ;; expired code
    (let ((efrit-sync-pairing-ttl-seconds -1))
      (efrit-sync-pairing-new '("session:read"))
      (should-not (efrit-sync-pairing-open-codes)))))

(ert-deftest test-sync-auth-signature-host-binding-and-revocation ()
  "The signed transcript binds both nonces and the host id: a signature
replayed against another host fails; a tampered signature fails; a
revoked device is refused and may re-pair; scope checks read the record."
  (test-sa--with-fresh-state
    (let ((code (efrit-sync-pairing-new '("session:read" "session:drive" "session:approve"))))
      (pcase-let ((`(,h ,_ ,host ,_) (test-sa--run "SHA256:hostA" code)))
        (should (eq h 'done))
        (let ((record (efrit-sync-handshake-record host)))
          (should (efrit-sync-auth-allowed-p record "session:drive"))
          (should-not (efrit-sync-auth-allowed-p record "host:admin"))
          (should-not (efrit-sync-auth-allowed-p record "buffer:write")))))
    ;; replay: capture the auth frame for host A, present it to host B
    (let* ((hostA (efrit-sync-auth-host-handshake "SHA256:hostA"))
           (client (efrit-sync-auth-client-handshake))
           (hello (test-sa--roundtrip (efrit-sync-auth-client-hello client)))
           (chalA (test-sa--roundtrip (car (efrit-sync-auth-host-step hostA hello))))
           (auth (car (efrit-sync-auth-client-step client chalA)))
           (hostB (efrit-sync-auth-host-handshake "SHA256:hostB")))
      ;; hostB gives its own challenge (different nonce + id); the old auth does not verify
      (efrit-sync-auth-host-step hostB hello)
      (should (eq 'failed (cdr (efrit-sync-auth-host-step hostB (test-sa--roundtrip auth)))))
      ;; and a tampered signature fails on hostA itself
      (let ((bad (copy-alist (test-sa--roundtrip auth))))
        (setf (alist-get 'sig bad) (concat (alist-get 'sig bad) "x"))
        (should (eq 'failed (cdr (efrit-sync-auth-host-step hostA bad))))))
    ;; revoke: refused; re-pair with a new code works and replaces the record
    (let ((id (alist-get 'id (car (efrit-sync-auth-devices)))))
      (should (efrit-sync-auth-revoke-device id))
      (should-not (efrit-sync-auth-allowed-p (efrit-sync-auth-device id) "session:read"))
      (pcase-let ((`(,h ,_ ,_ ,_) (test-sa--run "SHA256:hostA")))
        (should (eq h 'failed)))
      (let ((code (efrit-sync-pairing-new '("session:read"))))
        (pcase-let ((`(,h ,_ ,host ,_) (test-sa--run "SHA256:hostA" code)))
          (should (eq h 'done))
          (should (equal '("session:read") (efrit-sync-auth-device-scopes (efrit-sync-handshake-record host))))))
      (should (= 1 (length (efrit-sync-auth-devices)))))))

(ert-deftest test-sync-auth-protocol-mismatch-and-garbage ()
  "A hello with another protocol, a device id that is not its key's
fingerprint, or a frame of the wrong type at any step ends in bye."
  (test-sa--with-fresh-state
    (let ((host (efrit-sync-auth-host-handshake "SHA256:h")))
      (should (eq 'failed (cdr (efrit-sync-auth-host-step host (efrit-sync-wire-frame "hello" "protocol" 99 "device" "x" "key" "y" "nonce" "AA=="))))))
    (let ((host (efrit-sync-auth-host-handshake "SHA256:h")))
      (should (eq 'failed (cdr (efrit-sync-auth-host-step host (efrit-sync-wire-frame "hello" "protocol" 1 "device" "SHA256:lie" "key" test-sa--key "nonce" "AA=="))))))
    (let ((host (efrit-sync-auth-host-handshake "SHA256:h")))
      (should (eq 'failed (cdr (efrit-sync-auth-host-step host (efrit-sync-wire-frame "event" "ev" "note"))))))
    ;; the client refuses a bye and a wrong frame too
    (let ((client (efrit-sync-auth-client-handshake)))
      (efrit-sync-auth-client-hello client)
      (should (eq 'failed (cdr (efrit-sync-auth-client-step client (efrit-sync-wire-frame "bye" "reason" "no"))))))))

(ert-deftest test-sync-auth-real-ssh-keygen-signs-and-verifies ()
  "With OpenSSH 8.1+ present: a real key is made, a real signature
verifies, a tampered transcript does not.  Skipped without ssh-keygen -Y."
  (skip-unless (and (executable-find "ssh-keygen")
                    (with-temp-buffer
                      (call-process "ssh" nil t nil "-V")
                      (string-match-p "OpenSSH_\\(8\\.[1-9]\\|9\\|[1-9][0-9]\\)" (buffer-string)))))
  (let ((efrit-data-directory (make-temp-file "efrit-sa-real-" t))
        (efrit-sync-auth--devices nil) (efrit-sync-auth--devices-loaded nil))
    (unwind-protect
        (let* ((pub (efrit-sync-auth-ensure-key))
               (id (efrit-sync-auth-device-id))
               (msg (efrit-sync-auth-transcript (efrit-sync-auth-random-bytes 32) (efrit-sync-auth-random-bytes 32) "SHA256:h"))
               (sig (funcall efrit-sync-auth-sign-function msg)))
          (should (string-prefix-p "ssh-ed25519 " pub))
          (should (string-prefix-p "SHA256:" id))
          (should (= #o600 (file-modes (efrit-sync-auth-key-file))))
          (should (string-match-p "BEGIN SSH SIGNATURE" sig))
          (should (funcall efrit-sync-auth-verify-function msg sig (user-login-name) pub))
          (should-not (funcall efrit-sync-auth-verify-function (concat msg "x") sig (user-login-name) pub))
          ;; our fingerprint matches ssh-keygen's
          (with-temp-buffer
            (call-process "ssh-keygen" nil t nil "-l" "-f" (concat (efrit-sync-auth-key-file) ".pub"))
            (should (string-match-p (regexp-quote id) (buffer-string)))))
      (delete-directory efrit-data-directory t))))

(provide 'test-sync-auth)
;;; test-sync-auth.el ends here
