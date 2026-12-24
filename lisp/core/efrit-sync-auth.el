;;; efrit-sync-auth.el --- Devices, pairing and the handshake for efrit-sync -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, comm

;;; Commentary:

;; Who may connect to a host, and how it is proved.
;;
;; A DEVICE is one Emacs with one Ed25519 key pair, made on first use
;; under `efrit-data-directory'/sync/ by `ssh-keygen'.  Its id is the
;; key's SHA256 fingerprint.  The host keeps the devices it knows in
;; sync/devices.json: label, identity (the person; one identity until
;; colleagues arrive), scopes, when it was paired and last seen,
;; whether it was revoked.
;;
;; PAIRING adds a device once: the host shows a one-time code with a
;; five-minute life; the device proves it has the code with an HMAC
;; over the transcript (host fingerprint, device public key, the
;; host's nonce), never by sending the code.  The compare is
;; constant-time; a code is spent on first use, right or wrong.
;;
;; The HANDSHAKE runs on every connection: hello (device id, nonce),
;; challenge (host nonce, host id), auth (a signature over a fixed
;; prefix and both nonces and the host id, by the device key), then
;; welcome with the device's scopes, or bye.  Signatures are made and
;; checked by `ssh-keygen -Y' (OpenSSH 8.1+): no new dependency, and
;; the keys are plain SSH keys the user can inspect.  Both calls sit
;; behind `efrit-sync-auth-sign-function' and
;; `efrit-sync-auth-verify-function' so the test suite runs the state
;; machine without a shell.
;;
;; SCOPES are strings on the device record.  The host checks them per
;; message type (`efrit-sync-auth-allowed-p'); a peer never states
;; its own.  Approve and drive are separate scopes on purpose: a lost
;; device that may approve must not be able to start turns.
;;
;; Revocation rewrites devices.json and the allowed_signers file; the
;; host then closes that device's live connections.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'hmac-def)
(require 'efrit-log)
(require 'efrit-config)
(require 'efrit-sync-wire)

;;;; Files

(defun efrit-sync-auth-directory ()
  "The sync state directory, created 0700."
  (let ((dir (expand-file-name "sync" efrit-data-directory)))
    (unless (file-directory-p dir)
      (with-file-modes #o700 (make-directory dir t)))
    dir))

(defun efrit-sync-auth--file (name)
  (expand-file-name name (efrit-sync-auth-directory)))

;;;; Random bytes

(defun efrit-sync-auth-random-bytes (n)
  "N bytes from the system's random source as a unibyte string.
`random' is not a secret source (crdt.el's challenge came from it).
`insert-file-contents' cannot read a range of a device, so the bytes
come through `head -c' on /dev/urandom; on Windows (no such device)
`ssh-keygen' would be missing too, so efrit-sync is Unix-only."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'binary))
      (unless (and (zerop (call-process "head" nil t nil "-c" (number-to-string n) "/dev/urandom"))
                   (= (buffer-size) n))
        (error "efrit-sync: cannot read %d random bytes" n)))
    (buffer-string)))

(defun efrit-sync-auth--hex (bytes)
  (mapconcat (lambda (b) (format "%02x" b)) bytes ""))

;;;; The device key

(defcustom efrit-sync-ssh-keygen "ssh-keygen"
  "The ssh-keygen program; OpenSSH 8.1 or later for -Y sign/verify."
  :type 'string
  :group 'efrit-sync)

(defconst efrit-sync-auth-namespace "efrit-sync"
  "The -n namespace of every signature; a key signs nothing else under it.")

(defun efrit-sync-auth-key-file ()
  "The device's private key file; the public key is this plus .pub."
  (efrit-sync-auth--file "device_ed25519"))

(defun efrit-sync-auth-ensure-key ()
  "Make the device key if it does not exist.  Returns the public key line."
  (let ((key (efrit-sync-auth-key-file)))
    (unless (file-exists-p key)
      (with-temp-buffer
        (unless (zerop (call-process efrit-sync-ssh-keygen nil t nil
                                     "-q" "-t" "ed25519" "-N" "" "-C"
                                     (format "efrit-sync %s" (system-name)) "-f" key))
          (error "efrit-sync: ssh-keygen failed: %s" (string-trim (buffer-string)))))
      (set-file-modes key #o600))
    (efrit-sync-auth-public-key)))

(defun efrit-sync-auth-public-key ()
  "The device's public key line (type, base64, comment), or nil before `efrit-sync-auth-ensure-key'."
  (let ((pub (concat (efrit-sync-auth-key-file) ".pub")))
    (when (file-exists-p pub)
      (with-temp-buffer
        (insert-file-contents pub)
        (string-trim (buffer-string))))))

(defun efrit-sync-auth-fingerprint (public-key-line)
  "SHA256:… fingerprint of PUBLIC-KEY-LINE, computed here (no ssh-keygen -l).
The fingerprint is the base64 (no padding) of the SHA-256 of the
decoded key blob, as OpenSSH prints it."
  (let* ((blob (nth 1 (split-string public-key-line)))
         (bytes (base64-decode-string blob))
         (hash (secure-hash 'sha256 bytes nil nil t)))
    (concat "SHA256:" (string-trim-right (base64-encode-string hash t) "="))))

(defconst efrit-sync-auth-key-line-max 512
  "Longest public key line a peer may present: an ed25519 line is 80 bytes plus a comment.")

(defun efrit-sync-auth-key-line-p (line)
  "Non-nil when LINE is one ed25519 public key line: type, base64 blob, optional comment.
What a peer sends in `hello' ends up in the allowed_signers file that
`ssh-keygen -Y verify' reads as policy, one key per line: a second
line inside the string would be a second key for the same identity."
  (and (stringp line)
       (<= (length line) efrit-sync-auth-key-line-max)
       (string-match-p "\\`ssh-ed25519 [A-Za-z0-9+/=]+\\( [^\n]*\\)?\\'" line)
       t))

(defun efrit-sync-auth-key-tokens (public-key-line)
  "PUBLIC-KEY-LINE without its comment: the type and the blob."
  (string-join (seq-take (split-string public-key-line " " t) 2) " "))

(defun efrit-sync-auth-device-id ()
  "This device's id: the fingerprint of its key."
  (efrit-sync-auth-fingerprint (efrit-sync-auth-ensure-key)))

;;;; Signing (behind functions the tests stub)

(defun efrit-sync-auth--ssh-sign (message)
  "Sign MESSAGE (a unibyte string) with the device key; the signature armor as a string."
  (let ((dir (make-temp-file "efrit-sync-sign-" t)))
    (unwind-protect
        (let ((msg (expand-file-name "m" dir)))
          (with-temp-file msg (set-buffer-multibyte nil) (insert message))
          (with-temp-buffer
            (unless (zerop (call-process efrit-sync-ssh-keygen nil t nil
                                         "-Y" "sign" "-n" efrit-sync-auth-namespace
                                         "-f" (efrit-sync-auth-key-file) msg))
              (error "efrit-sync: signing failed: %s" (string-trim (buffer-string)))))
          (with-temp-buffer
            (insert-file-contents (concat msg ".sig"))
            (buffer-string)))
      (delete-directory dir t))))

(defun efrit-sync-auth--ssh-verify (message signature identity public-key-line)
  "Non-nil when SIGNATURE over MESSAGE is by PUBLIC-KEY-LINE under IDENTITY."
  (let ((dir (make-temp-file "efrit-sync-verify-" t)))
    (unwind-protect
        (let ((sig (expand-file-name "s" dir))
              (allowed (expand-file-name "allowed" dir))
              (msg (expand-file-name "m" dir)))
          (with-temp-file sig (insert signature))
          (with-temp-file allowed (insert identity " " public-key-line "\n"))
          (with-temp-file msg (set-buffer-multibyte nil) (insert message))
          (zerop (call-process efrit-sync-ssh-keygen msg nil nil
                               "-Y" "verify" "-n" efrit-sync-auth-namespace
                               "-f" allowed "-I" identity "-s" sig)))
      (delete-directory dir t))))

(defvar efrit-sync-auth-sign-function #'efrit-sync-auth--ssh-sign
  "(MESSAGE) → signature string, by this device's key.  Tests stub it.")

(defvar efrit-sync-auth-verify-function #'efrit-sync-auth--ssh-verify
  "(MESSAGE SIGNATURE IDENTITY PUBLIC-KEY-LINE) → non-nil when valid.  Tests stub it.")

;;;; Constant-time compare

(defun efrit-sync-auth-ct-equal (a b)
  "Non-nil when strings A and B are equal, in time that depends on their length only."
  (and (= (length a) (length b))
       (let ((acc 0))
         (dotimes (i (length a))
           (setq acc (logior acc (logxor (aref a i) (aref b i)))))
         (zerop acc))))

;;;; Devices

(defconst efrit-sync-scopes
  '("session:read" "session:drive" "session:propose" "session:approve" "buffer:read" "buffer:write" "host:admin")
  "Every scope.  A device record's scopes are a subset.
`session:propose' is `session:drive' for someone else: the line goes
into the host's transcript as a proposal the host's user sends or
drops, instead of running at once.")

(defvar efrit-sync-auth--devices nil
  "The device records loaded from devices.json: list of alists with
string keys id, key, label, identity, scopes (list), paired, last-seen, revoked.")

(defvar efrit-sync-auth--devices-loaded nil)

(defun efrit-sync-auth--devices-file () (efrit-sync-auth--file "devices.json"))

(defun efrit-sync-auth-devices ()
  "The device records, loading them once."
  (unless efrit-sync-auth--devices-loaded
    (setq efrit-sync-auth--devices
          (let ((file (efrit-sync-auth--devices-file)))
            (when (file-exists-p file)
              (with-temp-buffer
                (insert-file-contents file)
                (append (json-parse-string (buffer-string) :object-type 'alist :array-type 'list
                                           :null-object nil :false-object nil)
                        nil))))
          efrit-sync-auth--devices-loaded t))
  efrit-sync-auth--devices)

(defun efrit-sync-auth--record-json (record)
  "RECORD with its list-valued fields as vectors, as `json-serialize' wants."
  (mapcar (lambda (cell)
            (if (and (listp (cdr cell)) (cdr cell) (not (consp (cadr cell))))
                (cons (car cell) (vconcat (cdr cell)))
              cell))
          record))

(defun efrit-sync-auth--save-devices ()
  "Write devices.json (0600) from the records."
  (let ((file (efrit-sync-auth--devices-file)))
    (with-file-modes #o600
      (with-temp-file file
        (insert (json-serialize (vconcat (mapcar #'efrit-sync-auth--record-json efrit-sync-auth--devices))))))
    (set-file-modes file #o600)))

(defun efrit-sync-auth-device (id)
  "The record of device ID, or nil."
  (cl-find id (efrit-sync-auth-devices) :key (lambda (d) (alist-get 'id d)) :test #'equal))

(defun efrit-sync-auth-add-device (public-key-line label scopes &optional identity)
  "Record a device by PUBLIC-KEY-LINE with LABEL and SCOPES; returns its record.
IDENTITY defaults to `user-login-name'.  An existing record for the
same key is replaced (re-pairing after a revoke).  Only the key's type
and blob are kept: the comment is the peer's text, and the record's
key is written into allowed_signers files."
  (let* ((id (efrit-sync-auth-fingerprint public-key-line))
         (scopes (cl-remove-if-not (lambda (s) (member s efrit-sync-scopes)) scopes))
         ;; built with `list', not a backquote: a quoted tail is one
         ;; constant shared by every call, and `setf' on `revoked' then
         ;; marked every later record revoked at birth
         (record (list (cons 'id id) (cons 'key (efrit-sync-auth-key-tokens public-key-line)) (cons 'label label)
                       (cons 'identity (or identity (user-login-name)))
                       (cons 'scopes (vconcat scopes))
                       (cons 'paired (format-time-string "%FT%T%z"))
                       (cons 'last-seen :null) (cons 'revoked :false))))
    (efrit-sync-auth-devices)
    (setq efrit-sync-auth--devices
          (append (cl-remove id efrit-sync-auth--devices :key (lambda (d) (alist-get 'id d)) :test #'equal)
                  (list record)))
    (efrit-sync-auth--save-devices)
    record))

(defun efrit-sync-auth-device-scopes (record)
  "RECORD's scopes as a list of strings."
  (append (alist-get 'scopes record) nil))

(defun efrit-sync-auth-device-revoked-p (record)
  (eq (alist-get 'revoked record) t))

(defun efrit-sync-auth-revoke-device (id)
  "Mark device ID revoked.  Returns the record, or nil when unknown."
  (when-let* ((record (efrit-sync-auth-device id)))
    (setf (alist-get 'revoked record) t)
    (efrit-sync-auth--save-devices)
    (efrit-log 'info "efrit-sync: device %s (%s) revoked" id (alist-get 'label record))
    record))

(defun efrit-sync-auth-touch-device (id)
  "Record that device ID was seen now."
  (when-let* ((record (efrit-sync-auth-device id)))
    (setf (alist-get 'last-seen record) (format-time-string "%FT%T%z"))
    (efrit-sync-auth--save-devices)))

(defun efrit-sync-auth-allowed-p (record scope)
  "Non-nil when device RECORD holds SCOPE and is not revoked."
  (and record (not (efrit-sync-auth-device-revoked-p record))
       (member scope (efrit-sync-auth-device-scopes record)) t))

;;;; Pairing codes

(defcustom efrit-sync-pairing-ttl-seconds 300
  "How long a pairing code is good for."
  :type 'integer
  :group 'efrit-sync)

(defvar efrit-sync-auth--pairings nil
  "Open pairing codes: list of (CODE SCOPES EXPIRES IDENTITY).")

(defun efrit-sync-auth--base32 (bytes)
  "BYTES as Crockford base32 (no I, L, O, U), uppercase."
  (let ((alphabet "0123456789ABCDEFGHJKMNPQRSTVWXYZ") (out nil) (acc 0) (bits 0))
    (dotimes (i (length bytes))
      (setq acc (logior (ash acc 8) (aref bytes i)) bits (+ bits 8))
      (while (>= bits 5)
        (setq bits (- bits 5))
        (push (aref alphabet (logand (ash acc (- bits)) 31)) out)))
    (when (> bits 0) (push (aref alphabet (logand (ash acc (- 5 bits)) 31)) out))
    (concat (nreverse out))))

(defun efrit-sync-pairing-new (scopes &optional identity)
  "Open a pairing code granting SCOPES; returns the code \"EFRIT-XXXX-XXXX\".
Ten base32 characters of /dev/urandom (50 bits); good for
`efrit-sync-pairing-ttl-seconds'; spent on first use.  IDENTITY names
the person the device belongs to (default the host's own user, see
`efrit-sync-auth-add-device'); a colleague's device pairs under their
name, and everything they do is attributed to it."
  (let* ((raw (efrit-sync-auth--base32 (efrit-sync-auth-random-bytes 7)))
         (code (format "EFRIT-%s-%s" (substring raw 0 5) (substring raw 5 10))))
    (push (list code scopes (time-add (current-time) efrit-sync-pairing-ttl-seconds) identity)
          efrit-sync-auth--pairings)
    code))

(defun efrit-sync-pairing-open-codes ()
  "The codes still open: expired ones are dropped first."
  (setq efrit-sync-auth--pairings
        (cl-remove-if (lambda (p) (time-less-p (nth 2 p) (current-time))) efrit-sync-auth--pairings))
  (mapcar #'car efrit-sync-auth--pairings))

(defun efrit-sync-auth--sha256-bytes (s)
  "SHA-256 of S as 32 raw bytes."
  (secure-hash 'sha256 s nil nil t))

;; A real HMAC (RFC 2104), not hash(key||text): `hmac-def' builds it
;; from the hash and the block size.
(define-hmac-function hmac-sha256 efrit-sync-auth--sha256-bytes 64 32)

(defun efrit-sync-pairing-hmac (code host-id public-key-line nonce)
  "The pairing proof: HMAC-SHA256 keyed by CODE over the transcript, hex.
Both sides compute it; the code itself never crosses."
  (let ((transcript (concat "efrit-sync-pair-1\n" host-id "\n" public-key-line "\n" (efrit-sync-auth--hex nonce))))
    (efrit-sync-auth--hex
     (hmac-sha256 (encode-coding-string transcript 'utf-8) (encode-coding-string code 'utf-8)))))

(defun efrit-sync-pairing-check (proof host-id public-key-line nonce)
  "Spend the open code whose proof matches PROOF; return (SCOPES . IDENTITY), or nil.
Every open code is tried with a constant-time compare, and the code
that matched is removed; a code that did not match stays (a typo on
the device costs nothing), but each code is single-use once it
matched.  IDENTITY is nil for the host's own user."
  (efrit-sync-pairing-open-codes)
  (let ((hit (cl-find-if (lambda (p)
                           (efrit-sync-auth-ct-equal
                            proof (efrit-sync-pairing-hmac (car p) host-id public-key-line nonce)))
                         efrit-sync-auth--pairings)))
    (when hit
      (setq efrit-sync-auth--pairings (delq hit efrit-sync-auth--pairings))
      (cons (nth 1 hit) (nth 3 hit)))))

;;;; The handshake

(defconst efrit-sync-auth-sig-prefix "efrit-sync-1\n"
  "Domain separator in front of the signed transcript.")

(defun efrit-sync-auth-transcript (host-nonce peer-nonce host-id)
  "The bytes a device signs: prefix, both nonces, the host id."
  (encode-coding-string
   (concat efrit-sync-auth-sig-prefix (efrit-sync-auth--hex host-nonce) "\n"
           (efrit-sync-auth--hex peer-nonce) "\n" host-id "\n")
   'utf-8))

(cl-defstruct (efrit-sync-handshake (:constructor efrit-sync-handshake--make))
  "The host's side of one connection's handshake."
  (state 'hello)        ; hello → challenge-sent → done | failed
  host-id device-id device-key host-nonce peer-nonce record pairing-scopes)

(defun efrit-sync-auth-host-handshake (host-id)
  "A fresh host handshake for a connection to the host with HOST-ID."
  (efrit-sync-handshake--make :host-id host-id))

(defun efrit-sync-auth-host-step (hs frame)
  "Advance host handshake HS with FRAME (a parsed wire frame).
Returns (REPLY . STATUS): REPLY is the frame to send (an alist) or nil,
STATUS is `continue', `done' (HS's record is the authenticated
device) or `failed' (close after sending REPLY, a bye)."
  (let ((type (efrit-sync-wire-type frame)))
    (cl-flet ((bye (reason)
                (setf (efrit-sync-handshake-state hs) 'failed)
                (efrit-log 'warn "efrit-sync: handshake refused (%s)" reason)
                (cons (efrit-sync-wire-frame "bye" "reason" reason) 'failed)))
      (pcase (efrit-sync-handshake-state hs)
        ;; the device gave up (a challenge it would not sign): it closes
        ;; its socket right after, and a reply written into that is a
        ;; SIGPIPE in a batch Emacs; nothing to say to it anyway
        ((guard (equal type "bye"))
         (setf (efrit-sync-handshake-state hs) 'failed)
         (efrit-log 'info "efrit-sync: device left during the handshake (%s)" (efrit-sync-wire-get frame "reason"))
         (cons nil 'failed))
        ('hello
         (cond
          ((not (equal type "hello")) (bye "expected-hello"))
          ((not (eql (efrit-sync-wire-get frame "protocol") efrit-sync-protocol-version))
           (bye "protocol"))
          (t
           (let ((device (efrit-sync-wire-get frame "device"))
                 (key (efrit-sync-wire-get frame "key"))
                 (nonce (efrit-sync-wire-get frame "nonce")))
             (if (not (and (stringp device) (efrit-sync-auth-key-line-p key) (stringp nonce)
                           (equal device (ignore-errors (efrit-sync-auth-fingerprint key)))))
                 (bye "bad-hello")
               (setf (efrit-sync-handshake-device-id hs) device
                     (efrit-sync-handshake-device-key hs) key
                     (efrit-sync-handshake-peer-nonce hs) (ignore-errors (base64-decode-string nonce))
                     (efrit-sync-handshake-host-nonce hs) (efrit-sync-auth-random-bytes 32)
                     (efrit-sync-handshake-state hs) 'challenge-sent)
               (if (not (efrit-sync-handshake-peer-nonce hs))
                   (bye "bad-nonce")
                 (cons (efrit-sync-wire-frame "challenge"
                                              "nonce" (base64-encode-string (efrit-sync-handshake-host-nonce hs) t)
                                              "host" (efrit-sync-handshake-host-id hs)
                                              "protocol" efrit-sync-protocol-version
                                              ;; the device may pair in the same round trip
                                              "pairing" (if (efrit-sync-pairing-open-codes) t :false))
                       'continue)))))))
        ('challenge-sent
         (cond
          ((not (equal type "auth")) (bye "expected-auth"))
          (t
           (let* ((sig (efrit-sync-wire-get frame "sig"))
                  (proof (efrit-sync-wire-get frame "pair"))
                  (label (efrit-sync-wire-get frame "label"))
                  (record (efrit-sync-auth-device (efrit-sync-handshake-device-id hs))))
             ;; pairing first: a proof with an open code records the device
             (when (and (stringp proof) (or (null record) (efrit-sync-auth-device-revoked-p record)))
               (when-let* ((grant (efrit-sync-pairing-check
                                   proof (efrit-sync-handshake-host-id hs)
                                   (efrit-sync-handshake-device-key hs)
                                   (efrit-sync-handshake-host-nonce hs))))
                 (setq record (efrit-sync-auth-add-device
                               (efrit-sync-handshake-device-key hs)
                               (if (stringp label) label (efrit-sync-handshake-device-id hs))
                               (car grant) (cdr grant)))
                 (efrit-log 'info "efrit-sync: paired device %s (%s, %s) with %s"
                            (alist-get 'id record) (alist-get 'label record) (alist-get 'identity record)
                            (string-join (car grant) " "))))
             (cond
              ((null record) (bye "unknown-device"))
              ((efrit-sync-auth-device-revoked-p record) (bye "revoked"))
              ((not (stringp sig)) (bye "bad-auth"))
              ((not (funcall efrit-sync-auth-verify-function
                             (efrit-sync-auth-transcript (efrit-sync-handshake-host-nonce hs)
                                                         (efrit-sync-handshake-peer-nonce hs)
                                                         (efrit-sync-handshake-host-id hs))
                             sig (alist-get 'identity record) (alist-get 'key record)))
               (bye "bad-signature"))
              (t
               (setf (efrit-sync-handshake-record hs) record
                     (efrit-sync-handshake-state hs) 'done)
               (efrit-sync-auth-touch-device (alist-get 'id record))
               (cons (efrit-sync-wire-frame "welcome"
                                            "device" (alist-get 'id record)
                                            "identity" (alist-get 'identity record)
                                            "scopes" (vconcat (efrit-sync-auth-device-scopes record))
                                            "host" (efrit-sync-handshake-host-id hs))
                     'done)))))))
        (_ (bye "closed"))))))

;;;; The device (client) side

;; Known hosts.  The signed transcript binds the host id the challenge
;; names, so a host the device is paired with could relay the device's
;; hello to a second host, hand back that host's challenge, and replay
;; the signature there.  The device therefore remembers the host id
;; each link name welcomed it with (sync/hosts.json) and refuses a
;; later challenge from that link that names another host.

(defvar efrit-sync-auth--hosts nil
  "Alist link name → host id, loaded from hosts.json.")

(defvar efrit-sync-auth--hosts-loaded nil
  "The hosts.json the cache was read from; another data directory reads again.")

(defun efrit-sync-auth--hosts-file () (efrit-sync-auth--file "hosts.json"))

(defun efrit-sync-auth--hosts ()
  (let ((file (efrit-sync-auth--hosts-file)))
    (unless (equal efrit-sync-auth--hosts-loaded file)
      (setq efrit-sync-auth--hosts-loaded file
            efrit-sync-auth--hosts
            (when (file-readable-p file)
              (condition-case err
                  (with-temp-buffer
                    (insert-file-contents file)
                    (mapcar (lambda (c) (cons (symbol-name (car c)) (cdr c)))
                            (json-parse-buffer :object-type 'alist)))
                (error (efrit-log 'warn "efrit-sync: hosts.json unreadable: %s" (error-message-string err)) nil)))))
    efrit-sync-auth--hosts))

(defun efrit-sync-auth--save-hosts ()
  (with-file-modes #o600
    (with-temp-file (efrit-sync-auth--hosts-file)
      (insert (json-serialize (mapcar (lambda (c) (cons (intern (car c)) (cdr c))) efrit-sync-auth--hosts))))))

(defun efrit-sync-auth-known-host (name)
  "The host id the link called NAME welcomed this device with before, or nil."
  (cdr (assoc name (efrit-sync-auth--hosts))))

(defun efrit-sync-auth-remember-host (name host-id)
  "Record HOST-ID as the host behind the link called NAME (file 0600)."
  (efrit-sync-auth--hosts)
  (setq efrit-sync-auth--hosts
        (cons (cons name host-id)
              (cl-remove-if (lambda (c) (equal (car c) name)) efrit-sync-auth--hosts)))
  (efrit-sync-auth--save-hosts)
  host-id)

(defun efrit-sync-auth-forget-host (name)
  "Forget which host id the link called NAME belongs to (the host made a new key on purpose)."
  (interactive (list (completing-read "Forget the host behind: " (mapcar #'car (efrit-sync-auth--hosts)) nil t)))
  (efrit-sync-auth--hosts)
  (setq efrit-sync-auth--hosts (cl-remove-if (lambda (c) (equal (car c) name)) efrit-sync-auth--hosts))
  (efrit-sync-auth--save-hosts))

(cl-defstruct (efrit-sync-client-handshake (:constructor efrit-sync-client-handshake--make))
  "The device's side of one connection's handshake."
  (state 'start)        ; start → hello-sent → done | failed
  peer-nonce pairing-code label host-id scopes identity
  key                   ; the public key line sent in hello
  expected-host-id)     ; the host id this link welcomed us with before, or nil

(defun efrit-sync-auth-client-handshake (&optional pairing-code label)
  "A fresh device handshake; with PAIRING-CODE it pairs in the same exchange."
  (efrit-sync-client-handshake--make
   :pairing-code pairing-code
   :label (or label (format "%s emacs %d" (system-name) (emacs-pid)))))

(defun efrit-sync-auth-client-hello (hs)
  "The hello frame to open with; advances HS.
HS's key, when set beforehand, is the one presented (a reconnecting
link presents the key it paired with); else this device's."
  (setf (efrit-sync-client-handshake-peer-nonce hs) (efrit-sync-auth-random-bytes 32)
        (efrit-sync-client-handshake-state hs) 'hello-sent)
  (let ((key (or (efrit-sync-client-handshake-key hs) (efrit-sync-auth-ensure-key))))
    (setf (efrit-sync-client-handshake-key hs) key)
    (efrit-sync-wire-frame "hello"
                           "protocol" efrit-sync-protocol-version
                           "device" (efrit-sync-auth-fingerprint key)
                           "key" key
                           "nonce" (base64-encode-string (efrit-sync-client-handshake-peer-nonce hs) t))))

(defun efrit-sync-auth-client-step (hs frame)
  "Advance device handshake HS with FRAME from the host.
Returns (REPLY . STATUS) like `efrit-sync-auth-host-step'; on `done'
HS holds the host id, the granted scopes and the identity."
  (let ((type (efrit-sync-wire-type frame)))
    (pcase (efrit-sync-client-handshake-state hs)
      ('hello-sent
       (cond
        ((equal type "bye")
         (setf (efrit-sync-client-handshake-state hs) 'failed)
         (cons nil 'failed))
        ((not (equal type "challenge"))
         (setf (efrit-sync-client-handshake-state hs) 'failed)
         (cons (efrit-sync-wire-frame "bye" "reason" "expected-challenge") 'failed))
        (t
         (let* ((host-nonce (ignore-errors (base64-decode-string (efrit-sync-wire-get frame "nonce"))))
                (host-id (efrit-sync-wire-get frame "host"))
                (expected (efrit-sync-client-handshake-expected-host-id hs))
                ;; the key hello presented: the pairing proof covers
                ;; the key the host will record
                (key (efrit-sync-client-handshake-key hs)))
           (cond
            ((not (and host-nonce (stringp host-id)))
             (setf (efrit-sync-client-handshake-state hs) 'failed)
             (cons (efrit-sync-wire-frame "bye" "reason" "bad-challenge") 'failed))
            ;; a challenge for another host: nothing is signed for it
            ((and expected (not (equal host-id expected)))
             (setf (efrit-sync-client-handshake-state hs) 'failed)
             (efrit-log 'warn "efrit-sync: the challenge names host %s, this link belongs to %s" host-id expected)
             (cons (efrit-sync-wire-frame "bye" "reason" "expected-host") 'failed))
            (t
             (setf (efrit-sync-client-handshake-host-id hs) host-id
                   (efrit-sync-client-handshake-state hs) 'auth-sent)
             (let ((sig (funcall efrit-sync-auth-sign-function
                                 (efrit-sync-auth-transcript host-nonce (efrit-sync-client-handshake-peer-nonce hs) host-id)))
                   (code (efrit-sync-client-handshake-pairing-code hs)))
               (cons (apply #'efrit-sync-wire-frame "auth"
                            "sig" sig
                            "label" (efrit-sync-client-handshake-label hs)
                            (and code (list "pair" (efrit-sync-pairing-hmac code host-id key host-nonce))))
                     'continue))))))))
      ('auth-sent
       (cond
        ;; the welcome must come from the host the challenge named
        ((and (equal type "welcome")
              (let ((host (efrit-sync-wire-get frame "host")))
                (and (stringp host) (not (equal host (efrit-sync-client-handshake-host-id hs))))))
         (setf (efrit-sync-client-handshake-state hs) 'failed)
         (cons (efrit-sync-wire-frame "bye" "reason" "expected-host") 'failed))
        ((equal type "welcome")
         (setf (efrit-sync-client-handshake-state hs) 'done
               (efrit-sync-client-handshake-scopes hs) (append (efrit-sync-wire-get frame "scopes") nil)
               (efrit-sync-client-handshake-identity hs) (efrit-sync-wire-get frame "identity"))
         (cons nil 'done))
        (t
         (setf (efrit-sync-client-handshake-state hs) 'failed)
         (efrit-log 'warn "efrit-sync: host refused us: %s" (or (efrit-sync-wire-get frame "reason") type))
         (cons nil 'failed))))
      (_ (cons nil 'failed)))))

(provide 'efrit-sync-auth)

;;; efrit-sync-auth.el ends here
