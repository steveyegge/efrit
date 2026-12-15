;;; test-followup-L.el --- live 2.3-host device id, drive grant-leak diff -*- lexical-binding: t; -*-

;;; Commentary:

;; The sync steps of `efrit-live' run in the real data directory of the
;; host.  `2.3-host' used to record the newest device in devices.json as
;; "the peer paired during this run", and `2.10-host' revoked it: with a
;; phone or a second Emacs paired after the live peer, that was a device
;; the user still used.  The run now issues its pairing code for an
;; identity of its own, finds the peer by that identity on the host's
;; peer records, and fails when none matches.
;;
;; The drive's "No grant leaked outside the project" step used to read
;; the root's own grants only; a grant the sandbox filed under another
;; checkout was invisible.  The step now diffs the whole table against
;; a snapshot taken before the section.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-live)
(require 'efrit-sync-host)
(require 'efrit-sync-auth)
(require 'efrit-sandbox)
(require 'efrit-testdrive)

;;;; B9.17: 2.3-host and 2.10-host

(defmacro test-followup-l--host (&rest body)
  "BODY as a live host step sees the world: a throwaway data directory,
a fake device table, a fake peer table, no host process started."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-followup-l-" t))
          (efrit-live--values (make-hash-table :test 'equal))
          (efrit-live-machine "test")
          (efrit-live-timeout 1)
          (efrit-live--paired-devices nil)
          (efrit-live--pairing-identity nil)
          ;; `efrit-live-pairing-code' turns the host on unless it is on
          (efrit-sync-host-mode t)
          (efrit-sync-auth--devices nil) (efrit-sync-auth--devices-loaded t)
          (efrit-sync-auth--pairings nil)
          (efrit-sync-host--peers nil))
     (unwind-protect (progn ,@body)
       (delete-directory efrit-data-directory t))))

(defun test-followup-l--device (id label identity)
  "A device record as `efrit-sync-auth-add-device' builds one."
  (list (cons 'id id) (cons 'key "ssh-ed25519 AAAA") (cons 'label label)
        (cons 'identity identity) (cons 'scopes '("session:read" "session:drive"))
        (cons 'paired "2026-01-01T00:00:00+0000") (cons 'last-seen :null) (cons 'revoked :false)))

(defun test-followup-l--peer (record)
  "A connected, authenticated peer holding RECORD."
  (efrit-sync-peer--make :record record))

(defun test-followup-l--note (step)
  "The note of the newest result of STEP."
  (let ((r (cl-find step (reverse (efrit-live-results)) :key (lambda (r) (alist-get 'step r)) :test #'equal)))
    (format "%s" (or (and r (alist-get 'note r)) ""))))

(ert-deftest test-followup-l-pairing-code-is-issued-for-an-identity-of-the-run ()
  "The code a host step issues names an identity that is not the user's
own, and the step remembers it; an identity given by the caller is
used and remembered as given."
  (test-followup-l--host
    (let ((issued nil))
      (cl-letf (((symbol-function 'efrit-sync-pairing-new)
                 (lambda (scopes &optional identity) (push (cons scopes identity) issued) "EFRIT-TEST-CODE1")))
        (should (equal "EFRIT-TEST-CODE1" (efrit-live-pairing-code)))
        (let ((identity (cdar issued)))
          (message "minted identity %S" identity)
          (should (stringp identity))
          (should (string-prefix-p "efrit-live-" identity))
          (should-not (equal identity (user-login-name)))
          (should (equal identity efrit-live--pairing-identity))
          (should-not (member "host:admin" (caar issued))))
        (efrit-live-pairing-code '("session:read") "colleague")
        (should (equal "colleague" (cdar issued)))
        (should (equal "colleague" efrit-live--pairing-identity))))))

(ert-deftest test-followup-l-2-3-host-records-the-peer-that-paired-with-the-run-code ()
  "Two devices are connected: the user's phone, paired after the live
peer and so the newest record, and the live peer, whose record carries
the run's identity.  The step records the live peer's id, not the
newest device's."
  (test-followup-l--host
    (let* ((identity "efrit-live-20260101T000000")
           (peer (test-followup-l--device "SHA256:peer" "X" identity))
           (phone (test-followup-l--device "SHA256:phone" "phone" (user-login-name))))
      (setq efrit-live--pairing-identity identity
            efrit-sync-auth--devices (list peer phone)
            efrit-sync-host--peers (list (test-followup-l--peer phone) (test-followup-l--peer peer)))
      (should (equal "PASS" (efrit-live-run "2.3-host")))
      (message "2.3-host: %s; paired %S" (test-followup-l--note "2.3-host") efrit-live--paired-devices)
      (should (equal (list (cons "SHA256:peer" identity)) efrit-live--paired-devices))
      (should (string-match-p "X (SHA256:peer)" (test-followup-l--note "2.3-host")))
      ;; run again (the orchestrator may retry): the same device once
      (should (equal "PASS" (efrit-live-run "2.3-host")))
      (should (= 1 (length efrit-live--paired-devices))))))

(ert-deftest test-followup-l-2-3-host-fails-when-no-connected-peer-took-the-run-code ()
  "Only the user's own device is connected (the live peer was already
paired, so the code was never spent): the step fails and records no
device to revoke.  Without a code issued in this Emacs it fails too."
  (test-followup-l--host
    (let ((phone (test-followup-l--device "SHA256:phone" "phone" (user-login-name))))
      (setq efrit-sync-auth--devices (list phone)
            efrit-sync-host--peers (list (test-followup-l--peer phone)))
      (should (equal "FAIL" (efrit-live-run "2.3-host")))
      (should (string-match-p "no pairing code was issued" (test-followup-l--note "2.3-host")))
      (setq efrit-live--pairing-identity "efrit-live-20260101T000000")
      (should (equal "FAIL" (efrit-live-run "2.3-host")))
      (let ((note (test-followup-l--note "2.3-host")))
        (message "2.3-host without a match: %s" note)
        (should (string-match-p "no connected peer paired with this run's code" note))
        (should (string-match-p "phone" note)))
      (should-not efrit-live--paired-devices))))

(ert-deftest test-followup-l-2-10-host-revokes-the-run-devices-only ()
  "The revoke step touches the devices 2.3-host recorded, and only while
their record still carries the run's identity; the user's other
device and one re-paired under the user's name are left alone."
  (test-followup-l--host
    (let* ((identity "efrit-live-20260101T000000")
           (peer (test-followup-l--device "SHA256:peer" "X" identity))
           (repaired (test-followup-l--device "SHA256:again" "M" (user-login-name)))
           (phone (test-followup-l--device "SHA256:phone" "phone" (user-login-name))))
      (setq efrit-sync-auth--devices (list peer repaired phone)
            efrit-live--paired-devices (list (cons "SHA256:again" identity) (cons "SHA256:peer" identity)))
      (should (equal "PASS" (efrit-live-run "2.10-host")))
      (let ((note (test-followup-l--note "2.10-host")))
        (message "2.10-host: %s" note)
        (should (string-match-p "\\`1 revoked; 1 left alone" note))
        (should (string-match-p "SHA256:again" note)))
      (should (efrit-sync-auth-device-revoked-p (efrit-sync-auth-device "SHA256:peer")))
      (should-not (efrit-sync-auth-device-revoked-p (efrit-sync-auth-device "SHA256:again")))
      (should-not (efrit-sync-auth-device-revoked-p (efrit-sync-auth-device "SHA256:phone")))
      (should-not efrit-live--paired-devices))))

;;;; B9.18: the drive's grant-leak step reads every key

(ert-deftest test-followup-l-drive-grant-leak-diff-sees-every-key ()
  "A grant planted after the snapshot fails the step when it is keyed on
another root or aims outside the project; the project's own grants
(a path under the root, a shell list, t) and grants from before the
snapshot do not."
  (let* ((efrit-sandbox--session-grants (make-hash-table :test 'equal))
         (efrit-sandbox--project-grants (make-hash-table :test 'equal))
         (root (file-name-as-directory (efrit-sandbox-canonical (make-temp-file "efrit-followup-l-root-" t))))
         (other (file-name-as-directory (efrit-sandbox-canonical (make-temp-file "efrit-followup-l-other-" t))))
         (efrit-testdrive--root root))
    (unwind-protect
        (progn
          ;; an older grant under a foreign root is not this section's
          (puthash other (list (list :cap 'read :target other :scope 'session)) efrit-sandbox--session-grants)
          (let ((before (efrit-testdrive--session-grant-targets)))
            (should (null (efrit-testdrive--leaked-grants before)))
            (efrit-sandbox-grant 'write root 'session root)
            (efrit-sandbox-grant 'shell '(shell "cd" "ls") 'session root)
            (efrit-sandbox-grant 'elisp t 'session root)
            (should (null (efrit-testdrive--leaked-grants before)))
            ;; a leak the old step saw: keyed on the root, aimed outside
            (puthash root (cons (list :cap 'read :target other :scope 'session)
                                (gethash root efrit-sandbox--session-grants))
                     efrit-sandbox--session-grants)
            ;; a leak the old step could not see: the sandbox files a grant
            ;; on a path inside another checkout under that checkout
            (make-directory (expand-file-name ".git" other))
            (efrit-sandbox-grant 'read (expand-file-name "src/a.el" other) 'session root)
            (let ((leaked (efrit-testdrive--leaked-grants before)))
              (message "leaked: %S" leaked)
              (should (= 2 (length leaked)))
              (should (member (cons root other) leaked))
              (should (member (cons other (expand-file-name "src/a.el" other)) leaked)))))
      (delete-directory root t)
      (delete-directory other t))))

(provide 'test-followup-L)
;;; test-followup-L.el ends here
