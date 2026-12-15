;;; test-followup-S.el --- sync protocol hardening: capabilities, epochs, sequence numbers, expectations, queue files -*- lexical-binding: t; -*-

;;; Commentary:

;; Item B8 of the adversarial review (J7, J8, J18, I16 behind a
;; capability negotiation).  This Emacs is the host and the peers at
;; once (fake device keys, stubbed signer, as test-sync-share does).
;; Frames that the real host would never send (an op from an older
;; epoch, a frame with a gap in its number, a snapshot nobody asked
;; for) are built by hand and handed to the receiving side's handler:
;; nothing is delivered from inside a send.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sync-host)
(require 'efrit-sync-peer)
(require 'efrit-sync-share)
(require 'efrit-remote-queue)
;; the queue requires the dispatcher at call time; loaded here so a
;; test's stub of `efrit-do-execute-tool-as-turn' is not loaded over
(require 'efrit-do-dispatch)
(require 'efrit-agent)
(require 'efrit-ui-helpers)

;; The host-and-peer harness of test-sync-share.el, repeated rather than
;; required: requiring that file would run its tests under this suite too.

(defun test-s--pump (pred &optional seconds)
  (let ((deadline (time-add (current-time) (or seconds 5))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defmacro test-s--with-host-and-peer (&rest body)
  "BODY with a hosting Emacs state and a stubbed signer, cleaned up after."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-s-" t))
          (efrit-sync-auth--devices nil) (efrit-sync-auth--devices-loaded nil)
          (efrit-sync-auth--hosts nil) (efrit-sync-auth--hosts-loaded nil)
          (efrit-sync-auth--pairings nil)
          (efrit-sync-host--peers nil) (efrit-sync-peer--links nil)
          (efrit-sync-host--logs (make-hash-table :test 'equal))
          (efrit-sync-host--streams (make-hash-table :test 'equal))
          (efrit-sync-host--announced nil)
          (efrit-sync-message-flush-seconds 0.05)
          (efrit-agent-auto-show nil)
          (efrit-agent-question-menu nil)
          (test-s--key "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB test")
          (efrit-sync-auth-sign-function
           (lambda (message) (concat "SIG:" test-s--key ":" (secure-hash 'sha256 message))))
          (efrit-sync-auth-verify-function
           (lambda (message signature _identity _key)
             (string-suffix-p (secure-hash 'sha256 message) signature))))
     (unwind-protect
         (progn
           (efrit-sync-auth-directory)
           (with-temp-file (efrit-sync-auth-key-file) (insert "fake"))
           (with-temp-file (concat (efrit-sync-auth-key-file) ".pub") (insert test-s--key "\n"))
           ,@body)
       (when efrit-sync-host-mode (efrit-sync-host-mode -1))
       (dolist (l (copy-sequence efrit-sync-peer--links)) (efrit-sync-peer-close l "test"))
       (delete-directory efrit-data-directory t))))

(defun test-s--fake-key (n)
  (format "ssh-ed25519 %s device%d"
          (base64-encode-string (concat "\0\0\0\vssh-ed25519\0\0\0 " (make-string 32 (+ ?a n))) t) n))

(defun test-s--connect-as (n scopes)
  (let ((key (test-s--fake-key n)))
    (cl-letf (((symbol-function 'efrit-sync-auth-ensure-key) (lambda () key)))
      (efrit-sync-connect "local" (efrit-sync-pairing-new scopes)))))

(defun test-s--connect (n scopes)
  (let ((link (test-s--connect-as n scopes)))
    (should (test-s--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
    link))

(defun test-s--peer-of-device (n)
  "The host-side peer object of fake device N."
  (cl-find-if (lambda (p) (equal (alist-get 'id (efrit-sync-peer-record p))
                                 (efrit-sync-auth-fingerprint (test-s--fake-key n))))
              (efrit-sync-host-peers)))

(defun test-s--text (buf)
  (with-current-buffer buf (buffer-substring-no-properties (point-min) (point-max))))

(defun test-s--pump-equal (bufs &optional seconds)
  (test-s--pump (lambda ()
                  (let ((texts (mapcar #'test-s--text bufs)))
                    (cl-every (lambda (s) (equal s (car texts))) texts)))
                seconds))

(defun test-s--open (link name)
  "Open NAME from LINK and wait for its snapshot; the replica buffer."
  (let ((buf (save-window-excursion (efrit-sync-open-buffer link name))))
    (should (test-s--pump (lambda () (with-current-buffer buf (efrit-crdt-attached-p)))))
    buf))

(defmacro test-s--with-share (vars text &rest body)
  "BODY with VARS = (HOST-BUF LINK-A REPLICA-A), the host sharing TEXT; A may write."
  (declare (indent 2))
  (cl-destructuring-bind (host a-link a) vars
    `(test-s--with-host-and-peer
       (efrit-sync-host-mode 1)
       (let* ((,host (generate-new-buffer "shared.txt"))
              (efrit-sync-share--shares (make-hash-table :test 'equal))
              (efrit-sync-share--replicas (make-hash-table :test 'equal))
              (efrit-sync-share-digest-seconds 0.2)
              (efrit-sync-share-cursor-seconds 0.05)
              (efrit-sync-share-batch-idle-seconds 0.05))
         (with-current-buffer ,host (text-mode) (insert ,text))
         (efrit-share-buffer ,host)
         (let* ((shared-name (buffer-local-value 'efrit-sync-share--name ,host))
                (,a-link (test-s--connect 1 '("buffer:read" "buffer:write")))
                (,a (test-s--open ,a-link shared-name)))
           (ignore shared-name)
           (unwind-protect
               (progn ,@body)
             (when (buffer-live-p ,a) (kill-buffer ,a))
             (when (buffer-live-p ,host)
               (when (efrit-sync-share--share-of-buffer ,host) (efrit-unshare-buffer ,host))
               (kill-buffer ,host))))))))

(defmacro test-s--with-host-session (vars &rest body)
  "BODY with VARS = (HOST-BUF SID): an agent buffer with a REPL session, hosting."
  (declare (indent 1))
  (cl-destructuring-bind (host-buf sid) vars
    `(test-s--with-host-and-peer
       (efrit-sync-host-mode 1)
       (let ((,host-buf (generate-new-buffer "*efrit[s-host]*")) (,sid nil))
         (with-current-buffer ,host-buf
           (efrit-agent-mode)
           (efrit-agent--init-regions) (efrit-agent--setup-regions)
           (setq ,sid (efrit-repl-session-id (efrit-agent-repl-session ,host-buf))))
         (unwind-protect (progn ,@body)
           (when (buffer-live-p ,host-buf) (kill-buffer ,host-buf)))))))

(defun test-s--op-frame (type name site ops &rest fields)
  "An op frame of TYPE for NAME from SITE with OPS and the FIELDS plist added.
The fields are appended by hand, not through the builder: the test
must also run against a tree whose builder does not take them."
  (let ((frame (efrit-sync-share--ops-frame type name site ops)))
    (while fields
      (setq frame (append frame (list (cons (intern (car fields)) (cadr fields))))
            fields (cddr fields)))
    frame))

(defun test-s--held-op (buffer)
  "One op captured in BUFFER with the batch held back, taken out of its outbox.
Typing with a long batch pause leaves the op in the outbox; the test
uses it as the body of a frame it builds by hand."
  (with-current-buffer buffer
    (let ((efrit-sync-share-batch-idle-seconds 100)
          (efrit-sync-share-batch-max-seconds 100))
      (goto-char (point-max))
      (insert "X")
      (prog1 (car efrit-sync-share--outbox)
        ;; the keystroke is the frame's now, not this replica's
        (efrit-sync-share--cancel-timer 'efrit-sync-share--batch-timer)
        (setq efrit-sync-share--outbox nil efrit-sync-share--batch-since nil)
        (let ((inhibit-read-only t)) (efrit-crdt--as-remote (delete-region (1- (point-max)) (point-max))))))))

;;;; Negotiation

(ert-deftest test-followup-s-capabilities-are-negotiated-in-the-handshake ()
  "A new peer and a new host each keep the intersection of the two lists;
the intersection is taken from what the other side announced, not
from the local list, and a frame without the array announces none."
  (should (equal '("epoch") (efrit-sync-capabilities-of (efrit-sync-wire-frame "hello" "capabilities" ["epoch" "bogus"]))))
  (should-not (efrit-sync-capabilities-of (efrit-sync-wire-frame "hello")))
  (should-not (efrit-sync-capabilities-announced-p (efrit-sync-wire-frame "hello")))
  (should (efrit-sync-capabilities-announced-p (efrit-sync-wire-frame "hello" "capabilities" [])))
  ;; the handshake shape (a hash table, string keys) reads the same
  (let ((frame (make-hash-table :test 'equal)))
    (puthash "t" "hello" frame)
    (puthash "capabilities" ["seq" 42] frame)
    (should (equal '("seq") (efrit-sync-capabilities-of frame))))
  (test-s--with-share (host a-link a) "text\n"
    (ignore host a)
    (should (equal efrit-sync-capabilities (efrit-sync-link-capabilities a-link)))
    (should-not (efrit-sync-link-host-outdated a-link))
    (let ((peer (test-s--peer-of-device 1)))
      (should (equal efrit-sync-capabilities (efrit-sync-peer-capabilities peer)))
      (should-not (efrit-sync-peer-outdated peer))
      (should (efrit-sync-peer-capable-p peer "expect")))))

(ert-deftest test-followup-s-old-hello-without-capabilities-gets-the-old-protocol-and-a-note ()
  "A hello without the capabilities array is a peer from before them: the
host records no capability, pushes the session list as before, and
writes in the transcript of a session it subscribes to that the peer is
outdated.  A peer that announced `expect' gets `sessions.changed'."
  (test-s--with-host-session (host-buf sid)
    (let* ((old-link (cl-letf (((symbol-function 'efrit-sync-peer--hello)
                                (lambda (link) (efrit-sync-auth-client-hello (efrit-sync-link-handshake link)))))
                       (test-s--connect 1 '("session:read"))))
           (new-link (test-s--connect 2 '("session:read")))
           (old-peer (test-s--peer-of-device 1))
           (new-peer (test-s--peer-of-device 2)))
      ;; the announcement: a list for the old peer, an invitation for the new
      (let ((sent nil))
        (cl-letf (((symbol-function 'efrit-sync-host--send)
                   (lambda (peer frame) (push (cons peer (efrit-sync-wire-type frame)) sent))))
          (setq efrit-sync-host--announced nil)
          (efrit-sync-host--announce-sessions))
        (should (equal "sessions" (cdr (assq old-peer sent))))
        (should (equal "sessions.changed" (cdr (assq new-peer sent)))))
      ;; the note, once the old peer subscribes to a session
      (let ((peer-buf (save-window-excursion (efrit-sync-subscribe old-link sid))))
        (unwind-protect
            (progn
              (should (test-s--pump (lambda () (with-current-buffer peer-buf
                                                 (string-search "synchronized" (buffer-string))))))
              (should (test-s--pump (lambda () (with-current-buffer host-buf
                                                 (string-search "older efrit-sync" (buffer-string))))))
              ;; the new peer's subscription writes no such note
              (let ((n (with-current-buffer host-buf (cl-count ?⇄ (buffer-string))))
                    (buf2 (save-window-excursion (efrit-sync-subscribe new-link sid))))
                (should (test-s--pump (lambda () (with-current-buffer buf2
                                                   (string-search "synchronized" (buffer-string))))))
                (accept-process-output nil 0.2)
                (should (= n (with-current-buffer host-buf (cl-count ?⇄ (buffer-string)))))
                (kill-buffer buf2)))
          (kill-buffer peer-buf)))
      (should (efrit-sync-peer-outdated old-peer))
      (should-not (efrit-sync-peer-capabilities old-peer))
      (should-not (efrit-sync-peer-outdated new-peer))
      (should (efrit-sync-peer-capable-p new-peer "expect")))))

(ert-deftest test-followup-s-capability-fields-go-only-to-peers-that-announced-them ()
  "The host strips `epoch', `seq' and `seen' from a frame for a peer that
did not announce the capability, and keeps them for one that did."
  (let* ((frame (efrit-sync-wire-frame "buf.op" "buffer" "n" "epoch" 3 "seq" 7 "seen" [[0 1]]))
         (old (efrit-sync-peer--make :process nil))
         (new (efrit-sync-peer--make :process nil :capabilities '("epoch" "seq")))
         (sent nil))
    (cl-letf (((symbol-function 'efrit-sync-host--send) (lambda (_peer f) (push f sent))))
      (efrit-sync-share--send old frame)
      (efrit-sync-share--send new frame))
    (let ((for-new (car sent)) (for-old (cadr sent)))
      (should (equal 3 (efrit-sync-wire-get for-new "epoch")))
      (should (equal 7 (efrit-sync-wire-get for-new "seq")))
      (should-not (efrit-sync-wire-get for-old "epoch"))
      (should-not (efrit-sync-wire-get for-old "seq"))
      (should-not (efrit-sync-wire-get for-old "seen"))
      (should (equal "n" (efrit-sync-wire-get for-old "buffer"))))))

;;;; Epochs (J7)

(ert-deftest test-followup-s-host-drops-an-op-from-an-older-epoch ()
  "After the host identified its text anew (a new epoch), a peer's op made
under the old epoch is dropped instead of applied where the new ids sort it."
  (test-s--with-share (host a-link a) "abc\n"
    (let* ((share (efrit-sync-share--share-of-buffer host))
           (name (efrit-sync-share-name share))
           (peer (test-s--peer-of-device 1))
           (op (test-s--held-op a)))
      (should (equal "insert" (cdr (assoc "op" op))))
      ;; the first epoch is 1; the host's re-identification makes it 2
      (efrit-sync-share--resync-all share "test")
      (should (test-s--pump (lambda () (with-current-buffer a
                                         (and (not efrit-sync-share--awaiting-snapshot)
                                              (equal (efrit-crdt-dump) (with-current-buffer host (efrit-crdt-dump))))))))
      ;; the frame a peer that had not loaded the new snapshot yet would send
      (let ((fanned nil))
        (cl-letf (((symbol-function 'efrit-sync-share--fan-out) (lambda (&rest args) (push args fanned))))
          (efrit-sync-share--cmd-op peer (test-s--op-frame "buffer.op" name nil (list op) "epoch" 1 "seq" 1)))
        (should (equal "abc\n" (test-s--text host)))
        (should-not fanned))
      (accept-process-output nil 0.2)
      (should (equal "abc\n" (test-s--text a)))
      (should (= 2 (efrit-sync-share-epoch share)))
      (should (= 2 (buffer-local-value 'efrit-sync-share--epoch a))))))

(ert-deftest test-followup-s-replica-drops-an-op-from-another-epoch ()
  "A `buf.op' whose epoch is not the replica's is not applied: an older one
names ids that are gone, a newer one belongs to a snapshot still to come."
  (test-s--with-share (host a-link a) "abc\n"
    (let* ((share (efrit-sync-share--share-of-buffer host))
           (name (efrit-sync-share-name share))
           (op (test-s--held-op host)))
      ;; the replica is at epoch 1 and has taken no frame from the host (site 0) yet
      (efrit-sync-share--on-frame a-link (test-s--op-frame "buf.op" name 0 (list op) "epoch" 0 "seq" 1))
      (should (equal "abc\n" (test-s--text a)))
      (efrit-sync-share--on-frame a-link (test-s--op-frame "buf.op" name 0 (list op) "epoch" 2 "seq" 1))
      (should (equal "abc\n" (test-s--text a)))
      (should-not (buffer-local-value 'efrit-sync-share--awaiting-snapshot a))
      ;; the same op under the replica's epoch applies
      (efrit-sync-share--on-frame a-link (test-s--op-frame "buf.op" name 0 (list op) "epoch" 1 "seq" 1))
      (should (equal "abc\nX" (test-s--text a)))
      (should (= 1 (buffer-local-value 'efrit-sync-share--epoch a))))))

(ert-deftest test-followup-s-kept-edits-are-dropped-when-the-host-re-identified-the-text ()
  "A replica that typed while its link was down replays the kept edits on
the snapshot it gets back, unless the host identified its text anew
meanwhile: then the edits name ids that no longer exist and are dropped,
with the texts equal afterwards (J7: they used to land at random places)."
  (test-s--with-share (host a-link a) "text\n"
    (let ((efrit-sync-reconnect-seconds 0.3)
          (share (efrit-sync-share--share-of-buffer host)))
      (efrit-sync-host--drop (test-s--peer-of-device 1) "test fault")
      (should (test-s--pump (lambda () (eq (efrit-sync-link-state a-link) 'reconnecting))))
      (with-current-buffer a
        (goto-char (point-max)) (insert "A while down\n")
        (should (= 1 (length efrit-sync-share--outbox))))
      ;; the host re-identifies its text while A is away: A cannot be told
      (efrit-sync-share--resync-all share "test")
      (should (test-s--pump (lambda () (eq (efrit-sync-link-state a-link) 'ready)) 3))
      (should (test-s--pump (lambda () (with-current-buffer a
                                         (and (not efrit-sync-share--awaiting-snapshot)
                                              (efrit-crdt-attached-p))))))
      (accept-process-output nil 0.3)
      (should (equal "text\n" (test-s--text host)))
      (should (equal "text\n" (test-s--text a)))
      (should-not (buffer-local-value 'efrit-sync-share--outbox a))
      (should (= 2 (efrit-sync-share-epoch share)))
      (should (= 2 (buffer-local-value 'efrit-sync-share--epoch a))))))

;;;; Sequence numbers (J8)

(ert-deftest test-followup-s-replica-asks-for-a-snapshot-on-a-gap-or-a-repeat ()
  "A `buf.op' whose number is not the next one for its site means a frame was
lost or repeated: the replica asks for a snapshot instead of applying it."
  (test-s--with-share (host a-link a) "abc\n"
    (let* ((share (efrit-sync-share--share-of-buffer host))
           (name (efrit-sync-share-name share))
           (op (test-s--held-op host)))
      ;; the replica has taken no frame from the host (site 0): the next is 1; 2 is a gap
      (efrit-sync-share--on-frame a-link (test-s--op-frame "buf.op" name 0 (list op) "epoch" 1 "seq" 2))
      (should (equal "abc\n" (test-s--text a)))
      (should (buffer-local-value 'efrit-sync-share--awaiting-snapshot a))
      (should (test-s--pump (lambda () (not (buffer-local-value 'efrit-sync-share--awaiting-snapshot a)))))
      ;; frame 1 applies; frame 1 again is a repeat
      (efrit-sync-share--on-frame a-link (test-s--op-frame "buf.op" name 0 (list op) "epoch" 1 "seq" 1))
      (should (equal "abc\nX" (test-s--text a)))
      (efrit-sync-share--on-frame a-link (test-s--op-frame "buf.op" name 0 (list op) "epoch" 1 "seq" 1))
      (should (buffer-local-value 'efrit-sync-share--awaiting-snapshot a))
      (should (test-s--pump (lambda () (not (buffer-local-value 'efrit-sync-share--awaiting-snapshot a)))))
      ;; the host's snapshot has the host's text
      (should (equal "abc\n" (test-s--text a))))))

(ert-deftest test-followup-s-host-rejects-an-op-frame-out-of-sequence ()
  "The host does not apply a peer's frame whose number skips one; the peer
is told with `buf.reject' and, having `expect', asks for its snapshot
itself (no snapshot is pushed)."
  (test-s--with-share (host a-link a) "abc\n"
    (let* ((share (efrit-sync-share--share-of-buffer host))
           (name (efrit-sync-share-name share))
           (peer (test-s--peer-of-device 1))
           (op (test-s--held-op a))
           (sent nil))
      (cl-letf (((symbol-function 'efrit-sync-host--send) (lambda (_peer f) (push (efrit-sync-wire-type f) sent))))
        (efrit-sync-share--cmd-op peer (test-s--op-frame "buffer.op" name nil (list op) "epoch" 1 "seq" 5)))
      (should (equal "abc\n" (test-s--text host)))
      (should (equal '("buf.reject") sent))
      ;; the next number is taken
      (cl-letf (((symbol-function 'efrit-sync-host--send) (lambda (_peer f) (push f sent))))
        (efrit-sync-share--cmd-op peer (test-s--op-frame "buffer.op" name nil (list op) "epoch" 1 "seq" 1)))
      (should (equal "abc\nX" (test-s--text host)))
      (should (equal 1 (alist-get 1 (buffer-local-value 'efrit-sync-share--seen host)))))))

(ert-deftest test-followup-s-digest-waits-for-the-hosts-count-of-our-frames ()
  "A digest the host made before it took this replica's last frame cannot
match: the replica skips the comparison instead of re-syncing (J8).  A
digest that counts a frame from another site this replica never got
means one was lost: a re-sync."
  (test-s--with-share (host a-link a) "abc\n"
    (let* ((share (efrit-sync-share--share-of-buffer host))
           (name (efrit-sync-share-name share)))
      ;; A's one frame (seq 1) reaches the host; the host sent none (site 0 at 0)
      (with-current-buffer a (goto-char (point-max)) (insert "a"))
      (should (test-s--pump-equal (list host a)))
      ;; a digest from before the host counted our frame: a differing digest is not a divergence
      (efrit-sync-share--on-frame a-link (efrit-sync-wire-frame "buf.digest" "buffer" name "digest" "not-ours"
                                                                "seen" [[0 0] [1 0]]))
      (should-not (buffer-local-value 'efrit-sync-share--awaiting-snapshot a))
      ;; from after it: a differing digest is one
      (efrit-sync-share--on-frame a-link (efrit-sync-wire-frame "buf.digest" "buffer" name "digest" "not-ours"
                                                                "seen" [[0 0] [1 1]]))
      (should (buffer-local-value 'efrit-sync-share--awaiting-snapshot a))
      (should (test-s--pump (lambda () (not (buffer-local-value 'efrit-sync-share--awaiting-snapshot a)))))
      ;; the host counted frames from site 0 this replica never saw
      (efrit-sync-share--on-frame a-link (efrit-sync-wire-frame "buf.digest" "buffer" name
                                                                "digest" (with-current-buffer a (efrit-crdt-digest))
                                                                "seen" [[0 3] [1 1]]))
      (should (buffer-local-value 'efrit-sync-share--awaiting-snapshot a))
      (should (test-s--pump (lambda () (not (buffer-local-value 'efrit-sync-share--awaiting-snapshot a)))))
      (should (eql 1 (buffer-local-value 'efrit-sync-share--seq a))))))

;;;; Request, then expect (J18 and the unsolicited payloads)

(ert-deftest test-followup-s-unsolicited-buffer-snapshot-is-dropped ()
  "A `buf.snapshot' that arrives while the replica awaits none is dropped
with an `expect' host; the host's resync invitation makes it ask first."
  (test-s--with-share (host a-link a) "abc\n"
    (let* ((share (efrit-sync-share--share-of-buffer host))
           (name (efrit-sync-share-name share))
           (runs (with-temp-buffer (insert "hijacked\n") (efrit-crdt-attach 0) (efrit-crdt-dump)))
           (frame (efrit-sync-wire-frame "buf.snapshot" "buffer" name "site" 1 "mode" "text-mode" "file" ""
                                         "runs" runs "digest" "x" "sites" [] "epoch" 1 "seen" [[0 0]])))
      (should-not (buffer-local-value 'efrit-sync-share--awaiting-snapshot a))
      (efrit-sync-share--on-frame a-link frame)
      (should (equal "abc\n" (test-s--text a)))
      ;; the invitation path: `buf.stale' makes the replica ask, and the answer loads
      (efrit-sync-share--on-frame a-link (efrit-sync-wire-frame "buf.stale" "buffer" name "reason" "test"))
      (should (buffer-local-value 'efrit-sync-share--awaiting-snapshot a))
      (should (test-s--pump (lambda () (not (buffer-local-value 'efrit-sync-share--awaiting-snapshot a)))))
      (should (equal "abc\n" (test-s--text a))))))

(ert-deftest test-followup-s-unsolicited-session-snapshot-and-list-are-dropped ()
  "A session `snapshot' and a `sessions' list the peer did not ask for are
dropped; `sessions.changed' makes it ask, and the asked-for list lands."
  (test-s--with-host-session (host-buf sid)
    (let* ((link (test-s--connect 1 '("session:read")))
           (peer-buf (save-window-excursion (efrit-sync-subscribe link sid))))
      (unwind-protect
          (progn
            (should (test-s--pump (lambda () (with-current-buffer peer-buf
                                               (string-search "synchronized" (buffer-string))))))
            (should (test-s--pump (lambda () (efrit-sync-link-sessions link))))
            ;; a snapshot nobody asked for
            (efrit-sync-peer--dispatch link (efrit-sync-wire-frame "snapshot" "session" sid
                                                                   "meta" '((status . "busy") (model . "ghost"))
                                                                   "from" 0 "next" 1 "host" "x"))
            (should-not (equal "ghost" (alist-get 'model (buffer-local-value 'efrit-sync-peer--meta peer-buf))))
            ;; a list nobody asked for
            (let ((before (efrit-sync-link-sessions link)))
              (efrit-sync-peer--dispatch link (efrit-sync-wire-frame "sessions" "sessions" (vector '((id . "ghost")))))
              (should (equal before (efrit-sync-link-sessions link)))
              ;; the host's invitation: the peer asks, and takes the answer
              (efrit-sync-peer--dispatch link (efrit-sync-wire-frame "sessions.changed"))
              (should (member (cons "sessions" t) (efrit-sync-link-expectations link)))
              (should (test-s--pump (lambda () (not (efrit-sync-link-expectations link)))))
              (should (equal sid (alist-get 'id (car (efrit-sync-link-sessions link)))))))
        (kill-buffer peer-buf)))))

(ert-deftest test-followup-s-request-files-the-reply-thunk-before-the-send ()
  "The thunk for a command's reply is filed under its ref before the frame
is sent: a send can run the process filter while it waits, and the reply
dispatched then must find it (J18)."
  (let ((link (efrit-sync-link--make :name "s" :inbox (generate-new-buffer " *s-link*" t)
                                     :state 'ready :scopes '("session:drive")))
        (filed-at-send 'unknown))
    (unwind-protect
        (with-temp-buffer
          (setq-local efrit-sync-peer--link link
                      efrit-agent--session-id "s1"
                      efrit-sync-peer--pending nil)
          (cl-letf (((symbol-function 'efrit-sync-peer--send)
                     (lambda (_link frame)
                       (setq filed-at-send (and (assoc (efrit-sync-wire-get frame "ref") efrit-sync-peer--pending) t))
                       t)))
            (efrit-sync-peer-set "model" "m"))
          (should (eq t filed-at-send))
          (should (= 1 (length efrit-sync-peer--pending))))
      (kill-buffer (efrit-sync-link-inbox link)))))

;;;; Queue files (I16)

(ert-deftest test-followup-s-queue-takes-a-renamed-request-and-ignores-partial-files ()
  "The watcher takes the new name of a `renamed' event (a client's
`.tmp'-then-rename) and nothing from events on a partial file."
  (let ((efrit-remote-queue--pending-timers (make-hash-table :test 'equal))
        (dir (make-temp-file "efrit-s-queue-" t)))
    (unwind-protect
        (let ((partial (expand-file-name "req_1.json.tmp" dir))
              (final (expand-file-name "req_1.json" dir)))
          (efrit-remote-queue--on-file-event (list 'desc 'created partial))
          (efrit-remote-queue--on-file-event (list 'desc 'changed partial))
          (should (= 0 (hash-table-count efrit-remote-queue--pending-timers)))
          (efrit-remote-queue--on-file-event (list 'desc 'renamed partial final))
          (should (gethash final efrit-remote-queue--pending-timers))
          (should-not (gethash partial efrit-remote-queue--pending-timers))
          (should-not (efrit-remote-queue--queue-file-p "resp_2.json.tmp"))
          (should-not (efrit-remote-queue--queue-file-p ".req_2.json"))
          (should (efrit-remote-queue--queue-file-p "req_2.json")))
      (maphash (lambda (_f timer) (cancel-timer timer)) efrit-remote-queue--pending-timers)
      (delete-directory dir t))))

(ert-deftest test-followup-s-queue-response-is-written-whole-via-a-partial-name ()
  "A response is written to `resp_ID.json.tmp' and renamed into place, so
the client never reads a part of it; a stale partial file is swept at
startup like a stale response."
  (let* ((efrit-remote-queue-directory (make-temp-file "efrit-s-queue-" t))
         (efrit-remote-queue-cleanup-delay 60)
         (renames nil))
    (unwind-protect
        (progn
          (efrit-remote-queue--ensure-directories)
          (let ((responses (efrit-remote-queue--get-directory "responses")))
            (cl-letf* ((real (symbol-function 'rename-file))
                       ((symbol-function 'rename-file)
                        (lambda (from to &optional ok) (push (cons from to) renames) (funcall real from to ok))))
              (should (efrit-remote-queue--write-response-file "s-1" '((status . "success")))))
            (should (equal (list (cons (expand-file-name "resp_s-1.json.tmp" responses)
                                       (expand-file-name "resp_s-1.json" responses)))
                           renames))
            (should-not (directory-files responses nil "\\.tmp\\'"))
            (with-temp-buffer
              (insert-file-contents (expand-file-name "resp_s-1.json" responses))
              (should (equal "success" (gethash "status" (json-parse-buffer)))))
            ;; a writer that died mid-way, long ago
            (let ((stale (expand-file-name "resp_dead.json.tmp" responses))
                  (fresh (expand-file-name "resp_live.json.tmp" responses)))
              (with-temp-file stale (insert "{"))
              (with-temp-file fresh (insert "{"))
              (set-file-times stale (time-subtract (current-time) 3600))
              (efrit-remote-queue--startup-cleanup)
              (should-not (file-exists-p stale))
              (should (file-exists-p fresh)))))
      (delete-directory efrit-remote-queue-directory t))))

;;;; The queue's tool call is a turn of its own

(ert-deftest test-followup-s-queue-tool-request-runs-as-its-own-turn ()
  "A `tool' request runs through `efrit-do-execute-tool-as-turn' under the
queue's session id with origin \"mcp\", so each call begins and ends a
turn and the transcript names the caller."
  ;; consent off: a dispatcher that does not take the as-turn path must
  ;; fail the test, not block a batch Emacs on a sandbox prompt
  (let ((calls nil)
        (efrit-sandbox-enabled nil)
        (efrit-permission-policy nil)
        (efrit-review-enabled nil))
    (cl-letf (((symbol-function 'efrit-do-execute-tool-as-turn)
               (lambda (session-id tool-name tool-input origin)
                 (push (list session-id tool-name (gethash "expr" tool-input) origin) calls)
                 (efrit-tool-result-ok "42"))))
      (should (equal "42" (efrit-remote-queue--execute-tool
                           "{\"name\":\"eval_sexp\",\"input\":{\"expr\":\"(+ 40 2)\"}}")))
      (should (equal (list (list efrit-remote-queue-session-id "eval_sexp" "(+ 40 2)" "mcp")) calls))
      ;; a missing input object is an empty one, not nil
      (should (equal "42" (efrit-remote-queue--execute-tool "{\"name\":\"eval_sexp\"}")))
      (should (null (nth 2 (car calls)))))))

(provide 'test-followup-S)
;;; test-followup-S.el ends here
