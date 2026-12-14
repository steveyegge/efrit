;;; test-sync-host.el --- efrit-sync host and peer over a local socket -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'efrit-agent)
(require 'efrit-agent-input)
(require 'efrit-repl-session)
(require 'efrit-sync-host)
(require 'efrit-sync-peer)

(defun test-sh--pump (pred &optional seconds)
  "Run the event loop until PRED is non-nil or SECONDS (default 5) pass."
  (let ((deadline (time-add (current-time) (or seconds 5))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defmacro test-sh--with-host-and-peer (&rest body)
  "BODY with a hosting Emacs state and a stubbed signer, cleaned up after.
Both ends are this Emacs: the host listens on a socket in a temp data
directory and the peer connects to it as \"local\"."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-sh-" t))
          (efrit-sync-auth--devices nil) (efrit-sync-auth--devices-loaded nil)
          (efrit-sync-auth--hosts nil) (efrit-sync-auth--hosts-loaded nil)
          (efrit-sync-auth--pairings nil)
          (efrit-sync-host--peers nil) (efrit-sync-peer--links nil)
          (efrit-sync-host--logs (make-hash-table :test 'equal))
          (efrit-sync-host--streams (make-hash-table :test 'equal))
          (efrit-sync-message-flush-seconds 0.05)
          (efrit-agent-auto-show nil)
          (efrit-agent-question-menu nil)
          (test-sh--key "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB test")
          (efrit-sync-auth-sign-function
           (lambda (message) (concat "SIG:" test-sh--key ":" (secure-hash 'sha256 message))))
          ;; the stub checks the message hash only, not the key: the
          ;; drive test connects several fake devices from this one
          ;; Emacs (`test-sh--connect-as'); the real signer/verifier
          ;; pair is covered in test-sync-auth
          (efrit-sync-auth-verify-function
           (lambda (message signature _identity _key)
             (string-suffix-p (secure-hash 'sha256 message) signature))))
     (unwind-protect
         (progn
           (efrit-sync-auth-directory)
           (with-temp-file (efrit-sync-auth-key-file) (insert "fake"))
           (with-temp-file (concat (efrit-sync-auth-key-file) ".pub") (insert test-sh--key "\n"))
           ;; `efrit-sync-auth-ensure-key' must not call ssh-keygen: the fake key exists
           ,@body)
       (when efrit-sync-host-mode (efrit-sync-host-mode -1))
       (dolist (l (copy-sequence efrit-sync-peer--links)) (efrit-sync-peer-close l "test"))
       (delete-directory efrit-data-directory t))))

(ert-deftest test-sync-host-pairs-lists-subscribes-and-renders ()
  "A peer pairs with a code, lists the host's sessions, subscribes to one,
gets the snapshot and the replayed log, then renders live events: a
user line, streamed text as whole-message updates, a tool row, a note.
Scopes: a device without session:read is told `denied'.  An event
rendered on the peer is marked :remote and never logged by the host."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (should (process-live-p efrit-sync-host--server))
    (should (= #o600 (file-modes (efrit-sync-host-socket-path))))
    ;; a host session with an agent buffer: what peers may see
    (let* ((host-buf (generate-new-buffer "*efrit[hostproj]*"))
           (session nil))
      (with-current-buffer host-buf
        (efrit-agent-mode)
        (efrit-agent--init-regions) (efrit-agent--setup-regions)
        (setq session (efrit-agent-repl-session host-buf)))
      (let ((sid (efrit-repl-session-id session)))
        ;; events before any peer: logged
        (efrit-publish 'turn-start `((:session-id . ,sid) (:input . "hello")))
        (should (= 1 (length (cdr (gethash sid efrit-sync-host--logs)))))
        ;; pair + connect (local)
        (let* ((code (efrit-sync-pairing-new '("session:read")))
               (link (efrit-sync-connect "local" code)))
          (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
          (should (equal '("session:read") (efrit-sync-link-scopes link)))
          (should (= 1 (length (efrit-sync-host-peers))))
          ;; the list arrived
          (should (test-sh--pump (lambda () (efrit-sync-link-sessions link))))
          (should (equal sid (alist-get 'id (car (efrit-sync-link-sessions link)))))
          ;; the directory is the root's last component only (the host's paths stay home)
          (should (equal (file-name-nondirectory (directory-file-name (efrit-repl-session-project-root session)))
                         (alist-get 'directory (car (efrit-sync-link-sessions link)))))
          (should-not (string-search "/" (alist-get 'directory (car (efrit-sync-link-sessions link)))))
          ;; subscribe: snapshot + replay of the one logged event
          (let ((peer-buf (save-window-excursion (efrit-sync-subscribe link sid))))
            (should (buffer-live-p peer-buf))
            (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                (string-search "synchronized" (buffer-string))))))
            (should (equal sid (buffer-local-value 'efrit-agent--session-id peer-buf)))
            (should (eq peer-buf (efrit-sync-peer-buffer-for `((:session-id . ,sid)))))
            ;; the host's own buffer for the same id is untouched by the peer's renders
            (should (eq host-buf (efrit-agent-buffer-for sid)))
            ;; the devices buffer: this device, live, watching the session
            (let ((line (car (car (efrit-sync-devices-lines)))))
              (should (string-prefix-p "●" line))
              (should (string-search "1 link" line))
              (should (string-search "session:read" line))
              (should (string-search "watching" line)))
            ;; live: the host types; the peer draws the ❯ line
            (with-current-buffer host-buf (efrit-agent--add-user-message "do the thing"))
            (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                (string-search "❯ do the thing" (buffer-string))))))
            ;; drawn once in each buffer
            (should (= 1 (with-current-buffer host-buf (cl-count ?❯ (buffer-string)))))
            (should (= 1 (with-current-buffer peer-buf (cl-count ?❯ (buffer-string)))))
            ;; a tool row and a note
            (efrit-publish 'tool-start `((:session-id . ,sid) (:tool . "read_file") (:tool-id . "t1") (:input . nil)))
            (efrit-publish 'tool-result `((:session-id . ,sid) (:tool . "read_file") (:tool-id . "t1")
                                          (:result . "contents") (:success . t) (:elapsed . 0.1)))
            (efrit-publish 'note `((:session-id . ,sid) (:kind . sandbox) (:face . warning) (:text . "⛨ allowed")))
            (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                (and (string-search "read_file" (buffer-string))
                                                     (string-search "⛨ allowed" (buffer-string)))))))
            ;; streamed text: deltas on the host, whole-message updates on the peer
            (efrit-publish 'text-delta `((:session-id . ,sid) (:text . "The answer ")))
            (efrit-publish 'text-delta `((:session-id . ,sid) (:text . "is **42**.")))
            (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                (string-search "The answer is" (buffer-string))))))
            (efrit-publish 'text-end `((:session-id . ,sid)))
            (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                (and (string-search "The answer is 42." (buffer-string))
                                                     (null efrit-agent--streaming-message))))))
            ;; the log holds one message.updated for that message, final text, not streaming
            (let ((msgs (cl-remove-if-not (lambda (e) (equal (alist-get 'ev (cdr e)) "message.updated"))
                                          (cdr (gethash sid efrit-sync-host--logs)))))
              (should (= 1 (length msgs)))
              (should (equal "The answer is **42**." (alist-get 'text (cdar msgs))))
              (should (eq :false (alist-get 'streaming (cdar msgs)))))
            ;; no echo: the peer's renders were :remote; the host logged nothing extra for them
            (let ((n (length (cdr (gethash sid efrit-sync-host--logs)))))
              (accept-process-output nil 0.2)
              (should (= n (length (cdr (gethash sid efrit-sync-host--logs))))))
            ;; a second peer joins late: replay gives it the whole transcript
            (let ((link2 (efrit-sync-connect "local")))
              (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link2) 'ready))))
              (let ((buf2 (save-window-excursion (efrit-sync-subscribe link2 sid))))
                (should (test-sh--pump (lambda () (with-current-buffer buf2
                                                    (and (string-search "do the thing" (buffer-string))
                                                         (string-search "The answer is 42." (buffer-string))
                                                         (string-search "synchronized" (buffer-string)))))))
                (kill-buffer buf2)))
            (kill-buffer peer-buf))
          ;; revoke while connected: the next frame ends the link
          (efrit-sync-auth-revoke-device (alist-get 'id (car (efrit-sync-auth-devices))))
          (efrit-sync-peer--send link (efrit-sync-wire-frame "ping" "n" 1))
          (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'closed))))
          (should (string-search "revoked" (car (car (efrit-sync-devices-lines)))))))
      (kill-buffer host-buf))))

(ert-deftest test-sync-host-announces-sessions-opened-and-closed-after-the-connect ()
  "A peer's session list follows the host: an agent opened after the
connect appears in it without a request, and a killed one leaves it
\(2026-12-10 live, phase 2: the peer's list was the one from connect
time, without the agent the host had just made)."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((code (efrit-sync-pairing-new '("session:read")))
           (link (efrit-sync-connect "local" code))
           (ids (lambda () (mapcar (lambda (m) (alist-get 'id m)) (efrit-sync-link-sessions link)))))
      (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
      ;; the first list, asked for at connect: whatever agents exist
      (accept-process-output nil 0.2)
      (let ((before (funcall ids))
            (host-buf (generate-new-buffer "*efrit[late]*"))
            (sid nil))
        ;; a new agent after the connect: announced, not asked for
        (with-current-buffer host-buf
          (efrit-agent-mode)
          (efrit-agent--init-regions) (efrit-agent--setup-regions)
          (setq sid (efrit-repl-session-id (efrit-agent-repl-session host-buf))))
        (should-not (member sid before))
        (should (test-sh--pump (lambda () (member sid (funcall ids)))))
        (message "peer list after open: %S" (funcall ids))
        ;; closing it: gone from the list after the kill
        (kill-buffer host-buf)
        (should (test-sh--pump (lambda () (not (member sid (funcall ids))))))
        (message "peer list after kill: %S" (funcall ids))
        ;; the same list again sends nothing: the announced set is current
        (let ((sent 0))
          (cl-letf (((symbol-function 'efrit-sync-host--send)
                     (lambda (&rest _) (cl-incf sent))))
            (efrit-sync-host--announce-sessions))
          (should (= 0 sent)))))))

(ert-deftest test-sync-host-denies-out-of-scope-and-unknown-frames ()
  "A device paired with no session:read gets `denied' for session.list;
an unknown frame type is answered with `unknown' and the link stays up;
a frame that is not JSON ends the link; the host refuses a second
unknown device without a code."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((code (efrit-sync-pairing-new '("buffer:read")))
           (seen nil)
           (link nil))
      ;; watch what the peer gets back, from the first frame
      (cl-letf* ((real (symbol-function 'efrit-sync-peer--dispatch))
                 ((symbol-function 'efrit-sync-peer--dispatch)
                  (lambda (l f) (push (efrit-sync-wire-type f) seen) (funcall real l f))))
        (setq link (efrit-sync-connect "local" code))
        (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
        ;; the automatic session.list after welcome was denied
        (should (test-sh--pump (lambda () (member "denied" seen))))
        (efrit-sync-peer--send link (efrit-sync-wire-frame "dance" "how" "wildly"))
        (should (test-sh--pump (lambda () (member "unknown" seen))))
        (should (eq (efrit-sync-link-state link) 'ready))
        ;; garbage: a valid length, invalid JSON
        (process-send-string (efrit-sync-link-process link) (concat (unibyte-string 0 0 0 5) "(oops"))
        (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'closed))))))
    ;; unknown device, no code
    (let ((efrit-sync-auth--devices nil) (efrit-sync-auth--devices-loaded t))
      (let ((link (efrit-sync-connect "local")))
        (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'closed))))
        (should (null (efrit-sync-host-peers)))))))

(ert-deftest test-sync-host-link-reconnects-with-backoff-after-a-drop ()
  "The host drops a peer's socket: the link goes `reconnecting', comes
back after the first backoff as the same paired device, subscribes its
session buffer again from its cursor, and the counter resets.  A
second drop doubles the pause.  The user's disconnect never reconnects;
a refusal (revoked) never reconnects."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((efrit-sync-reconnect-seconds 0.2)
           (efrit-sync-reconnect-max-seconds 1)
           (host-buf (generate-new-buffer "*efrit[hostproj]*"))
           (session nil) (states nil))
      (with-current-buffer host-buf
        (efrit-agent-mode)
        (efrit-agent--init-regions) (efrit-agent--setup-regions)
        (setq session (efrit-agent-repl-session host-buf)))
      (unwind-protect
          (let* ((sid (efrit-repl-session-id session))
                 (code (efrit-sync-pairing-new '("session:read")))
                 (link (efrit-sync-connect "local" code))
                 (recorder (lambda (l state reason) (when (eq l link) (push (cons state reason) states)))))
            (add-hook 'efrit-sync-link-state-functions recorder)
            (unwind-protect
                (progn
                  (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
                  (let ((peer-buf (save-window-excursion (efrit-sync-subscribe link sid))))
                    (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                        (string-search "synchronized" (buffer-string))))))
                    (with-current-buffer host-buf (efrit-agent--add-user-message "before the drop"))
                    (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                        (string-search "❯ before the drop" (buffer-string))))))
                    (should (> (gethash sid (efrit-sync-link-cursors link) 0) 0))
                    (let ((cursor (gethash sid (efrit-sync-link-cursors link))))
                      ;; the host drops the socket (not a bye: a network fault)
                      (efrit-sync-host--drop (car (efrit-sync-host-peers)) "test fault")
                      (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'reconnecting))))
                      (should (= 1 (efrit-sync-link-attempts link)))
                      (should (memq link efrit-sync-peer--links))
                      (with-current-buffer peer-buf
                        (should (string-search "reconnecting in" (buffer-string)))
                        (should (string-search "reconnecting to local" (buffer-substring-no-properties (point-min) (point-max)))))
                      ;; back within the pause, the same device, counter reset
                      (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready)) 3))
                      (should (= 0 (efrit-sync-link-attempts link)))
                      (should (= 1 (length (efrit-sync-auth-devices))))
                      (should (= 1 (length (efrit-sync-host-peers))))
                      ;; resubscribed from the cursor: the host replays nothing already seen, new events flow
                      (should (test-sh--pump (lambda () (member sid (efrit-sync-peer-subscriptions (car (efrit-sync-host-peers)))))))
                      (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                          (string-search "reconnected to local" (buffer-string))))))
                      ;; drawn once: the resubscribe asked for events after the cursor, not a replay
                      (should (= 1 (with-current-buffer peer-buf
                                     (let ((n 0) (start 0))
                                       (while (setq start (string-search "before the drop" (buffer-string) start))
                                         (cl-incf n) (cl-incf start))
                                       n))))
                      (with-current-buffer host-buf (efrit-agent--add-user-message "after the drop"))
                      (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                          (string-search "❯ after the drop" (buffer-string))))))
                      (should (> (gethash sid (efrit-sync-link-cursors link) 0) cursor)))
                    ;; a second drop while the first attempt is pending: the pause doubles
                    (efrit-sync-host--drop (car (efrit-sync-host-peers)) "test fault 2")
                    (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'reconnecting))))
                    (let ((timer (efrit-sync-link-reconnect-timer link)))
                      (should (timerp timer))
                      ;; attempt 1 again (the counter reset on welcome): 0.2 s
                      (should (< (abs (- (float-time (time-subtract (timer--time timer) (current-time))) 0.2)) 0.15)))
                    (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready)) 3))
                    ;; the user disconnects: closed for good, no timer, out of the list
                    (efrit-sync-disconnect link)
                    (should (eq (efrit-sync-link-state link) 'closed))
                    (should-not (efrit-sync-link-reconnect-timer link))
                    (should-not (memq link efrit-sync-peer--links))
                    (accept-process-output nil 0.5)
                    (should (eq (efrit-sync-link-state link) 'closed))
                    ;; the recorder was added after the first `connecting'
                    (should (equal '(ready reconnecting connecting ready reconnecting connecting ready closed)
                                   (reverse (mapcar #'car states))))
                    (kill-buffer peer-buf)))
              (remove-hook 'efrit-sync-link-state-functions recorder))
            ;; a refusal is final: revoke, then the next frame ends the link without a reconnect
            (let ((link2 (efrit-sync-connect "local")))
              (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link2) 'ready))))
              (efrit-sync-auth-revoke-device (alist-get 'id (car (efrit-sync-auth-devices))))
              (efrit-sync-peer--send link2 (efrit-sync-wire-frame "ping" "n" 1))
              (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link2) 'closed))))
              (should-not (efrit-sync-link-reconnect-timer link2))
              (should-not (memq link2 efrit-sync-peer--links))))
        (kill-buffer host-buf)))))

(ert-deftest test-sync-host-connection-refused-is-retried-and-pending-replies-fail-cleanly ()
  "The host's listener goes away for a while: the peer's reconnect gets
`Connection refused' and keeps trying (that is the restart case, not a
final refusal); when the host is back the link is ready again.  A
request pending at the drop gets the link's own `denied' (of `link'),
delivered after the state left `ready'.  A link that never connected
\(wrong socket) is closed, not retried."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((efrit-sync-reconnect-seconds 0.2)
           (efrit-sync-reconnect-max-seconds 0.4)
           (link (efrit-sync-connect "local" (efrit-sync-pairing-new '("session:read" "buffer:read"))))
           (reply nil) (state-at-reply nil))
      (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
      ;; a request in flight when the host stops
      (efrit-sync-link-request link (efrit-sync-wire-frame "buffer.list")
                               (lambda (r) (setq reply r state-at-reply (efrit-sync-link-state link))))
      (efrit-sync-host-mode -1)
      (should (test-sh--pump (lambda () reply)))
      (should (equal "denied" (efrit-sync-wire-type reply)))
      (should (equal "link" (efrit-sync-wire-get reply "of")))
      (should (eq state-at-reply 'reconnecting))
      ;; the socket file is gone: each attempt is refused and retried
      (should (test-sh--pump (lambda () (>= (efrit-sync-link-attempts link) 2)) 3))
      (should (eq (efrit-sync-link-state link) 'reconnecting))
      ;; the host comes back
      (efrit-sync-host-mode 1)
      (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready)) 3))
      (should (= 0 (efrit-sync-link-attempts link)))
      (efrit-sync-peer-close link "test")
      ;; let the host's sentinel drop the peer: a `bye' written to the
      ;; dead socket before that is a SIGPIPE, fatal in a batch Emacs
      (should (test-sh--pump (lambda () (null (efrit-sync-host-peers))))))
    ;; never connected: told, not retried
    (let ((efrit-sync-reconnect-seconds 0.1)
          (link (efrit-sync-link--make :name "nowhere" :local-path "/nonexistent/dir/host.sock"
                                       :inbox (generate-new-buffer " *efrit-sync link*" t)
                                       :handshake (efrit-sync-auth-client-handshake)
                                       :spec (list :local t))))
      (push link efrit-sync-peer--links)
      (efrit-sync-peer--open link)
      (should (eq (efrit-sync-link-state link) 'closed))
      (should-not (efrit-sync-link-reconnect-timer link))
      (should-not (memq link efrit-sync-peer--links)))))

(ert-deftest test-sync-host-handshake-stall-closes-the-link ()
  "A host that accepts the socket and never answers: the peer gives the
link up after `efrit-sync-handshake-seconds'.  A link that never got a
welcome does not reconnect (a wrong host is told, not retried)."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let ((efrit-sync-handshake-seconds 0.3)
          (efrit-sync-reconnect-seconds 0.1))
      ;; the host side stays mute: its handshake step is a no-op
      (cl-letf (((symbol-function 'efrit-sync-host--handshake-step) #'ignore))
        (let ((link (efrit-sync-connect "local" (efrit-sync-pairing-new '("session:read")))))
          (should (eq (efrit-sync-link-state link) 'connecting))
          (should (timerp (efrit-sync-link-handshake-timer link)))
          (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'closed)) 3))
          (should-not (efrit-sync-link-handshake-timer link))
          (should-not (efrit-sync-link-reconnect-timer link))
          (should-not (memq link efrit-sync-peer--links)))))))

(defun test-sh--fake-key (n)
  "A syntactically valid ed25519 public key line distinct per N."
  (format "ssh-ed25519 %s device%d"
          (base64-encode-string (concat "\0\0\0\vssh-ed25519\0\0\0 " (make-string 32 (+ ?a n))) t) n))

(defun test-sh--connect-as (n scopes)
  "Connect to the local host as fake device N, pairing it with SCOPES.
The hello goes out inside the stub, so only this link presents key N."
  (let ((key (test-sh--fake-key n)))
    (cl-letf (((symbol-function 'efrit-sync-auth-ensure-key) (lambda () key)))
      (efrit-sync-connect "local" (efrit-sync-pairing-new scopes)))))

(defvar test-sh--seen nil
  "Frames received per link while `test-sh--record' is installed: (LINK . FRAMES).")

(defun test-sh--record (link frame)
  "`efrit-sync-peer--dispatch' advice: remember FRAME under LINK."
  (push frame (alist-get link test-sh--seen)))

(defun test-sh--replies (link)
  "A closure yielding the frames LINK received so far, oldest first.
One advice records for every link (a second `advice-add' with the
same name replaces the first, which is how the first draft of this
test lost two of its three recorders)."
  (advice-add 'efrit-sync-peer--dispatch :before #'test-sh--record)
  (lambda () (reverse (alist-get link test-sh--seen))))

(defun test-sh--reply-for (replies ref)
  "The reply frame carrying REF among REPLIES (a closure), or nil."
  (cl-find ref (funcall replies) :key (lambda (f) (efrit-sync-wire-get f "ref")) :test #'equal))

(ert-deftest test-sync-host-drive-and-approve-commands ()
  "A peer with session:drive sends a line (a turn when idle, a queue or
steer while busy), cancels, and sets the model and the level; a peer
with session:approve answers the pending question and the open modal
prompt; a read-only peer is denied each.  Loosening the level past
verify needs approve too.  The queue travels as `queue-changed';
the transcript names the device."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((host-buf (generate-new-buffer "*efrit[hostproj]*"))
           (session nil) (sent nil))
      (with-current-buffer host-buf
        (efrit-agent-mode)
        (efrit-agent--init-regions) (efrit-agent--setup-regions)
        (setq session (efrit-agent-repl-session host-buf)))
      (unwind-protect
          (cl-letf (((symbol-function 'efrit-repl-continue)
                     (lambda (_s input &rest _) (push input sent) t))
                    ((symbol-function 'efrit-models-candidates) (lambda (&optional _) '("m-small" "m-large"))))
            (let* ((sid (efrit-repl-session-id session))
                   (driver (test-sh--connect-as 1 '("session:read" "session:drive")))
                   (approver (test-sh--connect-as 2 '("session:read" "session:approve")))
                   (watcher (test-sh--connect-as 3 '("session:read"))))
              (should (test-sh--pump (lambda () (and (eq (efrit-sync-link-state driver) 'ready)
                                                     (eq (efrit-sync-link-state approver) 'ready)
                                                     (eq (efrit-sync-link-state watcher) 'ready)))))
              (let ((dr (test-sh--replies driver)) (ar (test-sh--replies approver)) (wr (test-sh--replies watcher)))
                (unwind-protect
                    (progn
                      ;; idle: a line starts a turn, shown as the device's in the host transcript
                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.send" "session" sid "text" "fix it" "ref" "r1"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r1"))))
                      (should (equal "ok" (efrit-sync-wire-type (test-sh--reply-for dr "r1"))))
                      (should (equal "sent" (efrit-sync-wire-get (test-sh--reply-for dr "r1") "did")))
                      (should (equal '("fix it") sent))
                      (with-current-buffer host-buf
                        (should (string-search "❯ fix it" (buffer-string)))
                        (should (string-search "sends: fix it" (buffer-string))))
                      ;; a watcher may not drive
                      (efrit-sync-peer--send watcher (efrit-sync-wire-frame "session.send" "session" sid "text" "no" "ref" "w1"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for wr "w1"))))
                      (should (equal "denied" (efrit-sync-wire-type (test-sh--reply-for wr "w1"))))
                      (should (equal "session:drive" (efrit-sync-wire-get (test-sh--reply-for wr "w1") "scope")))
                      (should (equal '("fix it") sent))
                      ;; busy: queue, then steer; the queue event fans out
                      (efrit-repl-loop-hold session)
                      (let ((queues nil))
                        (efrit-subscribe 'queue-changed (lambda (ev) (unless (alist-get :remote ev) (push (alist-get :texts ev) queues))))
                        (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.send" "session" sid "text" "later" "mode" "queue" "ref" "r2"))
                        (should (test-sh--pump (lambda () (test-sh--reply-for dr "r2"))))
                        (should (equal "queued" (efrit-sync-wire-get (test-sh--reply-for dr "r2") "did")))
                        (should (equal '("later") (efrit-repl-session-queue session)))
                        (should (equal '(("later")) queues)))
                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.send" "session" sid "text" "also this" "ref" "r3"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r3"))))
                      (should (equal "steered" (efrit-sync-wire-get (test-sh--reply-for dr "r3") "did")))
                      ;; the host logged the queue change for late joiners
                      (should (cl-some (lambda (e) (equal (alist-get 'ev (cdr e)) "queue-changed"))
                                       (cdr (gethash sid efrit-sync-host--logs))))
                      (efrit-repl-loop-release session)
                      (efrit-repl-session-set-queue session nil)
                      ;; set the model (one of the endpoint's), refuse an unknown one
                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.set" "session" sid "key" "model" "value" "m-large" "ref" "r4"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r4"))))
                      (should (equal "ok" (efrit-sync-wire-type (test-sh--reply-for dr "r4"))))
                      (should (equal "m-large" (efrit-session-model session)))
                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.set" "session" sid "key" "model" "value" "made-up" "ref" "r5"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r5"))))
                      (should (equal "unknown-model" (efrit-sync-wire-get (test-sh--reply-for dr "r5") "reason")))
                      ;; the level: tightening is drive; loosening past verify needs approve
                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.set" "session" sid "key" "approval" "value" "manual" "ref" "r6"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r6"))))
                      (should (equal "ok" (efrit-sync-wire-type (test-sh--reply-for dr "r6"))))
                      (should (eq 'manual (efrit-approval-level session)))
                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.set" "session" sid "key" "approval" "value" "YOLO" "ref" "r7"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r7"))))
                      (should (equal "session:approve" (efrit-sync-wire-get (test-sh--reply-for dr "r7") "scope")))
                      (should (eq 'manual (efrit-approval-level session)))
                      ;; the approver may not drive either: approve is not drive
                      (efrit-sync-peer--send approver (efrit-sync-wire-frame "session.set" "session" sid "key" "approval" "value" "YOLO" "ref" "a0"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for ar "a0"))))
                      (should (equal "session:drive" (efrit-sync-wire-get (test-sh--reply-for ar "a0") "scope")))
                      ;; the directory: a label among the host's agent directories, never a path
                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.set" "session" sid "key" "directory" "value" "/" "ref" "r8"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r8"))))
                      (should (equal "not-an-agent-directory" (efrit-sync-wire-get (test-sh--reply-for dr "r8") "reason")))
                      (let* ((other (file-name-as-directory (make-temp-file "efrit-sh-other-" t)))
                             (home (efrit-repl-session-project-root session))
                             (efrit-agent--projects (list other))
                             (label (car (rassoc other (efrit-sync-host-directories))))
                             (metas nil))
                        (unwind-protect
                            (progn
                              (should (equal label (file-name-nondirectory (directory-file-name other))))
                              ;; the labels travel in the meta
                              (should (member label (append (alist-get 'directories (efrit-sync-host--session-meta session)) nil)))
                              (efrit-subscribe 'directory-changed (lambda (ev) (push ev metas)))
                              (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.set" "session" sid "key" "directory" "value" label "ref" "r8b"))
                              (should (test-sh--pump (lambda () (test-sh--reply-for dr "r8b"))))
                              (should (equal "ok" (efrit-sync-wire-type (test-sh--reply-for dr "r8b"))))
                              (should (equal other (file-name-as-directory (efrit-repl-session-project-root session))))
                              (should metas)
                              ;; two directories with one last component get their parents
                              (let* ((twin-parent (file-name-as-directory (make-temp-file "efrit-sh-twin-" t)))
                                     (twin (file-name-as-directory (expand-file-name (file-name-nondirectory (directory-file-name other)) twin-parent))))
                                (make-directory twin)
                                (let* ((efrit-agent--projects (list other twin))
                                       (labels (mapcar #'car (efrit-sync-host-directories))))
                                  (should (= (length labels) (length (delete-dups (copy-sequence labels)))))
                                  (should (cl-every (lambda (l) (string-match-p " (" l))
                                                    (cl-remove-if-not (lambda (l) (string-prefix-p (file-name-nondirectory (directory-file-name other)) l)) labels))))
                                (delete-directory twin-parent t)))
                          (with-current-buffer host-buf (efrit-agent-set-directory home))
                          (delete-directory other t)))
                      ;; cancel
                      (efrit-repl-loop-hold session)
                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.cancel" "session" sid "ref" "r9"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r9"))))
                      (should (equal "ok" (efrit-sync-wire-type (test-sh--reply-for dr "r9"))))
                      (should (efrit-repl-session-interrupt-requested session))
                      (efrit-repl-loop-release session)
                      ;; a question: only the approver answers it
                      (with-current-buffer host-buf
                        (efrit-publish 'question `((:session-id . ,sid) (:question . "Which?") (:options . ("a" "b")))))
                      (efrit-repl-session-set-status session 'waiting)
                      (should (test-sh--pump (lambda () (eq (buffer-local-value 'efrit-agent--status host-buf) 'waiting))))
                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.answer-question" "session" sid "text" "a" "ref" "r10"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r10"))))
                      (should (equal "session:approve" (efrit-sync-wire-get (test-sh--reply-for dr "r10") "scope")))
                      (efrit-sync-peer--send approver (efrit-sync-wire-frame "session.answer-question" "session" sid "text" "b" "ref" "a1"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for ar "a1"))))
                      (should (equal "ok" (efrit-sync-wire-type (test-sh--reply-for ar "a1"))))
                      (should (equal "b" (car sent)))
                      ;; a modal prompt: the approver answers through prompt.answer, the driver may not
                      (let ((efrit-prompt--owner nil) (efrit-prompt--open nil) (efrit-prompt--last-by nil)
                            (efrit-prompt-policy-function nil) (efrit-prompt-session-policy-function nil)
                            (applied nil) (outcome nil))
                        (cl-letf (((symbol-function 'efrit-prompt--apply-later) (lambda (fn v _) (funcall fn v))))
                          (setq outcome
                                (let ((efrit-current-session-id sid))
                                  (efrit-with-prompt-turn "edit_file's sandbox request" nil
                                    (efrit-prompt-register-answerer (lambda (v) (setq applied v) v)
                                                                    '((once . "once") (no . "no")) 'sandbox "write x")
                                    (let ((pid (efrit-prompt-current-id)))
                                      ;; the prompt reached both subscribed peers? nobody subscribed yet; the
                                      ;; frames are logged for the snapshot
                                      (efrit-sync-peer--send driver (efrit-sync-wire-frame "prompt.answer" "session" sid "prompt" pid "answer" "once" "ref" "r11"))
                                      (should (test-sh--pump (lambda () (test-sh--reply-for dr "r11"))))
                                      (should (equal "session:approve" (efrit-sync-wire-get (test-sh--reply-for dr "r11") "scope")))
                                      (should-not applied)
                                      (efrit-sync-peer--send approver (efrit-sync-wire-frame "prompt.answer" "session" sid "prompt" pid "answer" "once" "ref" "a2"))
                                      (should (test-sh--pump (lambda () (test-sh--reply-for ar "a2"))))
                                      (should (equal "ok" (efrit-sync-wire-type (test-sh--reply-for ar "a2"))))
                                      ;; a second answer is stale
                                      (efrit-sync-peer--send approver (efrit-sync-wire-frame "prompt.answer" "session" sid "prompt" pid "answer" "no" "ref" "a3"))
                                      (should (test-sh--pump (lambda () (test-sh--reply-for ar "a3"))))
                                      (should (equal "stale" (efrit-sync-wire-get (test-sh--reply-for ar "a3") "reason")))
                                      applied)))))
                        (should (eq outcome 'once))
                        (should (equal (efrit-prompt-answered-by) (alist-get 'label (efrit-sync-peer-record
                                                                                   (cl-find-if (lambda (p) (member "session:approve" (efrit-sync-auth-device-scopes (efrit-sync-peer-record p))))
                                                                                               (efrit-sync-host-peers))))))
                        ;; the prompt and its answer were logged with the device's label
                        (let ((log (mapcar #'cdr (cdr (gethash sid efrit-sync-host--logs)))))
                          (should (cl-some (lambda (f) (equal (alist-get 'ev f) "prompt")) log))
                          (should (cl-some (lambda (f) (and (equal (alist-get 'ev f) "prompt-answered")
                                                            (equal (alist-get 'answer f) "once")
                                                            (stringp (alist-get 'by f))))
                                           log)))))
                  (advice-remove 'efrit-sync-peer--dispatch #'test-sh--record)
                  (setq test-sh--seen nil)))))
        (kill-buffer host-buf)))))

(ert-deftest test-sync-host-session-new-opens-an-agent-in-a-known-directory ()
  "`session.new' from a driver opens a fresh agent instance in one of the
host's directories (by label, or the first one), answers with the new
session's id and meta, and the new session is listed and
subscribable; a label the host does not know is refused; a watcher
is denied."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((root (file-name-as-directory (make-temp-file "efrit-sh-root-" t)))
           (host-buf (generate-new-buffer "*efrit[hostproj]*"))
           (session nil) (new-bufs nil))
      (with-current-buffer host-buf
        (setq default-directory root)
        (efrit-agent-mode)
        (efrit-agent--init-regions) (efrit-agent--setup-regions)
        (setq session (efrit-agent-repl-session host-buf)))
      (unwind-protect
          (let* ((driver (test-sh--connect-as 1 '("session:read" "session:drive")))
                 (watcher (test-sh--connect-as 3 '("session:read"))))
            (should (test-sh--pump (lambda () (and (eq (efrit-sync-link-state driver) 'ready)
                                                   (eq (efrit-sync-link-state watcher) 'ready)))))
            (let ((dr (test-sh--replies driver)) (wr (test-sh--replies watcher))
                  (label (car (car (efrit-sync-host-directories)))))
              (unwind-protect
                  (progn
                    (should (stringp label))
                    ;; by label
                    (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.new" "directory" label "name" "t3" "ref" "n1"))
                    (should (test-sh--pump (lambda () (test-sh--reply-for dr "n1"))))
                    (let ((reply (test-sh--reply-for dr "n1")))
                      (should (equal "ok" (efrit-sync-wire-type reply)))
                      (let* ((sid (efrit-sync-wire-get reply "session"))
                             (new (efrit-repl-session-get sid)))
                        (should (stringp sid))
                        (should new)
                        (should-not (eq new session))
                        (push (efrit-repl-session-buffer new) new-bufs)
                        (should (equal label (alist-get 'directory (efrit-sync-wire-get reply "meta"))))
                        (should (memq new (efrit-sync-host-sessions)))
                        ;; the new buffer carries the opener's note
                        (should (string-search "opened this agent"
                                               (with-current-buffer (efrit-repl-session-buffer new) (buffer-string))))
                        ;; and a peer may subscribe to it
                        (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.subscribe" "session" sid))
                        (should (test-sh--pump (lambda () (cl-find-if (lambda (f) (and (equal (efrit-sync-wire-type f) "synchronized")
                                                                                        (equal (efrit-sync-wire-get f "session") sid)))
                                                                      (funcall dr)))))))
                    ;; no label: the first directory
                    (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.new" "ref" "n2"))
                    (should (test-sh--pump (lambda () (test-sh--reply-for dr "n2"))))
                    (should (equal "ok" (efrit-sync-wire-type (test-sh--reply-for dr "n2"))))
                    (push (efrit-repl-session-buffer (efrit-repl-session-get (efrit-sync-wire-get (test-sh--reply-for dr "n2") "session"))) new-bufs)
                    ;; an unknown label
                    (efrit-sync-peer--send driver (efrit-sync-wire-frame "session.new" "directory" "nowhere (at all)" "ref" "n3"))
                    (should (test-sh--pump (lambda () (test-sh--reply-for dr "n3"))))
                    (should (equal "denied" (efrit-sync-wire-type (test-sh--reply-for dr "n3"))))
                    (should (equal "not-an-agent-directory" (efrit-sync-wire-get (test-sh--reply-for dr "n3") "reason")))
                    ;; a watcher has no session:drive
                    (efrit-sync-peer--send watcher (efrit-sync-wire-frame "session.new" "ref" "n4"))
                    (should (test-sh--pump (lambda () (test-sh--reply-for wr "n4"))))
                    (should (equal "denied" (efrit-sync-wire-type (test-sh--reply-for wr "n4"))))
                    (should (equal "session:drive" (efrit-sync-wire-get (test-sh--reply-for wr "n4") "scope"))))
                (advice-remove 'efrit-sync-peer--dispatch #'test-sh--record)
                (setq test-sh--seen nil))))
        (dolist (b new-bufs) (when (buffer-live-p b) (kill-buffer b)))
        (kill-buffer host-buf)
        (delete-directory root t)))))

(ert-deftest test-sync-host-colleague-proposes-and-the-user-sends-or-drops ()
  "A device paired under another identity with session:propose (no drive):
its RET is `session.propose', which draws a proposal row with Send and
Drop in the host's buffer and runs nothing; the transcript names it
\"IDENTITY via LABEL\"; Send runs the line as the host's user's own
turn and the proposer is told; Drop tells them too; session.send from
that device is denied; the devices list shows the identity."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((host-buf (generate-new-buffer "*efrit[hostproj]*"))
           (session nil) (sent nil))
      (with-current-buffer host-buf
        (efrit-agent-mode)
        (efrit-agent--init-regions) (efrit-agent--setup-regions)
        (setq session (efrit-agent-repl-session host-buf)))
      (unwind-protect
          (cl-letf (((symbol-function 'efrit-repl-continue)
                     (lambda (_s input &rest _) (push input sent) t)))
            (let* ((sid (efrit-repl-session-id session))
                   (key (test-sh--fake-key 4))
                   (colleague (cl-letf (((symbol-function 'efrit-sync-auth-ensure-key) (lambda () key)))
                                (efrit-sync-connect "local" (efrit-sync-pairing-new '("session:read" "session:propose") "ana")))))
              (should (test-sh--pump (lambda () (eq (efrit-sync-link-state colleague) 'ready))))
              (should (equal "ana" (alist-get 'identity (car (last (efrit-sync-auth-devices))))))
              (should (string-search "(ana)" (car (car (last (efrit-sync-devices-lines))))))
              (let ((cr (test-sh--replies colleague)))
                (unwind-protect
                    (progn
                      ;; drive is denied
                      (efrit-sync-peer--send colleague (efrit-sync-wire-frame "session.send" "session" sid "text" "run it" "ref" "c0"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for cr "c0"))))
                      (should (equal "session:drive" (efrit-sync-wire-get (test-sh--reply-for cr "c0") "scope")))
                      ;; a proposal: the row, no turn
                      (efrit-sync-peer--send colleague (efrit-sync-wire-frame "session.propose" "session" sid "text" "please add tests" "ref" "c1"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for cr "c1"))))
                      (should (equal "proposed" (efrit-sync-wire-get (test-sh--reply-for cr "c1") "did")))
                      (should-not sent)
                      (with-current-buffer host-buf
                        (should (string-search "✎ ana via" (buffer-string)))
                        (should (string-search "please add tests" (buffer-string)))
                        (should (= 1 (length efrit-sync-host--proposals))))
                      ;; the user presses Send: the line runs as theirs
                      (should (test-sh--press-button host-buf "Send"))
                      (should (test-sh--pump (lambda () (equal sent '("please add tests")))))
                      (with-current-buffer host-buf
                        (should (null efrit-sync-host--proposals))
                        (should (string-search "proposed: please add tests — sent" (buffer-string)))
                        (should (string-search "you sent ana via" (buffer-string)))
                        (should (string-search "❯ please add tests" (buffer-string))))
                      ;; the proposer heard
                      (should (test-sh--pump (lambda () (cl-find-if (lambda (f) (and (equal (efrit-sync-wire-type f) "proposal")
                                                                                     (equal (efrit-sync-wire-get f "outcome") "sent")))
                                                                   (funcall cr)))))
                      ;; a second proposal, dropped
                      (efrit-sync-peer--send colleague (efrit-sync-wire-frame "session.propose" "session" sid "text" "delete everything" "ref" "c2"))
                      (should (test-sh--pump (lambda () (test-sh--reply-for cr "c2"))))
                      (should (test-sh--press-button host-buf "Drop"))
                      (should (equal sent '("please add tests")))
                      (with-current-buffer host-buf
                        (should (string-search "delete everything — dropped" (buffer-string))))
                      (should (test-sh--pump (lambda () (cl-find-if (lambda (f) (and (equal (efrit-sync-wire-type f) "proposal")
                                                                                     (equal (efrit-sync-wire-get f "outcome") "dropped")))
                                                                   (funcall cr)))))
                      ;; the peer buffer's prompt says what it may do
                      (let ((peer-buf (save-window-excursion (efrit-sync-subscribe colleague sid))))
                        (unwind-protect
                            (should (string-prefix-p "propose to " (with-current-buffer peer-buf (efrit-sync-peer--prompt-text))))
                          (kill-buffer peer-buf))))
                  (advice-remove 'efrit-sync-peer--dispatch #'test-sh--record)
                  (setq test-sh--seen nil)))))
        (kill-buffer host-buf)))))

(ert-deftest test-sync-host-snapshot-carries-the-open-prompt ()
  "A peer that subscribes while a modal prompt is up gets the `prompt'
event again after the replay, so it can answer it."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((host-buf (generate-new-buffer "*efrit[hostproj]*"))
           (session nil))
      (with-current-buffer host-buf
        (efrit-agent-mode)
        (efrit-agent--init-regions) (efrit-agent--setup-regions)
        (setq session (efrit-agent-repl-session host-buf)))
      (unwind-protect
          (let* ((sid (efrit-repl-session-id session))
                 (efrit-prompt--owner nil) (efrit-prompt--open nil)
                 (efrit-prompt-policy-function nil) (efrit-prompt-session-policy-function nil)
                 (efrit-current-session-id sid)
                 (link (efrit-sync-connect "local" (efrit-sync-pairing-new '("session:read" "session:approve"))))
                 (frames nil))
            (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
            (advice-add 'efrit-sync-peer--on-event :before
                        (lambda (_l f) (when (equal (efrit-sync-wire-get f "ev") "prompt") (push f frames)))
                        '((name . test-sh-prompts)))
            (unwind-protect
                (efrit-with-prompt-turn "the limits prompt" nil
                  (efrit-prompt-register-answerer #'ignore '((once . "continue") (no . "stop")) 'limits "50 iterations")
                  (let ((peer-buf (save-window-excursion (efrit-sync-subscribe link sid))))
                    (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                        (string-search "synchronized" (buffer-string))))))
                    ;; logged once (register) + sent once more in the snapshot: two frames, one row
                    (should (= 2 (length frames)))
                    (should (equal (efrit-prompt-current-id) (efrit-sync-wire-get (car frames) "prompt-id")))
                    (with-current-buffer peer-buf
                      (should (string-search "the host asks: the limits prompt" (buffer-string)))
                      (should (string-search "50 iterations" (buffer-string)))
                      (should (string-search "continue" (buffer-string)))
                      ;; drawn once although it arrived twice
                      (should (= 1 (how-many "the host asks" (point-min) (point-max)))))
                    (kill-buffer peer-buf)))
              (advice-remove 'efrit-sync-peer--on-event 'test-sh-prompts)))
        (kill-buffer host-buf)))))

(defun test-sh--press-button (buf text)
  "In BUF press the first widget button whose label contains TEXT; non-nil when found.
Widget buttons live on overlays (`widget-specify-button'), so the
overlays are walked, in buffer order."
  (with-current-buffer buf
    (catch 'pressed
      (dolist (ov (sort (overlays-in (point-min) (point-max)) (lambda (a b) (< (overlay-start a) (overlay-start b)))))
        (when-let* ((w (overlay-get ov 'button)))
          (when (and (eq (car w) 'push-button)
                     (string-search text (format "%s" (widget-get w :value))))
            (widget-apply w :notify w)
            (throw 'pressed t))))
      nil)))

(ert-deftest test-sync-peer-drives-the-host-from-its-own-input ()
  "In a peer buffer with session:drive and session:approve: RET in the
input sends the line and the host starts the turn; the host's modal
prompt appears as a row with one button per answer, and pressing one
answers it on the host with the device's label; the model's question
shows and a pressed option answers it through the host; a read-only
peer gets greyed rows instead of buttons.  The header reads the host's
meta and its model menu sends session.set."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((host-buf (generate-new-buffer "*efrit[hostproj]*"))
           (session nil) (sent nil))
      (with-current-buffer host-buf
        (efrit-agent-mode)
        (efrit-agent--init-regions) (efrit-agent--setup-regions)
        (setq session (efrit-agent-repl-session host-buf)))
      (unwind-protect
          (cl-letf (((symbol-function 'efrit-repl-continue)
                     (lambda (_s input &rest _) (push input sent) t))
                    ((symbol-function 'efrit-models-candidates) (lambda (&optional _) '("m-small" "m-large"))))
            (let* ((sid (efrit-repl-session-id session))
                   (driver (test-sh--connect-as 1 '("session:read" "session:drive" "session:approve")))
                   (watcher (test-sh--connect-as 2 '("session:read"))))
              (should (test-sh--pump (lambda () (and (eq (efrit-sync-link-state driver) 'ready)
                                                     (eq (efrit-sync-link-state watcher) 'ready)))))
              (let ((peer-buf (save-window-excursion (efrit-sync-subscribe driver sid)))
                    (watch-buf (save-window-excursion (efrit-sync-subscribe watcher sid))))
                (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                    (string-search "synchronized" (buffer-string))))))
                (should (test-sh--pump (lambda () (with-current-buffer watch-buf
                                                    (string-search "synchronized" (buffer-string))))))
                ;; the peer buffer is a driving one: mode, prompt, header label
                (with-current-buffer peer-buf
                  (should efrit-sync-peer-mode)
                  (should (string-search "local>" (buffer-substring-no-properties (point-min) (point-max))))
                  (should (equal "⇄ local" (substring-no-properties (efrit-agent-settings-link-label))))
                  (should (equal (alist-get 'model efrit-sync-peer--meta) (efrit-session-model session)))
                  ;; type and RET: the line goes to the host, which starts the turn
                  (goto-char (point-max))
                  (insert "rename the thing")
                  (efrit-sync-peer-send))
                (should (test-sh--pump (lambda () (equal sent '("rename the thing")))))
                ;; the host echoes it as a user line on every peer; the draft is gone
                (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                    (string-search "❯ rename the thing" (buffer-string))))))
                (should (test-sh--pump (lambda () (with-current-buffer watch-buf
                                                    (string-search "❯ rename the thing" (buffer-string))))))
                (with-current-buffer peer-buf (should (equal "" (or (efrit-agent--get-input) ""))))
                ;; the watcher cannot send: the scope check refuses before anything goes out
                (with-current-buffer watch-buf
                  (should efrit-sync-peer-mode)
                  (should (string-search "read-only" (buffer-substring-no-properties (point-min) (point-max))))
                  (goto-char (point-max)) (insert "no")
                  (should-error (efrit-sync-peer-send) :type 'user-error)
                  (efrit-agent--clear-input))
                ;; the header's model menu sends session.set
                (with-current-buffer peer-buf
                  (efrit-agent-settings--set "model" "m-large"))
                (should (test-sh--pump (lambda () (equal "m-large" (efrit-session-model session)))))
                (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                    (equal "m-large" (alist-get 'model efrit-sync-peer--meta))))))
                (with-current-buffer peer-buf
                  (should (equal "m-large" (efrit-agent-settings-model-label))))
                ;; a modal prompt on the host: rows with buttons on the peer, greyed on the watcher
                (let ((efrit-prompt--owner nil) (efrit-prompt--open nil) (efrit-prompt--last-by nil)
                      (efrit-prompt-policy-function nil) (efrit-prompt-session-policy-function nil)
                      (efrit-current-session-id sid)
                      (outcome nil))
                  (cl-letf (((symbol-function 'efrit-prompt--apply-later) (lambda (fn v _) (funcall fn v))))
                    (setq outcome
                          (efrit-with-prompt-turn "shell_exec's sandbox request" nil
                            (let ((answer nil))
                              (efrit-prompt-register-answerer (lambda (v) (setq answer v))
                                                              '((once . "once") (no . "no")) 'sandbox "run make")
                              (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                                  (string-search "the host asks: shell_exec's sandbox request" (buffer-string))))))
                              (should (test-sh--pump (lambda () (with-current-buffer watch-buf
                                                                  (string-search "may watch, not answer" (buffer-string))))))
                              (with-current-buffer peer-buf
                                (should (string-search "run make" (buffer-string))))
                              ;; the watcher has no button to press
                              (should-not (test-sh--press-button watch-buf "once"))
                              ;; the peer presses "once": the host applies it
                              (should (test-sh--press-button peer-buf "once"))
                              (should (test-sh--pump (lambda () answer)))
                              answer))))
                  (should (eq outcome 'once))
                  (should (stringp (efrit-prompt-answered-by)))
                  ;; both peers see the prompt folded into its outcome
                  (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                      (string-search "answered by" (buffer-string))))))
                  (should (test-sh--pump (lambda () (with-current-buffer watch-buf
                                                      (string-search "answered by" (buffer-string)))))))
                ;; a question from the model: the peer's option answers through the host
                (with-current-buffer host-buf
                  (efrit-publish 'question `((:session-id . ,sid) (:question . "Deploy where?") (:options . ("staging" "prod")))))
                (efrit-repl-session-set-status session 'waiting)
                (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                    (and (string-search "Deploy where?" (buffer-string))
                                                         (eq efrit-agent--status 'waiting))))))
                (with-current-buffer peer-buf
                  ;; the 1-9 keys and widgets go through efrit-agent--select-option → the host
                  (should (efrit-agent--select-option 1)))
                (should (test-sh--pump (lambda () (equal "staging" (car sent)))))
                (should (test-sh--pump (lambda () (with-current-buffer peer-buf
                                                    (and (string-search "❯ staging" (buffer-string))
                                                         (eq efrit-agent--status 'working))))))
                (kill-buffer peer-buf) (kill-buffer watch-buf))))
        (kill-buffer host-buf)))))

(ert-deftest test-sync-host-ssh-command-comes-from-tramp ()
  "The forward command uses TRAMP's login program and args, -N, the
Unix-socket -L, and the host; no shell string."
  (let ((cmd (efrit-sync-peer--ssh-command "me@box" "/tmp/l.sock" "./x/host.sock")))
    (should (equal "ssh" (car cmd)))
    (should (member "-N" cmd))
    (should (member "/tmp/l.sock:./x/host.sock" cmd))
    (should (member "box" cmd))
    (should (member "me" cmd))
    (should-not (cl-some (lambda (a) (string-match-p "[;&|]" a)) cmd))))

(provide 'test-sync-host)
;;; test-sync-host.el ends here
