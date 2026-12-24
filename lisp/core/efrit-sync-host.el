;;; efrit-sync-host.el --- Serve efrit sessions to other Emacsen -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, comm

;;; Commentary:

;; The host side of efrit-sync: the Emacs that runs the agent lets
;; other Emacsen watch (0.26) and later drive its sessions.
;;
;; Transport: a Unix socket under `efrit-data-directory'/sync/, mode
;; 0600, so only this OS user reaches it; a peer on another machine
;; forwards it over ssh (efrit-sync-peer).  Nothing listens on TCP in
;; 0.26 (TLS with a pinned certificate is 0.28).
;;
;; Each connection goes through the handshake of efrit-sync-auth
;; before any other frame is read.  After it, every frame is checked
;; against the device's scopes before it is acted on; a frame type the
;; host does not know is answered with `unknown' and skipped, so an
;; older host survives a newer peer.
;;
;; Sessions: the host subscribes to every efrit event
;; (`efrit-subscribe' on `t'), keeps a bounded per-session log of the
;; wire form (`efrit-sync-event-json'), and fans each new entry out to
;; the peers subscribed to that session.  Streamed text is not logged
;; as deltas: the host sends `message.updated' with the whole message
;; so far on a timer, and one more on `text-end'.  A peer that
;; subscribes gets a snapshot (the session's meta and the log from its
;; cursor, or from the start), then live events.  Events marked
;; `:remote' (a peer's own rendering of received events) are never
;; re-sent: that is the echo guard.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-config)
(require 'efrit-events)
(require 'efrit-sync-wire)
(require 'efrit-sync-auth)

;; the TLS listener (efrit-sync-tls) is loaded when a bind address is set
(defvar efrit-sync-tls-bind)
(defvar efrit-sync-tls-port)
(defvar efrit-sync-tls--listener)
(declare-function efrit-sync-tls-start-listener "efrit-sync-tls" (socket))
(declare-function efrit-sync-tls-stop-listener "efrit-sync-tls")
(declare-function efrit-sync-tls-pairing-code "efrit-sync-tls" (code host))

(declare-function efrit-repl-session-get "efrit-repl-session" (id))
(declare-function efrit-repl-session-id "efrit-repl-session" (session))
(declare-function efrit-repl-session-title "efrit-repl-session" (session))
(declare-function efrit-repl-session-project-root "efrit-repl-session" (session))
(declare-function efrit-repl-session-status "efrit-repl-session" (session))
(declare-function efrit-repl-session-queue "efrit-repl-session" (session))
(declare-function efrit-repl-session-pending-question "efrit-repl-session" (session))
(declare-function efrit-session-model "efrit-approval" (&optional session))
(declare-function efrit-approval-level "efrit-approval" (&optional session))
(declare-function efrit-agent-buffers "efrit-agent-core")
(defvar efrit-repl-session--registry)
(defvar efrit-agent--repl-session)
(defvar efrit-agent--streaming-message)
(defvar efrit-agent-stream-flush-seconds)

(defcustom efrit-sync-log-max-events 2000
  "Events kept per session for late joiners; older ones fall off the front."
  :type 'integer
  :group 'efrit-sync)

(defcustom efrit-sync-message-flush-seconds 0.25
  "How often a streaming message's whole text is sent to peers.
Coarser than the local render (`efrit-agent-stream-flush-seconds'):
a peer re-renders the whole message each time."
  :type 'number
  :group 'efrit-sync)

;;;; Host identity and socket

(defun efrit-sync-host-id ()
  "This host's id: its own device fingerprint (a host is a device too)."
  (efrit-sync-auth-device-id))

(defun efrit-sync-host-socket-path ()
  "The Unix socket peers connect to."
  (expand-file-name "host.sock" (efrit-sync-auth-directory)))

;;;; Peers

(cl-defstruct (efrit-sync-peer (:constructor efrit-sync-peer--make))
  "One connection to a peer."
  process              ; the network process
  inbox                ; unibyte buffer of unread bytes
  handshake            ; `efrit-sync-handshake' until done
  record               ; the device record once authenticated
  (subscriptions nil)  ; session ids this peer receives
  (capabilities nil)   ; what its hello announced that we have too (`efrit-sync-capabilities-of')
  (outdated nil)       ; its hello had no capabilities array: a peer from before the list
  (connected (current-time)))

(defun efrit-sync-peer-capable-p (peer capability)
  "Whether PEER announced CAPABILITY (a string of `efrit-sync-capabilities')."
  (and (member capability (efrit-sync-peer-capabilities peer)) t))

(defvar efrit-sync-host--peers nil
  "The live peers.")

(defvar efrit-sync-host--server nil
  "The listening process, or nil.")

(defvar efrit-sync-host-peer-dropped-functions nil
  "Called with a peer that was dropped, after it left `efrit-sync-host--peers'.")

(defun efrit-sync-host-peers ()
  "The authenticated peers."
  (cl-remove-if-not #'efrit-sync-peer-record efrit-sync-host--peers))

(defun efrit-sync-host--send (peer frame)
  "Send FRAME (an alist) to PEER; a dead process is dropped quietly.
A frame that cannot be encoded is skipped, not sent: that is this
side's fault, not the socket's, and the same frame would come back
from the log at every resubscribe and drop the peer again."
  (let ((proc (efrit-sync-peer-process peer))
        (bytes (condition-case err
                   (efrit-sync-wire-encode frame)
                 (error (efrit-log 'warn "efrit-sync: cannot encode a %s frame for %s: %s"
                                   (efrit-sync-wire-type frame) (efrit-sync-host--peer-name peer)
                                   (error-message-string err))
                        nil))))
    (when (and bytes (process-live-p proc))
      (condition-case err
          (process-send-string proc bytes)
        (error (efrit-log 'warn "efrit-sync: send to %s failed: %s"
                          (efrit-sync-host--peer-name peer) (error-message-string err))
               (efrit-sync-host--drop peer "send-failed"))))))

(defun efrit-sync-host--peer-name (peer)
  (or (and (efrit-sync-peer-record peer) (alist-get 'label (efrit-sync-peer-record peer)))
      "unpaired peer"))

(defun efrit-sync-host--drop (peer reason)
  "Close PEER's connection and forget it; a peer already gone is left alone.
Reached twice on an ordinary failure (`efrit-sync-host--bye' whose
send fails drops, then drops again), and once is what the hooks and
the `sync-peer-left' event want."
  (when (memq peer efrit-sync-host--peers)
    (efrit-log 'info "efrit-sync: peer %s dropped (%s)" (efrit-sync-host--peer-name peer) reason)
    (setq efrit-sync-host--peers (delq peer efrit-sync-host--peers))
    (when (buffer-live-p (efrit-sync-peer-inbox peer))
      (kill-buffer (efrit-sync-peer-inbox peer)))
    (let ((proc (efrit-sync-peer-process peer)))
      (when (process-live-p proc)
        (set-process-sentinel proc nil)
        (delete-process proc)))
    (run-hook-with-args 'efrit-sync-host-peer-dropped-functions peer)
    (efrit-publish 'sync-peer-left `((:label . ,(efrit-sync-host--peer-name peer)) (:reason . ,reason)))))

(defun efrit-sync-host--bye (peer reason)
  "Tell PEER why and close.
A peer whose socket already went but whose sentinel has not run yet
is dropped without the write: in a batch Emacs (CI, the test suite)
SIGPIPE is not ignored, and a write to such a socket ends the process."
  (let ((proc (efrit-sync-peer-process peer)))
    (when (process-live-p proc)
      ;; give a pending close its sentinel before writing
      (accept-process-output proc 0))
    (when (process-live-p proc)
      (efrit-sync-host--send peer (efrit-sync-wire-frame "bye" "reason" reason))))
  (efrit-sync-host--drop peer reason))

;;;; Accepting and reading

(defun efrit-sync-host--accept (server client _message)
  "`make-network-process' log function: CLIENT connected to SERVER."
  (ignore server)
  (let ((peer (efrit-sync-peer--make
               :process client
               :inbox (generate-new-buffer " *efrit-sync peer*" t)
               :handshake (efrit-sync-auth-host-handshake (efrit-sync-host-id)))))
    (with-current-buffer (efrit-sync-peer-inbox peer) (set-buffer-multibyte nil))
    (push peer efrit-sync-host--peers)
    (set-process-coding-system client 'binary 'binary)
    (set-process-filter client (lambda (proc bytes) (efrit-sync-host--filter peer proc bytes)))
    (set-process-sentinel client (lambda (_proc event)
                                   (unless (string-match-p "open" event)
                                     (efrit-sync-host--drop peer (string-trim event)))))
    (efrit-log 'debug "efrit-sync: connection opened")))

(defun efrit-sync-host--filter (peer _proc bytes)
  "Bytes from PEER: frame them, then handshake or dispatch.
Before the handshake is done the frames are read on the small budget
\(`efrit-sync-wire-feed' with HANDSHAKE); a frame that ends the peer
ends the loop, so the frames behind it are not stepped on a dead
peer."
  (condition-case err
      (let ((frames (efrit-sync-wire-feed (efrit-sync-peer-inbox peer) bytes
                                          (null (efrit-sync-peer-record peer)))))
        (while (and frames (memq peer efrit-sync-host--peers))
          (let ((frame (pop frames)))
            (if (efrit-sync-peer-record peer)
                ;; a frame read in the same feed as the `auth' that
                ;; finished the handshake has the handshake shape
                (efrit-sync-host--dispatch peer (efrit-sync-wire-as-alist frame))
              (efrit-sync-host--handshake-step peer frame)))))
    (efrit-sync-protocol-error
     (efrit-sync-host--bye peer (format "protocol: %s" (cadr err))))
    (error
     (efrit-log 'warn "efrit-sync: error handling a frame from %s: %s"
                (efrit-sync-host--peer-name peer) (error-message-string err))
     (efrit-sync-host--bye peer "internal-error"))))

(defun efrit-sync-host--handshake-step (peer frame)
  "Advance PEER's handshake with FRAME.
The capabilities ride on the handshake frames: the `hello' announces
the peer's, the `welcome' carries ours.  They are read and added here,
around `efrit-sync-auth-host-step', which owns the authentication."
  (when (equal (efrit-sync-wire-type frame) "hello")
    (setf (efrit-sync-peer-capabilities peer) (efrit-sync-capabilities-of frame)
          (efrit-sync-peer-outdated peer) (not (efrit-sync-capabilities-announced-p frame))))
  (pcase-let ((`(,reply . ,status) (efrit-sync-auth-host-step (efrit-sync-peer-handshake peer) frame)))
    (when (equal (efrit-sync-wire-type reply) "welcome")
      (setq reply (efrit-sync-with-capabilities reply)))
    (when reply (efrit-sync-host--send peer reply))
    (pcase status
      ('failed (efrit-sync-host--drop peer "handshake"))
      ('done
       (setf (efrit-sync-peer-record peer) (efrit-sync-handshake-record (efrit-sync-peer-handshake peer))
             (efrit-sync-peer-handshake peer) nil)
       (efrit-log 'info "efrit-sync: peer %s connected%s" (efrit-sync-host--peer-name peer)
                  (if (efrit-sync-peer-outdated peer)
                      " (an older efrit-sync: no capabilities)"
                    (format " (capabilities: %s)" (string-join (efrit-sync-peer-capabilities peer) " "))))
       (efrit-publish 'sync-peer-joined `((:label . ,(efrit-sync-host--peer-name peer))
                                          (:device . ,(alist-get 'id (efrit-sync-peer-record peer)))))))))

;;;; Scopes and dispatch

(defvar efrit-sync-host--commands
  '(("session.list" "session:read" efrit-sync-host--cmd-list)
    ("session.subscribe" "session:read" efrit-sync-host--cmd-subscribe)
    ("session.unsubscribe" "session:read" efrit-sync-host--cmd-unsubscribe)
    ;; drive: what the keyboard in the agent buffer does
    ("session.send" "session:drive" efrit-sync-host--cmd-send)
    ("session.cancel" "session:drive" efrit-sync-host--cmd-cancel)
    ("session.set" "session:drive" efrit-sync-host--cmd-set)
    ("session.new" "session:drive" efrit-sync-host--cmd-new)
    ;; propose: a line the host's user sends or drops (colleagues)
    ("session.propose" "session:propose" efrit-sync-host--cmd-propose)
    ;; approve: stand in for the user at a question or a modal prompt
    ("session.answer-question" "session:approve" efrit-sync-host--cmd-answer-question)
    ("prompt.answer" "session:approve" efrit-sync-host--cmd-prompt-answer)
    ("ping" nil efrit-sync-host--cmd-ping))
  "(TYPE SCOPE HANDLER): what a peer may ask, the scope it needs, who answers.
The handler runs with the session's agent buffer current (the
`session' field names it) and answers with an `ok' or `denied' frame
that echoes the request's `of' and `ref'.  Other libraries add their
commands with `efrit-sync-host-define-command' (efrit-sync-share).")

(defun efrit-sync-host-define-command (type scope handler)
  "Register TYPE as a host command needing SCOPE (or nil), answered by HANDLER (PEER FRAME)."
  (setf (alist-get type efrit-sync-host--commands nil nil #'equal) (list scope handler)))

(defun efrit-sync-host--dispatch (peer frame)
  "Act on FRAME from authenticated PEER after the scope check."
  (let* ((type (efrit-sync-wire-type frame))
         (entry (assoc type efrit-sync-host--commands)))
    (cond
     ((null type) (efrit-sync-host--bye peer "no-type"))
     ((null entry)
      (efrit-sync-host--send peer (efrit-sync-wire-frame "unknown" "of" type)))
     ((and (nth 1 entry) (not (efrit-sync-auth-allowed-p (efrit-sync-peer-record peer) (nth 1 entry))))
      (efrit-log 'warn "efrit-sync: %s asked %s without %s" (efrit-sync-host--peer-name peer) type (nth 1 entry))
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "scope" (nth 1 entry))))
     ;; a device revoked while connected: the next frame ends it
     ((efrit-sync-auth-device-revoked-p (efrit-sync-auth-device (alist-get 'id (efrit-sync-peer-record peer))))
      (efrit-sync-host--bye peer "revoked"))
     (t (funcall (nth 2 entry) peer frame)))))

(defun efrit-sync-host--reply (frame type &rest fields)
  "A reply frame of TYPE to request FRAME: echoes its type as `of' and its `ref'."
  (apply #'efrit-sync-wire-frame type
         "of" (efrit-sync-wire-type frame)
         (append (when-let* ((ref (efrit-sync-wire-get frame "ref"))) (list "ref" ref))
                 fields)))

;;;; Driving a session: commands run as the keyboard would
;;
;; Each command names a session; the handler finds its agent buffer
;; and calls the function the key calls there (`efrit-agent-input-send'
;; is the input line itself, so its pieces are called instead: the
;; busy-submit functions, `efrit-agent--repl-send', `efrit-agent-cancel',
;; `efrit-agent-set-directory', `efrit-session-set-model',
;; `efrit-approval-set').  Nothing here has a path of its own into the
;; loop, so a peer can do exactly what the host's user can, no more.
;; The line a peer sends shows in the transcript with the device
;; label, so both sides know who said what.

(declare-function efrit-repl-session-buffer "efrit-repl-session" (session))
(declare-function efrit-agent--add-user-message "efrit-agent-render" (text &optional kind))
(declare-function efrit-agent--repl-send "efrit-agent-input" (input &optional api-input))
(declare-function efrit-agent--session-busy-p "efrit-agent-input")
(declare-function efrit-agent-busy-submit-queue "efrit-agent-input" (input))
(declare-function efrit-agent-busy-submit-steer "efrit-agent-input" (input))
(declare-function efrit-agent--answer-question "efrit-agent-input" (text))
(declare-function efrit-agent-cancel "efrit-agent")
(declare-function efrit-agent-set-directory "efrit-agent-instances" (directory))
(declare-function efrit-session-set-model "efrit-approval" (model &optional session))
(declare-function efrit-approval-set "efrit-approval" (level &optional session))
(declare-function efrit-approval-level-p "efrit-approval" (name))
(declare-function efrit-approval-level-property "efrit-approval" (level key))
(declare-function efrit-models-candidates "efrit-models" (&optional refresh))
(defvar efrit-agent--status)
(defvar efrit-agent--pending-question)

(defun efrit-sync-host--session-buffer (frame)
  "The live agent buffer of the session FRAME names, or nil."
  (when-let* ((id (efrit-sync-wire-get frame "session"))
              (session (and (stringp id) (fboundp 'efrit-repl-session-get) (efrit-repl-session-get id)))
              (buffer (and (memq session (efrit-sync-host-sessions)) (efrit-repl-session-buffer session))))
    (and (buffer-live-p buffer) buffer)))

(defmacro efrit-sync-host--in-session (peer frame &rest body)
  "Run BODY in the agent buffer of the session FRAME names; deny when there is none.
An error in BODY is answered as `denied' with the message, so a bad
request cannot take the connection down."
  (declare (indent 2))
  (let ((buffer (make-symbol "buffer")))
    `(let ((,buffer (efrit-sync-host--session-buffer ,frame)))
       (if (null ,buffer)
           (efrit-sync-host--send ,peer (efrit-sync-host--reply ,frame "denied" "reason" "no-such-session"))
         (condition-case err
             (with-current-buffer ,buffer ,@body)
           (error
            (efrit-log 'warn "efrit-sync: %s from %s failed: %s" (efrit-sync-wire-type ,frame)
                       (efrit-sync-host--peer-name ,peer) (error-message-string err))
            (efrit-sync-host--send ,peer (efrit-sync-host--reply ,frame "denied" "reason"
                                                                 (error-message-string err)))))))))

(defun efrit-sync-host--by (peer)
  "How PEER is named in the transcript, the prompt mailbox and the grant history.
One of your own devices is its label; a colleague's device is
\"IDENTITY via LABEL\", so what they did is theirs wherever it is
written down (the identity is the one on the device record, set when
the pairing code was made)."
  (let* ((record (efrit-sync-peer-record peer))
         (label (efrit-sync-host--peer-name peer))
         (identity (alist-get 'identity record)))
    (if (and (stringp identity) (not (equal identity (user-login-name))))
        (format "%s via %s" identity label)
      label)))

(defun efrit-sync-host--colleague-p (peer)
  "Non-nil when PEER's device belongs to someone other than this user."
  (let ((identity (alist-get 'identity (efrit-sync-peer-record peer))))
    (and (stringp identity) (not (equal identity (user-login-name))))))

(defun efrit-sync-host--cmd-send (peer frame)
  "A line from PEER: start a turn, or while one runs steer or queue by `mode'.
`mode' is \"send\" (the default: a turn when idle, else steer as RET
does), \"steer\", or \"queue\".  A session waiting on a question
takes the line as the answer, as the input line would, so the peer
needs `session:approve' then: answering the model is what that scope
is, whichever command carries the answer."
  (efrit-sync-host--in-session peer frame
    (let* ((text (efrit-sync-wire-get frame "text"))
           (mode (or (efrit-sync-wire-get frame "mode") "send"))
           (by (efrit-sync-host--by peer)))
      (cond
       ((or (not (stringp text)) (string-empty-p (string-trim text)))
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "empty")))
       ((not (member mode '("send" "steer" "queue")))
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "bad-mode")))
       ((and (eq efrit-agent--status 'waiting)
             (not (efrit-agent--session-busy-p))
             (not (efrit-sync-auth-allowed-p (efrit-sync-peer-record peer) "session:approve")))
        (efrit-log 'warn "efrit-sync: %s sent a line to a waiting session without session:approve" by)
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "scope" "session:approve")))
       (t
        (efrit-sync-host--note (format "%s sends: %s" by (truncate-string-to-width text 80 nil nil "…")))
        (let ((done
               (cond
                ((efrit-agent--session-busy-p)
                 (if (equal mode "queue")
                     (progn (efrit-agent-busy-submit-queue text) "queued")
                   (efrit-agent-busy-submit-steer text) "steered"))
                ((eq efrit-agent--status 'waiting)
                 (if (efrit-agent--answer-question text) "answered" "not-waiting"))
                (t
                 (efrit-agent--add-user-message text)
                 (if (efrit-agent--repl-send text) "sent" "busy")))))
          (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok" "did" done))))))))

(defun efrit-sync-host--cmd-cancel (peer frame)
  "PEER cancels the session's running turn, as C-c C-k does."
  (efrit-sync-host--in-session peer frame
    (efrit-sync-host--note (format "%s cancels the turn" (efrit-sync-host--by peer)))
    (efrit-agent-cancel)
    (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok"))))

(defun efrit-sync-host--cmd-set (peer frame)
  "PEER sets `model', `approval' or `directory' of the session.
A level above `verify' (one with fewer prompts) also needs
`session:approve': loosening what the host asks for is an approval
of everything the level waves through.  A directory is taken only
when it exists on the host and is one of this Emacs's agents'
directories or under the session's current one: a peer picks among
the places the host already works in, it does not name new ones."
  (efrit-sync-host--in-session peer frame
    (let* ((key (efrit-sync-wire-get frame "key"))
           (value (efrit-sync-wire-get frame "value"))
           (by (efrit-sync-host--by peer)))
      (pcase key
        ("model"
         (require 'efrit-models)
         (cond
          ((or (null value) (eq value :null) (equal value ""))
           (efrit-session-set-model nil)
           (efrit-sync-host--note (format "%s set the model to the default" by))
           (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok")))
          ((not (stringp value))
           (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "bad-value")))
          ;; one of the endpoint's models (the cached list): a peer
          ;; does not get to name an arbitrary model id, and an empty
          ;; list allows nothing
          ((not (member value (efrit-models-candidates)))
           (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "unknown-model")))
          (t
           (efrit-session-set-model value)
           (efrit-sync-host--note (format "%s set the model to %s" by value))
           (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok")))))
        ("approval"
         (let ((level (and (stringp value) (intern value))))
           (cond
            ((not (efrit-approval-level-p level))
             (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "unknown-level")))
            ((and (efrit-sync-host--level-loosens-p level)
                  (not (efrit-sync-auth-allowed-p (efrit-sync-peer-record peer) "session:approve")))
             (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "scope" "session:approve")))
            (t
             (efrit-approval-set level)
             (efrit-sync-host--note (format "%s set the approval level to %s" by level))
             (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok"))))))
        ("directory"
         (let ((dir (and (stringp value) (efrit-sync-host-directory-for-label value))))
           (cond
            ((not (stringp value))
             (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "bad-value")))
            ((null dir)
             (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "not-an-agent-directory")))
            (t
             (require 'efrit-agent-instances)
             (efrit-agent-set-directory dir)
             (efrit-sync-host--note (format "%s moved the agent to %s" by value))
             (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok"))))))
        (_ (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "unknown-key")))))))

(declare-function efrit-agent-instance-create "efrit-agent-instances" (&optional root name))
(declare-function efrit-agent--append-to-conversation "efrit-agent-core" (text &optional properties))
(declare-function efrit-agent--seal-rendered "efrit-agent-core" (start end))
(declare-function efrit-agent--insertion-point "efrit-agent-core")
(declare-function widget-create "wid-edit")
(declare-function widget-get "wid-edit")
(defvar efrit-agent-option-widget-map)
(defvar efrit-agent--conversation-end)

(defvar-local efrit-sync-host--proposals nil
  "In an agent buffer: the proposals waiting, (ID TEXT BY START END), newest first.")

(defun efrit-sync-host--cmd-propose (peer frame)
  "PEER proposes a line: it waits in the transcript until the host's user sends or drops it.
This is `session.send' for a device whose owner may suggest but not
run things here (`session:propose' without `session:drive'): the text
shows as a proposal row with Send and Drop buttons, attributed to the
proposer; Send runs it as the user's own line (so the model, the
sandbox and the grant history see the host's user, with the proposer
named in the transcript), Drop removes it.  The proposer's device is
told which happened."
  (efrit-sync-host--in-session peer frame
    (let ((text (efrit-sync-wire-get frame "text")))
      (cond
       ((or (not (stringp text)) (string-empty-p (string-trim text)))
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "empty")))
       (t
        (let* ((id (format "prop-%d-%d" (float-time) (random 100000)))
               (by (efrit-sync-host--by peer))
               (buf (current-buffer)))
          (efrit-sync-host--draw-proposal id text by peer)
          (efrit-publish 'proposal `((:session-id . ,(efrit-repl-session-id efrit-agent--repl-session))
                                     (:proposal-id . ,id) (:text . ,text) (:by . ,by)))
          (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok" "did" "proposed" "proposal" id))
          (message "efrit-sync: %s proposes a line in %s (buttons in the buffer)" by (buffer-name buf))))))))

(defun efrit-sync-host--draw-proposal (id text by peer)
  "Draw proposal ID of TEXT from BY in the current agent buffer, with its buttons."
  (require 'wid-edit)
  (let ((buf (current-buffer)) (start nil) (end nil))
    (let ((inhibit-read-only t) (buffer-undo-list t))
      (save-excursion
        (goto-char (efrit-agent--insertion-point))
        (setq start (point))
        (insert (propertize (format "  ✎ %s proposes:\n" by) 'face 'efrit-agent-question))
        (dolist (line (split-string (string-trim-right text) "\n"))
          (insert (propertize (concat "     " line "\n") 'face 'default)))
        (insert "     ")
        (widget-create 'push-button
                       :keymap efrit-agent-option-widget-map
                       :notify (lambda (&rest _) (with-current-buffer buf (efrit-sync-host-proposal-send id)))
                       :help-echo "send this line as your own turn"
                       :button-face 'efrit-agent-option
                       :format "%[%v%]" "Send")
        (insert "  ")
        (widget-create 'push-button
                       :keymap efrit-agent-option-widget-map
                       :notify (lambda (&rest _) (with-current-buffer buf (efrit-sync-host-proposal-drop id)))
                       :help-echo "drop the proposal"
                       :button-face 'efrit-agent-option
                       :format "%[%v%]" "Drop")
        (insert "\n\n")
        (setq end (point))
        (add-text-properties start end (list 'efrit-type 'sync-proposal 'efrit-sync-proposal-id id))
        (efrit-agent--seal-rendered start end)))
    (push (list id text by (copy-marker start) (copy-marker end t) peer) efrit-sync-host--proposals)))

(defun efrit-sync-host--take-proposal (id outcome)
  "Replace proposal ID's row with its OUTCOME line; return (TEXT BY PEER) or nil."
  (when-let* ((p (assoc id efrit-sync-host--proposals)))
    (setq efrit-sync-host--proposals (delq p efrit-sync-host--proposals))
    (pcase-let ((`(,_ ,text ,by ,start ,end ,peer) p))
      (when (and (marker-position start) (marker-position end))
        (let ((inhibit-read-only t) (buffer-undo-list t))
          (save-excursion
            (delete-region start end)
            (goto-char start)
            (let ((s (point)))
              (insert (propertize (format "  ✎ %s proposed: %s — %s\n\n" by
                                          (truncate-string-to-width (string-trim text) 60 nil nil "…") outcome)
                                  'face 'shadow))
              (add-text-properties s (point) '(efrit-type sync-proposal-done))
              (efrit-agent--seal-rendered s (point))))))
      (when (and peer (memq peer efrit-sync-host--peers))
        (efrit-sync-host--send peer (efrit-sync-wire-frame "proposal" "proposal" id "outcome" outcome)))
      (list text by peer))))

(defun efrit-sync-host-proposal-send (id)
  "Send proposal ID as this user's own line: a turn, or a steer/queue while one runs."
  (interactive (list (or (car (car efrit-sync-host--proposals)) (user-error "No proposal waiting"))))
  (when-let* ((taken (efrit-sync-host--take-proposal id "sent")))
    (pcase-let ((`(,text ,by ,_) taken))
      (efrit-sync-host--note (format "you sent %s's proposal" by))
      (cond
       ((efrit-agent--session-busy-p) (efrit-agent-busy-submit-steer text))
       ((eq efrit-agent--status 'waiting) (efrit-agent--answer-question text))
       (t (efrit-agent--add-user-message text)
          (efrit-agent--repl-send text))))))

(defun efrit-sync-host-proposal-drop (id)
  "Drop proposal ID."
  (interactive (list (or (car (car efrit-sync-host--proposals)) (user-error "No proposal waiting"))))
  (when-let* ((taken (efrit-sync-host--take-proposal id "dropped")))
    (efrit-sync-host--note (format "you dropped %s's proposal" (nth 1 taken)))))

(defun efrit-sync-host--cmd-new (peer frame)
  "PEER opens a new agent instance in one of the host's directories.
`directory' is a label from `efrit-sync-host-directories' (as
`session.set' takes), or absent for the first of them; `name' names
the instance.  A provider shim (t3code) opens one per thread this
way.  The reply carries the new session's id; the buffer is not
shown, the host's user finds it in the ring and the dashboard."
  (let* ((label (efrit-sync-wire-get frame "directory"))
         (name (efrit-sync-wire-get frame "name"))
         (dirs (efrit-sync-host-directories))
         (dir (cond ((stringp label) (cdr (assoc label dirs)))
                    ((or (null label) (eq label :null)) (cdar dirs)))))
    (cond
     ((and (stringp label) (null dir))
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "not-an-agent-directory")))
     ((null dir)
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "no-agent-directory")))
     (t
      (condition-case err
          (progn
            (require 'efrit-agent-instances)
            (let* ((buf (efrit-agent-instance-create dir (and (stringp name) (not (string-empty-p name)) name)))
                   (session (buffer-local-value 'efrit-agent--repl-session buf)))
              (with-current-buffer buf
                (efrit-sync-host--note (format "%s opened this agent" (efrit-sync-host--by peer))))
              (efrit-log 'info "efrit-sync: %s opened a new agent in %s" (efrit-sync-host--peer-name peer) dir)
              (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok" "session" (efrit-repl-session-id session)
                                                                   "meta" (efrit-sync-host--session-meta session)))))
        (error
         (efrit-log 'warn "efrit-sync: session.new from %s failed: %s" (efrit-sync-host--peer-name peer)
                    (error-message-string err))
         (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" (error-message-string err)))))))))

(defun efrit-sync-host--level-loosens-p (level)
  "Non-nil when LEVEL asks less than `verify': it vouches or runs unattended beyond it."
  (or (efrit-approval-level-property level :unattended)
      (> (length (efrit-approval-level-property level :grants))
         (length (efrit-approval-level-property 'verify :grants)))))

(defvar efrit-agent--projects)

(defun efrit-sync-host-directories ()
  "The directories this Emacs's agents work in, as (LABEL . PATH), labels unique.
A label is the directory's last component; two directories with the
same last component get their parent's name too (\"src (work)\",
\"src (home)\"), and so on up until they differ.  Only the labels
cross the wire: a peer picks among the places the host already works
in and never names a path of its own (`session.set' with
\"directory\" takes a label).  Sessions' roots and
`efrit-agent--projects' both count."
  (let ((paths nil))
    (dolist (s (efrit-sync-host-sessions))
      (when-let* ((root (efrit-repl-session-project-root s)))
        (cl-pushnew (file-name-as-directory (expand-file-name root)) paths :test #'equal)))
    (dolist (p (bound-and-true-p efrit-agent--projects))
      (cl-pushnew (file-name-as-directory (expand-file-name p)) paths :test #'equal))
    (setq paths (cl-remove-if #'file-remote-p (nreverse paths)))
    (let ((out nil))
      (dolist (path paths)
        (let* ((parts (reverse (split-string (directory-file-name path) "/" t)))
               (label (or (car parts) "/"))
               (depth 1))
          ;; disambiguate against every other path with the same label
          (while (cl-some (lambda (other)
                            (and (not (equal other path))
                                 (equal (efrit-sync-host--label-of other depth) (efrit-sync-host--label-of path depth))))
                          paths)
            (cl-incf depth))
          (setq label (efrit-sync-host--label-of path depth))
          (push (cons label path) out)))
      (nreverse out))))

(defun efrit-sync-host--label-of (path depth)
  "PATH's label with DEPTH trailing components: \"last\", then \"last (parent)\", ..."
  (let* ((parts (reverse (split-string (directory-file-name path) "/" t)))
         (last (or (car parts) "/"))
         (parents (seq-take (cdr parts) (1- depth))))
    (if parents
        (format "%s (%s)" last (string-join (reverse parents) "/"))
      last)))

(defun efrit-sync-host-directory-for-label (label)
  "The host path behind LABEL from `efrit-sync-host-directories', or nil."
  (cdr (assoc label (efrit-sync-host-directories))))

(defun efrit-sync-host--cmd-answer-question (peer frame)
  "PEER answers the model's pending question with `text', as the input line would."
  (efrit-sync-host--in-session peer frame
    (let ((text (efrit-sync-wire-get frame "text")))
      (cond
       ((not (and (stringp text) (not (string-empty-p (string-trim text)))))
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "empty")))
       ((not (and (eq efrit-agent--status 'waiting) efrit-agent--pending-question))
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "no-question")))
       (t
        (efrit-sync-host--note (format "%s answers the question: %s" (efrit-sync-host--by peer) text))
        (efrit-agent--answer-question text)
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok")))))))

(defun efrit-sync-host--cmd-prompt-answer (peer frame)
  "PEER answers the open modal prompt `prompt' with `answer' (a name, or a list of names).
The answer goes through `efrit-prompt-answer-remote': first answer
wins, the prompt applies it as its key would, the transcript says
who.  A prompt of another session is not this session's to answer."
  (let* ((id (efrit-sync-wire-get frame "prompt"))
         (answer (efrit-sync-wire-get frame "answer"))
         (session (efrit-sync-wire-get frame "session"))
         (current (efrit-prompt-current)))
    (cond
     ((not (stringp id))
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "no-prompt-id")))
     ((and current session (plist-get current :session-id)
           (not (equal session (plist-get current :session-id))))
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "other-session")))
     (t
      (let ((got (efrit-prompt-answer-remote id (if (vectorp answer) (append answer nil) answer)
                                             (efrit-sync-host--by peer))))
        (efrit-sync-host--send peer (if (eq got 'ok)
                                        (efrit-sync-host--reply frame "ok" "prompt" id)
                                      (efrit-sync-host--reply frame "denied" "reason" (symbol-name got) "prompt" id))))))))

(defun efrit-sync-host--note (text)
  "A transcript line in the current agent buffer about what a peer did."
  (when (bound-and-true-p efrit-agent--repl-session)
    (efrit-publish 'note `((:session-id . ,(efrit-repl-session-id efrit-agent--repl-session))
                           (:text . ,(concat "⇄ " text)) (:face . shadow) (:kind . sync)))))

(defun efrit-sync-host--cmd-ping (peer frame)
  (efrit-sync-host--send peer (efrit-sync-wire-frame "pong" "n" (or (efrit-sync-wire-get frame "n") 0))))

;;;; Sessions on offer

(defun efrit-sync-host--session-meta (session)
  "The meta frame fields of SESSION: what the snapshot and `session-meta' carry."
  (let ((root (efrit-repl-session-project-root session)))
    (list (cons 'id (efrit-repl-session-id session))
          (cons 'title (or (efrit-repl-session-title session) ""))
          ;; the directory's last component only: the host's paths stay home
          (cons 'directory (if root (file-name-nondirectory (directory-file-name root)) ""))
          (cons 'status (symbol-name (or (efrit-repl-session-status session) 'idle)))
          (cons 'model (or (ignore-errors (efrit-session-model session)) ""))
          (cons 'approval (symbol-name (or (ignore-errors (efrit-approval-level session)) 'verify)))
          (cons 'queue (vconcat (mapcar #'substring-no-properties (efrit-repl-session-queue session))))
          ;; the labels a peer may move this agent to (`session.set'
          ;; with "directory"); the paths stay here
          (cons 'directories (vconcat (mapcar #'car (efrit-sync-host-directories)))))))

(defun efrit-sync-host-sessions ()
  "The REPL sessions a peer may see: those with a live agent buffer."
  (let ((out nil))
    (dolist (b (if (fboundp 'efrit-agent-buffers) (efrit-agent-buffers) nil))
      (when-let* ((s (buffer-local-value 'efrit-agent--repl-session b)))
        (push s out)))
    (nreverse out)))

(defvar efrit-sync-host--announced nil
  "The session ids the peers were last sent in a `sessions' frame.")

(defun efrit-sync-host--sessions-frame ()
  "The `sessions' frame: every session a peer may see, with its meta."
  (let ((sessions (efrit-sync-host-sessions)))
    (setq efrit-sync-host--announced (mapcar #'efrit-repl-session-id sessions))
    (efrit-sync-wire-frame "sessions"
                           "sessions" (vconcat (mapcar #'efrit-sync-host--session-meta sessions)))))

(defun efrit-sync-host--cmd-list (peer _frame)
  (efrit-sync-host--send peer (efrit-sync-host--sessions-frame)))

(defun efrit-sync-host--announce-sessions ()
  "Send every peer with session:read the session list when it changed.
A peer asks for the list once, at connect.  An agent opened or
closed after that stayed out of its list until it reconnected
\(2026-12-10 live, phase 2: the host's new scratch agent was missing
from the peer's list; `efrit-sync-sessions' offered the old ones).
Called on `session-opened' and after a session is forgotten; sends
nothing when the set of ids is what the peers already have.  A peer
with the `expect' capability takes no list it did not ask for: it
gets `sessions.changed' and asks."
  (when efrit-sync-host--server
    (let ((ids (mapcar #'efrit-repl-session-id (efrit-sync-host-sessions))))
      (unless (equal ids efrit-sync-host--announced)
        (let ((frame (efrit-sync-host--sessions-frame))
              (changed (efrit-sync-wire-frame "sessions.changed")))
          (dolist (peer (efrit-sync-host-peers))
            (when (efrit-sync-auth-allowed-p (efrit-sync-peer-record peer) "session:read")
              (efrit-sync-host--send peer (if (efrit-sync-peer-capable-p peer "expect") changed frame)))))))))

(defun efrit-sync-host--on-session-forgotten (session-id)
  "`efrit-session-forget-functions': drop SESSION-ID's log and stream; tell the peers.
The forget runs from `kill-buffer-hook', while the buffer still
counts; a zero timer looks again after the kill.  A handoff renames
the session before it forgets the old id, so the log, moved to the
new id by then, stays."
  (efrit-sync-host--forget-session session-id)
  (when efrit-sync-host--server
    (run-at-time 0 nil #'efrit-sync-host--announce-sessions)))

;;;; The event log

(defvar efrit-sync-host--logs (make-hash-table :test 'equal)
  "Session id -> (NEXT-SEQ . EVENTS), EVENTS a list newest first of (SEQ . FRAME).")

(defun efrit-sync-host--log (session-id frame)
  "Append FRAME to SESSION-ID's log; returns the entry's sequence number."
  (let* ((cell (or (gethash session-id efrit-sync-host--logs)
                   (puthash session-id (cons 1 nil) efrit-sync-host--logs)))
         (seq (car cell)))
    (setcar cell (1+ seq))
    (setcdr cell (cons (cons seq frame) (cdr cell)))
    (when (> (length (cdr cell)) efrit-sync-log-max-events)
      (setcdr cell (seq-take (cdr cell) efrit-sync-log-max-events)))
    seq))

(defun efrit-sync-host-log-since (session-id after)
  "SESSION-ID's log entries with a sequence above AFTER, oldest first,
or `too-old' when AFTER predates what is kept (the peer needs a
snapshot from the start)."
  (let* ((cell (gethash session-id efrit-sync-host--logs))
         (entries (reverse (cdr cell))))
    (cond
     ((null cell) nil)
     ((and (> after 0) entries (> (caar entries) (1+ after))) 'too-old)
     (t (cl-remove-if-not (lambda (e) (> (car e) after)) entries)))))

(defun efrit-sync-host--fan-out (session-id seq frame)
  "Send FRAME with SEQ to every peer subscribed to SESSION-ID."
  (let ((framed (cons (cons 'seq seq) frame)))
    (dolist (peer (efrit-sync-host-peers))
      (when (member session-id (efrit-sync-peer-subscriptions peer))
        (efrit-sync-host--send peer framed)))))

;;;; Bus subscriber: events become log entries and fan out

(defvar efrit-sync-host--streams (make-hash-table :test 'equal)
  "Session id -> (TEXT TIMER MESSAGE-ID) of the message streaming right now.")

(defun efrit-sync-host--forget-session (session-id)
  "Forget what is kept in memory for SESSION-ID: its event log and its stream."
  (remhash session-id efrit-sync-host--logs)
  (when-let* ((st (gethash session-id efrit-sync-host--streams)))
    (when (timerp (nth 1 st)) (cancel-timer (nth 1 st)))
    (remhash session-id efrit-sync-host--streams)))

(defun efrit-sync-host--forget-all-sessions ()
  "The mode went off: no log or stream outlives it."
  (maphash (lambda (_id st) (when (timerp (nth 1 st)) (cancel-timer (nth 1 st)))) efrit-sync-host--streams)
  (clrhash efrit-sync-host--streams)
  (clrhash efrit-sync-host--logs))

(defun efrit-sync-host--rename (old-id new-id)
  "The session OLD-ID is now NEW-ID: its log, stream and the peers' subscriptions follow.
The `session-renamed' event itself is logged and fanned out under
OLD-ID before the move, so a peer that was away (and replays the
log) still hears it."
  (when-let* ((cell (gethash old-id efrit-sync-host--logs)))
    (puthash new-id cell efrit-sync-host--logs)
    (remhash old-id efrit-sync-host--logs))
  (when-let* ((st (gethash old-id efrit-sync-host--streams)))
    (puthash new-id st efrit-sync-host--streams)
    (remhash old-id efrit-sync-host--streams))
  (dolist (peer (efrit-sync-host-peers))
    (when (member old-id (efrit-sync-peer-subscriptions peer))
      (setf (efrit-sync-peer-subscriptions peer)
            (cons new-id (remove old-id (efrit-sync-peer-subscriptions peer)))))))

(defun efrit-sync-host--on-event (event)
  "Subscriber on `t': log and fan out EVENT when it is a session's and not remote."
  (when (and efrit-sync-host--server
             (not (alist-get :remote event))
             (alist-get :session-id event))
    (let ((type (alist-get :type event))
          (id (alist-get :session-id event)))
      (pcase type
        ;; a new agent: the peers' session lists gain it now, not at
        ;; its first turn
        ('session-opened (efrit-sync-host--announce-sessions))
        ('session-renamed
         (efrit-sync-host--stream-end id)
         (when-let* ((frame (efrit-sync-event-json event)))
           (efrit-sync-host--fan-out id (efrit-sync-host--log id frame) frame))
         (efrit-sync-host--rename id (alist-get :new-id event))
         (efrit-sync-host--emit-meta (alist-get :new-id event))
         (efrit-sync-host--announce-sessions))
        ;; streaming text: accumulate, send whole-message updates on a timer
        ('text-delta (efrit-sync-host--stream-delta id (alist-get :text event)))
        ('text-end (efrit-sync-host--stream-end id))
        (_
         ;; a non-text event ends the message that was streaming
         (when (memq type '(tool-start note question turn-complete status))
           (efrit-sync-host--stream-end id))
         (when-let* ((frame (efrit-sync-event-json event)))
           (efrit-sync-host--fan-out id (efrit-sync-host--log id frame) frame)
           ;; meta changes travel as one shape the peer header reads
           (when (memq type '(approval-changed model-changed directory-changed status))
             (efrit-sync-host--emit-meta id))))))))

(defun efrit-sync-host--emit-meta (session-id)
  "Log and send SESSION-ID's `session-meta'."
  (when-let* ((session (and (fboundp 'efrit-repl-session-get) (efrit-repl-session-get session-id))))
    (let ((frame (efrit-sync-event-json
                  (cons (cons :type 'session-meta)
                        (cons (cons :session-id session-id)
                              (mapcar (lambda (c) (cons (intern (concat ":" (symbol-name (car c)))) (cdr c)))
                                      (efrit-sync-host--session-meta session)))))))
      (efrit-sync-host--fan-out session-id (efrit-sync-host--log session-id frame) frame))))

(defun efrit-sync-host--stream-delta (session-id text)
  (let ((st (or (gethash session-id efrit-sync-host--streams)
                (puthash session-id (list "" nil (format "m-%d-%06d" (float-time) (random 1000000)))
                         efrit-sync-host--streams))))
    (setcar st (concat (car st) text))
    (unless (nth 1 st)
      (setf (nth 1 st) (run-with-timer efrit-sync-message-flush-seconds nil
                                       #'efrit-sync-host--stream-flush session-id nil)))))

(defun efrit-sync-host--stream-flush (session-id final)
  "Send SESSION-ID's streaming message so far; FINAL marks it complete."
  (when-let* ((st (gethash session-id efrit-sync-host--streams)))
    (when (timerp (nth 1 st)) (cancel-timer (nth 1 st)))
    (setf (nth 1 st) nil)
    (let ((frame (efrit-sync-event-json
                  `((:type . message.updated) (:session-id . ,session-id)
                    (:message-id . ,(nth 2 st)) (:text . ,(car st)) (:streaming . ,(not final))))))
      ;; the log keeps only the final text of a message: updates of
      ;; the same message replace the previous entry
      (efrit-sync-host--log-replace session-id frame (nth 2 st))
      (efrit-sync-host--fan-out session-id (car (gethash session-id efrit-sync-host--logs)) frame))
    (when final (remhash session-id efrit-sync-host--streams))))

(defun efrit-sync-host--log-replace (session-id frame message-id)
  "Log FRAME for SESSION-ID, replacing an earlier `message.updated' of MESSAGE-ID."
  (let ((cell (gethash session-id efrit-sync-host--logs)))
    (when cell
      (setcdr cell (cl-remove-if (lambda (e) (and (equal (alist-get 'ev (cdr e)) "message.updated")
                                                  (equal (alist-get 'message-id (cdr e)) message-id)))
                                 (cdr cell))))
    (efrit-sync-host--log session-id frame)))

(defun efrit-sync-host--stream-end (session-id)
  (when (gethash session-id efrit-sync-host--streams)
    (efrit-sync-host--stream-flush session-id t)))

;;;; Subscribe

(defun efrit-sync-host--cmd-subscribe (peer frame)
  (let* ((id (efrit-sync-wire-get frame "session"))
         (after (or (efrit-sync-wire-get frame "after") 0))
         (session (and (stringp id) (fboundp 'efrit-repl-session-get) (efrit-repl-session-get id))))
    (cond
     ((or (null session) (not (memq session (efrit-sync-host-sessions))))
      (efrit-sync-host--send peer (efrit-sync-wire-frame "denied" "of" "session.subscribe" "reason" "no-such-session")))
     (t
      (cl-pushnew id (efrit-sync-peer-subscriptions peer) :test #'equal)
      (let ((entries (efrit-sync-host-log-since id (if (numberp after) after 0))))
        (when (eq entries 'too-old)
          (setq entries (efrit-sync-host-log-since id 0)))
        ;; snapshot: the meta, where the replay starts, then the entries, then synchronized
        (efrit-sync-host--send peer (efrit-sync-wire-frame
                                     "snapshot" "session" id
                                     "meta" (efrit-sync-host--session-meta session)
                                     "from" (if entries (caar entries) 0)
                                     "next" (car (gethash id efrit-sync-host--logs '(1)))
                                     "host" (efrit-sync-host-id)))
        (dolist (e entries)
          (efrit-sync-host--send peer (cons (cons 'seq (car e)) (cdr e))))
        ;; a prompt open right now: the replay carried its `prompt'
        ;; event only if it fell inside the kept log; say it again so
        ;; a late joiner can answer it (a `prompt-answered' or
        ;; `prompt-closed' already in the log makes it stale, and
        ;; `prompt.answer' on a closed prompt is refused anyway)
        (when-let* ((open (efrit-prompt-current)))
          (when (equal (plist-get open :session-id) id)
            (efrit-sync-host--send peer (efrit-sync-event-json
                                         `((:type . prompt) (:session-id . ,id)
                                           (:prompt-id . ,(plist-get open :id)) (:label . ,(plist-get open :label))
                                           (:kind . ,(plist-get open :kind)) (:detail . ,(plist-get open :detail))
                                           (:options . ,(plist-get open :options)))))))
        (efrit-sync-host--send peer (efrit-sync-wire-frame "synchronized" "session" id))
        (efrit-log 'info "efrit-sync: %s subscribed to %s (%d replayed)"
                   (efrit-sync-host--peer-name peer) id (length entries))
        (when (efrit-sync-peer-outdated peer)
          (efrit-sync-host--note-outdated-peer peer session)))))))

(defun efrit-sync-host--note-outdated-peer (peer session)
  "A transcript line in SESSION's buffer: PEER runs an efrit-sync from before capabilities.
Such a peer gets the base protocol only (no epochs, sequence numbers
or request-then-expect on its shared buffers); the host's user is the
one who can update it."
  (when-let* ((buffer (efrit-repl-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (efrit-sync-host--note (format "%s runs an older efrit-sync (no capabilities); update it"
                                       (efrit-sync-host--peer-name peer)))))))

(defun efrit-sync-host--cmd-unsubscribe (peer frame)
  (let ((id (efrit-sync-wire-get frame "session")))
    (setf (efrit-sync-peer-subscriptions peer) (remove id (efrit-sync-peer-subscriptions peer)))))

;;;; The mode

;;;###autoload
(define-minor-mode efrit-sync-host-mode
  "Let paired Emacsen watch this Emacs's agent sessions.
Listens on a Unix socket under `efrit-data-directory'/sync/ (mode
0600); peers reach it over ssh.  Pair a device with
`efrit-sync-pair'; see them with `efrit-sync-devices'."
  :global t
  :group 'efrit-sync
  (cond
   ;; `(efrit-sync-host-mode 1)' while hosting: the listener stays;
   ;; starting over would unlink the live socket under its peers
   ((and efrit-sync-host-mode (process-live-p efrit-sync-host--server))
    (message "efrit-sync: already hosting on %s" (abbreviate-file-name (efrit-sync-host-socket-path))))
   (efrit-sync-host-mode
    (condition-case err
        (let ((path (efrit-sync-host-socket-path)))
          (efrit-sync-auth-ensure-key)
          (when (efrit-sync-host--socket-answers-p path)
            (error "another process answers on %s (a second Emacs with this data directory?)"
                   (abbreviate-file-name path)))
          (when (file-exists-p path) (delete-file path))
          (setq efrit-sync-host--server
                (make-network-process :name "efrit-sync-host" :server t :family 'local
                                      :service path :noquery t :coding 'binary
                                      :log #'efrit-sync-host--accept))
          (set-file-modes path #o600)
          (efrit-subscribe t #'efrit-sync-host--on-event)
          (add-hook 'efrit-session-forget-functions #'efrit-sync-host--on-session-forgotten)
          ;; the TLS listener in front of the same socket, when a
          ;; bind address is set (efrit-sync-tls); its failure does
          ;; not stop the ssh side
          (when (bound-and-true-p efrit-sync-tls-bind)
            (require 'efrit-sync-tls)
            (condition-case terr
                (efrit-sync-tls-start-listener path)
              (error (message "efrit-sync: no TLS listener: %s" (error-message-string terr)))))
          (message "efrit-sync: hosting on %s (device %s)%s" (abbreviate-file-name path) (efrit-sync-host-id)
                   (if (and (bound-and-true-p efrit-sync-tls-bind) (bound-and-true-p efrit-sync-tls--listener))
                       (format ", TLS on %s:%d" efrit-sync-tls-bind efrit-sync-tls-port)
                     "")))
      (error
       (setq efrit-sync-host-mode nil)
       (message "efrit-sync: cannot host: %s" (error-message-string err)))))
   (t
    (efrit-unsubscribe t #'efrit-sync-host--on-event)
    (remove-hook 'efrit-session-forget-functions #'efrit-sync-host--on-session-forgotten)
    (setq efrit-sync-host--announced nil)
    (when (fboundp 'efrit-sync-tls-stop-listener) (efrit-sync-tls-stop-listener))
    (dolist (peer (copy-sequence efrit-sync-host--peers))
      (efrit-sync-host--bye peer "host-stopped"))
    (when (process-live-p efrit-sync-host--server)
      (delete-process efrit-sync-host--server))
    (setq efrit-sync-host--server nil)
    (efrit-sync-host--forget-all-sessions)
    (ignore-errors (delete-file (efrit-sync-host-socket-path)))
    (message "efrit-sync: no longer hosting"))))

(defun efrit-sync-host--socket-answers-p (path)
  "Non-nil when something accepts connections on the Unix socket PATH.
A stale socket file (its Emacs gone) refuses the connection and is
replaced; a live one belongs to another process, and deleting it
would cut that process off from its peers."
  (and (file-exists-p path)
       (condition-case nil
           (let ((probe (make-network-process :name "efrit-sync-probe" :family 'local
                                              :service path :noquery t :coding 'binary)))
             (delete-process probe)
             t)
         (file-error nil))))



;;;; Pairing and devices, for the user

;;;###autoload
(defun efrit-sync-pair (&optional scopes identity)
  "Show a one-time code a new device uses to pair with this host.
SCOPES default to every scope but `host:admin'; with a prefix
argument, choose them and name the IDENTITY the device belongs to
\(empty: yourself).  A colleague's device gets their name: every line,
answer and grant from it is written down as theirs, and the scopes
you give them decide what they may do (`session:propose' lets them
suggest lines you send or drop).  The code is good for
`efrit-sync-pairing-ttl-seconds' and is put in the kill ring."
  (interactive
   (if current-prefix-arg
       (list (completing-read-multiple "Scopes for the new device: " efrit-sync-scopes nil t)
             (let ((who (string-trim (read-string (format "Whose device is it? (empty: %s) " (user-login-name))))))
               (and (not (string-empty-p who)) who)))
     (list (remove "host:admin" efrit-sync-scopes) nil)))
  (unless efrit-sync-host-mode (efrit-sync-host-mode 1))
  (let* ((code (efrit-sync-pairing-new scopes identity))
         ;; with a TLS listener the code also says where to connect and
         ;; which certificate to expect; an ssh peer may use the plain
         ;; part (`efrit-sync-tls-parse-pairing-code' strips it)
         (shown (if (and (bound-and-true-p efrit-sync-tls-bind) (bound-and-true-p efrit-sync-tls--listener))
                    (efrit-sync-tls-pairing-code code nil)
                  code)))
    (kill-new shown)
    (message "efrit-sync: pairing code %s (copied; %d min; grants %s%s)"
             shown (/ efrit-sync-pairing-ttl-seconds 60) (string-join scopes " ")
             (if identity (format " to %s" identity) ""))
    shown))

;;;###autoload
(defun efrit-sync-host--peer-sessions-text (peer)
  "What PEER watches, for the devices buffer: session ids, shortened."
  (mapconcat (lambda (id) (truncate-string-to-width id 12 nil nil "…"))
             (efrit-sync-peer-subscriptions peer) " "))

(defun efrit-sync-devices-lines ()
  "The devices buffer's body as a list of (TEXT . DEVICE-ID), one per device.
Separate from the drawing so a test can read it."
  (let ((peers (efrit-sync-host-peers)))
    (mapcar
     (lambda (d)
       (let* ((id (alist-get 'id d))
              (live (cl-remove-if-not (lambda (p) (equal (alist-get 'id (efrit-sync-peer-record p)) id)) peers))
              (revoked (efrit-sync-auth-device-revoked-p d)))
         (cons (format "%s %-28s %-14s %-44s %s%s"
                       (cond (revoked "✗") (live "●") (t " "))
                       (let ((identity (alist-get 'identity d)) (label (alist-get 'label d)))
                         (if (and (stringp identity) (not (equal identity (user-login-name))))
                             (format "%s (%s)" label identity)
                           label))
                       (cond (revoked "revoked")
                             (live (format "%d link%s" (length live) (if (cdr live) "s" "")))
                             (t (format "seen %s" (let ((s (alist-get 'last-seen d)))
                                                    (if (stringp s) (substring s 0 10) "never")))))
                       (string-join (efrit-sync-auth-device-scopes d) " ")
                       id
                       (if live
                           (let ((watching (delete-dups (mapcan (lambda (p) (copy-sequence (efrit-sync-peer-subscriptions p))) live))))
                             (if watching
                                 (format "\n    watching %s" (mapconcat (lambda (s) (truncate-string-to-width s 14 nil nil "…")) watching " "))
                               "\n    connected, watching nothing"))
                         ""))
               id)))
     (efrit-sync-auth-devices))))

(defun efrit-sync-devices ()
  "List the devices paired with this host; `r' revokes the one at point, `g' redraws.
● a device connected now (with what it watches), ✗ revoked; the
listeners this host offers are in the heading."
  (interactive)
  (let ((buf (get-buffer-create "*efrit-sync devices*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (efrit-sync-devices-mode)
        (insert (format "Devices paired with this host (%s)\n" (efrit-sync-host-id)))
        (insert (format "  %s\n\n"
                        (cond
                         ((not efrit-sync-host-mode) "not hosting; M-x efrit-sync-host-mode")
                         (t (concat (format "socket %s" (abbreviate-file-name (efrit-sync-host-socket-path)))
                                    (if (and (bound-and-true-p efrit-sync-tls-bind) (bound-and-true-p efrit-sync-tls--listener))
                                        (format " · TLS %s:%d" efrit-sync-tls-bind efrit-sync-tls-port)
                                      " · no TLS listener"))))))
        (dolist (line (efrit-sync-devices-lines))
          (insert (propertize (concat (car line) "\n") 'efrit-sync-device (cdr line))))
        (when (null (efrit-sync-auth-devices)) (insert "  none; M-x efrit-sync-pair to add one\n"))
        (insert "\n  r revoke the device at point · g refresh · q quit\n")
        (goto-char (point-min)) (forward-line 3)))
    (pop-to-buffer buf)))

(defvar efrit-sync-devices-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "r") #'efrit-sync-devices-revoke)
    (define-key map (kbd "g") #'efrit-sync-devices)
    map))

(define-derived-mode efrit-sync-devices-mode special-mode "efrit-sync-devices"
  "The paired devices of this host.")

(defun efrit-sync-devices-revoke ()
  "Revoke the device on this line and drop its connection."
  (interactive)
  (if-let* ((id (get-text-property (point) 'efrit-sync-device)))
      (when (yes-or-no-p (format "Revoke device %s? " (alist-get 'label (efrit-sync-auth-device id))))
        (efrit-sync-auth-revoke-device id)
        (dolist (peer (efrit-sync-host-peers))
          (when (equal (alist-get 'id (efrit-sync-peer-record peer)) id)
            (efrit-sync-host--bye peer "revoked")))
        (efrit-sync-devices))
    (user-error "No device on this line")))

(provide 'efrit-sync-host)

;;; efrit-sync-host.el ends here
