;;; efrit-sync-peer.el --- Watch another Emacs's efrit sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, comm

;;; Commentary:

;; The peer side of efrit-sync: connect to a host, pair once, list its
;; sessions, subscribe to one, and render it in an agent buffer of this
;; Emacs as the events arrive.
;;
;; Transport: the host's Unix socket, reached directly (same machine)
;; or through ssh's Unix-socket forwarding (`ssh -N -L local:remote
;; HOST', OpenSSH 6.7+).  The ssh command line comes from TRAMP's
;; method table, so the user's ssh config, jump hosts and keys apply.
;;
;; Rendering reuses the agent buffer: a peer buffer is an
;; `efrit-agent-mode' buffer whose `efrit-agent--session-id' is the
;; remote session's id, so `efrit-agent-buffer-for' routes every event
;; of that id to it, and the ordinary subscribers draw.  Each incoming
;; event frame becomes an `efrit-publish' with `:remote t', which the
;; host side ignores (no echo) and the local renderers treat like any
;; event.  Streamed text arrives as whole-message updates; the peer
;; replaces the streaming message's body each time.
;;
;; Driving (0.27): with the `session:drive' scope the input line
;; works as on the host — RET sends a line (a new turn, or a steer
;; while a turn runs), M-RET queues, C-c C-k cancels; the header's
;; model, approval and directory buttons set the host's.  With
;; `session:approve' the host's modal prompts (the sandbox menu, the
;; limits menu, a diff preview, a question menu) are drawn as rows
;; with one button per answer, and the model's questions can be
;; answered.  Every action is a command frame the host checks against
;; the device's scopes; the peer only knows what the host will refuse
;; from `welcome', so it greys its buttons accordingly.  The host is
;; always the one that acts; the peer never runs a tool or a model.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-events)
(require 'efrit-sync-wire)
(require 'efrit-sync-auth)
;; `efrit-agent--with-render' is a macro: declared as a function it
;; compiled to a call that failed with `text-read-only' once the peer
;; buffer drew a prompt from the .elc (found 2026-11-30).
(require 'efrit-agent-core)

(declare-function efrit-agent-mode "efrit-agent")
(declare-function efrit-agent--set-input-prompt "efrit-agent-input" (text))
(declare-function efrit-agent--add-to-history "efrit-agent-input" (input))
(declare-function efrit-agent--reset-history-navigation "efrit-agent-input")
(declare-function efrit-agent--stream-start-message "efrit-agent-render" (text &optional position))
(declare-function efrit-agent--stream-flush "efrit-agent-render" (&optional buffer))
(declare-function efrit-agent--stream-end-message "efrit-agent-render")
(declare-function efrit-agent--add-user-message "efrit-agent-render" (text &optional kind))
(declare-function efrit-agent--find-note "efrit-agent-integration" (key))
(declare-function widget-create "wid-edit")
(defvar efrit-agent-option-widget-map)
(defvar efrit-agent-answer-function)
(defvar efrit-agent-input-prompt-function)
(defvar efrit-agent-settings-remote-meta-function)
(defvar efrit-agent-settings-remote-set-function)
(defvar efrit-agent-settings-link-label-function)
(defvar efrit-agent-settings-link-menu-function)
(declare-function tramp-dissect-file-name "tramp" (name &optional nodefault))
(declare-function tramp-get-method-parameter "tramp" (vec param))
(declare-function tramp-expand-args "tramp" (vec parameter default &rest spec))
(declare-function tramp-file-name-host "tramp" (vec))
(declare-function tramp-file-name-user "tramp" (vec))
(declare-function tramp-file-name-port "tramp" (vec))
(defvar efrit-agent--repl-session)
(defvar efrit-agent--streaming-message)

;;;; Links

(defvar efrit-sync-peer--link-counter 0)

(cl-defstruct (efrit-sync-link (:constructor efrit-sync-link--make))
  "A connection from this Emacs to a host."
  ;; a stable key for tables: `equal' hashing of the record itself
  ;; changes as the process, handshake and state slots change, which
  ;; a reconnect does (the replica table lost its entries, 2026-12-01)
  (id (cl-incf efrit-sync-peer--link-counter))
  name                 ; what the user called it ("work", a host name)
  process              ; the network process
  ssh                  ; the ssh forwarding process, or nil
  local-path           ; the local socket path we connect to
  inbox
  handshake            ; client handshake until done
  host-id identity scopes
  (sessions nil)       ; last `sessions' answer: list of meta alists
  (subscriptions (make-hash-table :test 'equal)) ; session id -> peer buffer
  (cursors (make-hash-table :test 'equal))       ; session id -> last seq
  (state 'connecting)  ; connecting | ready | closed | reconnecting
  (pending nil)        ; (REF . FN) replies awaited by `efrit-sync-link-request'
  (capabilities nil)   ; what the host's welcome announced that we have too (`efrit-sync-capabilities-of')
  (host-outdated nil)  ; the welcome had no capabilities array: a host from before the list
  (expectations nil)   ; (KIND . KEY) payloads asked for and not yet received (`efrit-sync-peer-expect')
  ;; reconnecting (0.33.0): how this link was opened, so it can be
  ;; opened again; how many times in a row that failed; the timers
  spec                 ; plist (:tls (HOST PORT PREFIX)) | (:local t) | (:host H :forwarded t)
  key                  ; the public key line this link handshook with: a reconnect presents the same
  (attempts 0)         ; failed reconnects in a row
  reconnect-timer      ; the pending reconnect, or nil
  handshake-timer      ; the stall timer from socket open to welcome, or nil
  socket-timer         ; the poll for the forwarded socket to appear, or nil
  (user-closed nil))   ; the user disconnected: never reconnect

(defvar efrit-sync-peer--links nil
  "The live links, newest first.")

(defun efrit-sync-link-capable-p (link capability)
  "Whether LINK's host announced CAPABILITY (a string of `efrit-sync-capabilities')."
  (and (member capability (efrit-sync-link-capabilities link)) t))

;;;; Request, then expect
;;
;; A payload the peer asks for (a session's `snapshot', a shared
;; buffer's `buf.snapshot', the `sessions' list) is recorded as an
;; expectation before the request goes out, and taken when it arrives.
;; With a host that announced `expect', a payload with no expectation
;; behind it is logged and dropped: the host pushes none on its own
;; \(it invites with `buf.stale' and `sessions.changed' instead), so an
;; unasked one is late, repeated or wrong.  A host from before the
;; capability pushes, and its payloads are taken as they come.  The
;; shared-buffer snapshot's expectation is the replica's own
;; `efrit-sync-share--awaiting-snapshot'; the two kinds here are the
;; link's.

(defun efrit-sync-peer-expect (link kind key)
  "Record on LINK that a payload of KIND (a frame type) for KEY was asked for.
Call it before the request is sent: a send can run the process filter
while it waits for room in the socket, and the reply would find no
expectation."
  (push (cons kind key) (efrit-sync-link-expectations link)))

(defun efrit-sync-peer--take-expected (link kind key)
  "Take one expectation of KIND for KEY off LINK; non-nil when the payload may be used.
Always non-nil for a host without the `expect' capability (nothing
was promised about what it pushes)."
  ;; the element itself, so `delq' takes this one and not a twin
  (let ((cell (car (member (cons kind key) (efrit-sync-link-expectations link)))))
    (when cell
      (setf (efrit-sync-link-expectations link) (delq cell (efrit-sync-link-expectations link))))
    (cond
     (cell t)
     ((not (efrit-sync-link-capable-p link "expect")) t)
     (t (efrit-log 'warn "efrit-sync: %s sent a %s for %s nobody asked for; dropped"
                   (efrit-sync-link-name link) kind key)
        nil))))

;;;; Reconnecting
;;
;; A dropped ssh forward or TLS socket used to leave the link
;; `closed' and every peer buffer and replica stale until the user
;; connected again by hand.  Now a close the user did not ask for
;; schedules a reconnect: 2 s, then 4, 8, … up to
;; `efrit-sync-reconnect-max-seconds'; the counter resets when a
;; handshake completes.  `efrit-sync-disconnect' never reconnects, nor
;; does a refusal (`efrit-sync-peer--final-reasons': revoked, unknown
;; device, a bad signature, a changed certificate); a host that
;; stopped is retried, the usual reason being a restart.  The same
;; link object comes back: the subscriptions and replicas are its,
;; they are subscribed again once the host welcomes us, and a
;; replica's edits made while down are sent then (efrit-sync-share).
;; A handshake that does not complete within
;; `efrit-sync-handshake-seconds' of the socket opening is a failure
;; like any other (after ethermacs, 0.33.0).

(defcustom efrit-sync-reconnect t
  "Non-nil reconnects a link that closed without the user asking."
  :type 'boolean
  :group 'efrit-sync)

(defcustom efrit-sync-reconnect-seconds 2
  "Seconds before the first reconnect; doubled after each failure."
  :type 'number
  :group 'efrit-sync)

(defcustom efrit-sync-reconnect-max-seconds 60
  "The longest pause between two reconnects."
  :type 'number
  :group 'efrit-sync)

(defcustom efrit-sync-reconnect-max-attempts 30
  "Reconnects in a row before a link is given up (about 25 minutes at the cap).
Each attempt over ssh starts an ssh; this bounds them."
  :type 'integer
  :group 'efrit-sync)

(defcustom efrit-sync-handshake-seconds 20
  "Seconds from the socket opening to the host's welcome before the link is given up."
  :type 'number
  :group 'efrit-sync)

(defvar-local efrit-sync-peer--pending nil
  "In a peer buffer: requests awaiting the host's reply, (REF . THUNK).
THUNK is called with the reply frame.")

(defvar efrit-sync-link-state-functions nil
  "Functions (LINK STATE REASON) called when a link changes state.
STATE is `connecting', `ready', `reconnecting' or `closed'; REASON a
string for the last two.  efrit-sync-share keeps its replicas'
mode lines current from here and subscribes them again on `ready'.")

(defun efrit-sync-peer--set-state (link state &optional reason)
  (setf (efrit-sync-link-state link) state)
  (run-hook-with-args 'efrit-sync-link-state-functions link state reason))

(defun efrit-sync-peer--reconnect-delay (link)
  "The pause before LINK's next reconnect, from its failed attempts."
  (min efrit-sync-reconnect-max-seconds
       (* efrit-sync-reconnect-seconds (expt 2 (efrit-sync-link-attempts link)))))

(defun efrit-sync-peer--cancel-timers (link)
  (dolist (slot '(reconnect-timer handshake-timer socket-timer))
    (let ((timer (cl-struct-slot-value 'efrit-sync-link slot link)))
      (when (timerp timer) (cancel-timer timer))
      (setf (cl-struct-slot-value 'efrit-sync-link slot link) nil))))

(defun efrit-sync-peer--schedule-reconnect (link reason)
  "Arrange LINK's next connect attempt after its backoff; say so in its buffers.
LINK is already in state `reconnecting' (`efrit-sync-peer--close' set
it before answering the pending replies)."
  (let ((delay (efrit-sync-peer--reconnect-delay link)))
    (setf (efrit-sync-link-attempts link) (1+ (efrit-sync-link-attempts link)))
    (efrit-log 'info "efrit-sync: link %s: %s; reconnecting in %s s (attempt %d)"
               (efrit-sync-link-name link) reason (efrit-sync-peer--seconds delay) (efrit-sync-link-attempts link))
    (setf (efrit-sync-link-reconnect-timer link)
          (run-with-timer delay nil #'efrit-sync-peer--reconnect link))
    (efrit-sync-peer--in-subscriptions
     link (lambda ()
            (efrit-sync-peer--note (format "link to %s lost (%s); reconnecting in %s s"
                                           (efrit-sync-link-name link) reason (efrit-sync-peer--seconds delay)))
            (efrit-sync-peer--set-prompt)))
    (efrit-publish 'sync-link-reconnecting `((:name . ,(efrit-sync-link-name link)) (:reason . ,reason)
                                             (:delay . ,delay) (:attempt . ,(efrit-sync-link-attempts link))))))

(defun efrit-sync-peer--seconds (n)
  "N seconds for a message: whole when whole, else one decimal."
  (if (= n (floor n)) (format "%d" n) (format "%.1f" n)))

(defun efrit-sync-peer--reconnect (link)
  "Open LINK again from its spec; its subscriptions and replicas stay."
  (setf (efrit-sync-link-reconnect-timer link) nil)
  (when (and (eq (efrit-sync-link-state link) 'reconnecting)
             (not (efrit-sync-link-user-closed link)))
    (efrit-log 'info "efrit-sync: reconnecting to %s" (efrit-sync-link-name link))
    ;; the device is paired by now: a plain handshake with the same key,
    ;; and the same host behind it
    (let ((hs (efrit-sync-auth-client-handshake)))
      (setf (efrit-sync-client-handshake-key hs) (efrit-sync-link-key link)
            (efrit-sync-client-handshake-expected-host-id hs)
            (or (efrit-sync-link-host-id link) (efrit-sync-auth-known-host (efrit-sync-link-name link)))
            (efrit-sync-link-handshake link) hs))
    (condition-case err
        (efrit-sync-peer--open link)
      (error (efrit-sync-peer--close link (format "reconnect: %s" (error-message-string err)))))))

(defun efrit-sync-peer-close (link reason)
  "Close LINK for good, saying REASON: no reconnect.
`efrit-sync-disconnect' is the user's command for it; tests and the
drive call this."
  (setf (efrit-sync-link-user-closed link) t)
  (efrit-sync-peer--close link reason))

(defun efrit-sync-peer--in-subscriptions (link fn)
  "Call FN in every live peer buffer of LINK."
  (maphash (lambda (_id buf) (when (buffer-live-p buf) (with-current-buffer buf (funcall fn))))
           (efrit-sync-link-subscriptions link)))

(defun efrit-sync-peer--start-handshake-timer (link)
  "Give LINK's handshake up after `efrit-sync-handshake-seconds' without a welcome."
  (when (timerp (efrit-sync-link-handshake-timer link)) (cancel-timer (efrit-sync-link-handshake-timer link)))
  (setf (efrit-sync-link-handshake-timer link)
        (run-with-timer efrit-sync-handshake-seconds nil
                        (lambda ()
                          (setf (efrit-sync-link-handshake-timer link) nil)
                          (when (eq (efrit-sync-link-state link) 'connecting)
                            (efrit-sync-peer--close link (format "no welcome from the host in %.0f s"
                                                                 efrit-sync-handshake-seconds)))))))

(defun efrit-sync-peer--resubscribe (link)
  "LINK came back: subscribe its session buffers again, from their cursors.
The replicas of shared buffers subscribe themselves, from
`efrit-sync-link-state-functions'."
  (maphash (lambda (id buf)
             (when (buffer-live-p buf)
               (efrit-sync-peer--subscribe-session link id)
               (with-current-buffer buf
                 (efrit-sync-peer--note (format "reconnected to %s" (efrit-sync-link-name link)))
                 (efrit-sync-peer--set-prompt))))
           (efrit-sync-link-subscriptions link)))

(defun efrit-sync-peer--subscribe-session (link session-id)
  "Ask LINK's host for SESSION-ID from this link's cursor; its `snapshot' is expected."
  (efrit-sync-peer-expect link "snapshot" session-id)
  (efrit-sync-peer--send link (efrit-sync-wire-frame
                               "session.subscribe" "session" session-id
                               "after" (gethash session-id (efrit-sync-link-cursors link) 0))))

(defun efrit-sync-peer--ask-sessions (link)
  "Ask LINK's host for its session list; the `sessions' frame is expected."
  (efrit-sync-peer-expect link "sessions" t)
  (efrit-sync-peer--send link (efrit-sync-wire-frame "session.list")))

(defun efrit-sync-peer--fail-pending (link reason)
  "Answer every reply LINK still owes with a `denied' frame saying REASON.
The callers show a message instead of waiting for a reply that never
comes; `efrit-sync-open-buffer' and the buffer list are such callers."
  (let ((frame (efrit-sync-wire-frame "denied" "of" "link" "reason" reason))
        (pending (efrit-sync-link-pending link)))
    (setf (efrit-sync-link-pending link) nil)
    (dolist (cell pending)
      (condition-case err (funcall (cdr cell) frame)
        (error (efrit-log 'debug "efrit-sync: pending reply handler: %s" (error-message-string err)))))
    (efrit-sync-peer--in-subscriptions
     link (lambda ()
            (let ((cells efrit-sync-peer--pending))
              (setq efrit-sync-peer--pending nil)
              (dolist (cell cells)
                (condition-case err (funcall (cdr cell) frame)
                  (error (efrit-log 'debug "efrit-sync: pending reply handler: %s" (error-message-string err))))))))))

(defun efrit-sync-peer-links ()
  "The links that are up."
  (cl-remove-if-not (lambda (l) (eq (efrit-sync-link-state l) 'ready)) efrit-sync-peer--links))

(defun efrit-sync-peer--send (link frame)
  "Send FRAME on LINK; non-nil when it was written to a live process.
Nil means the socket is gone and the sentinel has not run yet: a
caller that must not lose FRAME keeps it for the reconnect."
  (let ((proc (efrit-sync-link-process link)))
    (when (process-live-p proc)
      (process-send-string proc (efrit-sync-wire-encode frame))
      t)))

(defun efrit-sync-peer--tear-down (link)
  "Drop LINK's processes, inbox and forwarded socket; the link object stays."
  (dolist (p (list (efrit-sync-link-process link) (efrit-sync-link-ssh link)))
    (when (processp p)
      (let ((buf (process-buffer p)))
        (when (process-live-p p) (set-process-sentinel p nil) (set-process-filter p nil) (delete-process p))
        ;; the ssh process has an output buffer of its own, one per attempt
        (when (and buf (buffer-live-p buf) (not (eq buf (efrit-sync-link-inbox link)))) (kill-buffer buf)))))
  (setf (efrit-sync-link-process link) nil (efrit-sync-link-ssh link) nil)
  (when (buffer-live-p (efrit-sync-link-inbox link))
    (with-current-buffer (efrit-sync-link-inbox link) (erase-buffer)))
  (when-let* ((path (efrit-sync-link-local-path link)))
    (when (and (plist-get (efrit-sync-link-spec link) :forwarded) (file-exists-p path))
      (ignore-errors (delete-file path)))))

(defconst efrit-sync-peer--final-reasons
  (rx bos (or "revoked" "unknown-device" (seq "bad-" (+ alpha)) (seq "expected-" (+ alpha))
              "protocol" (seq "protocol: " (* anything))
              (seq "tls: " (* anything) (or "certificate" "no-pin" "GnuTLS") (* anything))
              "refused")
      eos)
  "Close reasons after which a reconnect would end the same way.
Whole reasons, not words inside one: `Connection refused' from a
socket whose listener is gone is the restart case and is retried,
while the handshake's own `refused' is final.  A host that stopped
\(`host-stopped') is not here either: the usual reason is a restart,
and the backoff waits for it.")

(defun efrit-sync-peer--reconnectable-p (link reason)
  "Whether LINK's close for REASON is one to recover from by itself.
Not when the user closed it, when `efrit-sync-reconnect' is off, when
the host refused the device (the next try would be refused the same
way: revoked, unknown, a bad signature, a certificate that changed),
or when this link never connected at all (a wrong host name is
better told than retried)."
  (and efrit-sync-reconnect
       (not (efrit-sync-link-user-closed link))
       (efrit-sync-link-spec link)
       (or (efrit-sync-link-host-id link) (> (efrit-sync-link-attempts link) 0))
       (< (efrit-sync-link-attempts link) efrit-sync-reconnect-max-attempts)
       (not (string-match-p efrit-sync-peer--final-reasons reason))))

(defun efrit-sync-peer--close (link reason)
  "Close LINK and say why; the peer buffers stay, marked disconnected.
A link that was up and that the user did not close comes back by
itself after a pause (`efrit-sync-reconnect').  The state changes
before the pending replies are answered, so a reply handler that
asks again sees `reconnecting' or `closed', never `ready' over a
dead process."
  ;; a `bye' whose reason is JSON null arrives as `:null': the reason
  ;; is matched as a string below, after the transport is gone
  (setq reason (format "%s" reason))
  (unless (eq (efrit-sync-link-state link) 'closed)
    (efrit-sync-peer--cancel-timers link)
    (efrit-sync-peer--tear-down link)
    ;; nothing asked for over the dead transport will come; a
    ;; reconnect asks again
    (setf (efrit-sync-link-expectations link) nil)
    (let ((again (efrit-sync-peer--reconnectable-p link reason)))
      (if again
          (efrit-sync-peer--set-state link 'reconnecting reason)
        (setq efrit-sync-peer--links (delq link efrit-sync-peer--links))
        (efrit-sync-peer--set-state link 'closed reason))
      (efrit-sync-peer--fail-pending link (format "link %s: %s" (efrit-sync-link-name link) reason))
      (cond
       (again (efrit-sync-peer--schedule-reconnect link reason))
       (t
        (efrit-log 'info "efrit-sync: link %s closed (%s)" (efrit-sync-link-name link) reason)
        (when (buffer-live-p (efrit-sync-link-inbox link)) (kill-buffer (efrit-sync-link-inbox link)))
        (efrit-sync-peer--in-subscriptions
         link (lambda ()
                (efrit-agent--append-to-conversation
                 (propertize (format "  ⇄ link to %s closed: %s\n" (efrit-sync-link-name link) reason) 'face 'warning)
                 '(efrit-type sync-note))
                (efrit-sync-peer--mark-disconnected)))
        (efrit-publish 'sync-link-closed `((:name . ,(efrit-sync-link-name link)) (:reason . ,reason))))))))

;;;; Connecting

(defcustom efrit-sync-ssh-program "ssh"
  "The ssh used to forward the host's socket (OpenSSH 6.7+ for Unix-socket forwards)."
  :type 'string
  :group 'efrit-sync)

(defcustom efrit-sync-remote-socket-path ".emacs.d/.efrit/sync/host.sock"
  "Where the host's socket is, relative to the remote home.
The host prints its path when `efrit-sync-host-mode' starts."
  :type 'string
  :group 'efrit-sync)

(defun efrit-sync-peer--ssh-command (host local remote)
  "The argv that forwards the Unix socket REMOTE on HOST to LOCAL, without a shell.
`ssh -N' with `-L local:remote'; TRAMP's method table supplies the
program and its standard arguments (so `~/.ssh/config', jump hosts
and keys apply).  HOST may be `user@host' or a TRAMP-style `host'."
  (require 'tramp)
  (let* ((vec (tramp-dissect-file-name (format "/ssh:%s:/" host)))
         (program (or (tramp-get-method-parameter vec 'tramp-login-program) efrit-sync-ssh-program))
         (args (tramp-expand-args vec 'tramp-login-args nil
                                  ?h (or (tramp-file-name-host vec) "") ?u (or (tramp-file-name-user vec) "")
                                  ?p (or (tramp-file-name-port vec) "") ?c "" ?w "")))
    ;; the method's args end with %h; put -N and the forward before it
    (append (list program "-N" "-o" "ExitOnForwardFailure=yes" "-o" "StreamLocalBindUnlink=yes"
                  "-L" (format "%s:%s" local remote))
            (cl-remove-if #'string-empty-p args))))

(defun efrit-sync-peer--local-socket-for (name)
  "A fresh local socket path for the forward of link NAME."
  (let ((dir (expand-file-name "links" (efrit-sync-auth-directory))))
    (unless (file-directory-p dir) (with-file-modes #o700 (make-directory dir t)))
    (expand-file-name (format "%s-%d.sock" (replace-regexp-in-string "[^[:alnum:]_.-]" "_" name) (emacs-pid)) dir)))

;;;###autoload
(declare-function efrit-sync-tls-parse-pairing-code "efrit-sync-tls" (string))
(declare-function efrit-sync-tls-open "efrit-sync-tls" (host port &rest keys))

(defun efrit-sync-connect (host &optional pairing-code)
  "Connect to the efrit host on HOST.
HOST is a TRAMP-style ssh host (the host's Unix socket is forwarded),
`local' (this machine's socket), or `tls:HOST:PORT' (the host's TLS
listener, `efrit-sync-tls').  With PAIRING-CODE (prompted with a
prefix argument, or when the host refuses an unknown device) this
device pairs first; a TLS pairing code (CODE@HOST:PORT#PREFIX) names
the host too, so HOST may be empty then.  Once connected,
`efrit-sync-sessions' lists what the host offers."
  (interactive
   (list (read-string "efrit host (ssh host, \"local\", or tls:HOST:PORT): ")
         (and current-prefix-arg (read-string "Pairing code: "))))
  (efrit-sync-auth-ensure-key)
  (let* ((tls-code (and pairing-code (require 'efrit-sync-tls) (efrit-sync-tls-parse-pairing-code pairing-code)))
         (tls (cond (tls-code (list (plist-get tls-code :host) (plist-get tls-code :port) (plist-get tls-code :prefix)))
                    ((string-prefix-p "tls:" host) (efrit-sync-peer--parse-tls-host host))))
         (pairing-code (if tls-code (plist-get tls-code :code) pairing-code))
         (host (cond (tls (format "%s:%d" (nth 0 tls) (nth 1 tls))) (t host)))
         (local (equal host "local"))
         (path (cond (tls nil)
                     (local (expand-file-name "host.sock" (efrit-sync-auth-directory)))
                     (t (efrit-sync-peer--local-socket-for host))))
         (link (efrit-sync-link--make :name host :local-path path
                                      :inbox (generate-new-buffer " *efrit-sync link*" t)
                                      ;; the pairing code is spent on the first handshake;
                                      ;; a reconnect handshakes as the paired device
                                      :handshake (efrit-sync-auth-client-handshake pairing-code)
                                      :spec (cond (tls (list :tls tls))
                                                  (local (list :local t))
                                                  (t (list :host host :forwarded t))))))
    (with-current-buffer (efrit-sync-link-inbox link) (set-buffer-multibyte nil))
    ;; a link this device connected to before belongs to one host: a
    ;; challenge naming another is refused (`efrit-sync-auth-forget-host'
    ;; when the host made a new key on purpose)
    (setf (efrit-sync-client-handshake-expected-host-id (efrit-sync-link-handshake link))
          (efrit-sync-auth-known-host host))
    (push link efrit-sync-peer--links)
    (efrit-sync-peer--open link)
    link))

(defun efrit-sync-peer--open (link)
  "Open LINK's transport from its spec and start the handshake."
  (let ((spec (efrit-sync-link-spec link)))
    (efrit-sync-peer--set-state link 'connecting)
    (cond
     ((plist-get spec :tls)
      ;; the prefix matters on the first open only: once the pin is
      ;; stored, `efrit-sync-tls-check-pin' compares against the pin
      (apply #'efrit-sync-peer--open-tls link (plist-get spec :tls)))
     ((plist-get spec :local) (efrit-sync-peer--open-socket link))
     (t
      ;; forward first; connect when the local socket appears
      (let* ((host (plist-get spec :host))
             (path (efrit-sync-link-local-path link))
             (cmd (efrit-sync-peer--ssh-command host path (concat "./" efrit-sync-remote-socket-path))))
        (efrit-log 'info "efrit-sync: forwarding with %s" (string-join cmd " "))
        (setf (efrit-sync-link-ssh link)
              (make-process :name (format "efrit-sync-ssh %s" host) :command cmd :noquery t
                            :buffer (generate-new-buffer (format " *efrit-sync ssh %s*" host) t)
                            :sentinel (lambda (_p event)
                                        (unless (string-match-p "run" event)
                                          (efrit-sync-peer--close link (format "ssh: %s" (string-trim event)))))))
        (efrit-sync-peer--wait-for-socket link path 15))))))

(defun efrit-sync-peer--parse-tls-host (spec)
  "SPEC `tls:HOST:PORT' (IPv6 in brackets) as (HOST PORT nil), or signal."
  (if (string-match "\\`tls:\\(?:\\[\\([^]]+\\)\\]\\|\\([^:]+\\)\\):\\([0-9]+\\)\\'" spec)
      (list (or (match-string 1 spec) (match-string 2 spec)) (string-to-number (match-string 3 spec)) nil)
    (user-error "efrit-sync: a TLS host is tls:HOST:PORT, not %s" spec)))

(defun efrit-sync-peer--open-tls (link host port prefix)
  "Open LINK over TLS to HOST:PORT (pin checked, PREFIX allows the first pin) and start the handshake.
The open returns at once; the connecting socket is LINK's process from
here, so a disconnect meanwhile tears it down like any other.  The
verified socket arrives in the open callback and starts the handshake;
a failure closes LINK with a `tls:' reason, which the reconnect rules
read like a synchronous failure (a changed certificate is final, an
unreachable host is retried)."
  (require 'efrit-sync-tls)
  (let ((close (lambda (err) (efrit-sync-peer--close link (format "tls: %s" (error-message-string err))))))
    (condition-case err
        (setf (efrit-sync-link-process link)
              (efrit-sync-tls-open host port :prefix prefix
                                   :on-open (lambda (process)
                                              (condition-case err (efrit-sync-peer--start link process)
                                                (error (funcall close err))))
                                   :on-fail close))
      (error (funcall close err)))))

(defun efrit-sync-peer--wait-for-socket (link path seconds)
  "Connect LINK once PATH exists, polling for up to SECONDS.
The poll timer is LINK's `socket-timer', so a close cancels it: an
untracked chain would go on polling into the next attempt."
  (let ((deadline (time-add (current-time) seconds)))
    (cl-labels ((try ()
                  (setf (efrit-sync-link-socket-timer link) nil)
                  (cond
                   ((not (eq (efrit-sync-link-state link) 'connecting)) nil)
                   ((file-exists-p path) (efrit-sync-peer--open-socket link))
                   ((time-less-p deadline (current-time))
                    (efrit-sync-peer--close link "ssh forward did not come up"))
                   (t (setf (efrit-sync-link-socket-timer link) (run-with-timer 0.2 nil #'try))))))
      (try))))

(defun efrit-sync-peer--open-socket (link)
  "Open LINK's socket and start the handshake."
  (condition-case err
      (efrit-sync-peer--start link (make-network-process :name (format "efrit-sync %s" (efrit-sync-link-name link))
                                                         :family 'local :service (efrit-sync-link-local-path link)
                                                         :noquery t :coding 'binary))
    (error (efrit-sync-peer--close link (format "connect: %s" (error-message-string err))))))

(defun efrit-sync-peer--start (link proc)
  "PROC is LINK's open transport: wire it up, start the handshake and its clock."
  (setf (efrit-sync-link-process link) proc)
  (set-process-filter proc (lambda (_p bytes) (efrit-sync-peer--filter link bytes)))
  (set-process-sentinel proc (lambda (_p event)
                               (unless (string-match-p "open" event)
                                 (efrit-sync-peer--close link (string-trim event)))))
  (efrit-sync-peer--start-handshake-timer link)
  (let ((hello (efrit-sync-peer--hello link)))
    (setf (efrit-sync-link-key link) (efrit-sync-client-handshake-key (efrit-sync-link-handshake link)))
    (efrit-sync-peer--send link hello)))

(defun efrit-sync-peer--hello (link)
  "LINK's opening frame: the handshake's hello with this Emacs's capabilities."
  (efrit-sync-with-capabilities (efrit-sync-auth-client-hello (efrit-sync-link-handshake link))))

;;;; Reading

(defun efrit-sync-peer--filter (link bytes)
  "Bytes from the host: frame them, then handshake or dispatch each.
The feed takes every complete frame out of the inbox at once, so an
error in one frame must not cost the frames behind it: each is
handled under its own `condition-case'."
  (condition-case err
      (dolist (frame (efrit-sync-wire-feed (efrit-sync-link-inbox link) bytes))
        (condition-case err
            (if (eq (efrit-sync-link-state link) 'ready)
                (efrit-sync-peer--dispatch link frame)
              (efrit-sync-peer--handshake-step link frame))
          (efrit-sync-protocol-error (signal (car err) (cdr err)))
          (error (efrit-log 'warn "efrit-sync: peer error on a %s frame: %s"
                            (efrit-sync-wire-type frame) (error-message-string err)))))
    (efrit-sync-protocol-error (efrit-sync-peer--close link (format "protocol: %s" (cadr err))))
    (error (efrit-log 'warn "efrit-sync: peer error: %s" (error-message-string err)))))

(defun efrit-sync-peer--handshake-step (link frame)
  "Advance LINK's handshake with FRAME from the host.
The `welcome' carries the host's capabilities; they are read here,
beside `efrit-sync-auth-client-step', which owns the authentication."
  (pcase-let ((`(,reply . ,status) (efrit-sync-auth-client-step (efrit-sync-link-handshake link) frame)))
    (when reply (efrit-sync-peer--send link reply))
    (pcase status
      ('failed (efrit-sync-peer--close link (or (efrit-sync-wire-get frame "reason") "refused")))
      ('done
       (let ((hs (efrit-sync-link-handshake link))
             (again (> (efrit-sync-link-attempts link) 0)))
         (efrit-sync-peer--cancel-timers link)
         (setf (efrit-sync-link-host-id link) (efrit-sync-client-handshake-host-id hs)
               (efrit-sync-link-identity link) (efrit-sync-client-handshake-identity hs)
               (efrit-sync-link-scopes link) (efrit-sync-client-handshake-scopes hs)
               (efrit-sync-link-capabilities link) (efrit-sync-capabilities-of frame)
               (efrit-sync-link-host-outdated link) (not (efrit-sync-capabilities-announced-p frame))
               (efrit-sync-link-handshake link) nil
               (efrit-sync-link-attempts link) 0)
         (when (efrit-sync-link-host-outdated link)
           (efrit-log 'warn "efrit-sync: %s runs an older efrit-sync (no capabilities); update it"
                      (efrit-sync-link-name link)))
         ;; the first welcome names the host this link belongs to from now on
         (unless (efrit-sync-auth-known-host (efrit-sync-link-name link))
           (efrit-sync-auth-remember-host (efrit-sync-link-name link) (efrit-sync-link-host-id link)))
         (efrit-log 'info "efrit-sync: %s to %s as %s with %s" (if again "reconnected" "connected")
                    (efrit-sync-link-name link) (efrit-sync-link-identity link)
                    (string-join (efrit-sync-link-scopes link) " "))
         (message "efrit-sync: %s to %s (%s)" (if again "reconnected" "connected") (efrit-sync-link-name link)
                  (string-join (efrit-sync-link-scopes link) " "))
         (efrit-sync-peer--set-state link 'ready)
         (efrit-publish 'sync-link-ready `((:name . ,(efrit-sync-link-name link)) (:again . ,again)))
         (when again (efrit-sync-peer--resubscribe link))
         ;; ask for the list at once
         (efrit-sync-peer--ask-sessions link))))))

(defun efrit-sync-peer--dispatch (link frame)
  (pcase (efrit-sync-wire-type frame)
    ("sessions"
     (when (efrit-sync-peer--take-expected link "sessions" t)
       (setf (efrit-sync-link-sessions link) (append (efrit-sync-wire-get frame "sessions") nil))))
    ;; the host's list changed: it says so, and the peer asks
    ("sessions.changed" (efrit-sync-peer-refresh-sessions link))
    ("snapshot"
     (when (efrit-sync-peer--take-expected link "snapshot" (efrit-sync-wire-get frame "session"))
       (efrit-sync-peer--on-snapshot link frame)))
    ("synchronized"
     (when-let* ((buf (gethash (efrit-sync-wire-get frame "session") (efrit-sync-link-subscriptions link))))
       (with-current-buffer buf (efrit-sync-peer--note "synchronized with the host"))))
    ("event" (efrit-sync-peer--on-event link frame))
    ("ok" (efrit-sync-peer--on-reply link frame))
    ("denied"
     (efrit-sync-peer--on-reply link frame)
     (message "efrit-sync: %s refused %s (%s)" (efrit-sync-link-name link)
              (efrit-sync-wire-get frame "of") (or (efrit-sync-wire-get frame "scope") (efrit-sync-wire-get frame "reason"))))
    ("unknown" (efrit-log 'debug "efrit-sync: host does not know %s" (efrit-sync-wire-get frame "of")))
    ("bye" (efrit-sync-peer--close link (or (efrit-sync-wire-get frame "reason") "bye")))
    ("pong" nil)
    ("proposal"
     ;; the host's user sent or dropped a line this device proposed
     (maphash (lambda (_id buf)
                (when (buffer-live-p buf)
                  (with-current-buffer buf
                    (efrit-sync-peer--note (format "your proposal was %s" (efrit-sync-wire-get frame "outcome"))))))
              (efrit-sync-link-subscriptions link)))
    (_ (unless (run-hook-with-args-until-success 'efrit-sync-peer-frame-functions link frame)
         (efrit-log 'debug "efrit-sync: ignoring frame %s" (efrit-sync-wire-type frame))))))

(defvar efrit-sync-peer-frame-functions nil
  "Functions (LINK FRAME) tried in turn on a frame this file does not handle.
The first to return non-nil took it.  efrit-sync-share adds the
shared-buffer frames here.")

;;;; Sessions and subscribing

(defun efrit-sync-peer--link-by-name (name)
  (cl-find name (efrit-sync-peer-links) :key #'efrit-sync-link-name :test #'equal))

(defun efrit-sync-peer-buffer-for (event)
  "The peer buffer rendering remote EVENT, or nil.
EVENT names its session (`:session-id') and may name its link
\(`:link', the link object); without one, any link's buffer for the
session.  Two links may watch one session (two devices from one
Emacs, as the tests do), so the link decides, not the session id.
Events marked `:remote' are routed here by `efrit-agent--event-buffer'."
  (let ((id (alist-get :session-id event))
        (link (alist-get :link event)))
    (cl-some (lambda (l)
               (when (or (null link) (eq link l))
                 (let ((b (gethash id (efrit-sync-link-subscriptions l))))
                   (and (buffer-live-p b) b))))
             efrit-sync-peer--links)))

(defvar efrit-sync-peer-buffer-function)
(setq efrit-sync-peer-buffer-function #'efrit-sync-peer-buffer-for)

;;;###autoload
(defun efrit-sync-peer-refresh-sessions (link)
  "Ask LINK's host for its session list again; the answer updates `efrit-sync-link-sessions'.
The host sends the list on its own when a session opens or closes
\(0.35.10); this is for a caller that wants to be sure, and for a
host that predates that."
  (when (eq (efrit-sync-link-state link) 'ready)
    (efrit-sync-peer--ask-sessions link)))

(defun efrit-sync-sessions (link)
  "Pick one of LINK's sessions and open it here.
What you can do in it depends on the device's scopes: watch with
`session:read', type and cancel with `session:drive', answer the
host's prompts and questions with `session:approve'."
  (interactive
   (list (let ((links (efrit-sync-peer-links)))
           (cond ((null links) (user-error "efrit-sync: not connected; M-x efrit-sync-connect"))
                 ((cdr links) (efrit-sync-peer--link-by-name
                               (completing-read "Host: " (mapcar #'efrit-sync-link-name links) nil t)))
                 (t (car links))))))
  (let* ((metas (efrit-sync-link-sessions link))
         (choices (mapcar (lambda (m) (cons (format "%s  %s  [%s]  %s" (alist-get 'id m) (alist-get 'directory m)
                                                    (alist-get 'status m) (alist-get 'title m))
                                            (alist-get 'id m)))
                          metas)))
    (if (null choices)
        (message "efrit-sync: %s offers no sessions yet" (efrit-sync-link-name link))
      (efrit-sync-subscribe link (cdr (assoc (completing-read "Session: " choices nil t) choices))))))

(defun efrit-sync-subscribe (link session-id)
  "Subscribe to SESSION-ID on LINK; returns the peer buffer."
  (let ((buf (or (gethash session-id (efrit-sync-link-subscriptions link))
                 (efrit-sync-peer--make-buffer link session-id))))
    (puthash session-id buf (efrit-sync-link-subscriptions link))
    (efrit-sync-peer--subscribe-session link session-id)
    (pop-to-buffer buf)
    buf))

(defvar-local efrit-sync-peer--link nil
  "In a peer buffer: the link it belongs to.")

(defvar-local efrit-sync-peer--messages nil
  "In a peer buffer: the host's message-id -> (START . ID) of the drawn message.
START is a marker at its first character and ID its `efrit-id' in
this buffer; `efrit-sync-peer--message-region' finds its end.")

(defvar-local efrit-sync-peer--meta nil
  "In a peer buffer: the host's last session meta alist (symbol keys).")

(defvar-local efrit-sync-peer--queue nil
  "In a peer buffer: the host session's queued inputs, from `queue-changed'.")

(defun efrit-sync-peer--make-buffer (link session-id)
  "A fresh agent buffer that renders SESSION-ID from LINK."
  (require 'efrit-agent)
  (let ((buf (generate-new-buffer (format "*efrit[%s@%s]*" session-id (efrit-sync-link-name link)))))
    (with-current-buffer buf
      (efrit-agent-mode)
      (setq efrit-agent--session-id session-id
            efrit-agent--repl-session nil
            efrit-sync-peer--link link
            efrit-sync-peer--messages (make-hash-table :test 'equal))
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (efrit-sync-peer-mode 1)
      (setq efrit-agent-answer-function #'efrit-sync-peer--deliver-answer
            efrit-agent-input-prompt-function #'efrit-sync-peer--prompt-text
            ;; the header's buttons read the host's meta and set the host's
            efrit-agent-settings-remote-meta-function (lambda () efrit-sync-peer--meta)
            efrit-agent-settings-remote-set-function #'efrit-sync-peer-set
            efrit-agent-settings-link-label-function #'efrit-sync-peer-header-label
            efrit-agent-settings-link-menu-function #'efrit-sync-peer-link-menu)
      (efrit-sync-peer--set-prompt))
    buf))

(defun efrit-sync-peer--scope-p (scope)
  "Whether this buffer's link was granted SCOPE (a string)."
  (and efrit-sync-peer--link
       (member scope (efrit-sync-link-scopes efrit-sync-peer--link))))

(defun efrit-sync-peer--prompt-text ()
  "The idle input prompt of a peer buffer: what the device may do here."
  (cond
   ((not efrit-sync-peer--link) "disconnected ")
   ((eq (efrit-sync-link-state efrit-sync-peer--link) 'closed) "disconnected ")
   ((eq (efrit-sync-link-state efrit-sync-peer--link) 'reconnecting)
    (format "reconnecting to %s… " (efrit-sync-link-name efrit-sync-peer--link)))
   ((eq (efrit-sync-link-state efrit-sync-peer--link) 'connecting)
    (format "connecting to %s… " (efrit-sync-link-name efrit-sync-peer--link)))
   ((efrit-sync-peer--scope-p "session:drive")
    (format "%s> " (efrit-sync-link-name efrit-sync-peer--link)))
   ((efrit-sync-peer--scope-p "session:propose")
    (format "propose to %s> " (efrit-sync-link-name efrit-sync-peer--link)))
   (t (format "watching %s (read-only) " (efrit-sync-link-name efrit-sync-peer--link)))))

(defun efrit-sync-peer--set-prompt ()
  (efrit-agent--set-input-prompt (efrit-sync-peer--prompt-text)))

(defun efrit-sync-peer--mark-disconnected ()
  (efrit-sync-peer--set-prompt))

(defun efrit-sync-peer--note (text)
  (efrit-agent--append-to-conversation (propertize (concat "  ⇄ " text "\n") 'face 'shadow) '(efrit-type sync-note)))

(defun efrit-sync-peer--on-snapshot (link frame)
  (let* ((id (efrit-sync-wire-get frame "session"))
         (meta (efrit-sync-wire-get frame "meta"))
         (buf (gethash id (efrit-sync-link-subscriptions link))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (efrit-sync-peer--apply-meta meta)
        (efrit-sync-peer--note (format "%s on %s · %s · %s · %s"
                                       (alist-get 'directory meta) (efrit-sync-link-name link)
                                       (alist-get 'model meta) (alist-get 'approval meta) (alist-get 'status meta)))
        (when (efrit-sync-link-host-outdated link)
          (efrit-sync-peer--note (format "%s runs an older efrit-sync (no capabilities); update it"
                                         (efrit-sync-link-name link))))))))

(defun efrit-sync-peer--apply-meta (meta)
  "Keep the host's META on the buffer for the header."
  (setq-local efrit-sync-peer--meta meta)
  (let ((status (alist-get 'status meta)))
    (when (stringp status) (setq efrit-agent--status (intern status))))
  (force-mode-line-update))

(defun efrit-sync-peer--on-event (link frame)
  "Render event FRAME: a whole-message update by hand, everything else via the bus."
  (let* ((id (efrit-sync-wire-get frame "session"))
         (seq (efrit-sync-wire-get frame "seq"))
         (buf (gethash id (efrit-sync-link-subscriptions link))))
    (when (numberp seq) (puthash id seq (efrit-sync-link-cursors link)))
    (when (buffer-live-p buf)
      (pcase (efrit-sync-wire-get frame "ev")
        ;; the host's session has a new id after a handoff: the buffer
        ;; follows it, so later events and this buffer's commands
        ;; (which name `efrit-agent--session-id') still meet
        ("session-renamed"
         (let ((new-id (efrit-sync-wire-get frame "new-id")))
           (when (stringp new-id)
             (remhash id (efrit-sync-link-subscriptions link))
             (puthash new-id buf (efrit-sync-link-subscriptions link))
             (when-let* ((seq (gethash id (efrit-sync-link-cursors link))))
               (puthash new-id seq (efrit-sync-link-cursors link)))
             (remhash id (efrit-sync-link-cursors link))
             (with-current-buffer buf
               (setq efrit-agent--session-id new-id)
               (efrit-sync-peer--note (format "the host handed the session over; it is now %s" new-id))))))
        ("message.updated"
         (with-current-buffer buf
           (efrit-sync-peer--render-message (efrit-sync-wire-get frame "message-id")
                                            (efrit-sync-wire-get frame "text")
                                            (eq (efrit-sync-wire-get frame "streaming") t))))
        ("session-meta"
         (with-current-buffer buf
           (efrit-sync-peer--apply-meta
            (cl-remove-if-not (lambda (c) (memq (car c) '(model approval directory title status directories))) frame))))
        ("user-input"
         (with-current-buffer buf
           (efrit-agent--add-user-message (or (efrit-sync-wire-get frame "text") "")
                                          (let ((k (efrit-sync-wire-get frame "kind")))
                                            (and (stringp k) (not (equal k "turn")) (intern k))))))
        ("queue-changed"
         (with-current-buffer buf
           (setq efrit-sync-peer--queue (append (efrit-sync-wire-get frame "texts") nil))
           (force-mode-line-update)))
        ("prompt"
         (with-current-buffer buf
           (efrit-sync-peer--show-prompt (efrit-sync-event-from-json frame))))
        ("prompt-answered"
         (with-current-buffer buf
           (efrit-sync-peer--close-prompt (efrit-sync-wire-get frame "prompt-id")
                                          (format "answered by %s: %s" (efrit-sync-wire-get frame "by")
                                                  (efrit-sync-wire-get frame "answer")))))
        ("prompt-closed"
         (with-current-buffer buf
           (efrit-sync-peer--close-prompt nil "closed on the host")))
        (_
         (when-let* ((event (efrit-sync-event-from-json frame)))
           ;; the ordinary subscribers find the buffer by the session
           ;; id and the link's name (`efrit-sync-peer-buffer-for')
           (efrit-publish (alist-get :type event)
                          (cons (cons :link link) (cdr event)))))))))

;;;; Driving: the input line and the keys, as on the host

(defvar efrit-sync-peer--ref-counter 0)

(defun efrit-sync-peer--request (type fields &optional thunk)
  "Send a command of TYPE with FIELDS for this buffer's session; return its ref.
FIELDS is a plist of string keys; the session id and a fresh ref are
added.  THUNK, when given, runs with the host's reply
\(`efrit-sync-peer--on-reply').  It is filed under the ref before the
frame goes out: `process-send-string' runs process filters while it
waits for room in the socket, and a reply dispatched then must find
its thunk."
  (unless (and efrit-sync-peer--link (eq (efrit-sync-link-state efrit-sync-peer--link) 'ready))
    (user-error "efrit-sync: not connected to the host"))
  (let ((ref (format "r%d" (cl-incf efrit-sync-peer--ref-counter))))
    (when thunk (push (cons ref thunk) efrit-sync-peer--pending))
    (efrit-sync-peer--send efrit-sync-peer--link
                           (apply #'efrit-sync-wire-frame type "session" efrit-agent--session-id "ref" ref fields))
    ref))

(defun efrit-sync-link-request (link frame callback)
  "Send FRAME (an alist, a fresh `ref' added) on LINK; CALLBACK gets the reply frame.
For commands that belong to no session buffer (the shared-buffer
commands); a session buffer's commands use `efrit-sync-peer--request'."
  (unless (eq (efrit-sync-link-state link) 'ready)
    (user-error "efrit-sync: not connected to %s" (efrit-sync-link-name link)))
  (let ((ref (format "l%d" (cl-incf efrit-sync-peer--ref-counter))))
    (push (cons ref callback) (efrit-sync-link-pending link))
    (efrit-sync-peer--send link (append frame (list (cons 'ref ref))))
    ref))

(defun efrit-sync-peer--on-reply (link frame)
  "An `ok' or `denied' answer to a command: hand it to whoever asked."
  (let ((ref (efrit-sync-wire-get frame "ref")))
    (when-let* ((cell (and ref (assoc ref (efrit-sync-link-pending link)))))
      (setf (efrit-sync-link-pending link) (delq cell (efrit-sync-link-pending link)))
      (funcall (cdr cell) frame))
    (maphash (lambda (_id buf)
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (when-let* ((cell (and ref (assoc ref efrit-sync-peer--pending))))
                     (setq efrit-sync-peer--pending (delq cell efrit-sync-peer--pending))
                     (funcall (cdr cell) frame)))))
             (efrit-sync-link-subscriptions link))
    (when (equal (efrit-sync-wire-type frame) "denied")
      (efrit-log 'info "efrit-sync: %s denied %s: %s" (efrit-sync-link-name link)
                 (efrit-sync-wire-get frame "of")
                 (or (efrit-sync-wire-get frame "scope") (efrit-sync-wire-get frame "reason"))))))

(defun efrit-sync-peer--require-scope (scope what)
  "Signal a `user-error' naming WHAT when this link lacks SCOPE."
  (unless (efrit-sync-peer--scope-p scope)
    (user-error "efrit-sync: this device may not %s here (no %s scope; pair again with it)" what scope)))

(defun efrit-sync-peer-send (&optional queue)
  "Send the input to the host's session: a turn, or a steer while one runs.
With QUEUE (M-RET), queue it for after the running turn instead.  The
host decides what the line becomes and echoes it as a `user-input'
event, which is when it appears here; the draft stays until then."
  (interactive "P")
  (let ((propose (and (not (efrit-sync-peer--scope-p "session:drive"))
                      (efrit-sync-peer--scope-p "session:propose"))))
    (unless propose
      (efrit-sync-peer--require-scope "session:drive" "send input"))
    (let ((input (efrit-agent--get-input)))
      (if (or (null input) (string-empty-p (string-trim input)))
          (message "Nothing to send")
        (efrit-agent--add-to-history input)
        (efrit-agent--reset-history-navigation)
        (let ((buf (current-buffer)) (text input))
          (efrit-sync-peer--request
           ;; a proposal waits on the host with buttons: its user decides
           (if propose "session.propose" "session.send")
           (if propose (list "text" input) (list "text" input "mode" (if queue "queue" "send")))
           (lambda (reply)
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (if (equal (efrit-sync-wire-type reply) "ok")
                     (progn
                       ;; the host took it: the draft goes; the host's
                       ;; `user-input' event draws the line
                       (when (equal (efrit-agent--get-input) text) (efrit-agent--clear-input))
                       (message "efrit-sync: %s" (pcase (efrit-sync-wire-get reply "did")
                                                   ("sent" "sent to the host")
                                                   ("steered" "steering the host's turn")
                                                   ("queued" "queued on the host")
                                                   ("answered" "answered the question")
                                                   ("proposed" "proposed; the host's user decides")
                                                   (d (format "host says %s" d))))
                       (when (equal (efrit-sync-wire-get reply "did") "proposed")
                         (efrit-sync-peer--note (format "proposed: %s" (truncate-string-to-width text 60 nil nil "…")))))
                   (message "efrit-sync: the host refused the line: %s"
                            (or (efrit-sync-wire-get reply "scope") (efrit-sync-wire-get reply "reason")))))))))))))

(defun efrit-sync-peer-send-queue ()
  "Queue the input on the host for after its running turn (M-RET)."
  (interactive)
  (efrit-sync-peer-send t))

(defun efrit-sync-peer-cancel ()
  "Cancel the host session's running turn (C-c C-k)."
  (interactive)
  (efrit-sync-peer--require-scope "session:drive" "cancel the turn")
  (efrit-sync-peer--request "session.cancel" nil)
  (message "efrit-sync: asked the host to cancel the turn"))

(defun efrit-sync-peer-set (key value)
  "Ask the host to set KEY (\"model\", \"approval\", \"directory\") of the session to VALUE."
  (efrit-sync-peer--require-scope "session:drive" (format "set the %s" key))
  (let ((buf (current-buffer)))
    (efrit-sync-peer--request
     "session.set" (list "key" key "value" value)
     (lambda (reply)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (if (equal (efrit-sync-wire-type reply) "ok")
               (message "efrit-sync: %s set to %s on the host" key value)
             (message "efrit-sync: the host refused to set the %s: %s" key
                      (or (efrit-sync-wire-get reply "scope") (efrit-sync-wire-get reply "reason"))))))))))

(defun efrit-sync-peer-answer-question (text)
  "Answer the host session's pending question with TEXT."
  (interactive "sAnswer: ")
  (efrit-sync-peer--require-scope "session:approve" "answer the question")
  (efrit-sync-peer--request "session.answer-question" (list "text" text)))

(defun efrit-sync-peer--ret-filter (cmd)
  "RET in a peer buffer: CMD in the input region, else nil (the row toggle).
Nil also while a transient menu is up (`efrit-agent--input-takes-return-p')."
  (and (fboundp 'efrit-agent--input-takes-return-p)
       (funcall 'efrit-agent--input-takes-return-p)
       cmd))

(defvar efrit-sync-peer-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") '(menu-item "" efrit-sync-peer-send :filter efrit-sync-peer--ret-filter))
    (define-key map [return] '(menu-item "" efrit-sync-peer-send :filter efrit-sync-peer--ret-filter))
    (define-key map (kbd "M-<return>") #'efrit-sync-peer-send-queue)
    (define-key map (kbd "C-c C-c") #'efrit-sync-peer-send)
    (define-key map (kbd "C-c C-k") #'efrit-sync-peer-cancel)
    map)
  "Keys of a peer buffer that go to the host instead of a local session.
Shadows the agent buffer's send and cancel; everything else (folds,
links, the menu) is the agent buffer's own.")

(define-minor-mode efrit-sync-peer-mode
  "In an agent buffer that shows another Emacs's session: keys drive the host.
\\{efrit-sync-peer-mode-map}"
  :lighter " ⇄"
  :keymap efrit-sync-peer-mode-map)

;;;; The host's prompts, drawn as rows with buttons

(defvar-local efrit-sync-peer--prompt nil
  "In a peer buffer: the host's open prompt as the `prompt' event alist, or nil.")

(defun efrit-sync-peer--show-prompt (event)
  "Draw the host's modal prompt EVENT: its label, detail, and one button per option.
With `session:approve' the buttons send `prompt.answer'; without it
they say so.  A prompt already drawn (the snapshot repeats an open
one) is drawn once."
  (let ((id (alist-get :prompt-id event)))
    (unless (equal id (alist-get :prompt-id efrit-sync-peer--prompt))
      (setq efrit-sync-peer--prompt event)
      (let ((options (alist-get :options event))
            (approve (efrit-sync-peer--scope-p "session:approve"))
            (buf (current-buffer))
            (start nil))
        (efrit-agent--with-render
          (goto-char (efrit-agent--insertion-point))
          (setq start (point))
          (insert (propertize (format "  ⛨ the host asks: %s\n" (alist-get :label event)) 'face 'efrit-sandbox-prompt-face))
          (when-let* ((detail (alist-get :detail event)))
            (unless (string-empty-p (string-trim detail))
              (dolist (line (seq-take (split-string (string-trim-right detail) "\n") 12))
                (insert (propertize (concat "     " (truncate-string-to-width line (max 40 (- (window-width) 8)) nil nil "…") "\n")
                                    'face 'efrit-sandbox-detail-face)))))
          (if (not options)
              (insert (propertize "     (this prompt can only be answered on the host)\n" 'face 'shadow))
            (dolist (opt options)
              (let ((name (car opt)) (label (cadr opt)))
                (insert "     ")
                (if approve
                    (widget-create 'push-button
                                   :keymap efrit-agent-option-widget-map
                                   :notify (lambda (&rest _)
                                             (with-current-buffer buf
                                               (efrit-sync-peer-answer-prompt id name)))
                                   :help-echo (format "answer the host's prompt with %s" name)
                                   :button-face 'efrit-agent-option
                                   :format "%[%v%]"
                                   (format "%s  %s" name label))
                  (insert (propertize (format "%s  %s" name label) 'face 'shadow)))
                (insert "\n")))
            (unless approve
              (insert (propertize "     (this device may watch, not answer: no session:approve scope)\n" 'face 'shadow))))
          (insert "\n")
          (add-text-properties start (point) (list 'efrit-type 'sync-prompt 'efrit-sync-prompt-id id))
          (efrit-agent--seal-rendered start (point)))))))

(defun efrit-sync-peer-answer-prompt (id name)
  "Answer the host's prompt ID with option NAME; the host says if it was first."
  (efrit-sync-peer--require-scope "session:approve" "answer the host's prompt")
  (let ((buf (current-buffer)))
    (efrit-sync-peer--request
     "prompt.answer" (list "prompt" id "answer" name)
     (lambda (reply)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (if (equal (efrit-sync-wire-type reply) "ok")
               (message "efrit-sync: answered %s" name)
             (message "efrit-sync: the host did not take the answer: %s"
                      (or (efrit-sync-wire-get reply "reason") (efrit-sync-wire-get reply "scope"))))))))))

(defun efrit-sync-peer--close-prompt (id outcome)
  "The host's prompt ID (nil: whichever is open) closed: fold its buttons into OUTCOME."
  (when (and efrit-sync-peer--prompt
             (or (null id) (equal id (alist-get :prompt-id efrit-sync-peer--prompt))))
    (let ((pid (alist-get :prompt-id efrit-sync-peer--prompt))
          (label (alist-get :label efrit-sync-peer--prompt)))
      (setq efrit-sync-peer--prompt nil)
      (efrit-agent--with-render
        (save-excursion
          (goto-char (point-min))
          (when-let* ((start (text-property-any (point-min) (point-max) 'efrit-sync-prompt-id pid)))
            (let ((end (or (next-single-property-change start 'efrit-sync-prompt-id) (point-max)))
                  (inhibit-read-only t))
              (delete-region start end)
              (goto-char start)
              (let ((s (point)))
                (insert (propertize (format "  ⛨ %s — %s\n\n" label outcome) 'face 'shadow))
                (add-text-properties s (point) (list 'efrit-type 'sync-prompt-done))
                (efrit-agent--seal-rendered s (point))))))))))

;;;; The model's questions: answered through the host
;;
;; The agent buffer draws the question, its option widgets, the 1-9
;; keys and the menu itself; in a peer buffer they all deliver through
;; `efrit-agent-answer-function', which sends `session.answer-question'.
;; The host's `question-answered' event marks it answered here.

(defun efrit-sync-peer--deliver-answer (text)
  "`efrit-agent-answer-function' of a peer buffer: the answer goes to the host."
  (if (efrit-sync-peer--scope-p "session:approve")
      (efrit-sync-peer-answer-question text)
    (message "efrit-sync: this device may watch the question, not answer it (no session:approve scope)")))

;;;; The header: what the peer's buttons do

(defun efrit-sync-peer-header-label ()
  "For the header of a peer buffer: \"⇄ HOST\" with the scopes in the tooltip."
  (when efrit-sync-peer--link
    (propertize (format "⇄ %s" (efrit-sync-link-name efrit-sync-peer--link))
                'help-echo (format "a session on %s\nscopes: %s\nmouse-1: the link's menu"
                                   (efrit-sync-link-name efrit-sync-peer--link)
                                   (string-join (efrit-sync-link-scopes efrit-sync-peer--link) " ")))))

(defun efrit-sync-peer-link-menu ()
  "The popup menu of the ⇄ button: the link, its scopes, disconnect."
  (let ((menu (make-sparse-keymap "This session's host"))
        (link efrit-sync-peer--link))
    (define-key menu [disconnect]
                `(menu-item "   disconnect" (lambda () (interactive) (efrit-sync-disconnect ,link))))
    (define-key menu [sessions]
                `(menu-item "   another session of this host…" (lambda () (interactive) (efrit-sync-sessions ,link))))
    (define-key menu [sep] '(menu-item "--"))
    (define-key menu [scopes]
                `(menu-item ,(format "   scopes: %s" (string-join (efrit-sync-link-scopes link) " ")) ignore :enable nil))
    (define-key menu [what]
                `(menu-item ,(format "⇄ %s · %s" (efrit-sync-link-name link)
                                     (pcase (efrit-sync-link-state link)
                                       ('ready "connected")
                                       ('reconnecting (format "reconnecting (attempt %d)" (efrit-sync-link-attempts link)))
                                       ('connecting "connecting")
                                       (_ "closed")))
                            ignore :enable nil))
    menu))

(defun efrit-sync-peer-queue-label ()
  "For the mode line: how many inputs wait on the host, or nil."
  (when efrit-sync-peer--queue
    (format "%d queued" (length efrit-sync-peer--queue))))

(defun efrit-sync-peer--message-region (entry)
  "The (START . END) of the message drawn for ENTRY, or nil when it is gone.
ENTRY is (START-MARKER . ID), see `efrit-sync-peer--messages'.  END
is where the run of text carrying ID stops, plus the bare newlines the
closing pass put after it.  The end is read from the text, not kept
in a marker: a marker that grows with the message also swallows a row
appended right at its end, and one that does not grow loses the
closing pass's newlines."
  (let ((start (car entry)) (id (cdr entry)))
    (when (and (marker-position start)
               (equal (get-text-property start 'efrit-id) id))
      (let ((end (or (next-single-property-change start 'efrit-id) (point-max))))
        (while (and (< end (point-max))
                    (eq (char-after end) ?\n)
                    (null (get-text-property end 'efrit-id))
                    (null (get-text-property end 'efrit-type)))
          (setq end (1+ end)))
        (cons (marker-position start) end)))))

(defun efrit-sync-peer--render-message (message-id text streaming)
  "Show the whole TEXT of MESSAGE-ID: replace what was drawn for it before.
The new text goes where the old was, so a steer echo, a note or a tool
row drawn after the message stays below it.  A redraw of the message
being streamed drops the open state instead of closing it: a closing
pass on text about to be replaced only left blank lines behind.
Another open message is closed first.  The closing pass, when
STREAMING is nil, renders the region's Markdown in place."
  (let ((entry (gethash message-id efrit-sync-peer--messages)))
    (efrit-agent--stream-flush)
    (when efrit-agent--streaming-message
      (if (and entry (equal (nth 0 efrit-agent--streaming-message) (cdr entry)))
          (setq efrit-agent--streaming-message nil)
        (efrit-agent--stream-end-message)))
    (let ((region (and entry (efrit-sync-peer--message-region entry))))
      (when region
        (efrit-agent--with-render
          (delete-region (car region) (cdr region))))
      (efrit-agent--stream-start-message (or text "") (and region (car entry))))
    (when entry (set-marker (car entry) nil))
    (puthash message-id (cons (nth 1 efrit-agent--streaming-message)
                              (nth 0 efrit-agent--streaming-message))
             efrit-sync-peer--messages)
    (unless streaming
      (efrit-agent--stream-end-message))))

;;;; Disconnect

;;;###autoload
(defun efrit-sync-disconnect (link)
  "Close LINK for good: no reconnect."
  (interactive
   (list (let ((links efrit-sync-peer--links))
           (cond ((null links) (user-error "efrit-sync: no links"))
                 ((cdr links) (let ((name (completing-read "Disconnect from: " (mapcar #'efrit-sync-link-name links) nil t)))
                                (cl-find name links :key #'efrit-sync-link-name :test #'equal)))
                 (t (car links))))))
  (setf (efrit-sync-link-user-closed link) t)
  (efrit-sync-peer--close link "user"))

(provide 'efrit-sync-peer)

;;; efrit-sync-peer.el ends here
