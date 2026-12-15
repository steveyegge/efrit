;;; efrit-sync-share.el --- Share an ordinary buffer between Emacsen -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, comm

;;; Commentary:

;; The host shares a buffer (`efrit-share-buffer'); paired peers with
;; `buffer:read' open a replica (`efrit-sync-open-buffer') and, with
;; `buffer:write', type into it.  Every replica is an `efrit-crdt'
;; buffer; the host is the sequencer: a peer's op goes to the host,
;; which applies it to its own buffer and sends it on to the other
;; peers, so every replica sees every op in one order per source.
;; The host's own typing is an op like any other.
;;
;; What crosses the wire: text and ids (JSON), the major mode's name,
;; the file's name for display, cursors as ids.  Never text
;; properties, overlays, buffer-locals or processes.  A peer sets the
;; mode only when it is in `efrit-sync-share-modes' (a mode symbol
;; from the wire is looked up there, never called by name), and a
;; buffer with a live process cannot be shared at all: a shared shell
;; is a remote shell, and the agent session is how a peer runs things.
;;
;; Divergence (an edit the hooks did not see) is caught by a digest
;; the host sends after each idle pause; a replica whose digest differs
;; asks for a fresh snapshot.  A peer that cannot apply an op for the
;; same reason asks too.  The host's `efrit-unshare-buffer' turns the
;; replicas read-only.
;;
;; Reverse direction: a peer shares one of its buffers with
;; `efrit-share-buffer' on a link (`efrit-sync-share-to-host'); the
;; host keeps the authoritative replica and relays, so the other peers
;; see it as any shared buffer.  The host's user finds it under the
;; peer's label.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-common)
(require 'efrit-log)
(require 'efrit-events)
(require 'efrit-crdt)
(require 'efrit-sync-wire)
(require 'efrit-sync-auth)
(require 'efrit-sync-host)
(require 'tabulated-list)

(declare-function efrit-sync-peer--send "efrit-sync-peer" (link frame))
(declare-function efrit-sync-link-request "efrit-sync-peer" (link frame callback))
(declare-function efrit-sync-link-name "efrit-sync-peer" (link))
(declare-function efrit-sync-link-scopes "efrit-sync-peer" (link))
(declare-function efrit-sync-link-state "efrit-sync-peer" (link))
(declare-function efrit-sync-link-capable-p "efrit-sync-peer" (link capability))
(declare-function efrit-sync-peer-links "efrit-sync-peer")
(defvar efrit-sync-peer-frame-functions)

(defgroup efrit-sync-share nil
  "Shared editing of ordinary buffers between paired Emacsen."
  :group 'efrit-sync)

(defcustom efrit-sync-share-modes
  '(fundamental-mode text-mode prog-mode emacs-lisp-mode lisp-interaction-mode lisp-mode
    python-mode python-ts-mode c-mode c-ts-mode c++-mode c++-ts-mode js-mode js-ts-mode
    typescript-ts-mode tsx-ts-mode ruby-mode ruby-ts-mode go-mode go-ts-mode rust-mode rust-ts-mode
    sh-mode bash-ts-mode makefile-mode json-mode json-ts-mode yaml-mode yaml-ts-mode toml-ts-mode
    markdown-mode conf-mode conf-unix-mode css-mode css-ts-mode html-mode mhtml-mode
    sql-mode java-mode java-ts-mode perl-mode cperl-mode tex-mode latex-mode nxml-mode)
  "Major modes a replica may enter for a shared buffer's mode name.
A name from the wire is looked up here; anything else leaves the
replica in `fundamental-mode'.  Modes that start processes or read
files on entry do not belong here: `org-mode' is out because its
startup reads `#+SETUPFILE' (a file or a URL) and runs previews from
the buffer's text; add it back here with `org-inhibit-startup' in
mind if you trust everyone who may type into a shared buffer."
  :type '(repeat symbol)
  :group 'efrit-sync-share)

(defcustom efrit-sync-share-digest-seconds 5
  "Seconds after the last change before the host sends a digest of a shared buffer.
Every change restarts the clock, so a digest goes out once typing
pauses."
  :type 'number
  :group 'efrit-sync-share)

(defcustom efrit-sync-share-cursor-seconds 0.3
  "How often at most a replica sends its point to the others."
  :type 'number
  :group 'efrit-sync-share)

(defcustom efrit-sync-share-batch-idle-seconds 0.1
  "Seconds of no typing before a replica's edits go out, as one frame.
Every edit restarts the pause; `efrit-sync-share-batch-max-seconds'
bounds the wait while typing goes on."
  :type 'number
  :group 'efrit-sync-share)

(defcustom efrit-sync-share-batch-max-seconds 2
  "The longest a replica holds edits back while typing continues."
  :type 'number
  :group 'efrit-sync-share)

(defcustom efrit-sync-share-outbox-max 5000
  "Edits a replica keeps for the host while its link is down.
Past this the kept edits are dropped: the host's snapshot wins when
the link comes back, and the user is told."
  :type 'integer
  :group 'efrit-sync-share)

(defcustom efrit-sync-share-owner-grace-seconds 60
  "How long the host keeps a buffer a peer shared after that peer's link dropped.
The peer's link reconnects by itself; within this time it takes its
share back and the other devices never see it end."
  :type 'number
  :group 'efrit-sync-share)

(defcustom efrit-sync-share-debug-ops nil
  "Non-nil logs every batch of edits sent or received, at debug level.
Each line names the buffer, the direction, the site and the ops."
  :type 'boolean
  :group 'efrit-sync-share)

(defface efrit-sync-share-cursor
  '((t :inherit cursor))
  "Another device's point in a shared buffer."
  :group 'efrit-sync-share)

(defface efrit-sync-share-region
  '((t :inherit region))
  "Another device's active region in a shared buffer."
  :group 'efrit-sync-share)

;;;; State on a replica (host or peer)

(defvar-local efrit-sync-share--name nil
  "The shared buffer's name on the wire; non-nil in a replica.")
(defvar-local efrit-sync-share--role nil
  "`host' in the host's own buffer, `peer' in a replica of the host's.")
(defvar-local efrit-sync-share--link nil
  "In a peer replica: the link to the host.")
(defvar-local efrit-sync-share--site nil
  "This replica's site number (the host hands them out).")
(defvar-local efrit-sync-share--cursors nil
  "Site → (LABEL POINT-OVERLAY REGION-OVERLAY) of the other devices.")
(defvar-local efrit-sync-share--cursor-timer nil)
(defvar-local efrit-sync-share--last-cursor nil
  "(POINT . MARK) last sent, to send only on movement.")
(defvar-local efrit-sync-share--following nil
  "The site whose point this buffer's windows follow, or nil.")
(defvar-local efrit-sync-share--site-labels nil
  "Site → label, from the host's snapshot and `buf.sites'.")
(defvar-local efrit-sync-share--owned nil
  "Non-nil in a buffer this Emacs shared to a host (`efrit-sync-share-to-host').")
(defvar-local efrit-sync-share--outbox nil
  "Edits (ops) not yet sent, newest first.
The batch timer sends them as one frame; while the link is down, or a
snapshot is awaited, they wait here and go out after the snapshot.")
(defvar-local efrit-sync-share--batch-timer nil)
(defvar-local efrit-sync-share--batch-since nil
  "When the oldest op in the outbox was queued (`float-time'), or nil.")
(defvar-local efrit-sync-share--awaiting-snapshot nil
  "Non-nil from a subscribe until the host's snapshot loaded: edits are held.
In a replica this is also the record that a `buf.snapshot' was asked
for: with a host that has the `expect' capability, one that arrives
while this is nil is dropped.")
(defvar-local efrit-sync-share--digest-timer nil)
(defvar-local efrit-sync-share--epoch nil
  "In a replica: the epoch of its ids, how many times the host identified the text.
The host counts in its share's `epoch' slot; a replica takes the
number from the snapshot, an owner from the `ok' of `buffer.share'.
Ops are made under an epoch and apply to it only.  Nil until known,
and with a host from before epochs.")
(defvar-local efrit-sync-share--seq nil
  "The sequence number of the last op frame this buffer sent, or nil before the first.
A replica re-bases it on the host's `seen' at every snapshot, so the
numbers it sends after a reconnect follow the ones the host took.")
(defvar-local efrit-sync-share--seen nil
  "Site → sequence number of the last op frame taken from that site.
On the host, the truth, sent in `buf.snapshot' and `buf.digest' as
`seen'; in a replica, loaded from the snapshot and advanced per
`buf.op'.")
(defvar efrit-sync-share-authors-mode)

;; A replica enters the host's major mode after it was set up, and a
;; mode change kills the ordinary locals: these survive it.
(dolist (v '(efrit-sync-share--name efrit-sync-share--role efrit-sync-share--link
             efrit-sync-share--site efrit-sync-share--cursors efrit-sync-share--site-labels
             efrit-sync-share--following efrit-sync-share--owned efrit-sync-share--outbox
             efrit-sync-share--batch-timer efrit-sync-share--batch-since
             efrit-sync-share--awaiting-snapshot efrit-sync-share--authors
             efrit-sync-share--epoch efrit-sync-share--seq efrit-sync-share--seen))
  (put v 'permanent-local t))

;;;; Timers that belong to a buffer
;;
;; Every timer here runs in one shared buffer and must not outlive it
;; or its share: the cursor throttle, the host's digest, the batch of
;; outgoing edits, the author overlays' refresh.  One helper owns the
;; pattern (after ethermacs, 0.33.0): the timer is kept in a
;; buffer-local variable, a second request replaces the first, and the
;; function runs only while the buffer lives and is still shared.
;; Plain timers, not idle timers: an idle timer never fires while a
;; batch Emacs waits in `accept-process-output', and a tzz-style
;; command loop that is never idle would hold them too.

(defun efrit-sync-share--timer (var seconds fn)
  "Run FN in this buffer after SECONDS; the timer is kept in VAR, a buffer-local symbol.
A timer already in VAR is cancelled first.  FN runs with VAR cleared,
and only while the buffer lives and is still shared."
  (let ((buffer (current-buffer)))
    (efrit-sync-share--cancel-timer var)
    (set var (run-with-timer seconds nil
                             (lambda ()
                               (when (buffer-live-p buffer)
                                 (with-current-buffer buffer
                                   (set var nil)
                                   (when efrit-sync-share--name (funcall fn)))))))))

(defun efrit-sync-share--cancel-timer (var)
  "Cancel the timer in VAR, a buffer-local symbol, and clear it."
  (when (timerp (symbol-value var)) (cancel-timer (symbol-value var)))
  (set var nil))

(defun efrit-sync-share--debug (direction site ops)
  "Log OPS going DIRECTION (a string) for SITE when `efrit-sync-share-debug-ops'."
  (when efrit-sync-share-debug-ops
    (efrit-log 'debug "efrit-sync: %s %s site %s: %s" efrit-sync-share--name direction site
               (mapconcat (lambda (op)
                            (format "%s%s" (cdr (assoc "op" op))
                                    (let ((text (cdr (assoc "text" op))) (ids (cdr (assoc "ids" op))))
                                      (cond (text (format " %S" text))
                                            (ids (format " ×%d" (length ids)))
                                            (t "")))))
                          ops ", "))))

(defun efrit-sync-share--sanitize-name (name)
  "NAME with anything but letters, digits and . _ / + @ - space replaced by _."
  (replace-regexp-in-string "[^[:alnum:]._/+@ -]" "_" name))

(defvar efrit-sync-share--replicas (make-hash-table :test 'equal)
  "(LINK-ID . BUFFER-NAME) → replica buffer; two links may share a buffer name.")

;;;; Host side: shares

(cl-defstruct (efrit-sync-share (:constructor efrit-sync-share--make))
  "One buffer the host shares."
  name buffer
  (sites (make-hash-table :test 'eq))   ; peer object → site number
  (next-site 1)
  (former-sites nil)                     ; (DEVICE-ID . SITE) of peers that dropped: the same device gets its site back
  (epoch 1)                              ; how many times the host identified the text; a new one means new ids
  owner                                  ; nil (the host's own) or the peer that shares it to us
  owner-device                           ; the owner's device id: its reconnected link takes the share back
  owner-timer)                           ; the grace timer after the owner's link dropped

(defvar efrit-sync-share--shares (make-hash-table :test 'equal)
  "Name → `efrit-sync-share' of what this host shares.")

(defun efrit-sync-share-names ()
  (let (out) (maphash (lambda (k _v) (push k out)) efrit-sync-share--shares) (sort out #'string<)))

(defun efrit-sync-share--share-of-buffer (buffer)
  (let (hit) (maphash (lambda (_k s) (when (eq (efrit-sync-share-buffer s) buffer) (setq hit s))) efrit-sync-share--shares) hit))

(defun efrit-sync-share-refuse (buffer)
  "Why BUFFER cannot be shared, as a string, or nil when it can.
A buffer with a live process (a shell, a REPL, a terminal) is refused:
sharing it would hand the peer a process on this machine.  So are
efrit's own agent buffers and minibuffers."
  (with-current-buffer buffer
    (cond
     ((get-buffer-process buffer) "it has a live process")
     ((derived-mode-p 'comint-mode 'term-mode 'eshell-mode 'vterm-mode) "it is a shell or terminal buffer")
     ((derived-mode-p 'efrit-agent-mode) "agent buffers are shared as sessions, not as text")
     ((minibufferp buffer) "it is a minibuffer")
     ((efrit-crdt-attached-p buffer) "it is already a shared replica")
     (t nil))))

;;;###autoload
(defun efrit-share-buffer (&optional buffer)
  "Share BUFFER (default current) with paired devices that have `buffer:read'.
Starts `efrit-sync-host-mode' when it is off.  Peers see the buffer
under its name; edits flow both ways for devices with `buffer:write'.
`efrit-unshare-buffer' ends it."
  (interactive)
  (let* ((buffer (or buffer (current-buffer)))
         (why (efrit-sync-share-refuse buffer)))
    (when why (user-error "efrit-sync: cannot share %s: %s" (buffer-name buffer) why))
    (unless efrit-sync-host-mode (efrit-sync-host-mode 1))
    (let* ((name (efrit-sync-share--sanitize-name (buffer-name buffer)))
           (share (efrit-sync-share--make :name name :buffer buffer)))
      (when (gethash name efrit-sync-share--shares)
        (user-error "efrit-sync: a buffer named %s is already shared" name))
      (puthash name share efrit-sync-share--shares)
      (with-current-buffer buffer
        (setq efrit-sync-share--name name
              efrit-sync-share--role 'host
              efrit-sync-share--site 0
              efrit-sync-share--cursors nil)
        (efrit-crdt-attach 0)
        (setq efrit-crdt-op-function #'efrit-sync-share--host-local-op)
        (efrit-sync-share--install-cursor-hooks)
        (efrit-sync-share-mode 1)
        (add-hook 'kill-buffer-hook #'efrit-sync-share--buffer-killed nil t))
      (efrit-publish 'share-started `((:name . ,name)))
      (message "efrit-sync: sharing %s (%d device%s connected)" name (length (efrit-sync-host-peers))
               (if (= 1 (length (efrit-sync-host-peers))) "" "s"))
      share)))

;;;###autoload
(defun efrit-unshare-buffer (&optional buffer)
  "Stop sharing BUFFER (default current): replicas go read-only.
On the host, for a buffer it shares.  On a peer, for a buffer it
shared to the host with `efrit-sync-share-to-host': the host ends the
relay and this buffer is an ordinary buffer again."
  (interactive)
  (let* ((buffer (or buffer (current-buffer)))
         (share (efrit-sync-share--share-of-buffer buffer)))
    (cond
     (share (efrit-sync-share--end share "unshared"))
     ;; `--owned', not site 1: the first ordinary subscriber of a host's share is site 1 too
     ((with-current-buffer buffer (and (eq efrit-sync-share--role 'peer) efrit-sync-share--owned
                                       efrit-sync-share--link efrit-sync-share--name))
      (with-current-buffer buffer (efrit-sync-share--unshare-from-peer)))
     ((with-current-buffer buffer (and (eq efrit-sync-share--role 'peer) efrit-sync-share--name))
      (user-error "efrit-sync: %s is the host's buffer; kill this replica to stop following it, or unshare on the host"
                  (buffer-local-value 'efrit-sync-share--name buffer)))
     (t (user-error "efrit-sync: %s is not shared" (buffer-name buffer))))))

(defun efrit-sync-share--unshare-from-peer ()
  "Ask the host to end the relay of this buffer (which we shared); detach locally."
  (let ((buffer (current-buffer)) (name efrit-sync-share--name) (link efrit-sync-share--link))
    (if (not (eq (efrit-sync-link-state link) 'ready))
        (efrit-sync-share--leave-replica)
      (efrit-sync-link-request
       link (efrit-sync-wire-frame "buffer.unshare" "buffer" name)
       (lambda (reply)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (if (equal (efrit-sync-wire-type reply) "ok")
                 (progn (efrit-sync-share--leave-replica)
                        (message "efrit-sync: %s no longer shared" name))
               (message "efrit-sync: %s would not end the share: %s" (efrit-sync-link-name link)
                        (or (efrit-sync-wire-get reply "scope") (efrit-sync-wire-get reply "reason")))))))))))

(defun efrit-sync-share--leave-replica ()
  "This buffer stops being a replica: ids, hooks, cursors and the registry entry go.
What is left is a plain buffer with the text as it was."
  (when efrit-sync-share--link
    (remhash (efrit-sync-share--replica-key efrit-sync-share--link efrit-sync-share--name) efrit-sync-share--replicas))
  (remove-hook 'kill-buffer-hook #'efrit-sync-share--replica-killed t)
  (efrit-sync-share--cancel-timer 'efrit-sync-share--batch-timer)
  (when efrit-sync-share-authors-mode (efrit-sync-share-authors-mode -1))
  (when (efrit-crdt-attached-p) (efrit-crdt-detach))
  (efrit-sync-share--remove-cursor-hooks)
  (efrit-sync-share--clear-cursors)
  (efrit-sync-share-mode -1)
  (setq efrit-sync-share--name nil efrit-sync-share--role nil efrit-sync-share--link nil
        efrit-sync-share--site nil efrit-sync-share--following nil efrit-sync-share--owned nil
        efrit-sync-share--outbox nil efrit-sync-share--batch-since nil efrit-sync-share--awaiting-snapshot nil
        efrit-sync-share--epoch nil efrit-sync-share--seq nil efrit-sync-share--seen nil
        mode-line-process nil)
  (force-mode-line-update))

(defun efrit-sync-share--end (share reason)
  (let ((name (efrit-sync-share-name share)))
    (when (timerp (efrit-sync-share-owner-timer share)) (cancel-timer (efrit-sync-share-owner-timer share)))
    (when (buffer-live-p (efrit-sync-share-buffer share))
      (with-current-buffer (efrit-sync-share-buffer share)
        ;; the last edits reach the peers before the end does
        (efrit-sync-share-flush)
        (efrit-sync-share--cancel-timer 'efrit-sync-share--digest-timer)
        (efrit-sync-share--cancel-timer 'efrit-sync-share--batch-timer)
        (setq efrit-sync-share--outbox nil efrit-sync-share--batch-since nil)))
    (maphash (lambda (peer _site)
               (efrit-sync-host--send peer (efrit-sync-wire-frame "buf.unshared" "buffer" name "reason" reason)))
             (efrit-sync-share-sites share))
    (remhash name efrit-sync-share--shares)
    (let ((buffer (efrit-sync-share-buffer share)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when efrit-sync-share-authors-mode (efrit-sync-share-authors-mode -1))
          (efrit-sync-share--clear-cursors)
          (efrit-crdt-detach)
          (efrit-sync-share--remove-cursor-hooks)
          (efrit-sync-share-mode -1)
          (remove-hook 'kill-buffer-hook #'efrit-sync-share--buffer-killed t)
          (when (eq efrit-sync-share--role 'relay)
            ;; a relayed buffer is ours only while the peer shares it
            (setq buffer-read-only t))
          (setq efrit-sync-share--name nil efrit-sync-share--role nil))))
    (efrit-publish 'share-ended `((:name . ,name) (:reason . ,reason)))
    (message "efrit-sync: %s no longer shared (%s)" name reason)))

(defun efrit-sync-share--buffer-killed ()
  (when-let* ((share (and efrit-sync-share--name (gethash efrit-sync-share--name efrit-sync-share--shares))))
    (when (eq (efrit-sync-share-buffer share) (current-buffer))
      (efrit-sync-share--end share "buffer killed"))))

(defconst efrit-sync-share--capability-fields
  '(("epoch" epoch) ("seq" seq seen))
  "Per capability, the frame fields that go only to a peer that announced it.")

(defun efrit-sync-share--send (peer frame)
  "Send FRAME to PEER without the fields of capabilities PEER did not announce.
Every shared-buffer frame from the host leaves through here, so a
peer from before epochs and sequence numbers sees the frames it
knows."
  (dolist (entry efrit-sync-share--capability-fields)
    (unless (efrit-sync-peer-capable-p peer (car entry))
      (setq frame (cl-remove-if (lambda (cell) (memq (car cell) (cdr entry))) frame))))
  (efrit-sync-host--send peer frame))

(defun efrit-sync-share--fan-out (share frame &optional except)
  "Send FRAME to every peer subscribed to SHARE but EXCEPT."
  (maphash (lambda (peer _site)
             (unless (eq peer except)
               (efrit-sync-share--send peer frame)))
           (efrit-sync-share-sites share)))

(defun efrit-sync-share--host-local-op (op)
  "The host typed in a shared buffer: queue the op for the peers; schedule a digest."
  (when-let* ((share (gethash efrit-sync-share--name efrit-sync-share--shares)))
    (if (equal (cdr (assoc "op" op)) "desync")
        ;; the host's own replica is the truth: re-id and resend everything
        (efrit-sync-share--resync-all share (cdr (assoc "why" op)))
      (efrit-sync-share--queue-op op)
      (efrit-sync-share--schedule-digest share))))

;;;; Batching outgoing edits (both sides)
;;
;; Typing produces one op per character; sending each as its own frame
;; was one JSON encode, one syscall and one filter run per keystroke on
;; every device.  Ops now wait in the buffer's outbox and go out as one
;; `buf.op'/`buffer.op' frame with an `ops' array once typing pauses
;; for `efrit-sync-share-batch-idle-seconds', or after
;; `efrit-sync-share-batch-max-seconds' of continuous typing, whichever
;; comes first (after ethermacs, 0.33.0).  Order within the frame is
;; the order of the edits, so the receiver applies them in sequence.
;; A single-op frame still carries the old flat fields for a peer
;; from before 0.33.

(defun efrit-sync-share--queue-op (op)
  "Put OP in this buffer's outbox and arrange the send."
  (push op efrit-sync-share--outbox)
  (unless efrit-sync-share--batch-since (setq efrit-sync-share--batch-since (float-time)))
  (when (and (eq efrit-sync-share--role 'peer)
             (> (length efrit-sync-share--outbox) efrit-sync-share-outbox-max))
    ;; too much kept: the host's copy wins once we can talk to it again
    (setq efrit-sync-share--outbox nil efrit-sync-share--batch-since nil)
    (efrit-sync-share--ask-resync "too many edits kept while disconnected")
    (message "efrit-sync: %s: too many edits while disconnected; the host's copy will replace this one"
             efrit-sync-share--name))
  (efrit-sync-share--arm-batch))

(defun efrit-sync-share--arm-batch ()
  "Start or restart the batch timer: idle pause, bounded by the hard limit.
While the edits cannot go out (link down, snapshot awaited) no timer
is set: the snapshot or the link's `ready' sends them."
  (when (and efrit-sync-share--outbox (efrit-sync-share--can-send-p))
    (let* ((waited (- (float-time) (or efrit-sync-share--batch-since (float-time))))
           (left (max 0 (- efrit-sync-share-batch-max-seconds waited))))
      (efrit-sync-share--timer 'efrit-sync-share--batch-timer
                               (min efrit-sync-share-batch-idle-seconds left)
                               #'efrit-sync-share-flush))))

(defun efrit-sync-share--can-send-p ()
  "Whether this buffer's edits can go to the other side right now."
  (pcase efrit-sync-share--role
    ((or 'host 'relay) (and efrit-sync-share--name (gethash efrit-sync-share--name efrit-sync-share--shares) t))
    ('peer (and efrit-sync-share--link
                (eq (efrit-sync-link-state efrit-sync-share--link) 'ready)
                (not efrit-sync-share--awaiting-snapshot)))))

(defun efrit-sync-share-flush ()
  "Send this buffer's queued edits now, as one frame.
Nothing happens while the link is down or a snapshot is awaited: the
edits stay queued and go out when it is back.  A send that finds the
socket already dead (its sentinel not yet run) keeps the edits too."
  (interactive)
  (efrit-sync-share--cancel-timer 'efrit-sync-share--batch-timer)
  (when (and efrit-sync-share--outbox (efrit-sync-share--can-send-p))
    (let ((ops (reverse efrit-sync-share--outbox))
          (seq (1+ (or efrit-sync-share--seq 0))))
      (pcase efrit-sync-share--role
        ((or 'host 'relay)
         (let ((share (gethash efrit-sync-share--name efrit-sync-share--shares)))
           (setq efrit-sync-share--outbox nil efrit-sync-share--batch-since nil
                 efrit-sync-share--seq seq)
           (efrit-sync-share--debug "→ peers" 0 ops)
           (efrit-sync-share--fan-out share (efrit-sync-share--ops-frame "buf.op" (efrit-sync-share-name share) 0 ops
                                                                         "epoch" (efrit-sync-share-epoch share)
                                                                         "seq" seq))))
        ('peer
         (efrit-sync-share--debug (format "→ %s" (efrit-sync-link-name efrit-sync-share--link)) efrit-sync-share--site ops)
         ;; the host's command is "buffer.op"; it fans the ops out as
         ;; "buf.op".  The number is taken only once the frame is on its
         ;; way: a send that found the socket dead keeps the ops and the
         ;; number for the next try.
         (when (efrit-sync-peer--send efrit-sync-share--link
                                      (apply #'efrit-sync-share--ops-frame "buffer.op" efrit-sync-share--name nil ops
                                             (append (when (and efrit-sync-share--epoch
                                                                (efrit-sync-link-capable-p efrit-sync-share--link "epoch"))
                                                       (list "epoch" efrit-sync-share--epoch))
                                                     (when (efrit-sync-link-capable-p efrit-sync-share--link "seq")
                                                       (list "seq" seq)))))
           (setq efrit-sync-share--outbox nil efrit-sync-share--batch-since nil
                 efrit-sync-share--seq seq)))))))

(defun efrit-sync-share--ops-frame (type name site ops &rest fields)
  "A frame of TYPE for buffer NAME carrying OPS (from SITE, when non-nil), plus FIELDS.
FIELDS is a plist of string keys (\"epoch\", \"seq\").  One op also
goes in the flat fields a pre-0.33 receiver reads."
  (let ((frame (apply #'efrit-sync-wire-frame type "buffer" name
                      "ops" (vconcat (mapcar #'efrit-sync-share--op-json ops)) fields)))
    (when site (setq frame (append frame (list (cons 'site site)))))
    (when (and ops (null (cdr ops)))
      (setq frame (append frame (efrit-sync-share--op-json (car ops)))))
    frame))

(defun efrit-sync-share--op-json (op)
  "OP as an alist with symbol keys for the wire; absent fields are :null."
  (list (cons 'op (cdr (assoc "op" op)))
        (cons 'id (or (cdr (assoc "id" op)) :null))
        (cons 'ids (or (cdr (assoc "ids" op)) :null))
        (cons 'text (or (cdr (assoc "text" op)) :null))
        (cons 'hint (or (cdr (assoc "hint" op)) :null))))

(defun efrit-sync-share--ops-of-frame (frame)
  "The `efrit-crdt' ops inside a buf.op or buffer.op FRAME, in order.
An `ops' array when there is one; else the flat fields of one op."
  (let ((ops (efrit-sync-wire-get frame "ops")))
    (if (and ops (not (eq ops :null)))
        (mapcar #'efrit-sync-share--op-of-json (append ops nil))
      (list (efrit-sync-share--op-of-json frame)))))

(defun efrit-sync-share--op-of-json (object)
  "One op from OBJECT, a parsed JSON object (symbol keys); :null fields become nil."
  (cl-flet ((get (key) (let ((v (alist-get key object))) (if (eq v :null) nil v))))
    (list (cons "op" (get 'op)) (cons "id" (get 'id)) (cons "ids" (get 'ids))
          (cons "text" (get 'text)) (cons "hint" (get 'hint)))))

(defun efrit-sync-share--apply-ops (ops)
  "Apply OPS in order to this replica; signals on the first that does not apply.
Earlier ops of the batch stay applied: they were consistent on their own."
  (dolist (op ops) (efrit-crdt-apply op)))

(defun efrit-sync-share--snapshot-frame (share &optional site)
  (with-current-buffer (efrit-sync-share-buffer share)
    (efrit-sync-wire-frame "buf.snapshot"
                           "buffer" (efrit-sync-share-name share)
                           "site" (or site 0)
                           "mode" (symbol-name major-mode)
                           "file" (if buffer-file-name (file-name-nondirectory buffer-file-name) "")
                           "runs" (efrit-crdt-dump)
                           "digest" (efrit-crdt-digest)
                           "sites" (efrit-sync-share--site-labels share)
                           "epoch" (efrit-sync-share-epoch share)
                           "seen" (efrit-sync-share--seen-pairs))))

(defun efrit-sync-share--seen-pairs ()
  "This buffer's `seen' for the wire: [site seq] pairs, its own last sent number included."
  (vconcat (mapcar (lambda (c) (vector (car c) (cdr c)))
                   (cons (cons efrit-sync-share--site (or efrit-sync-share--seq 0))
                         efrit-sync-share--seen))))

(defun efrit-sync-share--seen-of-wire (pairs)
  "The `seen' PAIRS from a frame as an alist site → seq.
Nil when PAIRS is not an array; a pair of the wrong shape is left out."
  (let ((out nil))
    (when (vectorp pairs)
      (dotimes (i (length pairs))
        (let ((pair (aref pairs i)))
          (when (and (vectorp pair) (= 2 (length pair))
                     (fixnump (aref pair 0)) (fixnump (aref pair 1)))
            (push (cons (aref pair 0) (aref pair 1)) out)))))
    (nreverse out)))

(defun efrit-sync-share--site-labels (share)
  "Site → label of everyone on SHARE, the host as 0."
  (let ((out (list (cons 0 (efrit-sync-host-id)))))
    (maphash (lambda (peer site) (push (cons site (efrit-sync-host--peer-name peer)) out))
             (efrit-sync-share-sites share))
    (vconcat (mapcar (lambda (c) (vector (car c) (cdr c))) (nreverse out)))))

(defun efrit-sync-share--resync-all (share why)
  "The host's replica changed under the hooks: fresh ids, a snapshot to everyone.
Fresh ids are a new epoch: an op a peer made against the old ones is
dropped when it arrives, instead of landing where the new ids sort
it.  A peer with the `expect' capability is told the replica is stale
and asks for its snapshot; the others get one unasked."
  (efrit-log 'warn "efrit-sync: shared %s diverged on the host (%s); re-syncing" (efrit-sync-share-name share) why)
  (cl-incf (efrit-sync-share-epoch share))
  (with-current-buffer (efrit-sync-share-buffer share)
    (efrit-crdt-detach)
    (efrit-crdt-attach 0)
    (setq efrit-crdt-op-function #'efrit-sync-share--host-local-op))
  (maphash (lambda (peer site)
             (efrit-sync-share--resnapshot peer share site why))
           (efrit-sync-share-sites share)))

(defun efrit-sync-share--resnapshot (peer share site why &optional rejected)
  "Get PEER's replica of SHARE (PEER is SITE) a fresh snapshot, because of WHY.
REJECTED non-nil means PEER's own op frame was refused, and it is told
so with `buf.reject' first.  A peer with the `expect' capability asks
for the snapshot itself (`buffer.resync', on the reject or on
`buf.stale'); a peer without it gets the snapshot right here."
  (let ((name (efrit-sync-share-name share))
        (expects (efrit-sync-peer-capable-p peer "expect")))
    (when rejected
      (efrit-sync-share--send peer (efrit-sync-wire-frame "buf.reject" "buffer" name "reason" why)))
    (cond
     ((and expects (not rejected))
      (efrit-sync-share--send peer (efrit-sync-wire-frame "buf.stale" "buffer" name "reason" why)))
     ((not expects)
      (efrit-sync-share--send peer (efrit-sync-share--snapshot-frame share site))))))

(defun efrit-sync-share--schedule-digest (share)
  "Send SHARE's digest once typing pauses; every change restarts the clock."
  (when (buffer-live-p (efrit-sync-share-buffer share))
    (with-current-buffer (efrit-sync-share-buffer share)
      (efrit-sync-share--timer 'efrit-sync-share--digest-timer efrit-sync-share-digest-seconds
                               (lambda () (efrit-sync-share--send-digest share))))))

(defun efrit-sync-share--send-digest (share)
  (when (and (gethash (efrit-sync-share-name share) efrit-sync-share--shares)
             (buffer-live-p (efrit-sync-share-buffer share)))
    ;; the host's own edits go first: a digest of text the peers have not got yet would only make them re-sync
    (with-current-buffer (efrit-sync-share-buffer share)
      (efrit-sync-share-flush)
      (efrit-sync-share--fan-out share (efrit-sync-wire-frame "buf.digest" "buffer" (efrit-sync-share-name share)
                                                              "digest" (efrit-crdt-digest)
                                                              "seen" (efrit-sync-share--seen-pairs))))))

;;;; Host commands

(defun efrit-sync-share--cmd-list (peer frame)
  (efrit-sync-host--send
   peer (efrit-sync-host--reply frame "ok" "buffers"
                                (vconcat (mapcar (lambda (name)
                                                   (let ((share (gethash name efrit-sync-share--shares)))
                                                     (with-current-buffer (efrit-sync-share-buffer share)
                                                       (list (cons 'name name)
                                                             (cons 'mode (symbol-name major-mode))
                                                             (cons 'size (buffer-size))
                                                             (cons 'devices (hash-table-count (efrit-sync-share-sites share)))
                                                             (cons 'owner (if (efrit-sync-share-owner share)
                                                                              (efrit-sync-host--peer-name (efrit-sync-share-owner share))
                                                                            ""))))))
                                                 (efrit-sync-share-names))))))

(defun efrit-sync-share--cmd-subscribe (peer frame)
  (let* ((name (efrit-sync-wire-get frame "buffer"))
         (share (and (stringp name) (gethash name efrit-sync-share--shares))))
    (if (null share)
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "no-such-buffer"))
      (let ((site (or (gethash peer (efrit-sync-share-sites share))
                      (efrit-sync-share--reclaim-site share peer)
                      (let* ((device (alist-get 'id (efrit-sync-peer-record peer)))
                             (former (and device (assoc device (efrit-sync-share-former-sites share))))
                             (s (if former (cdr former)
                                  (prog1 (efrit-sync-share-next-site share)
                                    (cl-incf (efrit-sync-share-next-site share))))))
                        (when former
                          (setf (efrit-sync-share-former-sites share)
                                (delq former (efrit-sync-share-former-sites share))))
                        (puthash peer s (efrit-sync-share-sites share))
                        s))))
        ;; the host's own edits reach the peer before the snapshot that holds them
        (with-current-buffer (efrit-sync-share-buffer share) (efrit-sync-share-flush))
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok" "site" site))
        (efrit-sync-share--send peer (efrit-sync-share--snapshot-frame share site))
        ;; the others learn the new site's label
        (efrit-sync-share--fan-out share (efrit-sync-wire-frame "buf.sites" "buffer" name
                                                                "sites" (efrit-sync-share--site-labels share))
                                   peer)
        (efrit-log 'info "efrit-sync: %s opened shared %s as site %d" (efrit-sync-host--peer-name peer) name site)))))

(defun efrit-sync-share--cmd-unsubscribe (peer frame)
  (let* ((name (efrit-sync-wire-get frame "buffer"))
         (share (and (stringp name) (gethash name efrit-sync-share--shares))))
    (when share
      (efrit-sync-share--peer-leaves share peer))
    (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok"))))

(defun efrit-sync-share--peer-leaves (share peer &optional dropped)
  "PEER left SHARE; DROPPED non-nil means its link went, not that it unsubscribed.
The owner of a relayed share gets `efrit-sync-share-owner-grace-seconds'
to come back over a reconnected link before the relay ends; its site
number is kept for it meanwhile (`efrit-sync-share--reclaim-site')."
  (when-let* ((site (gethash peer (efrit-sync-share-sites share))))
    (remhash peer (efrit-sync-share-sites share))
    (when-let* ((device (and dropped (alist-get 'id (efrit-sync-peer-record peer)))))
      ;; the same device back on a new link is the same site: its ids
      ;; stay its own and the author colours stay right
      (setf (alist-get device (efrit-sync-share-former-sites share) nil nil #'equal) site))
    (with-current-buffer (efrit-sync-share-buffer share)
      (efrit-sync-share--drop-cursor site))
    (efrit-sync-share--fan-out share (efrit-sync-wire-frame "buf.cursor" "buffer" (efrit-sync-share-name share)
                                                            "site" site "point" :null))
    (when (eq peer (efrit-sync-share-owner share))
      (cond
       ((and dropped (efrit-sync-share-owner-device share))
        ;; the peer that shared it to us lost its link: wait for it
        (setf (efrit-sync-share-owner share) nil)
        (when (timerp (efrit-sync-share-owner-timer share)) (cancel-timer (efrit-sync-share-owner-timer share)))
        (setf (efrit-sync-share-owner-timer share)
              (run-with-timer efrit-sync-share-owner-grace-seconds nil
                              (lambda ()
                                (setf (efrit-sync-share-owner-timer share) nil)
                                (when (and (gethash (efrit-sync-share-name share) efrit-sync-share--shares)
                                           (null (efrit-sync-share-owner share)))
                                  (efrit-sync-share--end share "owner did not come back")))))
        (efrit-log 'info "efrit-sync: owner of %s dropped; keeping it %.0f s for a reconnect"
                   (efrit-sync-share-name share) efrit-sync-share-owner-grace-seconds))
       (t (efrit-sync-share--end share "owner left"))))))

(defun efrit-sync-share--reclaim-site (share peer)
  "PEER is the owner's device of SHARE back on a new link: site 1 again, the relay goes on.
Nil when PEER is not that device.  An older connection of the same
device still on the host (a half-open socket whose sentinel has not
run, common when the client side died) is dropped from the share
first: the device is here now, on PEER."
  (let ((device (alist-get 'id (efrit-sync-peer-record peer))))
    (when (and device (efrit-sync-share-owner-device share)
               (equal device (efrit-sync-share-owner-device share))
               (not (eq peer (efrit-sync-share-owner share))))
      (when-let* ((stale (efrit-sync-share-owner share)))
        (remhash stale (efrit-sync-share-sites share))
        (with-current-buffer (efrit-sync-share-buffer share) (efrit-sync-share--drop-cursor 1))
        (efrit-log 'info "efrit-sync: owner of %s came back on a new link; the old one is dropped"
                   (efrit-sync-share-name share)))
      (when (timerp (efrit-sync-share-owner-timer share)) (cancel-timer (efrit-sync-share-owner-timer share)))
      (setf (efrit-sync-share-owner-timer share) nil
            (efrit-sync-share-owner share) peer)
      (puthash peer 1 (efrit-sync-share-sites share))
      (efrit-log 'info "efrit-sync: owner of %s is back" (efrit-sync-share-name share))
      1)))

(defun efrit-sync-share--cmd-op (peer frame)
  "A peer's edits: apply them to the host's replica, send them on to the others.
The ops apply one by one; the ones that applied go to the other peers
even when a later one fails, so every replica holds what the host
holds.  The sender then gets a reject and a fresh snapshot.

From a peer with the `epoch' capability, a frame made under another
epoch is dropped whole: the host identified its text anew since, and
that peer's snapshot is on its way (or asked for).  From one with
`seq', a frame whose number is not the next for its site means a
frame was lost or repeated between the two: the frame is not applied
and the peer gets a snapshot.  A peer without `seq' does not number
its frames; the host numbers them for it, so the peers that follow
the count see every site numbered."
  (let* ((name (efrit-sync-wire-get frame "buffer"))
         (share (and (stringp name) (gethash name efrit-sync-share--shares)))
         (site (and share (gethash peer (efrit-sync-share-sites share))))
         (epoch (efrit-sync-wire-get frame "epoch"))
         (expected (and site (with-current-buffer (efrit-sync-share-buffer share)
                               (1+ (or (alist-get site efrit-sync-share--seen) 0)))))
         (seq (if (efrit-sync-peer-capable-p peer "seq") (efrit-sync-wire-get frame "seq") expected)))
    (cond
     ((null share) (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "no-such-buffer")))
     ((null site) (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "not-subscribed")))
     ((and (efrit-sync-peer-capable-p peer "epoch") (not (eql epoch (efrit-sync-share-epoch share))))
      (efrit-log 'info "efrit-sync: %s sent ops for %s from epoch %s, now %d; dropped"
                 (efrit-sync-host--peer-name peer) name epoch (efrit-sync-share-epoch share)))
     ((not (eql seq expected))
      (let ((why (format "op frame %s from site %d, expected %d" seq site expected)))
        (efrit-log 'warn "efrit-sync: %s on %s: %s" (efrit-sync-host--peer-name peer) name why)
        (efrit-sync-share--resnapshot peer share site why t)))
     (t
      (let ((ops (efrit-sync-share--ops-of-frame frame))
            (applied nil) (failure nil))
        (with-current-buffer (efrit-sync-share-buffer share)
          (efrit-sync-share--debug (format "← %s" (efrit-sync-host--peer-name peer)) site ops)
          (setf (alist-get site efrit-sync-share--seen) seq)
          ;; the host's own edits go first: the peers apply in the host's order
          (efrit-sync-share-flush)
          (condition-case err
              (dolist (op ops)
                ;; an insert carries its author's site in the id: one
                ;; forged with another peer's site and next offset is
                ;; the id that peer generates for its next keystroke
                (when (and (equal (cdr (assoc "op" op)) "insert")
                           (not (eql (efrit-crdt-id-site (efrit-crdt--vector (cdr (assoc "id" op)))) site)))
                  (signal 'efrit-crdt-desync (list "insert with another site's id" (cdr (assoc "id" op)))))
                (efrit-crdt-apply op)
                (push op applied))
            (error (setq failure (error-message-string err))))
          (setq applied (nreverse applied))
          (when applied (efrit-sync-share--note-authors site applied)))
        (when applied
          (efrit-sync-share--fan-out share (efrit-sync-share--ops-frame "buf.op" name site applied
                                                                        "epoch" (efrit-sync-share-epoch share)
                                                                        "seq" seq)
                                     peer))
        (when failure
          (efrit-log 'warn "efrit-sync: op %d of %d from %s on %s failed: %s" (1+ (length applied)) (length ops)
                     (efrit-sync-host--peer-name peer) name failure)
          ;; the sender's replica is off: a fresh snapshot for it
          (efrit-sync-share--resnapshot peer share site failure t))
        (efrit-sync-share--schedule-digest share))))))

(defun efrit-sync-share--cmd-cursor (peer frame)
  (let* ((name (efrit-sync-wire-get frame "buffer"))
         (share (and (stringp name) (gethash name efrit-sync-share--shares)))
         (site (and share (gethash peer (efrit-sync-share-sites share)))))
    (when site
      (with-current-buffer (efrit-sync-share-buffer share)
        (efrit-sync-share--show-cursor site (efrit-sync-host--peer-name peer)
                                       (efrit-sync-wire-get frame "point") (efrit-sync-wire-get frame "mark")))
      (efrit-sync-share--fan-out share (efrit-sync-wire-frame "buf.cursor" "buffer" name "site" site
                                                              "point" (efrit-sync-wire-get frame "point")
                                                              "mark" (efrit-sync-wire-get frame "mark"))
                                 peer))))

(defun efrit-sync-share--cmd-resync (peer frame)
  "A peer's replica diverged: a fresh snapshot."
  (let* ((name (efrit-sync-wire-get frame "buffer"))
         (share (and (stringp name) (gethash name efrit-sync-share--shares)))
         (site (and share (gethash peer (efrit-sync-share-sites share)))))
    (if (null site)
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "not-subscribed"))
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok"))
      (efrit-sync-share--send peer (efrit-sync-share--snapshot-frame share site)))))

(defun efrit-sync-share--cmd-share (peer frame)
  "A peer shares one of its buffers through us: a relayed share.
The host keeps the authoritative replica in a buffer named after the
peer; the peer itself subscribes to it like anyone (site 1 by
construction).  Needs `buffer:write' (the peer edits it) on top of
the command's own scope."
  (let* ((raw (efrit-sync-wire-get frame "name"))
         (mode (efrit-sync-wire-get frame "mode"))
         (runs (efrit-sync-wire-get frame "runs")))
    (cond
     ((not (and (stringp raw) (not (string-empty-p raw)) (vectorp runs)))
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "bad-share")))
     ((not (efrit-sync-auth-allowed-p (efrit-sync-peer-record peer) "buffer:write"))
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "scope" "buffer:write")))
     (t
      (let* ((name (efrit-sync-share--sanitize-name (format "%s@%s" raw (efrit-sync-host--peer-name peer))))
             (buffer (generate-new-buffer (format "*shared %s*" name)))
             (bad-runs nil))
        ;; the runs are loaded before anything else changes: a bad run
        ;; must leave the existing share and the peer as they were
        (with-current-buffer buffer
          (efrit-sync-share--set-mode mode)
          (efrit-crdt-attach-empty 0)
          (condition-case err
              (efrit-crdt-load runs)
            (error (setq bad-runs (error-message-string err)))))
        (cond
         (bad-runs
          (kill-buffer buffer)
          (efrit-log 'warn "efrit-sync: %s sent a share with bad runs: %s" (efrit-sync-host--peer-name peer) bad-runs)
          (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "bad-share")))
         (t
          (when (gethash name efrit-sync-share--shares)
            (efrit-sync-share--end (gethash name efrit-sync-share--shares) "shared again"))
          (with-current-buffer buffer
            (setq efrit-sync-share--name name
                  efrit-sync-share--role 'relay
                  efrit-sync-share--site 0)
            (setq efrit-crdt-op-function #'efrit-sync-share--host-local-op)
            (efrit-sync-share--install-cursor-hooks)
            (efrit-sync-share-mode 1)
            (add-hook 'kill-buffer-hook #'efrit-sync-share--buffer-killed nil t))
          (let ((share (efrit-sync-share--make :name name :buffer buffer :owner peer
                                               :owner-device (alist-get 'id (efrit-sync-peer-record peer)))))
            (puthash name share efrit-sync-share--shares)
            ;; the owner is site 1, subscribed at once
            (puthash peer 1 (efrit-sync-share-sites share))
            (setf (efrit-sync-share-next-site share) 2)
            (efrit-sync-share--send peer (efrit-sync-host--reply frame "ok" "buffer" name "site" 1
                                                                 "epoch" (efrit-sync-share-epoch share)))
            (efrit-publish 'share-started `((:name . ,name) (:owner . ,(efrit-sync-host--peer-name peer))))
            (message "efrit-sync: %s shares %s (buffer %s)" (efrit-sync-host--peer-name peer) raw (buffer-name buffer))))))))))

(defun efrit-sync-share--cmd-unshare (peer frame)
  (let* ((name (efrit-sync-wire-get frame "buffer"))
         (share (and (stringp name) (gethash name efrit-sync-share--shares))))
    (cond
     ((null share) (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "no-such-buffer")))
     ((not (eq (efrit-sync-share-owner share) peer))
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "not-the-owner")))
     (t
      (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok"))
      (efrit-sync-share--end share "unshared by its owner")))))

(defun efrit-sync-share--peer-dropped (peer)
  (maphash (lambda (_name share) (efrit-sync-share--peer-leaves share peer t))
           (copy-hash-table efrit-sync-share--shares)))

(efrit-sync-host-define-command "buffer.list" "buffer:read" #'efrit-sync-share--cmd-list)
(efrit-sync-host-define-command "buffer.subscribe" "buffer:read" #'efrit-sync-share--cmd-subscribe)
(efrit-sync-host-define-command "buffer.unsubscribe" "buffer:read" #'efrit-sync-share--cmd-unsubscribe)
(efrit-sync-host-define-command "buffer.resync" "buffer:read" #'efrit-sync-share--cmd-resync)
(efrit-sync-host-define-command "buffer.cursor" "buffer:read" #'efrit-sync-share--cmd-cursor)
(efrit-sync-host-define-command "buffer.op" "buffer:write" #'efrit-sync-share--cmd-op)
(efrit-sync-host-define-command "buffer.share" "buffer:read" #'efrit-sync-share--cmd-share)
(efrit-sync-host-define-command "buffer.unshare" "buffer:read" #'efrit-sync-share--cmd-unshare)
(add-hook 'efrit-sync-host-peer-dropped-functions #'efrit-sync-share--peer-dropped)

;;;; Cursors (both sides)

(defun efrit-sync-share--install-cursor-hooks ()
  (add-hook 'post-command-hook #'efrit-sync-share--maybe-send-cursor nil t))

(defun efrit-sync-share--remove-cursor-hooks ()
  (remove-hook 'post-command-hook #'efrit-sync-share--maybe-send-cursor t)
  (efrit-sync-share--cancel-timer 'efrit-sync-share--cursor-timer))

(defun efrit-sync-share--maybe-send-cursor ()
  ;; one timer at a time: a throttle, not a debounce, so a moving
  ;; point is seen every `efrit-sync-share-cursor-seconds'
  (when (and efrit-sync-share--name (not efrit-sync-share--cursor-timer))
    (efrit-sync-share--timer 'efrit-sync-share--cursor-timer efrit-sync-share-cursor-seconds
                             #'efrit-sync-share--send-cursor)))
;; a major-mode change in a shared buffer keeps the share: so does its hook
(put 'efrit-sync-share--maybe-send-cursor 'permanent-local-hook t)

(defun efrit-sync-share--send-cursor ()
  (let* ((pt (point))
         (mk (and (use-region-p) (mark)))
         (now (cons pt mk)))
    (unless (equal now efrit-sync-share--last-cursor)
      (setq efrit-sync-share--last-cursor now)
      ;; edits first: a cursor id the other side has not got yet is "end" there
      (efrit-sync-share-flush)
      (let ((point-id (efrit-sync-share--id-or-end pt))
            (mark-id (and mk (efrit-sync-share--id-or-end mk))))
        (pcase efrit-sync-share--role
          ((or 'host 'relay)
           (when-let* ((share (gethash efrit-sync-share--name efrit-sync-share--shares)))
             (efrit-sync-share--fan-out share (efrit-sync-wire-frame "buf.cursor" "buffer" efrit-sync-share--name
                                                                     "site" 0 "point" point-id
                                                                     "mark" (or mark-id :null)))))
          ('peer
           (when (efrit-sync-share--can-send-p)
             (efrit-sync-peer--send efrit-sync-share--link
                                    (efrit-sync-wire-frame "buffer.cursor" "buffer" efrit-sync-share--name
                                                           "point" point-id "mark" (or mark-id :null))))))))))

(defun efrit-sync-share--id-or-end (pos)
  "POS as an id on the wire: the character's id, or \"end\" past the last one."
  (or (efrit-crdt-id-at pos) "end"))

(defun efrit-sync-share--pos-of-wire-id (id)
  (cond ((or (null id) (eq id :null)) nil)
        ((equal id "end") (point-max))
        ((or (vectorp id) (listp id)) (car (efrit-crdt-position-of (vconcat id))))
        (t nil)))

(defun efrit-sync-share--show-cursor (site label point-id mark-id)
  "Draw SITE's point and region (ids from the wire) as overlays labelled LABEL.
SITE must be a fixnum: the cursor table is keyed with `eq', and a
float or a string from the wire would add a cell and two overlays
per frame."
  (let ((pos (and (fixnump site) (efrit-sync-share--pos-of-wire-id point-id)))
        (mark (efrit-sync-share--pos-of-wire-id mark-id)))
    (cond
     ((not (fixnump site)) nil)
     ((null pos)
      (efrit-sync-share--drop-cursor site))
     (t
      (let* ((entry (or (alist-get site efrit-sync-share--cursors)
                        (let ((e (list label (make-overlay 1 1) (make-overlay 1 1))))
                          (overlay-put (nth 1 e) 'face 'efrit-sync-share-cursor)
                          (overlay-put (nth 1 e) 'priority 100)
                          (overlay-put (nth 2 e) 'face 'efrit-sync-share-region)
                          (setf (alist-get site efrit-sync-share--cursors) e)
                          e)))
             (ov (nth 1 entry)) (rov (nth 2 entry)))
        (setcar entry label)
        (overlay-put ov 'help-echo label)
        (if (< pos (point-max))
            (progn (move-overlay ov pos (1+ pos)) (overlay-put ov 'after-string nil))
          ;; nothing to paint at the very end: a one-space tail
          (move-overlay ov pos pos)
          (overlay-put ov 'after-string (propertize " " 'face 'efrit-sync-share-cursor 'help-echo label)))
        (if mark
            (move-overlay rov (min pos mark) (max pos mark))
          (move-overlay rov 1 1))
        (when (eql site efrit-sync-share--following)
          (efrit-sync-share--follow-to pos)))))))

(defun efrit-sync-share--drop-cursor (site)
  (when-let* ((entry (alist-get site efrit-sync-share--cursors)))
    (delete-overlay (nth 1 entry)) (delete-overlay (nth 2 entry))
    (setf (alist-get site efrit-sync-share--cursors nil 'remove) nil))
  (when (eql site efrit-sync-share--following)
    (efrit-sync-share-follow nil)
    (message "efrit-sync: the device you followed left %s" efrit-sync-share--name)))

(defun efrit-sync-share--clear-cursors ()
  (dolist (e efrit-sync-share--cursors)
    (delete-overlay (nth 1 (cdr e))) (delete-overlay (nth 2 (cdr e))))
  (setq efrit-sync-share--cursors nil))

(defun efrit-sync-share-cursors ()
  "The other devices' cursors in this replica: a list of (LABEL . POSITION)."
  (mapcar (lambda (e) (cons (nth 0 (cdr e)) (overlay-start (nth 1 (cdr e))))) efrit-sync-share--cursors))

;;;; Following another device

(defun efrit-sync-share--follow-to (pos)
  "Bring POS into view in every window showing this buffer, without moving point.
The window start is set outright (POS in the middle), so the change
holds before the next redisplay."
  (dolist (win (get-buffer-window-list (current-buffer) nil t))
    (unless (pos-visible-in-window-p pos win)
      (let ((start (save-excursion
                     (goto-char pos)
                     (forward-line (- (/ (window-body-height win) 2)))
                     (point))))
        (set-window-start win start)))))

(defun efrit-sync-share-follow (site)
  "Follow SITE's point in this shared buffer: the window scrolls as it moves.
Interactively, pick a device by label; with a prefix argument, or
when already following, stop.  The mode line shows `→ LABEL'."
  (interactive
   (list (cond
          ((or current-prefix-arg efrit-sync-share--following) nil)
          ((null efrit-sync-share--cursors) (user-error "efrit-sync: no other device is in this buffer yet"))
          ((null (cdr efrit-sync-share--cursors)) (car (car efrit-sync-share--cursors)))
          (t (let* ((choices (mapcar (lambda (e) (cons (nth 0 (cdr e)) (car e))) efrit-sync-share--cursors))
                    (label (completing-read "Follow: " (mapcar #'car choices) nil t)))
               (cdr (assoc label choices)))))))
  (unless efrit-sync-share--name (user-error "efrit-sync: not a shared buffer"))
  (setq efrit-sync-share--following site)
  (let ((entry (and site (alist-get site efrit-sync-share--cursors))))
    (efrit-sync-share--mode-line)
    (if entry
        (progn (efrit-sync-share--follow-to (overlay-start (nth 1 entry)))
               (message "efrit-sync: following %s (C-c C-f again stops)" (nth 0 entry)))
      (message "efrit-sync: not following anyone"))))

;;;; Who wrote what: author colours by CRDT site
;;
;; Every character's id carries the site that typed it
;; (`efrit-crdt-id-site'), so attribution costs no wire traffic and no
;; extra state: a pass over the id runs paints each run in its site's
;; colour.  Off by default; `efrit-sync-share-authors-mode' toggles it
;; per buffer.  The colour comes from `efrit-pill-hue-color' keyed by
;; the device label, so one device looks the same in every buffer and
;; in the cursor overlays (after ethermacs, 0.33.0).  Text typed by
;; this device is left alone: the point is to see the others.

(defvar-local efrit-sync-share--authors nil
  "The author overlays of this buffer, while `efrit-sync-share-authors-mode' is on.")
(defvar-local efrit-sync-share--authors-timer nil)

(defcustom efrit-sync-share-authors-refresh-seconds 0.5
  "Pause after a remote edit before the author colours are redrawn."
  :type 'number
  :group 'efrit-sync-share)

(defface efrit-sync-share-author
  '((t :inherit default))
  "Base face of text another device typed; the background is set per site."
  :group 'efrit-sync-share)

(defun efrit-sync-share--author-background (site)
  "The background for SITE's text: pale, keyed by the device label."
  (require 'efrit-pill)
  (efrit-pill-hue-color (efrit-sync-share--site-label site) t))

(declare-function efrit-pill-hue-color "efrit-pill" (key &optional light))

(defun efrit-sync-share--authors-clear ()
  (mapc #'delete-overlay efrit-sync-share--authors)
  (setq efrit-sync-share--authors nil))

(defun efrit-sync-share--authors-redraw ()
  "Paint each run of ids by its site, skipping this device's own text."
  (efrit-sync-share--authors-clear)
  (when (and efrit-sync-share-authors-mode (efrit-crdt-attached-p))
    (let ((pos (point-min)) (start nil) (site nil))
      (cl-flet ((finish (end)
                  (when (and start site (not (eql site efrit-sync-share--site)))
                    (let ((ov (make-overlay start end nil t nil)))
                      (overlay-put ov 'face `(:inherit efrit-sync-share-author
                                              :background ,(efrit-sync-share--author-background site)))
                      (overlay-put ov 'help-echo (format "typed by %s" (efrit-sync-share--site-label site)))
                      (overlay-put ov 'efrit-sync-share-author site)
                      (overlay-put ov 'priority -10)
                      (push ov efrit-sync-share--authors)))))
        (while (< pos (point-max))
          (let* ((id (efrit-crdt-id-at pos))
                 (this (and id (efrit-crdt-id-site id)))
                 (next (next-single-property-change pos 'efrit-crdt-id nil (point-max))))
            (unless (eql this site)
              (finish pos)
              (setq start pos site this))
            (setq pos next)))
        (finish (point-max))))))

(defun efrit-sync-share--authors-refresh-later ()
  "Redraw the author colours once edits pause, when the mode is on."
  (when efrit-sync-share-authors-mode
    (efrit-sync-share--timer 'efrit-sync-share--authors-timer efrit-sync-share-authors-refresh-seconds
                             #'efrit-sync-share--authors-redraw)))

(defun efrit-sync-share--note-authors (_site ops)
  "Remote OPS arrived: the author colours are stale."
  (when (and efrit-sync-share-authors-mode ops)
    (efrit-sync-share--authors-refresh-later)))

(define-minor-mode efrit-sync-share-authors-mode
  "Colour the text other devices typed in this shared buffer, one colour per device.
The colour is the device's pill colour (`efrit-pill-hue-color' of its
label), the same one its cursor and the who-here list use.  Your own
text stays plain."
  :lighter nil
  (cond
   ((not efrit-sync-share--name)
    (setq efrit-sync-share-authors-mode nil)
    (user-error "efrit-sync: not a shared buffer"))
   (efrit-sync-share-authors-mode
    (efrit-sync-share--authors-redraw)
    (add-hook 'after-change-functions #'efrit-sync-share--authors-after-change nil t))
   (t
    (remove-hook 'after-change-functions #'efrit-sync-share--authors-after-change t)
    (efrit-sync-share--cancel-timer 'efrit-sync-share--authors-timer)
    (efrit-sync-share--authors-clear))))
(put 'efrit-sync-share-authors-mode 'permanent-local t)

(defun efrit-sync-share--authors-after-change (_beg _end _old-len)
  ;; a local edit inside another device's run would inherit its overlay:
  ;; redraw once the typing pauses
  (efrit-sync-share--authors-refresh-later))
;; the mode change of a snapshot runs `kill-all-local-variables', which
;; drops local hook functions unless they say otherwise
(put 'efrit-sync-share--authors-after-change 'permanent-local-hook t)

(defun efrit-sync-share-author-at (&optional pos)
  "The device label that typed the character at POS (default point), or nil."
  (when-let* ((id (efrit-crdt-id-at (or pos (point)))))
    (efrit-sync-share--site-label (efrit-crdt-id-site id))))

;;;; Who is here, and is the replica right?

(defun efrit-sync-share-who-here ()
  "List the devices in this shared buffer: label, site, where their point is, what they typed.
Opens a small buffer; in a replica the host is site 0."
  (interactive)
  (unless efrit-sync-share--name (user-error "efrit-sync: not a shared buffer"))
  (let* ((cursors efrit-sync-share--cursors)
         (counts (efrit-sync-share--characters-by-site))
         (sites (cl-remove-duplicates
                 (append (list efrit-sync-share--site)
                         (mapcar #'car cursors) (mapcar #'car counts)
                         (mapcar #'car efrit-sync-share--site-labels))
                 :test #'eql))
         (lines (mapcar (lambda (site)
                          (let ((entry (alist-get site cursors))
                                (n (or (alist-get site counts) 0)))
                            (format "%-24s site %-3s %-10s %6d char%s typed%s"
                                    (efrit-sync-share--site-label site) site
                                    (cond ((eql site efrit-sync-share--site) "you")
                                          (entry (format "line %d" (line-number-at-pos (overlay-start (nth 1 entry)))))
                                          (t "away"))
                                    n (if (= n 1) "" "s")
                                    (if (eql site efrit-sync-share--following) "  (following)" ""))))
                        (sort sites #'<))))
    (require 'efrit-ui-helpers)
    (efrit-show-popup (format "*efrit-sync who@%s*" efrit-sync-share--name)
                      (concat (format "%s\n\n" efrit-sync-share--name) (string-join lines "\n") "\n"))))

(declare-function efrit-show-popup "efrit-ui-helpers" (name text &optional mode))

(defun efrit-sync-share--characters-by-site ()
  "Alist site → number of characters in this buffer with that site's ids."
  (let ((pos (point-min)) (out nil))
    (while (< pos (point-max))
      (let* ((id (efrit-crdt-id-at pos))
             (next (next-single-property-change pos 'efrit-crdt-id nil (point-max))))
        (when id
          (let ((site (efrit-crdt-id-site id)))
            (setf (alist-get site out) (+ (- next pos) (or (alist-get site out) 0)))))
        (setq pos next)))
    out))

(defun efrit-sync-share-check (&optional force)
  "Compare this replica with the host: digest, link state, edits in flight.
Says whether the texts agree.  With FORCE (a prefix argument), or when
they differ, asks the host for a fresh snapshot; edits not yet sent go
out first when the link is up."
  (interactive "P")
  (unless efrit-sync-share--name (user-error "efrit-sync: not a shared buffer"))
  (pcase efrit-sync-share--role
    ((or 'host 'relay)
     (efrit-sync-share-flush)
     (when-let* ((share (gethash efrit-sync-share--name efrit-sync-share--shares)))
       (efrit-sync-share--send-digest share)
       (message "efrit-sync: %s: this is the host's copy (%d device%s); digest sent, replicas that differ will re-sync"
                efrit-sync-share--name (hash-table-count (efrit-sync-share-sites share))
                (if (= 1 (hash-table-count (efrit-sync-share-sites share))) "" "s"))))
    ('peer
     (let ((link efrit-sync-share--link) (buffer (current-buffer)) (name efrit-sync-share--name))
       (cond
        ((not (eq (efrit-sync-link-state link) 'ready))
         (message "efrit-sync: %s: link %s is %s; %d edit%s kept for when it is back" name
                  (efrit-sync-link-name link) (efrit-sync-link-state link)
                  (length efrit-sync-share--outbox) (if (= 1 (length efrit-sync-share--outbox)) "" "s")))
        (force (efrit-sync-share-flush) (efrit-sync-share--ask-resync "asked for"))
        (t
         (efrit-sync-share-flush)
         (let ((mine (efrit-crdt-digest)))
           (efrit-sync-link-request
            link (efrit-sync-wire-frame "buffer.digest" "buffer" name)
            (lambda (reply)
              (when (buffer-live-p buffer)
                (with-current-buffer buffer
                  (cond
                   ((not (equal (efrit-sync-wire-type reply) "ok"))
                    (message "efrit-sync: %s would not answer for %s: %s" (efrit-sync-link-name link) name
                             (or (efrit-sync-wire-get reply "scope") (efrit-sync-wire-get reply "reason"))))
                   ((not (equal mine (efrit-crdt-digest)))
                    (message "efrit-sync: %s changed while asking; try again" name))
                   ((equal mine (efrit-sync-wire-get reply "digest"))
                    (message "efrit-sync: %s agrees with %s (%s, site %s)" name (efrit-sync-link-name link) mine
                             efrit-sync-share--site))
                   (t
                    (message "efrit-sync: %s differs from %s (%s here, %s there); re-syncing" name
                             (efrit-sync-link-name link) mine (efrit-sync-wire-get reply "digest"))
                    (efrit-sync-share--ask-resync "check found a difference"))))))))))))))

(defun efrit-sync-share--cmd-digest (peer frame)
  "A peer asks for the host's digest of a buffer (`efrit-sync-share-check')."
  (let* ((name (efrit-sync-wire-get frame "buffer"))
         (share (and (stringp name) (gethash name efrit-sync-share--shares))))
    (if (null share)
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "no-such-buffer"))
      (with-current-buffer (efrit-sync-share-buffer share)
        (efrit-sync-share-flush)
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok" "digest" (efrit-crdt-digest)))))))

(efrit-sync-host-define-command "buffer.digest" "buffer:read" #'efrit-sync-share--cmd-digest)

(defvar efrit-sync-share-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-f") #'efrit-sync-share-follow)
    (define-key map (kbd "C-c C-u") #'efrit-unshare-buffer)
    (define-key map (kbd "C-c C-w") #'efrit-sync-share-who-here)
    (define-key map (kbd "C-c C-=") #'efrit-sync-share-check)
    (define-key map (kbd "C-c C-a") #'efrit-sync-share-authors-mode)
    map)
  "Keys in a shared buffer, host side or replica.")

(define-minor-mode efrit-sync-share-mode
  "In a buffer shared through efrit-sync: follow a device, see who is here, check, unshare.
\\{efrit-sync-share-mode-map}"
  :lighter " ⇄"
  :keymap efrit-sync-share-mode-map)
(put 'efrit-sync-share-mode 'permanent-local t)

;;;; Peer side: replicas

(defvar org-inhibit-startup)

(defun efrit-sync-share--set-mode (name)
  "Enter the major mode named NAME when it is allowed; else fundamental.
The caller empties the buffer first: a mode's startup must never see
text the peers put there.  Org's startup is inhibited besides, for a
user who adds `org-mode' to `efrit-sync-share-modes'."
  (let ((sym (and (stringp name) (intern-soft name))))
    (if (and sym (memq sym efrit-sync-share-modes) (efrit-major-mode-p sym))
        (condition-case err
            (let ((org-inhibit-startup t))
              (funcall sym))
          (error (efrit-log 'warn "efrit-sync: %s failed in a replica: %s" sym (error-message-string err))
                 (fundamental-mode)))
      (fundamental-mode))))

(defun efrit-sync-share--replica-key (link name)
  ;; the link's id, not the link: `equal' on the record changes with
  ;; its process and state slots, which a reconnect changes
  (cons (efrit-sync-link-id link) name))

(declare-function efrit-sync-link-id "efrit-sync-peer" (link))

(defun efrit-sync-share--replica (link name)
  (let ((buf (gethash (efrit-sync-share--replica-key link name) efrit-sync-share--replicas)))
    (and (buffer-live-p buf) buf)))

;;;; The list of shared buffers

(defvar-local efrit-sync-buffers--link nil)

(defvar efrit-sync-buffers-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'efrit-sync-buffers-open)
    (define-key map (kbd "o") #'efrit-sync-buffers-open)
    (define-key map (kbd "u") #'efrit-sync-buffers-unsubscribe)
    (define-key map (kbd "g") #'efrit-sync-buffers-refresh)
    map))

(define-derived-mode efrit-sync-buffers-mode tabulated-list-mode "efrit-sync-buffers"
  "The buffers a host shares.  RET opens one, u drops your replica, g refreshes."
  (setq tabulated-list-format [("" 2 nil) ("Buffer" 36 t) ("Mode" 18 t) ("Size" 8 t :right-align t)
                               ("Devices" 8 t :right-align t) ("Shared by" 20 t)]
        tabulated-list-padding 1)
  (tabulated-list-init-header))

;;;###autoload
(defun efrit-sync-buffers (link)
  "Show the buffers the host of LINK shares in a list: RET opens, u unsubscribes, g refreshes."
  (interactive (list (efrit-sync-share--read-link)))
  (let ((buf (get-buffer-create (format "*efrit-sync buffers@%s*" (efrit-sync-link-name link)))))
    (with-current-buffer buf
      (unless (derived-mode-p 'efrit-sync-buffers-mode) (efrit-sync-buffers-mode))
      (setq efrit-sync-buffers--link link)
      (efrit-sync-buffers-refresh))
    (pop-to-buffer buf)
    buf))

(defun efrit-sync-buffers-refresh ()
  "Ask the host again and redraw."
  (interactive)
  (let ((link efrit-sync-buffers--link) (buf (current-buffer)))
    (unless link (user-error "No host behind this list"))
    (efrit-sync-link-request
     link (efrit-sync-wire-frame "buffer.list")
     (lambda (reply)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (if (not (equal (efrit-sync-wire-type reply) "ok"))
               (progn (setq tabulated-list-entries nil)
                      (setq mode-line-process (format ":%s" (or (efrit-sync-wire-get reply "scope")
                                                                (efrit-sync-wire-get reply "reason")))))
             (setq mode-line-process nil)
             (setq tabulated-list-entries
                   (mapcar (lambda (b)
                             (let* ((name (alist-get 'name b))
                                    (open (efrit-sync-share--replica link name)))
                               (list name (vector (if (and open (buffer-live-p open)) "●" "")
                                                  name (or (alist-get 'mode b) "")
                                                  (number-to-string (or (alist-get 'size b) 0))
                                                  (number-to-string (or (alist-get 'devices b) 0))
                                                  (let ((o (alist-get 'owner b))) (if (and (stringp o) (not (string-empty-p o))) o "the host"))))))
                           (append (efrit-sync-wire-get reply "buffers") nil))))
           (tabulated-list-print t)))))))

(defun efrit-sync-buffers-open ()
  "Open the shared buffer at point."
  (interactive)
  (let ((name (tabulated-list-get-id)))
    (unless name (user-error "No shared buffer on this line"))
    (efrit-sync-open-buffer efrit-sync-buffers--link name)))

(defun efrit-sync-buffers-unsubscribe ()
  "Drop your replica of the shared buffer at point (the host keeps sharing it)."
  (interactive)
  (let* ((name (tabulated-list-get-id))
         (replica (and name (efrit-sync-share--replica efrit-sync-buffers--link name))))
    (unless name (user-error "No shared buffer on this line"))
    (if (not replica)
        (message "efrit-sync: you have no replica of %s" name)
      (kill-buffer replica)
      (efrit-sync-buffers-refresh))))

(defun efrit-sync-share--read-link ()
  (let ((links (efrit-sync-peer-links)))
    (cond ((null links) (user-error "efrit-sync: not connected to a host"))
          ((cdr links) (cl-find (completing-read "Host: " (mapcar #'efrit-sync-link-name links) nil t)
                                links :key #'efrit-sync-link-name :test #'equal))
          (t (car links)))))

;;;###autoload
(defun efrit-sync-open-buffer (link name)
  "Open a replica of the buffer NAME the host of LINK shares.
With `buffer:write' on the link, what you type goes to the host and
on to every other device."
  (interactive
   (let* ((link (efrit-sync-share--read-link))
          (names nil) (done nil))
     (efrit-sync-link-request link (efrit-sync-wire-frame "buffer.list")
                              (lambda (reply)
                                (setq names (mapcar (lambda (b) (alist-get 'name b))
                                                    (append (efrit-sync-wire-get reply "buffers") nil))
                                      done t)))
     (let ((deadline (time-add (current-time) 5)))
       (while (and (not done) (time-less-p (current-time) deadline))
         (accept-process-output nil 0.05)))
     (unless names (user-error "efrit-sync: %s shares no buffers" (efrit-sync-link-name link)))
     (list link (completing-read "Shared buffer: " names nil t))))
  (let ((existing (efrit-sync-share--replica link name)))
    (if existing
        (pop-to-buffer existing)
      (let ((buf (generate-new-buffer (format "*%s@%s*" name (efrit-sync-link-name link)))))
        (puthash (efrit-sync-share--replica-key link name) buf efrit-sync-share--replicas)
        (with-current-buffer buf
          (setq efrit-sync-share--name name
                efrit-sync-share--role 'peer
                efrit-sync-share--link link
                buffer-read-only t)          ; until the snapshot
          (add-hook 'kill-buffer-hook #'efrit-sync-share--replica-killed nil t)
          (efrit-sync-share--subscribe))
        (pop-to-buffer buf)
        buf))))

(defun efrit-sync-share--subscribe ()
  "Ask the host for this replica's buffer; the snapshot follows the `ok'.
Edits made meanwhile wait in the outbox."
  (let ((buf (current-buffer)) (name efrit-sync-share--name) (link efrit-sync-share--link))
    (setq efrit-sync-share--awaiting-snapshot t)
    (efrit-sync-share--mode-line)
    (efrit-sync-link-request
     link (efrit-sync-wire-frame "buffer.subscribe" "buffer" name)
     (lambda (reply)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (cond
            ;; the snapshot that follows carries the site; taking it
            ;; from here would make `efrit-sync-share--load-snapshot'
            ;; compare the new site with itself
            ((equal (efrit-sync-wire-type reply) "ok") nil)
            ;; the link went before the host answered: the next `ready' asks again
            ((efrit-sync-share--link-denial-p reply) (efrit-sync-share--mode-line))
            (t
             (setq efrit-sync-share--awaiting-snapshot nil)
             (let ((why (or (efrit-sync-wire-get reply "scope") (efrit-sync-wire-get reply "reason"))))
               (if (efrit-crdt-attached-p)
                   ;; a replica that was live: the host no longer has the buffer
                   (progn (setq buffer-read-only t)
                          (message "efrit-sync: %s: the host would not resubscribe %s: %s"
                                   (efrit-sync-link-name link) name why))
                 (let ((inhibit-read-only t))
                   (insert (format "the host refused: %s\n" why)))))
             (efrit-sync-share--mode-line)))))))))

(defun efrit-sync-share--link-denial-p (reply)
  "Whether REPLY is the peer's own `denied' for a link that closed, not the host's answer."
  (and (equal (efrit-sync-wire-type reply) "denied")
       (equal (efrit-sync-wire-get reply "of") "link")))

(defun efrit-sync-share--replica-killed ()
  (when (and efrit-sync-share--link efrit-sync-share--name)
    (remhash (efrit-sync-share--replica-key efrit-sync-share--link efrit-sync-share--name) efrit-sync-share--replicas)
    (efrit-sync-share--cancel-timer 'efrit-sync-share--batch-timer)
    (efrit-sync-share--cancel-timer 'efrit-sync-share--authors-timer)
    (when (eq (efrit-sync-link-state efrit-sync-share--link) 'ready)
      (ignore-errors
        (efrit-sync-peer--send efrit-sync-share--link
                               (efrit-sync-wire-frame "buffer.unsubscribe" "buffer" efrit-sync-share--name))))))

(defun efrit-sync-share--peer-local-op (op)
  "The user typed in a replica: the op is queued for the host.
While the link is down the queue waits; the edits go out, in order,
after the host's snapshot once the link is back."
  (cond
   ((equal (cdr (assoc "op" op)) "desync")
    (efrit-sync-share--ask-resync (cdr (assoc "why" op))))
   ((not (member "buffer:write" (efrit-sync-link-scopes efrit-sync-share--link)))
    ;; typed without the scope (the buffer should have been read-only): take it back
    (efrit-sync-share--ask-resync "no buffer:write scope")
    (message "efrit-sync: this device may read %s, not edit it" efrit-sync-share--name))
   (t
    (efrit-sync-share--queue-op op)
    (unless (efrit-sync-share--can-send-p)
      (efrit-sync-share--mode-line)))))

(defun efrit-sync-share--ask-resync (why)
  "Ask the host for a fresh snapshot; edits queued so far are dropped, they were on bad ids."
  (efrit-log 'warn "efrit-sync: replica %s needs a re-sync (%s)" efrit-sync-share--name why)
  (setq efrit-sync-share--outbox nil efrit-sync-share--batch-since nil)
  (efrit-sync-share--cancel-timer 'efrit-sync-share--batch-timer)
  (when (eq (efrit-sync-link-state efrit-sync-share--link) 'ready)
    (setq buffer-read-only t efrit-sync-share--awaiting-snapshot t)
    (efrit-sync-share--mode-line)
    (efrit-sync-peer--send efrit-sync-share--link (efrit-sync-wire-frame "buffer.resync" "buffer" efrit-sync-share--name))))

(defun efrit-sync-share--take-op-frame (link site frame)
  "Apply the ops of a `buf.op' FRAME from SITE to this replica, or ask for a snapshot.
From a host with the `epoch' capability an op frame made under
another epoch than this replica's is dropped: an older one would land
where the new ids sort it, a newer one belongs to a snapshot that is
on its way.  From a host with `seq', a frame whose number is not the
next one for SITE means a frame was lost or repeated and the texts
have parted: a snapshot puts them together again."
  (let ((epoch (efrit-sync-wire-get frame "epoch"))
        (seq (efrit-sync-wire-get frame "seq"))
        (ops (efrit-sync-share--ops-of-frame frame)))
    (cond
     ;; the per-site count is keyed with `eq': a site that is not a
     ;; fixnum would start a new count per frame
     ((not (fixnump site))
      (efrit-log 'warn "efrit-sync: %s: ops from a site that is not a number (%S); dropped"
                 efrit-sync-share--name site))
     ((and (efrit-sync-link-capable-p link "epoch") (not (eql epoch efrit-sync-share--epoch)))
      (efrit-log 'info "efrit-sync: %s: ops from site %s under epoch %s, this replica is at %s; dropped"
                 efrit-sync-share--name site epoch efrit-sync-share--epoch))
     ((and (efrit-sync-link-capable-p link "seq")
           (not (eql seq (1+ (or (alist-get site efrit-sync-share--seen) 0)))))
      (efrit-sync-share--ask-resync (format "op frame %s from site %s, expected %d" seq site
                                            (1+ (or (alist-get site efrit-sync-share--seen) 0)))))
     (t
      (when (fixnump seq) (setf (alist-get site efrit-sync-share--seen) seq))
      (efrit-sync-share--debug (format "← %s" (efrit-sync-link-name link)) site ops)
      (condition-case err
          (progn (efrit-sync-share--apply-ops ops)
                 (efrit-sync-share--note-authors site ops))
        (error (efrit-sync-share--ask-resync (error-message-string err))))))))

(defun efrit-sync-share--take-digest (link frame)
  "Compare this replica with the host's `buf.digest' FRAME; ask for a snapshot when they differ.
With a host that has the `seq' capability the frame says which op
frames the host had taken (`seen'): the text is compared only once
the host has this replica's last frame, since until then the digests
cannot agree (the host's digest predates edits that are on their way
to it); and a count for another site that is not this replica's
means a frame from that site never got here."
  (unless (or efrit-sync-share--awaiting-snapshot
              efrit-sync-share--outbox) ; our edits are not there yet: the digest cannot match
    (let* ((counted (efrit-sync-link-capable-p link "seq"))
           (seen (and counted (efrit-sync-share--seen-of-wire (efrit-sync-wire-get frame "seen"))))
           (behind (cl-find-if (lambda (c)
                                 (and (not (eql (car c) efrit-sync-share--site))
                                      (not (eql (cdr c) (or (alist-get (car c) efrit-sync-share--seen) 0)))))
                               seen)))
      (cond
       (behind
        (efrit-sync-share--ask-resync (format "the host took op frame %d from site %d, this replica %d"
                                              (cdr behind) (car behind)
                                              (or (alist-get (car behind) efrit-sync-share--seen) 0))))
       ;; our last frame is still on its way to the host: the next digest decides
       ((and counted (< (or (alist-get efrit-sync-share--site seen) 0) (or efrit-sync-share--seq 0))) nil)
       ((not (equal (efrit-sync-wire-get frame "digest") (efrit-crdt-digest)))
        (efrit-sync-share--ask-resync "digest differs"))))))

(defun efrit-sync-share--on-frame (link frame)
  "Handle the shared-buffer frames from the host; non-nil when FRAME was one."
  (let ((type (efrit-sync-wire-type frame)))
    (when (member type '("buf.snapshot" "buf.op" "buf.cursor" "buf.digest" "buf.reject" "buf.stale"
                         "buf.unshared" "buf.sites"))
      (when-let* ((buf (efrit-sync-share--replica link (efrit-sync-wire-get frame "buffer"))))
        (with-current-buffer buf
          (pcase type
            ("buf.snapshot"
             ;; with an `expect' host a snapshot comes only when asked
             ;; for; one that was not is late, repeated or wrong
             (if (and (efrit-sync-link-capable-p link "expect") (not efrit-sync-share--awaiting-snapshot))
                 (efrit-log 'warn "efrit-sync: %s sent a snapshot of %s nobody asked for; dropped"
                            (efrit-sync-link-name link) efrit-sync-share--name)
               (efrit-sync-share--load-snapshot frame)))
            ("buf.op"
             (let ((site (efrit-sync-wire-get frame "site")))
               (unless (or (eql site efrit-sync-share--site) efrit-sync-share--awaiting-snapshot)
                 (efrit-sync-share--take-op-frame link site frame))))
            ("buf.cursor"
             (let ((site (efrit-sync-wire-get frame "site")))
               (efrit-sync-share--show-cursor site (efrit-sync-share--site-label site)
                                              (efrit-sync-wire-get frame "point") (efrit-sync-wire-get frame "mark"))))
            ("buf.digest" (efrit-sync-share--take-digest link frame))
            ("buf.reject"
             (efrit-log 'warn "efrit-sync: host rejected an op on %s: %s" efrit-sync-share--name
                        (efrit-sync-wire-get frame "reason"))
             ;; an `expect' host pushes no snapshot after the reject: ask
             (when (efrit-sync-link-capable-p link "expect")
               (efrit-sync-share--ask-resync (format "rejected: %s" (efrit-sync-wire-get frame "reason")))))
            ("buf.stale"
             (efrit-sync-share--ask-resync (format "the host re-synced: %s" (efrit-sync-wire-get frame "reason"))))
            ("buf.sites"
             (efrit-sync-share--take-sites (efrit-sync-wire-get frame "sites"))
             (efrit-sync-share--authors-refresh-later))
            ("buf.unshared"
             (let ((name efrit-sync-share--name) (reason (efrit-sync-wire-get frame "reason")))
               (if efrit-sync-share--owned
                   ;; the host ended the relay of our own buffer: it is
                   ;; an ordinary buffer again, writable, text kept
                   (progn
                     (efrit-sync-share--leave-replica)
                     (message "efrit-sync: %s is no longer shared through %s (%s)" name (efrit-sync-link-name link) reason))
                 ;; out of the replica table: a reconnect must not subscribe it again
                 (remhash (efrit-sync-share--replica-key link name) efrit-sync-share--replicas)
                 (efrit-sync-share--cancel-timer 'efrit-sync-share--batch-timer)
                 (setq efrit-sync-share--outbox nil efrit-sync-share--batch-since nil efrit-sync-share--awaiting-snapshot nil
                       efrit-sync-share--epoch nil efrit-sync-share--seq nil efrit-sync-share--seen nil)
                 (when efrit-sync-share-authors-mode (efrit-sync-share-authors-mode -1))
                 (efrit-crdt-detach)
                 (efrit-sync-share--remove-cursor-hooks)
                 (efrit-sync-share--clear-cursors)
                 (efrit-sync-share-mode -1)
                 (setq buffer-read-only t efrit-sync-share--following nil)
                 (efrit-sync-share--mode-line (format "unshared: %s" reason))
                 (message "efrit-sync: %s is no longer shared (%s)" name reason)))))))
      t)))

(defun efrit-sync-share--take-sites (sites)
  (setq efrit-sync-share--site-labels
        (mapcar (lambda (s) (let ((s (append s nil))) (cons (nth 0 s) (nth 1 s)))) (append sites nil))))

(defun efrit-sync-share--site-label (site)
  "The device label of SITE in this buffer, or \"site N\".
Site 0 is the host: in a replica it goes by the link's name (what the
user typed), not by its key fingerprint from the sites table."
  (or (and (eql site 0) (eq efrit-sync-share--role 'peer) efrit-sync-share--link
           (efrit-sync-link-name efrit-sync-share--link))
      (alist-get site efrit-sync-share--site-labels)
      (format "site %s" site)))

(defun efrit-sync-share--load-snapshot (frame)
  "The host's whole buffer: text, ids, mode, labels; the replica is editable after.
Edits queued while the link was down go out now, re-based on the
snapshot's text: a queued op names ids, so an insert lands where it
was typed and a delete removes what it removed, as long as the host
still has those characters and this device is still the site the ids
name.  A different site (the host restarted and handed the number to
someone else) drops the queue: replaying ids of another site could
collide with theirs.  So does a different epoch (the host identified
its text anew): the queued ops name ids that no longer exist, and an
insert among them would land wherever the new ids sort it.

With a host that counts op frames (`seen' in the snapshot) this
replica's own count is re-based on what the host took, so the frames
it sends from here on are the next ones the host expects.

In a buffer this Emacs shared to the host (`efrit-sync-share--owned')
the mode is the user's own and stays, and so does the modified flag:
the text is replaced with the host's copy of it (which holds the other
devices' edits), nothing else about the buffer changes."
  (let* ((site (efrit-sync-wire-get frame "site"))
         (epoch (efrit-sync-wire-get frame "epoch"))
         (seen (efrit-sync-share--seen-of-wire (efrit-sync-wire-get frame "seen")))
         (writable (member "buffer:write" (efrit-sync-link-scopes efrit-sync-share--link)))
         (same-site (or (null efrit-sync-share--site) (eql site efrit-sync-share--site)))
         (same-epoch (or (null efrit-sync-share--epoch) (null epoch) (eql epoch efrit-sync-share--epoch)))
         (queued (and same-site same-epoch (nreverse efrit-sync-share--outbox)))
         (modified (buffer-modified-p))
         (before (efrit-crdt-digest)))
    (when (and efrit-sync-share--outbox (not same-site))
      (efrit-log 'warn "efrit-sync: %s: site changed from %s to %s; %d kept edits dropped"
                 efrit-sync-share--name efrit-sync-share--site site (length efrit-sync-share--outbox))
      (message "efrit-sync: %s: the host gave this device a new site; %d edits made while disconnected are dropped"
               efrit-sync-share--name (length efrit-sync-share--outbox)))
    (when (and efrit-sync-share--outbox same-site (not same-epoch))
      (efrit-log 'warn "efrit-sync: %s: epoch changed from %s to %s; %d kept edits dropped"
                 efrit-sync-share--name efrit-sync-share--epoch epoch (length efrit-sync-share--outbox))
      (message "efrit-sync: %s: the host re-identified its text; %d edits made meanwhile are dropped"
               efrit-sync-share--name (length efrit-sync-share--outbox)))
    (setq efrit-sync-share--outbox nil efrit-sync-share--batch-since nil)
    (efrit-sync-share--cancel-timer 'efrit-sync-share--batch-timer)
    (when (numberp site) (setq efrit-sync-share--site site))
    (when (fixnump epoch) (setq efrit-sync-share--epoch epoch))
    (when (efrit-sync-link-capable-p efrit-sync-share--link "seq")
      (setq efrit-sync-share--seq (alist-get efrit-sync-share--site seen)
            efrit-sync-share--seen (cl-remove-if (lambda (c) (eql (car c) efrit-sync-share--site)) seen)))
    (efrit-sync-share--take-sites (efrit-sync-wire-get frame "sites"))
    (let ((inhibit-read-only t))
      (when (efrit-crdt-attached-p) (efrit-crdt-detach))
      (efrit-sync-share--clear-cursors)
      (unless efrit-sync-share--owned
        ;; the mode runs on an empty buffer: a mode's startup reads
        ;; and acts on the text (org's SETUPFILE, previews), and the
        ;; text here is whatever the peers typed
        (efrit-crdt--as-remote (erase-buffer))
        ;; the mode change resets the locals the mode does not know;
        ;; ours survive because they are set again here
        (efrit-sync-share--set-mode (efrit-sync-wire-get frame "mode")))
      (efrit-crdt-attach-empty efrit-sync-share--site)
      (efrit-crdt-load (efrit-sync-wire-get frame "runs"))
      (setq efrit-crdt-op-function #'efrit-sync-share--peer-local-op)
      (efrit-sync-share--install-cursor-hooks)
      (efrit-sync-share-mode 1)
      (when efrit-sync-share-authors-mode
        ;; `kill-all-local-variables' in the mode change took the local hook
        (add-hook 'after-change-functions #'efrit-sync-share--authors-after-change nil t))
      ;; an owned file buffer whose text the snapshot changed differs
      ;; from its file now, whatever the flag said before
      (set-buffer-modified-p (and efrit-sync-share--owned
                                  (or modified (not (equal before (efrit-crdt-digest)))))))
    (setq buffer-read-only (and (not writable) (not efrit-sync-share--owned))
          efrit-sync-share--awaiting-snapshot nil)
    (unless (equal (efrit-sync-wire-get frame "digest") (efrit-crdt-digest))
      (efrit-log 'warn "efrit-sync: snapshot of %s does not match its digest" efrit-sync-share--name))
    (when queued
      ;; apply our own kept edits to the fresh text, then send them
      (let ((applied nil))
        (condition-case err
            (dolist (op queued)
              (efrit-crdt-apply op)
              (push op applied))
          (error (efrit-log 'warn "efrit-sync: %d of %d kept edits on %s no longer apply (%s)"
                            (- (length queued) (length applied)) (length queued) efrit-sync-share--name
                            (error-message-string err))))
        (setq efrit-sync-share--outbox applied)
        (when applied
          (message "efrit-sync: %s: sending %d edit%s made while disconnected" efrit-sync-share--name
                   (length applied) (if (= 1 (length applied)) "" "s"))
          (efrit-sync-share-flush))))
    (efrit-sync-share--authors-refresh-later)
    (efrit-sync-share--mode-line)))

(defun efrit-sync-share--mode-line (&optional text)
  "Show the replica's link state in `mode-line-process'; TEXT overrides it."
  (let ((follow (and efrit-sync-share--following
                     (let ((entry (alist-get efrit-sync-share--following efrit-sync-share--cursors)))
                       (and entry (format " → %s" (nth 0 entry))))))
        (state (cond
                (text text)
                ((not (eq efrit-sync-share--role 'peer)) nil)
                ((null efrit-sync-share--link) nil)
                (t (pcase (efrit-sync-link-state efrit-sync-share--link)
                     ('ready (cond
                              (efrit-sync-share--awaiting-snapshot
                               (format "%s syncing" (efrit-sync-link-name efrit-sync-share--link)))
                              (efrit-sync-share--owned
                               (format "shared→%s" (efrit-sync-link-name efrit-sync-share--link)))
                              (t (concat (efrit-sync-link-name efrit-sync-share--link)
                                         (if (member "buffer:write" (efrit-sync-link-scopes efrit-sync-share--link)) "" " read-only")))))
                     ('reconnecting (format "%s reconnecting%s" (efrit-sync-link-name efrit-sync-share--link)
                                            (if efrit-sync-share--outbox (format ", %d edits kept" (length efrit-sync-share--outbox)) "")))
                     ('connecting (format "%s connecting" (efrit-sync-link-name efrit-sync-share--link)))
                     (_ (format "%s disconnected%s" (efrit-sync-link-name efrit-sync-share--link)
                                (if efrit-sync-share--outbox (format ", %d edits kept" (length efrit-sync-share--outbox)) ""))))))))
    (setq mode-line-process (concat (if state (format ":%s" state) "") (or follow "")))
    (force-mode-line-update)))

(defun efrit-sync-share-replicas-of (link)
  "The live replica buffers that belong to LINK."
  (let ((id (efrit-sync-link-id link)) out)
    (maphash (lambda (key buf) (when (and (eql (car key) id) (buffer-live-p buf)) (push buf out)))
             efrit-sync-share--replicas)
    out))

(defun efrit-sync-share--on-link-state (link state _reason)
  "LINK changed STATE: the replicas show it; on `ready' after a drop they subscribe again."
  (dolist (buf (efrit-sync-share-replicas-of link))
    (with-current-buffer buf
      (pcase state
        ('ready
         (if efrit-sync-share--owned
             (efrit-sync-share--reshare)
           (efrit-sync-share--subscribe)))
        ('closed
         ;; for good: the kept edits stay in the buffer's text; nothing more goes out
         (efrit-sync-share--cancel-timer 'efrit-sync-share--batch-timer)
         (efrit-sync-share--mode-line))
        (_ (efrit-sync-share--mode-line))))))

(add-hook 'efrit-sync-peer-frame-functions #'efrit-sync-share--on-frame)
(add-hook 'efrit-sync-link-state-functions #'efrit-sync-share--on-link-state)

;;;; Reverse direction: a peer shares its buffer through the host

;;;###autoload
(defun efrit-sync-share-to-host (link &optional buffer)
  "Share BUFFER (default current) with the host of LINK and its other devices.
The host keeps the authoritative copy and relays; this buffer becomes
a replica of it (site 1).  Needs `buffer:write' on the link."
  (interactive (list (efrit-sync-share--read-link)))
  (let* ((buffer (or buffer (current-buffer)))
         (why (efrit-sync-share-refuse buffer)))
    (when why (user-error "efrit-sync: cannot share %s: %s" (buffer-name buffer) why))
    (unless (member "buffer:write" (efrit-sync-link-scopes link))
      (user-error "efrit-sync: sharing to %s needs the buffer:write scope" (efrit-sync-link-name link)))
    (with-current-buffer buffer
      ;; id the text as site 1, the number the host gives the owner
      (efrit-crdt-attach 1)
      ;; what the user types between the dump and the host's answer
      ;; is captured and held in the outbox (the snapshot is awaited),
      ;; then sent after the `ok': without this the host's copy lacks
      ;; those keystrokes and the first re-sync erases them
      (setq efrit-sync-share--link link
            efrit-sync-share--role 'peer
            efrit-sync-share--awaiting-snapshot t
            efrit-crdt-op-function #'efrit-sync-share--peer-local-op)
      (let ((runs (efrit-crdt-dump))
            (raw (buffer-name buffer)))
        (efrit-sync-link-request
         link (efrit-sync-wire-frame "buffer.share" "name" raw "mode" (symbol-name major-mode) "runs" runs)
         (lambda (reply)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (if (not (equal (efrit-sync-wire-type reply) "ok"))
                   (progn (efrit-crdt-detach)
                          (setq efrit-sync-share--link nil efrit-sync-share--role nil
                                efrit-sync-share--awaiting-snapshot nil efrit-crdt-op-function nil
                                efrit-sync-share--outbox nil efrit-sync-share--batch-since nil)
                          (message "efrit-sync: %s refused the share: %s" (efrit-sync-link-name link)
                                   (or (efrit-sync-wire-get reply "scope") (efrit-sync-wire-get reply "reason"))))
                 (let ((name (efrit-sync-wire-get reply "buffer"))
                       (epoch (efrit-sync-wire-get reply "epoch")))
                   (setq efrit-sync-share--name name
                         efrit-sync-share--role 'peer
                         efrit-sync-share--link link
                         efrit-sync-share--owned t
                         efrit-sync-share--site (efrit-sync-wire-get reply "site")
                         efrit-sync-share--epoch (and (fixnump epoch) epoch)
                         efrit-sync-share--seq nil
                         efrit-sync-share--seen nil
                         efrit-sync-share--awaiting-snapshot nil
                         efrit-crdt-op-function #'efrit-sync-share--peer-local-op)
                   (puthash (efrit-sync-share--replica-key link name) buffer efrit-sync-share--replicas)
                   (efrit-sync-share--install-cursor-hooks)
                   (efrit-sync-share-mode 1)
                   (add-hook 'kill-buffer-hook #'efrit-sync-share--replica-killed nil t)
                   (efrit-sync-share--mode-line (format "shared→%s" (efrit-sync-link-name link)))
                   (message "efrit-sync: %s shared with %s as %s" raw (efrit-sync-link-name link) name)
                   ;; the keystrokes of the gap
                   (efrit-sync-share-flush))))))))
      buffer)))

(defun efrit-sync-share--reshare ()
  "The link of a buffer this Emacs shared came back: take the share up again.
Within `efrit-sync-share-owner-grace-seconds' the host still relays it
and `buffer.subscribe' gives this device its site back, with the
host's copy (which has the other devices' edits) as the snapshot; our
own edits made while down are re-based on it and sent.  After the
grace the host answered `no-such-buffer': the buffer is shared anew
from its current text."
  (let ((buffer (current-buffer)) (link efrit-sync-share--link) (name efrit-sync-share--name))
    (setq efrit-sync-share--awaiting-snapshot t)
    (efrit-sync-share--mode-line)
    (efrit-sync-link-request
     link (efrit-sync-wire-frame "buffer.subscribe" "buffer" name)
     (lambda (reply)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (cond
            ;; the snapshot that follows carries the site (see `efrit-sync-share--subscribe')
            ((equal (efrit-sync-wire-type reply) "ok") nil)
            ;; the link went again before the host answered: the next `ready' asks again
            ((efrit-sync-share--link-denial-p reply) (efrit-sync-share--mode-line))
            (t
             ;; the relay ended: share again from what we have, our kept edits included
             (setq efrit-sync-share--awaiting-snapshot nil efrit-sync-share--outbox nil
                   efrit-sync-share--batch-since nil)
             (remhash (efrit-sync-share--replica-key link name) efrit-sync-share--replicas)
             (efrit-crdt-detach)
             (efrit-sync-share--remove-cursor-hooks)
             (efrit-sync-share--clear-cursors)
             (setq efrit-sync-share--name nil efrit-sync-share--role nil efrit-sync-share--owned nil)
             (message "efrit-sync: %s dropped our share meanwhile; sharing %s again" (efrit-sync-link-name link)
                      (buffer-name buffer))
             (efrit-sync-share-to-host link buffer)))))))))

(provide 'efrit-sync-share)

;;; efrit-sync-share.el ends here
