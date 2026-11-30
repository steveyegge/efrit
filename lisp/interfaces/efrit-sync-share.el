;;; efrit-sync-share.el --- Share an ordinary buffer between Emacsen -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.31.0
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
(require 'efrit-log)
(require 'efrit-events)
(require 'efrit-crdt)
(require 'efrit-sync-wire)
(require 'efrit-sync-auth)
(require 'efrit-sync-host)

(declare-function efrit-sync-peer--send "efrit-sync-peer" (link frame))
(declare-function efrit-sync-link-request "efrit-sync-peer" (link frame callback))
(declare-function efrit-sync-link-name "efrit-sync-peer" (link))
(declare-function efrit-sync-link-scopes "efrit-sync-peer" (link))
(declare-function efrit-sync-link-state "efrit-sync-peer" (link))
(declare-function efrit-sync-peer-links "efrit-sync-peer")
(defvar efrit-sync-peer-frame-functions)
(defvar efrit-sync-peer--links)

(defgroup efrit-sync-share nil
  "Shared editing of ordinary buffers between paired Emacsen."
  :group 'efrit-sync)

(defcustom efrit-sync-share-modes
  '(fundamental-mode text-mode prog-mode emacs-lisp-mode lisp-interaction-mode lisp-mode
    python-mode python-ts-mode c-mode c-ts-mode c++-mode c++-ts-mode js-mode js-ts-mode
    typescript-ts-mode tsx-ts-mode ruby-mode ruby-ts-mode go-mode go-ts-mode rust-mode rust-ts-mode
    sh-mode bash-ts-mode makefile-mode json-mode json-ts-mode yaml-mode yaml-ts-mode toml-ts-mode
    markdown-mode org-mode conf-mode conf-unix-mode css-mode css-ts-mode html-mode mhtml-mode
    sql-mode java-mode java-ts-mode perl-mode cperl-mode tex-mode latex-mode nxml-mode)
  "Major modes a replica may enter for a shared buffer's mode name.
A name from the wire is looked up here; anything else leaves the
replica in `fundamental-mode'.  Modes that start processes or read
files on entry do not belong here."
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

;; A replica enters the host's major mode after it was set up, and a
;; mode change kills the ordinary locals: these survive it.
(dolist (v '(efrit-sync-share--name efrit-sync-share--role efrit-sync-share--link
             efrit-sync-share--site efrit-sync-share--cursors efrit-sync-share--site-labels))
  (put v 'permanent-local t))

(defun efrit-sync-share--sanitize-name (name)
  "NAME with anything but letters, digits and . _ / + @ - space replaced by _."
  (replace-regexp-in-string "[^[:alnum:]._/+@ -]" "_" name))

;;;; Host side: shares

(cl-defstruct (efrit-sync-share (:constructor efrit-sync-share--make))
  "One buffer the host shares."
  name buffer
  (sites (make-hash-table :test 'eq))   ; peer object → site number
  (next-site 1)
  owner                                  ; nil (the host's own) or the peer that shares it to us
  digest-timer)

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
        (add-hook 'kill-buffer-hook #'efrit-sync-share--buffer-killed nil t))
      (efrit-publish 'share-started `((:name . ,name)))
      (message "efrit-sync: sharing %s (%d device%s connected)" name (length (efrit-sync-host-peers))
               (if (= 1 (length (efrit-sync-host-peers))) "" "s"))
      share)))

;;;###autoload
(defun efrit-unshare-buffer (&optional buffer)
  "Stop sharing BUFFER (default current): replicas go read-only."
  (interactive)
  (let* ((buffer (or buffer (current-buffer)))
         (share (efrit-sync-share--share-of-buffer buffer)))
    (unless share (user-error "efrit-sync: %s is not shared" (buffer-name buffer)))
    (efrit-sync-share--end share "unshared")))

(defun efrit-sync-share--end (share reason)
  (let ((name (efrit-sync-share-name share)))
    (when (timerp (efrit-sync-share-digest-timer share)) (cancel-timer (efrit-sync-share-digest-timer share)))
    (maphash (lambda (peer _site)
               (efrit-sync-host--send peer (efrit-sync-wire-frame "buf.unshared" "buffer" name "reason" reason)))
             (efrit-sync-share-sites share))
    (remhash name efrit-sync-share--shares)
    (let ((buffer (efrit-sync-share-buffer share)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (efrit-sync-share--clear-cursors)
          (efrit-crdt-detach)
          (efrit-sync-share--remove-cursor-hooks)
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

(defun efrit-sync-share--fan-out (share frame &optional except)
  "Send FRAME to every peer subscribed to SHARE but EXCEPT."
  (maphash (lambda (peer _site)
             (unless (eq peer except)
               (efrit-sync-host--send peer frame)))
           (efrit-sync-share-sites share)))

(defun efrit-sync-share--host-local-op (op)
  "The host typed in a shared buffer: send the op to the peers; schedule a digest."
  (when-let* ((share (gethash efrit-sync-share--name efrit-sync-share--shares)))
    (if (equal (cdr (assoc "op" op)) "desync")
        ;; the host's own replica is the truth: re-id and resend everything
        (efrit-sync-share--resync-all share (cdr (assoc "why" op)))
      (efrit-sync-share--fan-out share (efrit-sync-share--op-frame (efrit-sync-share-name share) 0 op))
      (efrit-sync-share--schedule-digest share))))

(defun efrit-sync-share--op-frame (name site op)
  (efrit-sync-wire-frame "buf.op" "buffer" name "site" site
                         "op" (cdr (assoc "op" op))
                         "id" (cdr (assoc "id" op))
                         "ids" (cdr (assoc "ids" op))
                         "text" (cdr (assoc "text" op))
                         "hint" (cdr (assoc "hint" op))))

(defun efrit-sync-share--op-of-frame (frame)
  "The `efrit-crdt' op inside a buf.op FRAME."
  (list (cons "op" (efrit-sync-wire-get frame "op"))
        (cons "id" (efrit-sync-wire-get frame "id"))
        (cons "ids" (efrit-sync-wire-get frame "ids"))
        (cons "text" (efrit-sync-wire-get frame "text"))
        (cons "hint" (efrit-sync-wire-get frame "hint"))))

(defun efrit-sync-share--snapshot-frame (share &optional site)
  (with-current-buffer (efrit-sync-share-buffer share)
    (efrit-sync-wire-frame "buf.snapshot"
                           "buffer" (efrit-sync-share-name share)
                           "site" (or site 0)
                           "mode" (symbol-name major-mode)
                           "file" (if buffer-file-name (file-name-nondirectory buffer-file-name) "")
                           "runs" (efrit-crdt-dump)
                           "digest" (efrit-crdt-digest)
                           "sites" (efrit-sync-share--site-labels share))))

(defun efrit-sync-share--site-labels (share)
  "Site → label of everyone on SHARE, the host as 0."
  (let ((out (list (cons 0 (efrit-sync-host-id)))))
    (maphash (lambda (peer site) (push (cons site (efrit-sync-host--peer-name peer)) out))
             (efrit-sync-share-sites share))
    (vconcat (mapcar (lambda (c) (vector (car c) (cdr c))) (nreverse out)))))

(defun efrit-sync-share--resync-all (share why)
  "The host's replica changed under the hooks: fresh ids, a snapshot to everyone."
  (efrit-log 'warn "efrit-sync: shared %s diverged on the host (%s); re-syncing" (efrit-sync-share-name share) why)
  (with-current-buffer (efrit-sync-share-buffer share)
    (efrit-crdt-detach)
    (efrit-crdt-attach 0)
    (setq efrit-crdt-op-function #'efrit-sync-share--host-local-op))
  (maphash (lambda (peer site)
             (efrit-sync-host--send peer (efrit-sync-share--snapshot-frame share site)))
           (efrit-sync-share-sites share)))

(defun efrit-sync-share--schedule-digest (share)
  (when (timerp (efrit-sync-share-digest-timer share)) (cancel-timer (efrit-sync-share-digest-timer share)))
  ;; a plain timer, restarted by every change: an idle timer never
  ;; fires while a batch Emacs waits in `accept-process-output'
  (setf (efrit-sync-share-digest-timer share)
        (run-with-timer efrit-sync-share-digest-seconds nil #'efrit-sync-share--send-digest share)))

(defun efrit-sync-share--send-digest (share)
  (setf (efrit-sync-share-digest-timer share) nil)
  (when (and (gethash (efrit-sync-share-name share) efrit-sync-share--shares)
             (buffer-live-p (efrit-sync-share-buffer share)))
    (efrit-sync-share--fan-out share (efrit-sync-wire-frame "buf.digest" "buffer" (efrit-sync-share-name share)
                                                            "digest" (with-current-buffer (efrit-sync-share-buffer share)
                                                                       (efrit-crdt-digest))))))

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
                      (let ((s (efrit-sync-share-next-site share)))
                        (cl-incf (efrit-sync-share-next-site share))
                        (puthash peer s (efrit-sync-share-sites share))
                        s))))
        (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok" "site" site))
        (efrit-sync-host--send peer (efrit-sync-share--snapshot-frame share site))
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

(defun efrit-sync-share--peer-leaves (share peer)
  (when-let* ((site (gethash peer (efrit-sync-share-sites share))))
    (remhash peer (efrit-sync-share-sites share))
    (with-current-buffer (efrit-sync-share-buffer share)
      (efrit-sync-share--drop-cursor site))
    (efrit-sync-share--fan-out share (efrit-sync-wire-frame "buf.cursor" "buffer" (efrit-sync-share-name share)
                                                            "site" site "point" :null))
    (when (eq peer (efrit-sync-share-owner share))
      ;; the peer that shared it to us is gone: the relay ends
      (efrit-sync-share--end share "owner left"))))

(defun efrit-sync-share--cmd-op (peer frame)
  "A peer's edit: apply to the host's replica, send on to the others."
  (let* ((name (efrit-sync-wire-get frame "buffer"))
         (share (and (stringp name) (gethash name efrit-sync-share--shares)))
         (site (and share (gethash peer (efrit-sync-share-sites share)))))
    (cond
     ((null share) (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "no-such-buffer")))
     ((null site) (efrit-sync-host--send peer (efrit-sync-host--reply frame "denied" "reason" "not-subscribed")))
     (t
      (let ((op (efrit-sync-share--op-of-frame frame)))
        (condition-case err
            (progn
              (with-current-buffer (efrit-sync-share-buffer share)
                (efrit-crdt-apply op))
              (efrit-sync-share--fan-out share (efrit-sync-share--op-frame name site op) peer)
              (efrit-sync-share--schedule-digest share))
          (error
           (efrit-log 'warn "efrit-sync: op from %s on %s failed: %s" (efrit-sync-host--peer-name peer) name
                      (error-message-string err))
           ;; the sender's replica is off: a fresh snapshot for it
           (efrit-sync-host--send peer (efrit-sync-wire-frame "buf.reject" "buffer" name
                                                              "reason" (error-message-string err)))
           (efrit-sync-host--send peer (efrit-sync-share--snapshot-frame share site)))))))))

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
      (efrit-sync-host--send peer (efrit-sync-share--snapshot-frame share site)))))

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
             (buffer (generate-new-buffer (format "*shared %s*" name))))
        (when (gethash name efrit-sync-share--shares)
          (efrit-sync-share--end (gethash name efrit-sync-share--shares) "shared again"))
        (with-current-buffer buffer
          (efrit-sync-share--set-mode mode)
          (setq efrit-sync-share--name name
                efrit-sync-share--role 'relay
                efrit-sync-share--site 0)
          (efrit-crdt-attach-empty 0)
          (efrit-crdt-load runs)
          (setq efrit-crdt-op-function #'efrit-sync-share--host-local-op)
          (efrit-sync-share--install-cursor-hooks)
          (add-hook 'kill-buffer-hook #'efrit-sync-share--buffer-killed nil t))
        (let ((share (efrit-sync-share--make :name name :buffer buffer :owner peer)))
          (puthash name share efrit-sync-share--shares)
          ;; the owner is site 1, subscribed at once
          (puthash peer 1 (efrit-sync-share-sites share))
          (setf (efrit-sync-share-next-site share) 2)
          (efrit-sync-host--send peer (efrit-sync-host--reply frame "ok" "buffer" name "site" 1))
          (efrit-publish 'share-started `((:name . ,name) (:owner . ,(efrit-sync-host--peer-name peer))))
          (message "efrit-sync: %s shares %s (buffer %s)" (efrit-sync-host--peer-name peer) raw (buffer-name buffer))))))))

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
  (maphash (lambda (_name share) (efrit-sync-share--peer-leaves share peer))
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
  (when (timerp efrit-sync-share--cursor-timer) (cancel-timer efrit-sync-share--cursor-timer))
  (setq efrit-sync-share--cursor-timer nil))

(defun efrit-sync-share--maybe-send-cursor ()
  (when (and efrit-sync-share--name (not efrit-sync-share--cursor-timer))
    (setq efrit-sync-share--cursor-timer
          (run-with-timer efrit-sync-share-cursor-seconds nil #'efrit-sync-share--send-cursor (current-buffer)))))

(defun efrit-sync-share--send-cursor (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq efrit-sync-share--cursor-timer nil)
      (when efrit-sync-share--name
        (let* ((pt (point))
               (mk (and (use-region-p) (mark)))
               (now (cons pt mk)))
          (unless (equal now efrit-sync-share--last-cursor)
            (setq efrit-sync-share--last-cursor now)
            (let ((point-id (efrit-sync-share--id-or-end pt))
                  (mark-id (and mk (efrit-sync-share--id-or-end mk))))
              (pcase efrit-sync-share--role
                ((or 'host 'relay)
                 (when-let* ((share (gethash efrit-sync-share--name efrit-sync-share--shares)))
                   (efrit-sync-share--fan-out share (efrit-sync-wire-frame "buf.cursor" "buffer" efrit-sync-share--name
                                                                           "site" 0 "point" point-id
                                                                           "mark" (or mark-id :null)))))
                ('peer
                 (when (and efrit-sync-share--link (eq (efrit-sync-link-state efrit-sync-share--link) 'ready))
                   (efrit-sync-peer--send efrit-sync-share--link
                                          (efrit-sync-wire-frame "buffer.cursor" "buffer" efrit-sync-share--name
                                                                 "point" point-id "mark" (or mark-id :null)))))))))))))

(defun efrit-sync-share--id-or-end (pos)
  "POS as an id on the wire: the character's id, or \"end\" past the last one."
  (or (efrit-crdt-id-at pos) "end"))

(defun efrit-sync-share--pos-of-wire-id (id)
  (cond ((or (null id) (eq id :null)) nil)
        ((equal id "end") (point-max))
        ((or (vectorp id) (listp id)) (car (efrit-crdt-position-of (vconcat id))))
        (t nil)))

(defun efrit-sync-share--show-cursor (site label point-id mark-id)
  "Draw SITE's point and region (ids from the wire) as overlays labelled LABEL."
  (let ((pos (efrit-sync-share--pos-of-wire-id point-id))
        (mark (efrit-sync-share--pos-of-wire-id mark-id)))
    (if (null pos)
        (efrit-sync-share--drop-cursor site)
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
          (move-overlay rov 1 1))))))

(defun efrit-sync-share--drop-cursor (site)
  (when-let* ((entry (alist-get site efrit-sync-share--cursors)))
    (delete-overlay (nth 1 entry)) (delete-overlay (nth 2 entry))
    (setf (alist-get site efrit-sync-share--cursors nil 'remove) nil)))

(defun efrit-sync-share--clear-cursors ()
  (dolist (e efrit-sync-share--cursors)
    (delete-overlay (nth 1 (cdr e))) (delete-overlay (nth 2 (cdr e))))
  (setq efrit-sync-share--cursors nil))

(defun efrit-sync-share-cursors ()
  "The other devices' cursors in this replica: a list of (LABEL . POSITION)."
  (mapcar (lambda (e) (cons (nth 0 (cdr e)) (overlay-start (nth 1 (cdr e))))) efrit-sync-share--cursors))

;;;; Peer side: replicas

(defvar efrit-sync-share--replicas (make-hash-table :test 'equal)
  "(LINK . BUFFER-NAME) → replica buffer; the link object, two links may share a name.")

(defvar-local efrit-sync-share--site-labels nil
  "Site → label, from the host's snapshot and `buf.sites'.")

(defun efrit-sync-share--set-mode (name)
  "Enter the major mode named NAME when it is allowed; else fundamental."
  (let ((sym (and (stringp name) (intern-soft name))))
    (if (and sym (memq sym efrit-sync-share-modes) (fboundp sym))
        (condition-case err (funcall sym)
          (error (efrit-log 'warn "efrit-sync: %s failed in a replica: %s" sym (error-message-string err))
                 (fundamental-mode)))
      (fundamental-mode))))

(defun efrit-sync-share--replica-key (link name)
  (cons link name))

(defun efrit-sync-share--replica (link name)
  (let ((buf (gethash (efrit-sync-share--replica-key link name) efrit-sync-share--replicas)))
    (and (buffer-live-p buf) buf)))

;;;###autoload
(defun efrit-sync-buffers (link)
  "List the buffers the host of LINK shares, in the echo area and as the return value."
  (interactive (list (efrit-sync-share--read-link)))
  (efrit-sync-link-request
   link (efrit-sync-wire-frame "buffer.list")
   (lambda (reply)
     (if (not (equal (efrit-sync-wire-type reply) "ok"))
         (message "efrit-sync: %s: %s" (efrit-sync-link-name link)
                  (or (efrit-sync-wire-get reply "scope") (efrit-sync-wire-get reply "reason")))
       (let ((buffers (append (efrit-sync-wire-get reply "buffers") nil)))
         (if (null buffers)
             (message "efrit-sync: %s shares no buffers" (efrit-sync-link-name link))
           (message "efrit-sync: %s shares %s" (efrit-sync-link-name link)
                    (mapconcat (lambda (b) (format "%s (%s, %d devices)" (alist-get 'name b) (alist-get 'mode b)
                                                   (alist-get 'devices b)))
                               buffers ", "))))))))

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
          (add-hook 'kill-buffer-hook #'efrit-sync-share--replica-killed nil t))
        (efrit-sync-link-request
         link (efrit-sync-wire-frame "buffer.subscribe" "buffer" name)
         (lambda (reply)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (if (equal (efrit-sync-wire-type reply) "ok")
                   (setq efrit-sync-share--site (efrit-sync-wire-get reply "site"))
                 (let ((inhibit-read-only t))
                   (insert (format "the host refused: %s\n"
                                   (or (efrit-sync-wire-get reply "scope") (efrit-sync-wire-get reply "reason"))))))))))
        (pop-to-buffer buf)
        buf))))

(defun efrit-sync-share--replica-killed ()
  (when (and efrit-sync-share--link efrit-sync-share--name)
    (remhash (efrit-sync-share--replica-key efrit-sync-share--link efrit-sync-share--name) efrit-sync-share--replicas)
    (when (eq (efrit-sync-link-state efrit-sync-share--link) 'ready)
      (ignore-errors
        (efrit-sync-peer--send efrit-sync-share--link
                               (efrit-sync-wire-frame "buffer.unsubscribe" "buffer" efrit-sync-share--name))))))

(defun efrit-sync-share--peer-local-op (op)
  "The user typed in a replica: the op goes to the host."
  (cond
   ((equal (cdr (assoc "op" op)) "desync")
    (efrit-sync-share--ask-resync (cdr (assoc "why" op))))
   ((not (member "buffer:write" (efrit-sync-link-scopes efrit-sync-share--link)))
    ;; typed without the scope (the buffer should have been read-only): take it back
    (efrit-sync-share--ask-resync "no buffer:write scope")
    (message "efrit-sync: this device may read %s, not edit it" efrit-sync-share--name))
   ((eq (efrit-sync-link-state efrit-sync-share--link) 'ready)
    ;; the host's command is "buffer.op"; it fans the op out as "buf.op"
    (efrit-sync-peer--send efrit-sync-share--link
                           (efrit-sync-wire-frame "buffer.op" "buffer" efrit-sync-share--name
                                                  "op" (cdr (assoc "op" op)) "id" (cdr (assoc "id" op))
                                                  "ids" (cdr (assoc "ids" op)) "text" (cdr (assoc "text" op))
                                                  "hint" (cdr (assoc "hint" op)))))
   (t (message "efrit-sync: not connected; %s is stale" efrit-sync-share--name))))

(defun efrit-sync-share--ask-resync (why)
  (efrit-log 'warn "efrit-sync: replica %s needs a re-sync (%s)" efrit-sync-share--name why)
  (when (eq (efrit-sync-link-state efrit-sync-share--link) 'ready)
    (setq buffer-read-only t)
    (efrit-sync-peer--send efrit-sync-share--link (efrit-sync-wire-frame "buffer.resync" "buffer" efrit-sync-share--name))))

(defun efrit-sync-share--on-frame (link frame)
  "Handle the shared-buffer frames from the host; non-nil when FRAME was one."
  (let ((type (efrit-sync-wire-type frame)))
    (when (member type '("buf.snapshot" "buf.op" "buf.cursor" "buf.digest" "buf.reject" "buf.unshared" "buf.sites"))
      (when-let* ((buf (efrit-sync-share--replica link (efrit-sync-wire-get frame "buffer"))))
        (with-current-buffer buf
          (pcase type
            ("buf.snapshot" (efrit-sync-share--load-snapshot frame))
            ("buf.op"
             (unless (eql (efrit-sync-wire-get frame "site") efrit-sync-share--site)
               (condition-case err
                   (efrit-crdt-apply (efrit-sync-share--op-of-frame frame))
                 (error (efrit-sync-share--ask-resync (error-message-string err))))))
            ("buf.cursor"
             (let ((site (efrit-sync-wire-get frame "site")))
               (efrit-sync-share--show-cursor site (or (alist-get site efrit-sync-share--site-labels) (format "site %s" site))
                                              (efrit-sync-wire-get frame "point") (efrit-sync-wire-get frame "mark"))))
            ("buf.digest"
             (unless (equal (efrit-sync-wire-get frame "digest") (efrit-crdt-digest))
               (efrit-sync-share--ask-resync "digest differs")))
            ("buf.reject" (efrit-log 'warn "efrit-sync: host rejected an op on %s: %s" efrit-sync-share--name
                                     (efrit-sync-wire-get frame "reason")))
            ("buf.sites" (efrit-sync-share--take-sites (efrit-sync-wire-get frame "sites")))
            ("buf.unshared"
             (efrit-crdt-detach)
             (efrit-sync-share--remove-cursor-hooks)
             (efrit-sync-share--clear-cursors)
             (setq buffer-read-only t)
             (message "efrit-sync: %s is no longer shared (%s)" efrit-sync-share--name (efrit-sync-wire-get frame "reason"))))))
      t)))

(defun efrit-sync-share--take-sites (sites)
  (setq efrit-sync-share--site-labels
        (mapcar (lambda (s) (let ((s (append s nil))) (cons (nth 0 s) (nth 1 s)))) (append sites nil))))

(defun efrit-sync-share--load-snapshot (frame)
  "The host's whole buffer: text, ids, mode, labels; the replica is editable after."
  (let ((site (efrit-sync-wire-get frame "site"))
        (writable (member "buffer:write" (efrit-sync-link-scopes efrit-sync-share--link))))
    (when (numberp site) (setq efrit-sync-share--site site))
    (efrit-sync-share--take-sites (efrit-sync-wire-get frame "sites"))
    (let ((inhibit-read-only t))
      (when (efrit-crdt-attached-p) (efrit-crdt-detach))
      (efrit-sync-share--clear-cursors)
      (efrit-sync-share--set-mode (efrit-sync-wire-get frame "mode"))
      ;; the mode change reset the locals the mode does not know; ours survive
      ;; because they are set again here
      (efrit-crdt-attach-empty efrit-sync-share--site)
      (efrit-crdt-load (efrit-sync-wire-get frame "runs"))
      (setq efrit-crdt-op-function #'efrit-sync-share--peer-local-op)
      (efrit-sync-share--install-cursor-hooks)
      (set-buffer-modified-p nil))
    (setq buffer-read-only (not writable))
    (unless (equal (efrit-sync-wire-get frame "digest") (efrit-crdt-digest))
      (efrit-log 'warn "efrit-sync: snapshot of %s does not match its digest" efrit-sync-share--name))
    (setq mode-line-process (format ":%s%s" (efrit-sync-link-name efrit-sync-share--link) (if writable "" " read-only")))
    (force-mode-line-update)))

(add-hook 'efrit-sync-peer-frame-functions #'efrit-sync-share--on-frame)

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
      (let ((runs (efrit-crdt-dump))
            (raw (buffer-name buffer)))
        (efrit-sync-link-request
         link (efrit-sync-wire-frame "buffer.share" "name" raw "mode" (symbol-name major-mode) "runs" runs)
         (lambda (reply)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (if (not (equal (efrit-sync-wire-type reply) "ok"))
                   (progn (efrit-crdt-detach)
                          (message "efrit-sync: %s refused the share: %s" (efrit-sync-link-name link)
                                   (or (efrit-sync-wire-get reply "scope") (efrit-sync-wire-get reply "reason"))))
                 (let ((name (efrit-sync-wire-get reply "buffer")))
                   (setq efrit-sync-share--name name
                         efrit-sync-share--role 'peer
                         efrit-sync-share--link link
                         efrit-sync-share--site (efrit-sync-wire-get reply "site")
                         efrit-crdt-op-function #'efrit-sync-share--peer-local-op)
                   (puthash (efrit-sync-share--replica-key link name) buffer efrit-sync-share--replicas)
                   (efrit-sync-share--install-cursor-hooks)
                   (add-hook 'kill-buffer-hook #'efrit-sync-share--replica-killed nil t)
                   (setq mode-line-process (format ":shared→%s" (efrit-sync-link-name link)))
                   (message "efrit-sync: %s shared with %s as %s" raw (efrit-sync-link-name link) name))))))))
      buffer)))

(provide 'efrit-sync-share)

;;; efrit-sync-share.el ends here
