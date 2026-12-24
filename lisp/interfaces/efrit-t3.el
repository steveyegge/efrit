;;; efrit-t3.el --- Watch and approve T3 Code threads from Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.29.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, comm

;;; Commentary:

;; T3 Code (t3code) runs agents on an environment server and shows
;; them in its web, desktop and mobile apps.  This file makes Emacs
;; one more of its clients: the thread list, a thread's transcript as
;; it happens, the agent's approval requests as rows with a button per
;; answer, your own messages into the thread, and an interrupt.  The
;; server does the work; efrit-t3 renders projections and sends
;; commands, through `efrit-t3-rpc'.
;;
;; The thread buffer is an `efrit-agent-mode' buffer, like a sync
;; peer's: T3's turn items map onto the transcript's own shapes (a ❯
;; user line, Markdown answer text, a tool row with its output, a
;; question with option buttons), so folds, links, the menu and the
;; keys are the ones you know.  There is no efrit session behind it:
;; RET sends `message.dispatch' to the server, C-c C-k sends
;; `run.interrupt', an approval button sends `runtime-request.respond'.
;;
;; State is the server's: the snapshot is a projection, events are
;; upserts by id; this side keeps the projection, re-derives what to
;; draw, and remembers the last sequence for a resume.  Approvals are
;; `runtimeRequests' with status pending; their question text lives on
;; the matching `approval_request' turn item.
;;
;; What you may do is the pairing's scopes (orchestration:read to
;; watch, orchestration:operate to answer and send); the server
;; refuses the rest with an error the buffer shows.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(require 'url-parse)
(require 'efrit-log)
(require 'efrit-t3-rpc)
;; the buffer primitives and the `efrit-agent--with-render' macro; the
;; rest of the agent UI loads when the first thread buffer opens
(require 'efrit-agent-core)

(declare-function efrit-agent-mode "efrit-agent")
(declare-function efrit-agent--set-input-prompt "efrit-agent-input" (text))
(declare-function efrit-agent--add-user-message "efrit-agent-render" (text &optional kind))
(declare-function efrit-agent--add-tool-call "efrit-agent-tools" (tool-name &optional input))
(declare-function efrit-agent--update-tool-result "efrit-agent-tools" (tool-id result success-p &optional elapsed))
(declare-function efrit-markdown-render-string "efrit-markdown" (text))
(declare-function widget-create "wid-edit")
(defvar efrit-agent-option-widget-map)
(defvar efrit-agent--repl-session)
(defvar efrit-agent-input-prompt-function)
(defvar efrit-agent-settings-link-label-function)
(defvar efrit-agent-settings-link-menu-function)
(defvar efrit-agent-settings-remote-meta-function)

(defconst efrit-t3-decisions '("accept" "acceptForSession" "acceptAlways" "decline" "cancel")
  "The decisions `runtime-request.respond' takes.")

(defconst efrit-t3--live-run-statuses '("preparing" "queued" "starting" "running" "waiting")
  "Run statuses that mean the run is not over.")

(defconst efrit-t3--settled-item-statuses '("completed" "failed" "cancelled" "interrupted" "rolled_back")
  "Turn item statuses after which its output is final.")

;; thread buffer state (defined with the thread buffer below; the
;; connection code reaches them first)
(defvar-local efrit-t3--env nil
  "The environment this thread buffer belongs to.")
(defvar-local efrit-t3--thread-id nil)
(defvar-local efrit-t3--subscription nil
  "The subscribeThread request id while this buffer is live on the server.")
(defvar-local efrit-t3--list-env nil
  "In the thread list: its environment.")

;;;; Environments (connections)

(cl-defstruct (efrit-t3-env (:constructor efrit-t3-env--make))
  "One T3 environment this Emacs is connected to."
  base-url rpc
  (state 'connecting)
  shell-id                                   ; the subscribeShell request id
  (threads (make-hash-table :test 'equal))   ; thread id → shell row alist
  (projects (make-hash-table :test 'equal))  ; project id → project alist
  (buffers (make-hash-table :test 'equal))   ; thread id → thread buffer
  list-buffer)

(defvar efrit-t3--envs nil
  "Connected environments, newest first.")

(defun efrit-t3-envs ()
  "The environments whose connection is up."
  (cl-remove-if-not (lambda (e) (eq (efrit-t3-env-state e) 'ready)) efrit-t3--envs))

(defun efrit-t3--env-by-url (url)
  (cl-find url efrit-t3--envs :key #'efrit-t3-env-base-url :test #'equal))

(defun efrit-t3-env-host (env)
  "ENV's host name, for labels."
  (or (url-host (url-generic-parse-url (efrit-t3-env-base-url env))) (efrit-t3-env-base-url env)))

;;;###autoload
(defun efrit-t3-connect (url &optional pairing)
  "Connect to the T3 environment at URL (http://host:port or https://…).
With PAIRING (a pairing URL or its token; prompted with a prefix
argument, or when nothing is saved for URL) this Emacs pairs first and
keeps the access token under `efrit-data-directory'/t3/.  Then the
thread list opens (`efrit-t3-threads')."
  (interactive
   (let* ((raw (string-trim (read-string "T3 environment URL (or a pairing URL): ")))
          (base (or (efrit-t3-base-url-of raw) raw))
          (pair (or (and (string-match-p "token=" raw) raw)
                    (and (or current-prefix-arg (not (efrit-t3-credential base)))
                         (read-string "Pairing URL or token: ")))))
     (list base pair)))
  (let* ((base (string-remove-suffix "/" url))
         (env (or (efrit-t3--env-by-url base)
                  (let ((e (efrit-t3-env--make :base-url base)))
                    (push e efrit-t3--envs)
                    e))))
    (setf (efrit-t3-env-state env) 'connecting)
    (efrit-t3--close-previous-rpc env)
    (message "efrit-t3: connecting to %s…" base)
    (efrit-t3-rpc-connect-with-credential
     base :pairing pairing
     :on-open (lambda (rpc)
                (setf (efrit-t3-env-rpc env) rpc
                      (efrit-t3-env-state env) 'ready)
                (efrit-t3--subscribe-shell env)
                (message "efrit-t3: connected to %s" base)
                (efrit-t3-threads env))
     :on-close (lambda (rpc code reason)
                 (efrit-t3--on-closed env code reason rpc)))
    env))

(defvar efrit-t3--discarded-rpcs nil
  "Open rpc sessions `efrit-t3--close-previous-rpc' closed on purpose.
Their close is still to come and is not news; `efrit-t3--on-closed'
drops each one as its close arrives.")

(defun efrit-t3--close-previous-rpc (env)
  "Connecting ENV again: close the rpc it has, and forget it first.
Forgotten before the close, so its `on-close' (which may run after
the new socket opened) is not taken for the current connection's.
An open one is also remembered in `efrit-t3--discarded-rpcs', since
its close arrives while ENV is `connecting' with no rpc, which is
otherwise the shape of a connect that failed."
  (when-let* ((old (efrit-t3-env-rpc env)))
    (setf (efrit-t3-env-rpc env) nil)
    (when (efrit-t3-rpc-open-p old)
      (push old efrit-t3--discarded-rpcs))
    (ignore-errors (efrit-t3-rpc-close old))))

(defun efrit-t3--on-closed (env code reason &optional rpc)
  "The connection to ENV ended with CODE and REASON: tell every buffer.
RPC is the session that closed; one that is not ENV's current one (an
earlier connection, or one `efrit-t3--close-previous-rpc' discarded)
is ignored.  A nil RPC is a bootstrap failure, before any session
existed.  An RPC that never opened (a refused or unreachable host, a
handshake that failed or timed out) never became ENV's: while ENV is
still `connecting' with no rpc, its close is the outcome of this
connect and ends the wait."
  (cond
   ((and rpc (memq rpc efrit-t3--discarded-rpcs))
    (setq efrit-t3--discarded-rpcs (delq rpc efrit-t3--discarded-rpcs)))
   ((or (null rpc)
        (eq rpc (efrit-t3-env-rpc env))
        (and (null (efrit-t3-env-rpc env))
             (eq (efrit-t3-env-state env) 'connecting)))
    (efrit-t3--mark-closed env code reason))))

(defun efrit-t3--mark-closed (env code reason)
  (setf (efrit-t3-env-state env) 'closed)
  (let ((why (or reason (and code (format "closed (%d)" code)) "closed")))
    (message "efrit-t3: %s: %s" (efrit-t3-env-base-url env) why)
    (maphash (lambda (_id buf)
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (setq efrit-t3--subscription nil)
                   (efrit-t3--note (format "connection closed: %s" why) 'warning)
                   (efrit-agent--set-input-prompt (efrit-t3--prompt-text)))))
             (efrit-t3-env-buffers env))
    (efrit-t3--refresh-list env)))

;;;###autoload
(defun efrit-t3-disconnect (env)
  "Close the connection to ENV."
  (interactive (list (efrit-t3--read-env)))
  (when-let* ((rpc (efrit-t3-env-rpc env)))
    (efrit-t3-rpc-close rpc))
  (setf (efrit-t3-env-state env) 'closed))

(defun efrit-t3-reconnect (env)
  "Connect ENV again with its saved token; open thread buffers resume."
  (interactive (list (or (and efrit-t3--env (not (eq (efrit-t3-env-state efrit-t3--env) 'ready)) efrit-t3--env)
                         (and efrit-t3--list-env (not (eq (efrit-t3-env-state efrit-t3--list-env) 'ready)) efrit-t3--list-env)
                         (efrit-t3--read-env t))))
  (setf (efrit-t3-env-state env) 'connecting)
  (efrit-t3--close-previous-rpc env)
  (efrit-t3-rpc-connect-with-credential
   (efrit-t3-env-base-url env)
   :on-open (lambda (rpc)
              (setf (efrit-t3-env-rpc env) rpc
                    (efrit-t3-env-state env) 'ready)
              (efrit-t3--subscribe-shell env)
              (maphash (lambda (_id buf)
                         (when (buffer-live-p buf)
                           (with-current-buffer buf
                             (efrit-t3--note "connected again; resuming")
                             (efrit-agent--set-input-prompt (efrit-t3--prompt-text))
                             (efrit-t3--subscribe-thread buf))))
                       (efrit-t3-env-buffers env))
              (message "efrit-t3: connected to %s" (efrit-t3-env-base-url env)))
   :on-close (lambda (rpc code reason) (efrit-t3--on-closed env code reason rpc))))

(defun efrit-t3--read-env (&optional any)
  "An environment: the one connected, or a choice.  ANY: closed ones too."
  (let ((envs (if any efrit-t3--envs (efrit-t3-envs))))
    (cond ((null envs) (user-error "efrit-t3: not connected; M-x efrit-t3-connect"))
          ((cdr envs) (efrit-t3--env-by-url (completing-read "Environment: " (mapcar #'efrit-t3-env-base-url envs) nil t)))
          (t (car envs)))))

;;;; The shell: thread list

(defun efrit-t3--subscribe-shell (env)
  (setf (efrit-t3-env-shell-id env)
        (efrit-t3-rpc-subscribe
         (efrit-t3-env-rpc env) "orchestration.subscribeShell" nil
         (lambda (item) (efrit-t3--on-shell-item env item))
         (lambda (_v err) (when err (efrit-log 'warn "t3 shell subscription ended: %s" err))))))

(defun efrit-t3--null-p (v)
  (or (null v) (eq v :null)))

(defun efrit-t3--on-shell-item (env item)
  (pcase (alist-get 'kind item)
    ("snapshot"
     (let ((snap (alist-get 'snapshot item)))
       (clrhash (efrit-t3-env-threads env))
       (clrhash (efrit-t3-env-projects env))
       (dolist (p (alist-get 'projects snap)) (puthash (alist-get 'id p) p (efrit-t3-env-projects env)))
       (dolist (th (alist-get 'threads snap)) (puthash (alist-get 'id th) th (efrit-t3-env-threads env)))
       (efrit-t3--refresh-list env)))
    ("snapshot-required"
     (efrit-t3-rpc-unsubscribe (efrit-t3-env-rpc env) (efrit-t3-env-shell-id env))
     (efrit-t3--subscribe-shell env))
    ("thread.updated"
     (let* ((th (alist-get 'thread item)) (id (alist-get 'id th)))
       (if (equal (alist-get 'location item) "archive")
           (remhash id (efrit-t3-env-threads env))
         (puthash id th (efrit-t3-env-threads env)))
       (when-let* ((buf (gethash id (efrit-t3-env-buffers env))))
         (when (buffer-live-p buf)
           (with-current-buffer buf (efrit-t3--apply-shell-row th)))))
     (efrit-t3--refresh-list env))
    ("thread.removed"
     (remhash (alist-get 'threadId item) (efrit-t3-env-threads env))
     (efrit-t3--refresh-list env))
    ("project.updated"
     (let ((p (alist-get 'project item)))
       (puthash (alist-get 'id p) p (efrit-t3-env-projects env)))
     (efrit-t3--refresh-list env))
    ("project.removed"
     (remhash (alist-get 'projectId item) (efrit-t3-env-projects env))
     (efrit-t3--refresh-list env))
    ("synchronized" nil)))

(defun efrit-t3--row-pending (thread)
  "Shell row THREAD's pending runtime request, or nil."
  (let ((p (alist-get 'pendingRuntimeRequest thread)))
    (and (not (efrit-t3--null-p p)) p)))

(defun efrit-t3--status-text (thread)
  "The status word of shell row THREAD, with its pending request."
  (let ((status (or (efrit-t3--text thread 'status) "idle"))
        (pending (efrit-t3--row-pending thread)))
    (if pending
        (propertize (format "⛨ %s" (or (alist-get 'kind pending) "approval")) 'face 'warning)
      (propertize status 'face (pcase status
                                 ((or "running" "starting" "preparing") 'success)
                                 ("waiting" 'warning)
                                 ("failed" 'error)
                                 (_ 'shadow))))))

(defvar efrit-t3-threads-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'efrit-t3-threads-open)
    (define-key map (kbd "o") #'efrit-t3-threads-open)
    (define-key map (kbd "g") #'efrit-t3-threads-refresh)
    (define-key map (kbd "R") #'efrit-t3-reconnect)
    map))

(define-derived-mode efrit-t3-threads-mode tabulated-list-mode "efrit-t3"
  "The threads of a T3 environment.  RET opens one."
  (setq tabulated-list-format [("" 2 nil) ("Title" 44 t) ("Project" 18 t) ("Status" 18 t) ("Id" 24 t)]
        tabulated-list-padding 1)
  (tabulated-list-init-header))

(defun efrit-t3--list-entries (env)
  (let ((rows nil))
    (maphash
     (lambda (id th)
       (let* ((project (gethash (alist-get 'projectId th) (efrit-t3-env-projects env)))
              (pending (efrit-t3--row-pending th))
              (open (gethash id (efrit-t3-env-buffers env))))
         ;; JSON null arrives as `:null': a `tabulated-list' cell must be a string
         (push (list id (vector (cond (pending "⛨") ((and open (buffer-live-p open)) "●") (t ""))
                                (or (efrit-t3--text th 'title) "(untitled)")
                                (or (and project (efrit-t3--text project 'title)) (efrit-t3--text th 'projectId) "")
                                (efrit-t3--status-text th)
                                id))
               rows)))
     (efrit-t3-env-threads env))
    ;; pending approvals first, then by title
    (sort rows (lambda (a b)
                 (let ((pa (equal "⛨" (aref (cadr a) 0))) (pb (equal "⛨" (aref (cadr b) 0))))
                   (cond ((and pa (not pb)) t)
                         ((and pb (not pa)) nil)
                         (t (string< (aref (cadr a) 1) (aref (cadr b) 1)))))))))

;;;###autoload
(defun efrit-t3-threads (&optional env)
  "Show ENV's threads (default the one environment, or ask)."
  (interactive (list (efrit-t3--read-env)))
  (let ((buf (or (and (buffer-live-p (efrit-t3-env-list-buffer env)) (efrit-t3-env-list-buffer env))
                 (setf (efrit-t3-env-list-buffer env)
                       (generate-new-buffer (format "*efrit-t3 %s*" (efrit-t3-env-host env)))))))
    (with-current-buffer buf
      (unless (derived-mode-p 'efrit-t3-threads-mode) (efrit-t3-threads-mode))
      (setq efrit-t3--list-env env)
      (efrit-t3--refresh-list env))
    (pop-to-buffer buf)
    buf))

(defun efrit-t3--refresh-list (env)
  (when-let* ((buf (efrit-t3-env-list-buffer env)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq tabulated-list-entries (efrit-t3--list-entries env))
        (setq mode-line-process (if (eq (efrit-t3-env-state env) 'ready) nil ":closed"))
        (tabulated-list-print t)))))

(defun efrit-t3-threads-refresh ()
  "Redraw the list from the shell state (the subscription keeps it current)."
  (interactive)
  (when efrit-t3--list-env (efrit-t3--refresh-list efrit-t3--list-env)))

(defun efrit-t3-threads-open ()
  "Open the thread at point."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (unless id (user-error "No thread on this line"))
    (efrit-t3-open-thread efrit-t3--list-env id)))

;;;; A thread buffer

(defvar-local efrit-t3--sequence nil
  "The last event sequence applied; `afterSequence' on a resume.")
(defvar-local efrit-t3--items nil
  "Turn items by id (hash), as last seen.")
(defvar-local efrit-t3--requests nil
  "Runtime requests by id (hash).")
(defvar-local efrit-t3--runs nil
  "Runs by id (hash).")
(defvar-local efrit-t3--drawn nil
  "Item id → what was drawn for it: (TOOL-ID) for tool rows, (START . END) markers for others.")
(defvar-local efrit-t3--thread nil
  "The thread's record: the shell row's fields, then the projection's thread.
Both carry title, runtime mode and branch; the shell row adds the
model selection and status.  Whichever arrived says it first.")
(defvar-local efrit-t3--projection-thread nil
  "The `thread' record of the last projection, behind the shell row.")

(defun efrit-t3-open-thread (env thread-id)
  "Open THREAD-ID of ENV in its buffer, subscribing when new."
  (let ((buf (gethash thread-id (efrit-t3-env-buffers env))))
    (unless (buffer-live-p buf)
      (setq buf (efrit-t3--make-thread-buffer env thread-id))
      (puthash thread-id buf (efrit-t3-env-buffers env))
      (efrit-t3--subscribe-thread buf)
      (efrit-t3--refresh-list env))
    (pop-to-buffer buf)
    buf))

(defun efrit-t3--make-thread-buffer (env thread-id)
  (require 'efrit-agent)
  (let* ((row (gethash thread-id (efrit-t3-env-threads env)))
         (title (or (and row (efrit-t3--text row 'title)) thread-id))
         (buf (generate-new-buffer (format "*efrit[t3:%s]*" (truncate-string-to-width title 32 nil nil "…")))))
    (with-current-buffer buf
      (efrit-agent-mode)
      (setq efrit-agent--session-id (format "t3:%s" thread-id)
            efrit-agent--repl-session nil
            efrit-t3--env env
            efrit-t3--thread-id thread-id
            efrit-t3--thread row
            efrit-t3--items (make-hash-table :test 'equal)
            efrit-t3--requests (make-hash-table :test 'equal)
            efrit-t3--runs (make-hash-table :test 'equal)
            efrit-t3--drawn (make-hash-table :test 'equal))
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (efrit-t3-thread-mode 1)
      (setq efrit-agent-input-prompt-function #'efrit-t3--prompt-text
            efrit-agent-settings-link-label-function #'efrit-t3--header-label
            efrit-agent-settings-link-menu-function #'efrit-t3--link-menu
            efrit-agent-settings-remote-meta-function #'efrit-t3--meta)
      (efrit-agent--set-input-prompt (efrit-t3--prompt-text))
      (add-hook 'kill-buffer-hook #'efrit-t3--thread-buffer-killed nil t))
    buf))

(defun efrit-t3--thread-buffer-killed ()
  (when (and efrit-t3--env efrit-t3--subscription (efrit-t3-env-rpc efrit-t3--env))
    (ignore-errors (efrit-t3-rpc-unsubscribe (efrit-t3-env-rpc efrit-t3--env) efrit-t3--subscription)))
  (when efrit-t3--env
    (remhash efrit-t3--thread-id (efrit-t3-env-buffers efrit-t3--env))
    (efrit-t3--refresh-list efrit-t3--env)))

(defun efrit-t3--connected-p ()
  (and efrit-t3--env (eq (efrit-t3-env-state efrit-t3--env) 'ready)))

(defun efrit-t3--prompt-text ()
  (if (not (efrit-t3--connected-p))
      "disconnected "
    (format "t3 %s> " (truncate-string-to-width
                       (or (efrit-t3--field 'title) efrit-t3--thread-id "")
                       20 nil nil "…"))))

(defun efrit-t3--header-label ()
  (when efrit-t3--env
    (propertize (format "⇄ t3 %s" (efrit-t3-env-host efrit-t3--env))
                'help-echo (format "a T3 Code thread on %s\nmouse-1: the connection's menu"
                                   (efrit-t3-env-base-url efrit-t3--env)))))

(defun efrit-t3--link-menu ()
  (let ((menu (make-sparse-keymap "T3 Code")) (env efrit-t3--env))
    (define-key menu [disconnect] `(menu-item "   disconnect" (lambda () (interactive) (efrit-t3-disconnect ,env))))
    (define-key menu [reconnect] `(menu-item "   connect again" (lambda () (interactive) (efrit-t3-reconnect ,env))
                                             :enable ,(not (eq (efrit-t3-env-state env) 'ready))))
    (define-key menu [threads] `(menu-item "   the thread list" (lambda () (interactive) (efrit-t3-threads ,env))))
    (define-key menu [sep] '(menu-item "--"))
    (define-key menu [what] `(menu-item ,(format "⇄ %s · %s" (efrit-t3-env-base-url env) (efrit-t3-env-state env))
                                        ignore :enable nil))
    menu))

(defun efrit-t3--meta ()
  "What the header's model/approval/folder buttons show for a T3 thread."
  (let ((selection (efrit-t3--field 'modelSelection)))
    (list (cons 'model (or (and (listp selection) (alist-get 'model selection))
                           (and (stringp selection) selection)
                           "t3"))
          (cons 'approval (or (efrit-t3--field 'runtimeMode) "t3"))
          (cons 'directory (or (efrit-t3--field 'branch) ""))
          (cons 'status (symbol-name efrit-agent--status))
          (cons 'title (or (efrit-t3--field 'title) efrit-t3--thread-id)))))

(defun efrit-t3--apply-shell-row (row)
  "A fresh shell ROW for this thread: title, model, mode, status."
  (setq efrit-t3--thread row)
  (efrit-agent--set-input-prompt (efrit-t3--prompt-text))
  (force-mode-line-update))

(defun efrit-t3--note (text &optional face)
  (efrit-agent--append-to-conversation
   (propertize (concat "  ⇄ " text "\n") 'face (or face 'shadow)) '(efrit-type sync-note)))

;;;; Subscription and state

(defun efrit-t3--subscribe-thread (buf)
  (with-current-buffer buf
    (let* ((env efrit-t3--env) (id efrit-t3--thread-id) (after efrit-t3--sequence)
           (rpc (efrit-t3-env-rpc env)))
      (setq efrit-t3--subscription
            (efrit-t3-rpc-subscribe
             rpc "orchestration.subscribeThread"
             (append `((threadId . ,id)) (when after `((afterSequence . ,after))))
             (lambda (item)
               (when (buffer-live-p buf)
                 (with-current-buffer buf (efrit-t3--on-thread-item item))))
             (lambda (_v err)
               ;; the end of a subscription on an earlier connection
               ;; (closed by a reconnect) says nothing about this one
               (when (and (buffer-live-p buf) (eq rpc (efrit-t3-env-rpc env)))
                 (with-current-buffer buf
                   (setq efrit-t3--subscription nil)
                   (when err (efrit-t3--note (format "subscription ended: %s" err) 'warning))))))))))

(defun efrit-t3--on-thread-item (item)
  (pcase (alist-get 'kind item)
    ("snapshot"
     (setq efrit-t3--sequence (alist-get 'snapshotSequence item))
     (efrit-t3--apply-projection (alist-get 'projection item)))
    ("event"
     (setq efrit-t3--sequence (alist-get 'sequence item))
     (efrit-t3--apply-event (alist-get 'event item)))
    ("synchronized"
     (efrit-t3--note "synchronized with the server"))))

(defun efrit-t3--field (key)
  "KEY of this thread: the shell row's value, else the projection's."
  (let ((v (alist-get key efrit-t3--thread)))
    (if (efrit-t3--null-p v)
        (let ((p (alist-get key efrit-t3--projection-thread)))
          (if (efrit-t3--null-p p) nil p))
      v)))

(defun efrit-t3--apply-projection (projection)
  "Take PROJECTION as the whole state and draw it from the top."
  (setq efrit-t3--projection-thread (alist-get 'thread projection))
  (clrhash efrit-t3--items) (clrhash efrit-t3--requests) (clrhash efrit-t3--runs) (clrhash efrit-t3--drawn)
  (dolist (r (alist-get 'runs projection)) (puthash (alist-get 'id r) r efrit-t3--runs))
  (dolist (rq (alist-get 'runtimeRequests projection)) (puthash (alist-get 'id rq) rq efrit-t3--requests))
  (let ((visible (sort (copy-sequence (alist-get 'visibleTurnItems projection))
                       (lambda (a b) (< (or (alist-get 'position a) 0) (or (alist-get 'position b) 0))))))
    (dolist (v visible)
      (let ((it (alist-get 'item v)))
        (puthash (alist-get 'id it) it efrit-t3--items)))
    (efrit-agent--with-render
      (delete-region (point-min) (marker-position efrit-agent--conversation-end))
      (goto-char (point-min))
      (insert "\n"))
    (efrit-t3--note (format "%s · %s · %s"
                            (or (efrit-t3--field 'title) efrit-t3--thread-id)
                            (or (efrit-t3--field 'runtimeMode) "")
                            (or (efrit-t3--field 'branch) "")))
    (dolist (v visible)
      (efrit-t3--draw-item (alist-get 'item v))))
  (efrit-t3--update-status))

(defun efrit-t3--apply-event (event)
  "One domain EVENT: an upsert by the payload's id."
  (let ((type (alist-get 'type event)) (payload (alist-get 'payload event)))
    (pcase type
      ("turn-item.updated"
       (puthash (alist-get 'id payload) payload efrit-t3--items)
       (efrit-t3--draw-item payload))
      ("runtime-request.updated"
       (puthash (alist-get 'id payload) payload efrit-t3--requests)
       ;; the request's row changes shape: buttons → outcome
       (when-let* ((item (efrit-t3--item-for-request (alist-get 'id payload))))
         (efrit-t3--draw-item item)))
      ((or "run.created" "run.updated")
       (puthash (alist-get 'id payload) payload efrit-t3--runs))
      ((or "thread.updated" "thread.created")
       (efrit-t3--apply-shell-row payload))
      (_ nil))
    (efrit-t3--update-status)))

(defun efrit-t3--item-for-request (request-id)
  "The approval or user-input item that asks REQUEST-ID."
  (let ((found nil))
    (maphash (lambda (_id it)
               (when (and (member (alist-get 'type it) '("approval_request" "user_input_request"))
                          (equal (alist-get 'requestId it) request-id))
                 (setq found it)))
             efrit-t3--items)
    found))

(defun efrit-t3--active-run ()
  "The run that is not over, or nil."
  (let ((active nil))
    (maphash (lambda (_id r)
               (when (member (alist-get 'status r) efrit-t3--live-run-statuses)
                 (setq active r)))
             efrit-t3--runs)
    active))

(defun efrit-t3--pending-request ()
  "The runtime request still pending, or nil."
  (let ((p nil))
    (maphash (lambda (_id rq) (when (equal (alist-get 'status rq) "pending") (setq p rq))) efrit-t3--requests)
    p))

(defun efrit-t3--request-pending-p (request-id)
  "Whether REQUEST-ID waits for an answer (unknown requests count as pending)."
  (let ((rq (gethash request-id efrit-t3--requests)))
    (or (null rq) (equal (alist-get 'status rq) "pending"))))

(defun efrit-t3--update-status ()
  (setq efrit-agent--status
        (cond ((efrit-t3--pending-request) 'waiting)
              ((efrit-t3--active-run) 'working)
              (t 'idle)))
  (force-mode-line-update))

;;;; Drawing turn items

(defun efrit-t3--forget-drawn (id)
  "Remove what was drawn for item ID (for a redraw); return where it was, or nil."
  (when-let* ((d (gethash id efrit-t3--drawn)))
    (remhash id efrit-t3--drawn)
    (when (and (consp d) (markerp (car d)) (marker-position (car d)) (marker-position (cdr d)))
      (let ((start (marker-position (car d))))
        (delete-region (car d) (cdr d))
        start))))

(defun efrit-t3--remember-drawn (id start end)
  (puthash id (cons (copy-marker start) (copy-marker end t)) efrit-t3--drawn))

(defun efrit-t3--insert-block (id text &rest props)
  "Insert TEXT (ending in a newline) for item ID at its old place or the end; remember it."
  (efrit-agent--with-render
    (goto-char (or (efrit-t3--forget-drawn id) (efrit-agent--insertion-point)))
    (let ((start (point)))
      (insert text)
      (add-text-properties start (point) (append (list 'efrit-t3-item id) props))
      (efrit-agent--seal-rendered start (point))
      (efrit-t3--remember-drawn id start (point)))))

(defun efrit-t3--text (item &rest keys)
  "The first non-empty string among KEYS of ITEM, or nil."
  (catch 'found
    (dolist (k keys)
      (let ((v (alist-get k item)))
        (when (and (stringp v) (not (string-empty-p v))) (throw 'found v))))
    nil))

(defun efrit-t3--draw-item (item)
  "Draw turn ITEM in the transcript, replacing an earlier drawing of the same id."
  (let ((id (alist-get 'id item)) (type (alist-get 'type item)))
    (pcase type
      ("user_message"
       ;; the agent's own ❯ block; a user line never changes once sent
       (unless (gethash id efrit-t3--drawn)
         (let ((start (marker-position efrit-agent--conversation-end)))
           (efrit-agent--add-user-message (or (efrit-t3--text item 'text) ""))
           (efrit-t3--remember-drawn id start (marker-position efrit-agent--conversation-end)))))
      ("assistant_message"
       (require 'efrit-markdown)
       (efrit-t3--insert-block id (concat (efrit-markdown-render-string (or (efrit-t3--text item 'text) ""))
                                          (if (eq (alist-get 'streaming item) t) " ▌" "")
                                          "\n\n")
                               'efrit-type 'claude-message))
      ("reasoning"
       (efrit-t3--insert-block id (propertize (format "  ∴ %s\n" (truncate-string-to-width
                                                                   (string-trim (or (efrit-t3--text item 'text 'title) ""))
                                                                   200 nil nil "…"))
                                              'face 'shadow)
                               'efrit-type 'thinking-note))
      ((or "command_execution" "file_change" "dynamic_tool" "tool_call")
       (efrit-t3--draw-tool item))
      ("approval_request" (efrit-t3--draw-approval item))
      ("user_input_request" (efrit-t3--draw-user-input item))
      ("error"
       (efrit-t3--insert-block id (propertize (format "\n⚠ %s\n\n" (or (efrit-t3--text item 'message 'text 'title) "error"))
                                              'face 'efrit-agent-error)
                               'efrit-type 'error-message))
      ("system_notice"
       (efrit-t3--insert-block id (propertize (format "  ⓘ %s\n" (or (efrit-t3--text item 'text 'title) "")) 'face 'shadow)))
      (_
       (efrit-t3--insert-block id (propertize (format "  · %s%s\n" type
                                                      (if-let* ((title (efrit-t3--text item 'title))) (format ": %s" title) ""))
                                              'face 'shadow))))))

(defun efrit-t3--draw-tool (item)
  "A command, file change or tool call as a tool row with its output."
  (let* ((id (alist-get 'id item))
         (type (alist-get 'type item))
         (name (pcase type
                 ("command_execution" "command")
                 ("file_change" "file_change")
                 (_ (or (efrit-t3--text item 'title) "tool"))))
         (input (let ((h (make-hash-table :test 'equal)))
                  (pcase type
                    ("command_execution" (puthash "command" (or (efrit-t3--text item 'input 'title) "") h))
                    ("file_change"
                     (puthash "file" (or (efrit-t3--text item 'fileName) "") h)
                     (when (numberp (alist-get 'additions item)) (puthash "additions" (alist-get 'additions item) h))
                     (when (numberp (alist-get 'deletions item)) (puthash "deletions" (alist-get 'deletions item) h)))
                    (_ (puthash "title" (or (efrit-t3--text item 'title) "") h)))
                  h))
         (status (alist-get 'status item))
         (settled (member status efrit-t3--settled-item-statuses))
         (output (or (efrit-t3--text item 'output 'diffStr)
                     (and (eq (alist-get 'outputOmitted item) t) "(output omitted by the server; open it in T3)")
                     ""))
         (exit-code (alist-get 'exitCode item))
         (drawn (gethash id efrit-t3--drawn))
         (tool-id (and (consp drawn) (stringp (car drawn)) (car drawn))))
    (unless tool-id
      (require 'efrit-agent-tools)
      (setq tool-id (efrit-agent--add-tool-call name input))
      (puthash id (list tool-id) efrit-t3--drawn))
    (when settled
      (efrit-agent--update-tool-result
       tool-id
       (if (string-empty-p output) (format "%s" status) output)
       (and (equal status "completed") (not (and (numberp exit-code) (/= 0 exit-code))))))))

(defun efrit-t3--draw-approval (item)
  "An approval request: the prompt and one button per option, or its outcome."
  (let* ((id (alist-get 'id item))
         (rid (alist-get 'requestId item))
         (request (gethash rid efrit-t3--requests))
         (prompt (or (efrit-t3--text item 'prompt 'title) "the agent asks for approval"))
         ;; `:null' (JSON null) and an empty list both mean the default options
         (options (let ((given (alist-get 'options item)))
                    (if (and (listp given) given)
                        given
                      '(((decision . "accept") (label . "Allow")) ((decision . "decline") (label . "Deny"))))))
         (buf (current-buffer)))
    (if (not (efrit-t3--request-pending-p rid))
        (efrit-t3--insert-block
         id (propertize (format "  ⛨ %s — %s\n\n" prompt
                                (or (efrit-t3--text request 'decision 'status) "answered"))
                        'face 'shadow)
         'efrit-type 'sync-prompt-done)
      (efrit-agent--with-render
        (goto-char (or (efrit-t3--forget-drawn id) (efrit-agent--insertion-point)))
        (let ((start (point)))
          (insert (propertize (format "  ⛨ %s\n" prompt) 'face 'efrit-agent-question))
          (when-let* ((reason (efrit-t3--text item 'reason)))
            (insert (propertize (format "     %s\n" reason) 'face 'shadow)))
          (dolist (opt options)
            (let ((decision (alist-get 'decision opt)) (label (alist-get 'label opt)))
              (insert "     ")
              (widget-create 'push-button
                             :keymap efrit-agent-option-widget-map
                             :notify (lambda (&rest _)
                                       (with-current-buffer buf (efrit-t3-respond rid decision)))
                             :help-echo (format "answer %s" decision)
                             :button-face 'efrit-agent-option
                             :format "%[%v%]"
                             (format "%s  %s" decision (or label "")))
              (when-let* ((w (efrit-t3--text opt 'warning)))
                (insert (propertize (format "  %s" w) 'face 'warning)))
              (insert "\n")))
          (insert "\n")
          (add-text-properties start (point) (list 'efrit-t3-item id 'efrit-type 'sync-prompt))
          (efrit-agent--seal-rendered start (point))
          (efrit-t3--remember-drawn id start (point)))))))

(defun efrit-t3--draw-user-input (item)
  "A user-input request: its questions and options; the answer is typed and sent with RET."
  (let* ((id (alist-get 'id item))
         (rid (alist-get 'requestId item))
         (request (gethash rid efrit-t3--requests))
         (pending (efrit-t3--request-pending-p rid))
         (questions (alist-get 'questions item)))
    (efrit-t3--insert-block
     id (concat (propertize (format "  ? %s\n" (or (efrit-t3--text item 'title) "the agent asks")) 'face 'efrit-agent-question)
                (mapconcat
                 (lambda (q)
                   (concat (format "     %s%s\n"
                                   (or (efrit-t3--text q 'question 'header 'prompt) (format "%s" q))
                                   (if (efrit-t3--text q 'id) (format "  [%s]" (alist-get 'id q)) ""))
                           (mapconcat (lambda (o)
                                        (propertize (format "       · %s%s\n" (or (efrit-t3--text o 'label) "")
                                                            (if-let* ((d (efrit-t3--text o 'description))) (format " — %s" d) ""))
                                                    'face 'shadow))
                                      (alist-get 'options q) "")))
                 (if (listp questions) questions nil) "")
                (propertize (if pending
                                "     type the answer below and press RET (it answers the first question)\n\n"
                              (format "     — %s\n\n" (or (efrit-t3--text request 'status) "answered")))
                            'face 'shadow))
     'efrit-type (if pending 'sync-prompt 'sync-prompt-done))))

;;;; Commands to the server

(defun efrit-t3--uuid ()
  "A UUIDv4 string, as T3's clients mint command ids."
  (let ((b (with-temp-buffer
             (set-buffer-multibyte nil)
             (call-process "head" "/dev/urandom" t nil "-c" "16")
             (buffer-string))))
    (aset b 6 (logior #x40 (logand (aref b 6) #x0f)))
    (aset b 8 (logior #x80 (logand (aref b 8) #x3f)))
    (let ((hex (mapconcat (lambda (c) (format "%02x" c)) b "")))
      (format "%s-%s-%s-%s-%s" (substring hex 0 8) (substring hex 8 12) (substring hex 12 16)
              (substring hex 16 20) (substring hex 20 32)))))

(defun efrit-t3--dispatch (command callback)
  "Send COMMAND (an alist; `commandId' and `threadId' added) to this thread's server.
CALLBACK gets (VALUE ERROR) in this buffer when it still lives."
  (unless (efrit-t3--connected-p)
    (user-error "efrit-t3: not connected (R in the thread list, or the ⇄ menu, connects again)"))
  (let ((buf (current-buffer)))
    (efrit-t3-rpc-call (efrit-t3-env-rpc efrit-t3--env) "orchestration.dispatchCommand"
                       (append `((commandId . ,(or (alist-get 'commandId command) (efrit-t3--uuid)))
                                 (threadId . ,efrit-t3--thread-id))
                               (assq-delete-all 'commandId (copy-sequence command)))
                       (lambda (value err)
                         (when (buffer-live-p buf)
                           (with-current-buffer buf (funcall callback value err)))))))

(defun efrit-t3--refused (what err)
  (efrit-t3--note (format "the server refused the %s: %s" what err) 'warning))

(defun efrit-t3-respond (request-id decision)
  "Answer runtime request REQUEST-ID with DECISION (one of `efrit-t3-decisions')."
  (interactive
   (let ((p (efrit-t3--pending-request)))
     (unless p (user-error "efrit-t3: nothing is waiting for approval here"))
     (list (alist-get 'id p) (completing-read "Decision: " efrit-t3-decisions nil t))))
  (efrit-t3--dispatch
   `((type . "runtime-request.respond") (requestId . ,request-id) (decision . ,decision))
   (lambda (_v err)
     (if err (efrit-t3--refused "answer" err)
       (message "efrit-t3: answered %s" decision)))))

(defun efrit-t3--answer-user-input (request text)
  "Answer the user-input REQUEST with TEXT, under the first question's id."
  (let* ((item (efrit-t3--item-for-request (alist-get 'id request)))
         (questions (and item (alist-get 'questions item)))
         (qid (or (and (listp questions) (alist-get 'id (car questions))) "answer"))
         (answers (make-hash-table :test 'equal)))
    (puthash qid text answers)
    (efrit-t3--dispatch
     `((type . "runtime-request.respond") (requestId . ,(alist-get 'id request)) (answers . ,answers))
     (lambda (_v err)
       (if err (efrit-t3--refused "answer" err)
         (efrit-agent--clear-input)
         (message "efrit-t3: answered"))))))

(defun efrit-t3-send (&optional queue)
  "Send the input as a message to the thread: a new run, or a steer of the active one.
With QUEUE (M-RET), queue it after the active run instead.  A pending
user-input request takes the text as its answer."
  (interactive "P")
  (let ((text (efrit-agent--get-input)))
    (when (or (null text) (string-empty-p (string-trim text)))
      (user-error "Nothing to send"))
    (let ((pending (efrit-t3--pending-request)))
      (if (and pending (equal (alist-get 'kind pending) "user_input"))
          (efrit-t3--answer-user-input pending text)
        (let* ((active (efrit-t3--active-run))
               (mode (cond ((and active queue) '((type . "queue_after_active")))
                           (active `((type . "steer_active") (targetRunId . ,(alist-get 'id active))))
                           (t '((type . "start_immediately")))))
               (id (efrit-t3--uuid)))
          (efrit-t3--dispatch
           `((type . "message.dispatch") (commandId . ,id) (messageId . ,id)
             (text . ,text) (attachments . []) (createdBy . "user") (creationSource . "mcp")
             (dispatchMode . ,mode))
           (lambda (_v err)
             (if err (efrit-t3--refused "message" err)
               ;; the server's turn-item event draws the ❯ line
               (efrit-agent--clear-input)
               (message "efrit-t3: %s" (pcase (alist-get 'type mode)
                                         ("start_immediately" "sent")
                                         ("steer_active" "steering the active run")
                                         (_ "queued")))))))))))

(defun efrit-t3-send-queue ()
  "Queue the input after the active run (M-RET)."
  (interactive)
  (efrit-t3-send t))

(defun efrit-t3-interrupt ()
  "Interrupt the active run (C-c C-k); queued messages are held."
  (interactive)
  (let ((active (efrit-t3--active-run)))
    (unless active (user-error "efrit-t3: no run is active"))
    (efrit-t3--dispatch
     `((type . "run.interrupt") (runId . ,(alist-get 'id active)) (holdQueue . t))
     (lambda (_v err)
       (if err (efrit-t3--refused "interrupt" err)
         (message "efrit-t3: interrupting"))))))

(defun efrit-t3--ret-filter (cmd)
  "RET in a thread buffer: CMD in the input region, else nil (the row toggle).
Nil also while a transient menu is up (`efrit-agent--input-takes-return-p')."
  (and (fboundp 'efrit-agent--input-takes-return-p)
       (funcall 'efrit-agent--input-takes-return-p)
       cmd))

(defvar efrit-t3-thread-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") '(menu-item "" efrit-t3-send :filter efrit-t3--ret-filter))
    (define-key map [return] '(menu-item "" efrit-t3-send :filter efrit-t3--ret-filter))
    (define-key map (kbd "M-<return>") #'efrit-t3-send-queue)
    (define-key map (kbd "C-c C-c") #'efrit-t3-send)
    (define-key map (kbd "C-c C-k") #'efrit-t3-interrupt)
    (define-key map (kbd "C-c C-a") #'efrit-t3-respond)
    map)
  "Keys of a T3 thread buffer that go to the server.
Shadows the agent buffer's send and cancel; everything else (folds,
links, the menu) is the agent buffer's own.")

(define-minor-mode efrit-t3-thread-mode
  "In an agent buffer that shows a T3 Code thread: keys go to the server.
\\{efrit-t3-thread-mode-map}"
  :lighter " t3"
  :keymap efrit-t3-thread-mode-map)

(provide 'efrit-t3)

;;; efrit-t3.el ends here
