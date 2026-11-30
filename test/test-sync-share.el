;;; test-sync-share.el --- shared buffers over the efrit-sync socket -*- lexical-binding: t; -*-

;;; Commentary:

;; This Emacs is the host and two peers at once (fake device keys,
;; stubbed signer, as test-sync-host does).  The host shares a buffer,
;; the peers open replicas, everyone types, and the three buffers must
;; end up equal.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sync-host)
(require 'efrit-sync-peer)
(require 'efrit-sync-share)

;; The host-and-peer harness of test-sync-host.el, repeated rather than
;; required: requiring that file would run its tests under this suite too.

(defun test-sh--pump (pred &optional seconds)
  (let ((deadline (time-add (current-time) (or seconds 5))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defmacro test-sh--with-host-and-peer (&rest body)
  "BODY with a hosting Emacs state and a stubbed signer, cleaned up after."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-sh-" t))
          (efrit-sync-auth--devices nil) (efrit-sync-auth--devices-loaded nil)
          (efrit-sync-auth--pairings nil)
          (efrit-sync-host--peers nil) (efrit-sync-peer--links nil)
          (efrit-sync-host--logs (make-hash-table :test 'equal))
          (efrit-sync-host--streams (make-hash-table :test 'equal))
          (efrit-sync-message-flush-seconds 0.05)
          (efrit-agent-auto-show nil)
          (test-sh--key "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB test")
          (efrit-sync-auth-sign-function
           (lambda (message) (concat "SIG:" test-sh--key ":" (secure-hash 'sha256 message))))
          (efrit-sync-auth-verify-function
           (lambda (message signature _identity _key)
             (string-suffix-p (secure-hash 'sha256 message) signature))))
     (unwind-protect
         (progn
           (efrit-sync-auth-directory)
           (with-temp-file (efrit-sync-auth-key-file) (insert "fake"))
           (with-temp-file (concat (efrit-sync-auth-key-file) ".pub") (insert test-sh--key "\n"))
           ,@body)
       (when efrit-sync-host-mode (efrit-sync-host-mode -1))
       (dolist (l (copy-sequence efrit-sync-peer--links)) (efrit-sync-peer--close l "test"))
       (delete-directory efrit-data-directory t))))

(defun test-sh--fake-key (n)
  (format "ssh-ed25519 %s device%d"
          (base64-encode-string (concat "\0\0\0\vssh-ed25519\0\0\0 " (make-string 32 (+ ?a n))) t) n))

(defun test-sh--connect-as (n scopes)
  (let ((key (test-sh--fake-key n)))
    (cl-letf (((symbol-function 'efrit-sync-auth-ensure-key) (lambda () key)))
      (efrit-sync-connect "local" (efrit-sync-pairing-new scopes)))))

(defun test-share--text (buf)
  (with-current-buffer buf (buffer-substring-no-properties (point-min) (point-max))))

(defun test-share--pump-equal (bufs &optional seconds)
  "Wait until every buffer in BUFS holds the same text; non-nil when they do."
  (test-sh--pump (lambda ()
                   (let ((texts (mapcar #'test-share--text bufs)))
                     (cl-every (lambda (s) (equal s (car texts))) texts)))
                 seconds))

(defun test-share--connect (n scopes)
  (let ((link (test-sh--connect-as n scopes)))
    (should (test-sh--pump (lambda () (eq (efrit-sync-link-state link) 'ready))))
    link))

(defun test-share--open (link name)
  "Open NAME from LINK and wait for its snapshot; the replica buffer."
  (let ((buf (save-window-excursion (efrit-sync-open-buffer link name))))
    (should (test-sh--pump (lambda () (with-current-buffer buf (efrit-crdt-attached-p)))))
    buf))

(defmacro test-share--with-share (vars text &rest body)
  "BODY with VARS = (HOST-BUF LINK-A REPLICA-A LINK-B REPLICA-B), the host sharing TEXT.
A has buffer:read and buffer:write, B has buffer:read only."
  (declare (indent 2))
  (cl-destructuring-bind (host a-link a b-link b) vars
    `(test-sh--with-host-and-peer
       (efrit-sync-host-mode 1)
       (let* ((,host (generate-new-buffer "shared.txt"))
              (efrit-sync-share--shares (make-hash-table :test 'equal))
              (efrit-sync-share--replicas (make-hash-table :test 'equal))
              (efrit-sync-share-digest-seconds 0.2)
              (efrit-sync-share-cursor-seconds 0.05))
         (with-current-buffer ,host (text-mode) (insert ,text))
         (efrit-share-buffer ,host)
         (let* ((shared-name (buffer-local-value 'efrit-sync-share--name ,host))
                (,a-link (test-share--connect 1 '("buffer:read" "buffer:write")))
                (,b-link (test-share--connect 2 '("buffer:read")))
                (,a (test-share--open ,a-link shared-name))
                (,b (test-share--open ,b-link shared-name)))
           (ignore shared-name)
           (unwind-protect
               (progn ,@body)
             (dolist (buf (list ,a ,b)) (when (buffer-live-p buf) (kill-buffer buf)))
             (when (buffer-live-p ,host)
               (when (efrit-sync-share--share-of-buffer ,host) (efrit-unshare-buffer ,host))
               (kill-buffer ,host))))))))

(ert-deftest test-sync-share-replicas-load-the-snapshot-and-mode ()
  "Opening a shared buffer gives a replica with the host's text, its ids,
the allowed major mode, and the writer flag by scope."
  (test-share--with-share (host a-link a b-link b) "hello shared world\n"
    (should (equal "hello shared world\n" (test-share--text a)))
    (should (equal "hello shared world\n" (test-share--text b)))
    (should (eq 'text-mode (buffer-local-value 'major-mode a)))
    (should-not (buffer-local-value 'buffer-read-only a))
    (should (buffer-local-value 'buffer-read-only b))
    (should (= 1 (buffer-local-value 'efrit-crdt-site a)))
    (should (= 2 (buffer-local-value 'efrit-crdt-site b)))
    ;; same ids everywhere
    (should (equal (with-current-buffer host (efrit-crdt-dump)) (with-current-buffer a (efrit-crdt-dump))))
    (should (string-search "local" (buffer-local-value 'mode-line-process a)))))

(ert-deftest test-sync-share-edits-flow-both-ways-and-converge ()
  "The host types, A types; both reach the other replicas; concurrent
typing at the same place converges to one text on all three."
  (test-share--with-share (host a-link a b-link b) "abc\n"
    ;; host → peers
    (with-current-buffer host (goto-char (point-max)) (insert "host line\n"))
    (should (test-share--pump-equal (list host a b)))
    (should (equal "abc\nhost line\n" (test-share--text b)))
    ;; writer peer → host and the reader
    (with-current-buffer a (goto-char 1) (insert "A: "))
    (should (test-share--pump-equal (list host a b)))
    (should (equal "A: abc\nhost line\n" (test-share--text host)))
    ;; concurrent: both insert at the end before either sees the other
    (with-current-buffer host (goto-char (point-max)) (insert "H"))
    (with-current-buffer a (goto-char (point-max)) (insert "A"))
    (should (test-share--pump-equal (list host a b)))
    (should (member (test-share--text host) '("A: abc\nhost line\nHA" "A: abc\nhost line\nAH")))
    ;; a delete across a block boundary
    (with-current-buffer a (delete-region 1 5))
    (should (test-share--pump-equal (list host a b)))
    (should (string-prefix-p "bc\n" (test-share--text host)))
    ;; ids agree everywhere after all that
    (should (equal (with-current-buffer host (efrit-crdt-dump)) (with-current-buffer a (efrit-crdt-dump))))
    (should (equal (with-current-buffer host (efrit-crdt-dump)) (with-current-buffer b (efrit-crdt-dump))))))

(ert-deftest test-sync-share-reader-cannot-write-and-host-rejects-op ()
  "A buffer:read device's replica is read-only; an op it forces through is
denied by the host (scope) and never reaches the others."
  (test-share--with-share (host a-link a b-link b) "abc\n"
    (with-current-buffer b
      (should-error (insert "x") :type 'buffer-read-only)
      ;; force an op past the local guard: the host must deny it
      (let ((inhibit-read-only t))
        (efrit-sync-peer--send b-link (efrit-sync-wire-frame "buffer.op" "buffer" shared-name "op" "insert"
                                                             "id" [1 2 0] "text" "x" "hint" 1 "ref" "x1"))))
    (accept-process-output nil 0.3)
    (should (equal "abc\n" (test-share--text host)))
    (should (equal "abc\n" (test-share--text a)))))

(ert-deftest test-sync-share-cursors-and-labels ()
  "A's point shows in the host's buffer and in B's as an overlay named by
A's device label; a region too."
  (test-share--with-share (host a-link a b-link b) "0123456789\n"
    (with-current-buffer a
      (goto-char 5)
      (run-hooks 'post-command-hook))
    (should (test-sh--pump (lambda () (with-current-buffer host (efrit-sync-share-cursors)))))
    (let ((cur (car (with-current-buffer host (efrit-sync-share-cursors)))))
      (should (= 5 (cdr cur)))
      (should (equal (alist-get 'label (car (cl-remove-if-not (lambda (d) (string-search "device1" (alist-get 'key d))) (efrit-sync-auth-devices))))
                     (car cur))))
    ;; relayed to B with the label from the sites table
    (should (test-sh--pump (lambda () (with-current-buffer b (efrit-sync-share-cursors)))))
    (should (= 5 (cdr (car (with-current-buffer b (efrit-sync-share-cursors))))))
    ;; the host's point reaches A
    (with-current-buffer host (goto-char 8) (run-hooks 'post-command-hook))
    (should (test-sh--pump (lambda () (with-current-buffer a (efrit-sync-share-cursors)))))
    (should (= 8 (cdr (car (with-current-buffer a (efrit-sync-share-cursors))))))))

(ert-deftest test-sync-share-digest-mismatch-resyncs-the-replica ()
  "A replica changed under the hooks (with-silent-modifications) differs;
the host's idle digest makes it ask for a snapshot and it comes back equal."
  (test-share--with-share (host a-link a b-link b) "one two three\n"
    (with-current-buffer a
      (with-silent-modifications (goto-char 1) (insert "GHOST ")))
    (should-not (equal (test-share--text a) (test-share--text host)))
    ;; a host edit schedules the digest
    (with-current-buffer host (goto-char (point-max)) (insert "x"))
    (should (test-share--pump-equal (list host a b) 8))
    (should (equal "one two three\nx" (test-share--text a)))))

(ert-deftest test-sync-share-unshare-makes-replicas-read-only ()
  (test-share--with-share (host a-link a b-link b) "text\n"
    (efrit-unshare-buffer host)
    (should (test-sh--pump (lambda () (buffer-local-value 'buffer-read-only a))))
    (should-not (with-current-buffer a (efrit-crdt-attached-p)))
    (should-not (with-current-buffer host (efrit-crdt-attached-p)))
    ;; the host's buffer is an ordinary buffer again: typing produces no ops
    (with-current-buffer host (goto-char (point-max)) (insert "after"))
    (accept-process-output nil 0.2)
    (should (equal "text\n" (test-share--text a)))))

(ert-deftest test-sync-share-refuses-process-buffers-and-agent-buffers ()
  (let ((proc-buf (generate-new-buffer "proc")))
    (unwind-protect
        (progn
          (let ((p (start-process "sleeper" proc-buf "sleep" "30")))
            (should (string-search "process" (efrit-sync-share-refuse proc-buf)))
            (should-error (efrit-share-buffer proc-buf) :type 'user-error)
            (delete-process p)))
      (kill-buffer proc-buf)))
  (require 'efrit-agent)
  (let ((agent (generate-new-buffer "agent")))
    (unwind-protect
        (with-current-buffer agent
          (efrit-agent-mode)
          (should (string-search "agent" (efrit-sync-share-refuse agent))))
      (kill-buffer agent))))

(ert-deftest test-sync-share-unknown-mode-falls-back-and-is-never-called ()
  "A mode name off the allowlist leaves the replica in fundamental-mode; a
function named like a mode is not called."
  (test-sh--with-host-and-peer
    (let ((called nil))
      (cl-letf (((symbol-function 'test-share--evil-mode) (lambda () (setq called t))))
        (with-temp-buffer
          (efrit-sync-share--set-mode "test-share--evil-mode")
          (should (eq major-mode 'fundamental-mode))
          (should-not called)
          (efrit-sync-share--set-mode "text-mode")
          (should (eq major-mode 'text-mode))
          (efrit-sync-share--set-mode "no-such-mode-xyz")
          (should (eq major-mode 'fundamental-mode)))))))

(ert-deftest test-sync-share-peer-shares-its-buffer-through-the-host ()
  "The reverse direction: A shares one of its buffers; the host gets a relay
buffer named after A; B opens it; edits from A and B meet on the host
and reach each other; A's unshare ends it."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((efrit-sync-share--shares (make-hash-table :test 'equal))
           (efrit-sync-share--replicas (make-hash-table :test 'equal))
           (efrit-sync-share-digest-seconds 0.2)
           (a-link (test-share--connect 1 '("buffer:read" "buffer:write")))
           (b-link (test-share--connect 2 '("buffer:read" "buffer:write")))
           (mine (generate-new-buffer "notes.org"))
           (relay nil) (b nil))
      (unwind-protect
          (progn
            (with-current-buffer mine (insert "from the peer\n"))
            (efrit-sync-share-to-host a-link mine)
            (should (test-sh--pump (lambda () (buffer-local-value 'efrit-sync-share--name mine))))
            (let ((name (buffer-local-value 'efrit-sync-share--name mine)))
              (should (string-prefix-p "notes.org@" name))
              (should (member name (efrit-sync-share-names)))
              (setq relay (efrit-sync-share-buffer (gethash name efrit-sync-share--shares)))
              (should (equal "from the peer\n" (test-share--text relay)))
              (should (eq 'relay (buffer-local-value 'efrit-sync-share--role relay)))
              ;; B opens it
              (setq b (test-share--open b-link name))
              (should (equal "from the peer\n" (test-share--text b)))
              ;; A types, B types
              (with-current-buffer mine (goto-char (point-max)) (insert "A adds\n"))
              (with-current-buffer b (goto-char 1) (insert "B: "))
              (should (test-share--pump-equal (list mine relay b)))
              (should (equal "B: from the peer\nA adds\n" (test-share--text relay)))
              ;; B may not unshare it; A may
              (let ((got nil))
                (efrit-sync-link-request b-link (efrit-sync-wire-frame "buffer.unshare" "buffer" name)
                                         (lambda (r) (setq got r)))
                (should (test-sh--pump (lambda () got)))
                (should (equal "not-the-owner" (efrit-sync-wire-get got "reason"))))
              (let ((got nil))
                (efrit-sync-link-request a-link (efrit-sync-wire-frame "buffer.unshare" "buffer" name)
                                         (lambda (r) (setq got r)))
                (should (test-sh--pump (lambda () got)))
                (should (equal "ok" (efrit-sync-wire-type got))))
              (should (test-sh--pump (lambda () (not (member name (efrit-sync-share-names))))))
              (should (test-sh--pump (lambda () (buffer-local-value 'buffer-read-only b))))))
        (dolist (buf (list mine relay b))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(provide 'test-sync-share)
;;; test-sync-share.el ends here
