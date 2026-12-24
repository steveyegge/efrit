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
(require 'efrit-agent)
;; `efrit-sync-share-who-here' requires this at run time: a stub of
;; `efrit-show-popup' installed before the require would be loaded over
(require 'efrit-ui-helpers)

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
          (efrit-sync-auth--hosts nil) (efrit-sync-auth--hosts-loaded nil)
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
       (dolist (l (copy-sequence efrit-sync-peer--links)) (efrit-sync-peer-close l "test"))
       (delete-directory efrit-data-directory t))))

(defun test-sh--fake-key (n)
  (format "ssh-ed25519 %s device%d"
          (base64-encode-string (concat "\0\0\0\vssh-ed25519\0\0\0 " (make-string 32 (+ ?a n))) t) n))

(defun test-sh--connect-as (n scopes)
  (let ((key (test-sh--fake-key n)))
    (cl-letf (((symbol-function 'efrit-sync-auth-ensure-key) (lambda () key)))
      (efrit-sync-connect "local" (efrit-sync-pairing-new scopes)))))

(defun test-share--device-p (record n)
  "Whether device RECORD (or a peer's record) is fake device N: by fingerprint.
The record keeps the key without its comment, so the `deviceN' tag
of `test-sh--fake-key' is not in it."
  (equal (alist-get 'id record) (efrit-sync-auth-fingerprint (test-sh--fake-key n))))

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
      (should (equal (alist-get 'label (car (cl-remove-if-not (lambda (d) (test-share--device-p d 1)) (efrit-sync-auth-devices))))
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
              ;; A ends it from its own buffer: M-x efrit-unshare-buffer there
              (with-current-buffer mine (efrit-unshare-buffer))
              (should (test-sh--pump (lambda () (not (member name (efrit-sync-share-names))))))
              (should (test-sh--pump (lambda () (buffer-local-value 'buffer-read-only b))))
              ;; A's buffer is an ordinary buffer again, text kept, no ids, no link
              (with-current-buffer mine
                (should (equal "B: from the peer\nA adds\n" (buffer-string)))
                (should-not (efrit-crdt-attached-p))
                (should-not efrit-sync-share--name)
                (should-not buffer-read-only)
                (insert "local again")
                (should-not (efrit-sync-share--replica a-link name)))))
        (dolist (buf (list mine relay b))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest test-sync-share-follow-scrolls-the-window-to-the-other-device ()
  "C-c C-f in a replica follows a device: when its point moves out of the
window, the window scrolls to it; a prefix argument stops; the mode line
says whom."
  (test-share--with-share (host a-link a b-link b) (mapconcat (lambda (i) (format "line %03d" i)) (number-sequence 1 400) "\n")
    (should (buffer-local-value 'efrit-sync-share-mode a))
    ;; show B's replica in a window of its own (the root window cannot be
    ;; resized in batch; a split one can) and look at the top
    (let ((win (split-window (frame-root-window) nil 'below)))
      (set-window-buffer win b)
      (with-selected-window win
        (goto-char (point-min))
        (set-window-start win (point-min))
        (redisplay))
      ;; A's point goes to line 350: B sees A's cursor arrive
      (with-current-buffer a (goto-char (point-min)) (forward-line 349) (run-hooks 'post-command-hook))
      (should (test-sh--pump (lambda () (with-current-buffer b (efrit-sync-share-cursors)))))
      (let ((a-site (car (car (buffer-local-value 'efrit-sync-share--cursors b))))
            (far (with-current-buffer b (save-excursion (goto-char (point-min)) (forward-line 349) (point)))))
        ;; not following: the window stayed at the top.  Batch Emacs never
        ;; lays windows out (`pos-visible-in-window-p' is always nil,
        ;; `window-end' stale), so what is checked is the window start,
        ;; which `efrit-sync-share--follow-to' sets to half a window
        ;; above the followed point.
        (should (= 1 (window-start win)))
        (with-current-buffer b
          (efrit-sync-share-follow a-site)
          (should (eql a-site efrit-sync-share--following))
          (should (string-search "→" mode-line-process)))
        (with-current-buffer b
          (should (> (window-start win) (point-min)))
          (should (<= (window-start win) far))
          (should (< (- (line-number-at-pos far) (line-number-at-pos (window-start win))) (window-body-height win))))
        ;; A moves again: the window follows
        (with-current-buffer a (goto-char (point-min)) (forward-line 20) (run-hooks 'post-command-hook))
        (let ((near (with-current-buffer b (save-excursion (goto-char (point-min)) (forward-line 20) (point)))))
          (should (test-sh--pump (lambda () (< (window-start win) near)))))
        ;; stop
        (with-current-buffer b
          (efrit-sync-share-follow nil)
          (should-not efrit-sync-share--following)
          (should-not (string-search "→" (or mode-line-process "")))))
      (delete-window win))))

(ert-deftest test-sync-share-buffer-list-shows-opens-and-drops ()
  "`efrit-sync-buffers' lists the host's shares with mode, size, devices and
owner; ● marks an open replica; u drops it; RET opens."
  (test-share--with-share (host a-link a b-link b) "abc\n"
    (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buf &rest _) (set-buffer buf) buf)))
      (let ((list-buf (efrit-sync-buffers a-link)))
        (should (test-sh--pump (lambda () (with-current-buffer list-buf tabulated-list-entries))))
        (with-current-buffer list-buf
          (should (eq major-mode 'efrit-sync-buffers-mode))
          (let* ((entry (car tabulated-list-entries)) (row (cadr entry)))
            (should (equal shared-name (car entry)))
            (should (equal "●" (aref row 0)))
            (should (equal "text-mode" (aref row 2)))
            (should (equal "4" (aref row 3)))
            (should (equal "2" (aref row 4)))
            (should (equal "the host" (aref row 5))))
          ;; drop A's replica: the mark goes
          (goto-char (point-min))
          (efrit-sync-buffers-unsubscribe)
          (should-not (buffer-live-p a))
          (should (test-sh--pump (lambda () (equal "" (aref (cadr (car tabulated-list-entries)) 0)))))
          ;; and the host counts one device fewer
          (should (test-sh--pump (lambda () (equal "1" (aref (cadr (car tabulated-list-entries)) 4)))))
          ;; RET opens again
          (goto-char (point-min))
          (let ((again (efrit-sync-buffers-open)))
            (should (buffer-live-p again))
            (should (test-sh--pump (lambda () (with-current-buffer again (efrit-crdt-attached-p)))))
            (kill-buffer again)))
        (kill-buffer list-buf)))))

;;;; 0.33: batching, reconnect with kept edits, authors, check, who-here

(defun test-share--frames-sent (link)
  "Install a counter of frames LINK sends; returns a closure giving (TYPE ...) so far."
  (let ((sent nil))
    (advice-add 'efrit-sync-peer--send :before
                (lambda (l frame) (when (eq l link) (push (efrit-sync-wire-type frame) sent)))
                '((name . test-share--count)))
    (lambda () (reverse sent))))

(ert-deftest test-sync-share-edits-go-out-in-one-frame-per-pause ()
  "Typing five characters in a replica sends one buffer.op frame with
five ops once typing pauses, not five frames; the host applies them in
order and fans one buf.op out; typing past the hard limit sends in
the middle of it.  A single op still carries the flat fields."
  (test-share--with-share (host a-link a b-link b) "x\n"
    (let ((efrit-sync-share-batch-idle-seconds 0.15)
          (efrit-sync-share-batch-max-seconds 0.6)
          (sent (test-share--frames-sent a-link)))
      (unwind-protect
          (progn
            (with-current-buffer a
              (goto-char (point-max))
              (dotimes (_ 5) (insert "a"))
              ;; nothing left yet: the pause has not come
              (should (= 5 (length efrit-sync-share--outbox)))
              (should (timerp efrit-sync-share--batch-timer)))
            (should (cl-notany (lambda (ty) (equal ty "buffer.op")) (funcall sent)))
            (should (test-share--pump-equal (list host a b)))
            (should (equal "x\naaaaa" (test-share--text host)))
            (should (= 1 (cl-count "buffer.op" (funcall sent) :test #'equal)))
            (with-current-buffer a (should-not efrit-sync-share--outbox))
            ;; the frame carried an ops array of five; one op also has flat fields
            (let ((frame (efrit-sync-share--ops-frame "buffer.op" "n" nil
                                                      (list '(("op" . "insert") ("id" . [1 2 0]) ("text" . "q") ("hint" . 1))))))
              (should (equal "insert" (alist-get 'op frame)))
              (should (= 1 (length (alist-get 'ops frame))))
              (should (equal (list '(("op" . "insert") ("id" . [1 2 0]) ("ids") ("text" . "q") ("hint" . 1)))
                             (efrit-sync-share--ops-of-frame
                              (let ((json (json-parse-string (json-serialize frame) :object-type 'alist :array-type 'array
                                                             :null-object :null :false-object :false)))
                                json)))))
            ;; continuous typing: a send happens before the typing stops
            (let ((before (cl-count "buffer.op" (funcall sent) :test #'equal))
                  (deadline (time-add (current-time) 1.2)))
              (while (time-less-p (current-time) deadline)
                (with-current-buffer a (goto-char (point-max)) (insert "b"))
                (accept-process-output nil 0.05))
              (should (> (cl-count "buffer.op" (funcall sent) :test #'equal) before)))
            (should (test-share--pump-equal (list host a b))))
        (advice-remove 'efrit-sync-peer--send 'test-share--count)))))

(ert-deftest test-sync-share-replica-keeps-edits-while-down-and-sends-them-after-reconnect ()
  "A's link drops while A types: the edits stay in the replica (mode line
says so), the buffer stays editable, nothing is sent; the host and B
edit meanwhile.  When the link is back, A subscribes again under the
same site, gets the host's text, re-applies its own kept edits and
sends them: all three converge with everyone's edits in."
  (test-share--with-share (host a-link a b-link b) "line one\nline two\n"
    (let ((efrit-sync-reconnect-seconds 0.3)
          (efrit-sync-share-batch-idle-seconds 0.05))
      ;; drop A's socket on the host side
      (let ((a-peer (cl-find-if (lambda (p) (test-share--device-p (efrit-sync-peer-record p) 1))
                                (efrit-sync-host-peers))))
        (should a-peer)
        (efrit-sync-host--drop a-peer "test fault"))
      (should (test-sh--pump (lambda () (eq (efrit-sync-link-state a-link) 'reconnecting))))
      (with-current-buffer a
        (should (string-search "reconnecting" mode-line-process))
        (should-not buffer-read-only)
        (goto-char (point-max)) (insert "A while down\n")
        (should (= 1 (length efrit-sync-share--outbox)))
        (should (string-search "1 edits kept" mode-line-process)))
      ;; the host and B go on
      (with-current-buffer host (goto-char (point-min)) (insert "H first\n"))
      (with-current-buffer b (goto-char (point-max)))
      (should (test-share--pump-equal (list host b)))
      (should-not (equal (test-share--text a) (test-share--text host)))
      ;; back: A's site is its old one, the text converges with everything in it
      (should (test-sh--pump (lambda () (eq (efrit-sync-link-state a-link) 'ready)) 3))
      (should (test-share--pump-equal (list host a b) 5))
      (should (equal "H first\nline one\nline two\nA while down\n" (test-share--text host)))
      (with-current-buffer a
        (should (= 1 efrit-sync-share--site))
        (should-not efrit-sync-share--outbox)
        (should-not efrit-sync-share--awaiting-snapshot)
        (should (string-search ":local" mode-line-process))
        (should-not (string-search "kept" mode-line-process)))
      ;; and the link works both ways again
      (with-current-buffer a (goto-char (point-max)) (insert "A after\n"))
      (with-current-buffer host (goto-char (point-max)) (insert "H after\n"))
      (should (test-share--pump-equal (list host a b)))
      (should (string-suffix-p "A after\nH after\n" (test-share--text b))))))

(ert-deftest test-sync-share-host-keeps-a-peers-share-through-its-reconnect ()
  "A shares a buffer to the host; A's link drops; within the grace the host
keeps the relay and B still sees it; A comes back, gets its site 1 and
the relay again, with the edits B made meanwhile; A's own edits made
while down arrive.  After the grace with no owner the relay ends."
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((efrit-sync-share--shares (make-hash-table :test 'equal))
           (efrit-sync-share--replicas (make-hash-table :test 'equal))
           (efrit-sync-share-digest-seconds 0.2)
           (efrit-sync-share-batch-idle-seconds 0.05)
           (efrit-sync-reconnect-seconds 0.3)
           (efrit-sync-share-owner-grace-seconds 2)
           (a-link (test-share--connect 1 '("buffer:read" "buffer:write")))
           (b-link (test-share--connect 2 '("buffer:read" "buffer:write")))
           (mine (generate-new-buffer "notes.org"))
           (relay nil) (b nil))
      (unwind-protect
          (progn
            (with-current-buffer mine (insert "from A\n"))
            (efrit-sync-share-to-host a-link mine)
            (should (test-sh--pump (lambda () (buffer-local-value 'efrit-sync-share--name mine))))
            (let* ((name (buffer-local-value 'efrit-sync-share--name mine))
                   (share (gethash name efrit-sync-share--shares)))
              (setq relay (efrit-sync-share-buffer share))
              (setq b (test-share--open b-link name))
              (should (equal "from A\n" (test-share--text b)))
              ;; A's link drops
              (let ((a-peer (efrit-sync-share-owner share)))
                (efrit-sync-host--drop a-peer "test fault"))
              (should (test-sh--pump (lambda () (eq (efrit-sync-link-state a-link) 'reconnecting))))
              ;; the relay stays, ownerless for now; B edits it
              (should (gethash name efrit-sync-share--shares))
              (should-not (efrit-sync-share-owner share))
              (should (timerp (efrit-sync-share-owner-timer share)))
              (with-current-buffer b (goto-char (point-max)) (insert "B meanwhile\n"))
              (should (test-share--pump-equal (list relay b)))
              ;; A types while down
              (with-current-buffer mine (goto-char (point-min)) (insert "A down\n"))
              ;; A is back: owner again, site 1, everything converges
              (should (test-sh--pump (lambda () (eq (efrit-sync-link-state a-link) 'ready)) 3))
              (should (test-sh--pump (lambda () (eq (car (efrit-sync-host-peers)) (efrit-sync-share-owner share)))))
              (should-not (efrit-sync-share-owner-timer share))
              (should (test-share--pump-equal (list mine relay b) 5))
              (should (equal "A down\nfrom A\nB meanwhile\n" (test-share--text relay)))
              (should (= 1 (buffer-local-value 'efrit-sync-share--site mine)))
              (should (buffer-local-value 'efrit-sync-share--owned mine))
              ;; the owner's buffer kept its own mode and label through the snapshot
              (should (eq 'fundamental-mode (buffer-local-value 'major-mode mine)))
              (should (string-search "shared→local" (buffer-local-value 'mode-line-process mine)))
              (should-not (buffer-local-value 'buffer-read-only mine))
              ;; B's replica is site 2, not an owner: unshare there is refused, the replica stays
              (should (= 2 (buffer-local-value 'efrit-sync-share--site b)))
              (should-error (with-current-buffer b (efrit-unshare-buffer)) :type 'user-error)
              (should (with-current-buffer b (efrit-crdt-attached-p)))
              ;; A unshares: the relay ends as before
              (with-current-buffer mine (efrit-unshare-buffer))
              (should (test-sh--pump (lambda () (not (gethash name efrit-sync-share--shares)))))
              (should (test-sh--pump (lambda () (buffer-local-value 'buffer-read-only b))))))
        (dolist (buf (list mine relay b)) (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest test-sync-share-owner-grace-ends-the-relay-when-nobody-returns ()
  (test-sh--with-host-and-peer
    (efrit-sync-host-mode 1)
    (let* ((efrit-sync-share--shares (make-hash-table :test 'equal))
           (efrit-sync-share--replicas (make-hash-table :test 'equal))
           (efrit-sync-share-owner-grace-seconds 0.3)
           (a-link (test-share--connect 1 '("buffer:read" "buffer:write")))
           (mine (generate-new-buffer "gone.txt")))
      (unwind-protect
          (progn
            (with-current-buffer mine (insert "x"))
            (efrit-sync-share-to-host a-link mine)
            (should (test-sh--pump (lambda () (buffer-local-value 'efrit-sync-share--name mine))))
            (let ((name (buffer-local-value 'efrit-sync-share--name mine)))
              ;; A goes away for good: a user disconnect; the host sees a drop
              (efrit-sync-disconnect a-link)
              (should (test-sh--pump (lambda () (null (efrit-sync-host-peers)))))
              (should (gethash name efrit-sync-share--shares))
              (should (test-sh--pump (lambda () (not (gethash name efrit-sync-share--shares))) 3))))
        (when (buffer-live-p mine) (kill-buffer mine))))))

(defvar test-share--who nil)

(ert-deftest test-sync-share-authors-colour-other-devices-text ()
  "With `efrit-sync-share-authors-mode' on in B, text the host typed and
text A typed get overlays keyed by their labels, B's own text none;
the overlays follow new remote edits; the mode off removes them.
`efrit-sync-share-author-at' names the device at point."
  (test-share--with-share (host a-link a b-link b) "host text\n"
    (let ((efrit-sync-share-batch-idle-seconds 0.05)
          (efrit-sync-share-authors-refresh-seconds 0.05))
      (with-current-buffer a (goto-char (point-max)) (insert "A text\n"))
      (should (test-share--pump-equal (list host a b)))
      (with-current-buffer b
        (efrit-sync-share-authors-mode 1)
        (should efrit-sync-share-authors-mode)
        ;; two runs: the host's (site 0) and A's (site 1)
        (should (= 2 (length efrit-sync-share--authors)))
        (let ((sites (sort (mapcar (lambda (ov) (overlay-get ov 'efrit-sync-share-author)) efrit-sync-share--authors) #'<)))
          (should (equal '(0 1) sites)))
        (should (equal "local" (efrit-sync-share-author-at 1)))
        (should (equal (alist-get 'label (cl-find-if (lambda (d) (test-share--device-p d 1))
                                                     (efrit-sync-auth-devices)))
                       (efrit-sync-share-author-at (1+ (length "host text\n")))))
        ;; distinct backgrounds, from the pill palette
        (let ((bgs (mapcar (lambda (ov) (plist-get (overlay-get ov 'face) :background)) efrit-sync-share--authors)))
          (should (cl-every (lambda (bg) (string-prefix-p "#" bg)) bgs))
          (should-not (equal (car bgs) (cadr bgs)))))
      ;; a new remote edit extends the colouring once the refresh fires
      (with-current-buffer a (goto-char (point-max)) (insert "more A\n"))
      (should (test-share--pump-equal (list host a b)))
      (should (test-sh--pump (lambda ()
                               (with-current-buffer b
                                 (let ((ov (cl-find 1 efrit-sync-share--authors
                                                    :key (lambda (o) (overlay-get o 'efrit-sync-share-author)))))
                                   (and ov (= (overlay-end ov) (point-max))))))))
      ;; who-here lists the three with their character counts
      (with-current-buffer b
        (cl-letf (((symbol-function 'efrit-show-popup)
                   (lambda (_name text &optional _mode) (setq test-share--who text))))
          (efrit-sync-share-who-here))
        (should (string-search "site 0" test-share--who))
        (should (string-search "you" test-share--who))
        (should (string-search (format "%d chars typed" (length "A text\nmore A\n")) test-share--who))
        (efrit-sync-share-authors-mode -1)
        (should-not efrit-sync-share--authors)))))

(ert-deftest test-sync-share-check-compares-digests-and-resyncs ()
  "`efrit-sync-share-check' in a replica that agrees says so; in one
changed under the hooks it finds the difference and re-syncs; on the
host it sends the digest."
  (test-share--with-share (host a-link a b-link b) "same\n"
    (let ((msgs nil))
      (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format-message fmt args) msgs) nil)))
        (with-current-buffer a (efrit-sync-share-check))
        (should (test-sh--pump (lambda () (cl-some (lambda (m) (string-search "agrees with local" m)) msgs))))
        (with-current-buffer b
          (with-silent-modifications (goto-char 1) (insert "GHOST "))
          (efrit-sync-share-check))
        (should (test-sh--pump (lambda () (cl-some (lambda (m) (string-search "differs from local" m)) msgs))))
        (should (test-share--pump-equal (list host b) 5))
        (should (equal "same\n" (test-share--text b)))
        (with-current-buffer host (efrit-sync-share-check))
        ;; `format-message' curves the apostrophe: match around it
        (should (cl-some (lambda (m) (string-search "s copy (2 devices)" m)) msgs))))))

(ert-deftest test-sync-share-debug-ops-logs-each-batch ()
  (test-share--with-share (host a-link a b-link b) "x"
    (let ((efrit-sync-share-debug-ops t)
          (efrit-sync-share-batch-idle-seconds 0.05)
          (logged nil))
      (cl-letf (((symbol-function 'efrit-log)
                 (lambda (level fmt &rest args) (when (eq level 'debug) (push (apply #'format fmt args) logged)))))
        (with-current-buffer a (goto-char (point-max)) (insert "yz"))
        (should (test-share--pump-equal (list host a b)))
        (should (cl-some (lambda (l) (and (string-search "→ local" l) (string-search "insert \"yz\"" l))) logged))
        (should (cl-some (lambda (l) (string-search "← " l)) logged))))))

(provide 'test-sync-share)
;;; test-sync-share.el ends here
