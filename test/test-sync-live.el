;;; test-sync-live.el --- efrit-sync over a real link, when one is named -*- lexical-binding: t; -*-

;;; Commentary:

;; The socket tests (test-sync-host, test-sync-share) run host and
;; peers in one Emacs over a local socket.  These run the peer side
;; against a host that already runs somewhere else, over the real
;; transport (ssh forward or TLS), so what they see is the ssh config,
;; the forward, the pin, the latency.  They are skipped unless
;; `EFRIT_TEST_SYNC_HOST' names the host: a TRAMP-style ssh host, or
;; `tls:HOST:PORT' (then `EFRIT_TEST_SYNC_PAIRING_CODE' must carry a
;; TLS pairing code the first time).  `EFRIT_TEST_SYNC_PAIRING_CODE'
;; pairs this device when it is not paired yet; it must carry
;; `session:read' and `buffer:read'.
;;
;; The host must share a buffer named by `EFRIT_TEST_SYNC_BUFFER'
;; (default `efrit-live-test.txt'); the tests only read it, and type
;; into it when the device has `buffer:write'.
;;
;;   EFRIT_TEST_SYNC_HOST=mybox EFRIT_TEST_SYNC_PAIRING_CODE=EFRIT-… \
;;     emacs -Q --batch -L … -l ert -l test/test-sync-live.el -f ert-run-tests-batch-and-exit
;;
;; Nothing here is a fixture of this repository: the host, its
;; sessions and its shared buffer are whatever the person running it
;; set up.  The assertions are about the link, not their content.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sync-peer)
(require 'efrit-sync-share)

(defun test-live--host () (getenv "EFRIT_TEST_SYNC_HOST"))
(defun test-live--code () (let ((c (getenv "EFRIT_TEST_SYNC_PAIRING_CODE"))) (and c (not (string-empty-p c)) c)))
(defun test-live--buffer-name () (or (getenv "EFRIT_TEST_SYNC_BUFFER") "efrit-live-test.txt"))

(defun test-live--pump (pred &optional seconds)
  "Run the event loop until PRED is non-nil or SECONDS (default 30: a real network) pass."
  (let ((deadline (time-add (current-time) (or seconds 30))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.1))
    (funcall pred)))

(defvar test-live--link nil
  "The link the live tests share; opened by the first, closed by `test-live--teardown'.")

(defun test-live--connect ()
  "The live link, ready; connects (and pairs, with the code) the first time."
  (unless (and test-live--link (eq (efrit-sync-link-state test-live--link) 'ready))
    (setq test-live--link (efrit-sync-connect (test-live--host) (test-live--code)))
    (unless (test-live--pump (lambda () (memq (efrit-sync-link-state test-live--link) '(ready closed))) 60)
      (ert-fail (format "no welcome from %s in 60 s (state %s)" (test-live--host) (efrit-sync-link-state test-live--link))))
    (unless (eq (efrit-sync-link-state test-live--link) 'ready)
      (ert-fail (format "link to %s closed during the handshake; check the pairing code and `efrit-sync-remote-socket-path'"
                        (test-live--host)))))
  test-live--link)

(defun test-live--teardown ()
  (when test-live--link
    (efrit-sync-peer-close test-live--link "live test done")
    (setq test-live--link nil)))

(ert-deftest test-sync-live-connects-and-lists-sessions ()
  "Over the real transport: the handshake completes, the scopes arrive,
the session list comes back (maybe empty)."
  (skip-unless (test-live--host))
  (let ((link (test-live--connect)))
    (should (member "session:read" (efrit-sync-link-scopes link)))
    (should (stringp (efrit-sync-link-host-id link)))
    ;; `session.list' is answered by a `sessions' frame without a ref
    ;; (it fills the link's slot); a `buffer.list' reply proves the
    ;; request/reply round trip
    (let ((got nil))
      (efrit-sync-link-request link (efrit-sync-wire-frame "buffer.list") (lambda (r) (setq got r)))
      (should (test-live--pump (lambda () got)))
      (should (member (efrit-sync-wire-type got) '("ok" "denied")))
      (message "live: %s offers %d session(s), %d shared buffer(s)" (test-live--host)
               (length (efrit-sync-link-sessions link))
               (if (equal (efrit-sync-wire-type got) "ok") (length (efrit-sync-wire-get got "buffers")) 0)))))

(ert-deftest test-sync-live-opens-the-shared-buffer-and-checks-it ()
  "The host's shared buffer opens as a replica with the host's text; the
check command agrees with the host; with buffer:write a line typed here
reaches the host and comes back in the digest."
  (skip-unless (test-live--host))
  (let* ((link (test-live--connect))
         (name (test-live--buffer-name))
         (efrit-sync-share-batch-idle-seconds 0.1)
         (replica (save-window-excursion (efrit-sync-open-buffer link name)))
         (msgs nil))
    (unwind-protect
        (progn
          (should (test-live--pump (lambda () (with-current-buffer replica (efrit-crdt-attached-p)))))
          (with-current-buffer replica
            (should efrit-sync-share-mode)
            (should (string-search (efrit-sync-link-name link) mode-line-process))
            ;; the "agrees with" message comes from the reply callback,
            ;; during the pump: the stub must cover the pump too
            (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format-message fmt args) msgs) nil)))
              (efrit-sync-share-check)
              (should (test-live--pump (lambda () (cl-some (lambda (m) (string-search "agrees with" m)) msgs)))))
            (when (member "buffer:write" (efrit-sync-link-scopes link))
              (let ((line (format "live test from %s at %s\n" (system-name) (format-time-string "%FT%T"))))
                (goto-char (point-max))
                (insert line)
                ;; the host applies it and the next check still agrees
                (setq msgs nil)
                (should (test-live--pump (lambda () (null efrit-sync-share--outbox))))
                (accept-process-output nil 1)
                (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format-message fmt args) msgs) nil)))
                  (efrit-sync-share-check)
                  (should (test-live--pump (lambda () (cl-some (lambda (m) (string-search "agrees with" m)) msgs)))))))))
      (kill-buffer replica))))

(ert-deftest test-sync-live-survives-a-forced-drop ()
  "The transport process is killed from here: the link reconnects by
itself and the replica subscribes again with the same text."
  (skip-unless (test-live--host))
  (let* ((efrit-sync-reconnect-seconds 1)
         (link (test-live--connect))
         (name (test-live--buffer-name))
         (replica (save-window-excursion (efrit-sync-open-buffer link name))))
    (unwind-protect
        (progn
          (should (test-live--pump (lambda () (with-current-buffer replica (efrit-crdt-attached-p)))))
          (let ((text (with-current-buffer replica (buffer-string)))
                (site (buffer-local-value 'efrit-sync-share--site replica)))
            ;; kill the socket (and the forward, when there is one) under the link
            (delete-process (efrit-sync-link-process link))
            (should (test-live--pump (lambda () (eq (efrit-sync-link-state link) 'reconnecting)) 10))
            (should (test-live--pump (lambda () (eq (efrit-sync-link-state link) 'ready)) 60))
            (should (test-live--pump (lambda () (with-current-buffer replica
                                                  (and (efrit-crdt-attached-p) (not efrit-sync-share--awaiting-snapshot))))))
            (with-current-buffer replica
              (should (equal text (buffer-string)))
              ;; the host gives the same device its site back
              (should (eql site efrit-sync-share--site)))))
      (kill-buffer replica)
      (test-live--teardown))))

(provide 'test-sync-live)
;;; test-sync-live.el ends here
