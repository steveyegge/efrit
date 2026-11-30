;;; test-websocket.el --- efrit-websocket against a small Python server -*- lexical-binding: t; -*-

;;; Commentary:

;; The server is test/fixtures/ws-echo-server.py (standard library
;; only).  Plain ws:// here: the sandbox Emacs has no GnuTLS; wss://
;; is `open-network-stream :type tls', the same call every Emacs TLS
;; client makes.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-websocket)

(defvar test-ws--server nil)
(defvar test-ws--port nil)

(defun test-ws--script ()
  (expand-file-name "fixtures/ws-echo-server.py"
                    (file-name-directory (or load-file-name buffer-file-name
                                             (locate-library "test-websocket")))))

(defun test-ws--start-server ()
  "Start the Python server once per Emacs; return its port."
  (unless (and test-ws--server (process-live-p test-ws--server))
    (let ((out ""))
      (setq test-ws--server
            (make-process :name "ws-echo-server" :noquery t
                          :command (list "python3" "-I" (test-ws--script))
                          :filter (lambda (_p s) (setq out (concat out s)))))
      (let ((deadline (time-add (current-time) 10)))
        (while (and (not (string-match "\\([0-9]+\\)\n" out)) (time-less-p (current-time) deadline))
          (accept-process-output nil 0.05)))
      (unless (string-match "\\([0-9]+\\)\n" out)
        (error "ws server did not start: %s" out))
      (setq test-ws--port (string-to-number (match-string 1 out)))
      (set-process-filter test-ws--server nil)))
  test-ws--port)

(defun test-ws--pump (pred &optional seconds)
  (let ((deadline (time-add (current-time) (or seconds 5))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defmacro test-ws--with-connection (var &rest body)
  "Open VAR to the test server, run BODY with `got' (messages) and `closed' bound, close."
  (declare (indent 1))
  `(let* ((port (test-ws--start-server))
          (got nil) (closed nil) (errors nil) (opened nil)
          (,var (efrit-websocket-open (format "ws://127.0.0.1:%d/echo" port)
                                      :on-open (lambda (_w) (setq opened t))
                                      :on-message (lambda (_w m kind) (push (cons kind m) got))
                                      :on-close (lambda (_w code reason) (setq closed (list code reason)))
                                      :on-error (lambda (_w why) (push why errors)))))
     (ignore got closed errors opened)
     (unwind-protect
         (progn
           (should (test-ws--pump (lambda () opened)))
           (should (efrit-websocket-open-p ,var))
           ,@body)
       (when (memq (efrit-websocket-state ,var) '(open connecting))
         (efrit-websocket-close ,var))
       (test-ws--pump (lambda () (eq (efrit-websocket-state ,var) 'closed)) 2))))

(ert-deftest test-websocket-accept-key-matches-the-rfc-vector ()
  (should (equal "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" (efrit-websocket-accept-for "dGhlIHNhbXBsZSBub25jZQ=="))))

(ert-deftest test-websocket-rejects-a-non-websocket-url ()
  (should-error (efrit-websocket-open "http://127.0.0.1:1/") :type 'efrit-websocket-error))

(ert-deftest test-websocket-echo-text-binary-and-unicode ()
  "Text round-trips as multibyte, binary as unibyte; non-ASCII survives UTF-8."
  (skip-unless (executable-find "python3"))
  (test-ws--with-connection ws
    (efrit-websocket-send-text ws "echo:hello")
    (should (test-ws--pump (lambda () got)))
    (should (equal '(text . "hello") (car got)))
    (setq got nil)
    (efrit-websocket-send-text ws "echo:ĉapelo — 日本語")
    (should (test-ws--pump (lambda () got)))
    (should (equal '(text . "ĉapelo — 日本語") (car got)))
    (should (multibyte-string-p (cdar got)))
    (setq got nil)
    (efrit-websocket-send-binary ws (unibyte-string 0 1 2 255))
    (should (test-ws--pump (lambda () got)))
    (should (eq 'binary (caar got)))
    (should (equal (unibyte-string 0 1 2 255) (cdar got)))))

(ert-deftest test-websocket-reassembles-fragments-and-long-frames ()
  "Three continuation frames come back as one message; 16-bit and 64-bit
lengths are read and written (a 70000-byte send uses the 64-bit form)."
  (skip-unless (executable-find "python3"))
  (test-ws--with-connection ws
    (efrit-websocket-send-text ws "frag:abcdefghij")
    (should (test-ws--pump (lambda () got)))
    (should (equal '(text . "abcdefghij") (car got)))
    (setq got nil)
    (efrit-websocket-send-text ws "big:300")
    (should (test-ws--pump (lambda () got)))
    (should (= 300 (length (cdar got))))
    (setq got nil)
    (efrit-websocket-send-text ws "big:70000")
    (should (test-ws--pump (lambda () got)))
    (should (= 70000 (length (cdar got))))
    (setq got nil)
    ;; our own long frame: echoed by the default branch
    (let ((long (make-string 70000 ?y)))
      (efrit-websocket-send-text ws long)
      (should (test-ws--pump (lambda () got)))
      (should (equal long (cdar got))))))

(ert-deftest test-websocket-answers-ping-with-the-same-payload ()
  (skip-unless (executable-find "python3"))
  (test-ws--with-connection ws
    (efrit-websocket-send-text ws "ping:tick")
    (should (test-ws--pump (lambda () got)))
    (should (equal '(text . "pong-ok") (car got)))))

(ert-deftest test-websocket-server-close-is-echoed-and-reported ()
  (skip-unless (executable-find "python3"))
  (test-ws--with-connection ws
    (efrit-websocket-send-text ws "close:1001:going away")
    (should (test-ws--pump (lambda () closed)))
    (should (equal '(1001 "going away") closed))
    (should (eq (efrit-websocket-state ws) 'closed))
    (should-error (efrit-websocket-send-text ws "x") :type 'efrit-websocket-error)))

(ert-deftest test-websocket-client-close-handshake ()
  (skip-unless (executable-find "python3"))
  (test-ws--with-connection ws
    (efrit-websocket-close ws 1000 "bye")
    (should (test-ws--pump (lambda () closed)))
    (should (= 1000 (car closed)))
    (should-not errors)))

(ert-deftest test-websocket-protocol-violations-close-the-connection ()
  "A masked server frame and invalid UTF-8 in a text frame each end the
connection with an error reported and a close code."
  (skip-unless (executable-find "python3"))
  (test-ws--with-connection ws
    (efrit-websocket-send-text ws "bad-mask")
    (should (test-ws--pump (lambda () closed)))
    (should (cl-some (lambda (e) (string-search "masked" e)) errors))
    (should (equal 1002 (car closed))))
  (test-ws--with-connection ws
    (efrit-websocket-send-text ws "bad-utf8")
    (should (test-ws--pump (lambda () closed)))
    (should (cl-some (lambda (e) (string-search "UTF-8" e)) errors))
    (should (equal 1007 (car closed)))))

(ert-deftest test-websocket-handshake-refusal-reports-and-closes ()
  "A plain HTTP server (no upgrade) is a handshake failure, not a hang."
  (skip-unless (executable-find "python3"))
  (let* ((out "")
         (http (make-process :name "plain-http" :noquery t
                             :command (list "python3" "-I" "-c"
                                            "import http.server,socketserver,sys\nclass H(http.server.BaseHTTPRequestHandler):\n  def do_GET(self):\n    self.send_response(404); self.end_headers()\n  def log_message(self,*a): pass\ns=socketserver.TCPServer(('127.0.0.1',0),H)\nprint(s.server_address[1],flush=True)\ns.serve_forever()\n")
                             :filter (lambda (_p s) (setq out (concat out s))))))
    (unwind-protect
        (progn
          (should (test-ws--pump (lambda () (string-match "\\([0-9]+\\)\n" out))))
          (let* ((port (string-to-number (match-string 1 out)))
                 (errors nil) (closed nil)
                 (ws (efrit-websocket-open (format "ws://127.0.0.1:%d/" port)
                                           :on-error (lambda (_w why) (push why errors))
                                           :on-close (lambda (_w c r) (setq closed (list c r))))))
            (should (test-ws--pump (lambda () closed)))
            (should (cl-some (lambda (e) (string-search "refused" e)) errors))
            (should (eq (efrit-websocket-state ws) 'closed))))
      (when (process-live-p http) (delete-process http)))))

(provide 'test-websocket)
;;; test-websocket.el ends here
