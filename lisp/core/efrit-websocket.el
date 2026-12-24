;;; efrit-websocket.el --- A WebSocket client over Emacs network streams -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.29.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, comm

;;; Commentary:

;; RFC 6455, the client side, on `open-network-stream' (plain or TLS,
;; so GnuTLS and the Network Security Manager do what they do for any
;; Emacs connection).  Written for efrit-t3 (T3 Code's RPC is
;; WebSocket) and kept small on purpose: text and binary messages,
;; fragments reassembled, ping answered with pong, close handshake,
;; and nothing else — no extensions, no subprotocol negotiation
;; unless asked, no automatic reconnect (the caller knows whether it
;; wants one).
;;
;; Why not websocket.el: efrit ships without MELPA dependencies, and
;; the part of RFC 6455 a client needs is three hundred lines.  The
;; handshake key check and the masking are tested against the RFC's
;; own vectors and a Python server.
;;
;; Security notes.  The client masks every frame it sends, as the RFC
;; requires.  Frames from the server are checked: a masked server
;; frame, a control frame over 125 bytes or fragmented, a reserved
;; opcode, an unknown continuation and a payload over
;; `efrit-websocket-max-message-bytes' all close the connection with
;; a protocol-error code.  Text payloads are decoded as UTF-8; a
;; payload that is not UTF-8 closes with 1007.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'efrit-log)

(defgroup efrit-websocket nil
  "WebSocket client."
  :group 'efrit)

(defcustom efrit-websocket-max-message-bytes (* 16 1024 1024)
  "Largest message (after reassembly) accepted from a server."
  :type 'integer
  :group 'efrit-websocket)

(defcustom efrit-websocket-connect-timeout 20
  "Seconds from `efrit-websocket-open' to the server's handshake reply before giving up.
One clock for the TCP connect, the TLS handshake and the HTTP upgrade:
an unreachable host fails on it instead of freezing Emacs for the
kernel's connect timeout."
  :type 'number
  :group 'efrit-websocket)

(defconst efrit-websocket--poll-seconds 0.25
  "How often the connect clock looks at a connecting socket.
A lookup or a route failure leaves the process `failed' without a
sentinel event (process.c sets the status and not the tick); the
clock is what notices it.")

(defconst efrit-websocket--guid "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
  "The constant RFC 6455 appends to the client key.")

(define-error 'efrit-websocket-error "WebSocket error")

;;;; The connection object

(cl-defstruct (efrit-websocket (:constructor efrit-websocket--make))
  "One WebSocket connection."
  url process
  (state 'connecting)        ; connecting | open | closing | closed
  key                        ; the Sec-WebSocket-Key we sent
  inbox                      ; unibyte buffer of unread bytes
  on-open on-message on-close on-error
  ;; a message under reassembly: (OPCODE BYTES . PARTS), BYTES the
  ;; length so far, PARTS newest first
  fragment
  close-code close-reason
  ;; the connect clock
  timer
  ;; the HTTP upgrade request until the socket is open and it went out
  ;; (last, so a connection from before the slot keeps its layout on reload)
  request)

(defun efrit-websocket-open-p (ws)
  "Non-nil while WS can send."
  (and (eq (efrit-websocket-state ws) 'open)
       (process-live-p (efrit-websocket-process ws))))

(defun efrit-websocket--display-url (ws)
  "WS's URL for a log line: without the query, which carries the ticket."
  (car (split-string (efrit-websocket-url ws) "?")))

;;;; Opening

(defun efrit-websocket--random-bytes (n)
  "N bytes from the system's random source, unibyte; signals when they do not come.
For the handshake key only: the masks come from `random'."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (unless (and (zerop (call-process "head" "/dev/urandom" t nil "-c" (number-to-string n)))
                 (= (buffer-size) n))
      (signal 'efrit-websocket-error (list (format "cannot read %d random bytes" n))))
    (buffer-string)))

(defun efrit-websocket--mask ()
  "Four mask bytes for one frame.
RFC 6455 wants a mask the server cannot predict, not a secret: `random'
is enough, and a process per frame (one per pong) is not."
  (unibyte-string (random 256) (random 256) (random 256) (random 256)))

(defun efrit-websocket-accept-for (key)
  "The Sec-WebSocket-Accept value a server must return for client KEY."
  (base64-encode-string (secure-hash 'sha1 (concat key efrit-websocket--guid) nil nil t) t))

(cl-defun efrit-websocket-open (url &key on-open on-message on-close on-error headers protocols)
  "Open a WebSocket to URL (ws:// or wss://) and return the connection.
ON-OPEN is called with the connection once the handshake succeeds.
ON-MESSAGE is called with the connection, the message (a string;
multibyte text for text frames, unibyte for binary) and the kind
\(`text' or `binary').  ON-CLOSE is called with the connection, the
close code (an integer, or nil when the socket just went away) and
the reason string; once.  ON-ERROR is called with the connection and
an error message when the connection or the handshake fails or the
server breaks the protocol; ON-CLOSE follows.  HEADERS is an alist of
extra request headers (an authorization header, say); PROTOCOLS a
list of subprotocol names to offer.  wss:// goes through GnuTLS and
the Network Security Manager as `open-network-stream' arranges.

The connection is opened with `:nowait t': this returns at once with
the connection `connecting', the upgrade request goes out from the
sentinel once the socket (and for wss://, the TLS handshake) is up,
and every outcome, a refused host included, arrives through the
callbacks after this returned."
  (let* ((parsed (url-generic-parse-url url))
         (scheme (url-type parsed))
         (tls (equal scheme "wss"))
         (host (url-host parsed))
         (port (or (url-portspec parsed) (if tls 443 80)))
         (path (let ((p (url-filename parsed))) (if (string-empty-p p) "/" p)))
         (key (base64-encode-string (efrit-websocket--random-bytes 16) t))
         (ws (efrit-websocket--make :url url :key key
                                    :inbox (generate-new-buffer " *efrit-websocket*" t)
                                    :on-open on-open :on-message on-message
                                    :on-close on-close :on-error on-error)))
    (unless (member scheme '("ws" "wss"))
      (signal 'efrit-websocket-error (list (format "not a WebSocket URL: %s" url))))
    (with-current-buffer (efrit-websocket-inbox ws) (set-buffer-multibyte nil))
    (setf (efrit-websocket-request ws)
          (concat (format "GET %s HTTP/1.1\r\n" path)
                  (format "Host: %s\r\n" (if (= port (if tls 443 80)) host (format "%s:%d" host port)))
                  "Upgrade: websocket\r\nConnection: Upgrade\r\n"
                  (format "Sec-WebSocket-Key: %s\r\n" key)
                  "Sec-WebSocket-Version: 13\r\n"
                  (if protocols (format "Sec-WebSocket-Protocol: %s\r\n" (string-join protocols ", ")) "")
                  (mapconcat (lambda (h) (format "%s: %s\r\n" (car h) (cdr h))) headers "")
                  "\r\n"))
    (let ((deadline (time-add (current-time) efrit-websocket-connect-timeout)))
      (setf (efrit-websocket-timer ws)
            (run-with-timer efrit-websocket--poll-seconds efrit-websocket--poll-seconds
                            #'efrit-websocket--tick ws deadline)))
    (let ((proc (condition-case err
                    (open-network-stream (format "efrit-websocket %s" host) nil host port
                                         :type (if tls 'tls 'plain) :coding 'binary :nowait t)
                  (error (run-with-timer 0 nil #'efrit-websocket--fail ws
                                         (format "connection: %s" (error-message-string err)))
                         nil))))
      (when proc
        (setf (efrit-websocket-process ws) proc)
        (set-process-query-on-exit-flag proc nil)
        (set-process-filter proc (lambda (_p bytes) (efrit-websocket--filter ws bytes)))
        (set-process-sentinel proc (lambda (_p event) (efrit-websocket--sentinel ws event)))))
    ws))

(defun efrit-websocket--tick (ws deadline)
  "The connect clock of WS: a process Emacs failed without a sentinel
event fails the open now; a handshake still pending past DEADLINE
times out.  Nothing to do once the handshake is over."
  (let ((proc (efrit-websocket-process ws)))
    (cond
     ((not (eq (efrit-websocket-state ws) 'connecting))
      (when (timerp (efrit-websocket-timer ws)) (cancel-timer (efrit-websocket-timer ws))))
     ((and proc (eq (process-status proc) 'failed))
      (efrit-websocket--fail ws (format "connection failed: %s" (efrit-websocket--failed-process-text proc))))
     ((time-less-p deadline (current-time))
      (efrit-websocket--fail ws "handshake timed out")))))

(defun efrit-websocket--failed-process-text (process)
  "What Emacs recorded about PROCESS's failure, for a message.
The record is a string (a name lookup), an errno, or an error's data
\(ERROR-SYMBOL STRING... . CONTACT): the strings are the message; the
contact plist is not printed, its sentinel closes over the URL and
the ticket in it.  Call it only when the status is `failed': on a
process still connecting `process-exit-status' reads past the end of
the status list."
  (let ((data (process-exit-status process)))
    (cond ((stringp data) data)
          ((consp data)
           (let ((parts (if (symbolp (car data)) (cdr data) data)))
             (if (stringp (car parts))
                 (string-join (seq-take-while #'stringp parts) ": ")
               (format "%s" (car data)))))
          (t (format "%s" data)))))

(defun efrit-websocket--fail (ws why)
  "Report WHY through ON-ERROR and close WS without a close frame.
Once WS is closed a later failure (the deadline after a refusal, say)
reports nothing more."
  (unless (eq (efrit-websocket-state ws) 'closed)
    (efrit-log 'warn "websocket %s: %s" (efrit-websocket--display-url ws) why)
    (when-let* ((fn (efrit-websocket-on-error ws)))
      (condition-case err (funcall fn ws why)
        (error (efrit-log 'warn "websocket on-error failed: %s" (error-message-string err)))))
    (efrit-websocket--finish ws nil why)))

(defun efrit-websocket--finish (ws code reason)
  "WS is over: drop the process, run ON-CLOSE once with CODE and REASON."
  (unless (eq (efrit-websocket-state ws) 'closed)
    (setf (efrit-websocket-state ws) 'closed
          (efrit-websocket-close-code ws) (or (efrit-websocket-close-code ws) code)
          (efrit-websocket-close-reason ws) (or (efrit-websocket-close-reason ws) reason))
    (when (timerp (efrit-websocket-timer ws)) (cancel-timer (efrit-websocket-timer ws)))
    ;; deleted even when already dead: a `failed' process stays in
    ;; `process-list' until something deletes it
    (let ((proc (efrit-websocket-process ws)))
      (when (processp proc)
        (set-process-sentinel proc nil)
        (set-process-filter proc nil)
        (delete-process proc)))
    (when (buffer-live-p (efrit-websocket-inbox ws)) (kill-buffer (efrit-websocket-inbox ws)))
    (when-let* ((fn (efrit-websocket-on-close ws)))
      (condition-case err (funcall fn ws (efrit-websocket-close-code ws) (efrit-websocket-close-reason ws))
        (error (efrit-log 'warn "websocket on-close failed: %s" (error-message-string err)))))))

(defun efrit-websocket--sentinel (ws event)
  "`open' (the socket, and for wss:// the TLS handshake, is up) sends the upgrade request.
Anything else while connecting (`failed with code N' for a refused or
unreachable host) fails the open; after it, the connection is over."
  (cond
   ((string-prefix-p "open" event)
    ;; the request goes once and is then dropped: its URL carries the ticket
    (when-let* ((request (and (eq (efrit-websocket-state ws) 'connecting) (efrit-websocket-request ws))))
      (setf (efrit-websocket-request ws) nil)
      (condition-case err
          (process-send-string (efrit-websocket-process ws) request)
        (error (efrit-websocket--fail ws (format "request: %s" (error-message-string err)))))))
   ((eq (efrit-websocket-state ws) 'connecting)
    (efrit-websocket--fail ws (format "connection %s" (string-trim event))))
   (t (efrit-websocket--finish ws nil (string-trim event)))))

;;;; Reading

(defun efrit-websocket--filter (ws bytes)
  (when (buffer-live-p (efrit-websocket-inbox ws))
    (with-current-buffer (efrit-websocket-inbox ws)
      (goto-char (point-max))
      (insert bytes))
    (condition-case err
        (if (eq (efrit-websocket-state ws) 'connecting)
            (efrit-websocket--read-handshake ws)
          (efrit-websocket--read-frames ws))
      (error (efrit-websocket--fail ws (format "reader: %s" (error-message-string err)))))))

(defun efrit-websocket--read-handshake (ws)
  "Parse the server's 101 reply once it is complete; then read frames."
  (with-current-buffer (efrit-websocket-inbox ws)
    (goto-char (point-min))
    (when (search-forward "\r\n\r\n" nil t)
      (let* ((end (point))
             (head (buffer-substring (point-min) end))
             (lines (split-string head "\r\n" t))
             (status (car lines))
             (accept nil))
        (dolist (l (cdr lines))
          (when (string-match "\\`sec-websocket-accept:[ \t]*\\(.*?\\)[ \t]*\\'" (downcase l))
            ;; the value's case matters; take it from the original line
            (setq accept (string-trim (substring l (1+ (string-search ":" l)))))))
        (delete-region (point-min) end)
        (cond
         ((not (string-match-p "\\`HTTP/1\\.1 101" status))
          (efrit-websocket--fail ws (format "handshake refused: %s" status)))
         ((not (equal accept (efrit-websocket-accept-for (efrit-websocket-key ws))))
          (efrit-websocket--fail ws "handshake: bad Sec-WebSocket-Accept"))
         (t
          (when (timerp (efrit-websocket-timer ws)) (cancel-timer (efrit-websocket-timer ws)))
          (setf (efrit-websocket-state ws) 'open)
          (efrit-log 'info "websocket open: %s" (efrit-websocket--display-url ws))
          (when-let* ((fn (efrit-websocket-on-open ws)))
            (condition-case err (funcall fn ws)
              (error (efrit-log 'warn "websocket on-open failed: %s" (error-message-string err)))))
          ;; bytes after the headers are the first frames
          (efrit-websocket--read-frames ws)))))))

(defun efrit-websocket--read-frames (ws)
  "Consume every complete frame in the inbox."
  (let ((again t))
    (while (and again (buffer-live-p (efrit-websocket-inbox ws))
                (memq (efrit-websocket-state ws) '(open closing)))
      (setq again
            (with-current-buffer (efrit-websocket-inbox ws)
              (when (>= (buffer-size) 2)
                (let* ((b0 (char-after 1)) (b1 (char-after 2))
                       (fin (/= 0 (logand b0 #x80)))
                       (rsv (logand b0 #x70))
                       (opcode (logand b0 #x0f))
                       (masked (/= 0 (logand b1 #x80)))
                       (len (logand b1 #x7f))
                       (pos 3))
                  (cond
                   ((= len 126)
                    (when (>= (buffer-size) 4)
                      (setq len (logior (ash (char-after 3) 8) (char-after 4)) pos 5)))
                   ((= len 127)
                    (when (>= (buffer-size) 10)
                      (setq len 0)
                      (dotimes (i 8) (setq len (logior (ash len 8) (char-after (+ 3 i)))))
                      (setq pos 11))))
                  (cond
                   ;; the length field itself is still incomplete
                   ((and (memq (logand b1 #x7f) '(126 127)) (= pos 3)) nil)
                   ((/= rsv 0) (efrit-websocket--protocol-error ws 1002 "reserved bits set") nil)
                   (masked (efrit-websocket--protocol-error ws 1002 "server frame is masked") nil)
                   ((> len efrit-websocket-max-message-bytes)
                    (efrit-websocket--protocol-error ws 1009 "frame too large") nil)
                   ((< (buffer-size) (+ (1- pos) len)) nil)
                   (t
                    (let ((payload (buffer-substring pos (+ pos len))))
                      (delete-region 1 (+ pos len))
                      (efrit-websocket--on-frame ws fin opcode payload)
                      t))))))))))

(defun efrit-websocket--on-frame (ws fin opcode payload)
  "Act on one complete frame of WS: OPCODE with PAYLOAD (unibyte), FIN set or not."
  (pcase opcode
    ((or 1 2 0)
     (cond
      ;; nothing is delivered once the close started: a server that
      ;; ignores our close must not go on feeding the caller
      ((not (eq (efrit-websocket-state ws) 'open)) nil)
      ;; a fragment of a data message
      ((and (/= opcode 0) (not fin))
       (if (efrit-websocket-fragment ws)
           (efrit-websocket--protocol-error ws 1002 "new message inside a fragmented one")
         (setf (efrit-websocket-fragment ws) (cons opcode (cons (length payload) (list payload))))))
      ((= opcode 0)
       (let ((frag (efrit-websocket-fragment ws)))
         (cond
          ((not frag)
           (efrit-websocket--protocol-error ws 1002 "continuation without a start"))
          ;; a running count: summing the parts again per continuation
          ;; made a hundred thousand one-byte frames quadratic
          ((> (+ (cadr frag) (length payload)) efrit-websocket-max-message-bytes)
           ;; the protocol error clears the fragment: nothing of it is delivered
           (efrit-websocket--protocol-error ws 1009 "message too large"))
          (t
           (push payload (cddr frag))
           (setcar (cdr frag) (+ (cadr frag) (length payload)))
           (when fin
             (setf (efrit-websocket-fragment ws) nil)
             (efrit-websocket--deliver ws (car frag) (apply #'concat (nreverse (cddr frag)))))))))
      (t (efrit-websocket--deliver ws opcode payload))))
    (8 (efrit-websocket--on-close-frame ws payload))
    (9 (if (or (not fin) (> (length payload) 125))
           (efrit-websocket--protocol-error ws 1002 "bad ping")
         (when (efrit-websocket-open-p ws)
           (efrit-websocket--send-frame ws 10 payload))))
    (10 nil)                             ; pong: nothing waits on it
    (_ (efrit-websocket--protocol-error ws 1002 (format "reserved opcode %d" opcode)))))

(defun efrit-websocket--utf8 (bytes)
  "BYTES decoded as UTF-8, or nil when they are not UTF-8.
`decode-coding-string' never fails: it keeps a bad byte as an eight-bit
raw character (#x3fff80..#x3fffff), which is how we tell."
  (let ((text (decode-coding-string bytes 'utf-8 t)))
    (and (not (string-match-p "[\x3fff80-\x3fffff]" text)) text)))

(defun efrit-websocket--deliver (ws opcode payload)
  "Hand a complete message to ON-MESSAGE: text decoded as UTF-8, binary as is."
  (let ((text (if (= opcode 1) (efrit-websocket--utf8 payload) payload)))
    (if (and (= opcode 1) (null text))
        (efrit-websocket--protocol-error ws 1007 "text frame is not UTF-8")
      (when-let* ((fn (efrit-websocket-on-message ws)))
        (condition-case err
            (funcall fn ws text (if (= opcode 1) 'text 'binary))
          (error (efrit-log 'warn "websocket on-message failed: %s" (error-message-string err))))))))

(defun efrit-websocket--on-close-frame (ws payload)
  "The server sent close: echo it (if we did not start it), then finish."
  (let ((code (and (>= (length payload) 2) (logior (ash (aref payload 0) 8) (aref payload 1))))
        (reason (and (> (length payload) 2) (efrit-websocket--utf8 (substring payload 2)))))
    (when (eq (efrit-websocket-state ws) 'open)
      (setf (efrit-websocket-state ws) 'closing)
      (ignore-errors (efrit-websocket--send-frame ws 8 (if code (substring payload 0 2) ""))))
    (efrit-websocket--finish ws code reason)))

(defun efrit-websocket--protocol-error (ws code why)
  "The server broke the protocol: close with CODE, report WHY.
Whatever is left in the inbox is dropped: nothing after a bad frame
is trusted, and the reader must not see the same bad bytes twice."
  (when (buffer-live-p (efrit-websocket-inbox ws))
    (with-current-buffer (efrit-websocket-inbox ws) (erase-buffer)))
  (setf (efrit-websocket-fragment ws) nil)
  (efrit-log 'warn "websocket %s: %s" (efrit-websocket--display-url ws) why)
  (when-let* ((fn (efrit-websocket-on-error ws)))
    (condition-case err (funcall fn ws why)
      (error (efrit-log 'warn "websocket on-error failed: %s" (error-message-string err)))))
  (efrit-websocket-close ws code why))

;;;; Writing

(defun efrit-websocket--send-frame (ws opcode payload)
  "Send one masked frame of OPCODE with PAYLOAD (a unibyte string)."
  (let* ((proc (efrit-websocket-process ws))
         (len (length payload))
         (mask (efrit-websocket--mask))
         (masked (let ((out (make-string len 0)))
                   (dotimes (i len)
                     (aset out i (logxor (aref payload i) (aref mask (% i 4)))))
                   out))
         (header (cond
                  ((< len 126) (unibyte-string (logior #x80 opcode) (logior #x80 len)))
                  ((< len 65536) (unibyte-string (logior #x80 opcode) (logior #x80 126) (ash len -8) (logand len 255)))
                  (t (apply #'unibyte-string (logior #x80 opcode) (logior #x80 127)
                            (mapcar (lambda (i) (logand (ash len (- (* 8 (- 7 i)))) 255)) (number-sequence 0 7)))))))
    (unless (process-live-p proc)
      (signal 'efrit-websocket-error (list "connection is closed")))
    (process-send-string proc (concat header mask masked))))

(defun efrit-websocket-send-text (ws text)
  "Send TEXT (a string) as one text message on WS."
  (unless (efrit-websocket-open-p ws)
    (signal 'efrit-websocket-error (list "WebSocket is not open")))
  (efrit-websocket--send-frame ws 1 (encode-coding-string text 'utf-8)))

(defun efrit-websocket-send-binary (ws bytes)
  "Send BYTES (a unibyte string) as one binary message on WS."
  (unless (efrit-websocket-open-p ws)
    (signal 'efrit-websocket-error (list "WebSocket is not open")))
  (efrit-websocket--send-frame ws 2 bytes))

(defun efrit-websocket-ping (ws &optional payload)
  "Send a ping on WS; the server's pong is read and dropped."
  (when (efrit-websocket-open-p ws)
    (efrit-websocket--send-frame ws 9 (or payload ""))))

(defun efrit-websocket-close (ws &optional code reason)
  "Start the close handshake on WS with CODE (default 1000) and REASON.
The connection ends when the server echoes the close, or at once when
it is already gone; ON-CLOSE runs then."
  (pcase (efrit-websocket-state ws)
    ('open
     (setf (efrit-websocket-state ws) 'closing
           (efrit-websocket-close-code ws) (or code 1000)
           (efrit-websocket-close-reason ws) reason)
     (condition-case nil
         (efrit-websocket--send-frame
          ws 8 (concat (unibyte-string (ash (or code 1000) -8) (logand (or code 1000) 255))
                       (if reason (encode-coding-string reason 'utf-8) "")))
       (error (efrit-websocket--finish ws code reason)))
     ;; a server that never answers the close must not hold the process
     (run-with-timer 5 nil (lambda () (efrit-websocket--finish ws code reason))))
    ('connecting (efrit-websocket--finish ws code (or reason "closed before open")))
    (_ nil)))

(provide 'efrit-websocket)

;;; efrit-websocket.el ends here
