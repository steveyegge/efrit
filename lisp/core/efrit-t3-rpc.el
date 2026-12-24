;;; efrit-t3-rpc.el --- T3 Code's RPC over WebSocket: envelope, auth bootstrap -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.29.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, comm

;;; Commentary:

;; The transport under efrit-t3: how an Emacs talks to a T3 Code
;; environment server as one more client, beside its web and mobile
;; apps.  Nothing here knows about threads; that is efrit-t3.el.
;;
;; T3 Code's RPC is Effect's RpcServer over a WebSocket at /ws, JSON
;; serialization: one JSON object per text frame.  Read from the
;; repository's own code and tests (packages/contracts/src/rpc.ts,
;; apps/server/src/ws.test.ts, terminal/OutputProtocol.ts), since the
;; Effect source is not here:
;;
;;   client → server  {"_tag":"Request","id":ID,"tag":METHOD,"payload":{…},"headers":[]}
;;                    {"_tag":"Ack","requestId":ID}
;;                    {"_tag":"Interrupt","requestId":ID,"interruptors":[]}
;;   server → client  {"_tag":"Chunk","requestId":ID,"values":[…]}
;;                    {"_tag":"Exit","requestId":ID,"exit":{"_tag":"Success","value":…}}
;;                    {"_tag":"Exit","requestId":ID,"exit":{"_tag":"Failure","cause":[…]}}
;;                    {"_tag":"Defect","defect":…}
;;                    {"_tag":"Pong"}   (every 20 s; nothing to answer)
;;
;; A unary call is a Request answered by one Exit; a subscription is a
;; Request followed by Chunks until an Exit.  Streams are windowed by
;; Acks (OutputProtocol.ts: eight chunks may be outstanding), so every
;; Chunk is acknowledged here as it is read.  A subscription ends from
;; our side with Interrupt.
;;
;; Authentication (docs/internals/04_environment-auth.md): the
;; environment issues its own sessions.  A pairing link carries a
;; bootstrap token (`#token=…` on its URL); POST /oauth/token
;; (form-urlencoded, RFC 8693 token exchange) turns it into a Bearer
;; access token with the scopes the pairing grant allows; POST
;; /api/auth/websocket-ticket/rpc with that token mints a short-lived
;; ticket; the socket URL is /ws?wsTicket=TICKET&orchestrationProtocol=2.
;; Plain Bearer is one of the server's session methods; DPoP binding
;; is not needed for it and not done here (a Bearer session cannot be
;; renewed; when it is revoked or expires, pair again).  The access
;; token is kept in `efrit-data-directory'/t3/ENV.json, mode 0600,
;; never in the socket URL.
;;
;; What the server lets a session do is its scopes, checked per RPC on
;; its side; a viewer needs orchestration:read, an approver
;; orchestration:operate.  Nothing on this side widens anything.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'url-parse)
(require 'url-util)
(require 'efrit-log)
(require 'efrit-config)
(require 'efrit-http)
(require 'efrit-websocket)

(defgroup efrit-t3 nil
  "T3 Code: watch and approve its threads from Emacs."
  :group 'efrit)

(defconst efrit-t3-orchestration-protocol 2
  "The orchestration protocol version this client speaks (the server refuses others with 426).")

(define-error 'efrit-t3-error "T3 Code error")

;;;; Credentials on disk

(defun efrit-t3--directory ()
  (let ((dir (expand-file-name "t3" efrit-data-directory)))
    (unless (file-directory-p dir)
      (with-file-modes #o700 (make-directory dir t)))
    dir))

(defun efrit-t3--credential-file (base-url)
  "Where BASE-URL's access token lives: one file per environment, by host and port."
  (let ((u (url-generic-parse-url base-url)))
    (expand-file-name (format "%s-%s.json" (url-host u) (or (url-portspec u) (if (equal (url-type u) "https") 443 80)))
                      (efrit-t3--directory))))

(defun efrit-t3-credential (base-url)
  "The saved credential plist for BASE-URL (:token :scope :issued), or nil."
  (let ((file (efrit-t3--credential-file base-url)))
    (when (file-readable-p file)
      (condition-case err
          (with-temp-buffer
            (insert-file-contents file)
            (let ((j (json-parse-buffer :object-type 'alist)))
              (list :token (alist-get 'token j) :scope (alist-get 'scope j) :issued (alist-get 'issued j))))
        (error (efrit-log 'warn "t3: credential file unreadable: %s" (error-message-string err)) nil)))))

(defun efrit-t3-save-credential (base-url token scope)
  "Save TOKEN with SCOPE for BASE-URL (file 0600)."
  (with-file-modes #o600
    (with-temp-file (efrit-t3--credential-file base-url)
      (insert (json-serialize `((token . ,token) (scope . ,(or scope ""))
                                (issued . ,(format-time-string "%FT%T%z")))))))
  token)

(defun efrit-t3-forget-credential (base-url)
  "Delete the saved credential for BASE-URL."
  (interactive (list (read-string "T3 environment URL: ")))
  (let ((file (efrit-t3--credential-file base-url)))
    (when (file-exists-p file) (delete-file file))))

;;;; Auth bootstrap (HTTP, through efrit-http's curl)

(defun efrit-t3-pairing-token-of (string)
  "The bootstrap token in STRING: a pairing URL's `#token=' or `?token=', or STRING itself."
  (cond
   ((string-match "[#?&]token=\\([^&#]+\\)" string) (url-unhex-string (match-string 1 string)))
   (t (string-trim string))))

(defun efrit-t3-base-url-of (string)
  "The environment's base URL in a pairing URL STRING (scheme://host:port), or nil."
  (when (string-match "\\`\\(https?://[^/?#]+\\)" string)
    (match-string 1 string)))

(defun efrit-t3--form (alist)
  "ALIST as application/x-www-form-urlencoded."
  (mapconcat (lambda (c) (concat (url-hexify-string (car c)) "=" (url-hexify-string (cdr c)))) alist "&"))

(defun efrit-t3-exchange-token (base-url bootstrap-token callback &optional label)
  "Turn BOOTSTRAP-TOKEN into a Bearer access token at BASE-URL; CALLBACK gets (TOKEN SCOPE ERROR).
RFC 8693 token exchange, as T3 Code's own clients do it (client-runtime
authorization/remote.ts).  LABEL is what this device is called in the
server's access list.  No DPoP: a Bearer session."
  (efrit-http-post-json
   (concat base-url "/oauth/token")
   (efrit-t3--form
    `(("grant_type" . "urn:ietf:params:oauth:grant-type:token-exchange")
      ("subject_token" . ,bootstrap-token)
      ("subject_token_type" . "urn:t3:params:oauth:token-type:environment-bootstrap")
      ("requested_token_type" . "urn:ietf:params:oauth:token-type:access_token")
      ("client_label" . ,(or label (format "efrit on %s" (system-name))))
      ("client_device_type" . "desktop")))
   (lambda (text error)
     (if error
         (funcall callback nil nil (format "token exchange failed: %s" error))
       (condition-case err
           (let* ((j (json-parse-string text :object-type 'alist))
                  (token (alist-get 'access_token j))
                  (type (alist-get 'token_type j)))
             (cond
              ((not (stringp token)) (funcall callback nil nil "token exchange: no access_token in the answer"))
              ((not (equal type "Bearer")) (funcall callback nil nil (format "token exchange: unexpected token_type %s" type)))
              (t (funcall callback token (alist-get 'scope j) nil))))
         (error (funcall callback nil nil (format "token exchange: bad JSON: %s" (error-message-string err)))))))
   ;; `:auth nil' would mean efrit's own API key; `ignore' is "no auth headers"
   :auth #'ignore :content-type "application/x-www-form-urlencoded" :label "t3 token exchange" :timeout 30))

(defun efrit-t3-websocket-ticket (base-url token callback)
  "Mint a WebSocket ticket at BASE-URL with the Bearer TOKEN; CALLBACK gets (TICKET ERROR).
`/api/auth/websocket-ticket/rpc' first; the bare path for older servers."
  (cl-labels ((ask (path retry)
                (efrit-http-post-json
                 (concat base-url path) ""
                 (lambda (text error)
                   (cond
                    ((and error retry (string-match-p "404" error)) (ask "/api/auth/websocket-ticket" nil))
                    (error (funcall callback nil (format "websocket ticket: %s" error)))
                    (t (condition-case err
                           (let ((ticket (alist-get 'ticket (json-parse-string text :object-type 'alist))))
                             (if (stringp ticket) (funcall callback ticket nil)
                               (funcall callback nil "websocket ticket: no ticket in the answer")))
                         (error (funcall callback nil (format "websocket ticket: bad JSON: %s" (error-message-string err))))))))
                 :auth #'ignore :headers `(("authorization" . ,(concat "Bearer " token)))
                 :content-type "application/json" :label "t3 websocket ticket" :timeout 30)))
    (ask "/api/auth/websocket-ticket/rpc" t)))

(defun efrit-t3-socket-url (base-url ticket)
  "The WebSocket URL for BASE-URL with TICKET: /ws, the ticket, the protocol version.
No `frameParts': whole frames.  Nothing but the ticket identifies us,
and it is single-use and short-lived."
  (let* ((u (url-generic-parse-url base-url))
         (scheme (if (equal (url-type u) "https") "wss" "ws"))
         (port (url-portspec u)))
    (format "%s://%s%s/ws?wsTicket=%s&orchestrationProtocol=%d"
            scheme (url-host u) (if port (format ":%d" port) "")
            (url-hexify-string ticket) efrit-t3-orchestration-protocol)))

;;;; The RPC session

(cl-defstruct (efrit-t3-rpc (:constructor efrit-t3-rpc--make))
  "One RPC session over one WebSocket."
  base-url websocket
  (next-id 1)
  ;; request id (string) → handler plist (:on-chunk :on-exit :tag)
  (pending (make-hash-table :test 'equal))
  on-open on-close
  (state 'connecting))

(defun efrit-t3-rpc-open-p (rpc)
  (and (eq (efrit-t3-rpc-state rpc) 'open)
       (efrit-websocket-open-p (efrit-t3-rpc-websocket rpc))))

(defun efrit-t3-rpc--send (rpc object)
  (efrit-websocket-send-text (efrit-t3-rpc-websocket rpc) (json-serialize object)))

(cl-defun efrit-t3-rpc-connect (base-url ticket &key on-open on-close)
  "Open an RPC session to BASE-URL with a WebSocket TICKET; return it.
ON-OPEN is called with the session when the socket is up; ON-CLOSE
with the session, a close code and a reason when it ends; every
pending request is then failed with that reason."
  (let* ((rpc (efrit-t3-rpc--make :base-url base-url :on-open on-open :on-close on-close))
         (ws (efrit-websocket-open
              (efrit-t3-socket-url base-url ticket)
              :on-open (lambda (_w)
                         (setf (efrit-t3-rpc-state rpc) 'open)
                         (when on-open (funcall on-open rpc)))
              :on-message (lambda (_w text kind)
                            (when (eq kind 'text) (efrit-t3-rpc--on-frame rpc text)))
              :on-close (lambda (_w code reason)
                          (setf (efrit-t3-rpc-state rpc) 'closed)
                          (efrit-t3-rpc--fail-all rpc (or reason (and code (format "closed (%d)" code)) "closed"))
                          (when on-close (funcall on-close rpc code reason)))
              :on-error (lambda (_w why) (efrit-log 'warn "t3 rpc %s: %s" base-url why)))))
    (setf (efrit-t3-rpc-websocket rpc) ws)
    rpc))

(defun efrit-t3-rpc-close (rpc)
  "End RPC: interrupt what is pending, close the socket."
  (when (efrit-t3-rpc-open-p rpc)
    (maphash (lambda (id _h)
               (ignore-errors (efrit-t3-rpc--send rpc `((_tag . "Interrupt") (requestId . ,id) (interruptors . [])))))
             (efrit-t3-rpc-pending rpc))
    (efrit-websocket-close (efrit-t3-rpc-websocket rpc) 1000 "client closing")))

(defun efrit-t3-rpc--fail-all (rpc why)
  (let ((handlers nil))
    (maphash (lambda (id h) (push (cons id h) handlers)) (efrit-t3-rpc-pending rpc))
    (clrhash (efrit-t3-rpc-pending rpc))
    (dolist (cell handlers)
      (when-let* ((fn (plist-get (cdr cell) :on-exit)))
        (condition-case err (funcall fn nil why)
          (error (efrit-log 'warn "t3 rpc exit handler failed: %s" (error-message-string err))))))))

(defun efrit-t3-rpc--on-frame (rpc text)
  "One JSON frame from the server."
  (let* ((frame (condition-case err
                    (json-parse-string text :object-type 'alist :array-type 'list
                                       :null-object :null :false-object :false)
                  (error (efrit-log 'warn "t3 rpc: bad JSON frame: %s" (error-message-string err)) nil)))
         (tag (alist-get '_tag frame))
         (id (alist-get 'requestId frame))
         (handler (and id (gethash id (efrit-t3-rpc-pending rpc)))))
    (pcase tag
      ("Pong" nil)
      ("Chunk"
       ;; acknowledge first: the server's window is eight chunks
       (when (efrit-t3-rpc-open-p rpc)
         (ignore-errors (efrit-t3-rpc--send rpc `((_tag . "Ack") (requestId . ,id)))))
       (when-let* ((fn (plist-get handler :on-chunk)))
         (dolist (value (alist-get 'values frame))
           (condition-case err (funcall fn value)
             (error (efrit-log 'warn "t3 rpc chunk handler (%s) failed: %s" (plist-get handler :tag) (error-message-string err)))))))
      ("Exit"
       (when handler
         (remhash id (efrit-t3-rpc-pending rpc))
         (let* ((exit (alist-get 'exit frame))
                (ok (equal (alist-get '_tag exit) "Success")))
           (when-let* ((fn (plist-get handler :on-exit)))
             (condition-case err
                 (if ok
                     (funcall fn (alist-get 'value exit) nil)
                   (funcall fn nil (efrit-t3-rpc--cause-text (alist-get 'cause exit))))
               (error (efrit-log 'warn "t3 rpc exit handler (%s) failed: %s" (plist-get handler :tag) (error-message-string err))))))))
      ("Defect"
       (efrit-log 'warn "t3 rpc defect: %S" (alist-get 'defect frame)))
      (_ (efrit-log 'debug "t3 rpc: frame %s ignored" tag)))))

(defun efrit-t3-rpc--cause-text (cause)
  "A failure CAUSE (Effect's encoding: a list of entries) as one line."
  (cond
   ((null cause) "failed")
   ((listp cause)
    (mapconcat (lambda (c)
                 (let ((tag (alist-get '_tag c)))
                   (cond
                    ((equal tag "Interrupt") "interrupted")
                    ((alist-get 'error c)
                     (let ((e (alist-get 'error c)))
                       (if (listp e)
                           (or (alist-get 'message e) (format "%s" (or (alist-get '_tag e) e)))
                         (format "%s" e))))
                    ((alist-get 'defect c) (format "defect: %S" (alist-get 'defect c)))
                    (t (format "%S" c)))))
               cause "; "))
   (t (format "%S" cause))))

(defun efrit-t3-rpc--request (rpc tag payload on-chunk on-exit)
  "Send a Request of TAG with PAYLOAD; return its id.
ON-CHUNK gets each streamed value; ON-EXIT gets (VALUE ERROR) once."
  (unless (efrit-t3-rpc-open-p rpc)
    (signal 'efrit-t3-error (list "not connected")))
  (let ((id (number-to-string (cl-incf (efrit-t3-rpc-next-id rpc)))))
    (puthash id (list :tag tag :on-chunk on-chunk :on-exit on-exit) (efrit-t3-rpc-pending rpc))
    (efrit-t3-rpc--send rpc `((_tag . "Request") (id . ,id) (tag . ,tag)
                              (payload . ,(or payload (make-hash-table))) (headers . [])))
    id))

(defun efrit-t3-rpc-call (rpc tag payload callback)
  "A unary RPC: TAG with PAYLOAD (an alist); CALLBACK gets (VALUE ERROR)."
  (efrit-t3-rpc--request rpc tag payload nil callback))

(defun efrit-t3-rpc-subscribe (rpc tag payload on-value &optional on-end)
  "A streaming RPC: TAG with PAYLOAD; ON-VALUE gets each value; ON-END (VALUE ERROR) when it ends.
Returns the request id, for `efrit-t3-rpc-unsubscribe'."
  (efrit-t3-rpc--request rpc tag payload on-value on-end))

(defun efrit-t3-rpc-unsubscribe (rpc id)
  "Interrupt request ID; its on-end is not called again."
  (when (gethash id (efrit-t3-rpc-pending rpc))
    (remhash id (efrit-t3-rpc-pending rpc))
    (when (efrit-t3-rpc-open-p rpc)
      (ignore-errors (efrit-t3-rpc--send rpc `((_tag . "Interrupt") (requestId . ,id) (interruptors . [])))))))

(defun efrit-t3-rpc-call-sync (rpc tag payload &optional seconds)
  "`efrit-t3-rpc-call' and wait up to SECONDS (default 30) for the answer.
Returns the value or signals `efrit-t3-error'.  C-g cancels the wait."
  (let ((done nil) (value nil) (err nil))
    (efrit-t3-rpc-call rpc tag payload (lambda (v e) (setq value v err e done t)))
    (let ((deadline (time-add (current-time) (or seconds 30))))
      (while (and (not done) (time-less-p (current-time) deadline))
        (accept-process-output nil 0.05)))
    (cond (err (signal 'efrit-t3-error (list err)))
          ((not done) (signal 'efrit-t3-error (list (format "%s: no answer in %ss" tag (or seconds 30)))))
          (t value))))

;;;; The whole bootstrap in one call

(cl-defun efrit-t3-rpc-connect-with-credential (base-url &key pairing on-open on-close label)
  "Connect to BASE-URL: pair with PAIRING (a code or pairing URL) when given, else use the saved token.
Mints a ticket, opens the socket, saves a newly exchanged token.
ON-OPEN/ON-CLOSE as `efrit-t3-rpc-connect'.  Errors reach ON-CLOSE
as a reason with a nil code, so one path reports every failure."
  (cl-labels ((fail (why)
                (efrit-log 'warn "t3: %s" why)
                (when on-close (funcall on-close nil nil why)))
              (with-token (token)
                (efrit-t3-websocket-ticket
                 base-url token
                 (lambda (ticket error)
                   (if error (fail error)
                     (efrit-t3-rpc-connect base-url ticket :on-open on-open :on-close on-close))))))
    (if pairing
        (efrit-t3-exchange-token
         base-url (efrit-t3-pairing-token-of pairing)
         (lambda (token scope error)
           (if error (fail error)
             (efrit-t3-save-credential base-url token scope)
             (efrit-log 'info "t3: paired with %s (%s)" base-url scope)
             (with-token token)))
         label)
      (if-let* ((cred (efrit-t3-credential base-url)))
          (with-token (plist-get cred :token))
        (fail (format "no credential for %s; pair with a pairing code first" base-url))))))

(provide 'efrit-t3-rpc)

;;; efrit-t3-rpc.el ends here
