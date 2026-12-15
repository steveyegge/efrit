;;; efrit-sync-wire.el --- Frames and event serialization for efrit-sync -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, comm

;;; Commentary:

;; The bottom of efrit-sync: what crosses the wire and how.
;;
;; A frame is a 4-byte big-endian length followed by that many bytes
;; of UTF-8 JSON, one object per frame.  Every object has a "t" (the
;; frame type, a string).  JSON and not printed Lisp: a peer-supplied
;; string is never handed to `read' (crdt.el does, and `#.' and
;; oversized structures are then the peer's to send; a read error
;; under `ignore-errors' stalled its connection for good).  Frames
;; over `efrit-sync-max-frame-bytes' close the connection.
;;
;; Events: the host's `efrit-publish' events carry Lisp values (faces,
;; markers, hash tables, closures in button properties).  Only the
;; fields named in `efrit-sync-event-fields' leave the host, converted
;; by `efrit-sync-event-json'; anything else is dropped there, by
;; construction, so a new event field is private until someone lists
;; it.  `text-delta' is not an event on the wire: the host sends the
;; whole message so far as `message.updated' (coalesced), so a peer
;; that resumes or drops a frame still renders the right text.
;;
;; Capabilities: `hello' carries "capabilities", an array of strings
;; from `efrit-sync-capabilities'; the host answers with its own list
;; in `welcome'.  Each side keeps the intersection and sends the fields
;; below only to a side that announced the capability.  A `hello'
;; without the array is a peer from before the list existed: it gets
;; no capability, and the transcript says it is outdated.
;;
;; "epoch": `buf.snapshot' and the `ok' of `buffer.share' carry
;; "epoch", the number of times the host identified the buffer's text
;; (a new epoch means new ids); `buf.op' and `buffer.op' carry the
;; "epoch" their ops were made under, and an op from another epoch is
;; dropped.
;;
;; "seq": each sender numbers its `buf.op'/`buffer.op' frames per
;; buffer ("seq", from 1); `buf.snapshot' and `buf.digest' carry
;; "seen", an array of [site seq] pairs with the last frame the host
;; took from each site (its own under site 0).  A frame whose seq is
;; not the next one for its site means a lost or repeated frame and
;; the receiver asks for a snapshot.
;;
;; "expect": the host pushes nothing a peer did not ask for.  Instead
;; of an unasked `buf.snapshot' it sends `buf.stale' {buffer, reason}
;; and the peer sends `buffer.resync'; instead of an unasked
;; `sessions' it sends `sessions.changed' and the peer sends
;; `session.list'.  The peer drops a `snapshot', `buf.snapshot' or
;; `sessions' it has no outstanding request for.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'efrit-log)

(defgroup efrit-sync nil
  "One agent session, many Emacsen."
  :group 'efrit)

(defcustom efrit-sync-max-frame-bytes (* 4 1024 1024)
  "Longest frame accepted from a peer, in bytes.  A longer one closes the link."
  :type 'integer
  :group 'efrit-sync)

(defcustom efrit-sync-max-handshake-frame-bytes 8192
  "Longest frame accepted from a peer that has not authenticated yet.
A `hello' is a key and a nonce, an `auth' a signature and a label:
a few hundred bytes.  Anyone who reaches the listener sends these,
so the budget before the handshake is done is small."
  :type 'integer
  :group 'efrit-sync)

(defconst efrit-sync-protocol-version 1
  "The wire protocol this Emacs speaks.  Sent in `hello'; the host refuses others.
What a side can do beyond the base protocol travels as
`efrit-sync-capabilities', not as a number.")

(defconst efrit-sync-capabilities '("epoch" "seq" "expect")
  "What this Emacs can do beyond the base protocol, as strings.
Announced in `hello' (peer) and `welcome' (host); each side keeps the
intersection (`efrit-sync-capabilities-of') and sends a capability's
fields only to a side that announced it.  See the Commentary for what
each one puts on the wire.")

(define-error 'efrit-sync-protocol-error "efrit-sync: protocol error")

;;;; Frames

(defun efrit-sync-wire-encode (object)
  "The frame bytes (a unibyte string) for OBJECT, an alist with string keys.
Values may be strings, numbers, t, :false, :null, lists and alists;
the JSON is `json-serialize' output."
  (let* ((json (encode-coding-string (json-serialize object) 'utf-8))
         (n (length json)))
    (when (> n efrit-sync-max-frame-bytes)
      (signal 'efrit-sync-protocol-error (list 'frame-too-large n)))
    (concat (unibyte-string (logand (ash n -24) 255) (logand (ash n -16) 255)
                            (logand (ash n -8) 255) (logand n 255))
            json)))

(defun efrit-sync-wire-feed (inbox bytes &optional handshake)
  "Append BYTES to INBOX, a unibyte buffer, and return the complete frames in it.
Each frame is returned parsed: an alist with symbol keys (objects),
vectors for arrays, `:false' and `:null' kept distinct from nil.  A
partial frame stays in INBOX for the next feed.  A length over
`efrit-sync-max-frame-bytes' or JSON that does not parse signals
`efrit-sync-protocol-error'; the caller closes the link.

HANDSHAKE non-nil means the sender has not authenticated: a frame is
capped at `efrit-sync-max-handshake-frame-bytes' and parsed into a
hash table with string keys, so an unauthenticated peer interns no
symbols (an interned symbol is never freed).  `efrit-sync-wire-type'
and `efrit-sync-wire-get' read both shapes."
  (with-current-buffer inbox
    (set-buffer-multibyte nil)
    (goto-char (point-max))
    (insert bytes)
    (let ((frames nil) (done nil)
          (max (if handshake efrit-sync-max-handshake-frame-bytes efrit-sync-max-frame-bytes)))
      (while (not done)
        (goto-char (point-min))
        (if (< (buffer-size) 4)
            (setq done t)
          (let ((n (logior (ash (char-after 1) 24) (ash (char-after 2) 16)
                           (ash (char-after 3) 8) (char-after 4))))
            (when (> n max)
              (signal 'efrit-sync-protocol-error (list 'frame-too-large n)))
            (if (< (buffer-size) (+ 4 n))
                (setq done t)
              (let ((text (decode-coding-string (buffer-substring 5 (+ 5 n)) 'utf-8)))
                (delete-region 1 (+ 5 n))
                (push (condition-case err
                          (json-parse-string text :object-type (if handshake 'hash-table 'alist) :array-type 'array
                                             :null-object :null :false-object :false)
                        (error (signal 'efrit-sync-protocol-error (list 'bad-json (error-message-string err)))))
                      frames))))))
      (nreverse frames))))

(defun efrit-sync-wire-type (frame)
  "FRAME's type, a string, or nil when it has none."
  (let ((v (if (hash-table-p frame)
               (gethash "t" frame)
             (alist-get 't frame nil nil (lambda (a b) (equal (format "%s" a) (format "%s" b)))))))
    (and (stringp v) v)))

(defun efrit-sync-wire-get (frame key)
  "FRAME's value for KEY (a string); objects came back with symbol keys.
A handshake frame (a hash table, see `efrit-sync-wire-feed') keeps
its keys as strings."
  (if (hash-table-p frame)
      (gethash key frame)
    (alist-get (intern key) frame)))

(defun efrit-sync-wire-as-alist (value)
  "VALUE, a frame read with HANDSHAKE (objects as hash tables), in the alist shape.
For a frame that arrived in the same feed as the `auth' that finished
the handshake: the peer is authenticated by the time it is dispatched,
so its keys may be interned now.  Any other VALUE comes back as is."
  (cond
   ((hash-table-p value)
    (let ((out nil))
      (maphash (lambda (k v) (push (cons (intern k) (efrit-sync-wire-as-alist v)) out)) value)
      (nreverse out)))
   ((vectorp value) (vconcat (mapcar #'efrit-sync-wire-as-alist value)))
   (t value)))

(defun efrit-sync-wire-frame (type &rest fields)
  "An outgoing frame alist of TYPE with FIELDS, a plist of string keys."
  (let ((out (list (cons 't type))))
    (while fields
      (push (cons (intern (car fields)) (cadr fields)) out)
      (setq fields (cddr fields)))
    (nreverse out)))

;;;; Capabilities

(defun efrit-sync-capabilities-announced-p (frame)
  "Whether FRAME (a `hello' or `welcome') carries a capabilities array at all.
A side that sends none is from before the list existed."
  (vectorp (efrit-sync-wire-get frame "capabilities")))

(defun efrit-sync-capabilities-of (frame)
  "The capabilities FRAME announces that this Emacs has too, a list of strings.
Nil for a frame without the array, and for one that names nothing we
know."
  (let ((announced (efrit-sync-wire-get frame "capabilities")))
    (when (vectorp announced)
      (cl-remove-if-not (lambda (c) (and (stringp c) (member c efrit-sync-capabilities)))
                        (append announced nil)))))

(defun efrit-sync-with-capabilities (frame)
  "FRAME with this Emacs's capabilities added (for a `hello' or `welcome')."
  (append frame (list (cons 'capabilities (vconcat efrit-sync-capabilities)))))

;;;; Events

(defconst efrit-sync-event-fields
  '((turn-start :input)
    (text-end)
    (tool-start :tool :tool-id :input)
    (tool-result :tool :tool-id :result :success :elapsed)
    (note :text :kind :face :replaces)
    (question :question :options :kind)
    (question-answered :response)
    (steer :text) (steered :text) (steer-queued :text) (queued :text :count)
    (status :status)
    (review-start :calls :model)
    (review-verdict :verdict :reason)
    (review-skipped :reason)
    (review-escalated :count :reason :batch)
    (turn-complete :stop-reason :completion-message)
    (approval-changed :level) (model-changed :model)
    (todos-changed)
    (prompt-open :label) (prompt-closed :label)
    (prompt-answered-unattended :label :answer :why)
    ;; a modal prompt a peer with session:approve may answer (0.27):
    ;; options are (NAME LABEL) pairs, detail the text the menu shows
    (prompt :prompt-id :label :kind :detail :options)
    (prompt-answered :prompt-id :label :answer :by)
    (directory-changed)
    (sandbox-reviewer-grant :cap :target :confidence)
    (permission :tool :decision)
    (guard-redirect :counts)
    (sources :refs :dropped)
    (look-back-start) (look-back :status) (look-back-verdict :verdict :why) (look-back-continued :count)
    (permission-deferred :cap :target :tool) (permission-answered :answer :tool)
    (timer-set :id :text :at :every) (timer-fired :id :text) (timer-cancelled :id)
    ;; a handoff gave the session a new id: peers move their
    ;; subscription (0.33.2)
    (session-renamed :new-id)
    (handoff :from)
    (api-response :usage :stop-reason)
    ;; added by efrit-sync itself (not on the bus today)
    (message.updated :message-id :text (:streaming . boolean))
    (user-input :text :kind)
    (queue-changed :texts)
    (session-meta :model :approval :directory :title :status :directories))
  "Per event type, the fields that may leave the host.
Anything not listed stays local.  `:session-id' and `:time' are
always sent.  A field written as (KEY . boolean) is sent as JSON
true/false (nil is false, not null).  The review `:prompt' (the full
reviewer message, which quotes code) is deliberately absent: a peer
sees the verdict.")

(defun efrit-sync--json-string (string)
  "STRING without text properties and without raw bytes.
`json-serialize' refuses a string that holds an eight-bit raw
character (a tool's `cat' of a binary file, kept by
`decode-coding-string'); such a string in a logged event would fail
every send and resend of it.  Each raw byte becomes U+FFFD."
  (let ((text (substring-no-properties string)))
    (unless (multibyte-string-p text)
      (setq text (string-to-multibyte text)))
    (if (string-match-p "[\x3fff80-\x3fffff]" text)
        (replace-regexp-in-string "[\x3fff80-\x3fffff]" "�" text t t)
      text)))

(defun efrit-sync--json-value (value)
  "VALUE as something `json-serialize' takes, or nil when it cannot be sent.
Strings lose their text properties; symbols become their names;
numbers pass; t stays t; lists and vectors convert element-wise with
unsendable elements dropped; hash tables with string keys become
objects; markers, buffers, functions, overlays and other objects are
dropped (nil)."
  (cond
   ((null value) nil)
   ((eq value t) t)
   ((stringp value) (efrit-sync--json-string value))
   ((numberp value) (if (and (floatp value) (or (isnan value) (= value 1.0e+INF) (= value -1.0e+INF)))
                        nil value))
   ((symbolp value) (symbol-name value))
   ((vectorp value) (vconcat (delq nil (mapcar #'efrit-sync--json-value (append value nil)))))
   ((hash-table-p value)
    (let ((out nil))
      (maphash (lambda (k v)
                 (when (or (stringp k) (symbolp k))
                   (let ((jv (efrit-sync--json-value v)))
                     (when (or jv (null v))
                       (push (cons (intern (format "%s" k)) (or jv :null)) out)))))
               value)
      (nreverse out)))
   ((and (consp value) (consp (car value)) (keywordp (caar value)))
    ;; an alist with keyword keys: an object
    (let ((out nil))
      (dolist (cell value)
        (let ((jv (efrit-sync--json-value (cdr cell))))
          (when (or jv (null (cdr cell)))
            (push (cons (intern (substring (symbol-name (car cell)) 1)) (or jv :null)) out))))
      (nreverse out)))
   ((and (consp value) (listp (cdr value)))
    (vconcat (delq nil (mapcar #'efrit-sync--json-value value))))
   (t nil)))

(defun efrit-sync-event-json (event)
  "EVENT (an `efrit-publish' alist) as a wire frame of type \"event\", or nil.
Nil when the event type is not in `efrit-sync-event-fields': such
events are local.  The frame carries the event type as \"ev\", the
session id, the time as a float, and the listed fields with their
keyword names minus the colon."
  (let* ((type (alist-get :type event))
         (spec (assq type efrit-sync-event-fields)))
    (when spec
      (let ((out (list (cons 't "event")
                       (cons 'ev (symbol-name type))
                       (cons 'session (or (efrit-sync--json-value (alist-get :session-id event)) :null))
                       (cons 'time (float-time (or (alist-get :time event) (current-time)))))))
        (dolist (field (cdr spec))
          (let* ((key (if (consp field) (car field) field))
                 (boolean (and (consp field) (eq (cdr field) 'boolean)))
                 (cell (assq key event)))
            (when cell
              (let ((jv (efrit-sync--json-value (cdr cell))))
                (push (cons (intern (substring (symbol-name key) 1))
                            (cond (boolean (if (cdr cell) t :false))
                                  (jv)
                                  (t :null)))
                      out)))))
        (nreverse out)))))

(defun efrit-sync-event-from-json (frame)
  "The `efrit-publish'-shaped alist for an incoming event FRAME, or nil.
Keys come back as keywords; the session id as `:session-id'; arrays
as lists; \"status\", \"kind\", \"face\", \"verdict\", \"decision\",
\"level\" and \"stop-reason\" values are symbols again where the
renderers compare with `eq'.  Everything else stays a string: the
renderers take strings for text, tool names and results."
  (when (equal (efrit-sync-wire-type frame) "event")
    (let* ((ev (efrit-sync-wire-get frame "ev"))
           ;; `intern-soft': the types and the symbolic values the
           ;; renderers know exist already; an unknown one from the
           ;; host is not worth a symbol that is never freed
           (type (and (stringp ev) (intern-soft ev)))
           (symbolic '(status kind face verdict decision level))
           (out nil))
      (when (and type (assq type efrit-sync-event-fields))
        (dolist (cell frame)
          (let ((k (car cell)) (v (cdr cell)))
            (pcase k
              ('t nil) ('ev nil)
              ('session (push (cons :session-id (and (stringp v) v)) out))
              ('time (push (cons :time (and (numberp v) (time-convert v 'list))) out))
              (_ (push (cons (intern (concat ":" (symbol-name k)))
                             (if (memq k symbolic)
                                 (and (stringp v) (intern-soft v))
                               (efrit-sync--lisp-value v)))
                       out)))))
        (cons (cons :type type) (cons (cons :remote t) (nreverse out)))))))

(defun efrit-sync--lisp-value (value)
  "VALUE from a parsed frame as the renderers expect it.
Arrays become lists at every depth (the prompt options are pairs
inside a list); JSON null and false become nil; objects (alists with
symbol keys) and scalars pass."
  (cond
   ((or (eq value :null) (eq value :false)) nil)
   ((vectorp value) (mapcar #'efrit-sync--lisp-value (append value nil)))
   (t value)))

(provide 'efrit-sync-wire)

;;; efrit-sync-wire.el ends here
