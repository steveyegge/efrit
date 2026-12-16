;;; efrit-api-stream.el --- Streaming Messages API transport over curl -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; `url-retrieve' gives neither a usable byte-level filter nor a clean
;; way to abort a request in flight.  This transport runs curl as a
;; subprocess (what plz.el does underneath) and:
;;
;; - parses the Anthropic SSE stream *incrementally* in the process
;;   filter, calling ON-TEXT with each assistant text delta so the
;;   agent buffer can render as tokens arrive;
;; - reassembles the final message -- text blocks, tool_use blocks
;;   with their JSON-accumulated input, thinking blocks with their
;;   signature (a thinking block without text or signature is dropped:
;;   the API refuses it on replay), stop_reason, usage -- into the
;;   same hash-table shape `efrit-api-parse-response' produces, so
;;   `efrit-loop-handle-response' and everything downstream are
;;   unchanged;
;; - is cancellable: `efrit-api-stream-cancel' signals the process;
;;   remaining tool_use deltas are dropped and the callback gets an
;;   `interrupted' error;
;; - treats a stall (no data for `efrit-api-stream-stall-seconds')
;;   as degraded success when partial text exists (minuet's rule):
;;   the caller receives the text that arrived with stop_reason
;;   "end_turn" and a :partial marker, rather than nothing; a tool
;;   call cut in half is dropped, never run with what arrived.
;;
;; `efrit-api-request-transforms' and `efrit-api-extra-body' apply
;; here exactly as in the url-retrieve path.  The curl program is
;; `efrit-api-stream-curl-program'; tests point it at a script that
;; emits a canned stream.
;;
;; Credentials never appear on the command line: the URL and the
;; headers are passed through a temp config file read with
;; `curl --config' (`efrit-http-write-curl-config'), which is deleted
;; when the process exits.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'efrit-common)
(require 'efrit-api)
(require 'efrit-http)            ; efrit-http-write-curl-config
(require 'efrit-chat-response)   ; efrit-response-usage in the sentinel
(require 'efrit-log)
(require 'efrit-config)          ; efrit-config-data-file, for the empty-answer dump

(defgroup efrit-api-stream nil
  "Streaming transport."
  :group 'efrit
  :prefix "efrit-api-stream-")

(defcustom efrit-api-stream-curl-program "curl"
  "Program used for streaming requests.  Must accept curl's arguments."
  :type 'string
  :group 'efrit-api-stream)

(define-obsolete-variable-alias 'efrit-api-stream-timeout
  'efrit-api-stream-stall-seconds "0.12.12")

(defcustom efrit-api-stream-stall-seconds 300
  "Seconds without any data arriving before the request is killed.
A stall guard, not a cap on the whole answer: a long reply that keeps
streaming is never cut (the old `--max-time' did that at 300 s), a
dead connection is.  Implemented with curl's `--speed-time' and
`--speed-limit 1'.  Partial content received before a stall is
delivered as a degraded success."
  :type 'integer
  :group 'efrit-api-stream)

(defcustom efrit-api-streaming (and (executable-find "curl") t)
  "When non-nil, the agentic loop streams responses via curl.
When nil (or curl is missing) the url-retrieve path is used."
  :type 'boolean
  :group 'efrit-api-stream)

;;; Request state

(cl-defstruct (efrit-api-stream (:constructor efrit-api-stream--make))
  process config-file
  callback on-text
  (buffer "")            ; unparsed tail of the SSE stream
  (blocks nil)           ; list of (INDEX . HASH) in reverse
  (json-acc nil)         ; alist INDEX -> input_json pieces, newest first
  message                ; hash from message_start (usage, model, id)
  stop-reason usage
  (finished nil) (partial nil) (cancelled nil)
  (error-body "")
  (started nil)           ; float-time the request left, for the log
  (context nil)           ; (URL MODEL TRANSPORT PURPOSE) for error messages
  (session-id nil)        ; `efrit-current-session-id' when the request left
  (pending nil)           ; alist INDEX -> alist KEY -> delta pieces, newest first
  (body nil)              ; the encoded request body, kept for an empty-answer dump
  (raw nil)               ; raw SSE chunks, newest first, up to `efrit-api-stream-raw-max-bytes'
  (raw-bytes 0))

(defvar efrit-api-stream--active nil
  "List of in-flight `efrit-api-stream' structs.")

;;; SSE parsing

(defun efrit-api-stream--tool-input (name json)
  "The input hash of tool_use NAME from its accumulated JSON text.
Empty text is an empty object.  Text that does not parse becomes an
object holding only the parse error under `efrit-tool-use-bad-input-key':
a call whose arguments never arrived must not run with empty ones.
The loop reads the mark with `efrit-tool-use-bad-input' and answers
the call with an error result instead of running it."
  (condition-case err
      (if (string-empty-p json)
          (make-hash-table :test 'equal)
        (json-parse-string json :object-type 'hash-table :array-type 'array))
    (error
     (efrit-log 'warn "tool_use %s: input JSON did not parse (%s); the call will not run"
                name (error-message-string err))
     (let ((input (make-hash-table :test 'equal)))
       (puthash efrit-tool-use-bad-input-key
                (format "the input JSON of this tool call did not parse (%s; %d characters received)"
                        (error-message-string err) (length json))
                input)
       input))))

;; Deltas are collected as lists of pieces and joined once, at the
;; block's stop or when the blocks are read: `concat' onto the growing
;; string copied the whole block at every delta, quadratic in the
;; block's size, inside the process filter.

(defun efrit-api-stream--push-delta (st idx key piece)
  "Queue PIECE for KEY of block IDX in ST; `efrit-api-stream--settle' joins it."
  (let ((block-cell (assoc idx (efrit-api-stream-pending st))))
    (unless block-cell
      (setq block-cell (cons idx nil))
      (push block-cell (efrit-api-stream-pending st)))
    (let ((key-cell (assoc key (cdr block-cell))))
      (if key-cell
          (push piece (cdr key-cell))
        (push (cons key (list piece)) (cdr block-cell))))))

(defun efrit-api-stream--settle (st &optional idx)
  "Join the queued deltas of block IDX (every block when nil) into its hash in ST.
Idempotent: a settled block has nothing queued until the next delta."
  (let (kept)
    (dolist (block-cell (efrit-api-stream-pending st))
      (if (and idx (not (equal idx (car block-cell))))
          (push block-cell kept)
        (when-let* ((blk (cdr (assoc (car block-cell) (efrit-api-stream-blocks st)))))
          (pcase-dolist (`(,key . ,pieces) (cdr block-cell))
            (puthash key (concat (or (gethash key blk) "") (mapconcat #'identity (nreverse pieces) "")) blk)))))
    (setf (efrit-api-stream-pending st) (nreverse kept))))

(defun efrit-api-stream--json-text (acc)
  "The input JSON text of the json-acc cell ACC, its pieces joined."
  (mapconcat #'identity (reverse (cdr acc)) ""))

(defun efrit-api-stream--handle-event (st event data)
  "Fold one SSE EVENT with parsed DATA (hash) into ST."
  (pcase event
    ("message_start"
     (let ((msg (gethash "message" data)))
       (setf (efrit-api-stream-message st) msg
             (efrit-api-stream-usage st) (gethash "usage" msg))))
    ("content_block_start"
     (let* ((idx (gethash "index" data))
            (blk (copy-hash-table (gethash "content_block" data))))
       (when (equal (gethash "type" blk) "tool_use")
         ;; input arrives as JSON deltas; start empty
         (push (cons idx nil) (efrit-api-stream-json-acc st)))
       (when (equal (gethash "type" blk) "text")
         (puthash "text" (or (gethash "text" blk) "") blk))
       (push (cons idx blk) (efrit-api-stream-blocks st))))
    ("content_block_delta"
     (let* ((idx (gethash "index" data))
            (delta (gethash "delta" data))
            (blk (cdr (assoc idx (efrit-api-stream-blocks st)))))
       (when blk
         (pcase (gethash "type" delta)
           ("text_delta"
            (let ((text (gethash "text" delta)))
              (efrit-api-stream--push-delta st idx "text" text)
              (when-let* ((fn (efrit-api-stream-on-text st)))
                (condition-case err (funcall fn text)
                  (error (efrit-log 'warn "on-text callback: %s" (error-message-string err)))))))
           ("input_json_delta"
            (let ((cell (assoc idx (efrit-api-stream-json-acc st))))
              (push (gethash "partial_json" delta) (cdr cell))))
           ("thinking_delta"
            (efrit-api-stream--push-delta st idx "thinking" (gethash "thinking" delta)))
           ;; the block's signature comes last, in one or more deltas;
           ;; the API takes the block back only with it
           ("signature_delta"
            (efrit-api-stream--push-delta st idx "signature" (gethash "signature" delta)))))))
    ("content_block_stop"
     (let* ((idx (gethash "index" data))
            (blk (cdr (assoc idx (efrit-api-stream-blocks st))))
            (acc (assoc idx (efrit-api-stream-json-acc st))))
       (efrit-api-stream--settle st idx)
       (when (and blk acc)
         (puthash "input" (efrit-api-stream--tool-input (gethash "name" blk) (efrit-api-stream--json-text acc)) blk)
         ;; what stays in json-acc is a tool_use block whose stop never came
         (setf (efrit-api-stream-json-acc st) (delq acc (efrit-api-stream-json-acc st))))))
    ("message_delta"
     (when-let* ((d (gethash "delta" data)))
       (when-let* ((sr (gethash "stop_reason" d)))
         (setf (efrit-api-stream-stop-reason st) sr)))
     (when-let* ((u (gethash "usage" data)))
       ;; message_delta carries output_tokens; merge into start usage
       (let ((usage (or (efrit-api-stream-usage st) (make-hash-table :test 'equal))))
         (maphash (lambda (k v) (puthash k v usage)) u)
         (setf (efrit-api-stream-usage st) usage))))
    ("message_stop" (setf (efrit-api-stream-finished st) t))
    ("error"
     (setf (efrit-api-stream-error-body st)
           (json-encode data)))
    (_ nil)))

(defun efrit-api-stream--consume (st chunk)
  "Append CHUNK to ST's buffer and dispatch every complete SSE event."
  (setf (efrit-api-stream-buffer st) (concat (efrit-api-stream-buffer st) chunk))
  (let ((buf (efrit-api-stream-buffer st)) (pos 0) event data-lines)
    ;; Events are separated by a blank line
    (while (string-match "\\(?:\r?\n\\)\\{2\\}" buf pos)
      (let ((block (substring buf pos (match-beginning 0))))
        (setq pos (match-end 0) event nil data-lines nil)
        (dolist (line (split-string block "\r?\n" t))
          (cond ((string-prefix-p "event:" line)
                 (setq event (string-trim (substring line 6))))
                ((string-prefix-p "data:" line)
                 (push (string-trim (substring line 5)) data-lines))
                (t nil)))                              ; ": comment" keepalive
        (when data-lines
          (let ((payload (string-join (nreverse data-lines) "\n")))
            (unless (equal payload "[DONE]")
              (condition-case err
                  (let ((obj (json-parse-string payload :object-type 'hash-table
                                                :array-type 'array)))
                    (efrit-api-stream--handle-event
                     st (or event (gethash "type" obj)) obj))
                (error
                 (efrit-log 'warn "SSE: bad JSON payload (%s): %s"
                            (error-message-string err)
                            (truncate-string-to-width payload 120 nil nil t)))))))))
    (setf (efrit-api-stream-buffer st) (substring buf pos))))

;;; Assembling the response

(defun efrit-api-stream-response (st)
  "Build the non-streaming response hash for ST from what has arrived."
  (efrit-api-stream--settle st)
  (let ((resp (if (efrit-api-stream-message st)
                  (copy-hash-table (efrit-api-stream-message st))
                (make-hash-table :test 'equal)))
        (blocks (sort (copy-sequence (efrit-api-stream-blocks st))
                      (lambda (a b) (< (car a) (car b))))))
    ;; A cancelled or cut stream keeps only its text: a tool call cut
    ;; in half cannot run, and the API would want a result for it
    (when (or (efrit-api-stream-cancelled st) (efrit-api-stream-partial st))
      (setq blocks (cl-remove-if-not (lambda (b) (equal (gethash "type" (cdr b)) "text")) blocks)))
    ;; A thinking block with no text or no signature (the stream cut
    ;; before its signature, or the model sent an empty one) cannot go
    ;; back to the API; in the history it would fail every later request
    (let ((dead (cl-count-if (lambda (b) (efrit-content-dead-thinking-p (cdr b))) blocks)))
      (when (> dead 0)
        (efrit-log 'debug "stream: dropped %d thinking block(s) without text or signature" dead)
        (setq blocks (cl-remove-if (lambda (b) (efrit-content-dead-thinking-p (cdr b))) blocks))))
    ;; tool_use blocks that never got content_block_stop still carry the
    ;; empty input of content_block_start: finalize from what arrived
    (dolist (acc (efrit-api-stream-json-acc st))
      (when-let* ((blk (cdr (assoc (car acc) blocks))))
        (puthash "input" (efrit-api-stream--tool-input (gethash "name" blk) (efrit-api-stream--json-text acc)) blk)))
    (puthash "content" (vconcat (mapcar #'cdr blocks)) resp)
    (puthash "stop_reason"
             (cond
              ;; what arrived is an answer to render, never a tool round
              ((or (efrit-api-stream-cancelled st) (efrit-api-stream-partial st)) "end_turn")
              ((efrit-api-stream-stop-reason st))
              ((cl-some (lambda (b) (equal (gethash "type" (cdr b)) "tool_use")) blocks) "tool_use")
              (t "end_turn"))
             resp)
    (when (efrit-api-stream-usage st)
      (puthash "usage" (efrit-api-stream-usage st) resp))
    (when (efrit-api-stream-partial st)
      (puthash "efrit_partial" t resp))
    (when (efrit-api-stream-cancelled st)
      (puthash "efrit_cancelled" t resp))
    resp))

;;; Process plumbing

(defconst efrit-api-stream-raw-max-bytes 65536
  "How much of a stream's raw bytes are kept for the empty-answer dump.
An answer that assembles to nothing is short; the cap keeps a long
normal answer from being held twice.")

(defun efrit-api-stream--keep-raw (st chunk)
  "Remember CHUNK of ST's raw stream, up to the cap."
  (let ((n (efrit-api-stream-raw-bytes st)))
    (when (< n efrit-api-stream-raw-max-bytes)
      (push chunk (efrit-api-stream-raw st))
      (setf (efrit-api-stream-raw-bytes st) (+ n (string-bytes chunk))))))

(defun efrit-api-stream--filter (st _proc chunk)
  (efrit-api-stream--keep-raw st chunk)
  (condition-case err
      (efrit-api-stream--consume st chunk)
    (error (efrit-log 'error "stream filter: %s" (error-message-string err)))))

(defun efrit-api-stream--response-empty-p (response)
  "Non-nil when RESPONSE carries no text and no tool call.
The same reading the loop gives an empty answer; kept here so the dump
below needs nothing from the loop."
  (let ((content (gethash "content" response)))
    (or (null content) (zerop (length content))
        (cl-every (lambda (item)
                    (and (hash-table-p item)
                         (equal (gethash "type" item) "text")
                         (string-empty-p (string-trim (or (gethash "text" item) "")))))
                  (append content nil)))))

(defun efrit-api-stream--dump-empty-exchange (st response)
  "Write ST's request body and raw stream beside the data directory's logs.
An answer that arrived complete and says nothing is the case the loop
retries and then gives up on; what the route sent is the only evidence
of why, and it is gone with the process otherwise.  Returns the request
file's path, or nil when nothing could be written.  Never signals."
  (condition-case err
      (let* ((stamp (format-time-string "%Y%m%d-%H%M%S"))
             (purpose (replace-regexp-in-string "[^a-zA-Z0-9]+" "-" (or (nth 3 (efrit-api-stream-context st)) "request") t t))
             (base (format "empty-answer-%s-%s" stamp (truncate-string-to-width purpose 40)))
             (req (efrit-config-data-file (concat base ".request.json") "logs"))
             (sse (efrit-config-data-file (concat base ".response.sse") "logs")))
        (make-directory (file-name-directory req) t)
        (with-temp-file req
          (set-buffer-multibyte nil)
          (insert (or (efrit-api-stream-body st) "")))
        (with-temp-file sse
          (set-buffer-multibyte nil)
          (insert (mapconcat #'identity (reverse (efrit-api-stream-raw st)) ""))
          (insert (format "\n\n;; assembled: stop_reason=%s usage=%S\n"
                          (gethash "stop_reason" response)
                          (let ((u (gethash "usage" response)))
                            (and u (list (gethash "input_tokens" u) (gethash "output_tokens" u)))))))
        (set-file-modes req #o600)
        (set-file-modes sse #o600)
        (efrit-log 'warn "api: the answer assembled to nothing; request and raw stream saved as %s and %s"
                   (abbreviate-file-name req) (abbreviate-file-name sse))
        req)
    (error (efrit-log 'warn "api: could not save the empty answer: %s" (error-message-string err)) nil)))

(defun efrit-api-stream--cleanup (st)
  (setq efrit-api-stream--active (delq st efrit-api-stream--active))
  (when-let* ((f (efrit-api-stream-config-file st)))
    (ignore-errors (delete-file f))))

(defun efrit-api-stream--sentinel (st proc _event)
  (unless (process-live-p proc)
    (let* ((exit (process-exit-status proc))
           (cb (efrit-api-stream-callback st))
           (have-content (efrit-api-stream-blocks st)))
      ;; Flush anything left without a trailing blank line.  If the
      ;; process failed before any SSE arrived, what's left is the
      ;; HTTP error body (curl --fail-with-body writes it to stdout).
      (unless (string-empty-p (efrit-api-stream-buffer st))
        (if (and (/= exit 0) (null (efrit-api-stream-message st))
                 (string-empty-p (efrit-api-stream-error-body st)))
            (setf (efrit-api-stream-error-body st)
                  (string-trim (efrit-api-stream-buffer st))
                  (efrit-api-stream-buffer st) "")
          (efrit-api-stream--consume st "\n\n")))
      (efrit-api-stream--cleanup st)
      (cond
       ((efrit-api-stream-cancelled st)
        (efrit-log 'info "api ← cancelled after %.1fs (%s)%s"
                   (- (float-time) (or (efrit-api-stream-started st) (float-time)))
                   (or (nth 3 (efrit-api-stream-context st)) "request")
                   (if have-content "; keeping the partial answer" ""))
        ;; Text already shown to the user stays in the history too,
        ;; marked as cut, so the next turn does not lose it (minuet
        ;; keeps partial output on timeout; a cancel is the same case)
        (if (efrit-api-stream--text-blocks-p st)
            (funcall cb (efrit-api-stream-response st) nil)
          (funcall cb nil "interrupted")))
       ;; API-level error event in the stream, or non-2xx with a body
       ((not (string-empty-p (efrit-api-stream-error-body st)))
        (funcall cb nil (efrit-api-stream--fail st (efrit-api-stream--format-error
                                                    (efrit-api-stream-error-body st)))))
       ((efrit-api-stream-finished st)
        (let ((response (efrit-api-stream-response st)))
          (efrit-api--log-response response (efrit-api-stream-started st)
                                   (nth 3 (efrit-api-stream-context st)))
          (when (efrit-api-stream--response-empty-p response)
            (efrit-api-stream--dump-empty-exchange st response))
          (funcall cb response nil)))
       ;; The stream ended before message_stop: curl 28 = no data for
       ;; the stall period, another non-zero exit = transport, exit 0 =
       ;; the server closed early.  Text that arrived is delivered as a
       ;; degraded answer; a tool call cut in half is not (the response
       ;; drops it), so a stream holding nothing else fails, and the
       ;; loop may send the request again
       ((efrit-api-stream--text-blocks-p st)
        (setf (efrit-api-stream-partial st) t)
        (efrit-log 'warn "stream ended early (curl exit %d); delivering partial content" exit)
        (funcall cb (efrit-api-stream-response st) nil))
       ((/= exit 0)
        (funcall cb nil (efrit-api-stream--fail
                         st (format "curl exit %d%s" exit
                                    (pcase exit (28 (format " (no data for %ds)" efrit-api-stream-stall-seconds))
                                           (6 " (could not resolve host)")
                                           (7 " (connection refused)") (35 " (TLS handshake failed)")
                                           (56 " (connection reset)") (_ ""))))))
       (have-content
        (funcall cb nil (efrit-api-stream--fail
                         st "stream ended before a complete answer arrived (no message_stop)")))
       (t (funcall cb nil (efrit-api-stream--fail
                           st (if (string-empty-p (efrit-api-stream-buffer st))
                                  "Empty response from endpoint"
                                (efrit-api-stream--format-error (efrit-api-stream-buffer st))))))))))

(defun efrit-api-stream--text-blocks-p (st)
  "Non-nil if ST holds at least one text block with content.
Tool_use blocks are not kept on cancel: a half-built call has nothing
to execute and no result to pair with."
  (efrit-api-stream--settle st)
  (cl-some (lambda (b)
             (let ((blk (cdr b)))
               (and (equal (gethash "type" blk) "text")
                    (not (string-empty-p (or (gethash "text" blk) ""))))))
           (efrit-api-stream-blocks st)))

(defun efrit-api-stream--fail (st text)
  "TEXT prefixed with the request context recorded in ST."
  (apply #'efrit-api-describe-failure text (efrit-api-stream-context st)))

(defun efrit-api-stream--format-error (body)
  "Turn an error BODY (JSON or text) into efrit's \"API Error (type): msg\" form."
  (condition-case nil
      (let* ((obj (json-parse-string body :object-type 'hash-table))
             (err (or (gethash "error" obj) obj)))
        (format "API Error (%s): %s"
                (or (gethash "type" err) "unknown")
                (or (gethash "message" err) body)))
    (error (format "API Error: %s" (string-trim body)))))

(defun efrit-api-stream-request (request-data callback &optional on-text)
  "Stream REQUEST-DATA to the Messages API.
CALLBACK is (lambda (RESPONSE ERROR)) with the assembled response
hash (as from the non-streaming API) or an error string.  ON-TEXT, if
given, is called with each assistant text delta as it arrives.
Returns the `efrit-api-stream' handle, for `efrit-api-stream-cancel'."
  (let* ((api-key (efrit-common-get-api-key))
         (req (efrit-api-apply-transforms
               (efrit-common-get-api-url)
               (efrit-api-build-headers api-key)
               (efrit-api-apply-extra-body
                (append request-data '(("stream" . t))))))
         (body-file (make-temp-file "efrit-body-" nil ".json"))
         (config (efrit-http-write-curl-config
                  "efrit-curl-" (plist-get req :url)
                  (cons '("accept" . "text/event-stream") (plist-get req :headers))))
         (st (efrit-api-stream--make :callback callback :on-text on-text
                                     :config-file config
                                     :session-id (bound-and-true-p efrit-current-session-id)
                                     :started (efrit-api--log-request request-data "curl (streaming)")
                                     ;; captured now; the sentinel runs
                                     ;; outside the caller's bindings
                                     :context (list (plist-get req :url)
                                                    (alist-get "model" request-data nil nil #'equal)
                                                    "curl (streaming)"
                                                    efrit-api-request-purpose))))
    ;; Until curl runs, nothing else deletes the files; the config
    ;; holds the key, so a failure before or in `make-process' (curl
    ;; missing, fork failure) must not leave it behind
    (condition-case err
        (progn
          (setf (efrit-api-stream-body st) (efrit-api-encode-request (plist-get req :body)))
          (with-temp-file body-file
            (set-buffer-multibyte nil)
            (insert (efrit-api-stream-body st)))
          (set-file-modes body-file #o600)
          (let* ((default-directory (if (file-directory-p default-directory)
                                        default-directory
                                      temporary-file-directory))
                 (proc
                  ;; curl inherits `default-directory'; a caller whose buffer
                  ;; sits in a directory that no longer exists (a deleted
                  ;; project) must not fail the request
                  (make-process
                   :name "efrit-stream"
                   :buffer nil
                   :command (list efrit-api-stream-curl-program
                                  "--silent" "--show-error" "--no-buffer"
                                  "--fail-with-body"
                                  ;; Abort only when nothing arrives for the
                                  ;; stall period, never a live stream
                                  "--speed-time" (number-to-string efrit-api-stream-stall-seconds)
                                  "--speed-limit" "1"
                                  "--config" config
                                  "--data-binary" (concat "@" body-file)
                                  "--request" "POST")
                   :connection-type 'pipe
                   :coding 'utf-8-unix
                   :noquery t
                   :filter (lambda (p c) (efrit-api-stream--filter st p c))
                   :sentinel (lambda (p e)
                               (ignore-errors (delete-file body-file))
                               (efrit-api-stream--sentinel st p e)))))
            (setf (efrit-api-stream-process st) proc)
            (push st efrit-api-stream--active)
            st))
      (error
       (ignore-errors (delete-file body-file))
       (efrit-api-stream--cleanup st)
       (signal (car err) (cdr err))))))

(defun efrit-api-stream-active-p (session-id)
  "Non-nil when a request of SESSION-ID is in flight."
  (cl-some (lambda (x) (equal (efrit-api-stream-session-id x) session-id))
           efrit-api-stream--active))

(defun efrit-api-stream-cancel (&optional st)
  "Cancel stream ST; its callback receives error \"interrupted\", or the partial answer.
ST may also be a session id (a string): then the streams of that
session; or `all': every active stream.  nil cancels nothing: a
caller without a session must not end other sessions' requests."
  (dolist (s (cond
              ((efrit-api-stream-p st) (list st))
              ((stringp st) (cl-remove-if-not (lambda (x) (equal (efrit-api-stream-session-id x) st))
                                              efrit-api-stream--active))
              ((eq st 'all) (copy-sequence efrit-api-stream--active))))
    (setf (efrit-api-stream-cancelled s) t)
    (when-let* ((p (efrit-api-stream-process s)))
      (when (process-live-p p)
        (interrupt-process p)
        (run-at-time 1 nil (lambda () (when (process-live-p p) (delete-process p))))))))

(provide 'efrit-api-stream)

;;; efrit-api-stream.el ends here
