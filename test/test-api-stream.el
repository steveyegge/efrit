;;; test-api-stream.el --- streaming transport, end to end over a fake curl -*- lexical-binding: t; -*-

;;; Commentary:
;; Binds `efrit-api-stream-curl-program' to a script that emits a canned
;; Anthropic SSE stream (minuet's trick).  Real subprocess, real filter,
;; real reassembly; zero network and no stubbed elisp.

;;; Code:

(require 'ert)
(require 'efrit-api-stream)
(require 'efrit-reconnect)   ; the classifier reads the sentinel's error texts

(defconst test-stream--script
  (expand-file-name "scripts/mock-anthropic-stream.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun test-stream--wait (pred &optional secs)
  (let ((deadline (+ (float-time) (or secs 5))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defmacro test-stream--request (user-text &rest body)
  "Run a streaming request whose user message is USER-TEXT; bind
`resp', `err', `deltas' (list of on-text strings, in order) for BODY."
  (declare (indent 1))
  `(let ((efrit-api-stream-curl-program test-stream--script)
         (efrit-api-key "sk-test-key-1234567890abcdefghij")
         (efrit-api-auth-scheme 'x-api-key)
         (efrit-api-streaming t)
         (efrit-api-prompt-caching nil)
         resp err done (deltas nil))
     (skip-unless (executable-find "python3"))
     (let ((st (efrit-api-stream-request
                '(("model" . "mock") ("max_tokens" . 10)
                  ("messages" . [(("role" . "user") ("content" . ,user-text))]))
                (lambda (r e) (setq resp r err e done t))
                (lambda (text) (push text deltas)))))
       (ignore st)
       (should (test-stream--wait (lambda () done) 10))
       (setq deltas (nreverse deltas))
       ,@body)))

(ert-deftest test-stream-text-response-assembled-and-streamed ()
  (test-stream--request "please text"
    (should-not err)
    (should (equal deltas '("Hello, " "world.")))
    (should (equal (gethash "stop_reason" resp) "end_turn"))
    (let ((content (gethash "content" resp)))
      (should (= (length content) 1))
      (should (equal (gethash "type" (aref content 0)) "text"))
      (should (equal (gethash "text" (aref content 0)) "Hello, world.")))
    ;; usage merged from message_start + message_delta
    (should (= (gethash "input_tokens" (gethash "usage" resp)) 12))
    (should (= (gethash "output_tokens" (gethash "usage" resp)) 7))
    (should-not (gethash "efrit_partial" resp))))

(ert-deftest test-stream-tool-use-input-reassembled-from-json-deltas ()
  (test-stream--request "use a tool"
    (should-not err)
    (should (equal (gethash "stop_reason" resp) "tool_use"))
    (let* ((content (gethash "content" resp))
           (tool (aref content 1)))
      (should (= (length content) 2))
      (should (equal (gethash "type" tool) "tool_use"))
      (should (equal (gethash "name" tool) "eval_sexp"))
      (should (equal (gethash "id" tool) "toolu_mock1"))
      (should (hash-table-p (gethash "input" tool)))
      (should (equal (gethash "expr" (gethash "input" tool)) "(+ 1 2)")))
    ;; downstream helpers understand the assembled shape
    (should (equal (nth 1 (efrit-content-item-as-tool-use (aref (gethash "content" resp) 1)))
                   "eval_sexp"))))

(ert-deftest test-stream-thinking-blocks-keep-their-signature-and-empty-ones-are-dropped ()
  "A thinking block arrives as thinking_delta text and a signature_delta;
the response keeps both, so the block can go back to the API whole.
One with no text and no signature (the direct API sent such a block to
the first drive on the mini, 2026-12-10; replaying it failed every
later request) is not in the response at all."
  (test-stream--request "thinking blocks"
    (should-not err)
    (should (equal deltas '("Thought " "through.")))
    (let ((content (gethash "content" resp)))
      (should (= (length content) 2))
      (should (equal (gethash "type" (aref content 0)) "thinking"))
      (should (equal (gethash "thinking" (aref content 0)) "Let me think."))
      (should (equal (gethash "signature" (aref content 0)) "sig-mock-1"))
      (should (equal (gethash "type" (aref content 1)) "text"))
      (should-not (cl-some #'efrit-content-dead-thinking-p (append content nil))))))

(ert-deftest test-stream-error-event-becomes-api-error ()
  (test-stream--request "trigger error"
    (should-not resp)
    (should (string-match-p "API Error (invalid_request_error): no keys found" err))))

(ert-deftest test-stream-http-failure-body-surfaces ()
  (test-stream--request "http401"
    (should-not resp)
    (should (string-match-p "authentication_error\\|invalid x-api-key" err))))

(ert-deftest test-stream-timeout-delivers-partial ()
  "curl exit 28 after content arrived = degraded success, marked partial."
  (test-stream--request "truncate"
    (should-not err)
    (should (gethash "efrit_partial" resp))
    (should (equal (gethash "text" (aref (gethash "content" resp) 0)) "partial answer"))
    (should (equal (gethash "stop_reason" resp) "end_turn"))))

(ert-deftest test-stream-cancel-interrupts ()
  (let ((efrit-api-stream-curl-program test-stream--script)
        (efrit-api-key "sk-test-key-1234567890abcdefghij")
        (efrit-api-auth-scheme 'x-api-key)
        (efrit-api-prompt-caching nil)
        resp err done first)
    (skip-unless (executable-find "python3"))
    (let ((st (efrit-api-stream-request
               '(("model" . "mock") ("max_tokens" . 10)
                 ("messages" . [(("role" . "user") ("content" . "cancel me"))]))
               (lambda (r e) (setq resp r err e done t))
               (lambda (_text) (setq first t)))))
      (should (test-stream--wait (lambda () first) 5))
      (should (memq st efrit-api-stream--active))
      (efrit-api-stream-cancel st)
      (should (test-stream--wait (lambda () done) 5))
      ;; text had arrived: it is delivered, marked cancelled, no error
      (should-not err)
      (should (efrit-response-cancelled-p resp))
      (should (efrit-response-partial-p resp))
      (should (equal "started" (gethash "text" (aref (gethash "content" resp) 0))))
      (should-not (memq st efrit-api-stream--active)))))

(ert-deftest test-stream-cancel-before-text-is-interrupted ()
  "Cancelled before any text arrived: no response, error \"interrupted\"."
  (let ((efrit-api-stream-curl-program test-stream--script)
        (efrit-api-key "sk-test-key-1234567890abcdefghij")
        (efrit-api-auth-scheme 'x-api-key)
        (efrit-api-prompt-caching nil)
        resp err done)
    (skip-unless (executable-find "python3"))
    (let ((st (efrit-api-stream-request
               '(("model" . "mock") ("max_tokens" . 10)
                 ("messages" . [(("role" . "user") ("content" . "cancel me"))]))
               (lambda (r e) (setq resp r err e done t)))))
      (efrit-api-stream-cancel st)
      (should (test-stream--wait (lambda () done) 5))
      (should-not resp)
      (should (equal err "interrupted")))))

(ert-deftest test-stream-config-file-holds-headers-not-argv ()
  "Credentials and the URL go in a 0600 config file that is removed afterwards; argv has neither."
  (let ((efrit-api-stream-curl-program test-stream--script)
        (efrit-api-key "sk-test-key-1234567890abcdefghij")
        (efrit-api-auth-scheme 'x-api-key)
        (efrit-api-prompt-caching nil)
        (efrit-api-base-url "https://gw.example.test")
        ;; a gateway that wants its key in the query string
        (efrit-api-request-transforms
         (list (lambda (req) (list :url (concat (plist-get req :url) "?api-key=SECRET-IN-QUERY")))))
        done cfg cmd)
    (skip-unless (executable-find "python3"))
    (let ((st (efrit-api-stream-request
               '(("model" . "mock") ("messages" . [(("role" . "user") ("content" . "text"))]))
               (lambda (&rest _) (setq done t)))))
      (setq cfg (efrit-api-stream-config-file st)
            cmd (process-command (efrit-api-stream-process st)))
      (should (file-exists-p cfg))
      (should (= (logand (file-modes cfg) #o077) 0))
      (with-temp-buffer (insert-file-contents cfg)
                        (should (string-match-p "x-api-key: sk-test" (buffer-string)))
                        (should (string-match-p (concat "^url = " (regexp-quote "\"https://gw.example.test/v1/messages?api-key=SECRET-IN-QUERY\"") "$")
                                                (buffer-string))))
      (should-not (cl-some (lambda (a) (string-match-p "sk-test\\|SECRET-IN-QUERY\\|^https?:" a)) cmd))
      (should (test-stream--wait (lambda () done) 10))
      (should-not (file-exists-p cfg)))))

(defun test-stream--temp-files (directory)
  "The temp files efrit's curl transports leave in DIRECTORY."
  (directory-files directory nil "\\`efrit-\\(?:curl\\|body\\|http\\)-"))

(ert-deftest test-stream-missing-curl-leaves-no-key-on-disk ()
  "When curl cannot start, the request signals and the config file that
held the key (and the body file) are gone, not left in the temp dir for good."
  (let* ((temporary-file-directory (file-name-as-directory (make-temp-file "efrit-stream-t-" t)))
         (efrit-api-stream-curl-program (expand-file-name "no-such-curl" temporary-file-directory))
         (efrit-api-key "sk-test-key-1234567890abcdefghij")
         (efrit-api-auth-scheme 'x-api-key)
         (efrit-api-prompt-caching nil)
         (efrit-api-stream--active nil))
    (unwind-protect
        (progn
          (should-error (efrit-api-stream-request
                         '(("model" . "mock") ("messages" . [(("role" . "user") ("content" . "text"))]))
                         #'ignore))
          (should (equal (test-stream--temp-files temporary-file-directory) nil))
          (should-not efrit-api-stream--active))
      (delete-directory temporary-file-directory t))))

(ert-deftest test-stream-cancel-nil-cancels-nothing-all-cancels-everything ()
  "A cancel without a session id must not end other sessions' requests."
  (let ((efrit-api-stream-curl-program test-stream--script)
        (efrit-api-key "sk-test-key-1234567890abcdefghij")
        (efrit-api-auth-scheme 'x-api-key)
        (efrit-api-prompt-caching nil)
        done first)
    (skip-unless (executable-find "python3"))
    (let ((st (efrit-api-stream-request
               '(("model" . "mock") ("max_tokens" . 10)
                 ("messages" . [(("role" . "user") ("content" . "cancel me"))]))
               (lambda (&rest _) (setq done t))
               (lambda (_text) (setq first t)))))
      (should (test-stream--wait (lambda () first) 5))
      (efrit-api-stream-cancel nil)
      (efrit-api-stream-cancel "some-other-session")
      (should-not (efrit-api-stream-cancelled st))
      (should (process-live-p (efrit-api-stream-process st)))
      (efrit-api-stream-cancel 'all)
      (should (efrit-api-stream-cancelled st))
      (should (test-stream--wait (lambda () done) 5)))))

(defun test-stream--feed (st &rest events)
  "Consume EVENTS, (NAME . DATA-ALIST) pairs, into ST as SSE text."
  (dolist (event events)
    (efrit-api-stream--consume
     st (format "event: %s\ndata: %s\n\n" (car event) (json-encode (cdr event))))))

(defun test-stream--half-tool-call (st)
  "Feed ST a complete text block and a tool_use block cut after one input delta."
  (test-stream--feed
   st
   '("message_start" . (("type" . "message_start")
                        ("message" . (("id" . "msg_1") ("role" . "assistant") ("usage" . (("input_tokens" . 3)))))))
   '("content_block_start" . (("type" . "content_block_start") ("index" . 0)
                              ("content_block" . (("type" . "text") ("text" . "")))))
   '("content_block_delta" . (("type" . "content_block_delta") ("index" . 0)
                              ("delta" . (("type" . "text_delta") ("text" . "Writing the file.")))))
   '("content_block_stop" . (("type" . "content_block_stop") ("index" . 0)))
   '("content_block_start" . (("type" . "content_block_start") ("index" . 1)
                              ("content_block" . (("type" . "tool_use") ("id" . "toolu_cut") ("name" . "write_file")
                                                  ("input" . #s(hash-table))))))
   '("content_block_delta" . (("type" . "content_block_delta") ("index" . 1)
                              ("delta" . (("type" . "input_json_delta") ("partial_json" . "{\"path\": \"/tmp/x\", \"con")))))))

(ert-deftest test-stream-cut-stream-drops-the-half-tool-call-and-ends-the-turn ()
  "A stream that stalls or is reset inside a tool_use block delivers the
text as a partial answer with stop_reason end_turn; the half-received
call is not in the response, so nothing runs it with empty arguments."
  (let ((st (efrit-api-stream--make :callback #'ignore)))
    (test-stream--half-tool-call st)
    (setf (efrit-api-stream-partial st) t)
    (let* ((resp (efrit-api-stream-response st))
           (content (gethash "content" resp)))
      (should (equal (gethash "stop_reason" resp) "end_turn"))
      (should (gethash "efrit_partial" resp))
      (should (= (length content) 1))
      (should (equal (gethash "type" (aref content 0)) "text"))
      (should-not (cl-some (lambda (b) (equal (gethash "type" b) "tool_use")) (append content nil))))))

(ert-deftest test-stream-sentinel-on-a-cut-stream-delivers-text-or-fails ()
  "Through the sentinel: with text before the cut the callback gets the
partial answer; with only the cut tool call it gets an error (one the
reconnect classifier reads as transient), never a response."
  (skip-unless (executable-find "true"))
  (let ((finished (lambda (st)
                    (let ((p (start-process "efrit-test-exit" nil "true")))
                      (setf (efrit-api-stream-process st) p)
                      (test-stream--wait (lambda () (not (process-live-p p))) 5)
                      p))))
    ;; text, then the cut
    (let* ((got nil)
           (st (efrit-api-stream--make :callback (lambda (r e) (setq got (list r e))))))
      (test-stream--half-tool-call st)
      (efrit-api-stream--sentinel st (funcall finished st) "finished\n")
      (should (hash-table-p (car got)))
      (should-not (cadr got))
      (should (equal (gethash "stop_reason" (car got)) "end_turn"))
      (should (= 1 (length (gethash "content" (car got))))))
    ;; only the cut tool call
    (let* ((got nil)
           (st (efrit-api-stream--make :callback (lambda (r e) (setq got (list r e))))))
      (test-stream--feed
       st
       '("message_start" . (("type" . "message_start") ("message" . (("id" . "msg_2") ("role" . "assistant")))))
       '("content_block_start" . (("type" . "content_block_start") ("index" . 0)
                                  ("content_block" . (("type" . "tool_use") ("id" . "toolu_cut") ("name" . "shell_exec")
                                                      ("input" . #s(hash-table))))))
       '("content_block_delta" . (("type" . "content_block_delta") ("index" . 0)
                                  ("delta" . (("type" . "input_json_delta") ("partial_json" . "{\"command\": \"rm -r"))))))
      (efrit-api-stream--sentinel st (funcall finished st) "finished\n")
      (should-not (car got))
      (should (stringp (cadr got)))
      (should (string-match-p "stream ended before a complete answer" (cadr got)))
      (should (efrit-reconnect-transient-p (cadr got))))))

(ert-deftest test-stream-empty-finished-answer-is-saved-with-its-request ()
  "A stream that finishes (message_stop) with no text and no tool call
is delivered as the empty response it is, and the request body and the
raw bytes are written under the data directory's logs, so a route that
answers with one token and end_turn leaves evidence; a stream with text
writes nothing."
  (skip-unless (executable-find "true"))
  (let* ((efrit-data-directory (file-name-as-directory (make-temp-file "efrit-stream-dump-" t)))
         (finished (lambda (st)
                     (let ((p (start-process "efrit-test-exit" nil "true")))
                       (setf (efrit-api-stream-process st) p)
                       (test-stream--wait (lambda () (not (process-live-p p))) 5)
                       p)))
         (dumps (lambda () (and (file-directory-p (expand-file-name "logs" efrit-data-directory))
                                (directory-files (expand-file-name "logs" efrit-data-directory) nil "\\`empty-answer-")))))
    (unwind-protect
        (progn
          ;; one empty text block, then message_stop: saved
          (let* ((got nil)
                 (st (efrit-api-stream--make :callback (lambda (r e) (setq got (list r e)))
                                             :started (float-time)
                                             :body "{\"messages\":[{\"role\":\"user\",\"content\":\"look back\"}]}"
                                             :context '("https://example.invalid/v1/messages" "m" "curl" "the model's next turn"))))
            (dolist (chunk (list "event: message_start\ndata: {\"type\":\"message_start\",\"message\":{\"id\":\"msg_e\",\"role\":\"assistant\",\"usage\":{\"input_tokens\":2}}}\n\n"
                                 "event: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n\n"
                                 "event: content_block_stop\ndata: {\"type\":\"content_block_stop\",\"index\":0}\n\n"
                                 "event: message_delta\ndata: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":1}}\n\n"
                                 "event: message_stop\ndata: {\"type\":\"message_stop\"}\n\n"))
              (efrit-api-stream--filter st nil chunk))
            (efrit-api-stream--sentinel st (funcall finished st) "finished\n")
            (should (hash-table-p (car got)))
            (should-not (cadr got))
            (should (efrit-api-stream--response-empty-p (car got)))
            (let ((files (funcall dumps)))
              (should (= 2 (length files)))
              (let ((req (cl-find-if (lambda (f) (string-suffix-p ".request.json" f)) files))
                    (sse (cl-find-if (lambda (f) (string-suffix-p ".response.sse" f)) files)))
                (should (and req sse))
                (should (string-match-p "look back" (with-temp-buffer
                                                      (insert-file-contents (expand-file-name req (expand-file-name "logs" efrit-data-directory)))
                                                      (buffer-string))))
                (let ((raw (with-temp-buffer
                             (insert-file-contents (expand-file-name sse (expand-file-name "logs" efrit-data-directory)))
                             (buffer-string))))
                  (should (string-match-p "message_stop" raw))
                  (should (string-match-p "stop_reason=end_turn" raw))))))
          ;; an answer with text: nothing more is written
          (let* ((got nil)
                 (st (efrit-api-stream--make :callback (lambda (r e) (setq got (list r e))) :started (float-time) :body "{}")))
            (dolist (chunk (list "event: message_start\ndata: {\"type\":\"message_start\",\"message\":{\"id\":\"msg_t\",\"role\":\"assistant\"}}\n\n"
                                 "event: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n\n"
                                 "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"Status: finished\"}}\n\n"
                                 "event: content_block_stop\ndata: {\"type\":\"content_block_stop\",\"index\":0}\n\n"
                                 "event: message_stop\ndata: {\"type\":\"message_stop\"}\n\n"))
              (efrit-api-stream--filter st nil chunk))
            (efrit-api-stream--sentinel st (funcall finished st) "finished\n")
            (should-not (efrit-api-stream--response-empty-p (car got)))
            (should (= 2 (length (funcall dumps))))))
      (delete-directory efrit-data-directory t))))

(ert-deftest test-stream-unparsable-tool-input-is-marked-not-emptied ()
  "A tool_use whose input JSON does not parse keeps its block (the API
wants a result for its id) with the parse error inside `input' under
`efrit-tool-use-bad-input-key'; `efrit-tool-use-bad-input' reads it.  A
block whose content_block_stop never came is finalized the same way."
  (let ((st (efrit-api-stream--make :callback #'ignore)))
    (test-stream--feed
     st
     '("message_start" . (("type" . "message_start") ("message" . (("id" . "msg_3") ("role" . "assistant")))))
     ;; broken JSON, stop arrives
     '("content_block_start" . (("type" . "content_block_start") ("index" . 0)
                                ("content_block" . (("type" . "tool_use") ("id" . "toolu_bad") ("name" . "eval_sexp")
                                                    ("input" . #s(hash-table))))))
     '("content_block_delta" . (("type" . "content_block_delta") ("index" . 0)
                                ("delta" . (("type" . "input_json_delta") ("partial_json" . "{\"expr\": \"(+ 1 2)\"")))))
     '("content_block_stop" . (("type" . "content_block_stop") ("index" . 0)))
     ;; good JSON, stop arrives
     '("content_block_start" . (("type" . "content_block_start") ("index" . 1)
                                ("content_block" . (("type" . "tool_use") ("id" . "toolu_ok") ("name" . "eval_sexp")
                                                    ("input" . #s(hash-table))))))
     '("content_block_delta" . (("type" . "content_block_delta") ("index" . 1)
                                ("delta" . (("type" . "input_json_delta") ("partial_json" . "{\"expr\": \"(+ 3 4)\"}")))))
     '("content_block_stop" . (("type" . "content_block_stop") ("index" . 1)))
     ;; half JSON, no stop, yet the message ends
     '("content_block_start" . (("type" . "content_block_start") ("index" . 2)
                                ("content_block" . (("type" . "tool_use") ("id" . "toolu_nostop") ("name" . "write_file")
                                                    ("input" . #s(hash-table))))))
     '("content_block_delta" . (("type" . "content_block_delta") ("index" . 2)
                                ("delta" . (("type" . "input_json_delta") ("partial_json" . "{\"path\": \"/tmp/x\", \"content\": \"ab")))))
     '("message_delta" . (("type" . "message_delta") ("delta" . (("stop_reason" . "tool_use"))) ("usage" . (("output_tokens" . 9)))))
     '("message_stop" . (("type" . "message_stop"))))
    (should (efrit-api-stream-finished st))
    (let* ((resp (efrit-api-stream-response st))
           (content (gethash "content" resp))
           (bad (aref content 0)) (ok (aref content 1)) (nostop (aref content 2)))
      (should (equal (gethash "stop_reason" resp) "tool_use"))
      (should (= (length content) 3))
      (should (equal (gethash "id" bad) "toolu_bad"))
      (should (stringp (efrit-tool-use-bad-input bad)))
      (should (string-match-p "did not parse" (efrit-tool-use-bad-input bad)))
      ;; nothing but the mark inside: no argument a tool could act on
      (should (= 1 (hash-table-count (gethash "input" bad))))
      (should-not (efrit-tool-use-bad-input ok))
      (should (equal (gethash "expr" (gethash "input" ok)) "(+ 3 4)"))
      (should (stringp (efrit-tool-use-bad-input nostop)))
      (should-not (gethash "path" (gethash "input" nostop))))))

(ert-deftest test-stream-sse-parser-handles-split-and-keepalive ()
  "Direct parser test: events split across chunks, comments, CRLF."
  (let ((st (efrit-api-stream--make :callback #'ignore)))
    (efrit-api-stream--consume st "event: message_start\r\ndata: {\"type\":\"message_start\",\"message\":{\"usage\":{\"input_tokens\":1}}}\r\n\r\n: keepalive\r\n\r\nevent: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n\nevent: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"in")
    (should (equal (efrit-api-stream-buffer st)
                   "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"in"))
    (efrit-api-stream--consume st "dex\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"hi\"}}\n\n")
    (should (equal (efrit-api-stream-buffer st) ""))
    ;; the delta is queued until the block stops or the blocks are read
    (efrit-api-stream--settle st)
    (should (equal (gethash "text" (cdr (assoc 0 (efrit-api-stream-blocks st)))) "hi"))))

(ert-deftest test-stream-deltas-join-once-per-block ()
  "Text, thinking, signature and input_json deltas are collected per block
and joined once: a block read before its stop (through the response) is
complete, two interleaved blocks keep their own pieces, and the final
shape is the one the non-streaming parser produces."
  (let ((st (efrit-api-stream--make :callback #'ignore)))
    (test-stream--feed
     st
     '("message_start" . (("type" . "message_start") ("message" . (("id" . "msg_j") ("role" . "assistant")))))
     '("content_block_start" . (("type" . "content_block_start") ("index" . 0)
                                ("content_block" . (("type" . "thinking") ("thinking" . "")))))
     '("content_block_start" . (("type" . "content_block_start") ("index" . 1)
                                ("content_block" . (("type" . "text") ("text" . "")))))
     '("content_block_start" . (("type" . "content_block_start") ("index" . 2)
                                ("content_block" . (("type" . "tool_use") ("id" . "toolu_j") ("name" . "write_file")
                                                    ("input" . #s(hash-table)))))))
    (dotimes (i 50)
      (test-stream--feed
       st
       `("content_block_delta" . (("type" . "content_block_delta") ("index" . 0)
                                  ("delta" . (("type" . "thinking_delta") ("thinking" . ,(format "t%d " i))))))
       `("content_block_delta" . (("type" . "content_block_delta") ("index" . 1)
                                  ("delta" . (("type" . "text_delta") ("text" . ,(format "x%d " i))))))))
    ;; read before any stop: every piece so far is in the text block
    ;; (the thinking block has no signature yet, so the response
    ;; leaves it out; its pieces stay in the block itself)
    (let* ((content (gethash "content" (efrit-api-stream-response st)))
           (text (cl-find "text" (append content nil) :key (lambda (b) (gethash "type" b)) :test #'equal)))
      (should text)
      (should (equal (gethash "text" text)
                     (mapconcat (lambda (i) (format "x%d " i)) (number-sequence 0 49) "")))
      (should (string-suffix-p "t49 " (gethash "thinking" (cdr (assoc 0 (efrit-api-stream-blocks st)))))))
    ;; more deltas after the read, then the stops
    (test-stream--feed
     st
     '("content_block_delta" . (("type" . "content_block_delta") ("index" . 1)
                                ("delta" . (("type" . "text_delta") ("text" . "end")))))
     '("content_block_delta" . (("type" . "content_block_delta") ("index" . 0)
                                ("delta" . (("type" . "signature_delta") ("signature" . "sig-")))))
     '("content_block_delta" . (("type" . "content_block_delta") ("index" . 0)
                                ("delta" . (("type" . "signature_delta") ("signature" . "part")))))
     '("content_block_stop" . (("type" . "content_block_stop") ("index" . 0)))
     '("content_block_stop" . (("type" . "content_block_stop") ("index" . 1))))
    (dolist (piece '("{\"path\": \"/tmp/x\", " "\"content\": \"" "abc" "def" "\"}"))
      (test-stream--feed
       st
       `("content_block_delta" . (("type" . "content_block_delta") ("index" . 2)
                                  ("delta" . (("type" . "input_json_delta") ("partial_json" . ,piece)))))))
    (test-stream--feed
     st
     '("content_block_stop" . (("type" . "content_block_stop") ("index" . 2)))
     '("message_delta" . (("type" . "message_delta") ("delta" . (("stop_reason" . "tool_use"))) ("usage" . (("output_tokens" . 9)))))
     '("message_stop" . (("type" . "message_stop"))))
    (let* ((content (gethash "content" (efrit-api-stream-response st)))
           (thinking (aref content 0)) (text (aref content 1)) (tool (aref content 2)))
      (should (= 3 (length content)))
      (should (equal (gethash "text" text)
                     (concat (mapconcat (lambda (i) (format "x%d " i)) (number-sequence 0 49) "") "end")))
      (should (equal (gethash "thinking" thinking)
                     (mapconcat (lambda (i) (format "t%d " i)) (number-sequence 0 49) "")))
      (should (equal (gethash "signature" thinking) "sig-part"))
      (should (equal (gethash "path" (gethash "input" tool)) "/tmp/x"))
      (should (equal (gethash "content" (gethash "input" tool)) "abcdef"))
      (should-not (efrit-api-stream-pending st)))))

(provide 'test-api-stream)
;;; test-api-stream.el ends here
