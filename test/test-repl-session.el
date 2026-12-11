;;; test-repl-session.el --- Tests for efrit-repl-session -*- lexical-binding: t; -*-

;;; Commentary:

;; History marks, the last-answer reader, the context guard, and the
;; session persistence round trip.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-repl-session)
(require 'efrit-session-persist)
(require 'efrit-config)   ; `efrit-default-model' must be special for the let below

(defun test-repl-session--assistant (session text)
  "Add TEXT as an assistant text block to SESSION."
  (efrit-repl-session-add-assistant-message
   session (vector `((type . "text") (text . ,text)))))

(defun test-repl-session--tool-round (session id result)
  "Add a tool_use ID with RESULT to SESSION, as a turn does."
  (efrit-repl-session-add-assistant-message
   session (vector `((type . "tool_use") (id . ,id) (name . "gnus_articles")
                     (input . (("refs" . ["g#1"]))))))
  (efrit-repl-session-add-tool-result session id result))

(ert-deftest test-repl-session-mark-rewind-last-answer ()
  "A mark is the history length; rewind drops what came after it and keeps
the human conversation; last-answer reads the newest assistant text
after the mark, or nil when the turns after it have none."
  (let ((session (efrit-repl-session-create)))
    (efrit-repl-session-add-user-message session "q1")
    (test-repl-session--assistant session "a1")
    (let ((mark (efrit-repl-session-history-mark session)))
      (should (= 2 mark))
      (should (equal "a1" (efrit-repl-session-last-answer session)))
      (should-not (efrit-repl-session-last-answer session mark))
      (efrit-repl-session-add-user-message session "q2")
      (test-repl-session--tool-round session "t1" "tool text")
      (test-repl-session--assistant session "a2")
      (should (equal "a2" (efrit-repl-session-last-answer session mark)))
      ;; The tool_use message has no text: it is not an answer
      (should (= 6 (length (efrit-repl-session-api-messages session))))
      (should (= 4 (efrit-repl-session-rewind session mark)))
      (should (= 2 (length (efrit-repl-session-api-messages session))))
      (should (= 0 (efrit-repl-session-rewind session mark)))
      ;; The conversation the user saw is untouched (q1 a1 q2 tool a2)
      (should (= 5 (length (efrit-repl-session-conversation session))))
      (should (equal "a1" (efrit-repl-session-last-answer session))))))

(ert-deftest test-repl-session-turn-text-joins-every-assistant-message ()
  "turn-text is all the assistant said after the mark: an analysis, a tool
round, and a sign-off give the analysis and the sign-off joined, while
last-answer gives only the sign-off.  Before the mark nothing counts."
  (let ((session (efrit-repl-session-create)))
    (efrit-repl-session-add-user-message session "q1")
    (test-repl-session--assistant session "a1")
    (let ((mark (efrit-repl-session-history-mark session)))
      (should-not (efrit-repl-session-turn-text session mark))
      (efrit-repl-session-add-user-message session "q2")
      (test-repl-session--assistant session "the analysis ")
      (test-repl-session--tool-round session "t1" "tool text")
      (test-repl-session--assistant session "Clock closed.")
      (should (equal "Clock closed." (efrit-repl-session-last-answer session mark)))
      (should (equal "the analysis\n\nClock closed." (efrit-repl-session-turn-text session mark)))
      (should (equal "a1\n\nthe analysis\n\nClock closed." (efrit-repl-session-turn-text session 0))))))

(ert-deftest test-repl-session-fit-context-elides-oldest-tool-results-first ()
  "Over the budget, the oldest tool results are elided first, then the
oldest user messages; assistant messages and the last user message are
kept; a note is published; the elision persists in the history."
  (let ((session (efrit-repl-session-create))
        (efrit-repl-context-budget 200)   ; tokens: 700 chars at 3.5/token
        (notes nil))
    (efrit-repl-session-add-user-message session (make-string 300 ?u))
    (test-repl-session--tool-round session "t1" (make-string 300 ?r))
    (test-repl-session--assistant session (make-string 100 ?a))
    (efrit-repl-session-add-user-message session (concat "the current question" (make-string 80 ?q)))
    (cl-letf (((symbol-function 'efrit-publish)
               (lambda (type data) (push (cons type data) notes))))
      ;; 300 + tool_use input + 300 + 100 + 100 chars ~ 230 tokens: over
      (should (= 1 (efrit-repl-session-fit-context session))))
    (let ((messages (efrit-repl-session-api-messages session)))
      ;; The tool result body is gone, the user message is still whole
      (should (= 300 (length (cdr (assq 'content (nth 0 messages))))))
      (let ((result (aref (cdr (assq 'content (nth 2 messages))) 0)))
        (should (equal "tool_result" (cdr (assq 'type result))))
        (should (string-prefix-p "[elided: a tool result, 300 characters"
                                 (cdr (assq 'content result))))
        (should (equal "t1" (cdr (assq 'tool_use_id result)))))
      (should (= 100 (length (cdr (assq 'text (aref (cdr (assq 'content (nth 3 messages))) 0))))))
      (should (string-prefix-p "the current question" (cdr (assq 'content (nth 4 messages))))))
    (should (equal 'note (car (car notes))))
    (should (string-match-p "elided 1 old message bodies" (alist-get :text (cdr (car notes)))))
    ;; Now it fits: nothing more happens, no second note
    (cl-letf (((symbol-function 'efrit-publish)
               (lambda (type data) (push (cons type data) notes))))
      (should (= 0 (efrit-repl-session-fit-context session))))
    (should (= 1 (length notes)))
    ;; A tighter budget takes the oldest user message next, never the last one
    (let ((efrit-repl-context-budget 90))
      (cl-letf (((symbol-function 'efrit-publish) #'ignore))
        (should (= 1 (efrit-repl-session-fit-context session))))
      (let ((messages (efrit-repl-session-api-messages session)))
        (should (string-prefix-p "[elided: a user message, 300 characters"
                                 (cdr (assq 'content (nth 0 messages)))))
        (should (string-prefix-p "the current question" (cdr (assq 'content (nth 4 messages)))))))
    ;; get-api-messages runs the guard; the question is no longer last and goes too
    (let ((efrit-repl-context-budget 1))
      (cl-letf (((symbol-function 'efrit-publish) #'ignore))
        (efrit-repl-session-add-user-message session "next")
        (efrit-repl-session-get-api-messages session)
        (should (string-prefix-p "[elided: a user message"
                                 (cdr (assq 'content (nth 4 (efrit-repl-session-api-messages session))))))))))

(ert-deftest test-repl-session-context-budget-from-model-window ()
  "Without an explicit budget, the budget is the model's window less headroom."
  (let ((efrit-repl-context-budget nil)
        (efrit-repl-context-headroom 0.15)
        (efrit-usage-context-window 200000)
        (efrit-usage-context-windows '(("fable" . 1000000))))
    (let ((efrit-default-model "claude-fable-5-1"))
      (should (= 850000 (efrit-repl-session-context-budget))))
    (let ((efrit-default-model "claude-sonnet-4-5-20250929"))
      (should (= 170000 (efrit-repl-session-context-budget))))
    (let ((efrit-repl-context-budget 123))
      (should (= 123 (efrit-repl-session-context-budget))))))

(ert-deftest test-repl-session-persist-round-trip-keeps-api-messages ()
  "Saved API messages come back with symbol keys and vector content: the
serializer used string keys against symbol-keyed messages and every
message was written as null."
  (let* ((efrit-session-persist-dir (make-temp-file "efrit-persist-" t))
         (session (efrit-repl-session-create)))
    (unwind-protect
        (progn
          (efrit-repl-session-add-user-message session "shown" "api text")
          (test-repl-session--tool-round session "t1" "result")
          (test-repl-session--assistant session "done")
          (should (efrit-session-persist-save session))
          (let* ((loaded (efrit-session-persist-load (efrit-repl-session-id session)))
                 (messages (efrit-repl-session-api-messages loaded)))
            (should (= 4 (length messages)))
            (should (equal "user" (cdr (assq 'role (nth 0 messages)))))
            (should (equal "api text" (cdr (assq 'content (nth 0 messages)))))
            (should (vectorp (cdr (assq 'content (nth 1 messages)))))
            (should (equal "done" (efrit-repl-session-last-answer loaded)))
            ;; The loaded history goes through the API path unchanged
            (should (= 4 (length (efrit-repl-session-get-api-messages loaded))))))
      (delete-directory efrit-session-persist-dir t))))

(ert-deftest test-repl-session-upgrade-from-old-layout ()
  "A record from the 14-slot layout is rebuilt with its values in the
right slots by name and the new slots at their defaults (a stale
`working' becomes idle); the registry and the active session point at
the new one; a current record is left alone."
  (let* ((old (record 'efrit-repl-session
                      "repl-old" '(1 2) '(3 4) 'working 'buf '(conv) '(api) 'budget
                      '(tools) '(start) "/root/" "title" '(q) t))
         (efrit-repl-session--registry (make-hash-table :test 'equal))
         (efrit-repl-session--active old))
    (puthash "repl-old" old efrit-repl-session--registry)
    (should (= 15 (length old)))
    ;; the new accessor is exactly what broke live
    (should-error (efrit-repl-session-queue old) :type 'args-out-of-range)
    (let ((new (efrit-repl-session-upgrade old)))
      (should new)
      (should (equal "repl-old" (efrit-repl-session-id new)))
      ;; a turn cannot survive the reload that made the upgrade
      ;; necessary: working becomes idle, or every submit says busy
      (should (eq 'idle (efrit-repl-session-status new)))
      (should (equal "/root/" (efrit-repl-session-project-root new)))
      (should (equal '(q) (efrit-repl-session-pending-question new)))
      (should (eq t (efrit-repl-session-interrupt-requested new)))
      (should-not (efrit-repl-session-queue new))
      (should-not (efrit-repl-session-steering new))
      (should (eq new (gethash "repl-old" efrit-repl-session--registry)))
      (should (eq new efrit-repl-session--active))
      (should-not (efrit-repl-session-upgrade new))
      (should (equal (list (cons old new)) (progn (puthash "x" old efrit-repl-session--registry)
                                                  (efrit-repl-session-upgrade-all)))))))

(defun test-repl-session--block (&rest pairs)
  "A content block as the stream assembles it: a hash table with string keys from PAIRS."
  (let ((h (make-hash-table :test 'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) h))
    h))

(ert-deftest test-repl-session-drops-thinking-blocks-the-api-refuses ()
  "A thinking block with no text or no signature never goes out again: the
API fails the whole request on it (\"each thinking block must contain
thinking\"), and did so 37 times in a row on the mini, 2026-12-10.  A
signed one with text stays; a redacted one stays; an assistant message
left with nothing is dropped; stream-shaped (hash) and reloaded
\(alist) blocks alike."
  (let ((session (efrit-repl-session-create)))
    (efrit-repl-session-add-user-message session "q1")
    ;; the mini's shape: both fields present, both empty, then real text
    (efrit-repl-session-add-assistant-message
     session (vector (test-repl-session--block "type" "thinking" "thinking" "" "signature" "")
                     (test-repl-session--block "type" "text" "text" "a1")))
    (efrit-repl-session-add-user-message session "q2")
    ;; nothing but a dead block: the message goes
    (efrit-repl-session-add-assistant-message
     session (vector (test-repl-session--block "type" "thinking" "thinking" "some text")))
    (efrit-repl-session-add-user-message session "q3")
    ;; a reloaded session's alist shape; the good block and the redacted one stay
    (efrit-repl-session-add-assistant-message
     session (list '((type . "thinking") (thinking . "") (signature . "x"))
                   '((type . "thinking") (thinking . "kept") (signature . "sig"))
                   '((type . "redacted_thinking") (data . "opaque"))
                   '((type . "text") (text . "a3"))))
    (should (= 3 (efrit-repl-session-repair-thinking-blocks session)))
    (let ((msgs (efrit-repl-session-api-messages session)))
      (should (= 5 (length msgs)))
      (should (equal '("user" "assistant" "user" "user" "assistant")
                     (mapcar (lambda (m) (alist-get 'role m)) msgs)))
      (should (equal '("text") (mapcar (lambda (b) (gethash "type" b))
                                       (append (alist-get 'content (nth 1 msgs)) nil))))
      (should (equal '("thinking" "redacted_thinking" "text")
                     (mapcar (lambda (b) (alist-get 'type b))
                             (append (alist-get 'content (nth 4 msgs)) nil)))))
    ;; a second pass finds nothing; the request path runs it
    (should (= 0 (efrit-repl-session-repair-thinking-blocks session)))
    (should (= 5 (length (efrit-repl-session-get-api-messages session))))
    (should (equal "a3" (efrit-repl-session-last-answer session)))))

(ert-deftest test-repl-session-repairs-dangling-tool-use ()
  "A tool_use with no tool_result after it gets an error result before the
history goes to the API: inserted as a new user message when nothing
follows, merged into the next user message when it answers only some of
the ids.  A complete history is left alone."
  (let ((s (efrit-repl-session-create)))
    (cl-flet ((use (id) (let ((h (make-hash-table :test 'equal)))
                          (puthash "type" "tool_use" h) (puthash "id" id h)
                          (puthash "name" "eval_sexp" h) (puthash "input" (make-hash-table) h) h))
              (res (id) `((type . "tool_result") (tool_use_id . ,id) (content . "ok")))
              (ids (m) (cl-loop for b in (efrit-repl-session--content-blocks m)
                                collect (efrit-repl-session--block-get b "tool_use_id"))))
      ;; dangling at the end of the history
      (setf (efrit-repl-session-api-messages s)
            (list '((role . "user") (content . "go"))
                  `((role . "assistant") (content . ,(vector (use "a"))))))
      (should (= 1 (efrit-repl-session-repair-tool-results s)))
      (let ((msgs (efrit-repl-session-api-messages s)))
        (should (= 3 (length msgs)))
        (should (equal "user" (alist-get 'role (nth 2 msgs))))
        (should (equal '("a") (ids (nth 2 msgs)))))
      (should (= 0 (efrit-repl-session-repair-tool-results s)))
      ;; two uses, one answered: the result is merged into the same message
      (setf (efrit-repl-session-api-messages s)
            (list '((role . "user") (content . "go"))
                  `((role . "assistant") (content . ,(vector (use "a") (use "b"))))
                  `((role . "user") (content . ,(vector (res "a"))))
                  '((role . "user") (content . "next"))))
      (should (= 1 (efrit-repl-session-repair-tool-results s)))
      (let ((msgs (efrit-repl-session-api-messages s)))
        (should (= 4 (length msgs)))
        (should (equal '("a" "b") (ids (nth 2 msgs))))
        (should (equal "next" (alist-get 'content (nth 3 msgs)))))
      ;; the user's next input landed right after the tool_use (the
      ;; live case): the result goes between them, the input stays
      (setf (efrit-repl-session-api-messages s)
            (list '((role . "user") (content . "go"))
                  `((role . "assistant") (content . ,(vector (use "a"))))
                  '((role . "user") (content . "4.1: OK"))))
      (should (= 1 (efrit-repl-session-repair-tool-results s)))
      (let ((msgs (efrit-repl-session-api-messages s)))
        (should (= 4 (length msgs)))
        (should (equal '("a") (ids (nth 2 msgs))))
        (should (equal "4.1: OK" (alist-get 'content (nth 3 msgs)))))
      ;; a result appended at the wrong place (a hand repair) is dropped
      (setf (efrit-repl-session-api-messages s)
            (list `((role . "assistant") (content . ,(vector (use "a"))))
                  '((role . "user") (content . "4.1: OK"))
                  `((role . "user") (content . ,(vector (res "a"))))))
      (efrit-repl-session-repair-tool-results s)
      (let ((msgs (efrit-repl-session-api-messages s)))
        (should (equal '("a") (ids (nth 1 msgs))))
        (should (equal "4.1: OK" (alist-get 'content (nth 2 msgs))))
        (should (= 3 (length msgs))))
      ;; get-api-messages repairs on the way out
      (setf (efrit-repl-session-api-messages s)
            (list `((role . "assistant") (content . ,(vector (use "z"))))))
      (should (= 2 (length (efrit-repl-session-get-api-messages s)))))))

(ert-deftest test-repl-session-orphan-result-says-it-may-have-had-effects ()
  "The result written for a call that never finished says the call may
have had effects (not \"treat it as not run\"), and a note names the
tools so the user knows what to check (0.33.0)."
  (let ((s (efrit-repl-session-create)) (notes nil))
    (cl-flet ((use (id name) (let ((h (make-hash-table :test 'equal)))
                               (puthash "type" "tool_use" h) (puthash "id" id h)
                               (puthash "name" name h) (puthash "input" (make-hash-table) h) h)))
      (setf (efrit-repl-session-api-messages s)
            (list '((role . "user") (content . "go"))
                  `((role . "assistant") (content . ,(vector (use "a" "edit_file") (use "b" "shell_exec"))))))
      (let ((listener (lambda (e) (push (alist-get :text e) notes))))
        (efrit-subscribe 'note listener)
        (unwind-protect
            (should (= 1 (efrit-repl-session-repair-tool-results s)))
          (efrit-unsubscribe 'note listener)))
      (let* ((msgs (efrit-repl-session-api-messages s))
             (block (aref (alist-get 'content (nth 2 msgs)) 0))
             (text (alist-get 'content block)))
        (should (string-match-p "may have had effects" text))
        (should-not (string-match-p "not run" text))
        (should (eq t (alist-get 'is_error block))))
      (should (= 1 (length notes)))
      (should (string-match-p "2 tool calls never got a result (edit_file, shell_exec)" (car notes))))))

(provide 'test-repl-session)
;;; test-repl-session.el ends here
