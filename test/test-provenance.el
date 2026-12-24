;;; test-provenance.el --- result ids and the Sources line -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-provenance)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-review)
(require 'efrit-do)

(defun test-provenance--input (&rest pairs)
  (let ((h (make-hash-table :test 'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) h))
    h))

(ert-deftest test-provenance-stamp-numbers-results-across-turns ()
  "Each result gets the next id; the ids continue from the history at the
next turn; the feature off leaves the text alone."
  (let ((id "prov-1"))
    (efrit-provenance-forget id)
    (efrit-provenance-begin-turn id nil)
    (should (equal "#1 ok" (efrit-provenance-stamp id "t1" "read_file" (test-provenance--input "path" "a.el") "ok" t)))
    (should (equal "#2 Error: x" (efrit-provenance-stamp id "t2" "shell_exec" (test-provenance--input "command" "make") "Error: x" nil)))
    (should (= 1 (efrit-provenance-id-for-tool-use id "t1")))
    (should (equal '("#1 read_file a.el" "#2 shell_exec make")
                   (mapcar #'efrit-provenance-describe (efrit-provenance-entries id))))
    ;; a new turn over a history whose highest stamped id is 7
    (efrit-provenance-begin-turn
     id (list '((role . "user") (content . "go"))
              `((role . "user") (content . ,(vector '((type . "tool_result") (tool_use_id . "x") (content . "#7 old")))))))
    (should (null (efrit-provenance-entries id)))
    (should (equal "#8 ok" (efrit-provenance-stamp id "t3" "read_file" nil "ok" t)))
    (let ((efrit-provenance-enabled nil))
      (should (equal "plain" (efrit-provenance-stamp id "t4" "read_file" nil "plain" t))))
    (efrit-provenance-forget id)))

(ert-deftest test-provenance-parses-the-sources-line ()
  "The trailing line, with or without the colon or bold, with # or commas; nothing elsewhere."
  (should (equal '(12 15) (efrit-provenance-parse-sources "The answer.\nSources: #12 #15")))
  (should (equal '(12 15) (efrit-provenance-parse-sources "The answer.\n\n**Sources:** #12, #15\n")))
  (should (equal '(3) (efrit-provenance-parse-sources "Sources #3.")))
  (should (equal '(4 5) (efrit-provenance-parse-sources "x\nSources: 4 5 4")))
  ;; words around the ids (0.33.2): the #N tokens count, bare numbers do not
  (should (equal '(12 15) (efrit-provenance-parse-sources "x\nSources: #12 (the file, line 40), #15 (the grep)")))
  (should (equal '(7) (efrit-provenance-parse-sources "x\n- **Sources**: #7 read_file a.el.")))
  (should-not (efrit-provenance-parse-sources "x\nSources: none of this turn"))
  (should-not (efrit-provenance-parse-sources "Sources: #12 are listed above.\nMore text."))
  (should-not (efrit-provenance-parse-sources "No line here"))
  (should-not (efrit-provenance-parse-sources nil)))

(ert-deftest test-provenance-resolves-refs-and-counts-dropped ()
  "Only ids of this turn whose call succeeded are references; a failed
call, an unknown id and a stale id are dropped and counted.  An event
and a note say what was kept."
  (let ((id "prov-2") (events nil) (notes nil))
    (efrit-provenance-forget id)
    (efrit-provenance-begin-turn id nil)
    (efrit-provenance-stamp id "t1" "read_file" (test-provenance--input "path" "a.el") "ok" t)
    (efrit-provenance-stamp id "t2" "shell_exec" (test-provenance--input "command" "make") "Error: x" nil)
    (efrit-provenance-stamp id "t3" "search_content" (test-provenance--input "pattern" "foo") "hits" t)
    (let ((l1 (lambda (e) (push e events))) (l2 (lambda (e) (push (alist-get :text e) notes))))
      (efrit-subscribe 'sources l1)
      (efrit-subscribe 'note l2)
      (unwind-protect
          (pcase-let ((`(,refs . ,dropped)
                       (efrit-provenance-note-answer id nil "Found it.\nSources: #3 #1 #2 #9")))
            (should (equal '(3 1) (mapcar #'efrit-provenance-entry-id refs)))
            (should (= 2 dropped))
            (should (= 1 (length events)))
            (should (= 2 (alist-get :dropped (car events))))
            (should (equal '(3 1) (mapcar (lambda (r) (plist-get r :id)) (alist-get :refs (car events)))))
            (should (cl-some (lambda (n) (string-match-p "#3 search_content foo, #1 read_file a.el; 2 ids dropped" n)) notes))
            ;; no line: nothing noted
            (should-not (efrit-provenance-note-answer id nil "Just an answer.")))
        (efrit-unsubscribe 'sources l1)
        (efrit-unsubscribe 'note l2)))
    (efrit-provenance-forget id)))

(ert-deftest test-provenance-review-recap-shows-result-ids ()
  "The reviewer's EARLIER THIS TURN lines carry the result id of each call."
  (let ((id "prov-3"))
    (efrit-provenance-forget id)
    (efrit-provenance-begin-turn id nil)
    (efrit-provenance-stamp id "u1" "read_file" (test-provenance--input "path" "a.el") "ok" t)
    (let* ((use (let ((h (make-hash-table :test 'equal)) (in (test-provenance--input "path" "a.el")))
                  (puthash "type" "tool_use" h) (puthash "id" "u1" h)
                  (puthash "name" "read_file" h) (puthash "input" in h) h))
           (messages (list '((role . "user") (content . "fix a.el"))
                           `((role . "assistant") (content . ,(vector use)))
                           `((role . "user") (content . ,(vector '((type . "tool_result") (tool_use_id . "u1") (content . "#1 ok"))))))))
      (should (string-match-p "- read_file a.el -> #1" (efrit-review-turn-recap messages id)))
      ;; without a session, the old shape
      (should (string-match-p "- read_file a.el$" (efrit-review-turn-recap messages))))
    (efrit-provenance-forget id)))

(ert-deftest test-provenance-loop-stamps-results-and-reads-the-answer ()
  "Through the REPL loop: the tool_result the model reads begins with its
id (the buffer row shows the plain text), and the answer's Sources line
is resolved at end_turn."
  (let* ((session (efrit-repl-session-create))
         (id (efrit-repl-session-id session))
         (efrit-review-enabled nil)
         (rows nil) (sources nil)
         (use (let ((h (make-hash-table :test 'equal)) (in (test-provenance--input "path" "a.el")))
                (puthash "type" "tool_use" h) (puthash "id" "t1" h)
                (puthash "name" "read_file" h) (puthash "input" in h) h))
         (text (let ((h (make-hash-table :test 'equal)))
                 (puthash "type" "text" h) (puthash "text" "It says hello.\nSources: #1" h) h))
         (response (lambda (content stop)
                     (let ((r (make-hash-table :test 'equal)))
                       (puthash "content" content r) (puthash "stop_reason" stop r) r)))
         (responses (list (funcall response (vector use) "tool_use")
                          (funcall response (vector text) "end_turn"))))
    (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
               (lambda (_session _messages callback) (funcall callback (pop responses) nil)))
              ((symbol-function 'efrit-do--execute-tool-string) (lambda (_item) "hello"))
              ((symbol-function 'efrit-agent-set-status) #'ignore))
      (let ((l1 (lambda (e) (push (alist-get :result e) rows)))
            (l2 (lambda (e) (push e sources))))
        (efrit-subscribe 'tool-result l1)
        (efrit-subscribe 'sources l2)
        (unwind-protect
            (progn
              (efrit-repl-continue session "what does a.el say")
              (should (eq 'idle (efrit-repl-session-status session)))
              ;; the row: plain; the API history: stamped
              (should (equal '("hello") rows))
              (let* ((msgs (efrit-repl-session-api-messages session))
                     (result (cl-find-if (lambda (m) (efrit-repl-session-tool-result-message-p m)) msgs))
                     (block (aref (alist-get 'content result) 0)))
                (should (equal "#1 hello" (alist-get 'content block))))
              (should (= 1 (length sources)))
              (should (equal '(1) (mapcar (lambda (r) (plist-get r :id)) (alist-get :refs (car sources)))))
              (should (= 0 (alist-get :dropped (car sources)))))
          (efrit-unsubscribe 'tool-result l1)
          (efrit-unsubscribe 'sources l2)
          (clrhash efrit-repl-loop--active)
          (efrit-provenance-forget id))))))

(ert-deftest test-provenance-reads-the-sources-line-beside-a-session-complete ()
  "A model that writes the answer with its Sources line as text and then
calls session_complete with a bare summary (Opus 5 on the direct API,
2026-12-10 live 1.1) still gets a `sources' event: the completion
message has no line, the text block of the same response does."
  (let* ((session (efrit-repl-session-create))
         (id (efrit-repl-session-id session))
         (efrit-review-enabled nil)
         (sources nil)
         (hash (lambda (&rest kv) (let ((h (make-hash-table :test 'equal)))
                                    (while kv (puthash (pop kv) (pop kv) h)) h)))
         (read (funcall hash "type" "tool_use" "id" "t1" "name" "read_file"
                        "input" (test-provenance--input "path" "a.el")))
         (text (funcall hash "type" "text" "text" "a.el says hello.\n\nSources: #1"))
         (done (funcall hash "type" "tool_use" "id" "t2" "name" "session_complete"
                        "input" (test-provenance--input "summary" "Read a.el and answered.")))
         (response (lambda (content stop)
                     (funcall hash "content" content "stop_reason" stop)))
         (responses (list (funcall response (vector read) "tool_use")
                          (funcall response (vector text done) "tool_use"))))
    (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
               (lambda (_session _messages callback) (funcall callback (pop responses) nil)))
              ((symbol-function 'efrit-do--execute-tool-string)
               (lambda (item)
                 (if (equal (gethash "name" item) "session_complete")
                     "[SESSION-COMPLETE: Read a.el and answered.]"
                   "hello")))
              ((symbol-function 'efrit-agent-set-status) #'ignore))
      (let ((l (lambda (e) (push e sources))))
        (efrit-subscribe 'sources l)
        (unwind-protect
            (progn
              (efrit-repl-continue session "what does a.el say")
              (should (eq 'idle (efrit-repl-session-status session)))
              (should (= 1 (length sources)))
              (should (equal '(1) (mapcar (lambda (r) (plist-get r :id)) (alist-get :refs (car sources)))))
              (should (equal "read_file" (plist-get (car (alist-get :refs (car sources))) :tool))))
          (efrit-unsubscribe 'sources l)
          (clrhash efrit-repl-loop--active)
          (efrit-provenance-forget id))))))

(provide 'test-provenance)
;;; test-provenance.el ends here
