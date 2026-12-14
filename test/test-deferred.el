;;; test-deferred.el --- a permission nobody could grant waits for the user -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-deferred)
(require 'efrit-sandbox)
(require 'efrit-unattended)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-session-persist)
(require 'efrit-do)

(defun test-deferred--use (id name &rest pairs)
  (let ((h (make-hash-table :test 'equal)) (in (make-hash-table :test 'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) in))
    (puthash "type" "tool_use" h) (puthash "id" id h)
    (puthash "name" name h) (puthash "input" in h) h))

(defun test-deferred--text (s)
  (let ((h (make-hash-table :test 'equal)))
    (puthash "type" "text" h) (puthash "text" s h) h))

(defun test-deferred--response (content stop)
  (let ((r (make-hash-table :test 'equal)))
    (puthash "content" content r) (puthash "stop_reason" stop r) r))

(defun test-deferred--result-blocks (session)
  "The tool_result blocks of SESSION's history, in order."
  (cl-loop for m in (efrit-repl-session-api-messages session)
           when (efrit-repl-session-tool-result-message-p m)
           append (append (alist-get 'content m) nil)))

(defun test-deferred--result-texts (session)
  "The tool_result texts of SESSION's history, in order, without result ids."
  (mapcar (lambda (b) (efrit-provenance-strip (alist-get 'content b)))
          (test-deferred--result-blocks session)))

(defun test-deferred--result-ids (session)
  "The leading result ids (\"#N\") of SESSION's tool_result texts, nil where none."
  (mapcar (lambda (b)
            (let ((text (alist-get 'content b)))
              (and (stringp text) (string-match "\\`#[0-9]+" text) (match-string 0 text))))
          (test-deferred--result-blocks session)))

(ert-deftest test-deferred-sandbox-defers-unattended-instead-of-denying ()
  "With prompts answered by policy, an uncovered request is deferred: the
denial carries the deferred flag and text, the round's deferred record
is set, and the result says the call waits.  With the feature off, or
under a loop that cannot pause (`efrit-deferred-supported' nil), the
old denial."
  (let ((efrit-current-session-id "def-1")
        (efrit-sandbox-request-function (lambda (_req) nil))
        (efrit-sandbox-enabled t)
        (efrit-unattended-mode nil)
        ;; the loop binds this from its adapter; here the sandbox is
        ;; called directly
        (efrit-deferred-supported t)
        (notes nil))
    (clrhash efrit-sandbox--turn-state)
    (efrit-deferred-take "def-1")
    (let ((l (lambda (e) (push (alist-get :text e) notes))))
      (efrit-subscribe 'note l)
      (unwind-protect
          (progn
            (efrit-unattended-mode 1)
            ;; a write far outside any project: never expected, would ask
            (let ((err (should-error (efrit-sandbox-check 'write "/nowhere/outside/x.txt" "edit_file")
                                     :type 'efrit-sandbox-denied)))
              (should (efrit-sandbox-request-deferred (cadr err)))
              (should (string-match-p "nobody is here to grant" (efrit-sandbox-denied-tool-result (cadr err)))))
            (let ((d (efrit-deferred-take "def-1")))
              (should d)
              (should (eq 'write (efrit-deferred-cap d)))
              (should (equal "edit_file" (efrit-deferred-tool d))))
            (should-not (efrit-deferred-take "def-1"))
            (should (cl-some (lambda (n) (string-match-p "turn will pause" n)) notes))
            ;; a rule's refusal is not deferred: nobody could grant it anyway
            (let ((err (should-error (efrit-sandbox-check 'shell "rm -rf /tmp/x" "shell_exec")
                                     :type 'efrit-sandbox-denied)))
              (should-not (efrit-sandbox-request-deferred (cadr err))))
            (should-not (efrit-deferred-take "def-1"))
            ;; off: denied as before, nothing deferred
            (let ((efrit-deferred-enabled nil))
              (let ((err (should-error (efrit-sandbox-check 'write "/nowhere/outside/y.txt" "edit_file")
                                       :type 'efrit-sandbox-denied)))
                (should-not (efrit-sandbox-request-deferred (cadr err))))
              (should-not (efrit-deferred-take "def-1")))
            ;; a loop that cannot pause on a question (efrit-do): denied
            (let ((efrit-deferred-supported nil))
              (let ((err (should-error (efrit-sandbox-check 'write "/nowhere/outside/z.txt" "edit_file")
                                       :type 'efrit-sandbox-denied)))
                (should-not (efrit-sandbox-request-deferred (cadr err))))
              (should-not (efrit-deferred-take "def-1"))))
        (efrit-unattended-mode -1)
        (efrit-unsubscribe 'note l)
        (clrhash efrit-sandbox--turn-state)))))

(ert-deftest test-deferred-meta-round-trips ()
  "The record keeps the whole batch; the content to run again starts at
the deferred call (the calls before it ran); nested inputs survive the
session file; the question uses the sandbox's words."
  (let* ((d (efrit-deferred-create :cap 'write :target "/p/a/" :tool "edit_file" :detail "a.el"
                                   :tool-id "t2"))
         (opts (make-hash-table :test 'equal))
         (content (vector (test-deferred--use "t1" "read_file" "path" "a.el")
                          (test-deferred--use "t2" "edit_file" "path" "/p/a/x.el" "old_str" "a" "new_str" "b"
                                              "opts" opts)
                          (test-deferred--use "t3" "read_file" "path" "b.el"))))
    (puthash "flags" (vector "x" "y") opts)
    (efrit-deferred-record d content)
    (should (= 3 (length (efrit-deferred-uses d))))
    (should (equal '("t2" "t3") (mapcar #'car (efrit-deferred-uses-from d))))
    (let* ((meta (efrit-deferred-meta d))
           (back (efrit-deferred-from-meta meta))
           (again (efrit-deferred-content back)))
      (should (eq 'permission (plist-get meta :kind)))
      (should (eq 'write (efrit-deferred-cap back)))
      (should (equal "/p/a/" (efrit-deferred-target back)))
      (should (equal "t2" (efrit-deferred-tool-id back)))
      (should (= 2 (length again)))
      (should (equal "edit_file" (gethash "name" (aref again 0))))
      (should (equal "b" (gethash "new_str" (gethash "input" (aref again 0)))))
      (should (equal ["x" "y"] (gethash "flags" (gethash "opts" (gethash "input" (aref again 0))))))
      (should (equal "read_file" (gethash "name" (aref again 1)))))
    (should (string-match-p "edit_file asked to write under /p/a/ (a.el)" (efrit-deferred-question d)))
    ;; answers: the three options or one plain word; a sentence that
    ;; starts with "y" is not a yes
    (should (eq 'allow (efrit-deferred-answer-kind "Allow it once and go on")))
    (should (eq 'allow (efrit-deferred-answer-kind " yes ")))
    (should (eq 'deny (efrit-deferred-answer-kind "Deny it and go on")))
    (should (eq 'stop (efrit-deferred-answer-kind "Stop here")))
    (should (eq 'deny (efrit-deferred-answer-kind "no thanks")))
    (should (eq 'deny (efrit-deferred-answer-kind "you must not write there")))
    (should (eq 'deny (efrit-deferred-answer-kind "yes but only x.el")))
    (should (eq 'deny (efrit-deferred-answer-kind nil)))))

(ert-deftest test-deferred-cons-targets-round-trip ()
  "The sandbox's cons targets survive the session file as themselves, so
the one-time grant on `Allow' matches the request the user saw; the
question describes them in the sandbox's words."
  (dolist (case `((shell (shell "git" "make") "run git, make")
                  (shell (command . "git status") "run the command git status")
                  (net (host . "example.invalid") "access the network")
                  (buffer (buffer . "*scratch*") "touch ")))
    (pcase-let ((`(,cap ,target ,words) case))
      (let* ((d (efrit-deferred-create :cap cap :target target :tool "shell_exec" :tool-id "s1"))
             (meta (efrit-deferred-meta d))
             ;; the session file's round trip (efrit-session-persist)
             (json (let ((json-object-type 'alist) (json-array-type 'list) (json-key-type 'string))
                     (json-read-from-string (json-encode (list (cons "target" (plist-get meta :target)))))))
             (back (efrit-deferred-from-meta meta))
             (from-file (efrit-deferred-target-from-json (cdr (assoc "target" json)))))
        (should (equal target (efrit-deferred-target back)))
        (should (equal target from-file))
        (should (string-match-p (regexp-quote words) (efrit-deferred-question d))))))
  ;; a target nobody can rebuild is nil, never the catch-all t: the
  ;; loop reads nil as "cannot replay" and denies
  (should-not (efrit-deferred-target-from-json '(("kind" . "weird"))))
  (should-not (efrit-deferred-target-from-json '(("kind" . "host"))))
  (should-not (efrit-deferred-target-from-json 42)))

(defmacro test-deferred--with-loop (responses tool-fn &rest body)
  "Run BODY with the API stubbed to RESPONSES and the tool dispatcher to TOOL-FN (item → string).
The data directory is a throwaway: the grants, denials and transcripts
these turns record must not land in the user's own files."
  (declare (indent 2))
  `(let* ((test-responses ,responses) (efrit-review-enabled nil) (efrit-limits-ask nil)
          (efrit-data-directory (make-temp-file "efrit-deferred-" t))
          (efrit-session-persist-dir (expand-file-name "sessions" efrit-data-directory))
          (efrit-sandbox-enabled t)
          (efrit-sandbox-request-function (lambda (_req) nil)))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (_session _messages callback)
                  (let ((r (pop test-responses)))
                    (if r (funcall callback r nil) (funcall callback nil "queue empty")))))
               ((symbol-function 'efrit-do--execute-tool-string) ,tool-fn)
               ((symbol-function 'efrit-agent-set-status) #'ignore))
       (unwind-protect (progn ,@body)
         (clrhash efrit-repl-loop--active)
         (clrhash efrit-sandbox--turn-state)
         (delete-directory efrit-data-directory t)))))

(ert-deftest test-deferred-loop-pauses-and-allow-replays-the-batch ()
  "Unattended, a batch whose second call defers: the first ran, the
second says it waits, the third says it was not run; the turn ends
waiting with a permission question on the session.  `Allow' grants
once and runs the batch again from the deferred call: the first call
is not run twice, the fresh results replace the old ones in place, and
the turn then goes on to the model's answer."
  (let* ((session (efrit-repl-session-create))
         (id (efrit-repl-session-id session))
         (ran nil) (reasons nil) (events nil)
         (tool-fn (lambda (item)
                    (let ((name (gethash "name" item)))
                      (push name ran)
                      (if (equal name "edit_file")
                          ;; the dispatcher's sandbox path: check, deny → text
                          (condition-case err
                              (progn (efrit-sandbox-check 'write "/nowhere/outside/x.txt" "edit_file") "written")
                            (efrit-sandbox-denied
                             (concat efrit-sandbox-denied-prefix (efrit-sandbox-denied-tool-result (cadr err)))))
                        "ok")))))
    (test-deferred--with-loop
        (list (test-deferred--response (vector (test-deferred--use "t1" "read_file" "path" "a")
                                               (test-deferred--use "t2" "edit_file" "path" "/nowhere/outside/x.txt")
                                               (test-deferred--use "t3" "read_file" "path" "b"))
                                       "tool_use")
              (test-deferred--response (vector (test-deferred--text "done")) "end_turn"))
        tool-fn
      (let ((l (lambda (e) (push (alist-get :type e) events))))
        (efrit-subscribe 'question l)
        (efrit-subscribe 'permission-deferred l)
        (efrit-subscribe 'permission-answered l)
        (unwind-protect
            (progn
              (efrit-unattended-mode 1)
              (efrit-repl-continue session "edit it" (lambda (_s r) (push r reasons)))
              (efrit-unattended-mode -1)
              ;; paused
              (should (equal '("waiting-for-user") reasons))
              (should (eq 'waiting (efrit-repl-session-status session)))
              (should (equal '("read_file" "edit_file") (reverse ran)))
              (let ((pending (efrit-repl-session-pending-question session)))
                (should pending)
                (should (eq 'permission (plist-get (nth 3 pending) :kind)))
                (should (equal "t2" (plist-get (nth 3 pending) :tool-id)))
                (should (= 3 (length (plist-get (nth 3 pending) :uses)))))
              (let ((texts (test-deferred--result-texts session)))
                (should (= 3 (length texts)))
                (should (equal "ok" (nth 0 texts)))
                (should (string-match-p "nobody is here to grant" (nth 1 texts)))
                (should (string-match-p "not run" (nth 2 texts))))
              (should (memq 'permission-deferred events))
              (should (memq 'question events))
              ;; the result ids (#N) stamped so far; the replay stamps
              ;; fresh ones for the calls it runs, so ids stay unique
              ;; and match the turn's provenance entries
              (let ((ids-before (test-deferred--result-ids session)))
                (should (equal '("#1" "#2" "#3") ids-before))
                ;; the user comes back and allows
                (setq ran nil)
                (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
                       (deferred (efrit-deferred-from-meta meta)))
                  (setf (efrit-repl-session-pending-question session) nil)
                  (should (eq 'allow (efrit-repl-loop-resume-after-deferred-answer
                                      session deferred "Allow it once and go on" (lambda (_s r) (push r reasons))))))
                ;; the first call ran before the pause and is not run again
                (should (equal '("edit_file" "read_file") (reverse ran)))
                (should (equal '("end_turn" "waiting-for-user") reasons))
                (should (eq 'idle (efrit-repl-session-status session)))
                ;; one assistant message with the batch, one results
                ;; message whose last two results were replaced in place
                (let ((texts (test-deferred--result-texts session))
                      (assistants (cl-count-if (lambda (m) (equal (alist-get 'role m) "assistant"))
                                               (efrit-repl-session-api-messages session))))
                  (should (= 3 (length texts)))
                  (should (equal "ok" (nth 0 texts)))
                  (should (equal "written" (nth 1 texts)))
                  (should (equal "ok" (nth 2 texts)))
                  ;; #1 stays; the two replayed calls got the next ids
                  (should (equal '("#1" "#4" "#5") (test-deferred--result-ids session)))
                  (should (equal '(4 5) (mapcar #'efrit-provenance-entry-id (efrit-provenance-entries id))))
                  (should-not (cl-some (lambda (b) (eq (alist-get 'is_error b) t))
                                       (test-deferred--result-blocks session)))
                  ;; the batch message and the final answer
                  (should (= 2 assistants))))
              (should (memq 'permission-answered events)))
          (efrit-unattended-mode -1)
          (efrit-unsubscribe 'question l)
          (efrit-unsubscribe 'permission-deferred l)
          (efrit-unsubscribe 'permission-answered l))))))

(ert-deftest test-deferred-deny-rewrites-the-result-and-goes-on ()
  "`Deny' leaves the batch's results but makes the deferred call read as
the user's no; the loop sends the next request and the model answers."
  (let* ((session (efrit-repl-session-create))
         (reasons nil)
         (tool-fn (lambda (item)
                    (if (equal (gethash "name" item) "edit_file")
                        (condition-case err
                            (progn (efrit-sandbox-check 'write "/nowhere/outside/x.txt" "edit_file") "written")
                          (efrit-sandbox-denied
                           (concat efrit-sandbox-denied-prefix (efrit-sandbox-denied-tool-result (cadr err)))))
                      "ok"))))
    (test-deferred--with-loop
        (list (test-deferred--response (vector (test-deferred--use "t1" "edit_file" "path" "/nowhere/outside/x.txt")) "tool_use")
              (test-deferred--response (vector (test-deferred--text "ok, without it")) "end_turn"))
        tool-fn
      (unwind-protect
          (progn
            (efrit-unattended-mode 1)
            (efrit-repl-continue session "edit it" (lambda (_s r) (push r reasons)))
            (efrit-unattended-mode -1)
            (should (eq 'waiting (efrit-repl-session-status session)))
            (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
                   (deferred (efrit-deferred-from-meta meta)))
              (setf (efrit-repl-session-pending-question session) nil)
              (should (eq 'deny (efrit-repl-loop-resume-after-deferred-answer
                                 session deferred "Deny it and go on" (lambda (_s r) (push r reasons))))))
            (should (equal '("end_turn" "waiting-for-user") reasons))
            (let ((texts (test-deferred--result-texts session)))
              (should (= 1 (length texts)))
              (should (string-match-p "The user declined" (car texts)))
              (should-not (string-match-p "nobody is here" (car texts))))
            (should (string-match-p "without it" (efrit-repl-session-last-answer session))))
        (efrit-unattended-mode -1)))))

(ert-deftest test-deferred-survives-the-session-file ()
  "The waiting question and its batch are saved with the session and come
back on load, the session waiting."
  (let* ((efrit-session-persist-dir (make-temp-file "efrit-deferred" t))
         (session (efrit-repl-session-create))
         (d (efrit-deferred-create :cap 'net :target "example.invalid" :tool "fetch_url" :detail nil :tool-id "u1")))
    (unwind-protect
        (progn
          (efrit-deferred-record d (vector (test-deferred--use "u1" "fetch_url" "url" "https://example.invalid/x")))
          (setf (efrit-repl-session-pending-question session)
                (list (efrit-deferred-question d) efrit-deferred-options (current-time) (efrit-deferred-meta d)))
          (efrit-repl-session-set-status session 'waiting)
          (should (efrit-session-persist-save session))
          (let* ((loaded (efrit-session-persist-load (efrit-repl-session-id session)))
                 (pending (efrit-repl-session-pending-question loaded))
                 (back (efrit-deferred-from-meta (nth 3 pending))))
            (should (eq 'waiting (efrit-repl-session-status loaded)))
            (should (string-match-p "fetch_url asked" (nth 0 pending)))
            (should (equal efrit-deferred-options (nth 1 pending)))
            (should (eq 'net (efrit-deferred-cap back)))
            (should (equal "u1" (efrit-deferred-tool-id back)))
            (should (equal "https://example.invalid/x"
                           (gethash "url" (gethash "input" (aref (efrit-deferred-content back) 0)))))))
      (delete-directory efrit-session-persist-dir t))))

(provide 'test-deferred)
;;; test-deferred.el ends here
