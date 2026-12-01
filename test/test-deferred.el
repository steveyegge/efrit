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

(defun test-deferred--result-texts (session)
  "The tool_result texts of SESSION's history, in order, without result ids."
  (cl-loop for m in (efrit-repl-session-api-messages session)
           when (efrit-repl-session-tool-result-message-p m)
           append (cl-loop for b across (alist-get 'content m)
                           collect (efrit-provenance-strip (alist-get 'content b)))))

(ert-deftest test-deferred-sandbox-defers-unattended-instead-of-denying ()
  "With prompts answered by policy, an uncovered request is deferred: the
denial carries the deferred flag and text, the round's deferred record
is set, and the result says the call waits.  With the feature off, the
old denial."
  (let ((efrit-current-session-id "def-1")
        (efrit-sandbox-request-function (lambda (_req) nil))
        (efrit-sandbox-enabled t)
        (efrit-unattended-mode nil)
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
              (should-not (efrit-deferred-take "def-1"))))
        (efrit-unattended-mode -1)
        (efrit-unsubscribe 'note l)
        (clrhash efrit-sandbox--turn-state)))))

(ert-deftest test-deferred-meta-round-trips ()
  (let* ((d (efrit-deferred-create :cap 'write :target "/p/a/" :tool "edit_file" :detail "a.el"
                                   :tool-id "t2"))
         (content (vector (test-deferred--use "t1" "read_file" "path" "a.el")
                          (test-deferred--use "t2" "edit_file" "path" "/p/a/x.el" "old_str" "a" "new_str" "b"))))
    (efrit-deferred-record d content)
    (should (= 2 (length (efrit-deferred-uses d))))
    (let* ((meta (efrit-deferred-meta d))
           (back (efrit-deferred-from-meta meta))
           (again (efrit-deferred-content back)))
      (should (eq 'permission (plist-get meta :kind)))
      (should (eq 'write (efrit-deferred-cap back)))
      (should (equal "t2" (efrit-deferred-tool-id back)))
      (should (= 2 (length again)))
      (should (equal "edit_file" (gethash "name" (aref again 1))))
      (should (equal "b" (gethash "new_str" (gethash "input" (aref again 1))))))
    (should (string-match-p "edit_file asked to writing under /p/a/" (efrit-deferred-question d)))
    (should (eq 'allow (efrit-deferred-answer-kind "Allow it once and go on")))
    (should (eq 'deny (efrit-deferred-answer-kind "Deny it and go on")))
    (should (eq 'stop (efrit-deferred-answer-kind "Stop here")))
    (should (eq 'deny (efrit-deferred-answer-kind "no thanks")))))

(defmacro test-deferred--with-loop (responses tool-fn &rest body)
  "Run BODY with the API stubbed to RESPONSES and the tool dispatcher to TOOL-FN (item → string)."
  (declare (indent 2))
  `(let ((test-responses ,responses) (efrit-review-enabled nil) (efrit-limits-ask nil)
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
         (clrhash efrit-sandbox--turn-state)))))

(ert-deftest test-deferred-loop-pauses-and-allow-replays-the-batch ()
  "Unattended, a batch whose second call defers: the first ran, the
second says it waits, the third says it was not run; the turn ends
waiting with a permission question on the session.  `Allow' grants
once, runs the batch again, and the fresh results replace the old; the
turn then goes on to the model's answer."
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
              ;; the user comes back and allows
              (setq ran nil)
              (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
                     (deferred (efrit-deferred-from-meta meta)))
                (setf (efrit-repl-session-pending-question session) nil)
                (should (eq 'allow (efrit-repl-loop-resume-after-deferred-answer
                                    session deferred "Allow it once and go on" (lambda (_s r) (push r reasons))))))
              (should (equal '("read_file" "edit_file" "read_file") (reverse ran)))
              (should (equal '("end_turn" "waiting-for-user") reasons))
              (should (eq 'idle (efrit-repl-session-status session)))
              ;; one assistant message with the batch, one results message, replaced
              (let ((texts (test-deferred--result-texts session))
                    (assistants (cl-count-if (lambda (m) (equal (alist-get 'role m) "assistant"))
                                             (efrit-repl-session-api-messages session))))
                (should (= 3 (length texts)))
                (should (equal "written" (nth 1 texts)))
                (should (equal "ok" (nth 2 texts)))
                ;; the batch message and the final answer
                (should (= 2 assistants)))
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
