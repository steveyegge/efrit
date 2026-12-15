;;; test-followup-P.el --- two sessions prompting at once; the trust store is never written -*- lexical-binding: t; -*-

;;; Commentary:

;; B2 of the adversarial review follow-up (finding M1): while session
;; A's modal prompt is open, session B's sandbox request is kept for
;; the user (efrit-deferred) instead of waiting on A's command loop;
;; B's question menu opens when A's prompt closes.  Plus the write
;; denial on efrit-settings's registry and confirmed copies, which the
;; housekeeping rule let through with a data directory outside
;; `.efrit/' (fix2-T).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-events)
(require 'efrit-deferred)
(require 'efrit-sandbox)
(require 'efrit-settings)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-session-persist)
(require 'efrit-do)
(require 'efrit-agent)
(require 'efrit-agent-input)
(require 'efrit-choice)

;;;; Helpers

(defun test-followup-p--use (id name &rest pairs)
  (let ((h (make-hash-table :test 'equal)) (in (make-hash-table :test 'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) in))
    (puthash "type" "tool_use" h) (puthash "id" id h)
    (puthash "name" name h) (puthash "input" in h) h))

(defun test-followup-p--text (s)
  (let ((h (make-hash-table :test 'equal)))
    (puthash "type" "text" h) (puthash "text" s h) h))

(defun test-followup-p--response (content stop)
  (let ((r (make-hash-table :test 'equal)))
    (puthash "content" content r) (puthash "stop_reason" stop r) r))

(defun test-followup-p--result-texts (session)
  "The tool_result texts of SESSION's history, in order, without result ids."
  (cl-loop for m in (efrit-repl-session-api-messages session)
           when (efrit-repl-session-tool-result-message-p m)
           append (mapcar (lambda (b) (efrit-provenance-strip (alist-get 'content b)))
                          (append (alist-get 'content m) nil))))

(defun test-followup-p--write-tool (path)
  "A dispatcher stub: edit_file checks a write on PATH through the sandbox, the rest say ok."
  (lambda (item)
    (if (equal (gethash "name" item) "edit_file")
        (condition-case err
            (progn (efrit-sandbox-check 'write (gethash "path" (gethash "input" item) path) "edit_file")
                   "written")
          (efrit-sandbox-denied
           (concat (if (efrit-sandbox-request-deferred (cadr err)) efrit-deferred-prefix efrit-sandbox-denied-prefix)
                   (efrit-sandbox-denied-tool-result (cadr err)))))
      "ok")))

(defmacro test-followup-p--with-loop (responses tool-fn prompt-fn &rest body)
  "Run BODY with the API stubbed to RESPONSES, the dispatcher to TOOL-FN and the sandbox prompt to PROMPT-FN.
Throwaway data directory; the review and the limits are off."
  (declare (indent 3))
  `(let* ((test-responses ,responses) (efrit-review-enabled nil) (efrit-limits-ask nil)
          (efrit-data-directory (make-temp-file "efrit-followup-p-" t))
          (efrit-session-persist-dir (expand-file-name "sessions" efrit-data-directory))
          (efrit-sandbox-enabled t)
          (efrit-unattended-mode nil)
          (efrit-prompt-turn-unattended nil)
          (efrit-prompt-session-policy-function nil)
          (efrit-sandbox-request-function ,prompt-fn))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (_session _messages callback)
                  (let ((r (pop test-responses)))
                    (if r (funcall callback r nil) (funcall callback nil "queue empty")))))
               ((symbol-function 'efrit-do--execute-tool-string) ,tool-fn))
       (unwind-protect (progn ,@body)
         (clrhash efrit-repl-loop--active)
         (clrhash efrit-sandbox--turn-state)
         (delete-directory efrit-data-directory t)))))

(defun test-followup-p--agent-buffer (name root)
  "A fresh agent buffer NAME whose REPL session has ROOT."
  (let ((buf (get-buffer-create name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t)) (erase-buffer))
      (efrit-agent-mode)
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (setq default-directory root)
      (setq efrit-agent--repl-session (efrit-repl-session-create root))
      (setf (efrit-repl-session-buffer efrit-agent--repl-session) buf))
    buf))

(defun test-followup-p--wait-until (pred seconds)
  "Run timers until PRED is non-nil or SECONDS pass; return PRED's value."
  (let ((deadline (+ (float-time) seconds)) (got nil))
    (while (and (not (setq got (funcall pred))) (< (float-time) deadline))
      (sit-for 0.05))
    got))

;;;; The sandbox check while another session's prompt is open

(ert-deftest test-followup-p-held-by-other-reads-the-owner-against-this-session ()
  "The owner is compared with what `efrit-with-prompt-turn' would use: the
session id, or t outside a session.  A's own nested prompt is not held."
  (let ((efrit-prompt--owner nil) (efrit-current-session-id nil))
    (should-not (efrit-prompt-held-by-other-p))
    (setq efrit-prompt--owner "A")
    (should (efrit-prompt-held-by-other-p))
    (should (efrit-with-session "B" (efrit-prompt-held-by-other-p)))
    (should-not (efrit-with-session "A" (efrit-prompt-held-by-other-p)))
    (should-not (efrit-prompt-held-by-other-p "A"))
    ;; a prompt outside any session (owner t) holds every session, and
    ;; code outside any session is not held by it
    (setq efrit-prompt--owner t)
    (should (efrit-with-session "B" (efrit-prompt-held-by-other-p)))
    (should-not (efrit-prompt-held-by-other-p))))

(ert-deftest test-followup-p-second-session-defers-instead-of-waiting-on-the-first-prompt ()
  "A's prompt is open (owner A).  B's unusual request under a loop that
can pause is kept for the user: the denial carries `prompt-busy', B's
prompt function is never called, the `sandbox-deferred' event names B
and the reason, the note and the result say another session's prompt
is open, and the record's question says so too.  A's own nested
request still reaches the prompt.  A standing N for B still denies
without a prompt."
  (let* ((calls nil)
         (efrit-prompt--owner "A")
         (efrit-current-session-id nil)
         (efrit-sandbox-request-function (lambda (req) (push (efrit-sandbox-request-tool req) calls) nil))
         (efrit-sandbox-enabled t)
         (efrit-unattended-mode nil)
         (efrit-prompt-session-policy-function nil)
         (efrit-prompt-turn-unattended nil)
         (efrit-deferred-supported t)
         (notes nil) (events nil)
         (note-sub (lambda (e) (push (cons (alist-get :session-id e) (alist-get :text e)) notes)))
         (event-sub (lambda (e) (push e events))))
    (clrhash efrit-sandbox--turn-state)
    (efrit-deferred-take "B")
    (efrit-subscribe 'note note-sub)
    (efrit-subscribe 'sandbox-deferred event-sub)
    (efrit-subscribe 'sandbox-denied event-sub)
    (unwind-protect
        (progn
          ;; B: deferred, no prompt
          (let ((err (efrit-with-session "B"
                       (should-error (efrit-sandbox-check 'write "/nowhere/outside/b.txt" "edit_file" "b.txt")
                                     :type 'efrit-sandbox-denied))))
            (should (eq 'prompt-busy (efrit-sandbox-request-deferred (cadr err))))
            (should (string-match-p "another session's prompt" (efrit-sandbox-denied-tool-result (cadr err))))
            (should-not (string-match-p "nobody is here" (efrit-sandbox-denied-tool-result (cadr err)))))
          (should (null calls))
          (let ((ev (cl-find 'sandbox-deferred events :key (lambda (e) (alist-get :type e)))))
            (should ev)
            (should (equal "B" (alist-get :session-id ev)))
            (should (eq 'prompt-busy (alist-get :why ev)))
            (should (equal "edit_file" (alist-get :tool ev))))
          (let ((note (cl-find "B" notes :key #'car :test #'equal)))
            (should note)
            (should (string-match-p "another session's prompt is open" (cdr note)))
            (should (string-match-p "turn will pause" (cdr note))))
          (let ((d (efrit-deferred-take "B")))
            (should d)
            (should (eq 'prompt-busy (efrit-deferred-why d)))
            (should (string-match-p "\\`While another session's prompt was open, edit_file asked to write under"
                                    (efrit-deferred-question d)))
            (should (string-match-p "It could not ask you then" (efrit-deferred-question d))))
          (should-not (efrit-deferred-take "B"))
          ;; the owner's own request is not held: it reaches the prompt
          (efrit-with-session "A"
            (should-error (efrit-sandbox-check 'write "/nowhere/outside/a.txt" "edit_file") :type 'efrit-sandbox-denied))
          (should (equal '("edit_file") calls))
          (should-not (efrit-deferred-take "A"))
          ;; B's standing N this turn: denied, nothing kept, nothing asked
          (efrit-with-session "B"
            (efrit-sandbox-deny-rest-of-turn)
            (let ((err (should-error (efrit-sandbox-check 'write "/nowhere/outside/c.txt" "edit_file")
                                     :type 'efrit-sandbox-denied)))
              (should-not (efrit-sandbox-request-deferred (cadr err)))))
          (should (equal '("edit_file") calls))
          (should-not (efrit-deferred-take "B")))
      (efrit-unsubscribe 'note note-sub)
      (efrit-unsubscribe 'sandbox-deferred event-sub)
      (efrit-unsubscribe 'sandbox-denied event-sub)
      (clrhash efrit-sandbox--turn-state))))

(ert-deftest test-followup-p-loop-that-cannot-pause-is-denied-and-told-why ()
  "Under efrit-do (the adapter has no waiting state, `efrit-deferred-supported'
nil) B's request is denied without a prompt while A's prompt is open,
and the result says so.  The same with the deferral switched off."
  (let* ((calls nil)
         (efrit-prompt--owner "A")
         (efrit-current-session-id nil)
         (efrit-sandbox-request-function (lambda (req) (push (efrit-sandbox-request-tool req) calls) nil))
         (efrit-sandbox-enabled t)
         (efrit-unattended-mode nil)
         (efrit-prompt-session-policy-function nil)
         (efrit-prompt-turn-unattended nil)
         (efrit-deferred-supported nil)
         (denied nil)
         (sub (lambda (e) (push e denied))))
    (clrhash efrit-sandbox--turn-state)
    (efrit-subscribe 'sandbox-denied sub)
    (unwind-protect
        (progn
          (dolist (case (list (cons t nil) (cons nil t)))
            (let ((efrit-deferred-supported (car case))
                  (efrit-deferred-enabled (cdr case)))
              (let* ((err (efrit-with-session "B"
                            (should-error (efrit-sandbox-check 'write "/nowhere/outside/b.txt" "edit_file" "b.txt")
                                          :type 'efrit-sandbox-denied)))
                     (text (efrit-sandbox-denied-tool-result (cadr err))))
                (should-not (efrit-sandbox-request-deferred (cadr err)))
                (should (string-match-p "another session's prompt is open" text))
                (should (string-match-p "cannot pause" text))
                (should (string-match-p (regexp-quote efrit-sandbox-refused-by-rule) text))
                (should-not (efrit-deferred-take "B")))))
          (should (null calls))
          (should (= 2 (length denied)))
          (should (cl-every (lambda (e) (equal "B" (alist-get :session-id e))) denied)))
      (efrit-unsubscribe 'sandbox-denied sub)
      (clrhash efrit-sandbox--turn-state))))

;;;; Through the REPL loop and the agent buffer

(ert-deftest test-followup-p-b-pauses-under-a-prompt-and-its-menu-opens-when-a-closes ()
  "Two REPL sessions in one Emacs.  A's prompt is open; B's turn reaches an
unusual write.  B's turn pauses waiting-for-user with a permission
question (no prompt function call, `permission-deferred' and `question'
events for B), the question is in B's agent buffer, and its menu is
held back while A's prompt is open; `prompt-closed' for A opens it.
B's answer `Allow' runs the write and the turn ends."
  (let* ((efrit-agent-auto-show nil)
         (root-b (file-name-as-directory (make-temp-file "efrit-followup-p-b-" t)))
         (b (test-followup-p--agent-buffer " *followup-p-b*" root-b))
         (session (buffer-local-value 'efrit-agent--repl-session b))
         (id-b (efrit-repl-session-id session))
         (id-a "followup-p-session-A")
         (calls nil) (events nil) (reasons nil) (menu-opened 0)
         (listener (lambda (e) (push (cons (alist-get :type e) (alist-get :session-id e)) events)))
         (efrit-prompt--owner id-a)
         (efrit-choice--deferred nil) (efrit-choice--on-answer nil) (efrit-choice--answer nil))
    (test-followup-p--with-loop
        (list (test-followup-p--response
               (vector (test-followup-p--use "t1" "read_file" "path" "a")
                       (test-followup-p--use "t2" "edit_file" "path" "/nowhere/outside/b.txt")
                       (test-followup-p--use "t3" "read_file" "path" "c"))
               "tool_use")
              (test-followup-p--response (vector (test-followup-p--text "done")) "end_turn"))
        (test-followup-p--write-tool "/nowhere/outside/b.txt")
        (lambda (req) (push (efrit-sandbox-request-tool req) calls) nil)
      (dolist (type '(question permission-deferred sandbox-deferred permission-answered prompt-closed))
        (efrit-subscribe type listener))
      (cl-letf (((symbol-function 'efrit-agent-question-menu-available-p) (lambda () t))
                ((symbol-function 'efrit-choice--menu-available-p) (lambda () t))
                ((symbol-function 'efrit-choice--define-menu) (lambda () t))
                ((symbol-function 'efrit-choice-menu) (lambda () (interactive) (cl-incf menu-opened))))
        (unwind-protect
            (progn
              (efrit-repl-continue session "edit it" (lambda (_s r) (push r reasons)))
              ;; paused on the permission question, nobody prompted
              (should (equal '("waiting-for-user") reasons))
              (should (eq 'waiting (efrit-repl-session-status session)))
              (should (null calls))
              (let ((pending (efrit-repl-session-pending-question session)))
                (should pending)
                (should (eq 'permission (plist-get (nth 3 pending) :kind)))
                (should (equal "t2" (plist-get (nth 3 pending) :tool-id)))
                (should (string-match-p "another session's prompt" (nth 0 pending))))
              (should (member (cons 'permission-deferred id-b) events))
              (should (member (cons 'question id-b) events))
              (should (member (cons 'sandbox-deferred id-b) events))
              (let ((texts (test-followup-p--result-texts session)))
                (should (= 3 (length texts)))
                (should (string-match-p "another session's prompt" (nth 1 texts)))
                (should (string-match-p "not run" (nth 2 texts))))
              ;; the question is in B's buffer; its menu waited for the prompt
              (should (buffer-local-value 'efrit-agent--pending-question b))
              (should (eq 'waiting (buffer-local-value 'efrit-agent--status b)))
              (should (test-followup-p--wait-until (lambda () efrit-choice--deferred) 2))
              (should (= 0 menu-opened))
              ;; A's prompt closes: the held-back chooser is released
              ;; (efrit-choice reopens it from a timer)
              (setq efrit-prompt--owner nil)
              (efrit-publish 'prompt-closed `((:label . "edit_file's sandbox request") (:session-id . ,id-a)))
              (should (null efrit-choice--deferred))
              (should (member (cons 'prompt-closed id-a) events))
              (should (test-followup-p--wait-until (lambda () (> menu-opened 0)) 2))
              ;; the user allows: the write runs, the turn ends
              (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
                     (deferred (efrit-deferred-from-meta meta)))
                (setf (efrit-repl-session-pending-question session) nil)
                (should (eq 'allow (efrit-repl-loop-resume-after-deferred-answer
                                    session deferred "Allow it once and go on" (lambda (_s r) (push r reasons))))))
              (should (equal '("end_turn" "waiting-for-user") reasons))
              (should (eq 'idle (efrit-repl-session-status session)))
              (should (equal '("ok" "written" "ok") (test-followup-p--result-texts session)))
              (should (member (cons 'permission-answered id-b) events))
              (should (null calls)))
          (efrit-choice-close)
          (dolist (type '(question permission-deferred sandbox-deferred permission-answered prompt-closed))
            (efrit-unsubscribe type listener))
          (with-current-buffer b
            (efrit-agent--cancel-question-menu-timer)
            (when efrit-agent--repl-session
              (efrit-repl-session-set-status efrit-agent--repl-session 'idle)))
          (kill-buffer b)
          (delete-directory root-b t))))))

(ert-deftest test-followup-p-replay-takes-the-normal-path-and-can-defer-again ()
  "After the user's allow, the replayed batch goes through the sandbox
again: the deferred call passes on its one-time grant; a later call of
the same batch that needs a prompt while another prompt is open defers
again (a second pause, a second question), and with no prompt open it
asks as usual."
  (let* ((session (efrit-repl-session-create))
         (calls nil) (reasons nil)
         (efrit-prompt--owner "followup-p-session-A")
         (efrit-deferred--pending (make-hash-table :test 'equal)))
    (test-followup-p--with-loop
        (list (test-followup-p--response
               (vector (test-followup-p--use "t1" "read_file" "path" "a")
                       (test-followup-p--use "t2" "edit_file" "path" "/nowhere/outside/x.txt")
                       (test-followup-p--use "t3" "edit_file" "path" "/nowhere/outside/y.txt"))
               "tool_use")
              (test-followup-p--response (vector (test-followup-p--text "done")) "end_turn"))
        (test-followup-p--write-tool nil)
        (lambda (req) (push (efrit-sandbox-request-target req) calls) 'once)
      (efrit-repl-continue session "edit both" (lambda (_s r) (push r reasons)))
      (should (eq 'waiting (efrit-repl-session-status session)))
      (should (equal "t2" (plist-get (nth 3 (efrit-repl-session-pending-question session)) :tool-id)))
      ;; allow t2 while A's prompt is (again) open: t2 runs on its
      ;; grant, t3 defers in its turn
      (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
             (deferred (efrit-deferred-from-meta meta)))
        (setf (efrit-repl-session-pending-question session) nil)
        (should (eq 'allow (efrit-repl-loop-resume-after-deferred-answer
                            session deferred "Allow it once and go on" (lambda (_s r) (push r reasons))))))
      (should (equal '("waiting-for-user" "waiting-for-user") reasons))
      (should (eq 'waiting (efrit-repl-session-status session)))
      (should (null calls))
      (let ((pending (efrit-repl-session-pending-question session)))
        (should (equal "t3" (plist-get (nth 3 pending) :tool-id)))
        (should (string-match-p "another session's prompt" (nth 0 pending))))
      (let ((texts (test-followup-p--result-texts session)))
        (should (equal "written" (nth 1 texts)))
        (should (string-match-p "another session's prompt" (nth 2 texts))))
      ;; A's prompt is gone; the second allow runs t3 and the turn ends
      (setq efrit-prompt--owner nil)
      (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
             (deferred (efrit-deferred-from-meta meta)))
        (setf (efrit-repl-session-pending-question session) nil)
        (should (eq 'allow (efrit-repl-loop-resume-after-deferred-answer
                            session deferred "yes" (lambda (_s r) (push r reasons))))))
      (should (equal '("end_turn" "waiting-for-user" "waiting-for-user") reasons))
      (should (equal '("ok" "written" "written") (test-followup-p--result-texts session)))
      ;; the one-time grants covered the replays; the prompt was never
      ;; needed, so it was never called
      (should (null calls)))))

(ert-deftest test-followup-p-prompt-queue-wait-still-serves-the-other-prompts ()
  "A prompt that is not a sandbox request (a question, the limits menu)
still waits for the other session's prompt to close, then opens; it is
never answered for the user."
  (let* ((efrit-prompt--owner "A") (efrit-current-session-id nil) (ran nil)
         (efrit-prompt-queue-poll-seconds 0.01))
    (cl-letf (((symbol-function 'efrit-publish) #'ignore))
      (run-at-time 0.05 nil (lambda () (setq efrit-prompt--owner nil)))
      (should (eq 'asked (efrit-with-session "B"
                           (efrit-with-prompt-turn "the max-iterations limit prompt" 'denied
                             (setq ran t) 'asked))))
      (should ran)
      (should-not efrit-prompt--owner))))

;;;; The trust store is never written by the model

(ert-deftest test-followup-p-registry-and-confirmed-copies-are-never-written ()
  "With a data directory whose path holds no `.efrit/', the data directory
is a housekeeping place (a write under it passes), but the project
registry, the confirmed copies under `trusted/' and the data directory
entry itself (a rename would swap them) are always denied: no prompt,
no grant covers them, as named and as resolved."
  (let* ((efrit-data-directory (file-name-as-directory (make-temp-file "efrit-followup-p-data-" t)))
         (efrit-sandbox-enabled t)
         (efrit-sandbox-request-function (lambda (_req) 'project))
         (efrit-current-session-id "P")
         (efrit-prompt--owner nil)
         (notes nil)
         (sub (lambda (e) (push (alist-get :text e) notes)))
         (registry (efrit-settings-registry-file))
         (copy (expand-file-name "0123abcd.json"
                                 (expand-file-name efrit-settings-trusted-copies-directory efrit-data-directory)))
         (other (expand-file-name "sessions/s1.json" efrit-data-directory)))
    (should-not (string-match-p "\\.efrit/" efrit-data-directory))
    (clrhash efrit-sandbox--turn-state)
    (efrit-sandbox-reset-session (efrit-sandbox-project-root))
    (efrit-subscribe 'note sub)
    (unwind-protect
        (progn
          (dolist (target (list registry copy efrit-data-directory (directory-file-name efrit-data-directory)))
            (let ((err (should-error (efrit-sandbox-check 'write target "create_file")
                                     :type 'efrit-sandbox-denied)))
              (should (string-match-p "can never be granted" (efrit-sandbox-request-detail (cadr err))))
              (should-not (efrit-sandbox-request-asked (cadr err))))
            (should-not (efrit-sandbox-allowed-p 'write target))
            (should-not (efrit-sandbox-expected-p 'write target (efrit-sandbox-project-root)))
            ;; a grant on the whole data directory does not cover it
            (efrit-sandbox-grant 'write efrit-data-directory 'session)
            (should-not (efrit-sandbox-allowed-p 'write target))
            (efrit-sandbox-reset-session (efrit-sandbox-project-root)))
          ;; through a symlink to the data directory: the resolved name is caught
          (let ((link (concat (directory-file-name (make-temp-file "efrit-followup-p-link-" t)) "/data")))
            (make-symbolic-link (directory-file-name efrit-data-directory) link)
            (unwind-protect
                (should-error (efrit-sandbox-check 'write (expand-file-name "projects.json" link) "create_file")
                              :type 'efrit-sandbox-denied)
              (delete-file link)
              (delete-directory (file-name-directory link) t)))
          ;; the rest of the data directory is still housekeeping: no
          ;; prompt.  The temporary directory is moved aside for this
          ;; check, or the data directory (a temp dir here) would pass
          ;; as a scratch write instead
          (let ((scratch (make-temp-file "efrit-followup-p-scratch-" t)))
            (unwind-protect
                (let ((temporary-file-directory (file-name-as-directory scratch)))
                  (should (efrit-sandbox-check 'write other "create_file")))
              (delete-directory scratch t)))
          (should (cl-some (lambda (n) (string-match-p "housekeeping" n)) notes))
          (should-not (cl-some (lambda (n) (string-match-p "projects.json\\|trusted/" n)) notes)))
      (efrit-unsubscribe 'note sub)
      (efrit-sandbox-reset-session (efrit-sandbox-project-root))
      (clrhash efrit-sandbox--turn-state)
      (delete-directory efrit-data-directory t))))

(provide 'test-followup-P)
;;; test-followup-P.el ends here
