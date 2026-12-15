;;; test-followup-Z.el --- the cross-file leftovers of fix4-X and fix4-Y -*- lexical-binding: t; -*-

;;; Commentary:

;; The pieces of B9.32/B9.33 that lived in files their fixers did not
;; own: the diff preview under another session's prompt, the agent
;; buffer's answer to a paused limits question, the model's result
;; text for a deferred question, the persisted `on_allow', the readers'
;; cache under another session's prompt, and the elapsed timer that
;; still edited the buffer.  Two-session tests stub
;; `efrit-prompt--wait-for-turn' to record that it was reached: the old
;; code reached it, the new code must not.  Throwaway directories only.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'efrit-events)
(require 'efrit-deferred)
(require 'efrit-sandbox)
(require 'efrit-sandbox-store)
(require 'efrit-settings)
(require 'efrit-session-persist)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-do)
(require 'efrit-do-handlers)
(require 'efrit-tool-show-diff-preview)
(require 'efrit-agent)
(require 'efrit-agent-input)
(require 'efrit-agent-core)

(defvar efrit-project-root)

;;;; Helpers

(defun test-followup-z--use (id name &rest pairs)
  (let ((h (make-hash-table :test 'equal)) (in (make-hash-table :test 'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) in))
    (puthash "type" "tool_use" h) (puthash "id" id h)
    (puthash "name" name h) (puthash "input" in h) h))

(defun test-followup-z--text (s)
  (let ((h (make-hash-table :test 'equal)))
    (puthash "type" "text" h) (puthash "text" s h) h))

(defun test-followup-z--response (content stop)
  (let ((r (make-hash-table :test 'equal)))
    (puthash "content" content r) (puthash "stop_reason" stop r) r))

(defun test-followup-z--change (file old new)
  "One show_diff_preview change as the API hands it over."
  (let ((h (make-hash-table :test 'equal)))
    (puthash "file" file h) (puthash "old_content" old h) (puthash "new_content" new h) h))

(defun test-followup-z--result-texts (session)
  "The tool_result texts of SESSION's history, in order, without result ids."
  (cl-loop for m in (efrit-repl-session-api-messages session)
           when (efrit-repl-session-tool-result-message-p m)
           append (mapcar (lambda (b) (efrit-provenance-strip (alist-get 'content b)))
                          (append (alist-get 'content m) nil))))

(defun test-followup-z--dispatcher ()
  "A dispatcher stub: show_diff_preview runs its real handler, the rest say ok.
A sandbox denial becomes the text the real dispatcher would record."
  (lambda (item)
    (let ((name (gethash "name" item)) (input (gethash "input" item)))
      (condition-case err
          (pcase name
            ("show_diff_preview" (efrit-do--handle-show-diff-preview input))
            (_ "ok"))
        (efrit-sandbox-denied
         (concat (if (efrit-sandbox-request-deferred (cadr err)) efrit-deferred-prefix efrit-sandbox-denied-prefix)
                 (efrit-sandbox-denied-tool-result (cadr err))))))))

(defmacro test-followup-z--with-loop (responses tool-fn &rest body)
  "Run BODY with the API stubbed to RESPONSES and the dispatcher to TOOL-FN.
Throwaway data directory and project ROOT; writes under ROOT are
granted by default so the preview's own gate is what decides; the
review and the limits are off; `efrit-prompt--wait-for-turn' records
in `waited' instead of waiting."
  (declare (indent 2))
  `(let* ((test-responses ,responses) (efrit-review-enabled nil) (efrit-limits-ask nil)
          (efrit-lookback-enabled nil)
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-followup-z-" t)))
          (root (file-name-as-directory (make-temp-file "efrit-followup-z-root-" t)))
          (efrit-session-persist-dir (expand-file-name "sessions" efrit-data-directory))
          (efrit-sandbox-enabled t)
          (efrit-sandbox-default-project-grants '(read write))
          (efrit-sandbox-request-function (lambda (_req) nil))
          (efrit-unattended-mode nil)
          (efrit-prompt-turn-unattended nil)
          (efrit-prompt-session-policy-function nil)
          (efrit-prompt-policy-function nil)
          (efrit-tool-audit-to-file nil)
          (efrit-settings--declined nil)
          (efrit-deferred--pending (make-hash-table :test 'equal))
          (waited nil))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (_session _messages callback)
                  (let ((r (pop test-responses)))
                    (if r (funcall callback r nil) (funcall callback nil "queue empty")))))
               ((symbol-function 'efrit-do--execute-tool-string) ,tool-fn)
               ((symbol-function 'efrit-prompt--wait-for-turn)
                (lambda (me label)
                  (when (efrit-prompt-held-by-other-p me)
                    (push (cons me label) waited) (signal 'quit nil)))))
       (unwind-protect (progn ,@body)
         (clrhash efrit-repl-loop--active)
         (clrhash efrit-sandbox--turn-state)
         (when (get-buffer efrit-diff-preview-buffer-name)
           (kill-buffer efrit-diff-preview-buffer-name))
         (delete-directory efrit-data-directory t)
         (delete-directory root t)))))

(defun test-followup-z--session (root)
  "A REPL session working in ROOT."
  (let ((session (efrit-repl-session-create root)))
    (setf (efrit-repl-session-project-root session) root)
    session))

;;;; 1. B9.33b: the diff preview under another session's prompt

(ert-deftest test-followup-z-diff-preview-defers-under-another-prompt ()
  "B's show_diff_preview while A's prompt is open neither waits nor opens
the preview: the turn pauses on a question record with no capability
and `on-allow' `ask', and the result text names the tool, not a nil
capability.  After A's prompt closes, `Ask me now and go on' replays
the call, which shows the preview then; the user's approval is the
result."
  (let* ((reasons nil) (efrit-prompt--owner "followup-z-A") (entered 0))
    (test-followup-z--with-loop
        (list (test-followup-z--response
               (vector (let ((use (test-followup-z--use "t1" "show_diff_preview" "description" "upcase alpha")))
                         (puthash "changes" (vector (test-followup-z--change "notes.txt" "alpha\n" "ALPHA\n"))
                                  (gethash "input" use))
                         use)
                       (test-followup-z--use "t2" "read_file" "path" "b"))
               "tool_use")
              (test-followup-z--response (vector (test-followup-z--text "done")) "end_turn"))
        (test-followup-z--dispatcher)
      (with-temp-file (expand-file-name "notes.txt" root) (insert "alpha\n"))
      (let ((session (test-followup-z--session root)))
        (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b)))
                  ((symbol-function 'recursive-edit)
                   (lambda ()
                     (cl-incf entered)
                     (with-current-buffer efrit-diff-preview-buffer-name
                       (efrit-diff-preview-approve)))))
          (efrit-repl-continue session "upcase it" (lambda (_s r) (push r reasons)))
          (should (equal '("waiting-for-user") reasons))
          (should (eq 'waiting (efrit-repl-session-status session)))
          (should (null waited))
          (should (= 0 entered))
          (should-not (get-buffer efrit-diff-preview-buffer-name))
          (let* ((pending (efrit-repl-session-pending-question session))
                 (meta (nth 3 pending)))
            (should pending)
            (should (eq 'permission (plist-get meta :kind)))
            (should (equal "ask" (plist-get meta :on-allow)))
            (should (null (plist-get meta :cap)))
            (should (equal "show_diff_preview" (plist-get meta :tool)))
            (should (equal "upcase alpha" (plist-get meta :detail)))
            (should (equal efrit-deferred-ask-options (nth 1 pending)))
            (should (string-match-p (regexp-quote "show_diff_preview asked to put a question to you (upcase alpha)")
                                    (nth 0 pending))))
          (let ((texts (test-followup-z--result-texts session)))
            (should (= 2 (length texts)))
            (should (string-prefix-p efrit-deferred-prefix (nth 0 texts)))
            (should (string-match-p "show_diff_preview could not ask them now" (nth 0 texts)))
            (should-not (string-match-p "nil nil" (nth 0 texts)))
            (should (string-match-p "not run" (nth 1 texts))))
          ;; A's prompt closes; the replay shows the preview and the
          ;; user's approval is the call's result
          (setq efrit-prompt--owner nil)
          (let* ((meta (nth 3 (efrit-repl-session-pending-question session)))
                 (deferred (efrit-deferred-from-meta meta)))
            (should (null (efrit-deferred-cap deferred)))
            (setf (efrit-repl-session-pending-question session) nil)
            (should (eq 'allow (efrit-repl-loop-resume-after-deferred-answer
                                session deferred (car efrit-deferred-ask-options) (lambda (_s r) (push r reasons))))))
          (should (equal '("end_turn" "waiting-for-user") reasons))
          (should (= 1 entered))
          (should (null waited))
          (should-not (get-buffer efrit-diff-preview-buffer-name))
          (should (string-match-p "\"approved\":true" (car (test-followup-z--result-texts session)))))))))

(ert-deftest test-followup-z-diff-preview-tells-the-model-when-the-loop-cannot-pause ()
  "Under a loop that cannot pause, show_diff_preview neither waits nor
opens the preview: the result says it was not shown because another
session's prompt is open, nothing is deferred and the global preview
state is left alone."
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "efrit-followup-z-" t))))
         (efrit-project-root dir) (default-directory dir)
         (efrit-prompt--owner "A") (efrit-current-session-id nil)
         (efrit-deferred-supported nil) (efrit-sandbox-enabled t)
         (efrit-sandbox-default-project-grants '(read write))
         (efrit-sandbox-request-function (lambda (_req) nil))
         (efrit-unattended-mode nil) (efrit-prompt-policy-function nil)
         (efrit-prompt-session-policy-function nil) (efrit-prompt-turn-unattended nil)
         (efrit-deferred--pending (make-hash-table :test 'equal))
         (efrit-tool-audit-to-file nil)
         (efrit-diff-preview--changes 'untouched)
         (efrit-diff-preview--waiting 'untouched)
         (waited nil) (entered nil))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-prompt--wait-for-turn)
                   (lambda (me label) (push (cons me label) waited) (signal 'quit nil)))
                  ((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b)))
                  ((symbol-function 'recursive-edit) (lambda () (setq entered t) (signal 'quit nil))))
          (with-temp-file (expand-file-name "notes.txt" dir) (insert "alpha\n"))
          (let* ((changes (vector (list (cons 'file "notes.txt") (cons 'old_content "alpha\n") (cons 'new_content "ALPHA\n"))))
                 (result (efrit-with-session "B"
                           (efrit-tool-show-diff-preview `((changes . ,changes) (description . "upcase alpha"))))))
            (should (eq t (alist-get 'success result)))
            (let ((r (alist-get 'result result)))
              (should (eq :json-false (alist-get 'approved r)))
              (should (string-match-p "not shown" (alist-get 'reason r)))
              (should (string-match-p "another session's prompt is open" (alist-get 'reason r)))
              (should-not (string-match-p "unattended" (alist-get 'reason r)))))
          (should-not waited)
          (should-not entered)
          (should-not (get-buffer efrit-diff-preview-buffer-name))
          (should-not (efrit-deferred-take "B"))
          (should (eq 'untouched efrit-diff-preview--changes))
          (should (eq 'untouched efrit-diff-preview--waiting)))
      (delete-directory dir t))))

;;;; 2. B9.33c: the agent buffer routes the limits answer

(defun test-followup-z--agent-buffer (name)
  "A fresh agent buffer NAME with its regions and a REPL session."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (efrit-agent-mode)
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (efrit-agent-repl-session))
    buffer))

(defun test-followup-z--kill-agent-buffer (buffer)
  "Stop BUFFER's timers, empty its queue and kill it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when efrit-agent--spinner-timer (cancel-timer efrit-agent--spinner-timer))
      (when efrit-agent--elapsed-timer (cancel-timer efrit-agent--elapsed-timer))
      (efrit-agent--cancel-question-menu-timer)
      (when efrit-agent--repl-session
        (efrit-repl-session-set-queue efrit-agent--repl-session nil)
        (efrit-repl-session-set-status efrit-agent--repl-session 'idle)))
    (kill-buffer buffer)))

(ert-deftest test-followup-z-agent-send-answers-a-paused-limits-question ()
  "In a buffer whose session waits on a `limits' question, the user's text
goes to `efrit-repl-loop-resume-after-limits-answer' and no new turn
starts.  When nothing is pending any more (the resume function says
nil) the text is a new turn, as any input."
  (let* ((efrit-agent-auto-show nil)
         (buffer (test-followup-z--agent-buffer "*efrit-Z-limits*"))
         (resumed nil) (continued nil) (outcome 'resumed))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-repl-loop-resume-after-limits-answer)
                   (lambda (session answer) (push (cons (efrit-repl-session-id session) answer) resumed) outcome))
                  ((symbol-function 'efrit-repl-continue)
                   (lambda (_session input &rest _) (push input continued) t))
                  ((symbol-function 'efrit-agent--save-history) #'ignore))
          (with-current-buffer buffer
            (let ((session efrit-agent--repl-session))
              (cl-flet ((pause-on-limits ()
                          (setf (efrit-repl-session-pending-question session)
                                (list "Reached 1 API call. What now?"
                                      '("Continue for 50 more" "Continue for this session" "Continue for this project" "Stop here")
                                      (current-time)
                                      (list :kind 'limits :name 'max-iterations :current 1 :limit 1)))
                          (efrit-repl-session-set-status session 'waiting)))
                ;; the answer resumes the paused turn
                (pause-on-limits)
                (should (efrit-agent--repl-send "continue"))
                (should (equal (list (cons (efrit-repl-session-id session) "continue")) resumed))
                (should (null continued))
                (should (null (efrit-repl-session-pending-question session)))
                ;; the stop answer is routed the same way
                (setq outcome 'stopped)
                (pause-on-limits)
                (should (efrit-agent--repl-send "stop"))
                (should (equal "stop" (cdar resumed)))
                (should (null continued))
                ;; nothing pending behind the question: a new turn
                (setq outcome nil)
                (pause-on-limits)
                (should (efrit-agent--repl-send "something else"))
                (should (equal '("something else") continued))))))
      (test-followup-z--kill-agent-buffer buffer))))

(defun test-followup-z--user-lines ()
  "How many user-message blocks the current agent buffer holds, by id."
  (let ((ids nil) (pos (point-min)))
    (while (setq pos (text-property-not-all pos (point-max) 'efrit-id nil))
      (when (eq (get-text-property pos 'efrit-type) 'user-message)
        (cl-pushnew (get-text-property pos 'efrit-id) ids :test #'equal))
      (setq pos (or (next-single-property-change pos 'efrit-id) (point-max))))
    (length ids)))

(ert-deftest test-followup-z-agent-answer-to-a-paused-turn-draws-one-user-line ()
  "An answer to a reconnect, limits or permission question drawn by the
menu path (`efrit-agent--answer-question') appears once in the
transcript: the caller draws the line, `efrit-agent--repl-send' does
not draw it again."
  (let* ((efrit-agent-auto-show nil)
         (buffer (test-followup-z--agent-buffer "*efrit-Z-lines*")))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-repl-loop-resume-after-reconnect-answer) (lambda (&rest _) 'wait))
                  ((symbol-function 'efrit-repl-loop-resume-after-limits-answer) (lambda (&rest _) 'resumed))
                  ((symbol-function 'efrit-repl-loop-resume-after-deferred-answer) (lambda (&rest _) 'allow))
                  ((symbol-function 'efrit-agent--save-history) #'ignore))
          (with-current-buffer buffer
            (let ((session efrit-agent--repl-session))
              (dolist (meta (list (list :kind 'reconnect)
                                  (list :kind 'limits :name 'max-iterations :current 1 :limit 1)
                                  (list :kind 'permission :cap "write" :target "/p/x/" :tool "edit_file" :on-allow "grant")))
                (setf (efrit-repl-session-pending-question session)
                      (list "What now?" '("One" "Two" "Three") (current-time) meta))
                (efrit-repl-session-set-status session 'waiting)
                (setq efrit-agent--status 'waiting)
                (let ((before (test-followup-z--user-lines)))
                  (should (efrit-agent--answer-question "One"))
                  (should (= (1+ before) (test-followup-z--user-lines))))))))
      (test-followup-z--kill-agent-buffer buffer))))

;;;; 3. The model's result text for a deferred question

(ert-deftest test-followup-z-denied-result-describes-a-question-by-its-tool ()
  "A deferred request with no capability (a tool's own question) is
described by its tool, not as a nil capability on a nil target; a
deferred sandbox request still describes the request."
  (let ((question (efrit-sandbox-request-create :tool "confirm_action" :detail "Delete it?" :deferred 'prompt-busy))
        (request (efrit-sandbox-request-create :cap 'write :target "/p/x/" :tool "edit_file" :deferred 'prompt-busy)))
    (let ((text (efrit-sandbox-denied-tool-result question)))
      (should (string-match-p "confirm_action could not ask them now" text))
      (should-not (string-match-p "nil" text))
      (should (string-match-p "another session's prompt" text)))
    (let ((text (efrit-sandbox-denied-tool-result request)))
      (should (string-match-p "write under /p/x/ could not be asked for" text)))))

;;;; 4. The persisted record keeps what the allow does

(ert-deftest test-followup-z-persisted-deferred-question-keeps-on-allow ()
  "A paused session whose record says the allow only asks again comes
back from the session file with `on-allow' `ask' and no capability; a
sandbox record comes back as `grant'; a file without the key (written
before it existed) reads as `grant'."
  (let* ((efrit-session-persist-dir (make-temp-file "efrit-followup-z-persist" t))
         (session (efrit-repl-session-create))
         (question (efrit-deferred-create :tool "confirm_action" :detail "Delete it?" :tool-id "c1" :on-allow 'ask)))
    (unwind-protect
        (progn
          (efrit-deferred-record question (vector (test-followup-z--use "c1" "confirm_action" "action" "Delete it?")))
          (setf (efrit-repl-session-pending-question session)
                (list (efrit-deferred-question question) (efrit-deferred-options-for question)
                      (current-time) (efrit-deferred-meta question)))
          (efrit-repl-session-set-status session 'waiting)
          (should (efrit-session-persist-save session))
          (let* ((loaded (efrit-session-persist-load (efrit-repl-session-id session)))
                 (pending (efrit-repl-session-pending-question loaded))
                 (back (efrit-deferred-from-meta (nth 3 pending))))
            (should (eq 'waiting (efrit-repl-session-status loaded)))
            (should (equal "ask" (plist-get (nth 3 pending) :on-allow)))
            (should (eq 'ask (efrit-deferred-on-allow back)))
            (should (null (efrit-deferred-cap back)))
            (should (equal "confirm_action" (efrit-deferred-tool back)))
            (should (equal efrit-deferred-ask-options (nth 1 pending)))
            (should (equal efrit-deferred-ask-options (efrit-deferred-options-for back))))
          ;; a sandbox record round-trips as grant
          (let ((request (efrit-deferred-create :cap 'write :target "/p/x/" :tool "edit_file" :tool-id "e1")))
            (setf (efrit-repl-session-pending-question session)
                  (list (efrit-deferred-question request) efrit-deferred-options
                        (current-time) (efrit-deferred-meta request)))
            (should (efrit-session-persist-save session))
            (let* ((loaded (efrit-session-persist-load (efrit-repl-session-id session)))
                   (back (efrit-deferred-from-meta (nth 3 (efrit-repl-session-pending-question loaded)))))
              (should (eq 'grant (efrit-deferred-on-allow back)))
              (should (eq 'write (efrit-deferred-cap back)))))
          ;; a file from before the key existed: grant, as the sandbox meant
          (let ((pending (efrit-session-persist--deferred-pending
                          '(("question" . "edit_file asked to write under /p/x/") ("options" . ["a" "b" "c"])
                            ("cap" . "write") ("target" . "/p/x/") ("tool" . "edit_file") ("tool_id" . "e1")))))
            (should (null (plist-get (nth 3 pending) :on-allow)))
            (should (eq 'grant (efrit-deferred-on-allow (efrit-deferred-from-meta (nth 3 pending)))))))
      (delete-directory efrit-session-persist-dir t))))

;;;; 5. The readers' caches under another session's prompt

(defmacro test-followup-z--with-project (&rest body)
  "BODY with a temp project ROOT, a temp data directory, every store fresh
and session B at the keyboard while session A's prompt is open."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-followup-z-root-" t)))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-followup-z-data-" t)))
          (efrit-project-root root)
          (default-directory root)
          (efrit-settings--cache (make-hash-table :test 'equal))
          (efrit-settings--declined nil)
          (efrit-settings--untrusted-warned nil)
          (efrit-settings-confirm-inhibited nil)
          (efrit-sandbox-enabled t)
          (efrit-sandbox-default-project-grants '(read))
          (efrit-sandbox-request-function nil)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal))
          (efrit-prompt-policy-function nil)
          (efrit-prompt--owner "followup-z-A")
          (efrit-current-session-id "followup-z-B")
          (noninteractive nil)
          (asked 0)
          (efrit-settings-confirm-function (lambda (&rest _) (cl-incf asked) t)))
     (cl-letf (((symbol-function 'efrit-publish) #'ignore))
       (unwind-protect (progn ,@body)
         (ignore-errors (delete-directory root t))
         (ignore-errors (delete-directory efrit-data-directory t))))))

(defun test-followup-z--write (root name text)
  "Put TEXT into ROOT's `.efrit/NAME'."
  (let ((file (efrit-settings-project-file root name)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert text))
    file))

(ert-deftest test-followup-z-settings-read-under-another-prompt-is-not-cached ()
  "While A's prompt is open, B's read of an unconfirmed settings.json is
not honoured, asks nothing, remembers nothing and is not cached as
empty; the next read, with the prompt free, asks and honours the file."
  (test-followup-z--with-project
    (test-followup-z--write root efrit-settings-file-name "{\"version\":1,\"review\":{\"enabled\":false}}")
    (efrit-settings-trust-project root)
    (test-followup-z--write root efrit-settings-file-name
                            "{\"version\":1,\"review\":{\"enabled\":true},\"limits\":{\"max-iterations\":3}}")
    (efrit-settings-forget root)
    (should (efrit-settings-confirm-suppressed-p))
    (should-not (efrit-settings-get root "review"))
    (should (= 0 asked))
    (should (null efrit-settings--declined))
    (should-not (gethash root efrit-settings--cache))
    ;; the prompt is free: the same read asks, and the file is honoured
    (setq efrit-prompt--owner nil)
    (should-not (efrit-settings-confirm-suppressed-p))
    (should (= 3 (gethash "max-iterations" (efrit-settings-get root "limits"))))
    (should (= 1 asked))
    (should (gethash root efrit-settings--cache))))

(ert-deftest test-followup-z-grants-read-under-another-prompt-is-not-cached ()
  "While A's prompt is open, B's load of an unconfirmed sandbox.json
grants nothing and leaves the root unloaded; the next check, with the
prompt free, reads it again and asks."
  (test-followup-z--with-project
    (let ((grant (lambda (cap) (format "{\"version\":1,\"grants\":[{\"cap\":%S,\"target\":%S,\"scope\":\"project\"}]}" cap root))))
      (test-followup-z--write root efrit-settings-grants-file-name (funcall grant "read"))
      (efrit-settings-trust-project root)
      (test-followup-z--write root efrit-settings-grants-file-name (funcall grant "write"))
      (should (eq 'unconfirmed (efrit-settings-file-status root efrit-settings-grants-file-name)))
      (should (null (efrit-sandbox-store-ensure-loaded root)))
      (should (= 0 asked))
      (should (null efrit-settings--declined))
      (should-not (gethash root efrit-sandbox-store--loaded))
      (should (null (gethash root efrit-sandbox--project-grants)))
      ;; the prompt is free: the next check asks and loads the grant
      (setq efrit-prompt--owner nil)
      (let ((grants (efrit-sandbox-store-ensure-loaded root)))
        (should (= 1 asked))
        (should (= 1 (length grants)))
        (should (eq 'write (plist-get (car grants) :cap))))
      (should (gethash root efrit-sandbox-store--loaded)))))

;;;; 6. The elapsed timer only updates the mode line

(ert-deftest test-followup-z-update-elapsed-only-updates-the-mode-line ()
  "`efrit-agent--update-elapsed' in a working buffer forces a mode-line
update and edits nothing: a stray run of the parked `efrit-agent-elapsed'
property is left as it is."
  (with-temp-buffer
    (insert "status line")
    (insert (propertize " (0.1s)" 'efrit-agent-elapsed t))
    (insert " |\n")
    (let ((text (buffer-string)) (updates 0)
          (buffer (current-buffer)))
      (setq-local efrit-agent--status 'working)
      (cl-letf (((symbol-function 'force-mode-line-update)
                 (lambda (&rest _) (cl-incf updates))))
        (efrit-agent--update-elapsed buffer)
        (should (= 1 updates))
        (should (equal text (buffer-string)))
        ;; idle: nothing to update
        (setq-local efrit-agent--status 'idle)
        (efrit-agent--update-elapsed buffer)
        (should (= 1 updates))))))

(provide 'test-followup-Z)
;;; test-followup-Z.el ends here
