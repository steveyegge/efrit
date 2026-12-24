;;; test-prompt-remote.el --- prompts answered from another Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; `efrit-with-prompt-turn' gives every modal prompt an id and lets the
;; prompt register an answerer; `efrit-prompt-answer-remote' hands it
;; an answer on behalf of a paired device (efrit-sync 0.27).  These
;; tests run the real prompt code with `recursive-edit' stubbed: the
;; stub plays the peer, answering through the public entry point the
;; host's `prompt.answer' command uses.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-events)
(require 'efrit-sandbox)
(require 'efrit-sandbox-ui)
(require 'efrit-limits)
(require 'efrit-choice)
(require 'efrit-tool-show-diff-preview)

(defvar efrit-project-root)

(defmacro test-pr--isolated (&rest body)
  "Run BODY with a private event bus, no open prompt, and answers applied at once."
  (declare (indent 0))
  `(let ((efrit-events--subscribers nil)
         (efrit-events--idle-timers (make-hash-table :test 'equal))
         (efrit-idle-delay nil)
         (efrit-prompt--owner nil)
         (efrit-prompt--open nil)
         (efrit-prompt--last-by nil)
         (efrit-prompt-policy-function nil)
         (efrit-prompt-session-policy-function nil))
     (cl-letf (((symbol-function 'efrit-prompt--apply-later)
                (lambda (fn value _id) (funcall fn value))))
       ,@body)))

(defun test-pr--collect (types)
  "Subscribe to TYPES; return a closure that yields the events seen so far."
  (let ((seen nil))
    (dolist (type types)
      (efrit-subscribe type (lambda (ev) (push ev seen))))
    (lambda () (reverse seen))))

;;;; The mailbox itself

(ert-deftest test-prompt-remote-open-prompt-has-an-id-and-publishes-itself ()
  "Inside the prompt turn the prompt is open with an id; registering an
answerer publishes `prompt' with the options as (NAME LABEL)."
  (test-pr--isolated
    (let ((events (test-pr--collect '(prompt prompt-open prompt-closed)))
          (id-inside nil))
      (should-not (efrit-prompt-open-p))
      (efrit-with-prompt-turn "a test prompt" nil
        (setq id-inside (efrit-prompt-current-id))
        (should (efrit-prompt-open-p id-inside))
        (efrit-prompt-register-answerer #'ignore '((yes . "yes") (no . "no")) 'test "detail")
        (let ((cur (efrit-prompt-current)))
          (should (equal (plist-get cur :id) id-inside))
          (should (eq (plist-get cur :kind) 'test))
          (should (equal (plist-get cur :options) '(("yes" "yes") ("no" "no")))))
        'done)
      (should (stringp id-inside))
      (should-not (efrit-prompt-open-p))
      (should (equal (mapcar (lambda (ev) (alist-get :type ev)) (funcall events))
                     '(prompt-open prompt prompt-closed)))
      (let ((prompt (cl-find 'prompt (funcall events) :key (lambda (ev) (alist-get :type ev)))))
        (should (equal (alist-get :prompt-id prompt) id-inside))
        (should (equal (alist-get :label prompt) "a test prompt"))
        (should (equal (alist-get :options prompt) '(("yes" "yes") ("no" "no"))))))))

(ert-deftest test-prompt-remote-first-answer-wins-and-the-rest-are-stale ()
  "A remote answer runs the answerer once and publishes `prompt-answered'
with :by; a second answer, a wrong id, and a name not offered are
refused without touching the prompt."
  (test-pr--isolated
    (let ((events (test-pr--collect '(prompt-answered note)))
          (applied nil))
      (efrit-with-prompt-turn "the pick" nil
        (let ((id (efrit-prompt-current-id)))
          ;; before an answerer is registered the prompt can be seen, not answered
          (should (eq (efrit-prompt-answer-remote id "yes" "laptop") 'unanswerable))
          (efrit-prompt-register-answerer (lambda (v) (push v applied)) '((yes . "yes") (no . "no")) 'test nil)
          (should (eq (efrit-prompt-answer-remote "p-nope" "yes" "laptop") 'stale))
          (should (eq (efrit-prompt-answer-remote id "maybe" "laptop") 'unknown-option))
          (should (eq (efrit-prompt-answer-remote id '() "laptop") 'unknown-option))
          (should (eq (efrit-prompt-answer-remote id "yes" "laptop") 'ok))
          (should (eq (efrit-prompt-answer-remote id "no" "desktop") 'stale))
          (should (equal applied '(yes)))))
      (should (equal (efrit-prompt-answered-by) "laptop"))
      (let ((answered (cl-remove-if-not (lambda (ev) (eq (alist-get :type ev) 'prompt-answered)) (funcall events)))
            (notes (cl-remove-if-not (lambda (ev) (eq (alist-get :type ev) 'note)) (funcall events))))
        (should (= 1 (length answered)))
        (should (equal (alist-get :by (car answered)) "laptop"))
        (should (equal (alist-get :answer (car answered)) "yes"))
        (should (equal (alist-get :label (car answered)) "the pick"))
        (should (= 1 (length notes)))
        (should (string-match-p "laptop answered the pick: yes" (alist-get :text (car notes))))))))

(ert-deftest test-prompt-remote-answered-by-is-cleared-by-the-next-prompt ()
  (test-pr--isolated
    (efrit-with-prompt-turn "one" nil
      (efrit-prompt-register-answerer #'ignore '((a . "a")))
      (efrit-prompt-answer-remote (efrit-prompt-current-id) "a" "laptop"))
    (should (equal (efrit-prompt-answered-by) "laptop"))
    (efrit-with-prompt-turn "two" nil 'local)
    (should-not (efrit-prompt-answered-by))))

(ert-deftest test-prompt-remote-multiple-choice-maps-every-name ()
  (test-pr--isolated
    (let ((applied nil))
      (efrit-with-prompt-turn "multi" nil
        (efrit-prompt-register-answerer (lambda (v) (setq applied v)) '((a . "a") (b . "b") (c . "c")))
        (should (eq (efrit-prompt-answer-remote (efrit-prompt-current-id) '("a" "c") "laptop") 'ok)))
      (should (equal applied '(a c))))))

(ert-deftest test-prompt-remote-unattended-policy-leaves-no-prompt-open ()
  "A policy answer never opens the prompt: nothing to answer remotely."
  (test-pr--isolated
    (let ((efrit-prompt-policy-function (lambda (_label _default) (cons 'policy "test")))
          (opened nil))
      (should (eq 'policy (efrit-with-prompt-turn "x" nil (setq opened t) 'body)))
      (should-not opened)
      (should-not (efrit-prompt-open-p)))))

;;;; The sandbox menu

(defmacro test-pr--in-project (&rest body)
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-pr-" t)))
          (efrit-project-root root)
          (efrit-sandbox-enabled t)
          (efrit-sandbox-request-function nil)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal)))
     (unwind-protect (progn ,@body)
       (delete-directory root t))))

(defun test-pr--peer-answers (name by)
  "A `recursive-edit' stand-in: the peer BY answers the open prompt with NAME.
Returns what `efrit-prompt-answer-remote' returned, for the test to check."
  (lambda ()
    (let ((got (efrit-prompt-answer-remote (efrit-prompt-current-id) name by)))
      (unless (eq got 'ok) (error "remote answer refused: %s" got)))))

(ert-deftest test-prompt-remote-sandbox-menu-answered-by-a-peer ()
  "The sandbox menu offers once/session/project/no/deny-all/abort to a
peer; an answer lands in `efrit-sandbox-ui--answer' and the note says
who decided."
  (skip-unless (require 'transient nil t))
  (test-pr--isolated
    (test-pr--in-project
      (let ((req (efrit-sandbox-request-create :cap 'write :target root :tool "edit_file"))
            (notes nil)
            (offered nil))
        (efrit-subscribe 'prompt (lambda (ev) (setq offered (mapcar #'car (alist-get :options ev)))))
        (cl-letf (((symbol-function 'efrit-sandbox-ui--note)
                   (lambda (text &rest _) (push (substring-no-properties text) notes)))
                  ((symbol-function 'efrit-sandbox-ui-use-menu-p) (lambda () t))
                  ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                  ((symbol-function 'recursive-edit) (test-pr--peer-answers "session" "laptop")))
          (should (eq (efrit-sandbox-ui-prompt req) 'session)))
        (should (equal offered '("once" "session" "project" "no" "explain" "deny-all" "abort")))
        (should (cl-some (lambda (n) (string-match-p "granted for this session.*— by laptop" n)) notes))
        ;; the menu's hook is gone and nothing is pending
        (should-not efrit-sandbox-ui--request)
        (should-not (memq #'efrit-sandbox-ui--exit-recursive-edit transient-post-exit-hook))))))

(ert-deftest test-prompt-remote-sandbox-menu-explain-first ()
  "The answer `explain' leaves the request undecided: the prompt returns
nil, the request carries the explain-first mark, no standing answer is
set for the turn, and the note says that the model explains first."
  (skip-unless (require 'transient nil t))
  (test-pr--isolated
    (test-pr--in-project
      (let ((req (efrit-sandbox-request-create :cap 'write :target root :tool "edit_file"))
            (notes nil))
        (cl-letf (((symbol-function 'efrit-sandbox-ui--note)
                   (lambda (text &rest _) (push (substring-no-properties text) notes)))
                  ((symbol-function 'efrit-sandbox-ui-use-menu-p) (lambda () t))
                  ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                  ((symbol-function 'recursive-edit) (test-pr--peer-answers "explain" "laptop")))
          (should-not (efrit-sandbox-ui-prompt req)))
        (message "notes: %S" notes)
        (should (efrit-sandbox-request-explain-first-p req))
        (should-not (efrit-sandbox-turn-answer))
        (should (cl-some (lambda (n) (string-match-p "explains first" n)) notes))))))

(ert-deftest test-prompt-remote-sandbox-check-records-the-device-in-the-grant-history ()
  "Through `efrit-sandbox-check': a peer's session grant is recorded in
the grant history with the device label; the reviewer's words name it."
  (skip-unless (require 'transient nil t))
  (require 'efrit-grant-history)
  (require 'efrit-review-confidence)
  (test-pr--isolated
    (test-pr--in-project
      (let ((efrit-data-directory (expand-file-name "data" root))
            (efrit-grant-history--table nil)
            (efrit-grant-history-enabled t)
            (efrit-sandbox-request-function #'efrit-sandbox-ui-prompt)
            (efrit-sandbox-expected-write-roots nil)
            (file (expand-file-name "x.el" root)))
        (cl-letf (((symbol-function 'efrit-sandbox-ui--note) #'ignore)
                  ((symbol-function 'efrit-sandbox-ui-use-menu-p) (lambda () t))
                  ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                  ((symbol-function 'recursive-edit) (test-pr--peer-answers "session" "laptop"))
                  ;; the write is outside every expected root: it asks
                  ((symbol-function 'efrit-sandbox-expected-p) (lambda (&rest _) nil))
                  ((symbol-function 'efrit-sandbox-allowed-p) (lambda (&rest _) nil)))
          (ignore-errors (efrit-sandbox-check 'write file "edit_file")))
        (let ((st (efrit-grant-history-strength 'write file)))
          (should st)
          (should (= 1 (plist-get st :remote)))
          (should (equal '("laptop") (plist-get st :remote-by)))
          (should (string-match-p "1 from laptop" (efrit-review-confidence--history-words st))))))))

(ert-deftest test-prompt-remote-sandbox-menu-deny-all-and-abort-set-the-turn-answer ()
  (skip-unless (require 'transient nil t))
  (test-pr--isolated
    (test-pr--in-project
      (let ((req (efrit-sandbox-request-create :cap 'shell :target t :tool "shell_exec")))
        (cl-letf (((symbol-function 'efrit-sandbox-ui--note) #'ignore)
                  ((symbol-function 'efrit-sandbox-ui-use-menu-p) (lambda () t))
                  ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                  ((symbol-function 'recursive-edit) (test-pr--peer-answers "deny-all" "laptop")))
          (should-not (efrit-sandbox-ui-prompt req))
          (should (eq (efrit-sandbox-turn-answer) 'deny-all)))
        (efrit-sandbox--turn-set :answer nil)
        (cl-letf (((symbol-function 'efrit-sandbox-ui--note) #'ignore)
                  ((symbol-function 'efrit-sandbox-ui-use-menu-p) (lambda () t))
                  ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                  ((symbol-function 'recursive-edit) (test-pr--peer-answers "abort" "laptop")))
          (should-not (efrit-sandbox-ui-prompt req))
          (should (eq (efrit-sandbox-turn-answer) 'abort)))))))

(ert-deftest test-prompt-remote-sandbox-once-only-request-offers-no-standing-grant ()
  "An always-ask shell line can only be granted once, remotely too."
  (test-pr--isolated
    (test-pr--in-project
      (let* ((req (efrit-sandbox-request-create :cap 'shell :target '(line . "rm -rf build") :tool "shell_exec"))
             (efrit-sandbox-ui--request req))
        (cl-letf (((symbol-function 'efrit-sandbox-request-once-only-p) (lambda (_) t))
                  ((symbol-function 'efrit-sandbox-request-exact-line-p) (lambda (_) t)))
          (let ((options (efrit-sandbox-ui--remote-options req)))
            (should (equal (mapcar #'car options) '(once no explain deny-all abort)))
            (should (string-match-p "rm -rf build" (cdr (assq 'once options))))))))))

;;;; The limits menu

(ert-deftest test-prompt-remote-limits-menu-answered-by-a-peer ()
  (skip-unless (require 'transient nil t))
  (test-pr--isolated
    (let* ((root (file-name-as-directory (make-temp-file "efrit-prl-" t)))
           (efrit-project-root root)
           (efrit-data-directory (expand-file-name "data" root))
           (efrit-limits--session (make-hash-table :test 'equal))
           (efrit-settings--cache (make-hash-table :test 'equal))
           (efrit-limits--once (make-hash-table :test 'equal))
           (efrit-limits-ask t)
           (noninteractive nil)
           (offered nil))
      (unwind-protect
          (progn
            (efrit-subscribe 'prompt (lambda (ev) (setq offered (mapcar #'car (alist-get :options ev)))))
            (cl-letf (((symbol-function 'efrit-limits--define-menu) (lambda () t))
                      ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                      ((symbol-function 'recursive-edit) (test-pr--peer-answers "once" "laptop")))
              (let ((new (efrit-limits-ask-to-raise 'iterations 50 root 50)))
                (should (numberp new))
                (should (> new 50))))
            (should (equal offered '("once" "session" "project" "no")))
            (should (equal (efrit-prompt-answered-by) "laptop")))
        (delete-directory root t)))))

;;;; The question menu (efrit-choice)

(ert-deftest test-prompt-remote-choice-read-answered-by-a-peer ()
  "A peer picks an item by its value's name; a multi chooser takes several."
  (skip-unless (require 'transient nil t))
  (test-pr--isolated
    (cl-letf (((symbol-function 'efrit-choice--menu-available-p) (lambda () t))
              ((symbol-function 'efrit-choice--define-menu) (lambda () t))
              ((symbol-function 'run-at-time) (lambda (&rest _) nil))
              ((symbol-function 'recursive-edit) (test-pr--peer-answers "Deploy" "laptop")))
      (should (equal (efrit-choice-read "What now?" '(("Deploy" "Deploy") ("Wait" "Wait")) :label "a question")
                     "Deploy")))
    (cl-letf (((symbol-function 'efrit-choice--menu-available-p) (lambda () t))
              ((symbol-function 'efrit-choice--define-menu) (lambda () t))
              ((symbol-function 'run-at-time) (lambda (&rest _) nil))
              ((symbol-function 'recursive-edit)
               (lambda () (should (eq (efrit-prompt-answer-remote (efrit-prompt-current-id) '("b" "c") "laptop") 'ok)))))
      (should (equal (efrit-choice-read "Pick" '(("a" "A" a) ("b" "B" b) ("c" "C" c)) :multi t :label "a multi")
                     '(b c))))))

;;;; The diff preview

(ert-deftest test-prompt-remote-diff-preview-approved-by-a-peer ()
  "The preview registers approve/reject with the description and the
files; a peer's approve ends the wait with an approved result."
  (test-pr--isolated
    (let* ((dir (make-temp-file "efrit-prd-" t))
           (file (expand-file-name "sample.txt" dir))
           (efrit-project-root dir)
           ;; the write check must not open a prompt of its own here
           (efrit-sandbox-request-function (lambda (_req) 'session))
           (efrit-sandbox--session-grants (make-hash-table :test 'equal))
           (efrit-sandbox--turn-state (make-hash-table :test 'equal))
           (seen nil))
      (unwind-protect
          (progn
            (with-temp-file file (insert "alpha\n"))
            (efrit-subscribe 'prompt (lambda (ev) (setq seen ev)))
            (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b)))
                      ((symbol-function 'recursive-edit) (test-pr--peer-answers "approve" "laptop")))
              (let ((result (efrit-tool-show-diff-preview
                             `((changes . ,(vector (list (cons 'file file) (cons 'old_content "alpha\n")
                                                         (cons 'new_content "ALPHA\n"))))
                               (description . "upcase alpha")))))
                (should (string-match-p "\"approved\":true" (json-encode result)))
                (should-not efrit-diff-preview--waiting)))
            (should (eq (alist-get :kind seen) 'preview))
            (should (string-match-p "upcase alpha" (alist-get :detail seen)))
            (should (string-match-p "sample\\.txt" (alist-get :detail seen)))
            (should (equal (mapcar #'car (alist-get :options seen)) '("approve" "reject")))
            (should (equal (efrit-prompt-answered-by) "laptop")))
        (when (get-buffer efrit-diff-preview-buffer-name)
          (kill-buffer efrit-diff-preview-buffer-name))
        (delete-directory dir t)))))

(provide 'test-prompt-remote)

;;; test-prompt-remote.el ends here
