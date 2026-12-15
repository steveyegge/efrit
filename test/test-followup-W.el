;;; test-followup-W.el --- B9.21 session diff cache, B9.22 session enable -*- lexical-binding: t; -*-

;;; Commentary:
;; B9.21 (D15): the session diff of a file is computed once and reused
;; while the file, its visiting buffer and (under VC) HEAD stand still;
;; a file outside VC over the snapshot cap keeps no copy of its text.
;; B9.22 (D21): the session libraries install their hooks, timer and
;; context reads from `efrit-session-ensure' and
;; `efrit-context-refresh-ensure', called by efrit-do and the agent
;; buffer, with matching disables; a bare `require' installs nothing
;; (the fresh-Emacs check is in test-load-isolation.el).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-session-diff)
(require 'efrit-session)
(require 'efrit-context-sources)

(declare-function efrit-agent-mode "efrit-agent")
(declare-function efrit-do--ensure-context-ring "efrit-do")

;;;; Fixtures

(defun test-followup-w--input (&rest kv)
  (let ((h (make-hash-table :test 'equal)))
    (while kv (puthash (pop kv) (pop kv) h))
    h))

(defun test-followup-w--git (&rest args)
  (apply #'call-process "git" nil nil nil args))

(defmacro test-followup-w--with-repo (&rest body)
  "BODY with ROOT a git repository holding committed tracked.el, PLAIN a
directory outside any repository, and a fresh session \"w-test\"."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-w-repo-" t)))
          (plain (file-name-as-directory (make-temp-file "efrit-w-plain-" t)))
          (efrit-session-diff--files (make-hash-table :test 'equal))
          (efrit-session-diff--cache (make-hash-table :test 'equal))
          (efrit-session-diff-enabled t)
          (efrit-current-session-id "w-test"))
     (skip-unless (executable-find "git"))
     (unwind-protect
         (let ((default-directory root))
           (test-followup-w--git "init" "-q")
           (test-followup-w--git "config" "user.email" "t@example.invalid")
           (test-followup-w--git "config" "user.name" "t")
           (with-temp-file "tracked.el" (insert "(defun w-a () 1)\n(defun w-b () 2)\n"))
           (test-followup-w--git "add" ".")
           (test-followup-w--git "commit" "-q" "-m" "first")
           ,@body)
       (dolist (f (list (expand-file-name "tracked.el" root)))
         (when-let* ((b (find-buffer-visiting f)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory root t)
       (delete-directory plain t))))

(defmacro test-followup-w--counting-diffs (var &rest body)
  "BODY with VAR bound to a cell counting the calls to `efrit-session-diff--one'."
  (declare (indent 1))
  (let ((real-one (make-symbol "real-one")))
    `(let ((,var (list 0))
           (,real-one (symbol-function 'efrit-session-diff--one)))
       (cl-letf (((symbol-function 'efrit-session-diff--one)
                  (lambda (file origin) (cl-incf (car ,var)) (funcall ,real-one file origin))))
         ,@body))))

;;;; B9.21: the cache

(ert-deftest test-followup-w-session-diff-is-reused-until-file-buffer-or-head-moves ()
  "The diff of a VC file is computed on the first request and reused on
the next; a write to the file, an unsaved edit in its buffer, and a
commit (HEAD moves while the file stands still) each cost one more
diff, and the text follows."
  (test-followup-w--with-repo
    (let ((tracked (expand-file-name "tracked.el" root)))
      (efrit-session-diff-before-tool "edit_file" (test-followup-w--input "path" tracked))
      (with-temp-file tracked (insert "(defun w-a () 11)\n(defun w-b () 2)\n"))
      (test-followup-w--counting-diffs diffs
        (let ((first (efrit-session-diff-text)))
          (should (string-match-p "^\\+(defun w-a () 11)" first))
          (should (= 1 (car diffs)))
          ;; nothing moved: the second request reads the cache
          (should (equal first (efrit-session-diff-text)))
          (should (= 1 (car diffs)))
          ;; the file changes on disk
          (sleep-for 0.01)
          (with-temp-file tracked (insert "(defun w-a () 111)\n(defun w-b () 2)\n"))
          (should (string-match-p "^\\+(defun w-a () 111)" (efrit-session-diff-text)))
          (should (= 2 (car diffs)))
          ;; an unsaved edit in the visiting buffer
          (with-current-buffer (find-file-noselect tracked)
            (goto-char (point-max)) (insert "(defun w-c () 3)\n")
            (should (string-match-p "^\\+(defun w-c () 3)" (efrit-session-diff-text)))
            (should (= 3 (car diffs)))
            (should (equal (efrit-session-diff-text) (efrit-session-diff-text)))
            (should (= 3 (car diffs)))
            (set-buffer-modified-p nil)
            (kill-buffer))
          ;; HEAD moves: the file is unchanged, the diff against HEAD is not
          (let ((default-directory root))
            (test-followup-w--git "commit" "-q" "-a" "-m" "second"))
          (should-not (efrit-session-diff-text))
          (should (= 4 (car diffs)))
          (should-not (efrit-session-diff-text))
          (should (= 4 (car diffs))))))))

(ert-deftest test-followup-w-session-diff-one-head-lookup-per-request-not-per-file ()
  "Thirty tracked files of one repository cost thirty diffs once and
one `working-revision' call per request afterwards."
  (test-followup-w--with-repo
    (let ((files (cl-loop for i below 30
                          collect (expand-file-name (format "f%02d.el" i) root)))
          (revisions (list 0))
          (real (symbol-function 'efrit-vcs-working-revision)))
      (let ((default-directory root))
        (dolist (f files) (with-temp-file f (insert "(defun w () 1)\n")))
        (test-followup-w--git "add" ".")
        (test-followup-w--git "commit" "-q" "-m" "thirty"))
      (dolist (f files)
        (efrit-session-diff-before-tool "edit_file" (test-followup-w--input "path" f))
        (with-temp-file f (insert "(defun w () 2)\n")))
      (cl-letf (((symbol-function 'efrit-vcs-working-revision)
                 (lambda (&optional dir) (cl-incf (car revisions)) (funcall real dir))))
        (test-followup-w--counting-diffs diffs
          (let ((text (efrit-session-diff-text nil 1000000)))
            (should (= 30 (cl-count-if (lambda (f) (string-search (file-name-nondirectory f) text)) files)))
            (should (= 30 (car diffs)))
            (should (= 1 (car revisions)))
            (should (equal text (efrit-session-diff-text nil 1000000)))
            (should (= 30 (car diffs)))
            (should (= 2 (car revisions)))))))))

(ert-deftest test-followup-w-session-diff-cache-is-per-session-and-forgotten-with-it ()
  "Two sessions tracking one file keep separate rows; forgetting a
session drops its rows and its files."
  (test-followup-w--with-repo
    (let ((tracked (expand-file-name "tracked.el" root)))
      (efrit-session-diff-before-tool "edit_file" (test-followup-w--input "path" tracked) "w-test")
      (efrit-session-diff-before-tool "edit_file" (test-followup-w--input "path" tracked) "w-other")
      (with-temp-file tracked (insert "(defun w-a () 11)\n(defun w-b () 2)\n"))
      (test-followup-w--counting-diffs diffs
        (should (efrit-session-diff-text "w-test"))
        (should (efrit-session-diff-text "w-other"))
        (should (= 2 (car diffs)))
        (should (= 2 (hash-table-count efrit-session-diff--cache)))
        (efrit-session-diff-forget "w-test")
        (should-not (gethash "w-test" efrit-session-diff--cache))
        (should-not (efrit-session-diff-files "w-test"))
        (should (gethash "w-other" efrit-session-diff--cache))
        (should (efrit-session-diff-text "w-other"))
        (should (= 2 (car diffs)))))))

(ert-deftest test-followup-w-session-diff-entry-from-before-the-reload-still-diffs ()
  "An entry tracked by the previous code holds the bare symbol `vc' as its
origin; the first request upgrades it to (vc . ROOT) in place and diffs
it against HEAD as before."
  (test-followup-w--with-repo
    (let* ((tracked (file-truename (expand-file-name "tracked.el" root)))
           (entry (cons tracked 'vc)))
      (puthash "w-test" (list entry) efrit-session-diff--files)
      (with-temp-file tracked (insert "(defun w-a () 11)\n(defun w-b () 2)\n"))
      (let ((text (efrit-session-diff-text)))
        (should (string-match-p "^\\+(defun w-a () 11)" text))
        (should (equal (cons 'vc (file-name-as-directory (file-truename root))) (cdr entry)))
        (should (equal text (efrit-session-diff-text)))))))

(ert-deftest test-followup-w-session-diff-large-file-outside-vc-keeps-no-snapshot ()
  "A file outside VC over `efrit-session-diff-max-snapshot-bytes' is
tracked without a copy of its text and named as too large to diff; a
small one still diffs against its pre-session text."
  (test-followup-w--with-repo
    (let ((big (expand-file-name "big.txt" plain))
          (small (expand-file-name "small.txt" plain))
          (efrit-session-diff-max-snapshot-bytes 100))
      (with-temp-file big (insert (make-string 200 ?x) "\n"))
      (with-temp-file small (insert "small 1\n"))
      (efrit-session-diff-before-tool "edit_file" (test-followup-w--input "path" big))
      (efrit-session-diff-before-tool "edit_file" (test-followup-w--input "path" small))
      (should (eq 'too-large (cdr (assoc (file-truename big) (gethash "w-test" efrit-session-diff--files)))))
      (should (stringp (cdr (assoc (file-truename small) (gethash "w-test" efrit-session-diff--files)))))
      (with-temp-file big (insert (make-string 200 ?y) "\n"))
      (with-temp-file small (insert "small 2\n"))
      (let ((text (efrit-session-diff-text)))
        (should (string-match-p "^-small 1\n\\+small 2" text))
        (should (string-match-p "\\[1 file this session wrote too large to diff (over 100 bytes): .*big.txt\\]" text))
        (should-not (string-match-p "yyyy" text))))))

;;;; B9.22: enabling the session subsystem

(defconst test-followup-w--global-hooks
  '(kill-emacs-hook after-change-major-mode-hook post-command-hook)
  "The global hooks the enables touch; a test restores their default values.")

(defmacro test-followup-w--with-clean-globals (&rest body)
  "BODY with the enables undone and a temp data directory; the global
hook defaults, the timer and the directory are restored afterwards.
The default values, not `let' bindings: `post-command-hook' is often
buffer-local in the test's own buffer, and a `let' would bind that."
  (declare (indent 0))
  `(let ((saved (mapcar (lambda (h) (cons h (default-value h))) test-followup-w--global-hooks))
         (efrit-session--context-restored nil)
         (efrit-data-directory (make-temp-file "efrit-w-data-" t)))
     (unwind-protect
         (progn
           (efrit-session-disable)
           (efrit-context-refresh-disable)
           ,@body)
       (efrit-session-disable)
       (efrit-context-refresh-disable)
       (dolist (entry saved) (set-default (car entry) (cdr entry)))
       (delete-directory efrit-data-directory t))))

(defun test-followup-w--on-hook (fn hook)
  "How many times FN sits on the default value of HOOK."
  (cl-count fn (default-value hook)))

(defun test-followup-w--save-timers ()
  (seq-filter (lambda (tm) (eq (timer--function tm) 'efrit-session-save)) timer-list))

(ert-deftest test-followup-w-session-ensure-installs-once-and-disable-removes ()
  "`efrit-session-ensure' puts each metrics hook on its global hook once,
starts one auto-save timer and reads the context once over two calls;
`efrit-session-disable' takes the hooks and the timer away."
  (test-followup-w--with-clean-globals
    (let ((inits 0))
      (cl-letf (((symbol-function 'efrit-context-init) (lambda () (cl-incf inits))))
        (should-not (test-followup-w--save-timers))
        (efrit-session-ensure)
        (efrit-session-ensure)
        (should (= 1 (test-followup-w--on-hook 'efrit-session-end 'kill-emacs-hook)))
        (should (= 1 (test-followup-w--on-hook 'efrit-session-track-mode-change 'after-change-major-mode-hook)))
        (should (= 1 (length (test-followup-w--save-timers))))
        (should (= 1 inits))
        (efrit-session-disable)
        (should (= 0 (test-followup-w--on-hook 'efrit-session-end 'kill-emacs-hook)))
        (should (= 0 (test-followup-w--on-hook 'efrit-session-track-mode-change 'after-change-major-mode-hook)))
        (should-not (test-followup-w--save-timers))
        (should-not efrit-session-save-timer)
        ;; enabling again restores the hooks and the timer, not the context read
        (efrit-session-ensure)
        (should (= 1 (length (test-followup-w--save-timers))))
        (should (= 1 inits))))))

(ert-deftest test-followup-w-context-refresh-ensure-installs-once-and-disable-removes ()
  "`efrit-context-refresh-ensure' puts the header refresh on the global
`post-command-hook' once, also when called from a buffer whose own hook
is local; the disable removes it and cancels a pending idle refresh."
  (test-followup-w--with-clean-globals
    (let ((efrit-context--refresh-timer nil))
      (with-temp-buffer
        ;; a hand-made local hook without the `t' marker: the shape
        ;; under which a plain `add-hook' lands in the local value
        (setq-local post-command-hook (list #'ignore))
        (efrit-context-refresh-ensure)
        (efrit-context-refresh-ensure)
        (should (equal (list #'ignore) post-command-hook))
        (should (= 1 (test-followup-w--on-hook 'efrit-context--schedule-refresh 'post-command-hook)))
        (setq efrit-context--refresh-timer
              (run-with-idle-timer 1000 nil #'efrit-context--refresh-headers))
        (should (memq efrit-context--refresh-timer timer-idle-list))
        (let ((pending efrit-context--refresh-timer))
          (efrit-context-refresh-disable)
          (should (= 0 (test-followup-w--on-hook 'efrit-context--schedule-refresh 'post-command-hook)))
          (should-not (memq pending timer-idle-list))
          (should-not efrit-context--refresh-timer))))))

(ert-deftest test-followup-w-efrit-do-context-setup-reads-the-context-once ()
  "efrit-do's context setup goes through `efrit-session-ensure': two
calls read the persisted context once (each used to read it again and
insert every ring item a second time) and install the metrics hooks."
  (require 'efrit-do)
  (test-followup-w--with-clean-globals
    (let ((inits 0))
      (cl-letf (((symbol-function 'efrit-context-init) (lambda () (cl-incf inits))))
        (efrit-do--ensure-context-ring)
        (efrit-do--ensure-context-ring)
        (should (= 1 inits))
        (should (= 1 (test-followup-w--on-hook 'efrit-session-end 'kill-emacs-hook)))
        (should (= 1 (length (test-followup-w--save-timers))))))))

(ert-deftest test-followup-w-agent-mode-enables-the-session-subsystem ()
  "Turning on `efrit-agent-mode' installs the metrics hooks and the
header refresh; a `require' of efrit-agent alone does not."
  (require 'efrit-agent)
  (test-followup-w--with-clean-globals
    (setq efrit-session--context-restored t)
    (should (= 0 (test-followup-w--on-hook 'efrit-session-end 'kill-emacs-hook)))
    (should (= 0 (test-followup-w--on-hook 'efrit-context--schedule-refresh 'post-command-hook)))
    (with-temp-buffer
      (efrit-agent-mode)
      (should (= 1 (test-followup-w--on-hook 'efrit-session-end 'kill-emacs-hook)))
      (should (= 1 (test-followup-w--on-hook 'efrit-context--schedule-refresh 'post-command-hook)))
      (should (= 1 (length (test-followup-w--save-timers)))))))

(provide 'test-followup-W)
;;; test-followup-W.el ends here
