;;; test-followup-M.el --- Parked leftovers and cross-file fixes of the B9 batch -*- lexical-binding: t; -*-

;;; Commentary:

;; The B9 dead-code items (C16, E15, D23, the todo workflow script) are
;; under attic/ and the live files no longer define them; the
;; cross-file leftovers of fixers D, G, U, W and N landed here: timer
;; chain depth with string ids, the diagnose row's `:error' key, the
;; one `efrit-agent-turn-starts' name, efrit-do without a load-time
;; context setup, the agent's global hooks installed by the first
;; agent buffer, the code-review commit hooks installed only while a
;; staged review waits, and a T3 close that ends a connect whose rpc
;; never opened.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-agent)
(require 'efrit-agent-input)
(require 'efrit-agent-diagnose)
(require 'efrit-agent-ring)
(require 'efrit-tool-last-error)
(require 'efrit-repl-session)
(require 'efrit-code-review)
(require 'efrit-t3)
(require 'efrit-do)

(defconst test-followup-M--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The checkout root, resolved while this file loads.")

(defun test-followup-M--fresh-emacs (libraries form)
  "In a fresh batch Emacs with a scratch user directory, require LIBRARIES, then print FORM's value.
Returns the value read back; a non-zero exit returns a one-element
list naming it."
  (let* ((dirs (mapcar (lambda (d) (expand-file-name d test-followup-M--root))
                       '("lisp" "lisp/core" "lisp/interfaces" "lisp/support" "lisp/tools" "lisp/dev")))
         (scratch (file-name-as-directory (make-temp-file "efrit-followup-m-" t)))
         (args (append (list "--batch" "-Q")
                       (mapcan (lambda (d) (list "-L" d)) dirs)
                       (list "--eval" (prin1-to-string
                                       `(setq user-emacs-directory ,scratch
                                              temporary-file-directory (file-truename temporary-file-directory))))
                       (mapcan (lambda (l) (list "-l" (symbol-name l))) libraries)
                       (list "--eval" (format "(progn (princ \"\\n\") (prin1 %S))" form))))
         (emacs (concat invocation-directory invocation-name)))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process emacs nil t nil args)))
            (goto-char (point-max))
            (if (/= status 0)
                (list (format "emacs exited %s: %s" status
                              (string-trim (buffer-substring (max (point-min) (- (point-max) 600)) (point-max)))))
              (forward-line 0)
              (car (read-from-string (buffer-substring (point) (point-max)))))))
      (delete-directory scratch t))))

;;; Part 1: parked code is out of the live files

(ert-deftest test-followup-M-parked-functions-are-not-in-the-live-files ()
  "The B9.27-B9.30 functions and efrit-do's load-time context setup
are under attic/; their live callers' neighbours stayed."
  (dolist (gone '(efrit-common--validate-path efrit-common--validate-filename
                  efrit-common-safe-expand-file-name efrit-common--sanitize-key-for-logging
                  efrit-common-safe-log
                  efrit-tools-extract-tools-from-response efrit-tools--elisp-results-or-empty
                  efrit-session-add-work-item efrit-unified-context-get-for-api
                  efrit-unified-context-format-for-system-prompt
                  efrit-do--initialize efrit-do--uninitialize
                  efrit-do--save-context efrit-do--load-context
                  efrit-agent--turn-starts))
    (should-not (fboundp gone)))
  (should (fboundp 'efrit--safe-execute))
  (should (fboundp 'efrit-format-security-error))
  (should (fboundp 'efrit-agent-turn-starts))
  (should-not (file-exists-p (expand-file-name "test/test-todo-execution-workflow.el" test-followup-M--root)))
  (dolist (file '("attic/efrit-common-validators.el" "attic/efrit-tools-extract.el"
                  "attic/efrit-session-leftovers.el" "attic/efrit-do-init-legacy.el"
                  "attic/test/test-efrit-common-validators.el"
                  "attic/test/test-todo-execution-workflow.el"))
    (should (file-exists-p (expand-file-name file test-followup-M--root)))))

(ert-deftest test-followup-M-efrit-do-installs-nothing-at-load ()
  "A fresh Emacs that requires efrit-do has no context persist on
`kill-emacs-hook', an empty context ring and none of the old
initialisation functions; `efrit-do--ensure-context-ring' then puts
`efrit-session-end' there once."
  (should (equal '(:kill-emacs nil :ring nil :old-functions nil :after-ensure (1))
                 (test-followup-M--fresh-emacs
                  '(efrit-do)
                  '(list :kill-emacs (memq 'efrit-session-end kill-emacs-hook)
                         :ring efrit-context--ring
                         :old-functions (seq-filter #'fboundp '(efrit-do--initialize efrit-do--save-context
                                                                efrit-do--load-context efrit-do--uninitialize))
                         :after-ensure (progn (efrit-do--ensure-context-ring)
                                              (list (cl-count 'efrit-session-end kill-emacs-hook))))))))

;;; fix3-D leftover: timer chain depth with string ids

(ert-deftest test-followup-M-timer-chain-depth-reads-a-string-id ()
  "A timer turn text with a per-writer id (`#k3x9a-7') resolves its
chain depth; an old numeric id and a text that is not a timer's
still work."
  (cl-letf (((symbol-function 'efrit-timers-get)
             (lambda (id)
               (pcase id
                 ("k3x9a-7" '(:id "k3x9a-7" :chain 3))
                 ("7" '(:id "7" :chain 1))
                 (_ nil)))))
    (should (= 3 (efrit-agent--timer-chain-of "[timer #k3x9a-7, set 2026-12-15 09:00: check the build]")))
    (should (= 1 (efrit-agent--timer-chain-of "[timer #7, set 2026-12-15 09:00: old style]")))
    (should (= 0 (efrit-agent--timer-chain-of "[timer #nope, set 2026-12-15 09:00: unknown]")))
    (should (= 0 (efrit-agent--timer-chain-of "plain user text")))))

;;; fix3-G leftover: the diagnose row reads :error

(defun test-followup-M--agent-buffer (name)
  "An agent buffer NAME with a REPL session in a temporary directory."
  (let ((buf (get-buffer-create name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t)) (erase-buffer))
      (efrit-agent-mode)
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (setq default-directory temporary-file-directory)
      (setq efrit-agent--repl-session (efrit-repl-session-create temporary-file-directory))
      (setf (efrit-repl-session-buffer efrit-agent--repl-session) buf))
    buf))

(ert-deftest test-followup-M-diagnose-last-error-row-prints-the-error-text ()
  "The \"Last Emacs error\" row shows the recorded error's text, not the
whole record."
  (let ((buf (test-followup-M--agent-buffer " *followup-m-diagnose*"))
        (efrit-last-error--ring (list (list :time (current-time) :command 'test-command
                                            :buffer "*scratch*" :error "Symbol’s value as variable is void: nope"
                                            :frames nil)))
        (efrit-default-model "some-model"))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-common-get-api-key) (lambda () "k")))
          (let* ((rows (efrit-agent-diagnose-collect buf))
                 (row (assoc "Last Emacs error" rows)))
            (should row)
            (should (equal "Symbol’s value as variable is void: nope" (nth 2 row)))
            (should-not (string-match-p ":frames\\|:command" (nth 2 row)))))
      (kill-buffer buf))))

;;; fix3-N leftover: a T3 close of an rpc that never opened

(ert-deftest test-followup-M-t3-close-of-an-rpc-that-never-opened-ends-the-connect ()
  "While an environment is `connecting' with no rpc, a close from the
rpc that failed to open marks it closed; a close from an earlier rpc
of a ready environment is still ignored, and a closed environment is
not touched by a stale close."
  (cl-letf (((symbol-function 'efrit-t3--refresh-list) #'ignore)
            ((symbol-function 'message) #'ignore))
    (let ((env (efrit-t3-env--make :base-url "http://t3.invalid")))
      (should (eq 'connecting (efrit-t3-env-state env)))
      (efrit-t3--on-closed env 1006 "connect: failed with code 111" 'never-opened)
      (should (eq 'closed (efrit-t3-env-state env))))
    (let ((env (efrit-t3-env--make :base-url "http://t3.invalid" :rpc 'current :state 'ready)))
      (efrit-t3--on-closed env 1000 "bye" 'earlier)
      (should (eq 'ready (efrit-t3-env-state env)))
      (efrit-t3--on-closed env 1000 "bye" 'current)
      (should (eq 'closed (efrit-t3-env-state env))))
    (let ((env (efrit-t3-env--make :base-url "http://t3.invalid" :state 'closed))
          (marked nil))
      (cl-letf (((symbol-function 'efrit-t3--mark-closed) (lambda (&rest _) (setq marked t))))
        (efrit-t3--on-closed env 1006 "late" 'stale)
        (should-not marked)))))

(ert-deftest test-followup-M-t3-reconnect-ignores-the-close-of-the-rpc-it-discarded ()
  "Connecting again closes the open rpc; its close arrives while the
environment is `connecting' with no rpc and must not end the new
connect.  The close of the new rpc, when it fails to open, still does."
  (cl-letf (((symbol-function 'efrit-t3--refresh-list) #'ignore)
            ((symbol-function 'message) #'ignore)
            ((symbol-function 'efrit-websocket-open-p) (lambda (_ws) t))
            ((symbol-function 'efrit-t3-rpc-close) #'ignore))
    (let* ((efrit-t3--discarded-rpcs nil)
           (old (efrit-t3-rpc--make :base-url "http://t3.invalid" :websocket 'ws :state 'open))
           (env (efrit-t3-env--make :base-url "http://t3.invalid" :rpc old :state 'ready)))
      (setf (efrit-t3-env-state env) 'connecting)
      (efrit-t3--close-previous-rpc env)
      (should-not (efrit-t3-env-rpc env))
      (should (memq old efrit-t3--discarded-rpcs))
      (efrit-t3--on-closed env 1000 "client closing" old)
      (should (eq 'connecting (efrit-t3-env-state env)))
      (should-not efrit-t3--discarded-rpcs)
      (efrit-t3--on-closed env 1006 "connect: failed with code 111" 'never-opened)
      (should (eq 'closed (efrit-t3-env-state env))))))

;;; fix3-W leftovers: global hooks come with the first agent buffer

(defconst test-followup-M--agent-hook-probe
  '(list :jit-lock (and (advice-member-p #'efrit-agent--no-jit-lock-functions 'jit-lock-register) t)
         :font-lock (cl-count #'efrit-agent--disarm-font-lock-when-enabled (default-value 'font-lock-mode-hook))
         :size (cl-count #'efrit-agent--rechop-on-resize window-size-change-functions)
         :buffer-change (cl-count #'efrit-agent--rechop-on-resize window-buffer-change-functions)
         :yank (and (advice-member-p #'efrit-agent-paste--around-yank 'yank) t)
         :ring-post-command (cl-count #'efrit-agent-ring--view-changed (default-value 'post-command-hook))
         :ring-selection (cl-count #'efrit-agent-ring--view-changed window-selection-change-functions))
  "What the agent's global hooks look like, as a plist of counts and advice flags.")

(defconst test-followup-M--agent-hooks-absent
  '(:jit-lock nil :font-lock 0 :size 0 :buffer-change 0 :yank nil :ring-post-command 0 :ring-selection 0))

(defconst test-followup-M--agent-hooks-once
  '(:jit-lock t :font-lock 1 :size 1 :buffer-change 1 :yank t :ring-post-command 1 :ring-selection 1))

(ert-deftest test-followup-M-agent-global-hooks-come-with-the-first-buffer-not-the-require ()
  "A fresh Emacs that requires efrit-agent has none of the agent's
global hooks and advice; the first `efrit-agent-mode' installs each
once, a second buffer adds nothing, and the disable removes them."
  (let ((result (test-followup-M--fresh-emacs
                 '(efrit-agent)
                 `(list :after-require ,test-followup-M--agent-hook-probe
                        :after-one-buffer (progn (with-temp-buffer (efrit-agent-mode))
                                                 ,test-followup-M--agent-hook-probe)
                        :after-two-buffers (progn (with-temp-buffer (efrit-agent-mode))
                                                  (efrit-agent--ensure-global-hooks)
                                                  ,test-followup-M--agent-hook-probe)
                        :after-disable (progn (efrit-agent--disable-global-hooks)
                                              ,test-followup-M--agent-hook-probe)))))
    (should (equal test-followup-M--agent-hooks-absent
                   (plist-get result :after-require)))
    (should (equal test-followup-M--agent-hooks-once
                   (plist-get result :after-one-buffer)))
    (should (equal test-followup-M--agent-hooks-once
                   (plist-get result :after-two-buffers)))
    (should (equal test-followup-M--agent-hooks-absent
                   (plist-get result :after-disable)))))

(ert-deftest test-followup-M-agent-global-hooks-are-installed-once-in-this-emacs ()
  "In the test Emacs, where agent buffers already exist, another
`efrit-agent-mode' leaves every hook entry and advice single."
  (let ((buf (test-followup-M--agent-buffer " *followup-m-hooks*")))
    (unwind-protect
        (should (equal test-followup-M--agent-hooks-once (eval test-followup-M--agent-hook-probe t)))
      (kill-buffer buf))))

(ert-deftest test-followup-M-a-second-agent-buffer-reaches-no-advice-installer ()
  "With the global hooks in place, a new agent buffer reaches no advice
installer.  `efrit-agent-mode' calls `efrit-agent--ensure-global-hooks'
for each new buffer, and the eval sandbox refuses an advice installer
inside an eval.  On 2026-12-16 an eval that made an agent buffer was
refused for the `advice-add' of that function."
  (require 'efrit-agent-instances)
  (with-temp-buffer (efrit-agent-mode))
  (let* ((root (file-name-as-directory (make-temp-file "efrit-followup-m-second-" t)))
         (reached nil)
         (note (lambda (installer)
                 (lambda (&rest args) (push (list installer (car args)) reached) nil)))
         (buf nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'advice-add) (funcall note 'advice-add))
                    ((symbol-function 'advice-remove) (funcall note 'advice-remove))
                    ((symbol-function 'advice--add-function) (funcall note 'add-function))
                    ((symbol-function 'advice--remove-function) (funcall note 'remove-function)))
            (setq buf (efrit-agent-instance-create root)))
          (message "advice installers reached: %S" reached)
          (should-not reached)
          (should (equal test-followup-M--agent-hooks-once (eval test-followup-M--agent-hook-probe t))))
      (when (buffer-live-p buf)
        (let ((kill-buffer-query-functions nil)) (kill-buffer buf)))
      (delete-directory root t))))

(ert-deftest test-followup-M-agent-mode-inside-an-eval-is-not-refused ()
  "With the global hooks in place, `efrit-agent-mode' in a new buffer
inside an eval is not refused.  The guards of the eval sandbox are
installed and the eval is marked as running, as `efrit-sandbox-eval-form'
does.  The mode reached `advice-add' for each new buffer, and the guard
refused it."
  (require 'efrit-sandbox-eval)
  (efrit-sandbox-eval--install-advice)
  (with-temp-buffer (efrit-agent-mode))
  (let ((efrit-sandbox-eval--active t)
        (efrit-sandbox-eval--in-guard nil)
        (efrit-sandbox-eval--loading nil)
        (efrit-sandbox-eval--denied nil))
    (with-temp-buffer
      (efrit-agent-mode)
      (should (eq major-mode 'efrit-agent-mode)))
    (message "denied inside the eval: %S" efrit-sandbox-eval--denied)
    (should-not efrit-sandbox-eval--denied)
    ;; the guard is live: an installer that does run is refused
    (should-error (advice-add 'ignore :before #'ignore) :type 'efrit-sandbox-denied)))

(ert-deftest test-followup-M-a-failed-agent-buffer-setup-leaves-no-buffer ()
  "When the setup of a new agent buffer signals, `efrit-agent-instance-create'
kills the buffer that it made, and the error goes to the caller.  On
2026-12-16 a refused eval left an empty agent buffer."
  (require 'efrit-agent-instances)
  (let* ((root (file-name-as-directory (make-temp-file "efrit-followup-m-failed-" t)))
         (left (lambda ()
                 (cl-remove-if-not
                  (lambda (b)
                    (and (eq (buffer-local-value 'major-mode b) 'efrit-agent-mode)
                         (equal (buffer-local-value 'default-directory b) root)))
                  (buffer-list)))))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-agent--create-repl-session)
                   (lambda (&rest _) (error "The session setup failed"))))
          (let ((err (should-error (efrit-agent-instance-create root "failed"))))
            (should (string-match-p "The session setup failed" (error-message-string err))))
          (message "agent buffers left for the root: %S" (funcall left))
          (should-not (funcall left)))
      (dolist (b (funcall left))
        (let ((kill-buffer-query-functions nil)) (kill-buffer b)))
      (delete-directory root t))))

(ert-deftest test-followup-M-discard-kills-an-agent-buffer-with-a-running-turn-unasked ()
  "`efrit-agent-instance-discard' kills an agent buffer whose turn runs,
and asks nobody.  The query hook of an agent buffer is buffer-local, so
a `let' of `kill-buffer-query-functions' made in another buffer leaves
the hook on.  On 2026-12-23 a test that killed such a buffer that way
waited on `yes-or-no-p' until the runner was killed."
  (require 'efrit-agent-instances)
  (require 'efrit-repl-loop)
  (let* ((root (file-name-as-directory (make-temp-file "efrit-followup-m-discard-" t)))
         (buf (efrit-agent-instance-create root "discard"))
         (session (buffer-local-value 'efrit-agent--repl-session buf))
         (id (efrit-repl-session-id session))
         (asked nil))
    (unwind-protect
        ;; a question would read stdin in batch: the stub records it
        ;; and says no
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (push prompt asked) nil)))
          (efrit-repl-loop-hold session)
          (efrit-agent-instance-discard buf)
          (message "questions: %S, buffer live: %S" asked (buffer-live-p buf))
          (should-not asked)
          (should-not (buffer-live-p buf)))
      (remhash id efrit-repl-loop--active)
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (let ((kill-buffer-query-functions nil)) (kill-buffer buf))))
      (delete-directory root t))))

(ert-deftest test-followup-M-a-mode-that-is-on-reaches-no-advice-installer ()
  "A call of `efrit-last-error-mode' with the mode on reaches no advice
installer.  The eval sandbox refuses an installer inside an eval, and
the advice of a mode that is on is in place."
  (should efrit-last-error-mode)
  (let ((reached nil))
    (cl-letf (((symbol-function 'advice-add)
               (lambda (symbol &rest _) (push symbol reached) nil)))
      (efrit-last-error-mode 1))
    (message "advice-add reached for: %S" reached)
    (should-not reached)
    (should (advice-member-p #'efrit-last-error--record 'command-error-default-function))))

(ert-deftest test-followup-M-last-error-mode-and-the-timer-poll-stay-at-load ()
  "`efrit-last-error-mode' is on after a bare require: it must hold
errors raised before any agent buffer exists."
  (should (eq t (test-followup-M--fresh-emacs
                 '(efrit-agent)
                 '(and efrit-last-error-mode
                       (advice-member-p #'efrit-last-error--record 'command-error-default-function)
                       t)))))

;;; fix3-W leftover: code-review commit hooks only while a staged review waits

(ert-deftest test-followup-M-code-review-commit-hooks-only-while-a-staged-review-waits ()
  "A fresh Emacs that requires efrit-code-review has nothing on
`vc-checkin-hook'; saving a staged review installs the promote hook,
promoting the last staged review removes it."
  (should (equal nil (test-followup-M--fresh-emacs
                      '(efrit-code-review)
                      '(seq-filter (lambda (f) (string-prefix-p "efrit" (format "%s" f))) vc-checkin-hook))))
  (let ((efrit-code-review--last-staged nil)
        (vc-checkin-hook nil)
        (root (file-name-as-directory (make-temp-file "efrit-followup-m-cr-" t)))
        (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-followup-m-data-" t))))
    (unwind-protect
        (let* ((scope (efrit-code-review-scope-create :kind 'staged :root root :hash "feedface" :files nil))
               (result (list :status 'ok :scope scope :model "m" :at "t" :rounds 1 :findings nil)))
          (cl-letf (((symbol-function 'efrit-code-review-store-for) (lambda (_root) 'json)))
            (should (efrit-code-review-save result))
            (should (memq #'efrit-code-review-promote-after-commit vc-checkin-hook))
            ;; saving again does not stack the entry
            (should (efrit-code-review-save result))
            (should (= 1 (cl-count #'efrit-code-review-promote-after-commit vc-checkin-hook))))
          ;; a commit of exactly the reviewed content promotes and empties the queue
          (cl-letf (((symbol-function 'efrit-vcs-root) (lambda (&rest _) root))
                    ((symbol-function 'efrit-code-review-store-for) (lambda (_root) 'notes))
                    ((symbol-function 'efrit-code-review--commit-hash) (lambda (_root) "feedface"))
                    ((symbol-function 'efrit-code-review--notes-add) (lambda (&rest _) t))
                    ((symbol-function 'efrit-code-review--git) (lambda (&rest _) "0123456789abcdef"))
                    ((symbol-function 'message) #'ignore))
            (efrit-code-review-promote-after-commit)
            (should-not efrit-code-review--last-staged)
            (should-not (memq #'efrit-code-review-promote-after-commit vc-checkin-hook))))
      (ignore-errors (delete-directory root t))
      (ignore-errors (delete-directory efrit-data-directory t)))))

(provide 'test-followup-M)
;;; test-followup-M.el ends here
