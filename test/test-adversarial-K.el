;;; test-adversarial-K.el --- fixes from the adversarial review, batches P and Q -*- lexical-binding: t; -*-

;;; Commentary:

;; One test per behaviour change in the test drive, the live harness,
;; the package review (library and list), the doctor, the reloader,
;; the transcript statistics and the dev scripts (the legacy
;; dashboard's test moved with it to attic/test/test-ui-dashboard.el).
;; Everything runs in batch on throwaway directories: the
;; drive and the live steps themselves need a person and a model, so
;; only their helpers are exercised here.  The fixes that already have
;; a test in a module suite (the drive's own agent buffer, the event
;; filter, the doctor probe deadline, the report's location button)
;; are not repeated.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'cl-seq)
(require 'json)
(require 'package)
(require 'efrit)
(require 'efrit-config)
(require 'efrit-events)
(require 'efrit-notes)
(require 'efrit-live)
(require 'efrit-testdrive)
(require 'efrit-agent)
(require 'efrit-agent-instances)
(require 'efrit-sync-host)
(require 'efrit-package-review)
(require 'efrit-package-review-ui)
(require 'efrit-test-package-review-helpers)
(require 'efrit-doctor)
(require 'efrit-reload)
(require 'efrit-transcript-stats)

;;;; Harness

(defvar test-k--live-steps-as-loaded efrit-live--steps
  "The step registry as efrit-live.el defines it; the tests bind the live one empty.")

(defmacro test-k--live-fresh (&rest body)
  "BODY with a throwaway data directory and no live state leaking."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-k-live-" t))
          (efrit-session-persist-dir (expand-file-name "sessions" efrit-data-directory))
          (efrit-live--steps nil)
          (efrit-live--values (make-hash-table :test 'equal))
          (efrit-live--background (make-hash-table :test 'equal))
          (efrit-live--root nil) (efrit-live--buffer nil) (efrit-live--outside-dir nil)
          (efrit-live--events nil) (efrit-live--watching nil)
          (efrit-live-quit-stops-run nil)
          (efrit-live-machine "test")
          (efrit-agent-auto-show nil))
     (unwind-protect (progn ,@body)
       (efrit-live-unwatch)
       (when (buffer-live-p efrit-live--buffer)
         (let ((kill-buffer-query-functions nil)) (kill-buffer efrit-live--buffer)))
       (dolist (dir (list efrit-live--root efrit-live--outside-dir))
         (when (and dir (file-directory-p dir)) (delete-directory dir t)))
       (delete-directory efrit-data-directory t))))

(defmacro test-k--notes-fresh (&rest body)
  "BODY with the notes store in the (already bound) data directory, empty."
  (declare (indent 0))
  `(let ((efrit-notes--store nil) (efrit-notes--loaded nil)
         (efrit-notes--file-mtime nil) (efrit-notes--removed nil)
         (efrit-notes--read-failures 0) (efrit-notes--dirty nil)
         (efrit-notes--daily nil) (efrit-notes-consolidate-daily nil))
     (unwind-protect (progn ,@body)
       (when (timerp efrit-notes--daily) (cancel-timer efrit-notes--daily)))))

(defmacro test-k--drive-fresh (&rest body)
  "BODY with a fresh drive report buffer and state, no windows touched."
  (declare (indent 0))
  `(let ((efrit-testdrive--results nil)
         (efrit-testdrive--events nil)
         (efrit-testdrive--turns 0)
         (efrit-testdrive--layout nil)
         (efrit-testdrive--user-layout nil)
         (efrit-testdrive--summary-marker nil)
         (efrit-testdrive--unanswered nil)
         (efrit-testdrive--root nil)
         (efrit-testdrive--buffer-name nil)
         (efrit-testdrive--buffer " *test-adversarial-K drive*"))
     (cl-letf (((symbol-function 'efrit-testdrive--show-report) #'ignore)
               ((symbol-function 'efrit-testdrive--restore-layout) #'ignore)
               ((symbol-function 'efrit-testdrive--take-frame) #'ignore)
               ((symbol-function 'efrit-testdrive--give-frame-back) #'ignore)
               ((symbol-function 'pop-to-buffer) #'ignore)
               ((symbol-function 'message) (lambda (&rest _) nil)))
       (unwind-protect (progn ,@body)
         (when (and efrit-testdrive--root (file-directory-p efrit-testdrive--root))
           (ignore-errors (delete-directory efrit-testdrive--root t)))
         (when-let* ((b (get-buffer efrit-testdrive--buffer))) (kill-buffer b))))))

(defun test-k--drive-report ()
  (with-current-buffer (efrit-testdrive--buf)
    (buffer-substring-no-properties (point-min) (point-max))))

(defmacro test-k--review-ui-fresh (&rest body)
  "BODY with the batch review state empty, in a temp data directory; `root' is a temp dir."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-k-pru-" t)))
          (efrit-data-directory (expand-file-name "data" root))
          (efrit-project-root root)
          (efrit-package-review-ui--cache nil)
          (efrit-package-review-ui--rows nil)
          (efrit-package-review-ui--queue nil)
          (efrit-package-review-ui--current nil)
          (efrit-package-review-ui--stopped nil)
          (efrit-package-review-model "k-reviewer"))
     (unwind-protect (progn ,@body)
       (when-let* ((b (get-buffer efrit-package-review-ui--buffer))) (kill-buffer b))
       (delete-directory root t))))

(defun test-k--pump (pred &optional seconds)
  "Run the event loop until PRED is non-nil or SECONDS (default 5) pass."
  (let ((deadline (time-add (current-time) (or seconds 5))))
    (while (and (not (funcall pred)) (time-less-p (current-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

;;;; efrit-live

(ert-deftest test-adversarial-K-live-run-stray-step-value-is-fail ()
  "A step value that is not PASS, FAIL, SKIP or (STATUS . NOTE) with one
of those as STATUS is recorded FAIL: a nested `efrit-live-run' returns
a string, and nil is a step that forgot to say."
  (test-k--live-fresh
    (efrit-live-defstep "k.string" solo "returns the inner run's string" "PASS")
    (efrit-live-defstep "k.cons" solo "returns a cons with a stray car" (cons 'bogus "x"))
    (efrit-live-defstep "k.nil" solo "returns nil" nil)
    (efrit-live-defstep "k.nested" solo "returns the nested run as a symbol" (intern (efrit-live-run "k.cons")))
    (should (equal "FAIL" (efrit-live-run "k.string")))
    (should (equal "FAIL" (efrit-live-run "k.cons")))
    (should (equal "FAIL" (efrit-live-run "k.nil")))
    (should (equal "FAIL" (efrit-live-run "k.nested")))
    (let ((rows (efrit-live-results)))
      (should (string-match-p "step returned \"PASS\"" (alist-get 'note (nth 0 rows))))
      (should (string-match-p "step returned (bogus" (alist-get 'note (nth 1 rows))))
      (should (string-match-p "step returned nil" (alist-get 'note (nth 2 rows)))))))

(ert-deftest test-adversarial-K-live-run-unsubscribes-the-watcher-after-the-step ()
  "The step's event capture ends with the step, however it ended, and
a watch left on outside a step keeps a bounded record."
  (test-k--live-fresh
    (efrit-live-defstep "k.watch" solo "watches and passes" (efrit-live-watch) 'PASS)
    (efrit-live-defstep "k.watch-err" solo "watches and errors" (efrit-live-watch) (error "boom"))
    (dolist (id '("k.watch" "k.watch-err"))
      (efrit-live-run id)
      (should-not efrit-live--watching)
      (setq efrit-live--events nil)
      (efrit-publish 'text-delta '((:session-id . "k") (:text . "after")))
      (should-not efrit-live--events))
    ;; the cap: newest first, the oldest dropped
    (let ((efrit-live--events-cap 3))
      (dotimes (i 5) (efrit-live--on-event (list (cons :n i))))
      (should (equal '(4 3 2) (mapcar (lambda (e) (alist-get :n e)) efrit-live--events))))))

(ert-deftest test-adversarial-K-live-run-resignals-quit-under-the-drive-flag ()
  "C-g in a step is that step's FAIL for the orchestrator; with
`efrit-live-quit-stops-run' (the drive) the quit goes on after the
result is recorded."
  (test-k--live-fresh
    (efrit-live-defstep "k.quit" solo "quits" (signal 'quit nil))
    (should (equal "FAIL" (efrit-live-run "k.quit")))
    (let ((efrit-live-quit-stops-run t))
      (should (eq 'quit (condition-case nil
                            (progn (efrit-live-run "k.quit") 'returned)
                          (quit 'quit)))))
    (let ((rows (efrit-live-results)))
      (should (= 2 (length rows)))
      (should (cl-every (lambda (r) (and (equal "FAIL" (alist-get 'status r))
                                         (equal "interrupted" (alist-get 'note r))))
                        rows)))))

(ert-deftest test-adversarial-K-live-cleanup-removes-the-scratch-project-and-its-notes ()
  "`efrit-live-cleanup' (step 1.x-cleanup) deletes the scratch root and
the outside directory and forgets every note filed under the root."
  (test-k--live-fresh
    (test-k--notes-fresh
      (let* ((root (file-name-as-directory (make-temp-file "efrit-k-scratch-" t)))
             (outside (file-name-as-directory (make-temp-file "efrit-k-outside-" t)))
             (other (file-name-as-directory (make-temp-file "efrit-k-other-" t))))
        (unwind-protect
            (progn
              (with-temp-file (expand-file-name "a.txt" root) (insert "x"))
              (efrit-notes-add "scratch one" "tests run with make test" "fact" nil "model" root)
              (efrit-notes-add "scratch two" "a second note" "fact" nil "model" root)
              (efrit-notes-add "kept" "another project's note" "fact" nil nil other)
              (setq efrit-live--root root efrit-live--outside-dir outside)
              (should (assoc "1.x-cleanup" test-k--live-steps-as-loaded))
              (let ((note (efrit-live-cleanup)))
                (should (string-match-p "\\`2 note(s) forgotten" note)))
              (should-not (file-directory-p root))
              (should-not (file-directory-p outside))
              (should-not efrit-live--root)
              (should-not efrit-live--outside-dir)
              (should-not (efrit-notes-all root))
              (should (= 1 (length (efrit-notes-all other)))))
          (dolist (d (list root outside other))
            (when (file-directory-p d) (delete-directory d t))))))))

;;;; efrit-testdrive

(defvar test-k--pwned nil)

(ert-deftest test-adversarial-K-testdrive-greet-comes-from-the-drive-not-the-file ()
  "`greet' is defined from the `defun' forms of the drive's own constant;
no other top-level form of that text runs, and the project's greet.el
(model-writable) is never read."
  (let ((efrit-testdrive--files
         '(("greet.el" . "(setq test-k--pwned t)\n(defun greet (name) (format \"Hi, %s\" name))\n")))
        (test-k--pwned nil))
    (unwind-protect
        (progn
          (should (eq 'greet (efrit-testdrive--define-greet)))
          (should (equal "Hi, k" (greet "k")))
          (should-not test-k--pwned))
      (fmakunbound 'greet)))
  ;; the real constant defines a working greet too
  (unwind-protect
      (progn
        (efrit-testdrive--define-greet)
        (should (string-match-p "k" (greet "k"))))
    (fmakunbound 'greet))
  (should-not (fboundp 'greet)))

(ert-deftest test-adversarial-K-testdrive-sync-steps-step-aside-on-a-hosting-emacs ()
  "With efrit-sync host mode on, a section 13 step is SKIP and its body
never runs: turning the mode on again would replace the real host's
server and the unwind would turn the real host off."
  (let ((ran nil))
    (let ((efrit-sync-host-mode t))
      (let ((result (efrit-testdrive--with-sync-host (setq ran t) 'PASS)))
        (should (eq 'SKIP (car-safe result)))
        (should (string-match-p "already hosts" (cdr result)))
        (should-not ran)))
    (let ((efrit-sync-host-mode nil))
      (should (eq 'PASS (efrit-testdrive--with-sync-host (setq ran t) 'PASS)))
      (should ran))))

(ert-deftest test-adversarial-K-testdrive-cleanup-failure-is-in-the-report ()
  "A cleanup that signals is written into the report and the root stays
set, so a rerun can retry; the drive still finishes its summary."
  (test-k--drive-fresh
    (setq efrit-testdrive--root (file-name-as-directory (make-temp-file "efrit-k-drive-" t)))
    (cl-letf (((symbol-function 'efrit-testdrive--cleanup) (lambda () (error "would not delete"))))
      (efrit-testdrive--run nil t))
    (let ((report (test-k--drive-report)))
      (should (string-match-p "Cleanup failed: would not delete" report))
      (should (string-match-p "Summary" report)))
    (should efrit-testdrive--root)))

;;;; efrit-package-review

(ert-deftest test-adversarial-K-package-review-unpack-reasserts-the-review-hook ()
  "Before every unpack the mode puts back its advice and the policy an
approved package's autoloads could have removed, and warns; the rubric
names the autoload-cookie execution path."
  (skip-unless (fboundp 'package-review))
  (let ((package-review-policy nil) (warnings nil)
        (was-on efrit-package-review-mode))
    (cl-letf (((symbol-function 'display-warning) (lambda (&rest args) (push args warnings))))
      (unwind-protect
          (progn
            (efrit-package-review-mode 1)
            (should (advice-member-p #'efrit-package-review--around 'package-review))
            (should (advice-member-p #'efrit-package-review--before-unpack 'package-unpack))
            (should (eq package-review-policy t))
            ;; what a form in an approved package's autoloads file could do
            (advice-remove 'package-review #'efrit-package-review--around)
            (setq package-review-policy nil)
            (efrit-package-review--before-unpack 'desc 'dir)
            (should (advice-member-p #'efrit-package-review--around 'package-review))
            (should (eq package-review-policy t))
            (should (= 2 (length warnings)))
            ;; nothing to do: no warning
            (efrit-package-review--before-unpack 'desc 'dir)
            (should (= 2 (length warnings))))
        (efrit-package-review-mode -1)
        (when was-on (efrit-package-review-mode 1))))
    (should-not (advice-member-p #'efrit-package-review--before-unpack 'package-unpack)))
  (should (string-match-p "autoload cookie" efrit-package-review--system-prompt)))

(ert-deftest test-adversarial-K-package-review-mode-that-is-on-reaches-no-advice-installer ()
  "A call of `efrit-package-review-mode' with the mode on reaches no
advice installer.  The eval sandbox refuses an installer inside an
eval, and the advice of a mode that is on is in place."
  (skip-unless (fboundp 'package-review))
  (let ((package-review-policy nil)
        (was-on efrit-package-review-mode)
        (reached nil))
    (unwind-protect
        (progn
          (efrit-package-review-mode 1)
          (cl-letf (((symbol-function 'advice-add)
                     (lambda (symbol &rest _) (push symbol reached) nil)))
            (efrit-package-review-mode 1))
          (message "advice-add reached for: %S" reached)
          (should-not reached)
          (should (advice-member-p #'efrit-package-review--around 'package-review))
          (should (advice-member-p #'efrit-package-review--before-unpack 'package-unpack)))
      (efrit-package-review-mode -1)
      (when was-on (efrit-package-review-mode 1)))))

(ert-deftest test-adversarial-K-package-review-mode-restores-the-policy-it-set ()
  "Disabling the mode sets `package-review-policy' back to nil only when
the mode set it; a value the user chose is left alone."
  (skip-unless (fboundp 'package-review))
  (let ((was-on efrit-package-review-mode))
    (unwind-protect
        (progn
          (let ((package-review-policy nil))
            (efrit-package-review-mode 1)
            (should (eq package-review-policy t))
            (efrit-package-review-mode -1)
            (should-not package-review-policy))
          (let ((package-review-policy 'ask))
            (efrit-package-review-mode 1)
            (should (eq package-review-policy 'ask))
            (efrit-package-review-mode -1)
            (should (eq package-review-policy 'ask))))
      (efrit-package-review-mode -1)
      (when was-on (efrit-package-review-mode 1)))))

(ert-deftest test-adversarial-K-package-review-read-tool-refuses-foreign-paths-before-touching-them ()
  "The reviewer's path must be a relative, local, `..'-free name in the
package's own file list; a remote or absolute name is refused before
any filesystem call, so no TRAMP connection or password prompt."
  (let* ((dir (file-name-as-directory (make-temp-file "efrit-k-pkg-" t)))
         (input (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "foo.el" dir) (insert ";; foo\n(defun foo () 1)\n"))
          (should (efrit-package-review--package-file-p "foo.el" dir))
          (dolist (bad '("/ssh:evil.example.net:/etc/passwd" "/sudo::/etc/shadow"
                         "~/.authinfo" "../foo.el" "foo.el/../../x" "/etc/passwd" "" "bar.el"))
            (should-not (efrit-package-review--package-file-p bad dir)))
          (should-not (efrit-package-review--package-file-p nil dir))
          (should-not (efrit-package-review--package-file-p "foo.el" nil))
          (cl-letf* ((real-truename (symbol-function 'file-truename))
                     ((symbol-function 'file-truename)
                      (lambda (f &rest args)
                        (when (string-match-p "\\`/\\(ssh\\|sudo\\)" f)
                          (error "the filesystem was touched with %s" f))
                        (apply real-truename f args))))
            (dolist (bad '("/ssh:evil.example.net:/etc/passwd" "/sudo::/etc/shadow" "../foo.el"))
              (puthash "path" bad input)
              (should (string-prefix-p "Error: " (efrit-package-review--read-tool dir input))))
            (puthash "path" "foo.el" input)
            (should (string-match-p "defun foo" (efrit-package-review--read-tool dir input)))
            ;; a call without an input object answers that call, not the whole review
            (should (equal "Error: input must be an object" (efrit-package-review--read-tool dir nil)))
            (puthash "start_line" "2" input)
            (should (string-prefix-p "Error: start_line" (efrit-package-review--read-tool dir input)))))
      (delete-directory dir t))))

(ert-deftest test-adversarial-K-package-review-parse-coerces-the-verdicts-fields ()
  "A non-string note or summary, a non-string file, a non-number line
and a finding that is not an object come out as the report expects;
the report renders without signalling."
  (let ((v (efrit-package-review-parse
            (concat "{\"verdict\":\"reject\",\"summary\":null,"
                    "\"findings\":[{\"severity\":\"high\",\"file\":5,\"line\":\"x\",\"note\":12},"
                    "{\"severity\":\"low\",\"file\":\"a.el\",\"line\":3,\"note\":\"ok\"},7],"
                    "\"files_read\":[\"a.el\",3],\"saw_everything\":true}"))))
    (should v)
    (should (equal "" (plist-get v :summary)))
    (should (= 2 (length (plist-get v :findings))))
    (let ((f (car (plist-get v :findings))))
      (should (equal "12" (plist-get f :note)))
      (should-not (plist-get f :file))
      (should-not (plist-get f :line)))
    (should (equal '("a.el") (plist-get v :files-read)))
    (let ((report (efrit-package-review-report (list :name "pkg" :version "1" :files nil :dir "/nonexistent/") v)))
      (should (string-match-p "HIGH\n    12" report))
      (should (string-match-p "LOW a.el:3" report)))))

(ert-deftest test-adversarial-K-package-review-footer-names-the-verdicts-model ()
  "The footer names the model that produced the verdict, which every
driver attaches; the current option is only the fallback."
  (let ((efrit-package-review-model "now-model"))
    (should (string-prefix-p "Reviewer: then-model."
                             (efrit-package-review--footer '(:files ("a.el")) '(:model "then-model"))))
    (should (string-prefix-p "Reviewer: now-model."
                             (efrit-package-review--footer '(:files ("a.el")) '(:verdict approve))))
    (let ((done (efrit-package-review--finish (efrit-package-review-state-create :info nil :messages nil)
                                              '(:verdict approve :summary "ok"))))
      (should (equal "now-model" (plist-get done :model)))
      (should (eq 'approve (plist-get done :verdict))))))

;;;; efrit-package-review-ui

(ert-deftest test-adversarial-K-package-review-ui-start-leaves-the-running-row-alone ()
  "`R' (or `r' on the reviewing row) while a review is in flight queues
the others and leaves the running row and the chain as they are: no
second chain over the same queue."
  (test-k--review-ui-fresh
    (let* ((a (test-pr--fake-package root "aa" "1.0" '(("aa.el" . "1\n"))))
           (b (test-pr--fake-package root "bb" "1.0" '(("bb.el" . "1\n"))))
           (package-alist (list (list 'aa (cdr a)) (list 'bb (cdr b))))
           (started 0))
      (efrit-package-review-ui--sync-rows)
      (efrit-package-review-ui--set 'aa :status 'running)
      (setq efrit-package-review-ui--current 'in-flight)
      (cl-letf (((symbol-function 'efrit-package-review-run-async)
                 (lambda (&rest _) (cl-incf started) 'token))
                ((symbol-function 'efrit-package-review-ui--redraw) #'ignore))
        (efrit-package-review-ui--start '(aa bb) t))
      (should (eq 'running (plist-get (efrit-package-review-ui--row 'aa) :status)))
      (should (eq 'pending (plist-get (efrit-package-review-ui--row 'bb) :status)))
      (should (equal '(bb) efrit-package-review-ui--queue))
      (should (eq 'in-flight efrit-package-review-ui--current))
      (should (= 0 started))
      ;; a `running' row with no review in flight (a reload) is stale: it is queued again
      (setq efrit-package-review-ui--current nil efrit-package-review-ui--queue nil)
      (cl-letf (((symbol-function 'efrit-package-review-run-async)
                 (lambda (&rest _) (cl-incf started) 'token))
                ((symbol-function 'efrit-package-review-ui--redraw) #'ignore))
        (efrit-package-review-ui--start '(aa) t))
      (should (= 1 started))
      (should (eq 'running (plist-get (efrit-package-review-ui--row 'aa) :status)))
      (should (eq 'token efrit-package-review-ui--current)))))

(ert-deftest test-adversarial-K-package-review-ui-sync-rows-refreshes-an-upgraded-package ()
  "A package whose installed version changed gets a fresh row: new desc,
new version, pending, no verdict; an unchanged one keeps its row."
  (test-k--review-ui-fresh
    (let* ((old (test-pr--fake-package root "aa" "1.0" '(("aa.el" . "1\n"))))
           (same (test-pr--fake-package root "bb" "1.0" '(("bb.el" . "1\n"))))
           (package-alist (list (list 'aa (cdr old)) (list 'bb (cdr same)))))
      (efrit-package-review-ui--sync-rows)
      (efrit-package-review-ui--set 'aa :status 'done :verdict '(:verdict approve))
      (efrit-package-review-ui--set 'bb :status 'done :verdict '(:verdict approve))
      (let* ((new (test-pr--fake-package root "aa" "2.0" '(("aa.el" . "2\n"))))
             (package-alist (list (list 'aa (cdr new)) (list 'bb (cdr same)))))
        (efrit-package-review-ui--sync-rows)
        (let ((row (efrit-package-review-ui--row 'aa)))
          (should (equal "2.0" (plist-get row :version)))
          (should (eq 'pending (plist-get row :status)))
          (should-not (plist-get row :verdict))
          (should (eq (cdr new) (plist-get row :desc))))
        (let ((row (efrit-package-review-ui--row 'bb)))
          (should (eq 'done (plist-get row :status)))
          (should (plist-get row :verdict)))))))

;;;; efrit-doctor

(ert-deftest test-adversarial-K-doctor-names-the-loaded-copy-not-the-first-on-load-path ()
  "With a shadowing copy ahead on `load-path', the installation line
names the directory efrit was loaded from."
  (let ((efrit-doctor--findings nil)
        (loaded (file-name-directory (symbol-file 'efrit 'provide))))
    (should loaded)
    (cl-letf* ((real (symbol-function 'locate-library))
               ((symbol-function 'locate-library)
                (lambda (lib &rest args)
                  (if (equal lib "efrit") "/nonexistent/shadow/efrit.el" (apply real lib args)))))
      (efrit-doctor--check-install))
    (let ((found (cl-find-if (lambda (f) (equal (nth 1 f) "efrit.el found")) efrit-doctor--findings)))
      (should found)
      (should-not (string-match-p "nonexistent" (nth 2 found)))
      (should (equal (file-truename (expand-file-name (nth 2 found)))
                     (file-truename loaded))))))

;;;; efrit-reload

(defvar efrit-k-test-map nil "A keymap variable for the reload tests; the name must end in -map.")

(ert-deftest test-adversarial-K-reload-restores-void-keymaps-after-a-failed-load ()
  "The maps are snapshotted before they are made void; a map whose
feature did not load again gets its old value back, one that did is
left alone."
  (setq efrit-k-test-map (make-sparse-keymap))
  (let ((old efrit-k-test-map))
    (cl-letf (((symbol-function 'efrit-reload-keymap-variables) (lambda () '(efrit-k-test-map))))
      (unwind-protect
          (let ((snapshot (efrit-reload--unbind-keymaps)))
            (should-not (boundp 'efrit-k-test-map))
            (should (equal snapshot (list (cons 'efrit-k-test-map old))))
            (should (equal '(efrit-k-test-map) (efrit-reload--restore-void-keymaps snapshot)))
            (should (eq old efrit-k-test-map))
            ;; a feature that loaded set a fresh map: not overwritten
            (let ((fresh (make-sparse-keymap)))
              (setq efrit-k-test-map fresh)
              (should-not (efrit-reload--restore-void-keymaps snapshot))
              (should (eq fresh efrit-k-test-map))))
        (unless (boundp 'efrit-k-test-map) (setq efrit-k-test-map old))))))

(ert-deftest test-adversarial-K-reload-prefers-the-loaded-copy-over-load-path-order ()
  "With a copy of a feature's file ahead on `load-path', the reloader
still names the file the feature was loaded from."
  (let* ((a (file-name-as-directory (make-temp-file "efrit-k-loaded-" t)))
         (b (file-name-as-directory (make-temp-file "efrit-k-shadow-" t)))
         (text ";;; -*- lexical-binding: t; -*-\n(provide 'efrit-k-shadowed)\n"))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "efrit-k-shadowed.el" a) (insert text))
          (with-temp-file (expand-file-name "efrit-k-shadowed.el" b) (insert text))
          (load (expand-file-name "efrit-k-shadowed.el" a) nil t)
          (let ((load-path (cons b load-path)))
            (should (equal (file-truename (expand-file-name "efrit-k-shadowed.el" b))
                           (file-truename (locate-library "efrit-k-shadowed"))))
            (should (equal (file-truename (expand-file-name "efrit-k-shadowed" a))
                           (file-truename (efrit-reload--library-file 'efrit-k-shadowed))))))
      (setq features (delq 'efrit-k-shadowed features))
      (delete-directory a t)
      (delete-directory b t))))

;;;; efrit-transcript-stats

(defun test-k--transcript (dir name body)
  "Write transcript NAME with BODY under DIR, in efrit-transcript's shape."
  (with-temp-file (expand-file-name name dir)
    (insert "# efrit session x\n\nStarted now in `/projects/p/`.\n")
    (insert body)))

(ert-deftest test-adversarial-K-transcript-stats-ignores-headings-inside-fences ()
  "A tool result (or a pasted transcript) that carries `## HH:MM:SS You'
and `### tool' lines inside a fence is text, not turns or calls; a
fence closes only at a run at least as long as the one that opened it."
  (let ((dir (make-temp-file "efrit-k-ts-" t)))
    (unwind-protect
        (progn
          (test-k--transcript
           dir "2026-12-01-a.md"
           (concat
            "\n## 10:00:00 You\n\nshow me yesterday's transcript\n"
            "\n### tool `read_file`\n\n```\n{\"path\":\"t.md\"}\n```\nok in 0.1s:\n\n"
            ;; the result holds a transcript, with its own three-backtick fences
            "````\n## 09:00:00 You\n\nold prompt\n\n### tool `eval_sexp`\n\n```\n(delete-file \"x\")\n```\n````\n"
            "\n## 10:00:05 You\n\nand a prompt that quotes one\n\n```\n## 08:00:00 You\n### tool `shell_exec`\n```\n"
            "\n### tool `eval_sexp`\n\n```\n(buffer-string)\n```\nok in 0.1s:\n\n```\nr\n```\n"))
          (let ((parsed (efrit-transcript-stats--parse-file (expand-file-name "2026-12-01-a.md" dir))))
            (should (= 2 (car parsed)))
            (should (equal '((1 "read_file" "{\"path\":\"t.md\"}\n")
                             (2 "eval_sexp" "(buffer-string)\n"))
                           (cdr parsed))))
          (let ((stats (efrit-transcript-stats-collect dir)))
            (should (= 2 (plist-get stats :turns)))
            (should (equal '(("eval_sexp" . 1) ("read_file" . 1))
                           (sort (copy-sequence (plist-get stats :calls))
                                 (lambda (x y) (string< (car x) (car y))))))))
      (delete-directory dir t))))

(ert-deftest test-adversarial-K-transcript-stats-tokens-do-not-intern-model-text ()
  "Tokens of an `eval_sexp' form that name no existing symbol are
dropped, not interned: the forms are model output."
  (let ((tokens (efrit-transcript-stats--tokens
                 "(car zzz-k-never-interned-token-98765 \"zzz-k-never-interned-string-98765\")")))
    (should (memq 'car tokens))
    (should-not (intern-soft "zzz-k-never-interned-token-98765"))
    (should-not (intern-soft "zzz-k-never-interned-string-98765"))))

;;;; efrit.el commands and the dev scripts

(ert-deftest test-adversarial-K-version-command-prints-the-config-version ()
  "`M-x efrit-version' prints `efrit-version' from efrit-config, not a literal."
  (cl-letf (((symbol-function 'display-buffer) #'ignore)
            ((symbol-function 'efrit-common-get-api-key) (lambda (&rest _) nil)))
    (unwind-protect
        (progn
          (efrit-version)
          (with-current-buffer "*Efrit Version*"
            (should (string-match-p (concat "^Version: " (regexp-quote efrit-version) "$")
                                    (buffer-string)))))
      (when-let* ((b (get-buffer "*Efrit Version*"))) (kill-buffer b)))))

(ert-deftest test-adversarial-K-run-tests-command-loads-ert-suites-only ()
  "`M-x efrit-run-tests' loads the files under test/ that define an ERT
test; a script-style file (one starts a model turn at load) is skipped."
  (let* ((root (file-name-as-directory (make-temp-file "efrit-k-tests-" t)))
         (lisp (expand-file-name "lisp/" root))
         (tests (expand-file-name "test/" root))
         (loaded nil))
    (unwind-protect
        (progn
          (make-directory lisp t)
          (make-directory tests t)
          (with-temp-file (expand-file-name "efrit.el" lisp) (insert ";; placeholder\n"))
          (with-temp-file (expand-file-name "test-k-suite.el" tests)
            (insert "(ert-deftest k-suite () (should t))\n"))
          (with-temp-file (expand-file-name "test-k-script.el" tests)
            (insert ";; a live script\n(efrit-do-async \"fix everything\")\n"))
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (name &rest _) (and (equal name "efrit") (expand-file-name "efrit.el" lisp))))
                    ((symbol-function 'load)
                     (lambda (file &rest _) (push (file-name-nondirectory file) loaded) t))
                    ((symbol-function 'ert-run-tests-interactively) #'ignore)
                    ((symbol-function 'message) #'ignore))
            (efrit-run-tests))
          (should (equal '("test-k-suite.el") loaded)))
      (delete-directory root t))))

(ert-deftest test-adversarial-K-run-tests-script-is-inert-at-load ()
  "Loading lisp/dev/efrit-run-tests.el defines the runner and provides
the feature, in a live Emacs and in batch; only a call of
`efrit-run-tests-main' runs the suites."
  (let* ((file (expand-file-name "../dev/efrit-run-tests.el"
                                 (file-name-directory (locate-library "efrit-live"))))
         (called 0))
    (should (file-exists-p file))
    (advice-add 'efrit-run-tests-main :override (lambda (&rest _) (cl-incf called))
                '((name . test-k-main)))
    (unwind-protect
        (progn
          (let ((noninteractive nil)) (load file nil t))
          (should (= 0 called))
          (should (featurep 'efrit-run-tests))
          (should (fboundp 'efrit-run-tests--ert-file-p))
          (let ((noninteractive t)) (load file nil t))
          (should (= 0 called)))
      (advice-remove 'efrit-run-tests-main 'test-k-main))))

(provide 'test-adversarial-K)
;;; test-adversarial-K.el ends here
