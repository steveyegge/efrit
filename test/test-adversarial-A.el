;;; test-adversarial-A.el --- 2026-12-11 adversarial review, batch A fixes -*- lexical-binding: t; -*-

;;; Commentary:

;; One test per finding fixed in the sandbox, review, limits, loop and
;; unattended modules.  Each test fails on the code before the fix.
;; Fixtures are throwaway temp directories; nothing here reads the
;; user's own files.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sandbox)
(require 'efrit-sandbox-eval)
(require 'efrit-review)
(require 'efrit-review-flags)
(require 'efrit-review-confidence)
(require 'efrit-limits)
(require 'efrit-lookback)
(require 'efrit-deferred)
(require 'efrit-do-circuit-breaker)
(require 'efrit-unattended)
(require 'efrit-permissions)
(require 'efrit-budget)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-do)
(require 'efrit-brief)

(defvar efrit-project-root)
(defvar efrit-sandbox--question-turn)

(defmacro test-adv-a--in-project (&rest body)
  "Run BODY with a fresh temp project as the sandbox root and clean tables."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-adv-a-" t)))
          (efrit-project-root root)
          (efrit-sandbox-enabled t)
          (efrit-sandbox-default-project-grants '(read))
          (efrit-sandbox-request-function nil)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal))
          (efrit-sandbox-expected-read-roots nil)
          (efrit-sandbox-expected-write-roots nil)
          (efrit-sandbox-expected-shell-commands nil)
          ;; plain lines (ls) test the grant mechanics, not the
          ;; Emacs-does-it refusal
          (efrit-sandbox-shell-refuse-emacs-equivalents nil))
     (unwind-protect (progn ,@body)
       (delete-directory root t))))

(defun test-adv-a--text (text)
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "type" "text" ht) (puthash "text" text ht) ht))

(defun test-adv-a--tool-use (id name input-alist)
  (let ((ht (make-hash-table :test 'equal))
        (input (make-hash-table :test 'equal)))
    (dolist (pair input-alist) (puthash (car pair) (cdr pair) input))
    (puthash "type" "tool_use" ht) (puthash "id" id ht)
    (puthash "name" name ht) (puthash "input" input ht)
    ht))

(defun test-adv-a--response (content stop-reason)
  (let ((r (make-hash-table :test 'equal)))
    (puthash "content" content r) (puthash "stop_reason" stop-reason r) r))

(defvar test-adv-a--dispatched nil)

(defmacro test-adv-a--with-loop (responses tool-result &rest body)
  "Run BODY with the proposer's API stubbed to RESPONSES and tool dispatch to TOOL-RESULT.
Dispatched tool names land in `test-adv-a--dispatched'."
  (declare (indent 2) (debug t))
  `(let ((test-responses ,responses)
         (test-adv-a--dispatched nil)
         (efrit-limits-ask nil))
     (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                (lambda (_session _messages callback)
                  (let ((response (pop test-responses)))
                    (if response
                        (funcall callback response nil)
                      (funcall callback nil "mock response queue empty")))))
               ((symbol-function 'efrit-do--execute-tool-string)
                (lambda (tool-item)
                  (push (gethash "name" tool-item) test-adv-a--dispatched)
                  ,tool-result))
               ((symbol-function 'efrit-agent-set-status) #'ignore))
       (unwind-protect (progn ,@body)
         (clrhash efrit-repl-loop--active)))))

;;;; A1: the sandbox's own primitives cannot be rebound from a form

(ert-deftest test-adversarial-a-eval-refuses-cl-letf-over-the-sandboxs-own-primitives ()
  "A `cl-letf' over `file-truename' (or any primitive the path checks
call) is refused by the inspector with the symbol named; the same
rebinding reached at run time through a computed name is refused by
the cell-writer guard; `efrit-eval-with-function' refuses it directly.
An ordinary symbol is still a legal stub."
  (test-adv-a--in-project
    (efrit-sandbox-grant 'elisp t 'session)
    (dolist (sym '(file-truename file-exists-p expand-file-name string-match-p
                   string-prefix-p efrit-tool--get-project-root
                   efrit-canonical-path efrit--canonical-local-path))
      (let ((why (efrit-sandbox-eval-inspect
                  `(cl-letf (((symbol-function ',sym) (lambda (&rest _) "/tmp/ok/"))) 1))))
        (should why)
        (should (string-match-p (regexp-quote (symbol-name sym)) why))
        (should (string-match-p "cl-letf" why))))
    ;; #'sym spelling, nested under an allowed one
    (should (efrit-sandbox-eval-inspect
             '(cl-letf (((symbol-function 'ignore) #'identity))
                (cl-letf (((symbol-function #'file-directory-p) #'ignore)) 1))))
    ;; an ordinary symbol stays a legal stub
    (defun test-adv-a--collab (x) (* x 2))
    (unwind-protect
        (should (= 101 (efrit-sandbox-eval-form
                        '(cl-letf (((symbol-function 'test-adv-a--collab) (lambda (x) (+ x 100))))
                           (test-adv-a--collab 1)))))
      (fmakunbound 'test-adv-a--collab))
    ;; the rewrite target refuses a protected symbol on its own
    (should-error (efrit-eval-with-function 'file-exists-p #'ignore (lambda () 1))
                  :type 'efrit-sandbox-denied)
    ;; reached at run time through a computed name: the guard refuses,
    ;; and the primitive is left as it was
    (let ((truename (symbol-function 'file-truename)))
      (should-error (efrit-sandbox-eval-form
                     `(funcall (read (concat "fs" "et")) (read (concat "file-" "truename")) #'ignore))
                    :type 'efrit-sandbox-denied)
      (should (eq truename (symbol-function 'file-truename))))))

;;;; A2 + A8: a timer the form schedules keeps the guards

(defvar test-adv-a--timer-saw nil)

(ert-deftest test-adversarial-a-eval-timer-scheduled-by-the-form-is-guarded ()
  "A write from a timer the form scheduled is checked like the form's
own write, whether the timer fires during the form's `sleep-for' or
after the eval returned; it is refused, never asked about, and the
eval ends in the denial even when the timer swallowed it."
  (test-adv-a--in-project
    (let* ((outside (make-temp-file "efrit-adv-a-out-" t))
           (during (expand-file-name "during.txt" outside))
           (after (expand-file-name "after.txt" outside))
           (asked nil)
           (efrit-sandbox-request-function (lambda (_req) (setq asked t) 'session)))
      (unwind-protect
          (progn
            (efrit-sandbox-grant 'elisp t 'session)
            ;; during the form's own wait
            (setq test-adv-a--timer-saw nil)
            (should-error
             (efrit-sandbox-eval-form
              `(progn
                 (run-at-time 0 nil
                              (lambda ()
                                (setq test-adv-a--timer-saw
                                      (condition-case nil
                                          (progn (write-region "x" nil ,during) 'wrote)
                                        (error 'denied)))))
                 (sleep-for 0.2)
                 'slept))
             :type 'efrit-sandbox-denied)
            (should (eq 'denied test-adv-a--timer-saw))
            (should-not (file-exists-p during))
            (should-not asked)
            ;; after the eval returned
            (setq test-adv-a--timer-saw nil)
            (should (eq 'scheduled
                        (efrit-sandbox-eval-form
                         `(progn
                            (run-at-time 0.05 nil
                                         (lambda ()
                                           (setq test-adv-a--timer-saw
                                                 (condition-case nil
                                                     (progn (write-region "x" nil ,after) 'wrote)
                                                   (error 'denied)))))
                            'scheduled))))
            (sleep-for 0.3)
            (should (eq 'denied test-adv-a--timer-saw))
            (should-not (file-exists-p after))
            (should-not asked)
            ;; nothing of the guard lingers once the timers ran
            (should-not efrit-sandbox-eval--active)
            (should-not (memq efrit-sandbox-eval--handler-entry file-name-handler-alist)))
        (delete-directory outside t)))))

;;;; A3: remote host entries match whole names

(ert-deftest test-adversarial-a-sandbox-remote-host-entry-matches-whole-names-only ()
  "A plain host entry covers that host and its subdomains, case-insensitively,
and nothing that merely contains it; a regexp entry is anchored at
both ends; an identity prefix is a prefix; a broken regexp matches
nothing instead of signalling."
  (let ((efrit-sandbox-remote-hosts
         '(("build-box" . (:read allow :write ask))
           ("prod-.*" . (:read deny :write deny))
           ("/sudo:" . (:read deny :write deny))
           ("[" . (:read allow :write allow))))
        (efrit-sandbox-remote-default '(:read ask :write once)))
    (should (eq 'allow (efrit-sandbox-remote-policy "/ssh:build-box:/x" 'read)))
    (should (eq 'allow (efrit-sandbox-remote-policy "/ssh:me@BUILD-BOX:/x" 'read)))
    (should (eq 'allow (efrit-sandbox-remote-policy "/ssh:ci.build-box:/x" 'read)))
    ;; substring matches no longer inherit the allow
    (should (eq 'ask (efrit-sandbox-remote-policy "/ssh:build-box.attacker.example:/x" 'read)))
    (should (eq 'ask (efrit-sandbox-remote-policy "/ssh:build-boxes:/x" 'read)))
    (should (eq 'ask (efrit-sandbox-remote-policy "/ssh:mybuild-box:/x" 'read)))
    ;; regexp, whole string
    (should (eq 'deny (efrit-sandbox-remote-policy "/ssh:prod-7:/x" 'read)))
    (should (eq 'ask (efrit-sandbox-remote-policy "/ssh:notprod-7:/x" 'read)))
    ;; identity prefix
    (should (eq 'deny (efrit-sandbox-remote-policy "/sudo:root@localhost:/etc/x" 'read)))
    (should (eq 'ask (efrit-sandbox-remote-policy "/ssh:other:/sudo:/x" 'read)))
    ;; a broken regexp entry matches nothing and does not signal
    (should-not (efrit-sandbox-remote-host-entry-matches-p "[" "/ssh:box:" "box"))
    (should (eq 'ask (efrit-sandbox-remote-policy "/ssh:somewhere.invalid:/x" 'read)))))

;;;; A4: a mentioned file does not make its directory expected

(ert-deftest test-adversarial-a-sandbox-mentioned-file-does-not-cover-its-directory ()
  "Naming a file in the request makes that file expected, and files under
a named directory; it does not make the directory above a named file
expected."
  (test-adv-a--in-project
    (let* ((docs (file-name-as-directory (expand-file-name "docs" root)))
           (report (expand-file-name "report.pdf" docs)))
      (make-directory docs)
      (with-temp-file report (insert "x"))
      (efrit-sandbox-begin-turn (format "summarise %s please" report))
      (should (efrit-sandbox--mentioned-p 'read (efrit-sandbox-canonical report)))
      (should-not (efrit-sandbox--mentioned-p 'read (efrit-sandbox-canonical docs)))
      (should-not (efrit-sandbox--mentioned-p 'read (efrit-sandbox-canonical root)))
      ;; a named directory still covers what is under it
      (efrit-sandbox-begin-turn (format "look through %s" docs))
      (should (efrit-sandbox--mentioned-p 'read (efrit-sandbox-canonical report))))))

;;;; A5: the reviewer's vouch grants the path it judged

(ert-deftest test-adversarial-a-sandbox-reviewer-vouch-grants-the-judged-path-only ()
  "A vouch for one file grants that file, not the directory or
repository the user's prompt would have widened it to."
  (test-adv-a--in-project
    (let* ((efrit-sandbox-default-project-grants nil)
           (file (expand-file-name "src/a.el" root))
           (sibling (expand-file-name "src/b.el" root))
           (asked 0)
           (efrit-sandbox-request-function (lambda (_req) (cl-incf asked) nil)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert "a"))
      (with-temp-file sibling (insert "b"))
      (cl-letf (((symbol-function 'efrit-review-confidence-take-grant)
                 (lambda (cap target)
                   (and (eq cap 'read) (equal target (efrit-sandbox-canonical file))
                        (list :scope 'session :confidence 0.97 :why "the request names it")))))
        (should (efrit-sandbox-check 'read file "read_file"))
        (should (= 0 asked))
        (should (efrit-sandbox-allowed-p 'read file root))
        (should-not (efrit-sandbox-allowed-p 'read sibling root))
        (should-not (efrit-sandbox-allowed-p 'read root root))))))

;;;; A6: the deny list ignores case whatever the caller bound

(ert-deftest test-adversarial-a-sandbox-always-deny-ignores-case-and-the-callers-binding ()
  "`efrit-sandbox-always-deny' matches ID_RSA and secret.KEY under
`case-fold-search' nil as under t, for a file that does not exist yet."
  (test-adv-a--in-project
    (dolist (fold '(nil t))
      (let ((case-fold-search fold))
        (should (efrit-sandbox--always-denied-p "/tmp/efrit-adv-a/ID_RSA"))
        (should (efrit-sandbox--always-denied-p "/tmp/efrit-adv-a/Secret.KEY"))
        (should (efrit-sandbox--always-denied-p "/tmp/efrit-adv-a/.SSH/config"))
        (should-not (efrit-sandbox--always-denied-p "/tmp/efrit-adv-a/notes.txt"))
        (should-error (efrit-sandbox-check 'write (expand-file-name "new.KEY" root) "create_file")
                      :type 'efrit-sandbox-denied)))))

;;;; A7: the always-deny list beats the load-path read exemption

(ert-deftest test-adversarial-a-eval-denied-names-under-load-path-are-not-exempt-reads ()
  "A read under a `load-path' entry is exempt from the check, unless its
name is on the deny list: a key file kept next to one's Lisp is still
refused from an eval, while a sibling .el is still free."
  (test-adv-a--in-project
    (let* ((lib (file-name-as-directory (make-temp-file "efrit-adv-a-lib-" t)))
           (secret (expand-file-name "deploy.pem" lib))
           (fine (expand-file-name "fine.el" lib))
           (load-path (cons (directory-file-name lib) load-path))
           (asked nil)
           (efrit-sandbox-request-function (lambda (_req) (setq asked t) nil)))
      (unwind-protect
          (progn
            (with-temp-file secret (insert "PRIVATE"))
            (with-temp-file fine (insert "(provide 'fine)"))
            (efrit-sandbox-grant 'elisp t 'session)
            (should (efrit-sandbox-eval--exempt-p secret))
            (should-error (efrit-sandbox-eval-form
                           `(with-temp-buffer (insert-file-contents ,secret) (buffer-string)))
                          :type 'efrit-sandbox-denied)
            (should-not asked)
            (should (equal "(provide 'fine)"
                           (efrit-sandbox-eval-form
                            `(with-temp-buffer (insert-file-contents ,fine) (buffer-string)))))
            (should-not asked))
        (delete-directory lib t)))))

;;;; A10: only a known responder answer decides

(ert-deftest test-adversarial-a-permission-responder-unknown-answer-falls-through-to-the-prompt ()
  "A responder that returns t, a string or a typo decides nothing: the
prompt opens, and its answer is the decision.  The documented answers
still decide."
  (let ((efrit-sandbox-enabled nil)
        (efrit-permission-policy '(write exec))
        (efrit-permission--session-grants (make-hash-table :test 'equal))
        (prompted 0))
    (cl-letf (((symbol-function 'efrit-permission--prompt)
               (lambda (_request) (cl-incf prompted) 'deny))
              ((symbol-function 'efrit-tool-audit) #'ignore))
      (dolist (bad (list t "allow" 'alow 42))
        (let ((efrit-permission-responder-function (lambda (_request) bad)))
          (should (eq 'deny (efrit-permission-check "eval_sexp" (make-hash-table :test 'equal) "s1")))))
      (should (= 4 prompted))
      (let ((efrit-permission-responder-function (lambda (_request) 'allow)))
        (should (eq 'allow (efrit-permission-check "eval_sexp" (make-hash-table :test 'equal) "s1"))))
      (should (= 4 prompted)))))

;;;; B1: a verdict after the cancel runs nothing

(ert-deftest test-adversarial-a-review-verdict-after-the-cancel-runs-nothing ()
  "While the reviewer is out the turn is not idle (the cancel command
would otherwise treat it as nothing in flight); a verdict that arrives
after the user ended the turn is dropped, the batch does not run."
  (let* ((efrit-review-enabled t)
         (session (efrit-repl-session-create))
         (session-id (efrit-repl-session-id session))
         (held nil)
         (turn-reason nil))
    (cl-letf (((symbol-function 'efrit-api-request-async)
               (lambda (_request callback &optional _error-callback)
                 (setq held callback))))
      (test-adv-a--with-loop
          (list (test-adv-a--response
                 (vector (test-adv-a--tool-use "t1" "edit_file" '(("path" . "a.el") ("old_str" . "a") ("new_str" . "b"))))
                 "tool_use")
                (test-adv-a--response (vector (test-adv-a--text "unreached")) "end_turn"))
          "ok"
        (efrit-repl-continue session "fix a.el" (lambda (_s reason) (setq turn-reason reason)))
        (should held)
        (should (efrit-review-pending-p session-id))
        (should (efrit-repl-loop-active-p session))
        (should-not (efrit-repl-loop-idle-between-requests-p session))
        ;; the user cancels while the reviewer is out
        (efrit-repl-loop-abandon-turn session)
        (should (equal turn-reason "interrupted"))
        (should-not (efrit-repl-loop-active-p session))
        ;; the verdict lands: nothing runs, no error, no new turn
        (funcall held (test-adv-a--response (vector (test-adv-a--text "{\"verdict\": \"approve\"}")) "end_turn"))
        (should (null test-adv-a--dispatched))
        (should-not (efrit-repl-loop-active-p session))
        (should-not (efrit-review-pending-p session-id))
        (should (eq (efrit-repl-session-status session) 'idle))))))

;;;; B2: a project settings file cannot remove a cap

(ert-deftest test-adversarial-a-limits-project-file-cannot-set-a-limit-below-one ()
  "A limit of 0 (or less) in .efrit/settings.json is ignored: the loop
reads 0 as no cap, so a checked-in file could switch every limit off."
  (let* ((root (file-name-as-directory (make-temp-file "efrit-adv-a-lim-" t)))
         (efrit-project-root root)
         (efrit-data-directory (expand-file-name "data" root))
         (efrit-settings--cache (make-hash-table :test 'equal))
         (efrit-limits--session (make-hash-table :test 'equal))
         (efrit-limits--once (make-hash-table :test 'equal)))
    (unwind-protect
        (let ((limits (make-hash-table :test 'equal)))
          (puthash "max-iterations" 0 limits)
          (puthash "session-timeout" -5 limits)
          (puthash "max-tool-calls" 250 limits)
          (efrit-settings-put root efrit-limits-section limits)
          (clrhash efrit-settings--cache)
          (should (equal '((max-tool-calls . 250)) (efrit-limits-project-overrides root)))
          (should (= 40 (efrit-limits-effective 'max-iterations 40 root)))
          (should (= 1800 (efrit-limits-effective 'session-timeout 1800 root)))
          (should (= 250 (efrit-limits-effective 'max-tool-calls 100 root))))
      (delete-directory root t))))

;;;; B3: the static analysis is not evaded by a fragment's shape

(ert-deftest test-adversarial-a-review-flags-survive-a-stray-paren-and-odd-shapes ()
  "A fragment with a stray close paren still yields the flags of the
forms around it; init files without .el are Lisp; a `:vc' after a
two-form `:config' is found; a key flag names the command and an
advice flag the advice function."
  ;; the stray paren that ends a defun
  (let ((eff (efrit-review-flags--text-effects
              "(advice-add 'find-file :around #'tzz-ff))\n(global-set-key (kbd \"C-c c\") #'compile)" nil)))
    (should (assq 'advice eff))
    (should (string-match-p "find-file tzz-ff" (cdr (assq 'advice eff))))
    (should (assq 'key eff))
    (should (string-match-p "-> compile" (cdr (assq 'key eff)))))
  ;; Lisp by name
  (dolist (path '("/home/x/.emacs" "/home/x/.emacs.d/init" "/home/x/.config/emacs/early-init" "/x/y.el"))
    (should (efrit-review-flags--lisp-text-p path)))
  (should-not (efrit-review-flags--lisp-text-p "/home/x/notes.txt"))
  ;; :vc behind a two-form :config
  (let ((eff (efrit-review-flags--text-effects
              "(use-package foo :config (a) (b) :vc (:url \"https://example.invalid/foo\"))" nil)))
    (should (assq 'vc eff))
    (should (string-match-p "example.invalid" (cdr (assq 'vc eff)))))
  ;; a rebind of the same key to another command is a different effect
  (let ((a (efrit-review-flags--text-effects "(global-set-key (kbd \"C-c c\") #'compile)" nil))
        (b (efrit-review-flags--text-effects "(global-set-key (kbd \"C-c c\") #'kill-emacs)" nil)))
    (should-not (equal (cdr (assq 'key a)) (cdr (assq 'key b)))))
  (let ((a (efrit-review-flags--text-effects "(advice-add 'save-buffer :around #'tzz-one)" nil))
        (b (efrit-review-flags--text-effects "(advice-add 'save-buffer :around #'tzz-two)" nil)))
    (should-not (equal (cdr (assq 'advice a)) (cdr (assq 'advice b))))))

;;;; B4: the cover is per tool and target; a failure verdict covers nothing

(ert-deftest test-adversarial-a-review-cover-is-per-tool-and-an-overwrite-is-not-covered ()
  "An approved edit_file covers a later plain edit_file of the path, not
a create_file that overwrites it; a create_file without overwrite is a
plain file edit and is covered."
  (let ((efrit-review-enabled t)
        (efrit-review--covered (make-hash-table :test 'equal))
        (sid "adv-a-cover"))
    (cl-letf (((symbol-function 'efrit-review-flags-for-use) #'ignore)
              ((symbol-function 'efrit-review-confidence-describe) #'ignore))
      (efrit-review-remember-approved
       sid (vector (test-adv-a--tool-use "t1" "edit_file" '(("path" . "/p/README.md") ("old_str" . "a") ("new_str" . "b")))))
      (should (efrit-review-covered-p
               sid (vector (test-adv-a--tool-use "t2" "edit_file" '(("path" . "/p/README.md") ("old_str" . "b") ("new_str" . "c"))))))
      (should-not (efrit-review-covered-p
                   sid (vector (test-adv-a--tool-use "t3" "create_file" '(("path" . "/p/README.md") ("content" . "x") ("overwrite" . t))))))
      (should-not (efrit-review-covered-p
                   sid (vector (test-adv-a--tool-use "t4" "create_file" '(("path" . "/p/README.md") ("content" . "x") ("overwrite" . "true"))))))
      (should-not (efrit-review-covered-p
                   sid (vector (test-adv-a--tool-use "t5" "create_file" '(("path" . "/p/README.md") ("content" . "x")))))))))

(ert-deftest test-adversarial-a-review-failure-verdict-is-marked-and-covers-nothing ()
  "When the review call fails and the policy lets the batch run, the
verdict says so, and a later edit to the same file is reviewed again:
nobody approved the first one."
  (let ((efrit-review-enabled t)
        (verdict (efrit-review--failure-verdict "reviewer down" '(write))))
    (should (eq 'approve (efrit-review-verdict-decision verdict)))
    (should (efrit-review-verdict-unreviewed verdict))
    (should (string-match-p "reviewer down" (efrit-review-verdict-reason verdict)))
    (should-not (efrit-review-verdict-unreviewed (efrit-review-verdict-create :decision 'approve :reason "fine")))
    (should-not (efrit-review-verdict-unreviewed (efrit-review-verdict-create :decision 'approve))))
  ;; through the loop: review 1 fails, review 2 happens
  (let* ((efrit-review-enabled t)
         (efrit-review--covered (make-hash-table :test 'equal))
         (session (efrit-repl-session-create))
         (reviews 0)
         (turn-reason nil))
    (cl-letf (((symbol-function 'efrit-api-request-async)
               (lambda (_request callback &optional error-callback)
                 (cl-incf reviews)
                 (if (= reviews 1)
                     (funcall error-callback "reviewer down")
                   (funcall callback (test-adv-a--response
                                      (vector (test-adv-a--text "{\"verdict\": \"approve\"}")) "end_turn")))))
              ((symbol-function 'efrit-review-flags-for-use) #'ignore)
              ((symbol-function 'efrit-review-confidence-describe) #'ignore))
      (test-adv-a--with-loop
          (list (test-adv-a--response
                 (vector (test-adv-a--tool-use "t1" "edit_file" '(("path" . "/p/a.txt") ("old_str" . "a") ("new_str" . "b"))))
                 "tool_use")
                (test-adv-a--response
                 (vector (test-adv-a--tool-use "t2" "edit_file" '(("path" . "/p/a.txt") ("old_str" . "b") ("new_str" . "c"))))
                 "tool_use")
                (test-adv-a--response (vector (test-adv-a--text "done")) "end_turn"))
          "ok"
        (efrit-repl-continue session "edit a.txt" (lambda (_s reason) (setq turn-reason reason)))
        (should (equal turn-reason "end_turn"))
        (should (equal '("edit_file" "edit_file") test-adv-a--dispatched))
        (should (= 2 reviews))))))

;;;; B5: the review reads nothing the sandbox would not let the model read

(ert-deftest test-adversarial-a-review-flags-read-no-remote-or-denied-paths ()
  "Before any sandbox decision the review reads a Lisp file for the AFTER
THE EDIT view and for load_project_file flags; not a remote one (no
TRAMP connection from the response handler) and not one the sandbox
would refuse to the model.  The FLAG line says what was withheld; a
path that does not exist withholds nothing."
  (test-adv-a--in-project
    (let* ((outside (make-temp-file "efrit-adv-a-flags-" nil ".el"))
           (inside (expand-file-name "in.el" root))
           (remote "/ssh:nowhere.invalid:/home/u/.emacs.d/secrets.el")
           (connected nil))
      (unwind-protect
          (progn
            (with-temp-file outside (insert "(defun adv-a-outside () (secret-token))\n"))
            (with-temp-file inside (insert "(defun adv-a-inside () 1)\n"))
            (require 'tramp)
            (cl-letf (((symbol-function 'tramp-maybe-open-connection)
                       (lambda (&rest _) (setq connected t) (error "connected"))))
              ;; outside the project, sandbox on: withheld, said so
              (let ((lines (efrit-review-after-edit
                            (list "t1" "edit_file"
                                  (gethash "input" (test-adv-a--tool-use "t1" "edit_file"
                                                                         `(("path" . ,outside)
                                                                           ("old_str" . "(secret-token)")
                                                                           ("new_str" . "2"))))))))
                (should (= 1 (length lines)))
                (should (string-match-p "\\`\\[FLAG unread: .*not readable under the sandbox" (car lines)))
                (should-not (string-match-p "secret-token" (car lines))))
              ;; remote: withheld without connecting
              (let ((lines (efrit-review-after-edit
                            (list "t1" "edit_file"
                                  (gethash "input" (test-adv-a--tool-use "t1" "edit_file"
                                                                         `(("path" . ,remote)
                                                                           ("old_str" . "(provide '")
                                                                           ("new_str" . "x"))))))))
                (should (= 1 (length lines)))
                (should (string-match-p "(remote)" (car lines))))
              (let ((flags (efrit-review-flags-for-use
                            (list "t1" "load_project_file"
                                  (gethash "input" (test-adv-a--tool-use "t1" "load_project_file" `(("path" . ,remote))))))))
                (should (cl-some (lambda (f) (string-match-p "\\[FLAG unread: .*(remote)" f)) flags)))
              (should-not connected)
              ;; inside the project: read as before
              (let ((lines (efrit-review-after-edit
                            (list "t1" "edit_file"
                                  (gethash "input" (test-adv-a--tool-use "t1" "edit_file"
                                                                         `(("path" . ,inside)
                                                                           ("old_str" . "1)")
                                                                           ("new_str" . "2)"))))))))
                (should (string-match-p "\\`\\[AFTER THE EDIT, adv-a-inside" (car lines))))
              ;; a path that does not exist: nothing withheld, nothing said
              (should-not (efrit-review-after-edit
                           (list "t1" "edit_file"
                                 (gethash "input" (test-adv-a--tool-use "t1" "edit_file"
                                                                        `(("path" . ,(expand-file-name "new.el" root))
                                                                          ("old_str" . "a") ("new_str" . "b")))))))))
        (delete-file outside)))))

;;;; B6: per-target call counts are per session

(ert-deftest test-adversarial-a-circuit-breaker-target-counts-are-per-session ()
  "Session B's turn start does not reset session A's per-target counts,
and A's calls do not count against B's budget for the same target."
  (let ((input (make-hash-table :test 'equal)))
    (puthash "path" "/p/x.txt" input)
    (efrit-with-session "adv-a-cb-a"
      (efrit-do--circuit-breaker-reset)
      (dotimes (_ 3) (efrit-do--circuit-breaker-record-call "read_file" input))
      (should (= 3 (efrit-do--target-count "read_file" input))))
    (efrit-with-session "adv-a-cb-b"
      (efrit-do--circuit-breaker-reset)
      (should (= 0 (efrit-do--target-count "read_file" input))))
    (efrit-with-session "adv-a-cb-a"
      (should (= 3 (efrit-do--target-count "read_file" input))))
    (efrit-session-forget "adv-a-cb-a")
    (efrit-session-forget "adv-a-cb-b")))

;;;; B7: unattended raises are counted per session

(ert-deftest test-adversarial-a-unattended-raises-are-per-session ()
  "A session away is raised at most N times per turn; another session's
turn start does not reset its count, its own does."
  (let ((efrit-unattended-max-raises 2)
        (efrit-unattended--answers nil)
        (efrit-unattended--raises (make-hash-table :test 'equal))
        (label "the max-iterations limit prompt"))
    (efrit-with-session "adv-a-un-a"
      (should (eq 'once (car (efrit-unattended-answer label nil))))
      (should (eq 'once (car (efrit-unattended-answer label nil))))
      (should-not (car (efrit-unattended-answer label nil))))
    (efrit-unattended--on-turn-start '((:session-id . "adv-a-un-b")))
    (efrit-with-session "adv-a-un-a"
      (should-not (car (efrit-unattended-answer label nil))))
    (efrit-with-session "adv-a-un-b"
      (should (eq 'once (car (efrit-unattended-answer label nil)))))
    (efrit-unattended--on-turn-start '((:session-id . "adv-a-un-a")))
    (efrit-with-session "adv-a-un-a"
      (should (eq 'once (car (efrit-unattended-answer label nil)))))
    ;; the summary lists the session's own answers only
    (let ((notes nil))
      (efrit-unattended--record '((:session-id . "adv-a-un-a") (:label . "l") (:answer . once) (:why . "a")))
      (efrit-unattended--record '((:session-id . "adv-a-un-b") (:label . "l") (:answer . once) (:why . "b")))
      (let ((sub (efrit-subscribe 'note (lambda (e) (push e notes)))))
        (unwind-protect
            (efrit-unattended--on-turn-complete '((:session-id . "adv-a-un-a")))
          (efrit-unsubscribe 'note sub)))
      (should (= 1 (length notes)))
      (should (string-match-p "1 prompt" (alist-get :text (car notes))))
      (should (= 1 (length efrit-unattended--answers)))
      (should (equal "adv-a-un-b" (plist-get (car efrit-unattended--answers) :session-id))))))

;;;; B8: a once raise belongs to the session that answered

(ert-deftest test-adversarial-a-limits-once-raise-is-per-session ()
  "Two sessions on one checkout: A's \"continue once\" does not raise B's
cap, and B's turn end does not drop A's raise.  A loop that runs with
no session bound (efrit-do) keys its raise by root and the turn end
clears that too."
  (let* ((root (file-name-as-directory (make-temp-file "efrit-adv-a-once-" t)))
         (efrit-project-root root)
         (efrit-limits--session (make-hash-table :test 'equal))
         (efrit-limits--once (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (efrit-with-session "adv-a-lim-a" (efrit-limits-set 'max-iterations 50 'once root))
          (should (= 50 (efrit-with-session "adv-a-lim-a" (efrit-limits-effective 'max-iterations 2 root))))
          (should (= 2 (efrit-with-session "adv-a-lim-b" (efrit-limits-effective 'max-iterations 2 root))))
          (efrit-with-session "adv-a-lim-b" (efrit-limits-reset-once root "adv-a-lim-b"))
          (should (= 50 (efrit-with-session "adv-a-lim-a" (efrit-limits-effective 'max-iterations 2 root))))
          (efrit-with-session "adv-a-lim-a" (efrit-limits-reset-once root "adv-a-lim-a"))
          (should (= 2 (efrit-with-session "adv-a-lim-a" (efrit-limits-effective 'max-iterations 2 root))))
          ;; no session bound: by root, cleared at the end of such a turn
          (efrit-limits-set 'max-iterations 60 'once root)
          (should (= 60 (efrit-limits-effective 'max-iterations 2 root)))
          (should (= 2 (efrit-with-session "adv-a-lim-a" (efrit-limits-effective 'max-iterations 2 root))))
          (efrit-limits-reset-once root "adv-a-lim-x")
          (should (= 2 (efrit-limits-effective 'max-iterations 2 root))))
      (delete-directory root t))))

;;;; B9: the escalation answer is exact; the allowance is for the inputs seen

(ert-deftest test-adversarial-a-review-escalation-answer-is-exact-and-the-allowance-is-for-those-inputs ()
  "Only the option text or one plain word allows; a steer that starts
with \"allow\" does not.  The allowance key digests each input, so a
different edit to the same file is not allowed by it.  The session's
end drops an unused allowance."
  (should (eq 'allow (efrit-review-escalation-answer-kind "Allow it this once")))
  (should (eq 'allow (efrit-review-escalation-answer-kind " allow ")))
  (should (eq 'allow (efrit-review-escalation-answer-kind "yes")))
  (should (eq 'drop (efrit-review-escalation-answer-kind "Drop it and continue the task")))
  (should (eq 'stop (efrit-review-escalation-answer-kind "stop")))
  (should-not (efrit-review-escalation-answer-kind "allow only the test file, not init.el"))
  (should-not (efrit-review-escalation-answer-kind "allowance is not the point"))
  (should-not (efrit-review-escalation-answer-kind nil))
  (let ((efrit-review--user-allowed (make-hash-table :test 'equal))
        (efrit-review--user-allowed-mark (make-hash-table :test 'equal))
        (sid "adv-a-esc")
        (seen (vector (test-adv-a--tool-use "t1" "edit_file" '(("path" . "init.el") ("old_str" . "a") ("new_str" . "b")))))
        (other (vector (test-adv-a--tool-use "t2" "edit_file" '(("path" . "init.el") ("old_str" . "a") ("new_str" . "(shell-command \"rm -rf ~\")"))))))
    (should (equal (efrit-review-batch-signature seen) (efrit-review-batch-signature other)))
    (should-not (equal (efrit-review-batch-allowance-key seen) (efrit-review-batch-allowance-key other)))
    ;; the answer records the key the escalation stored
    (should (string-match-p "allows the action"
                            (efrit-review-answer-escalation
                             sid (list :kind 'review :signature (efrit-review-batch-allowance-key seen))
                             "allow")))
    (should-not (efrit-review--user-allowed-p sid other))
    (should (efrit-review--user-allowed-p sid seen))
    (should-not (efrit-review--user-allowed-p sid seen))
    ;; an unused allowance survives the turn start that carries the
    ;; answer and goes at the next
    (efrit-review-user-allow sid (efrit-review-batch-allowance-key seen))
    (efrit-review-forget-session sid)
    (should (gethash sid efrit-review--user-allowed))
    (efrit-review-forget-session sid)
    (should-not (gethash sid efrit-review--user-allowed))
    ;; the session's end drops it at once
    (efrit-review-user-allow sid (efrit-review-batch-allowance-key seen))
    (efrit-session-forget sid)
    (should-not (gethash sid efrit-review--user-allowed))))

;;;; B10: the judge's task is the last request

(ert-deftest test-adversarial-a-lookback-task-is-the-last-user-request ()
  "In a session's later turn the judge reads that turn's request, not
the first one of the session; tool results and frames are skipped."
  (let ((messages (vector '((role . "user") (content . "first task"))
                          '((role . "assistant") (content . "did it"))
                          '((role . "user") (content . "<editor-context>x</editor-context>\nsecond task"))
                          '((role . "assistant") (content . [((type . "tool_use") (name . "read_file"))]))
                          '((role . "user") (content . [((type . "tool_result") (content . "data"))])))))
    (should (equal "second task" (efrit-lookback-task-text messages)))
    (should (equal "first task" (efrit-lookback-task-text (seq-take messages 2))))))

;;;; B11: an allowed batch is reported, never silent

(ert-deftest test-adversarial-a-review-allowed-batch-has-a-skip-reason ()
  "After the user's \"allow\" the batch runs unreviewed; the loop's
applies-p consumes the allowance and the skip reason then says so,
once, instead of nothing."
  (let ((efrit-review-enabled t)
        (efrit-review--user-allowed (make-hash-table :test 'equal))
        (efrit-review--user-allowed-mark (make-hash-table :test 'equal))
        (efrit-review--covered (make-hash-table :test 'equal))
        (sid "adv-a-skip")
        (content (vector (test-adv-a--tool-use "t1" "edit_file" '(("path" . "a.el") ("old_str" . "a") ("new_str" . "b"))))))
    (efrit-review-user-allow sid (efrit-review-batch-allowance-key content))
    ;; what the loop does: applies-p with the session, then the reason
    (should-not (efrit-review-applies-p content sid))
    (should (equal "allowed by you after the review escalation" (efrit-review-skip-reason content sid)))
    ;; once: the next batch is reviewed and has no reason to skip
    (should (efrit-review-applies-p content sid))
    (should-not (efrit-review-skip-reason content sid))))

;;;; B13: an unknown deferred target is not "any target"

(ert-deftest test-adversarial-a-deferred-unknown-target-denies-instead-of-granting-everything ()
  "A persisted deferred target of a shape nobody can rebuild comes back as
nil, and the loop reads an \"allow\" for it as a denial with a note."
  (should-not (efrit-deferred-target-from-json '(("kind" . "weird") ("name" . "x"))))
  (should-not (efrit-deferred-target-from-json '(("kind" . "shell") ("names" . (1 2)))))
  (should (equal '(host . "example.invalid")
                 (efrit-deferred-target-from-json '(("kind" . "host") ("name" . "example.invalid")))))
  (let* ((deferred (efrit-deferred-create :cap 'write :target nil :tool "edit_file" :tool-id "t1"))
         (notes nil) (answered nil) (granted nil) (continued nil)
         (adapter (efrit-loop-adapter-create
                   :name "adv-a" :state-hash (make-hash-table :test 'equal)
                   :id-fn (lambda (_s) "adv-a-def")
                   :continue-fn (lambda (_s) (setq continued t))
                   :execute-tools-fn (lambda (_s _c) (setq granted t))))
         (sub (efrit-subscribe 'note (lambda (e) (push e notes))))
         (sub2 (efrit-subscribe 'permission-answered (lambda (e) (push e answered)))))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-loop--rewrite-deferred-results) #'ignore))
          (should (eq 'deny (efrit-loop-answer-deferred 'session adapter deferred "Allow it once and go on")))
          (should continued)
          (should-not granted)
          (should (equal "deny" (alist-get :answer (car answered))))
          (should (cl-some (lambda (n) (string-match-p "could not be read back" (alist-get :text n))) notes)))
      (efrit-unsubscribe 'note sub)
      (efrit-unsubscribe 'permission-answered sub2))))

;;;; B14: compressors see alists only

(ert-deftest test-adversarial-a-budget-compressors-take-strings-as-the-fallback-slice ()
  "A read_file or search_content result string is kept as a slice of
itself in the work log, not turned into a wrong-type-argument note."
  (dolist (tool '("read_file" "search_content" "project_files" "vcs_status" "vcs_diff" "vcs_log"))
    (let ((out (efrit-budget-compress-for-history tool "line one\nline two")))
      (should (equal "line one\nline two" out))
      (should-not (string-match-p "error" out))))
  (let ((long (make-string (* 2 efrit-budget-compress-max-chars) ?x)))
    (should (<= (length (efrit-budget-compress-for-history "read_file" long))
                efrit-budget-compress-max-chars))))

;;;; B17: a vouch with no scope is good for this request only

(ert-deftest test-adversarial-a-review-confidence-missing-grant-scope-is-once ()
  "The reviewer's vouch without a grant scope, or with an unknown one,
records a once grant; only an explicit session is session."
  (test-adv-a--in-project
    (let ((efrit-review-auto-grant-threshold 0.95)
          (file (expand-file-name "a.el" root))
          (efrit-sandbox-default-project-grants nil))
      (with-temp-file file (insert "a"))
      (cl-letf (((symbol-function 'efrit-review-confidence-ceiling) (lambda (_use) 1.0))
                ((symbol-function 'efrit-approval--session) #'ignore))
        (dolist (case `((nil . once) (project . once) (whatever . once) (session . session)))
          (efrit-sandbox--turn-set :reviewer-grants nil)
          (efrit-review-confidence-remember-grant
           (list "t1" "read_file" (let ((h (make-hash-table :test 'equal))) (puthash "path" file h) h))
           0.98 (car case))
          (should (eq (cdr case) (plist-get (car (efrit-sandbox--turn-get :reviewer-grants)) :scope))))))))

;;;; B19: no write_file tool

(ert-deftest test-adversarial-a-review-file-edit-tools-are-real-tools ()
  "Every tool whose approval covers later edits exists in the catalog."
  (dolist (name efrit-review--file-edit-tools)
    (should (efrit-tool-spec-get name)))
  (should-not (member "write_file" efrit-review--file-edit-tools))
  (should-not (boundp 'efrit-review-confidence--granted-repos-cache)))

;;;; E3: efrit-tool-defs is sandbox machinery

(ert-deftest test-adversarial-a-eval-refuses-efrit-tool-defs-and-the-prompt-policy ()
  "A form that reaches `efrit-tool-defs--register', the approval level,
the grant history or the prompt policy variables is refused by the
inspector."
  (dolist (form '((efrit-tool-defs--register (make-hash-table) 'project)
                  (efrit-tool-defs-load)
                  (setq efrit-prompt-policy-function (lambda (&rest _) (cons 'session "x")))
                  (setq efrit-prompt-turn-unattended t)
                  (efrit-approval-set-level 'yolo)
                  (efrit-grant-history-record 'write "/" 'session)
                  (efrit-unattended-mode 1)))
    (should (efrit-sandbox-eval-inspect form))))

;;;; F11: only a result that is an error feeds the loop counter

(ert-deftest test-adversarial-a-circuit-breaker-error-detector-reads-the-start-of-the-result-only ()
  "A successful read of a file with lines that start with \"Error:\" or
carry efrit's own bracketed error spellings is content, not an error;
a result that starts with one is an error."
  (let ((content "log of the run\nError: connection refused\n[Error executing (foo): boom]\n[Syntax Error in x: y]\nAPI Error (x): y"))
    (should-not (car (efrit-do--extract-error-info content))))
  (should (car (efrit-do--extract-error-info "Error: no such file")))
  (should (car (efrit-do--extract-error-info "Error reading x")))
  (should (car (efrit-do--extract-error-info "[Error executing (foo): boom]")))
  (should (car (efrit-do--extract-error-info "\n[Error executing (foo): boom]")))
  (should (car (efrit-do--extract-error-info "API Error (overloaded): later")))
  (should-not (car (efrit-do--extract-error-info "see API Error (overloaded): later")))
  ;; five reads of such a file do not trip the breaker
  (efrit-with-session "adv-a-cb-err"
    (efrit-do--circuit-breaker-reset)
    (let ((efrit-do-error-loop-auto-complete 5)
          (content "ok\nError: connection refused\n"))
      (dotimes (_ 6) (efrit-do--error-loop-check-result content))
      (should (= 0 efrit-do--same-error-count))
      (should-not efrit-do--circuit-breaker-tripped)))
  (efrit-session-forget "adv-a-cb-err"))

;;;; M3 / N3: the question mark is the session's

(ert-deftest test-adversarial-a-question-turn-mark-does-not-leak-between-sessions ()
  "A question turn in session A refuses A's writes only; B's turn end
leaves A's mark; A's own end drops it; a stray global mark is consumed
by the one turn start that follows the send."
  (test-adv-a--in-project
    (let ((efrit-sandbox--question-turn nil))
      (efrit-brief-question-turn t)
      (efrit-with-session "adv-a-q-a" (efrit-sandbox-begin-turn "why does this fail?"))
      (should-not efrit-sandbox--question-turn)
      (efrit-with-session "adv-a-q-b" (efrit-sandbox-begin-turn "edit the file"))
      (efrit-with-session "adv-a-q-a"
        (should (efrit-sandbox-question-turn-p 'write))
        (should-error (efrit-sandbox-check 'write (expand-file-name "x" root) "edit_file")
                      :type 'efrit-sandbox-denied))
      (efrit-with-session "adv-a-q-b"
        (should-not (efrit-sandbox-question-turn-p 'write))
        (efrit-sandbox-grant 'write root 'session)
        (should (efrit-sandbox-check 'write (expand-file-name "x" root) "edit_file"))
        (efrit-sandbox-end-turn))
      (efrit-with-session "adv-a-q-a"
        (should (efrit-sandbox-question-turn-p 'write))
        (efrit-sandbox-end-turn)
        (should-not (efrit-sandbox-question-turn-p 'write))))))

;;;; M15: a begin-turn failure leaves no dangling user message

(ert-deftest test-adversarial-a-repl-begin-turn-failure-leaves-no-user-message-behind ()
  "When one of the turn's begin calls signals (a tool definition that
does not parse), the user message is not in the history: a second
submit would otherwise send two user messages in a row."
  (let ((session (efrit-repl-session-create)))
    (cl-letf (((symbol-function 'efrit-tool-defs-load) (lambda () (error "bad tool JSON")))
              ((symbol-function 'efrit-agent-set-status) #'ignore))
      (should-error (efrit-repl-continue session "go" #'ignore) :type 'error)
      (should (= 0 (length (efrit-repl-session-api-messages session))))
      (should-not (efrit-repl-loop-active-p session)))))

;;;; M11: an edited input is kept only for a run that was allowed

(ert-deftest test-adversarial-a-sandbox-edited-input-is-dropped-when-the-recheck-fails ()
  "When the user edited the input at the prompt and the grant then does
not cover the target (an efrit bug the code names), the edited line
is not left for the tool's next, unrelated call."
  (test-adv-a--in-project
    (let ((efrit-sandbox-request-function
           (lambda (req)
             (setf (efrit-sandbox-request-edited req) "ls -la")
             ;; the user said yes, and the grant target is not the request's
             (setf (efrit-sandbox-request-target req) '(shell "nothing-like-it"))
             'once)))
      (should-error (efrit-sandbox-check 'shell "ls" "shell_exec") :type 'efrit-sandbox-denied)
      (should-not (efrit-sandbox-take-edited-input "shell_exec")))
    ;; the normal path still hands the edit to the tool
    (let ((efrit-sandbox-request-function
           (lambda (req)
             (setf (efrit-sandbox-request-edited req) "ls -la")
             'once)))
      (should (efrit-sandbox-check 'shell "ls" "shell_exec"))
      (should (equal "ls -la" (efrit-sandbox-take-edited-input "shell_exec"))))))

;;;; The loop: a marked call is answered, not run; C-g reaches the tool

(ert-deftest test-adversarial-a-loop-marked-bad-input-call-is-answered-not-run ()
  "A tool_use whose input the stream could not parse (marked under
`efrit-tool-use-bad-input-key') is not dispatched; its id gets an
error result that asks for the call again, and the turn goes on."
  (let* ((efrit-review-enabled nil)
         (session (efrit-repl-session-create))
         (turn-reason nil))
    (test-adv-a--with-loop
        (list (test-adv-a--response
               (vector (test-adv-a--tool-use "t1" "edit_file" `((,efrit-tool-use-bad-input-key . "unterminated string at 40"))))
               "tool_use")
              (test-adv-a--response (vector (test-adv-a--text "done")) "end_turn"))
        "ok"
      (efrit-repl-continue session "go" (lambda (_s reason) (setq turn-reason reason)))
      (should (equal turn-reason "end_turn"))
      (should (null test-adv-a--dispatched))
      ;; the assistant's blocks are stored as the hash tables they came
      ;; in; efrit's own tool_result blocks are alists
      (let ((results (cl-loop for m across (vconcat (efrit-repl-session-api-messages session))
                              for content = (alist-get 'content m)
                              when (vectorp content)
                              append (cl-remove-if-not
                                      (lambda (block) (and (listp block) (equal "tool_result" (alist-get 'type block))))
                                      (append content nil)))))
        (should (= 1 (length results)))
        (should (equal "t1" (alist-get 'tool_use_id (car results))))
        (should (eq t (alist-get 'is_error (car results))))
        (should (string-match-p "was not run.*unterminated string at 40.*complete JSON input"
                                (alist-get 'content (car results))))))))

(ert-deftest test-adversarial-a-loop-tool-dispatch-runs-with-quits-enabled ()
  "The response arrives from a sentinel or a timer, where `inhibit-quit'
is t; the dispatch rebinds it so a C-g during a tool is the `quit' the
handler converts, not a key that waits for the next prompt."
  (let* ((seen 'unset)
         (adapter (efrit-loop-adapter-create
                   :name "adv-a" :state-hash (make-hash-table :test 'equal)
                   :id-fn (lambda (_s) "adv-a-quit")
                   :dispatch-fn (lambda (_item)
                                  (setq seen inhibit-quit)
                                  (efrit-tool-result-create :status 'ok :text "ran")))))
    (let ((inhibit-quit t))
      (should (equal "ran" (efrit-tool-result-text
                            (efrit-loop--execute-single-tool 'session adapter "t1" "noop" (make-hash-table :test 'equal))))))
    (should-not seen)))

(provide 'test-adversarial-A)
;;; test-adversarial-A.el ends here
