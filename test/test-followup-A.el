;;; test-followup-A.el --- the sandbox check: the rule order, pinned -*- lexical-binding: t; -*-

;;; Commentary:

;; `efrit-sandbox-check' decides in a fixed order: question turn, the
;; shell line Emacs does itself, the always-deny list, the remote
;; host policies, the grants, the expected requests, the reviewer's
;; vouch, the standing no, the two deferrals, the prompt.  These tests
;; pin that order with observable effects only (the signal, the
;; request it carries, the events, the prompt calls), so the split of
;; the one `cond' into rules (B9.26) could be checked against the
;; unchanged function first.  The last test reads the rule list.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sandbox)
(require 'efrit-sandbox-store)
(require 'efrit-grant-history)
(require 'efrit-review-confidence)
(require 'efrit-deferred)
(require 'efrit-events)

(defvar efrit-project-root)
(defvar efrit-prompt--owner)
(defvar efrit-prompt-turn-unattended)
(defvar efrit-prompt-session-policy-function)
(defvar efrit-deferred-supported)
(defvar efrit-deferred-enabled)

(defconst test-followup-a--event-types
  '(note sandbox-denied sandbox-deferred sandbox-reviewer-grant sandbox-grant)
  "The events a check can publish; every test records them.")

(defmacro test-followup-a--in-project (&rest body)
  "Run BODY with a temp project ROOT, a temp OUTSIDE directory and clean state.
EVENTS collects what the check publishes, newest first.  Prompts are
off (`efrit-sandbox-request-function' nil), nobody is unattended, no
other session's prompt is open, the loop cannot pause, and the
expected-request roots are empty so a path under the temporary
directory is unusual."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-fa-" t)))
          (outside (file-name-as-directory (make-temp-file "efrit-fa-out-" t)))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-fa-data-" t)))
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
          (efrit-sandbox-shell-refuse-emacs-equivalents nil)
          (efrit-sandbox-remote-hosts nil)
          (efrit-sandbox-remote-default '(:read ask :write once))
          (efrit-sandbox-target-buffer-function nil)
          (efrit-grant-history-enabled nil)
          (efrit-current-session-id nil)
          (efrit-prompt--owner nil)
          (efrit-prompt-turn-unattended nil)
          (efrit-prompt-session-policy-function nil)
          (efrit-deferred-supported nil)
          (efrit-deferred-enabled t)
          (events nil)
          (listener (lambda (e) (push e events))))
     (ignore outside events)
     (dolist (type test-followup-a--event-types) (efrit-subscribe type listener))
     (unwind-protect (progn ,@body)
       (dolist (type test-followup-a--event-types) (efrit-unsubscribe type listener))
       (delete-directory root t)
       (delete-directory outside t)
       (delete-directory efrit-data-directory t))))

(defun test-followup-a--denied-request (thunk)
  "The `efrit-sandbox-request' THUNK was denied with.  Fails when THUNK runs through."
  (cadr (should-error (funcall thunk) :type 'efrit-sandbox-denied)))

(defmacro test-followup-a--denied (&rest body)
  "The `efrit-sandbox-request' BODY was denied with.  Fails when BODY runs through."
  `(test-followup-a--denied-request (lambda () ,@body)))

(defun test-followup-a--events-of (events type)
  "The recorded EVENTS of TYPE, oldest first."
  (reverse (cl-remove-if-not (lambda (e) (eq (alist-get :type e) type)) events)))

(defun test-followup-a--note-p (events text)
  "Non-nil when a recorded note in EVENTS contains TEXT."
  (cl-some (lambda (e) (string-search text (or (alist-get :text e) "")))
           (test-followup-a--events-of events 'note)))

(defun test-followup-a--vouch (cap target &optional scope)
  "Put the reviewer's vouch for CAP on TARGET at SCOPE (default session) in the turn state."
  (efrit-sandbox--turn-set :reviewer-grants
                           (list (list :cap cap :target target :scope (or scope 'session)
                                       :confidence 0.98 :why "pinned"))))

;;;; The switch

(ert-deftest test-followup-a-pin-disabled-sandbox-checks-nothing ()
  "With `efrit-sandbox-enabled' nil every check is t: no prompt, no event."
  (test-followup-a--in-project
    (let ((efrit-sandbox-enabled nil)
          (efrit-sandbox-request-function (lambda (_req) (error "asked"))))
      (should (efrit-sandbox-check 'write "/nowhere/outside/x" "edit_file"))
      (should (efrit-sandbox-check 'shell "rm -rf /" "shell_exec"))
      (should (null events)))))

;;;; Rule 1: the question turn

(ert-deftest test-followup-a-pin-question-turn-refuses-before-any-grant ()
  "A question turn refuses write, shell and elisp before the grants are
read: a session grant that covers the target does not help, the user is
not asked, the detail says so, and a `sandbox-denied' event goes out.
A read on the same turn passes."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function (lambda (_req) (cl-incf asked) 'session)))
      (efrit-sandbox-grant 'write root 'session root)
      (efrit-sandbox-grant 'elisp t 'session root)
      (efrit-sandbox-grant 'shell t 'session root)
      (efrit-sandbox--turn-set :question t)
      (dolist (case `((write ,(expand-file-name "a.el" root) "edit_file")
                      (elisp t "eval_sexp")
                      (shell "make all" "shell_exec")))
        (let ((req (test-followup-a--denied (apply #'efrit-sandbox-check case))))
          (should (eq (car case) (efrit-sandbox-request-cap req)))
          (should (string-match-p "asked a question this turn" (efrit-sandbox-request-detail req)))
          (should-not (efrit-sandbox-request-asked req))))
      (should (= 3 (length (test-followup-a--events-of events 'sandbox-denied))))
      (should (= 0 asked))
      (should (efrit-sandbox-check 'read (expand-file-name "a.el" root) "read_file"))
      ;; the mark is per turn
      (efrit-sandbox-begin-turn)
      (efrit-sandbox-grant 'write root 'session root)
      (should (efrit-sandbox-check 'write (expand-file-name "a.el" root) "edit_file")))))

;;;; Rule 2: a shell line Emacs does itself

(ert-deftest test-followup-a-pin-emacs-does-it-refusal-beats-grants ()
  "With the refusal on, `cp a b' from shell_exec is refused before the
grants: a blanket shell grant does not let it through, no prompt opens,
the note names the command, the detail names the facility.  The same
line from eval_sexp, a line the user typed, and a line with a program
Emacs has no equivalent for all pass the rule."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function (lambda (_req) (cl-incf asked) 'session))
           (efrit-sandbox-shell-refuse-emacs-equivalents t))
      (efrit-sandbox-grant 'shell t 'session root)
      (dolist (tool '("shell_exec" "run_program"))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'shell "cp a b" tool))))
          (should (string-match-p "the shell is not needed for this: cp -> copy-file"
                                  (efrit-sandbox-request-detail req)))
          (should-not (efrit-sandbox-request-asked req))))
      (should (test-followup-a--note-p events "refused, Emacs does this (cp)"))
      (should (= 2 (length (test-followup-a--events-of events 'sandbox-denied))))
      (should (= 0 asked))
      ;; eval_sexp running a subprocess is Lisp calling a program
      (should (efrit-sandbox-check 'shell "cp a b" "eval_sexp"))
      ;; a program without an equivalent keeps the shell
      (should (efrit-sandbox-check 'shell "make all && cp a b" "shell_exec"))
      ;; the user asked for the line itself
      (efrit-sandbox-begin-turn "please run date for me")
      (efrit-sandbox-grant 'shell t 'session root)
      (should (efrit-sandbox-check 'shell "date" "shell_exec"))
      ;; off: the line goes to the grants like any other
      (let ((efrit-sandbox-shell-refuse-emacs-equivalents nil))
        (should (efrit-sandbox-check 'shell "cp a b" "shell_exec"))))))

;;;; Rule 3: the always-deny list

(ert-deftest test-followup-a-pin-always-deny-beats-grants-and-skips-shell ()
  "A path on `efrit-sandbox-always-deny' is refused before the grants
and without a prompt, with the detail \"can never be granted\".  A
shell line that merely contains such a path is not a path: the rule is
skipped for `shell' and the user is asked about the line."
  (test-followup-a--in-project
    (let* ((asked nil)
           (efrit-sandbox-request-function (lambda (req) (push req asked) nil))
           (secret (expand-file-name ".ssh/id_rsa" outside)))
      (efrit-sandbox-grant 'read outside 'session root)
      (efrit-sandbox-grant 'write outside 'session root)
      (dolist (cap '(read write))
        (let ((req (test-followup-a--denied (efrit-sandbox-check cap secret "read_file"))))
          (should (string-match-p "is protected and can never be granted"
                                  (efrit-sandbox-request-detail req)))
          (should-not (efrit-sandbox-request-asked req))))
      (should (null asked))
      ;; observed: the always-deny refusal publishes no `sandbox-denied'
      ;; event (every other refusal does); change the rule and this
      ;; line together
      (should (null (test-followup-a--events-of events 'sandbox-denied)))
      ;; shell: the same string reaches the prompt and the user's no counts as asked
      (let ((req (test-followup-a--denied
                  (efrit-sandbox-check 'shell (format "cat %s" secret) "shell_exec"))))
        (should (efrit-sandbox-request-asked req))
        (should-not (string-match-p "can never be granted" (or (efrit-sandbox-request-detail req) ""))))
      (should (= 1 (length asked))))))

(ert-deftest test-followup-a-pin-trust-store-write-is-always-denied ()
  "A write to efrit's project registry or under the confirmed copies is
refused without a prompt whatever the grants say; a read of the
registry is judged like any other file."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function (lambda (_req) (cl-incf asked) 'session))
           (registry (efrit-settings-registry-file))
           (copy (expand-file-name "abc.json"
                                   (expand-file-name efrit-settings-trusted-copies-directory
                                                     efrit-data-directory))))
      (efrit-sandbox-grant 'write efrit-data-directory 'session root)
      (dolist (file (list registry copy))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))))
          (should (string-match-p "can never be granted" (efrit-sandbox-request-detail req)))
          (should-not (efrit-sandbox-request-asked req))))
      (should (= 0 asked))
      (efrit-sandbox-grant 'read efrit-data-directory 'session root)
      (should (efrit-sandbox-check 'read registry "read_file")))))

;;;; Rules 4 and 5: remote host policies

(ert-deftest test-followup-a-pin-remote-policies-decide-before-grants-and-prompts ()
  "deny: refused without a prompt, before any grant, the detail names
the host.  allow: no grant, no prompt.  ask: the prompt, a session
answer sticks.  once: a session answer becomes a one-time grant.  A
shell line in a remote root whose write policy is deny is refused the
same way, blanket shell grant or not.  No host exists; nothing connects."
  (test-followup-a--in-project
    (require 'tramp)
    (let* ((asked nil) (answer 'session)
           (efrit-sandbox-request-function
            (lambda (req) (push (cons (efrit-sandbox-request-cap req) (efrit-sandbox-request-target req)) asked)
              answer))
           (efrit-sandbox-remote-hosts
            '(("open-box" . (:read allow :write ask))
              ("locked-box" . (:read deny :write deny))
              ("careful-box" . (:read ask :write once))))
           (open "/ssh:me@open-box:/srv/x.txt")
           (locked "/ssh:locked-box:/etc/hosts")
           (careful "/ssh:careful-box:/home/me/notes.txt"))
      (cl-letf (((symbol-function 'tramp-maybe-open-connection)
                 (lambda (vec &rest _) (error "sandbox tried to connect to %S" vec))))
        ;; deny beats a grant on the very directory
        (efrit-sandbox-grant 'read "/ssh:locked-box:/etc/" 'session root)
        (efrit-sandbox-grant 'write "/ssh:locked-box:/etc/" 'session root)
        (dolist (cap '(read write))
          (let ((req (test-followup-a--denied (efrit-sandbox-check cap locked "read_file"))))
            (should (string-match-p (format "%s access to host locked-box is denied" cap)
                                    (efrit-sandbox-request-detail req)))
            (should-not (efrit-sandbox-request-asked req))))
        (should (= 2 (length (test-followup-a--events-of events 'sandbox-denied))))
        (should (null asked))
        ;; allow: nothing asked, nothing granted
        (setq events nil)
        (should (efrit-sandbox-check 'read open "read_file"))
        (should (null asked))
        (should (null (test-followup-a--events-of events 'sandbox-grant)))
        ;; ask: the prompt offers the directory; session sticks
        (should (efrit-sandbox-check 'read careful "read_file"))
        (should (equal '(read . "/ssh:careful-box:/home/me/") (car asked)))
        (should (efrit-sandbox-check 'read "/ssh:careful-box:/home/me/other" "read_file"))
        (should (= 1 (length asked)))
        ;; once: session becomes once, the next write asks again
        (should (efrit-sandbox-check 'write careful "edit_file"))
        (should (= 2 (length asked)))
        (should (efrit-sandbox-check 'write careful "edit_file"))
        (should (= 3 (length asked)))
        ;; shell in a deny-write root: refused before the blanket grant
        (let ((efrit-project-root "/ssh:locked-box:/proj/"))
          (cl-letf (((symbol-function 'efrit-tool--get-project-root) (lambda () efrit-project-root)))
            (puthash "/ssh:locked-box:/proj/" t efrit-sandbox-store--loaded)
            (efrit-sandbox-grant 'shell t 'session "/ssh:locked-box:/proj/")
            (let ((req (test-followup-a--denied (efrit-sandbox-check 'shell "ls" "shell_exec"))))
              (should (string-match-p "shell commands on host locked-box are denied"
                                      (efrit-sandbox-request-detail req)))
              (should-not (efrit-sandbox-request-asked req)))
            (should (= 3 (length asked)))))))))

;;;; Rule 6 before 7 and 8: a grant settles it before expected or vouch

(ert-deftest test-followup-a-pin-granted-request-is-neither-noted-nor-vouched ()
  "A covered request returns t and nothing else: no \"allowed without
asking\" note although the user named the file, no grant recorded, and
the reviewer's vouch for it stays unconsumed."
  (test-followup-a--in-project
    (let* ((file (expand-file-name "notes.txt" outside))
           (canonical (efrit-sandbox-canonical file)))
      (efrit-sandbox-begin-turn (format "read %s" file))
      (efrit-sandbox-grant 'read outside 'session root)
      (setq events nil)
      (test-followup-a--vouch 'read canonical)
      (should (efrit-sandbox-check 'read file "read_file"))
      (should (null events))
      (should (efrit-sandbox--turn-get :reviewer-grants)))))

;;;; Rule 7: expected

(ert-deftest test-followup-a-pin-expected-request-is-granted-for-the-session-with-a-note ()
  "A file the user named this turn is expected: a session grant, the
note \"allowed without asking (named in your request)\", no prompt.
The vouch for the same file is not consumed (expected comes first).
The next turn, without the mention, asks."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function (lambda (_req) (cl-incf asked) nil))
           (file (expand-file-name "notes.txt" outside))
           (canonical (efrit-sandbox-canonical file)))
      (with-temp-file file (insert "x"))
      (efrit-sandbox-begin-turn (format "read %s" file))
      (test-followup-a--vouch 'read canonical)
      (should (efrit-sandbox-check 'read file "read_file"))
      (should (= 0 asked))
      (should (test-followup-a--note-p events "allowed without asking (named in your request)"))
      (should (test-followup-a--events-of events 'sandbox-grant))
      (should (efrit-sandbox--turn-get :reviewer-grants))
      (should (efrit-sandbox-allowed-p 'read file root))
      (efrit-sandbox-reset-session)
      (efrit-sandbox-begin-turn "something else")
      (test-followup-a--denied (efrit-sandbox-check 'read file "read_file"))
      (should (= 1 asked)))))

;;;; Rule 8: the reviewer's vouch

(ert-deftest test-followup-a-pin-reviewer-vouch-grants-the-judged-path-and-beats-the-standing-no ()
  "A vouch at the session scope grants the file (not the directory a
prompt would offer), says so in a note and a `sandbox-reviewer-grant'
event, asks nobody, and is consumed.  It comes after the grants and
before the standing no: a file the user refused earlier this turn is
still granted on a vouch.  A once vouch covers one request."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function (lambda (_req) (cl-incf asked) nil))
           (file (expand-file-name "sub/a.txt" outside))
           (sibling (expand-file-name "sub/b.txt" outside))
           (canonical (efrit-sandbox-canonical file)))
      (make-directory (file-name-directory file))
      (with-temp-file file (insert "a"))
      (with-temp-file sibling (insert "b"))
      ;; refused earlier this turn, then vouched: the vouch wins
      (efrit-sandbox--turn-set :refused (list (cons 'read canonical)))
      (test-followup-a--vouch 'read canonical)
      (should (efrit-sandbox-check 'read file "read_file"))
      (should (= 0 asked))
      (should-not (efrit-sandbox--turn-get :reviewer-grants))
      (should (test-followup-a--note-p events "allowed by the reviewer (0.98: pinned)"))
      (let ((ev (car (test-followup-a--events-of events 'sandbox-reviewer-grant))))
        (should ev)
        (should (equal canonical (alist-get :target ev))))
      (should (efrit-sandbox-allowed-p 'read file root))
      (should-not (efrit-sandbox-allowed-p 'read sibling root))
      ;; a once vouch: this request, then the prompt again
      (efrit-sandbox--turn-set :refused nil)
      (test-followup-a--vouch 'write canonical 'once)
      (should (efrit-sandbox-check 'write file "edit_file"))
      (should (= 0 asked))
      (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))
      (should (= 1 asked)))))

(ert-deftest test-followup-a-pin-reviewer-vouch-that-covers-nothing-falls-through-to-the-prompt ()
  "A session vouch on an always-ask shell line makes a session grant
that `efrit-sandbox-allowed-p' ignores (such a line takes only its own
once grant): the vouch is consumed, the note goes out, and the user is
asked all the same."
  (test-followup-a--in-project
    (let* ((asked nil)
           (efrit-sandbox-request-function (lambda (req) (push req asked) nil))
           (line "rm -rf /tmp/scratch"))
      (test-followup-a--vouch 'shell line 'session)
      (let ((req (test-followup-a--denied (efrit-sandbox-check 'shell line "shell_exec"))))
        (should (efrit-sandbox-request-asked req)))
      (should (= 1 (length asked)))
      (should-not (efrit-sandbox--turn-get :reviewer-grants))
      (should (test-followup-a--note-p events "allowed by the reviewer"))
      (should (test-followup-a--events-of events 'sandbox-grant)))))

;;;; Rule 9: the standing no for this request

(ert-deftest test-followup-a-pin-refused-request-is-not-asked-again-this-turn ()
  "A no at the prompt is remembered for (CAP . TARGET): the same request
is denied without a second prompt, the detail says so, `asked' stands,
and an event goes out.  It comes before the deferrals: unattended and
able to pause, the request is still denied, not deferred.  A no to one
eval form (target t) is not remembered.  The next turn asks again."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function (lambda (_req) (cl-incf asked) nil))
           (file (expand-file-name "a.txt" outside)))
      (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file" "first"))
      (should (= 1 asked))
      (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file" "second"))))
        (should (= 1 asked))
        (should (efrit-sandbox-request-asked req))
        (should (equal "second; the user refused this earlier in this turn and was not asked again"
                       (efrit-sandbox-request-detail req))))
      (should (= 2 (length (test-followup-a--events-of events 'sandbox-denied))))
      ;; before the deferrals
      (let ((efrit-prompt-turn-unattended t) (efrit-deferred-supported t))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))))
          (should-not (efrit-sandbox-request-deferred req))
          (should (efrit-sandbox-request-asked req))))
      (should (= 1 asked))
      ;; target t: every form asks
      (test-followup-a--denied (efrit-sandbox-check 'elisp t "eval_sexp"))
      (test-followup-a--denied (efrit-sandbox-check 'elisp t "eval_sexp"))
      (should (= 3 asked))
      (efrit-sandbox-begin-turn)
      (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))
      (should (= 4 asked)))))

;;;; Rule 10: nobody is here

(ert-deftest test-followup-a-pin-nobody-here-defers-only-with-a-prompt-and-a-loop-that-pauses ()
  "Unattended, with a prompt function and a loop that can pause, an
uncovered request is deferred for `away': the denial carries the
reason, the prompt is not called, a `sandbox-deferred' event names the
reason.  Without a prompt function, or with a loop that cannot pause,
or with the feature off, or under a standing N, it is denied instead."
  (test-followup-a--in-project
    (let* ((asked 0)
           (prompt (lambda (_req) (cl-incf asked) nil))
           (file (expand-file-name "a.txt" outside))
           (efrit-prompt-turn-unattended t))
      (efrit-deferred-take nil)
      ;; deferred
      (let ((efrit-sandbox-request-function prompt) (efrit-deferred-supported t))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file" "d"))))
          (should (eq 'away (efrit-sandbox-request-deferred req)))
          (should-not (efrit-sandbox-request-asked req))
          (should (string-match-p "nobody is here" (efrit-sandbox-denied-tool-result req))))
        (should (= 0 asked))
        (should (eq 'away (alist-get :why (car (test-followup-a--events-of events 'sandbox-deferred)))))
        (should (efrit-deferred-take nil)))
      ;; no prompt function at all (batch): a plain refusal by rule
      (let ((efrit-sandbox-request-function nil) (efrit-deferred-supported t))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))))
          (should-not (efrit-sandbox-request-deferred req))
          (should-not (efrit-sandbox-request-asked req))
          (should (string-match-p (regexp-quote efrit-sandbox-refused-by-rule)
                                  (efrit-sandbox-denied-tool-result req))))
        (should-not (efrit-deferred-take nil)))
      ;; a loop that cannot pause: the prompt is asked (and says no)
      (let ((efrit-sandbox-request-function prompt) (efrit-deferred-supported nil))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))))
          (should-not (efrit-sandbox-request-deferred req)))
        (should (= 1 asked)))
      ;; the feature off (a new turn: the no above would stand otherwise)
      (efrit-sandbox-begin-turn)
      (let ((efrit-sandbox-request-function prompt) (efrit-deferred-supported t) (efrit-deferred-enabled nil))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))))
          (should-not (efrit-sandbox-request-deferred req)))
        (should (= 2 asked)))
      ;; a standing N: denied, nobody asked, nothing kept
      (efrit-sandbox-begin-turn)
      (efrit-sandbox-deny-rest-of-turn)
      (let ((efrit-sandbox-request-function prompt) (efrit-deferred-supported t))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))))
          (should-not (efrit-sandbox-request-deferred req))
          (should (efrit-sandbox-request-asked req)))
        (should (= 2 asked))
        (should-not (efrit-deferred-take nil))))))

;;;; Rule 11: another session's prompt is open

(ert-deftest test-followup-a-pin-prompt-busy-defers-or-denies-and-spares-the-owner ()
  "With another session's prompt open: a loop that can pause defers for
`prompt-busy' without calling the prompt; a loop that cannot pause is
denied with the detail that says why; the owner's own request reaches
the prompt; a standing N denies without a prompt."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function (lambda (_req) (cl-incf asked) nil))
           (file (expand-file-name "a.txt" outside))
           (efrit-prompt--owner "A"))
      (efrit-deferred-take "B")
      (let ((efrit-current-session-id "B") (efrit-deferred-supported t))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file" "b"))))
          (should (eq 'prompt-busy (efrit-sandbox-request-deferred req)))
          (should (string-match-p "another session's prompt" (efrit-sandbox-denied-tool-result req))))
        (should (= 0 asked))
        (should (eq 'prompt-busy (alist-get :why (car (test-followup-a--events-of events 'sandbox-deferred)))))
        (should (eq 'prompt-busy (efrit-deferred-why (efrit-deferred-take "B")))))
      (let ((efrit-current-session-id "B") (efrit-deferred-supported nil))
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file" "b"))))
          (should-not (efrit-sandbox-request-deferred req))
          (should-not (efrit-sandbox-request-asked req))
          (should (equal "b; another session's prompt is open and this turn cannot pause until it closes, so the user was not asked"
                         (efrit-sandbox-request-detail req))))
        (should (= 0 asked))
        (should-not (efrit-deferred-take "B")))
      ;; the owner is not held
      (let ((efrit-current-session-id "A") (efrit-deferred-supported t))
        (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))
        (should (= 1 asked)))
      ;; a standing N for B
      (let ((efrit-current-session-id "B") (efrit-deferred-supported t))
        (efrit-sandbox-deny-rest-of-turn)
        (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))))
          (should-not (efrit-sandbox-request-deferred req))
          (should (efrit-sandbox-request-asked req)))
        (should (= 1 asked))))))

;;;; Rule 12: the prompt

(ert-deftest test-followup-a-pin-prompt-answers-once-session-project-nil-and-unknown ()
  "once: this request only.  session: sticks in memory, not on disk.
project: persisted.  nil: denied, `asked' set, the user's no recorded
for the turn.  Anything else the function returns is a denial too."
  (test-followup-a--in-project
    (let* ((answers nil)
           (efrit-sandbox-request-function (lambda (_req) (pop answers)))
           (a (expand-file-name "a" outside))
           (b (expand-file-name "b" outside))
           ;; in the root: the session grant on OUTSIDE (b's directory)
           ;; must not cover the file the no is about
           (c (expand-file-name "c" root)))
      (setq answers '(once))
      (should (efrit-sandbox-check 'write a "edit_file"))
      (should-not (efrit-sandbox-allowed-p 'write a root))
      (setq answers '(session))
      (should (efrit-sandbox-check 'write b "edit_file"))
      (should (efrit-sandbox-allowed-p 'write b root))
      (should-not (file-exists-p (efrit-sandbox-store-file root)))
      (setq answers '(project))
      (should (efrit-sandbox-check 'elisp t "eval_sexp"))
      (should (file-exists-p (efrit-sandbox-store-file root)))
      (setq answers '(nil))
      (let ((req (test-followup-a--denied (efrit-sandbox-check 'write c "edit_file"))))
        (should (efrit-sandbox-request-asked req))
        (should (string-match-p "The user declined" (efrit-sandbox-denied-tool-result req))))
      (should (member (cons 'write (efrit-sandbox-canonical c)) (efrit-sandbox--turn-get :refused)))
      ;; not a scope: denied, nothing granted (a new turn each, or the
      ;; first no would stand for the rest)
      (dolist (odd '(t allow "session" whatever))
        (efrit-sandbox-begin-turn)
        (setq answers (list odd))
        (test-followup-a--denied (efrit-sandbox-check 'shell "make" "shell_exec"))
        (should (null answers))
        (should-not (efrit-sandbox-allowed-p 'shell "make" root))))))

(ert-deftest test-followup-a-pin-once-grant-is-one-write-but-the-rest-of-the-turn-for-a-read ()
  "A once answer covers one write, one shell line or one eval; a once
read or host holds for the rest of the turn."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function (lambda (_req) (cl-incf asked) 'once))
           (file (expand-file-name "a" outside)))
      (with-temp-file file (insert "x"))
      (should (efrit-sandbox-check 'write file "edit_file"))
      (should (efrit-sandbox-check 'write file "edit_file"))
      (should (= 2 asked))
      (should (efrit-sandbox-check 'read file "read_file"))
      (should (efrit-sandbox-check 'read file "read_file"))
      (should (= 3 asked))
      (should (efrit-sandbox-check 'net '(host . "example.org") "fetch_url"))
      (should (efrit-sandbox-check 'net '(host . "api.example.org") "fetch_url"))
      (should (= 4 asked)))))

(ert-deftest test-followup-a-pin-standing-N-denies-the-turn-and-q-quits-it ()
  "N at the prompt: this and every later uncovered request this turn is
denied without a prompt, as the user's own no.  What is covered still
passes.  q: `quit' is signalled, the `sandbox-denied' event carries
`:abort', and the answer is consumed so the next request asks again."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function
            (lambda (_req) (cl-incf asked) (efrit-sandbox-deny-rest-of-turn) nil))
           (file (expand-file-name "a" outside)))
      (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))
      (let ((req (test-followup-a--denied (efrit-sandbox-check 'shell "make" "shell_exec"))))
        (should (efrit-sandbox-request-asked req)))
      (test-followup-a--denied (efrit-sandbox-check 'elisp t "eval_sexp"))
      (should (= 1 asked))
      (should (efrit-sandbox-check 'read (expand-file-name "a.el" root) "read_file"))
      (efrit-sandbox-begin-turn)
      (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))
      (should (= 2 asked)))
    (let* ((quits 1)
           (efrit-sandbox-request-function
            (lambda (_req) (when (> quits 0) (cl-decf quits) (efrit-sandbox-abort-turn)) nil))
           (file (expand-file-name "b" outside)))
      (efrit-sandbox-begin-turn)
      (setq events nil)
      (should (eq 'quit (condition-case nil
                            (progn (efrit-sandbox-check 'write file "edit_file") 'ran)
                          (quit 'quit))))
      (should (alist-get :abort (car (test-followup-a--events-of events 'sandbox-denied))))
      (should-not (efrit-sandbox-turn-answer))
      (should (eq 'denied (condition-case nil
                              (progn (efrit-sandbox-check 'write file "edit_file") 'ran)
                            (efrit-sandbox-denied 'denied)
                            (quit 'quit)))))))

(ert-deftest test-followup-a-pin-no-prompt-function-in-batch-denies-by-rule ()
  "With `efrit-sandbox-request-function' nil the check never falls back to
the UI prompt in a batch Emacs: refused by rule, `asked' nil.  In an
interactive Emacs a loaded UI prompt is the fallback."
  (test-followup-a--in-project
    (let* ((called 0)
           (file (expand-file-name "a" outside)))
      (cl-letf (((symbol-function 'efrit-sandbox-ui-prompt) (lambda (_req) (cl-incf called) 'session)))
        (let ((noninteractive t))
          (let ((req (test-followup-a--denied (efrit-sandbox-check 'write file "edit_file"))))
            (should-not (efrit-sandbox-request-asked req))
            (should (string-match-p (regexp-quote efrit-sandbox-refused-by-rule)
                                    (efrit-sandbox-denied-tool-result req))))
          (should (= 0 called)))
        (let ((noninteractive nil))
          (should (efrit-sandbox-check 'write file "edit_file"))
          (should (= 1 called)))))))

(ert-deftest test-followup-a-pin-edited-input-is-kept-for-the-tool-and-narrows-the-scope ()
  "An input edited at the prompt is handed to the tool once, and a
session or project answer on it becomes once: the grant would cover
the original line."
  (test-followup-a--in-project
    (let* ((asked 0)
           (efrit-sandbox-request-function
            (lambda (req) (cl-incf asked) (setf (efrit-sandbox-request-edited req) "make check") 'session)))
      (should (efrit-sandbox-check 'shell "make all" "shell_exec" "make all"))
      (should (equal "make check" (efrit-sandbox-take-edited-input "shell_exec")))
      (should-not (efrit-sandbox-take-edited-input "shell_exec"))
      (should-not (efrit-sandbox-allowed-p 'shell "make all" root))
      (should (efrit-sandbox-check 'shell "make all" "shell_exec" "make all"))
      (should (= 2 asked)))))

(ert-deftest test-followup-a-pin-grant-history-gets-the-request-target-not-the-widened-one ()
  "The answer is recorded against the canonical request target, not the
wider target the prompt offered; a blanket answer (target t) is recorded
as t; a no is recorded as nil; an abort records nothing."
  (test-followup-a--in-project
    (let* ((recorded nil)
           (answer 'session) (widen nil)
           (efrit-sandbox-request-function
            (lambda (req)
              (when widen (setf (efrit-sandbox-request-target req) t))
              (when (eq answer 'abort) (efrit-sandbox-abort-turn))
              (if (eq answer 'abort) nil answer)))
           (efrit-grant-history-enabled t)
           (file (expand-file-name "deep/a.txt" outside))
           (canonical (efrit-sandbox-canonical file)))
      (make-directory (file-name-directory file))
      (cl-letf (((symbol-function 'efrit-grant-history-record)
                 (lambda (cap target scope &rest _) (push (list cap target scope) recorded))))
        (should (efrit-sandbox-check 'write file "edit_file"))
        (should (equal (list 'write canonical 'session) (car recorded)))
        (should (equal (file-name-directory canonical)
                       (plist-get (car (gethash root efrit-sandbox--session-grants)) :target)))
        (efrit-sandbox-begin-turn)
        (setq widen t)
        (should (efrit-sandbox-check 'write (expand-file-name "b.txt" outside) "edit_file"))
        (should (equal (list 'write t 'session) (car recorded)))
        (setq widen nil answer nil)
        (test-followup-a--denied (efrit-sandbox-check 'shell "make" "shell_exec"))
        (should (equal (list 'shell "make" nil) (car recorded)))
        (setq answer 'abort)
        (efrit-sandbox-begin-turn)
        (should (eq 'quit (condition-case nil
                              (progn (efrit-sandbox-check 'shell "make" "shell_exec") 'ran)
                            (quit 'quit))))
        (should (= 3 (length recorded)))))))

;;;; The rules on their own

(ert-deftest test-followup-a-rules-answer-alone-with-a-verdict-or-nil ()
  "A rule is a function of an `efrit-sandbox-access' that returns an
`efrit-sandbox-verdict' or nil: the always-deny rule denies a read of a
protected path without the event and passes a shell line, the question
rule denies only on a question turn, the ask rule always asks."
  (test-followup-a--in-project
    (let* ((secret (expand-file-name ".ssh/id_rsa" outside))
           (read-access (efrit-sandbox-access-create
                         :cap 'read :target secret :canonical-target (efrit-sandbox-canonical secret)
                         :root root :tool "read_file"))
           (shell-access (efrit-sandbox-access-create
                          :cap 'shell :target (format "cat %s" secret)
                          :canonical-target (format "cat %s" secret) :root root :tool "shell_exec"))
           (verdict (efrit-sandbox--rule-always-denied read-access)))
      (should (efrit-sandbox-verdict-p verdict))
      (should (eq 'deny (efrit-sandbox-verdict-kind verdict)))
      (should (eq 'always-denied (efrit-sandbox-verdict-reason verdict)))
      (should-not (efrit-sandbox-verdict-event verdict))
      (should-not (efrit-sandbox-verdict-asked verdict))
      (should (string-match-p "can never be granted" (efrit-sandbox-verdict-detail verdict)))
      (should-not (efrit-sandbox--rule-always-denied shell-access))
      (should-not (efrit-sandbox--rule-question-turn read-access))
      (efrit-sandbox--turn-set :question t)
      (should-not (efrit-sandbox--rule-question-turn read-access))
      (should (eq 'deny (efrit-sandbox-verdict-kind (efrit-sandbox--rule-question-turn shell-access))))
      (should (eq 'ask (efrit-sandbox-verdict-kind (efrit-sandbox--rule-ask read-access))))
      ;; a verdict kind no rule returns is refused by the driver
      (let ((req (test-followup-a--denied
                  (efrit-sandbox--act-on-verdict
                   read-access (efrit-sandbox-verdict-create :kind 'maybe :reason 'test)))))
        (should-not (efrit-sandbox-request-asked req))
        (should (string-match-p "unknown verdict\\|answered maybe" (efrit-sandbox-request-detail req)))))))

;;;; The order itself

(ert-deftest test-followup-a-check-rule-order-is-the-policy ()
  "The driver's rule list is data: this is the order, and every entry is a function.
Any change to it is a policy change and must change this test."
  (should (equal efrit-sandbox-check-rules
                 '(efrit-sandbox--rule-question-turn
                   efrit-sandbox--rule-shell-emacs-does-it
                   efrit-sandbox--rule-always-denied
                   efrit-sandbox--rule-remote-shell-policy
                   efrit-sandbox--rule-remote-host-policy
                   efrit-sandbox--rule-granted
                   efrit-sandbox--rule-expected
                   efrit-sandbox--rule-reviewer-vouch
                   efrit-sandbox--rule-refused-this-turn
                   efrit-sandbox--rule-nobody-here
                   efrit-sandbox--rule-prompt-busy
                   efrit-sandbox--rule-ask)))
  (should (cl-every #'fboundp efrit-sandbox-check-rules)))

(provide 'test-followup-A)
;;; test-followup-A.el ends here
