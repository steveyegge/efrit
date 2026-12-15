;;; test-followup-I.el --- integration of the 0.37.0 follow-up batch -*- lexical-binding: t; -*-

;;; Commentary:

;; The cross-file pieces that joined the five follow-up batches (T, P,
;; C, S, K) into one release: the sandbox request carries the external
;; caller, the permissions listing reads project files without the
;; confirmation prompt, and `efrit-version' loads clean under the
;; top-level lint.  Throwaway directories only.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-settings)
(require 'efrit-sandbox)
(require 'efrit-sandbox-ui)
(require 'efrit-permissions-ui)
(require 'efrit-do-dispatch)
(require 'efrit-reload)

(defvar efrit-project-root)

(defmacro test-followup-i--with-project (&rest body)
  "BODY with a temp project ROOT, a temp data directory, and fresh stores."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-fi-root-" t)))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-fi-data-" t)))
          (efrit-project-root root)
          (default-directory root)
          (efrit-settings--cache (make-hash-table :test 'equal))
          (efrit-settings--declined nil)
          (efrit-settings--untrusted-warned nil)
          (efrit-settings-confirm-function nil)
          (efrit-sandbox-enabled t)
          (efrit-sandbox-default-project-grants '(read))
          (efrit-sandbox-request-function nil)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal))
          (efrit-limits--session (make-hash-table :test 'equal))
          (efrit-limits--once (make-hash-table :test 'equal))
          (efrit-review-enabled t)
          (efrit-review-classes '(write exec net))
          ;; the Emacs-does-it refusal has its own tests; the plain
          ;; program below (`true') must reach the grants
          (efrit-sandbox-shell-refuse-emacs-equivalents nil))
     (unwind-protect
         (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
           ,@body)
       (when (get-buffer efrit-permissions--buffer) (kill-buffer efrit-permissions--buffer))
       (ignore-errors (delete-directory root t))
       (ignore-errors (delete-directory efrit-data-directory t)))))

;;;; The external caller of a tool shows in the request

(ert-deftest test-followup-i-request-carries-the-external-origin-into-the-prompt-texts ()
  "A request created while `efrit-sandbox-request-origin' is bound (the
dispatcher binds it for `bin/efrit' and the MCP queue) carries the
caller; the menu header, the details text and the echo-area header name
it as an external agent, and a request of the model's shows no such
line."
  (test-followup-i--with-project
    (let* ((efrit-sandbox-request-origin "bin/efrit")
           (req (efrit-sandbox-request-create :cap 'elisp :target "(+ 1 2)" :tool "eval_sexp"
                                              :detail "(+ 1 2)")))
      (should (equal "bin/efrit" (efrit-sandbox-request-origin req)))
      (should (string-match-p "asked by bin/efrit, an external agent, not by the model"
                              (efrit-sandbox-ui--origin-line req)))
      (should (string-match-p "asked by bin/efrit" (efrit-sandbox-ui--details-text req)))
      (let ((efrit-sandbox-ui--request req) (efrit-sandbox-ui--details-shown nil))
        (should (string-match-p "asked by bin/efrit" (efrit-sandbox-ui--menu-description)))))
    (let ((req (efrit-sandbox-request-create :cap 'elisp :target "(+ 1 2)" :tool "eval_sexp"
                                             :detail "(+ 1 2)")))
      (should-not (efrit-sandbox-request-origin req))
      (should (equal "" (efrit-sandbox-ui--origin-line req)))
      (should-not (string-match-p "external agent" (efrit-sandbox-ui--details-text req))))))

(ert-deftest test-followup-i-out-of-loop-tool-call-binds-the-origin-for-its-requests ()
  "`efrit-do-execute-tool-as-turn' binds the origin around the call, so a
request the sandbox creates inside it names the caller, and nothing
outside the call sees the binding."
  (test-followup-i--with-project
    (let ((seen nil))
      (cl-letf (((symbol-function 'efrit-do--execute-tool)
                 (lambda (_item)
                   (push (efrit-sandbox-request-origin
                          (efrit-sandbox-request-create :cap 'read :target root :tool "read_file"))
                         seen)
                   nil))
                ((symbol-function 'efrit-publish) (lambda (&rest _) nil)))
        (efrit-do-execute-tool-as-turn "fi-test" "read_file" (make-hash-table :test 'equal) "mcp")
        (should (equal '("mcp") seen))
        (should-not efrit-sandbox-request-origin)))))

;;;; The permissions listing never opens the confirmation prompt

(ert-deftest test-followup-i-permissions-listing-reads-project-files-without-asking ()
  "A registered root whose settings.json changed since it was confirmed
is listed by `M-x efrit-permissions' without the confirmation prompt
opening from inside the refresh; the heading says the file is ignored,
and the read is not cached as empty (the next turn still asks)."
  (test-followup-i--with-project
    (let* ((file (efrit-settings-project-file root efrit-settings-file-name))
           (asked 0)
           (efrit-settings-confirm-function (lambda (&rest _) (cl-incf asked) t))
           (noninteractive nil))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert "{\"version\":1,\"review\":{\"enabled\":false}}"))
      (efrit-settings-trust-project root)
      (should (eq 'confirmed (efrit-settings-file-status root efrit-settings-file-name)))
      ;; a pull changes the file
      (with-temp-file file (insert "{\"version\":1,\"review\":{\"enabled\":true}}"))
      (efrit-settings-forget root)
      (should (eq 'unconfirmed (efrit-settings-file-status root efrit-settings-file-name)))
      (efrit-sandbox root)
      (should (= 0 asked))
      (with-current-buffer efrit-permissions--buffer
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (should (string-match-p "ignored until confirmed: settings.json unconfirmed" text))))
      ;; still unconfirmed and not cached: a read from a turn asks
      (should (eq 'unconfirmed (efrit-settings-file-status root efrit-settings-file-name)))
      (efrit-settings-get root "review")
      (should (= 1 asked)))))

;;;; The whole form rides on the request when the detail was cut

(ert-deftest test-followup-i-cut-eval-detail-carries-the-whole-form-to-the-prompt ()
  "A form longer than `efrit-sandbox-eval-detail-max-chars' reaches the
prompt with the cut text as its detail and the whole text as its input;
a short form carries no input (the detail is all of it).  Before the
check took INPUT, every request's input was nil and the prompt's edit
and details views had only the cut."
  (test-followup-i--with-project
    (require 'efrit-sandbox-eval)
    (let* ((efrit-sandbox-eval-detail-max-chars 40)
           (long-form `(list ,@(make-list 20 "a long string element")))
           (seen nil)
           (efrit-sandbox-request-function
            (lambda (req) (push (cons (efrit-sandbox-request-detail req)
                                      (efrit-sandbox-request-input req))
                                seen)
              nil)))
      (should-error (efrit-sandbox-eval-form long-form) :type 'efrit-sandbox-denied)
      (let ((detail (car (car seen))) (input (cdr (car seen))))
        (should (string-match-p "more chars\\]" detail))
        (should (stringp input))
        (should (> (length input) (length detail)))
        (should (string-prefix-p "(list" input))
        (should-not (string-match-p "more chars" input)))
      ;; a fresh turn: the standing no from the denial above stays with it
      (clrhash efrit-sandbox--turn-state)
      (should-error (efrit-sandbox-eval-form '(+ 1 2)) :type 'efrit-sandbox-denied)
      (should (equal "(+ 1 2)" (car (car seen))))
      (should-not (cdr (car seen))))))

;;;; A vouched external Emacs is asked about whatever the grants say

(ert-deftest test-followup-i-vouched-external-emacs-asks-under-a-shell-default-grant ()
  "The reviewer's \"emacs: testing\" vouch lets an external Emacs reach
the prompt; it must not let it run under a standing `shell' grant
\(the `auto' level's project default).  The line counts as an always-ask
line: the prompt opens with a shell grant in force, offers once only,
and with no prompt function the run is denied."
  (test-followup-i--with-project
    (require 'efrit-sandbox-eval)
    (efrit-sandbox-grant 'elisp t 'session)
    (efrit-sandbox-grant 'shell t 'session)
    (efrit-sandbox--turn-set :emacs-vouched "ERT run in a clean emacs -Q")
    (let* ((emacs (expand-file-name invocation-name invocation-directory))
           (form `(make-process :name "x" :command (list ,emacs "--batch" "--eval" "(kill-emacs 0)")))
           (seen nil)
           (efrit-sandbox-request-function
            (lambda (req) (push req seen) nil)))
      ;; a plain external program runs under the shell grant, no prompt
      (should (processp (efrit-sandbox-eval-form '(make-process :name "y" :command (list "true")))))
      (should (null seen))
      ;; the vouched Emacs asks, once only, with the reviewer's words
      (should-error (efrit-sandbox-eval-form form) :type 'efrit-sandbox-denied)
      (should (= 1 (length seen)))
      (should (efrit-sandbox-request-once-only-p (car seen)))
      (should (string-match-p "reviewer: an external Emacs for testing" (efrit-sandbox-request-detail (car seen))))
      ;; nothing leaked into the user's always-ask list
      (should-not efrit-sandbox-shell-ask-every-time-lines))
    ;; with nobody to ask: denied, not run
    (clrhash efrit-sandbox--turn-state)
    (efrit-sandbox--turn-set :emacs-vouched "ERT run in a clean emacs -Q")
    (let ((emacs (expand-file-name invocation-name invocation-directory))
          (efrit-sandbox-request-function nil))
      (should-error (efrit-sandbox-eval-form
                     `(make-process :name "x" :command (list ,emacs "--batch" "--eval" "(kill-emacs 0)")))
                    :type 'efrit-sandbox-denied))))

;;;; A caller's `signal' choice does not leak into nested prompts

(ert-deftest test-followup-i-prompt-busy-signal-does-not-reach-prompts-opened-inside-the-body ()
  "A tool that binds `efrit-prompt-when-busy' to `signal' gets the signal
for its own prompt; inside the prompt's body (a recursive edit where
another session's sentinel may open a prompt of its own) the variable
reads `wait' again, so a prompt that does not handle `efrit-prompt-busy'
waits as it always did."
  (require 'efrit-events)
  (let ((efrit-prompt--owner nil)
        (efrit-prompt--open nil)
        (efrit-prompt-policy-function nil)
        (efrit-current-session-id "fi-a")
        (inside nil))
    (let ((efrit-prompt-when-busy 'signal))
      (efrit-with-prompt-turn "test" nil
        (setq inside efrit-prompt-when-busy)))
    (should (eq 'wait inside))
    ;; and the signal still fires for the caller's own prompt when busy
    (let ((efrit-prompt--owner "fi-b") (efrit-prompt-when-busy 'signal))
      (should-error (efrit-with-prompt-turn "test" nil t) :type 'efrit-prompt-busy))))

;;;; Loaded code older than its source is named

(ert-deftest test-followup-i-stale-loaded-features-are-named-until-reloaded ()
  "`efrit-reload-stale-features' names a loaded efrit feature whose
source changed after it was loaded, and forgets it once the file loads
again.  A doctor button autoloaded from the new tree called the old
`efrit-settings-trust-project' with one argument too many; the doctor
now warns about that state up front."
  (let* ((dir (file-name-as-directory (make-temp-file "efrit-fi-stale-" t)))
         (file (expand-file-name "efrit-zz-stale-probe.el" dir))
         (feature 'efrit-zz-stale-probe))
    (unwind-protect
        (let ((efrit-reload--load-times nil)
              (efrit-reload--last-time nil))
          (with-temp-file file
            (insert "(provide 'efrit-zz-stale-probe)\n"))
          (load file nil t)
          (should (memq feature features))
          ;; loaded just now, source older: not stale
          (should-not (assq feature (efrit-reload-stale-features)))
          ;; the source changes after the load (the load was two
          ;; minutes ago, the edit is now)
          (setf (alist-get feature efrit-reload--load-times) (time-subtract (current-time) 120))
          (set-file-times file (current-time))
          (should (equal file (cdr (assq feature (efrit-reload-stale-features)))))
          ;; loading it again (what efrit-reload does) clears it
          (load file nil t)
          (should-not (assq feature (efrit-reload-stale-features))))
      (setq features (delq feature features))
      (setq efrit-reload--load-times (assq-delete-all feature efrit-reload--load-times))
      (delete-directory dir t))))

;;;; Every top-level form of the main file is at top level

(ert-deftest test-followup-i-main-file-has-no-nested-defvar ()
  "`lisp/efrit.el' keeps its `defvar' forms at top level: a `(defvar x)'
inside a `defun' failed `make compile' through the top-level lint."
  (let ((file (locate-library "efrit.el")))
    (should file)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let ((nested nil))
        (while (re-search-forward "^(defun " nil t)
          (let ((start (match-beginning 0)))
            (goto-char start)
            (forward-sexp)
            (let ((end (point)))
              (goto-char start)
              (while (re-search-forward "(defvar " end t)
                (push (line-number-at-pos) nested))
              (goto-char end))))
        (should (null nested))))))

(provide 'test-followup-I)

;;; test-followup-I.el ends here
