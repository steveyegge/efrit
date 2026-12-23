;;; efrit-limits.el --- Per-project loop limits, raised on request -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; The iteration cap (`efrit-repl-loop-max-iterations',
;; `efrit-do-async-max-iterations') exists to stop a runaway loop.  A
;; long refactor is not a runaway loop, but it hits the same cap, and
;; until now the turn ended with "iteration limit" and the work was
;; lost mid-flight.
;;
;; Now, when a session reaches its cap, the loop asks:
;;
;;   continue this turn (N more calls, once)
;;   raise the limit for this Emacs session
;;   raise it for this project (saved)
;;   stop here
;;
;; Session and project overrides are kept here, per project root, and
;; the loop reads the *effective* limit through `efrit-limits-effective'
;; so both loops and any future cap share one mechanism.  Project
;; overrides persist as JSON in <project>/.efrit/settings.json,
;; beside the sandbox's grants and with the same reasoning: data, not
;; code, validated on load, written 0600.
;;
;; The prompt is a transient menu when one can be shown (same
;; recursive-edit pattern as efrit-sandbox-ui), an echo-area choice
;; otherwise; with no way to ask (batch, or `efrit-limits-ask' nil)
;; the answer is "stop", which is the old behaviour.

;;; Code:

(require 'cl-lib)
(require 'eieio)   ; `oref' on the open transient
(defvar transient--prefix)
(eieio-declare-slots command)
(require 'efrit-log)
(require 'efrit-settings)
(require 'efrit-events)
(require 'efrit-approval)

(defvar transient-post-exit-hook)
(declare-function efrit-limits-menu "efrit-limits")
(declare-function efrit-show-preview "efrit-ui-helpers")

(defgroup efrit-limits nil
  "Loop limits and how they are raised."
  :group 'efrit
  :prefix "efrit-limits-")

(defcustom efrit-limits-ask t
  "When non-nil, hitting an iteration cap asks whether to continue.
nil restores the old behaviour: the turn ends at the cap."
  :type 'boolean
  :group 'efrit-limits)

(defcustom efrit-limits-continue-step 50
  "How many more API calls \"continue once\" allows before asking again."
  :type 'integer
  :group 'efrit-limits)

(defcustom efrit-limits-reviewer-raise-levels '(verify auto YOLO)
  "Approval levels at which the reviewer decides a raise of a call limit.
When a session at one of these levels reaches the limit of API calls
or of tool calls for one turn, no question opens.  The model writes a look-back that
says what is done, what is left and how many more calls it asks for
\(efrit-lookback).  The reviewer's model reads the task, the facts
that efrit counted and the look-back, and lets the turn go on or ends
it there.  It can let one turn go on `efrit-lookback-max-continues'
times.  After that the limit asks the user.

The default leaves the question to level manual.  Remove a level to
get the question back there.  nil asks at every level."
  :type '(set (const manual) (const verify) (const auto) (const YOLO))
  :group 'efrit-limits)

(defcustom efrit-limits-time-auto-raise-levels '(verify auto YOLO)
  "Approval levels at which the working-seconds limit is raised without asking.
When a session at one of these levels reaches `efrit-session-timeout',
the turn continues for one more step, as the menu's \"continue\" answer
does, and a note in the transcript says so.  The raise is not counted:
a turn that keeps working is raised each time it reaches the limit.
The caps on API calls and on tool calls still ask, and they are the
ones that stop a turn that loops.

The default leaves the question to level manual, where every step is
watched.  Remove a level to get the question back there; nil asks at
every level.  The raise replaces a question that would open: with
`efrit-limits-ask' nil, or in batch, the turn ends at the limit as
before."
  :type '(set (const manual) (const verify) (const auto) (const YOLO))
  :group 'efrit-limits)

(defconst efrit-limits-section "limits"
  "The section of the project settings file this module owns.")

(defconst efrit-limits-known
  '(max-iterations max-tool-calls session-timeout)
  "Limit names this module manages.  A name maps to an integer.
`max-iterations' is API calls per turn (the loop engine);
`max-tool-calls' is tool calls per turn (the circuit breaker);
`session-timeout' is working seconds per turn.  A name missing here
is dropped when the project file is read: until 0.22.2 a project
raise of the time limit was saved and never used.")

;;; State
;;
;; Overrides are keyed by (root . name): root -> alist of (name . value).

(defvar efrit-limits--session (make-hash-table :test 'equal)
  "Project root -> alist of session overrides.")

(defvar efrit-limits--once (make-hash-table :test 'equal)
  "(owner . name) -> one-shot raised value that applies until the next reset.
OWNER is the session id when the raise happens as a session's code,
else the project root (`efrit-limits--once-owner').  A \"continue
once\" answer sets it; `efrit-limits-reset-once' clears it at the end
of that session's turn.  Keyed by root alone, two agent buffers on
one checkout shared each other's raises and whichever finished first
dropped the other's.")

(defvar efrit-current-session-id)

(defun efrit-limits--once-owner (root)
  "What a one-shot raise under ROOT is keyed on: the current session, else ROOT."
  (or (bound-and-true-p efrit-current-session-id) root))

(defun efrit-limits-project-root ()
  "The project root overrides are keyed on."
  (efrit-settings-project-root))

;;; Persistence (the \"limits\" section of the project settings file)

(defun efrit-limits-file (root)
  "Path of ROOT's settings file."
  (efrit-settings-file root))

(defun efrit-limits-project-overrides (root)
  "The valid project overrides for ROOT as an alist (NAME . INTEGER).
Unknown names and values that are not integers of at least 1 are
ignored: the loop and the circuit breaker read a cap of 0 as no cap,
so a checked-in settings file could remove every limit for whoever
opens the checkout.  A file can raise a limit;
it cannot switch one off."
  (let ((limits (efrit-settings-get root efrit-limits-section)) (out nil))
    (when (hash-table-p limits)
      (maphash (lambda (k v)
                 (let ((name (and (stringp k) (intern k))))
                   (if (and (memq name efrit-limits-known) (integerp v) (>= v 1))
                       (push (cons name v) out)
                     (when (memq name efrit-limits-known)
                       (efrit-log 'warn "limits: ignoring %s = %S in %s (a limit is an integer of at least 1)"
                                  name v (efrit-limits-file root))))))
               limits))
    out))

(defun efrit-limits--save-project (root overrides)
  "Write OVERRIDES (alist) as ROOT's limits section; an empty alist removes it."
  (efrit-settings-put root efrit-limits-section
                      (when overrides
                        (let ((h (make-hash-table :test 'equal)))
                          (dolist (c overrides) (puthash (symbol-name (car c)) (cdr c) h))
                          h))))

;;; Lookup and set

(defun efrit-limits-effective (name default &optional root)
  "The limit NAME in force for ROOT: once > session > project > DEFAULT.
DEFAULT is the customization value the caller would otherwise use."
  (let ((root (or root (efrit-limits-project-root))))
    (or (gethash (cons (efrit-limits--once-owner root) name) efrit-limits--once)
        (alist-get name (gethash root efrit-limits--session))
        (alist-get name (efrit-limits-project-overrides root))
        default)))

(defun efrit-limits-hard-cap (cap &optional root)
  "CAP, or the `max-tool-calls' limit in force for ROOT when that limit is higher.
CAP is a count of tool calls at which a turn stops with no question.
The limit in force is a raise (once, session, project), else the
default of the session's approval level (`efrit-limits-level-default').
The limit prompt shows that limit only, so CAP moves with it: a turn
must not end at a cap that the prompt does not show.  A limit below
CAP leaves CAP.  No limit at the level (0) means no cap.  A CAP of 0
means no cap and stays 0."
  (let ((limit (efrit-limits-effective
                'max-tool-calls (car (efrit-limits-level-default 'max-tool-calls)) root)))
    (cond ((<= cap 0) cap)
          ((null limit) cap)
          ((<= limit 0) 0)
          (t (max cap limit)))))

(defun efrit-limits-set (name value scope &optional root)
  "Set limit NAME to VALUE at SCOPE (`once', `session', `project') for ROOT.
A VALUE of nil at `session' or `project' scope removes that override."
  (let ((root (or root (efrit-limits-project-root))))
    (pcase scope
      ('once (puthash (cons (efrit-limits--once-owner root) name) value efrit-limits--once))
      ('session
       (if value
           (setf (alist-get name (gethash root efrit-limits--session)) value)
         (setf (alist-get name (gethash root efrit-limits--session) nil t) nil)))
      ('project
       (let ((overrides (efrit-limits-project-overrides root)))
         (if value
             (setf (alist-get name overrides) value)
           (setf (alist-get name overrides nil t) nil))
         (efrit-limits--save-project root overrides)))
      (_ (error "Unknown limit scope %S" scope)))
    (efrit-log 'info "limits: %s = %s (%s) for %s" name value scope root)
    value))

(defun efrit-limits-reset-once (&optional root session-id)
  "Drop one-shot raises.  Call at the end of a turn.
With neither argument, every raise.  Otherwise the raises made as
SESSION-ID's code (default: the current session's) and, when no
session is bound now, the raises made under ROOT with none bound: a
loop that runs outside any session (efrit-do) sets and clears them
the same way.  Another session's raises stand."
  (if (not (or root session-id))
      (clrhash efrit-limits--once)
    (let* ((current (bound-and-true-p efrit-current-session-id))
           (owners (delq nil (list (or session-id current) (and (not current) root)))))
      (maphash (lambda (k _) (when (member (car k) owners) (remhash k efrit-limits--once)))
               efrit-limits--once))))

(defun efrit-limits-reset-session ()
  "Forget session overrides and one-shot raises for every project."
  (interactive)
  (clrhash efrit-limits--session)
  (clrhash efrit-limits--once))

;;; Asking

(defface efrit-limits-heading
  '((t :inherit warning :weight bold))
  "Face of the limit prompt's first line."
  :group 'efrit-limits)

(defface efrit-limits-number
  '((t :inherit font-lock-constant-face :weight bold))
  "Face of the numbers in the limit prompt."
  :group 'efrit-limits)

(defface efrit-limits-dim
  '((t :inherit shadow))
  "Face of explanatory text in the limit prompt."
  :group 'efrit-limits)

(defvar efrit-limits--answer 'pending)
(defvar efrit-limits--depth nil)
(defvar efrit-limits--context nil
  "Plist (:name :current :step :root) for the open prompt.
:step is adjustable from the menu with + and -.")

(defun efrit-limits--choose (answer)
  (setq efrit-limits--answer answer))

(defun efrit-limits--exit-recursive-edit ()
  "Leave the wait once a key answered; a menu that merely closed comes back.
Same rule as the sandbox prompt: nothing but the user decides."
  (when (and efrit-limits--depth (= (recursion-depth) efrit-limits--depth))
    (if (eq efrit-limits--answer 'pending)
        (run-at-time 0.2 nil
                     (lambda ()
                       (when (and (eq efrit-limits--answer 'pending)
                                  efrit-limits--depth
                                  (= (recursion-depth) efrit-limits--depth))
                         (efrit-log 'info "limits: prompt closed without an answer; reopening")
                         (ignore-errors (call-interactively #'efrit-limits-menu)))))
      (exit-recursive-edit))))

(defun efrit-limits--unit (name)
  "What limit NAME counts, for the prompt."
  (pcase name
    ('max-iterations "API calls")
    ('max-tool-calls "tool calls")
    ('session-timeout "working seconds")
    (_ (symbol-name name))))

(defun efrit-limits--variable (name)
  "The customization variable behind limit NAME, for the prompt."
  (pcase name
    ('max-iterations 'efrit-repl-loop-max-iterations)
    ('max-tool-calls 'efrit-do-max-tool-calls-per-session)
    ('session-timeout 'efrit-session-timeout)
    (_ nil)))

(defvar efrit-do-max-tool-calls-by-level)

(defcustom efrit-limits-max-iterations-by-level '((verify . 1000) (auto . 1000) (YOLO . 5000))
  "API calls per turn for a session at an approval level: (LEVEL . CALLS).
A session at a LEVEL listed here has CALLS as its limit in place of
the plain option of its loop (`efrit-repl-loop-max-iterations').  A
session at another level, and code that runs outside any session, keep
the plain option.

The default leaves level manual at the plain option: every step is
watched there.  At the other levels a long task reaches the plain
limit in normal work, and then the limit question interrupts it.
Lower CALLS for a level when turns there loop for a long time before
they stop.

A limit raised for the session or saved for the project replaces
CALLS, a lower one too (`efrit-limits-effective').  CALLS of 0 means
no limit at that level."
  :type '(alist :key-type (choice (const manual) (const verify) (const auto) (const YOLO))
                :value-type integer)
  :group 'efrit-limits)

(defun efrit-limits-level-default (name)
  "The default of limit NAME at the approval level of the session that runs now.
Returns (VALUE . VARIABLE), or nil when the level has no value of its
own for NAME.  VARIABLE is the user option that lists the levels:
`efrit-do-max-tool-calls-by-level' for `max-tool-calls',
`efrit-limits-max-iterations-by-level' for `max-iterations'.  Code
that runs outside any session has no level and gets nil, as in
`efrit-limits-auto-raise-p'."
  (let* ((variable (pcase name
                     ('max-tool-calls 'efrit-do-max-tool-calls-by-level)
                     ('max-iterations 'efrit-limits-max-iterations-by-level)))
         (value (and variable (boundp variable)
                     (efrit-approval--session)
                     (alist-get (efrit-approval-level) (symbol-value variable)))))
    (and value (cons value variable))))

(defun efrit-limits-default (name)
  "The default of limit NAME for the code that runs now: (VALUE . VARIABLE).
VARIABLE is the user option that VALUE comes from.  VALUE is nil when
the library of that option is not loaded.

The defaults of `max-tool-calls' and `max-iterations' depend on the
approval level of the session (`efrit-limits-level-default')."
  (or (efrit-limits-level-default name)
      (let ((variable (efrit-limits--variable name)))
        (cons (and variable (boundp variable) (symbol-value variable)) variable))))

(defun efrit-limits--why (name)
  "One sentence on what limit NAME protects against."
  (pcase name
    ('max-iterations "It stops a turn that keeps calling the model without finishing.")
    ('max-tool-calls "It stops a turn that keeps running tools without finishing.")
    ('session-timeout "It stops a turn that has run for a long time without finishing (time waiting on you does not count).")
    (_ "It stops a runaway turn.")))

(defun efrit-limits--default-step (name)
  "How much a \"continue once\" raises limit NAME by."
  (pcase name
    ('session-timeout 1800)
    (_ efrit-limits-continue-step)))

(defun efrit-limits--num (n)
  (propertize (format "%d" n) 'face 'efrit-limits-number))

(defun efrit-limits--step () (plist-get efrit-limits--context :step))
(defun efrit-limits--current () (plist-get efrit-limits--context :current))
(defun efrit-limits--name () (plist-get efrit-limits--context :name))

(defun efrit-limits--raised ()
  "The new limit a session/project raise sets: current plus the step, rounded up to the step."
  (let ((n (+ (efrit-limits--current) (efrit-limits--step)))
        (unit (if (eq (efrit-limits--name) 'session-timeout) (efrit-limits--step) 50)))
    (* unit (ceiling n (float unit)))))

(defvar efrit-limits--details-shown nil
  "Non-nil while the menu shows the limits table; toggled by ?.")

(defun efrit-limits--menu-description ()
  "Heading: what happened, why the limit exists, where it is set."
  (let* ((c efrit-limits--context)
         (name (plist-get c :name))
         (var (cdr (efrit-limits-default name)))
         (root (abbreviate-file-name (directory-file-name (plist-get c :root)))))
    (concat
     (propertize (format "Efrit reached %s %s this turn — the limit for %s%s"
                         (efrit-limits--num (plist-get c :current))
                         (efrit-limits--unit name) root
                         (let ((limit (plist-get c :limit)))
                           (if (and limit (/= limit (plist-get c :current)))
                               (format " is %s" (efrit-limits--num limit))
                             "")))
                 'face 'efrit-limits-heading)
     "\n  "
     (propertize (efrit-limits--why name) 'face 'efrit-limits-dim)
     (when var
       (concat "  " (propertize (format "(%s)" var) 'face 'efrit-limits-dim)))
     (when efrit-limits--details-shown
       (concat "\n\n"
               (mapconcat (lambda (l) (concat "  " l))
                          (split-string (efrit-limits--details-text) "\n") "\n")))
     "\n")))


(defun efrit-limits--label-continue ()
  (format "continue for %s more %s, then ask again"
          (efrit-limits--num (efrit-limits--step)) (efrit-limits--unit (efrit-limits--name))))
(defun efrit-limits--label-session ()
  (format "raise to %s until Emacs exits" (efrit-limits--num (efrit-limits--raised))))
(defun efrit-limits--label-project ()
  (format "raise to %s for this project %s"
          (efrit-limits--num (efrit-limits--raised))
          (propertize (format "(saved in %s)"
                              (abbreviate-file-name
                               (efrit-limits-file (plist-get efrit-limits--context :root))))
                      'face 'efrit-limits-dim)))
(defun efrit-limits--label-step ()
  (format "step: %s" (efrit-limits--num (efrit-limits--step))))

(defun efrit-limits--adjust-step (delta)
  "Change the step by DELTA (a count) inside the open menu."
  (let ((new (max 10 (+ (efrit-limits--step) delta))))
    (setq efrit-limits--context (plist-put efrit-limits--context :step new))))

(defun efrit-limits--details-text ()
  "The limits in force for this project and where they come from, as text."
  (let* ((root (plist-get efrit-limits--context :root))
         (file (efrit-limits-file root))
         (project (efrit-limits-project-overrides root)))
    (concat
     (format "Project:  %s\nSettings: %s%s\n\n" (abbreviate-file-name root)
             (abbreviate-file-name file)
             (if (file-exists-p file) "" "  (not written yet)"))
     (mapconcat
      (lambda (name)
        (format "%-16s default %-5s session %-5s project %-5s once %s"
                name
                (or (car (efrit-limits-default name)) "-")
                (or (alist-get name (gethash root efrit-limits--session)) "-")
                (or (alist-get name project) "-")
                (or (gethash (cons (efrit-limits--once-owner root) name) efrit-limits--once) "-")))
      efrit-limits-known "\n")
     "\n\nA raise never lowers a limit; M-x efrit-limits-reset-session forgets session raises.")))

(defun efrit-limits--toggle-label ()
  (if efrit-limits--details-shown "hide limits in force" "show limits in force"))

(defun efrit-limits-toggle-details ()
  "Show the limits table in the menu, or hide it again."
  (interactive)
  (setq efrit-limits--details-shown (not efrit-limits--details-shown)))

(defun efrit-limits-yank-details ()
  "Copy the limits table to the kill ring."
  (interactive)
  (kill-new (efrit-limits--details-text))
  (message "Limits copied to the kill ring"))

(defun efrit-limits--show-details ()
  "Open the limits table in a popup buffer (`q' closes it)."
  (interactive)
  (require 'efrit-ui-helpers)
  (efrit-show-preview "*efrit-limits*" (efrit-limits--details-text)))

(defun efrit-limits--define-menu ()
  (when (require 'transient nil t)
    (unless (fboundp 'efrit-limits-menu)
      (eval
       '(transient-define-prefix efrit-limits-menu ()
          "Continue past a per-turn limit?"
          [:description efrit-limits--menu-description
           ["Continue"
            ("c" (lambda () (interactive) (efrit-limits--choose 'once))
             :description efrit-limits--label-continue)
            ("s" (lambda () (interactive) (efrit-limits--choose 'session))
             :description efrit-limits--label-session)
            ("p" (lambda () (interactive) (efrit-limits--choose 'project))
             :description efrit-limits--label-project)]
           ["Stop"
            ("n" "stop here; the conversation stays open, nothing is lost"
             (lambda () (interactive) (efrit-limits--choose nil)))]
           ["Adjust"
            ("+" (lambda () (interactive) (efrit-limits--adjust-step 50))
             :description efrit-limits--label-step :transient t)
            ("-" "smaller step" (lambda () (interactive) (efrit-limits--adjust-step -50))
             :transient t)
            ("?" efrit-limits-toggle-details :description efrit-limits--toggle-label :transient t)
            ("y" "yank limits to the kill ring" efrit-limits-yank-details :transient t)
            ("b" "open limits in a buffer" efrit-limits--show-details :transient t)]])
       t))
    (fboundp 'efrit-limits-menu)))

(defun efrit-limits--hide-details ()
  (when-let* ((buf (get-buffer "*efrit-limits*"))
              (win (get-buffer-window buf t)))
    (ignore-errors (quit-window nil win))))

(declare-function transient--emergency-exit "transient")

(defun efrit-limits--remote-options ()
  "The answers a watching Emacs may give: (VALUE . LABEL), as the menu's c/s/p/n."
  (list (cons 'once (efrit-limits--label-continue))
        (cons 'session (efrit-limits--label-session))
        (cons 'project (efrit-limits--label-project))
        (cons 'no "stop here; the conversation stays open")))

(defun efrit-limits--answer-remotely (answer)
  "Apply ANSWER from `efrit-limits--remote-options' as its key would, then close the menu."
  (efrit-limits--choose (if (eq answer 'no) nil answer))
  (if (and (bound-and-true-p transient--prefix)
           (eq (oref transient--prefix command) 'efrit-limits-menu))
      (transient--emergency-exit 'efrit-sync)
    (efrit-limits--exit-recursive-edit)))

(defun efrit-limits--ask-with-menu ()
  (setq efrit-limits--answer 'pending
        efrit-limits--details-shown nil)
  (efrit-prompt-register-answerer #'efrit-limits--answer-remotely (efrit-limits--remote-options)
                                  'limits (efrit-limits--details-text))
  (let ((efrit-limits--depth (1+ (recursion-depth))))
    (unwind-protect
        (progn
          (add-hook 'transient-post-exit-hook #'efrit-limits--exit-recursive-edit)
          (run-at-time 0 nil (lambda () (call-interactively #'efrit-limits-menu)))
          (condition-case nil (recursive-edit) (quit nil)))
      (remove-hook 'transient-post-exit-hook #'efrit-limits--exit-recursive-edit)
      (efrit-limits--hide-details)))
  (if (eq efrit-limits--answer 'pending) nil efrit-limits--answer))

(defun efrit-limits--ask-in-echo-area ()
  "Fallback when no menu can be shown (terminal without transient)."
  (pcase (read-char-choice
          (format "%s reached %d %s.  [c]ontinue %d more  [s]ession %d  [p]roject %d  [n]o "
                  "Efrit" (efrit-limits--current) (efrit-limits--unit (efrit-limits--name))
                  (efrit-limits--step) (efrit-limits--raised) (efrit-limits--raised))
          '(?c ?s ?p ?n))
    (?c 'once) (?s 'session) (?p 'project) (_ nil)))

(defun efrit-limits--note (text face)
  "Publish TEXT in FACE as a transcript note (the agent buffer shows it)."
  (efrit-publish 'note `((:text . ,(concat "⏱ " text)) (:face . ,face) (:kind . limits))))

(defun efrit-limits-asks-p ()
  "Non-nil when reaching a limit asks the user: `efrit-limits-ask' and not batch."
  (and efrit-limits-ask (not noninteractive)))

(defun efrit-limits--context-for (name current root limit)
  "The `efrit-limits--context' for limit NAME reached at CURRENT under ROOT, LIMIT in force."
  (list :name name :current current :limit limit
        :step (efrit-limits--default-step name) :root root))

(defun efrit-limits-auto-raise-p (name)
  "Non-nil when limit NAME, reached now, is raised without a question.
True for the working-seconds limit when a question would open
\(`efrit-limits-asks-p') and the session whose code runs is at a level
in `efrit-limits-time-auto-raise-levels'.  Code that runs outside any
session has no level of its own and is asked."
  (and (eq name 'session-timeout)
       (efrit-limits-asks-p)
       (efrit-approval--session)
       (memq (efrit-approval-level) efrit-limits-time-auto-raise-levels)
       t))

(defun efrit-limits-reviewer-raise-p (name)
  "Non-nil when limit NAME, reached now, goes to the reviewer and opens no question.
True for the limits of API calls and of tool calls when the session
whose code runs is at a level in `efrit-limits-reviewer-raise-levels'.
Code that runs outside any session has no level and is asked."
  (and (memq name '(max-iterations max-tool-calls))
       (efrit-approval--session)
       (memq (efrit-approval-level) efrit-limits-reviewer-raise-levels)
       t))

(defun efrit-limits--apply-answer (answer &optional unasked)
  "Apply ANSWER (`once', `session', `project', or nil to stop) to the limit in `efrit-limits--context'.
Returns the new effective limit, or nil when the turn stops.  Notes
the outcome in the transcript either way.  UNASKED, a string, is why
nobody was asked; the note ends with it."
  (let* ((name (efrit-limits--name))
         (current (efrit-limits--current))
         (root (plist-get efrit-limits--context :root))
         (unit (efrit-limits--unit name))
         (result
          (pcase answer
            ('once (efrit-limits-set name (+ current (efrit-limits--step)) 'once root))
            ((or 'session 'project) (efrit-limits-set name (efrit-limits--raised) answer root))
            (_ nil))))
    (efrit-limits--note
     (concat
      (pcase answer
        ('once (format "limit reached at %d %s; continuing for %d more" current unit (efrit-limits--step)))
        ('session (format "limit reached at %d %s; raised to %d for this session" current unit result))
        ('project (format "limit reached at %d %s; raised to %d for this project (saved)" current unit result))
        (_ (format "limit reached at %d %s; stopped" current unit)))
      (if unasked (format " (%s)" unasked) ""))
     (if answer 'efrit-limits-heading 'efrit-limits-dim))
    result))

(defun efrit-limits-ask-to-raise (name current &optional root limit)
  "Ask whether to go past limit NAME, reached at CURRENT, for ROOT.
CURRENT is what the turn used, which may be past LIMIT (the clock is
read between iterations); every raise counts from CURRENT.  LIMIT, the
limit in force, is shown when it differs from CURRENT.
Applies the chosen raise and returns the new effective limit, or nil
when the user stops (or nothing can ask).  Never signals.  While
another session's prompt is open the menu waits for it; a loop that
can pause its turn asks through `efrit-limits-question' instead.
A limit that `efrit-limits-auto-raise-p' covers is raised once with
no menu."
  (let* ((root (or root (efrit-limits-project-root)))
         (efrit-limits--context (efrit-limits--context-for name current root limit)))
    (cond
     ((efrit-limits-auto-raise-p name)
      (efrit-limits--apply-answer
       'once (format "not asked at level %s: efrit-limits-time-auto-raise-levels" (efrit-approval-level))))
     ((efrit-limits-asks-p)
      (efrit-limits--apply-answer
       ;; Reading time is neither tool time nor turn time
       (efrit-with-user-waiting
         (efrit-with-prompt-turn (format "the %s limit prompt" name) nil
           (condition-case err
               (if (efrit-limits--define-menu)
                   (efrit-limits--ask-with-menu)
                 (efrit-limits--ask-in-echo-area))
             (quit nil)
             (error (efrit-log 'warn "limits prompt: %s" (error-message-string err)) nil)))))))))

;;; The question without a menu
;;
;; When the limit is reached while another session's modal prompt is
;; open, the menu cannot open (one at a time) and a wait for the other
;; prompt would run on its command loop and freeze it.  A loop that
;; can pause its turn asks through the agent buffer instead: the
;; question and its options below, the answer through
;; `efrit-limits-answer'.  The options are the menu's c/s/p/n in
;; words, in that order; the step is the default one, since the menu's
;; + and - are not there to change it.

(defconst efrit-limits-answer-scopes '(once session project nil)
  "What each option of `efrit-limits-question' means, by position.")

(defun efrit-limits-question (name current &optional root limit)
  "The question to ask when limit NAME is reached at CURRENT and no menu can open.
Returns (TEXT . OPTIONS): TEXT says what was reached and why the
limit exists, OPTIONS are four strings for continue once, raise for
the session, raise for the project, stop (`efrit-limits-answer-scopes'
by position).  ROOT and LIMIT as for `efrit-limits-ask-to-raise'."
  (let ((efrit-limits--context (efrit-limits--context-for name current (or root (efrit-limits-project-root)) limit)))
    (cons (format "Efrit reached %d %s this turn, the limit for %s%s. %s What now?"
                  current (efrit-limits--unit name)
                  (abbreviate-file-name (directory-file-name (plist-get efrit-limits--context :root)))
                  (if (and limit (/= limit current)) (format " is %d" limit) "")
                  (efrit-limits--why name))
          (mapcar (lambda (o) (substring-no-properties (cdr o))) (efrit-limits--remote-options)))))

(defun efrit-limits-answer-scope (answer options)
  "The scope ANSWER means: `once', `session', `project', or nil to stop.
ANSWER is a string: one of OPTIONS (from `efrit-limits-question'),
read by position, or one plain word (continue, once, c; session, s;
project, p).  Anything else stops the turn: the conversation stays,
nothing is lost, and a sentence typed by mistake must not raise a
limit."
  (let* ((a (downcase (string-trim (or answer ""))))
         (position (cl-position a options :test (lambda (x o) (equal x (downcase o))))))
    (cond
     (position (nth position efrit-limits-answer-scopes))
     ((member a '("continue" "once" "c")) 'once)
     ((member a '("session" "s")) 'session)
     ((member a '("project" "p")) 'project)
     (t nil))))

(defun efrit-limits-answer (name current answer options &optional root limit)
  "Apply ANSWER to limit NAME reached at CURRENT; the new effective limit, or nil to stop.
OPTIONS are the strings `efrit-limits-question' offered; ROOT and
LIMIT as there.  Notes the outcome as the menu's answer would."
  (let ((efrit-limits--context (efrit-limits--context-for name current (or root (efrit-limits-project-root)) limit)))
    (efrit-limits--apply-answer (efrit-limits-answer-scope answer options))))

(provide 'efrit-limits)

;;; efrit-limits.el ends here
