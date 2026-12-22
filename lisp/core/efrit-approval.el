;;; efrit-approval.el --- Approval levels: how much efrit may do unasked -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.23.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, convenience

;;; Commentary:

;; One dial for the four questions efrit asks before it acts: does
;; the sandbox grant the project's files without a prompt, does the
;; reviewer judge each batch, may the reviewer vouch in the user's
;; place, and are prompts answered by policy when nobody is there.
;; Four levels, from the most asking to the least:
;;
;;   manual   the sandbox asks for everything but reads; the reviewer
;;            judges every batch and may not vouch; prompts wait
;;   verify   reads and writes under the project are free; the
;;            reviewer judges and may vouch at the threshold; prompts wait
;;   auto     reads, writes, evals and the shell under the project are
;;            free; the reviewer judges and may vouch; prompts wait
;;   YOLO     everything under the project is free, the reviewer is
;;            off, prompts are answered by policy (unattended)
;;
;; Beside the level, one checkbox: the decision model as the
;; reviewer's advisor (ADVISOR lines, see efrit-review-advisor).
;;
;; The level belongs to the agent's session, not to Emacs: two agent
;; buffers can run at different levels, and a resumed session comes
;; back at the level it had (`efrit-repl-session-meta', keys :approval
;; and :advisor).  `efrit-approval-default' is the level of a session
;; that never chose one.  The sandbox, the reviewer and the prompt
;; policy read the level through `efrit-approval-level' at check time,
;; as the session's code, so no global flips when a buffer's level
;; changes.  This file is the data and the readers; the dialog is in
;; efrit-presets (interfaces).
;;
;; The old presets (careful / fast, bundles of unrelated settings) are
;; gone (tzz, 2026-11-21: "these 4 levels apply everywhere").

;;; Code:

(require 'cl-lib)
(require 'efrit-config)
(require 'efrit-events)

(defgroup efrit-approval nil
  "Approval levels."
  :group 'efrit)

(defconst efrit-approval-levels
  '((manual :grants (read) :review t :vouch nil :unattended nil
            :summary "ask me about everything"
            :explain "The sandbox asks before every write, eval, shell line or network request, even inside the project; only reads of the project are free. The reviewer judges every batch of tool calls and never answers a prompt in your place. Every prompt waits for your key. For work you want to watch step by step, or a project you do not trust yet.")
    (verify :grants (read write) :review t :vouch t :unattended nil
            :summary "edits free, the reviewer vouches for the rest"
            :explain "Reads and writes under the project need no prompt. Evals, shell lines and the network still ask, but the reviewer may answer for you when it is confident the request is what you asked for (efrit-review-auto-grant-threshold); its reason is in the transcript. The reviewer judges every batch. Prompts it does not vouch for wait for you. The default: hands off for editing, a human for anything that runs.")
    (auto   :grants (read write elisp shell) :review t :vouch t :unattended nil
            :summary "everything in the project free, reviewed"
            :explain "Reads, writes, evals and shell commands under the project need no prompt; the network still asks, and files outside the project still ask. The reviewer judges every batch before it runs and may vouch for the remaining prompts. Prompts it does not vouch for wait for you. For a task you trust the reviewer to supervise while you work elsewhere.")
    (YOLO   :grants (read write elisp shell net buffer) :review nil :vouch t :unattended t
            :summary "no prompts, no review, walk away"
            :explain "Everything under the project is free, the network and the buffers too; the reviewer does not run. Prompts that still come up (files outside the project, limits, a diff preview) are answered by policy: unusual requests denied, limits raised a bounded number of times, previews rejected. Nothing waits for you; the turn's end lists what was decided. Only for throwaway trees and work you can discard."))
  "The levels, most asking first.  Each is (NAME . PLIST):
:grants the capabilities free on the project root without a prompt,
:review whether the reviewer judges tool batches, :vouch whether the
reviewer may stand in for the user at `efrit-review-auto-grant-threshold',
:unattended whether prompts are answered by policy (`efrit-unattended-answer'),
:summary a few words for a menu line, :explain a paragraph for the dialog.")

(defcustom efrit-approval-default 'verify
  "The approval level of a session that has not chosen one.
One of the names in `efrit-approval-levels'."
  :type '(choice (const manual) (const verify) (const auto) (const YOLO))
  :group 'efrit-approval)

(defcustom efrit-approval-advisor-default t
  "Whether a session that has not chosen asks the decision model as advisor.
Only effective when a decision backend is configured and
`efrit-review-advisor-enabled' is non-nil."
  :type 'boolean
  :group 'efrit-approval)

(defun efrit-approval-level-names ()
  "The level names in order."
  (mapcar #'car efrit-approval-levels))

(defun efrit-approval-level-p (name)
  "Non-nil when NAME (a symbol) is a level."
  (and (symbolp name) (assq name efrit-approval-levels) t))

(defun efrit-approval-level-property (level key)
  "LEVEL's KEY (:grants :review :vouch :unattended :summary :explain)."
  (plist-get (cdr (or (assq level efrit-approval-levels)
                      (error "efrit: no approval level %s" level)))
             key))

(defun efrit-approval-describe (level)
  "One line on what LEVEL allows, for messages and tooltips."
  (let ((grants (efrit-approval-level-property level :grants)))
    (format "%s: %s free under the project; review %s%s%s"
            level
            (mapconcat #'symbol-name grants " ")
            (if (efrit-approval-level-property level :review) "on" "off")
            (if (efrit-approval-level-property level :vouch) ", reviewer may vouch" "")
            (if (efrit-approval-level-property level :unattended) "; prompts answered by policy" ""))))

;;;; Where the level lives: the session

(declare-function efrit-repl-session-get "efrit-repl-session" (id))
(declare-function efrit-repl-session-meta-get "efrit-repl-session" (session key))
(declare-function efrit-repl-session-meta-put "efrit-repl-session" (session key value))
(declare-function efrit-repl-session-id "efrit-repl-session" (session))
(defvar efrit-agent--repl-session)

(defun efrit-approval--buffer-session ()
  "The current buffer's own agent session, or nil outside an agent buffer."
  (and (boundp 'efrit-agent--repl-session) efrit-agent--repl-session))

(defun efrit-approval--running-session ()
  "The session whose code runs now, or nil."
  (and (bound-and-true-p efrit-current-session-id)
       (fboundp 'efrit-repl-session-get)
       (efrit-repl-session-get efrit-current-session-id)))

(defun efrit-approval--session (&optional session)
  "SESSION, else the one whose code runs now, else the agent buffer's.
The running session comes first: a tool runs from a process sentinel
in whatever buffer is current, and the level that gates its sandbox
requests, its grants, its review and its model is that of the session
that called it, not of the agent buffer the user happens to be
looking at.  The buffer's session serves the user's own commands and
the header (`efrit-approval-set', `efrit-approval-buffer-level'),
which run outside any session's code."
  (or session
      (efrit-approval--running-session)
      (efrit-approval--buffer-session)))

(declare-function efrit-agent-repl-session "efrit-agent-input" (&optional buffer))

(defun efrit-approval-ensure-session ()
  "In an agent buffer with no REPL session yet, create its session.
A level or model chosen before the first message must land on the
session that message will use: this buffer's, even while another
session's prompt holds the command loop.  Returns the session, or nil
outside an agent buffer."
  (or (efrit-approval--buffer-session)
      (and (derived-mode-p 'efrit-agent-mode)
           (require 'efrit-agent-input nil t)
           (efrit-agent-repl-session (current-buffer)))
      (efrit-approval--running-session)))

(defun efrit-approval--meta (key &optional session)
  "SESSION's meta KEY as a string, or nil."
  (let ((s (efrit-approval--session session)))
    (and s (fboundp 'efrit-repl-session-meta-get)
         (let ((raw (efrit-repl-session-meta-get s key)))
           (and (stringp raw) raw)))))

(defun efrit-approval-level (&optional session)
  "The approval level in force for SESSION (see `efrit-approval--session').
Stored on the session as a string (the meta plist persists strings);
unknown or absent means `efrit-approval-default'."
  (let ((name (and (efrit-approval--meta :approval session)
                   (intern (efrit-approval--meta :approval session)))))
    (if (efrit-approval-level-p name) name efrit-approval-default)))

(defun efrit-approval-grants (&optional session)
  "Capabilities free on the project root at SESSION's level."
  (efrit-approval-level-property (efrit-approval-level session) :grants))

(defun efrit-approval-review-p (&optional session)
  "Whether the reviewer judges batches at SESSION's level."
  (efrit-approval-level-property (efrit-approval-level session) :review))

(defun efrit-approval-vouch-p (&optional session)
  "Whether the reviewer may vouch for the user at SESSION's level."
  (efrit-approval-level-property (efrit-approval-level session) :vouch))

(defun efrit-approval-unattended-p (&optional session)
  "Whether prompts are answered by policy at SESSION's level."
  (efrit-approval-level-property (efrit-approval-level session) :unattended))

;; prompts of a YOLO session are answered by policy (efrit-events
;; consults this before a prompt opens; the answer function is
;; efrit-unattended's)
(setq efrit-prompt-session-policy-function #'efrit-approval-unattended-p)

(defun efrit-approval--target-session (&optional session)
  "The session a setter acts on: SESSION, else the current buffer's agent, else the running one.
The opposite order from `efrit-approval--session': a set command
acts on the agent in front of the user, even while another session's
prompt holds the command loop."
  (or session (efrit-approval--buffer-session) (efrit-approval--running-session)))

(defun efrit-approval-buffer-level (&optional buffer)
  "The level of BUFFER's own agent session, for the header and the menus.
BUFFER defaults to the current one; `efrit-approval-default' when it
has no session yet.  Never the running session's: a header drawn
while another session's prompt holds the command loop shows this
agent's level."
  (with-current-buffer (or buffer (current-buffer))
    (let ((s (efrit-approval--buffer-session)))
      (if s (efrit-approval-level s) efrit-approval-default))))

(defun efrit-approval-set (level &optional session)
  "Make LEVEL the approval level of SESSION; returns LEVEL.
SESSION defaults to the current buffer's agent session (the user's
command acts on the agent in front of them), else the running one.
Publishes `approval-changed' so headers and mode lines redraw."
  (let ((level (if (stringp level) (intern level) level))
        (s (efrit-approval--target-session session)))
    (unless (efrit-approval-level-p level)
      (user-error "efrit: no approval level %s (one of %s)" level
                  (mapconcat #'symbol-name (efrit-approval-level-names) ", ")))
    (unless s (user-error "efrit: no agent session here to set the level of"))
    (efrit-repl-session-meta-put s :approval (symbol-name level))
    (efrit-publish 'approval-changed `((:session-id . ,(efrit-repl-session-id s)) (:level . ,level)))
    (efrit-log 'info "approval: session %s now %s (%s)" (efrit-repl-session-id s) level
               (efrit-approval-describe level))
    level))

;;;; The session's model
;;
;; Kept here with the level because it lives in the same place (the
;; session's meta plist) and is shown and set by the same buttons.

(defvar efrit-default-model)

(defun efrit-session-model (&optional session)
  "The model SESSION's requests use: its own choice, else `efrit-default-model'.
SESSION defaults as in `efrit-approval--session'; with no session at
all, `efrit-default-model'."
  (or (efrit-approval--meta :model session)
      (and (boundp 'efrit-default-model) efrit-default-model)))

(defun efrit-session-set-model (model &optional session)
  "Make MODEL (a string) SESSION's model; nil goes back to `efrit-default-model'.
SESSION defaults as in `efrit-approval-set'.  Publishes `model-changed'."
  (let ((s (efrit-approval--target-session session)))
    (unless s (user-error "efrit: no agent session here to set the model of"))
    (when (and model (not (and (stringp model) (not (string-empty-p model)))))
      (user-error "efrit: a model is a non-empty string, not %S" model))
    (efrit-repl-session-meta-put s :model model)
    (efrit-publish 'model-changed `((:session-id . ,(efrit-repl-session-id s))
                                    (:model . ,(efrit-session-model s))))
    (efrit-log 'info "model: session %s now %s%s" (efrit-repl-session-id s)
               (efrit-session-model s) (if model "" " (the default)"))
    (efrit-session-model s)))

;;;; The reviewer's model
;;
;; A session's own choice, kept beside its model.  `efrit-review-model'
;; is the option for a session that did not choose.

(defvar efrit-review-model)

(defun efrit-session-review-model (&optional session)
  "The model that reviews SESSION's tool calls.
SESSION's own choice, else `efrit-review-model', else
`efrit-default-model'.  SESSION defaults as in `efrit-approval--session'."
  (or (efrit-approval--meta :review-model session)
      (bound-and-true-p efrit-review-model)
      (and (boundp 'efrit-default-model) efrit-default-model)))

(defun efrit-session-set-review-model (model &optional session)
  "Make MODEL (a string) the reviewer's model for SESSION; nil clears the choice.
SESSION defaults as in `efrit-approval-set'.  Publishes
`approval-changed' with the model in force as `:review-model'."
  (let ((s (efrit-approval--target-session session)))
    (unless s (user-error "efrit: no agent session here to set the reviewer's model of"))
    (when (and model (not (and (stringp model) (not (string-empty-p model)))))
      (user-error "efrit: a model is a non-empty string, not %S" model))
    (efrit-repl-session-meta-put s :review-model model)
    (efrit-publish 'approval-changed `((:session-id . ,(efrit-repl-session-id s))
                                       (:level . ,(efrit-approval-level s))
                                       (:review-model . ,(efrit-session-review-model s))))
    (efrit-log 'info "review model: session %s now %s%s" (efrit-repl-session-id s)
               (efrit-session-review-model s) (if model "" " (not its own choice)"))
    (efrit-session-review-model s)))

;;;; The advisor checkbox

(declare-function efrit-decisions-available-p "efrit-decisions")
(defvar efrit-review-advisor-enabled)

(defun efrit-approval-advisor-possible-p ()
  "Non-nil when a decision backend is configured: the checkbox is live."
  (and (require 'efrit-decisions nil t)
       (efrit-decisions-available-p)))

(defun efrit-approval-advisor-wanted-p (&optional session)
  "Whether SESSION asked for the advisor (the checkbox), ignoring availability."
  (let ((raw (efrit-approval--meta :advisor session)))
    (cond ((equal raw "on") t)
          ((equal raw "off") nil)
          (t efrit-approval-advisor-default))))

(defun efrit-approval-advisor-p (&optional session)
  "Whether the reviewer asks the decision model for SESSION: wanted, possible, enabled."
  (and (efrit-approval-advisor-wanted-p session)
       (bound-and-true-p efrit-review-advisor-enabled)
       (efrit-approval-advisor-possible-p)))

(defun efrit-approval-set-advisor (on &optional session)
  "Turn the advisor checkbox ON (non-nil) or off for SESSION (defaults as in `efrit-approval-set')."
  (let ((s (efrit-approval--target-session session)))
    (unless s (user-error "efrit: no agent session here"))
    (efrit-repl-session-meta-put s :advisor (if on "on" "off"))
    (efrit-publish 'approval-changed `((:session-id . ,(efrit-repl-session-id s))
                                       (:level . ,(efrit-approval-level s)) (:advisor . ,(and on t))))
    (and on t)))

(defun efrit-approval-toggle-advisor ()
  "Toggle the decision-model advisor for this agent."
  (interactive)
  (unless (efrit-approval-advisor-possible-p)
    (user-error "efrit: no decision backend configured (efrit-decisions-add-backend); the advisor cannot run"))
  (let ((on (efrit-approval-set-advisor (not (efrit-approval-advisor-wanted-p)))))
    (message "efrit: the reviewer %s the decision model" (if on "asks" "does not ask"))))


(provide 'efrit-approval)

;;; efrit-approval.el ends here
