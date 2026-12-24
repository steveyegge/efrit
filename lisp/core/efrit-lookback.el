;;; efrit-lookback.el --- At the round limit: a look-back, and a judge -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; A turn that reaches its iteration cap used to stop dead: the user
;; found a `failed' status and had to work out from the tool rows what
;; was done.  Now, when the cap is reached and nobody raised it, the
;; turn gets one more request with no tools: the model must begin with
;; one line, "Status: finished", "Status: blocked" or "Status:
;; continue", and then look back over the turn with the facts efrit
;; counted (efrit-guard's digest): what is done, what failed and why,
;; what is left, the plan, what the user should check.  That text is
;; the turn's answer.
;;
;; "continue" with nobody there (prompts answered by policy: unattended
;; mode or the YOLO level) goes to a judge: a second request, apart
;; from the turn and with no tools, that reads the task, the facts and
;; the look-back and says DONE, CONTINUE or BLOCKED.  CONTINUE raises
;; the cap by one step and the turn goes on, the look-back and the
;; verdict in front of it; at most `efrit-lookback-max-continues'
;; times.  The judge never approves a tool call and never grants
;; anything: the reviewer and the sandbox stand as they are (tzz,
;; 2026-11-10: a second model may add a fact or a flag, never approve).
;; Its verdict is published, noted, and sits in the history where the
;; reviewer's recap shows it.  After superchat's round limit (0.33.0).
;;
;; At an approval level in `efrit-limits-reviewer-raise-levels' the
;; judge decides with somebody there too, on the reviewer's model.
;; The limit question does not open: the look-back is the proposal,
;; with a line "More calls: N", and CONTINUE gives that many calls
;; (`efrit-lookback-granted-calls').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-events)
(require 'efrit-guard)
(require 'efrit-ask)
(require 'efrit-approval)   ; efrit-session-model, efrit-session-review-model
(require 'efrit-limits)     ; efrit-limits-reviewer-raise-p, efrit-limits-continue-step

(defgroup efrit-lookback nil
  "What happens at the iteration cap when nobody raises it."
  :group 'efrit)

(defcustom efrit-lookback-enabled t
  "Non-nil asks the model for a look-back at the iteration cap instead of stopping dead."
  :type 'boolean
  :group 'efrit-lookback)

(defcustom efrit-lookback-max-continues 2
  "How many times the judge may let one turn go on past the cap.
The judge decides when nobody is there, and at the approval levels in
`efrit-limits-reviewer-raise-levels'.  At those levels this count is
what stops a turn that loops and still writes a good look-back: after
it, the limit asks the user."
  :type 'integer
  :group 'efrit-lookback)

(defconst efrit-lookback-limit-note
  "The limit of %s in one turn is reached. Call no tool now, even if one would help (none is offered). Begin with one line: \"Status: finished\" when the task is done (what follows is then your answer to the user), \"Status: blocked\" when you need the user, or \"Status: continue\" when there is more to do. Then look back over this turn, with the facts below: what is done, what failed and why, what is left, the plan for the next step, and what the user should check."
  "What the system prompt says for the look-back request.
A format string for the kind of call whose limit is reached
\(`efrit-lookback-limit-words').")

(defconst efrit-lookback-proposal-note
  "A reviewer reads this look-back and decides if the turn goes on. With \"Status: continue\", add one line \"More calls: N\": the number of %s that the rest of the task needs. Ask for what the plan needs, and no more."
  "What the system prompt adds to the look-back request when the reviewer decides.
A format string, as `efrit-lookback-limit-note'.  See
`efrit-lookback-reviewer-decides-p'.")

(defconst efrit-lookback-resume-note
  "You reached a limit of calls for one turn and looked back; a judge read your look-back and the facts and let you go on. Follow your plan, and change the approach where the look-back or the facts show what went wrong."
  "What the system prompt says for the first request after the turn goes on.")

(defconst efrit-lookback-resume-frame
  "NOTE FROM EFRIT (not the user): the round limit was reached, the judge let the turn go on. "
  "Text that opens the user message efrit adds so the turn can go on.
The API wants a user message between two of the model's; readers that
look for the user's words (the reviewer's request, the answer-first
guard) skip a message that starts with this.")

(defconst efrit-lookback-judge-prompt
  "You judge whether an agent's task is finished. A limit on its number of API calls stopped the agent, not its own choice: that it stopped says nothing. You see the task, facts counted from the record of the agent's tool calls, and the agent's own look-back, which may be empty, wrong or hopeful: weigh the facts above it. Begin with one line: DONE when the task as asked is done; CONTINUE when the agent can do more by itself; BLOCKED only when it cannot go on without the user (a decision only they can make, a permission, information it cannot find). Then one line why. You decide nothing else: no tool call is approved or refused by your answer."
  "The system prompt of the judge.")

(defvar efrit-lookback--state (make-hash-table :test 'equal)
  "Session id -> plist (:phase :continues :look-back :verdict :why :task).
:phase is nil, `looking' (the look-back request is out) or `resumed'
\(the first request after the judge let the turn go on).")

(defun efrit-lookback--get (session-id key)
  (plist-get (gethash session-id efrit-lookback--state) key))

(defun efrit-lookback--set (session-id key value)
  (puthash session-id (plist-put (gethash session-id efrit-lookback--state) key value)
           efrit-lookback--state))

(defun efrit-lookback-reset (session-id)
  "Forget SESSION-ID's look-back state: a turn begins or ends, or the session is gone."
  (remhash session-id efrit-lookback--state))

(add-hook 'efrit-session-forget-functions #'efrit-lookback-reset)

(defun efrit-lookback-phase (session-id)
  "SESSION-ID's phase: nil, `looking' or `resumed'."
  (efrit-lookback--get session-id :phase))

(defun efrit-lookback-wanted-p (session-id)
  "Non-nil when SESSION-ID's turn, at the cap, gets a look-back now.
Enabled, not already looking back, and the judge has not used up its
continues."
  (and efrit-lookback-enabled
       (not (eq (efrit-lookback--get session-id :phase) 'looking))
       (< (or (efrit-lookback--get session-id :continues) 0) (1+ efrit-lookback-max-continues))))

(defun efrit-lookback--block-get (block key)
  (cond ((hash-table-p block) (gethash key block))
        ((listp block) (or (cdr (assoc key block)) (cdr (assq (intern key) block))))))

(defun efrit-lookback-task-text (messages)
  "The user's last real request in MESSAGES (API shape), for the judge; nil when none.
The turn being judged is the one the last request started: in a
session's fifth turn the first request is history, not the task
\(`efrit-review-user-intent' walks the same way).
Tool results and efrit's own resume frames are not requests; the
editor-context block the REPL prepends is cut."
  (cl-loop for m across (reverse (vconcat messages))
           for role = (efrit-lookback--block-get m "role")
           for content = (efrit-lookback--block-get m "content")
           when (equal role "user")
           do (let ((text (cond ((stringp content) content)
                                ((or (vectorp content) (listp content))
                                 (let ((parts (cl-loop for b across (vconcat content)
                                                       when (equal (efrit-lookback--block-get b "type") "text")
                                                       collect (efrit-lookback--block-get b "text"))))
                                   (and parts (string-join parts "\n")))))))
                (when (and text (not (efrit-lookback-frame-p text)))
                  (cl-return (if (string-match "</editor-context>\n*" text)
                                 (substring text (match-end 0))
                               text))))))

(defun efrit-lookback-begin (session-id task)
  "Mark SESSION-ID as looking back; TASK is the user's request, for the judge."
  (efrit-lookback--set session-id :phase 'looking)
  (efrit-lookback--set session-id :task task)
  (efrit-log 'info "look-back %s: at the cap; asking for a look-back" session-id)
  (efrit-publish 'look-back-start `((:session-id . ,session-id))))

;;;; Prompt sections

(defun efrit-lookback-prompt-section (session-id)
  "The system-prompt section for SESSION-ID's phase, or nil.
Looking: the limit note and the facts.  Resumed: the resume note, the
look-back and the judge's verdict."
  (pcase (efrit-lookback--get session-id :phase)
    ('looking
     (concat "\n\nROUND LIMIT:\n"
             (format efrit-lookback-limit-note (efrit-lookback-limit-words session-id))
             (if (efrit-lookback-reviewer-decides-p session-id (efrit-lookback-limit-name session-id))
                 (concat " " (format efrit-lookback-proposal-note (efrit-lookback-limit-words session-id)))
               "")
             "\n\nFacts of this turn, counted by efrit:\n" (efrit-guard-digest session-id) "\n"))
    ('resumed
     (concat "\n\nROUND LIMIT, CONTINUED:\n" efrit-lookback-resume-note
             "\n\nFacts of this turn, counted by efrit:\n" (efrit-guard-digest session-id)
             "\n\nYour look-back:\n" (or (efrit-lookback--get session-id :look-back) "(none)")
             (format "\n\nThe judge said %s: %s\n"
                     (upcase (symbol-name (or (efrit-lookback--get session-id :verdict) 'continue)))
                     (or (efrit-lookback--get session-id :why) ""))))))

(defun efrit-lookback-after-tools (session-id)
  "After a tool round of SESSION-ID: the resume section was delivered, take it down."
  (when (eq (efrit-lookback--get session-id :phase) 'resumed)
    (efrit-lookback--set session-id :phase nil)))

;;;; Reading the look-back

(defun efrit-lookback-parse-status (text)
  "The status a look-back TEXT begins with, and the rest: (STATUS . REST).
STATUS is `finished', `blocked' or `continue', nil when the first line
names none.  A model may set the line in Markdown (**Status:
finished**) or go on after the word on the same line (\"Status:
blocked — I need the file name\"): the word decides, the rest of the
line stays in REST."
  (let ((case-fold-search t))
    (if (and (stringp text)
             (string-match "\\`[ \t\n*`#]*Status:?[ \t*`]*\\(finished\\|blocked\\|continue\\)\\b[ \t.*`]*"
                           text))
        (cons (intern (downcase (match-string 1 text)))
              (string-trim (substring text (match-end 0))))
      (cons nil (or text "")))))

(defun efrit-lookback-content-text (content)
  "The text blocks of CONTENT (a response content vector) joined."
  (string-trim
   (mapconcat (lambda (item)
                (if (and (hash-table-p item) (equal (gethash "type" item) "text"))
                    (or (gethash "text" item) "")
                  ""))
              (append content nil) "")))

(defun efrit-lookback-note-answer (session-id text)
  "Record SESSION-ID's look-back TEXT; return its status (`finished', `blocked', `continue' or nil).
Publishes the `look-back' event and a note."
  (pcase-let ((`(,status . ,rest) (efrit-lookback-parse-status text)))
    (efrit-lookback--set session-id :look-back rest)
    (efrit-lookback--set session-id :more-calls (efrit-lookback-requested-calls rest))
    (efrit-lookback--set session-id :phase nil)
    (efrit-log 'info "look-back %s: status %s" session-id (or status "none"))
    (efrit-publish 'look-back `((:session-id . ,session-id) (:status . ,status)))
    (efrit-publish 'note `((:session-id . ,session-id) (:kind . limits) (:face . warning)
                           (:text . ,(format "⏱ at the round limit the model looked back: %s"
                                             (pcase status
                                               ('finished "it says the task is finished")
                                               ('blocked "it says it needs you")
                                               ('continue "it says there is more to do")
                                               (_ "it named no status"))))))
    status))

;;;; The judge

(defun efrit-lookback-parse-verdict (text)
  "The verdict the judge's TEXT begins with: `done', `blocked' or `continue'; `unclear' when it names none.
Only an explicit CONTINUE lets a turn go on unattended: a judge that
did not answer in the agreed shape has not said so."
  (let ((case-fold-search t))
    (if (and (stringp text)
             (string-match "\\`[ \t\n*`#]*\\(done\\|blocked\\|continue\\)\\b" text))
        (intern (downcase (match-string 1 text)))
      'unclear)))

(defun efrit-lookback-requested-calls (text)
  "The number N of a line \"More calls: N\" in the look-back TEXT, or nil."
  (let ((case-fold-search t))
    (and (stringp text)
         (string-match "^[ \t*`#-]*More calls:?[ \t*`]*\\([0-9]+\\)" text)
         (string-to-number (match-string 1 text)))))

(defun efrit-lookback-granted-calls (session-id default-limit)
  "How many more API calls SESSION-ID's turn gets when it goes on.
The number that the look-back asked for, at least 1 and at most
DEFAULT-LIMIT, the session's default limit for one turn.  The cap is
never below `efrit-limits-continue-step'.  With no number in the
look-back, `efrit-limits-continue-step'."
  (let ((asked (efrit-lookback--get session-id :more-calls))
        (cap (max (or default-limit 0) efrit-limits-continue-step)))
    (if asked (max 1 (min asked cap)) efrit-limits-continue-step)))

(defun efrit-lookback-note-limit (session-id name current)
  "Record that limit NAME of SESSION-ID, reached at CURRENT, waits for a look-back.
For a limit that is found inside a tool call (`max-tool-calls').  The
call is refused there, and the loop starts the look-back before its
next request."
  (efrit-lookback--set session-id :pending-limit (cons name current)))

(defun efrit-lookback-pending-limit (session-id)
  "(NAME . CURRENT) of the limit of SESSION-ID that waits for a look-back, or nil."
  (efrit-lookback--get session-id :pending-limit))

(defun efrit-lookback-limit-name (session-id)
  "The limit that SESSION-ID's look-back is about: `max-tool-calls' or `max-iterations'."
  (or (car (efrit-lookback-pending-limit session-id)) 'max-iterations))

(defun efrit-lookback-limit-words (session-id)
  "The calls that the limit of SESSION-ID's look-back counts, in words for the model."
  (if (eq (efrit-lookback-limit-name session-id) 'max-tool-calls) "tool calls" "API calls"))

(defun efrit-lookback-reviewer-decides-p (session-id &optional name)
  "Non-nil when the reviewer decides if SESSION-ID's turn goes on at limit NAME.
NAME is `max-iterations' (the default) or `max-tool-calls'.
The look-back is on, the session is at a level in
`efrit-limits-reviewer-raise-levels', and continues are left.  The
limit then opens no question: the look-back is the proposal."
  (and efrit-lookback-enabled
       (efrit-limits-reviewer-raise-p (or name 'max-iterations))
       (< (or (efrit-lookback--get session-id :continues) 0) efrit-lookback-max-continues)))

(defun efrit-lookback-judge-wanted-p (session-id)
  "Non-nil when a judge decides whether SESSION-ID's turn goes on.
Nobody is there (prompts answered by policy, `efrit-prompt-unattended-p'),
or the session's level gives the decision to the reviewer
\(`efrit-limits-reviewer-raise-p'); and continues are left."
  (and (or (efrit-prompt-unattended-p)
           (efrit-limits-reviewer-raise-p 'max-iterations))
       (< (or (efrit-lookback--get session-id :continues) 0) efrit-lookback-max-continues)))

(defun efrit-lookback-ask-judge (session-id callback)
  "Ask the judge about SESSION-ID's turn; CALLBACK gets (VERDICT WHY).
VERDICT is `done', `continue', `blocked', `unclear' (an answer in no
agreed shape) or `failed' (the request failed, with the failure as
WHY).  Only `continue' lets an unattended turn go on: a judge that did
not answer, or answered in no shape, has not said so (0.33.2; until
then a failure read as CONTINUE).  The request is a side request
\(`efrit-ask-once'): no tools, no session, the session's model;
`efrit-api-async-timeout' bounds it."
  (let ((prompt (format "Task:\n%s\n\nFacts of the turn, counted from the record of tool calls:\n%s\n\nThe agent's look-back:\n%s"
                        (or (efrit-lookback--get session-id :task) "(not available)")
                        (efrit-guard-digest session-id)
                        (concat
                         (or (efrit-lookback--get session-id :look-back) "(none)")
                         ;; the number that CONTINUE gives, after the cap
                         (format "\n\nCONTINUE gives the agent %d more %s in this turn. Say CONTINUE only when the plan makes sense and the facts show progress."
                                 (efrit-lookback-granted-calls
                                  session-id (car (efrit-limits-default (efrit-lookback-limit-name session-id))))
                                 (efrit-lookback-limit-words session-id))))))
    (efrit-ask-once prompt
                    (lambda (text err)
                      (let* ((verdict (if err 'failed (efrit-lookback-parse-verdict text)))
                             (why (if err (format "the judge's request failed: %s" err)
                                    (string-trim (or text "")))))
                        (funcall callback verdict why)))
                    :system efrit-lookback-judge-prompt
                    :purpose (format "judging, at the round limit, whether session %s's task is finished"
                                     (truncate-string-to-width (format "%s" session-id) 12 nil nil "…"))
                    :key (format "lookback-%s" session-id)
                    ;; where the level gives the decision to the
                    ;; reviewer, the reviewer's model judges
                    :model (if (efrit-limits-reviewer-raise-p 'max-iterations)
                               (efrit-session-review-model)
                             (efrit-session-model)))))

(defun efrit-lookback-note-verdict (session-id verdict why)
  "Record the judge's VERDICT and WHY for SESSION-ID; publish and note it."
  (efrit-lookback--set session-id :verdict verdict)
  (efrit-lookback--set session-id :why why)
  (efrit-log 'info "look-back %s: judged %s (%s)" session-id verdict
             (truncate-string-to-width why 120 nil nil "…"))
  (efrit-publish 'look-back-verdict `((:session-id . ,session-id) (:verdict . ,verdict) (:why . ,why)))
  (efrit-publish 'note `((:session-id . ,session-id) (:kind . limits) (:face . warning)
                         (:text . ,(pcase verdict
                                     ('failed (format "⚖ no verdict, the turn ends here: %s" why))
                                     ('unclear (format "⚖ the judge gave no DONE/CONTINUE/BLOCKED, the turn ends here: %s"
                                                       (truncate-string-to-width (car (split-string why "\n" t)) 160 nil nil "…")))
                                     (_ (format "⚖ the judge says %s: %s" (upcase (symbol-name verdict))
                                                (truncate-string-to-width (car (split-string why "\n" t)) 160 nil nil "…"))))))))

(defun efrit-lookback-go-on (session-id)
  "SESSION-ID goes on past the cap: count the continue, enter the resumed phase.
Returns the user message text that carries the turn to the next request."
  (efrit-lookback--set session-id :continues (1+ (or (efrit-lookback--get session-id :continues) 0)))
  (efrit-lookback--set session-id :phase 'resumed)
  (efrit-lookback--set session-id :pending-limit nil)
  (efrit-publish 'look-back-continued `((:session-id . ,session-id)
                                        (:count . ,(efrit-lookback--get session-id :continues))))
  (format "%sGo on with the plan in your look-back (%d of %d). The judge said: %s"
          efrit-lookback-resume-frame
          (efrit-lookback--get session-id :continues) efrit-lookback-max-continues
          (truncate-string-to-width (or (efrit-lookback--get session-id :why) "") 300 nil nil "…")))

(defun efrit-lookback-frame-p (text)
  "Non-nil when TEXT is a message efrit added to carry the turn on, not the user's words."
  (and (stringp text) (string-prefix-p efrit-lookback-resume-frame text)))

(provide 'efrit-lookback)

;;; efrit-lookback.el ends here
