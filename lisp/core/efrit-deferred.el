;;; efrit-deferred.el --- A permission that waits for the user -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; With prompts answered by policy (unattended mode, the YOLO level),
;; an unusual sandbox request used to be denied: the model was told
;; no and carried on without it.  For a task that needs that one
;; access, the turn then ended with the work half done and the user
;; found a refusal in the transcript hours later.
;;
;; Now the request is deferred instead: the turn pauses on it as it
;; pauses on a question of the model's (status `waiting'), the pending
;; question is kept on the session (so it survives a restart with the
;; session file), and the user's answer, from this keyboard, from a
;; paired device (efrit-sync) or from the phone, runs the call again
;; with a one-time grant.  "No" sends the usual denial and the model
;; goes on.  Nothing is granted by anyone but the user; the policy
;; only chooses between "deny now" and "ask later" (superchat's
;; `later' -> `question' -> `waiting' -> `superchat-answer', 0.33.0).
;;
;; What is kept: the tool batch of the response that asked (its
;; tool_use ids, names and inputs), which call deferred, and the
;; request (capability, target, tool, detail).  On "allow" the batch
;; runs again from the deferred call: the calls before it ran already
;; and keep their results (a second run of an edit or a shell command
;; is a second edit), the deferred one and the ones after it get fresh
;; results in place of the ones that said they waited, so the API
;; history keeps one result per call (0.33.2).
;;
;; The same path serves a second reason: another session's modal
;; prompt is open (`efrit-prompt-held-by-other-p').  The second
;; session's tool runs inside the first prompt's command loop, so a
;; prompt of its own cannot open and a wait for the first one would
;; freeze it; the request is kept for the user instead, and its
;; question menu opens when the first prompt closes.  The record
;; carries which reason it was (`away' or `prompt-busy'), so the
;; result the model reads, the note and the question say the right
;; thing.
;;
;; Only a loop whose adapter can leave a turn `waiting' defers
;; (`efrit-deferred-supported'); the one-shot efrit-do loop denies as
;; before, since nobody would come back to answer it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-events)

(defgroup efrit-deferred nil
  "Permissions that wait for the user when nobody is there."
  :group 'efrit)

(defcustom efrit-deferred-enabled t
  "Non-nil pauses an unattended turn on an unusual sandbox request instead of denying it.
With nil, the 0.7–0.32 behaviour: the request is denied and the turn goes on."
  :type 'boolean
  :group 'efrit-deferred)

(defconst efrit-deferred-prefix "Error deferred: "
  "Prefix of the tool result for a call that waits for the user.
The agent buffer shows such a call as waiting, not as declined.")

(defconst efrit-deferred-tool-result
  "nobody is here to grant %s; the turn pauses until the user answers, and this call runs again if they allow it. Do nothing more now."
  "The tool result text (after `efrit-deferred-prefix') for a call kept because the user is away; %s is the request.")

(defconst efrit-deferred-tool-result-prompt-busy
  "the user is answering another session's prompt, so %s could not be asked for; the turn pauses until the user answers, and this call runs again if they allow it. Do nothing more now."
  "The tool result text (after `efrit-deferred-prefix') for a call kept because another session's prompt is open; %s is the request.")

(defun efrit-deferred-result-text (why description)
  "The tool result text (after `efrit-deferred-prefix') for a call kept for the user.
WHY is the reason, `away' or `prompt-busy' (see `efrit-deferred-note');
DESCRIPTION is the request in the sandbox's words."
  (format (if (eq why 'prompt-busy) efrit-deferred-tool-result-prompt-busy efrit-deferred-tool-result)
          description))

(defconst efrit-deferred-skipped-result
  "Error not run: an earlier call in this batch waits for the user's permission; it runs when they allow that, and is not run if they deny it."
  "The tool result for the calls after a deferred one in the same batch.")

(defconst efrit-deferred-skipped-after-deny
  "Error not run: the user denied an earlier call of this batch; call again if still needed."
  "The tool result the skipped calls read after the user denied the batch's request.")

(defconst efrit-deferred-options
  '("Allow it once and go on" "Deny it and go on" "Stop here")
  "What the user is offered when they come back.")

(defvar efrit-deferred--pending (make-hash-table :test 'equal)
  "Session id -> the deferred request of the running tool round, or nil.
Set by the sandbox when it defers; read and cleared by the loop when
the round ends.")

(defvar efrit-deferred-supported nil
  "Non-nil while a tool round runs under a loop that can pause its turn on a question.
Let-bound by `efrit-loop-execute-tools' from the adapter's
`handles-waiting-p'; the sandbox defers only then.")

(cl-defstruct (efrit-deferred (:constructor efrit-deferred-create) (:copier nil))
  cap target tool detail        ; the request
  uses                          ; the batch: list of (TOOL-ID NAME INPUT-ALIST)
  tool-id                       ; the call that deferred
  ;; why it was kept: `away' (prompts answered by policy, nobody
  ;; here) or `prompt-busy' (another session's prompt is open).  For
  ;; the texts written at the pause; the session file does not keep
  ;; it, so a record read back from the file has nil here
  why)

(defun efrit-deferred-wanted-p ()
  "Non-nil when a request that would be denied unattended is deferred instead."
  (and efrit-deferred-enabled efrit-deferred-supported))

(defun efrit-deferred-note (session-id cap target tool detail &optional why)
  "Remember that TOOL's request for CAP on TARGET (DETAIL) deferred in SESSION-ID's round.
WHY is `away' (the default: nobody is here) or `prompt-busy' (another
session's prompt is open); the note in the agent buffer says which."
  (let ((why (or why 'away)))
    (puthash session-id (efrit-deferred-create :cap cap :target target :tool tool :detail detail :why why)
             efrit-deferred--pending)
    (efrit-log 'info "deferred %s: %s on %s (%s) waits for the user (%s)" session-id cap target tool why)
    (efrit-publish 'note `((:session-id . ,session-id) (:kind . sandbox) (:face . warning)
                           (:text . ,(format "⛨ %s: %s; the turn will pause for you"
                                             (or tool "a tool")
                                             (if (eq why 'prompt-busy)
                                                 (format "another session's prompt is open, so %s waits its turn"
                                                         (efrit-deferred-describe cap target))
                                               (format "nobody is here to grant %s"
                                                       (efrit-deferred-describe cap target)))))))))

(defun efrit-deferred-take (session-id)
  "The request deferred in SESSION-ID's round, cleared; or nil."
  (prog1 (gethash session-id efrit-deferred--pending)
    (remhash session-id efrit-deferred--pending)))

(defun efrit-deferred-forget (session-id)
  "Drop a request deferred in SESSION-ID's round that nobody took: the session is gone."
  (remhash session-id efrit-deferred--pending))

(add-hook 'efrit-session-forget-functions #'efrit-deferred-forget)

(declare-function efrit-sandbox-describe-request "efrit-sandbox" (req))
(declare-function efrit-sandbox-request-create "efrit-sandbox")

(defun efrit-deferred-describe (cap target)
  "CAP on TARGET in a few words: the sandbox's own description, which
knows every target shape (a command line, a command's names, a host,
a fileless buffer), so the user grants what they were shown."
  (if (fboundp 'efrit-sandbox-describe-request)
      (efrit-sandbox-describe-request (efrit-sandbox-request-create :cap cap :target target))
    (format "%s on %s" cap target)))

;;;; Serializing the batch and the target for the session's pending question

(defun efrit-deferred--input-alist (input)
  "INPUT (a hash table or alist) as an alist with string keys, JSON-safe.
Nested objects are converted too: the batch is run again from what
the session file holds, and a tool's handler reads its input as hash
tables all the way down."
  (cond ((hash-table-p input)
         (let (out)
           (maphash (lambda (k v) (push (cons (format "%s" k) (efrit-deferred--input-alist v)) out)) input)
           (nreverse out)))
        ((and (listp input) input (consp (car input)) (stringp (caar input)))
         (mapcar (lambda (c) (cons (car c) (efrit-deferred--input-alist (cdr c)))) input))
        ((vectorp input) (vconcat (mapcar #'efrit-deferred--input-alist input)))
        (t input)))

(defun efrit-deferred--input-hash (value)
  "VALUE (an alist with string keys, from the file or `--input-alist') as hash tables all the way down."
  (cond ((and (listp value) value (consp (car value)) (stringp (caar value)))
         (let ((h (make-hash-table :test 'equal)))
           (dolist (c value) (puthash (car c) (efrit-deferred--input-hash (cdr c)) h))
           h))
        ((vectorp value) (vconcat (mapcar #'efrit-deferred--input-hash value)))
        (t value)))

(defun efrit-deferred-record (deferred content)
  "DEFERRED with the batch of CONTENT (a response content vector) recorded.
CONTENT's tool_use blocks become (TOOL-ID NAME INPUT-ALIST)."
  (setf (efrit-deferred-uses deferred)
        (cl-loop for item across content
                 when (and (hash-table-p item) (equal (gethash "type" item) "tool_use"))
                 collect (list (gethash "id" item) (gethash "name" item)
                               (efrit-deferred--input-alist (gethash "input" item)))))
  deferred)

(defun efrit-deferred-uses-from (deferred)
  "The part of DEFERRED's batch to run again: the deferred call and the ones after it.
The calls before it ran and keep their results."
  (let ((uses (efrit-deferred-uses deferred))
        (id (efrit-deferred-tool-id deferred)))
    (or (cl-member id uses :key #'car :test #'equal) uses)))

(defun efrit-deferred-question (deferred)
  "The question text for DEFERRED."
  (format "%s, %s asked to %s%s. %s, so the turn paused. What now?"
          (if (eq (efrit-deferred-why deferred) 'prompt-busy)
              "While another session's prompt was open"
            "While you were away")
          (or (efrit-deferred-tool deferred) "a tool")
          (efrit-deferred-describe (efrit-deferred-cap deferred) (efrit-deferred-target deferred))
          (if (efrit-deferred-detail deferred)
              (format " (%s)" (truncate-string-to-width (efrit-deferred-detail deferred) 200 nil nil "…"))
            "")
          (if (eq (efrit-deferred-why deferred) 'prompt-busy)
              "It could not ask you then"
            "Nobody could grant it")))

(defun efrit-deferred-target-json (target)
  "TARGET as a JSON-safe value that `efrit-deferred-target-from-json' turns back.
Strings and t stay; the sandbox's cons targets (`(shell NAMES…)',
`(command . LINE)', `(host . NAME)', `(buffer . NAME)') become a
tagged object, so the one-time grant on the way back is the exact
request the user saw, not a string the sandbox cannot match."
  (cond
   ((or (eq target t) (stringp target)) target)
   ((and (consp target) (eq (car target) 'shell))
    (list (cons "kind" "shell") (cons "names" (vconcat (cdr target)))))
   ((and (consp target) (memq (car target) '(command host buffer)) (stringp (cdr target)))
    (list (cons "kind" (symbol-name (car target))) (cons "name" (cdr target))))
   (t (format "%S" target))))

(defun efrit-deferred-target-from-json (value)
  "The sandbox target VALUE (from `efrit-deferred-target-json', or the session file) names.
Nil for a shape this does not know: an older format or a hand edit
must not come back as t, which the sandbox reads as \"any target\" and
the one-time grant on the way back would cover everything of that
capability.  The caller denies on nil."
  (cond
   ((or (eq value t) (stringp value)) value)
   ((hash-table-p value)
    (efrit-deferred-target-from-json
     (let (out) (maphash (lambda (k v) (push (cons (format "%s" k) v) out)) value) out)))
   ((and (listp value) value (consp (car value)))
    (let ((kind (cdr (assoc "kind" value)))
          (name (cdr (assoc "name" value))))
      (pcase kind
        ("shell" (let ((names (cdr (assoc "names" value))))
                   (and (or (vectorp names) (listp names))
                        (cl-every #'stringp (append names nil))
                        (cons 'shell (append names nil)))))
        ((or "command" "host" "buffer") (and (stringp name) (cons (intern kind) name)))
        (_ nil))))
   (t nil)))

(defun efrit-deferred-meta (deferred)
  "The pending-question meta plist for DEFERRED, JSON-safe for the session file."
  (list :kind 'permission
        :cap (symbol-name (efrit-deferred-cap deferred))
        :target (efrit-deferred-target-json (efrit-deferred-target deferred))
        :tool (efrit-deferred-tool deferred)
        :detail (efrit-deferred-detail deferred)
        :tool-id (efrit-deferred-tool-id deferred)
        :uses (efrit-deferred-uses deferred)))

(defun efrit-deferred-from-meta (meta)
  "The `efrit-deferred' a pending-question META (`efrit-deferred-meta') describes, or nil."
  (when (eq (plist-get meta :kind) 'permission)
    (efrit-deferred-create
     :cap (intern (format "%s" (plist-get meta :cap)))
     :target (efrit-deferred-target-from-json (plist-get meta :target))
     :tool (plist-get meta :tool) :detail (plist-get meta :detail)
     :tool-id (plist-get meta :tool-id)
     :uses (mapcar (lambda (u) (list (nth 0 u) (nth 1 u) (nth 2 u))) (plist-get meta :uses)))))

(defun efrit-deferred-content (deferred)
  "The part of DEFERRED's batch to run again, as a content vector of tool_use blocks."
  (vconcat (mapcar (lambda (u)
                     (let ((h (make-hash-table :test 'equal)))
                       (puthash "type" "tool_use" h)
                       (puthash "id" (nth 0 u) h)
                       (puthash "name" (nth 1 u) h)
                       (puthash "input" (or (efrit-deferred--input-hash (nth 2 u)) (make-hash-table :test 'equal)) h)
                       h))
                   (efrit-deferred-uses-from deferred))))

(defun efrit-deferred-answer-kind (answer)
  "What the user's ANSWER to the deferred question means: `allow', `deny' or `stop'.
The three options, or one plain word (allow, yes, once, grant; deny,
no; stop, abort), nothing looser: a sentence typed into the waiting
session that happens to start with \"y\" (\"you must not…\") must
not grant.  Anything else is a denial."
  (let ((a (downcase (string-trim (or answer "")))))
    (cond
     ((or (equal a (downcase (nth 0 efrit-deferred-options)))
          (member a '("allow" "yes" "y" "once" "grant" "ok")))
      'allow)
     ((or (equal a (downcase (nth 2 efrit-deferred-options)))
          (member a '("stop" "abort" "cancel")))
      'stop)
     (t 'deny))))

(provide 'efrit-deferred)

;;; efrit-deferred.el ends here
