;;; efrit-deferred.el --- A permission nobody can grant now waits for the user -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.0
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
;; What is kept: the whole tool batch of the response that asked (its
;; tool_use ids, names and inputs), which call deferred, and the
;; request (capability, target, tool, detail).  The results already
;; recorded for the batch (every call got an error result, the
;; deferred one saying it waits) are replaced when the batch runs
;; again, so the API history stays well formed.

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
  "Prefix of the tool result for a call that waits for the user.")

(defconst efrit-deferred-tool-result
  "nobody is here to grant %s; the turn pauses until the user answers, and this call runs again if they allow it. Do nothing more now."
  "The tool result text (after `efrit-deferred-prefix') for a deferred call; %s is the request.")

(defconst efrit-deferred-skipped-result
  "Error not run: an earlier call in this batch waits for the user's permission; the batch runs again when they answer."
  "The tool result for the calls after a deferred one in the same batch.")

(defconst efrit-deferred-options
  '("Allow it once and go on" "Deny it and go on" "Stop here")
  "What the user is offered when they come back.")

(defvar efrit-deferred--pending (make-hash-table :test 'equal)
  "Session id -> the deferred request of the running tool round, or nil.
Set by the sandbox when it defers; read and cleared by the loop when
the round ends.")

(cl-defstruct (efrit-deferred (:constructor efrit-deferred-create) (:copier nil))
  cap target tool detail        ; the request
  uses                          ; the batch: list of (TOOL-ID NAME INPUT-ALIST)
  tool-id)                      ; the call that deferred

(defun efrit-deferred-wanted-p ()
  "Non-nil when a request that would be denied unattended is deferred instead."
  efrit-deferred-enabled)

(defun efrit-deferred-note (session-id cap target tool detail)
  "Remember that TOOL's request for CAP on TARGET (DETAIL) deferred in SESSION-ID's round."
  (puthash session-id (efrit-deferred-create :cap cap :target target :tool tool :detail detail)
           efrit-deferred--pending)
  (efrit-log 'info "deferred %s: %s on %s (%s) waits for the user" session-id cap target tool)
  (efrit-publish 'note `((:session-id . ,session-id) (:kind . sandbox) (:face . warning)
                         (:text . ,(format "⛨ %s: nobody is here to grant %s; the turn will pause for you"
                                           (or tool "a tool") (efrit-deferred-describe cap target))))))

(defun efrit-deferred-take (session-id)
  "The request deferred in SESSION-ID's round, cleared; or nil."
  (prog1 (gethash session-id efrit-deferred--pending)
    (remhash session-id efrit-deferred--pending)))

(defun efrit-deferred-describe (cap target)
  "CAP on TARGET in a few words."
  (pcase cap
    ('read (format "reading %s" target))
    ('write (format "writing under %s" target))
    ('elisp "evaluating Emacs Lisp")
    ('shell (if (stringp target) (format "running %s" (truncate-string-to-width target 60 nil nil "…"))
              "running shell commands"))
    ('net (if (stringp target) (format "reaching %s" target) "network access"))
    ('buffer (format "touching %s" (if (consp target) (cdr target) target)))
    (_ (format "%s on %s" cap target))))

;;;; Serializing the batch for the session's pending question

(defun efrit-deferred--input-alist (input)
  "INPUT (a hash table or alist) as an alist with string keys, JSON-safe."
  (cond ((hash-table-p input)
         (let (out) (maphash (lambda (k v) (push (cons (format "%s" k) v) out)) input) (nreverse out)))
        ((listp input) input)
        (t nil)))

(defun efrit-deferred--input-hash (alist)
  "ALIST (string keys) as the hash table a tool_use carries."
  (let ((h (make-hash-table :test 'equal)))
    (dolist (c alist) (puthash (format "%s" (car c)) (cdr c) h))
    h))

(defun efrit-deferred-record (deferred content)
  "DEFERRED with the batch of CONTENT (a response content vector) recorded.
CONTENT's tool_use blocks become (TOOL-ID NAME INPUT-ALIST)."
  (setf (efrit-deferred-uses deferred)
        (cl-loop for item across content
                 when (and (hash-table-p item) (equal (gethash "type" item) "tool_use"))
                 collect (list (gethash "id" item) (gethash "name" item)
                               (efrit-deferred--input-alist (gethash "input" item)))))
  deferred)

(defun efrit-deferred-question (deferred)
  "The question text for DEFERRED."
  (format "While you were away, %s asked to %s%s. Nobody could grant it, so the turn paused. What now?"
          (or (efrit-deferred-tool deferred) "a tool")
          (efrit-deferred-describe (efrit-deferred-cap deferred) (efrit-deferred-target deferred))
          (if (efrit-deferred-detail deferred)
              (format " (%s)" (truncate-string-to-width (efrit-deferred-detail deferred) 200 nil nil "…"))
            "")))

(defun efrit-deferred-meta (deferred)
  "The pending-question meta plist for DEFERRED, JSON-safe for the session file."
  (list :kind 'permission
        :cap (symbol-name (efrit-deferred-cap deferred))
        :target (let ((target (efrit-deferred-target deferred)))
                  (cond ((eq target t) t)
                        ((stringp target) target)
                        (t (format "%S" target))))
        :tool (efrit-deferred-tool deferred)
        :detail (efrit-deferred-detail deferred)
        :tool-id (efrit-deferred-tool-id deferred)
        :uses (efrit-deferred-uses deferred)))

(defun efrit-deferred-from-meta (meta)
  "The `efrit-deferred' a pending-question META (`efrit-deferred-meta') describes, or nil."
  (when (eq (plist-get meta :kind) 'permission)
    (efrit-deferred-create
     :cap (intern (format "%s" (plist-get meta :cap)))
     :target (let ((target (plist-get meta :target)))
               (if (equal target t) t target))
     :tool (plist-get meta :tool) :detail (plist-get meta :detail)
     :tool-id (plist-get meta :tool-id)
     :uses (mapcar (lambda (u) (list (nth 0 u) (nth 1 u) (nth 2 u))) (plist-get meta :uses)))))

(defun efrit-deferred-content (deferred)
  "DEFERRED's batch as a content vector of tool_use blocks, for the loop to run again."
  (vconcat (mapcar (lambda (u)
                     (let ((h (make-hash-table :test 'equal)))
                       (puthash "type" "tool_use" h)
                       (puthash "id" (nth 0 u) h)
                       (puthash "name" (nth 1 u) h)
                       (puthash "input" (efrit-deferred--input-hash (nth 2 u)) h)
                       h))
                   (efrit-deferred-uses deferred))))

(defun efrit-deferred-answer-kind (answer)
  "What the user's ANSWER to the deferred question means: `allow', `deny' or `stop'."
  (let ((a (downcase (string-trim (or answer "")))))
    (cond ((or (string-prefix-p "allow" a) (string-prefix-p "yes" a) (string-prefix-p "y" a)
               (string-prefix-p "once" a) (string-prefix-p "grant" a))
           'allow)
          ((or (string-prefix-p "stop" a) (string-prefix-p "abort" a)) 'stop)
          (t 'deny))))

(provide 'efrit-deferred)

;;; efrit-deferred.el ends here
