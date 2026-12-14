;;; efrit-unattended.el --- Keep working while the user is away -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, convenience

;;; Commentary:

;; A turn that reaches a modal prompt (sandbox menu, limits menu, the
;; reviewer's escalation, a diff preview) waits for the user.  Away
;; for lunch, that is an afternoon lost (tzz, 2026-10-01: "what can I
;; do here to make it less of a problem if I walk away").
;;
;; `efrit-unattended-mode' answers those prompts by policy instead:
;;
;;   sandbox request   denied -- the model is told and carries on; the
;;                     expected ones never reach a prompt anyway
;;   limit reached     raised once, up to `efrit-unattended-max-raises'
;;                     per limit per turn, then stopped
;;   review escalation drop the action, continue the task
;;   diff preview      rejected (nothing is applied unseen)
;;
;; Every answer given this way is noted in the transcript at the time
;; and listed again in one summary note when the turn ends, so the
;; decisions can be reviewed afterwards.  Nothing destructive is ever
;; allowed by policy: the mode only ever denies, drops, or extends.
;;
;; `efrit-notify' now also announces every prompt that does wait, so
;; with the mode off a desktop notification says efrit is blocked.

;;; Code:

(require 'cl-lib)
(require 'efrit-events)

(defgroup efrit-unattended nil
  "Answering efrit's prompts by policy while the user is away."
  :group 'efrit)

(defcustom efrit-unattended-max-raises 2
  "How many times a limit is raised unattended in one turn before the turn stops."
  :type 'integer
  :group 'efrit-unattended)

(defvar efrit-unattended--answers nil
  "Answers given this turn, newest first: plists (:session-id :label :answer :why :time).
Every session's answers in one list; the turn events clear and
summarise by their `:session-id'.")

(defvar efrit-unattended--raises (make-hash-table :test 'equal)
  "(SESSION-ID . LABEL) -> raises given this turn.
Keyed by session: another session's turn start must not reset this
one's count, or a session away is raised for as long as the other
keeps starting turns.")

(defvar efrit-current-session-id)

(defun efrit-unattended-answer (label default)
  "The unattended answer for the prompt LABEL, or nil to let it open.
Returns (ANSWER . WHY).  DEFAULT is what a refused prompt returns."
  (cond
   ;; limits: "the max-iterations limit prompt"
   ((string-match "\\`the \\([a-z-]+\\) limit prompt\\'" label)
    (let* ((key (cons (bound-and-true-p efrit-current-session-id) label))
           (n (gethash key efrit-unattended--raises 0)))
      (if (< n efrit-unattended-max-raises)
          (progn (puthash key (1+ n) efrit-unattended--raises)
                 (cons 'once (format "unattended: raised once (%d of %d)" (1+ n) efrit-unattended-max-raises)))
        (cons nil (format "unattended: not raised again after %d raise(s); the turn stops" n)))))
   ;; sandbox: "<tool>'s sandbox request"
   ((string-suffix-p "sandbox request" label)
    (cons nil "unattended: denied; the model was told and continues"))
   ;; the diff preview
   ((equal label "the diff preview")
    (cons default "unattended: not applied unseen"))
   (t (cons default "unattended: refused by default"))))

(defun efrit-unattended--record (event)
  "Keep the unattended answer in EVENT for the end-of-turn summary."
  (push (list :session-id (alist-get :session-id event)
              :label (alist-get :label event) :answer (alist-get :answer event)
              :why (alist-get :why event) :time (current-time))
        efrit-unattended--answers)
  (efrit-publish 'note `((:session-id . ,(alist-get :session-id event))
                         (:text . ,(format "⛨ %s: %s" (alist-get :label event) (alist-get :why event)))
                         (:face . warning) (:kind . unattended))))

(defun efrit-unattended--session-answers (session-id)
  "The recorded answers of SESSION-ID, newest first.
A prompt opened outside `efrit-with-session' records under nil and no
turn's summary lists it: every loop binds the session around its
tools, and a step that opens prompts by hand must do the same."
  (cl-remove-if-not (lambda (a) (equal (plist-get a :session-id) session-id))
                    efrit-unattended--answers))

(defun efrit-unattended--forget-session (session-id)
  "Drop SESSION-ID's answers and raise counts; the other sessions' stay."
  (setq efrit-unattended--answers
        (cl-remove-if (lambda (a) (equal (plist-get a :session-id) session-id))
                      efrit-unattended--answers))
  (maphash (lambda (k _) (when (equal (car k) session-id) (remhash k efrit-unattended--raises)))
           efrit-unattended--raises))

(defun efrit-unattended--on-turn-start (event)
  (efrit-unattended--forget-session (alist-get :session-id event)))

(defun efrit-unattended--on-turn-complete (event)
  "One summary note of what was answered unattended this turn, for EVENT's session."
  (let* ((session-id (alist-get :session-id event))
         (answers (efrit-unattended--session-answers session-id)))
    (when answers
      (efrit-publish 'note
                     `((:session-id . ,session-id)
                       (:text . ,(format "⛨ unattended: %d prompt(s) answered by policy this turn:\n%s"
                                         (length answers)
                                         (mapconcat (lambda (a)
                                                      (format "    %s  %s — %s"
                                                              (format-time-string "%H:%M:%S" (plist-get a :time))
                                                              (plist-get a :label) (plist-get a :why)))
                                                    (reverse answers) "\n")))
                       (:face . warning) (:kind . unattended)))
      (efrit-unattended--forget-session session-id))))

(add-hook 'efrit-session-forget-functions #'efrit-unattended--forget-session)

;; The YOLO approval level answers prompts by policy for one session
;; without the global mode (`efrit-prompt--policy' loads this file
;; for `efrit-unattended-answer').  The record and the summary must
;; run then too, so they are subscribed at load, not only when the
;; mode turns on; each is a no-op when nothing was answered.
(efrit-subscribe 'prompt-answered-unattended #'efrit-unattended--record)
(efrit-subscribe 'turn-start #'efrit-unattended--on-turn-start)
(efrit-subscribe 'turn-complete #'efrit-unattended--on-turn-complete)

;;;###autoload
(define-minor-mode efrit-unattended-mode
  "Answer efrit's prompts by policy so a turn never waits for an absent user.
Denies unusual sandbox requests, raises limits a bounded number of
times, drops actions the reviewer keeps rejecting, rejects diff
previews.  Each answer is noted; the turn's end carries a summary."
  :global t
  :group 'efrit-unattended
  :lighter " efrit-away"
  (if efrit-unattended-mode
      (progn
        (setq efrit-prompt-policy-function #'efrit-unattended-answer)
        (message "efrit: unattended — prompts are answered by policy (deny / raise / drop); the transcript lists each"))
    (when (eq efrit-prompt-policy-function #'efrit-unattended-answer)
      (setq efrit-prompt-policy-function nil))
    (message "efrit: attended again")))

(provide 'efrit-unattended)

;;; efrit-unattended.el ends here
