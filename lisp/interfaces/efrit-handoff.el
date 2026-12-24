;;; efrit-handoff.el --- Hand a long conversation over to a fresh one; fork it -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; Two ways out of a long history, between turns (never while one
;; runs):
;;
;; `efrit-handoff' (/handoff): a side request reads the conversation
;; and writes a handoff: what was asked, what is done, what is left,
;; decisions and their reasons, files touched, the next step.  The
;; session's history is replaced by that one text as the opening user
;; message, so the next turn starts from a few hundred tokens instead
;; of the whole window; the old history is saved first under the old
;; session id, and the handoff names it, so nothing is lost.  The
;; agent buffer keeps the transcript above a divider.  efrit's
;; context elision keeps a long turn under the window; a handoff is
;; the user's choice to start clean and say so (superchat's handoff
;; anchor, 0.33.0).
;;
;; `efrit-fork' (/fork): a new agent buffer in the same directory
;; whose session starts with a copy of this one's history up to now.
;; Try an approach there; the original keeps going.  The fork's title
;; and meta say where it came from.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-events)
(require 'efrit-repl-session)
(require 'efrit-ask)

(declare-function efrit-agent-instance-create "efrit-agent-instances" (&optional root name))
(declare-function efrit-agent-display "efrit-agent" (&optional buffer select))
(declare-function efrit-agent--add-user-message "efrit-agent-render" (text &optional kind))
(declare-function efrit-agent--append-to-conversation "efrit-agent-render" (text &optional props))
(declare-function efrit-agent-define-slash-command "efrit-agent-mentions" (name description function))
(declare-function efrit-session-persist-save "efrit-session-persist" (session))
(declare-function efrit-repl-loop-active-p "efrit-repl-loop" (session))
(declare-function efrit-resume--render-entry "efrit-agent" (role content))
(declare-function efrit-agent--stream-end-message "efrit-agent-render")
(declare-function efrit-timers-rekey-session "efrit-timers" (old-id new-id))
(declare-function efrit-session-diff-forget "efrit-session-diff" (&optional session-id))
(defvar efrit-agent--repl-session)
(defvar efrit-agent--instance)

(defgroup efrit-handoff nil
  "Handing a conversation over, and forking it."
  :group 'efrit)

(defcustom efrit-handoff-max-chars 60000
  "Longest conversation text the handoff request reads; older parts are cut from the front."
  :type 'integer
  :group 'efrit-handoff)

(defconst efrit-handoff-system
  "You write a handoff for an AI coding agent's conversation, so a fresh conversation can go on from it with none of the history. From the transcript write, in this order and with these headings: Task (what the user asked, in their words where possible); Done (what was achieved, verified how); Left (what is not done); Decisions (each with its reason; include approaches tried and dropped, so they are not tried again); Files (paths touched, one line each: what changed); Next (the next concrete step). Facts only, nothing hopeful; keep exact names, paths, commands and error text. Under 600 words."
  "The system prompt of the handoff request.")

(defconst efrit-handoff-frame
  "HANDOFF from the earlier conversation %s (its history is saved under that id; efrit-resume-session opens it). Continue from here.\n\n"
  "What opens the new history; %s is the old session id.")

;;;; The transcript as text

(defun efrit-handoff--block-text (block)
  (cond ((stringp block) block)
        ((hash-table-p block)
         (pcase (gethash "type" block)
           ("text" (gethash "text" block))
           ("tool_use" (format "[call %s %s]" (gethash "name" block)
                               (truncate-string-to-width (format "%S" (gethash "input" block)) 200 nil nil "…")))
           ("tool_result" (format "[result: %s]" (truncate-string-to-width
                                                  (efrit-content-text (gethash "content" block)) 400 nil nil "…")))))
        ((listp block)
         (pcase (alist-get 'type block)
           ("text" (alist-get 'text block))
           ("tool_use" (format "[call %s]" (alist-get 'name block)))
           ("tool_result" (format "[result: %s]" (truncate-string-to-width
                                                  (efrit-content-text (alist-get 'content block)) 400 nil nil "…")))))))

(defun efrit-handoff-transcript (session)
  "SESSION's API history as plain text, roles marked, cut to `efrit-handoff-max-chars' from the front."
  (let ((parts nil))
    (dolist (m (efrit-repl-session-api-messages session))
      (let* ((role (efrit-content-block-get m "role"))
             (content (efrit-content-block-get m "content"))
             (text (string-trim
                    (if (stringp content)
                        (if (string-match "</editor-context>\n*" content) (substring content (match-end 0)) content)
                      (mapconcat (lambda (b) (or (efrit-handoff--block-text b) "")) (append content nil) "\n")))))
        (unless (string-empty-p text)
          (push (format "%s:\n%s" (if (equal role "user") "USER" "AGENT") text) parts))))
    (let ((all (string-join (nreverse parts) "\n\n")))
      (if (> (length all) efrit-handoff-max-chars)
          (concat (format "[%d earlier characters cut]\n" (- (length all) efrit-handoff-max-chars))
                  (substring all (- (length all) efrit-handoff-max-chars)))
        all))))

;;;; Handoff

(defun efrit-handoff--busy-p (session)
  "Non-nil when SESSION is in a turn, waits on a question, or a handoff is being written."
  (or (memq (efrit-repl-session-status session) '(working waiting))
      (and (fboundp 'efrit-repl-loop-active-p) (efrit-repl-loop-active-p session))
      (efrit-handoff-pending-p session)))

(defun efrit-handoff-pending-p (session)
  "Non-nil while SESSION's handoff request is out.
The agent buffer queues what the user types meanwhile instead of
starting a turn whose history the handoff would then replace."
  (and session (efrit-repl-session-meta-get session :handoff-pending)))

(defun efrit-handoff-rekey (session old-id new-id)
  "SESSION's id goes from OLD-ID to NEW-ID: the registry and every table keyed by id follow.
The session-local variables (the turn's standing answers, counters),
the timers set on the session, and the per-turn tables of the modules
move or are dropped for OLD-ID, so a timer still fires here and
nothing is kept under an id no session has.  Peers watching OLD-ID
hear `session-renamed' and resubscribe to NEW-ID."
  (setf (efrit-repl-session-id session) new-id)
  (remhash old-id efrit-repl-session--registry)
  (puthash new-id session efrit-repl-session--registry)
  ;; the session-local store moves: a standing answer given this
  ;; session still stands
  (when-let* ((locals (gethash old-id efrit-session--locals)))
    (puthash new-id locals efrit-session--locals))
  (when (featurep 'efrit-timers)
    (efrit-timers-rekey-session old-id new-id))
  (efrit-publish 'session-renamed `((:session-id . ,old-id) (:new-id . ,new-id)))
  ;; what the modules kept for the old id has nothing to say to the
  ;; new history (guard counts, look-back, result ids, rejections)
  (efrit-session-forget old-id))

(defvar efrit-session--locals)

(defun efrit-handoff-apply (session text old-id)
  "Make TEXT, the handoff from OLD-ID, the whole history of SESSION.
The conversation (what the user saw) is kept; the API history starts
again with the framed handoff as the user's message."
  (let ((framed (concat (format efrit-handoff-frame old-id) text)))
    (setf (efrit-repl-session-api-messages session)
          (list `((role . "user") (content . ,framed))))
    (setf (efrit-repl-session-budget session) (efrit-budget-create))
    (efrit-repl-session-forget-context-count session)
    (when (fboundp 'efrit-session-diff-forget)
      (efrit-session-diff-forget (efrit-repl-session-id session)))
    (efrit-repl-session-meta-put session :handoff-from old-id)
    (efrit-publish 'handoff `((:session-id . ,(efrit-repl-session-id session)) (:from . ,old-id)
                              (:text . ,text)))
    framed))

;;;###autoload
(defun efrit-handoff (&optional buffer)
  "Hand this conversation over to a fresh history that opens with a summary.
The old history is saved under the session's current id first; the
session gets a new id and continues from the handoff text alone.
Between turns only.  BUFFER is the agent buffer (default current)."
  (interactive)
  (require 'efrit-agent)
  (require 'efrit-session-persist)
  (with-current-buffer (or buffer (current-buffer))
    (let ((session efrit-agent--repl-session))
      (unless session (user-error "No conversation here yet"))
      (when (efrit-handoff--busy-p session)
        (user-error "A turn is running or waiting; hand over between turns"))
      (unless (cdr (efrit-repl-session-api-messages session))
        (user-error "Nothing to hand over yet"))
      (let* ((old-id (efrit-repl-session-id session))
             (transcript (efrit-handoff-transcript session))
             (buf (current-buffer)))
        ;; the old history is kept whole under its id
        (efrit-session-persist-save session)
        ;; held until the request answers: input typed meanwhile queues
        (efrit-repl-session-meta-put session :handoff-pending t)
        (efrit-publish 'note `((:session-id . ,old-id) (:kind . handoff) (:face . shadow)
                               (:text . "⇥ writing the handoff…")))
        (efrit-ask-once
         transcript
         (lambda (text err)
           (efrit-repl-session-meta-put session :handoff-pending nil)
           (cond
            ((not (buffer-live-p buf))
             (efrit-log 'info "handoff of %s: the buffer is gone; nothing applied" old-id))
            (err
             (efrit-log 'warn "handoff: %s" err)
             (message "efrit: handoff failed: %s" err))
            ;; a turn started meanwhile (a timer, a queued input sent
            ;; by hand): the history is live, do not replace it
            ((with-current-buffer buf (efrit-handoff--busy-p session))
             (efrit-log 'warn "handoff of %s: a turn started meanwhile; not applied" old-id)
             (message "efrit: a turn started while the handoff was written; run /handoff again between turns"))
            (t
             (with-current-buffer buf
               ;; a new id: the saved file of the old one stays as it was
               (efrit-handoff-rekey session old-id (efrit-repl-session--generate-id))
               (efrit-handoff-apply session text old-id)
               (efrit-agent--append-to-conversation
                (concat (propertize (format "\n  ⇥ handoff: the history now starts here; the earlier one is saved as %s\n\n" old-id)
                                    'face 'shadow)
                        (propertize text 'face 'efrit-agent-question) "\n\n")
                (list 'efrit-type 'handoff))
               (efrit-session-persist-save session)
               (message "efrit: handed over; this conversation now starts from the summary (old history: %s)" old-id)))))
         :system efrit-handoff-system
         :purpose (format "writing the handoff of session %s" old-id)
         :key (concat "handoff-" old-id))))))

;;;; Fork

;;;###autoload
(defun efrit-fork (&optional name buffer)
  "A new agent buffer whose conversation is a copy of this one's, up to now.
NAME names the new instance (default \"fork\").  Between turns only.
BUFFER is the agent buffer to fork (default current).  Returns the new buffer."
  (interactive (list (read-string "Fork name: " nil nil "fork")))
  (require 'efrit-agent)
  (require 'efrit-agent-instances)
  (with-current-buffer (or buffer (current-buffer))
    (let ((session efrit-agent--repl-session))
      (unless session (user-error "No conversation here yet"))
      (when (efrit-handoff--busy-p session)
        (user-error "A turn is running or waiting; fork between turns"))
      (let* ((root (or (efrit-repl-session-project-root session) default-directory))
             (new (efrit-agent-instance-create root (or name "fork")))
             (copy (buffer-local-value 'efrit-agent--repl-session new)))
        ;; the history, the conversation and the meta travel; the id
        ;; and the buffer are the copy's own
        (setf (efrit-repl-session-api-messages copy) (copy-tree (efrit-repl-session-api-messages session) t))
        (setf (efrit-repl-session-conversation copy) (copy-sequence (efrit-repl-session-conversation session)))
        (setf (efrit-repl-session-meta copy) (copy-sequence (efrit-repl-session-meta session)))
        ;; the same history has the same size: the copy's context guard
        ;; counts its first request as the original's would
        (setf (efrit-repl-session-context-offset copy) (efrit-repl-session-context-offset session))
        (efrit-repl-session-meta-put copy :forked-from (efrit-repl-session-id session))
        (setf (efrit-repl-session-title copy)
              (format "fork of %s" (or (efrit-repl-session-title session) (efrit-repl-session-id session))))
        (with-current-buffer new
          (dolist (entry (efrit-repl-session-conversation copy))
            (efrit-resume--render-entry (plist-get entry :role) (plist-get entry :content)))
          (efrit-agent--stream-end-message)
          (efrit-agent--append-to-conversation
           (propertize (format "\n  ⑂ forked from %s; both go on from here\n\n" (efrit-repl-session-id session))
                       'face 'shadow)
           (list 'efrit-type 'fork)))
        ;; the fork has a file of its own from the start: a resume
        ;; after a crash finds it
        (require 'efrit-session-persist)
        (efrit-session-persist-save copy)
        (efrit-publish 'fork `((:session-id . ,(efrit-repl-session-id session))
                               (:fork . ,(efrit-repl-session-id copy))))
        (efrit-agent-display new t)
        (message "efrit: forked into %s" (buffer-name new))
        new))))

;;;; Slash commands

(defun efrit-handoff--define-slash-commands ()
  (when (fboundp 'efrit-agent-define-slash-command)
    (efrit-agent-define-slash-command "handoff" "Start a fresh history from a summary of this one"
                                      (lambda (_) (efrit-handoff)))
    (efrit-agent-define-slash-command "fork" "A new agent with a copy of this conversation (/fork NAME)"
                                      (lambda (arg) (efrit-fork (and arg (not (string-empty-p (string-trim arg)))
                                                                     (string-trim arg)))))))

(with-eval-after-load 'efrit-agent-mentions
  (efrit-handoff--define-slash-commands))
(when (featurep 'efrit-agent-mentions)
  (efrit-handoff--define-slash-commands))

(provide 'efrit-handoff)

;;; efrit-handoff.el ends here
