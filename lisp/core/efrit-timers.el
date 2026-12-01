;;; efrit-timers.el --- Come back to a session later, with nobody watching -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; A task that waits on time ("check the build in ten minutes", "every
;; morning, triage the inbox") had no place in efrit: the model could
;; only poll inside a turn, or ask the user to come back.  Now the
;; model (or the user) sets a timer on a session: `follow_up' once,
;; `schedule' every N seconds or daily at HH:MM.  Timers live in
;; `timers.json' under `efrit-data-directory', so they survive a
;; restart; a poll every `efrit-timers-poll-seconds' delivers the due
;; ones as a new turn of their session, with the timer's text as the
;; user's input and prompts answered by policy for that turn
;; (nobody is watching, by definition).  Missed firings collapse to
;; one: Emacs closed for a day delivers a daily timer once.
;;
;; Bounds, after superchat: a timer fires no sooner than
;; `efrit-timers-min-seconds' from now (the poll is once a minute); a
;; session may have at most `efrit-timers-max-per-session' timers
;; that can still fire; a repeating timer the model set lapses after
;; `efrit-timers-lapse-days'.  A timer whose session is gone (not
;; saved, not open) is dropped at delivery with a log line.
;;
;; A due timer never interrupts a running turn: it is queued on the
;; session and starts when the turn ends, as a queued input does.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'efrit-log)
(require 'efrit-config)
(require 'efrit-events)
(require 'efrit-settings)   ; efrit-settings-write-json

(defgroup efrit-timers nil
  "Timers that start a turn later."
  :group 'efrit)

(defcustom efrit-timers-enabled t
  "Non-nil offers follow_up/schedule to the model and polls the timers."
  :type 'boolean
  :group 'efrit-timers)

(defcustom efrit-timers-poll-seconds 60
  "How often the timers are looked at, in seconds."
  :type 'integer
  :group 'efrit-timers)

(defcustom efrit-timers-min-seconds 60
  "A timer fires no sooner than this many seconds from when it is set."
  :type 'integer
  :group 'efrit-timers)

(defcustom efrit-timers-max-per-session 8
  "Timers one session may have that can still fire."
  :type 'integer
  :group 'efrit-timers)

(defcustom efrit-timers-lapse-days 7
  "Days a repeating timer the model set keeps firing; nil never lapses."
  :type '(choice integer (const nil))
  :group 'efrit-timers)

(defconst efrit-timers-file-name "timers.json")

(defvar efrit-timers--list nil
  "The timers, plists, oldest first; loaded from the file on first use.
Each: (:id N :session ID :text T :at SECS | :every SECS :from SECS |
:daily \"HH:MM\" :set SECS :until SECS :fired SECS :by STRING).")

(defvar efrit-timers--loaded nil)
(defvar efrit-timers--poll nil "The repeating poll timer, or nil.")

(defvar efrit-timers-start-turn-function nil
  "Function (SESSION-ID TEXT) that starts a turn of SESSION-ID with TEXT as the input.
Returns non-nil when the turn started or was queued; nil when the
session is gone.  The agent interface installs it; nil means timers
are recorded but never delivered (batch tests).")

;;;; The file

(defun efrit-timers-file ()
  (efrit-config-data-file efrit-timers-file-name))

(defun efrit-timers--plist-from-json (obj)
  "A timer plist from the hash table OBJ."
  (let (out)
    (maphash (lambda (k v)
               (setq out (plist-put out (intern (concat ":" k))
                                    (if (eq v :null) nil v))))
             obj)
    out))

(defun efrit-timers--json-from-plist (timer)
  "TIMER as an alist `json-serialize' takes."
  (let (out)
    (while timer
      (let ((k (pop timer)) (v (pop timer)))
        (when v
          (push (cons (intern (substring (symbol-name k) 1)) v) out))))
    (nreverse out)))

(defun efrit-timers-load (&optional force)
  "Read the timers from the file once (again with FORCE).  Never signals."
  (when (or force (not efrit-timers--loaded))
    (setq efrit-timers--loaded t
          efrit-timers--list
          (let ((file (efrit-timers-file)))
            (and (file-readable-p file)
                 (condition-case err
                     (let ((obj (with-temp-buffer
                                  (insert-file-contents file)
                                  (json-parse-buffer :object-type 'hash-table :array-type 'list
                                                     :null-object :null))))
                       (mapcar #'efrit-timers--plist-from-json (gethash "timers" obj)))
                   (error (efrit-log 'warn "timers: %s unreadable (%s)" file (error-message-string err))
                          nil))))))
  efrit-timers--list)

(defun efrit-timers-save ()
  "Write the timers to the file."
  (condition-case err
      (efrit-settings-write-json
       (efrit-timers-file)
       (list (cons 'version 1)
             (cons 'timers (vconcat (mapcar #'efrit-timers--json-from-plist efrit-timers--list)))))
    (error (efrit-log 'warn "timers: cannot write %s: %s" (efrit-timers-file) (error-message-string err)))))

;;;; Queries

(defun efrit-timers--next-id ()
  (1+ (apply #'max 0 (mapcar (lambda (tm) (or (plist-get tm :id) 0)) efrit-timers--list))))

(defun efrit-timers-live-p (timer &optional now)
  "Non-nil when TIMER may still fire at NOW: not lapsed, and a one-shot not fired."
  (let ((now (or now (float-time))))
    (and (not (and (plist-get timer :until) (> now (plist-get timer :until))))
         (not (and (plist-get timer :at) (plist-get timer :fired))))))

(defun efrit-timers-list (&optional session-id)
  "The timers that may still fire, of SESSION-ID or of every session, oldest first."
  (efrit-timers-load)
  (cl-remove-if-not (lambda (tm) (and (efrit-timers-live-p tm)
                                      (or (null session-id) (equal (plist-get tm :session) session-id))))
                    efrit-timers--list))

(defun efrit-timers-get (id)
  (cl-find id (efrit-timers-load) :key (lambda (tm) (plist-get tm :id))))

(defun efrit-timers--daily-seconds (hhmm now)
  "The latest time at or before NOW with wall-clock HHMM, as seconds."
  (let* ((d (decode-time now))
         (hm (mapcar #'string-to-number (split-string hhmm ":")))
         (today (float-time (encode-time (list 0 (cadr hm) (car hm) (decoded-time-day d)
                                               (decoded-time-month d) (decoded-time-year d)
                                               nil -1 nil)))))
    (if (<= today now) today (- today 86400))))

(defun efrit-timers-due-at (timer now)
  "The latest time, at or before NOW and not before TIMER was set, at which it is due; or nil.
Many missed firings are one: the latest."
  (let* ((set (or (plist-get timer :set) 0))
         (time (cond ((plist-get timer :at))
                     ((plist-get timer :every)
                      (let ((from (or (plist-get timer :from) set)) (every (plist-get timer :every)))
                        (and (>= now from) (+ from (* every (floor (- now from) every))))))
                     ((plist-get timer :daily)
                      (efrit-timers--daily-seconds (plist-get timer :daily) now)))))
    (and time (<= time now) (>= time set) time)))

(defun efrit-timers-due (now)
  "The timers due at NOW that have not fired for that time."
  (cl-remove-if-not
   (lambda (tm)
     (let ((time (efrit-timers-due-at tm now)))
       (and time (not (and (plist-get tm :fired) (>= (plist-get tm :fired) time))))))
   (efrit-timers-list)))

;;;; Setting and cancelling

(defun efrit-timers--check-count (session-id)
  (when (>= (length (efrit-timers-list session-id)) efrit-timers-max-per-session)
    (error "This session has %d timers that may still fire; cancel one first (list_timers, cancel_timer)"
           efrit-timers-max-per-session)))

(defun efrit-timers-set (session-id text spec &optional by)
  "Set a timer on SESSION-ID: TEXT is the input when it fires; SPEC is
\(:at SECS), (:every SECS) or (:daily \"HH:MM\").  BY names who set it
\(\"model\", a device label, nil for the user).  Returns the timer."
  (efrit-timers-load)
  (efrit-timers--check-count session-id)
  (let* ((now (float-time))
         (timer (append (list :id (efrit-timers--next-id) :session session-id
                              :text text :set now :by by)
                        spec
                        (when (plist-get spec :every)
                          (list :from (+ now (plist-get spec :every))))
                        (when (and (not (plist-get spec :at)) efrit-timers-lapse-days
                                   (equal by "model"))
                          (list :until (+ now (* efrit-timers-lapse-days 86400)))))))
    (setq efrit-timers--list (append efrit-timers--list (list timer)))
    (efrit-timers-save)
    (efrit-log 'info "timers: #%d set on %s (%s)" (plist-get timer :id) session-id
               (efrit-timers-describe timer))
    (efrit-publish 'timer-set `((:session-id . ,session-id) (:id . ,(plist-get timer :id))
                                (:text . ,text) (:at . ,(plist-get spec :at)) (:every . ,(plist-get spec :every))))
    (efrit-publish 'note `((:session-id . ,session-id) (:kind . timer) (:face . shadow)
                           (:text . ,(format "⏲ timer #%d set: %s" (plist-get timer :id) (efrit-timers-describe timer)))))
    (efrit-timers-ensure-poll)
    timer))

(defun efrit-timers-cancel (id)
  "Cancel timer ID.  Returns the timer, or signals when there is none that may fire."
  (let ((timer (efrit-timers-get id)))
    (unless (and timer (efrit-timers-live-p timer))
      (error "No timer %s that may still fire" id))
    (setq efrit-timers--list (cl-remove timer efrit-timers--list))
    (efrit-timers-save)
    (efrit-log 'info "timers: #%d cancelled" id)
    (efrit-publish 'timer-cancelled `((:session-id . ,(plist-get timer :session)) (:id . ,id)))
    timer))

(defun efrit-timers-describe (timer)
  "TIMER in one line."
  (let ((text (truncate-string-to-width (plist-get timer :text) 60 nil nil "…")))
    (cond ((plist-get timer :at)
           (format "once at %s: %s" (format-time-string "%Y-%m-%d %H:%M" (plist-get timer :at)) text))
          ((plist-get timer :every)
           (format "every %s: %s%s" (efrit-timers--duration (plist-get timer :every)) text
                   (if (plist-get timer :until)
                       (format " (until %s)" (format-time-string "%Y-%m-%d" (plist-get timer :until)))
                     "")))
          ((plist-get timer :daily)
           (format "daily at %s: %s%s" (plist-get timer :daily) text
                   (if (plist-get timer :until)
                       (format " (until %s)" (format-time-string "%Y-%m-%d" (plist-get timer :until)))
                     "")))
          (t text))))

(defun efrit-timers--duration (secs)
  (cond ((< secs 3600) (format "%d min" (/ secs 60)))
        ((< secs 86400) (format "%.1f h" (/ secs 3600.0)))
        (t (format "%.1f d" (/ secs 86400.0)))))

;;;; Firing

(defun efrit-timers-fire (now)
  "Deliver every timer due at NOW.  Returns the timers delivered."
  (let (fired changed)
    (dolist (timer (efrit-timers-due now))
      (let ((time (efrit-timers-due-at timer now))
            (session-id (plist-get timer :session)))
        (cond
         ((null efrit-timers-start-turn-function)
          (efrit-log 'debug "timers: #%d due, nothing delivers" (plist-get timer :id)))
         ((condition-case err
              (funcall efrit-timers-start-turn-function session-id
                       (format "[timer #%d, set %s: %s]" (plist-get timer :id)
                               (format-time-string "%Y-%m-%d %H:%M" (plist-get timer :set))
                               (plist-get timer :text)))
            (error (efrit-log 'warn "timers: #%d: %s" (plist-get timer :id) (error-message-string err)) nil))
          ;; `plist-put' on a plist without the key conses a new head
          ;; in principle; the stored list cell is replaced either way
          (let ((updated (plist-put timer :fired time)))
            (setq efrit-timers--list (mapcar (lambda (tm) (if (eq tm timer) updated tm)) efrit-timers--list))
            (setq timer updated))
          (setq changed t)
          (push timer fired)
          (efrit-log 'info "timers: #%d fired for %s" (plist-get timer :id) session-id)
          (efrit-publish 'timer-fired `((:session-id . ,session-id) (:id . ,(plist-get timer :id))
                                        (:text . ,(plist-get timer :text)))))
         (t
          ;; the session is gone: the timer goes with it
          (efrit-log 'warn "timers: #%d dropped, session %s is gone" (plist-get timer :id) session-id)
          (setq efrit-timers--list (cl-remove timer efrit-timers--list)
                changed t)))))
    (when changed (efrit-timers-save))
    (nreverse fired)))

(defun efrit-timers--poll ()
  (condition-case err
      (efrit-timers-fire (float-time))
    (error (efrit-log 'warn "timers: poll failed: %s" (error-message-string err)))))

(defun efrit-timers-ensure-poll ()
  "Start the poll when timers exist and it is not running."
  (when (and efrit-timers-enabled (not (timerp efrit-timers--poll)) (efrit-timers-list))
    (setq efrit-timers--poll (run-at-time efrit-timers-poll-seconds efrit-timers-poll-seconds
                                          #'efrit-timers--poll))))

(defun efrit-timers-stop-poll ()
  (when (timerp efrit-timers--poll) (cancel-timer efrit-timers--poll))
  (setq efrit-timers--poll nil))

;;;; The tools

(defvar efrit-repl-loop--tool-session)
(declare-function efrit-repl-session-id "efrit-repl-session")

(defun efrit-timers--tool-session ()
  "The session the tool runs for, or an error."
  (or (and (boundp 'efrit-repl-loop--tool-session) efrit-repl-loop--tool-session
           (efrit-repl-session-id efrit-repl-loop--tool-session))
      (bound-and-true-p efrit-current-session-id)
      (error "follow_up and schedule need a session")))

(defun efrit-timers--number (value)
  (cond ((numberp value) value)
        ((stringp value) (string-to-number value))
        (t nil)))

(defun efrit-timers-handle-follow-up (input)
  "The follow_up tool: INPUT has in (seconds) and text."
  (let ((in (efrit-timers--number (cdr (assoc "in" input))))
        (text (cdr (assoc "text" input))))
    (unless (and (numberp in) (>= in efrit-timers-min-seconds))
      (error "in must be %d seconds or more: timers are looked at once a minute" efrit-timers-min-seconds))
    (unless (and (stringp text) (not (string-empty-p (string-trim text))))
      (error "text is required"))
    (let ((timer (efrit-timers-set (efrit-timers--tool-session) text (list :at (+ (float-time) in)) "model")))
      (format "Timer #%d set, %s. cancel_timer with that id stops it. Do not wait for it: go on, or end the turn."
              (plist-get timer :id) (efrit-timers-describe timer)))))

(defun efrit-timers-handle-schedule (input)
  "The schedule tool: INPUT has every (seconds) or daily (\"HH:MM\"), and text."
  (let ((every (efrit-timers--number (cdr (assoc "every" input))))
        (daily (cdr (assoc "daily" input)))
        (text (cdr (assoc "text" input))))
    (unless (and (stringp text) (not (string-empty-p (string-trim text))))
      (error "text is required"))
    (let ((spec (cond ((and every daily) (error "Give every or daily, not both"))
                      ((and (numberp every) (>= every efrit-timers-min-seconds)) (list :every every))
                      ((and (stringp daily) (string-match-p "\\`\\([01]?[0-9]\\|2[0-3]\\):[0-5][0-9]\\'" daily))
                       (list :daily daily))
                      (t (error "every is %d seconds or more; daily is \"HH:MM\"" efrit-timers-min-seconds)))))
      (let ((timer (efrit-timers-set (efrit-timers--tool-session) text spec "model")))
        (format "Timer #%d set, %s. cancel_timer with that id stops it."
                (plist-get timer :id) (efrit-timers-describe timer))))))

(defun efrit-timers-handle-cancel (input)
  (let ((id (efrit-timers--number (cdr (assoc "id" input)))))
    (unless id (error "id is required"))
    (efrit-timers-cancel id)
    (format "Timer #%d cancelled." id)))

(defun efrit-timers-handle-list (_input)
  (let ((timers (efrit-timers-list (ignore-errors (efrit-timers--tool-session)))))
    (if (null timers) "No timers on this session."
      (mapconcat (lambda (tm) (format "#%d %s" (plist-get tm :id) (efrit-timers-describe tm))) timers "\n"))))

(declare-function efrit-register-tool "efrit-tool-registry")

;;;###autoload
(defun efrit-timers-ensure-tools ()
  "Register follow_up, schedule, cancel_timer and list_timers.  Idempotent."
  (interactive)
  (require 'efrit-tool-registry)
  (when efrit-timers-enabled
    (efrit-register-tool "follow_up"
                         :description (format "Come back to this session later, with nobody watching: after IN seconds (%d or more) a new turn starts with TEXT as the user's input, prompts answered by policy. Only for what waits on time or on someone else (a build, a reply, a deploy), or a reminder the user asked for; never to split work you can do now. Do not poll: set it, then go on or end the turn." efrit-timers-min-seconds)
                         :input-schema '(("type" . "object")
                                         ("properties" . (("in" . (("type" . "number") ("description" . "Seconds from now")))
                                                          ("text" . (("type" . "string") ("description" . "What to do then")))))
                                         ("required" . ["in" "text"]))
                         :function #'efrit-timers-handle-follow-up :class 'write :package 'efrit-timers)
    (efrit-register-tool "schedule"
                         :description (format "Do TEXT again and again in this session, with nobody watching: every EVERY seconds (%d or more), or daily at DAILY (\"HH:MM\", local time). Only when the user asked for it. A schedule you set lapses after %s days unless the user renews it."
                                              efrit-timers-min-seconds (or efrit-timers-lapse-days "∞"))
                         :input-schema '(("type" . "object")
                                         ("properties" . (("every" . (("type" . "number") ("description" . "Seconds between two times")))
                                                          ("daily" . (("type" . "string") ("description" . "\"HH:MM\" each day")))
                                                          ("text" . (("type" . "string") ("description" . "What to do each time")))))
                                         ("required" . ["text"]))
                         :function #'efrit-timers-handle-schedule :class 'write :package 'efrit-timers)
    (efrit-register-tool "cancel_timer"
                         :description "Stop a timer that follow_up or schedule set."
                         :input-schema '(("type" . "object")
                                         ("properties" . (("id" . (("type" . "number") ("description" . "The timer's id")))))
                                         ("required" . ["id"]))
                         :function #'efrit-timers-handle-cancel :class 'read :package 'efrit-timers)
    (efrit-register-tool "list_timers"
                         :description "The timers of this session that may still fire."
                         :input-schema '(("type" . "object") ("properties" . ()))
                         :function #'efrit-timers-handle-list :class 'read :package 'efrit-timers)))

;;;; The user's view

;;;###autoload
(defun efrit-timers-show ()
  "List every timer that may still fire, with its session."
  (interactive)
  (let ((timers (efrit-timers-list)))
    (if (null timers)
        (message "efrit: no timers")
      (with-current-buffer (get-buffer-create "*efrit timers*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "%-5s %-28s %-8s %s\n" "id" "session" "by" "when / what"))
          (dolist (tm timers)
            (insert (format "%-5d %-28s %-8s %s\n" (plist-get tm :id)
                            (truncate-string-to-width (plist-get tm :session) 28 nil nil "…")
                            (or (plist-get tm :by) "you") (efrit-timers-describe tm))))
          (insert "\nM-x efrit-timers-cancel-id cancels one.")
          (goto-char (point-min))
          (special-mode))
        (pop-to-buffer (current-buffer))))))

;;;###autoload
(defun efrit-timers-cancel-id (id)
  "Cancel timer ID (read with completion)."
  (interactive
   (list (let* ((timers (efrit-timers-list))
                (choices (mapcar (lambda (tm) (cons (format "#%d %s" (plist-get tm :id) (efrit-timers-describe tm))
                                                    (plist-get tm :id)))
                                 timers)))
           (unless choices (user-error "No timers"))
           (cdr (assoc (completing-read "Cancel timer: " choices nil t) choices)))))
  (efrit-timers-cancel id)
  (message "efrit: timer #%d cancelled" id))

;;;###autoload
(defun efrit-timers-add (session-id text when)
  "Set a timer on SESSION-ID for TEXT at WHEN, from Lisp or interactively.
WHEN is seconds from now (a number), or \"HH:MM\" for daily."
  (interactive
   (list (if (and (boundp 'efrit-agent--repl-session) efrit-agent--repl-session)
             (efrit-repl-session-id efrit-agent--repl-session)
           (read-string "Session id: "))
         (read-string "Text for the turn: ")
         (let ((s (read-string "In how many seconds, or daily at HH:MM: ")))
           (if (string-match-p ":" s) s (string-to-number s)))))
  (efrit-timers-set session-id text
                    (if (stringp when) (list :daily when) (list :at (+ (float-time) when)))
                    nil))

(defvar efrit-agent--repl-session)

(provide 'efrit-timers)

;;; efrit-timers.el ends here
