;;; efrit-timers.el --- Come back to a session later, with nobody watching -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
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
;; `efrit-timers-lapse-days'; a turn that a timer started may set at
;; most `efrit-timers-chain-max' timers in a row, of any kind, before
;; a user's own turn (so an unattended model cannot keep itself going
;; with `follow_up' every minute, or with one `schedule', 0.33.2).  A
;; one-shot's time and a repeat's interval are at most
;; `efrit-timers-max-seconds'.  A timer whose session is gone
;; (not saved, not open) is dropped at delivery with a log line; a
;; delivery that failed for another reason (an error starting the
;; turn) is tried again at the next poll.
;;
;; A due timer never interrupts a running turn and never answers a
;; pending question: it is queued on the session and starts when the
;; turn ends, as a queued input does.  A repeating timer is queued
;; once, however many intervals pass while the session is busy.
;;
;; Several Emacsen may share one `timers.json' (one data directory
;; over a synced home): the file is read again before every write and
;; merged by id against what this Emacs last read, so one Emacs's
;; save does not drop the other's new timers, and a timer the other
;; fired or cancelled (gone from the file) does not come back from
;; this one's memory to fire again.  Ids are unique per writer
;; (`efrit-shared-id-new'), so two Emacsen never mint the same one.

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

(defcustom efrit-timers-chain-max 3
  "Timers a turn started by a timer may set in a row, before a user's own turn.
The model in an unattended turn could otherwise `follow_up' itself
every minute, for ever, or `schedule' the same with one call.  nil
removes the bound."
  :type '(choice integer (const nil))
  :group 'efrit-timers)

(defconst efrit-timers-max-seconds (* 366 86400)
  "Longest `in' or `every' a timer may have, in seconds.
A time past what `format-time-string' can show (a model once sent
1e300) was saved and then broke every listing of the timers.")

(defconst efrit-timers-file-name "timers.json")

(defvar efrit-timers--list nil
  "The timers, plists, oldest first; loaded from the file on first use.
Each: (:id STRING :session ID :text T :at SECS | :every SECS :from SECS |
:daily \"HH:MM\" :set SECS :until SECS :fired SECS :by STRING
:chain N).  :chain counts the timers set in a row from timer turns.")

(defvar efrit-timers--id-counter 0
  "The counter of the last timer id this Emacs minted (see `efrit-shared-id-new').")

;;;; Ids in a file several Emacsen write
;;
;; Timers and notes (efrit-notes) each live in one JSON file that
;; several Emacsen may write, and both merge by id.  An id taken as
;; "the largest in the file plus one" is the same in two Emacsen that
;; each add an entry before seeing the other's, and the merge then
;; keeps one entry and drops the other.  So an id is a per-writer
;; prefix plus a counter: the prefix is fixed once per Emacs process
;; from its pid and start time, five base-36 characters, and the
;; counter runs past every id this process minted or holds with that
;; prefix.  A note reads `#k3x9a-7'.  Ids written before this scheme
;; are plain digits: they load as the strings "5" and stay valid,
;; compared with `equal' and never renumbered.

(defconst efrit-shared-id-prefix-length 5
  "Base-36 characters in a writer prefix: 36^5 is sixty million writers.")

(defun efrit-shared-id--base36 (n width)
  "N as WIDTH base-36 digits, the most significant first."
  (let ((digits "0123456789abcdefghijklmnopqrstuvwxyz") (out nil))
    (dotimes (_ width)
      (push (aref digits (% n 36)) out)
      (setq n (/ n 36)))
    (concat out)))

(defun efrit-shared-id--make-prefix ()
  "A writer prefix for this Emacs process, from its pid and start time."
  (efrit-shared-id--base36
   (% (logxor (* (emacs-pid) 2654435761)
              (floor (float-time (or before-init-time (current-time)))))
      (expt 36 efrit-shared-id-prefix-length))
   efrit-shared-id-prefix-length))

(defvar efrit-shared-id-prefix (efrit-shared-id--make-prefix)
  "This Emacs process's part of every timer and note id it mints.
Fixed for the life of the process: a reload keeps it, and the
counters it is paired with run on, so ids stay unique.")

(defun efrit-shared-id-new (counter)
  "The id of the entry numbered COUNTER by this writer."
  (format "%s-%d" efrit-shared-id-prefix counter))

(defun efrit-shared-id-floor (ids)
  "The largest counter among IDS that carry this writer's prefix, else 0.
A new counter starts past it, so a reload or a second Emacs that
happens to share the prefix does not mint an id the file holds."
  (let ((prefix (concat efrit-shared-id-prefix "-")) (floor 0))
    (dolist (id ids floor)
      (when (and (stringp id) (string-prefix-p prefix id))
        (setq floor (max floor (string-to-number (substring id (length prefix)))))))))

(defun efrit-shared-id-normalize (value)
  "VALUE, an id as a tool or the user wrote it, as the string the store holds; nil when it is none.
A number (an old plain id, or one the model sent as a number) is its
integer digits; a string loses surrounding blanks and a leading `#'."
  (cond ((integerp value) (number-to-string value))
        ((floatp value) (number-to-string (truncate value)))
        ((stringp value)
         (let ((s (string-trim value)))
           (when (string-prefix-p "#" s) (setq s (substring s 1)))
           (and (not (string-empty-p s)) s)))
        (t nil)))

(defvar efrit-timers--loaded nil)
(defvar efrit-timers--file-mtime nil "The file's modification time at the last read.")
(defvar efrit-timers--poll nil "The repeating poll timer, or nil.")

(defvar efrit-timers--base-ids nil
  "The ids in the file when this Emacs last read or wrote it.
What both Emacsen knew: a merge reads a timer missing from one side
as removed by that side when it is here, as added when it is not.")

(defvar efrit-timers--removed nil
  "Ids this Emacs removed since the last save; a merge must not bring them back.")

(defvar efrit-timers--read-failures 0
  "How many reads of the file in a row failed to parse.")

(defvar efrit-timers--dirty nil
  "Non-nil when a save was held back because the file did not parse; the poll tries again.")

(defconst efrit-timers-read-failures-max 3
  "Failed reads in a row after which the file is moved aside (`timers.json.broken').
One failure is not enough: a file a sync tool is still writing parses
again a moment later, and moving it aside would lose the other
Emacs's timers.")

(defvar efrit-timers-start-turn-function nil
  "Function (SESSION-ID TEXT) that starts a turn of SESSION-ID with TEXT as the input.
Returns non-nil when the turn started or was queued; nil when the
session is gone.  It signals when the start failed for another
reason, and the timer is tried again at the next poll.  The agent
interface installs it; nil means timers are recorded but never
delivered (batch tests).")

(defvar efrit-timers-queued-p-function nil
  "Function (SESSION-ID TEXT) non-nil when TEXT already waits in SESSION-ID's queue.
A repeating timer due again while its last delivery still waits is
not queued twice.  nil: never checked.")

(defvar efrit-timers-current-chain nil
  "In a turn a timer started: that timer's chain depth (0 for a user's turn).
Session-local; the agent sets it when the timer turn starts.")
(efrit-session-local 'efrit-timers-current-chain)

;;;; The file

(defun efrit-timers-file ()
  (efrit-config-data-file efrit-timers-file-name))

(defun efrit-timers--plist-from-json (obj)
  "A timer plist from the hash table OBJ.
An id written as a number by an earlier version becomes its digits
as a string: ids are strings, compared with `equal'."
  (let (out)
    (maphash (lambda (k v)
               (setq out (plist-put out (intern (concat ":" k))
                                    (cond ((eq v :null) nil)
                                          ((equal k "id") (efrit-shared-id-normalize v))
                                          (t v)))))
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

(defun efrit-timers--read-file ()
  "The timers in the file, or nil; the file's mtime is remembered.
A file that does not parse is left in place, so the next read tries
again (`efrit-timers--file-unreadable-p' is non-nil meanwhile and no
merge or save touches it); after `efrit-timers-read-failures-max'
failures in a row it is moved aside (`timers.json.broken'), so the
next save does not overwrite the user's timers with an empty list."
  (let ((file (efrit-timers-file)))
    (when (file-readable-p file)
      (condition-case err
          (let* ((obj (with-temp-buffer
                        (insert-file-contents file)
                        (json-parse-buffer :object-type 'hash-table :array-type 'list
                                           :null-object :null)))
                 (timers (mapcar #'efrit-timers--plist-from-json (gethash "timers" obj))))
            (setq efrit-timers--file-mtime (file-attribute-modification-time (file-attributes file))
                  efrit-timers--base-ids (mapcar (lambda (tm) (plist-get tm :id)) timers)
                  efrit-timers--read-failures 0)
            timers)
        (error
         (cl-incf efrit-timers--read-failures)
         ;; no remembered mtime: the file counts as changed, so the
         ;; next poll reads it again.  Comparing against the last good
         ;; mtime is not enough: a broken write in the same clock tick
         ;; as our save has the same mtime and looked unchanged.
         (setq efrit-timers--file-mtime nil)
         (if (< efrit-timers--read-failures efrit-timers-read-failures-max)
             (efrit-log 'warn "timers: %s unreadable (%s); read again at the next poll (%d of %d)"
                        file (error-message-string err) efrit-timers--read-failures efrit-timers-read-failures-max)
           (efrit-log 'warn "timers: %s unreadable (%s) %d times in a row; moved to %s.broken"
                      file (error-message-string err) efrit-timers--read-failures file)
           (ignore-errors (rename-file file (concat file ".broken") t))
           ;; the file is gone: nothing is "what both Emacsen knew",
           ;; so a merge keeps every timer this one holds
           (setq efrit-timers--read-failures 0
                 efrit-timers--base-ids nil))
         nil)))))

(defun efrit-timers--file-unreadable-p ()
  "Non-nil when the last read of the file failed and the file is still there.
Nothing is remembered about a file that failed to parse, so it counts
as changed until it parses again, is written here, or is gone."
  (and (> efrit-timers--read-failures 0) (efrit-timers--file-changed-p)))

(defun efrit-timers-load (&optional force)
  "Read the timers from the file once (again with FORCE, or when the file changed).  Never signals.
A file another Emacs changed is merged with what this one holds, as
a save does, so a timer set here and not yet saved is not lost.  A
file that does not parse changes nothing here until it parses again
or is moved aside."
  (cond
   ((or force (not efrit-timers--loaded))
    (setq efrit-timers--loaded t
          efrit-timers--list (efrit-timers--read-file)))
   ((efrit-timers--file-changed-p)
    (let* ((base efrit-timers--base-ids)
           (theirs (efrit-timers--read-file)))
      (unless (efrit-timers--file-unreadable-p)
        (setq efrit-timers--list (efrit-timers--merge efrit-timers--list theirs
                                                      base efrit-timers--removed))))))
  efrit-timers--list)

(defun efrit-timers--file-changed-p ()
  "Whether another process wrote the file since this Emacs read it."
  (let ((file (efrit-timers-file)))
    (and (file-readable-p file)
         (not (equal efrit-timers--file-mtime
                     (file-attribute-modification-time (file-attributes file)))))))

(defun efrit-timers--merge (ours theirs base-ids removed)
  "OURS and THEIRS (lists of timers) merged by id, three ways against BASE-IDS.
A timer in both keeps the later `:fired'.  One only in THEIRS was set
by the other Emacs (kept), unless its id is in REMOVED (cancelled
here).  One only in OURS is kept when the other Emacs never saw it
\(not in BASE-IDS) and dropped when it did: the other fired or
cancelled it, and it must not come back to fire again."
  (let ((out nil))
    (dolist (mine ours)
      (let* ((id (plist-get mine :id))
             (theirs-too (cl-find id theirs :key (lambda (o) (plist-get o :id)) :test #'equal)))
        (cond
         (theirs-too
          (push (if (> (or (plist-get theirs-too :fired) 0) (or (plist-get mine :fired) 0)) theirs-too mine)
                out))
         ((member id base-ids) nil)
         (t (push mine out)))))
    (dolist (tm theirs)
      (let ((id (plist-get tm :id)))
        (unless (or (member id removed)
                    (cl-find id out :key (lambda (o) (plist-get o :id)) :test #'equal))
          (push tm out))))
    (sort (nreverse out) (lambda (a b) (< (or (plist-get a :set) 0) (or (plist-get b :set) 0))))))

(defun efrit-timers-save ()
  "Write the timers to the file, merged with what another Emacs wrote meanwhile.
The write is one rename (`efrit-settings-write-json'), so the other
Emacs never reads half a file.  A file that does not parse is not
written over: the save waits (`efrit-timers--dirty') for the next poll,
when the file parses again or has been moved aside."
  (condition-case err
      (progn
        (when (efrit-timers--file-changed-p)
          (let* ((base efrit-timers--base-ids)
                 (theirs (efrit-timers--read-file)))
            (unless (efrit-timers--file-unreadable-p)
              (setq efrit-timers--list (efrit-timers--merge efrit-timers--list theirs
                                                            base efrit-timers--removed)))))
        (if (efrit-timers--file-unreadable-p)
            (progn
              (setq efrit-timers--dirty t)
              (efrit-log 'warn "timers: %s does not parse; not written over, the next poll tries again"
                         (efrit-timers-file)))
          ;; fired one-shots and lapsed schedules have nothing left to do
          (setq efrit-timers--list (cl-remove-if-not #'efrit-timers-live-p efrit-timers--list)
                efrit-timers--removed nil
                efrit-timers--dirty nil)
          (efrit-settings-write-json
           (efrit-timers-file)
           (list (cons 'version 1)
                 (cons 'timers (vconcat (mapcar #'efrit-timers--json-from-plist efrit-timers--list)))))
          (setq efrit-timers--file-mtime
                (file-attribute-modification-time (file-attributes (efrit-timers-file)))
                efrit-timers--base-ids (mapcar (lambda (tm) (plist-get tm :id)) efrit-timers--list)
                efrit-timers--read-failures 0)))
    (error (efrit-log 'warn "timers: cannot write %s: %s" (efrit-timers-file) (error-message-string err)))))

;;;; Queries

(defun efrit-timers--next-id ()
  "A fresh timer id: this writer's prefix and a counter no timer here carries."
  (setq efrit-timers--id-counter
        (1+ (max efrit-timers--id-counter
                 (efrit-shared-id-floor (mapcar (lambda (tm) (plist-get tm :id)) efrit-timers--list)))))
  (efrit-shared-id-new efrit-timers--id-counter))

(defun efrit-timers-live-p (timer &optional now)
  "Non-nil when TIMER may still fire at NOW: not lapsed, and a one-shot not fired.
nil for no TIMER: a fired one-shot is pruned from the list at the
next save, so a lookup by id finds nothing."
  (let ((now (or now (float-time))))
    (and timer
         (not (and (plist-get timer :until) (> now (plist-get timer :until))))
         (not (and (plist-get timer :at) (plist-get timer :fired))))))

(defun efrit-timers-list (&optional session-id now)
  "The timers that may still fire at NOW, of SESSION-ID or of every session, oldest first."
  (efrit-timers-load)
  (cl-remove-if-not (lambda (tm) (and (efrit-timers-live-p tm now)
                                      (or (null session-id) (equal (plist-get tm :session) session-id))))
                    efrit-timers--list))

(defun efrit-timers-get (id)
  "The timer whose id is ID (a string, or a number for an old plain id), or nil."
  (let ((id (efrit-shared-id-normalize id)))
    (and id (cl-find id (efrit-timers-load) :key (lambda (tm) (plist-get tm :id)) :test #'equal))))

(defun efrit-timers--daily-seconds (hhmm now)
  "The latest time at or before NOW with wall-clock HHMM, as seconds.
Yesterday is built with `encode-time' on day-1, which normalizes
across a month's end and a DST change; 86400 seconds back is not a
day when the clocks moved."
  (let* ((d (decode-time now))
         (hm (mapcar #'string-to-number (split-string hhmm ":")))
         (at (lambda (day) (float-time (encode-time (list 0 (cadr hm) (car hm) day
                                                          (decoded-time-month d) (decoded-time-year d)
                                                          nil -1 nil)))))
         (today (funcall at (decoded-time-day d))))
    (if (<= today now) today (funcall at (1- (decoded-time-day d))))))

(defun efrit-timers--valid-p (timer)
  "Whether TIMER's spec can be evaluated: a malformed one is skipped, not fatal for the poll."
  (or (numberp (plist-get timer :at))
      (let ((every (plist-get timer :every))) (and (numberp every) (> every 0)))
      (let ((daily (plist-get timer :daily)))
        (and (stringp daily) (string-match-p "\\`\\([01]?[0-9]\\|2[0-3]\\):[0-5][0-9]\\'" daily)))))

(defun efrit-timers-due-at (timer now)
  "The latest time, at or before NOW and not before TIMER was set, at which it is due; or nil.
Many missed firings are one: the latest."
  (when (efrit-timers--valid-p timer)
    (let* ((set (or (plist-get timer :set) 0))
           (time (cond ((plist-get timer :at))
                       ((plist-get timer :every)
                        (let ((from (or (plist-get timer :from) set)) (every (plist-get timer :every)))
                          (and (>= now from) (+ from (* every (floor (- now from) every))))))
                       ((plist-get timer :daily)
                        (efrit-timers--daily-seconds (plist-get timer :daily) now)))))
      (and time (<= time now) (>= time set) time))))

(defun efrit-timers-due (now)
  "The timers due at NOW that have not fired for that time."
  (cl-remove-if-not
   (lambda (tm)
     (let ((time (efrit-timers-due-at tm now)))
       (and time (not (and (plist-get tm :fired) (>= (plist-get tm :fired) time))))))
   (efrit-timers-list nil now)))

;;;; Setting and cancelling

(defun efrit-timers--check-count (session-id)
  (when (>= (length (efrit-timers-list session-id)) efrit-timers-max-per-session)
    (error "This session has %d timers that may still fire; cancel one first (list_timers, cancel_timer)"
           efrit-timers-max-per-session)))

(defun efrit-timers--check-spec (spec)
  "Signal when SPEC is not (:at SECS), (:every SECS) or (:daily \"HH:MM\") with sane values."
  (let ((at (plist-get spec :at)) (every (plist-get spec :every)) (daily (plist-get spec :daily)))
    (cond
     ((> (cl-count-if #'identity (list at every daily)) 1) (error "A timer is once, every, or daily, not two of them"))
     (at (unless (and (numberp at) (>= at (float-time))) (error "A one-shot timer's time must be in the future"))
         (unless (<= at (+ (float-time) efrit-timers-max-seconds))
           (error "A one-shot timer's time must be within %d days" (/ efrit-timers-max-seconds 86400))))
     (every (unless (and (numberp every) (>= every efrit-timers-min-seconds))
              (error "every must be %d seconds or more" efrit-timers-min-seconds))
            (unless (<= every efrit-timers-max-seconds)
              (error "every must be %d seconds or less" efrit-timers-max-seconds)))
     (daily (unless (and (stringp daily) (string-match-p "\\`\\([01]?[0-9]\\|2[0-3]\\):[0-5][0-9]\\'" daily))
              (error "daily is \"HH:MM\", 24-hour")))
     (t (error "A timer needs a time: once, every, or daily")))))

(defun efrit-timers--check-chain (by)
  "Signal when a timer set BY the model from a timer's turn would exceed the chain bound.
Every kind counts: a `schedule' from a timer turn is a `follow_up'
that repeats, and the bound once covered one-shots only."
  (when (and efrit-timers-chain-max (equal by "model") efrit-timers-current-chain
             (>= efrit-timers-current-chain efrit-timers-chain-max))
    (error "This turn was started by a timer that %d earlier timer turns set in a row; no further follow_up or schedule until the user takes a turn"
           efrit-timers-current-chain)))

(defun efrit-timers-set (session-id text spec &optional by)
  "Set a timer on SESSION-ID: TEXT is the input when it fires; SPEC is
\(:at SECS), (:every SECS) or (:daily \"HH:MM\").  BY names who set it
\(\"model\", a device label, nil for the user).  Returns the timer.
Signals on a bad SPEC, an empty TEXT, a full session, or a timer
that would extend a chain of timer turns past `efrit-timers-chain-max'."
  (efrit-timers-load)
  (unless (and (stringp text) (not (string-empty-p (string-trim text))))
    (error "A timer needs a text for its turn"))
  (efrit-timers--check-spec spec)
  (efrit-timers--check-count session-id)
  (efrit-timers--check-chain by)
  (let* ((now (float-time))
         (timer (append (list :id (efrit-timers--next-id) :session session-id
                              :text (substring-no-properties text) :set now :by by)
                        spec
                        (when (plist-get spec :every)
                          (list :from (+ now (plist-get spec :every))))
                        (when (and efrit-timers-current-chain (equal by "model"))
                          (list :chain (1+ efrit-timers-current-chain)))
                        (when (and (not (plist-get spec :at)) efrit-timers-lapse-days
                                   (equal by "model"))
                          (list :until (+ now (* efrit-timers-lapse-days 86400))))))
         ;; described before it is saved: a time the clock cannot
         ;; show must not reach the file
         (description (efrit-timers-describe timer)))
    (setq efrit-timers--list (append efrit-timers--list (list timer)))
    (efrit-timers-save)
    (efrit-log 'info "timers: #%s set on %s (%s)" (plist-get timer :id) session-id description)
    (efrit-publish 'timer-set `((:session-id . ,session-id) (:id . ,(plist-get timer :id))
                                (:text . ,text) (:at . ,(plist-get spec :at)) (:every . ,(plist-get spec :every))))
    (efrit-publish 'note `((:session-id . ,session-id) (:kind . timer) (:face . shadow)
                           (:text . ,(format "⏲ timer #%s set: %s" (plist-get timer :id) description))))
    (efrit-timers-ensure-poll)
    timer))

(defun efrit-timers-cancel (id &optional session-id)
  "Cancel timer ID.  Returns the timer, or signals when there is none that may fire.
With SESSION-ID, only a timer of that session: the model cancels its
own session's timers, not another's."
  (let ((timer (efrit-timers-get id)))
    (unless (and timer (efrit-timers-live-p timer))
      (error "No timer %s that may still fire" id))
    (when (and session-id (not (equal session-id (plist-get timer :session))))
      (error "Timer %s belongs to another session" id))
    (setq efrit-timers--list (cl-remove timer efrit-timers--list))
    (push (plist-get timer :id) efrit-timers--removed)
    (efrit-timers-save)
    (efrit-log 'info "timers: #%s cancelled" (plist-get timer :id))
    (efrit-publish 'timer-cancelled `((:session-id . ,(plist-get timer :session)) (:id . ,(plist-get timer :id))))
    timer))

(defun efrit-timers-rekey-session (old-id new-id)
  "Move OLD-ID's timers to NEW-ID (a handoff renamed the session).  Returns how many."
  (efrit-timers-load)
  (let ((n 0))
    (setq efrit-timers--list
          (mapcar (lambda (tm)
                    (if (equal (plist-get tm :session) old-id)
                        (progn (cl-incf n) (plist-put (copy-sequence tm) :session new-id))
                      tm))
                  efrit-timers--list))
    (when (> n 0) (efrit-timers-save))
    n))

(defun efrit-timers-describe (timer)
  "TIMER in one line."
  (let ((text (truncate-string-to-width (or (plist-get timer :text) "") 60 nil nil "…")))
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

(defun efrit-timers-turn-text (timer)
  "The user-side text a TIMER's turn starts with."
  (format "[timer #%s, set %s: %s]" (plist-get timer :id)
          (format-time-string "%Y-%m-%d %H:%M" (plist-get timer :set))
          (plist-get timer :text)))

(defun efrit-timers-fire (now)
  "Deliver every timer due at NOW.  Returns the timers delivered.
A session that is gone loses the timer; a start that failed for
another reason (the function signalled) keeps it for the next poll;
a repeating timer whose last delivery still waits in the session's
queue is marked fired for this interval without a second copy."
  (let (fired changed)
    (dolist (timer (efrit-timers-due now))
      (let* ((time (efrit-timers-due-at timer now))
             (session-id (plist-get timer :session))
             (text (efrit-timers-turn-text timer))
             (outcome
              (cond
               ((null efrit-timers-start-turn-function) 'nobody)
               ((and efrit-timers-queued-p-function
                     (not (plist-get timer :at))
                     (ignore-errors (funcall efrit-timers-queued-p-function session-id text)))
                'already-queued)
               (t (condition-case err
                      (if (funcall efrit-timers-start-turn-function session-id text) 'started 'gone)
                    (error (efrit-log 'warn "timers: #%s could not start its turn: %s; next poll tries again"
                                      (plist-get timer :id) (error-message-string err))
                           'failed))))))
        (cl-flet ((mark-fired ()
                    ;; `plist-put' on a plist without the key conses a new
                    ;; head in principle; the stored list cell is replaced
                    (let ((updated (plist-put (copy-sequence timer) :fired time)))
                      (setq efrit-timers--list (mapcar (lambda (tm) (if (eq tm timer) updated tm)) efrit-timers--list))
                      (setq timer updated changed t))))
          (pcase outcome
            ('nobody (efrit-log 'debug "timers: #%s due, nothing delivers" (plist-get timer :id)))
            ('failed nil)
            ('already-queued
             (mark-fired)
             (efrit-log 'info "timers: #%s due again while its last turn waits; not queued twice" (plist-get timer :id)))
            ('started
             (mark-fired)
             (push timer fired)
             (efrit-log 'info "timers: #%s fired for %s" (plist-get timer :id) session-id)
             (efrit-publish 'timer-fired `((:session-id . ,session-id) (:id . ,(plist-get timer :id))
                                           (:text . ,(plist-get timer :text)))))
            ('gone
             ;; the session is gone: the timer goes with it
             (efrit-log 'warn "timers: #%s dropped, session %s is gone" (plist-get timer :id) session-id)
             (push (plist-get timer :id) efrit-timers--removed)
             (setq efrit-timers--list (cl-remove timer efrit-timers--list)
                   changed t))))))
    (when changed (efrit-timers-save))
    (nreverse fired)))

(defun efrit-timers--poll ()
  "Deliver what is due; stop polling when no timer can fire any more.
A save held back by a file that did not parse is tried again first."
  (when efrit-timers--dirty (efrit-timers-save))
  (condition-case err
      (efrit-timers-fire (float-time))
    (error (efrit-log 'warn "timers: poll failed: %s" (error-message-string err))))
  (unless (and efrit-timers-enabled (or (efrit-timers-list) efrit-timers--dirty))
    (efrit-timers-stop-poll)))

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
        ((and (stringp value) (string-match-p "\\`[0-9.]+\\'" value)) (string-to-number value))
        (t nil)))

(defun efrit-timers-handle-follow-up (input)
  "The follow_up tool: INPUT has in (seconds) and text."
  (let ((in (efrit-timers--number (cdr (assoc "in" input))))
        (text (cdr (assoc "text" input))))
    (unless (and (numberp in) (>= in efrit-timers-min-seconds))
      (error "in must be %d seconds or more: timers are looked at once a minute" efrit-timers-min-seconds))
    (let ((timer (efrit-timers-set (efrit-timers--tool-session) text (list :at (+ (float-time) in)) "model")))
      (format "Timer #%s set, %s. cancel_timer with that id stops it. Do not wait for it: go on, or end the turn."
              (plist-get timer :id) (efrit-timers-describe timer)))))

(defun efrit-timers-handle-schedule (input)
  "The schedule tool: INPUT has every (seconds) or daily (\"HH:MM\"), and text."
  (let ((every (efrit-timers--number (cdr (assoc "every" input))))
        (daily (cdr (assoc "daily" input)))
        (text (cdr (assoc "text" input))))
    (let ((spec (cond ((and every daily) (error "Give every or daily, not both"))
                      (every (list :every every))
                      (daily (list :daily daily))
                      (t (error "every is %d seconds or more; daily is \"HH:MM\"" efrit-timers-min-seconds)))))
      (let ((timer (efrit-timers-set (efrit-timers--tool-session) text spec "model")))
        (format "Timer #%s set, %s. cancel_timer with that id stops it."
                (plist-get timer :id) (efrit-timers-describe timer))))))

(defun efrit-timers-handle-cancel (input)
  (let ((id (efrit-shared-id-normalize (cdr (assoc "id" input)))))
    (unless id (error "id is required"))
    (let ((timer (efrit-timers-cancel id (efrit-timers--tool-session))))
      (format "Timer #%s cancelled." (plist-get timer :id)))))

(defun efrit-timers-handle-list (_input)
  (let ((timers (efrit-timers-list (ignore-errors (efrit-timers--tool-session)))))
    (if (null timers) "No timers on this session."
      (mapconcat (lambda (tm) (format "#%s %s" (plist-get tm :id) (efrit-timers-describe tm))) timers "\n"))))

(declare-function efrit-register-tool "efrit-tool-registry")

;;;###autoload
(defun efrit-timers-ensure-tools ()
  "Register follow_up, schedule, cancel_timer and list_timers.  Idempotent."
  (interactive)
  (require 'efrit-tool-registry)
  (when efrit-timers-enabled
    (efrit-register-tool "follow_up"
                         :description (format "Come back to this session later, with nobody watching: after IN seconds (%d or more) a new turn starts with TEXT as the user's input, prompts answered by policy. Only for what waits on time or on someone else (a build, a reply, a deploy), or a reminder the user asked for; never to split work you can do now. Do not poll: set it, then go on or end the turn. A turn that a timer started may set at most %s further timers in a row." efrit-timers-min-seconds (or efrit-timers-chain-max "any number of"))
                         :input-schema '(("type" . "object")
                                         ("properties" . (("in" . (("type" . "number") ("description" . "Seconds from now")))
                                                          ("text" . (("type" . "string") ("description" . "What to do then")))))
                                         ("required" . ["in" "text"]))
                         :function #'efrit-timers-handle-follow-up :class 'write :package 'efrit-timers)
    (efrit-register-tool "schedule"
                         :description (format "Do TEXT again and again in this session, with nobody watching: every EVERY seconds (%d or more), or daily at DAILY (\"HH:MM\", local time). Only when the user asked for it. A schedule you set lapses after %s days; the user can set one that does not (M-x efrit-timers-add)."
                                              efrit-timers-min-seconds (or efrit-timers-lapse-days "∞"))
                         :input-schema '(("type" . "object")
                                         ("properties" . (("every" . (("type" . "number") ("description" . "Seconds between two times")))
                                                          ("daily" . (("type" . "string") ("description" . "\"HH:MM\" each day")))
                                                          ("text" . (("type" . "string") ("description" . "What to do each time")))))
                                         ("required" . ["text"]))
                         :function #'efrit-timers-handle-schedule :class 'write :package 'efrit-timers)
    (efrit-register-tool "cancel_timer"
                         :description "Stop a timer of this session that follow_up or schedule set."
                         :input-schema '(("type" . "object")
                                         ("properties" . (("id" . (("type" . "string") ("description" . "The timer's id, as follow_up, schedule or list_timers gave it (\"k3x9a-7\" for #k3x9a-7)")))))
                                         ("required" . ["id"]))
                         :function #'efrit-timers-handle-cancel :class 'write :package 'efrit-timers)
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
          (insert (format "%-9s %-28s %-8s %s\n" "id" "session" "by" "when / what"))
          (dolist (tm timers)
            (insert (format "%-9s %-28s %-8s %s\n" (plist-get tm :id)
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
                (choices (mapcar (lambda (tm) (cons (format "#%s %s" (plist-get tm :id) (efrit-timers-describe tm))
                                                    (plist-get tm :id)))
                                 timers)))
           (unless choices (user-error "No timers"))
           (cdr (assoc (completing-read "Cancel timer: " choices nil t) choices)))))
  (message "efrit: timer #%s cancelled" (plist-get (efrit-timers-cancel id) :id)))

;;;###autoload
(defun efrit-timers-add (session-id text when)
  "Set a timer on SESSION-ID for TEXT at WHEN, from Lisp or interactively.
WHEN is seconds from now (a number, `efrit-timers-min-seconds' or
more), \"HH:MM\" for daily, or \"every N\" for every N seconds.  A
timer the user sets never lapses."
  (interactive
   (list (if (and (boundp 'efrit-agent--repl-session) efrit-agent--repl-session)
             (efrit-repl-session-id efrit-agent--repl-session)
           (read-string "Session id: "))
         (read-string "Text for the turn: ")
         (let ((s (string-trim (read-string "In how many seconds, \"HH:MM\" for daily, or \"every N\": "))))
           (cond ((string-match "\\`every +\\([0-9]+\\)\\'" s) (list :every (string-to-number (match-string 1 s))))
                 ((string-match-p "\\`[0-9]+:[0-9]+\\'" s) s)
                 ((string-match-p "\\`[0-9]+\\'" s) (string-to-number s))
                 (t (user-error "Not a time: %s" s))))))
  (efrit-timers-set session-id text
                    (cond ((and (listp when) (plist-get when :every)) when)
                          ((stringp when) (list :daily when))
                          ((and (numberp when) (>= when efrit-timers-min-seconds))
                           (list :at (+ (float-time) when)))
                          (t (user-error "Seconds from now must be %d or more" efrit-timers-min-seconds)))
                    nil))

(defvar efrit-agent--repl-session)

(provide 'efrit-timers)

;;; efrit-timers.el ends here
