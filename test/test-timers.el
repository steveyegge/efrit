;;; test-timers.el --- follow_up / schedule timers -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-timers)
(require 'efrit-events)

(defmacro test-timers--with-store (&rest body)
  "Run BODY with the timers in a throwaway data directory and no poll.
This Emacs mints ids ta-1, ta-2, ..."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-timers" t))
          (efrit-timers--list nil) (efrit-timers--loaded nil)
          (efrit-timers--file-mtime nil) (efrit-timers--base-ids nil) (efrit-timers--removed nil)
          (efrit-timers--read-failures 0) (efrit-timers--dirty nil)
          (efrit-timers--poll nil)
          (efrit-shared-id-prefix "ta") (efrit-timers--id-counter 0)
          (efrit-timers-start-turn-function nil)
          (efrit-timers-queued-p-function nil)
          (efrit-timers-current-chain nil))
     (unwind-protect (progn ,@body)
       (efrit-timers-stop-poll)
       (delete-directory efrit-data-directory t))))

(defmacro test-timers--as-other-emacs (&rest body)
  "Run BODY as a second Emacs on the same file: fresh memory, same data directory.
The other Emacs mints ids tb-1, tb-2, ..."
  (declare (indent 0))
  `(let ((efrit-timers--list nil) (efrit-timers--loaded nil)
         (efrit-timers--file-mtime nil) (efrit-timers--base-ids nil) (efrit-timers--removed nil)
         (efrit-shared-id-prefix "tb") (efrit-timers--id-counter 0))
     ,@body))

(defvar test-timers--touch-count 0)

(defun test-timers--touch-file-older ()
  "Make the timers file's mtime differ from any time this test saw before.
Two writes within the same second share an mtime on coarse
filesystems; the other Emacs's write is given a time further in the
past at each call, so every write is seen as a change."
  (cl-incf test-timers--touch-count)
  (set-file-times (efrit-timers-file) (time-subtract (current-time) (* 1000 test-timers--touch-count))))

(ert-deftest test-timers-set-list-cancel-and-persist ()
  "A timer is set with its session, listed, cancelled; the file keeps it
across a reload; the per-session cap holds."
  (test-timers--with-store
    (let ((efrit-timers-max-per-session 2) (events nil))
      (let ((l (lambda (e) (push (alist-get :type e) events))))
        (efrit-subscribe 'timer-set l)
        (efrit-subscribe 'timer-cancelled l)
        (unwind-protect
            (progn
              (let ((a (efrit-timers-set "s1" "check the build" (list :at (+ (float-time) 600)) "model"))
                    (b (efrit-timers-set "s1" "triage" (list :daily "07:30") "model"))
                    (c (efrit-timers-set "s2" "other" (list :every 3600) nil)))
                (should (equal "ta-1" (plist-get a :id)))
                (should (equal "ta-3" (plist-get c :id)))
                ;; the model's repeating timer lapses; the user's does not
                (should (plist-get b :until))
                (should-not (plist-get c :until))
                (should (= 2 (length (efrit-timers-list "s1"))))
                (should (= 3 (length (efrit-timers-list))))
                (should-error (efrit-timers-set "s1" "one too many" (list :at (+ (float-time) 600)) "model"))
                (should (string-match-p "daily at 07:30: triage" (efrit-timers-describe b)))
                ;; reload from the file
                (setq efrit-timers--list nil efrit-timers--loaded nil)
                (should (= 3 (length (efrit-timers-list))))
                (should (equal "check the build" (plist-get (efrit-timers-get "ta-1") :text)))
                (efrit-timers-cancel "ta-1")
                (should (= 1 (length (efrit-timers-list "s1"))))
                (should-error (efrit-timers-cancel "ta-1"))
                (should (memq 'timer-set events))
                (should (memq 'timer-cancelled events))))
          (efrit-unsubscribe 'timer-set l)
          (efrit-unsubscribe 'timer-cancelled l))))))

(ert-deftest test-timers-due-and-fire-collapse-missed ()
  "A one-shot fires once, when due, and delivers its text to the session;
an interval timer missed many times fires once at the latest due time;
a timer whose session is gone is dropped."
  (test-timers--with-store
    (let* ((now (float-time)) (delivered nil)
           (efrit-timers-start-turn-function
            (lambda (id text) (push (cons id text) delivered) (not (equal id "gone")))))
      (let ((a (efrit-timers-set "s1" "ping" (list :at (+ now 100)) "model"))
            (b (efrit-timers-set "s1" "tick" (list :every 100) "model"))
            (c (efrit-timers-set "gone" "nobody" (list :at (+ now 100)) "model")))
        ;; nothing is due yet
        (should (null (efrit-timers-due now)))
        (should (null (efrit-timers-fire (+ now 50))))
        ;; at +101 the one-shot and the first tick are due (the tick's
        ;; :from is set from the clock, a hair after NOW)
        (let ((fired (efrit-timers-fire (+ now 101))))
          (should (= 2 (length fired)))
          (should (member (cons "s1" "[timer #ta-1, set") (mapcar (lambda (d) (cons (car d) (substring (cdr d) 0 17))) delivered)))
          (should (cl-some (lambda (d) (string-match-p "ping\\]$" (cdr d))) delivered))
          (should (cl-some (lambda (d) (string-match-p "tick\\]$" (cdr d))) delivered)))
        ;; the one-shot fired: it is gone from the list at the save, so
        ;; it cannot fire again; the gone session's timer is dropped too
        (should-not (efrit-timers-live-p (efrit-timers-get (plist-get a :id))))
        (should-not (efrit-timers-get (plist-get a :id)))
        (should-not (efrit-timers-get (plist-get c :id)))
        (should (equal (list (plist-get b :id)) (mapcar (lambda (tm) (plist-get tm :id)) (efrit-timers-list))))
        ;; Emacs was away for 10 intervals: one firing, at the latest due time
        (setq delivered nil)
        (let ((fired (efrit-timers-fire (+ now 1050))))
          (should (= 1 (length fired)))
          (should (= (plist-get (car fired) :fired) (+ (plist-get b :from) 900)))
          (should (= 1 (length delivered))))
        ;; the same time again: nothing
        (should (null (efrit-timers-fire (+ now 1050))))))))

(ert-deftest test-timers-fire-outcomes-keep-or-queue ()
  "A start that signals keeps the timer for the next poll; a repeating
timer whose last delivery still waits is marked fired without a second
copy; a one-shot is delivered even when a copy waits."
  (test-timers--with-store
    (let* ((now (float-time)) (delivered nil) (fail t) (queued t)
           (efrit-timers-start-turn-function
            (lambda (id text) (when fail (error "no buffer yet")) (push (cons id text) delivered) t))
           (efrit-timers-queued-p-function (lambda (_id _text) queued)))
      (let ((a (efrit-timers-set "s1" "ping" (list :at (+ now 100)) "model"))
            (b (efrit-timers-set "s1" "tick" (list :every 100) "model")))
        ;; the one-shot's start fails: nothing delivered, the timer stays
        (should (null (efrit-timers-fire (+ now 101))))
        (should (efrit-timers-live-p (efrit-timers-get (plist-get a :id))))
        (should-not (plist-get (efrit-timers-get (plist-get a :id)) :fired))
        ;; the repeating one was due too and its last copy "waits": fired for this interval, not delivered
        (should (plist-get (efrit-timers-get (plist-get b :id)) :fired))
        (should (null delivered))
        ;; the next poll: the one-shot starts, the tick is not due again
        (setq fail nil)
        (should (= 1 (length (efrit-timers-fire (+ now 110)))))
        (should (equal "s1" (car (car delivered))))
        (should (string-match-p "ping\\]\\'" (cdr (car delivered))))
        (should-not (efrit-timers-get (plist-get a :id)))
        ;; a later interval with nothing queued: delivered
        (setq queued nil delivered nil)
        (should (= 1 (length (efrit-timers-fire (+ now 250)))))
        (should (string-match-p "tick\\]\\'" (cdr (car delivered))))))))

(ert-deftest test-timers-two-emacsen-share-the-file ()
  "Two Emacsen on one timers.json: a timer the other set survives this
one's save; a timer the other fired or cancelled does not come back
from this one's memory; a timer cancelled here does not come back from
the other's write."
  (test-timers--with-store
    (let ((now (float-time)))
      (efrit-timers-set "s1" "ours-1" (list :at (+ now 600)))
      (efrit-timers-set "s1" "ours-2" (list :at (+ now 700)))
      (efrit-timers-save)
      ;; the other Emacs: reads the file, cancels ta-1, adds tb-1, writes
      (test-timers--as-other-emacs
        (should (= 2 (length (efrit-timers-list))))
        (efrit-timers-cancel "ta-1")
        (efrit-timers-set "s2" "theirs-3" (list :at (+ now 800)))
        (test-timers--touch-file-older))
      ;; this Emacs still holds ta-1 and ta-2 in memory; a read merges
      (let ((ids (mapcar (lambda (tm) (plist-get tm :id)) (efrit-timers-list))))
        (should (equal '("ta-2" "tb-1") ids)))
      ;; this Emacs cancels ta-2 and sets ta-3; the other's tb-1 stays
      (efrit-timers-cancel "ta-2")
      (efrit-timers-set "s1" "ours-4" (list :at (+ now 900)))
      (test-timers--as-other-emacs
        (should (equal '("tb-1" "ta-3") (mapcar (lambda (tm) (plist-get tm :id)) (efrit-timers-list)))))
      ;; a timer this Emacs set but did not yet save survives the
      ;; other's write (a save merges before writing)
      (let ((efrit-timers-start-turn-function nil))
        (test-timers--as-other-emacs
          (efrit-timers-cancel "tb-1")
          (test-timers--touch-file-older))
        (should (equal '("ta-3") (mapcar (lambda (tm) (plist-get tm :id)) (efrit-timers-list))))))))

(ert-deftest test-timers-chain-bound ()
  "A timer the model sets from a timer's turn records the chain depth,
repeating ones included; past `efrit-timers-chain-max' every kind is
refused; a user's timer is not bound; nil removes the bound."
  (test-timers--with-store
    (let ((efrit-timers-chain-max 2) (now (float-time)))
      ;; a user's turn (no chain): a plain one-shot
      (should-not (plist-get (efrit-timers-set "s1" "a" (list :at (+ now 600)) "model") :chain))
      ;; the turn that timer started: depth 1
      (let ((efrit-timers-current-chain 1))
        (should (= 2 (plist-get (efrit-timers-set "s1" "b" (list :at (+ now 600)) "model") :chain)))
        (should (= 2 (plist-get (efrit-timers-set "s1" "b2" (list :every 600) "model") :chain))))
      (let ((efrit-timers-current-chain 2) (efrit-timers-max-per-session 20))
        (should-error (efrit-timers-set "s1" "c" (list :at (+ now 600)) "model"))
        ;; a schedule from a timer turn is a follow_up that repeats:
        ;; bound the same way, in both forms the tool takes
        (should-error (efrit-timers-set "s1" "e" (list :every 600) "model"))
        (should-error (efrit-timers-set "s1" "e" (list :daily "07:30") "model"))
        (let ((efrit-current-session-id "s1"))
          (should-error (efrit-timers-handle-schedule '(("every" . 60) ("text" . "poll")))))
        ;; the user is not bound
        (should (efrit-timers-set "s1" "d" (list :at (+ now 600)) nil))
        (should (efrit-timers-set "s1" "d2" (list :every 600) nil))
        (let ((efrit-timers-chain-max nil))
          (should (efrit-timers-set "s1" "f" (list :at (+ now 600)) "model")))))))

(ert-deftest test-timers-validation-and-broken-file ()
  "A bad spec is refused before anything is written; an unreadable file
is left for two more reads, then moved aside, and the timers start
empty instead of being lost at the next save; an invalid timer in the
file is skipped by the poll."
  (test-timers--with-store
    (let ((now (float-time)))
      (should-error (efrit-timers-set "s1" "x" (list :at (- now 10))))
      (should-error (efrit-timers-set "s1" "x" (list :every 10)))
      (should-error (efrit-timers-set "s1" "x" (list :daily "7:60")))
      (should-error (efrit-timers-set "s1" "x" (list :at (+ now 600) :every 600)))
      (should-error (efrit-timers-set "s1" "  " (list :at (+ now 600))))
      (should-not (file-exists-p (efrit-timers-file)))
      ;; garbage in the file
      (make-directory (file-name-directory (efrit-timers-file)) t)
      (with-temp-file (efrit-timers-file) (insert "{not json"))
      (setq efrit-timers--loaded nil)
      (should (null (efrit-timers-list)))
      ;; one failed read keeps the file: a sync tool may still be writing it
      (should (file-exists-p (efrit-timers-file)))
      (should-not (file-exists-p (concat (efrit-timers-file) ".broken")))
      (should (null (efrit-timers-list)))
      (should (file-exists-p (efrit-timers-file)))
      (should (null (efrit-timers-list)))
      (should (file-exists-p (concat (efrit-timers-file) ".broken")))
      (should-not (file-exists-p (efrit-timers-file)))
      ;; a timer with a malformed spec in the file: listed, never due;
      ;; the plain numeric ids of an older file load as strings
      (with-temp-file (efrit-timers-file)
        (insert (json-serialize `((version . 1)
                                  (timers . [((id . 1) (session . "s1") (text . "bad") (every . "soon") (set . ,now))
                                             ((id . 2) (session . "s1") (text . "good") (at . ,(+ now 100)) (set . ,now))])))))
      (setq efrit-timers--loaded nil)
      (should (= 2 (length (efrit-timers-list))))
      (should (equal '("2") (mapcar (lambda (tm) (plist-get tm :id)) (efrit-timers-due (+ now 200))))))))

(ert-deftest test-timers-tools-validate-and-set ()
  "follow_up refuses a short delay and empty text; schedule refuses both
every and daily; both set timers on the tool's session; list and cancel work."
  (test-timers--with-store
    (let ((efrit-current-session-id "tool-s"))
      (should-error (efrit-timers-handle-follow-up '(("in" . 5) ("text" . "x"))))
      (should-error (efrit-timers-handle-follow-up '(("in" . 600) ("text" . " "))))
      (should (string-match-p "Timer #ta-1 set, once at" (efrit-timers-handle-follow-up '(("in" . 600) ("text" . "look at the build")))))
      (should-error (efrit-timers-handle-schedule '(("every" . 600) ("daily" . "07:00") ("text" . "x"))))
      (should-error (efrit-timers-handle-schedule '(("daily" . "25:00") ("text" . "x"))))
      (should (string-match-p "Timer #ta-2 set, daily at 07:00" (efrit-timers-handle-schedule '(("daily" . "07:00") ("text" . "triage")))))
      ;; a number may come as a string from JSON
      (should (string-match-p "every 10 min" (efrit-timers-handle-schedule '(("every" . "600") ("text" . "poll")))))
      (should (string-match-p "#ta-1 .*#ta-2 .*#ta-3" (replace-regexp-in-string "\n" " " (efrit-timers-handle-list nil))))
      (should (equal "Timer #ta-2 cancelled." (efrit-timers-handle-cancel '(("id" . "ta-2")))))
      (should (= 2 (length (efrit-timers-list "tool-s")))))))

(ert-deftest test-timers-register-tools ()
  (require 'efrit-tool-registry)
  (let ((efrit-tool-registry nil))
    (efrit-timers-ensure-tools)
    (should (efrit-registered-tool-get "follow_up"))
    (should (efrit-registered-tool-get "schedule"))
    (should (eq 'write (efrit-tool-registry-class "schedule")))
    (should (eq 'read (efrit-tool-registry-class "list_timers")))))

(provide 'test-timers)
;;; test-timers.el ends here
