;;; test-timers.el --- follow_up / schedule timers -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-timers)
(require 'efrit-events)

(defmacro test-timers--with-store (&rest body)
  "Run BODY with the timers in a throwaway data directory and no poll."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-timers" t))
          (efrit-timers--list nil) (efrit-timers--loaded nil)
          (efrit-timers--poll nil)
          (efrit-timers-start-turn-function nil))
     (unwind-protect (progn ,@body)
       (efrit-timers-stop-poll)
       (delete-directory efrit-data-directory t))))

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
                (should (= 1 (plist-get a :id)))
                (should (= 3 (plist-get c :id)))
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
                (should (equal "check the build" (plist-get (efrit-timers-get 1) :text)))
                (efrit-timers-cancel 1)
                (should (= 1 (length (efrit-timers-list "s1"))))
                (should-error (efrit-timers-cancel 1))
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
          (should (member (cons "s1" "[timer #1, set") (mapcar (lambda (d) (cons (car d) (substring (cdr d) 0 14))) delivered)))
          (should (cl-some (lambda (d) (string-match-p "ping\\]$" (cdr d))) delivered))
          (should (cl-some (lambda (d) (string-match-p "tick\\]$" (cdr d))) delivered)))
        ;; the one-shot fired: it may not fire again, the gone session's timer is dropped
        (should-not (efrit-timers-live-p (efrit-timers-get (plist-get a :id))))
        (should-not (efrit-timers-get (plist-get c :id)))
        ;; Emacs was away for 10 intervals: one firing, at the latest due time
        (setq delivered nil)
        (let ((fired (efrit-timers-fire (+ now 1050))))
          (should (= 1 (length fired)))
          (should (= (plist-get (car fired) :fired) (+ (plist-get b :from) 900)))
          (should (= 1 (length delivered))))
        ;; the same time again: nothing
        (should (null (efrit-timers-fire (+ now 1050))))))))

(ert-deftest test-timers-tools-validate-and-set ()
  "follow_up refuses a short delay and empty text; schedule refuses both
every and daily; both set timers on the tool's session; list and cancel work."
  (test-timers--with-store
    (let ((efrit-current-session-id "tool-s"))
      (should-error (efrit-timers-handle-follow-up '(("in" . 5) ("text" . "x"))))
      (should-error (efrit-timers-handle-follow-up '(("in" . 600) ("text" . " "))))
      (should (string-match-p "Timer #1 set, once at" (efrit-timers-handle-follow-up '(("in" . 600) ("text" . "look at the build")))))
      (should-error (efrit-timers-handle-schedule '(("every" . 600) ("daily" . "07:00") ("text" . "x"))))
      (should-error (efrit-timers-handle-schedule '(("daily" . "25:00") ("text" . "x"))))
      (should (string-match-p "Timer #2 set, daily at 07:00" (efrit-timers-handle-schedule '(("daily" . "07:00") ("text" . "triage")))))
      ;; a number may come as a string from JSON
      (should (string-match-p "every 10 min" (efrit-timers-handle-schedule '(("every" . "600") ("text" . "poll")))))
      (should (string-match-p "#1 .*#2 .*#3" (replace-regexp-in-string "\n" " " (efrit-timers-handle-list nil))))
      (should (equal "Timer #2 cancelled." (efrit-timers-handle-cancel '(("id" . 2)))))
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
