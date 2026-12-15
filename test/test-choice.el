;;; test-choice.el --- efrit-choice: one chooser for every question -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'efrit-choice)
(require 'efrit-tool-confirm-action)

(ert-deftest test-choice-keys-are-assigned-and-unique ()
  "Items without keys get 1-9 then a-z, skipping efrit's own keys and
any the caller gave; given keys are kept."
  (let ((items (efrit-choice--assign-keys
                (append (list '("n" "no" no) '("yes" yes) '("maybe" maybe t))
                        (cl-loop for i from 1 to 12 collect (list (format "item %d" i) i))))))
    (should (equal "n" (nth 0 (nth 0 items))))
    (should (equal "1" (nth 0 (nth 1 items))))
    (should (eq t (nth 3 (nth 2 items))))
    (let ((keys (mapcar #'car items)))
      (should (= (length keys) (length (delete-dups (copy-sequence keys)))))
      (should-not (cl-intersection keys efrit-choice--reserved-keys :test #'equal)))))

(ert-deftest test-choice-read-falls-back-without-a-display ()
  "In batch the chooser uses read-multiple-choice / completing-read-multiple
and returns the value(s); multi preselects; C-g is `cancelled'."
  (cl-letf (((symbol-function 'read-multiple-choice)
             (lambda (_prompt choices &rest _) (assq ?y choices))))
    (should (eq 'yes (efrit-choice-read "Install?" '(("y" "yes" yes) ("n" "no" no))))))
  (cl-letf (((symbol-function 'completing-read-multiple)
             (lambda (_prompt _table &rest args)
               ;; the preselected set is offered as the initial input
               (should (equal "beta" (nth 2 args)))
               (list "alpha" "beta"))))
    (should (equal '(a b) (efrit-choice-read "Which?" '(("alpha" a) ("beta" b t) ("gamma" c)) :multi t))))
  (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) (signal 'quit nil))))
    (should (eq 'cancelled (efrit-choice-read "Install?" '(("y" "yes" yes) ("n" "no" no)))))))

(defmacro test-choice--with-stubbed-menu (opened &rest body)
  "Run BODY with the menu machinery stubbed and timers run at once.
OPENED collects the headings of the choosers that reached
`efrit-choice--define-menu', newest first.  `run-at-time' calls its
function on the spot, so what the timers would do happens inside the
test (a stub that returned nil hid a reopen that signalled)."
  (declare (indent 1))
  `(let ((,opened nil) (efrit-choice--deferred nil) (efrit-choice--on-answer nil)
         (efrit-choice--key nil)
         (efrit-choice--answer nil) (efrit-choice--heading nil) (efrit-prompt--owner nil))
     (cl-letf (((symbol-function 'efrit-choice--menu-available-p) (lambda () t))
               ((symbol-function 'efrit-choice--define-menu)
                (lambda () (push efrit-choice--heading ,opened) t))
               ((symbol-function 'efrit-choice-menu) (lambda () (interactive)))
               ((symbol-function 'run-at-time) (lambda (_secs _repeat fn &rest args) (apply fn args) nil)))
       (unwind-protect
           (progn ,@body)
         (efrit-choice-close)
         (efrit-unsubscribe 'prompt-closed #'efrit-choice--open-deferred)))))

(ert-deftest test-choice-open-waits-for-the-modal-prompt ()
  "A non-blocking chooser asked for while a modal prompt is up does not
open (the two would share the menu state and the keyboard; 2026-11-11
the second one died with `stringp, nil').  It opens when the prompt
closes, once; a close in between forgets it."
  (test-choice--with-stubbed-menu opened
    ;; a prompt is open: deferred, nothing defined
    (let ((efrit-prompt--owner "other-session"))
      (should-not (efrit-choice-open "Which?" '(("a" a) ("b" b)) #'ignore))
      (should efrit-choice--deferred)
      (should (null opened)))
    ;; the prompt closes: the chooser opens now, once
    (efrit-publish 'prompt-closed '((:label . "x")))
    (should (null efrit-choice--deferred))
    (should (equal '("Which?") opened))
    (efrit-choice--open-deferred)
    (should (equal '("Which?") opened))
    (efrit-choice-close)
    ;; direct: with no prompt it opens at once
    (should (efrit-choice-open "Direct?" '(("a" a) ("b" b)) #'ignore))
    (should (equal '("Direct?" "Which?") opened))
    (efrit-choice-close)
    ;; deferred then closed: forgotten
    (let ((efrit-prompt--owner "other-session"))
      (efrit-choice-open "Again?" '(("a" a)) #'ignore)
      (should efrit-choice--deferred)
      (efrit-choice-close)
      (should (null efrit-choice--deferred)))
    (efrit-publish 'prompt-closed '((:label . "x")))
    (should (equal '("Direct?" "Which?") opened))))

(ert-deftest test-choice-deferred-chooser-with-allow-typed-opens-after-prompt-closed ()
  "The chooser held back by the prompt-owner check reopens with its
keyword arguments intact.  The reopen went through `apply' with
`:allow-typed t' as the last argument, which `apply' spread as a list:
`(wrong-type-argument listp t)' from the timer, and the chooser never
opened (found by fixer P, 2026-12-14)."
  (test-choice--with-stubbed-menu opened
    (let ((efrit-prompt--owner "other-session"))
      (should-not (efrit-choice-open "Typed?" '(("a" a)) #'ignore :detail "why" :allow-typed t))
      (should efrit-choice--deferred))
    (efrit-publish 'prompt-closed '((:label . "x")))
    (should (equal '("Typed?") opened))
    (should (equal "why" efrit-choice--detail))
    (should (eq t efrit-choice--allow-typed))
    (should (eq 'pending efrit-choice--answer))))

(ert-deftest test-choice-deferred-choosers-open-in-order ()
  "Two choosers deferred behind one prompt open one after the other, the
older first; the second waits behind the first until it delivers its
answer.  One slot held the newest only, so a third session's question
replaced the second's."
  (test-choice--with-stubbed-menu opened
    (let ((answers nil))
      (let ((efrit-prompt--owner "other-session"))
        (efrit-choice-open "First?" '(("a" a)) (lambda (a) (push (cons 'first a) answers)))
        (efrit-choice-open "Second?" '(("b" b)) (lambda (a) (push (cons 'second a) answers)))
        (should (= 2 (length efrit-choice--deferred))))
      ;; the prompt closes: the first opens, the second still waits
      (efrit-publish 'prompt-closed '((:label . "x")))
      (should (equal '("First?") opened))
      (should (= 1 (length efrit-choice--deferred)))
      ;; a third one asked for now queues behind the second, it does not jump the line
      (should-not (efrit-choice-open "Third?" '(("c" c)) (lambda (a) (push (cons 'third a) answers))))
      (should (= 2 (length efrit-choice--deferred)))
      ;; the first is answered: delivered, and the second opens
      (setq efrit-choice--answer 'a)
      (efrit-choice--deliver)
      (should (equal '((first . a)) answers))
      (should (equal '("Second?" "First?") opened))
      (should (= 1 (length efrit-choice--deferred)))
      ;; and the third after the second
      (setq efrit-choice--answer 'b)
      (efrit-choice--deliver)
      (should (equal '((second . b) (first . a)) answers))
      (should (equal '("Third?" "Second?" "First?") opened))
      (should (null efrit-choice--deferred))
      ;; nothing subscribed once the queue is empty
      (should-not (memq #'efrit-choice--open-deferred
                        (cdr (assq 'prompt-closed efrit-events--subscribers)))))))

(ert-deftest test-choice-close-with-a-key-leaves-the-other-askers-choosers ()
  "An agent buffer whose question was answered in the buffer closes its
own chooser and no other's: with one chooser open for session A and B's
and C's waiting, B's close drops only B's entry, and C's close of an
open chooser that is A's leaves it on screen.  A keyless close, as
before, takes everything down.  Without the key, B's typed answer
forgot C's menu and closed A's."
  (test-choice--with-stubbed-menu opened
    (let ((a (generate-new-buffer " a")) (b (generate-new-buffer " b")) (c (generate-new-buffer " c")))
      (unwind-protect
          (progn
            (should (efrit-choice-open "A?" '(("a" a)) #'ignore :key a))
            (should (efrit-choice-open-p a))
            (should-not (efrit-choice-open-p b))
            (should-not (efrit-choice-open "B?" '(("b" b)) #'ignore :key b))
            (should-not (efrit-choice-open "C?" '(("c" c)) #'ignore :key c))
            (should (= 2 (length efrit-choice--deferred)))
            ;; B answered in its buffer: only B's waiting entry goes
            (should-not (efrit-choice-close b))
            (should (equal '("C?") (mapcar #'cadr efrit-choice--deferred)))
            (should (efrit-choice-open-p a))
            ;; C's close does not touch A's open chooser, only C's own entry
            (should-not (efrit-choice-close c))
            (should (null efrit-choice--deferred))
            (should (efrit-choice-open-p a))
            (should (equal '("A?") opened))
            ;; A's own close takes its chooser down and opens the next waiting one
            (should-not (efrit-choice-open "B again?" '(("b" b)) #'ignore :key b))
            (should (efrit-choice-close a))
            (should-not (efrit-choice-open-p a))
            (should (efrit-choice-open-p b))
            (should (equal '("B again?" "A?") opened))
            ;; a keyless close takes the open one and the queue
            (should-not (efrit-choice-open "C again?" '(("c" c)) #'ignore :key c))
            (should (efrit-choice-close))
            (should-not (efrit-choice-open-p))
            (should (null efrit-choice--deferred)))
        (kill-buffer a) (kill-buffer b) (kill-buffer c)))))

(ert-deftest test-confirm-action-goes-through-the-chooser ()
  "confirm_action asks with efrit-choice-read: yes confirms, no declines
with a note, cancel is user_cancelled; danger offers Y not y."
  (let ((seen nil))
    (cl-letf (((symbol-function 'efrit-choice-read)
               (cl-function (lambda (heading items &key detail &allow-other-keys)
                              (push (list heading (mapcar #'car items) detail) seen)
                              (nth 2 (car items))))))
      (let ((r (efrit-tool-confirm-action '((action . "Install it") (severity . "info")))))
        (should (eq t (alist-get 'confirmed (alist-get 'result r))))
        (should (equal '("y" "n") (nth 1 (car seen)))))
      (let ((r (efrit-tool-confirm-action '((action . "Wipe it") (severity . "danger") (details . ["a" "b"])))))
        (should (eq t (alist-get 'confirmed (alist-get 'result r))))
        (should (equal '("Y" "n") (nth 1 (car seen))))
        (should (string-match-p "DANGER" (nth 2 (car seen))))
        (should (string-match-p "- a" (nth 2 (car seen))))))
    (cl-letf (((symbol-function 'efrit-choice-read) (lambda (&rest _) "No")))
      (let ((res (alist-get 'result (efrit-tool-confirm-action '((action . "x") (severity . "warning"))))))
        (should (eq :json-false (alist-get 'confirmed res)))
        (should (string-match-p "declined" (alist-get 'note res)))))
    (cl-letf (((symbol-function 'efrit-choice-read) (lambda (&rest _) 'cancelled)))
      (let ((res (alist-get 'result (efrit-tool-confirm-action '((action . "x"))))))
        (should (equal "user_cancelled" (alist-get 'reason res)))))))

(provide 'test-choice)

;;; test-choice.el ends here
