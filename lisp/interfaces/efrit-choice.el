;;; efrit-choice.el --- One Emacs-native chooser for efrit's questions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.13.6
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; Every question efrit puts to the user is one shape: a heading, some
;; detail, and a small set of choices answered with one key.  Three
;; places asked in three ways: the sandbox has a transient; the agent
;; buffer's request_user_input has another; confirm_action used a bare
;; `y-or-n-p' in the echo area, and a list of twenty toggles was prose
;; with "type the numbers to flip" (tzz, 2026-10-21: "the confirmation
;; dialog here could have been nicer"; "presenting long lists of
;; options with type number to flip is awkward when the native elisp
;; UI is available").
;;
;; `efrit-choice-read' is that one shape, built on transient:
;;
;;   (efrit-choice-read "Install kirigami from GitHub?"
;;                      '(("y" "yes" yes) ("n" "no" no))
;;                      :detail "package-vc, writes ~/.emacs.d/elpa/kirigami/")
;;
;;   (efrit-choice-read "Which of these to adopt?"
;;                      '(("16" "package-load-indicator-mode" 16 t)
;;                        ("18" "package-autosuggest-mode" 18 t) …)
;;                      :multi t)
;;
;; Single choice: a key answers.  Multi: keys toggle, RET submits, with
;; the model's picks preselected.  Both allow a typed answer (t) and
;; C-g.  The menu waits in a `recursive-edit' the way the sandbox menu
;; does, reopens if it closes unanswered (another transient, a focus
;; change), and never times out: a prompt is answered by the user or
;; not at all.  Without a display (batch, a terminal with no transient)
;; it falls back to `read-multiple-choice' / `completing-read-multiple'.
;;
;; Keys are assigned from the labels when not given: digits 1-9, then
;; letters a-z skipping efrit's own (t, q, RET).  More choices than
;; the pool has keys (33) is a list, not a menu: the caller gets
;; `completing-read-multiple'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-events)
(require 'eieio)

;; transient is loaded on demand (`efrit-choice--menu-available-p');
;; the compiler needs the names it would otherwise learn from it
(defvar transient--prefix)
(declare-function transient-quit-all "transient" ())
(declare-function transient-define-prefix "transient")
(eieio-declare-slots command)

(defgroup efrit-choice nil
  "efrit's chooser for questions to the user."
  :group 'efrit)

(defface efrit-choice-heading
  '((t :inherit bold))
  "Face of the question in the chooser."
  :group 'efrit-choice)

(defface efrit-choice-detail
  '((t :inherit shadow))
  "Face of the detail lines under the question."
  :group 'efrit-choice)

(defface efrit-choice-selected
  '((t :inherit success :weight bold))
  "Face of a toggled-on choice in a multi-select chooser."
  :group 'efrit-choice)

(defconst efrit-choice--key-pool
  (append (mapcar #'number-to-string (number-sequence 1 9))
          (mapcar #'char-to-string (number-sequence ?a ?z)))
  "The keys given to items that have none, in order.")

(defconst efrit-choice--reserved-keys '("t" "q" "RET" "C-g")
  "Keys the chooser itself uses; never assigned to an item.")

(defcustom efrit-choice-menu-max
  (length (cl-set-difference efrit-choice--key-pool efrit-choice--reserved-keys :test #'equal))
  "Most choices shown as a transient menu; beyond that, completion is used.
The default is the number of keys the pool can give out (33); with
more items than that, some would get no key and the menu could not
be defined."
  :type 'integer
  :group 'efrit-choice)

;;;; State of the open chooser

(defvar efrit-choice--heading nil)
(defvar efrit-choice--detail nil)
(defvar efrit-choice--items nil
  "The open chooser's items: (KEY LABEL VALUE SELECTED).")
(defvar efrit-choice--multi nil)
(defvar efrit-choice--answer 'pending
  "`pending', `typed', `cancelled', or the chosen value(s).")
(defvar efrit-choice--depth nil)
(defvar efrit-choice--allow-typed t)

(defun efrit-choice--assign-keys (items)
  "ITEMS with a key for each: (KEY LABEL VALUE SELECTED), keys unique.
An item is (KEY LABEL VALUE [SELECTED]) or (LABEL VALUE [SELECTED]);
a nil KEY is filled from 1-9 then a-z.  The keyed shape is told by
position: KEY nil or a string, LABEL nil or a string, three or more
elements.  Testing KEY with `stringp' alone read (nil LABEL VALUE),
the shape both question producers send, as (LABEL VALUE SELECTED):
a nil label (the menu failed to draw) and every item
preselected."
  (let ((used nil) (pool efrit-choice--key-pool)
        (out nil))
    (dolist (it items)
      (let* ((full (if (and (>= (length it) 3)
                            (or (null (car it)) (stringp (car it)))
                            (or (null (nth 1 it)) (stringp (nth 1 it))))
                       it
                     (cons nil it)))
             (key (nth 0 full)) (label (nth 1 full)) (value (nth 2 full)) (sel (nth 3 full)))
        (when (or (null key) (member key used) (member key efrit-choice--reserved-keys))
          (setq key (cl-find-if (lambda (k) (not (or (member k used) (member k efrit-choice--reserved-keys)))) pool)))
        (push key used)
        (push (list key label value (and sel t)) out)))
    (nreverse out)))

;;;; The transient

(defun efrit-choice--description ()
  (concat (propertize (or efrit-choice--heading "Choose") 'face 'efrit-choice-heading)
          (when (and efrit-choice--detail (not (string-empty-p efrit-choice--detail)))
            (concat "\n" (propertize (replace-regexp-in-string "^" "  " efrit-choice--detail) 'face 'efrit-choice-detail)))
          (when efrit-choice--multi
            (propertize "\n  keys toggle · RET submits" 'face 'efrit-choice-detail))
          "\n"))

(defun efrit-choice--item-description (item)
  (let ((label (truncate-string-to-width (nth 1 item) (max 30 (- (frame-width) 14)) nil nil "…")))
    (if efrit-choice--multi
        (if (nth 3 item)
            (propertize (concat "[x] " label) 'face 'efrit-choice-selected)
          (concat "[ ] " label))
      label)))

(defun efrit-choice--pick (item)
  "The suffix action for ITEM: answer (single) or toggle (multi)."
  (if efrit-choice--multi
      (setf (nth 3 item) (not (nth 3 item)))
    (setq efrit-choice--answer (nth 2 item))))

(defun efrit-choice--submit ()
  "Submit the toggled set of a multi chooser."
  (interactive)
  (setq efrit-choice--answer (mapcar (lambda (it) (nth 2 it)) (cl-remove-if-not (lambda (it) (nth 3 it)) efrit-choice--items))))

(defun efrit-choice--type-answer ()
  "Close the menu; the caller reads a typed answer."
  (interactive)
  (setq efrit-choice--answer 'typed))

(defun efrit-choice--cancel ()
  "Close the menu with no answer (like C-g)."
  (interactive)
  (setq efrit-choice--answer 'cancelled))

(defun efrit-choice--suffixes ()
  "Transient suffix specs for the open items, in columns of 12."
  (let ((specs (mapcar (lambda (item)
                         (list (nth 0 item)
                               (lambda () (interactive) (efrit-choice--pick item))
                               :description (lambda () (efrit-choice--item-description item))
                               :transient (and efrit-choice--multi t)))
                       efrit-choice--items)))
    (let (cols)
      (while specs
        (push (vconcat (seq-take specs 12)) cols)
        (setq specs (nthcdr 12 specs)))
      (nreverse cols))))

;; The prefix is (re)defined at runtime by `efrit-choice--define-menu';
;; the compiler cannot see it (snapshot Emacs: "not known to be defined")
(declare-function efrit-choice-menu "efrit-choice" (&optional arg))

(defun efrit-choice--define-menu ()
  "Define `efrit-choice-menu' for the open items.  Redefined per question:
the suffixes are the items."
  (when (require 'transient nil t)
    (eval
     `(transient-define-prefix efrit-choice-menu ()
        "Answer efrit's question."
        [:description efrit-choice--description
         ,@(efrit-choice--suffixes)
         [,@(when efrit-choice--multi '(("RET" "submit the toggled set" efrit-choice--submit)))
          ,@(when efrit-choice--allow-typed '(("t" "type an answer" efrit-choice--type-answer)))
          ("q" "cancel" efrit-choice--cancel)]])
     t)
    t))

(defun efrit-choice--exit-recursive-edit ()
  "Leave the recursive edit once answered; reopen the menu otherwise."
  (when (and efrit-choice--depth (= (recursion-depth) efrit-choice--depth))
    (if (eq efrit-choice--answer 'pending)
        (run-at-time 0.2 nil
                     (lambda ()
                       (when (and (eq efrit-choice--answer 'pending) efrit-choice--depth
                                  (= (recursion-depth) efrit-choice--depth))
                         (efrit-log 'info "choice: menu closed without an answer; reopening")
                         (condition-case err (call-interactively #'efrit-choice-menu)
                           (error (efrit-log 'warn "choice: could not reopen: %s" (error-message-string err)))))))
      (exit-recursive-edit))))

(defun efrit-choice--menu-available-p ()
  "Non-nil when the transient menu can be shown: interactive, transient loads.
A terminal frame counts; transient draws there too."
  (and (not noninteractive) (require 'transient nil t)))

;;;; Answers from another Emacs (efrit-sync)

(declare-function transient--emergency-exit "transient")

(defun efrit-choice--remote-options ()
  "The open chooser's items as (VALUE . LABEL) for a watching Emacs.
Values are the items' values when those are strings or symbols, else
the item's key: the answer comes back as a name and must map to one
item."
  (mapcar (lambda (it)
            (let ((value (nth 2 it)))
              (cons (if (or (stringp value) (symbolp value)) value (nth 0 it))
                    (nth 1 it))))
          efrit-choice--items))

(defun efrit-choice--item-for (name)
  "The item whose value or key prints as NAME, or nil."
  (cl-find-if (lambda (it)
                (or (equal (format "%s" (nth 2 it)) name)
                    (equal (nth 0 it) name)))
              efrit-choice--items))

(defun efrit-choice--answer-remotely (answer)
  "Apply ANSWER (one value, or a list of values for a multi chooser) as its key would.
Then close the menu so its post-exit hook leaves the wait (blocking
use) or delivers the answer (non-blocking use)."
  (if efrit-choice--multi
      (progn
        (dolist (it efrit-choice--items) (setf (nth 3 it) nil))
        (dolist (a (if (listp answer) answer (list answer)))
          (when-let* ((it (efrit-choice--item-for (format "%s" a))))
            (setf (nth 3 it) t)))
        (efrit-choice--submit))
    (when-let* ((it (efrit-choice--item-for (format "%s" answer))))
      (setq efrit-choice--answer (nth 2 it))))
  (if (and (bound-and-true-p transient--prefix)
           (eq (oref transient--prefix command) 'efrit-choice-menu))
      (transient--emergency-exit 'efrit-sync)
    (efrit-choice--exit-recursive-edit)))

;;;; Fallbacks without a menu

(defun efrit-choice--single-char-keys (items)
  "ITEMS with every key one character, as `read-multiple-choice' reads them.
A longer key (\"16\") is replaced by a free key from the pool; two
such items collided on their first character before.  An item is
left with a nil key when the pool is used up."
  (let ((used (cl-remove-if-not (lambda (k) (and (stringp k) (= (length k) 1)))
                                (mapcar #'car items))))
    (mapcar (lambda (it)
              (if (and (stringp (nth 0 it)) (= (length (nth 0 it)) 1))
                  it
                (let ((key (cl-find-if (lambda (k) (not (or (member k used) (member k efrit-choice--reserved-keys))))
                                       efrit-choice--key-pool)))
                  (push key used)
                  (cons key (cdr it)))))
            items)))

(defun efrit-choice--read-plain (heading items multi &optional detail)
  "Ask with the minibuffer: `read-multiple-choice' or `completing-read-multiple'.
DETAIL is shown under HEADING: the terminal user reads the same
warning and list as the menu shows.  More single choices than the
key pool holds are read by label with `completing-read'."
  (let ((prompt (if (and detail (not (string-empty-p detail)))
                    (concat heading "\n" detail)
                  heading)))
    (if multi
        (let* ((labels (mapcar (lambda (it) (nth 1 it)) items))
               (initial (mapconcat (lambda (it) (nth 1 it)) (cl-remove-if-not (lambda (it) (nth 3 it)) items) ","))
               (picked (completing-read-multiple (concat prompt " (toggle by name): ") labels nil t initial)))
          (mapcar (lambda (it) (nth 2 it)) (cl-remove-if-not (lambda (it) (member (nth 1 it) picked)) items)))
      (let ((keyed (efrit-choice--single-char-keys items)))
        (if (cl-every (lambda (it) (stringp (nth 0 it))) keyed)
            (let* ((choices (mapcar (lambda (it) (list (string-to-char (nth 0 it)) (nth 1 it))) keyed))
                   (got (read-multiple-choice prompt choices)))
              (nth 2 (cl-find-if (lambda (it) (= (string-to-char (nth 0 it)) (car got))) keyed)))
          (let* ((labels (mapcar (lambda (it) (nth 1 it)) items))
                 (picked (completing-read (concat prompt ": ") labels nil t)))
            (nth 2 (cl-find picked items :key (lambda (it) (nth 1 it)) :test #'equal))))))))

;;;; Entry point

(cl-defun efrit-choice-read (heading items &key detail multi (allow-typed t) label)
  "Ask the user HEADING with ITEMS; return the chosen value.
ITEMS: (KEY LABEL VALUE [SELECTED]) or (LABEL VALUE [SELECTED]).
Single choice returns one VALUE; MULTI returns the list of VALUEs
toggled on at RET.  A typed answer (t, when ALLOW-TYPED) returns
\(:typed . STRING).  Cancel (q, C-g) returns `cancelled'.  DETAIL is
shown under the heading.  LABEL names the prompt for the prompt turn
and notifications.  Waits as long as the user takes.

While another session's modal prompt is open this waits for it, like
every prompt, unless the caller binds `efrit-prompt-when-busy' to
`signal': then `efrit-prompt-busy' is signalled before anything opens
and nothing here is touched.  A tool does that and keeps its question
for the user instead (`efrit-sandbox-defer-question'), since its call
runs inside the other prompt's command loop."
  (let* ((items (efrit-choice--assign-keys items))
         (label (or label heading)))
    (efrit-with-prompt-turn label nil
      (efrit-with-user-waiting
        (cond
         ((or (not (efrit-choice--menu-available-p))
              (> (length items) efrit-choice-menu-max))
          (condition-case nil
              (efrit-choice--read-plain heading items multi detail)
            (quit 'cancelled)))
         (t
          (setq efrit-choice--heading heading
                efrit-choice--detail detail
                efrit-choice--items items
                efrit-choice--multi multi
                efrit-choice--allow-typed allow-typed
                efrit-choice--answer 'pending)
          (efrit-choice--define-menu)
          ;; a paired Emacs may pick an item (efrit-sync); typing an
          ;; answer stays local, it needs this minibuffer
          (efrit-prompt-register-answerer #'efrit-choice--answer-remotely (efrit-choice--remote-options)
                                          'question (concat heading (if detail (concat "\n" detail) "")))
          (let ((efrit-choice--depth (1+ (recursion-depth))))
            (unwind-protect
                (progn
                  (add-hook 'transient-post-exit-hook #'efrit-choice--exit-recursive-edit)
                  (run-at-time 0 nil (lambda () (call-interactively #'efrit-choice-menu)))
                  (condition-case nil
                      (let ((inhibit-quit nil)) (recursive-edit))
                    (quit (setq efrit-choice--answer 'cancelled))))
              (remove-hook 'transient-post-exit-hook #'efrit-choice--exit-recursive-edit)))
          (pcase efrit-choice--answer
            ('pending 'cancelled)
            ('typed (condition-case nil
                        (cons :typed (read-string (concat heading " ")))
                      (quit 'cancelled)))
            (answer answer))))))))

;;;; Non-blocking use: the agent buffer's questions

(defvar efrit-choice--on-answer nil
  "Callback of a non-blocking chooser, called with the answer once.")

(defun efrit-choice--deliver ()
  "After the menu closes in non-blocking mode: hand the answer to the callback.
A menu that closed still `pending' (C-g, or another transient took
the keyboard and exited) is delivered as `cancelled': the callback
and the hook are cleared either way.  Left in place, the stale
callback deferred every later `efrit-choice-open' for the rest of
the Emacs session and fired on the next blocking chooser's answer.
Transient runs this hook only for a real exit, not when one prefix
replaces another, so a menu still on screen is never cancelled here."
  (when efrit-choice--on-answer
    (remove-hook 'transient-post-exit-hook #'efrit-choice--deliver)
    (let ((fn efrit-choice--on-answer)
          (answer (if (eq efrit-choice--answer 'pending) 'cancelled efrit-choice--answer)))
      (setq efrit-choice--on-answer nil)
      (funcall fn answer))
    ;; a chooser that waited behind this one takes its place
    (efrit-choice--open-deferred)))

(defvar efrit-choice--deferred nil
  "Non-blocking choosers waiting for the open prompt or chooser to close, oldest first.
Each is (KEY HEADING ITEMS ON-ANSWER DETAIL MULTI ALLOW-TYPED).  One
session's chooser per entry; a third session's question must not
replace the second's.")

(defvar efrit-choice--key nil
  "The KEY the open non-blocking chooser was asked for with, or nil.
`efrit-choice-close' with a key leaves another key's chooser alone.")

(defun efrit-choice-open-p (&optional key)
  "Non-nil when a non-blocking chooser is open or about to open.
With KEY, only when that chooser was opened with KEY."
  (and efrit-choice--on-answer
       (eq efrit-choice--answer 'pending)
       (or (null key) (eq efrit-choice--key key))))

(defun efrit-choice--busy-p ()
  "Non-nil while a chooser asked for now must wait.
A modal prompt is up (`efrit-prompt--owner': the sandbox menu, a
blocking `efrit-choice-read'), or a non-blocking chooser is still on
screen; either would share this file's state and the keyboard with a
new one."
  (or (bound-and-true-p efrit-prompt--owner)
      (and efrit-choice--on-answer (eq efrit-choice--answer 'pending))))

(defun efrit-choice--defer (args first)
  "Queue the chooser ARGS, at the front when FIRST, and watch for `prompt-closed'."
  (setq efrit-choice--deferred
        (if first (cons args efrit-choice--deferred) (append efrit-choice--deferred (list args))))
  (efrit-subscribe 'prompt-closed #'efrit-choice--open-deferred))

(defun efrit-choice--open-deferred (&rest _)
  "Take the oldest waiting chooser and open it, when nothing holds it back any more.
Runs as the `prompt-closed' subscriber and after a non-blocking chooser
delivered its answer.  The chooser opens from a timer: the caller is
inside the prompt's unwind or transient's exit hook.  A `prompt-closed'
for a nested prompt leaves the outer one open; the queue then waits
for the next one."
  (when (and efrit-choice--deferred (not (efrit-choice--busy-p)))
    (let ((args (pop efrit-choice--deferred)))
      (unless efrit-choice--deferred
        (efrit-unsubscribe 'prompt-closed #'efrit-choice--open-deferred))
      (run-at-time 0 nil (lambda ()
                           ;; a prompt opened before the timer ran:
                           ;; back to the front, it is still the oldest
                           (if (efrit-choice--busy-p)
                               (efrit-choice--defer args t)
                             (apply #'efrit-choice--open-now args)))))))

(defun efrit-choice--open-now (key heading items on-answer detail multi allow-typed)
  "Open the chooser for HEADING and ITEMS; see `efrit-choice-open' for the arguments."
  (setq efrit-choice--key key
        efrit-choice--heading heading
        efrit-choice--detail detail
        efrit-choice--items (efrit-choice--assign-keys items)
        efrit-choice--multi multi
        efrit-choice--allow-typed allow-typed
        efrit-choice--answer 'pending
        efrit-choice--depth nil
        efrit-choice--on-answer on-answer)
  (efrit-choice--define-menu)
  (add-hook 'transient-post-exit-hook #'efrit-choice--deliver)
  (run-at-time 0 nil (lambda ()
                       (condition-case nil
                           (efrit-log-errors-with-backtrace "choice: the menu failed to open"
                             (call-interactively #'efrit-choice-menu))
                         (error nil)))))

(cl-defun efrit-choice-open (heading items on-answer &key detail multi (allow-typed t) key)
  "Open the chooser for HEADING and ITEMS without waiting; call ON-ANSWER later.
ON-ANSWER gets the same values `efrit-choice-read' returns, or
`typed' when the user chose to type (the caller then reads from its
own input).  A menu closed unanswered is not reopened here: the agent
buffer keeps the question in its prompt and 1-9 keys, so the user can
answer there.  Returns non-nil when a menu was opened.  KEY names the
asker (the agent buffer): `efrit-choice-close' with the same KEY takes
down this chooser, open or waiting, and no other's.

While a modal prompt is up (`efrit-prompt--owner': the sandbox menu,
a blocking `efrit-choice-read'), the chooser is not opened: the two
would share this file's state and the keyboard, and the second menu
failed to define itself (2026-11-11: \"choice: Wrong type argument:
stringp, nil\" while a grant prompt was open).  It opens when that
prompt closes; the question stays answerable in the agent buffer
meanwhile.  Choosers wait in the order they were asked for, one
session's after another's, behind an open chooser too."
  (cond
   ((or (not (efrit-choice--menu-available-p)) (> (length items) efrit-choice-menu-max))
    nil)
   ((or (efrit-choice--busy-p) efrit-choice--deferred)
    (efrit-choice--defer (list key heading items on-answer detail multi allow-typed) nil)
    (efrit-log 'info "choice: menu for %S waits for the open prompt or chooser to close" heading)
    nil)
   (t
    (efrit-choice--open-now key heading items on-answer detail multi allow-typed)
    t)))

(defun efrit-choice-close (&optional key)
  "Close a non-blocking chooser without an answer (the question was answered elsewhere).
With KEY, only the chooser opened with KEY (see `efrit-choice-open')
and KEY's waiting ones; another key's chooser on screen or in the queue
stays.  A chooser opened with no key belongs to nobody and is closed by
any call: a stale callback left by a C-g must not hold every later
chooser back.  Without KEY, the open chooser and every waiting one.  A
forgotten waiting chooser's question stays answerable in its agent
buffer, and a menu that came up later for a question answered meanwhile
would take the keyboard for nothing.  Returns non-nil when the open
chooser was the one closed."
  (when efrit-choice--deferred
    (setq efrit-choice--deferred
          (and key (cl-remove-if (lambda (entry) (eq (car entry) key)) efrit-choice--deferred)))
    (unless efrit-choice--deferred
      (efrit-unsubscribe 'prompt-closed #'efrit-choice--open-deferred)))
  (when (and efrit-choice--on-answer
             (or (null key) (null efrit-choice--key) (eq efrit-choice--key key)))
    (setq efrit-choice--on-answer nil
          efrit-choice--key nil)
    (remove-hook 'transient-post-exit-hook #'efrit-choice--deliver)
    (when (and (bound-and-true-p transient--prefix)
               (eq (oref transient--prefix command) 'efrit-choice-menu))
      (transient-quit-all))
    ;; the next waiting chooser takes the screen the closed one held
    (efrit-choice--open-deferred)
    t))

(provide 'efrit-choice)

;;; efrit-choice.el ends here
