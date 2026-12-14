;;; test-adversarial-I.el --- fixes from the adversarial review, batches L1 and L2 -*- lexical-binding: t; -*-

;;; Commentary:

;; One test per behaviour change in the agent input (question menu,
;; queue, steer, prompt rewrite, grill-me), the chooser, @mentions
;; (reads, walks, drops, pastes), tool rows (code fences, failures,
;; display_hint ids, diff buttons), the dashboard, the diagnose popup,
;; the screenshot command, the settings menu and the instances file.
;; Every test fails on the code before the fix.  Temp directories
;; stand in for the project and the data directory; no network, no
;; user files.  What needs a drawn transient menu or a frame export is
;; tested at the function below the GUI (the key assignment, the
;; deliver step, the target buffer), not by opening the menu.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'loadhist)
(require 'efrit-agent)
(require 'efrit-agent-input)
(require 'efrit-agent-mentions)
(require 'efrit-agent-tools)
(require 'efrit-agent-integration)
(require 'efrit-agent-dashboard)
(require 'efrit-agent-diagnose)
(require 'efrit-agent-screenshot)
(require 'efrit-agent-settings)
(require 'efrit-agent-menu)
(require 'efrit-agent-instances)
(require 'efrit-choice)
(require 'efrit-brief)
(require 'efrit-events)
(require 'efrit-repl-loop)
(require 'efrit-tool-utils)

(defvar efrit-project-root)
(defvar efrit-grill-me)
(defvar efrit-choice--on-answer)
(defvar efrit-choice--answer)
(defvar transient--prefix)
(defvar transient-post-exit-hook)

;;;; Harness

(defmacro test-i--with-temp-dir (var &rest body)
  "BODY with VAR bound to a fresh directory, deleted afterwards."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "efrit-i-" t))))
     (unwind-protect (progn ,@body)
       (ignore-errors (delete-directory ,var t)))))

(defmacro test-i--with-project (&rest body)
  "BODY with `root' a throwaway project holding src/main.el, as the data directory too."
  (declare (indent 0))
  `(test-i--with-temp-dir root
     (let ((efrit-project-root root)
           (default-directory root)
           (efrit-data-directory (expand-file-name "data/" root))
           (efrit-agent-dropped-directory (expand-file-name "dropped/" root))
           (efrit-agent-mention--files-cache nil)
           (efrit-agent-auto-show nil))
       (make-directory (expand-file-name "src" root))
       (with-temp-file (expand-file-name "src/main.el" root) (insert "(defun main () 1)\n"))
       ,@body)))

(defun test-i--agent-buffer (name)
  "A fresh agent buffer NAME with its regions and a REPL session."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (efrit-agent-mode)
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (efrit-agent-repl-session))
    buffer))

(defun test-i--kill-agent-buffer (buffer)
  "Stop BUFFER's timers, empty its queue (the kill query asks about one) and kill it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when efrit-agent--spinner-timer (cancel-timer efrit-agent--spinner-timer))
      (when efrit-agent--elapsed-timer (cancel-timer efrit-agent--elapsed-timer))
      (efrit-agent--cancel-question-menu-timer)
      (when efrit-agent--repl-session
        (efrit-repl-session-set-queue efrit-agent--repl-session nil)
        (efrit-repl-session-set-status efrit-agent--repl-session 'idle)))
    (kill-buffer buffer)))

(defmacro test-i--in-agent-buffer (&rest body)
  "BODY in a fresh agent buffer (bound to `buffer') with a REPL session."
  (declare (indent 0))
  `(let ((buffer (test-i--agent-buffer "*efrit-I-test*"))
         (efrit-agent-auto-show nil))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (test-i--kill-agent-buffer buffer))))

(defun test-i--type (text)
  "Put TEXT into the input region."
  (efrit-agent--clear-input)
  (goto-char (point-max))
  (insert text))

(defun test-i--record-sends ()
  "A list cell that collects (BUFFER INPUT API) from `efrit-agent--repl-send'.
Call under `cl-letf' with the returned closure as the stub."
  (let ((sent nil))
    (list (lambda (input &optional api) (push (list (current-buffer) input api) sent) t)
          (lambda () sent))))

;;;; L1: the agent input

(ert-deftest test-adversarial-I-question-menu-answer-goes-to-the-asking-buffer ()
  "Two sessions ask with options; the first menu's pick is sent in the
first buffer, not in the second one that asked later."
  (let* ((a (test-i--agent-buffer "*efrit-I-a*"))
         (b (test-i--agent-buffer "*efrit-I-b*"))
         (sent nil) (callbacks nil)
         (efrit-agent-auto-show nil)
         (efrit-agent-question-menu t))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-agent--repl-send)
                   (lambda (input &optional _api) (push (cons (current-buffer) input) sent) t))
                  ((symbol-function 'efrit-agent-question-menu-available-p) (lambda () t))
                  ((symbol-function 'efrit-choice-open)
                   (cl-function (lambda (_heading _items cb &key multi &allow-other-keys)
                                  (ignore multi) (push cb callbacks) t)))
                  ((symbol-function 'efrit-agent-display) #'ignore)
                  ((symbol-function 'run-at-time) (lambda (_s _r fn &rest args) (apply fn args) nil)))
          (dolist (buf (list a b))
            (with-current-buffer buf
              (efrit-repl-session-set-status efrit-agent--repl-session 'waiting)
              (efrit-agent-show-question "Colour?" '("red" "blue") buf)))
          (should (= 2 (length callbacks)))
          ;; the first menu (a's) answers: into a
          (funcall (cadr callbacks) "blue")
          (should (equal (list (cons a "blue")) sent))
          ;; b's question is still pending; its menu answers into b
          (funcall (car callbacks) "red")
          (should (equal (cons b "red") (car sent))))
      (test-i--kill-agent-buffer a)
      (test-i--kill-agent-buffer b))))

(ert-deftest test-adversarial-I-choice-assign-keys-reads-nil-keyed-items ()
  "(nil LABEL VALUE), the shape the question producers send, keeps its
label and is not preselected; keys come from the pool."
  (let ((items (efrit-choice--assign-keys '((nil "red" "red") (nil "blue" blue t) ("x" "ex" ex)))))
    (should (equal '("1" "red" "red" nil) (nth 0 items)))
    (should (equal '("2" "blue" blue t) (nth 1 items)))
    (should (equal '("x" "ex" ex nil) (nth 2 items)))
    ;; the two-element shape still works
    (should (equal '("1" "a" a nil) (car (efrit-choice--assign-keys '(("a" a))))))))

(ert-deftest test-adversarial-I-mentions-refuse-remote-sensitive-and-oversized ()
  "A remote name and a key file are not read for a mention; a file is
read up to the clip bound, not whole; an image over the size limit is
skipped with a note."
  (test-i--with-project
    (with-temp-file (expand-file-name "id_ed25519" root) (insert "PRIVATE KEY MATERIAL\n"))
    (should-not (efrit-agent-mention--readable-p "/ssh:example:/etc/passwd"))
    (should-not (efrit-agent-mention--readable-p (expand-file-name "id_ed25519" root)))
    (should (efrit-agent-mention--readable-p (expand-file-name "src/main.el" root)))
    (should-not (string-match-p "KEY MATERIAL" (efrit-agent-mentions-expand "see @id_ed25519")))
    ;; bounded read: END is passed to `insert-file-contents'
    (let ((efrit-agent-mention-max-chars 10) (ends nil)
          (original (symbol-function 'insert-file-contents)))
      (cl-letf (((symbol-function 'insert-file-contents)
                 (lambda (file &optional visit beg end replace)
                   (push end ends) (funcall original file visit beg end replace))))
        (efrit-agent-mentions-expand "see @src/main.el"))
      (should (equal '(40) ends)))
    ;; an oversized image is not attached, and the model is told
    (with-temp-file (expand-file-name "shot.png" root) (insert "\211PNG\r\n\032\n0123456789"))
    (cl-letf (((symbol-function 'image-supported-file-p) (lambda (f) (string-suffix-p ".png" f))))
      (let ((efrit-agent-mention-image-max-bytes 4))
        (should-not (efrit-agent-mentions-content-blocks "here @shot.png"))
        (should (string-match-p "image not attached" (efrit-agent-mentions-expand "here @shot.png"))))
      (should (= 1 (length (efrit-agent-mentions-content-blocks "here @shot.png")))))))

(ert-deftest test-adversarial-I-choice-deliver-cancels-a-menu-closed-pending ()
  "A non-blocking menu that exits still pending delivers `cancelled' and
clears its callback and hook; closing the question menu from the
agent buffer drops a stale callback even with no transient up."
  (let ((got nil))
    (let ((efrit-choice--on-answer (lambda (answer) (setq got answer)))
          (efrit-choice--answer 'pending)
          (transient-post-exit-hook (list #'efrit-choice--deliver)))
      (efrit-choice--deliver)
      (should (eq 'cancelled got))
      (should-not efrit-choice--on-answer)
      (should-not (memq #'efrit-choice--deliver transient-post-exit-hook)))
    (test-i--in-agent-buffer
      (let ((efrit-choice--on-answer (lambda (_answer) nil))
            (efrit-choice--answer 'pending)
            (transient--prefix nil))
        (efrit-agent--close-question-menu)
        (should-not efrit-choice--on-answer)))))

(ert-deftest test-adversarial-I-queued-and-steered-inputs-get-the-api-text ()
  "A queued input is sent with its mentions expanded; a steer event
carries the expanded text as :api-text beside the shown :text."
  (test-i--with-project
    (test-i--in-agent-buffer
      (pcase-let ((`(,stub ,sent) (test-i--record-sends))
                  (events nil))
        (cl-letf (((symbol-function 'efrit-agent--repl-send) stub)
                  ((symbol-function 'efrit-agent-display) #'ignore))
          (let ((subscriber (lambda (e) (push e events))))
            (efrit-subscribe 'steer subscriber)
            (unwind-protect
                (progn
                  (efrit-repl-session-enqueue efrit-agent--repl-session "fix @src/main.el")
                  (should (efrit-agent--send-queued efrit-agent--repl-session))
                  (pcase-let ((`(,_buf ,input ,api) (car (funcall sent))))
                    (should (equal "fix @src/main.el" input))
                    (should (stringp api))
                    (should (string-match-p "(defun main () 1)" api)))
                  (efrit-agent-busy-submit-steer "also @src/main.el")
                  (should (equal "also @src/main.el" (alist-get :text (car events))))
                  (should (string-match-p "(defun main () 1)" (alist-get :api-text (car events)))))
              (efrit-unsubscribe 'steer subscriber))))))))

(ert-deftest test-adversarial-I-queue-holds-while-a-question-is-pending ()
  "With a question pending, the queue is not sent by the timer or by
`efrit-agent-queue-resume', and the turn-end message does not
recommend resume."
  (test-i--in-agent-buffer
    (pcase-let ((`(,stub ,sent) (test-i--record-sends))
                (messages nil))
      (cl-letf (((symbol-function 'efrit-agent--repl-send) stub)
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)) nil)))
        (efrit-repl-session-enqueue efrit-agent--repl-session "later")
        (efrit-repl-session-set-status efrit-agent--repl-session 'waiting)
        (should-not (efrit-agent--send-queued efrit-agent--repl-session))
        (efrit-agent-queue-resume)
        (should-not (funcall sent))
        (should (equal '("later") (efrit-repl-session-queue efrit-agent--repl-session)))
        (should (string-match-p "question is pending" (car messages)))
        (cl-letf (((symbol-function 'efrit-agent--auto-save-session) #'ignore))
          (efrit-agent--on-turn-complete efrit-agent--repl-session "waiting-for-user"))
        (should (string-match-p "wait for your answer" (car messages)))
        (should-not (cl-some (lambda (m) (string-match-p "efrit-agent-queue-resume" m)) messages))))))

(ert-deftest test-adversarial-I-timer-text-is-never-merged ()
  "Merging stops before a timer's text; a timer's text goes alone."
  (test-i--in-agent-buffer
    (let ((session efrit-agent--repl-session)
          (efrit-agent-queue-merge t)
          (timer (propertize "tick" 'efrit-timer t)))
      (dolist (text (list "a" "b" timer "c" "d"))
        (efrit-repl-session-enqueue session text))
      (should (equal "a\n\nb" (car (efrit-agent--dequeue-for-turn session))))
      (let ((taken (efrit-agent--dequeue-for-turn session)))
        (should (equal "tick" (car taken)))
        (should (efrit-agent--timer-text-p (car taken)))
        (should (= 1 (length (cdr taken)))))
      (should (equal "c\n\nd" (car (efrit-agent--dequeue-for-turn session))))
      (should-not (efrit-repl-session-queue session)))))

(ert-deftest test-adversarial-I-input-send-keeps-verbatim-for-the-mention-pass ()
  "A verbatim span in the input is not expanded as a mention; the text
sent and shown is plain."
  (test-i--with-project
    (test-i--in-agent-buffer
      (pcase-let ((`(,stub ,sent) (test-i--record-sends)))
        (cl-letf (((symbol-function 'efrit-agent--repl-send) stub)
                  ((symbol-function 'efrit-agent--save-history) #'ignore))
          (test-i--type "quoted: @src/main.el")
          (efrit-mark-verbatim efrit-agent--input-start (point-max))
          (should (get-text-property 8 'efrit-verbatim (efrit-agent--input-with-properties)))
          (efrit-agent-input-send)
          (pcase-let ((`(,_buf ,input ,api) (car (funcall sent))))
            (should (equal "quoted: @src/main.el" input))
            (should-not (text-properties-at 0 input))
            (should-not (and api (string-match-p "(defun main" api))))
          ;; the same text unmarked is expanded
          (test-i--type "plain: @src/main.el")
          (efrit-agent-input-send)
          (should (string-match-p "(defun main" (nth 2 (car (funcall sent))))))))))

(ert-deftest test-adversarial-I-input-prompt-rewrite-leaves-no-undo-record ()
  "Rewriting the prompt records nothing in the undo list, so C-/ cannot
put the old prompt back inside the input."
  (test-i--in-agent-buffer
    (buffer-enable-undo)
    (test-i--type "typed")
    (undo-boundary)
    (efrit-agent--set-input-prompt "Answer (or 1/2): ")
    (should (equal "typed" (efrit-agent--get-input)))
    (should-not (cl-some (lambda (entry) (and (consp entry) (stringp (car entry)))) buffer-undo-list))
    (should (equal (list (cons (marker-position efrit-agent--input-start) (point-max)))
                   buffer-undo-list))))

(ert-deftest test-adversarial-I-m-ret-idle-sends-plain-and-grill-me-arms-only-when-sent ()
  "M-RET on an idle session sends like RET: no grill-me.  C-u RET grills
only when something is sent; an empty input leaves the flag clear."
  (test-i--in-agent-buffer
    (pcase-let ((`(,stub ,sent) (test-i--record-sends)))
      (cl-letf (((symbol-function 'efrit-agent--repl-send) stub)
                ((symbol-function 'efrit-agent--save-history) #'ignore))
        (let ((efrit-grill-me nil))
          (test-i--type "hello")
          (efrit-agent-input-send-override)
          (should-not efrit-grill-me)
          (should-not (and (nth 2 (car (funcall sent)))
                           (string-match-p "clarifying" (nth 2 (car (funcall sent))))))
          ;; empty input with the prefix: nothing sent, nothing armed
          (test-i--type "")
          (efrit-agent-input-send t)
          (should-not efrit-grill-me)
          (should (= 1 (length (funcall sent))))
          ;; C-u RET with text: the grill instruction rides along
          (test-i--type "do it")
          (efrit-agent-input-send t)
          (should (string-match-p "clarifying" (nth 2 (car (funcall sent)))))
          (should-not efrit-grill-me))))))

(ert-deftest test-adversarial-I-choice-plain-fallback-shows-detail-and-remaps-keys ()
  "The minibuffer fallback shows DETAIL under the heading, gives
multi-character keys distinct single characters, and does not need a
graphic display."
  (let ((asked nil))
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (prompt choices &rest _) (setq asked (list prompt choices)) (nth 1 choices))))
      (let* ((items (efrit-choice--assign-keys '(("16" "sixteen" sixteen) ("18" "eighteen" eighteen))))
             (got (efrit-choice--read-plain "Delete?" items nil "DANGER: not undoable")))
        (should (eq 'eighteen got))
        (should (string-match-p "Delete\\?\nDANGER: not undoable" (car asked)))
        (should (= 2 (length (delete-dups (mapcar #'car (cadr asked))))))))
    ;; a terminal frame counts
    (let ((noninteractive nil))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
        (should (efrit-choice--menu-available-p))))))

;;;; L1: mentions, completion, drops

(ert-deftest test-adversarial-I-mention-walk-lists-under-a-dot-root-and-caps ()
  "The file walk descends below a root that lives under a dot directory,
skips dot and node_modules leaves, and stops at the cap; the VCS
listing is capped too."
  (test-i--with-temp-dir top
    (let ((root (file-name-as-directory (expand-file-name ".hidden/proj" top))))
      (make-directory (expand-file-name "sub" root) t)
      (make-directory (expand-file-name ".git" root))
      (make-directory (expand-file-name "node_modules/pkg" root) t)
      (dolist (f '("a.el" "sub/b.el" ".git/config" "node_modules/pkg/index.js"))
        (with-temp-file (expand-file-name f root) (insert "x")))
      (let ((files (efrit-agent-mention--walk-files root 10)))
        (should (member "a.el" files))
        (should (member "sub/b.el" files))
        (should-not (cl-some (lambda (f) (string-prefix-p ".git" f)) files))
        (should-not (cl-some (lambda (f) (string-prefix-p "node_modules" f)) files)))
      (should (= 1 (length (efrit-agent-mention--walk-files root 1))))
      (let ((efrit-project-root root)
            (efrit-agent-mention--files-cache nil)
            (efrit-agent-mention-max-files 2))
        (cl-letf (((symbol-function 'efrit-vcs-files)
                   (lambda (_root) '("one" "two" "three" "four"))))
          (should (equal '("one" "two") (efrit-agent-mention--project-files))))))))

(ert-deftest test-adversarial-I-file-definitions-index-without-visiting ()
  "#symbol completion indexes a file in a temporary buffer: the
definitions are found, no visiting buffer is left, and a file-local
eval does not run."
  (test-i--with-temp-dir dir
    (let ((file (expand-file-name "defs.el" dir)))
      (with-temp-file file
        (insert ";; -*- eval: (setq test-i--local-eval-ran t) -*-\n"
                "(defun test-i-one () 1)\n\n(defun test-i-two () 2)\n"))
      (let ((defs (efrit-agent-mention--file-symbols file)))
        (should (equal '("test-i-one" "test-i-two") (mapcar #'car defs)))
        (should (equal '(2 4) (mapcar #'cadr defs))))
      (should-not (get-file-buffer file))
      (should-not (boundp 'test-i--local-eval-ran))
      ;; a buffer already visiting the file is used as it is
      (let ((existing (find-file-noselect file)))
        (unwind-protect
            (should (= 2 (length (efrit-agent-mention--file-symbols file))))
          (kill-buffer existing))))))

(ert-deftest test-adversarial-I-dnd-keep-compares-truenames ()
  "A dragged file under the temporary directory is copied even when the
drop names it through a different path than `temporary-file-directory'
\(a symlink, /private/var versus /var)."
  (test-i--with-project
    (test-i--with-temp-dir real
      (let* ((link (concat (directory-file-name real) "-link"))
             (dropped (expand-file-name "shot.png" real)))
        (make-symbolic-link (directory-file-name real) link)
        (with-temp-file dropped (insert "png"))
        (unwind-protect
            (let ((temporary-file-directory (file-name-as-directory link)))
              (let ((kept (efrit-agent-dnd--keep dropped)))
                (should-not (equal kept dropped))
                (should (file-exists-p kept))
                (should (string-prefix-p (file-truename efrit-agent-dropped-directory) (file-truename kept)))))
          (delete-file link))))))

(ert-deftest test-adversarial-I-digits-five-to-nine-answer-options ()
  "With a six-option question pending, 5 and 6 answer it (not type the
digit); 1-9 are candidates for completion."
  (test-i--in-agent-buffer
    (pcase-let ((`(,stub ,sent) (test-i--record-sends))
                (efrit-agent-question-menu nil))
      (cl-letf (((symbol-function 'efrit-agent--repl-send) stub))
        (efrit-repl-session-set-status efrit-agent--repl-session 'waiting)
        (efrit-agent-show-question "Which?" '("a" "b" "c" "d" "e" "f") (current-buffer))
        (goto-char (point-max))
        (efrit-agent--maybe-enable-input-mode)
        (should efrit-agent-input-mode)
        ;; the map binds every digit (the :filter decides per question)
        (dolist (key '(?5 ?6 ?9))
          (should (eq 'menu-item (cadr (assq key efrit-agent-input-mode-map)))))
        (should-not (eq 'self-insert-command (key-binding (kbd "6"))))
        (should (eq 'self-insert-command (key-binding (kbd "7"))))
        (should (member "6" (efrit-agent--get-completion-candidates)))
        (call-interactively (key-binding (kbd "6")))
        (should (equal "f" (nth 1 (car (funcall sent)))))))))

(ert-deftest test-adversarial-I-choice-menu-max-matches-the-key-pool ()
  "The menu limit is the number of keys the pool can give out; that many
nil-keyed items all get a distinct key."
  (should (= 33 efrit-choice-menu-max))
  (let* ((items (cl-loop for i from 1 to efrit-choice-menu-max collect (list nil (format "o%d" i) i)))
         (keys (mapcar #'car (efrit-choice--assign-keys items))))
    (should (cl-every #'stringp keys))
    (should (= (length keys) (length (delete-dups (copy-sequence keys)))))
    (should-not (cl-intersection keys efrit-choice--reserved-keys :test #'equal))
    ;; one more item would get no key: the limit is exact
    (should-not (car (last (mapcar #'car (efrit-choice--assign-keys
                                          (append items '((nil "extra" extra))))))))))

(ert-deftest test-adversarial-I-dropped-files-are-private ()
  "The dropped directory is 0700; a dropped copy, a pasted image and a
frame capture are 0600."
  (test-i--with-project
    (let ((dir (efrit-agent-dropped-dir)))
      (should (= #o700 (file-modes dir)))
      (let ((pasted (efrit-agent-paste--write-image "\211PNG\r\n\032\n" "image/png")))
        (should (= #o600 (file-modes pasted))))
      (test-i--with-temp-dir tmp
        (let ((temporary-file-directory tmp)
              (dropped (expand-file-name "drag.png" tmp)))
          (with-temp-file dropped (insert "png"))
          (set-file-modes dropped #o644)
          (let ((kept (efrit-agent-dnd--keep dropped)))
            (should-not (equal kept dropped))
            (should (= #o600 (file-modes kept))))))
      (cl-letf (((symbol-function 'efrit-agent-screenshot-available-p) (lambda (&rest _) t))
                ((symbol-function 'efrit-agent-screenshot--png) (lambda (_frame) "png")))
        (should (= #o600 (file-modes (efrit-agent-screenshot-capture))))))))

(ert-deftest test-adversarial-I-repl-session-creation-publishes-session-opened ()
  "A session made by the first send, by `efrit-agent-repl-session' or by
a new instance publishes `session-opened' for that buffer."
  (test-i--with-project
    (let ((events nil) (efrit-agent-auto-show nil))
      (let ((subscriber (lambda (e) (push (alist-get :buffer e) events))))
        (efrit-subscribe 'session-opened subscriber)
        (unwind-protect
            (cl-letf (((symbol-function 'efrit-repl-continue) (lambda (&rest _) t))
                      ((symbol-function 'efrit-agent--save-history) #'ignore))
              ;; the first send of a buffer with no session
              (let ((buffer (generate-new-buffer "*efrit-I-first-send*")))
                (unwind-protect
                    (with-current-buffer buffer
                      (efrit-agent-mode)
                      (efrit-agent--init-regions)
                      (efrit-agent--setup-regions)
                      (should-not efrit-agent--repl-session)
                      (efrit-agent--repl-send "hello")
                      (should efrit-agent--repl-session)
                      (should (equal (buffer-name) (car events))))
                  (test-i--kill-agent-buffer buffer)))
              ;; a new instance
              (let ((instance (efrit-agent-instance-create root)))
                (unwind-protect
                    (should (equal (buffer-name instance) (car events)))
                  (test-i--kill-agent-buffer instance))))
          (efrit-unsubscribe 'session-opened subscriber))))))

(ert-deftest test-adversarial-I-mention-range-is-relative-to-the-agent-root ()
  "A range mention of a file outside the agent's project carries the
absolute path; one inside is relative to the agent's root."
  (test-i--with-temp-dir agent-root
    (test-i--with-temp-dir other-root
      (let ((efrit-project-root nil)
            (efrit-agent-auto-show nil)
            (inside (expand-file-name "in.el" agent-root))
            (outside (expand-file-name "out.el" other-root))
            (agent (generate-new-buffer "*efrit-I-range*")))
        (with-temp-file inside (insert "(defun in () 1)\n"))
        (with-temp-file outside (insert "(defun out () 2)\n"))
        (unwind-protect
            (cl-letf (((symbol-function 'efrit-tool--get-project-root) (lambda () default-directory))
                      ((symbol-function 'efrit-agent-target-buffer) (lambda (&rest _) agent))
                      ((symbol-function 'efrit-agent-display) #'ignore))
              (with-current-buffer agent
                (efrit-agent-mode)
                (efrit-agent--init-regions)
                (efrit-agent--setup-regions)
                (setq default-directory agent-root))
              (with-current-buffer (find-file-noselect outside)
                (efrit-agent-mention-range (point-min) (point-max))
                (kill-buffer))
              (with-current-buffer (find-file-noselect inside)
                (efrit-agent-mention-range (point-min) (point-max))
                (kill-buffer))
              (let ((input (with-current-buffer agent (efrit-agent--get-input))))
                (should (string-match-p (concat "@" (regexp-quote outside) "#L1-L1") input))
                (should (string-match-p "@in\\.el#L1-L1" input))
                (should-not (string-match-p (concat "@" (regexp-quote inside)) input))))
          (test-i--kill-agent-buffer agent))))))

(ert-deftest test-adversarial-I-remote-handoff-does-not-send-the-local-queue ()
  "A relayed handoff event (:remote t) schedules no send of this
Emacs's queue; a local one does."
  (test-i--in-agent-buffer
    (let ((scheduled nil)
          (session efrit-agent--repl-session))
      (efrit-repl-session-enqueue session "after the handoff")
      (cl-letf (((symbol-function 'run-at-time) (lambda (&rest args) (push args scheduled) nil)))
        (efrit-agent--after-handoff `((:session-id . ,(efrit-repl-session-id session)) (:remote . t)))
        (should-not scheduled)
        (efrit-agent--after-handoff `((:session-id . ,(efrit-repl-session-id session))))
        (should (= 1 (length scheduled)))
        (should (eq #'efrit-agent--send-queued (nth 2 (car scheduled))))))))

;;;; L2: tool rows

(ert-deftest test-adversarial-I-code-block-language-never-runs-a-minor-mode ()
  "A fence language naming a global minor mode does not turn it on; the
language goes through efrit-markdown's lookup, the file's own is gone."
  (should-not (bound-and-true-p cua-mode))
  (should (equal "x" (substring-no-properties (efrit-agent--format-code-block "x" "cua" "" 10) 2 3)))
  (should-not (bound-and-true-p cua-mode))
  (should-not (bound-and-true-p server-mode))
  (efrit-agent--format-code-block "x" "server" "" 10)
  (should-not (bound-and-true-p server-mode))
  (let ((asked nil))
    (cl-letf (((symbol-function 'efrit-markdown-fontify-string)
               (lambda (text lang) (setq asked lang) text)))
      (efrit-agent--format-code-block "(defun f () 1)" "emacs-lisp" "" 10))
    (should (equal "emacs-lisp" asked))))

(ert-deftest test-adversarial-I-display-hint-finds-the-row-by-tool-use-id ()
  "A row made from a tool-start event with :tool-id answers to the API's
id as well as its own; a merged row answers to both calls' ids; the
hint applies by the API id."
  (test-i--in-agent-buffer
    (let ((id (efrit-agent--add-tool-call "read_file" '(("path" . "a.el")) "toolu_01")))
      (should (equal (efrit-agent--find-tool-region id) (efrit-agent--find-tool-region "toolu_01")))
      (efrit-agent--update-tool-result id "alpha" t 0.1)
      (should (efrit-agent--find-tool-region "toolu_01"))
      ;; a second call of the same tool merges into the first row
      (let ((efrit-agent-merge-tool-runs t))
        (let ((second (efrit-agent--add-tool-call "read_file" '(("path" . "b.el")) "toolu_02")))
          (efrit-agent--update-tool-result second "beta" t 0.1)))
      (should (equal (efrit-agent--find-tool-region "toolu_01") (efrit-agent--find-tool-region "toolu_02")))
      (should (equal '("toolu_01" "toolu_02")
                     (get-text-property (car (efrit-agent--find-tool-region id)) 'efrit-tool-use-id)))
      ;; a hint by either folded call's id lands (a merged row keeps its
      ;; own target summary, so only the lookup is checked here)
      (should (string-match-p "Display hint applied" (efrit-agent--apply-display-hint "toolu_02" "two files read")))
      ;; the integration subscriber passes the event's id along, and a
      ;; hint by that id changes the row's summary
      (efrit-agent--init-pending-tools)
      (let ((session-id (efrit-repl-session-id efrit-agent--repl-session)))
        (efrit-agent--on-tool-start `((:session-id . ,session-id) (:tool . "grep") (:input . nil) (:tool-id . "toolu_03")))
        (efrit-agent--on-tool-result `((:session-id . ,session-id) (:tool . "grep") (:tool-id . "toolu_03")
                                       (:result . "three hits") (:success . t))))
      (should (efrit-agent--find-tool-region "toolu_03"))
      (efrit-agent--apply-display-hint "toolu_03" "found three callers")
      (should (string-match-p "found three callers" (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest test-adversarial-I-tool-result-with-a-one-line-fence-keeps-the-rest ()
  "A result that contains a one-line fenced block is rendered whole; the
fence special case and its extractor are gone."
  (let ((out (efrit-agent--format-tool-result-with-diff "intro\n```sh\nmake test\n```\nmore text" t "" 50)))
    (should (string-match-p "intro" out))
    (should (string-match-p "make test" out))
    (should (string-match-p "more text" out)))
  (should-not (fboundp 'efrit-agent--extract-code-block)))

(ert-deftest test-adversarial-I-failed-result-keeps-lines-and-caps ()
  "A multi-line failure keeps its line structure, is capped like a
success and wears the error face; a one-line failure is still filled."
  (let* ((efrit-agent-verbosity 'minimal)
         (out (efrit-agent--format-tool-expansion
               nil "Error: a.c:1: bad\nb.c:2: worse\nc.c:3: worst\nd.c:4: enough" nil nil nil nil "shell_exec")))
    (should (string-match-p "^ *a\\.c:1: bad$" out))
    (should (string-match-p "^ *b\\.c:2: worse$" out))
    (should-not (string-match-p "d\\.c:4" out))
    (should (string-match-p "1 more line" out))
    (should (eq 'efrit-agent-error (get-text-property (string-match "a\\.c" out) 'face out))))
  (let ((out (efrit-agent--format-tool-expansion nil "Error: one short line" nil nil nil nil "read_file")))
    (should (string-match-p "one short line" out))
    (should-not (string-match-p "Error:" out))))

(ert-deftest test-adversarial-I-diff-button-refuses-remote-and-outside-paths ()
  "A diff header's path opens only a local file inside the project."
  (test-i--with-project
    (should-not (efrit-agent--diff-button-path "/ssh:example:/etc/passwd"))
    (should-not (efrit-agent--diff-button-path "/sudo::/etc/sudoers"))
    (should-not (efrit-agent--diff-button-path "../../../etc/passwd"))
    (should-not (efrit-agent--diff-button-path "/etc/passwd"))
    (should (equal (expand-file-name "src/main.el" root) (efrit-agent--diff-button-path "src/main.el")))))

;;;; L2: dashboard, menu, settings, integration

(ert-deftest test-adversarial-I-dashboard-refresh-is-one-idle-timer-and-vc-is-cached ()
  "Status events schedule one idle redraw instead of redrawing inside
the publisher; a root's VC facts are reused within the cache window."
  (test-i--in-agent-buffer
    (let ((dashboard (get-buffer-create efrit-agent-dashboard-buffer))
          (redraws 0))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) dashboard)
            (cl-letf (((symbol-function 'efrit-agent-dashboard--refresh) (lambda () (cl-incf redraws))))
              (efrit-agent-dashboard--on-change nil)
              (let ((first efrit-agent-dashboard--refresh-timer))
                (efrit-agent-dashboard--on-change nil)
                (should (timerp efrit-agent-dashboard--refresh-timer))
                (should-not (memq first timer-idle-list))
                (should (memq efrit-agent-dashboard--refresh-timer timer-idle-list))
                (should (= 0 redraws)))))
        (when (timerp efrit-agent-dashboard--refresh-timer)
          (cancel-timer efrit-agent-dashboard--refresh-timer)
          (setq efrit-agent-dashboard--refresh-timer nil))
        (kill-buffer dashboard))
      (let ((probes 0))
        (clrhash efrit-agent-dashboard--vc-cache)
        (cl-letf (((symbol-function 'efrit-vcs-root) (lambda (_root) (cl-incf probes) nil)))
          (efrit-agent-dashboard--vc-info "/nonexistent/efrit-i/")
          (efrit-agent-dashboard--vc-info "/nonexistent/efrit-i/")
          (should (= 1 probes)))
        (clrhash efrit-agent-dashboard--vc-cache)))))

(ert-deftest test-adversarial-I-dashboard-and-menu-show-the-session-model ()
  "The dashboard's model column and the menu heading show the session's
own model, not the default."
  (test-i--in-agent-buffer
    (let ((efrit-default-model "default-model"))
      (efrit-session-set-model "mdl-own")
      (should (equal "mdl-own" (substring-no-properties (aref (cadr (efrit-agent-dashboard--row buffer)) 8))))
      (should (string-match-p "mdl-own" (efrit-agent-menu--heading)))
      (should-not (string-match-p "default-model" (efrit-agent-menu--heading))))))

(ert-deftest test-adversarial-I-session-end-without-a-buffer-touches-nothing ()
  "A session-end event whose session has no buffer ends no session, even
when the current buffer is another agent's."
  (test-i--in-agent-buffer
    (let ((ended nil)
          (efrit-agent-buffer-name " *efrit-I-no-default*"))
      (cl-letf (((symbol-function 'efrit-agent-end-session)
                 (lambda (&rest args) (push args ended))))
        (efrit-agent--on-session-end '((:success . t) (:session-id . "nowhere-0000")))
        (should-not ended)
        (efrit-agent--on-session-end `((:success . t) (:session-id . ,(efrit-repl-session-id efrit-agent--repl-session))))
        (should (eq buffer (nth 4 (car ended))))))))

(ert-deftest test-adversarial-I-set-folder-on-a-heading-row-is-a-user-error ()
  "F on a folder heading row signals a `user-error', not a type error."
  (test-i--in-agent-buffer
    (let ((other (test-i--agent-buffer "*efrit-I-folder*"))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-i-dash-" t))))
      (unwind-protect
          (progn
            (efrit-agent-set-folder other "Work")
            (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buf &rest _) (set-buffer buf)))
                      ((symbol-function 'read-string) (lambda (&rest _) "x")))
              (efrit-agent-dashboard)
              (goto-char (point-min))
              (while (and (not (eobp)) (not (stringp (tabulated-list-get-id))))
                (forward-line 1))
              (should (stringp (tabulated-list-get-id)))
              (should-error (call-interactively #'efrit-agent-set-folder) :type 'user-error)))
        (when (get-buffer efrit-agent-dashboard-buffer) (kill-buffer efrit-agent-dashboard-buffer))
        (test-i--kill-agent-buffer other)
        (ignore-errors (delete-directory efrit-data-directory t))))))

(ert-deftest test-adversarial-I-model-menu-keys-are-prefixed ()
  "A model named like a fixed entry gets its own key, so the fixed entry stays."
  (let ((menu (make-sparse-keymap)))
    (define-key menu [default] '(menu-item "the default" ignore))
    (efrit-agent-settings--model-item menu "default" "x")
    (efrit-agent-settings--model-item menu "refresh" "x" "recent:")
    (should (eq 'ignore (lookup-key menu [default])))
    (should (functionp (lookup-key menu [model:default])))
    (should (functionp (lookup-key menu [model:recent:refresh])))
    (should-not (lookup-key menu [refresh]))))

;;;; L2: diagnose, screenshot, instances

(ert-deftest test-adversarial-I-diagnose-popup-has-its-own-mode-and-keys ()
  "The diagnose popup is in `efrit-diagnose-mode' with w and g in its
own map and its rows set; `efrit-preview-mode-map' is untouched."
  (test-i--in-agent-buffer
    (cl-letf (((symbol-function 'efrit-api-request-async) #'ignore)
              ((symbol-function 'efrit-common-get-api-key) (lambda () "k")))
      (unwind-protect
          (save-window-excursion
            (let ((rows (efrit-agent-diagnose buffer)))
              (should rows)
              (with-current-buffer "*efrit diagnose*"
                (should (derived-mode-p 'efrit-diagnose-mode))
                (should (derived-mode-p 'efrit-preview-mode))
                (should (eq #'efrit-agent-diagnose-copy (key-binding (kbd "w"))))
                (should (eq #'efrit-agent-diagnose-refresh (key-binding (kbd "g"))))
                (should (equal rows efrit-agent-diagnose--rows))
                (should (eq buffer efrit-agent-diagnose--target)))
              (should-not (lookup-key efrit-preview-mode-map (kbd "w")))))
        (when (get-buffer "*efrit diagnose*") (kill-buffer "*efrit diagnose*"))))))

(ert-deftest test-adversarial-I-shareable-report-elides-private-labels ()
  "The shareable report elides the endpoint, session ids and file paths
by an explicit label set; the plain report keeps them."
  (let ((rows '(("Endpoint" info "https://gateway.example/v1")
                ("Session" info "repl-1234")
                ("Session file" info "/srv/x/repl-1234.json")
                ("Model" ok "m-1")
                ("Last Emacs error" info "void-function x"))))
    (let ((text (efrit-agent-diagnose-text rows t)))
      (dolist (private '("gateway.example" "repl-1234" "void-function"))
        (should-not (string-match-p private text)))
      (should (string-match-p "m-1" text))
      (should (= 4 (cl-count "(elided)" (split-string text "\n") :test #'string-match-p))))
    (should (string-match-p "gateway.example" (efrit-agent-diagnose-text rows)))))

(ert-deftest test-adversarial-I-screenshot-goes-to-the-agent-buffer ()
  "From a file buffer the mention and layout land in the agent buffer's
input, not in the file; with no agent buffer the command refuses."
  (test-i--with-project
    (test-i--in-agent-buffer
      (let ((shot (expand-file-name "shot.png" root))
            (plain (generate-new-buffer "*efrit-I-plain*")))
        (with-temp-file shot (insert "png"))
        (unwind-protect
            (cl-letf (((symbol-function 'efrit-agent-screenshot-capture) (lambda (&rest _) shot))
                      ((symbol-function 'efrit-agent-screenshot-layout) (lambda (&rest _) "FRAME 1x1 px\n"))
                      ((symbol-function 'efrit-agent-display) #'ignore))
              (with-current-buffer plain
                (insert "source text")
                (should (eq buffer (efrit-agent-screenshot--target-buffer)))
                (efrit-agent-attach-screenshot "note")
                (should (equal "source text" (buffer-string))))
              (let ((input (efrit-agent--get-input)))
                (should (string-match-p "note @shot.png" input))
                (should (string-match-p "```layout\nFRAME 1x1 px\n```" input))))
          (kill-buffer plain))))
    (cl-letf (((symbol-function 'efrit-agent-buffers) (lambda () nil))
              ((symbol-function 'efrit-agent-instance-for-project) (lambda (&rest _) nil)))
      (with-temp-buffer
        (should-error (efrit-agent-screenshot--target-buffer) :type 'user-error)))))

(ert-deftest test-adversarial-I-instances-require-vcs-at-load ()
  "efrit-agent-instances loads efrit-vcs itself: its autoloaded command's
interactive spec calls `efrit-vcs-root' before the body runs."
  (should (memq 'efrit-vcs (file-requires (feature-file 'efrit-agent-instances))))
  (should (fboundp 'efrit-vcs-root)))

;;; test-adversarial-I.el ends here
