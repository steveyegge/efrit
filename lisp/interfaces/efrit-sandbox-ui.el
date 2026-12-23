;;; efrit-sandbox-ui.el --- Prompt, list and revoke sandbox grants -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; The interactive side of efrit-sandbox:
;;
;; - `efrit-sandbox-ui-prompt' is installed as
;;   `efrit-sandbox-request-function'.  When a tool needs more than the
;;   granted scope it opens a transient menu (`efrit-sandbox-ask')
;;   that names the tool, what it wants, and the exact scope each
;;   answer would grant:
;;
;;       o  once      this one operation
;;       s  session   until this Emacs exits
;;       p  project   saved in <project>/.efrit/sandbox.json
;;       a  any       (shell only) any command, this session
;;       n  no        deny this one; the model continues
;;       x  explain   not decided: the model says why, then asks again
;;       N  no to all deny this and every request for the rest of the turn
;;       q  abort     stop the turn (as C-g in a tool); the chat stays
;;
;;   A shell request names the commands on the line ("run git, sed");
;;   a line in `efrit-sandbox-shell-always-ask' (rm -rf, sudo, force
;;   push, ...) offers only "once" and asks for a typed yes.
;;       ?  details   show/hide the full request in the menu
;;       y  yank      copy the full request to the kill ring
;;       b  buffer    open the full request in a popup (q closes)
;;
;;   The menu runs inside a `recursive-edit' so the calling tool gets
;;   an answer synchronously; `transient-post-exit-hook' exits the
;;   recursive edit once the menu closes for any reason.  Without a
;;   display (batch, no transient) it falls back to `read-char-choice'.
;;
;;   The grant is as narrow as the request: allowing a write to
;;   ~/notes/todo.org for the project grants write under ~/notes/, not
;;   under ~.  The menu says exactly what will be granted.
;;
;; - A denial is not the end of the turn.  The model gets a tool
;;   result saying the access was refused and carries on without it.
;;
;; - `M-x efrit-sandbox' (efrit-permissions-ui) lists and edits the
;;   grants in force for the current project; `M-x efrit-permissions'
;;   does the same for every project plus the policy settings.
;;
;; - The agent buffer gets a one-line record of each grant and denial,
;;   so reading back a transcript shows where the fence moved.
;;
;; - `efrit-sandbox-ui-confirm-project-file' is installed as
;;   `efrit-settings-confirm-function': when a registered project's
;;   `.efrit/settings.json', `sandbox.json' or `tools.json' differs
;;   from the content last confirmed (a pull rewrote it), it shows the
;;   diff against that content and asks yes / no / open the file.
;;   Until a yes, the file is not honoured.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'eieio)   ; `oref' on the open transient
(defvar transient--prefix)
(eieio-declare-slots command)
(require 'efrit-sandbox)
(require 'efrit-sandbox-store)
(require 'efrit-settings)
(require 'efrit-events)
(require 'efrit-tool-utils)   ; efrit-tool-visit-file-for-read

(defvar transient-post-exit-hook)
(declare-function efrit-sandbox-ask "efrit-sandbox-ui")
(declare-function efrit-show-preview "efrit-ui-helpers")
(declare-function efrit-vcs-diff-strings "efrit-vcs" (old new &optional old-label new-label))

(defgroup efrit-sandbox-ui nil
  "Sandbox prompts and listing."
  :group 'efrit-sandbox)

(defface efrit-sandbox-prompt-face
  '((t :inherit warning :weight bold))
  "Face for the sandbox request line in the agent buffer.")

(defface efrit-sandbox-grant-face
  '((t :inherit success))
  "Face for a recorded grant in the agent buffer.")

(defface efrit-sandbox-deny-face
  '((t :inherit error))
  "Face for a recorded denial in the agent buffer.")

(defface efrit-sandbox-detail-face
  '((t :inherit fixed-pitch))
  "Face of the request detail (the form or command) in the sandbox menu.")

;;; Transcript notes

(defun efrit-sandbox-ui--note (text face &optional req)
  "Publish a one-line TEXT in FACE as a transcript note.
With REQ, the note carries the request as its `:replaces' key: a
later note with the same key replaces the earlier line in the
transcript (the renderer decides), so one request is one line."
  (efrit-publish 'note `((:text . ,(concat "⛨ " text)) (:face . ,face) (:kind . sandbox)
                         ,@(and req `((:replaces . ,req))))))

;;; The prompt

(defun efrit-sandbox-ui--scope-word (req)
  "What the grant would cover, in the user's terms."
  (let ((cap (efrit-sandbox-request-cap req))
        (target (efrit-sandbox-request-target req)))
    (pcase cap
      ((guard (equal (efrit-sandbox-request-tool req) "define_tool"))
       "define this tool (each definition is approved on its own; e edits it first)")
      ((guard (equal (efrit-sandbox-request-tool req) "undefine_tool"))
       "remove this tool definition")
      ((guard (equal (efrit-sandbox-request-tool req) "start_session"))
       (format "start an agent session in %s with the first message below (asked at each call)"
               (efrit-sandbox-abbreviate target)))
      ('read (if (efrit-sandbox-remote-p target)
                 (format "read files ON HOST %s under %s%s"
                         (efrit-sandbox-remote-host target)
                         (file-remote-p target 'localname)
                         (if (eq (efrit-sandbox-remote-policy target 'read) 'once)
                             " (this host: one read at a time)" ""))
               (format "read files under %s" (efrit-sandbox-abbreviate target))))
      ('write (if (efrit-sandbox-remote-p target)
                  (format "WRITE files ON HOST %s under %s%s"
                          (efrit-sandbox-remote-host target)
                          (file-remote-p target 'localname)
                          (if (eq (efrit-sandbox-remote-policy target 'write) 'once)
                              " (this host: one write at a time)" ""))
                (format "write files under %s" (efrit-sandbox-abbreviate target))))
      ('elisp "evaluate Emacs Lisp (each file/process it touches is still checked)")
      ('shell (cond ((efrit-sandbox-shell-target-p target)
                     (format "run %s" (efrit-sandbox--target-label target)))
                    ((and (consp target) (eq (car target) 'command))
                     (format "run this exact command (asked every time): %s" (cdr target)))
                    (t "run any shell command")))
      ('net (if (efrit-sandbox-host-target-p target)
                (format "fetch from %s (and its subdomains)" (cdr target))
              "make network requests"))
      (_ (format "%s %s" cap target)))))

(defvar efrit-sandbox-ui--request nil
  "The request the open `efrit-sandbox-ask' menu is about.")

(defvar efrit-sandbox-ui--answer 'pending
  "Answer chosen in the menu: once/session/project/nil, or `pending'.")

(defvar efrit-sandbox-ui--depth nil
  "Recursion depth of the recursive edit waiting on the menu, or nil.")

(defvar efrit-sandbox-ui--details-shown nil
  "Non-nil while the menu shows the full request instead of the short block.
Toggled by ? in the menu; reset for each new request.")

(defcustom efrit-sandbox-ui-details-view-lines 60
  "Most lines of the form or command the menu shows after ?.
The whole input can be long (an eval of a whole file); past this many
lines the menu says how many more there are, and b opens the whole
request in a buffer.  y and b are never cut."
  :type 'integer
  :group 'efrit-sandbox-ui)

(defun efrit-sandbox-ui--menu-description ()
  "Header of the menu: tool, request, and the detail (short, or full after ?)."
  (let* ((req efrit-sandbox-ui--request)
         (tool (or (efrit-sandbox-request-tool req) "a tool"))
         (detail (efrit-sandbox-request-detail req)))
    (concat
     (propertize (format "Efrit: %s wants to %s" tool (efrit-sandbox-ui--scope-word req))
                 'face 'efrit-sandbox-prompt-face)
     (efrit-sandbox-ui--origin-line req)
     ;; why this one was not waved through (expected requests never
     ;; reach the menu, see `efrit-sandbox-expected-p')
     (propertize (format "\n  unusual: %s" (efrit-sandbox-ui--why-unusual req)) 'face 'shadow)
     (cond
      (efrit-sandbox-ui--details-shown
       (concat "\n" (efrit-sandbox-ui--indent
                     (efrit-sandbox-ui--details-text req t efrit-sandbox-ui-details-view-lines))))
      ((and detail (not (string-empty-p detail)))
       (concat "\n" (efrit-sandbox-ui--detail-block detail))))
     "\n")))

(defun efrit-sandbox-ui--origin-line (req)
  "A line naming the external caller of REQ, or \"\" when the model asked.
A form from `bin/efrit' or the MCP queue looks like any other in the
menu; the caller is the one fact that tells the two apart."
  (if-let* ((origin (efrit-sandbox-request-origin req)))
      (propertize (format "\n  asked by %s, an external agent, not by the model" origin)
                  'face 'warning)
    ""))

(defun efrit-sandbox-ui--why-unusual (req)
  "One phrase on why REQ did not count as expected."
  (let ((cap (efrit-sandbox-request-cap req))
        (target (efrit-sandbox-request-target req)))
    (cond
     ((member (efrit-sandbox-request-tool req) '("define_tool" "undefine_tool"))
      "a new tool the model will be able to call")
     ((equal (efrit-sandbox-request-tool req) "start_session")
      "a second agent session, which makes its own tool calls")
     ((and (stringp target) (efrit-sandbox-remote-p target)) "a remote host")
     ((and (stringp target) (efrit-sandbox--always-denied-p target)) "a protected path")
     ((eq cap 'elisp) "arbitrary Emacs Lisp")
     ((eq cap 'net) "a host your request did not name")
     ((eq cap 'shell)
      (let ((line (efrit-sandbox-request-detail req)))
        (cond ((and (stringp target) (efrit-sandbox-shell-always-ask-match target)) "a command that is always asked")
              ((and (stringp line) (not (efrit-sandbox--shell-line-plain-p line)))
               "redirection or substitution in the command")
              ((and (stringp line) (efrit-sandbox-shell-unusual-commands line))
               (format "%s: not in the read-only set"
                       (string-join (efrit-sandbox-shell-unusual-commands line) ", ")))
              (t "a command outside the read-only set"))))
     ((eq cap 'write)
      (if (efrit-sandbox-repo-of target) "a write in a repository not granted this session"
        "a write outside any repository"))
     ((eq cap 'buffer)
      (cond ((stringp target) "a buffer visiting a file outside the project")
            ((and (consp target) (get-buffer (cdr target))
                  (efrit-sandbox-guarded-buffer-p (get-buffer (cdr target))))
             "a buffer that shows mail or a shell")
            (t "a buffer on a remote host")))
     ((eq cap 'read)
      (if (efrit-sandbox-repo-of target) "a repository not granted this session"
        "a read outside the project and the Emacs installation"))
     (t "not in the expected set"))))

(defun efrit-sandbox-ui--indent (text)
  "TEXT with every line indented two spaces and chopped to the frame width."
  (let ((width (- (frame-width) 6)))
    (mapconcat (lambda (l) (concat "  " (truncate-string-to-width l width nil nil "…")))
               (split-string text "\n") "\n")))

(defcustom efrit-sandbox-ui-detail-lines 12
  "Most lines of the request detail (the form, the command) shown in the menu.
? shows the rest in the menu, b in a buffer."
  :type 'integer
  :group 'efrit-sandbox-ui)

(defun efrit-sandbox-ui--detail-block (detail)
  "DETAIL as an indented block for the menu heading: code as code.
Multi-line details (an eval_sexp form) keep their lines, in a
fixed-pitch face, cut to `efrit-sandbox-ui-detail-lines' with a note;
each line is chopped to the frame width."
  (let* ((lines (split-string detail "\n"))
         (shown (seq-take lines efrit-sandbox-ui-detail-lines))
         (width (- (frame-width) 6)))
    (concat
     (mapconcat (lambda (l)
                  (concat "  " (propertize (truncate-string-to-width l width nil nil "…")
                                           'face 'efrit-sandbox-detail-face)))
                shown "\n")
     (when (> (length lines) (length shown))
       (propertize (format "\n  … %d more lines (? shows them)" (- (length lines) (length shown)))
                   'face 'shadow)))))

(defun efrit-sandbox-ui--project-label ()
  "The `p' row: names the repository the grant will be saved for.
A path inside a repo is granted for that repo, whatever buffer asked."
  (let* ((req efrit-sandbox-ui--request)
         (repo (and req (memq (efrit-sandbox-request-cap req) '(read write buffer))
                    (efrit-sandbox-repo-of (efrit-sandbox-request-target req)))))
    (format "this project (%s, saved)"
            (efrit-sandbox-abbreviate (directory-file-name (or repo (efrit-sandbox-project-root)))))))

(defun efrit-sandbox-ui--choose (answer)
  (setq efrit-sandbox-ui--answer answer))

(defun efrit-sandbox-ui--once-only-p ()
  "Non-nil when the open request can only be granted once (an always-ask shell line)."
  (and efrit-sandbox-ui--request
       (efrit-sandbox-request-once-only-p efrit-sandbox-ui--request)))

(defun efrit-sandbox-ui--shell-list-p ()
  "Non-nil when the open request is for a list of shell commands."
  (and efrit-sandbox-ui--request
       (efrit-sandbox-shell-target-p (efrit-sandbox-request-target efrit-sandbox-ui--request))))

(defun efrit-sandbox-ui--once-label ()
  "The `o' row: a host or a read is granted for the rest of the turn."
  (cond
   ((and efrit-sandbox-ui--request
         (efrit-sandbox-request-exact-line-p efrit-sandbox-ui--request))
    "once (asks you to confirm the line)")
   ((and efrit-sandbox-ui--request
         (memq (efrit-sandbox-request-cap efrit-sandbox-ui--request) '(net read buffer)))
    "for this turn")
   (t "once")))

(defun efrit-sandbox-ui-allow-once ()
  "Grant the open request once.
For an always-ask shell line, first show the exact line and ask for a
yes: the menu is one keystroke, and one keystroke is not enough for
rm -rf."
  (interactive)
  (let ((req efrit-sandbox-ui--request))
    (if (and req (efrit-sandbox-request-exact-line-p req)
             (not (yes-or-no-p (format "Run exactly this, once: %s ? "
                                       (cdr (efrit-sandbox-request-target req))))))
        (efrit-sandbox-ui--choose nil)
      (efrit-sandbox-ui--choose 'once))))

(defun efrit-sandbox-ui-widen-to-any-shell ()
  "Answer the open shell request with a session grant for any command.
The request's target is widened to t before the grant is recorded;
always-ask lines stay excluded from it."
  (interactive)
  (when efrit-sandbox-ui--request
    (setf (efrit-sandbox-request-target efrit-sandbox-ui--request) t)
    (efrit-sandbox-ui--choose 'session)))

(declare-function efrit-edit-in-buffer "efrit-ui-helpers")

(defconst efrit-sandbox-ui--detail-cut-regexp "\n… \\[[0-9]+ more chars\\]\\'"
  "The note `efrit-sandbox-eval--describe-form' ends a cut detail with.")

(defun efrit-sandbox-ui--input-text (req)
  "The whole input of REQ: its `input' when the detail was cut from one, else the detail.
What the edit and details views work on; the menu heading shows the
detail, cut, and says so."
  (or (efrit-sandbox-request-input req)
      (efrit-sandbox-request-detail req)))

(defun efrit-sandbox-ui--detail-cut-p (req)
  "Non-nil when REQ's detail is the model's form cut short and nothing carries the rest.
An edit would start from the truncated text: an unbalanced prefix
fails to read after the user approved, and a prefix that happens to
close early runs something neither party meant.  A request whose
`input' slot holds the whole form is not cut in this sense."
  (let ((detail (efrit-sandbox-request-detail req)))
    (and (stringp detail)
         (null (efrit-sandbox-request-input req))
         (string-match-p efrit-sandbox-ui--detail-cut-regexp detail)
         t)))

(defun efrit-sandbox-ui--editable-p ()
  "Non-nil when the open request is of a kind whose input can be edited.
The `e' suffix shows for these; `efrit-sandbox-ui--open-detail-cut-p'
greys it out when the text to edit is cut short."
  (and efrit-sandbox-ui--request
       (efrit-sandbox-request-editable-p efrit-sandbox-ui--request)))

(defun efrit-sandbox-ui--open-detail-cut-p ()
  "Non-nil when the open request's detail is cut short (no edit possible)."
  (and efrit-sandbox-ui--request
       (efrit-sandbox-ui--detail-cut-p efrit-sandbox-ui--request)))

(defun efrit-sandbox-ui--edit-label ()
  "The `e' suffix's description: the action, or why it is greyed out."
  (if (efrit-sandbox-ui--open-detail-cut-p)
      "edit: not possible, the request holds the form cut short"
    "edit the command / form, then run it once"))

(defun efrit-sandbox-ui-edit-then-allow ()
  "Edit the shell line or the form of the open request, then allow it once.
The tool runs what you wrote instead of what the model sent.  C-c C-k
in the editor refuses the request (a cancelled edit is a no, not an
escape that leaves the tool hanging); so does an editor that dies
under the edit (its buffer killed), or any other error in it."
  (interactive)
  (require 'efrit-ui-helpers)
  (let* ((req efrit-sandbox-ui--request)
         (cap (efrit-sandbox-request-cap req))
         (text (efrit-sandbox-ui--input-text req)))
    (unwind-protect
        (let ((edited (condition-case err
                          (if (efrit-sandbox-ui--detail-cut-p req)
                              (progn (message "The form is cut short in this request; it cannot be edited")
                                     nil)
                            (efrit-edit-in-buffer
                             text
                             (pcase cap ('shell "the shell command") ('elisp "the Lisp form") (_ "the tool definition"))
                             (pcase cap ('elisp 'emacs-lisp-mode) ('shell 'sh-mode) (_ 'js-json-mode))))
                        (quit nil)
                        (error (efrit-log 'warn "sandbox: the edit failed: %s" (error-message-string err))
                               nil))))
          (if (or (null edited) (string-empty-p (string-trim edited)))
              (progn (message "Edit cancelled: request refused")
                     (efrit-sandbox-ui--choose nil))
            (setf (efrit-sandbox-request-edited req) (string-trim-right edited))
            (efrit-sandbox-ui--choose 'once)))
      ;; The editor ran in its own recursive edit, one level above the
      ;; menu's.  Transient's post-exit hook fired during the first
      ;; editor command, at the wrong depth, and did nothing; nobody is
      ;; left to release the menu's wait (tour 2026-09-30: C-c C-c, then
      ;; the tool hung).  Release it here; the depth guard makes this a
      ;; no-op in the echo-area path and when the hook already did it.
      (efrit-sandbox-ui--exit-recursive-edit))))

(defun efrit-sandbox-ui-refuse-with-words ()
  "Refuse the open request and tell the model why, in a line of your own.
The words go into the denial the model reads (\"use Emacs for this,
no cp\"), so it changes course instead of stopping (tzz, 2026-10-16:
\"the permissions prompt also should have an option to tell efrit
what it's doing wrong\").  An empty line is a plain no."
  (interactive)
  ;; Only the choice is recorded here.  Reading the line inside the
  ;; suffix put a minibuffer under transient's post-command processing,
  ;; which saw the answer still pending and reopened the menu over the
  ;; prompt (2026-10-16).  `efrit-sandbox-ui--ask-with-menu' reads the
  ;; words once the menu's recursive edit has ended.
  (efrit-sandbox-ui--choose 'words))

(defun efrit-sandbox-ui--read-refusal-words (req)
  "Ask for the user's words after a `w' and store them in REQ.  Returns nil."
  (let ((words (condition-case nil
                   (read-string "Refuse, and tell the model: ")
                 (quit nil))))
    (when (and (stringp words) (not (string-empty-p (string-trim words))))
      (setf (efrit-sandbox-request-feedback req) (string-trim words))
      (efrit-log 'info "sandbox: refused with words: %s" (string-trim words)))
    nil))

(defun efrit-sandbox-ui--explain-label ()
  "The words of the \"explain first\" answer, for the menu and for a paired Emacs."
  "not yet: the model explains why, then asks again")

(defun efrit-sandbox-ui-explain-first ()
  "Leave the open request undecided and have the model give its reason.
The model reads that nothing was refused, says why it needs the
access, and makes the same request again.  That request opens this
prompt again.  A plain no tells the model not to retry and stands for
the rest of the turn."
  (interactive)
  (efrit-sandbox-request-set-explain-first efrit-sandbox-ui--request)
  (efrit-sandbox-ui--choose nil))

(defun efrit-sandbox-ui--exit-recursive-edit ()
  "Leave the recursive edit that waits on the menu, if we are in it.
Only once an answer was chosen.  The menu can close for reasons that
are not an answer: another transient opened over it, an error in a
timer made transient bail out, a focus change, a stray key.  Any of
those used to count as \"no\" (2026-10-03: a read request was
\"declined\" after 44 s with nobody at the keyboard).  tzz: \"I don't
want timeouts to decide if something should be granted by me.\"  So
when the menu goes away unanswered, it comes back, and the tool keeps
waiting until a key is pressed."
  (when (and efrit-sandbox-ui--depth
             (= (recursion-depth) efrit-sandbox-ui--depth))
    (if (eq efrit-sandbox-ui--answer 'pending)
        (efrit-sandbox-ui--reopen-menu)
      (exit-recursive-edit))))

(defcustom efrit-sandbox-ui-open-attempts 5
  "How many times in a row the menu may fail to open before the echo area asks.
A menu that fails to open the same way every time (a transient
mismatch, an error in the heading) would otherwise be retried five
times a second for as long as the request waits."
  :type 'natnum
  :group 'efrit-sandbox-ui)

(defvar efrit-sandbox-ui--open-attempts 0
  "Failed opens in a row of the menu for the request in `efrit-sandbox-ui--request'.")

(defun efrit-sandbox-ui--open-menu (how)
  "Open the request menu from a timer; HOW is \"open\" or \"reopen\" for the log.
Only while the request is still pending at the depth of its wait.
After `efrit-sandbox-ui-open-attempts' failures in a row the wait is
released with the answer pending: `efrit-sandbox-ui--ask-with-menu'
then asks in the echo area instead."
  (when (and efrit-sandbox-ui--request
             (eq efrit-sandbox-ui--answer 'pending)
             efrit-sandbox-ui--depth
             (= (recursion-depth) efrit-sandbox-ui--depth))
    (condition-case err
        (progn
          (call-interactively #'efrit-sandbox-ask)
          (setq efrit-sandbox-ui--open-attempts 0))
      (error
       (cl-incf efrit-sandbox-ui--open-attempts)
       (efrit-log 'warn "sandbox: could not %s the prompt (attempt %d): %s"
                  how efrit-sandbox-ui--open-attempts (error-message-string err))
       (if (< efrit-sandbox-ui--open-attempts efrit-sandbox-ui-open-attempts)
           (efrit-sandbox-ui--reopen-menu)
         (efrit-log 'warn "sandbox: giving up on the menu; asking in the echo area")
         (setq efrit-sandbox-ui--answer 'menu-failed)
         (exit-recursive-edit))))))

(defun efrit-sandbox-ui--reopen-menu ()
  "Put the request menu back after it closed without an answer."
  (when efrit-sandbox-ui--request
    (efrit-log 'info "sandbox: prompt for %s closed without an answer; reopening"
               (efrit-sandbox-describe-request efrit-sandbox-ui--request))
    (run-at-time 0.2 nil #'efrit-sandbox-ui--open-menu "reopen")))

(defun efrit-sandbox-ui-show-grants ()
  "Show the grants in force beside the menu, without selecting the listing.
The menu still owns the keyboard: a selected listing invited a `q'
to close it, and `q' in the menu aborts the turn."
  (interactive)
  (require 'efrit-permissions-ui)
  (save-selected-window
    (efrit-sandbox (efrit-sandbox-project-root))))

(defconst efrit-sandbox-ui--menu-definition
       '(transient-define-prefix efrit-sandbox-ask ()
          "Allow the sandbox request?"
          [:description efrit-sandbox-ui--menu-description
           ["Allow"
            ("o" efrit-sandbox-ui-allow-once :description efrit-sandbox-ui--once-label)
            ("s" "for this Emacs session" (lambda () (interactive) (efrit-sandbox-ui--choose 'session))
             :if-not efrit-sandbox-ui--once-only-p)
            ("p" (lambda () (interactive) (efrit-sandbox-ui--choose 'project))
             :description efrit-sandbox-ui--project-label
             :if-not efrit-sandbox-ui--once-only-p)
            ("a" "any shell command, for this session" efrit-sandbox-ui-widen-to-any-shell
             :if efrit-sandbox-ui--shell-list-p)]
           ["Edit"
            ("e" efrit-sandbox-ui-edit-then-allow
             :description efrit-sandbox-ui--edit-label
             :if efrit-sandbox-ui--editable-p
             :inapt-if efrit-sandbox-ui--open-detail-cut-p)]
           ["Refuse"
            ("n" "no, the model continues without it"
             (lambda () (interactive) (efrit-sandbox-ui--choose nil)))
            ("w" "no, and tell the model what to do instead" efrit-sandbox-ui-refuse-with-words)
            ("x" efrit-sandbox-ui-explain-first :description efrit-sandbox-ui--explain-label)
            ("N" "no to this and every request for the rest of the turn"
             (lambda () (interactive) (efrit-sandbox-deny-rest-of-turn) (efrit-sandbox-ui--choose nil)))
            ("q" "abort the turn (like C-g; the conversation stays)"
             (lambda () (interactive) (efrit-sandbox-abort-turn) (efrit-sandbox-ui--choose nil)))]
           ["Details"
            ("?" efrit-sandbox-ui-toggle-details
             :description efrit-sandbox-ui--toggle-label :transient t)
            ("y" "yank details to the kill ring" efrit-sandbox-ui-yank-details :transient t)
            ("b" "open details in a buffer" efrit-sandbox-ui-open-details :transient t)
            ("l" "grants in force" efrit-sandbox-ui-show-grants :transient t)]])
  "The request menu, kept as data so a reload redefines it.
Evaluated at load when transient is available: a definition guarded
by `fboundp' alone survived `efrit-reload' with stale keys
\(efrit-permissions-ui learned this with its own menus).")

(defun efrit-sandbox-ui--define-menu ()
  "Define `efrit-sandbox-ask' if transient is available.  Return non-nil on success."
  (when (require 'transient nil t)
    (unless (fboundp 'efrit-sandbox-ask)
      (eval efrit-sandbox-ui--menu-definition t))
    (fboundp 'efrit-sandbox-ask)))

(when (require 'transient nil t)
  (eval efrit-sandbox-ui--menu-definition t))

;;; Answers from another Emacs (efrit-sync)
;;
;; While the menu is up, a paired Emacs with the `session:approve'
;; scope may answer in the user's stead.  The menu registers what it
;; offers (`efrit-prompt-register-answerer'); the answer arrives in the
;; command loop and is applied the way the key would apply it, then
;; the menu is closed from Lisp so its post-exit hook releases the
;; wait as usual.  e (edit) and w (words) stay local: they need the
;; keyboard here.

(declare-function transient--emergency-exit "transient")

(defun efrit-sandbox-ui--remote-options (req)
  "The answers a watching Emacs may give for REQ: (VALUE . LABEL).
The same choices as the menu's keys, minus the ones that need this
keyboard.  For a line that is always asked, `once' names the exact
line: the other side grants precisely that, as the yes-or-no here
would."
  (let ((once-only (efrit-sandbox-request-once-only-p req))
        (exact (efrit-sandbox-request-exact-line-p req)))
    (append
     (list (cons 'once (if exact
                           (format "once, exactly this line: %s" (cdr (efrit-sandbox-request-target req)))
                         (efrit-sandbox-ui--once-label))))
     (unless once-only
       (list (cons 'session "for this Emacs session")
             (cons 'project (efrit-sandbox-ui--project-label))))
     (list (cons 'no "no, the model continues without it")
           (cons 'explain (efrit-sandbox-ui--explain-label))
           (cons 'deny-all "no to this and every request for the rest of the turn")
           (cons 'abort "abort the turn")))))

(defun efrit-sandbox-ui--answer-remotely (answer)
  "Apply ANSWER, a value from `efrit-sandbox-ui--remote-options', as its key would.
Then close the menu; its post-exit hook leaves the wait."
  (pcase answer
    ('no (efrit-sandbox-ui--choose nil))
    ('explain (efrit-sandbox-ui-explain-first))
    ('deny-all (efrit-sandbox-deny-rest-of-turn) (efrit-sandbox-ui--choose nil))
    ('abort (efrit-sandbox-abort-turn) (efrit-sandbox-ui--choose nil))
    (_ (efrit-sandbox-ui--choose answer)))
  (efrit-sandbox-ui--close-menu))

(defun efrit-sandbox-ui--close-menu ()
  "Close the request menu from Lisp, once an answer is recorded.
`transient--emergency-exit' is what transient itself uses to tear
down outside a command; it runs the post-exit hook, which exits the
recursive edit (the answer is no longer pending).  When no menu is
showing (not opened yet, or already gone), leave the wait directly."
  (if (and (bound-and-true-p transient--prefix)
           (eq (oref transient--prefix command) 'efrit-sandbox-ask))
      (transient--emergency-exit 'efrit-sync)
    (efrit-sandbox-ui--exit-recursive-edit)))

(defun efrit-sandbox-ui--ask-with-menu (req)
  "Open the transient menu for REQ and wait for an answer.
Returns once/session/project or nil.  Only a key in the menu answers:
n, N and q refuse; C-g in the menu refuses too (it quits the
recursive edit).  The menu closing by itself is not an answer and it
reopens; the user can walk away and find the question still there.
A paired Emacs may answer instead (`efrit-sandbox-ui--answer-remotely')."
  (setq efrit-sandbox-ui--request req
        efrit-sandbox-ui--answer 'pending
        efrit-sandbox-ui--details-shown nil
        efrit-sandbox-ui--open-attempts 0)
  (efrit-prompt-register-answerer #'efrit-sandbox-ui--answer-remotely
                                  (efrit-sandbox-ui--remote-options req)
                                  'sandbox (efrit-sandbox-ui--details-text req))
  (let ((efrit-sandbox-ui--depth (1+ (recursion-depth))))
    (unwind-protect
        (progn
          (add-hook 'transient-post-exit-hook #'efrit-sandbox-ui--exit-recursive-edit)
          ;; Open the menu from the command loop, not from inside the
          ;; tool's call stack: transient needs to be a command.  The
          ;; same guarded opener as the reopen: a first open that
          ;; failed left the tool in a recursive edit with no menu and
          ;; nothing to bring one back.
          (run-at-time 0 nil #'efrit-sandbox-ui--open-menu "open")
          (condition-case nil
              (recursive-edit)
            (quit (efrit-log 'info "sandbox: prompt refused with C-g") nil)))
      (remove-hook 'transient-post-exit-hook #'efrit-sandbox-ui--exit-recursive-edit)
      (efrit-sandbox-ui--hide-details)
      (setq efrit-sandbox-ui--request nil)))
  (pcase efrit-sandbox-ui--answer
    ('pending nil)
    ;; the menu would not open: ask the plain way
    ('menu-failed (efrit-sandbox-ui--ask-in-echo-area req))
    ;; `w': the menu is gone, now ask for the words
    ('words (efrit-sandbox-ui--read-refusal-words req))
    (answer answer)))

(defun efrit-sandbox-ui--ask-in-echo-area (req)
  "Fallback prompt in the echo area when no menu can be shown."
  (let* ((tool (or (efrit-sandbox-request-tool req) "a tool"))
         (once-only (efrit-sandbox-request-once-only-p req))
         (exact-line (efrit-sandbox-request-exact-line-p req))
         (header (format "Efrit (%s) wants to %s%s\n" tool (efrit-sandbox-ui--scope-word req)
                         (efrit-sandbox-ui--origin-line req)))
         (legend (if once-only
                     (if exact-line
                         "[o]nce (this line is always asked)  [n]o  [x]explain first  [N]o to all this turn  [q]abort turn  [?]details "
                       "[o]nce (this host allows one at a time)  [n]o  [x]explain first  [N]o to all this turn  [q]abort turn  [?]details ")
                   (format "[o]nce  [s]ession  [p]roject %s  [n]o  [w]no, with words  [x]explain first  [N]o to all this turn  [q]abort turn  [?]details "
                           (efrit-sandbox-abbreviate (efrit-sandbox-project-root)))))
         (editable (and (efrit-sandbox-request-editable-p req)
                        (not (efrit-sandbox-ui--detail-cut-p req))))
         (legend (if editable (concat legend "[e]dit then run once ") legend))
         (keys (append (if once-only '(?o ?n ?w ?x ?N ?q ??) '(?o ?s ?p ?n ?w ?x ?N ?q ??))
                       (and editable '(?e)))))
    (unwind-protect
        (catch 'decided
          (while t
            (pcase (read-char-choice (concat header legend) keys)
              (?o (throw 'decided
                         (if (and exact-line
                                  (not (yes-or-no-p (format "Run exactly this, once: %s ? "
                                                            (cdr (efrit-sandbox-request-target req))))))
                             nil 'once)))
              (?s (throw 'decided 'session))
              (?p (throw 'decided 'project))
              (?e (let ((efrit-sandbox-ui--request req))
                    (efrit-sandbox-ui-edit-then-allow)
                    (throw 'decided efrit-sandbox-ui--answer)))
              (?n (throw 'decided nil))
              (?w (let ((words (read-string "Refuse, and tell the model: ")))
                    (unless (string-empty-p (string-trim words))
                      (setf (efrit-sandbox-request-feedback req) (string-trim words)))
                    (throw 'decided nil)))
              (?x (efrit-sandbox-request-set-explain-first req) (throw 'decided nil))
              (?N (efrit-sandbox-deny-rest-of-turn) (throw 'decided nil))
              (?q (efrit-sandbox-abort-turn) (throw 'decided nil))
              (?? (efrit-sandbox-ui--show-details req)))))
      (efrit-sandbox-ui--hide-details))))

(defun efrit-sandbox-ui-use-menu-p ()
  "Non-nil when the transient menu can be used for the prompt."
  (and (not noninteractive)
       (efrit-sandbox-ui--define-menu)))

(defun efrit-sandbox-ui-prompt (req)
  "Ask the user about REQ; return `once', `session', `project', or nil."
  (let* ((tool (or (efrit-sandbox-request-tool req) "a tool"))
         (what (efrit-sandbox-ui--scope-word req))
         (via (if-let* ((origin (efrit-sandbox-request-origin req)))
                  (format " (via %s)" origin)
                "")))
    ;; One line in the transcript per request: "asks to …" while the
    ;; menu is up, rewritten with the outcome when it closes.  Two
    ;; lines (ask, then grant) repeated the scope text (2026-09-30).
    (efrit-sandbox-ui--note (format "%s%s asks to %s" tool via what) 'efrit-sandbox-prompt-face req)
    (let* ((answer (efrit-with-prompt-turn (format "%s's sandbox request" tool) nil
                     (if (efrit-sandbox-ui-use-menu-p)
                         (efrit-sandbox-ui--ask-with-menu req)
                       (efrit-sandbox-ui--ask-in-echo-area req))))
           ;; the menu may have widened the target (`a': any shell
           ;; command); the outcome line names what is granted now
           (what (efrit-sandbox-ui--scope-word req))
           ;; who decided, when it was not this keyboard (efrit-sync)
           (by (if-let* ((by (efrit-prompt-answered-by))) (format " — by %s" by) "")))
      (efrit-sandbox-ui--note
       (concat
        (pcase answer
          ('once (format "%s: granted once, %s" tool what))
          ('session (format "%s: granted for this session, %s" tool what))
          ('project (format "%s: granted for this project (saved), %s" tool what))
          (_ (pcase (efrit-sandbox-turn-answer)
               ('abort (format "%s: denied, turn aborted (%s)" tool what))
               ('deny-all (format "%s: denied, and everything else this turn (%s)" tool what))
               (_ (cond
                   ((efrit-sandbox-request-explain-first-p req)
                    (format "%s: not decided (%s); the model explains first, then asks again" tool what))
                   ((efrit-sandbox-request-feedback req)
                    (format "%s: denied (%s); told the model: %s" tool what
                            (efrit-sandbox-request-feedback req)))
                   (t (format "%s: denied (%s)" tool what)))))))
        by)
       (cond (answer 'efrit-sandbox-grant-face)
             ((efrit-sandbox-request-explain-first-p req) 'efrit-sandbox-prompt-face)
             (t 'efrit-sandbox-deny-face))
       req)
      answer)))

(defconst efrit-sandbox-ui--details-buffer "*efrit-sandbox-request*"
  "Popup showing the full sandbox request while the menu is up.")

(defun efrit-sandbox-ui--hide-details ()
  "Remove the details popup, if shown.
Called when the menu closes: the popup describes a request that has
just been answered.  The buffer stays for `q'-less inspection later."
  (when-let* ((buf (get-buffer efrit-sandbox-ui--details-buffer))
              (win (get-buffer-window buf t)))
    (ignore-errors (quit-window nil win))))

(defun efrit-sandbox-ui--details-text (req &optional fontify max-lines)
  "Everything known about REQ as plain text, for the menu, the kill ring, or a buffer.
The form or command is the whole input, not the cut detail of the
heading.  With FONTIFY, an elisp form is fontified as Emacs Lisp (for
display).  With MAX-LINES, the form or command is cut to that many
lines with a note that says how many more there are."
  (let* ((tool (efrit-sandbox-request-tool req))
         (cap (efrit-sandbox-request-cap req))
         (target (efrit-sandbox-request-target req))
         (detail (efrit-sandbox-ui--input-text req))
         (what (pcase cap
                 ('elisp "Form to evaluate")
                 ('shell "Command")
                 ('net "Request")
                 ('buffer "Buffer")
                 (_ "Detail")))
         (body (cond
                ((null detail) "")
                ((and fontify (eq cap 'elisp)) (efrit-sandbox-ui--fontify-lisp detail))
                (t detail)))
         (body (if max-lines (efrit-sandbox-ui--first-lines body max-lines) body)))
    (concat
     (format "%s wants to %s" (or tool "a tool") (efrit-sandbox-ui--scope-word req))
     (efrit-sandbox-ui--origin-line req)
     (format "\nProject: %s" (efrit-sandbox-abbreviate (efrit-sandbox-project-root)))
     (cond
      ((and (stringp target) (not (eq cap 'elisp)))
       (format "\nGrant:   %s" (efrit-sandbox-abbreviate target)))
      ((eq cap 'shell)
       (format "\nGrant:   %s" (efrit-sandbox--target-label target)))
      (t ""))
     (if detail (format "\n\n%s:\n%s" what body) "")
     "\n\nGrants in force:\n" (efrit-sandbox-ui--grants-text))))

(defun efrit-sandbox-ui--first-lines (text max-lines)
  "TEXT's first MAX-LINES lines; when more follow, a note with the count and the b key."
  (let* ((lines (split-string text "\n"))
         (shown (seq-take lines max-lines)))
    (concat (string-join shown "\n")
            (when (> (length lines) (length shown))
              (propertize (format "\n… %d more lines (b opens the whole request in a buffer)"
                                  (- (length lines) (length shown)))
                          'face 'shadow)))))

(defun efrit-sandbox-ui--fontify-lisp (text)
  "TEXT with `emacs-lisp-mode' font-lock faces applied."
  (with-temp-buffer
    (insert text)
    (delay-mode-hooks (emacs-lisp-mode))
    ;; font-lock is off in batch and fresh temp buffers until enabled
    (font-lock-mode 1)
    (font-lock-ensure)
    (buffer-string)))

(defun efrit-sandbox-ui--toggle-label ()
  (if efrit-sandbox-ui--details-shown "hide details" "show details"))

(defun efrit-sandbox-ui-toggle-details ()
  "Show the full request in the menu, or the short block again."
  (interactive)
  ;; The heading is a function of this flag; transient re-renders the
  ;; menu after every :transient t suffix, so flipping it is enough
  (setq efrit-sandbox-ui--details-shown (not efrit-sandbox-ui--details-shown)))

(defun efrit-sandbox-ui-yank-details ()
  "Copy the full request text to the kill ring."
  (interactive)
  (when efrit-sandbox-ui--request
    (kill-new (efrit-sandbox-ui--details-text efrit-sandbox-ui--request))
    (message "Sandbox request copied to the kill ring")))

(defun efrit-sandbox-ui-open-details ()
  "Open the full request in a popup buffer (`q' closes it)."
  (interactive)
  (when efrit-sandbox-ui--request
    (efrit-sandbox-ui--show-details efrit-sandbox-ui--request)))

(defun efrit-sandbox-ui--show-details (req)
  "Pop up everything known about REQ.
Shown next to the transient menu, not selected: the menu is still
reading keys.  The popup is dedicated and `q' dismisses it once the
menu is gone; answering the menu removes it too."
  (require 'efrit-ui-helpers)
  (efrit-show-preview efrit-sandbox-ui--details-buffer
                      (efrit-sandbox-ui--details-text req t)
                      'efrit-preview-mode))

(defun efrit-sandbox-ui--grants-text ()
  (let ((gs (efrit-sandbox-grants)))
    (if (null gs) "  (only the default: read inside the project root)"
      (mapconcat (lambda (g) (format "  %-6s %-8s %s" (plist-get g :cap) (plist-get g :scope)
                                     (let ((tg (plist-get g :target)))
                                       (if (eq tg t) "" (efrit-sandbox--target-label tg)))))
                 gs "\n"))))

;; Install as the default prompt
(unless efrit-sandbox-request-function
  (setq efrit-sandbox-request-function #'efrit-sandbox-ui-prompt))

;;; Confirming a project's .efrit files

(defconst efrit-sandbox-ui--project-file-meanings
  `((,efrit-settings-file-name . "the review policy, the loop limits and the default sandbox grants of this project")
    (,efrit-settings-grants-file-name . "what the model may read, write, run or fetch in this project without asking")
    (,efrit-settings-tools-file-name . "tools the model can call; their bodies evaluate Lisp or run a shell line"))
  "What each file under .efrit/ decides, for the confirmation prompt.")

(defconst efrit-sandbox-ui--project-file-choices
  '((?y "yes, honour it" "record this content as confirmed; it applies from now on")
    (?n "no" "ignore the file until it changes again or M-x efrit-doctor confirms it")
    (?o "open the file" "visit it in another window (safe locals only), then ask again"))
  "The answers of `efrit-sandbox-ui--ask-about-project-file', for `read-multiple-choice'.")

(defconst efrit-sandbox-ui--project-file-buffer "*efrit-project-file*"
  "Popup showing the changed project file, or its diff, while the question is up.")

(defun efrit-sandbox-ui--project-file-preview (file old-hash)
  "What to show for FILE: (TEXT . MODE), the diff against the confirmed copy when one is kept.
OLD-HASH names that copy (`efrit-settings-confirmed-copy'); without
one, or when the copy is gone, the whole file is shown."
  (let* ((new (decode-coding-string (or (efrit-settings-read-bytes file) "") 'utf-8))
         (old (and old-hash (efrit-settings-confirmed-copy old-hash))))
    (if (null old)
        (cons new 'js-json-mode)
      (require 'efrit-vcs)
      (cons (efrit-vcs-diff-strings (decode-coding-string old 'utf-8) new "confirmed" "on disk")
            'diff-mode))))

(defun efrit-sandbox-ui--show-project-file (file old-hash)
  "Pop up FILE's preview beside the prompt, not selected (the prompt reads the keys)."
  (require 'efrit-ui-helpers)
  (pcase-let ((`(,text . ,mode) (efrit-sandbox-ui--project-file-preview file old-hash)))
    (efrit-show-preview efrit-sandbox-ui--project-file-buffer text mode)))

(defun efrit-sandbox-ui--hide-project-file ()
  "Remove the project file popup, if shown."
  (when-let* ((buf (get-buffer efrit-sandbox-ui--project-file-buffer))
              (win (get-buffer-window buf t)))
    (ignore-errors (quit-window nil win))))

(defun efrit-sandbox-ui--ask-about-project-file (root file kind old-hash)
  "Ask whether ROOT's FILE (KIND, its name under .efrit/) may be honoured; non-nil for yes.
The preview (diff against the content of OLD-HASH, or the whole file)
stays up while the question is asked; `o' visits the file the way a
read tool would (`efrit-tool-visit-file-for-read': safe locals, no
eval) and asks again.  Only `y' is a yes: C-g is a no."
  (let* ((project (abbreviate-file-name (directory-file-name root)))
         (prompt (format "Efrit: %s/.efrit/%s %s; it decides %s. Honour it?"
                         project kind
                         (if old-hash "changed since you confirmed it" "was never confirmed on this machine")
                         (or (cdr (assoc kind efrit-sandbox-ui--project-file-meanings)) "what efrit reads from it")))
         (answer nil)
         (asking t))
    (unwind-protect
        (progn
          (efrit-sandbox-ui--show-project-file file old-hash)
          (while asking
            (pcase (car (read-multiple-choice prompt efrit-sandbox-ui--project-file-choices))
              (?y (setq answer t asking nil))
              (?o (pop-to-buffer (efrit-tool-visit-file-for-read file)))
              (_ (setq asking nil)))))
      (efrit-sandbox-ui--hide-project-file))
    answer))

(defun efrit-sandbox-ui-confirm-project-file (root file kind old-hash _new-hash)
  "The `efrit-settings-confirm-function': ask the user about ROOT's changed FILE.
KIND is the file's name under .efrit/, OLD-HASH the hash of the
content last confirmed (nil when none).  Returns non-nil when the
user said yes.  One session's prompt at a time, and answered by
policy when nobody is here (`efrit-with-prompt-turn' with a nil
default: unattended means not honoured)."
  (efrit-with-prompt-turn (format "the %s confirmation" kind) nil
    (efrit-sandbox-ui--ask-about-project-file root file kind old-hash)))

(unless efrit-settings-confirm-function
  (setq efrit-settings-confirm-function #'efrit-sandbox-ui-confirm-project-file))

;;; Listing and editing live in efrit-permissions-ui (`M-x efrit-sandbox',
;;; `M-x efrit-permissions').  Loaded lazily from the prompt's `l' key.

(declare-function efrit-sandbox "efrit-permissions-ui")

(provide 'efrit-sandbox-ui)

;;; efrit-sandbox-ui.el ends here
