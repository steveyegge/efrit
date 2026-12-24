;;; efrit-sandbox.el --- Scope-based capability sandbox -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; efrit may not read, write, or execute anything the user has not
;; granted.  Grants are *scopes*, decided per project:
;;
;;   read   PREFIX   read files/dirs under PREFIX (search, vcs, read_file)
;;   write  PREFIX   create/edit/delete files under PREFIX, save buffers
;;   exec   elisp    evaluate Lisp (eval_sexp)
;;   exec   shell    run shell commands (one grant; see below)
;;   exec   net      fetch URLs / web search
;;   buffer TARGET   touch a live buffer (read or edit its text)
;;
;; A PREFIX is a directory (or file) path.  It includes the Tramp
;; remote identity, so /ssh:host:/proj is a different scope from
;; /proj.  The project root gets `read' by default and nothing else.
;;
;; The `buffer' capability closes a hole the file checks cannot see: a
;; live buffer already visiting a file outside the project exposes that
;; file's contents through buffer operations (buffer-string, insert,
;; save) that resolve no file name, so the file-name handler never
;; fires.  Reading or editing such a buffer needs a `buffer' grant.
;; The buffer the user works in, efrit's own UI buffers, and buffers
;; visiting a file inside the project are allowed without asking (see
;; `efrit-sandbox-buffer-allowed-p').  A grant's TARGET is the visited
;; file's path when the buffer has one, else the cons (buffer . NAME).
;;
;; When a tool needs more than the current scope allows, it does not
;; run.  `efrit-sandbox-check' signals `efrit-sandbox-denied' carrying
;; a *request* -- the minimal grant that would have let it proceed.
;; The UI (efrit-sandbox-ui) turns that into a prompt offering the
;; grant once / for this session / for this project.  Project grants
;; are persisted as JSON in .efrit/sandbox.json (efrit-sandbox-store);
;; `.efrit/' itself is a hard write deny for every path, including
;; eval_sexp.
;;
;; A shell grant names commands (git, make, ...), not a blanket
;; permission; see "Shell commands" below.  That is a boundary
;; against accidents, not against a hostile model: any command can
;; escalate to any other.  Most of what an agent wants from a shell is
;; available through Emacs primitives, which *are* checked.
;;
;; Pure Executor: this is security filtering, which ARCHITECTURE.md
;; allows.  No task logic lives here.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-tool-utils)   ; efrit-project-root, efrit-tool--get-project-root
(require 'efrit-settings)
(require 'efrit-events)
(require 'efrit-approval)
(require 'efrit-deferred)
(require 'vc)
(require 'url-parse)

(declare-function efrit-sandbox-store-save "efrit-sandbox-store")
(declare-function efrit-sandbox-store-ensure-loaded "efrit-sandbox-store")

(defgroup efrit-sandbox nil
  "Scope-based sandbox for tool access."
  :group 'efrit
  :prefix "efrit-sandbox-")

(defcustom efrit-sandbox-enabled t
  "When non-nil, every tool access is checked against the granted scope.
nil restores the pre-0.5 prefix check only (efrit-project-sandbox)."
  :type 'boolean
  :group 'efrit-sandbox)

(defcustom efrit-sandbox-default-project-grants '(read)
  "Capabilities granted on the project root without asking.
A list drawn from `read', `write', `elisp', `shell', `net', `buffer'.
The default lets the model read the project it was invoked in;
anything else asks."
  :type '(set (const read) (const write) (const elisp) (const shell)
              (const net) (const buffer))
  :group 'efrit-sandbox)

(defcustom efrit-sandbox-always-deny
  '("\\.efrit/" "\\.ssh/" "\\.gnupg/" "\\.authinfo" "\\.netrc" "\\.password-store/"
    "id_rsa" "id_ed25519" "id_ecdsa" "\\.pem\\'" "\\.key\\'")
  "Regexps matched against any path; a match is denied regardless of grants.
`.efrit/' holds the sandbox's own persisted state and must never be
model-writable."
  :type '(repeat regexp)
  :group 'efrit-sandbox)

(defcustom efrit-sandbox-always-deny-write
  '("\\.dir-locals\\(?:-2\\)?\\.el\\'" "/\\.git\\(?:/\\|\\'\\)")
  "Regexps matched against any path a write names; a match is denied regardless of grants.
`.dir-locals.el' is code Emacs applies to every file under it: the
model may read one, never plant or change one.

The `.git' entry of a work tree is the same kind of place: git runs
the programs in `.git/hooks' and obeys `.git/config', so a write there
is code that runs later, outside the sandbox.  The regexp matches the
`.git' directory, everything under it, and the `.git' file of a
worktree or a submodule.  The model may read them.  efrit's own VC
tools run git as a program and write no file there themselves, so the
list does not stop them.  A command line is not a path: the shell
capability decides it, and this list does not see it."
  :type '(repeat regexp)
  :group 'efrit-sandbox)

(defconst efrit-sandbox-capabilities '(read write elisp shell net buffer)
  "Every capability the sandbox knows, in display order.")

;;; Remote hosts
;;
;; A path with a TRAMP prefix is on another machine.  The local
;; project's default grants never apply to it, even when the project
;; root itself is remote: what the model may read or write there is
;; decided per host by `efrit-sandbox-remote-hosts', falling back to
;; `efrit-sandbox-remote-default'.  Every read and write the sandbox
;; sees goes through this: the file tools (`efrit-resolve-path'), the
;; eval file-name handler, buffers visiting remote files, and shell
;; commands run in a remote root.

(defconst efrit-sandbox-remote-policies '(allow ask once deny)
  "What a remote host policy may say for `:read' or `:write'.
allow: no prompt, the whole host.  ask: prompt, all scopes offered.
once: prompt, only a one-time grant offered.  deny: refused without a
prompt.")

(defcustom efrit-sandbox-remote-hosts nil
  "Per-host sandbox policy for remote (TRAMP) paths.
An alist of (HOST . (:read POLICY :write POLICY)); the first entry
that matches wins.  HOST is read one of three ways:

  a plain host name (\"build-box\", \"box.example.com\"): matches that
    host and its subdomains, case-insensitively, and nothing else
    (\"build-box\" does not match \"build-box.other.example\"
    or \"build-boxes\");
  a string starting with \"/\" (\"/sudo:\", \"/ssh:me@box:\"): a prefix
    of the path's remote identity, as written;
  a regexp, recognised by any of the characters \\ [ ] ^ $ * + ?
    (\"prod-.*\", \"\\\\`db[0-9]+\"): matched whole, anchored at both
    ends, against the host part and against the remote identity.

POLICY is one of `efrit-sandbox-remote-policies'; a missing key falls
back to `efrit-sandbox-remote-default'.

  ((\"build-box\" . (:read allow :write ask))
   (\"prod-.*\" . (:read once :write deny))
   (\"/sudo:\" . (:read deny :write deny)))"
  :type '(alist :key-type (string :tag "Host or regexp")
                :value-type (plist :key-type (choice (const :read) (const :write))
                                   :value-type (choice (const allow) (const ask)
                                                       (const once) (const deny))))
  :group 'efrit-sandbox)

(defcustom efrit-sandbox-remote-default '(:read ask :write once)
  "Policy for remote hosts not in `efrit-sandbox-remote-hosts'.
The default asks for reads (any scope) and allows writes one at a
time only: a remote machine is somebody's box, not a scratch tree."
  :type '(plist :key-type (choice (const :read) (const :write))
                :value-type (choice (const allow) (const ask) (const once) (const deny)))
  :group 'efrit-sandbox)

(defun efrit-sandbox-abbreviate (path)
  "`abbreviate-file-name' that never touches a remote host.
On a remote name Emacs's version asks TRAMP whether the file system is
case-insensitive, which opens the connection; the sandbox must not
connect just to display or log a path.  A remote PATH comes back as
written."
  (if (and (stringp path) (file-remote-p path))
      path
    (abbreviate-file-name path)))

(defun efrit-sandbox-remote-host (path)
  "The host part of remote PATH (\"box\" of \"/ssh:me@box:/x\"), or nil."
  (when (stringp path)
    (or (file-remote-p path 'host) nil)))

(defun efrit-sandbox-remote-host-entry-matches-p (pattern identity host)
  "Non-nil when PATTERN, a key of `efrit-sandbox-remote-hosts', names HOST.
IDENTITY is the path's remote prefix (\"/ssh:me@box:\").  The three
readings of PATTERN are those the option documents: an identity
prefix, a whole-string regexp, or a plain host name that covers
itself and its subdomains.  An unanchored `string-match-p' let
\"build-box\" cover \"build-box.attacker.example\" and inherit its
`allow'."
  (cond
   ((not (stringp pattern)) nil)
   ((string-prefix-p "/" pattern) (string-prefix-p pattern identity))
   ((string-match-p "[][\\^$*+?]" pattern)
    (let ((anchored (concat "\\`\\(?:" pattern "\\)\\'")))
      (condition-case nil
          (or (string-match-p anchored host) (string-match-p anchored identity))
        (invalid-regexp nil))))
   (t (and (not (string-empty-p host)) (efrit-sandbox-host-under-p host pattern)))))

(defun efrit-sandbox-remote-policy (path cap)
  "The policy symbol for CAP (`read' or `write') on remote PATH.
nil when PATH is not remote or CAP is not a file capability."
  (when (and (memq cap '(read write)) (stringp path) (file-remote-p path))
    (let* ((identity (file-remote-p path))
           (host (or (efrit-sandbox-remote-host path) ""))
           (key (if (eq cap 'read) :read :write))
           (entry (cl-find-if
                   (lambda (e) (efrit-sandbox-remote-host-entry-matches-p (car e) identity host))
                   efrit-sandbox-remote-hosts)))
      (or (and entry (plist-get (cdr entry) key))
          (plist-get efrit-sandbox-remote-default key)
          'ask))))

(defun efrit-sandbox-remote-p (target)
  "Non-nil if grant TARGET names a remote file (a string with a TRAMP prefix)."
  (and (stringp target) (file-remote-p target) t))

;;; Shell commands
;;
;; A shell grant names commands, not a blanket permission.  The
;; grant's target is one of
;;
;;   t                      any command (the old single grant; still
;;                          offered, behind a separate key)
;;   (shell "git" "sed")    these command names, in any pipeline
;;   (command . "LINE")     this exact command line; never persisted,
;;                          the shape of a once-grant on a dangerous line
;;
;; A request for "git log | sed s/x//" needs git and sed both covered.
;; The command names are found by a shell-agnostic split on |, ||, &&,
;; ;, &, newlines and command substitution; wrappers (env, xargs,
;; nohup, time, ...) expose the command they run.  The split errs
;; toward finding *more* command words, so an unusual construct asks
;; rather than slips through.
;;
;; Any command can still write a shell script and run it, so this is
;; not a security boundary against a hostile model.  It is a boundary
;; against accidents: the model that was granted "git" does not get
;; "rm -rf" for free, and the user sees what is being run under which
;; grant.  `efrit-sandbox-shell-always-ask' handles the lines where an
;; accident is expensive: they are asked every time, once only, and
;; no standing grant covers them.

(defcustom efrit-sandbox-shell-always-ask
  '("\\brm\\s-+-[a-zA-Z]*\\(?:r[a-zA-Z]*f\\|f[a-zA-Z]*r\\)"   ; rm -rf, rm -fr
    "\\bsudo\\b" "\\bdoas\\b" "\\bsu\\b"
    "\\bgit\\s-+push\\b.*\\(?:--force\\|-f\\b\\|\\+[a-zA-Z]\\)"
    "\\bgit\\s-+reset\\s-+--hard"
    "\\bgit\\s-+clean\\s-+-[a-zA-Z]*[fdx]"
    "\\bgit\\s-+branch\\s-+-D\\b"
    "\\bgit\\s-+checkout\\s-+\\(?:--\\|\\.\\)"
    "\\bdd\\s-+.*of="
    "\\bmkfs\\b" "\\bfdisk\\b" "\\bparted\\b"
    "\\bchmod\\s-+\\(?:-R\\s-+\\)?[0-7]*777\\b"
    "\\bchown\\s-+-R\\b"
    "\\(?:curl\\|wget\\)\\b.*|\\s-*\\(?:ba\\|z\\)?sh\\b"
    ">\\s-*/dev/\\(?:sd\\|nvme\\|disk\\)"
    "\\bshutdown\\b" "\\breboot\\b" "\\bhalt\\b" "\\bkill\\s-+-9\\s-+-1\\b"
    ":()\\s-*{")
  "Regexps for shell lines that are asked about every time they run.
A match is never covered by a standing grant (not even a project-wide
\"any command\" grant or a `shell' default grant): the prompt offers
only \"once\", and asks for confirmation.  The list is about the
cost of an accident, not about malice; add the commands that would
ruin your day."
  :type '(repeat regexp)
  :group 'efrit-sandbox)

(defconst efrit-sandbox-shell--separators
  "\\(?:||\\|&&\\||&?\\|;\\|&\\|\n\\|`\\)"
  "Where one command ends and the next may begin, outside substitutions.")

(defun efrit-sandbox-shell--lift-substitutions (line)
  "LINE with every $(...) and (...) group moved out into its own segment.
The inner text is a command line of its own.  The group is removed
from the outer word, since the rest of that word is a path fragment,
not a command: ls dir/$(date)/f is ls and date, nothing else.
Nested groups are handled by repeating until none is left; an
unbalanced paren leaves the rest as is."
  (let ((out line) (lifted nil) (guard 0))
    (while (and (< guard 20)
                (string-match "\\$?(\\([^()]*\\))" out))
      (cl-incf guard)
      (push (match-string 1 out) lifted)
      (setq out (concat (substring out 0 (match-beginning 0))
                        (substring out (match-end 0)))))
    (mapconcat #'identity (cons out (nreverse lifted)) " ; ")))

(defun efrit-sandbox-shell--strip-noise (line)
  "LINE without quoted strings and redirections, which are not commands.
Quoted text may hold separators (git commit -m \"a; b\"); `2>&1' holds
an ampersand.  Escaped quotes are not understood: a line that still
confuses the split asks for more than it needs, never less."
  (let ((s line))
    ;; a backslash-escaped character is text: `\;' does not end a
    ;; command and `\"' does not open a string (run_program lines are
    ;; built with `shell-quote-argument', all backslashes)
    (setq s (replace-regexp-in-string "\\\\." "_" s))
    (setq s (replace-regexp-in-string "\"[^\"]*\"" "\"\"" s))
    (setq s (replace-regexp-in-string "'[^']*'" "''" s))
    (setq s (replace-regexp-in-string "[0-9]*>&[0-9-]+" "" s))
    (setq s (replace-regexp-in-string "[0-9]*[<>]\\{1,2\\}[ \t]*[^ \t|;&]+" "" s))
    s))

(defconst efrit-sandbox-shell--wrappers
  '("env" "nohup" "time" "timeout" "nice" "ionice" "exec" "command" "builtin"
    "xargs" "watch" "sudo" "doas" "strace" "ltrace" "caffeinate" "stdbuf" "unbuffer")
  "Commands whose first non-option argument is itself a command to run.
Both names are reported: the wrapper needs a grant too.")

(defconst efrit-sandbox-shell--keywords
  '("for" "in" "do" "done" "if" "then" "elif" "else" "fi" "while" "until" "case" "esac"
    "select" "function" "{" "}" "!" "[" "[[" "]]" "eval")
  "Words that are shell syntax, not programs.  `eval' runs the rest of
its arguments as a line: the commands on it are already in the split.")

(defun efrit-sandbox-shell--word-command (word)
  "WORD stripped of quotes and directory, or nil if it is not a command word."
  (let ((w (replace-regexp-in-string "\\`[\"']+\\|[\"']+\\'" "" word)))
    (cond
     ((string-empty-p w) nil)
     ((string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*=" w) nil)   ; VAR=value
     ((member w efrit-sandbox-shell--keywords) nil)
     (t (file-name-nondirectory w)))))

(defun efrit-sandbox-shell--segment-commands (segment)
  "Command names in one pipeline SEGMENT (no separators inside)."
  (let ((words (split-string segment "[ \t]+" t)) (out nil) (want-command t))
    (while (and words want-command)
      (let* ((word (pop words))
             (name (efrit-sandbox-shell--word-command word)))
        (cond
         ;; `for v in a b', `case x in', `select v in': the rest of the
         ;; segment is words, not a command
         ((member word '("for" "case" "select")) (setq want-command nil))
         ;; `[ -d x ]' and `[[ … ]]': operands follow, not a command
         ((member word '("[" "[[")) (setq want-command nil))
         ((null name))                              ; assignment/redirect: keep looking
         ((string-prefix-p "-" name)                ; an option of a wrapper: skip
          nil)
         (t
          (push name out)
          (setq want-command (member name efrit-sandbox-shell--wrappers))
          ;; `timeout 5 cmd' and `nice -n 5 cmd': skip the numeric argument
          (when (and want-command words (string-match-p "\\`[0-9]+[smhd]?\\'" (car words)))
            (pop words))))))
    (nreverse out)))

(defun efrit-sandbox-shell-commands (line)
  "The distinct command names a shell LINE would run, in order.
Nil for an empty line."
  (let ((out nil))
    (dolist (segment (split-string (efrit-sandbox-shell--lift-substitutions
                                    (efrit-sandbox-shell--strip-noise line))
                                   efrit-sandbox-shell--separators t))
      (dolist (name (efrit-sandbox-shell--segment-commands segment))
        (unless (member name out) (push name out))))
    (nreverse out)))

(defvar efrit-sandbox-shell-ask-every-time-lines nil
  "Shell lines a caller binds here so this check asks about them whatever the grants.
A caller that knows a line must reach the user every time (the eval
guard, for an external Emacs the reviewer vouched for) binds the list
around its `efrit-sandbox-check'; the lines then count as always-ask
lines: no standing grant covers them, the prompt offers once only.
Not a user option: `efrit-sandbox-shell-always-ask' is the user's list.")

(defun efrit-sandbox-shell-always-ask-match (line)
  "The first regexp in `efrit-sandbox-shell-always-ask' that matches LINE, or nil.
LINE itself when a caller named it in `efrit-sandbox-shell-ask-every-time-lines'."
  (or (car (member line efrit-sandbox-shell-ask-every-time-lines))
      (cl-some (lambda (re) (and (string-match-p re line) re)) efrit-sandbox-shell-always-ask)))

(defun efrit-sandbox-shell-target-p (target)
  "Non-nil if TARGET is a command-list shell target (shell NAME...)."
  (and (consp target) (eq (car target) 'shell)
       (listp (cdr target)) (cl-every #'stringp (cdr target))))

(defun efrit-sandbox-shell-target-commands (target)
  "The command names of a shell TARGET, or nil for t / exact-line targets."
  (and (efrit-sandbox-shell-target-p target) (cdr target)))

;;; Per-project default grants (the "sandbox" section of .efrit/settings.json)
;;
;;   "sandbox": {"default-grants": ["read", "write"]}
;;
;; Overrides `efrit-sandbox-default-project-grants' for that project.
;; An empty list is a valid override (nothing by default, not even
;; read), so presence of the key decides, not its truthiness.

(defconst efrit-sandbox-settings-section "sandbox"
  "The section of the project settings file this module owns.")

(defun efrit-sandbox-project-default-grants (&optional root)
  "ROOT's own default-grants override: a list of capabilities, or `unset'.
An invalid list in the file counts as unset."
  (let ((section (efrit-settings-get (efrit-settings-root-for (or root (efrit-sandbox-project-root)))
                                     efrit-sandbox-settings-section)))
    (if (and (hash-table-p section) (listp (gethash "default-grants" section 'unset))
             (not (eq (gethash "default-grants" section 'unset) 'unset)))
        (let ((raw (gethash "default-grants" section)))
          (if (null raw) nil
            (or (efrit-settings-symbol-list raw efrit-sandbox-capabilities) 'unset)))
      'unset)))

(defun efrit-sandbox-effective-default-grants (&optional root)
  "Capabilities granted on ROOT without asking.
The session's approval level (`efrit-approval-grants') when the
check runs as a session's code or in an agent buffer; else the
project override, else the option.  The level is the user's choice
for this agent; a settings.json written at another level does not
narrow it (0.23.0)."
  (let ((level (and (fboundp 'efrit-approval--session)
                    (efrit-approval--session)
                    (efrit-approval-grants))))
    (if level
        level
      (let ((project (efrit-sandbox-project-default-grants root)))
        (if (eq project 'unset) efrit-sandbox-default-project-grants project)))))

(defun efrit-sandbox-set-project-default-grants (grants &optional root)
  "Write GRANTS (a list of capabilities, possibly empty) as ROOT's default grants.
GRANTS `unset' removes the override.  So does a value equal to
`efrit-sandbox-default-project-grants': a settings.json that restates
the default is noise in the user's repository (tzz, 2026-10-07)."
  (let ((same-as-default
         (and (listp grants)
              (null (cl-set-exclusive-or grants efrit-sandbox-default-project-grants)))))
    (efrit-settings-put (efrit-settings-root-for (or root (efrit-sandbox-project-root)))
                        efrit-sandbox-settings-section
                        (unless (or (eq grants 'unset) same-as-default)
                          (let ((h (make-hash-table :test 'equal)))
                            (puthash "default-grants" (mapcar #'symbol-name grants) h)
                            h)))))

;;; Errors

(define-error 'efrit-sandbox-denied "Sandbox: access denied")

;;; Grant representation
;;
;; A grant is a plist (:cap CAP :target TARGET :scope SCOPE) where
;;   CAP    ∈ read write elisp shell net buffer
;;   TARGET a canonical directory/file path for read/write, or t;
;;          for buffer, a canonical file path or the cons (buffer . NAME)
;;   SCOPE  ∈ once session project
;; Session and once grants live in memory; project grants are what
;; efrit-sandbox-store persists.  Lookup: a request (cap target) is satisfied by
;; any grant with the same cap whose target is t or a prefix of the
;; request target.

(defvar efrit-sandbox-request-origin nil
  "Who is calling the tool when it is not the model: a string such as
\"bin/efrit\" or \"mcp\", or nil for the model.  A caller outside a
model loop binds it around the call; every request created meanwhile
carries it, so the prompt and the transcript can say that the form
came from an external agent.")

(cl-defstruct (efrit-sandbox-request (:constructor efrit-sandbox-request-create))
  cap target tool detail
  ;; set by the prompt when the user edited the shell line or form
  ;; before allowing it; the tool runs the edited text instead
  edited
  ;; set by the prompt when the user refused with a reason: the words
  ;; go to the model in the denial, so it learns what was wrong.  The
  ;; symbol `explain-first' when the user wanted the model's reason
  ;; before an answer (`efrit-sandbox-request-explain-first-p')
  feedback
  ;; non-nil when the user saw a prompt (or a standing N answered it):
  ;; a refusal without it is efrit's rule, and the denial says so
  asked
  ;; non-nil when the question was kept for later instead of answered
  ;; no: the turn pauses on it and the call is run again when the
  ;; user answers (0.33.0).  The value is the reason: `away' (nobody
  ;; was there to ask) or `prompt-busy' (another session's prompt was
  ;; open), see `efrit-deferred-note'
  deferred
  ;; the external caller, from `efrit-sandbox-request-origin' at
  ;; creation; nil when the model asked
  (origin efrit-sandbox-request-origin)
  ;; the whole input the detail was cut from (the full form of an
  ;; eval, the full command line), for the prompt's edit and details
  ;; views; nil when the detail is the whole input
  input)

;; "Explain first" is a value of the feedback slot, not a slot of its
;; own.  A new slot changes the layout of the record.  A compiled file
;; that inlined the constructor before the change makes short records,
;; and the accessor of the new slot signals on them.

(defun efrit-sandbox-request-explain-first-p (req)
  "Non-nil when the user answered REQ with \"explain first\".
The request is then undecided: the model gives its reason, makes the
same request again, and the user is asked again."
  (eq (efrit-sandbox-request-feedback req) 'explain-first))

(defun efrit-sandbox-request-set-explain-first (req)
  "Record on REQ that the user wants the model's reason before an answer."
  (setf (efrit-sandbox-request-feedback req) 'explain-first))

;;; Per-turn state, per session
;;
;; The once grant, the edited input and the standing answer (N / q)
;; belong to one turn of one session.  With several sessions (and
;; prompts that nest: a sentinel runs another session's tools inside
;; this session's `recursive-edit'), a global would let session B
;; take A's once grant or inherit A's deny-all.  They are kept per
;; `efrit-current-session-id'; code outside any session uses the nil
;; key (multi-session audit, 2026-09-28).

(defvar efrit-sandbox--turn-state (make-hash-table :test 'equal)
  "Session id (or nil) -> plist of per-turn state.
:once GRANT, :edited (TOOL . TEXT), :answer SYMBOL, and :refused, the
\(CAP . TARGET) pairs the user said no to at a prompt this turn.")

(defvar efrit-current-session-id)

(defun efrit-sandbox--turn-get (key)
  (plist-get (gethash (bound-and-true-p efrit-current-session-id) efrit-sandbox--turn-state) key))

(defun efrit-sandbox--turn-set (key value)
  (let ((id (bound-and-true-p efrit-current-session-id)))
    (puthash id (plist-put (gethash id efrit-sandbox--turn-state) key value)
             efrit-sandbox--turn-state)
    value))

(defun efrit-sandbox-take-edited-input (tool)
  "The edited input the user supplied at TOOL's prompt just now, or nil.
Consumed: a second call returns nil.  Callers: shell_exec runs the
edited command line, eval_sexp reads the edited form."
  (let ((edited (efrit-sandbox--turn-get :edited)))
    (when (and edited (equal (car edited) tool))
      (prog1 (cdr edited)
        (efrit-sandbox--turn-set :edited nil)))))

(defun efrit-sandbox-request-editable-p (req)
  "Non-nil if REQ is one whose input the user can edit before allowing:
shell_exec's command line, any elisp form, or a tool definition
\(define_tool's detail is the definition's JSON; the edited text is what
gets defined).  Every `elisp' request at the prompt comes from
`efrit-sandbox-eval-form', which reads the edit back under the
request's tool, whichever lisp-dev tool that is."
  (and (stringp (efrit-sandbox-request-detail req))
       (not (string-empty-p (efrit-sandbox-request-detail req)))
       (pcase (efrit-sandbox-request-cap req)
         ('elisp t)
         ('shell (equal (efrit-sandbox-request-tool req) "shell_exec"))
         ('write (equal (efrit-sandbox-request-tool req) "define_tool"))
         (_ nil))))

(defvar efrit-sandbox--session-grants (make-hash-table :test 'equal)
  "Project root -> list of grant plists valid for this Emacs session.")

(defvar efrit-sandbox--project-grants (make-hash-table :test 'equal)
  "Project root -> list of grant plists loaded from the project's store.")

(defvar efrit-sandbox-request-function nil
  "Function called with an `efrit-sandbox-request' when a check fails.
It must return a scope symbol (`once' `session' `project') to grant
the request at that scope, or nil to deny.  efrit-sandbox-ui sets
this to an interactive prompt; nil means every failure is a denial.")

;;; Buffer identity (injected by efrit-context-sources to avoid a
;;; dependency cycle; safe fallbacks when it is not loaded).

(defvar efrit-sandbox-target-buffer-function nil
  "Function of no args returning the buffer the user works in, or nil.
Set from efrit-context-sources.  That buffer is allowed without a
`buffer' grant.")

(defvar efrit-sandbox-agent-buffer-p-function nil
  "Predicate on a buffer: non-nil if it is one of efrit's own UI buffers.
Set from efrit-context-sources.  efrit's buffers never need a grant.")

(defun efrit-sandbox--own-buffer-p (buffer)
  "Non-nil if BUFFER is efrit's own UI buffer, or a hidden/temp buffer.
Hidden buffers (name starts with a space) are Emacs scratch space the
model creates itself; they carry no user file, so they are exempt."
  (or (string-prefix-p " " (buffer-name buffer))
      (and efrit-sandbox-agent-buffer-p-function
           (condition-case nil
               (funcall efrit-sandbox-agent-buffer-p-function buffer)
             (error nil)))))

(defun efrit-sandbox-buffer-target (buffer)
  "The grant target that identifies BUFFER.
Its visited file's canonical path when it has one, else (buffer . NAME)."
  (let ((file (buffer-local-value 'buffer-file-name buffer)))
    (if (and (stringp file) (not (string-empty-p file)))
        (efrit-sandbox-canonical file)
      (cons 'buffer (buffer-name buffer)))))

(defcustom efrit-sandbox-guarded-buffer-regexps
  '("\\`\\*\\(?:shell\\|eshell\\|terminal\\|vterm\\|ansi-term\\)"
    "\\`\\*eww"                       ; pages the user is logged in to
    "\\`\\*Article"                   ; Gnus article buffers
    "\\`\\*mu4e\\|\\`\\*notmuch"
    "\\`\\*Org Agenda\\*\\'")
  "Fileless buffers that still need a `buffer' grant, by name.
A buffer with no visited file is otherwise free to touch: it holds
nothing the file sandbox protects (tzz, 2026-11-11: \"the scratch
buffer should be fair game\").  These are the exceptions: buffers that
show the user's mail, shells with their history, and pages they are
logged in to.  `*Messages*' is not one of them, though it can hold an
echoed password or token; add a regexp for it to get the prompt back."
  :type '(repeat regexp)
  :group 'efrit-sandbox)

(defun efrit-sandbox-guarded-buffer-p (buffer)
  "Non-nil when fileless BUFFER matches `efrit-sandbox-guarded-buffer-regexps'."
  (let ((name (buffer-name buffer)))
    (cl-some (lambda (re) (string-match-p re name)) efrit-sandbox-guarded-buffer-regexps)))

(defun efrit-sandbox--fileless-local-buffer-p (buffer)
  "Non-nil when BUFFER's grant target is a buffer, not a file, and it is not remote.
Judged by `efrit-sandbox-buffer-target', the same source the rest of
the sandbox uses for the buffer, so a file target from anywhere else
is not mistaken for a scratch buffer."
  (and (consp (efrit-sandbox-buffer-target buffer))
       (let ((dir (buffer-local-value 'default-directory buffer)))
         (not (and (stringp dir) (file-remote-p dir))))))

;;; Canonical paths

(defun efrit-sandbox-canonical (path)
  "Canonical form of PATH for prefix comparison: `efrit-canonical-path'.
The settings registry keys its roots on the same function, so a
root the sandbox asks about is a root the registry knows."
  (efrit-canonical-path path))

(defun efrit-sandbox--under-p (path prefix)
  "Non-nil if canonical PATH is PREFIX or below it, on the same host."
  (and (equal (file-remote-p path) (file-remote-p prefix))
       (or (string-prefix-p (file-name-as-directory prefix) path)
           (string= path prefix)
           (string= (file-name-as-directory path) (file-name-as-directory prefix)))))

(defun efrit-sandbox-project-root ()
  "Canonical project root the sandbox is keyed on."
  (efrit-sandbox-canonical (efrit-tool--get-project-root)))

;;; Grant queries

(defun efrit-sandbox-grants (&optional root)
  "All grants in force for ROOT (default current project): project then session."
  (let ((root (or root (efrit-sandbox-project-root))))
    (append (gethash root efrit-sandbox--project-grants)
            (gethash root efrit-sandbox--session-grants))))

(defun efrit-sandbox-repo-of (target)
  "The canonical VC work-tree root that contains path TARGET, or nil.
Local paths only.  $HOME or / as a work tree (a dotfiles checkout) is
not a repository for this purpose: a grant on it would be a grant on
everything."
  (when (and (stringp target) (not (efrit-sandbox-remote-p target)))
    (let* ((dir (if (directory-name-p target) target (file-name-directory target)))
           ;; a file the model is about to create sits in a directory
           ;; that may not exist yet: the nearest existing ancestor
           ;; says which checkout it will belong to
           (dir (let ((d dir))
                  (while (and d (not (file-directory-p d)) (not (string= d "/")))
                    (setq d (file-name-directory (directory-file-name d))))
                  d)))
      (and dir (efrit-checkout-root dir)))))

(defun efrit-sandbox-grants-for (cap target root)
  "The grants that may cover CAP on TARGET: ROOT's, and the target's repo's.
A grant made \"for this project\" is keyed on the repository the file
belongs to, so it holds from any agent buffer (tzz, 2026-10-01: one
turn asked six times with the root at ~/).  Repos only add their own
grants when TARGET lies inside them."
  (let ((repo (or (and (memq cap '(read write buffer)) (efrit-sandbox-repo-of target))
                  ;; shell / net / elisp: the checkout the asking root sits in
                  (efrit-sandbox-repo-of (file-name-as-directory root)))))
    (append (efrit-sandbox-grants root)
            (and repo (not (equal repo root))
                 (progn (efrit-sandbox-store-ensure-loaded repo)
                        (efrit-sandbox-grants repo))))))

(defun efrit-sandbox--shell-grant-covers-p (gt line)
  "Non-nil if shell grant target GT covers the command LINE.
An always-ask LINE is covered only by an exact (command . LINE) grant."
  (let ((always (and (stringp line) (efrit-sandbox-shell-always-ask-match line))))
    (cond
     ((and (consp gt) (eq (car gt) 'command)) (equal (cdr gt) line))
     (always nil)
     ((eq gt t) t)
     ((eq line t) nil)                  ; a blanket request needs a blanket grant
     ((efrit-sandbox-shell-target-p gt)
      (let ((names (efrit-sandbox-shell-grant-names line)))
        (and names (cl-subsetp names (cdr gt) :test #'equal))))
     (t nil))))

(defun efrit-sandbox--grant-covers-p (grant cap target)
  (and (eq (plist-get grant :cap) cap)
       (let ((gt (plist-get grant :target)))
         (if (eq cap 'shell)
             (efrit-sandbox--shell-grant-covers-p gt target)
           (or (eq gt t)
               ;; a fileless-buffer target: (buffer . NAME), matched exactly
               (and (consp target) (consp gt) (equal target gt))
               ;; a network host: (host . NAME) covers NAME and its subdomains
               (and (efrit-sandbox-host-target-p target) (efrit-sandbox-host-target-p gt)
                    (efrit-sandbox-host-under-p (cdr target) (cdr gt)))
               (and (stringp target) (stringp gt)
                    (efrit-sandbox--under-p target gt)))))))

(defun efrit-sandbox-host-target-p (target)
  "Non-nil if TARGET is a network host grant target, (host . NAME)."
  (and (consp target) (eq (car target) 'host) (stringp (cdr target))))

(defun efrit-sandbox-host-under-p (host domain)
  "Non-nil if HOST is DOMAIN or a subdomain of it."
  (let ((host (downcase host)) (domain (downcase domain)))
    (or (string= host domain)
        (string-suffix-p (concat "." domain) host))))

(defun efrit-sandbox--always-denied-p (target)
  "Non-nil when TARGET matches `efrit-sandbox-always-deny'.
Case is ignored whatever the caller bound `case-fold-search' to: the
list is a boundary, and on a case-insensitive file system ~/.SSH/ is
~/.ssh/.  Over-matching on a case-sensitive one only denies more."
  (and (stringp target)
       (let ((case-fold-search t))
         (cl-some (lambda (re) (string-match-p re target)) efrit-sandbox-always-deny))))

(defun efrit-sandbox--always-denied-name-p (target)
  "Non-nil when TARGET matches `efrit-sandbox-always-deny' as named or as resolved.
The checks on canonical paths see the truename, and a symlink out of
a protected directory (~/.ssh/config kept in a dotfiles checkout)
resolves to a path the regexps do not match.  The name the model
used still says what it is after, so both spellings are tested
\(2026-12-09: a write to ~/.ssh/config was not refused)."
  (and (stringp target)
       (or (efrit-sandbox--always-denied-p (expand-file-name target))
           (efrit-sandbox--always-denied-p (efrit-sandbox-canonical target)))))

(defun efrit-sandbox--trust-store-p (target)
  "Non-nil when TARGET is the project registry, a confirmed copy of a project file, or the data directory itself.
The registry (`efrit-settings-registry-file') and the copies
\(`efrit-settings-trusted-copies-directory') hold efrit-settings's
trust decisions: which roots are registered and the bytes of each
`.efrit/' file the user confirmed.  A write there would confirm a
file nobody read; a rename or delete of `efrit-data-directory' itself
would swap them wholesale.  The contents of the data directory are
otherwise a housekeeping place where a write passes without a prompt
\(`efrit-sandbox--housekeeping-directories'), so this is tested
before that rule, on the name as given and as resolved."
  (and (stringp target)
       (let* ((data (file-name-as-directory (expand-file-name efrit-data-directory)))
              (registry (efrit-settings-registry-file))
              (copies (file-name-as-directory
                       (expand-file-name efrit-settings-trusted-copies-directory data))))
         (cl-some (lambda (name)
                    (or (equal (file-name-as-directory name) data)
                        (equal (file-name-as-directory name) (efrit-sandbox-canonical data))
                        (equal name (expand-file-name registry))
                        (equal name (efrit-sandbox-canonical registry))
                        (efrit-sandbox--under-p name copies)
                        (efrit-sandbox--under-p name (efrit-sandbox-canonical copies))))
                  (list (expand-file-name target) (efrit-sandbox-canonical target))))))

(defun efrit-sandbox--write-denied-name-p (cap target)
  "Non-nil when CAP is `write' and TARGET can never be written.
TARGET matches `efrit-sandbox-always-deny-write', or it is efrit's own
trust store (`efrit-sandbox--trust-store-p').  Both the name as given
and its truename are tested, as `efrit-sandbox--always-denied-name-p'
does."
  (and (eq cap 'write) (stringp target)
       (or (efrit-sandbox--trust-store-p target)
           (let ((case-fold-search t))
             (cl-some (lambda (re)
                        (or (string-match-p re (expand-file-name target))
                            (string-match-p re (efrit-sandbox-canonical target))))
                      efrit-sandbox-always-deny-write)))))

(defun efrit-sandbox--denied-name-p (cap target)
  "Non-nil when CAP on TARGET can never be granted, whatever the grants say."
  (and (not (eq cap 'shell))
       (or (efrit-sandbox--always-denied-name-p target)
           (efrit-sandbox--write-denied-name-p cap target))))

(defun efrit-sandbox--canonical-target (cap target)
  "TARGET in the form grants are matched against: paths canonical, shell lines trimmed."
  (cond
   ((eq cap 'shell) (if (stringp target) (string-trim target) target))
   ((stringp target) (efrit-sandbox-canonical target))
   (t target)))

(defun efrit-sandbox-allowed-p (cap &optional target root)
  "Non-nil if CAP on TARGET is covered by the scope for ROOT, without asking.
For `shell', TARGET is the command line (or t for \"any command\")."
  (let* ((root (or root (efrit-sandbox-project-root)))
         (denied (efrit-sandbox--denied-name-p cap target))
         (target (efrit-sandbox--canonical-target cap target)))
    (cond
     (denied nil)
     ;; a remote file: the host policy first.  `allow' needs no grant,
     ;; `deny' accepts none; `ask' and `once' fall through to the
     ;; explicit grants below (never to the project defaults)
     ((and (memq cap '(read write)) (efrit-sandbox-remote-p target)
           (memq (efrit-sandbox-remote-policy target cap) '(allow deny)))
      (eq (efrit-sandbox-remote-policy target cap) 'allow))
     ;; an always-ask shell line: only its own once-grant applies
     ((and (eq cap 'shell) (stringp target) (efrit-sandbox-shell-always-ask-match target))
      (let ((once (efrit-sandbox--turn-get :once)))
        (when (and once (efrit-sandbox--grant-covers-p once cap target))
          (efrit-sandbox--turn-set :once nil)
          t)))
     ;; default project grants (never for a remote file, see above;
     ;; tested first so a remote target does not read the project's
     ;; settings on the host just to be told no)
     ((and (or (memq cap '(elisp shell net))
               (and (stringp target)
                    (not (efrit-sandbox-remote-p target))
                    (efrit-sandbox--under-p target root)))
           (memq cap (efrit-sandbox-effective-default-grants root)))
      t)
     ;; explicit grants: the root's and, for a file, its repository's
     ((cl-some (lambda (g) (efrit-sandbox--grant-covers-p g cap target))
               (efrit-sandbox-grants-for cap target root))
      t)
     ;; the one-shot grant.  For a host or a read it holds for the rest
     ;; of the turn: fetching an article means the page and then its
     ;; API, and reading a file means reading it again after an edit;
     ;; asking for each was noise (tzz, 2026-10-01).  A write, a shell
     ;; line or an eval stays one operation.
     ((let ((once (efrit-sandbox--turn-get :once)))
        (and once (efrit-sandbox--grant-covers-p once cap target)))
      (unless (memq cap '(net read buffer))
        (efrit-sandbox--turn-set :once nil))
      t)
     (t nil))))

(defun efrit-sandbox-buffer-allowed-p (buffer &optional root)
  "Non-nil if efrit may touch BUFFER without a `buffer' grant.
Allowed without asking: efrit's own and hidden buffers, the user's
target buffer, and buffers visiting a file inside ROOT.  A buffer
visiting a file outside ROOT, or a fileless non-target buffer, needs
an explicit grant (checked by `efrit-sandbox-check-buffer')."
  (let ((root (or root (efrit-sandbox-project-root))))
    (or
     (efrit-sandbox--own-buffer-p buffer)
     ;; the buffer the user is working in
     (and efrit-sandbox-target-buffer-function
          (eq buffer (condition-case nil
                         (funcall efrit-sandbox-target-buffer-function)
                       (error nil))))
     ;; a local buffer with no file: *scratch*, a temp buffer, a help
     ;; or compilation buffer.  Nothing the file sandbox protects is
     ;; behind it, so it is free, except the named kinds that show the
     ;; user's mail, shells or logins (`efrit-sandbox-guarded-buffer-regexps').
     ;; A buffer that visits a file is judged by that file, below.
     (and (efrit-sandbox--fileless-local-buffer-p buffer)
          (not (efrit-sandbox-guarded-buffer-p buffer)))
     ;; a buffer visiting a file inside the project root.  A remote
     ;; file is not "inside" for this purpose: its host policy decides
     ;; (allow = free, anything else = a buffer grant is asked for)
     (let ((target (efrit-sandbox-buffer-target buffer)))
       (and (stringp target)
            (not (efrit-sandbox--always-denied-name-p target))
            (if (efrit-sandbox-remote-p target)
                (eq (efrit-sandbox-remote-policy target 'read) 'allow)
              (efrit-sandbox--under-p target root))))
     ;; an explicit buffer grant covering it
     (efrit-sandbox-allowed-p 'buffer (efrit-sandbox-buffer-target buffer) root)
     ;; a file the model may already read or write: switching to its
     ;; buffer grants nothing more.  2026-10-20: read+write grants for
     ;; autodist/ stood, and a `with-current-buffer' on a file under it
     ;; still asked, then saved a redundant per-file buffer grant.
     (let ((target (efrit-sandbox-buffer-target buffer)))
       (and (stringp target)
            (or (efrit-sandbox-allowed-p 'write target root)
                (efrit-sandbox-allowed-p 'read target root)))))))

;;; Granting

(defcustom efrit-sandbox-dated-directory-regexps
  '("\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'"     ; 2026-10-16
    "\\`[0-9]\\{4\\}-[0-9]\\{2\\}\\'"                 ; 2026-10
    "\\`[0-9]\\{4\\}-W[0-9]\\{2\\}\\'"                ; 2026-W42
    "\\`[0-9]\\{4\\}\\'"                              ; 2026
    "\\`[0-9]\\{2\\}\\'"                              ; 10 (a month or day under a year)
    "\\`[0-9]\\{8\\}\\'")                             ; 20261016
  "Directory names that are dates: a slot, not a place.
A grant suggested for a file under one covers the parent instead, so
`~/work/2026-10-16/claude.org' asks once for `~/work/' and tomorrow's
folder is covered (tzz, 2026-10-16: \"the permission I have to grant
changes every day\").  Grant history is keyed the same way."
  :type '(repeat regexp)
  :group 'efrit-sandbox)

(defun efrit-sandbox-dated-parent (directory)
  "DIRECTORY with trailing date components removed, or DIRECTORY itself.
`~/work/2026/10/16/' becomes `~/work/'.  Never above the home directory
or the root; a dated name at the top of a path stays."
  (let ((dir (file-name-as-directory directory))
        (home (file-name-as-directory (expand-file-name "~"))))
    (while (let ((name (file-name-nondirectory (directory-file-name dir)))
                 (parent (file-name-directory (directory-file-name dir))))
             (and parent
                  (not (string= dir home)) (not (string= dir "/"))
                  (not (string= parent "/"))
                  (cl-some (lambda (re) (string-match-p re name)) efrit-sandbox-dated-directory-regexps)
                  (setq dir parent))))
    dir))

(defun efrit-sandbox--suggest-target (cap target root)
  "The target a grant should carry for CAP on TARGET: narrow, not wide.
For a path outside the root, suggest its directory (so the next file
alongside is covered) but never anything above the user's home for
write."
  (cond
   ((eq cap 'elisp) t)
   ;; net: the host asked for, so a grant covers that site and its
   ;; subdomains, not the whole internet; t stays t
   ((eq cap 'net) target)
   ;; shell: the commands on the line; an always-ask line is granted
   ;; exactly, once (see `efrit-sandbox-shell-always-ask')
   ((eq cap 'shell)
    (cond
     ((not (stringp target)) t)
     ((efrit-sandbox-shell-always-ask-match target) (cons 'command target))
     (t (let ((names (efrit-sandbox-shell-grant-names target)))
          (if names (cons 'shell names) (cons 'command target))))))
   ;; a fileless buffer: grant exactly that buffer, never wider
   ((and (eq cap 'buffer) (consp target)) target)
   ((not (stringp target)) t)
   ;; a buffer grant on a file names that file, not its directory: the
   ;; user allowed *this* out-of-project file, not everything beside it
   ((eq cap 'buffer) target)
   ;; a remote file: its directory, no wider.  The project root does
   ;; not stand in for it even when the root is on that host (the
   ;; host policy governs remote files), and no git probe over TRAMP.
   ((efrit-sandbox-remote-p target)
    (if (directory-name-p target) target (file-name-directory target)))
   ((efrit-sandbox--under-p target root) root)
   (t (let* ((dir (if (directory-name-p target) target (file-name-directory target)))
             (home (efrit-sandbox-canonical "~")))
        (cond
         ;; a lone file in $HOME or /: just that file
         ((and (eq cap 'write) (or (string= dir home) (string= dir "/"))) target)
         ;; inside a git work tree: the whole tree, for read and write
         ;; alike.  One directory of a checkout is never what the user
         ;; meant, and asking per subdirectory trained them to say yes
         ;; without looking.  Never above $HOME.
         ((efrit-sandbox-repo-of target))
         ;; a dated folder: its parent, so the grant outlives the day
         (t (efrit-sandbox-dated-parent dir)))))))

(declare-function efrit-review-confidence-take-grant "efrit-review-confidence")
(declare-function efrit-grant-history-record "efrit-grant-history")

(defun efrit-sandbox-grant (cap target scope &optional root)
  "Record a grant of CAP on TARGET at SCOPE for ROOT.
SCOPE is `once', `session' or `project'.  Project grants are also
persisted via `efrit-sandbox-store-save'."
  (let* ((root (or root (efrit-sandbox-project-root)))
         ;; a grant on a path inside some repository is that repo's,
         ;; whatever buffer asked (see `efrit-sandbox-grants-for');
         ;; and a saved shell/net/elisp grant made from a subdirectory
         ;; of a checkout belongs to the checkout, not the subdirectory
         ;; (2026-10-07: files/.efrit/sandbox.json next to .efrit/)
         (root (or (and (memq scope '(session project))
                        (memq cap '(read write buffer))
                        (efrit-sandbox-repo-of target))
                   (and (eq scope 'project)
                        (efrit-sandbox-repo-of (file-name-as-directory root)))
                   root))
         (grant (list :cap cap :target target :scope scope)))
    (when (eq scope 'project) (efrit-sandbox-store-ensure-loaded root))
    (pcase scope
      ('once (efrit-sandbox--turn-set :once grant))
      ('session (puthash root (efrit-sandbox--absorb grant (gethash root efrit-sandbox--session-grants))
                         efrit-sandbox--session-grants))
      ('project
       (puthash root (efrit-sandbox--absorb grant (gethash root efrit-sandbox--project-grants))
                efrit-sandbox--project-grants)
       (efrit-sandbox-store-save root))
      (_ (error "Unknown grant scope %S" scope)))
    (efrit-log 'info "sandbox: granted %s %s (%s) for %s" cap target scope root)
    (when (fboundp 'efrit-publish)
      (efrit-publish 'sandbox-grant `((:cap . ,cap) (:target . ,target)
                                      (:scope . ,scope) (:root . ,root))))
    grant))

(defun efrit-sandbox--absorb (grant grants)
  "GRANTS with GRANT added, minus the path grants GRANT now covers.
A read on the repository root makes the earlier read on lisp/ redundant;
keeping both only clutters the editor.  Only same-capability path
prefixes are absorbed; shell lists, buffers and t are left alone."
  (let ((cap (plist-get grant :cap)) (tg (plist-get grant :target)))
    (cons grant
          (cl-remove-if (lambda (g)
                          (and (eq (plist-get g :cap) cap)
                               (stringp tg) (stringp (plist-get g :target))
                               (efrit-sandbox--under-p (plist-get g :target) tg)))
                        grants))))

(defun efrit-sandbox-revoke (cap target &optional root)
  "Remove every session and project grant matching CAP and TARGET for ROOT."
  (let ((root (or root (efrit-sandbox-project-root))))
    (dolist (table (list efrit-sandbox--session-grants efrit-sandbox--project-grants))
      (puthash root
               (cl-remove-if (lambda (g) (and (eq (plist-get g :cap) cap)
                                              (equal (plist-get g :target) target)))
                             (gethash root table))
               table))
    (efrit-sandbox-store-save root)))

(defun efrit-sandbox-reset-session (&optional root)
  "Forget session grants for ROOT, or all projects when nil."
  (interactive)
  (if root
      (remhash root efrit-sandbox--session-grants)
    (clrhash efrit-sandbox--session-grants))
  (efrit-sandbox--turn-set :once nil))

;;; The check

(defun efrit-sandbox-turn-answer ()
  "The standing answer for the rest of this session's turn: `deny-all', `abort', or nil.
Set by the prompt's N (deny every further request this turn) and q
\(abort the turn); cleared by `efrit-sandbox-begin-turn'."
  (efrit-sandbox--turn-get :answer))

(defvar efrit-sandbox--question-turn)

(defun efrit-sandbox-begin-turn (&optional user-text)
  "Forget the previous turn's standing answer, once grant and edited input.
Loops call this per turn, as the session's code.  The question mark
\(`efrit-brief-question-turn') is armed by the send for the turn that
starts next; it moves into this session's turn state here, so another
session's turns neither see it nor clear it.

USER-TEXT is what the user sent (the API text, with any article or
snapshot efrit prepended): the hosts and local paths it names are the
work itself, and requests for them are expected this turn (tzz,
2026-10-01: an article's own URL should not need a grant)."
  (puthash (bound-and-true-p efrit-current-session-id) nil efrit-sandbox--turn-state)
  (when (bound-and-true-p efrit-sandbox--question-turn)
    (setq efrit-sandbox--question-turn nil)
    (efrit-sandbox--turn-set :question t))
  (when (stringp user-text)
    ;; what the user typed, without the editor-context snapshot the
    ;; REPL prepends: command names in the snapshot are not a request
    (efrit-sandbox--turn-set :user-text
                             (if (string-match "</editor-context>\n*" user-text)
                                 (substring user-text (match-end 0))
                               user-text))
    (efrit-sandbox--turn-set :mentioned (efrit-sandbox-mentions user-text))))

(defun efrit-sandbox-mentions (text)
  "The hosts and local paths TEXT names: (:hosts (H…) :paths (P…)).
URLs give their host; absolute, ~/ and ./ paths give the canonical
path.  Trailing punctuation is dropped."
  (let ((hosts nil) (paths nil) (start 0))
    (while (string-match "\\bhttps?://\\([^/[:space:]\"'<>()]+\\)" text start)
      (cl-pushnew (downcase (replace-regexp-in-string ":[0-9]+\\'" "" (match-string 1 text))) hosts :test #'equal)
      (setq start (match-end 0)))
    (setq start 0)
    (while (string-match "\\(?:^\\|[[:space:]\"'(=,]\\)\\(\\(?:~/\\|/\\|\\./\\)[^[:space:]\"'<>(),;]+\\)" text start)
      (let ((p (replace-regexp-in-string "[.:]+\\'" "" (match-string 1 text))))
        (unless (string-match-p "\\`/\\(?:ssh\\|rpc\\|scp\\|sudo\\|docker\\):" p)
          (cl-pushnew (efrit-sandbox-canonical (expand-file-name p)) paths :test #'equal)))
      (setq start (match-end 0)))
    (list :hosts (nreverse hosts) :paths (nreverse paths))))

(defun efrit-sandbox--mentioned-p (cap target)
  "Non-nil when TARGET of CAP was named in this turn's user text.
A path is named when the user wrote it or a directory above it; a
request for a directory *above* a mentioned file is not (naming
~/Downloads/report.pdf does not make ~/Downloads/ expected)."
  (let ((m (efrit-sandbox--turn-get :mentioned)))
    (and m
         (pcase cap
           ('net (and (efrit-sandbox-host-target-p target)
                      (cl-some (lambda (h) (efrit-sandbox-host-under-p (cdr target) h))
                               (plist-get m :hosts))))
           ((or 'read 'write 'buffer)
            (and (stringp target)
                 (cl-some (lambda (p) (or (string= target p) (efrit-sandbox--under-p target p)))
                          (plist-get m :paths))))
           (_ nil)))))

(defun efrit-sandbox-end-turn ()
  "Drop this session's question mark.  Loops call this when a turn ends, as the session's code."
  (efrit-sandbox--turn-set :question nil))

(defun efrit-sandbox-forget-session (session-id)
  "Drop SESSION-ID's turn state: the session is gone for good.
On `efrit-session-forget-functions'; the efrit-do loop calls it when
its one-turn session stops."
  (remhash session-id efrit-sandbox--turn-state))

(add-hook 'efrit-session-forget-functions #'efrit-sandbox-forget-session)

(defun efrit-sandbox-question-turn-p (cap)
  "Non-nil when CAP is refused because this session's running turn is a question.
The mark is per session (`efrit-sandbox-begin-turn' sets it from the
send's `efrit-brief-question-turn'); writes, shell and eval are the
capabilities a question turn refuses."
  (and (memq cap '(write shell elisp))
       (efrit-sandbox--turn-get :question)))

(defun efrit-sandbox-deny-rest-of-turn ()
  "Answer no to this request and to every further request this turn.
The model keeps running; each denied tool gets the usual result."
  (efrit-sandbox--turn-set :answer 'deny-all))

(defun efrit-sandbox-abort-turn ()
  "Answer no and stop the turn: the tool is interrupted as C-g would.
The loop records an interrupted tool result and ends the turn; the
conversation stays and the next input continues it."
  (efrit-sandbox--turn-set :answer 'abort))

(defun efrit-sandbox--ask-without-clock (req)
  "Call `efrit-sandbox-request-function' on REQ with efrit's clocks paused.
The check runs inside the tool's `with-timeout' and the turn's wall
clock; the time the user spends reading the prompt must not count
against either (`efrit-with-user-waiting').  Returns the chosen scope
or nil."
  ;; Tools run inside the API's process callback, where Emacs binds
  ;; `inhibit-quit' to t for every sentinel and filter.  A prompt
  ;; needs C-g as a way out, so quits are re-enabled here for its
  ;; duration; C-g then lands in the `quit' handler as a denial.
  ;; (From 2026-09-28 to 2026-09-30 this function refused to prompt
  ;; at all when quits were inhibited: every live sandbox request was
  ;; denied without a menu.  The prompt that wedged Emacs on
  ;; 2026-09-27 came from the eval handler owning `load', fixed at the
  ;; source in efrit-sandbox-eval, not from quits.)
  (let ((inhibit-quit nil))
    (efrit-with-user-waiting
      (condition-case err
          (funcall (efrit-sandbox--request-function) req)
        (quit nil)
        (error
         (efrit-log 'warn "sandbox request function: %s" (error-message-string err))
         nil)))))

(defun efrit-sandbox--request-function ()
  "The prompt to ask with: the variable, else the UI prompt when it is loaded.
The variable was found nil in a live Emacs on 2026-09-30 (every
request denied silently, the tour saw no menu); until the cause is
known, a loaded `efrit-sandbox-ui' is the answer.  Batch tests bind
the variable to nil to mean \"deny without asking\": no fallback there."
  (or efrit-sandbox-request-function
      (and (not noninteractive)
           (fboundp 'efrit-sandbox-ui-prompt)
           #'efrit-sandbox-ui-prompt)))

(declare-function efrit-sandbox-ui-prompt "efrit-sandbox-ui")
(declare-function efrit-sandbox-symbolic-instructed "efrit-sandbox-symbolic")

;;; Expected requests
;;
;; Most prompts are not decisions: a read under the Emacs installation,
;; a scratch write under `temporary-file-directory', a read-only shell
;; command, a path inside a repository the user already granted this
;; session.  Those are *expected*: granted for the session with a
;; transcript note, no menu.  Everything else is *unusual* and asks as
;; before, with the menu saying why.  Expected grants are per session,
;; never saved (tzz, 2026-10-01).

(defcustom efrit-sandbox-expected-read-roots
  (list (lambda () data-directory)
        (lambda () (file-name-directory (directory-file-name data-directory)))
        (lambda () (bound-and-true-p package-user-dir))
        (lambda () (and (boundp 'user-emacs-directory) (expand-file-name "elpa" user-emacs-directory)))
        (lambda () temporary-file-directory)
        ;; what the user pasted or dropped into the conversation
        (lambda () (bound-and-true-p efrit-agent-dropped-directory)))
  "Directories whose files the model may read without asking.
Each element is a directory, or a function of no arguments returning
one (or nil).  The Emacs installation, installed packages, the
temporary directory and the pasted-images directory by default."
  :type '(repeat (choice directory function))
  :group 'efrit-sandbox)

(defun efrit-sandbox--library-config-files ()
  "Files core libraries consult on their own, by name, as a list.
`mailcap-mime-info' parses the mailcap and mime.types lists the first
time it is called (RFC 1524 locations plus the MAILCAPS and MIMETYPES
environment paths); a stat of each goes through the sandbox.  On
2026-11-12 one `(mailcap-mime-info \"application/pdf\")' in an eval
asked the user four times for files the eval never named.  These are
expected reads: the user's answer to \"may Emacs look at ~/.mailcap\"
is yes."
  (append
   (if-let* ((env (getenv "MAILCAPS")))
       (split-string env path-separator t)
     '("~/.mailcap" "/etc/mailcap" "/usr/etc/mailcap" "/usr/local/etc/mailcap"))
   (if-let* ((env (getenv "MIMETYPES")))
       (split-string env path-separator t)
     '("~/.mime.types" "/etc/mime.types" "/usr/etc/mime.types" "/usr/local/etc/mime.types"
       "/usr/local/www/conf/mime.types" "~/mime.typ" "~/etc/mime.typ"))
   ;; what the other RFC 1524 readers look at
   '("~/.mailrc" "/etc/mail.rc" "~/.netrc.gpg")))

(declare-function efrit-emacs-index-entry "efrit-emacs-index" (library))
(declare-function efrit-emacs-index-entry-for-function "efrit-emacs-index" (symbol))
(declare-function efrit-emacs-index-expected-files "efrit-emacs-index" (entry))
(declare-function efrit-emacs-index-describe "efrit-emacs-index" (entry &optional short))
(declare-function efrit-emacs-index-available-p "efrit-emacs-index")

(defvar efrit-sandbox--asking-library nil
  "The library function behind the request being checked, set by the eval guard.
`efrit-sandbox-eval--handler' binds it to the first non-efrit,
non-primitive frame above the file access (mailcap-parse-mailcaps for
a stat of ~/.mailcap); the expected-request rules read it.")

(defcustom efrit-sandbox-expected-library-files t
  "Non-nil treats a file a library names in its own options as expected
when that library is the one asking (the Emacs library index,
efrit-emacs-index): savehist's history file, recentf's list,
transient's history, the mailcap files, and so on, each for the code
that owns it.  The home directory and `.efrit/' are never expected
this way."
  :type 'boolean
  :group 'efrit-sandbox)

(defun efrit-sandbox--library-expected-p (target)
  "Why TARGET is an expected request of the asking library, or nil.
The library behind the request (`efrit-sandbox--asking-library') must
own TARGET through one of its file options or literal paths in the
index; a file some other library owns is not covered."
  (when (and efrit-sandbox-expected-library-files
             efrit-sandbox--asking-library (stringp target)
             (require 'efrit-emacs-index nil t)
             (efrit-emacs-index-available-p))
    (when-let* ((entry (or (efrit-emacs-index-entry-for-function efrit-sandbox--asking-library)
                           (efrit-emacs-index-entry
                            (car (split-string (symbol-name efrit-sandbox--asking-library) "-")))))
                (files (mapcar #'efrit-sandbox-canonical (efrit-emacs-index-expected-files entry)))
                (home (file-name-as-directory (efrit-sandbox-canonical "~/"))))
      (when (cl-some (lambda (f)
                       (and (not (equal (file-name-as-directory f) home))
                            (not (efrit-sandbox--always-denied-p f))
                            (or (equal f target)
                                (and (file-directory-p f)
                                     (efrit-sandbox--under-p target (file-name-as-directory f))))))
                     files)
        (format "%s's own file (%s)" (plist-get entry :name) (efrit-sandbox-abbreviate target))))))

(defcustom efrit-sandbox-expected-read-files
  (list #'efrit-sandbox--library-config-files)
  "Files the model may read without asking, by exact name.
Each element is a file name or a function of no arguments returning
one or a list.  For the configuration files core libraries consult on
their own (mailcap, mime.types); the directories those live in
\(`~', `/etc') are never expected as a whole.  A file named here that
`efrit-sandbox-always-deny' matches stays denied."
  :type '(repeat (choice file function))
  :group 'efrit-sandbox)

(defun efrit-sandbox--expected-files (option)
  "The files OPTION (names or thunks) names, canonical, minus the always-denied.
A name is denied by what it says (~/.ssh/config) as well as by what it
resolves to, see `efrit-sandbox--always-denied-name-p'."
  (delq nil
        (mapcar (lambda (f) (and (stringp f)
                                 (not (efrit-sandbox--always-denied-name-p f))
                                 (efrit-sandbox-canonical f)))
                (cl-loop for x in option
                         for v = (if (functionp x) (ignore-errors (funcall x)) x)
                         if (listp v) append v else collect v))))

(defun efrit-sandbox--housekeeping-directories ()
  "Where Emacs and its packages keep their own state, as a list of directories.
The places a `save-buffer', a `package-refresh-contents' or an idle
timer writes to on the user's behalf: backups, auto-saves, the
package archives and installs, undo history, recentf and savehist,
efrit's own data directory.  Each is read from the option that
names it, at call time, so the user's settings are followed.  On
2026-11-11 one `tzz-reload' from an eval asked seven times, once per
such directory (`~/.emacs.d/elpa/archives/gnu/', `~/backups/',
`~/.emacs.d/undo-fu-session/', ...), each a grant the user had no
reason to refuse."
  (delq nil
        (append
         (mapcar #'cdr (bound-and-true-p backup-directory-alist))
         (list (and (boundp 'auto-save-list-file-prefix) auto-save-list-file-prefix
                    (file-name-directory auto-save-list-file-prefix))
               (bound-and-true-p package-user-dir)
               (and (boundp 'package-gnupghome-dir) package-gnupghome-dir)
               (bound-and-true-p efrit-data-directory)
               (bound-and-true-p undo-fu-session-directory)
               (and (boundp 'recentf-save-file) recentf-save-file
                    (file-name-directory recentf-save-file))
               (and (boundp 'savehist-file) savehist-file
                    (file-name-directory savehist-file))
               (and (boundp 'save-place-file) save-place-file
                    (file-name-directory save-place-file))
               (and (boundp 'bookmark-default-file) bookmark-default-file
                    (file-name-directory bookmark-default-file))
               (and (boundp 'tramp-persistency-file-name) tramp-persistency-file-name
                    (file-name-directory tramp-persistency-file-name))
               (and (boundp 'url-configuration-directory) url-configuration-directory)
               (and (boundp 'transient-history-file) transient-history-file
                    (file-name-directory transient-history-file))
               (and (boundp 'native-comp-eln-load-path) (car native-comp-eln-load-path)))
         ;; (REGEXP REPLACEMENT [UNIQUIFY]): the replacement is the directory
         (mapcar #'cadr (bound-and-true-p auto-save-file-name-transforms)))))

(defcustom efrit-sandbox-expected-write-roots
  (list (lambda () temporary-file-directory)
        #'efrit-sandbox--housekeeping-directories)
  "Directories the model may write under without asking.
Same shape as `efrit-sandbox-expected-read-roots'; a function may
also return a list of directories.  Scratch files under
`temporary-file-directory', and Emacs's own housekeeping places
\(`efrit-sandbox--housekeeping-directories'), by default: a
`write-region' to /tmp inside an eval is transport, not intent, and a
backup or an archive refresh is Emacs doing its job.  The user's home
itself is never one of these: a `backup-directory-alist' entry of
\"~/\" would make every file a backup target, so an entry that is the
home directory or above is ignored."
  :type '(repeat (choice directory function))
  :group 'efrit-sandbox)

(defcustom efrit-sandbox-expected-shell-commands
  '("ls" "cat" "head" "tail" "wc" "grep" "rg" "find" "fd" "diff" "sort" "uniq" "cut" "tr"
    "awk" "column" "nl" "tac" "rev" "basename" "dirname" "realpath" "readlink" "env" "printf"
    "echo" "date" "pwd" "which" "file" "stat" "du" "df" "cd" "true" "false" "test"
    "git status" "git diff" "git log" "git show" "git branch" "git rev-parse" "git blame"
    "git ls-files" "git remote" "git stash list")
  "Shell commands (or command + first word) that run without asking.
A line is expected when every command on it is listed, no redirection
or substitution appears, and no `efrit-sandbox-shell-always-ask' rule
matches.  Read-only tools by default."
  :type '(repeat string)
  :group 'efrit-sandbox)

(defcustom efrit-sandbox-expected-hosts nil
  "Hosts the model may reach without asking, besides efrit's own endpoints.
Each element is a host name (its subdomains count) or a function of no
arguments returning one.  efrit's API host (`efrit-api-base-url') and
the hosts of the configured `efrit-media-backends' are expected
without being listed: a request to the gateway efrit already talks to
on every turn is transport, not the model reaching somewhere new
(2026-11-10: generate_image asked for the proxy it was configured on)."
  :type '(repeat (choice string function))
  :group 'efrit-sandbox)

(declare-function efrit-common-get-base-url "efrit-common")
(declare-function efrit-media-backend-url "efrit-media")
(defvar efrit-media-backends)

(defun efrit-sandbox--url-host (url)
  "The host of URL, or nil."
  (and (stringp url)
       (ignore-errors (url-host (url-generic-parse-url url)))))

(defun efrit-sandbox--configured-hosts ()
  "The hosts efrit is configured to talk to: its API, the search engine, the media backends, the option."
  (delq nil
        (append
         (list (and (fboundp 'efrit-common-get-base-url)
                    (efrit-sandbox--url-host (ignore-errors (efrit-common-get-base-url))))
               (and (fboundp 'efrit-web-search-host)
                    (ignore-errors (efrit-web-search-host))))
         (and (boundp 'efrit-media-backends) (fboundp 'efrit-media-backend-url)
              (mapcar (lambda (b) (efrit-sandbox--url-host (efrit-media-backend-url b)))
                      efrit-media-backends))
         (mapcar (lambda (x) (let ((h (if (functionp x) (ignore-errors (funcall x)) x)))
                               (and (stringp h) (not (string-empty-p h)) h)))
                 efrit-sandbox-expected-hosts))))

(defun efrit-sandbox--expected-host-p (target)
  "Non-nil when TARGET, a (host . NAME) net target, is a configured host or under one."
  (and (efrit-sandbox-host-target-p target)
       (cl-some (lambda (h) (efrit-sandbox-host-under-p (cdr target) h))
                (efrit-sandbox--configured-hosts))))

(defun efrit-sandbox--expected-roots (option)
  "The directories OPTION (a list of dirs or thunks) names, canonical.
A thunk may return one directory or a list of them.  The home
directory and anything above it are dropped: a root that wide would
make the whole option meaningless."
  (let ((home (file-name-as-directory (efrit-sandbox-canonical "~/"))))
    (delq nil
          (mapcar (lambda (d)
                    (and (stringp d)
                         (let ((dir (file-name-as-directory (efrit-sandbox-canonical d))))
                           (and (not (string-prefix-p dir home)) dir))))
                  (cl-loop for x in option
                           for v = (if (functionp x) (ignore-errors (funcall x)) x)
                           if (listp v) append v else collect v)))))

(defun efrit-sandbox--shell-line-plain-p (line)
  "Non-nil when shell LINE has no redirection, substitution or background job.
Those change what a read-only command can do; `&&' and `||' only
sequence.  Routing stderr (`2>/dev/null', `2>&1') changes nothing
\(2026-10-03: `ls ... 2>/dev/null' asked for a grant over seven
read-only commands).  Inside single quotes nothing expands: an awk
program's `$3' is text, not a substitution."
  (and (stringp line)
       (let ((s (replace-regexp-in-string "'[^']*'" "" line t t)))
         (setq s (replace-regexp-in-string "2>&1\\|2>/dev/null" "" s t t))
         (and (not (string-match-p "[<>`$]" s))
              (not (string-match-p "\\(?:^\\|[^&]\\)&\\(?:[^&]\\|$\\)" s))))))

(defun efrit-sandbox--expected-command-p (name line)
  "Non-nil when command NAME, as used on LINE, is in `efrit-sandbox-expected-shell-commands'."
  (or (member name efrit-sandbox-expected-shell-commands)
      ;; "git status" style entries: command + its first word
      (and (string-match (concat "\\(?:^\\|[;|&]\\s-*\\)" (regexp-quote name) "\\s-+\\([a-z-]+\\)") line)
           (member (concat name " " (match-string 1 line))
                   efrit-sandbox-expected-shell-commands))))

(defun efrit-sandbox-shell-unusual-commands (line)
  "The command names on shell LINE outside `efrit-sandbox-expected-shell-commands'."
  (cl-remove-if (lambda (name) (efrit-sandbox--expected-command-p name line))
                (efrit-sandbox-shell-commands line)))

(defun efrit-sandbox-shell-grant-names (line)
  "The command names on shell LINE that a grant must cover.
On a plain line (see `efrit-sandbox--shell-line-plain-p') that is
not always-ask, the read-only commands are free: a grant on tmux
covers `tmux ls | grep x', and the grant asked for names tmux alone
\(2026-10-16: a line granted for cd, tmux, head, echo asked again
because grep was added).  On any other line every command counts."
  (let ((names (efrit-sandbox-shell-commands line)))
    (if (and (efrit-sandbox--shell-line-plain-p line)
             (not (efrit-sandbox-shell-always-ask-match line)))
        (or (efrit-sandbox-shell-unusual-commands line) names)
      names)))

(defun efrit-sandbox--expected-shell-line-p (line)
  "Non-nil when every command on shell LINE is in `efrit-sandbox-expected-shell-commands'."
  (and (stringp line)
       (not (efrit-sandbox-shell-always-ask-match line))
       (efrit-sandbox--shell-line-plain-p line)
       (and (efrit-sandbox-shell-commands line)
            (null (efrit-sandbox-shell-unusual-commands line)))))

(defun efrit-sandbox-shell-named-commands (line)
  "The grant-needing commands on LINE that this turn's user text names as words.
The user who asked about tmux expects tmux to run; the reviewer
weighs this (`efrit-review-confidence'), the sandbox itself does not."
  (let ((text (efrit-sandbox--turn-get :user-text))
        (case-fold-search t))
    (and (stringp text)
         (cl-remove-if-not (lambda (name)
                             (string-match-p (concat "\\b" (regexp-quote name) "\\b") text))
                           (efrit-sandbox-shell-grant-names line)))))

(defun efrit-sandbox--mentioned-shell-p (line)
  "Non-nil when this turn's user text asked for shell LINE itself.
Either the line appears verbatim, or every command on it is a word
of the text (\"run date and ls for me\"): the user chose the shell,
and the Emacs-does-it refusal does not apply."
  (let ((text (efrit-sandbox--turn-get :user-text))
        (case-fold-search t))
    (and (stringp text)
         (or (string-search (string-trim line) text)
             (let ((names (efrit-sandbox-shell-commands line)))
               (and names
                    (cl-every (lambda (name)
                                (string-match-p (concat "\\b" (regexp-quote name) "\\b") text))
                              names)))))))

(defun efrit-sandbox-shell-granted-commands (line root)
  "The grant-needing commands on LINE that a standing shell grant for ROOT covers."
  (let ((granted nil) (any nil))
    (dolist (g (efrit-sandbox-grants-for 'shell line root))
      (when (eq (plist-get g :cap) 'shell)
        (let ((gt (plist-get g :target)))
          (cond ((eq gt t) (setq any t))
                ((efrit-sandbox-shell-target-p gt) (setq granted (append (cdr gt) granted)))))))
    (if any
        (efrit-sandbox-shell-grant-names line)
      (cl-remove-if-not (lambda (name) (member name granted))
                        (efrit-sandbox-shell-grant-names line)))))

(defun efrit-sandbox-expected-p (cap target root)
  "Why CAP on TARGET is an expected request for ROOT, or nil when it is unusual.
The reason is a short string for the transcript note."
  (let ((denied (efrit-sandbox--denied-name-p cap target))
        (target (efrit-sandbox--canonical-target cap target)))
    (cond
     (denied nil)
     ((and (stringp target) (efrit-sandbox-remote-p target)) nil)
     ;; the user named it in this turn's input: it is the work
     ((efrit-sandbox--mentioned-p cap target) "named in your request")
     ;; the user's instruction files name it as a template
     ;; (~/work/YYYY-MM-DD/claude.org): asked for in writing, before
     ;; the session began (efrit-sandbox-symbolic, 2026-10-16)
     ((when-let* ((hit (and (memq cap '(read write buffer)) (stringp target)
                            (not (efrit-sandbox--always-denied-p target))
                            (require 'efrit-sandbox-symbolic nil t)
                            (efrit-sandbox-symbolic-instructed target root))))
        (format "%s in your instructions (%s)" (car hit) (abbreviate-file-name (cdr hit)))))
     ;; the project's own files are the project's business, never scratch
     ((and (memq cap '(read write)) (stringp target) (efrit-sandbox--under-p target root)) nil)
     ((and (eq cap 'read) (stringp target)
           (cl-some (lambda (d) (efrit-sandbox--under-p target d))
                    (efrit-sandbox--expected-roots efrit-sandbox-expected-read-roots)))
      "a read under the Emacs installation or the temporary directory")
     ;; a configuration file a core library consults by name
     ((and (eq cap 'read) (stringp target)
           (member target (efrit-sandbox--expected-files efrit-sandbox-expected-read-files)))
      (format "%s is a file Emacs libraries consult on their own" (efrit-sandbox-abbreviate target)))
     ;; the library on the stack owns the file (the Emacs library index)
     ((and (memq cap '(read write)) (stringp target)
           (not (efrit-sandbox-repo-of target))
           (efrit-sandbox--library-expected-p target)))
     ;; a scratch or housekeeping write: under the temporary directory
     ;; or one of Emacs's own state directories, but not inside a
     ;; repository that happens to live there (a checkout under /tmp is
     ;; still a project)
     ((and (eq cap 'write) (stringp target)
           (not (efrit-sandbox-repo-of target)))
      (when-let* ((root (cl-find-if (lambda (d) (efrit-sandbox--under-p target d))
                                    (efrit-sandbox--expected-roots efrit-sandbox-expected-write-roots))))
        (if (efrit-sandbox--under-p root (efrit-sandbox-canonical temporary-file-directory))
            "a scratch write under the temporary directory"
          (format "Emacs housekeeping under %s" (efrit-sandbox-abbreviate root)))))
     ;; a file in a repository the user already granted this session
     ;; (any capability on it): the repo is in play
     ((and (memq cap '(read write buffer)) (stringp target))
      (when-let* ((repo (efrit-sandbox-repo-of target)))
        (and (cl-some (lambda (g) (and (stringp (plist-get g :target))
                                       (equal (plist-get g :target) repo)))
                      (append (gethash repo efrit-sandbox--session-grants)
                              (gethash root efrit-sandbox--session-grants)))
             (format "inside %s, granted earlier this session" (efrit-sandbox-abbreviate repo)))))
     ((and (eq cap 'shell) (efrit-sandbox--expected-shell-line-p target))
      "read-only shell commands")
     ((and (eq cap 'net) (efrit-sandbox--expected-host-p target))
      "a gateway efrit is configured to use")
     (t nil))))

(defun efrit-sandbox--grant-expected (cap target root reason tool)
  "Grant CAP on TARGET for the session as an expected request; say so.
A scratch write is granted on the file alone: a grant on the whole
temporary directory would also cover any checkout living under it."
  (let ((grant-target (if (and (memq cap '(read write)) (stringp target)
                               (or (and (eq cap 'write)
                                        (cl-some (lambda (d) (efrit-sandbox--under-p target d))
                                                 (efrit-sandbox--expected-roots efrit-sandbox-expected-write-roots)))
                                   ;; a library's config file: that file, never ~/ or /etc
                                   (and (eq cap 'read)
                                        (member target (efrit-sandbox--expected-files efrit-sandbox-expected-read-files)))
                                   ;; the asking library's own file: that file
                                   (efrit-sandbox--library-expected-p target)))
                          target
                        (efrit-sandbox--suggest-target cap target root))))
    (efrit-sandbox-grant cap grant-target 'session root)
    (efrit-log 'info "sandbox: %s %s expected (%s); granted for the session (%s)"
               cap (if (stringp target) (efrit-sandbox-abbreviate target) target) reason tool)
    (when (fboundp 'efrit-publish)
      (efrit-publish 'note `((:text . ,(format "⛨ %s: %s, allowed without asking (%s)"
                                                (or tool "a tool")
                                                (efrit-sandbox-describe-request
                                                 (efrit-sandbox-request-create :cap cap :target grant-target))
                                                reason))
                             (:face . shadow) (:kind . sandbox))))
    t))

;;; Shell lines Emacs does natively
;;
;; tzz, 2026-10-16, after eight prompts in one tmux.conf review: "If
;; Emacs can do a task, efrit should use Emacs for the task.  Shelling
;; out is an anti-pattern."  Said many times before, in the system
;; prompt and the tool descriptions, and the model kept running `cp',
;; `date', `grep -c', `sleep'.  Words did not work; the sandbox now
;; refuses such lines outright, before any prompt, and the denial
;; names the primitive to use.  A line keeps the shell only when some
;; command on it has no Emacs equivalent (tmux, make, python3): that
;; program is the reason for the shell, and the user is asked about it
;; as before.

(defcustom efrit-sandbox-shell-emacs-equivalents
  '(("cp" . "copy-file") ("mv" . "rename-file") ("rm" . "delete-file / delete-directory")
    ("mkdir" . "make-directory") ("rmdir" . "delete-directory") ("ln" . "make-symbolic-link")
    ("touch" . "set-file-times, or write-region with an empty string")
    ("chmod" . "set-file-modes") ("date" . "format-time-string") ("sleep" . "sleep-for, or a timer")
    ("echo" . "a string") ("printf" . "format") ("cat" . "read_file / insert-file-contents")
    ("head" . "read_file, or seq-take on lines") ("tail" . "read_file, or last on lines")
    ("wc" . "count-lines / length") ("grep" . "search_content, or string-match-p over lines")
    ("rg" . "search_content") ("egrep" . "search_content") ("fgrep" . "search_content")
    ("sed" . "edit_file, or replace-regexp-in-string") ("awk" . "split-string and a loop")
    ("cut" . "split-string") ("tr" . "replace-regexp-in-string") ("sort" . "sort")
    ("uniq" . "delete-dups / seq-uniq") ("diff" . "vcs_diff, or diff-no-select")
    ("tee" . "write-region") ("basename" . "file-name-nondirectory") ("dirname" . "file-name-directory")
    ("realpath" . "file-truename") ("readlink" . "file-symlink-p / file-truename")
    ("pwd" . "default-directory") ("which" . "executable-find") ("env" . "getenv / process-environment")
    ("test" . "file-exists-p, file-directory-p, file-readable-p") ("true" . "t") ("false" . "nil")
    ("ls" . "project_files / file_info / directory-files") ("find" . "project_files / directory-files-recursively")
    ("fd" . "project_files") ("stat" . "file-attributes") ("du" . "file-attributes over a tree")
    ("df" . "file-system-info") ("cd" . "default-directory") ("seq" . "number-sequence")
    ("xargs" . "mapc") ("yes" . "a loop") ("column" . "format with widths") ("nl" . "line numbers in a loop")
    ("rev" . "reverse") ("tac" . "reverse on lines") ("expr" . "arithmetic") ("bc" . "arithmetic / calc")
    ("hostname" . "system-name") ("whoami" . "user-login-name") ("uname" . "system-type / system-configuration")
    ("open" . "browse-url / find-file") ("xdg-open" . "browse-url / find-file") ("pbcopy" . "kill-new")
    ("pbpaste" . "current-kill") ("xclip" . "kill-new / current-kill") ("curl" . "fetch_url / url-retrieve")
    ("wget" . "fetch_url / url-retrieve"))
  "Shell commands and the Emacs facility that replaces each.
A shell line made only of these is refused without a prompt: the
model is told the facilities to use instead.  A line that also runs
a program absent from this list is a real shell job and is asked
about as usual.  Remove an entry to let that command through to the
prompt again; add entries for tools you never want run from efrit."
  :type '(alist :key-type string :value-type string)
  :group 'efrit-sandbox)

(defcustom efrit-sandbox-shell-refuse-emacs-equivalents t
  "When non-nil, a shell line Emacs does natively is refused, not asked about.
Nil keeps the old behaviour: such a line is asked about like any
other, and the reviewer only sees the equivalents as a FLAG."
  :type 'boolean
  :group 'efrit-sandbox)

(defun efrit-sandbox-shell-emacs-equivalents (line)
  "The (COMMAND . FACILITY) pairs for the commands on shell LINE that Emacs does."
  (delq nil (mapcar (lambda (n) (assoc n efrit-sandbox-shell-emacs-equivalents))
                    (efrit-sandbox-shell-commands line))))

(defun efrit-sandbox-shell-emacs-does-it-p (line)
  "Non-nil when every command on shell LINE has an Emacs equivalent.
Such a line has no reason to leave Emacs.  Nil for an empty line."
  (and (stringp line)
       (let ((names (efrit-sandbox-shell-commands line)))
         (and names
              (cl-every (lambda (n) (assoc n efrit-sandbox-shell-emacs-equivalents)) names)))))

(defun efrit-sandbox-shell-emacs-refusal (line)
  "The denial text for shell LINE that Emacs does natively."
  (format "the shell is not needed for this: %s. Shelling out for what Emacs does is refused in this Emacs; do it with the tools or in eval_sexp, under the grants you already have."
          (mapconcat (lambda (p) (format "%s -> %s" (car p) (cdr p)))
                     (efrit-sandbox-shell-emacs-equivalents line) "; ")))

(defun efrit-sandbox-shell-starts-emacs-p (line)
  "Non-nil when shell LINE runs an emacs binary (not emacsclient).
A second Emacs is sometimes the right tool (a clean-Emacs test, a
byte-compile of a tree) and often the wrong one (testing code that
could run here, with the user's libraries stubbed).  The sandbox
does not decide; the reviewer sees the line flagged and the agent's
reason for it (tzz, 2026-10-01: \"not an absolute rule, a strong
recommendation, and the model should have to justify it\")."
  (and (stringp line)
       (cl-some (lambda (name) (string-match-p "\\`\\(?:.*/\\)?emacs\\(?:-[0-9.]+\\)?\\'" name))
                (efrit-sandbox-shell-commands line))))

(defun efrit-sandbox--defer (cap ctarget root tool detail why &optional input)
  "Keep TOOL's request for CAP on CTARGET (DETAIL) for the user; signal the deferred denial.
WHY is `away' or `prompt-busy' (`efrit-deferred-note').  The request
carries the target a prompt would have offered for ROOT, so the
one-time grant on the user's allow covers what they are shown, and
INPUT, the whole input DETAIL was cut from, when there is one.  The
call fails now with a result that says it waits; the loop pauses the
turn on it and runs the batch again when the user answers
\(efrit-deferred)."
  (let ((req (efrit-sandbox-request-create
              :cap cap :target (efrit-sandbox--suggest-target cap ctarget root)
              :tool tool :detail detail :deferred why :input input)))
    (efrit-log 'info "sandbox: %s %s not covered and %s; deferred (%s)" cap
               (if (stringp ctarget) (efrit-sandbox-abbreviate ctarget) ctarget)
               (if (eq why 'prompt-busy) "another session's prompt is open" "nobody is here")
               tool)
    (efrit-deferred-note (bound-and-true-p efrit-current-session-id)
                         cap (efrit-sandbox-request-target req) tool detail why)
    (when (fboundp 'efrit-publish)
      (efrit-publish 'sandbox-deferred `((:cap . ,cap) (:target . ,ctarget) (:tool . ,tool) (:why . ,why))))
    (signal 'efrit-sandbox-denied (list req))))

;;; The rules of the check
;;
;; `efrit-sandbox-check' examines an access (`efrit-sandbox-access':
;; the capability, the target as the caller named it and in canonical
;; form, the project root, the tool and its detail) by walking
;; `efrit-sandbox-check-rules' in order.  Each rule is a function of
;; the access that returns an `efrit-sandbox-verdict' or nil.  nil
;; means the rule has nothing to say and the next one is consulted.
;; `efrit-sandbox--act-on-verdict' carries out the first verdict:
;;
;;   allow   the request passes, after the grant an expected request
;;           or a reviewer's vouch earns
;;   deny    `efrit-sandbox--deny' logs, publishes and signals
;;   defer   `efrit-sandbox--defer' keeps the question for the user
;;   ask     `efrit-sandbox--ask-user' opens the prompt
;;
;; The order of the list is the policy.  An earlier rule decides
;; before a later one can: a question turn refuses a write the grants
;; would allow; the always-deny list is read before the grants and is
;; skipped for `shell' (a command line is not a path); an expected
;; request is noted before the reviewer's vouch is consumed; the
;; vouch beats the user's no from earlier in the turn; that no beats
;; both deferrals; the prompt comes last.  The rules are pure apart
;; from two one-shot reads they share with the rest of the sandbox:
;; `efrit-sandbox-allowed-p' consumes a once grant it matches, and
;; `efrit-review-confidence-take-grant' consumes the vouch it
;; returns.  Every other side effect (a grant, a note, an event, the
;; signal, the prompt) is in a function the driver calls.
;; test-followup-A.el pins the order and the reach of each rule.

(cl-defstruct (efrit-sandbox-access (:constructor efrit-sandbox-access-create))
  "What `efrit-sandbox-check' was asked about, as every rule sees it."
  cap
  ;; the target as the caller named it.  The always-deny rule tests
  ;; this spelling too: a symlink out of a protected directory
  ;; resolves to a canonical path the regexps do not match
  target
  ;; the target grants are matched against (`efrit-sandbox--canonical-target')
  canonical-target
  root tool detail
  ;; the whole input DETAIL was cut from, for the prompt's edit and
  ;; details views; nil when DETAIL is the whole input
  input)

(cl-defstruct (efrit-sandbox-verdict (:constructor efrit-sandbox-verdict-create))
  "One rule's answer about an `efrit-sandbox-access'.
KIND is `allow', `deny', `defer' or `ask'.  REASON names the rule;
for `defer' it is why (`away' or `prompt-busy').  For a denial,
DETAIL is the request's detail, ASKED says the user's own no stands
behind it, NOTE is a note to publish first, EVENT nil withholds the
`sandbox-denied' event, and LOG-LEVEL with LOG-TEXT is the log line.
For an allow, DETAIL is the expected request's reason and VOUCH the
reviewer's vouch, whichever rule produced it."
  kind reason detail asked note (event t) log-level log-text vouch)

(defun efrit-sandbox--log-target (target)
  "TARGET for a log line: a path abbreviated, anything else as is."
  (if (stringp target) (efrit-sandbox-abbreviate target) target))

(defun efrit-sandbox--rule-question-turn (access)
  "Deny a write, shell or eval while this session's turn is a question.
The user asked, and is told so, without a prompt (efrit-brief)."
  (pcase-let (((cl-struct efrit-sandbox-access cap) access))
    (when (efrit-sandbox-question-turn-p cap)
      (efrit-sandbox-verdict-create
       :kind 'deny :reason 'question-turn
       :detail "the user asked a question this turn: answer it; do not change, run or evaluate anything"
       :log-level 'info
       :log-text (format "sandbox: %s refused, this turn is a question" cap)))))

(defun efrit-sandbox--rule-shell-emacs-does-it (access)
  "Deny a shell line Emacs does natively (cp, date, grep, sed…).
Refused before any grant or prompt: the denial names the facilities.
Only for shell_exec and run_program (a subprocess from eval_sexp is
already Lisp calling a program), and not for a line the user asked
for in this turn's text."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target tool) access))
    (when (and (eq cap 'shell) efrit-sandbox-shell-refuse-emacs-equivalents
               (member tool '("shell_exec" "run_program"))
               (stringp canonical-target)
               (not (efrit-sandbox--mentioned-shell-p canonical-target))
               (efrit-sandbox-shell-emacs-does-it-p canonical-target))
      (efrit-sandbox-verdict-create
       :kind 'deny :reason 'emacs-does-it
       :detail (efrit-sandbox-shell-emacs-refusal canonical-target)
       :note (format "⛨ %s: refused, Emacs does this (%s)" tool
                     (mapconcat #'car (efrit-sandbox-shell-emacs-equivalents canonical-target) ", "))
       :log-level 'info
       :log-text (format "sandbox: shell line refused, Emacs does it: %s" canonical-target)))))

(defun efrit-sandbox--rule-always-denied (access)
  "Deny a path on `efrit-sandbox-always-deny' or a name that can never be written.
Both the canonical path and the name as given are tested
\(`efrit-sandbox--denied-name-p').  Not for `shell': a command line is
not a path."
  (pcase-let (((cl-struct efrit-sandbox-access cap target canonical-target) access))
    (when (and (not (eq cap 'shell))
               (or (efrit-sandbox--always-denied-p canonical-target)
                   (efrit-sandbox--denied-name-p cap target)))
      (efrit-sandbox-verdict-create
       :kind 'deny :reason 'always-denied
       :detail (format "%s is protected and can never be granted" canonical-target)
       :log-level 'warn
       :log-text (format "sandbox: %s on %s is always denied" cap canonical-target)))))

(defun efrit-sandbox--rule-remote-shell-policy (access)
  "Deny a shell line in a remote root whose write policy is `deny'.
The command runs on that host and can touch anything there: the
host's write policy governs it."
  (pcase-let (((cl-struct efrit-sandbox-access cap root) access))
    (when (and (eq cap 'shell) (file-remote-p root)
               (eq (efrit-sandbox-remote-policy root 'write) 'deny))
      (let ((host (efrit-sandbox-remote-host root)))
        (efrit-sandbox-verdict-create
         :kind 'deny :reason 'remote-shell-policy
         :detail (format "shell commands on host %s are denied by efrit-sandbox-remote-hosts (write policy)" host)
         :log-level 'warn
         :log-text (format "sandbox: shell on host %s denied by policy" host))))))

(defun efrit-sandbox--rule-remote-host-policy (access)
  "Deny a read or write on a remote host whose policy for it is `deny'."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target) access))
    (when (and (memq cap '(read write)) (efrit-sandbox-remote-p canonical-target)
               (eq (efrit-sandbox-remote-policy canonical-target cap) 'deny))
      (let ((host (efrit-sandbox-remote-host canonical-target)))
        (efrit-sandbox-verdict-create
         :kind 'deny :reason 'remote-host-policy
         :detail (format "%s access to host %s is denied by efrit-sandbox-remote-hosts" cap host)
         :log-level 'warn
         :log-text (format "sandbox: %s on %s denied by the policy for host %s" cap canonical-target host))))))

(defun efrit-sandbox--rule-granted (access)
  "Allow a request the grants in force cover (`efrit-sandbox-allowed-p').
A once grant that covers a write, shell line or eval is consumed here."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target root) access))
    (when (efrit-sandbox-allowed-p cap canonical-target root)
      (efrit-sandbox-verdict-create :kind 'allow :reason 'granted))))

(defun efrit-sandbox--rule-expected (access)
  "Allow an expected request (`efrit-sandbox-expected-p'): a grant for the session and a note, no menu.
The verdict carries the reason; the driver makes the grant."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target root) access))
    (when-let* ((reason (efrit-sandbox-expected-p cap canonical-target root)))
      (efrit-sandbox-verdict-create :kind 'allow :reason 'expected :detail reason))))

(defun efrit-sandbox--rule-reviewer-vouch (access)
  "Allow a request the reviewer vouched for at or above the user's threshold.
Its word stands for the user's `s' or `o' (efrit-review-confidence).
`efrit-review-confidence-take-grant' consumes the vouch; the driver
makes the grant and re-checks."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target) access))
    (when-let* ((vouch (and (fboundp 'efrit-review-confidence-take-grant)
                            (efrit-review-confidence-take-grant cap canonical-target))))
      (efrit-sandbox-verdict-create :kind 'allow :reason 'reviewer-vouch :vouch vouch))))

(defun efrit-sandbox--rule-refused-this-turn (access)
  "Deny a request the user said no to earlier this turn, without a second prompt.
The answer stands as the user's own (three evals in one turn once
asked three times for the same remote buffer)."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target tool detail) access))
    (when (member (cons cap canonical-target) (efrit-sandbox--turn-get :refused))
      (efrit-sandbox-verdict-create
       :kind 'deny :reason 'refused-this-turn :asked t
       :detail (concat (or detail "")
                       (if detail "; " "")
                       "the user refused this earlier in this turn and was not asked again")
       :log-level 'info
       :log-text (format "sandbox: %s %s refused earlier this turn; not asking again (%s)" cap
                         (efrit-sandbox--log-target canonical-target) tool)))))

(defun efrit-sandbox--rule-nobody-here (_access)
  "Defer for `away' when prompts are answered by policy and the policy would say no.
The question is kept for the user instead: the call fails now with a
result that says it waits, the loop pauses the turn on it and runs
the batch again when the user answers (efrit-deferred).  Only under a
loop that can pause and with a prompt to ask; a standing N this turn
still denies, since the user already answered."
  (when (and (efrit-prompt-unattended-p)
             (efrit-deferred-wanted-p)
             (not (eq (efrit-sandbox-turn-answer) 'deny-all))
             (efrit-sandbox--request-function))
    (efrit-sandbox-verdict-create :kind 'defer :reason 'away)))

(defun efrit-sandbox--rule-prompt-busy (access)
  "Defer for `prompt-busy', or deny, while another session's modal prompt is open.
This request's prompt cannot open on top of it (one menu at a time),
and a wait for it would run on the first menu's command loop and
freeze it (the tool arrived through a timer inside that menu's
recursive edit).  Under a loop that can pause the request is kept for
the user as `efrit-sandbox--rule-nobody-here' keeps it; the question
menu opens when the other prompt closes.  A loop that cannot pause
\(efrit-do) is denied, and the result says why.  A standing N this
turn denies at the prompt, without opening it."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target tool detail) access))
    (when (and (efrit-prompt-held-by-other-p)
               (not (eq (efrit-sandbox-turn-answer) 'deny-all))
               (efrit-sandbox--request-function))
      (if (efrit-deferred-wanted-p)
          (efrit-sandbox-verdict-create :kind 'defer :reason 'prompt-busy)
        (efrit-sandbox-verdict-create
         :kind 'deny :reason 'prompt-busy
         :detail (concat (or detail "")
                         (if detail "; " "")
                         "another session's prompt is open and this turn cannot pause until it closes, so the user was not asked")
         :log-level 'info
         :log-text (format "sandbox: %s %s not covered and another session's prompt is open; this turn cannot pause: denied (%s)"
                           cap (efrit-sandbox--log-target canonical-target) tool))))))

(defun efrit-sandbox--rule-ask (_access)
  "Ask the user: the last rule, for a request none of the others decided."
  (efrit-sandbox-verdict-create :kind 'ask :reason 'ask))

(defconst efrit-sandbox-check-rules
  '(efrit-sandbox--rule-question-turn
    efrit-sandbox--rule-shell-emacs-does-it
    efrit-sandbox--rule-always-denied
    efrit-sandbox--rule-remote-shell-policy
    efrit-sandbox--rule-remote-host-policy
    efrit-sandbox--rule-granted
    efrit-sandbox--rule-expected
    efrit-sandbox--rule-reviewer-vouch
    efrit-sandbox--rule-refused-this-turn
    efrit-sandbox--rule-nobody-here
    efrit-sandbox--rule-prompt-busy
    efrit-sandbox--rule-ask)
  "The rules of `efrit-sandbox-check', in the order they decide.
Each is a function of an `efrit-sandbox-access' that returns an
`efrit-sandbox-verdict' or nil.  The order is the policy (see the
commentary above); test-followup-A.el asserts it.")

(defun efrit-sandbox--deny (access verdict)
  "Refuse ACCESS as the denial VERDICT says.  Does not return.
Logs the verdict's line, publishes its note and then the
`sandbox-denied' event (unless the verdict withholds it), and signals
`efrit-sandbox-denied' with a request carrying the verdict's detail
and asked flag."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target tool) access))
    (efrit-log (efrit-sandbox-verdict-log-level verdict) "%s" (efrit-sandbox-verdict-log-text verdict))
    (when (fboundp 'efrit-publish)
      (when-let* ((note (efrit-sandbox-verdict-note verdict)))
        (efrit-publish 'note `((:text . ,note) (:face . shadow) (:kind . sandbox))))
      (when (efrit-sandbox-verdict-event verdict)
        (efrit-publish 'sandbox-denied `((:cap . ,cap) (:target . ,canonical-target) (:tool . ,tool)))))
    (signal 'efrit-sandbox-denied
            (list (efrit-sandbox-request-create
                   :cap cap :target canonical-target :tool tool
                   :detail (efrit-sandbox-verdict-detail verdict)
                   :asked (efrit-sandbox-verdict-asked verdict))))))

(defun efrit-sandbox--grant-vouched (access vouch)
  "Grant ACCESS as the reviewer's VOUCH says, say so, and re-check.
The grant is on the judged path for a read or write, not the
repository or directory a user's prompt would have widened it to: it
covers what was vouched for and no more.  Returns what
`efrit-sandbox-allowed-p' says afterwards: nil when the grant does
not cover the request (see `efrit-sandbox--act-on-verdict')."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target root tool) access))
    (let ((scope (plist-get vouch :scope)))
      (efrit-sandbox-grant cap (if (memq cap '(read write))
                                   canonical-target
                                 (efrit-sandbox--suggest-target cap canonical-target root))
                           scope root)
      (efrit-log 'info "sandbox: %s %s granted by the reviewer (%.2f: %s) for the %s (%s)"
                 cap (efrit-sandbox--log-target canonical-target)
                 (plist-get vouch :confidence) (plist-get vouch :why) scope tool)
      (when (fboundp 'efrit-publish)
        (efrit-publish 'note `((:text . ,(format "⛨ %s: %s, allowed by the reviewer (%.2f: %s)"
                                                  (or tool "a tool")
                                                  (efrit-sandbox-describe-request
                                                   (efrit-sandbox-request-create :cap cap :target canonical-target))
                                                  (plist-get vouch :confidence) (plist-get vouch :why)))
                               (:face . shadow) (:kind . sandbox)))
        (efrit-publish 'sandbox-reviewer-grant `((:cap . ,cap) (:target . ,canonical-target)
                                                  (:confidence . ,(plist-get vouch :confidence)))))
      (efrit-sandbox-allowed-p cap canonical-target root))))

(defun efrit-sandbox--record-answer (access req scope)
  "Record SCOPE, the user's answer to REQ about ACCESS, for the reviewer's confidence.
The history is keyed on the canonical target, not the wider one the
prompt offered.  `a' in the menu widens REQ's target to t and is
recorded as t: a blanket answer must not count as an answer about the
narrow pattern (the history keeps no key for t).  Nothing is recorded
after a `q', or for a request the user left undecided (explain first).
The paired device that answered, when it was not this keyboard, goes
with it (efrit-sync)."
  (when (and (fboundp 'efrit-grant-history-record)
             (not (eq (efrit-sandbox-turn-answer) 'abort))
             (not (efrit-sandbox-request-explain-first-p req)))
    (ignore-errors
      (efrit-grant-history-record (efrit-sandbox-access-cap access)
                                  (if (eq (efrit-sandbox-request-target req) t)
                                      t
                                    (efrit-sandbox-access-canonical-target access))
                                  scope nil
                                  (and (fboundp 'efrit-prompt-answered-by)
                                       (efrit-prompt-answered-by))))))

(defun efrit-sandbox--quit-turn (access)
  "End the turn at ACCESS: the user pressed `q' at the prompt.  Does not return.
The standing answer is cleared first (one quit ends one turn; do not
keep quitting into the next), the `sandbox-denied' event carries
`:abort', and `quit' is signalled: the tool is interrupted and the
loop ends the turn the way it does for C-g."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target tool) access))
    (efrit-sandbox--turn-set :answer nil)
    (efrit-log 'info "sandbox: turn aborted by the user at %s %s (%s)" cap canonical-target tool)
    (when (fboundp 'efrit-publish)
      (efrit-publish 'sandbox-denied `((:cap . ,cap) (:target . ,canonical-target) (:tool . ,tool)
                                       (:abort . t))))
    (signal 'quit nil)))

(defun efrit-sandbox--grant-answer (access req scope)
  "Grant REQ's target at SCOPE and re-check ACCESS.  t when the grant covers it.
The grant carries the suggested (possibly wider) target, so the
re-check passes; a once grant is consumed by this re-check.  An input
the user edited is kept for the tool only now that the run is
allowed: left on a failed re-check it would replace the model's
next, unrelated input to the tool.  A yes whose grant still does not
cover the target is an efrit bug (a canonical form mismatch), not
the user's no; the denial says so."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target root tool) access))
    (efrit-sandbox-grant cap (efrit-sandbox-request-target req) scope root)
    (if (efrit-sandbox-allowed-p cap canonical-target root)
        (progn
          (when (efrit-sandbox-request-edited req)
            (efrit-sandbox--turn-set :edited (cons tool (efrit-sandbox-request-edited req))))
          t)
      (efrit-sandbox--turn-set :edited nil)
      (efrit-sandbox--deny
       access
       (efrit-sandbox-verdict-create
        :kind 'deny :reason 'grant-mismatch :event nil
        :detail (format "efrit bug: the user granted %s on %s but %s was not matched by it; report this with M-x efrit-agent-diagnose"
                        cap (efrit-sandbox-request-target req) canonical-target)
        :log-level 'warn
        :log-text (format "sandbox: %s granted for %s (%s) but %s is still not covered; the canonical forms differ"
                          cap (efrit-sandbox-request-target req) scope canonical-target))))))

(defun efrit-sandbox--deny-answer (access req)
  "Deny REQ, the request the user said no to or nobody could be asked about.  Does not return.
Only a named target is remembered as refused for the turn: every
eval_sexp asks with target t, and a no to one form is not a no to
the next.  A request the user left undecided (explain first) is not
remembered: the same request must reach the prompt again.  The signal
carries REQ itself, with its asked flag, the suggested target and the
user's words."
  (pcase-let* (((cl-struct efrit-sandbox-access cap canonical-target tool) access)
               (undecided (efrit-sandbox-request-explain-first-p req)))
    (efrit-log 'info "sandbox: %s %s %s (%s)" (if undecided "left undecided, explain first:" "denied")
               cap canonical-target tool)
    (when (and (efrit-sandbox-request-asked req) (not undecided) (not (eq canonical-target t)))
      (efrit-sandbox--turn-set :refused (cons (cons cap canonical-target) (efrit-sandbox--turn-get :refused))))
    (when (fboundp 'efrit-publish)
      (efrit-publish 'sandbox-denied `((:cap . ,cap) (:target . ,canonical-target) (:tool . ,tool)
                                       ,@(and undecided '((:explain-first . t))))))
    (signal 'efrit-sandbox-denied (list req))))

(defun efrit-sandbox--ask-user (access)
  "Open the prompt for ACCESS and carry out the answer.  t when allowed.
The request offered carries the suggested (possibly wider) target.
Without a prompt to ask, or under a standing N, there is no answer
and the request is denied.  An answer is recorded for the reviewer's
confidence (`efrit-sandbox--record-answer'); `q' ends the turn
\(`efrit-sandbox--quit-turn'); a yes is narrowed to once when the
request can only ever be granted once or the input was edited, then
granted and re-checked (`efrit-sandbox--grant-answer'); a no is
denied (`efrit-sandbox--deny-answer')."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target root tool detail input) access))
    (efrit-log 'debug "sandbox: %s %s not covered for %s; asking (%s)" cap
               (efrit-sandbox--log-target canonical-target) (efrit-sandbox-abbreviate root) tool)
    (let* ((req (efrit-sandbox-request-create
                 :cap cap
                 :target (efrit-sandbox--suggest-target cap canonical-target root)
                 :tool tool :detail detail :input input))
           (scope (and (efrit-sandbox--request-function)
                       (setf (efrit-sandbox-request-asked req) t)
                       ;; a standing N from earlier this turn: no prompt
                       (not (eq (efrit-sandbox-turn-answer) 'deny-all))
                       (efrit-sandbox--ask-without-clock req))))
      (efrit-sandbox--record-answer access req scope)
      (when (eq (efrit-sandbox-turn-answer) 'abort)
        (efrit-sandbox--quit-turn access))
      ;; an exact-line shell grant is never standing: whatever the
      ;; prompt returned, it applies to this run only.  Same for a
      ;; remote host whose policy is `once'.
      (when (and (memq scope '(session project))
                 (efrit-sandbox-request-once-only-p req))
        (setq scope 'once))
      ;; An edited input applies to this run only, whatever scope
      ;; was chosen: the grant would cover the original line
      (when (and (efrit-sandbox-request-edited req) (memq scope '(session project)))
        (setq scope 'once))
      (if (memq scope '(once session project))
          (efrit-sandbox--grant-answer access req scope)
        (efrit-sandbox--deny-answer access req)))))

(defun efrit-sandbox--act-on-verdict (access verdict)
  "Carry out VERDICT on ACCESS.  Non-nil when the request is settled.
A denial and a deferral signal; an allow returns t once the grant it
earns, if any, is made.  The reviewer's vouch is the one allow that
may not settle it: its grant can fail the re-check (a session vouch
on an always-ask shell line, which only a once grant covers), and
then the walk goes on to the next rule.  A verdict of a kind no rule
returns is a denial: the check fails closed."
  (pcase-let (((cl-struct efrit-sandbox-access cap canonical-target root tool detail input) access))
    (pcase (efrit-sandbox-verdict-kind verdict)
      ('deny (efrit-sandbox--deny access verdict))
      ('defer (efrit-sandbox--defer cap canonical-target root tool detail
                                    (efrit-sandbox-verdict-reason verdict) input))
      ('ask (efrit-sandbox--ask-user access))
      ('allow
       (pcase (efrit-sandbox-verdict-reason verdict)
         ('expected (efrit-sandbox--grant-expected cap canonical-target root
                                                   (efrit-sandbox-verdict-detail verdict) tool))
         ('reviewer-vouch (efrit-sandbox--grant-vouched access (efrit-sandbox-verdict-vouch verdict)))
         (_ (efrit-log 'debug "sandbox: allowed %s %s (%s)" cap
                       (efrit-sandbox--log-target canonical-target) tool)
            t)))
      (kind
       (efrit-sandbox--deny
        access
        (efrit-sandbox-verdict-create
         :kind 'deny :reason 'unknown-verdict
         :detail (format "efrit bug: the sandbox rule %s answered %S; report this with M-x efrit-agent-diagnose"
                         (efrit-sandbox-verdict-reason verdict) kind)
         :log-level 'warn
         :log-text (format "sandbox: rule %s returned the unknown verdict %S for %s %s (%s)"
                           (efrit-sandbox-verdict-reason verdict) kind cap canonical-target tool)))))))

(defun efrit-sandbox-check (cap target &optional tool detail input)
  "Ensure CAP on TARGET is allowed, asking to widen the scope if not.
TOOL and DETAIL describe the caller for the prompt; INPUT is the whole
input DETAIL was cut from (the full form of an eval), when DETAIL is
not all of it, so the prompt can edit and show the whole.  Returns t
when allowed.  Signals `efrit-sandbox-denied' with the request when
the user declines or no prompt function is installed; the data is the
`efrit-sandbox-request' struct.

The decision is the first verdict of `efrit-sandbox-check-rules',
walked in order; the commentary above the rules says what the order
means.  With `efrit-sandbox-enabled' nil this is a no-op that returns t."
  (if (not efrit-sandbox-enabled)
      t
    (let* ((root (efrit-sandbox-project-root))
           (access (efrit-sandbox-access-create
                    :cap cap :target target
                    :canonical-target (efrit-sandbox--canonical-target cap target)
                    :root root :tool tool :detail detail :input input)))
      (efrit-sandbox-store-ensure-loaded root)
      (or (cl-some (lambda (rule)
                     (let ((verdict (funcall rule access)))
                       (and verdict (efrit-sandbox--act-on-verdict access verdict))))
                   efrit-sandbox-check-rules)
          ;; not reachable while the list ends with the ask rule; a
          ;; list that decides nothing still refuses
          (efrit-sandbox--deny
           access
           (efrit-sandbox-verdict-create
            :kind 'deny :reason 'no-rule
            :detail "efrit bug: no sandbox rule decided this request; report this with M-x efrit-agent-diagnose"
            :log-level 'warn
            :log-text (format "sandbox: no rule decided %s %s (%s)" cap
                              (efrit-sandbox-access-canonical-target access) tool)))))))

(defun efrit-sandbox--defer-ask-again (req why)
  "Keep REQ for the user with nothing to grant; signal the deferred denial.  Does not return.
WHY is `away' or `prompt-busy' (`efrit-deferred-note').  For a call
whose own prompt must do the approving (`efrit-sandbox-approve-once',
a tool's question): the record's allow runs the call again and the
call asks then, so REQ's target is kept as it is, never widened to
what a grant would cover.  A REQ with no capability is a question."
  (let ((cap (efrit-sandbox-request-cap req))
        (target (efrit-sandbox-request-target req))
        (tool (efrit-sandbox-request-tool req)))
    (setf (efrit-sandbox-request-deferred req) why)
    (efrit-log 'info "sandbox: %s and %s; deferred, %s asks again on the replay"
               (if cap (format "%s %s not approved" cap (efrit-sandbox--log-target target)) "a question not asked")
               (if (eq why 'prompt-busy) "another session's prompt is open" "nobody is here")
               (or tool "the tool"))
    (efrit-deferred-note (bound-and-true-p efrit-current-session-id)
                         cap target tool (efrit-sandbox-request-detail req) why 'ask)
    (when (and cap (fboundp 'efrit-publish))
      (efrit-publish 'sandbox-deferred `((:cap . ,cap) (:target . ,target) (:tool . ,tool) (:why . ,why))))
    (signal 'efrit-sandbox-denied (list req))))

(defun efrit-sandbox-defer-question (tool detail)
  "Keep TOOL's question (DETAIL) for the user when the turn can pause; else nil.
For a tool whose prompt signalled `efrit-prompt-busy' (another
session's prompt is open; `efrit-prompt-when-busy').  Under a loop
that can pause (`efrit-deferred-wanted-p') the call fails with the
deferred result and does not return: the loop pauses the turn on the
question and the user's \"ask me now\" runs the call again, which asks
as it would have.  Under a loop that cannot pause this returns nil and
the tool answers the model itself, saying the user could not be asked."
  (when (efrit-deferred-wanted-p)
    (efrit-sandbox--defer-ask-again (efrit-sandbox-request-create :tool tool :detail detail) 'prompt-busy)))

(defun efrit-sandbox-approve-once (cap target tool detail)
  "Ask the user about CAP on TARGET for TOOL, DETAIL in view, with no grant recorded.
For requests no grant must ever cover, each approved on its own: a
tool definition (`define_tool' writes under `.efrit/', which
`efrit-sandbox-always-deny' keeps out of every grant).  The turn's
standing answers apply (N denies, q aborts), a question turn refuses,
unattended mode answers as it does any prompt.  While another
session's prompt is open the request is kept for the user as
`efrit-sandbox-check' keeps one (`efrit-sandbox--rule-prompt-busy'),
with nothing granted on the allow: the replay reaches this prompt.
Returns the text the user edited at the prompt, else t.  Signals
`efrit-sandbox-denied' on a refusal.  With `efrit-sandbox-enabled'
nil, t."
  (if (not efrit-sandbox-enabled)
      t
    (let ((req (efrit-sandbox-request-create :cap cap :target target :tool tool :detail detail)))
      (when (efrit-sandbox-question-turn-p cap)
        (setf (efrit-sandbox-request-detail req)
              "the user asked a question this turn: answer it; do not change, run or evaluate anything")
        (signal 'efrit-sandbox-denied (list req)))
      ;; the one rule of the check that applies here: the same words
      ;; and events, but the deferral grants nothing
      (let* ((access (efrit-sandbox-access-create
                      :cap cap :target target
                      :canonical-target (efrit-sandbox--canonical-target cap target)
                      :root (efrit-sandbox-project-root) :tool tool :detail detail))
             (verdict (efrit-sandbox--rule-prompt-busy access)))
        (pcase (and verdict (efrit-sandbox-verdict-kind verdict))
          ('defer (efrit-sandbox--defer-ask-again req (efrit-sandbox-verdict-reason verdict)))
          ('deny (efrit-sandbox--deny access verdict))))
      (let ((scope (and (efrit-sandbox--request-function)
                        (setf (efrit-sandbox-request-asked req) t)
                        (not (eq (efrit-sandbox-turn-answer) 'deny-all))
                        (efrit-sandbox--ask-without-clock req))))
        (when (eq (efrit-sandbox-turn-answer) 'abort)
          (efrit-sandbox--turn-set :answer nil)
          (efrit-log 'info "sandbox: turn aborted by the user at %s (%s)" tool target)
          (when (fboundp 'efrit-publish)
            (efrit-publish 'sandbox-denied `((:cap . ,cap) (:target . ,target) (:tool . ,tool) (:abort . t))))
          (signal 'quit nil))
        (if (memq scope '(once session project))
            (progn
              (efrit-log 'info "sandbox: %s approved once by the user (%s)" tool target)
              (or (efrit-sandbox-request-edited req) t))
          (efrit-log 'info "sandbox: denied %s %s (%s)" cap target tool)
          (when (fboundp 'efrit-publish)
            (efrit-publish 'sandbox-denied `((:cap . ,cap) (:target . ,target) (:tool . ,tool))))
          (signal 'efrit-sandbox-denied (list req)))))))

(defun efrit-sandbox-request-exact-line-p (req)
  "Non-nil if REQ is an always-ask shell line (granted exactly, once,
after the line is confirmed)."
  (let ((target (efrit-sandbox-request-target req)))
    (and (eq (efrit-sandbox-request-cap req) 'shell)
         (consp target) (eq (car target) 'command))))

(defun efrit-sandbox-request-once-only-p (req)
  "Non-nil if REQ can only ever be granted once: an always-ask shell
line, a remote file whose host policy is `once', or a tool definition
\(each definition is approved on its own; a standing write grant on
the definitions file would let the next one in unseen), or the start
of an agent session (start_session asks at each call)."
  (let ((target (efrit-sandbox-request-target req))
        (cap (efrit-sandbox-request-cap req)))
    (or (efrit-sandbox-request-exact-line-p req)
        (member (efrit-sandbox-request-tool req) '("define_tool" "undefine_tool" "start_session"))
        (and (memq cap '(read write)) (efrit-sandbox-remote-p target)
             (eq (efrit-sandbox-remote-policy target cap) 'once))
        ;; a shell grant in a remote root whose write policy is once
        (and (eq cap 'shell)
             (let ((root (efrit-sandbox-project-root)))
               (and (file-remote-p root)
                    (eq (efrit-sandbox-remote-policy root 'write) 'once)))))))

(defun efrit-sandbox--target-label (target)
  "A short human label for a grant TARGET (path, (buffer . NAME), or a shell target)."
  (cond ((and (consp target) (eq (car target) 'buffer))
         (format "buffer %s" (cdr target)))
        ((efrit-sandbox-shell-target-p target)
         (mapconcat #'identity (cdr target) ", "))
        ((and (consp target) (eq (car target) 'command))
         (format "exactly: %s" (cdr target)))
        ((efrit-sandbox-host-target-p target) (cdr target))
        ((stringp target) (efrit-sandbox-abbreviate target))
        ((eq target t) "any")
        (t (format "%s" target))))

(defun efrit-sandbox-check-buffer (buffer &optional tool detail)
  "Ensure efrit may touch BUFFER, asking for a `buffer' grant if not.
Returns t when allowed.  Signals `efrit-sandbox-denied' when refused,
exactly like `efrit-sandbox-check', so callers propagate it the same
way.  A no-op returning t when `efrit-sandbox-enabled' is nil.

The user's target buffer, efrit's own buffers, hidden buffers, and
buffers visiting a file inside the project are allowed without asking."
  (if (not efrit-sandbox-enabled)
      t
    (let ((buffer (get-buffer buffer)))
      (cond
       ((null buffer) t)                ; nothing to protect
       ((efrit-sandbox-buffer-allowed-p buffer) t)
       (t
        (efrit-sandbox-check
         'buffer (efrit-sandbox-buffer-target buffer)
         (or tool "buffer")
         (or detail
             (let ((target (efrit-sandbox-buffer-target buffer)))
               (cond ((and (stringp target) (efrit-sandbox-remote-p target))
                      (format "the buffer %s visits a remote file" (buffer-name buffer)))
                     ((stringp target)
                      (format "the buffer %s visits a file outside the project" (buffer-name buffer)))
                     ((efrit-sandbox-guarded-buffer-p buffer)
                      (format "the buffer %s is one that shows the user's mail or shell (efrit-sandbox-guarded-buffer-regexps)"
                              (buffer-name buffer)))
                     (t (format "the buffer %s has no file and is on a remote host" (buffer-name buffer))))))))))))

(defun efrit-sandbox-buffer-readable-p (buffer &optional root)
  "Non-nil if a read tool may read BUFFER without a `buffer' grant.
True for a buffer that `efrit-sandbox-buffer-allowed-p' allows under
ROOT, and for a buffer that visits a local file, inside ROOT or not.
The user opened that file, and its text is in Emacs already, so a
read of the buffer shows nothing that the user did not bring in.
Not true for a file on `efrit-sandbox-always-deny', for efrit's own
trust store, or for a remote file: those keep the rules of
`efrit-sandbox-buffer-allowed-p'."
  (or (efrit-sandbox-buffer-allowed-p buffer root)
      (let ((file (buffer-local-value 'buffer-file-name buffer)))
        (and (stringp file)
             (not (file-remote-p file))
             (not (efrit-sandbox--always-denied-name-p file))
             (not (efrit-sandbox--trust-store-p (efrit-sandbox-canonical file)))))))

(defun efrit-sandbox-check-buffer-read (buffer &optional tool detail)
  "Ensure a read tool may read BUFFER, asking for a `buffer' grant if not.
As `efrit-sandbox-check-buffer', which see for TOOL and DETAIL, but a
buffer that `efrit-sandbox-buffer-readable-p' allows passes with no
question.  Every other case is `efrit-sandbox-check-buffer's, unchanged.
For a tool that reads a buffer and changes nothing in it.  A tool that
changes the buffer calls `efrit-sandbox-check-buffer'."
  (let ((live (get-buffer buffer)))
    (if (and efrit-sandbox-enabled
             (buffer-live-p live)
             (efrit-sandbox-buffer-readable-p live))
        t
      (efrit-sandbox-check-buffer buffer tool detail))))

(defun efrit-sandbox-describe-request (req)
  "One-line human description of REQ for prompts and tool results."
  (let ((cap (efrit-sandbox-request-cap req))
        (target (efrit-sandbox-request-target req)))
    (pcase cap
      ('read (format "read %s" target))
      ('write (format "write under %s" target))
      ('elisp "evaluate Emacs Lisp")
      ('shell (cond ((efrit-sandbox-shell-target-p target)
                     (format "run %s" (efrit-sandbox--target-label target)))
                    ((and (consp target) (eq (car target) 'command))
                     (format "run the command %s" (cdr target)))
                    (t "run shell commands")))
      ('net "access the network")
      ('buffer (format "touch %s" (efrit-sandbox--target-label target)))
      (_ (format "%s %s" cap target)))))

(defconst efrit-sandbox-denied-prefix "Error sandbox denied: "
  "Prefix of a denied tool result.  The agent buffer recognises it to
render the row as a denial rather than a tool failure.")

(defconst efrit-sandbox-refused-by-rule "Refused by efrit's rules; the user was not asked"
  "What a denied tool result says when no prompt was shown.
The agent buffer looks for it to say \"refused by a rule\" instead of
\"You declined\": until 0.22.2 every refusal claimed the user's no.")

(defconst efrit-sandbox-explain-first "The user wants the reason first and did not decide"
  "What a tool result says when the user answered the prompt with \"explain first\".
The agent buffer looks for it to show the call as undecided, not as
declined.")

(defun efrit-sandbox-denied-tool-result (req)
  "The tool_result text (after `efrit-sandbox-denied-prefix') for a denied REQ.
Says what was refused and who refused it: the user at a prompt, or
efrit's rules without one.  The turn continues: the model is told to
go on without that access, not to retry it or route around it.  When
the user refused with words (the prompt's `w'), those words are the
instruction: the model follows them instead of giving up.  When the
user wanted the reason first (the prompt's `x'), nothing is refused:
the model is told to give its reason and to make the same request
again."
  (let ((feedback (efrit-sandbox-request-feedback req)))
    (if (efrit-sandbox-request-deferred req)
        ;; the question was kept for the user: the call waits, the
        ;; turn pauses on it (efrit-deferred, 0.33.0).  A request with
        ;; no capability is a tool's own question
        ;; (`efrit-sandbox-defer-question'): nothing to describe
        (if (efrit-sandbox-request-cap req)
            (efrit-deferred-result-text (efrit-sandbox-request-deferred req)
                                        (efrit-sandbox-describe-request req))
          (efrit-deferred-question-result-text (efrit-sandbox-request-tool req)))
    (format "%s%s. %s%s"
            (efrit-sandbox-describe-request req)
            (if (efrit-sandbox-request-detail req)
                (format " (%s)" (efrit-sandbox-request-detail req))
              "")
            (cond ((efrit-sandbox-request-explain-first-p req) efrit-sandbox-explain-first)
                  ((efrit-sandbox-request-asked req) "The user declined")
                  (t efrit-sandbox-refused-by-rule))
            (cond
             ((efrit-sandbox-request-explain-first-p req)
              ". Say in your reply, in plain text, why you need this and what it does. Then make the same request again: the user is asked again and decides then. Use no other tool or path for it.")
             ((and (stringp feedback) (not (string-empty-p feedback)))
              (format " and said: \"%s\". Follow that: do what they say instead, with the tools and Emacs facilities you have; do not retry this request as it was."
                      feedback))
             (t ". Do not retry this or work around it (no other tool, no other path). Continue the task without it if you can; otherwise say what access you need and why, and stop."))))))

(provide 'efrit-sandbox)

;; The store needs the tables above; load it after providing so its
;; (require 'efrit-sandbox) is satisfied without recursion.
(require 'efrit-sandbox-store)

;;; efrit-sandbox.el ends here
