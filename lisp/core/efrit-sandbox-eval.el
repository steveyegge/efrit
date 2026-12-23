;;; efrit-sandbox-eval.el --- Sandbox enforcement for eval_sexp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; eval_sexp is efrit's most powerful tool and, unguarded, makes every
;; other check moot.  Elisp lets us do better than a blocklist:
;;
;; 1. STATIC.  Before evaluation the form is `macroexpand-all'ed and
;;    walked.  Every function position and every quoted/sharp-quoted
;;    symbol is collected.  Forms that touch the sandbox's own
;;    machinery (efrit-sandbox-*, the handler alist, advice on the
;;    checked primitives, `fset'/`defalias' of them) are refused outright with an explanation
;;    the model can act on -- no grant covers them.
;;
;; 2. DYNAMIC.  During evaluation:
;;    - a `file-name-handler-alist' entry matching every file name
;;      routes each primitive file operation through
;;      `efrit-sandbox-check' with the right capability, then
;;      delegates to the real operation.  This catches `find-file',
;;      `insert-file-contents', `write-region', `delete-file',
;;      `rename-file', `directory-files', `save-buffer' (via
;;      write-region), `process-file'/`start-file-process', Tramp,
;;      everything that resolves a file name.
;;    - `make-process', `call-process', `call-process-region',
;;      `start-process', `shell-command*' and `make-network-process'
;;      are advised to require the `shell' / `net' capability.
;;    - `save-buffer'/`write-file' on an existing visiting buffer go
;;      through write-region and are therefore checked for `write' on
;;      the buffer's file.
;;
;; 3. NEEDS `elisp' ITSELF.  Evaluating anything at all requires the
;;    `elisp' capability; that is what the first eval_sexp of a
;;    project asks for.  Once granted, the per-operation checks above
;;    still apply, so "may evaluate Lisp" does not mean "may write
;;    ~/.emacs.d".
;;
;; Limits, stated plainly: this is enforcement inside the same Lisp
;; image as the code being enforced.  A form that first `fset's
;; `efrit-sandbox-check' would defeat it -- which is why the static
;; walk refuses any reference to those symbols, including via `intern'
;; or `symbol-function' on a computed name (those are refused too).
;; Dynamic modules and `call-interactively' of a command that shells
;; out are outside the dynamic window.  A timer the form schedules is
;; not: its function is wrapped when the timer is activated
;; (`efrit-sandbox-eval--guard-timer-activate') and runs under the
;; file-name handler and the process guards whenever it fires, during
;; the form's own waits and after the eval returns alike; a request
;; from inside such a timer is refused rather than asked about.  Hooks
;; the user's own configuration runs are not the form's and are left
;; alone.  Every refusal and every grant is logged.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'pp)
(require 'efrit-sandbox)
(require 'efrit-log)
(require 'xdg)

;;; 1. Static inspection

(defconst efrit-sandbox-eval--forbidden-symbols
  '(;; the sandbox itself
    efrit-sandbox-check efrit-sandbox-grant efrit-sandbox-revoke
    efrit-sandbox-allowed-p efrit-sandbox-reset-session
    efrit-sandbox-enabled efrit-sandbox-default-project-grants
    efrit-sandbox-always-deny efrit-sandbox-request-function
    efrit-sandbox--session-grants efrit-sandbox--project-grants
    efrit-sandbox--turn-state efrit-sandbox-store-save efrit-sandbox-store-load
    efrit-sandbox-store--loaded efrit-sandbox-store-forget
    efrit-sandbox-eval--active efrit-sandbox-eval-form
    efrit-permission-policy efrit-permission-responder-function
    efrit-permission-reset efrit-permission--session-grants
    efrit-permission-tool-classes efrit-project-sandbox efrit-project-root
    ;; the prompt policy answers prompts in the user's stead: a form
    ;; that set it to return `session' would grant its own requests
    efrit-prompt-policy-function efrit-prompt-session-policy-function
    efrit-prompt-turn-unattended
    ;; the options that the default of a per-turn limit comes from,
    ;; and the switch of the circuit breaker: a form that set one
    ;; would raise its own cap with no question to the user.  The
    ;; `efrit-limits' prefix covers the functions that raise a limit,
    ;; not these options, which other modules define.  An alias is a
    ;; second name for the same cell, so each alias is listed too.
    efrit-repl-loop-max-iterations efrit-do-async-max-iterations
    efrit-session-timeout efrit-executor-session-timeout
    efrit-do-max-tool-calls-per-session efrit-do-max-tool-calls-by-level
    efrit-do-circuit-breaker-enabled
    ;; the tool catalog and registry: a form could reclass `edit_file'
    ;; as a read for the reviewer, or register a tool around the
    ;; define_tool prompt
    efrit-deftool efrit-register-tool efrit-unregister-tool efrit-unregister-package-tools
    ;; mechanisms that could disable the checks
    file-name-handler-alist inhibit-file-name-handlers inhibit-file-name-operation
    advice-add advice-remove advice--add-function add-function remove-function
    fset defalias fmakunbound symbol-function
    custom-set-variables
    ;; indirection that would hide the above from this walk
    intern intern-soft eval funcall-interactively call-interactively
    load load-file eval-buffer eval-region
    module-load
    ;; compiled code reaches the function and value cells through the
    ;; `Bfset'/`Bset' bytecode ops, which call the C primitives directly
    ;; and so slip past the advice `efrit-sandbox-eval--guard-redefine'
    ;; installs.  A form may therefore neither compile code nor build a
    ;; byte-code object (the walk refuses compiled-function literals too).
    make-byte-code byte-compile byte-compile-file native-compile
    batch-native-compile native-compile-async)
  "Symbols an eval_sexp form may not reference in any position.")

(defconst efrit-sandbox-eval--forbidden-prefixes
  '("efrit-sandbox" "efrit-permission" "efrit-review" "efrit-limits" "efrit-settings"
    "efrit-package-review" "efrit-testdrive" "efrit-tool-spec" "efrit-tool-registry"
    "efrit-tool-defs" "efrit-approval" "efrit-grant-history" "efrit-unattended")
  "Symbol-name prefixes refused wherever they appear.
efrit-review, efrit-limits and efrit-settings are included so the model
cannot switch off its own reviewer, raise its own iteration cap, or
rewrite the project settings file from eval_sexp.  efrit-tool-defs
registers user-defined tools: `efrit-tool-defs--register' from a form
would add a tool of any class around the define_tool prompt.
efrit-approval holds the session's level and its default grants,
efrit-grant-history feeds the reviewer's confidence, efrit-unattended
answers prompts by policy: each is a way around the prompt.")

(defun efrit-sandbox-eval--forbidden-p (sym)
  (and (symbolp sym) sym
       (or (memq sym efrit-sandbox-eval--forbidden-symbols)
           (let ((n (symbol-name sym)))
             (cl-some (lambda (p) (string-prefix-p p n))
                      efrit-sandbox-eval--forbidden-prefixes)))))

(defconst efrit-sandbox-eval--protected-symbols
  '(;; the canonical form every grant and root is keyed on; it lives
    ;; outside the forbidden `efrit-sandbox' prefix
    efrit-canonical-path efrit--canonical-local-path
    ;; which checkout a root or a target is in decides whose grants
    ;; apply to it (`efrit-sandbox--git-toplevel' is forbidden by prefix)
    efrit-checkout-root
    ;; `efrit--canonical-local-path', `efrit-sandbox-canonical',
    ;; `efrit-sandbox--under-p', `efrit-sandbox-repo-of'
    expand-file-name file-truename file-exists-p file-directory-p file-remote-p
    file-name-as-directory directory-file-name file-name-directory
    file-name-nondirectory file-name-absolute-p directory-name-p file-attributes
    ;; `efrit-sandbox--always-denied-p', `efrit-sandbox-remote-policy',
    ;; `efrit-sandbox-host-under-p', `efrit-sandbox--canonical-target'
    string-match-p string-match string-prefix-p string-suffix-p string-trim
    abbreviate-file-name downcase
    ;; the grant and turn tables are hash tables; grants are plists
    gethash puthash remhash plist-get plist-put
    cl-some cl-every cl-find-if cl-remove-if cl-remove-if-not cl-subsetp
    ;; the root the default grants apply under
    efrit-tool--get-project-root)
  "Primitives the sandbox's own path and grant checks are built on.
A form may call them freely, but may not rebind them: a `cl-letf'
over `file-truename' that returns a benign path would have every
deny and prefix check of the form's own writes judge that path
instead.  Refused as a `cl-letf' binding, as a
run-time target of the cell writers (`efrit-sandbox-eval--guard-redefine')
and in `efrit-eval-with-function'.")

(defun efrit-sandbox-eval--protected-p (sym)
  "Non-nil when SYM is forbidden outright or protected from rebinding."
  (and (symbolp sym) sym
       (or (efrit-sandbox-eval--forbidden-p sym)
           (memq sym efrit-sandbox-eval--protected-symbols))))

(defvar efrit-sandbox-eval--compiled-literal (make-symbol "compiled-literal")
  "Sentinel the walk pushes when FORM embeds a compiled-function object.
A byte-code object carries its constants (symbols included) in a slot
the reader fills from a `#[...]' literal, and its code reaches the
function and value cells through bytecode ops the dynamic guards do
not see.  Such a literal has no place in a source form, so the
inspector refuses it outright rather than trying to read its
constants.  Not a real symbol, so it cannot clash with one in FORM.")

(defun efrit-sandbox-eval--walk (form acc)
  "Collect into ACC (a cons cell holding a list) every symbol in FORM.
Descends into quoted data too: a quoted symbol can be `funcall'ed.
Also descends into the literal containers the reader can produce --
vectors, hash tables and records -- since each can carry a forbidden
symbol the same way a quoted list can, and flags any embedded
compiled-function object with `efrit-sandbox-eval--compiled-literal'."
  (cond
   ((symbolp form) (push form (car acc)))
   ((consp form)
    (efrit-sandbox-eval--walk (car form) acc)
    (let ((rest (cdr form)))
      (while (consp rest)
        (efrit-sandbox-eval--walk (car rest) acc)
        (setq rest (cdr rest)))
      (when rest (efrit-sandbox-eval--walk rest acc))))
   ;; A compiled-function object is a vector-like, so this branch must
   ;; come before the `vectorp' one (byte-code objects answer `vectorp'
   ;; nil, but be explicit and first regardless).
   ((byte-code-function-p form)
    (push efrit-sandbox-eval--compiled-literal (car acc)))
   ((recordp form)
    (dotimes (i (length form)) (efrit-sandbox-eval--walk (aref form i) acc)))
   ((hash-table-p form)
    (maphash (lambda (k v)
               (efrit-sandbox-eval--walk k acc)
               (efrit-sandbox-eval--walk v acc))
             form))
   ((vectorp form) (mapc (lambda (x) (efrit-sandbox-eval--walk x acc)) form))
   ((stringp form)
    ;; a string that names a forbidden symbol is how one would reach
    ;; it via `intern'; `intern' is refused, but be thorough
    (when (efrit-sandbox-eval--forbidden-p (intern-soft form))
      (push (intern-soft form) (car acc)))))
  acc)

(defconst efrit-sandbox-eval--blocking-symbols
  '(package-refresh-contents package-install package-install-file
    package-install-selected-packages package-upgrade package-upgrade-all
    package-reinstall package-delete package-autoremove package-menu-execute
    package-vc-install package-vc-upgrade package-vc-upgrade-all
    package-vc-install-from-checkout package-vc-checkout
    package-import-keyring package-download-transaction
    url-retrieve-synchronously url-insert-file-contents url-copy-file
    url-file-local-copy)
  "Functions that hold the Emacs event loop until they finish.
Package operations download archives, verify signatures with gpg
through `call-process' and compile, with the user's Emacs frozen the
whole time and no timer able to interrupt them (the eval timeout did
not fire; 2026-10-21 a `package-upgrade' from eval_sexp sat on
\"Importing package-keyring.gpg...\" until the user's C-g).  Package
operations belong in the user's hands (`efrit-sandbox-eval-package-advice');
a URL is fetched with fetch_url.")

(defun efrit-sandbox-eval--blocking-p (sym)
  (and (symbolp sym) (memq sym efrit-sandbox-eval--blocking-symbols)))

(defconst efrit-sandbox-eval-package-advice
  "Ask the user to run it (for example M-x package-install RET NAME RET) and wait for their answer; then verify with package-installed-p or locate-library. Do not start a second Emacs for it: the reviewer refuses that, and a batch install would skip the user's own package review."
  "What every refusal of a package operation tells the model to do.
One text for the inspector, the run-time guard and the system prompt.
Until 0.22.2 they said \"run it in a batch Emacs with run_program\",
the reviewer refused that batch Emacs and suggested eval_sexp, and
the model reported the guards as contradicting each other.")

(defun efrit-sandbox-eval--blocking-advice (symbols)
  "What to do instead of the blocking SYMBOLS: the user for packages, fetch_url for URLs."
  (string-join
   (delq nil
         (list (when (cl-some (lambda (s) (string-prefix-p "package-" (symbol-name s))) symbols)
                 efrit-sandbox-eval-package-advice)
               (when (cl-some (lambda (s) (string-prefix-p "url-" (symbol-name s))) symbols)
                 "Fetch a URL with the fetch_url tool, which does not block.")))
   " "))

(defconst efrit-sandbox-eval--install-fns
  '(package-install package-install-file package-vc-install package-vc-install-from-checkout
    package-upgrade package-upgrade-all package-reinstall package-refresh-contents
    package-download-transaction)
  "The package operations guarded at run time, not only by inspection.
The static inspector sees only the form; `(use-package foo :ensure t)'
under a `tzz-reload' reaches `package-install' two macro layers and a
reload deep.  On 2026-11-11 that got as far as `package-review', whose
`read-multiple-choice' hit the input stub, and use-package posted the
stub's error as a *Warnings* entry the user had to dismiss by hand.")

(defvar efrit-sandbox-eval--denied)
(defvar efrit-sandbox-eval--active)
(defvar efrit-sandbox-eval--in-guard)
(defvar efrit-sandbox-eval--nesting)
(declare-function package-desc-p "package" (x))
(declare-function package-desc-name "package" (x))

(defvar efrit-sandbox-eval--tool nil
  "The name of the tool whose form `efrit-sandbox-eval-form' is running.
Bound for the evaluation; nil outside one.  The inspector and the
run-time guards put it on the requests they make, so a prompt or a
denial reached from a run_ert or probe_command form names that tool,
not eval_sexp.")

(defun efrit-sandbox-eval--tool-name ()
  "The tool the running form belongs to: `efrit-sandbox-eval--tool', else eval_sexp."
  (or efrit-sandbox-eval--tool "eval_sexp"))

(defun efrit-sandbox-eval--guard-install (op orig &rest args)
  "Around package operation OP inside a sandboxed eval: refuse before anything downloads.
The denial names OP and the package and tells the model to ask the
user or to use run_program.  It is recorded as the eval's denial
\(`efrit-sandbox-eval--denied'), so a `condition-case' around the
install, use-package's for one, cannot carry on past it."
  (if (or (not efrit-sandbox-eval--active) efrit-sandbox-eval--in-guard)
      (apply orig args)
    (let* ((arg (car args))
           (what (cond ((null arg) nil)
                       ((symbolp arg) (symbol-name arg))
                       ((stringp arg) arg)
                       ((and (fboundp 'package-desc-p) (package-desc-p arg))
                        (symbol-name (package-desc-name arg)))
                       (t (format "%S" arg))))
           (why (format "the form reached `%s'%s at run time (through a macro or a reload the inspector could not see). A package operation freezes the user's Emacs and may prompt them from inside the eval. %s"
                        op (if what (format " for %s" what) "")
                        efrit-sandbox-eval-package-advice))
           (req (efrit-sandbox-request-create :cap 'elisp :target t :tool (efrit-sandbox-eval--tool-name) :detail why)))
      (efrit-log 'warn "sandbox: refused %s%s reached at run time inside %s" op
                 (if what (format " for %s" what) "") (efrit-sandbox-eval--tool-name))
      (setq efrit-sandbox-eval--denied req)
      (signal 'efrit-sandbox-denied (list req)))))

(defun efrit-eval-with-function (symbol definition body)
  "Call BODY (a thunk) with SYMBOL's function cell set to DEFINITION, then restore it.
What `cl-letf' on `(symbol-function SYMBOL)' expands to, done by the
sandbox: SYMBOL may not be one of efrit's own or any symbol the
inspector refuses, and the old definition comes back however BODY
ends.  The model's test fixtures need this (stub the function under
test's collaborator, run, compare); the general `fset' stays refused.
Named outside the `efrit-sandbox' prefix on purpose: the rewritten
form must pass the same walk as any other."
  (when (efrit-sandbox-eval--protected-p symbol)
    (signal 'efrit-sandbox-denied
            (list (efrit-sandbox-request-create
                   :cap 'elisp :target t :tool (efrit-sandbox-eval--tool-name)
                   :detail (format "`%s' may not be rebound from %s, not even for the extent of a cl-letf"
                                   symbol (efrit-sandbox-eval--tool-name))))))
  (let ((old (symbol-function symbol)))
    (unwind-protect
        (progn (fset symbol definition) (funcall body))
      (fset symbol old))))

(defun efrit-sandbox-eval--letf-binding-symbol (binding)
  "SYM when BINDING, from a `cl-letf', is ((symbol-function \='SYM) VALUE), else nil."
  (pcase binding
    (`((symbol-function (quote ,(and sym (pred symbolp)))) ,_value) sym)
    (`((symbol-function (function ,(and sym (pred symbolp)))) ,_value) sym)))

(defun efrit-sandbox-eval--letf-binding-p (binding)
  "Non-nil when BINDING, from a `cl-letf', is ((symbol-function \='SYM) VALUE) with SYM allowed.
Allowed: neither forbidden nor one of the primitives the sandbox's
checks are built on (`efrit-sandbox-eval--protected-symbols')."
  (let ((sym (efrit-sandbox-eval--letf-binding-symbol binding)))
    (and sym (not (efrit-sandbox-eval--protected-p sym)))))

(defun efrit-sandbox-eval--letf-protected (form)
  "The protected symbols FORM's `cl-letf' forms would rebind, for the refusal text.
Quoted data is not searched: the form is read before macroexpansion,
as `efrit-sandbox-eval--rewrite-letf' reads it."
  (let ((found nil))
    (cl-labels ((walk (f)
                  (when (and (consp f) (not (memq (car f) '(quote function))))
                    (when (and (eq (car f) 'cl-letf) (listp (cadr f)))
                      (dolist (binding (cadr f))
                        (let ((sym (efrit-sandbox-eval--letf-binding-symbol binding)))
                          (when (and sym (memq sym efrit-sandbox-eval--protected-symbols))
                            (cl-pushnew sym found)))))
                    (let ((rest f))
                      (while (consp rest)
                        (walk (pop rest)))))))
      (walk form))
    (nreverse found)))

(defun efrit-sandbox-eval--rewrite-letf (form)
  "FORM with each allowed `cl-letf' function binding turned into `efrit-eval-with-function'.
Done before macroexpansion, so the inspector never sees the `fset'
and `symbol-function' the macro would produce for them.  A `cl-letf'
with any other kind of binding (a place, a variable, a refused
symbol) is left for the macro and the walker to judge as before.
Quoted data is not rewritten."
  (cond
   ((not (consp form)) form)
   ((memq (car form) '(quote function)) form)
   ((and (eq (car form) 'cl-letf) (listp (cadr form)) (cadr form)
         (cl-every #'efrit-sandbox-eval--letf-binding-p (cadr form)))
    (let ((body (mapcar #'efrit-sandbox-eval--rewrite-letf (cddr form))))
      (dolist (binding (reverse (cadr form)))
        ;; binding = ((symbol-function 'SYM) VALUE)
        (let ((sym (cadr (cadr (car binding))))
              (value (efrit-sandbox-eval--rewrite-letf (cadr binding))))
          (setq body `((efrit-eval-with-function ',sym ,value (lambda () ,@body))))))
      (car body)))
   (t (let ((out nil) (rest form))
        (while (consp rest)
          (push (efrit-sandbox-eval--rewrite-letf (car rest)) out)
          (setq rest (cdr rest)))
        (let ((result (nreverse out)))
          (when rest (setcdr (last result) rest))
          result)))))

(defun efrit-sandbox-eval-inspect (form)
  "Return nil if FORM is acceptable, else a string saying why not.
Expands macros first so nothing hides behind a macro.  Two kinds of
refusal: symbols the sandbox never permits (its own machinery), and
symbols that freeze the user's Emacs (`efrit-sandbox-eval--blocking-symbols').
A `cl-letf' over the function cell of an ordinary symbol is allowed
\(`efrit-sandbox-eval--rewrite-letf'); `fset' itself is not, nor a
`cl-letf' over a primitive the sandbox's checks depend on
\(`efrit-sandbox-eval--protected-symbols')."
  (let* ((protected (efrit-sandbox-eval--letf-protected form))
         (form (efrit-sandbox-eval--rewrite-letf form))
         (expanded (condition-case err
                       (macroexpand-all form)
                     (error (list 'efrit-sandbox--unexpandable
                                  (error-message-string err)))))
         (acc (efrit-sandbox-eval--walk expanded (list nil)))
         (symbols (cl-remove-duplicates (car acc)))
         (compiled (memq efrit-sandbox-eval--compiled-literal symbols))
         (bad (cl-remove-if-not #'efrit-sandbox-eval--forbidden-p symbols))
         (blocking (cl-remove-if-not #'efrit-sandbox-eval--blocking-p symbols)))
    (cond
     (compiled
      "the form embeds a compiled-function object. A source form must be plain Lisp the sandbox can read: compiled code reaches the function and value cells through bytecode operations the sandbox cannot see. Write the code as a lambda or a defun, not a byte-code literal.")
     (protected
      (format "the form rebinds %s with cl-letf. The sandbox's own path and grant checks call %s; a form may call %s but may not redefine %s, not even for the extent of a cl-letf. Stub your own code's collaborators instead."
              (mapconcat (lambda (s) (format "`%s'" s)) protected ", ")
              (if (cdr protected) "them" "it")
              (if (cdr protected) "them" "it")
              (if (cdr protected) "them" "it")))
     (bad
      (format "the form references %s, which the sandbox never permits from %s. Use the dedicated tools instead: read_file, edit_file, run_program; load_project_file to load a project .el file; run_ert to run tests. Or ask the user."
              (mapconcat (lambda (s) (format "`%s'" s)) bad ", ")
              (efrit-sandbox-eval--tool-name)))
     (blocking
      (format "the form calls %s, which freezes the user's Emacs until it finishes and cannot be interrupted or timed out. %s"
              (mapconcat (lambda (s) (format "`%s'" s)) blocking ", ")
              (efrit-sandbox-eval--blocking-advice blocking))))))

;;; 2. Dynamic enforcement

(defvar efrit-sandbox-eval--active nil
  "Non-nil while a sandboxed eval is running (dynamic extent).")

(defvar efrit-sandbox-eval--in-guard nil
  "Non-nil while a guard runs its check (see the process guard).")

(defconst efrit-sandbox-eval--write-ops
  '(write-region delete-file rename-file copy-file make-directory
    delete-directory set-file-modes set-file-times add-name-to-file
    make-symbolic-link copy-directory set-file-acl set-file-selinux-context)
  "File-name-handler operations that modify the filesystem.")

(defconst efrit-sandbox-eval--exec-ops
  '(process-file start-file-process shell-command make-process)
  "Operations that run programs (the handler sees these for remote names).")

(defconst efrit-sandbox-eval--read-ops
  '(insert-file-contents file-attributes directory-files
    directory-files-and-attributes file-name-all-completions
    file-name-completion access-file file-system-info file-acl
    file-selinux-context)
  "Operations that reveal file *contents or listings*; need `read'.
Existence/type probes (file-exists-p, file-directory-p, file-symlink-p,
file-truename, file-readable-p, ...) are deliberately not gated: Emacs
calls them on every ancestor while resolving any path, they leak
almost nothing, and gating them makes `expand-file-name' on a path
outside the sandbox fail before the real operation is even attempted.

`load' is not gated either (it was until 2026-09-27).  Loading a
library is not the model reading the user's files: the file comes
from `load-path', which `efrit-sandbox-eval--exempt-p' exempts anyway.
Handling `load' ourselves was also harmful: the bare name was checked
against `default-directory' (a remote root made that a spurious
remote read), and a prompt raised from inside the loader wedged Emacs
until answered, after which the .elc open failed with \"Opening stdio
stream: Invalid argument\".")

(defun efrit-sandbox-eval--cache-directories ()
  "Directories Emacs libraries keep their own state in.
Reading them is the library's housekeeping, not the model reading the
user's data: `find-file-noselect' on an Org file loads the element
cache from `org-persist-directory' (2026-10-22: a clock edit asked
for `~/.cache/org-persist/')."
  (delq nil (list (bound-and-true-p org-persist-directory)
                  (ignore-errors (xdg-cache-home))
                  (and (boundp 'user-emacs-directory)
                       (expand-file-name "var" user-emacs-directory))
                  (and (boundp 'user-emacs-directory)
                       (expand-file-name "eln-cache" user-emacs-directory))
                  (and (boundp 'native-comp-eln-load-path) (car native-comp-eln-load-path)))))


(defun efrit-sandbox-eval--exempt-p (path)
  "Non-nil if PATH is Emacs's own: under `load-path', `data-directory'
or a library cache directory (`efrit-sandbox-eval--cache-directories').
Reading those is never the user's data; a `(require ...)' or
`find-library' must not prompt."
  (let ((path (expand-file-name path)))
    (or (and data-directory (string-prefix-p (file-name-as-directory data-directory) path))
        (cl-some (lambda (dir)
                   (and (stringp dir)
                        (string-prefix-p (file-name-as-directory (expand-file-name dir)) path)))
                 (append load-path (efrit-sandbox-eval--cache-directories))))))

(defcustom efrit-sandbox-eval-allow-emacs nil
  "When non-nil, an eval may start another Emacs after the usual prompt.
Off by default: another Emacs is never what a task needs; the one
case is testing a package in a clean `emacs -Q', and for that bind
this around the call.  Emacs's own native-compiler subprocesses are
recognised and allowed regardless."
  :type 'boolean
  :group 'efrit-sandbox)

(defconst efrit-sandbox-eval--native-comp-frames
  '(comp-trampoline-compile comp--trampoline-compile comp-run-async-workers
    comp--run-async-workers native-compile-async native--compile-async
    comp--native-compile native-compile comp-subr-trampoline-install
    comp--subr-trampoline-install comp-trampoline-search)
  "Functions on the stack when Emacs's native compiler is doing its own work.")

(defconst efrit-sandbox-eval--emacs-helper-frames
  '(jka-compr-call-process jka-compr-insert-file-contents jka-compr-write-region
    jka-compr-file-local-copy jka-compr-load
    epa-file-insert-file-contents epa-file-write-region epg--start
    tramp-sh-handle-file-local-copy tramp-sh-handle-insert-file-contents
    archive-extract archive-extract-by-stdout
    auto-compression-mode
    ;; packages that save alongside the file, through jka-compr
    undo-fu-session--save-impl undo-fu-session-save undo-fu-session--save-safe
    undo-fu-session--recover-impl undo-fu-session-recover undo-fu-session--recover-safe
    basic-save-buffer save-buffer
    ;; VC asking the backend about a file Emacs just visited or saved:
    ;; `git ls-files' under `vc-git-registered' (2026-10-19, from a
    ;; `save-buffer' in the form; the user: "could have been resolved
    ;; with VC mode").  VC is Emacs's; `efrit-vcs' routes the model's
    ;; own version-control work through it on purpose
    vc-git-registered vc-git--out-ok vc-git--call vc-git-command vc-git-state vc-git-root
    vc-registered vc-backend vc-state vc-refresh-state vc-find-file-hook vc-after-save
    vc-call-backend vc-responsible-backend vc-git-mode-line-string vc-mode-line
    after-find-file find-file-noselect find-file-noselect-1)
  "Frames of Emacs file machinery that spawns a helper on the user's behalf.
Visiting `notes.org.gz' runs `sh -c gzip -c -q' (jka-compr); a `.gpg'
file runs gpg; a remote file over TRAMP runs ssh.  Those are how Emacs
reads the file the model asked for, and the file itself already went
through the file-name handler and its grant.  Asking about the helper
told the user efrit wanted \"a shell decompress\".")

(defun efrit-sandbox-eval--emacs-helper-p ()
  "The Emacs file-machinery frame on the stack, or nil."
  (let ((frame nil))
    (mapbacktrace (lambda (_evald func _args _flags)
                    (when (and (not frame) (memq func efrit-sandbox-eval--emacs-helper-frames))
                      (setq frame func))))
    frame))

(defun efrit-sandbox-eval--native-comp-p (&optional command)
  "Non-nil when the current operation is Emacs's native compiler, not the model.
Calling any not-yet-compiled primitive-advised function makes Emacs
write a trampoline under `temporary-file-directory' and start a child
Emacs in batch mode to compile it (2026-10-05: a buffer_create turn
asked whether eval_sexp may \"run Emacs\").  That is Emacs
housekeeping: the stack holds a comp frame, and COMMAND, when given,
is this very Emacs in batch mode."
  (let ((comp-frame nil))
    (mapbacktrace (lambda (_evald func _args _flags)
                    (when (memq func efrit-sandbox-eval--native-comp-frames)
                      (setq comp-frame func))))
    (cond
     ;; The compiler's command line is unmistakable on its own: this
     ;; Emacs, -no-comp-spawn -Q --batch, loading an emacs-async-comp-*
     ;; (comp-run.el, a timer) or emacs-int-comp-* (comp.el `comp--final',
     ;; synchronous: trampolines, native-compile of a defun) file it
     ;; just wrote.  The frame test alone missed both
     ((and (listp command) (stringp (car command))
           (member "-no-comp-spawn" command)
           (member "--batch" command)
           (cl-some (lambda (a) (and (stringp a) (string-match-p "/emacs-\\(?:async\\|int\\)-comp-.*\\.el\\'" a))) command)
           (efrit-sandbox-eval--this-emacs-p (car command)))
      'comp-run-async-workers)
     ((and comp-frame
           (or (null command)
               (and (listp command) (stringp (car command))
                    (member "--batch" command)
                    (efrit-sandbox-eval--this-emacs-p (car command)))))
      comp-frame))))

(defun efrit-sandbox-eval--this-emacs-p (program)
  "Non-nil when PROGRAM is the running Emacs binary."
  (or (string-suffix-p "/Emacs" program)
      (string-match-p "/emacs\\(?:-[0-9.]+\\)?\\'" program)
      (equal (file-truename program)
             (file-truename (expand-file-name invocation-name invocation-directory)))))

(defun efrit-sandbox-eval--op-cap (op)
  "Capability OP needs, or nil for pure name manipulation
\(expand-file-name, file-name-directory, abbreviate-file-name, ...)."
  (cond ((memq op efrit-sandbox-eval--write-ops) 'write)
        ((memq op efrit-sandbox-eval--exec-ops) 'shell)
        ((memq op efrit-sandbox-eval--read-ops) 'read)
        (t nil)))

(defun efrit-sandbox-eval--op-paths (op args)
  "The file name arguments of OP in ARGS that need checking.
Only absolute names: a relative one is resolved by the operation
against `default-directory', and when that is a remote root (efrit
started from a TRAMP buffer) the check would touch the remote for a
local file.  The operation's own access to the resolved absolute
file comes back through this handler and is checked then."
  (cl-remove-if-not
   (lambda (p) (and (stringp p) (not (string-empty-p p)) (file-name-absolute-p p)))
   (pcase op
     ((or 'rename-file 'copy-file 'add-name-to-file 'make-symbolic-link 'copy-directory)
      (list (nth 0 args) (nth 1 args)))
     ((or 'write-region) (list (nth 2 args)))
     ((or 'process-file 'start-file-process 'shell-command) nil) ; capability only
     (_ (and (stringp (car args)) (list (car args)))))))

(defconst efrit-sandbox-eval--own-frame-prefixes '("efrit-" "ad-Advice-" "apply" "funcall" "eval" "mapbacktrace")
  "Frames that are the machinery, not the library that asked for a file.")

(defun efrit-sandbox-eval--asking-library ()
  "The function outside efrit and the primitives nearest the file access, or nil.
When a form calls `mailcap-mime-info' and the sandbox sees a stat of
`~/.mailcap', the user is told \"from mailcap-parse-mailcaps\": the
read is the library's, not the model's, and the prompt says so
\(2026-11-12)."
  (let ((found nil))
    (mapbacktrace (lambda (_evald func _args _flags)
                    (when (and (not found) (symbolp func) func)
                      (let ((name (symbol-name func)))
                        (unless (or (cl-some (lambda (p) (string-prefix-p p name))
                                             efrit-sandbox-eval--own-frame-prefixes)
                                    (memq func '(file-attributes file-exists-p file-readable-p
                                                 insert-file-contents file-has-changed-p
                                                 file-newer-than-file-p file-directory-p
                                                 file-truename expand-file-name
                                                 condition-case let let* progn if when unless
                                                 and or while save-excursion save-restriction
                                                 with-temp-buffer unwind-protect))
                                    (subrp (symbol-function func)))
                          (setq found func))))))
    found))

(defun efrit-sandbox-eval--access-detail (op &optional lib)
  "The prompt's detail for file OP: the operation, the library behind it,
and what the index says that library touches."
  (let ((lib (or lib (efrit-sandbox-eval--asking-library))))
    (if (not lib)
        (format "%s" op)
      (let ((profile (and (require 'efrit-emacs-index nil t)
                          (when-let* ((entry (efrit-emacs-index-entry-for-function lib)))
                            (efrit-emacs-index-describe entry t)))))
        (if (and profile (not (string-empty-p profile)))
            (format "%s, from %s (%s)" op lib profile)
          (format "%s, from %s" op lib))))))

(declare-function efrit-emacs-index-entry-for-function "efrit-emacs-index" (symbol))
(declare-function efrit-emacs-index-describe "efrit-emacs-index" (entry &optional short))
(defvar efrit-sandbox--asking-library)

(defun efrit-sandbox-eval--handler (op &rest args)
  "The file-name handler: check, then run the real OP."
  (let ((inhibit-file-name-handlers
         (cons #'efrit-sandbox-eval--handler
               (and (eq inhibit-file-name-operation op) inhibit-file-name-handlers)))
        (inhibit-file-name-operation op))
    (when (and efrit-sandbox-eval--active (not efrit-sandbox-eval--in-guard))
      (let ((cap (efrit-sandbox-eval--op-cap op))
            (efrit-sandbox-eval--in-guard t))
        (cond
         ((null cap) nil)
         ((eq cap 'shell)
          ;; the command line is not recoverable from the handler
          ;; arguments in general; ask for the blanket grant
          (efrit-sandbox-check 'shell t (efrit-sandbox-eval--tool-name) (format "%s" op)))
         ;; the native compiler writing its trampoline / eln: housekeeping
         ((efrit-sandbox-eval--native-comp-p) nil)
         (t
          ;; a read under `load-path' or a cache directory is Emacs's
          ;; own and skips the check, unless its name is on the deny
          ;; list: a secret kept under a broad `load-path' entry (a
          ;; dotfiles tree) is still a secret
          (let ((paths (cl-remove-if (lambda (p) (and (eq cap 'read)
                                                      (efrit-sandbox-eval--exempt-p p)
                                                      (not (efrit-sandbox--always-denied-name-p p))))
                                     (efrit-sandbox-eval--op-paths op args))))
            (when paths
              ;; who asked: the library frame above the access, for the
              ;; expected-request rules and the prompt
              (let ((efrit-sandbox--asking-library (efrit-sandbox-eval--asking-library)))
                (dolist (p paths)
                  (efrit-sandbox-check cap p (efrit-sandbox-eval--tool-name)
                                       (efrit-sandbox-eval--access-detail op efrit-sandbox--asking-library))))))))))
    ;; A remote operation was checked above as the remote name.  What
    ;; TRAMP then does to carry it out (a local temp copy, a
    ;; write-region into `temporary-file-directory') is the transport,
    ;; not the model touching the user's files: run it with the guard
    ;; off, or an allowed remote read asked for a write grant on /tmp
    ;; (2026-09-28).
    (if (and efrit-sandbox-eval--active
             (cl-some (lambda (p) (and (stringp p) (file-remote-p p)))
                      (efrit-sandbox-eval--op-paths op args)))
        (let ((efrit-sandbox-eval--in-guard t))
          (apply op args))
      (apply op args))))

(defconst efrit-sandbox-eval--handler-entry
  (cons "\\`.*\\'" #'efrit-sandbox-eval--handler))

;; A handler that matches every name is consulted for every
;; operation.  For the ones it does not gate it just calls the
;; primitive with itself inhibited, which is harmless for most, but
;; `load' is special: when a handler claims a file, the loader hands
;; the whole load to the handler and does not open the file itself.
;; Our pass-through then re-entered the loader with the handler still
;; present for the .elc and it failed with "Opening stdio stream:
;; Invalid argument" (2026-09-27, `(require 'repeat)').  The
;; `operations' property tells Emacs which operations a handler is
;; for, so `load' (and the pure name operations we never look at)
;; skip it entirely.
(put 'efrit-sandbox-eval--handler 'operations
     (append efrit-sandbox-eval--write-ops efrit-sandbox-eval--exec-ops
             efrit-sandbox-eval--read-ops
             ;; buffer-visiting ops the buffer guard relies on
             '(file-local-copy verify-visited-file-modtime set-visited-file-modtime)))

;; Process / network advice.  Installed once; only active inside a
;; sandboxed eval.
(defun efrit-sandbox-eval--process-argv (fn args)
  "The argv (PROGRAM ARG...) FN was called with, from ARGS, or nil.
`make-process' carries it in :command; `call-process' and
`process-file' as (PROGRAM INFILE DEST DISPLAY ARG...); `start-process'
and `start-file-process' as (NAME BUFFER PROGRAM ARG...);
`call-process-region' as (START END PROGRAM DELETE DEST DISPLAY ARG...).
Taking only the program lost the flags that identify Emacs's own
compiler subprocess (2026-10-15: \"again it's asking me to run Emacs\")."
  (let ((name (and (symbolp fn) fn)))
    (cond
     ((plist-get args :command) (plist-get args :command))
     ((memq name '(call-process process-file))
      (and (stringp (car args)) (cons (car args) (cl-remove-if-not #'stringp (nthcdr 4 args)))))
     ((memq name '(start-process start-file-process))
      (and (stringp (nth 2 args)) (cons (nth 2 args) (cl-remove-if-not #'stringp (nthcdr 3 args)))))
     ((eq name 'call-process-region)
      (and (stringp (nth 2 args)) (cons (nth 2 args) (cl-remove-if-not #'stringp (nthcdr 6 args)))))
     ((stringp (car args)) (list (car args)))
     (t nil))))

(defun efrit-sandbox-eval--guard-process-1 (name orig &rest args)
  "The process guard for primitive NAME (a symbol, or nil when unknown).
Advice receives ORIG as a function object, so NAME comes from the
per-primitive wrapper `efrit-sandbox-eval--install-advice' makes;
it decides how the argv is read out of ARGS."
  (when (and efrit-sandbox-eval--active (not efrit-sandbox-eval--in-guard))
    (let ((efrit-sandbox-eval--in-guard t))
      (let* ((command (efrit-sandbox-eval--process-argv name args))
             (line (cond
                    ;; the shell wrappers take the line itself; quoting
                    ;; it made "git status x" one command word and the
                    ;; prompt read "run x" (2026-10-19)
                    ((and (memq name '(shell-command shell-command-to-string async-shell-command))
                          (stringp (car args)))
                     (car args))
                    ((and (listp command) command (cl-every #'stringp command))
                     (mapconcat #'shell-quote-argument command " "))
                    ((stringp command) command)
                    (t t))))
        ;; a process with a known argv is checked like a shell line, so
        ;; a grant for "git" covers (call-process "git" ...) as well.
        ;; The detail names the primitive, so the prompt reads
        ;; "eval_sexp: call-process emacs ..." and not as if efrit
        ;; itself wanted to run something.
        (cond
         ((efrit-sandbox-eval--native-comp-p command)
          (efrit-log 'debug "sandbox: native compiler (%s) starts a batch Emacs; not the model's doing, allowed"
                     (efrit-sandbox-eval--native-comp-p command)))
         ;; jka-compr, epa, TRAMP, archive-mode reading a file for the
         ;; model: the file was checked; its helper process is Emacs's
         ((efrit-sandbox-eval--emacs-helper-p)
          (efrit-log 'debug "sandbox: %s runs %s for a file read/write; Emacs's doing, allowed"
                     (efrit-sandbox-eval--emacs-helper-p)
                     (if (stringp line) (truncate-string-to-width line 80 nil nil "…") "a process")))
         ;; The model starting another Emacs is never the right tool:
         ;; everything it needs is in this one.  Refused outright, no
         ;; prompt ("running an external emacs almost
         ;; never makes sense with efrit ... everything it needs should
         ;; be inside Emacs already").  Two ways to the prompt instead:
         ;; `efrit-sandbox-eval-allow-emacs', or the reviewer's
         ;; "emacs": "testing" vouch for this turn (turn state
         ;; :emacs-vouched, set by efrit-loop at the user's threshold).
         ((and (not efrit-sandbox-eval-allow-emacs)
               (not (efrit-sandbox--turn-get :emacs-vouched))
               (listp command) (stringp (car command))
               (efrit-sandbox-eval--this-emacs-p (car command)))
          (signal 'efrit-sandbox-denied
                  (list (format "%s must not start another Emacs (%s). Do the work in this Emacs: evaluate the form here, use the tools, or run a shell command that is not Emacs."
                                (efrit-sandbox-eval--tool-name)
                                (truncate-string-to-width (if (stringp line) line "process") 120 nil nil "…")))))
         ;; a shell line Emacs does natively (git status, cp, grep…)
         ;; from Lisp is refused the way shell_exec's is, with the
         ;; facility named; `git' included here, efrit-vcs and the
         ;; vcs_* tools exist for it (2026-10-19: an eval ran four
         ;; shell-command-to-string "git …" and asked the user)
         ((and efrit-sandbox-shell-refuse-emacs-equivalents
               (stringp line)
               (let ((efrit-sandbox-shell-emacs-equivalents
                      (cons '("git" . "vcs_status, vcs_diff, vcs_log, vcs_blame, vcs_stage, vcs_unstage, vcs_commit, vcs_push, or vc-* / efrit-vcs")
                            efrit-sandbox-shell-emacs-equivalents)))
                 (and (efrit-sandbox-shell-emacs-does-it-p line)
                      (not (efrit-sandbox--mentioned-shell-p line))
                      (progn
                        (efrit-log 'info "sandbox: eval subprocess refused, Emacs does it: %s" line)
                        (signal 'efrit-sandbox-denied
                                (list (efrit-sandbox-request-create
                                       :cap 'shell :target line :tool (efrit-sandbox-eval--tool-name)
                                       :detail (efrit-sandbox-shell-emacs-refusal line)))))))))
         (t
          (let* ((this-emacs (and (listp command) (stringp (car command))
                                  (efrit-sandbox-eval--this-emacs-p (car command))))
                 (why (and this-emacs (efrit-sandbox--turn-get :emacs-vouched)))
                 ;; an external Emacs the vouch or the option let
                 ;; through is asked about every time: the vouch
                 ;; buys the question, not a run under a `shell'
                 ;; default grant
                 (efrit-sandbox-shell-ask-every-time-lines
                  (if (and this-emacs (stringp line))
                      (cons line efrit-sandbox-shell-ask-every-time-lines)
                    efrit-sandbox-shell-ask-every-time-lines)))
            (efrit-sandbox-check 'shell line (efrit-sandbox-eval--tool-name)
                                 (format "subprocess via %s: %s%s"
                                         (or name "make-process")
                                         (if (stringp line) line "process")
                                         (if (stringp why) (format "\nreviewer: an external Emacs for testing: %s" why) "")))))))))
  ;; A nested advised call (call-process under shell-command-to-string)
  ;; runs with the guard suppressed: the outer check already passed.
  (let ((efrit-sandbox-eval--in-guard t))
    (apply orig args)))

(defun efrit-sandbox-eval--guard-network (orig &rest args)
  (when (and efrit-sandbox-eval--active (not efrit-sandbox-eval--in-guard))
    (let ((efrit-sandbox-eval--in-guard t))
      (efrit-sandbox-check 'net t (efrit-sandbox-eval--tool-name)
                           (format "%s" (or (plist-get args :host) "network")))))
  (let ((efrit-sandbox-eval--in-guard t))
    (apply orig args)))

;; Buffer guard.  A live buffer visiting a file outside the project
;; exposes that file's contents through buffer operations that resolve
;; no file name, so the file-name handler above never sees them.
;; `set-buffer' is the chokepoint `with-current-buffer' and
;; `save-current-buffer' expand to; the cross-buffer readers below take
;; another buffer without switching.  Only file-visiting out-of-project
;; buffers are checked: fileless buffers (`with-temp-buffer', output
;; buffers) are the model's own scratch space and must pass freely, or
;; every eval that formats output would prompt.
(defvar efrit-sandbox-eval--denied nil
  "The first request refused during the running eval, or nil.
Set by `efrit-sandbox-eval--note-denial'; the second refusal in one
eval is not asked about, the stored one is re-signalled.")

(defvar efrit-sandbox-eval--sweep-allowed nil
  "Non-nil once the user allowed a buffer-list walk in the running eval.")

(defvar efrit-sandbox-eval--loading nil
  "Non-nil during a `require' or `load' issued inside a sandboxed eval.
What runs then is Emacs and the user's configuration (the library's
top level, `with-eval-after-load' forms, `after-load-functions', mode
hooks), which switch through the user's buffers freely.  A
`(require 'repeat)' asked for a buffer grant on the user's own init
file that way (2026-09-28).  `load-in-progress' is not enough: the
after-load forms run once it is nil again.")

(defun efrit-sandbox-eval--guard-load (orig &rest args)
  "Around `require'/`load': mark the extent so the buffer guard stands down.
The file-name handler still checks any file the loaded code reads or
writes; only the buffer switches are Emacs's own."
  (if efrit-sandbox-eval--active
      (let ((efrit-sandbox-eval--loading t))
        (apply orig args))
    (apply orig args)))

(defun efrit-sandbox-eval--caller-summary ()
  "The Lisp functions on the stack between the eval and this guard, innermost first.
Advice and the guard's own frames are left out.  The prompt shows
this so the user can tell the model's own `with-current-buffer' from
one of their hooks walking the buffer list (2026-09-30: an eval that
only turned on `repeat-mode' asked for a remote YAML buffer the model
never named)."
  (let ((names nil) (n 0))
    (mapbacktrace
     (lambda (_evald func _args _flags)
       (when (and (symbolp func) (< n 8)
                  (not (memq func '(efrit-sandbox-eval--caller-summary efrit-sandbox-eval--check-buffer
                                    efrit-sandbox-eval--guard-set-buffer efrit-sandbox-eval--guard-read-buffer
                                    mapbacktrace apply funcall set-buffer save-current-buffer
                                    eval efrit-sandbox-eval-form)))
                  (not (string-prefix-p "efrit-" (symbol-name func)))
                  (not (string-match-p "\\`\\(?:ad-\\|advice-\\|#\\)" (symbol-name func))))
         (cl-incf n)
         (push (symbol-name func) names))))
    (mapconcat #'identity (nreverse names) " < ")))

(defun efrit-sandbox-eval--switched-by-efrit-p ()
  "Non-nil when the innermost Lisp caller of this buffer switch is efrit's own code.
`efrit-agent-buffers' walks the buffer list with `with-current-buffer'
to test the major mode; a form that only called it was asked to grant
the user's most recent file buffer
The model chose the function, not the buffer;
efrit's functions switch into buffers to look, and the file-name
handler still guards what they read.  Only efrit's frames count: a
`with-current-buffer' written in the form is still the model's."
  ;; Walk outward from the switch to the eval's own frame.  Any named
  ;; efrit function met on the way (not the sandbox's and not the
  ;; eval machinery's) made the switch.  Interpreted code shows `let',
  ;; `progn' and lambdas as frames, so the nearest named frame is not
  ;; enough; a lambda the model wrote is anonymous and counts for
  ;; nothing, which is the point.
  (let ((found nil) (done nil))
    (mapbacktrace
     (lambda (_evald func _args _flags)
       (unless done
         (when (symbolp func)
           (cond
            ((memq func '(eval efrit-sandbox-eval-form efrit-tools-eval-sexp efrit-tools--eval-with-context
                          efrit-tools--call-with-input-blocked))
             (setq done t))
            ((and (string-prefix-p "efrit-" (symbol-name func))
                  (not (string-prefix-p "efrit-sandbox-eval--" (symbol-name func))))
             (setq found t done t)))))))
    found))

(defun efrit-sandbox-eval--efrit-callers ()
  "The efrit functions on the stack between the eval and this guard, innermost first.
A string of names joined with \" < \", or \"\" when the form called the
guarded function itself.  For the text of a refusal: the form names a
command of efrit, and the refusal says which function of efrit reached
the guarded one.  The sandbox's own frames are left out.  The walk
stops at the frames that start an eval, the same frames as in
`efrit-sandbox-eval--switched-by-efrit-p'."
  (let ((names nil) (done nil))
    (mapbacktrace
     (lambda (_evald func _args _flags)
       (when (and (not done) (symbolp func))
         (cond
          ((memq func '(eval efrit-sandbox-eval-form efrit-tools-eval-sexp
                        efrit-tools--eval-with-context efrit-tools--call-with-input-blocked))
           (setq done t))
          ((and (< (length names) 8)
                (string-prefix-p "efrit-" (symbol-name func))
                (not (string-prefix-p "efrit-sandbox-eval--" (symbol-name func))))
           (push (symbol-name func) names))))))
    (mapconcat #'identity (nreverse names) " < ")))

(defun efrit-sandbox-eval--emacs-file-hooks-p ()
  "Non-nil when a buffer switch happens inside Emacs's own hook machinery.
`save-buffer' and `find-file-noselect' run the user's hooks
\(`after-save-hook', `find-file-hook', mode hooks), which walk the
buffer list or update other buffers; a form that saved one file was
asked for the user's unrelated buffer that way (2026-10-19).  Any
hook run is the same: `run-mode-hooks' from `(eshell-mode)' in a temp
buffer ran a global minor mode's hook that touched ten file buffers
\(2026-10-22).  `run-hooks' and kin are the chokepoint; the model's
own code never calls them."
  (let ((found nil))
    (mapbacktrace (lambda (_evald func _args _flags)
                    (when (and (not found)
                               (memq func '(basic-save-buffer save-buffer save-some-buffers
                                            find-file-noselect find-file-noselect-1 after-find-file
                                            normal-mode set-auto-mode revert-buffer
                                            run-mode-hooks run-hooks run-hook-with-args
                                            run-hook-with-args-until-success run-hook-with-args-until-failure
                                            run-hook-wrapped
                                            ;; the bell and its flash walk the echo area and
                                            ;; minibuffer buffers; (ding) in a form asked for
                                            ;; the user's file buffers (2026-10-22)
                                            ding pulse-faces pulse-momentary-highlight-region
                                            flash-echo-area-bell-function flash-face-bell-function
                                            redisplay force-mode-line-update
                                            ;; redisplay enters each window's buffer itself
                                            ;; before it runs `pre-redisplay-functions', and
                                            ;; a timer's function is applied, not hooked:
                                            ;; neither reaches `run-hooks'.  The wait advice
                                            ;; (`efrit-sandbox-eval--guard-wait') stands the
                                            ;; guards down during the form's own waits; this
                                            ;; covers a wait that advice does not wrap
                                            ;; (2026-12-09: a two-hour lock from a user hook
                                            ;; entering a TRAMP buffer during `sleep-for')
                                            redisplay--pre-redisplay-functions timer-event-handler)))
                      (setq found func))))
    found))

(defconst efrit-sandbox-eval--custom-apply-functions
  '(custom-theme-recalc-variable custom-set-minor-mode)
  "Custom functions that apply a saved setting by calling its `:set' function.
`enable-theme' ends by re-enabling the `user' theme, which runs them
for every variable the user customized.")

(defun efrit-sandbox-eval--emacs-buffer-walk-p ()
  "Non-nil when a buffer switch is a walk Emacs makes to apply a mode or a setting.
Two sources, both Emacs's design, neither the form's choice of buffer:
a globalized minor mode visits every buffer to turn its local mode
on or off, and Custom applies saved settings through their `:set'
functions (`efrit-sandbox-eval--custom-apply-functions'), which for a
globalized minor mode is that walk.  `(enable-theme \\='ujelly)'
asked three times for a remote buffer the model never named
\(2026-11-13).  Returns the function that made the walk."
  (let ((found nil))
    (mapbacktrace (lambda (_evald func _args _flags)
                    (when (and (not found) (symbolp func)
                               (or (get func 'globalized-minor-mode)
                                   (memq func efrit-sandbox-eval--custom-apply-functions)))
                      (setq found func))))
    found))

(defun efrit-sandbox-eval--check-buffer (buffer-or-name op)
  "Check BUFFER-OR-NAME for the `buffer' capability if it visits a file.
OP names the operation for the prompt.  Fileless or missing buffers
pass; efrit's buffer check applies the target/in-project exemptions;
a switch made inside one of efrit's own functions passes
\(`efrit-sandbox-eval--switched-by-efrit-p')."
  (let ((buffer (and buffer-or-name (get-buffer buffer-or-name))))
    (when (and buffer
               (not load-in-progress)
               (not efrit-sandbox-eval--loading)
               (buffer-local-value 'buffer-file-name buffer)
               (not (efrit-sandbox-buffer-allowed-p buffer))
               (not (efrit-sandbox-eval--switched-by-efrit-p))
               (not (efrit-sandbox-eval--emacs-file-hooks-p))
               (not (efrit-sandbox-eval--emacs-buffer-walk-p))
               (not efrit-sandbox-eval--sweep-allowed))
      (let* ((callers (efrit-sandbox-eval--caller-summary))
             ;; a form walking `buffer-list' meets every out-of-project
             ;; buffer in turn; asking per buffer is useless (the user
             ;; cannot say yes to the sweep).  Say how many there are
             ;; and ask once; `o'/`s' then covers them all this eval
             (others (cl-remove-if-not
                      (lambda (b) (and (not (eq b buffer))
                                       (buffer-local-value 'buffer-file-name b)
                                       (not (efrit-sandbox-buffer-allowed-p b))))
                      (buffer-list)))
             (sweep (and others (efrit-sandbox-eval--sweep-p callers))))
        (efrit-log 'info "sandbox: %s on buffer %s from: %s" op (buffer-name buffer) callers)
        (cond
         ;; A sweep that reaches REMOTE buffers is refused, not asked:
         ;; the user's rule is local buffers first, remote ones by
         ;; name, one at a time and only when very likely useful
         ;; (2026-10-20: a search-forward over (buffer-list) entered
         ;; seven TRAMP buffers and asked).  The result names the way.
         ((and sweep
               (cl-some (lambda (b) (file-remote-p (buffer-local-value 'buffer-file-name b)))
                        (cons buffer others)))
          (let ((remote (cl-count-if (lambda (b) (file-remote-p (buffer-local-value 'buffer-file-name b)))
                                     (cons buffer others))))
            (signal 'efrit-sandbox-denied
                    (list (efrit-sandbox-request-create
                           :cap 'buffer :target (efrit-sandbox-buffer-target buffer) :tool (efrit-sandbox-eval--tool-name)
                           :detail (format "a walk over the buffer list that enters %d remote (TRAMP) buffer(s); refused without asking. Use buffer_list (remote buffers are flagged), consider local buffers first, then name one remote buffer with buffer_scan buffer=NAME or read_buffer and ask the user before reading it" remote))))))
         ((not sweep)
          (efrit-sandbox-check-buffer buffer (efrit-sandbox-eval--tool-name)
                                      (format "%s on %s, called from: %s" op (buffer-name buffer)
                                              (if (string-empty-p callers) "the form itself" callers))))
         (t
          (efrit-sandbox-check-buffer buffer (efrit-sandbox-eval--tool-name)
                                      (format "%s on %s and %d more file buffer(s) outside the project (a walk over the buffer list; one answer covers the walk)%s"
                                              op (buffer-name buffer) (length others)
                                              (if (string-empty-p callers) "" (format ", called from: %s" callers))))
          ;; allowed: the rest of the walk passes for this eval
          (setq efrit-sandbox-eval--sweep-allowed t)))))))

(defun efrit-sandbox-eval--sweep-p (callers)
  "Non-nil when the switch comes straight from the form: no named function between.
CALLERS is the caller summary.  Every entry a special form, a macro
or a sequence function means the model's own loop made the switch;
a named function (`efrit-agent-buffers', `ibuffer-update') would be
that function's business."
  (cl-every (lambda (name)
              (let ((sym (intern-soft name)))
                (or (null sym) (special-form-p sym) (macrop sym)
                    (memq sym '(mapc mapcar mapcan seq-do seq-filter seq-map cl-loop funcall apply)))))
            (split-string callers " < " t)))

(defun efrit-sandbox-eval--guard-set-buffer (orig &rest args)
  (when (and efrit-sandbox-eval--active (not efrit-sandbox-eval--in-guard))
    (let ((efrit-sandbox-eval--in-guard t))
      (efrit-sandbox-eval--check-buffer (car args) 'set-buffer)))
  (apply orig args))

(defun efrit-sandbox-eval--guard-read-buffer (orig &rest args)
  "Guard readers whose *source* buffer is another buffer.
For `insert-buffer'/`insert-buffer-substring*' the source is the first
argument; for `replace-buffer-contents' too; `buffer-swap-text' swaps
the current buffer with its argument, so both must be allowed, but the
current buffer is where eval already runs."
  (when (and efrit-sandbox-eval--active (not efrit-sandbox-eval--in-guard))
    (let ((efrit-sandbox-eval--in-guard t))
      (efrit-sandbox-eval--check-buffer (car args) 'read-buffer)))
  (apply orig args))

;; Function- and value-cell writers.  The static walk refuses `fset',
;; `set', `advice-add' and the rest by name, but a form reaches them
;; through a computed name the walk cannot see -- `(funcall (read
;; "fset") ...)', `(funcall (intern (concat "fs" "et")) ...)' -- and so
;; could redefine `efrit-sandbox-check' to `ignore' or clear
;; `efrit-sandbox-enabled', turning every later check off.  Interpreted
;; code reaches each of these through the symbol's function cell, so
;; advice on the symbol fires however the name was spelled.  (Compiled
;; code uses the `Bset'/`Bfset' bytecode ops instead, which call the C
;; primitives directly; that is why the walk refuses compiled-function
;; literals and the `byte-compile'/`make-byte-code' family.)
(defconst efrit-sandbox-eval--redefine-fns
  '(fset defalias set set-default defvaralias makunbound fmakunbound)
  "Cell writers advised to refuse a forbidden target during an eval.
Each takes the symbol it writes as its first argument.
`set-default-toplevel-value' is added at install time when it exists.")

(defconst efrit-sandbox-eval--advice-fns
  '(advice-add advice-remove advice--add-function add-function remove-function)
  "Advice installers refused outright during an eval.
Advising any function -- the sandbox's own checks, a file primitive,
`set-buffer' -- defeats the guards, and the model never needs to from
eval_sexp: `cl-letf' over a function cell is the supported way to stub
one for a fixture, and it goes through `efrit-eval-with-function'.")

(defun efrit-sandbox-eval--guard-redefine (name orig &rest args)
  "Around a cell writer NAME: refuse to write a forbidden or protected symbol during an eval.
ARGS is the writer's own argument list; its first element is the
symbol being defined or set.  `defvaralias' also names a base
variable second, so both are checked."
  (when (and efrit-sandbox-eval--active (not efrit-sandbox-eval--in-guard))
    (let ((targets (if (eq name 'defvaralias)
                       (list (car args) (cadr args))
                     (list (car args)))))
      (dolist (sym targets)
        (when (efrit-sandbox-eval--protected-p sym)
          (let ((req (efrit-sandbox-request-create
                      :cap 'elisp :target t :tool (efrit-sandbox-eval--tool-name)
                      :detail (format "the form reached `%s' for `%s' at run time (through a computed name the inspector could not see). That symbol is the sandbox's own machinery, or a primitive its checks are built on, and may not be redefined from %s."
                                      name sym (efrit-sandbox-eval--tool-name)))))
            (efrit-log 'warn "sandbox: refused %s of `%s' inside %s" name sym (efrit-sandbox-eval--tool-name))
            (setq efrit-sandbox-eval--denied req)
            (signal 'efrit-sandbox-denied (list req)))))))
  (apply orig args))

;;;; Waits: the guards stand down while the form sleeps

(defconst efrit-sandbox-eval--wait-fns
  '(sleep-for sit-for accept-process-output read-event read-char redisplay)
  "Primitives that pause the form and run Emacs meanwhile.
While they wait, timers, process filters and redisplay hooks run on
the eval's dynamic extent; none of that is the form's code.")

(defun efrit-sandbox-eval--guard-wait (orig &rest args)
  "Around a wait primitive inside an eval: the guards are off for its duration.
`efrit-sandbox-eval--active' is let-bound around the whole form, so an
idle timer or a pre-redisplay hook that fired during the form's
`sleep-for' was judged as the model: a hook of the user's own entered
a remote TRAMP buffer, the buffer guard raised a request for it, the
prompt opened from inside redisplay, and Emacs locked for two hours
\.  What the form itself scheduled to run
during its wait, a timer, carries its own guard
\(`efrit-sandbox-eval--guard-timer-activate'), so standing down here
loses nothing."
  (if efrit-sandbox-eval--active
      (let ((efrit-sandbox-eval--active nil))
        (apply orig args))
    (apply orig args)))

;;;; Timers the form schedules keep the guards

(defvar efrit-sandbox-eval--in-timer nil
  "Non-nil while a timer function a sandboxed eval scheduled is running.")

(defvar efrit-sandbox-eval--guarded-timer-functions (make-hash-table :test 'eq :weakness 'key)
  "The wrapped timer functions, so a re-activated repeating timer is not wrapped twice.")

(defun efrit-sandbox-eval--refuse-prompt-in-timer (orig req)
  "Around `efrit-sandbox--ask-without-clock': inside a form's timer, refuse REQ, never ask.
A timer fires from inside whatever Emacs is doing at the time, a
redisplay or another command's wait; a menu opened from there is the
lock-up the wait guard exists to prevent.  The form asks for what its
timer needs before it schedules the timer, or the request is refused.
On the core path, not the prompt policy: that is consulted by the UI
prompt only, and a request function bound to something else would
still be asked."
  (if efrit-sandbox-eval--in-timer
      (progn
        (efrit-log 'info "sandbox: %s requested from a timer the eval scheduled; refused, a timer never prompts"
                   (efrit-sandbox-request-cap req))
        nil)
    (funcall orig req)))

(unless (advice-member-p #'efrit-sandbox-eval--refuse-prompt-in-timer 'efrit-sandbox--ask-without-clock)
  (advice-add 'efrit-sandbox--ask-without-clock :around #'efrit-sandbox-eval--refuse-prompt-in-timer))

(defun efrit-sandbox-eval--guarded-timer-function (function)
  "FUNCTION wrapped to run under the eval guards when its timer fires.
The handler entry is put on `file-name-handler-alist' for the call
when no eval holds it there, and taken off again after.  The eval's
denial record is shared while the eval is still running (the timer
fired during the form's own wait), so the eval ends with the denial;
a timer that fires after the eval returned keeps its own."
  (let ((wrapped
         (lambda (&rest args)
           (let ((efrit-sandbox-eval--active t)
                 (efrit-sandbox-eval--in-timer t)
                 (installed (memq efrit-sandbox-eval--handler-entry file-name-handler-alist)))
             (unless installed
               (push efrit-sandbox-eval--handler-entry file-name-handler-alist))
             (unwind-protect
                 (if (> efrit-sandbox-eval--nesting 0)
                     (apply function args)
                   (let ((efrit-sandbox-eval--denied nil)
                         (efrit-sandbox-eval--sweep-allowed nil))
                     (apply function args)))
               (unless installed
                 (setq file-name-handler-alist
                       (delq efrit-sandbox-eval--handler-entry file-name-handler-alist))))))))
    (puthash wrapped t efrit-sandbox-eval--guarded-timer-functions)
    wrapped))

(defun efrit-sandbox-eval--timer-is-the-forms-p ()
  "Non-nil when a timer being activated now was scheduled by the form's own code.
Not the form's: a library initializing under a `require' the form
issued, Emacs's own hook machinery and redisplay, efrit's own
functions, and the sandbox's checks themselves.  A timer scheduled by
a timer the form scheduled is the form's again, whatever is on the
stack."
  (and efrit-sandbox-eval--active
       (not efrit-sandbox-eval--in-guard)
       (or efrit-sandbox-eval--in-timer
           (and (not efrit-sandbox-eval--loading)
                (not (efrit-sandbox-eval--emacs-file-hooks-p))
                (not (efrit-sandbox-eval--switched-by-efrit-p))))))

(defun efrit-sandbox-eval--guard-timer-activate (orig timer &rest args)
  "Around `timer-activate' and `timer-activate-when-idle': wrap the form's TIMER function.
The wrapped function runs under the guards whenever TIMER fires, so
`(run-at-time 0 nil (lambda () (write-region ...)))' followed by a
`sleep-for' is checked like the write itself, as is the same timer
firing after the eval returned.  Note that `cancel-function-timers'
no longer finds such a timer by its original function; `cancel-timer'
on the timer object does."
  (when (and (efrit-sandbox-eval--timer-is-the-forms-p)
             (timerp timer)
             (functionp (timer--function timer))
             (not (gethash (timer--function timer) efrit-sandbox-eval--guarded-timer-functions)))
    (efrit-log 'debug "sandbox: timer scheduled by the eval runs under the guards (%S)"
               (timer--function timer))
    (setf (timer--function timer)
          (efrit-sandbox-eval--guarded-timer-function (timer--function timer))))
  (apply orig timer args))

(defun efrit-sandbox-eval--guard-advice (name orig &rest args)
  "Around an advice installer NAME: refuse it during an eval.
Advising any function from eval_sexp can defeat the sandbox; stubbing
for a fixture goes through `cl-letf' instead.  A library loaded by a
`require'/`load' the form issued may set up its own advice as it
initializes (`efrit-sandbox-eval--loading'); that is Emacs's doing, and
`efrit-sandbox-eval--guard-redefine' still refuses the `fset' of a
forbidden symbol `advice-add' does internally."
  (when (and efrit-sandbox-eval--active (not efrit-sandbox-eval--in-guard)
             (not efrit-sandbox-eval--loading))
    (let* ((callers (efrit-sandbox-eval--efrit-callers))
           (through (if (string-empty-p callers)
                        ""
                      (format ", through %s (efrit's functions, innermost first)" callers)))
           (req (efrit-sandbox-request-create
                 :cap 'elisp :target t :tool (efrit-sandbox-eval--tool-name)
                 :detail (format "the form reached `%s' at run time%s. %s may not install advice: it can turn off the sandbox's own checks. To stub a function for a test, use `cl-letf' on its `symbol-function', which the sandbox allows for ordinary symbols."
                                 name through (efrit-sandbox-eval--tool-name)))))
      (efrit-log 'warn "sandbox: refused %s inside %s%s" name (efrit-sandbox-eval--tool-name) through)
      (setq efrit-sandbox-eval--denied req)
      (signal 'efrit-sandbox-denied (list req))))
  (apply orig args))

(defconst efrit-sandbox-eval--process-fns
  '(make-process call-process call-process-region start-process
    shell-command shell-command-to-string async-shell-command
    process-lines start-file-process process-file))

(defconst efrit-sandbox-eval--read-buffer-fns
  '(insert-buffer insert-buffer-substring insert-buffer-substring-no-properties
    replace-buffer-contents buffer-swap-text)
  "Readers/mutators that take another buffer without switching to it.")

(defun efrit-sandbox-eval--install-advice ()
  (dolist (fn efrit-sandbox-eval--process-fns)
    ;; one named wrapper per primitive, so the guard knows which argv
    ;; shape it is looking at (advice gets the function, not the name)
    (let ((wrapper (intern (format "efrit-sandbox-eval--guard-%s" fn))))
      (unless (fboundp wrapper)
        (fset wrapper
              (lambda (orig &rest args) (apply #'efrit-sandbox-eval--guard-process-1 fn orig args)))
        (put wrapper 'function-documentation
             (format "The eval sandbox's process guard around `%s'." fn)))
      (unless (advice-member-p wrapper fn)
        (advice-add fn :around wrapper))))
  (dolist (fn '(make-network-process open-network-stream url-retrieve
                url-retrieve-synchronously))
    (unless (advice-member-p #'efrit-sandbox-eval--guard-network fn)
      (advice-add fn :around #'efrit-sandbox-eval--guard-network)))
  (unless (advice-member-p #'efrit-sandbox-eval--guard-set-buffer 'set-buffer)
    (advice-add 'set-buffer :around #'efrit-sandbox-eval--guard-set-buffer))
  (dolist (fn '(require load))
    (unless (advice-member-p #'efrit-sandbox-eval--guard-load fn)
      (advice-add fn :around #'efrit-sandbox-eval--guard-load)))
  (dolist (fn efrit-sandbox-eval--install-fns)
    ;; one named wrapper per operation, so the denial can name it
    (let ((wrapper (intern (format "efrit-sandbox-eval--guard-%s" fn))))
      (unless (fboundp wrapper)
        (fset wrapper (lambda (orig &rest args) (apply #'efrit-sandbox-eval--guard-install fn orig args)))
        (put wrapper 'function-documentation
             (format "The eval sandbox's package guard around `%s'." fn)))
      (unless (advice-member-p wrapper fn)
        (advice-add fn :around wrapper))))
  (dolist (fn efrit-sandbox-eval--read-buffer-fns)
    (unless (advice-member-p #'efrit-sandbox-eval--guard-read-buffer fn)
      (advice-add fn :around #'efrit-sandbox-eval--guard-read-buffer)))
  ;; Cell writers: one named wrapper per primitive so the denial can
  ;; name it.  `set-default-toplevel-value' only on Emacs that has it.
  (dolist (fn (append efrit-sandbox-eval--redefine-fns
                      (and (fboundp 'set-default-toplevel-value)
                           '(set-default-toplevel-value))))
    (let ((wrapper (intern (format "efrit-sandbox-eval--guard-redefine-%s" fn))))
      (unless (fboundp wrapper)
        (fset wrapper (lambda (orig &rest args) (apply #'efrit-sandbox-eval--guard-redefine fn orig args)))
        (put wrapper 'function-documentation
             (format "The eval sandbox's cell-writer guard around `%s'." fn)))
      (unless (advice-member-p wrapper fn)
        (advice-add fn :around wrapper))))
  (dolist (fn efrit-sandbox-eval--advice-fns)
    (let ((wrapper (intern (format "efrit-sandbox-eval--guard-advice-%s" fn))))
      (unless (fboundp wrapper)
        (fset wrapper (lambda (orig &rest args) (apply #'efrit-sandbox-eval--guard-advice fn orig args)))
        (put wrapper 'function-documentation
             (format "The eval sandbox's advice-installer guard around `%s'." fn)))
      (unless (advice-member-p wrapper fn)
        (advice-add fn :around wrapper))))
  (dolist (fn efrit-sandbox-eval--wait-fns)
    (unless (advice-member-p #'efrit-sandbox-eval--guard-wait fn)
      (advice-add fn :around #'efrit-sandbox-eval--guard-wait)))
  (dolist (fn '(timer-activate timer-activate-when-idle))
    (unless (advice-member-p #'efrit-sandbox-eval--guard-timer-activate fn)
      (advice-add fn :around #'efrit-sandbox-eval--guard-timer-activate))))

(defcustom efrit-sandbox-eval-detail-max-chars 1200
  "Longest form shown in the sandbox prompt; longer ones are cut with a note."
  :type 'integer
  :group 'efrit-sandbox)

(defun efrit-sandbox-eval--form-text (form)
  "FORM pretty-printed, whole: what the prompt's edit and details views show."
  (condition-case nil
      (string-trim-right (pp-to-string form))
    (error (format "%S" form))))

(defun efrit-sandbox-eval--describe-form (text)
  "TEXT, a form's `efrit-sandbox-eval--form-text', cut to a readable size.
Returns TEXT itself when it fits `efrit-sandbox-eval-detail-max-chars',
else its head with a note that says how much is missing.  The request's
detail is this cut text (the denial the model reads carries it, so a
huge form is not echoed back); the whole TEXT is the request's input."
  (if (> (length text) efrit-sandbox-eval-detail-max-chars)
      (concat (substring text 0 efrit-sandbox-eval-detail-max-chars)
              (format "\n… [%d more chars]" (- (length text) efrit-sandbox-eval-detail-max-chars)))
    text))

(defvar efrit-sandbox-eval--nesting 0
  "How many `efrit-sandbox-eval-form' calls are active; the handler entry
stays on `file-name-handler-alist' until the outermost returns.")

(defun efrit-sandbox-eval-form (form &optional evaluator tool)
  "Evaluate FORM under the sandbox; return its value.
Requires the `elisp' capability, refuses forms the static inspection
rejects (signalling `efrit-sandbox-denied' with a request whose
detail explains), and runs FORM with the file-name handler and
process advice active.  EVALUATOR, if given, is called with FORM
instead of `eval' (the caller's timeout/input-blocking wrapper).
TOOL (default \"eval_sexp\") names the tool the user approves at the
prompt; an edited form comes back under the same name
\(`efrit-sandbox-take-edited-input'), and the guards that fire while
FORM runs make their requests under it (`efrit-sandbox-eval--tool')."
  (let* ((tool (or tool "eval_sexp"))
         (efrit-sandbox-eval--tool tool))
    ;; The detail is the form itself: that is what the user is deciding
    ;; about.  Pretty-printed and capped so a huge form stays readable;
    ;; the whole text rides on the request for the prompt's edit and
    ;; details views when the cap cut it.
    (let* ((text (efrit-sandbox-eval--form-text form))
           (detail (efrit-sandbox-eval--describe-form text)))
      (efrit-sandbox-check 'elisp t tool detail (unless (eq detail text) text)))
    ;; the user may have rewritten the form at the prompt: the prompt
    ;; stored it under the request's tool, so the same name reads it
    (when-let* ((edited (efrit-sandbox-take-edited-input tool)))
      (efrit-log 'info "%s: evaluating the user's edited form instead of the model's" tool)
      (setq form (car (read-from-string edited))))
    (when-let* ((why (efrit-sandbox-eval-inspect form)))
      (efrit-log 'warn "sandbox: refused eval form: %s" why)
      (signal 'efrit-sandbox-denied
              (list (efrit-sandbox-request-create :cap 'elisp :target t :tool tool
                                                  :detail why))))
    ;; what passed inspection is what runs: the cl-letf rewrite included
    (setq form (efrit-sandbox-eval--rewrite-letf form))
    (efrit-sandbox-eval--install-advice)
    ;; efrit's handler entry goes onto the GLOBAL alist for the eval's
    ;; duration, not into a `let' binding: a library that registers
    ;; handlers while the form runs (tramp, autoloaded by the first
    ;; remote path it meets) would register into the binding and lose
    ;; them when it ends; tramp then stayed loaded with no handler and
    ;; every remote path read as local (2026-10-20, found by a test that
    ;; passed alone and failed after a sweep test).
    (cl-incf efrit-sandbox-eval--nesting)
    (unwind-protect
        (let ((efrit-sandbox-eval--active t)
              (efrit-sandbox-eval--denied nil)
              (efrit-sandbox-eval--sweep-allowed nil))
          (unless (memq efrit-sandbox-eval--handler-entry file-name-handler-alist)
            (push efrit-sandbox-eval--handler-entry file-name-handler-alist))
          (prog1 (if evaluator (funcall evaluator form) (eval form t))
            ;; The form caught the denial (`ignore-errors', a `condition-case'
            ;; on `error', a hook runner) and went on.  The user's no is
            ;; final: the eval fails with it, whatever the form returned
            ;; (2026-10-19: a save hook's `git ls-files' was refused, the
            ;; form carried on and asked for a second buffer, then hung).
            (when efrit-sandbox-eval--denied
              (signal 'efrit-sandbox-denied (list efrit-sandbox-eval--denied)))))
      ;; nested evals (a tool run from a form) share the one entry; the
      ;; outermost removes it
      (cl-decf efrit-sandbox-eval--nesting)
      (when (<= efrit-sandbox-eval--nesting 0)
        (setq efrit-sandbox-eval--nesting 0)
        (setq file-name-handler-alist (delq efrit-sandbox-eval--handler-entry file-name-handler-alist))))))


(defun efrit-sandbox-eval--note-denial (orig &rest args)
  "Around `efrit-sandbox-check' and `efrit-sandbox-check-buffer' inside an eval.
Remembers a denial so `efrit-sandbox-eval-form' can re-raise it, and
refuses further requests of the same eval without a prompt once one
was denied: the user already said no to this form."
  (if (not efrit-sandbox-eval--active)
      (apply orig args)
    (when efrit-sandbox-eval--denied
      (efrit-log 'info "sandbox: a request of this eval was already refused; refusing %s without asking" (car args))
      (signal 'efrit-sandbox-denied (list efrit-sandbox-eval--denied)))
    (condition-case err
        (apply orig args)
      (efrit-sandbox-denied
       (setq efrit-sandbox-eval--denied (cadr err))
       (signal (car err) (cdr err))))))

(dolist (fn '(efrit-sandbox-check efrit-sandbox-check-buffer))
  (unless (advice-member-p #'efrit-sandbox-eval--note-denial fn)
    (advice-add fn :around #'efrit-sandbox-eval--note-denial)))

(provide 'efrit-sandbox-eval)

;;; efrit-sandbox-eval.el ends here
