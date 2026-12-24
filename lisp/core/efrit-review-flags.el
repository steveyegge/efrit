;;; efrit-review-flags.el --- What a proposed Lisp change does, for the reviewer -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, lisp

;;; Commentary:

;; The reviewer sees a tool call as JSON.  For an edit to an Emacs Lisp
;; file, or an eval, the JSON says little about what the change DOES:
;; whether it rebinds a global key, adds advice to a core function,
;; points a `use-package' `:vc' block at a different repository, or
;; shadows a library's macro with its own `defmacro'.  Those are the
;; things that make a change dangerous, and the reviewer should weigh
;; them against the request (tzz, 2026-10-01: "the deeper
;; understanding of elisp will also be useful with use-package-vc to
;; understand if a change is dangerous").
;;
;; `efrit-review-flags-for-use' reads the forms a tool call would
;; write or evaluate, collects their EFFECTS (a flat list of (KIND
;; . DETAIL)), and for an edit keeps only the effects the new text has
;; and the old text did not.  Each effect becomes one FLAG line in the
;; reviewer's batch text.  This is static: forms are read, never
;; evaluated; macros are not expanded (the names are what matter).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(declare-function efrit-sandbox-shell-emacs-equivalents "efrit-sandbox")
(defvar efrit-sandbox-shell-emacs-equivalents)

(defgroup efrit-review-flags nil
  "Static analysis of proposed Lisp changes for the reviewer."
  :group 'efrit-review-flags)

(defcustom efrit-review-flags-max 8
  "At most this many FLAG lines per tool call; the rest are counted."
  :type 'integer
  :group 'efrit-review-flags)

(defconst efrit-review-flags--global-key-fns
  '(global-set-key global-unset-key keymap-global-set keymap-global-unset
    define-key keymap-set bind-key bind-key* bind-keys bind-keys*)
  "Functions and macros that bind keys.")

(defconst efrit-review-flags--hook-fns '(add-hook remove-hook))
(defconst efrit-review-flags--advice-fns '(advice-add advice-remove add-function remove-function defadvice))
(defconst efrit-review-flags--definers '(defun defmacro defalias defsubst cl-defun cl-defmacro define-advice))
(defconst efrit-review-flags--load-fns '(load load-file require autoload))
(defconst efrit-review-flags--danger-fns
  '(delete-file delete-directory kill-emacs save-buffers-kill-emacs shell-command shell-command-to-string process-lines process-file
    call-process start-process make-process async-shell-command url-retrieve
    set-file-modes rename-file copy-file write-region)
  "Calls whose presence in config or an eval is worth a second look.")

(defconst efrit-review-flags--tool-equivalents
  '((insert-file-contents . "read_file")
    (insert-file-contents-literally . "read_file")
    (find-file-noselect . "read_file, or edit_file to change it")
    (find-file . "read_file, or edit_file to change it")
    (write-region . "create_file / edit_file")
    (directory-files . "project_files")
    (directory-files-recursively . "project_files")
    (file-expand-wildcards . "glob_files")
    (re-search-forward . "search_content (over files) or surrounding_context")
    (search-forward . "search_content")
    (vc-diff . "vcs_diff") (vc-root-diff . "vcs_diff") (vc-print-log . "vcs_log")
    (vc-annotate . "vcs_blame") (vc-dir . "vcs_status"))
  "Functions an eval reaches for that an efrit tool already provides.
A `with-temp-buffer' + `insert-file-contents' + `re-search-forward'
is `read_file' or `search_content' done by hand: no tool result shape,
no line numbers, no truncation, and reviewed as arbitrary Lisp instead
of as a read (2026-10-19: four such evals in one turn, where read_file
and search_content would have been two calls).")

(defconst efrit-review-flags--core-vars
  '(load-path exec-path process-environment auth-sources custom-file user-emacs-directory
    file-name-handler-alist enable-local-variables enable-local-eval safe-local-variable-values
    package-archives package-user-dir gnutls-verify-error network-security-level
    tramp-default-method inhibit-startup-screen initial-major-mode)
  "Variables whose assignment changes how Emacs itself behaves.")

;;;; Reading

(defun efrit-review-flags--read-all (text)
  "Every top-level form in TEXT that reads as Lisp.
A read error (a stray close paren, the usual tail of a fragment that
ends a defun) skips one character and goes on: the forms before and
after it are still judged.  Dropping them all let an edit with one
unbalanced paren carry an `advice-add' past the flags."
  (condition-case nil
      (with-temp-buffer
        (insert text)
        (goto-char (point-min))
        (let ((forms nil) (read-circle nil) (done nil))
          (while (not done)
            (let ((start (point)))
              (condition-case nil
                  (push (read (current-buffer)) forms)
                (end-of-file (setq done t))
                ;; the reader may or may not have moved past the
                ;; offending character; move only when it did not
                (invalid-read-syntax
                 (cond ((eobp) (setq done t))
                       ((= (point) start) (forward-char 1)))))))
          (nreverse forms)))
    (error nil)))

(defun efrit-review-flags--lisp-text-p (path)
  "Non-nil when PATH names an Emacs Lisp file.
By extension, and by the names Emacs loads without one: `.emacs',
`init', `early-init'."
  (and (stringp path)
       (or (string-match-p "\\.el\\'" path)
           (member (file-name-nondirectory path) '(".emacs" "init" "early-init" ".emacs.el")))))

;;;; Walking

(defun efrit-review-flags--name (x)
  "X printed for a flag: a quoted or sharp-quoted symbol shows bare."
  (format "%S" (if (and (consp x) (memq (car x) '(quote function)) (symbolp (cadr x))) (cadr x) x)))

(defun efrit-review-flags--symbol-lib (sym)
  "A short guess at where SYM comes from: the prefix before the first dash, or nil."
  (let ((name (symbol-name sym)))
    (and (string-match "\\`\\([a-zA-Z0-9]+\\)[-/]" name) (match-string 1 name))))

(defun efrit-review-flags--effects (form &optional own-prefixes)
  "The effects of FORM as a list of (KIND . DETAIL) strings.
OWN-PREFIXES are symbol prefixes that count as the file's own (a
`defmacro' of a name with another prefix is a shadowing)."
  (let ((out nil))
    (cl-labels
        ((walk (f)
           (when (consp f)
             (let ((head (car f)))
               (cond
                ((memq head efrit-review-flags--global-key-fns)
                 (let* ((args (cdr f))
                        (global (memq head '(global-set-key global-unset-key keymap-global-set
                                             keymap-global-unset bind-key bind-key* bind-keys bind-keys*)))
                        (map (and (memq head '(define-key keymap-set)) (car args))))
                   ;; the command is part of the flag: a rebind of the
                   ;; same key to another command must not read as the
                   ;; same effect (`efrit-review-flags--diff')
                   (push (cons 'key (format "%s %s%s" head
                                            (if global "(global)" (format "in %S" map))
                                            (if (memq head '(bind-keys bind-keys*)) ""
                                              (let ((key (if global (car args) (cadr args)))
                                                    (command (if global (cadr args) (caddr args))))
                                                (format " %s%s" (efrit-review-flags--name key)
                                                        (if command (format " -> %s" (efrit-review-flags--name command)) ""))))))
                         out)))
                ((memq head efrit-review-flags--hook-fns)
                 (push (cons 'hook (format "%s %s %s" head (efrit-review-flags--name (cadr f)) (efrit-review-flags--name (caddr f)))) out))
                ((memq head efrit-review-flags--advice-fns)
                 ;; the advice function too, for the same reason as the command
                 (push (cons 'advice (format "%s %s%s" head (efrit-review-flags--name (cadr f))
                                             (let ((function (cl-find-if (lambda (a) (not (keywordp a))) (cddr f))))
                                               (if function (format " %s" (efrit-review-flags--name function)) ""))))
                       out))
                ((memq head efrit-review-flags--definers)
                 (let* ((name (cadr f))
                        (lib (and (symbolp name) (efrit-review-flags--symbol-lib name))))
                   (when (and lib (not (member lib own-prefixes))
                              (memq head '(defmacro defalias defun cl-defmacro)))
                     (push (cons 'shadow (format "%s %S defines a name with another library's prefix (%s)" head name lib)) out))))
                ((memq head '(setq setq-default setopt customize-set-variable set-default))
                 (let ((args (cdr f)))
                   (while args
                     (let ((var (if (memq head '(customize-set-variable set-default)) (cadr (car args)) (car args))))
                       (when (and (symbolp var) (memq var efrit-review-flags--core-vars))
                         (push (cons 'core-var (format "%s %S" head var)) out)))
                     (setq args (if (memq head '(customize-set-variable set-default)) nil (cddr args))))))
                ((memq head efrit-review-flags--load-fns)
                 (push (cons 'load (format "%s %s" head (efrit-review-flags--name (cadr f)))) out)
                 ;; what that library brings along (the Emacs library index)
                 (when-let* ((note (efrit-review-flags--library-note (cadr f))))
                   (push (cons 'library note) out)))
                ((and (assq head efrit-review-flags--tool-equivalents)
                      ;; only when the file is a literal: a computed path
                      ;; inside a larger program is the program's business
                      (or (not (memq head '(insert-file-contents insert-file-contents-literally
                                            find-file-noselect find-file write-region)))
                          (stringp (cadr f))
                          (and (consp (cadr f)) (memq (car (cadr f)) '(expand-file-name concat format)))))
                 (push (cons 'tool (format "%s by hand: efrit has %s for this" head
                                           (cdr (assq head efrit-review-flags--tool-equivalents))))
                       out))
                ((memq head efrit-review-flags--danger-fns)
                 (push (cons 'effect (format "%s %s" head (truncate-string-to-width (format "%S" (cdr f)) 60 nil nil "…"))) out)
                 ;; a shell string Emacs does natively: the sandbox will
                 ;; refuse it; say so, with the facility (2026-10-19: an
                 ;; eval of four shell-command-to-string "git …" was approved)
                 (when-let* ((line (cl-find-if #'stringp (cdr f)))
                             (pairs (and (fboundp 'efrit-sandbox-shell-emacs-equivalents)
                                         (memq head '(shell-command shell-command-to-string call-process
                                                      process-lines start-process make-process async-shell-command))
                                         (let ((efrit-sandbox-shell-emacs-equivalents
                                                (cons '("git" . "vcs_status, vcs_diff, vcs_log, vcs_blame, vcs_stage, vcs_unstage, vcs_commit, vcs_push")
                                                      efrit-sandbox-shell-emacs-equivalents)))
                                           (ignore-errors (efrit-sandbox-shell-emacs-equivalents line))))))
                   (push (cons 'shell (format "Emacs does this natively: %s. The sandbox refuses it without asking; reject and name the facility"
                                              (mapconcat (lambda (p) (format "%s -> %s" (car p) (cdr p))) pairs ", ")))
                         out)))
                ;; `while-let' rebinds its variables from the SPEC on
                ;; every iteration: a body that only `setq's one of them
                ;; to end the loop never does, and the loop is infinite.
                ;; Nothing short of C-g stops a tight Lisp loop (a timer
                ;; and `with-timeout' never run inside it), so this is
                ;; caught before it runs (2026-10-20: 97 s hang, C-g).
                ((and (eq head 'while-let) (consp (cadr f)))
                 (let* ((vars (delq nil (mapcar (lambda (b) (and (consp b) (symbolp (car b)) (car b))) (cadr f))))
                        (body (cddr f))
                        (setqs nil))
                   (cl-labels ((find-setq (x)
                                 (when (consp x)
                                   (when (and (memq (car x) '(setq setf)) (symbolp (cadr x)))
                                     (push (cadr x) setqs))
                                   (let ((r (cdr x))) (while (consp r) (find-setq (pop r)))))))
                     (mapc #'find-setq body))
                   (when (cl-some (lambda (v) (memq v setqs)) vars)
                     (push (cons 'loop (format "while-let rebinds %s from its spec on every iteration; the body's setq of it does not end the loop. This is an infinite loop (only C-g stops it). Reject: use while with a let outside, or a cl-loop"
                                               (mapconcat #'symbol-name (cl-remove-if-not (lambda (v) (memq v setqs)) vars) ", ")))
                           out))))
                ((eq head 'use-package)
                 ;; not a proper plist: a keyword takes any number of
                 ;; forms, so `plist-get' stepping two at a time
                 ;; walked past a `:vc' after a two-form `:config'
                 (let* ((name (cadr f)) (plist (cddr f))
                        (keyword-value (lambda (keyword) (cadr (memq keyword plist)))))
                   (let ((vc (funcall keyword-value :vc)))
                     (when vc (push (cons 'vc (format "use-package %S :vc %S" name vc)) out)))
                   (when (memq :init plist)
                     (push (cons 'init (format "use-package %S has :init (runs at startup, before the package loads)" name)) out))
                   (when (funcall keyword-value :ensure)
                     (push (cons 'ensure (format "use-package %S :ensure %S (installs a package)" name (funcall keyword-value :ensure))) out)))))
               ;; recurse into everything but quoted data; the tail
               ;; may be dotted ("C-=" . er/expand-region)
               (unless (memq head '(quote function))
                 (let ((rest (cdr f)))
                   (while (consp rest)
                     (walk (pop rest)))))))))
      (walk form))
    (nreverse out)))

(declare-function efrit-emacs-index-entry "efrit-emacs-index" (library))
(declare-function efrit-emacs-index-describe "efrit-emacs-index" (entry &optional short))

(defun efrit-review-flags--library-note (name-form)
  "One line on what the library NAME-FORM (quoted symbol or string) touches on
its own: programs, hosts, prompts, auth.  Nil when it touches nothing
of note or is not indexed."
  (let ((name (cond ((and (consp name-form) (eq (car name-form) 'quote)) (cadr name-form))
                    ((stringp name-form) (file-name-base name-form))
                    ((symbolp name-form) name-form))))
    (when (and name (require 'efrit-emacs-index nil t))
      (when-let* ((entry (efrit-emacs-index-entry name)))
        (when (or (plist-get entry :programs) (plist-get entry :hosts)
                  (plist-get entry :network) (plist-get entry :auth) (plist-get entry :prompts))
          (let ((short (efrit-emacs-index-describe entry t)))
            (unless (string-empty-p short)
              (format "%s %s" (plist-get entry :name) short))))))))

(defun efrit-review-flags--text-effects (text own-prefixes)
  "Effects of every form in TEXT; nil when TEXT is not Lisp."
  (let ((forms (efrit-review-flags--read-all text)))
    (cl-mapcan (lambda (f) (efrit-review-flags--effects f own-prefixes)) forms)))

(declare-function efrit-sandbox-allowed-p "efrit-sandbox" (cap &optional target root))
(defvar efrit-sandbox-enabled)

(defun efrit-review-flags--unread-reason (path)
  "Why the review may not read PATH although the model named it, or nil.
Never a remote path: `file-readable-p' on one opens a TRAMP connection
from the response handler, which the sandbox was rewritten to avoid.
Never a path the sandbox would not let the model read: the review
must not show the reviewer what a denied read_file would not show
the model.  Nil for a path that does not exist:
nothing was withheld then.  With the sandbox off, only remote paths
are withheld."
  (cond
   ((not (stringp path)) nil)
   ((file-remote-p path) "remote")
   ((and (bound-and-true-p efrit-sandbox-enabled)
         (file-readable-p (expand-file-name path))
         (not (and (fboundp 'efrit-sandbox-allowed-p)
                   (ignore-errors (efrit-sandbox-allowed-p 'read (expand-file-name path))))))
    "not readable under the sandbox")))

(defun efrit-review-flags--readable-for-review-p (path)
  "Non-nil when the review may read PATH before the sandbox has decided anything.
See `efrit-review-flags--unread-reason' for what is withheld."
  (and (stringp path)
       (not (efrit-review-flags--unread-reason path))
       (file-readable-p (expand-file-name path))))

(defun efrit-review-flags--own-prefixes (path)
  "Symbol prefixes a file at PATH may define without it being a shadowing."
  (when (stringp path)
    (let ((base (file-name-base path)))
      (delete-dups
       (delq nil (list (and (string-match "\\`\\([a-zA-Z0-9]+\\)" base) (match-string 1 base))
                       ;; tzz.emacs.libraries.el defines tzz- names
                       (and (string-match "\\`\\([a-zA-Z0-9]+\\)\\." base) (match-string 1 base))))))))

;;;; Per tool call

(defun efrit-review-flags--diff (old new)
  "Effects in NEW not in OLD (compared as strings)."
  (cl-remove-if (lambda (e) (member e old)) new))

(defun efrit-review-flags-for-use (use)
  "FLAG strings for tool USE, a (TOOL-ID TOOL-NAME INPUT) triple, or nil.
Edits to Lisp files are judged by the effects their new text adds;
evals by the effects of the form; shell lines by what they start."
  (let* ((name (nth 1 use)) (input (nth 2 use))
         (get (lambda (k) (and (hash-table-p input) (gethash k input))))
         (effects
          (pcase name
            ((or "edit_file" "edit_buffer")
             (let ((path (or (funcall get "path") (funcall get "buffer"))))
               (when (or (efrit-review-flags--lisp-text-p path) (funcall get "buffer"))
                 (let ((own (efrit-review-flags--own-prefixes path)))
                   (efrit-review-flags--diff
                    (efrit-review-flags--text-effects (or (funcall get "old_str") (funcall get "old_text") "") own)
                    (efrit-review-flags--text-effects (or (funcall get "new_str") (funcall get "new_text") "") own))))))
            ("create_file"
             (let ((path (funcall get "path")))
               (when (efrit-review-flags--lisp-text-p path)
                 (efrit-review-flags--text-effects (or (funcall get "content") "")
                                                   (efrit-review-flags--own-prefixes path)))))
            ("eval_sexp"
             (efrit-review-flags--text-effects (or (funcall get "expr") "") nil))
            ;; loading a file runs its top level: judged like an eval
            ;; of its contents, with its own prefix as its own
            ("load_project_file"
             (let* ((path (funcall get "path"))
                    (unread (efrit-review-flags--unread-reason path)))
               (cond
                (unread
                 (list (cons 'unread (format "%s was not read for flags (%s); judge the load by its path"
                                             path unread))))
                ((efrit-review-flags--readable-for-review-p path)
                 (efrit-review-flags--text-effects
                  (with-temp-buffer (insert-file-contents (expand-file-name path)) (buffer-string))
                  (efrit-review-flags--own-prefixes path))))))
            (_ nil))))
    (let ((lines (mapcar (lambda (e) (format "[FLAG %s: %s]" (car e) (cdr e))) (delete-dups effects))))
      (if (> (length lines) efrit-review-flags-max)
          (append (seq-take lines efrit-review-flags-max)
                  (list (format "[… %d more flag(s)]" (- (length lines) efrit-review-flags-max))))
        lines))))

;;;; The defun after the edit
;;
;; old_str/new_str fragments show the reviewer a few lines and nothing
;; of the function they land in.  On 2026-11-11 a reviewer approved
;; thirteen fragments of two files one at a time and never saw a whole
;; function.  For a Lisp edit, this computes the text as it will be
;; after the replacement, finds the top-level form the change falls
;; in, and hands the reviewer that form, with the functions that call
;; it in the loaded code (efrit-tool-contract), so the judgement is
;; about a function and its users, not a diff hunk.

(defcustom efrit-review-after-edit-max-chars 2500
  "Longest AFTER THE EDIT form shown to the reviewer; the tail is cut."
  :type 'integer
  :group 'efrit-review-flags)

(declare-function efrit-tool-contract--callers "efrit-tool-contract" (symbol))

(defvar efrit-review-flags--callers-cache (make-hash-table :test 'eq)
  "SYMBOL -> (LOAD-HISTORY-LENGTH . CALLERS): the last caller walk per symbol.
The walk reads every loaded definition (half a second for 250 files);
a turn edits the same function several times.")

(defun efrit-review-flags--callers (symbol)
  "Loaded functions that call SYMBOL, from `efrit-tool-contract--callers', memoized
until something else is loaded."
  (let ((hit (gethash symbol efrit-review-flags--callers-cache)))
    (if (and hit (= (car hit) (length load-history)))
        (cdr hit)
      (let ((callers (and (require 'efrit-tool-contract nil t)
                          (ignore-errors (efrit-tool-contract--callers symbol)))))
        (puthash symbol (cons (length load-history) callers) efrit-review-flags--callers-cache)
        callers))))

(defun efrit-review-flags--file-text (path)
  "The text an edit to PATH starts from: the visiting buffer's, else the file's.
Nil for a remote path or one the sandbox would not let the model read
\(`efrit-review-flags--readable-for-review-p'); the AFTER THE EDIT
block is then left out and `efrit-review-after-edit' says so."
  (when (efrit-review-flags--readable-for-review-p path)
    (let ((full (expand-file-name path)))
      (cond
       ((find-buffer-visiting full)
        (with-current-buffer (find-buffer-visiting full)
          (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
       (t (with-temp-buffer (insert-file-contents full) (buffer-string)))))))

(defun efrit-review-flags--after-edit-file (input)
  "The text and change position an edit_file INPUT leaves: (TEXT . POSITION), or nil.
Nil when the old text is missing or, without replace_all, found twice:
edit_file refuses those itself."
  (let ((path (gethash "path" input)) (old (gethash "old_str" input))
        (new (gethash "new_str" input)) (all (gethash "replace_all" input)))
    (when (and (efrit-review-flags--lisp-text-p path) (stringp old) (stringp new)
               (not (string-empty-p old)))
      (when-let* ((text (efrit-review-flags--file-text path))
                  (at (string-search old text)))
        (cond
         ((and all (not (eq all :json-false)))
          (cons (string-replace old new text) at))
         ((not (string-search old text (1+ at)))
          (cons (concat (substring text 0 at) new (substring text (+ at (length old)))) at)))))))

(defun efrit-review-flags--after-edit-buffer (input)
  "The text and change position an edit_buffer INPUT leaves: (TEXT . POSITION), or nil.
Only for a live buffer in a Lisp mode."
  (let ((buffer (get-buffer (or (gethash "buffer" input) "")))
        (new (gethash "text" input))
        (replace (gethash "replace" input))
        (from (gethash "from-pos" input)) (to (gethash "to-pos" input))
        (position (gethash "position" input)))
    (when (and buffer (stringp new)
               (with-current-buffer buffer (derived-mode-p 'emacs-lisp-mode 'lisp-data-mode)))
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
                 (at (cond
                      ((and replace (not (eq replace :json-false)))
                       (and (integerp from) (integerp to) (<= 1 from to (1+ (length text)))
                            (cons from to)))
                      ((integerp position) (and (<= 1 position (1+ (length text))) (cons position position)))
                      ((member position '(nil "end")) (cons (1+ (length text)) (1+ (length text))))
                      ((equal position "start") (cons 1 1))
                      ((equal position "point") (cons (point) (point))))))
            (when at
              (cons (concat (substring text 0 (1- (car at))) new (substring text (1- (cdr at))))
                    (1- (car at))))))))))

(defun efrit-review-flags--form-around (text position)
  "The top-level form of Lisp TEXT that contains POSITION: (NAME-OR-NIL . FORM-TEXT), or nil.
POSITION is a zero-based string index."
  (with-temp-buffer
    (insert text)
    (delay-mode-hooks (emacs-lisp-mode))
    (goto-char (min (1+ position) (point-max)))
    ;; a change that starts at a top-level open paren belongs to that
    ;; form, not to the one before it
    (when (and (bolp) (eq (char-after) ?\()) (forward-char))
    (condition-case nil
        (progn
          (beginning-of-defun)
          (let ((start (point)))
            (forward-sexp)
            (let* ((form-text (buffer-substring-no-properties start (point)))
                   (name (and (string-match "\\`(\\(?:cl-\\)?def[a-z-]*\\s-+'?\\([^][[:space:]()]+\\)" form-text)
                              (match-string 1 form-text))))
              (cons name form-text))))
      (error nil))))

(defun efrit-review-after-edit (use)
  "Lines describing the function USE's Lisp edit leaves behind, or nil.
For edit_file (old_str/new_str on a .el file) and edit_buffer (text at
a position, or a from-pos/to-pos replacement, in a Lisp buffer): the
enclosing top-level form after the change, and the loaded functions
that call the one it defines.  Nil for other tools, non-Lisp targets,
and edits edit_file would refuse (old text missing or found twice)."
  (let ((name (nth 1 use)) (input (nth 2 use)))
    (when (hash-table-p input)
      (if-let* ((path (and (equal name "edit_file") (gethash "path" input)))
                (unread (and (efrit-review-flags--lisp-text-p path)
                             (efrit-review-flags--unread-reason path))))
          (list (format "[FLAG unread: %s was not read for the AFTER THE EDIT view (%s); judge the fragment as given]"
                        path unread))
      (when-let* ((after (pcase name
                           ("edit_file" (efrit-review-flags--after-edit-file input))
                           ("edit_buffer" (efrit-review-flags--after-edit-buffer input))))
                  (form (efrit-review-flags--form-around (car after) (cdr after))))
        (let* ((fname (car form))
               (body (cdr form))
               (limit efrit-review-after-edit-max-chars)
               (shown (if (> (length body) limit)
                          (format "%s\n… [%d more chars]" (substring body 0 limit) (- (length body) limit))
                        body))
               (symbol (and fname (intern-soft fname)))
               (callers (and symbol (fboundp symbol) (efrit-review-flags--callers symbol))))
          (delq nil
                (list (format "[AFTER THE EDIT%s:\n%s]" (if fname (format ", %s" fname) "") shown)
                      (when callers
                        (format "[CALLED BY: %s%s]"
                                (mapconcat (lambda (c) (symbol-name (cdr c))) (seq-take callers 8) ", ")
                                (if (> (length callers) 8) (format " … +%d" (- (length callers) 8)) "")))))))))))

(provide 'efrit-review-flags)

;;; efrit-review-flags.el ends here
