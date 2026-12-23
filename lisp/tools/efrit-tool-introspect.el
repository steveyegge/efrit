;;; efrit-tool-introspect.el --- One-call answers about the live Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.13.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; Four read-only tools for questions the model used to answer with a
;; chain of search_content, read_file ranges and reviewed eval_sexp
;; probes (2026-10-20, the spinner session: eleven calls and four
;; reviews to learn where one mode-line construct came from).  Each
;; is one call, classed `read', so no reviewer runs; the shapes are
;; fixed and the sandbox's file and buffer checks still apply.
;;
;; `symbol_info'      everything about one symbol: kind, signature,
;;                    docstring, file and line, the definition's source
;;                    text, the current value, advice, who calls it.
;; `live_state'       the current values of named variables and the
;;                    bound/fbound state of names, in a chosen buffer.
;;                    No forms are evaluated: names only.
;; `mode_line_report' every window's mode line, header line and the
;;                    `global-mode-string', rendered to text and taken
;;                    apart construct by construct, so "which spinner
;;                    is that" is answered by name.
;; `buffer_scan'      regexp matches with context over one buffer or
;;                    every buffer whose name matches, under the
;;                    sandbox's buffer check.  Replaces hand-rolled
;;                    `re-search-backward' loops in eval_sexp.
;; `buffer_list'      the live buffers with name, file, size, mode,
;;                    modified, shown, and whether the file is REMOTE.
;;                    Nothing is entered.  The user's rule for remote
;;                    buffers (2026-10-20): look at local buffers
;;                    first, then at the NAMES of remote ones, and only
;;                    when one is very likely useful ask to use it.  A
;;                    walk that `set-buffer's into seven TRAMP buffers
;;                    to search them asked for a grant on each.
;; `key_bindings'     what a key runs in a buffer and which map binds
;;                    it; where a command is bound and its repeat map;
;;                    the bindings of a keymap variable.  Added after
;;                    the 2026-12-09 transcript count: keymap questions
;;                    were among the commonest eval_sexp forms, each
;;                    an exec-class call the reviewer had to read.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'help-fns)
(require 'find-func)
(require 'nadvice)
(require 'efrit-tool-utils)
(require 'efrit-sandbox)

(declare-function efrit-tool-xref-references "efrit-tool-navigate")
(declare-function efrit-context-target-buffer "efrit-context-sources")

(defgroup efrit-tool-introspect nil
  "One-call answers about the live Emacs."
  :group 'efrit-tool-utils)

(defcustom efrit-tool-introspect-value-max-chars 2000
  "Longest printed value `symbol_info' and `live_state' return before cutting."
  :type 'integer
  :group 'efrit-tool-introspect)

(defcustom efrit-tool-introspect-source-max-chars 12000
  "Longest definition text `symbol_info' returns before cutting."
  :type 'integer
  :group 'efrit-tool-introspect)

(defcustom efrit-tool-buffer-scan-max-matches 200
  "Most matches one `buffer_scan' returns, over all buffers scanned."
  :type 'integer
  :group 'efrit-tool-introspect)

(defcustom efrit-tool-buffer-scan-max-buffers 50
  "Most buffers one `buffer_scan' walks when `buffer' is a pattern."
  :type 'integer
  :group 'efrit-tool-introspect)

(defcustom efrit-tool-introspect-scan-max-seconds 10
  "Wall-clock budget in seconds for one `buffer_scan', over all its buffers.
The same budget the Elisp fallback of search_content has.  When it
runs out the scan returns what it found so far, with a warning that
tells the model to narrow the pattern or the buffers."
  :type 'number
  :group 'efrit-tool-introspect)

(defcustom efrit-tool-key-bindings-max 200
  "Most bindings `key_bindings' lists for one keymap."
  :type 'integer
  :group 'efrit-tool-introspect)

(defcustom efrit-tool-introspect-secret-variable-regexp
  (concat "api-key\\|password\\|passwd\\|secret\\|token\\|credential\\|cookie"
          "\\|process-environment\\|initial-environment"
          "\\|\\`efrit-auth--\\|\\`efrit-sync-auth--")
  "Variables whose values the read tools never print, by name.
`symbol_info', `live_state' and `emacs_apropos' return a redaction
note for a matching name instead of the value: the value goes into
the API request and the transcript, and `efrit-api-key', the OAuth
tokens of `efrit-auth--tokens' or an ANTHROPIC_API_KEY in
`process-environment' are one name away from any read tool."
  :type 'regexp
  :group 'efrit-tool-introspect)

(defconst efrit-tool-introspect-redacted "<redacted: matches secret pattern>"
  "What a read tool returns in place of a secret-bearing variable's value.")

;;;; Shared helpers

(defun efrit-tool-introspect-secret-variable-p (symbol)
  "Non-nil when SYMBOL's name matches `efrit-tool-introspect-secret-variable-regexp'."
  (and (symbolp symbol) symbol
       (string-match-p efrit-tool-introspect-secret-variable-regexp (symbol-name symbol))
       t))

(defun efrit-tool-introspect--print (value max)
  "VALUE printed, cut to MAX characters with a note."
  (let ((text (condition-case err
                  (let ((print-length 200) (print-level 8))
                    (prin1-to-string value))
                (error (format "#<unprintable: %s>" (error-message-string err))))))
    (if (<= (length text) max)
        text
      (format "%s … (+%d chars)" (substring text 0 max) (- (length text) max)))))

(defun efrit-tool-introspect--print-value-of (symbol value max)
  "VALUE of variable SYMBOL printed and cut to MAX, or the redaction note."
  (if (efrit-tool-introspect-secret-variable-p symbol)
      efrit-tool-introspect-redacted
    (efrit-tool-introspect--print value max)))

(declare-function efrit-sandbox-check-buffer-read "efrit-sandbox" (buffer &optional tool detail))

(defun efrit-tool-introspect--buffer (name tool)
  "The buffer NAME names (checked for TOOL), the target buffer when nil."
  (let ((buf (cond
              ((or (null name) (string-empty-p name))
               (or (and (require 'efrit-context-sources nil t)
                        (fboundp 'efrit-context-target-buffer)
                        (efrit-context-target-buffer))
                   (current-buffer)))
              ((get-buffer name))
              (t (signal 'user-error (list (format "No buffer named %s" name)))))))
    (efrit-sandbox-check-buffer-read buf tool)
    buf))

(defun efrit-tool-introspect--file-line (symbol kind)
  "(FILE . LINE) of SYMBOL's definition of KIND, or nil."
  (let* ((type (pcase kind ('variable 'defvar) ('face 'defface) (_ nil)))
         (file (ignore-errors (symbol-file symbol (pcase kind ('function 'defun) ('variable 'defvar) ('face 'defface) (_ nil)))))
         (source (and file (ignore-errors (find-library-name (file-name-sans-extension (file-name-nondirectory file)))))))
    (when-let* ((path (or source file)))
      (condition-case nil
          ;; `find-function-search-for-symbol' visits the library with
          ;; `find-file-noselect': the same bindings a read tool's
          ;; visit gets, and the buffer it made goes afterwards
          (let* ((before (buffer-list))
                 (location (let ((enable-local-variables :safe)
                                 (enable-local-eval nil)
                                 (large-file-warning-threshold nil)
                                 (revert-without-query '("")))
                             (save-excursion
                               (find-function-search-for-symbol symbol type path)))))
            (unwind-protect
                (when (and (car location) (cdr location))
                  (with-current-buffer (car location)
                    (cons (buffer-file-name) (line-number-at-pos (cdr location)))))
              (when (and (buffer-live-p (car location)) (not (memq (car location) before)))
                (kill-buffer (car location)))))
        (error (cons path nil))))))

(defun efrit-tool-introspect--definition-text (file line)
  "The top-level form starting at LINE of FILE, or nil."
  (when (and file line (file-readable-p file))
    (efrit-tool-with-file-buffer
     file
     (lambda ()
       (save-excursion
         (save-restriction
           (widen)
           (goto-char (point-min))
           (forward-line (1- line))
           (let ((start (point)))
             (condition-case nil
                 (progn (forward-sexp)
                        (let ((text (buffer-substring-no-properties start (point))))
                          (if (<= (length text) efrit-tool-introspect-source-max-chars)
                              text
                            (concat (substring text 0 efrit-tool-introspect-source-max-chars)
                                    (format "\n;; … +%d chars" (- (length text) efrit-tool-introspect-source-max-chars))))))
               (error nil)))))))))

;;;; symbol_info

(defun efrit-tool-introspect--advice (symbol)
  "Names of the advice on SYMBOL's function, as strings."
  (let (pieces)
    (when (fboundp symbol)
      (advice-mapc (lambda (f props)
                     (push (format "%s%s" (if (symbolp f) f "#<lambda>")
                                   (if-let* ((name (alist-get 'name props))) (format " (%s)" name) ""))
                           pieces))
                   symbol))
    (nreverse pieces)))

(defun efrit-tool-introspect--callers (symbol)
  "Callers of SYMBOL via xref, best effort: a list of \"file:line\"."
  (when (and (fboundp symbol) (require 'efrit-tool-navigate nil t))
    (let* ((r (ignore-errors (efrit-tool-xref-references `((symbol . ,(symbol-name symbol))))))
           (refs (and (eq t (alist-get 'success r))
                      (append (alist-get 'references (alist-get 'result r)) nil))))
      (mapcar (lambda (ref) (format "%s:%s" (alist-get 'file ref) (alist-get 'line ref))) refs))))

(defun efrit-tool-symbol-info (args)
  "Everything about the symbol ARGS's `symbol' names, in one result.
ARGS: symbol (required); buffer (where the variable's value is read;
default the target buffer); include_source (default t); include_callers
\(default nil: an xref walk of the project)."
  (efrit-tool-execute symbol_info args
    (let* ((name (or (alist-get 'symbol args) ""))
           (symbol (intern-soft name))
           ;; absent means the default; an explicit false (nil once the
           ;; dispatcher has coerced it) must not read as absent
           (include-source (let ((v (alist-get 'include_source args 'unset))) (if (eq v 'unset) t (efrit-json-bool v))))
           (include-callers (efrit-json-bool (alist-get 'include_callers args)))
           (buf (efrit-tool-introspect--buffer (alist-get 'buffer args) "symbol_info")))
      (when (string-empty-p name) (signal 'user-error (list "symbol is required")))
      (unless symbol
        (signal 'user-error (list (format "%s is not interned in this Emacs: nothing defines it (yet)" name))))
      (let* ((is-fn (fboundp symbol))
             (is-var (boundp symbol))
             (is-face (facep symbol))
             (fn-def (and is-fn (indirect-function symbol)))
             (fn-loc (and is-fn (efrit-tool-introspect--file-line symbol 'function)))
             (var-loc (and is-var (efrit-tool-introspect--file-line symbol 'variable)))
             (kinds (delq nil (list (and is-fn (cond ((macrop symbol) "macro")
                                                     ((special-form-p symbol) "special-form")
                                                     ((commandp symbol) "command")
                                                     ((autoloadp fn-def) "autoload")
                                                     (t "function")))
                                    (and is-var (if (custom-variable-p symbol) "user-option" "variable"))
                                    (and is-face "face")))))
        (unless kinds
          (signal 'user-error (list (format "%s is interned but neither a function, a variable nor a face" name))))
        (efrit-tool-success
         `((symbol . ,name)
           (kinds . ,(vconcat kinds))
           ,@(when is-fn
               `((function
                  . ((signature . ,(ignore-errors (format "%s" (help-function-arglist symbol t))))
                     (docstring . ,(ignore-errors (documentation symbol t)))
                     (file . ,(car fn-loc))
                     (line . ,(cdr fn-loc))
                     (interactive . ,(if (commandp symbol) t :json-false))
                     (advice . ,(vconcat (efrit-tool-introspect--advice symbol)))
                     (compiled . ,(if (or (byte-code-function-p fn-def) (subrp fn-def)
                                          (and (fboundp 'native-comp-function-p) (native-comp-function-p fn-def)))
                                      t :json-false))
                     ,@(when include-source
                         `((source . ,(efrit-tool-introspect--definition-text (car fn-loc) (cdr fn-loc)))))
                     ,@(when include-callers
                         `((callers . ,(vconcat (efrit-tool-introspect--callers symbol)))))))))
           ,@(when is-var
               `((variable
                  . ((docstring . ,(ignore-errors (documentation-property symbol 'variable-documentation t)))
                     (file . ,(car var-loc))
                     (line . ,(cdr var-loc))
                     (buffer_local . ,(if (local-variable-if-set-p symbol buf) t :json-false))
                     (value_in . ,(buffer-name buf))
                     (value . ,(efrit-tool-introspect--print-value-of symbol (buffer-local-value symbol buf)
                                                                      efrit-tool-introspect-value-max-chars))
                     ,@(when (and (local-variable-p symbol buf) (default-boundp symbol))
                         `((default_value . ,(efrit-tool-introspect--print-value-of symbol (default-value symbol)
                                                                                    efrit-tool-introspect-value-max-chars))))
                     ,@(when (custom-variable-p symbol)
                         `((standard_value . ,(efrit-tool-introspect--print-value-of
                                               symbol
                                               (ignore-errors (eval (car (get symbol 'standard-value)) t))
                                               efrit-tool-introspect-value-max-chars))))
                     ,@(when include-source
                         `((source . ,(efrit-tool-introspect--definition-text (car var-loc) (cdr var-loc)))))))))
           ,@(when is-face
               `((face . ((docstring . ,(ignore-errors (face-documentation symbol)))
                          (attributes . ,(efrit-tool-introspect--print
                                          (ignore-errors (face-all-attributes symbol (selected-frame)))
                                          efrit-tool-introspect-value-max-chars))))))))))))

;;;; live_state

(defun efrit-tool-live-state (args)
  "Current values of named variables and the state of names, in one buffer.
ARGS: names (a list of symbol names, required); buffer (default the
target buffer).  For each name: whether it is bound and fbound, whether
it is a loaded feature, the library file of that name on `load-path'
\(or null), its value when bound (printed, cut), whether that value is
buffer-local.  No form is evaluated: a name is looked up, nothing is
called."
  (efrit-tool-execute live_state args
    (let* ((names (let ((n (alist-get 'names args))) (if (vectorp n) (append n nil) n)))
           (buf (efrit-tool-introspect--buffer (alist-get 'buffer args) "live_state")))
      (unless (and names (cl-every #'stringp names))
        (signal 'user-error (list "names must be a list of symbol names")))
      (efrit-tool-success
       `((buffer . ,(buffer-name buf))
         (names
          . ,(vconcat
              (mapcar
               (lambda (name)
                 (let ((sym (intern-soft name)))
                   (if (null sym)
                       `((name . ,name) (interned . :json-false))
                     `((name . ,name)
                       (interned . t)
                       (bound . ,(if (boundp sym) t :json-false))
                       (fbound . ,(if (fboundp sym) t :json-false))
                       (feature . ,(if (featurep sym) t :json-false))
                       (library . ,(ignore-errors (locate-library name)))
                       ,@(when (boundp sym)
                           `((value . ,(efrit-tool-introspect--print-value-of sym (buffer-local-value sym buf)
                                                                              efrit-tool-introspect-value-max-chars))
                             (buffer_local . ,(if (local-variable-p sym buf) t :json-false))))
                       ,@(when (fboundp sym)
                           `((function_kind . ,(cond ((macrop sym) "macro") ((commandp sym) "command") (t "function")))
                             (advised . ,(if (efrit-tool-introspect--advice sym) t :json-false))))))))
               names))))))))

;;;; key_bindings

(defun efrit-tool-introspect--binding-name (binding)
  "BINDING (what a keymap holds for a key) as a short string."
  (cond
   ((null binding) "unbound")
   ((symbolp binding) (symbol-name binding))
   ((keymapp binding) "prefix keymap")
   ((and (consp binding) (stringp (car binding)))
    ;; (STRING . DEFN): a menu item
    (efrit-tool-introspect--binding-name (cdr binding)))
   ((and (consp binding) (eq (car binding) 'menu-item))
    (efrit-tool-introspect--binding-name (nth 2 binding)))
   ((functionp binding) "anonymous function")
   (t (efrit-tool-introspect--print binding 80))))

(defun efrit-tool-introspect--keymap-bindings (map)
  "MAP's direct bindings as a vector of (key . binding-name) alists, bounded.
Prefix keys are named, not descended; the model asks for the prefix
map by its variable when it needs it."
  (let ((rows nil) (n 0) (parent (keymap-parent map)))
    (map-keymap
     (lambda (event binding)
       (when (< n efrit-tool-key-bindings-max)
         (cl-incf n)
         (push `((key . ,(single-key-description event))
                 (binding . ,(efrit-tool-introspect--binding-name binding)))
               rows)))
     map)
    `((bindings . ,(vconcat (nreverse rows)))
      (truncated . ,(if (>= n efrit-tool-key-bindings-max) t :json-false))
      ,@(when parent `((has_parent . t))))))

(defun efrit-tool-introspect--map-origin (key buf)
  "Which of BUF's active keymaps binds KEY first, as a string.
Checks the minor-mode maps in their precedence order, then the local
map, then the global map; the answer is what `key-binding' consulted."
  (with-current-buffer buf
    (or (cl-loop for (mode . map) in (append minor-mode-overriding-map-alist minor-mode-map-alist)
                 when (and (boundp mode) (symbol-value mode) (keymapp map)
                           (let ((b (lookup-key map key))) (and b (not (numberp b)))))
                 return (format "minor mode %s" mode))
        (and (current-local-map)
             (let ((b (lookup-key (current-local-map) key))) (and b (not (numberp b))))
             (format "local map (%s)" major-mode))
        (let ((b (lookup-key (current-global-map) key)))
          (and b (not (numberp b)) "global map"))
        "none")))

(defun efrit-tool-key-bindings (args)
  "What a key runs, where a command is bound, or what a keymap holds.
ARGS: one of key (a key description such as \"C-x C-f\" or \"<f3>\"),
command (a command name) or keymap (a keymap variable's name); buffer
\\(default the target buffer) decides which maps are active.  Nothing
is evaluated: `key-binding', `where-is-internal', `command-remapping',
the `repeat-map' property and `map-keymap' are read."
  (efrit-tool-execute key_bindings args
    (let* ((key (alist-get 'key args))
           (command (alist-get 'command args))
           (keymap (alist-get 'keymap args))
           (buf (efrit-tool-introspect--buffer (alist-get 'buffer args) "key_bindings")))
      (unless (cl-some (lambda (s) (and (stringp s) (not (string-empty-p s)))) (list key command keymap))
        (signal 'user-error (list "key_bindings needs key, command or keymap")))
      (efrit-tool-success
       `((buffer . ,(buffer-name buf))
         ,@(when (and (stringp key) (not (string-empty-p key)))
             (let* ((k (condition-case err (kbd key)
                         (error (signal 'user-error (list (format "not a key description: %s (%s)" key (error-message-string err)))))))
                    (binding (with-current-buffer buf (key-binding k t))))
               `((key . ,key)
                 (binding . ,(efrit-tool-introspect--binding-name binding))
                 (bound_in . ,(efrit-tool-introspect--map-origin k buf))
                 ,@(when (and (symbolp binding) binding (commandp binding))
                     `((remapped_to . ,(let ((r (with-current-buffer buf (command-remapping binding))))
                                         (and r (symbol-name r))))))
                 ,@(when (keymapp binding)
                     `((prefix . ,(efrit-tool-introspect--keymap-bindings binding)))))))
         ,@(when (and (stringp command) (not (string-empty-p command)))
             (let ((sym (intern-soft command)))
               (if (not (and sym (fboundp sym)))
                   `((command . ,command) (defined . :json-false))
                 (let ((repeat-map (get sym 'repeat-map)))
                   `((command . ,command)
                     (defined . t)
                     (interactive . ,(if (commandp sym) t :json-false))
                     (keys . ,(vconcat (mapcar #'key-description
                                               (with-current-buffer buf (where-is-internal sym nil nil t)))))
                     (remapped_to . ,(let ((r (with-current-buffer buf (command-remapping sym))))
                                       (and r (symbol-name r))))
                     (repeat_map . ,(and repeat-map (symbol-name repeat-map)))
                     ,@(when (and repeat-map (boundp repeat-map) (keymapp (symbol-value repeat-map)))
                         `((repeat_map_bindings . ,(efrit-tool-introspect--keymap-bindings (symbol-value repeat-map))))))))))
         ,@(when (and (stringp keymap) (not (string-empty-p keymap)))
             (let ((sym (intern-soft keymap)))
               (cond
                ((not (and sym (boundp sym)))
                 `((keymap . ,keymap) (bound . :json-false)))
                ((not (keymapp (symbol-value sym)))
                 `((keymap . ,keymap) (bound . t) (is_keymap . :json-false)))
                (t `((keymap . ,keymap) (bound . t) (is_keymap . t)
                     ,@(efrit-tool-introspect--keymap-bindings (symbol-value sym))))))))))))

;;;; mode_line_report

(defun efrit-tool-introspect--construct-pieces (construct)
  "CONSTRUCT (a mode-line format) flattened to (SOURCE . TEXT) pairs.
SOURCE names what produced TEXT: a variable, a function in an :eval,
a conditional's switch, or \"literal\".  TEXT is `format-mode-line' of
just that piece in the current buffer and window; a piece whose text
is empty is kept, since \"this contributes nothing now\" is an answer
too.  Unbound or nil variables are skipped."
  (let (pieces)
    (cl-labels
        ((render (c) (condition-case nil (format-mode-line c) (error "#<error>")))
         (walk (c)
           (cond
            ((null c) nil)
            ((stringp c)
             (unless (string-empty-p c) (push (cons "literal" (render c)) pieces)))
            ((symbolp c)
             (when (and (boundp c) (symbol-value c))
               (push (cons (symbol-name c) (render c)) pieces)))
            ((and (consp c) (eq (car c) :eval))
             (let ((form (cadr c)))
               (push (cons (format "(:eval %s)" (if (consp form) (format "(%s …)" (car form)) form))
                           (render c))
                     pieces)))
            ((and (consp c) (eq (car c) :propertize))
             (walk (cadr c)))
            ((and (consp c) (symbolp (car c)) (not (keywordp (car c))))
             ;; (SYMBOL THEN ELSE): one piece, named after its switch
             (push (cons (format "(if %s …)" (car c)) (render c)) pieces))
            ((and (consp c) (integerp (car c)))
             (walk (cdr c)))
            ((consp c) (mapc #'walk c))
            (t nil))))
      (walk construct))
    (nreverse pieces)))

(defun efrit-tool-introspect--pieces-alist (pieces)
  (vconcat (mapcar (lambda (p) `((source . ,(car p)) (text . ,(substring-no-properties (cdr p))))) pieces)))

(defun efrit-tool-mode-line-report (args)
  "Every window's mode line, header line and tab line, by construct.
ARGS: frame (\"selected\" default, or \"all\"); buffer (only windows
showing it).  For each window: the rendered text of each line and the
pieces it is made of, with the variable or :eval function each piece
came from.  Also the `global-mode-string' entries, which every mode
line shares."
  (efrit-tool-execute mode_line_report args
    (let* ((all-frames (equal (alist-get 'frame args) "all"))
           (only (alist-get 'buffer args))
           (windows (cl-remove-if-not
                     (lambda (w) (or (null only) (equal (buffer-name (window-buffer w)) only)))
                     (if all-frames (window-list-1 nil 'nomini t) (window-list nil 'nomini))))
           (entries
            (mapcar
             (lambda (w)
               (with-selected-window w
                 (with-current-buffer (window-buffer w)
                   `((buffer . ,(buffer-name))
                     (selected . ,(if (eq w (selected-window)) t :json-false))
                     (pixel_edges . ,(vconcat (window-pixel-edges w)))
                     (mode_line
                      . ((text . ,(substring-no-properties (format-mode-line mode-line-format)))
                         (mode_name . ,(substring-no-properties (format-mode-line mode-name)))
                         (pieces . ,(efrit-tool-introspect--pieces-alist
                                     (efrit-tool-introspect--construct-pieces mode-line-format)))))
                     (header_line
                      . ,(if header-line-format
                             `((text . ,(substring-no-properties (format-mode-line header-line-format)))
                               (pieces . ,(efrit-tool-introspect--pieces-alist
                                           (efrit-tool-introspect--construct-pieces header-line-format))))
                           "none"))
                     (tab_line
                      . ,(if tab-line-format
                             `((text . ,(substring-no-properties (format-mode-line tab-line-format))))
                           "none"))))))
             windows)))
      (efrit-tool-success
       `((windows . ,(vconcat entries))
         (global_mode_string
          . ,(efrit-tool-introspect--pieces-alist
              (with-current-buffer (window-buffer (selected-window))
                (efrit-tool-introspect--construct-pieces global-mode-string))))
         (mode_line_misc_info
          . ,(efrit-tool-introspect--pieces-alist
              (with-current-buffer (window-buffer (selected-window))
                (efrit-tool-introspect--construct-pieces mode-line-misc-info)))))))))

;;;; buffer_list

(defun efrit-tool-introspect--buffer-remote-p (buf)
  "Non-nil when BUF visits a remote file or its directory is remote."
  (let ((file (buffer-file-name buf))
        (dir (buffer-local-value 'default-directory buf)))
    (or (and file (file-remote-p file))
        (and (not file) dir (file-remote-p dir)))))

(defun efrit-tool-buffer-list (args)
  "The live buffers, described, without entering any of them.
ARGS: pattern (regexp on buffer names and file names, optional);
include_hidden (names starting with a space; default false);
max (default 200).  Each entry: name, file, remote (the TRAMP host
part, or false), size, major_mode, modified, shown (in some window).
Remote buffers are listed by name and file only; reading them is a
separate decision (see the description).  Local entries come first."
  (efrit-tool-execute buffer_list args
    (let* ((pattern (alist-get 'pattern args))
           (hidden (let ((v (alist-get 'include_hidden args))) (and v (not (eq v :json-false)))))
           (max (or (alist-get 'max args) 200))
           (entries nil))
      (dolist (b (buffer-list))
        (let* ((name (buffer-name b))
               (file (buffer-file-name b)))
          (when (and (or hidden (not (string-prefix-p " " name)))
                     (or (null pattern) (string-empty-p pattern)
                         (string-match-p pattern name)
                         (and file (string-match-p pattern file))))
            (let ((remote (efrit-tool-introspect--buffer-remote-p b)))
              (push `((name . ,name)
                      (file . ,(and file (abbreviate-file-name file)))
                      (remote . ,(or remote :json-false))
                      (size . ,(buffer-size b))
                      (major_mode . ,(symbol-name (buffer-local-value 'major-mode b)))
                      (modified . ,(if (buffer-modified-p b) t :json-false))
                      (shown . ,(if (get-buffer-window b t) t :json-false)))
                    entries)))))
      (setq entries (nreverse entries))
      ;; local first, then remote: the order the user wants them considered
      (setq entries (append (cl-remove-if (lambda (e) (not (eq (alist-get 'remote e) :json-false))) entries)
                            (cl-remove-if (lambda (e) (eq (alist-get 'remote e) :json-false)) entries)))
      (let ((shown (seq-take entries max)))
        (efrit-tool-success
         `((count . ,(length entries))
           (local . ,(cl-count-if (lambda (e) (eq (alist-get 'remote e) :json-false)) entries))
           (remote . ,(cl-count-if (lambda (e) (not (eq (alist-get 'remote e) :json-false))) entries))
           (buffers . ,(vconcat shown)))
         (and (> (length entries) max)
              (list (format "%d more not shown (max %d); pass pattern to narrow" (- (length entries) max) max))))))))

;;;; Model-supplied regexps

;; A regexp from the model runs in the C matcher, where neither a
;; `with-timeout' timer nor a wall-clock check between files can stop
;; it.  Two guards, shared with the Elisp fallback of search_content:
;; the two nested-quantifier shapes that backtrack exponentially are
;; refused, and every other pattern is matched one line at a time, so
;; a slow pattern over a big buffer returns to Lisp after each line,
;; where a deadline can end it.  A pattern that can match a newline
;; keeps the unbounded search; the line bound would silently drop its
;; matches.

(defconst efrit-tool-introspect--nested-quantifier-regexp
  (rx (not (any ?\\)) (any ?* ?+) ?\\ (or (seq ?\) (any ?* ?+)) ?{))
  "Matches a quantified group that is quantified again, or a quantifier
followed by an interval: `\\(a*\\)*' and `a+\\{2,\\}'.  Only these two
shapes: a wider net refuses ordinary patterns.  An escaped `\\*' before
the group close is a literal star, not a quantifier.")

(defconst efrit-tool-introspect--newline-regexp-markers
  '("\n" "\\n" "\\s-" "\\s " "\\W" "[^" "[:space:]" "\\'")
  "Substrings of a regexp that can match or anchor at a newline.
A pattern holding one of them is searched without a line bound.")

(defun efrit-tool-introspect-regexp-spans-lines-p (regexp)
  "Non-nil when REGEXP can match across a line end.
Decided by `efrit-tool-introspect--newline-regexp-markers'."
  (seq-some (lambda (marker) (string-search marker regexp))
            efrit-tool-introspect--newline-regexp-markers))

(defun efrit-tool-introspect-check-regexp (regexp)
  "Signal `user-error' when REGEXP is invalid or nests a quantifier.
Returns REGEXP otherwise."
  (condition-case err (string-match-p regexp "")
    (invalid-regexp (signal 'user-error (list (format "bad regexp: %s" (error-message-string err))))))
  (when (string-match-p efrit-tool-introspect--nested-quantifier-regexp regexp)
    (signal 'user-error
            (list (format "regexp `%s' nests a quantifier (a \\(...*\\)* or *\\{ shape backtracks exponentially); rewrite it with one quantifier per group"
                          regexp))))
  regexp)

(defun efrit-tool-introspect-re-search (regexp &optional from-end deadline)
  "Search REGEXP from point like `re-search-forward', backward when FROM-END.
Non-nil when found, with point after (before) the match and the match
data set.  Unless `efrit-tool-introspect-regexp-spans-lines-p', each
line is searched on its own with the line end (start) as the bound,
and the search gives up, returning nil like no match, once the clock
passes DEADLINE (a `float-time'); the caller tells the two apart by
the clock."
  (cond
   ((efrit-tool-introspect-regexp-spans-lines-p regexp)
    (if from-end (re-search-backward regexp nil t) (re-search-forward regexp nil t)))
   (from-end
    (let ((found nil) (more t))
      (while (and (not found) more)
        (if (re-search-backward regexp (line-beginning-position) t)
            (setq found t)
          (if (or (= (line-beginning-position) (point-min))
                  (and deadline (> (float-time) deadline)))
              (setq more nil)
            (forward-line -1)
            (end-of-line))))
      found))
   (t
    (let ((found nil) (more t))
      (while (and (not found) more (not (eobp)))
        (if (re-search-forward regexp (line-end-position) t)
            (setq found t)
          (forward-line 1)
          (when (and deadline (> (float-time) deadline))
            (setq more nil))))
      found))))

;;;; buffer_scan

(defun efrit-tool-introspect--scan-one (buf regexp context max from-end &optional deadline)
  "Matches of REGEXP in BUF as alists, newest first when FROM-END, at most MAX.
The scan stops with what it has once the clock passes DEADLINE (a
`float-time'; nil for no limit), see `efrit-tool-introspect-re-search'."
  (with-current-buffer buf
    (save-excursion
      (save-restriction
        (widen)
        (let ((case-fold-search nil) (found nil) (n 0))
          (goto-char (if from-end (point-max) (point-min)))
          (while (and (< n max)
                      (efrit-tool-introspect-re-search regexp from-end deadline))
            (cl-incf n)
            (let* ((line (line-number-at-pos (match-beginning 0)))
                   (bol (save-excursion (goto-char (match-beginning 0)) (line-beginning-position)))
                   (before (save-excursion (goto-char bol) (forward-line (- context))
                                           (buffer-substring-no-properties (point) bol)))
                   (after (save-excursion (goto-char (match-beginning 0)) (forward-line 1)
                                          (let ((s (point))) (forward-line context)
                                               (buffer-substring-no-properties s (point))))))
              (push `((line . ,line)
                      (column . ,(- (match-beginning 0) bol))
                      (match . ,(buffer-substring-no-properties (match-beginning 0) (match-end 0)))
                      (text . ,(buffer-substring-no-properties bol (save-excursion (goto-char bol) (line-end-position))))
                      ,@(when (> context 0)
                          `((context_before . ,(string-trim-right before "\n"))
                            (context_after . ,(string-trim-right after "\n")))))
                    found))
            ;; an empty match must still advance; at the buffer's edge
            ;; ("$" on the last line) there is nowhere to go, so stop
            (when (= (match-beginning 0) (match-end 0))
              (if from-end
                  (if (bobp) (setq n max) (backward-char 1))
                (if (eobp) (setq n max) (forward-char 1)))))
          (nreverse found))))))

(defun efrit-tool-buffer-scan (args)
  "Regexp matches with context in one buffer, or every buffer matching a pattern.
ARGS: pattern (regexp, required); buffer (a name, default the target
buffer); buffer_regexp (scan every live buffer whose name matches,
instead of `buffer'); context (lines each side, default 2); max
\(matches in all, default `efrit-tool-buffer-scan-max-matches'); from_end
\(newest first: the last matches of a log buffer); include_remote
\(under buffer_regexp, also scan buffers visiting remote files;
default false: they are listed as skipped, by name, so the model can
ask about one).  Hidden buffers (names starting with a space) are
skipped under a pattern.  Each buffer passes the sandbox's buffer check.
The pattern is matched one line at a time unless it can match a
newline (see `efrit-tool-introspect-re-search'); a nested quantifier
is refused (`efrit-tool-introspect-check-regexp').  The whole scan
stops at `efrit-tool-introspect-scan-max-seconds' with what it found
and a warning."
  (efrit-tool-execute buffer_scan args
    (let* ((regexp (or (alist-get 'pattern args) ""))
           (context (or (alist-get 'context args) 2))
           (max (min (or (alist-get 'max args) efrit-tool-buffer-scan-max-matches)
                     efrit-tool-buffer-scan-max-matches))
           (deadline (+ (float-time) efrit-tool-introspect-scan-max-seconds))
           (from-end (let ((v (alist-get 'from_end args))) (and v (not (eq v :json-false)))))
           (include-remote (let ((v (alist-get 'include_remote args))) (and v (not (eq v :json-false)))))
           (name-re (alist-get 'buffer_regexp args))
           (remote-skipped nil)
           (buffers (if (and name-re (not (string-empty-p name-re)))
                        (seq-take (cl-remove-if-not
                                   (lambda (b)
                                     (and (not (string-prefix-p " " (buffer-name b)))
                                          (string-match-p name-re (buffer-name b))
                                          (or include-remote
                                              (not (efrit-tool-introspect--buffer-remote-p b))
                                              (progn (push (buffer-name b) remote-skipped) nil))))
                                   (buffer-list))
                                  efrit-tool-buffer-scan-max-buffers)
                      (list (efrit-tool-introspect--buffer (alist-get 'buffer args) "buffer_scan"))))
           (left max) (results nil) (skipped nil) (scanned 0) (out-of-time nil))
      (when (string-empty-p regexp) (signal 'user-error (list "pattern is required")))
      (efrit-tool-introspect-check-regexp regexp)
      (dolist (buf buffers)
        (when (and (> left 0) (not out-of-time))
          (if (condition-case nil (progn (efrit-sandbox-check-buffer-read buf "buffer_scan") t)
                (efrit-sandbox-denied nil))
              (let ((matches (efrit-tool-introspect--scan-one buf regexp context left from-end deadline)))
                (cl-incf scanned)
                (cl-decf left (length matches))
                (when matches
                  (push `((buffer . ,(buffer-name buf))
                          (file . ,(buffer-file-name buf))
                          (count . ,(length matches))
                          (matches . ,(vconcat matches)))
                        results))
                ;; the search helper gives up between lines at the
                ;; deadline; the buffer it was in counts as scanned
                (when (> (float-time) deadline)
                  (setq out-of-time t)))
            (push (buffer-name buf) skipped))))
      (efrit-tool-success
       `((pattern . ,regexp)
         (buffers_scanned . ,scanned)
         (total_matches . ,(- max left))
         (truncated . ,(if (or (<= left 0) out-of-time) t :json-false))
         (results . ,(vconcat (nreverse results))))
       (delq nil
             (list (and out-of-time
                        (format "Scan stopped after %ds time budget (%d of %d buffers scanned) - narrow the pattern, or the buffers with buffer= or buffer_regexp"
                                efrit-tool-introspect-scan-max-seconds scanned (length buffers)))
                   (and skipped (format "not scanned (no buffer grant): %s" (string-join (nreverse skipped) ", ")))
                   (and remote-skipped
                        (format "remote buffers not scanned (name them with buffer= or pass include_remote=true if one is clearly the right place): %s"
                                (string-join (nreverse remote-skipped) ", ")))))))))

(provide 'efrit-tool-introspect)

;;; efrit-tool-introspect.el ends here
