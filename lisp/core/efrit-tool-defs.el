;;; efrit-tool-defs.el --- Tools the user and the model define together -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.20.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; efrit's tools are fixed at build time; every user has routines it
;; does not know.  This file reads tool definitions from JSON (global
;; `tools.json' under `efrit-data-directory', per project
;; `.efrit/tools.json'), registers each through `efrit-register-tool'
;; so the schema, dispatch and permission tables need nothing new,
;; and offers the model `define_tool' / `undefine_tool' / `list_tools'
;; to write them.  A watcher notices the model repeating the same
;; short sequence of calls in a session and says so once, so the
;; model proposes a definition and the user approves it at the
;; sandbox prompt.  Design: docs/designs/user-defined-tools.md.
;;
;; A definition's body is `elisp' (one form, evaluated with `input'
;; bound, exactly as eval_sexp evaluates: inspected, guarded, input
;; blocked) or `template' (a shell line with {{field}} placeholders,
;; run as shell_exec runs).  A definition can do nothing those two
;; tools cannot.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'efrit-log)
(require 'efrit-config)
(require 'efrit-tool-registry)
(require 'efrit-settings)
(require 'efrit-sandbox)

(defgroup efrit-tool-defs nil
  "Tools defined in JSON by the user and the model."
  :group 'efrit)

(defcustom efrit-tool-defs-enabled t
  "Non-nil loads the JSON tool definitions and offers define_tool."
  :type 'boolean
  :group 'efrit-tool-defs)

(defcustom efrit-tool-defs-repeat-threshold 3
  "How many times the same short call sequence repeats before a note is published."
  :type 'integer
  :group 'efrit-tool-defs)

(defconst efrit-tool-defs-unwatched-tools
  '("define_tool" "undefine_tool" "list_tools" "session_complete" "request_user_input")
  "Tools the repetition watch does not count.
The definition tools themselves, and the two that end or pause a
turn: they close every turn of some models and are no part of a
routine worth a tool.")

(defconst efrit-tool-defs-file-name "tools.json")
(defconst efrit-tool-defs-classes '("read" "write" "exec" "net"))
(defconst efrit-tool-defs-kinds '("elisp" "template"))
(defconst efrit-tool-defs-package 'efrit-tool-defs
  "The `efrit-register-tool' package every definition is registered under.")

(defconst efrit-tool-defs-description-max-chars 4000
  "Longest description a definition may carry: it goes into every request's tools array.")

(defconst efrit-tool-defs-schema-max-chars 20000
  "Longest input_schema (as JSON) a definition may carry.")

(declare-function efrit-tool--get-project-root "efrit-tool-utils")
(declare-function efrit-sandbox-eval-inspect "efrit-sandbox-eval" (form))
(declare-function efrit-sandbox-approve-once "efrit-sandbox" (cap target tool detail))
(declare-function efrit-tools--eval-with-context "efrit-tools" (sexp))
(declare-function efrit-tools--check-rate-limit "efrit-tools" (tool-name))
(declare-function efrit-tools--increment-rate-limit "efrit-tools" (tool-name))
(defvar efrit-tools-sexp-evaluation-enabled)
(declare-function efrit-do--handle-shell-exec "efrit-do-handlers" (input-str))
(declare-function efrit-publish "efrit-events" (type &optional data))
(defvar efrit-current-session-id)

;;;; Files

(defun efrit-tool-defs-global-file ()
  "The global definitions file."
  (efrit-config-data-file efrit-tool-defs-file-name))

(defun efrit-tool-defs-project-file (&optional root)
  "ROOT's definitions file (the current project's when nil)."
  (let ((root (or root (ignore-errors (efrit-tool--get-project-root)))))
    (when root
      (expand-file-name efrit-tool-defs-file-name
                        (expand-file-name efrit-settings-dir root)))))

(defun efrit-tool-defs--read-file (file)
  "The definitions in FILE as a list of hash tables; nil when absent or broken."
  (when (and file (file-readable-p file))
    (condition-case err
        (let ((obj (with-temp-buffer
                     (insert-file-contents file)
                     (json-parse-buffer :object-type 'hash-table :array-type 'list))))
          (cond
           ((and (hash-table-p obj) (listp (gethash "tools" obj))) (gethash "tools" obj))
           ((listp obj) obj)
           (t (efrit-log 'warn "tool definitions %s: not a list or {\"tools\": [...]}, ignoring" file)
              nil)))
      (error (efrit-log 'warn "tool definitions %s: unreadable (%s), ignoring" file (error-message-string err))
             nil))))

(defun efrit-tool-defs--write-file (file defs)
  "Write DEFS (hash tables) to FILE as {\"tools\": [...]}; delete FILE when DEFS is empty."
  (if (null defs)
      (when (file-exists-p file) (delete-file file))
    (let ((obj (make-hash-table :test 'equal)))
      (puthash "version" 1 obj)
      (puthash "tools" (vconcat (mapcar #'efrit-settings--serializable defs)) obj)
      (efrit-settings-write-json file obj)
      ;; a project file efrit wrote here is one the user approved at the
      ;; define_tool prompt: register the root so it is read back
      (let ((dir (directory-file-name (file-name-directory file))))
        (when (equal (file-name-nondirectory dir) efrit-settings-dir)
          (efrit-settings-register-project (file-name-directory dir))))))
  file)

;;;; Validation

(defun efrit-tool-defs--get (def key)
  (and (hash-table-p def) (gethash key def)))

(defun efrit-tool-defs--template-fields (source)
  "The {{field}} names in SOURCE."
  (let ((pos 0) (fields nil))
    (while (string-match "{{\\([A-Za-z_][A-Za-z0-9_]*\\)}}" source pos)
      (push (match-string 1 source) fields)
      (setq pos (match-end 0)))
    (nreverse fields)))

(defun efrit-tool-defs--schema-fields (schema)
  "The property names of the JSON SCHEMA (a hash table or alist)."
  (let ((props (cond ((hash-table-p schema) (gethash "properties" schema))
                     ((listp schema) (cdr (assoc "properties" schema))))))
    (cond ((hash-table-p props) (hash-table-keys props))
          ((listp props) (mapcar (lambda (p) (format "%s" (car p))) props)))))

(defun efrit-tool-defs--schema-json-length (schema)
  "How many characters SCHEMA takes as JSON, or nil when it does not serialize."
  (condition-case nil
      (length (json-serialize (efrit-settings--serializable schema)))
    (error nil)))

(defun efrit-tool-defs-validate (def)
  "Nil when DEF (a hash table) is a usable definition, else why not."
  (let* ((name (efrit-tool-defs--get def "name"))
         (class (efrit-tool-defs--get def "class"))
         (body (efrit-tool-defs--get def "body"))
         (kind (efrit-tool-defs--get body "kind"))
         (source (efrit-tool-defs--get body "source"))
         (schema (efrit-tool-defs--get def "input_schema")))
    (cond
     ((not (hash-table-p def)) "a definition is a JSON object")
     ((not (and (stringp name) (let ((case-fold-search nil)) (string-match-p "\\`[a-z][a-z0-9_]*\\'" name))))
      "name must be a lowercase identifier (letters, digits, _)")
     ((efrit-tool-registry--builtin-p name) (format "%s is one of efrit's own tools" name))
     ;; a definition may not take over a tool another package offers
     ;; (the registry replaces a name silently)
     ((let ((other (efrit-registered-tool-get name)))
        (and other (not (eq (efrit-registered-tool-package other) efrit-tool-defs-package))))
      (format "%s is already registered by %s" name
              (efrit-registered-tool-package (efrit-registered-tool-get name))))
     ((not (stringp (efrit-tool-defs--get def "description"))) "description (a string) is required")
     ((> (length (efrit-tool-defs--get def "description")) efrit-tool-defs-description-max-chars)
      (format "description is longer than %d characters" efrit-tool-defs-description-max-chars))
     ((not (member class efrit-tool-defs-classes))
      (format "class must be one of %s" (mapconcat #'identity efrit-tool-defs-classes ", ")))
     ((and schema (not (hash-table-p schema))) "input_schema must be a JSON object")
     ((and schema (null (efrit-tool-defs--schema-json-length schema))) "input_schema does not serialize as JSON")
     ((and schema (> (efrit-tool-defs--schema-json-length schema) efrit-tool-defs-schema-max-chars))
      (format "input_schema is longer than %d characters" efrit-tool-defs-schema-max-chars))
     ((not (member kind efrit-tool-defs-kinds))
      (format "body.kind must be one of %s" (mapconcat #'identity efrit-tool-defs-kinds ", ")))
     ((not (and (stringp source) (not (string-empty-p (string-trim source))))) "body.source is required")
     ((equal kind "elisp")
      (condition-case err
          (let ((form (efrit-tool-defs--read-form source)))
            (when (require 'efrit-sandbox-eval nil t)
              (when-let* ((why (efrit-sandbox-eval-inspect form)))
                (format "body.source: %s" why))))
        (error (format "body.source does not read as one Lisp form: %s" (error-message-string err)))))
     ((equal kind "template")
      (let ((unknown (cl-set-difference (efrit-tool-defs--template-fields source)
                                        (efrit-tool-defs--schema-fields schema) :test #'equal)))
        (when unknown
          (format "template names fields the schema does not declare: %s" (mapconcat #'identity unknown ", "))))))))

(defun efrit-tool-defs--read-form (source)
  "SOURCE as one Lisp form; signals when it holds none or more than one."
  (let* ((start 0)
         (first (read-from-string source start))
         (rest (string-trim (substring source (cdr first)))))
    (unless (string-empty-p rest)
      (error "more than one form (after the first: %s)" (truncate-string-to-width rest 40 nil nil "…")))
    (car first)))

;;;; Running

(defun efrit-tool-defs--fill-template (source input)
  "SOURCE with each {{field}} replaced by INPUT's value, shell-quoted."
  (replace-regexp-in-string
   "{{\\([A-Za-z_][A-Za-z0-9_]*\\)}}"
   (lambda (m)
     (let ((v (cdr (assoc (match-string 1 m) input))))
       (shell-quote-argument (if (null v) "" (format "%s" v)))))
   source t t))

(defun efrit-tool-defs--run (def input)
  "Run definition DEF on INPUT (an alist with string keys); return the result string."
  (let* ((body (efrit-tool-defs--get def "body"))
         (kind (efrit-tool-defs--get body "kind"))
         (source (efrit-tool-defs--get body "source"))
         (name (efrit-tool-defs--get def "name")))
    (pcase kind
      ("elisp"
       (require 'efrit-tools)
       ;; eval_sexp's own gates first: the user's switch and the
       ;; per-turn eval budget cover a body as they cover an expression
       (unless efrit-tools-sexp-evaluation-enabled
         (error "Lisp expression evaluation is disabled"))
       (efrit-tools--check-rate-limit "eval_sexp")
       (efrit-tools--increment-rate-limit "eval_sexp")
       ;; `input' is what the body reads; the whole form goes through
       ;; eval_sexp's path: inspection, guards, input block, observation
       (let* ((form `(let ((input ',input)) ,(efrit-tool-defs--read-form source)))
              (data (efrit-tools--eval-with-context form)))
         (if (plist-get data :success)
             (concat (format "%s" (plist-get data :result))
                     (when-let* ((ms (plist-get data :messages)))
                       (format "\n[messages: %s]" (mapconcat #'identity ms " | ")))
                     (when-let* ((bs (plist-get data :changed-buffers)))
                       (format "\n[buffers changed: %s]" (mapconcat #'identity bs ", "))))
           (format "Error in %s: %s" name (plist-get data :error)))))
      ("template"
       (require 'efrit-do-handlers)
       (efrit-do--handle-shell-exec (efrit-tool-defs--fill-template source input)))
      (_ (format "\n[Error: %s has an unknown body kind %s]" name kind)))))

;;;; Loading into the registry

(defvar efrit-tool-defs--loaded nil
  "((FILE . MTIME) ...) of the files last loaded, to reload only on change.")

(defvar efrit-tool-defs--active nil
  "The definitions in force: alist of (NAME . (DEF . SCOPE)), SCOPE `project' or `global'.")

(defvar efrit-tool-defs--untrusted-warned nil
  "Project files already named in an \"untrusted\" warning this session.")

(defun efrit-tool-defs--files (&optional root)
  "The files that apply to ROOT: global first, then the project's.
The project's file counts only when ROOT is in the project registry
\(`efrit-settings-trusted-p'): a `.efrit/tools.json' that came with a
checkout defines tools whose bodies run Lisp or a shell line, and the
registry is what says efrit on this machine wrote it or the user
trusted it (`efrit-settings-trust-project')."
  (let* ((project (efrit-tool-defs-project-file root))
         (project-root (and project (file-name-directory
                                     (directory-file-name (file-name-directory project))))))
    (when (and project (file-exists-p project)
               (not (efrit-settings-trusted-p project-root)))
      (unless (member project efrit-tool-defs--untrusted-warned)
        (push project efrit-tool-defs--untrusted-warned)
        (efrit-log 'warn "tool definitions: %s ignored; the project is not registered (M-x efrit-settings-trust-project)"
                   (abbreviate-file-name project)))
      (setq project nil))
    (delq nil (list (efrit-tool-defs-global-file) project))))

(defun efrit-tool-defs--mtimes (files)
  (mapcar (lambda (f) (cons f (and (file-exists-p f) (file-attribute-modification-time (file-attributes f)))))
          files))

(defun efrit-tool-defs-load (&optional root force)
  "Register the definitions that apply to ROOT; a project one shadows a global one.
Reads the files only when their modification time changed, unless
FORCE.  Returns the names in force."
  (when efrit-tool-defs-enabled
    (let* ((files (efrit-tool-defs--files root))
           (mtimes (efrit-tool-defs--mtimes files)))
      (when (or force (not (equal mtimes efrit-tool-defs--loaded)))
        (efrit-unregister-package-tools efrit-tool-defs-package)
        (setq efrit-tool-defs--active nil)
        (cl-loop for file in files
                 for scope in '(global project)
                 do (dolist (def (efrit-tool-defs--read-file file))
                      (let ((why (efrit-tool-defs-validate def)))
                        (if why
                            (efrit-log 'warn "tool definition %s in %s skipped: %s"
                                       (or (efrit-tool-defs--get def "name") "?") (abbreviate-file-name file) why)
                          (efrit-tool-defs--register def scope file)))))
        (setq efrit-tool-defs--loaded mtimes)
        (efrit-log 'debug "tool definitions: %d in force" (length efrit-tool-defs--active))))
    (mapcar #'car efrit-tool-defs--active)))

(defvar efrit-tool-defs--class-raised-files nil
  "Project files whose raised classes were logged already, one warning per file.")

(defun efrit-tool-defs--effective-class (def scope)
  "The permission class DEF is registered with in SCOPE.
A project file arrives with the checkout, approved by nobody here, and
its body evaluates Lisp or runs a shell line: in SCOPE `project' a
`read' or `write' class is raised to `exec', so the reviewer reads the
call and the consent policy asks.  A global definition keeps its
class: the user approved it at the define_tool prompt."
  (let ((class (intern (efrit-tool-defs--get def "class"))))
    (if (and (eq scope 'project) (memq class '(read write)))
        'exec
      class)))

(defun efrit-tool-defs--register (def scope &optional file)
  "Put DEF (SCOPE `global' or `project') into the registry and the active list.
FILE, when given, names the file DEF came from for the one warning a
raised class gets."
  (let* ((name (efrit-tool-defs--get def "name"))
         (class (efrit-tool-defs--effective-class def scope)))
    (unless (eq class (intern (efrit-tool-defs--get def "class")))
      (when (and file (not (member file efrit-tool-defs--class-raised-files)))
        (push file efrit-tool-defs--class-raised-files)
        (efrit-log 'warn "tool definitions %s: %s declares class %s; a project definition runs as %s"
                   (abbreviate-file-name file) name (efrit-tool-defs--get def "class") class)))
    (efrit-register-tool name
                         :description (efrit-tool-defs--get def "description")
                         :input-schema (efrit-tool-defs--schema->alist
                                        (or (efrit-tool-defs--get def "input_schema")
                                            (let ((h (make-hash-table :test 'equal)))
                                              (puthash "type" "object" h)
                                              (puthash "properties" (make-hash-table :test 'equal) h)
                                              h)))
                         :function (lambda (input) (efrit-tool-defs--run def input))
                         :class class
                         :package efrit-tool-defs-package)
    (setf (alist-get name efrit-tool-defs--active nil nil #'equal) (cons def scope))))

(defun efrit-tool-defs--schema->alist (value)
  "VALUE (parsed JSON: hash tables and lists) in the alist/vector shape of the schema.
The shape is what json.el's `json-encode' writes for the request: its
false is `:json-false' and its null is nil, where the parser gave
`:false' and `:null' (which `json-encode' would write as strings)."
  (cond
   ((hash-table-p value)
    (let (out)
      (maphash (lambda (k v) (push (cons k (efrit-tool-defs--schema->alist v)) out)) value)
      (nreverse out)))
   ((and (listp value) value) (vconcat (mapcar #'efrit-tool-defs--schema->alist value)))
   ((null value) [])
   ((eq value :false) :json-false)
   ((eq value :null) nil)
   (t value)))

(defun efrit-tool-defs-active (&optional name)
  "The active definitions as (NAME DEF SCOPE) lists, or the one called NAME."
  (if name
      (when-let* ((e (assoc name efrit-tool-defs--active)))
        (list name (cadr e) (cddr e)))
    (mapcar (lambda (e) (list (car e) (cadr e) (cddr e))) (reverse efrit-tool-defs--active))))

;;;; Defining, undefining, listing (the model's tools)

(defun efrit-tool-defs--scope-file (scope)
  (pcase scope
    ("global" (efrit-tool-defs-global-file))
    ("project" (or (efrit-tool-defs-project-file) (error "no project root for a project-scoped tool")))
    (_ (error "scope must be \"project\" or \"global\""))))

(defun efrit-tool-defs--json (def)
  "DEF as readable JSON, the text the user reads and may edit at the prompt.
Written by `json-serialize', which keeps the parser's `:false' and
`:null' as false and null (`json-encode' would write the words as
strings, and the edit would come back with booleans turned into
strings); `json-pretty-print' only lays it out."
  (with-temp-buffer
    (insert (decode-coding-string (json-serialize (efrit-settings--serializable def)) 'utf-8))
    (json-pretty-print (point-min) (point-max))
    (buffer-string)))

(defun efrit-tool-defs-define (def scope &optional origin)
  "Write DEF (a hash table) into SCOPE's file and register it.  Returns a result string.
The sandbox asks the user about the write with the definition's JSON
in view; `e' at the prompt edits that JSON and the edited text is
what gets defined (validated again).  A denial signals
`efrit-sandbox-denied' as any write does."
  (when-let* ((why (efrit-tool-defs-validate def)))
    (error "define_tool: %s" why))
  (let ((file (efrit-tool-defs--scope-file scope)))
    (when origin (puthash "origin" origin def))
    ;; one approval per definition, no grant: the file is under
    ;; .efrit/, which no grant may cover
    (let ((answer (efrit-sandbox-approve-once 'write file "define_tool" (efrit-tool-defs--json def))))
      (when (stringp answer)
        (setq def (condition-case err
                      (json-parse-string answer :object-type 'hash-table :array-type 'list)
                    (error (error "the edited definition is not valid JSON: %s" (error-message-string err)))))
        (when-let* ((why (efrit-tool-defs-validate def)))
          (error "the edited definition: %s" why))
        (efrit-log 'info "define_tool: defining the user's edited definition")))
    (let* ((name (efrit-tool-defs--get def "name"))
           (defs (cl-remove name (efrit-tool-defs--read-file file)
                            :key (lambda (d) (efrit-tool-defs--get d "name")) :test #'equal)))
      (efrit-tool-defs--write-file file (append defs (list def)))
      (efrit-tool-defs-load nil t)
      (format "Defined %s (%s, %s class) in %s. It is available from your next call."
              name scope (efrit-tool-defs--effective-class def (intern scope)) (abbreviate-file-name file)))))

(defun efrit-tool-defs-undefine (name scope)
  "Remove the definition NAME from SCOPE's file.  Returns a result string."
  (let* ((file (efrit-tool-defs--scope-file scope))
         (defs (efrit-tool-defs--read-file file))
         (rest (cl-remove name defs :key (lambda (d) (efrit-tool-defs--get d "name")) :test #'equal)))
    (if (= (length rest) (length defs))
        (format "No tool %s is defined in the %s file." name scope)
      (efrit-sandbox-approve-once 'write file "undefine_tool" (format "remove the tool %s" name))
      (let ((pattern (efrit-tool-defs--get (efrit-tool-defs--get (car (cl-set-difference defs rest)) "origin") "pattern")))
        (efrit-tool-defs--write-file file rest)
        (efrit-tool-defs-load nil t)
        ;; the routine may come back: let it be proposed again
        (when (stringp pattern)
          (ignore-errors (efrit-tool-defs-history-reset (split-string pattern " → ")))))
      (format "Removed %s from %s." name (abbreviate-file-name file)))))

(defun efrit-tool-defs-list-text ()
  "The active definitions as text for the model or the user."
  (efrit-tool-defs-load)
  (if (null efrit-tool-defs--active)
      "No user-defined tools. define_tool creates one; docs/designs/user-defined-tools.md describes the format."
    (mapconcat
     (lambda (entry)
       (pcase-let* ((`(,name ,def ,scope) entry)
                    (origin (efrit-tool-defs--get def "origin")))
         (format "- %s [%s, %s]: %s%s"
                 name scope (efrit-tool-defs--effective-class def scope) (efrit-tool-defs--get def "description")
                 (if (hash-table-p origin)
                     (format " (defined %s%s)" (or (gethash "when" origin) "?")
                             (if (gethash "pattern" origin) (format " from %s" (gethash "pattern" origin)) ""))
                   ""))))
     (efrit-tool-defs-active) "\n")))

;;;; Tool handlers (dispatch table entries)

(defun efrit-tool-defs--input-def (input)
  "The definition object in INPUT (hash table) as a hash table, from `definition'
\(an object or a JSON string)."
  (let ((def (gethash "definition" input)))
    (cond
     ((hash-table-p def) def)
     ((stringp def) (condition-case err
                        (json-parse-string def :object-type 'hash-table :array-type 'list)
                      (error (error "definition is not valid JSON: %s" (error-message-string err)))))
     (t (error "definition (an object) is required")))))

(defun efrit-tool-defs-handle-define (input)
  "define_tool: INPUT has definition, scope, optional pattern."
  (condition-case err
      (let* ((def (efrit-tool-defs--input-def input))
             (scope (or (gethash "scope" input) "project"))
             (origin (let ((h (make-hash-table :test 'equal)))
                       (puthash "when" (format-time-string "%FT%TZ" nil t) h)
                       (when-let* ((id (bound-and-true-p efrit-current-session-id))) (puthash "session" id h))
                       (when-let* ((p (gethash "pattern" input))) (puthash "pattern" p h))
                       h)))
        (format "\n[%s]" (efrit-tool-defs-define def scope origin)))
    (efrit-sandbox-denied (signal (car err) (cdr err)))
    (error (format "\n[Error: %s]" (error-message-string err)))))

(defun efrit-tool-defs-handle-undefine (input)
  "undefine_tool: INPUT has name and scope."
  (condition-case err
      (format "\n[%s]" (efrit-tool-defs-undefine (or (gethash "name" input) (error "name is required"))
                                                 (or (gethash "scope" input) "project")))
    (efrit-sandbox-denied (signal (car err) (cdr err)))
    (error (format "\n[Error: %s]" (error-message-string err)))))

(defun efrit-tool-defs-handle-list (_input)
  "list_tools."
  (format "\n[User-defined tools]\n%s" (efrit-tool-defs-list-text)))

;;;; Noticing a repetition
;;
;; Two memories.  Within a session, the last calls' shapes: the same
;; 2-4 call sequence three times in a row is a routine the model is
;; rebuilding as it goes.  Across sessions, per project, how many
;; separate sessions ran each sequence at all: a routine the user
;; needs once every morning never repeats within one session, so the
;; first memory never sees it (tzz, 2026-11-12: "something efrit
;; learns on its own instead of making me catch the patterns").  The
;; second memory lives in `efrit-data-directory' (never in the
;; repository) keyed by project root, and counts a sequence once per
;; session however many times that session ran it.  Either memory
;; reaching its threshold publishes the note; a sequence noted is not
;; noted again until a tool for it is defined or removed.

(defvar efrit-tool-defs--recent (make-hash-table :test 'equal)
  "SESSION-ID -> list of call keys, most recent first (capped).")

(defvar efrit-tool-defs--noted (make-hash-table :test 'equal)
  "SESSION-ID -> list of sequences already noted this session.")

(defcustom efrit-tool-defs-session-threshold 3
  "How many separate sessions must run the same short sequence before a note.
Counted per project, once per session, in `efrit-tool-defs-history-file'."
  :type 'integer
  :group 'efrit-tool-defs)

(defcustom efrit-tool-defs-history-max-sequences 200
  "Most sequences remembered per project across sessions; the least recent go."
  :type 'integer
  :group 'efrit-tool-defs)

(defconst efrit-tool-defs-history-file-name "tool-patterns.json")

(defun efrit-tool-defs-history-file ()
  "Where the cross-session sequence counts live: in the data directory, by project."
  (efrit-config-data-file efrit-tool-defs-history-file-name))

(defvar efrit-tool-defs--history nil
  "The parsed history: ROOT -> (SEQUENCE-KEY -> (:sessions LIST :last TIME :noted BOOL)), or nil until read.")

(defun efrit-tool-defs--history ()
  "The history table, read from disk on first use."
  (or efrit-tool-defs--history
      (setq efrit-tool-defs--history
            (let ((file (efrit-tool-defs-history-file)))
              (or (and (file-readable-p file)
                       (condition-case err
                           (with-temp-buffer
                             (insert-file-contents file)
                             (let ((obj (json-parse-buffer :object-type 'hash-table :array-type 'list)))
                               (and (hash-table-p obj) obj)))
                         (error (efrit-log 'warn "tool patterns %s: unreadable (%s), starting empty"
                                           file (error-message-string err))
                                nil)))
                  (make-hash-table :test 'equal))))))

(defun efrit-tool-defs--history-save ()
  "Write the history to disk (mode 0600, through `efrit-settings-write-json')."
  (when efrit-tool-defs--history
    (condition-case err
        (efrit-settings-write-json (efrit-tool-defs-history-file)
                                   (efrit-settings--serializable efrit-tool-defs--history))
      (error (efrit-log 'warn "tool patterns: not saved: %s" (error-message-string err))))))

(defun efrit-tool-defs--history-root ()
  "The key the history is filed under: the project root, abbreviated."
  (abbreviate-file-name (file-name-as-directory
                         (or (ignore-errors (efrit-tool--get-project-root)) default-directory))))

(defun efrit-tool-defs--history-key (seq)
  "SEQ (a list of call keys) as the string the history is keyed by."
  (mapconcat #'identity seq " → "))

(defun efrit-tool-defs--history-record (seq session-id)
  "Count SEQ for SESSION-ID in the project's history; return its entry.
A session counts once per sequence.  Rotations are one sequence."
  (let* ((table (efrit-tool-defs--history))
         (root (efrit-tool-defs--history-root))
         (per-root (or (gethash root table)
                       (puthash root (make-hash-table :test 'equal) table)))
         (key (or (cl-some (lambda (r) (let ((k (efrit-tool-defs--history-key r)))
                                         (and (gethash k per-root) k)))
                           (efrit-tool-defs--rotations seq))
                  (efrit-tool-defs--history-key seq)))
         (entry (or (gethash key per-root)
                    (puthash key (let ((h (make-hash-table :test 'equal)))
                                   (puthash "sessions" nil h) (puthash "noted" :false h) h)
                             per-root)))
         (sessions (gethash "sessions" entry)))
    (unless (member session-id sessions)
      (puthash "sessions" (seq-take (cons session-id sessions) 50) entry)
      (puthash "last" (format-time-string "%FT%TZ" nil t) entry)
      ;; the least recently seen sequences go when the table is full
      (when (> (hash-table-count per-root) efrit-tool-defs-history-max-sequences)
        (let ((oldest (car (sort (hash-table-keys per-root)
                                 (lambda (a b) (string< (or (gethash "last" (gethash a per-root)) "")
                                                        (or (gethash "last" (gethash b per-root)) "")))))))
          (remhash oldest per-root)))
      (efrit-tool-defs--history-save))
    entry))

(defun efrit-tool-defs--history-noted-p (entry)
  (eq t (gethash "noted" entry)))

(defun efrit-tool-defs--history-mark-noted (entry)
  (puthash "noted" t entry)
  (efrit-tool-defs--history-save))

(defun efrit-tool-defs-history-reset (seq)
  "Forget that SEQ was noted, so a removed tool's routine can be proposed again."
  (when-let* ((per-root (gethash (efrit-tool-defs--history-root) (efrit-tool-defs--history))))
    (dolist (r (efrit-tool-defs--rotations seq))
      (when-let* ((entry (gethash (efrit-tool-defs--history-key r) per-root)))
        (puthash "noted" :false entry)))
    (efrit-tool-defs--history-save)))

(defconst efrit-tool-defs--recent-max 40)

(defun efrit-tool-defs--call-key (tool input)
  "TOOL's call reduced to its shape: name plus the head of an eval form or the
first word of a shell line.  Two calls with the same key are \"the same\"."
  (let ((get (lambda (k) (and (hash-table-p input) (gethash k input)))))
    (pcase tool
      ("eval_sexp"
       (let* ((expr (or (funcall get "expr") (and (stringp input) input) ""))
              (head (and (stringp expr) (string-match "\\`\\s-*(\\s-*\\([^][[:space:]()\"]+\\)" expr)
                         (match-string 1 expr))))
         (format "eval_sexp(%s)" (or head "?"))))
      ("shell_exec"
       (let* ((line (or (funcall get "command") (and (stringp input) input) ""))
              (word (and (stringp line) (car (split-string (string-trim line) "[[:space:]]+" t)))))
         (format "shell_exec(%s)" (or word "?"))))
      ("run_program"
       (format "run_program(%s)" (or (funcall get "program") "?")))
      (_ tool))))

(defun efrit-tool-defs--rotations (seq)
  "Every rotation of SEQ: the same routine seen from each of its calls."
  (cl-loop for i below (length seq)
           collect (append (seq-drop seq i) (seq-take seq i))))

(defun efrit-tool-defs--sequence-noted-p (id seq)
  "Non-nil when SEQ, or a rotation of it, was noted for session ID.
After the note, the next call extends the run by one and the detector
sees the same routine starting one call later."
  (let ((noted (gethash id efrit-tool-defs--noted)))
    (cl-some (lambda (r) (member r noted)) (efrit-tool-defs--rotations seq))))

(defun efrit-tool-defs--find-repeat (keys)
  "A sequence of 2 to 4 keys at the head of KEYS (most recent first) that
appears `efrit-tool-defs-repeat-threshold' times in a row, as a list in
call order; or nil."
  (cl-loop for len from 4 downto 2
           for needed = (* len efrit-tool-defs-repeat-threshold)
           when (>= (length keys) needed)
           thereis (let ((head (seq-take keys len)))
                     ;; n copies of one call are a loop, not a routine
                     (and (> (length (delete-dups (copy-sequence head))) 1)
                          (cl-loop for i from 1 below efrit-tool-defs-repeat-threshold
                                   always (equal head (seq-subseq keys (* i len) (* (1+ i) len))))
                          (reverse head)))))

(defun efrit-tool-defs--candidate-sequences (keys)
  "The 2- to 4-call sequences ending at the head of KEYS (most recent first),
in call order, each of more than one distinct call.  What a session
contributes to the cross-session count."
  (cl-loop for len from 2 to 4
           when (>= (length keys) len)
           for head = (seq-take keys len)
           when (> (length (delete-dups (copy-sequence head))) 1)
           collect (reverse head)))

(defun efrit-tool-defs--note (id seq why)
  "Publish the note for SEQ in session ID; WHY says which memory tripped.
Returns the text for the tool result."
  (push seq (gethash id efrit-tool-defs--noted))
  (let* ((pattern (efrit-tool-defs--history-key seq))
         (text (format "you ran %s %s; define_tool can make that one call the user approves once (list_tools shows what exists)"
                       pattern why)))
    (when (fboundp 'efrit-publish)
      (efrit-publish 'note `((:session-id . ,id) (:text . ,(concat "⚙ " text)) (:kind . tool-defs))))
    (efrit-log 'info "tool definitions: repetition noted for %s: %s (%s)" id pattern why)
    (format "\n[note: %s]" text)))

(defun efrit-tool-defs-watch (tool input &optional session-id)
  "Record TOOL's call; when a short sequence repeats, publish a note once.
Within the session: the same 2-4 calls `efrit-tool-defs-repeat-threshold'
times in a row.  Across sessions: the same calls in
`efrit-tool-defs-session-threshold' separate sessions of this project
\(the history file).  Returns the note text when one was made (the
dispatcher appends it to the result), else nil.  Calls to define_tool
and the definitions themselves are not watched, nor is the call that
ends a turn: a model that closes every turn with session_complete
\(Opus 5) made `read_file → session_complete' a routine across three
sessions, and the note landed in the completion message after its
Sources line (2026-12-11 live)."
  (when (and efrit-tool-defs-enabled
             (not (member tool efrit-tool-defs-unwatched-tools))
             (not (assoc tool efrit-tool-defs--active)))
    (let* ((id (or session-id (bound-and-true-p efrit-current-session-id)))
           (keys (cons (efrit-tool-defs--call-key tool input) (gethash id efrit-tool-defs--recent))))
      (puthash id (seq-take keys efrit-tool-defs--recent-max) efrit-tool-defs--recent)
      (or
       ;; the routine within this session
       (when-let* ((seq (efrit-tool-defs--find-repeat keys))
                   ((not (efrit-tool-defs--sequence-noted-p id seq))))
         (efrit-tool-defs--history-mark-noted (efrit-tool-defs--history-record seq id))
         (efrit-tool-defs--note id seq (format "%d times this session" efrit-tool-defs-repeat-threshold)))
       ;; the routine across sessions: every short sequence this call
       ;; completes counts once for this session; one that enough
       ;; sessions ran is noted, the longest first
       (cl-loop for seq in (reverse (efrit-tool-defs--candidate-sequences keys))
                for entry = (condition-case err
                                (efrit-tool-defs--history-record seq id)
                              (error (efrit-log 'warn "tool patterns: %s" (error-message-string err)) nil))
                thereis (and entry
                             (not (efrit-tool-defs--history-noted-p entry))
                             (not (efrit-tool-defs--sequence-noted-p id seq))
                             (>= (length (gethash "sessions" entry)) efrit-tool-defs-session-threshold)
                             (progn
                               (efrit-tool-defs--history-mark-noted entry)
                               (efrit-tool-defs--note id seq
                                                      (format "in %d separate sessions of this project"
                                                              (length (gethash "sessions" entry)))))))))))

(defun efrit-tool-defs-forget (&optional session-id)
  "Drop SESSION-ID's repetition memory."
  (let ((id (or session-id (bound-and-true-p efrit-current-session-id))))
    (remhash id efrit-tool-defs--recent)
    (remhash id efrit-tool-defs--noted)))

;;;; Showing the user

;;;###autoload
(defun efrit-tool-defs-show ()
  "Show the user-defined tools in force for the current project."
  (interactive)
  (require 'efrit-ui-helpers)
  (efrit-show-popup "*efrit user tools*"
                    (concat (efrit-tool-defs-list-text) "\n\nFiles: "
                            (mapconcat #'abbreviate-file-name (efrit-tool-defs--files) ", "))))

(declare-function efrit-show-popup "efrit-ui-helpers" (name text &optional mode))

(provide 'efrit-tool-defs)

;;; efrit-tool-defs.el ends here
