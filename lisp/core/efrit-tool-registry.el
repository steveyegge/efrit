;;; efrit-tool-registry.el --- Tools contributed by other packages -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; efrit's built-in tools are `efrit-deftool' definitions
;; (efrit-tool-spec.el; the catalog is efrit-do-schema.el), compiled
;; into efrit.  A package outside efrit needs a way to offer the model
;; a tool of its own without patching that catalog.
;;
;; This module is that way.  `efrit-register-tool' takes one
;; description of a tool -- its name, what the model should know
;; about it, its input schema, the function that runs it, and its
;; permission class -- and the three consumers consult the registry
;; after the catalog: the schema getter appends registered tools, the
;; dispatcher falls back to the registry for names it does not know,
;; and the class lookup does the same.  Registration is idempotent
;; and can be undone.
;;
;; A registered tool's function receives the tool input as an alist
;; with string keys (the JSON object the model sent, converted from
;; the hash table efrit uses internally) and returns a string, which
;; becomes the tool result.  Errors are caught and returned as an
;; error result, so a buggy tool cannot end the turn.
;;
;; Nothing here decides anything: the model chooses when to call a
;; tool, and consent stays with the sandbox (the tool function is
;; expected to call `efrit-sandbox-check' as efrit's own tools do,
;; with the capability the tool needs; a `read' tool that only reads
;; the package's own data needs none).
;;
;; A tool is offered everywhere (ROOT nil) or in one project (ROOT a
;; directory): efrit-tool-defs registers a project's `.efrit/tools.json'
;; under that project's root.  The schema, the dispatcher and the class
;; lookup see, for the session whose code runs (its project root is
;; `efrit-project-root' there), the global tools plus its own root's,
;; and a root's tool shadows a global one of the same name.  Two
;; projects may define the same name; neither sees the other's.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-tool-spec)   ; the built-in names a registration may not take
(require 'efrit-tool-utils)  ; efrit-tool--get-project-root

(declare-function efrit-log "efrit-log")

(cl-defstruct (efrit-registered-tool (:constructor efrit-registered-tool--create))
  "A tool offered to the model by a package outside efrit."
  name          ; string, the tool name the model calls
  description   ; string shown to the model
  input-schema  ; alist, JSON schema of the tool input (\"type\" \"object\" ...)
  function      ; (lambda (input-alist)) -> string
  class         ; permission class: read, write, exec, net, control
  package       ; symbol naming the registering package, for listings
  root)         ; nil: offered in every project; else the project root (a directory name)

(defvar efrit-tool-registry nil
  "Alist of (NAME . `efrit-registered-tool') contributed by other packages.
Maintained by `efrit-register-tool' and `efrit-unregister-tool'; the
schema, dispatch and permission tables read it.  One NAME may appear
once per root (`efrit-registered-tool-root'): once globally and once
per project that defines it.")

(defun efrit-tool-registry--upgrade (tool)
  "TOOL rebuilt with the current slots when it predates them, else TOOL itself.
A reload re-evaluates the struct while `efrit-tool-registry' keeps the
entries other packages made before it; an accessor for a slot added
since would signal on the next request.  Slots the old record has are
copied by position, the new ones stay nil."
  (let ((fresh (efrit-registered-tool--create)))
    (if (= (length tool) (length fresh))
        tool
      (dotimes (i (min (length tool) (length fresh)))
        (aset fresh i (aref tool i)))
      fresh)))

(setq efrit-tool-registry
      (mapcar (lambda (entry) (cons (car entry) (efrit-tool-registry--upgrade (cdr entry))))
              efrit-tool-registry))

(defun efrit-tool-registry--root (root)
  "ROOT as the registry keys it: a directory name, or nil for every project."
  (and root (file-name-as-directory (expand-file-name root))))

(defun efrit-tool-registry-current-root ()
  "The project root of the code running now, as the registry keys it, or nil.
Inside a session's turn that is the session's root
\(`efrit-repl-loop--with-session' binds `efrit-project-root')."
  (ignore-errors (efrit-tool-registry--root (efrit-tool--get-project-root))))

(defun efrit-tool-registry--entry (name root)
  "The registry entry (NAME . tool) registered exactly for ROOT, or nil."
  (cl-find-if (lambda (entry)
                (and (equal (car entry) name)
                     (equal (efrit-registered-tool-root (cdr entry)) root)))
              efrit-tool-registry))

(cl-defun efrit-register-tool (name &key description input-schema function
                                    (class 'read) package root)
  "Offer the model a tool NAME implemented by FUNCTION.
DESCRIPTION is what the model reads to decide when to use it.
INPUT-SCHEMA is the JSON schema of the input as an alist in the shape
efrit uses for its own tools, for example

  \\='((\"type\" . \"object\")
    (\"properties\" . ((\"query\" . ((\"type\" . \"string\")
                                 (\"description\" . \"Gmail search\")))))
    (\"required\" . [\"query\"]))

FUNCTION takes one argument, the input as an alist with string keys,
and returns a string.  CLASS is the permission class (`read' by
default; `write', `exec', `net' or `control'), which decides whether
external review looks at the call.  PACKAGE names the registering
package for `efrit-list-registered-tools'.  ROOT, when given, offers
the tool in that project only; a session elsewhere neither sees nor
can call it.

Registering a NAME again for the same ROOT replaces the earlier
registration.  A NAME that collides with one of efrit's own tools is
refused: those come first in dispatch and the registration would
never be reached."
  (unless (and (stringp name)
               (let ((case-fold-search nil))
                 (string-match-p "\\`[a-z][a-z0-9_]*\\'" name)))
    (error "efrit-register-tool: NAME must be a lowercase identifier, got %S" name))
  (unless (functionp function)
    (error "efrit-register-tool: %s needs a FUNCTION" name))
  (unless (memq class '(read write exec net control))
    (error "efrit-register-tool: %s: unknown class %S" name class))
  (when (efrit-tool-registry--builtin-p name)
    (error "efrit-register-tool: %s is one of efrit's own tools" name))
  (let* ((root (efrit-tool-registry--root root))
         (tool (efrit-registered-tool--create
                :name name :description (or description "")
                :input-schema (or input-schema '(("type" . "object") ("properties" . ())))
                :function function :class class :package package :root root))
         (old (efrit-tool-registry--entry name root)))
    (if old
        (setcdr old tool)
      (push (cons name tool) efrit-tool-registry))
    (when (fboundp 'efrit-log)
      (efrit-log 'debug "registered tool %s (%s) from %s%s" name class package
                 (if root (format " for %s" (abbreviate-file-name root)) "")))
    tool))

(defun efrit-unregister-tool (name &optional root)
  "Withdraw tool NAME as registered for ROOT (nil: the global one).
Return non-nil if it was registered."
  (when-let* ((entry (efrit-tool-registry--entry name (efrit-tool-registry--root root))))
    (setq efrit-tool-registry (delq entry efrit-tool-registry))
    entry))

(defun efrit-unregister-package-tools (package)
  "Withdraw every tool PACKAGE registered, for every root.  Return the names withdrawn."
  (let (names)
    (dolist (entry efrit-tool-registry)
      (when (eq (efrit-registered-tool-package (cdr entry)) package)
        (push (car entry) names)))
    (setq efrit-tool-registry
          (cl-remove-if (lambda (entry) (eq (efrit-registered-tool-package (cdr entry)) package))
                        efrit-tool-registry))
    names))

(defun efrit-tool-registry-withdraw (package root)
  "Withdraw the tools PACKAGE registered for ROOT (nil: its global ones).
Other roots' tools of PACKAGE stay.  Return the names withdrawn."
  (let ((root (efrit-tool-registry--root root))
        (names nil))
    (setq efrit-tool-registry
          (cl-remove-if (lambda (entry)
                          (let ((tool (cdr entry)))
                            (when (and (eq (efrit-registered-tool-package tool) package)
                                       (equal (efrit-registered-tool-root tool) root))
                              (push (car entry) names)
                              t)))
                        efrit-tool-registry))
    names))

(defun efrit-registered-tool-get (name &optional root)
  "The `efrit-registered-tool' called NAME as seen from ROOT, or nil.
ROOT defaults to the project root of the code running now
\(`efrit-tool-registry-current-root'); the tool registered for that
root wins over a global one of the same name.  Another root's tool is
never returned."
  (let ((root (if root (efrit-tool-registry--root root) (efrit-tool-registry-current-root))))
    (cdr (or (and root (efrit-tool-registry--entry name root))
             (efrit-tool-registry--entry name nil)))))

(defun efrit-tool-registry--builtin-p (name)
  "Non-nil if NAME is one of efrit's own tools (an `efrit-deftool')."
  (and (efrit-tool-spec-get name) t))

(defun efrit-tool-registry-visible (&optional root)
  "The tools a session in ROOT sees, in registration order.
ROOT defaults to the current root.  The root's own tools and the
global ones, a root's tool shadowing a global one of its name."
  (let* ((root (if root (efrit-tool-registry--root root) (efrit-tool-registry-current-root)))
         (own (and root
                   (cl-remove-if-not (lambda (tool) (equal (efrit-registered-tool-root tool) root))
                                     (mapcar #'cdr (reverse efrit-tool-registry)))))
         (own-names (mapcar #'efrit-registered-tool-name own)))
    (append own
            (cl-remove-if-not (lambda (tool)
                                (and (null (efrit-registered-tool-root tool))
                                     (not (member (efrit-registered-tool-name tool) own-names))))
                              (mapcar #'cdr (reverse efrit-tool-registry))))))

(defun efrit-tool-registry-schema (&optional root)
  "The tools visible from ROOT as schema entries, in the shape of `efrit-tool-specs-schema'.
A list, for appending to that vector.  ROOT defaults to the current
root (`efrit-tool-registry-visible')."
  (mapcar (lambda (tool)
            `(("name" . ,(efrit-registered-tool-name tool))
              ("description" . ,(efrit-registered-tool-description tool))
              ("input_schema" . ,(efrit-registered-tool-input-schema tool))))
          (efrit-tool-registry-visible root)))

(defun efrit-tool-registry-input->alist (input)
  "INPUT (a hash table, alist, string or nil) as an alist with string keys."
  (cond
   ((hash-table-p input)
    (let (out)
      (maphash (lambda (k v) (push (cons (format "%s" k) v) out)) input)
      (nreverse out)))
   ((stringp input) (list (cons "input" input)))
   ((listp input) input)
   (t nil)))

(defun efrit-tool-registry-dispatch (name input)
  "Run registered tool NAME on INPUT; return its result string, or nil if unknown.
Errors in the tool become an error result: the model is told and the
turn continues."
  (when-let* ((tool (efrit-registered-tool-get name)))
    (condition-case err
        (let ((result (efrit-tool-registry--with-user-context
                       (lambda ()
                         (funcall (efrit-registered-tool-function tool)
                                  (efrit-tool-registry-input->alist input))))))
          (cond ((stringp result) result)
                ((null result) "")
                (t (format "%S" result))))
      ;; the user said no at a sandbox prompt inside the tool: the
      ;; dispatcher turns that into the denied result, not a failure
      (efrit-sandbox-denied (signal (car err) (cdr err)))
      ((debug error)
       (when (fboundp 'efrit-log)
         (efrit-log 'warn "registered tool %s failed: %s" name (error-message-string err)))
       (format "\n[Error: %s failed: %s]" name (error-message-string err))))))

(declare-function efrit-context-target-buffer "efrit-context-sources")

(defun efrit-tool-registry--with-user-context (thunk)
  "Call THUNK with the user's target buffer current.
A tool runs from a process sentinel, in whatever buffer happened to be
current; a registered tool that reads \"the current buffer\" (a mail
reader's article, the file being edited) means the user's.  The
project root is already the session's (`efrit-repl-loop--with-session');
`default-directory' follows the target buffer only when the session
set none.  After claude-code-ide's with-session-context (2026-09-28)."
  (let ((target (and (require 'efrit-context-sources nil t)
                     (fboundp 'efrit-context-target-buffer)
                     (efrit-context-target-buffer))))
    (if (buffer-live-p target)
        (let ((dir default-directory))
          (with-current-buffer target
            (let ((default-directory dir))
              (funcall thunk))))
      (funcall thunk))))

(defun efrit-tool-registry-class (name)
  "Permission class of registered tool NAME, or nil if not registered."
  (when-let* ((tool (efrit-registered-tool-get name)))
    (efrit-registered-tool-class tool)))

;;;###autoload
(defun efrit-list-registered-tools ()
  "Show the tools other packages have registered with efrit."
  (interactive)
  (if (null efrit-tool-registry)
      (message "efrit: no registered tools")
    (with-current-buffer (get-buffer-create "*efrit registered tools*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%-28s %-8s %-16s %-24s %s\n" "tool" "class" "package" "project" "description"))
        (dolist (entry (reverse efrit-tool-registry))
          (let ((tool (cdr entry)))
            (insert (format "%-28s %-8s %-16s %-24s %s\n"
                            (efrit-registered-tool-name tool)
                            (efrit-registered-tool-class tool)
                            (or (efrit-registered-tool-package tool) "")
                            (if-let* ((root (efrit-registered-tool-root tool)))
                                (abbreviate-file-name root)
                              "(every)")
                            (car (split-string (efrit-registered-tool-description tool) "\n"))))))
        (goto-char (point-min))
        (special-mode))
      (pop-to-buffer (current-buffer)))))

(provide 'efrit-tool-registry)

;;; efrit-tool-registry.el ends here
