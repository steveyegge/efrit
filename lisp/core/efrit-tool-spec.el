;;; efrit-tool-spec.el --- One definition per tool: schema, dispatch, class -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.34.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Until 0.33 a built-in tool was three entries in three tables kept
;; by hand: its JSON schema for the model, its handler and argument
;; shape (a dispatch alist) and its permission class (the default of
;; `efrit-permission-tool-classes', now the user's overrides).  Nothing
;; checked that the three agreed, and the schema was written as the
;; alists the API wants, which no other consumer can read.
;;
;; `efrit-deftool' is the one entry.  It names the tool, describes it
;; for the model, lists its parameters as Lisp data, names the handler
;; and its argument shape, and gives the permission class.  From that
;; the schema vector, the dispatch lookup and the class lookup are
;; derived; `efrit-do-schema.el' is the catalog of definitions.
;;
;; A parameter is (NAME TYPE [DESCRIPTION] [:required t]).  A TYPE is
;; one of the symbols `string', `integer', `number', `boolean',
;; `object' (free-form), or one of the forms (enum "a" "b" ...) -- a
;; string with those values -- (array TYPE) and (object PARAM...)
;; with declared members.  That is the whole language:
;; every tool efrit ships fits it, and a definition that does not is
;; refused at load time with the reason, not silently sent to the
;; model as a schema it will misread.
;;
;; The JSON Schema emitted for a tool is the alist shape the API layer
;; always sent, so the wire bytes do not change with this file.  A
;; later host that is not Emacs reads the same definitions through
;; `efrit-tool-spec-schema-entry'.

;;; Code:

(require 'cl-lib)

(cl-defstruct (efrit-tool-spec (:constructor efrit-tool-spec--create)
                               (:copier nil))
  "A built-in tool: what the model sees, how it runs, what it may do."
  (name nil :documentation "The tool name the model calls, a string.")
  (description nil :documentation "What the model reads to decide when to use it.")
  (params nil :documentation "Parameters as (NAME TYPE [DESCRIPTION] [:required t]) forms.")
  (class 'read :documentation "Permission class: read, write, exec, net or control.")
  (handler nil :documentation "Symbol of the function that runs the tool.")
  (args :tool-input :documentation "What the handler takes: :input-str, :tool-input, :both or :none.")
  (hidden nil :documentation "Non-nil: dispatchable but not offered to the model."))

(defconst efrit-tool-spec-classes '(read write exec net control)
  "The permission classes a tool can have.")

(defconst efrit-tool-spec-args-shapes '(:input-str :tool-input :both :none)
  "How a handler receives the tool input (see `efrit-do--dispatch-tool').")

(defconst efrit-tool-spec-scalar-types '(string integer number boolean object)
  "Parameter types that map one to one onto a JSON Schema type.
A bare `object' is a free-form JSON object (no declared members);
\(object PARAM...) declares them.")

(defvar efrit-tool-specs nil
  "The built-in tools, as `efrit-tool-spec' structs, in definition order.
Definition order is schema order, and schema order is part of the
bytes the API caches a request prefix by, so a redefinition keeps its
place (`efrit-tool-spec-define').")

(defvar efrit-tool-spec--schema-cache nil
  "The schema vector of the visible tools, or nil when a definition changed.")

;;;; Validation

(defun efrit-tool-spec--check-name (name what &optional any-case)
  "Signal unless NAME is an identifier; WHAT names the context.
A tool name is lowercase, as `efrit-register-tool' requires.  With
ANY-CASE a parameter name may carry capitals: the wire already has
`activeForm', and the model types what the schema says."
  (unless (and (stringp name)
               (let ((case-fold-search nil))
                 (string-match-p (if any-case "\\`[A-Za-z_][A-Za-z0-9_]*\\'" "\\`[a-z][a-z0-9_]*\\'")
                                 name)))
    (error "efrit-deftool: %s must be a%s identifier, got %S"
           what (if any-case "n" " lowercase") name)))

(defun efrit-tool-spec--check-type (type where)
  "Signal unless TYPE is a type form; WHERE names the parameter for the message."
  (pcase type
    ((pred (lambda (s) (memq s efrit-tool-spec-scalar-types))) t)
    (`(enum . ,values)
     (unless (and values (cl-every #'stringp values))
       (error "efrit-deftool: %s: enum values must be strings, got %S" where values)))
    (`(array ,item) (efrit-tool-spec--check-type item (concat where "[]")))
    (`(object . ,params) (efrit-tool-spec--check-params params where))
    (_ (error "efrit-deftool: %s: unknown type %S (one of %s, (enum ...), (array TYPE), (object PARAM...))"
              where type (mapconcat #'symbol-name efrit-tool-spec-scalar-types ", ")))))

(defun efrit-tool-spec--check-params (params where)
  "Signal unless PARAMS are well-formed parameter forms under WHERE."
  (let ((seen nil))
    (dolist (p params)
      (unless (consp p)
        (error "efrit-deftool: %s: a parameter is a list (NAME TYPE ...), got %S" where p))
      (pcase-let ((`(,name ,type . ,rest) p))
        (let ((name (if (symbolp name) (symbol-name name) name)))
          (efrit-tool-spec--check-name name (format "%s: parameter name" where) t)
          (when (member name seen)
            (error "efrit-deftool: %s: parameter %s defined twice" where name))
          (push name seen)
          (efrit-tool-spec--check-type type (format "%s.%s" where name))
          (when (stringp (car rest)) (setq rest (cdr rest)))
          (while rest
            (unless (memq (car rest) '(:required))
              (error "efrit-deftool: %s.%s: unknown parameter option %S" where name (car rest)))
            (setq rest (cddr rest))))))))

;;;; Definition

(defun efrit-tool-spec-define (name &rest props)
  "Define or redefine the built-in tool NAME from PROPS; return the spec.
PROPS are the keywords of `efrit-deftool'.  A redefinition replaces
the earlier spec in place, so the schema order is stable across an
`efrit-reload'."
  (efrit-tool-spec--check-name name "tool name")
  (let* ((description (or (plist-get props :description) ""))
         (params (plist-get props :params))
         (class (or (plist-get props :class) 'read))
         (handler (plist-get props :handler))
         (args (or (plist-get props :args) :tool-input))
         (hidden (plist-get props :hidden)))
    (dolist (k (cl-loop for (k _v) on props by #'cddr collect k))
      (unless (memq k '(:description :params :class :handler :args :hidden))
        (error "efrit-deftool: %s: unknown option %S" name k)))
    (unless (stringp description)
      (error "efrit-deftool: %s: :description must be a string" name))
    (efrit-tool-spec--check-params params name)
    (unless (memq class efrit-tool-spec-classes)
      (error "efrit-deftool: %s: :class %S is not one of %S" name class efrit-tool-spec-classes))
    (unless (and handler (symbolp handler))
      (error "efrit-deftool: %s: :handler must be a function symbol" name))
    (unless (memq args efrit-tool-spec-args-shapes)
      (error "efrit-deftool: %s: :args %S is not one of %S" name args efrit-tool-spec-args-shapes))
    (let ((spec (efrit-tool-spec--create :name name :description description
                                         :params params :class class
                                         :handler handler :args args :hidden hidden))
          (cell (cl-member name efrit-tool-specs :key #'efrit-tool-spec-name :test #'equal)))
      (if cell
          (setcar cell spec)
        (setq efrit-tool-specs (append efrit-tool-specs (list spec))))
      (setq efrit-tool-spec--schema-cache nil)
      spec)))

(defmacro efrit-deftool (name &rest props)
  "Define built-in tool NAME (a string) for the model, the dispatcher and the permission check.
PROPS:
  :description STRING   what the model reads; the schema description
  :params (PARAM...)    each (NAME TYPE [DESCRIPTION] [:required t]); TYPE is string,
                        integer, number, boolean, object, (enum \"a\" ...), (array TYPE)
                        or (object PARAM...)
  :class SYMBOL         read (default), write, exec, net or control
  :handler SYMBOL       the function that runs the tool
  :args KEYWORD         :input-str, :tool-input (default), :both or :none
  :hidden BOOLEAN       dispatchable but not sent to the model (aliases, plumbing)
Every option is data, not evaluated: a handler is written as a bare
symbol and parameters as literal lists."
  (declare (indent 1))
  `(apply #'efrit-tool-spec-define ,name ',props))

(defun efrit-tool-spec-get (name)
  "The `efrit-tool-spec' called NAME, hidden ones included, or nil."
  (cl-find name efrit-tool-specs :key #'efrit-tool-spec-name :test #'equal))

(defun efrit-tool-spec-names (&optional hidden)
  "Names of the built-in tools in schema order; with HIDDEN, the hidden ones too."
  (cl-loop for spec in efrit-tool-specs
           when (or hidden (not (efrit-tool-spec-hidden spec)))
           collect (efrit-tool-spec-name spec)))

(defun efrit-tool-spec-class-of (name)
  "Permission class of built-in tool NAME, or nil when NAME is not one."
  (when-let* ((spec (efrit-tool-spec-get name)))
    (efrit-tool-spec-class spec)))

;;;; JSON Schema

(defun efrit-tool-spec--type-schema (type)
  "TYPE as a JSON Schema alist (without a description)."
  (pcase type
    ((pred symbolp) `(("type" . ,(symbol-name type))))
    (`(enum . ,values) `(("type" . "string") ("enum" . ,(vconcat values))))
    (`(array ,item) `(("type" . "array") ("items" . ,(efrit-tool-spec--type-schema item))))
    (`(object . ,params) (efrit-tool-spec--object-schema params nil))))

(defun efrit-tool-spec--param-schema (param)
  "PARAM (NAME TYPE [DESCRIPTION] ...) as (\"name\" . SCHEMA-ALIST)."
  (pcase-let* ((`(,name ,type . ,rest) param)
               (description (and (stringp (car rest)) (car rest)))
               (schema (efrit-tool-spec--type-schema type)))
    (cons (if (symbolp name) (symbol-name name) name)
          (if description (append schema `(("description" . ,description))) schema))))

(defun efrit-tool-spec--required (params)
  "Names of the PARAMS marked :required, as a vector."
  (vconcat
   (cl-loop for p in params
            when (plist-get (let ((rest (cddr p))) (if (stringp (car rest)) (cdr rest) rest)) :required)
            collect (let ((n (car p))) (if (symbolp n) (symbol-name n) n)))))

(defun efrit-tool-spec--object-schema (params top)
  "An object schema over PARAMS.
At TOP level (a tool's input) \"required\" is always present when there
are parameters, as the API has always received it; a nested object
carries it only when some member is required."
  (let ((required (efrit-tool-spec--required params)))
    `(("type" . "object")
      ("properties" . ,(mapcar #'efrit-tool-spec--param-schema params))
      ,@(when (or (and top params) (> (length required) 0))
          `(("required" . ,required))))))

(defun efrit-tool-spec-input-schema (spec)
  "SPEC's input schema as the alist the API layer sends."
  (efrit-tool-spec--object-schema (efrit-tool-spec-params spec) t))

(defun efrit-tool-spec-schema-entry (spec)
  "SPEC as one element of the tools array: name, description, input_schema."
  `(("name" . ,(efrit-tool-spec-name spec))
    ("description" . ,(efrit-tool-spec-description spec))
    ("input_schema" . ,(efrit-tool-spec-input-schema spec))))

(defun efrit-tool-specs-schema ()
  "The visible built-in tools as the schema vector the model receives.
Cached until a definition changes; callers that modify an entry
\(budget hints) copy it first, as `efrit-do--inject-budget-hints' does."
  (or efrit-tool-spec--schema-cache
      (setq efrit-tool-spec--schema-cache
            (vconcat (cl-loop for spec in efrit-tool-specs
                              unless (efrit-tool-spec-hidden spec)
                              collect (efrit-tool-spec-schema-entry spec))))))

(provide 'efrit-tool-spec)

;;; efrit-tool-spec.el ends here
