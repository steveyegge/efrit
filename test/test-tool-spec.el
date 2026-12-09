;;; test-tool-spec.el --- efrit-deftool: one definition, three consumers -*- lexical-binding: t; -*-

;;; Commentary:

;; The parameter form to JSON Schema rules, what a bad definition is
;; refused for, that a redefinition keeps its place in the schema, that
;; hidden tools dispatch but are not offered, and the catalog
;; invariants: every built-in tool's handler exists, and the schema,
;; the dispatcher and the class lookup read the same definitions.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'efrit-tool-spec)

(defmacro test-tool-spec--isolated (&rest body)
  "BODY with an empty, throwaway catalog."
  (declare (indent 0))
  `(let ((efrit-tool-specs nil) (efrit-tool-spec--schema-cache nil))
     ,@body))

(defun test-tool-spec--get (key alist) (alist-get key alist nil nil #'equal))

(ert-deftest test-tool-spec-param-forms-become-json-schema ()
  "Every type form maps onto the JSON Schema shape the API has always received."
  (test-tool-spec--isolated
    (efrit-deftool "t_all"
      :handler ignore :class read :description "all the types"
      :params ((s string "a string" :required t)
               (i integer "an integer")
               (n number)
               (b boolean "a flag")
               (free object "any object")
               (kind (enum "a" "b") "one of two" :required t)
               (names (array string) "strings")
               (rows (array (object (line integer "line" :required t) (note string)))
                     "annotations")
               (nested (object (inner (enum "x" "y"))) "an object with no required member")))
    (let* ((entry (efrit-tool-spec-schema-entry (efrit-tool-spec-get "t_all")))
           (input (test-tool-spec--get "input_schema" entry))
           (props (test-tool-spec--get "properties" input)))
      (should (equal "t_all" (test-tool-spec--get "name" entry)))
      (should (equal "all the types" (test-tool-spec--get "description" entry)))
      (should (equal "object" (test-tool-spec--get "type" input)))
      (should (equal ["s" "kind"] (test-tool-spec--get "required" input)))
      (should (equal '(("type" . "string") ("description" . "a string")) (test-tool-spec--get "s" props)))
      (should (equal '(("type" . "number")) (test-tool-spec--get "n" props)))
      (should (equal '(("type" . "object") ("description" . "any object")) (test-tool-spec--get "free" props)))
      (should (equal '(("type" . "string") ("enum" . ["a" "b"]) ("description" . "one of two"))
                     (test-tool-spec--get "kind" props)))
      (should (equal '(("type" . "array") ("items" . (("type" . "string"))) ("description" . "strings"))
                     (test-tool-spec--get "names" props)))
      ;; a nested object: required present only when some member is required
      (let ((items (test-tool-spec--get "items" (test-tool-spec--get "rows" props))))
        (should (equal "object" (test-tool-spec--get "type" items)))
        (should (equal ["line"] (test-tool-spec--get "required" items)))
        (should (equal '(("type" . "string")) (test-tool-spec--get "note" (test-tool-spec--get "properties" items)))))
      (should-not (assoc "required" (test-tool-spec--get "nested" props)))
      ;; it is JSON the encoder accepts
      (should (stringp (json-encode entry))))))

(ert-deftest test-tool-spec-no-parameters-and-all-optional ()
  "No parameters: properties nil (as the API always got) and no required key.
Parameters but none required: an empty required vector."
  (test-tool-spec--isolated
    (efrit-deftool "t_none" :handler ignore :args :none)
    (efrit-deftool "t_opt" :handler ignore :params ((limit integer "cap")))
    (let ((none (efrit-tool-spec-input-schema (efrit-tool-spec-get "t_none")))
          (opt (efrit-tool-spec-input-schema (efrit-tool-spec-get "t_opt"))))
      (should (equal '(("type" . "object") ("properties")) none))
      (should (equal [] (test-tool-spec--get "required" opt))))))

(ert-deftest test-tool-spec-bad-definitions-are-refused-with-the-reason ()
  (test-tool-spec--isolated
    (dolist (case '(("Tool_Name" (:handler ignore) "lowercase identifier")
                    ("t" (:handler ignore :params ((p strang))) "unknown type")
                    ("t" (:handler ignore :params ((p (enum 1 2)))) "enum values must be strings")
                    ("t" (:handler ignore :params ((p string) (p integer))) "defined twice")
                    ("t" (:handler ignore :params ((p string :optional t))) "unknown parameter option")
                    ("t" (:handler ignore :params ((9lives string))) "identifier")
                    ("t" (:handler ignore :class admin) ":class")
                    ("t" (:handler ignore :args :magic) ":args")
                    ("t" (:class read) ":handler")
                    ("t" (:handler ignore :colour "red") "unknown option")))
      (pcase-let ((`(,name ,props ,why) case))
        (let ((err (should-error (apply #'efrit-tool-spec-define name props))))
          (should (string-match-p (regexp-quote why) (error-message-string err))))))
    ;; camelCase parameter names are wire names the model already uses
    (should (efrit-deftool "t_camel" :handler ignore :params ((activeForm string))))))

(ert-deftest test-tool-spec-redefinition-keeps-schema-order ()
  "A reload re-evaluates every definition; the schema order, part of the
cached request prefix, must not change, and the cache must refresh."
  (test-tool-spec--isolated
    (efrit-deftool "t_a" :handler ignore :description "a")
    (efrit-deftool "t_b" :handler ignore :description "b")
    (efrit-deftool "t_c" :handler ignore :description "c")
    (let ((before (efrit-tool-specs-schema)))
      (should (equal '("t_a" "t_b" "t_c") (efrit-tool-spec-names)))
      (should (eq before (efrit-tool-specs-schema)))   ; cached
      (efrit-deftool "t_a" :handler ignore :description "a, again")
      (should (equal '("t_a" "t_b" "t_c") (efrit-tool-spec-names)))
      (let ((after (efrit-tool-specs-schema)))
        (should-not (eq before after))
        (should (equal "a, again" (test-tool-spec--get "description" (aref after 0))))))))

(ert-deftest test-tool-spec-hidden-tools-dispatch-but-are-not-offered ()
  (test-tool-spec--isolated
    (efrit-deftool "t_shown" :handler ignore)
    (efrit-deftool "t_alias" :handler ignore :hidden t :class write)
    (should (equal '("t_shown") (efrit-tool-spec-names)))
    (should (equal '("t_shown" "t_alias") (efrit-tool-spec-names t)))
    (should (= 1 (length (efrit-tool-specs-schema))))
    (should (efrit-tool-spec-get "t_alias"))
    (should (eq 'write (efrit-tool-spec-class-of "t_alias")))
    (should-not (efrit-tool-spec-class-of "t_nothing"))))

;;;; The catalog

(ert-deftest test-tool-spec-catalog-handlers-exist-and-consumers-agree ()
  "Every built-in tool names a handler that exists once efrit is loaded;
the schema, the dispatcher and the class lookup see the same tools."
  (require 'efrit-do)
  (require 'efrit-do-schema)
  (require 'efrit-permissions)
  (should (>= (length (efrit-tool-spec-names)) 68))
  (dolist (spec efrit-tool-specs)
    (should (fboundp (efrit-tool-spec-handler spec)))
    (should (memq (efrit-tool-spec-class spec) efrit-tool-spec-classes))
    (should (memq (efrit-tool-spec-args spec) efrit-tool-spec-args-shapes)))
  ;; the schema the request carries is the catalog's visible part
  (let ((schema (efrit-do--get-current-tools-schema)))
    (dolist (name (efrit-tool-spec-names))
      (should (cl-find name schema :key (lambda (e) (test-tool-spec--get "name" e)) :test #'equal)))
    (dolist (name (cl-set-difference (efrit-tool-spec-names t) (efrit-tool-spec-names) :test #'equal))
      (should-not (cl-find name schema :key (lambda (e) (test-tool-spec--get "name" e)) :test #'equal))))
  ;; the permission class comes from the definition
  (should (eq 'exec (efrit-permission-tool-class "eval_sexp")))
  (should (eq 'write (efrit-permission-tool-class "edit_file")))
  (should (eq 'net (efrit-permission-tool-class "fetch_url")))
  (should (eq 'control (efrit-permission-tool-class "todo_write")))
  (should (eq 'read (efrit-permission-tool-class "read_file")))
  ;; the hidden aliases dispatch
  (should (efrit-tool-spec-get "create_buffer"))
  (should (eq 'write (efrit-permission-tool-class "set_project_root")))
  ;; a user override wins over the definition
  (let ((efrit-permission-tool-classes '(("fetch_url" . exec))))
    (should (eq 'exec (efrit-permission-tool-class "fetch_url"))))
  ;; the whole thing encodes
  (should (> (length (json-encode (efrit-tool-specs-schema))) 50000)))

(ert-deftest test-tool-spec-catalog-is-byte-stable-across-calls ()
  "Two requests in a row carry the same tool bytes (the API caches on them)."
  (require 'efrit-do-schema)
  (should (string= (json-encode (efrit-do--get-current-tools-schema))
                   (json-encode (efrit-do--get-current-tools-schema)))))

(provide 'test-tool-spec)
;;; test-tool-spec.el ends here
