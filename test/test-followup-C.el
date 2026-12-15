;;; test-followup-C.el --- bin/efrit eval through the eval_sexp tool -*- lexical-binding: t; -*-

;;; Commentary:

;; Finding I9 of the 2026-12 adversarial review: `efrit-channel-eval-b64'
;; evaluated forms an external agent sent through bin/efrit with a bare
;; `eval', beside the guarded eval_sexp tool.  With efrit loaded the
;; channel now runs the payload as one call of that tool
;; (`efrit-do-execute-tool-as-turn'); without efrit it evaluates bare
;; and says so.  Fixtures: throwaway temp directories, a stubbed
;; dispatcher where the tool itself is not the subject.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'efrit-channel)
(require 'efrit-events)
(require 'efrit-sandbox)
(require 'efrit-sandbox-store)
(require 'efrit-sandbox-eval)
(require 'efrit-do-schema)
(require 'efrit-do-dispatch)
(require 'efrit-do-handlers)
(require 'efrit-do-circuit-breaker)
(require 'efrit-tools)
(require 'efrit-session)

(defvar efrit-project-root)
(defvar efrit-sandbox-store--loaded)
(defvar efrit-do--session-tool-count)
(defvar efrit-tools--eval-count)
(defvar efrit-deferred-supported)
(defvar efrit-repl-loop--tool-session)

(defvar test-followup-c--denied-form-ran nil
  "Set by the form of the denial test; must stay nil.")

(defun test-followup-c--b64 (text)
  "TEXT base64-encoded as bin/efrit sends it."
  (base64-encode-string (encode-coding-string text 'utf-8) t))

(defun test-followup-c--envelope (b64)
  "The JSON envelope B64 decodes to, as an alist with symbol keys."
  (json-parse-string (decode-coding-string (base64-decode-string b64) 'utf-8)
                     :object-type 'alist :null-object :null :false-object :false))

(defun test-followup-c--eval (text &optional no-snapshot)
  "The envelope of `efrit-channel-eval-b64' for the source TEXT."
  (test-followup-c--envelope (efrit-channel-eval-b64 (test-followup-c--b64 text) no-snapshot)))

(defmacro test-followup-c--with-efrit (&rest body)
  "Run BODY as in an Emacs with efrit loaded, the sandbox on and nobody to ask.
A temp project and data directory; no prompt function, so an unusual
request is denied; no session tables shared with other tests."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-followup-c-" t)))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-followup-c-data-" t)))
          (efrit-project-root root)
          (default-directory root)
          (efrit-sandbox-enabled t)
          (efrit-sandbox-default-project-grants '(read))
          (efrit-sandbox-request-function nil)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal))
          (efrit-session--locals (make-hash-table :test 'equal))
          (efrit-permission-policy nil)
          (efrit-permission-responder-function nil)
          (efrit-prompt-policy-function nil)
          (efrit-prompt--owner nil)
          (efrit-current-session-id nil))
     (unwind-protect
         (cl-letf (((symbol-function 'efrit-channel--efrit-loaded-p) (lambda () t)))
           ,@body)
       (delete-directory root t)
       (delete-directory efrit-data-directory t))))

;;; The route

(ert-deftest test-followup-c-channel-eval-goes-through-the-eval-sexp-tool ()
  "With efrit loaded the payload is one `eval_sexp' call through
`efrit-do--execute-tool': the item names the tool and carries the
source as `expr', one form as written, several wrapped in `progn'.
The envelope keeps its shape, with the tool's text as `value' and
`sandbox' \"efrit\".  Old code: the stub is never called and the form
is evaluated bare."
  (test-followup-c--with-efrit
    (let ((items nil))
      (cl-letf (((symbol-function 'efrit-do--execute-tool)
                 (lambda (item)
                   (push item items)
                   (efrit-tool-result-create :status 'ok :text "\n[Executed: x]\n[Result: 3]"))))
        (let ((env (test-followup-c--eval "(+ 1 2)" t)))
          (should (eq t (alist-get 'ok env)))
          (should (equal "efrit" (alist-get 'sandbox env)))
          (should (equal "\n[Executed: x]\n[Result: 3]" (alist-get 'value env)))
          (should (eq :null (alist-get 'error env)))
          (should (eq :null (alist-get 'snapshot env)))
          (should (stringp (alist-get 'messages env))))
        (should (= 1 (length items)))
        (should (equal "eval_sexp" (gethash "name" (car items))))
        (should (equal "(+ 1 2)" (gethash "expr" (gethash "input" (car items)))))
        ;; several forms: one expression for the tool
        (test-followup-c--eval "(setq a 1)\n(+ a 1)\n" t)
        (should (equal "(progn\n(setq a 1)\n(+ a 1)\n)"
                       (gethash "expr" (gethash "input" (car items)))))))))

(ert-deftest test-followup-c-channel-eval-runs-as-its-own-one-call-turn ()
  "The call runs as the channel's session, not as whatever session the
command loop was in: `efrit-current-session-id' is the channel's,
`efrit-deferred-supported' is off (nothing could resume a paused
call), the REPL's tool-session binding is cleared, a transcript note
names bin/efrit before the call, and a standing N or a tripped counter
from an earlier call does not reach this one."
  (test-followup-c--with-efrit
    (let* ((seen nil) (notes nil)
           (listener (lambda (event) (push (alist-get :text event) notes))))
      ;; leftovers of an earlier call, under the channel's own session
      (efrit-with-session efrit-channel-session-id
        (efrit-sandbox-deny-rest-of-turn)
        (setq efrit-do--session-tool-count 99
              efrit-tools--eval-count 99))
      (efrit-subscribe 'note listener)
      (unwind-protect
          (cl-letf (((symbol-function 'efrit-do--execute-tool)
                     (lambda (_item)
                       (setq seen (list :session efrit-current-session-id
                                        :deferred efrit-deferred-supported
                                        :tool-session (bound-and-true-p efrit-repl-loop--tool-session)
                                        :answer (efrit-sandbox-turn-answer)
                                        :count efrit-do--session-tool-count
                                        :evals efrit-tools--eval-count))
                       (efrit-tool-result-create :status 'ok :text "ok"))))
            (let ((efrit-current-session-id "some-model-session")
                  (efrit-repl-loop--tool-session 'a-repl-session)
                  (efrit-deferred-supported t))
              (test-followup-c--eval "(+ 1 2)" t)))
        (efrit-unsubscribe 'note listener))
      (should (equal efrit-channel-session-id (plist-get seen :session)))
      (should-not (plist-get seen :deferred))
      (should-not (plist-get seen :tool-session))
      (should-not (plist-get seen :answer))
      (should (= 0 (plist-get seen :count)))
      (should (= 0 (plist-get seen :evals)))
      (should (cl-some (lambda (text) (and (string-match-p "eval_sexp" text)
                                           (string-match-p "bin/efrit" text)
                                           (string-match-p "not by the model" text)))
                       notes)))))

(ert-deftest test-followup-c-channel-eval-denial-is-a-failed-envelope ()
  "The whole chain, no stubs: the sandbox is on and nobody is there to
ask, so the eval walker's elisp request is denied.  The form never
runs, the envelope is `ok' false with the denial text in `value' and
in `error', and `sandbox' says \"efrit\".  Old code: the form ran and
`ok' was true."
  (test-followup-c--with-efrit
    (let ((test-followup-c--denied-form-ran nil))
      (let ((env (test-followup-c--eval "(setq test-followup-c--denied-form-ran t)" t)))
        (should-not test-followup-c--denied-form-ran)
        (should (eq :false (alist-get 'ok env)))
        (should (equal "efrit" (alist-get 'sandbox env)))
        (should (string-prefix-p efrit-sandbox-denied-prefix (alist-get 'value env)))
        (should (equal "denied" (alist-get 'type (alist-get 'error env))))
        (should (equal (alist-get 'value env) (alist-get 'message (alist-get 'error env))))))))

(ert-deftest test-followup-c-channel-eval-asks-the-sandbox-and-runs-when-allowed ()
  "The whole chain with a prompt function: the request the user sees is
eval_sexp's, with the form as its detail; a once grant runs the form
and the tool's text comes back as `value'."
  (test-followup-c--with-efrit
    (let* ((requests nil)
           (efrit-sandbox-request-function
            (lambda (req) (push req requests) 'once)))
      (let ((env (test-followup-c--eval "(+ 20 22)" t)))
        (should (eq t (alist-get 'ok env)))
        (should (string-match-p "\\[Result: 42\\b" (alist-get 'value env)))
        (should (= 1 (length requests)))
        (should (equal "eval_sexp" (efrit-sandbox-request-tool (car requests))))
        (should (eq 'elisp (efrit-sandbox-request-cap (car requests))))
        (should (equal "(+ 20 22)" (efrit-sandbox-request-detail (car requests))))))))

(ert-deftest test-followup-c-channel-eval-quit-at-the-prompt-is-reported ()
  "q at efrit's prompt aborts the turn with a `quit' signal; the channel
reports it as an envelope (type `quit') instead of letting the signal
reach emacsclient."
  (test-followup-c--with-efrit
    (let ((efrit-sandbox-request-function
           (lambda (_req) (efrit-sandbox-abort-turn) nil)))
      (let ((env (test-followup-c--eval "(+ 1 1)" t)))
        (should (eq :false (alist-get 'ok env)))
        (should (equal "quit" (alist-get 'type (alist-get 'error env))))))))

;;; The bare mode

(ert-deftest test-followup-c-channel-eval-bare-without-efrit-says-so ()
  "Without efrit the forms run in turn, as before, and the envelope
says `sandbox' \"none\"; the dispatcher is not called and efrit is
not loaded for the purpose.  Reader errors and signals are data, as
before.  Old code: no `sandbox' key."
  (let ((dispatched nil))
    (cl-letf (((symbol-function 'efrit-channel--efrit-loaded-p) (lambda () nil))
              ((symbol-function 'efrit-do--execute-tool)
               (lambda (&rest _) (setq dispatched t) (efrit-tool-result-create :status 'ok :text "no"))))
      (let ((env (test-followup-c--eval "(setq test-followup-c--bare 1)\n(+ test-followup-c--bare 2)" t)))
        (should (eq t (alist-get 'ok env)))
        (should (equal "none" (alist-get 'sandbox env)))
        (should (equal "3" (alist-get 'value env)))
        (should (eq :null (alist-get 'error env))))
      (should-not dispatched)
      (let ((env (test-followup-c--eval "(+ 1" t)))
        (should (eq :false (alist-get 'ok env)))
        (should (equal "none" (alist-get 'sandbox env)))
        (should (equal "end-of-file" (alist-get 'type (alist-get 'error env)))))
      (let ((env (test-followup-c--eval "(car 1)" t)))
        (should (eq :false (alist-get 'ok env)))
        (should (equal "wrong-type-argument" (alist-get 'type (alist-get 'error env))))
        (should (eq :null (alist-get 'value env)))))))

(ert-deftest test-followup-c-channel-ping-reports-the-eval-mode ()
  "ping says how an eval would run (bin/efrit reads it to drop its
alarm under efrit, where a prompt to the user may be waiting)."
  (cl-letf (((symbol-function 'efrit-channel--efrit-loaded-p) (lambda () t)))
    (should (equal "efrit" (alist-get 'sandbox (test-followup-c--envelope (efrit-channel-ping-b64))))))
  (cl-letf (((symbol-function 'efrit-channel--efrit-loaded-p) (lambda () nil)))
    (should (equal "none" (alist-get 'sandbox (test-followup-c--envelope (efrit-channel-ping-b64)))))))

(ert-deftest test-followup-c-channel-loaded-check-is-efrit-or-the-dispatcher ()
  "The mode is decided by what the user loaded: the `efrit' feature or
the dispatcher.  This test Emacs has the dispatcher, so the check is
true here; with both absent (the bare daemon) it is false."
  (should (efrit-channel--efrit-loaded-p))
  ;; this suite loads parts of efrit, not the entry feature
  (should-not (featurep 'efrit))
  (cl-letf (((symbol-function 'efrit-do--execute-tool) nil))
    (should-not (efrit-channel--efrit-loaded-p))))

(ert-deftest test-followup-c-channel-source-expression ()
  "One form is passed as written (trimmed); several become one `progn'."
  (let ((forms (efrit-channel--read-forms "(a)")))
    (should (equal "(a)" (efrit-channel--source-expression " (a)\n" forms))))
  (let ((forms (efrit-channel--read-forms "(a) (b)")))
    (should (equal "(progn\n(a) (b)\n)" (efrit-channel--source-expression "(a) (b)" forms)))))

(provide 'test-followup-C)

;;; test-followup-C.el ends here
