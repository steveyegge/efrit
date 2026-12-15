;;; test-followup-I.el --- integration of the 0.37.0 follow-up batch -*- lexical-binding: t; -*-

;;; Commentary:

;; The cross-file pieces that joined the five follow-up batches (T, P,
;; C, S, K) into one release: the sandbox request carries the external
;; caller, the permissions listing reads project files without the
;; confirmation prompt, and `efrit-version' loads clean under the
;; top-level lint.  Throwaway directories only.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-settings)
(require 'efrit-sandbox)
(require 'efrit-sandbox-ui)
(require 'efrit-permissions-ui)
(require 'efrit-do-dispatch)

(defvar efrit-project-root)

(defmacro test-followup-i--with-project (&rest body)
  "BODY with a temp project ROOT, a temp data directory, and fresh stores."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-fi-root-" t)))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-fi-data-" t)))
          (efrit-project-root root)
          (default-directory root)
          (efrit-settings--cache (make-hash-table :test 'equal))
          (efrit-settings--declined nil)
          (efrit-settings--untrusted-warned nil)
          (efrit-settings-confirm-function nil)
          (efrit-sandbox-enabled t)
          (efrit-sandbox-default-project-grants '(read))
          (efrit-sandbox-request-function nil)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal))
          (efrit-limits--session (make-hash-table :test 'equal))
          (efrit-limits--once (make-hash-table :test 'equal))
          (efrit-review-enabled t)
          (efrit-review-classes '(write exec net)))
     (unwind-protect
         (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
           ,@body)
       (when (get-buffer efrit-permissions--buffer) (kill-buffer efrit-permissions--buffer))
       (ignore-errors (delete-directory root t))
       (ignore-errors (delete-directory efrit-data-directory t)))))

;;;; The external caller of a tool shows in the request

(ert-deftest test-followup-i-request-carries-the-external-origin-into-the-prompt-texts ()
  "A request created while `efrit-sandbox-request-origin' is bound (the
dispatcher binds it for `bin/efrit' and the MCP queue) carries the
caller; the menu header, the details text and the echo-area header name
it as an external agent, and a request of the model's shows no such
line."
  (test-followup-i--with-project
    (let* ((efrit-sandbox-request-origin "bin/efrit")
           (req (efrit-sandbox-request-create :cap 'elisp :target "(+ 1 2)" :tool "eval_sexp"
                                              :detail "(+ 1 2)")))
      (should (equal "bin/efrit" (efrit-sandbox-request-origin req)))
      (should (string-match-p "asked by bin/efrit, an external agent, not by the model"
                              (efrit-sandbox-ui--origin-line req)))
      (should (string-match-p "asked by bin/efrit" (efrit-sandbox-ui--details-text req)))
      (let ((efrit-sandbox-ui--request req) (efrit-sandbox-ui--details-shown nil))
        (should (string-match-p "asked by bin/efrit" (efrit-sandbox-ui--menu-description)))))
    (let ((req (efrit-sandbox-request-create :cap 'elisp :target "(+ 1 2)" :tool "eval_sexp"
                                             :detail "(+ 1 2)")))
      (should-not (efrit-sandbox-request-origin req))
      (should (equal "" (efrit-sandbox-ui--origin-line req)))
      (should-not (string-match-p "external agent" (efrit-sandbox-ui--details-text req))))))

(ert-deftest test-followup-i-out-of-loop-tool-call-binds-the-origin-for-its-requests ()
  "`efrit-do-execute-tool-as-turn' binds the origin around the call, so a
request the sandbox creates inside it names the caller, and nothing
outside the call sees the binding."
  (test-followup-i--with-project
    (let ((seen nil))
      (cl-letf (((symbol-function 'efrit-do--execute-tool)
                 (lambda (_item)
                   (push (efrit-sandbox-request-origin
                          (efrit-sandbox-request-create :cap 'read :target root :tool "read_file"))
                         seen)
                   nil))
                ((symbol-function 'efrit-publish) (lambda (&rest _) nil)))
        (efrit-do-execute-tool-as-turn "fi-test" "read_file" (make-hash-table :test 'equal) "mcp")
        (should (equal '("mcp") seen))
        (should-not efrit-sandbox-request-origin)))))

;;;; The permissions listing never opens the confirmation prompt

(ert-deftest test-followup-i-permissions-listing-reads-project-files-without-asking ()
  "A registered root whose settings.json changed since it was confirmed
is listed by `M-x efrit-permissions' without the confirmation prompt
opening from inside the refresh; the heading says the file is ignored,
and the read is not cached as empty (the next turn still asks)."
  (test-followup-i--with-project
    (let* ((file (efrit-settings-project-file root efrit-settings-file-name))
           (asked 0)
           (efrit-settings-confirm-function (lambda (&rest _) (cl-incf asked) t))
           (noninteractive nil))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert "{\"version\":1,\"review\":{\"enabled\":false}}"))
      (efrit-settings-trust-project root)
      (should (eq 'confirmed (efrit-settings-file-status root efrit-settings-file-name)))
      ;; a pull changes the file
      (with-temp-file file (insert "{\"version\":1,\"review\":{\"enabled\":true}}"))
      (efrit-settings-forget root)
      (should (eq 'unconfirmed (efrit-settings-file-status root efrit-settings-file-name)))
      (efrit-sandbox root)
      (should (= 0 asked))
      (with-current-buffer efrit-permissions--buffer
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (should (string-match-p "ignored until confirmed: settings.json unconfirmed" text))))
      ;; still unconfirmed and not cached: a read from a turn asks
      (should (eq 'unconfirmed (efrit-settings-file-status root efrit-settings-file-name)))
      (efrit-settings-get root "review")
      (should (= 1 asked)))))

;;;; Every top-level form of the main file is at top level

(ert-deftest test-followup-i-main-file-has-no-nested-defvar ()
  "`lisp/efrit.el' keeps its `defvar' forms at top level: a `(defvar x)'
inside a `defun' failed `make compile' through the top-level lint."
  (let ((file (locate-library "efrit.el")))
    (should file)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let ((nested nil))
        (while (re-search-forward "^(defun " nil t)
          (let ((start (match-beginning 0)))
            (goto-char start)
            (forward-sexp)
            (let ((end (point)))
              (goto-char start)
              (while (re-search-forward "(defvar " end t)
                (push (line-number-at-pos) nested))
              (goto-char end))))
        (should (null nested))))))

(provide 'test-followup-I)

;;; test-followup-I.el ends here
