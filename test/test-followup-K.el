;;; test-followup-K.el --- Parked code stays out of the live tree -*- lexical-binding: t; -*-

;;; Commentary:

;; The dead code named by the adversarial review (efrit-context,
;; efrit-metrics, efrit-diff, the efrit-ui-* stack, the agent buffer's
;; full-buffer renderer, the executor's url-retrieve callback) lives
;; under attic/ now, outside every load path.  These tests keep it
;; there: no file under lisp/, test/ or bin/ may require, declare from,
;; autoload from or locate a parked feature; every live library must
;; load in a fresh Emacs that has no attic/ on its `load-path'; and
;; `(require 'efrit)' must not put attic/ on `load-path'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-agent)
(require 'efrit-executor)

(defconst test-followup-K--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The checkout root, resolved while this file loads.")

(defconst test-followup-K--parked-features
  '("efrit-context" "efrit-metrics" "efrit-diff"
    "efrit-ui" "efrit-ui-dashboard" "efrit-ui-faces"
    "efrit-ui-performance" "efrit-ui-todos"
    "efrit-agent-legacy-renderer" "efrit-executor-url-response"
    "efrit-do-queue-legacy" "efrit-session-history"
    "efrit-common-validators" "efrit-tools-extract"
    "efrit-session-leftovers" "efrit-do-init-legacy")
  "Feature names of the files under attic/.
A file that comes back to lisp/ leaves this list; see attic/README.md.")

(defconst test-followup-K--lisp-directories
  '("lisp" "lisp/core" "lisp/interfaces" "lisp/support" "lisp/tools" "lisp/dev")
  "The `load-path' entries of the checkout, relative to the root.")

(defconst test-followup-K--batch-scripts
  '("efrit-run-tests" "efrit-gen-autoloads" "efrit-autonomous-startup")
  "Files under lisp/dev that act when loaded in batch: the test runner
runs every suite and exits, the autoload generator writes a file, the
autonomous startup starts the remote queue.  The dynamic load check
skips them; the static scan still covers them.")

(defun test-followup-K--reference-regexps (feature)
  "The forms that would pull FEATURE into a live Emacs, as regexps."
  (let ((f (regexp-quote feature)))
    (list (format "(require[ \t\n]+'%s[ \t\n)]" f)
          (format "(declare-function[ \t\n]+[^ \t\n]+[ \t\n]+\"%s\"" f)
          (format "(autoload[ \t\n]+'[^ \t\n]+[ \t\n]+\"%s\"" f)
          (format "(locate-library[ \t\n]+\"%s\"" f)
          (format "(\\(?:load\\|load-library\\|load-file\\)[ \t\n]+\"\\(?:[^\"]*/\\)?%s\\(?:\\.elc?\\)?\"" f)
          (format "(featurep[ \t\n]+'%s)" f))))

(defun test-followup-K--files (directory predicate)
  "Every regular file under DIRECTORY (relative to the root) that PREDICATE accepts."
  (let ((dir (expand-file-name directory test-followup-K--root)))
    (when (file-directory-p dir)
      (seq-filter predicate (directory-files-recursively dir "" nil)))))

(defun test-followup-K--scan (files regexps)
  "The (FILE . MATCH) pairs where one of REGEXPS matches inside FILES."
  (let ((hits nil))
    (dolist (file files)
      (with-temp-buffer
        (insert-file-contents file)
        (dolist (regexp regexps)
          (goto-char (point-min))
          (while (re-search-forward regexp nil t)
            (push (cons (file-relative-name file test-followup-K--root)
                        (match-string 0))
                  hits)))))
    (nreverse hits)))

(defun test-followup-K--fresh-emacs (forms)
  "Run FORMS in a fresh batch Emacs with the checkout's `load-path'.
Returns (EXIT-STATUS . OUTPUT).  attic/ is not on that path."
  (let* ((dirs (mapcar (lambda (d) (expand-file-name d test-followup-K--root))
                       test-followup-K--lisp-directories))
         (args (append (list "--batch" "-Q")
                       (mapcan (lambda (d) (list "-L" d)) dirs)
                       (mapcan (lambda (form) (list "--eval" (prin1-to-string form)))
                               forms)))
         (emacs (concat invocation-directory invocation-name)))
    (with-temp-buffer
      (let ((status (apply #'call-process emacs nil t nil args)))
        (cons status (buffer-string))))))

(defun test-followup-K--last-line (output)
  "The last non-empty line of OUTPUT."
  (car (last (split-string output "\n" t))))

(ert-deftest test-followup-K-no-live-file-names-a-parked-feature ()
  "No file under lisp/, test/ or bin/ requires, declares from, autoloads
from, locates or loads a parked feature, and the Makefile and the CI
workflows do not list a parked file.  This file is the one exception:
it names the features in order to look for them."
  (let* ((self (expand-file-name "test/test-followup-K.el" test-followup-K--root))
         (lisp-files (append (test-followup-K--files
                              "lisp" (lambda (f) (string-suffix-p ".el" f)))
                             (test-followup-K--files
                              "test" (lambda (f) (and (string-suffix-p ".el" f)
                                                      (not (equal f self)))))
                             (test-followup-K--files "bin" #'file-regular-p)))
         (build-files (append (list (expand-file-name "Makefile" test-followup-K--root))
                              (test-followup-K--files ".github" #'file-regular-p)))
         (hits nil))
    (should (> (length lisp-files) 150))
    (dolist (feature test-followup-K--parked-features)
      (setq hits (append hits
                         (test-followup-K--scan
                          lisp-files (test-followup-K--reference-regexps feature))
                         (test-followup-K--scan
                          build-files
                          (list (format "lisp/[^ \t\n]*/%s\\.elc?\\b"
                                        (regexp-quote feature)))))))
    (when hits
      (message "parked features still referenced:\n  %s"
               (mapconcat (lambda (h) (format "%s: %s" (car h) (cdr h))) hits "\n  ")))
    (should (null hits))))

(ert-deftest test-followup-K-every-live-library-loads-without-the-attic ()
  "A fresh batch Emacs whose `load-path' holds the lisp/ directories and
nothing else requires every library under lisp/ (the three batch
scripts under lisp/dev excepted) without an error.  A surviving
`(require ...)' of a parked feature fails here with file-missing."
  (let* ((features
          (sort
           (cl-loop for dir in test-followup-K--lisp-directories
                    append (cl-loop for file in (directory-files
                                                 (expand-file-name dir test-followup-K--root)
                                                 nil "\\.el\\'")
                                    for name = (file-name-sans-extension file)
                                    unless (member name test-followup-K--batch-scripts)
                                    collect name))
           #'string<))
         (scratch (file-name-as-directory (make-temp-file "efrit-followup-k-" t)))
         (result
          (unwind-protect
              (test-followup-K--fresh-emacs
               `((setq user-emacs-directory ,scratch)
                 (setq temporary-file-directory (file-truename temporary-file-directory))
                 (let ((failures nil))
                   (dolist (name ',features)
                     (condition-case err
                         (require (intern name))
                       (error (push (format "%s: %s" name (error-message-string err))
                                    failures))))
                   (princ "\n")
                   (prin1 (nreverse failures)))))
            (delete-directory scratch t)))
         (failures (ignore-errors
                     (car (read-from-string (test-followup-K--last-line (cdr result)))))))
    (should (> (length features) 150))
    (when (or (/= 0 (car result)) failures)
      (message "fresh-Emacs load of every library: exit %s\n%s"
               (car result)
               (substring (cdr result) (max 0 (- (length (cdr result)) 3000)))))
    (should (= 0 (car result)))
    (should (null failures))))

(ert-deftest test-followup-K-attic-is-not-on-load-path-after-require-efrit ()
  "After `(require 'efrit)' in a fresh Emacs no `load-path' entry is
under attic/ and no parked feature can be located.  The same holds in
this Emacs, which loaded efrit through the test runner's paths."
  (let* ((probe `((require 'efrit)
                  (princ "\n")
                  (prin1 (list (seq-filter (lambda (d) (string-match-p "/attic\\(/\\|\\'\\)" d))
                                           load-path)
                               (seq-filter #'locate-library
                                           ',test-followup-K--parked-features)))))
         (result (test-followup-K--fresh-emacs probe))
         (found (ignore-errors
                  (car (read-from-string (test-followup-K--last-line (cdr result)))))))
    (should (= 0 (car result)))
    (should (listp found))
    (should (equal nil (car found)))
    (should (equal nil (cadr found)))
    (should-not (seq-filter (lambda (d) (string-match-p "/attic\\(/\\|\\'\\)" d)) load-path))
    (should-not (seq-filter #'locate-library test-followup-K--parked-features))))

(ert-deftest test-followup-K-parked-functions-are-not-in-the-live-files ()
  "The full-buffer renderer left efrit-agent.el and the url-retrieve
callback left efrit-executor.el; the two status-line functions, which
have live callers, stayed."
  (dolist (gone '(efrit-agent--render efrit-agent--render-header
                  efrit-agent--render-tasks efrit-agent--render-activity
                  efrit-agent--render-activity-item efrit-agent--render-tool-details
                  efrit-agent--render-indented-content efrit-agent--render-input
                  efrit-executor--handle-url-response))
    (should-not (fboundp gone)))
  (should (fboundp 'efrit-agent--refresh-status-line))
  (should (fboundp 'efrit-agent--render-status-line)))

(provide 'test-followup-K)
;;; test-followup-K.el ends here
