;;; efrit-test-fresh-emacs.el --- evaluate a form in a fresh batch Emacs -*- lexical-binding: t; -*-

;;; Commentary:
;; A test of load order, or of state that is decided when a library
;; loads, needs an Emacs that has loaded nothing.  The test Emacs of a
;; suite has loaded its own requires, so such a check starts another
;; Emacs.  This file is the one helper for that; it holds no test, so
;; the runner does not take it for a suite.

;;; Code:

(require 'subr-x)

(defconst efrit-test-fresh-emacs-root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The checkout root, resolved while this file loads.")

(defun efrit-test-fresh-emacs (libraries form &optional environment)
  "In a fresh batch Emacs, require LIBRARIES in order, then evaluate FORM.
Returns the value of FORM, read back from what that Emacs printed.  A
non-zero exit returns a list of one string: the exit status and the end
of the output.

That Emacs runs with -Q, the load path of the checkout, and a scratch
`user-emacs-directory' that is deleted after.  ENVIRONMENT is a list of
\"NAME=VALUE\" strings that are put in front of its environment."
  (let* ((dirs (mapcar (lambda (dir) (expand-file-name dir efrit-test-fresh-emacs-root))
                       '("lisp" "lisp/core" "lisp/interfaces" "lisp/support" "lisp/tools" "lisp/dev")))
         (scratch (file-name-as-directory (make-temp-file "efrit-fresh-emacs-" t)))
         (args (append (list "--batch" "-Q")
                       (mapcan (lambda (dir) (list "-L" dir)) dirs)
                       (list "--eval" (prin1-to-string
                                       `(setq user-emacs-directory ,scratch
                                              temporary-file-directory (file-truename temporary-file-directory))))
                       (mapcan (lambda (library) (list "-l" (symbol-name library))) libraries)
                       ;; the value goes on the last line, so a string
                       ;; with a newline in it must not break the line
                       (list "--eval" (format "(let ((print-escape-newlines t)) (princ \"\\n\") (prin1 %S))" form))))
         (emacs (expand-file-name invocation-name invocation-directory))
         (process-environment (append environment process-environment)))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process emacs nil t nil args)))
            (goto-char (point-max))
            (if (/= status 0)
                (list (format "emacs exited %s: %s" status
                              (string-trim (buffer-substring (max (point-min) (- (point-max) 600)) (point-max)))))
              (forward-line 0)
              (car (read-from-string (buffer-substring (point) (point-max)))))))
      (delete-directory scratch t))))

(provide 'efrit-test-fresh-emacs)

;;; efrit-test-fresh-emacs.el ends here
