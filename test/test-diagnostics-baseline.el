;;; test-diagnostics-baseline.el --- new diagnostics after edits -*- lexical-binding: t; -*-
;;; Code:
(require 'ert)
(require 'efrit-diagnostics-baseline)
(require 'efrit-sandbox)

(defvar efrit-project-root)

(defmacro test-dbl--with-fake-diags (var &rest body)
  "BODY with flymake diagnostics of every buffer read from VAR (a list of messages)."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'efrit-tool-get-diagnostics--from-flymake)
              (lambda (_buf) (mapcar (lambda (m) `((source . "flymake") (severity . "error")
                                                     (message . ,m) (line . 3)))
                                     ,var)))
             ((symbol-function 'efrit-tool-get-diagnostics--from-flycheck) (lambda (_) nil)))
     ,@body))

(ert-deftest test-diagnostics-baseline-reports-only-new-ones ()
  "The first write records the baseline; later writes report what is
new against it, not what was already wrong; a new turn starts over."
  (let* ((file (make-temp-file "efrit-dbl-" nil ".el" "(defun a ())\n"))
         (diags '("old warning"))
         (input (make-hash-table :test 'equal))
         (efrit-diagnostics-baseline-wait 0)
         ;; the file is in the project: reads are allowed without a prompt
         (efrit-project-root (file-name-directory file))
         (efrit-diagnostics-baseline--per-turn (make-hash-table :test 'equal))
         (efrit-diagnostics-baseline--visited nil))
    (puthash "path" file input)
    (unwind-protect
        (test-dbl--with-fake-diags diags
          (cl-letf (((symbol-function 'efrit-resolve-path-simple) (lambda (p &rest _) p)))
            (efrit-diagnostics-baseline-before-tool "edit_file" input)
            ;; first write: nothing new
            (should (equal "ok" (efrit-diagnostics-baseline-after-tool "edit_file" input "ok")))
            ;; the edit broke something
            (setq diags '("old warning" "void-variable nme"))
            (let ((r (efrit-diagnostics-baseline-after-tool "edit_file" input "ok")))
              (should (string-match-p "new diagnostics in efrit-dbl-.*(1): 3: error: void-variable nme" r))
              (should-not (string-match-p "old warning" r)))
            ;; a read tool is untouched; an error result is untouched
            (should (equal "x" (efrit-diagnostics-baseline-after-tool "read_file" input "x")))
            (should (equal "Error: no" (efrit-diagnostics-baseline-after-tool "edit_file" input "Error: no")))
            ;; next turn: the broken state is the new baseline
            (efrit-diagnostics-baseline-begin-turn)
            (efrit-diagnostics-baseline-before-tool "edit_file" input)
            (should (equal "ok" (efrit-diagnostics-baseline-after-tool "edit_file" input "ok")))
            ;; off: nothing appended
            (setq diags '("old warning" "void-variable nme" "third"))
            (let ((efrit-diagnostics-baseline-enabled nil))
              (should (equal "ok" (efrit-diagnostics-baseline-after-tool "edit_file" input "ok"))))))
      (when-let* ((b (find-buffer-visiting file))) (kill-buffer b))
      (delete-file file))))

(ert-deftest test-diagnostics-baseline-waits-for-a-slow-backend ()
  "A backend that reports after a few polls (the elisp byte-compile
subprocess on a Mac) is waited for, not read too early; the read
happens as soon as it is done, well under the ceiling (2026-12-09 live
drive: a fixed 0.6 s missed the `nme' typo)."
  (let* ((file (make-temp-file "efrit-dbl-slow-" nil ".el" "(defun a ())\n"))
         (input (make-hash-table :test 'equal))
         (polls-left 4) (diags nil)
         (efrit-diagnostics-baseline-wait 3.0)
         (efrit-project-root (file-name-directory file))
         (efrit-diagnostics-baseline--per-turn (make-hash-table :test 'equal))
         (efrit-diagnostics-baseline--visited nil))
    (puthash "path" file input)
    (unwind-protect
        (test-dbl--with-fake-diags diags
          (cl-letf (((symbol-function 'efrit-resolve-path-simple) (lambda (p &rest _) p))
                    ((symbol-function 'flymake-start) #'ignore)
                    ;; running for four polls, then the report lands
                    ((symbol-function 'flymake-running-backends)
                     (lambda () (if (> polls-left 0)
                                    (progn (cl-decf polls-left) t)
                                  (setq diags '("void-variable nme")) nil))))
            (with-current-buffer (find-file-noselect file)
              (setq-local flymake-mode t))
            (efrit-diagnostics-baseline-before-tool "edit_file" input)
            (let* ((t0 (float-time))
                   (r (efrit-diagnostics-baseline-after-tool "edit_file" input "ok"))
                   (took (- (float-time) t0)))
              (should (string-match-p "void-variable nme" r))
              (should (< took 2.0)))))
      (when-let* ((b (find-buffer-visiting file))) (kill-buffer b))
      (delete-file file))))

(ert-deftest test-diagnostics-baseline-names-odd-characters ()
  "A written file holding a control, private-use or replacement character
gets a note naming the lines; tab, newline and form feed are fine;
the option turns it off (0.33.0)."
  (let* ((file (make-temp-file "efrit-odd-" nil ".txt" "clean\n\tindented\n\fpage\n"))
         (input (make-hash-table :test 'equal))
         (efrit-project-root (file-name-directory file))
         (efrit-diagnostics-baseline--visited nil)
         (efrit-diagnostics-baseline-enabled nil))
    (puthash "path" file input)
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-resolve-path-simple) (lambda (p &rest _) p)))
          (should (null (efrit-diagnostics-baseline-odd-characters file)))
          (should (equal "ok" (efrit-diagnostics-baseline-after-tool "edit_file" input "ok")))
          (with-temp-buffer
            (insert "clean\n" "bad\x01 one\n" "fine\n" "glyph  here\n" "lost �\n")
            (write-region (point-min) (point-max) file nil 'quiet))
          (when-let* ((b (find-buffer-visiting file))) (kill-buffer b))
          (should (equal '((2 . 1) (4 . #xE000) (5 . #xFFFD)) (efrit-diagnostics-baseline-odd-characters file)))
          (let ((r (efrit-diagnostics-baseline-after-tool "edit_file" input "ok")))
            (should (string-match-p "odd characters in efrit-odd-.*line 2 U\\+0001, line 4 U\\+E000, line 5 U\\+FFFD" r)))
          (let ((efrit-diagnostics-baseline-odd-characters nil))
            (should (equal "ok" (efrit-diagnostics-baseline-after-tool "edit_file" input "ok")))))
      (when-let* ((b (find-buffer-visiting file))) (kill-buffer b))
      (delete-file file))))

(provide 'test-diagnostics-baseline)
;;; test-diagnostics-baseline.el ends here
