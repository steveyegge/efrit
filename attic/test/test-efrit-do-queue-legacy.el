;;; test-efrit-do-queue-legacy.el --- Tests of the parked queue hooks -*- lexical-binding: t; -*-

;; Parked 2026-12-14 with attic/efrit-do-queue-legacy.el; these three
;; tests came from test/test-queue.el.  Not picked up by the test
;; runner; run it by hand with the recipe in attic/README.md.

(require 'ert)

(add-to-list 'load-path (expand-file-name ".." (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "../../lisp" (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "../../lisp/core" (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "../../lisp/interfaces" (file-name-directory load-file-name)))

(require 'efrit-do-queue-legacy)

(defun test-queue-legacy-cleanup ()
  "Clean up test queue state."
  (setq efrit-do-queue--global-queue nil)
  (setq efrit-do-queue--processing nil))

(ert-deftest test-queue-process-next ()
  "Test queue processing function."
  (unwind-protect
      (progn
        (efrit-do-queue-add-command "cmd1")
        ;; Process next should return t if a command exists
        (let ((has-cmd (efrit-do-queue-process-next)))
          (should (eq has-cmd t))))
    (test-queue-legacy-cleanup)))

(ert-deftest test-queue-process-next-empty ()
  "Test queue processing on empty queue."
  (unwind-protect
      (progn
        (let ((has-cmd (efrit-do-queue-process-next)))
          (should (null has-cmd))))
    (test-queue-legacy-cleanup)))

(ert-deftest test-queue-autoproc-disabled ()
  "Test that queue doesn't process when auto-process is disabled."
  (unwind-protect
      (let ((original-auto efrit-do-queue-auto-process))
        (setq efrit-do-queue-auto-process nil)
        (unwind-protect
            (progn
              (efrit-do-queue-add-command "cmd1")
              (let ((has-cmd (efrit-do-queue-process-next)))
                (should (null has-cmd))
                ;; Command should still be in queue since auto-process is off
                (should (= (efrit-do-queue-size) 1))))
          (setq efrit-do-queue-auto-process original-auto)))
    (test-queue-legacy-cleanup)))

(provide 'test-efrit-do-queue-legacy)

;;; test-efrit-do-queue-legacy.el ends here
