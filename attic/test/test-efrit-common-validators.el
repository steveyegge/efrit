;;; test-efrit-common-validators.el --- Tests of the parked efrit-common validators -*- lexical-binding: t; -*-

;; Parked 2026-12-15 with attic/efrit-common-validators.el; these
;; tests came from test/test-efrit-common.el (ten) and
;; test/test-auth-config.el (one).  Not picked up by the test runner;
;; run it by hand with the recipe in attic/README.md.

(require 'ert)

(add-to-list 'load-path (expand-file-name ".." (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "../../lisp" (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "../../lisp/core" (file-name-directory load-file-name)))

(require 'efrit-common-validators)

;;; API Key Sanitization Tests

(ert-deftest test-common-sanitize-key-valid ()
  "Test sanitization of a valid API key."
  (let ((sanitized (efrit-common--sanitize-key-for-logging "sk-ant-api03-abcdefghijklmnopqrst")))
    (should (string-prefix-p "sk-ant" sanitized))
    (should (string-suffix-p "qrst" sanitized))
    (should (string-match-p "\\.\\.\\." sanitized))))

(ert-deftest test-common-sanitize-key-short ()
  "Test sanitization of short/invalid key."
  (should (equal (efrit-common--sanitize-key-for-logging "short")
                 "[INVALID-KEY]")))

(ert-deftest test-common-sanitize-key-nil ()
  "Test sanitization of nil."
  (should (equal (efrit-common--sanitize-key-for-logging nil)
                 "[INVALID-KEY]")))

(ert-deftest test-auth-config-key-sanitization ()
  "Test that API keys are sanitized in logs."
  (let ((test-key "sk-test-very-long-key-1234567890abcdef"))
    (should (string= (efrit-common--sanitize-key-for-logging test-key) "sk-tes...cdef"))))

;;; Filename Validation Tests

(ert-deftest test-common-validate-filename-valid ()
  "Test validation of valid filenames."
  (should (equal (efrit-common--validate-filename "file.txt") "file.txt"))
  (should (equal (efrit-common--validate-filename "my-file_123.el") "my-file_123.el")))

(ert-deftest test-common-validate-filename-special-chars ()
  "Test that special characters are rejected."
  (should-error (efrit-common--validate-filename "file<name>.txt") :type 'error)
  (should-error (efrit-common--validate-filename "file:name.txt") :type 'error)
  (should-error (efrit-common--validate-filename "file|name.txt") :type 'error)
  (should-error (efrit-common--validate-filename "file?name.txt") :type 'error)
  (should-error (efrit-common--validate-filename "file*name.txt") :type 'error))

(ert-deftest test-common-validate-filename-too-long ()
  "Test that overly long filenames are rejected."
  (let ((long-name (make-string 256 ?a)))
    (should-error (efrit-common--validate-filename long-name) :type 'error)))

;;; Path Validation Tests

(ert-deftest test-common-validate-path-within-allowed ()
  "Test that paths within allowed directories pass."
  (let ((allowed-paths (list (expand-file-name "~"))))
    (should (efrit-common--validate-path "~/.config" allowed-paths))))

(ert-deftest test-common-validate-path-outside-allowed ()
  "Test that paths outside allowed directories are rejected."
  (let ((allowed-paths (list "/home/user/safe")))
    (should-error (efrit-common--validate-path "/etc/passwd" allowed-paths)
                  :type 'error)))

;;; Safe File Expansion Tests

(ert-deftest test-common-safe-expand-valid ()
  "Test safe expansion of valid paths."
  (let* ((temp-dir (make-temp-file "efrit-test" t))
         (result (efrit-common-safe-expand-file-name "file.txt" temp-dir)))
    (should (string-prefix-p temp-dir result))
    (should (string-suffix-p "file.txt" result))
    (delete-directory temp-dir t)))

(ert-deftest test-common-safe-expand-traversal-blocked ()
  "Test that path traversal is blocked."
  (let ((temp-dir (make-temp-file "efrit-test" t)))
    (unwind-protect
        (should-error (efrit-common-safe-expand-file-name "../../../etc/passwd" temp-dir)
                      :type 'error)
      (delete-directory temp-dir t))))

(provide 'test-efrit-common-validators)
;;; test-efrit-common-validators.el ends here
