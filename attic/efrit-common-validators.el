;;; efrit-common-validators.el --- Path and key validators cut out of efrit-common.el -*- lexical-binding: t; -*-

;; Parked 2026-12-15 (adversarial review, finding C16).  Nothing under
;; lisp/, test/ or bin/ called `efrit-common--validate-path',
;; `efrit-common--validate-filename',
;; `efrit-common-safe-expand-file-name' or
;; `efrit-common--sanitize-key-for-logging', and nothing used the
;; obsolete alias `efrit-common-safe-log'.  The path checks compared
;; string prefixes without a trailing slash and without
;; `file-truename', so "/home/user/safe-other" passed for
;; "/home/user/safe" and a symlink out of the directory was not seen.
;; The live path policy is `efrit-sandbox-check' in
;; lisp/core/efrit-sandbox.el; `efrit--safe-execute' stays in
;; efrit-common.el because efrit-do-circuit-breaker.el calls it.  See
;; attic/README.md.

;;; Code:

(require 'cl-lib)
(require 'efrit-log)
(require 'efrit-common)

(defun efrit-common--sanitize-key-for-logging (key)
  "Return a sanitized version of KEY safe for logging.
Shows only first 6 and last 4 characters."
  (if (and (stringp key) (>= (length key) 10))
      (concat (substring key 0 6) "..." (substring key -4))
    "[INVALID-KEY]"))

(define-obsolete-function-alias 'efrit-common-safe-log 'efrit-log-safe "0.4.2"
  "Use efrit-log-safe from efrit-log.el instead.")

;;; File System Security

(defun efrit-common--validate-path (path allowed-base-paths)
  "Validate that PATH is within one of ALLOWED-BASE-PATHS.
Prevents directory traversal attacks by ensuring the resolved path
stays within allowed directories."
  (let ((resolved-path (expand-file-name path)))
    (unless (cl-some (lambda (base)
                       (let ((resolved-base (expand-file-name base)))
                         (string-prefix-p resolved-base resolved-path)))
                     allowed-base-paths)
      (error "%s" (efrit-format-security-error "Path '%s' not within allowed directories: %s"
                                               path allowed-base-paths)))
    resolved-path))

(defun efrit-common--validate-filename (filename)
  "Validate that FILENAME is safe (no special chars, reasonable length).
Returns the validated filename or signals an error."
  (when (or (string-match-p "[<>:\"|?*]" filename)
            (> (length filename) 255))
    (error "%s" (efrit-format-security-error "Unsafe filename '%s'" filename)))
  filename)

(defun efrit-common-safe-expand-file-name (filename directory)
  "Safely expand FILENAME within DIRECTORY with path traversal protection.
Ensures the result stays within DIRECTORY."
  (let* ((base-dir (expand-file-name directory))
         (candidate (expand-file-name filename base-dir)))
    ;; Check for path traversal first (before filename validation)
    (unless (string-prefix-p base-dir candidate)
      (error "%s" (efrit-format-security-error "Path traversal attempt blocked: %s" filename)))
    ;; Then validate the filename itself
    (efrit-common--validate-filename (file-name-nondirectory candidate))
    candidate))

(provide 'efrit-common-validators)

;;; efrit-common-validators.el ends here
