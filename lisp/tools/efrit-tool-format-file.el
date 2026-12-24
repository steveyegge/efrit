;;; efrit-tool-format-file.el --- Auto-format files tool -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Keywords: ai, tools
;; Version: 0.12.12

;;; Commentary:
;;
;; This tool provides Claude with the ability to auto-format files using
;; project formatters (for non-elisp) or Emacs' built-in formatting (for elisp).
;;
;; Key features:
;; - Elisp files: Uses emacs-lisp-mode indentation
;; - Other files: Calls external formatters (prettier, gofmt, rustfmt, etc.)
;; - Returns diff showing formatting changes
;; - Sandbox enforcement (paths must stay within project root)

;;; Code:

(require 'efrit-tool-utils)
(require 'efrit-file-io)
(require 'efrit-tool-undo-edit)
(require 'cl-lib)

(declare-function efrit-sandbox-check "efrit-sandbox" (cap target &optional tool detail))
(defvar efrit-sandbox-enabled)

;;; Customization

(defcustom efrit-tool-format-file-formatters
  '(("\\.jsx?$" . ("prettier" "--write"))
    ("\\.tsx?$" . ("prettier" "--write"))
    ("\\.json$" . ("prettier" "--write"))
    ("\\.css$" . ("prettier" "--write"))
    ("\\.scss$" . ("prettier" "--write"))
    ("\\.html?$" . ("prettier" "--write"))
    ("\\.ya?ml$" . ("prettier" "--write"))
    ("\\.md$" . ("prettier" "--write"))
    ("\\.go$" . ("gofmt" "-w"))
    ("\\.rs$" . ("rustfmt"))
    ("\\.py$" . ("black"))
    ("\\.rb$" . ("rubocop" "-a"))
    ("\\.sh$" . ("shfmt" "-w"))
    ("\\.c$" . ("clang-format" "-i"))
    ("\\.cpp$" . ("clang-format" "-i"))
    ("\\.h$" . ("clang-format" "-i"))
    ("\\.hpp$" . ("clang-format" "-i")))
  "Alist mapping file patterns to formatter commands.
Each entry is (REGEX . (COMMAND ARGS...)).
The file path is appended to the command."
  :type '(alist :key-type regexp :value-type (repeat string))
  :group 'efrit-tool-utils)

(defcustom efrit-tool-format-file-max-size 1000000
  "Maximum file size in bytes for formatting (default: 1MB)."
  :type 'integer
  :group 'efrit-tool-utils)

;;; Diff Generation

(defalias 'efrit-tool-format-file--generate-diff #'efrit-tool-unified-diff
  "Obsolete: use `efrit-tool-unified-diff'.")

;;; Choosing a formatter

(defun efrit-tool-format-file--elisp-file-p (path)
  "Non-nil if PATH is an Emacs Lisp source file."
  (string-match-p "\\.el\\'" path))

(defun efrit-tool-format-file--find-formatter (path)
  "The (COMMAND ARGS...) entry of `efrit-tool-format-file-formatters' for PATH, or nil.
The first pattern that matches wins; the command's presence on PATH
is checked later, by `efrit-tool-format-file--run-external'."
  (cdr (cl-find-if (lambda (entry) (string-match-p (car entry) path))
                   efrit-tool-format-file-formatters)))

;;; Elisp Formatting

(defun efrit-tool-format-file--format-elisp (content)
  "Format CONTENT as Emacs Lisp.
Returns the formatted content string."
  (with-temp-buffer
    (insert content)
    (emacs-lisp-mode)
    (indent-region (point-min) (point-max))
    (buffer-string)))

;;; External Formatter

(defun efrit-tool-format-file--run-external (file-path formatter)
  "Run external FORMATTER on FILE-PATH.
FORMATTER is (COMMAND . ARGS).
Returns (success . error-message).

A formatter is a program the project configures (prettier loads the
plugins .prettierrc names, rubocop the files its `require:' lists), so
the run goes through the sandbox's shell capability with the full
command line in view, the way run_program does; a write grant on the
file is not a licence to run programs.  A refusal signals
`efrit-sandbox-denied'."
  (let* ((cmd (car formatter))
         ;; Run on the file's host: a remote file gets the remote
         ;; formatter, with the host-local path as its argument.
         (default-directory (file-name-directory file-path))
         (args (append (cdr formatter)
                       (list (efrit-tool-local-name file-path))))
         (line (mapconcat #'shell-quote-argument (cons cmd args) " "))
         (exit-code nil)
         (output nil))
    ;; Check if formatter is available
    (if (not (efrit-tool-executable-find cmd))
        (cons nil (format "Formatter '%s' not found in PATH%s" cmd
                          (if (file-remote-p default-directory)
                              (format " on %s" (file-remote-p default-directory))
                            "")))
      (when (bound-and-true-p efrit-sandbox-enabled)
        (require 'efrit-sandbox)
        (efrit-sandbox-check 'shell line "format_file" line))
      ;; Run the formatter
      (with-temp-buffer
        (setq exit-code (apply #'efrit-tool-call-process cmd nil t nil args))
        (setq output (buffer-string)))
      (if (= exit-code 0)
          (cons t nil)
        (cons nil (format "Formatter failed (exit %d): %s" exit-code output))))))

;;; Main Implementation

(defun efrit-tool-format-file (args)
  "Format a file using appropriate formatter.

ARGS is an alist with:
  path - file to format (required, must be absolute)

Returns a standard tool response with diff showing changes."
  (efrit-tool-execute format_file args
    (let* ((path-input (or (alist-get 'path args) ""))
           (warnings '()))

      ;; Validate required inputs
      (when (string-empty-p path-input)
        (signal 'user-error (list "Path is required")))

      ;; Resolve path with sandbox check
      (let* ((path-info (efrit-resolve-path path-input 'write "format_file"))
             (path (plist-get path-info :path))
             (path-relative (plist-get path-info :path-relative)))

        ;; Check file exists
        (unless (file-exists-p path)
          (signal 'file-error (list "File not found" path)))

        ;; Check it's not a directory
        (when (file-directory-p path)
          (signal 'user-error (list "Path is a directory, not a file" path)))

        ;; Check for sensitive file
        (when (plist-get path-info :is-sensitive)
          (push (format "Formatting sensitive file: %s" path-relative) warnings))

        ;; Check file size
        (let ((size (file-attribute-size (file-attributes path))))
          (when (> size efrit-tool-format-file-max-size)
            (signal 'user-error
                    (list (format "File too large (%d bytes, max %d)"
                                  size efrit-tool-format-file-max-size)))))

        ;; Check if binary
        (when (efrit-tool-binary-file-p path 8192)
          (signal 'user-error (list "Cannot format binary file" path)))

        ;; Read what the user sees: the visiting buffer when there is
        ;; one, unsaved edits included
        (let ((original-content (efrit-file-read-string path))
              (buffer (efrit-file-visiting-buffer path))
              (new-content nil)
              (formatter-used nil))

          ;; Format based on file type
          (cond
           ;; Elisp files - use built-in formatting
           ((efrit-tool-format-file--elisp-file-p path)
            (setq new-content (efrit-tool-format-file--format-elisp original-content))
            (setq formatter-used "emacs-lisp-mode indent"))

           ;; Other files - try external formatter
           ((efrit-tool-format-file--find-formatter path)
            ;; the program rewrites the disk copy: it must see the
            ;; buffer's text first, and the buffer must show its
            ;; result after, or the user's next save undoes the format
            (when (and buffer (buffer-modified-p buffer))
              (efrit-file-save-buffer buffer)
              (push (format "Saved the live buffer visiting %s before formatting" path-relative) warnings))
            (let* ((formatter (efrit-tool-format-file--find-formatter path))
                   (result (efrit-tool-format-file--run-external path formatter)))
              (if (car result)
                  (progn
                    (when (and buffer (not (buffer-modified-p buffer)))
                      (with-current-buffer buffer
                        (let ((inhibit-message t))
                          (revert-buffer t t t))))
                    ;; Re-read file after formatter modified it
                    (setq new-content (efrit-file-read-string path))
                    (setq formatter-used (format "%s" (car formatter))))
                ;; Formatter failed
                (signal 'user-error (list (cdr result))))))

           ;; No formatter available
           (t
            (signal 'user-error
                    (list (format "No formatter configured for file type: %s"
                                  (or (file-name-extension path) "no extension"))))))

          ;; Check if anything changed
          (if (string= original-content new-content)
              ;; No changes
              (efrit-tool-success
               `((path . ,path)
                 (path_relative . ,path-relative)
                 (formatter . ,formatter-used)
                 (changed . :json-false)
                 (message . "File already formatted correctly"))
               warnings)

            ;; For elisp, we need to write the changes ourselves:
            ;; through the visiting buffer when there is one
            (when (efrit-tool-format-file--elisp-file-p path)
              (let ((w (efrit-file-write-string path new-content)))
                (when (eq (plist-get w :via) 'buffer)
                  (push (format "Applied in the live buffer visiting %s%s"
                                path-relative
                                (if (plist-get w :saved) " and saved" " (buffer left modified, not saved)"))
                        warnings))))
            ;; undo_edit can take the format back like any edit
            (efrit-undo-edit--register-edit path original-content
                                            :new-content new-content
                                            :sensitive (plist-get path-info :is-sensitive))

            ;; Generate and return diff
            (let ((diff-output (efrit-tool-format-file--generate-diff
                                original-content new-content path)))
              (efrit-tool-success
               `((path . ,path)
                 (path_relative . ,path-relative)
                 (formatter . ,formatter-used)
                 (changed . t)
                 (diff . ,diff-output)
                 (old_size . ,(length original-content))
                 (new_size . ,(length new-content)))
               warnings))))))))

(provide 'efrit-tool-format-file)

;;; efrit-tool-format-file.el ends here
