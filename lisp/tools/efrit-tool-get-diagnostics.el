;;; efrit-tool-get-diagnostics.el --- Diagnostics retrieval tool -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Keywords: ai, tools
;; Version: 0.12.12

;;; Commentary:
;;
;; This tool retrieves compiler/linter errors from Emacs diagnostic systems.
;; Supports:
;; - Flymake (built-in since Emacs 26)
;; - Flycheck (popular third-party checker)
;; - LSP-mode diagnostics
;; - Compilation buffer errors
;;
;; Returns structured data suitable for the edit-compile-fix loop.

;;; Code:

(require 'efrit-tool-utils)
(require 'efrit-sandbox)
(require 'cl-lib)

;; Forward declarations for optional packages
(defvar compilation-error-regexp-alist-alist)
(declare-function compilation--message->type "compile")
(declare-function compilation--message->loc "compile")
(declare-function compilation--loc->file-struct "compile")
(declare-function compilation--loc->line "compile")
(declare-function compilation--loc->col "compile")

;;; Customization

(defcustom efrit-tool-get-diagnostics-max-results 100
  "Maximum number of diagnostics to return."
  :type 'integer
  :group 'efrit-tool-utils)

;;; Flymake Support

(defun efrit-tool-get-diagnostics--flymake-available-p ()
  "Check if Flymake is available and active."
  (and (featurep 'flymake)
       (bound-and-true-p flymake-mode)))

(defun efrit-tool-get-diagnostics--flymake-severity (type)
  "Convert Flymake TYPE to severity string."
  (pcase type
    (:error "error")
    (:warning "warning")
    (:note "info")
    (_ "info")))

(defun efrit-tool-get-diagnostics--from-flymake (buffer)
  "Get diagnostics from Flymake for BUFFER.
Returns a list of diagnostic alists."
  (when (and (featurep 'flymake)
             (buffer-live-p buffer))
    (with-current-buffer buffer
      (when (bound-and-true-p flymake-mode)
        (let ((diagnostics '()))
          (when (fboundp 'flymake-diagnostics)
            (dolist (diag (flymake-diagnostics))
              (when (fboundp 'flymake-diagnostic-beg)
                (let* ((beg (flymake-diagnostic-beg diag))
                       (end (when (fboundp 'flymake-diagnostic-end)
                              (flymake-diagnostic-end diag)))
                       (type (when (fboundp 'flymake-diagnostic-type)
                               (flymake-diagnostic-type diag)))
                       (text (when (fboundp 'flymake-diagnostic-text)
                               (flymake-diagnostic-text diag))))
                  (push `((source . "flymake")
                          (severity . ,(efrit-tool-get-diagnostics--flymake-severity type))
                          (message . ,text)
                          (line . ,(line-number-at-pos beg))
                          (column . ,(save-excursion
                                       (goto-char beg)
                                       (current-column)))
                          (end_line . ,(when end (line-number-at-pos end)))
                          (end_column . ,(when end
                                           (save-excursion
                                             (goto-char end)
                                             (current-column)))))
                        diagnostics)))))
          (nreverse diagnostics))))))

;;; Flycheck Support

(defun efrit-tool-get-diagnostics--flycheck-available-p ()
  "Check if Flycheck is available and active."
  (and (featurep 'flycheck)
       (bound-and-true-p flycheck-mode)))

(defun efrit-tool-get-diagnostics--flycheck-severity (level)
  "Convert Flycheck LEVEL to severity string."
  (pcase level
    ('error "error")
    ('warning "warning")
    ('info "info")
    (_ "info")))

(defun efrit-tool-get-diagnostics--from-flycheck (buffer)
  "Get diagnostics from Flycheck for BUFFER.
Returns a list of diagnostic alists."
  (when (and (featurep 'flycheck)
             (buffer-live-p buffer))
    (with-current-buffer buffer
      (when (bound-and-true-p flycheck-mode)
        (let ((diagnostics '()))
          (when (bound-and-true-p flycheck-current-errors)
            (dolist (err flycheck-current-errors)
              (when (fboundp 'flycheck-error-line)
                (push `((source . ,(or (when (fboundp 'flycheck-error-checker)
                                         (symbol-name (flycheck-error-checker err)))
                                       "flycheck"))
                        (severity . ,(efrit-tool-get-diagnostics--flycheck-severity
                                      (when (fboundp 'flycheck-error-level)
                                        (flycheck-error-level err))))
                        (message . ,(when (fboundp 'flycheck-error-message)
                                      (flycheck-error-message err)))
                        (line . ,(flycheck-error-line err))
                        (column . ,(when (fboundp 'flycheck-error-column)
                                     (flycheck-error-column err)))
                        (end_line . ,(when (fboundp 'flycheck-error-end-line)
                                       (flycheck-error-end-line err)))
                        (end_column . ,(when (fboundp 'flycheck-error-end-column)
                                         (flycheck-error-end-column err))))
                      diagnostics))))
          (nreverse diagnostics))))))

;;; LSP-mode Support

(defun efrit-tool-get-diagnostics--lsp-available-p ()
  "Check if LSP-mode is available and active."
  (and (featurep 'lsp-mode)
       (bound-and-true-p lsp-mode)))

(defun efrit-tool-get-diagnostics--lsp-severity (severity)
  "Convert LSP SEVERITY number to string.
LSP spec: 1=Error, 2=Warning, 3=Information, 4=Hint."
  (pcase severity
    (1 "error")
    (2 "warning")
    (3 "info")
    (4 "hint")
    (_ "info")))

(defun efrit-tool-get-diagnostics--from-lsp (buffer)
  "Get diagnostics from LSP-mode for BUFFER.
Returns a list of diagnostic alists."
  (when (and (featurep 'lsp-mode)
             (buffer-live-p buffer))
    (with-current-buffer buffer
      (when (bound-and-true-p lsp-mode)
        (let ((diagnostics '()))
          (when (fboundp 'lsp-diagnostics)
            (let* ((file (buffer-file-name))
                   (uri (when (and file (fboundp 'lsp--path-to-uri))
                          (lsp--path-to-uri file)))
                   (diags (when uri
                            (gethash uri (lsp-diagnostics)))))
              (dolist (diag diags)
                (let* ((range (when (fboundp 'lsp:diagnostic-range)
                                (lsp:diagnostic-range diag)))
                       (start (when (and range (fboundp 'lsp:range-start))
                                (lsp:range-start range)))
                       (end (when (and range (fboundp 'lsp:range-end))
                              (lsp:range-end range))))
                  (push `((source . ,(or (when (fboundp 'lsp:diagnostic-source)
                                           (lsp:diagnostic-source diag))
                                         "lsp"))
                          (severity . ,(efrit-tool-get-diagnostics--lsp-severity
                                        (when (fboundp 'lsp:diagnostic-severity)
                                          (lsp:diagnostic-severity diag))))
                          (message . ,(when (fboundp 'lsp:diagnostic-message)
                                        (lsp:diagnostic-message diag)))
                          (line . ,(when (and start (fboundp 'lsp:position-line))
                                     (1+ (lsp:position-line start))))
                          (column . ,(when (and start (fboundp 'lsp:position-character))
                                       (lsp:position-character start)))
                          (end_line . ,(when (and end (fboundp 'lsp:position-line))
                                         (1+ (lsp:position-line end))))
                          (end_column . ,(when (and end (fboundp 'lsp:position-character))
                                           (lsp:position-character end))))
                        diagnostics)))))
          (nreverse diagnostics))))))

;;; Compilation Buffer Support

(defun efrit-tool-get-diagnostics--from-compilation ()
  "Get errors from the most recent compilation buffer.
Returns a list of diagnostic alists."
  (let ((diagnostics '())
        (comp-buffer (get-buffer "*compilation*")))
    (when (and comp-buffer (buffer-live-p comp-buffer))
      (with-current-buffer comp-buffer
        (save-excursion
          (goto-char (point-min))
          ;; Walk the `compilation-message' text properties that
          ;; compilation-mode has already parsed.  (This used to call
          ;; re-search-forward on compilation-error-regexp-alist-alist,
          ;; an alist, which signalled wrong-type-argument whenever a
          ;; *compilation* buffer existed.)
          (let ((pos (point-min)))
            (while (and pos
                        (< (length diagnostics)
                           efrit-tool-get-diagnostics-max-results))
              (setq pos (next-single-property-change pos 'compilation-message))
              (when pos
                (when-let* ((msg (get-text-property pos 'compilation-message))
                            (loc (compilation--message->loc msg))
                            (file (car (compilation--loc->file-struct loc))))
                  (let ((type (compilation--message->type msg)))
                    (push `((source . "compilation")
                            (severity . ,(pcase type
                                           (0 "info") (1 "warning") (_ "error")))
                            (message . ,(save-excursion
                                          (goto-char pos)
                                          (buffer-substring-no-properties
                                           (line-beginning-position)
                                           (line-end-position))))
                            (file . ,file)
                            (line . ,(compilation--loc->line loc))
                            (column . ,(compilation--loc->col loc)))
                          diagnostics)))))))))
    (nreverse diagnostics)))

;;; Main Entry Point

(defun efrit-tool-get-diagnostics (args)
  "Get diagnostics from IDE systems (Flymake, Flycheck, LSP, compilation).

ARGS is an alist with:
  path - optional file path to get diagnostics for
         If nil, uses current buffer
  sources - optional list of sources to query
            Options: \"flymake\", \"flycheck\", \"lsp\", \"compilation\", \"all\"
            Default: \"all\"
  severity - optional minimum severity filter
             Options: \"error\", \"warning\", \"info\"
             Default: include all

Returns a standard tool response with diagnostics data."
  (efrit-tool-execute get_diagnostics args
    (let* ((path (alist-get 'path args))
           (sources-input (alist-get 'sources args))
           (sources (cond
                     ((null sources-input) '(all))
                     ((stringp sources-input) (list (intern sources-input)))
                     ((vectorp sources-input) (mapcar #'intern (append sources-input nil)))
                     ((listp sources-input) (mapcar #'intern sources-input))
                     (t '(all))))
           (severity-filter (alist-get 'severity args))
           (all-sources (memq 'all sources))
           (project-wide (member path '("project" "*")))
           (buffers (cond
                     ;; every file buffer under the project root: the
                     ;; whole picture after a refactor (claude-code-ide's
                     ;; no-URI mode, 2026-09-28)
                     (project-wide
                      (let ((root (file-truename
                                   (file-name-as-directory
                                    (efrit-resolve-path-simple nil 'read "get_diagnostics")))))
                        (cl-remove-if-not
                         (lambda (b)
                           (when-let* ((f (buffer-file-name b)))
                             (string-prefix-p root (file-truename f))))
                         (buffer-list))))
                     ;; the sandbox first: a buffer the user has open
                     ;; on a file outside the project is still that
                     ;; file, and its diagnostics quote it
                     (path
                      (let* ((file-path (efrit-resolve-path-simple path 'read "get_diagnostics"))
                             (b (or (find-buffer-visiting file-path)
                                    (when (file-exists-p file-path)
                                      (let ((enable-local-variables :safe) (enable-local-eval nil))
                                        (find-file-noselect file-path))))))
                        (when b (efrit-sandbox-check-buffer b "get_diagnostics"))
                        (and b (list b))))
                     (t (list (current-buffer)))))
           (all-diagnostics '())
           (warnings '()))

      ;; Collect diagnostics from each source, per buffer, each entry
      ;; naming its file (several buffers make that necessary)
      (dolist (buffer buffers)
        (let ((here '()))
          (when (or all-sources (memq 'flymake sources))
            (setq here (append here (efrit-tool-get-diagnostics--from-flymake buffer))))
          (when (or all-sources (memq 'flycheck sources))
            (setq here (append here (efrit-tool-get-diagnostics--from-flycheck buffer))))
          (when (or all-sources (memq 'lsp sources))
            (setq here (append here (efrit-tool-get-diagnostics--from-lsp buffer))))
          (let ((file (or (buffer-file-name buffer) (buffer-name buffer))))
            (setq all-diagnostics
                  (append all-diagnostics
                          (mapcar (lambda (d) (cons (cons 'file file) d)) here))))))

      ;; Compilation buffer (not buffer-specific)
      (when (or all-sources (memq 'compilation sources))
        (let ((comp-diags (efrit-tool-get-diagnostics--from-compilation)))
          (setq all-diagnostics (append all-diagnostics comp-diags))))

      ;; Apply severity filter
      (when severity-filter
        (let ((min-severity (pcase severity-filter
                              ("error" 0)
                              ("warning" 1)
                              ("info" 2)
                              (_ 2))))
          (setq all-diagnostics
                (cl-remove-if-not
                 (lambda (diag)
                   (let ((sev (alist-get 'severity diag)))
                     (<= (pcase sev
                           ("error" 0)
                           ("warning" 1)
                           (_ 2))
                         min-severity)))
                 all-diagnostics))))

      ;; Truncate if needed
      (when (> (length all-diagnostics) efrit-tool-get-diagnostics-max-results)
        (push (format "Truncated from %d to %d diagnostics"
                      (length all-diagnostics)
                      efrit-tool-get-diagnostics-max-results)
              warnings)
        (setq all-diagnostics
              (seq-take all-diagnostics efrit-tool-get-diagnostics-max-results)))

      ;; Report active diagnostic systems
      (let ((active-systems '()))
        (when (efrit-tool-get-diagnostics--flymake-available-p)
          (push "flymake" active-systems))
        (when (efrit-tool-get-diagnostics--flycheck-available-p)
          (push "flycheck" active-systems))
        (when (efrit-tool-get-diagnostics--lsp-available-p)
          (push "lsp" active-systems))
        (when (get-buffer "*compilation*")
          (push "compilation" active-systems))

        (efrit-tool-success
         `((diagnostics . ,(vconcat all-diagnostics))
           (count . ,(length all-diagnostics))
           (buffer . ,(and (= 1 (length buffers)) (buffer-name (car buffers))))
           (file . ,(and (= 1 (length buffers)) (buffer-file-name (car buffers))))
           (buffers_scanned . ,(length buffers))
           (active_systems . ,(vconcat active-systems)))
         warnings)))))

(provide 'efrit-tool-get-diagnostics)

;;; efrit-tool-get-diagnostics.el ends here
