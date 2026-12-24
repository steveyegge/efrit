;;; efrit-tool-edit-file.el --- Surgical file editing tool -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Keywords: ai, tools
;; Version: 0.12.12

;;; Commentary:
;;
;; This tool provides Claude with the ability to make surgical edits to files
;; using find-and-replace. This is the PRIMARY tool for file editing.
;;
;; Key features:
;; - Exact string matching (old_str must match exactly)
;; - Uniqueness check (old_str must be unique unless replace_all=true)
;; - Git-style diff output showing changes
;; - Automatic file saving
;; - Sandbox enforcement (paths must stay within project root)

;;; Code:

(require 'efrit-tool-utils)
(require 'efrit-file-io)
(require 'efrit-common)
(require 'cl-lib)
(require 'diff)
(require 'efrit-tool-undo-edit)

;;; Customization

(defcustom efrit-tool-edit-file-backup nil
  "When non-nil, make an Emacs backup of a file before `edit_file' changes it.
The backup follows the user's own settings (`make-backup-files',
`backup-directory-alist', `version-control'), through
`backup-buffer' on a buffer visiting the file.  Off by default: the
original content is kept for `undo_edit' anyway, and a file edited
while visited is saved by `basic-save-buffer', which applies those
settings itself.  Until 0.12.26 this copied the file to `FILE~'
beside it regardless of the user's configuration (tzz, 2026-10-19:
\"efrit keeps creating file~ backups everywhere\")."
  :type 'boolean
  :group 'efrit-tool-utils)

(defun efrit-tool-edit-file--backup (path)
  "Back PATH up the way the user's Emacs would, when they ask for it.
Does nothing when `make-backup-files' is nil: the user turned backups
off, and efrit does not have its own opinion.  Always by copying:
`backup-buffer' otherwise renames the file to its backup name and
counts on the save that follows to write it back, and nothing here
saves a buffer that is not visiting (the edit then failed with
file-missing) or one left unsaved by `efrit-file-save-after-edit'."
  (when make-backup-files
    (let ((buf (find-buffer-visiting path))
          (backup-by-copying t))
      (if buf
          (with-current-buffer buf (backup-buffer))
        ;; no live buffer: a throwaway one, so backup-directory-alist
        ;; and friends decide where the copy goes
        (with-temp-buffer
          (insert-file-contents path)
          (setq buffer-file-name path)
          (set-buffer-modified-p t)
          (backup-buffer)
          (setq buffer-file-name nil)
          (set-buffer-modified-p nil))))))

(defcustom efrit-tool-edit-file-max-size 1000000
  "Maximum file size in bytes for editing (default: 1MB)."
  :type 'integer
  :group 'efrit-tool-utils)

;;; Diff Generation

(define-obsolete-function-alias 'efrit-tool-edit-file--generate-diff
  #'efrit-tool-unified-diff "0.12.12")

;;; Main Implementation

(defun efrit-tool-edit-file (args)
  "Edit a file by replacing old_str with new_str.

ARGS is an alist with:
  path        - file to edit (required, must be absolute)
  old_str     - exact text to find (required)
  new_str     - text to replace with (required)
  replace_all - if true, replace all occurrences (default: false)

Returns a standard tool response with diff showing changes."
  (efrit-tool-execute edit_file args
    (let* ((path-input (or (alist-get 'path args) ""))
           (old-str (alist-get 'old_str args))
           (new-str (alist-get 'new_str args))
           (replace-all (efrit-json-bool (alist-get 'replace_all args)))
           (warnings '()))

      ;; Validate required inputs
      (when (string-empty-p path-input)
        (signal 'user-error (list "Path is required")))
      (unless old-str
        (signal 'user-error (list "old_str is required")))
      (when (string-empty-p old-str)
        (signal 'user-error (list "old_str must be a non-empty string")))
      (unless new-str
        (signal 'user-error (list "new_str is required")))

      ;; old_str and new_str must be different
      (when (string= old-str new-str)
        (signal 'user-error (list "old_str and new_str must be different")))

      ;; Resolve path with sandbox check
      (let* ((path-info (efrit-resolve-path path-input 'write "edit_file"))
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
          (push (format "Editing sensitive file: %s" path-relative) warnings))

        ;; Check file size
        (let ((size (file-attribute-size (file-attributes path))))
          (when (> size efrit-tool-edit-file-max-size)
            (signal 'user-error
                    (list (format "File too large (%d bytes, max %d)"
                                  size efrit-tool-edit-file-max-size)))))

        ;; Check if binary
        (when (efrit-tool-binary-file-p path 8192)
          (signal 'user-error (list "Cannot edit binary file" path)))

        ;; Read what the user sees (visiting buffer if any, else disk)
        (let* ((original-content (efrit-file-read-string path))
               (match-count (with-temp-buffer
                              (insert original-content)
                              (goto-char (point-min))
                              ;; exact case: the replacement counts
                              ;; the same way (efrit-file-io)
                              (let ((count 0) (case-fold-search nil))
                                (while (search-forward old-str nil t)
                                  (cl-incf count))
                                count))))

          ;; Check for matches
          (cond
           ((= match-count 0)
            (signal 'user-error
                    (list "old_str not found in file"
                          (format "Searched for: %s"
                                  (if (> (length old-str) 100)
                                      (concat (substring old-str 0 100) "...")
                                    old-str)))))

           ((and (> match-count 1) (not replace-all))
            (signal 'user-error
                    (list (format "old_str appears %d times in file. Use replace_all=true to replace all, or add more context to make it unique."
                                  match-count)))))

          (when (and efrit-tool-edit-file-backup (file-exists-p path))
            (efrit-tool-edit-file--backup path))

          ;; Apply.  efrit-file-replace re-verifies that the content is
          ;; still ORIGINAL-CONTENT right before changing anything: the
          ;; user may have typed, or a permission prompt may have
          ;; blocked, between our read above and now.  When a buffer
          ;; visits the file the change is made there, in one undo
          ;; group, and saved.
          (let* ((result (efrit-file-replace path old-str new-str replace-all
                                             original-content))
                 (new-content (plist-get result :content))
                 (diff-output (efrit-tool-unified-diff
                               original-content new-content path)))

            ;; Register with undo system; a sensitive file leaves no
            ;; copy of its content there
            (efrit-undo-edit--register-edit path original-content
                                            :new-content new-content
                                            :sensitive (plist-get path-info :is-sensitive))
            (when (plist-get path-info :is-sensitive)
              (push "undo_edit cannot restore a sensitive file: its original content is not kept" warnings))
            (when (plist-get result :coding-changed)
              (push (format "%s was written as UTF-8: its own encoding cannot hold a character of new_str (line ends kept)"
                            path-relative)
                    warnings))
        ;; Balance check for Lisp targets: tell the model now, not at load
        (when (string-match-p "\\.el\\'" path)
          (when-let* ((problem (efrit-lisp-syntax-problem new-content)))
            (push (format "Lisp syntax problem in the written file: %s. Fix it before evaluating." problem)
                  warnings)))

            (when (eq (plist-get result :via) 'buffer)
              (push (format "Applied in the live buffer visiting %s%s%s"
                            path-relative
                            (if (plist-get result :saved) " and saved"
                              " (buffer left modified, not saved)")
                            (pcase (plist-get result :reconciled)
                              ('reverted "; the file had changed on disk and the buffer held no edits, so it was reverted first")
                              ('kept "; the file had changed on disk, the buffer's unsaved edits were kept and now overwrite it")
                              (_ "")))
                    warnings))

            ;; Return success with diff
            (efrit-tool-success
             `((path . ,path)
               (path_relative . ,path-relative)
               (replacements . ,(plist-get result :count))
               (applied_via . ,(symbol-name (plist-get result :via)))
               (diff . ,diff-output)
               (old_size . ,(length original-content))
               (new_size . ,(length new-content)))
             warnings)))))))

(provide 'efrit-tool-edit-file)

;;; efrit-tool-edit-file.el ends here
