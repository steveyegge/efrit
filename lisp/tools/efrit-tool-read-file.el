;;; efrit-tool-read-file.el --- File reading tool -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Keywords: ai, tools
;; Version: 0.12.12

;;; Commentary:
;;
;; This tool provides Claude with the ability to read arbitrary files,
;; not just those open in Emacs buffers.
;;
;; Key features:
;; - Line range support (read specific sections)
;; - Binary file detection
;; - Large file truncation
;; - Sensitive file detection
;; - Encoding detection

;;; Code:

(require 'efrit-tool-utils)
(require 'efrit-file-io)
(require 'cl-lib)

;;; Customization

(defcustom efrit-tool-read-file-max-size 100000
  "Default maximum bytes to read from a file."
  :type 'integer
  :group 'efrit-tool-utils)

(defcustom efrit-tool-read-file-max-line-length 2000
  "Maximum line length before truncating individual lines."
  :type 'integer
  :group 'efrit-tool-utils)

;;; MIME Type Detection

(defconst efrit-tool-read-file--mime-types
  '(("png" . "image/png")
    ("jpg" . "image/jpeg")
    ("jpeg" . "image/jpeg")
    ("gif" . "image/gif")
    ("webp" . "image/webp")
    ("svg" . "image/svg+xml")
    ("pdf" . "application/pdf")
    ("zip" . "application/zip")
    ("gz" . "application/gzip")
    ("tar" . "application/x-tar")
    ("mp3" . "audio/mpeg")
    ("mp4" . "video/mp4")
    ("wav" . "audio/wav")
    ("json" . "application/json")
    ("xml" . "application/xml"))
  "Common file extensions and their MIME types.")

(defun efrit-tool-read-file--mime-type (path)
  "Get MIME type for file at PATH based on extension."
  (let ((ext (file-name-extension path)))
    (when ext
      (cdr (assoc (downcase ext) efrit-tool-read-file--mime-types)))))

;;; Encoding Detection

(defun efrit-tool-read-file--coding-system (name)
  "The coding system NAME (a string, any case) names; `utf-8' when it names none.
NAME comes from the model or from a file's cookie: a name that is no
coding system (\"UTF-8\" spelled by the model, \"whatever\" from a
README) used to be interned and bound as `coding-system-for-read',
and the read failed with \"Invalid coding system\"."
  (let ((coding (and (stringp name) (intern-soft (downcase name)))))
    (if (and coding (coding-system-p coding)) coding 'utf-8)))

(defun efrit-tool-read-file--detect-encoding (path)
  "Detect encoding of file at PATH.
Returns the coding system to use."
  (with-temp-buffer
    (insert-file-contents-literally path nil 0 1024)
    (goto-char (point-min))
    (cond
     ;; An Emacs-style coding cookie: `coding:' as a variable of the
     ;; -*- line, so a word that ends in it (`encoding: whatever')
     ;; does not match
     ((re-search-forward "-\\*-\\(?:.*[ \t;]\\)?coding: *\\([^ \t;]+?\\)\\(?:[ \t;]\\|-\\*-\\|$\\)" nil t)
      (efrit-tool-read-file--coding-system (match-string 1)))
     ;; Check UTF-8 BOM
     ((looking-at "\xef\xbb\xbf")
      'utf-8-with-signature)
     ;; Check UTF-16 BOM
     ((looking-at "\xff\xfe")
      'utf-16-le)
     ((looking-at "\xfe\xff")
      'utf-16-be)
     ;; Default to utf-8
     (t 'utf-8))))

;;; Main Implementation

(defun efrit-tool-read-file--read-lines (path start end encoding max-size)
  "Read lines START to END from file at PATH.
ENCODING is the coding system to use.  START alone reads to the end
of the file, END alone from its first line.
MAX-SIZE caps the content returned, with or without a range.
Returns a plist with :content, :lines-read, :total-lines (nil when the
file was not read whole), :truncated."
  (let* ((coding-system-for-read encoding)
         ;; A visiting buffer's text (unsaved edits included) is what
         ;; the user sees and what edit_file will operate on; read
         ;; that rather than the stale disk copy.
         (vbuf (efrit-file-visiting-buffer path))
         (live (and vbuf (buffer-modified-p vbuf)))
         content lines-read total-lines truncated)
    (cl-flet ((insert-source (&optional beg end)
                (if vbuf
                    (let ((text (with-current-buffer vbuf
                                  (save-restriction (widen)
                                    (buffer-substring-no-properties (point-min) (point-max))))))
                      (insert (if (and beg end)
                                  (substring text (min beg (length text)) (min end (length text)))
                                text)))
                  (insert-file-contents path nil beg end))))
    (with-temp-buffer
      (condition-case err
          (progn
            (if (or start end)
                ;; A line range: from START (default the first line) to
                ;; END (default the last), never more than MAX-SIZE
                ;; characters of it
                (let ((start (max 1 (or start 1))))
                  (insert-source)
                  (setq total-lines (count-lines (point-min) (point-max)))
                  (goto-char (point-min))
                  (forward-line (1- start))
                  (let* ((range-start (point))
                         (range-end (if end
                                        (progn (forward-line (- (max end start) start -1)) (point))
                                      (point-max)))
                         (capped-end (min range-end (+ range-start max-size))))
                    (setq truncated (< capped-end range-end))
                    (setq content (buffer-substring-no-properties range-start capped-end))
                    (setq lines-read (format "%d-%d" start
                                             (if (> capped-end range-start)
                                                 (line-number-at-pos (1- capped-end))
                                               start)))))
              ;; No range: the first MAX-SIZE bytes.  A file over the cap
              ;; is not read a second time to count its lines: the
              ;; count is unknown then
              (if (> (file-attribute-size (file-attributes path)) max-size)
                  (progn
                    (insert-source 0 max-size)
                    (setq truncated t))
                (insert-source)
                (setq total-lines (count-lines (point-min) (point-max))))
              (setq content (buffer-string))
              (setq lines-read (format "1-%d" (count-lines (point-min) (point-max))))))
        (error
         (signal 'file-error (list "Error reading file" (error-message-string err))))))
      (list :content content
            :lines-read lines-read
            :total-lines total-lines
            :truncated truncated
            :from-buffer (and vbuf t)
            :unsaved live))))

(defun efrit-tool-read-file (args)
  "Read a file and return its contents with metadata.

ARGS is an alist with:
  path       - file to read (required)
  start_line - line to start from (1-indexed, optional)
  end_line   - line to end at (inclusive, optional)
  encoding   - encoding override (optional)
  max_size   - max bytes to read (default: 100000)

Returns a standard tool response with file contents."
  (efrit-tool-execute read_file args
    (let* ((path-input (or (alist-get 'path args) ""))
           (start-line (alist-get 'start_line args))
           (end-line (alist-get 'end_line args))
           (encoding-override (alist-get 'encoding args))
           ;; the model's max_size can lower the cap, never raise it
           (max-size (let ((asked (alist-get 'max_size args)))
                       (if (natnump asked)
                           (max 1 (min asked efrit-tool-read-file-max-size))
                         efrit-tool-read-file-max-size)))
           (warnings '()))

      ;; Validate path is provided
      (when (string-empty-p path-input)
        (signal 'user-error (list "Path is required")))

      ;; Resolve path with sandbox check
      (let* ((path-info (efrit-resolve-path path-input 'read "read_file"))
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
          (push (format "Sensitive file: %s" path-relative) warnings))

        ;; Check if binary
        (if (efrit-tool-binary-file-p path 8192)
            ;; Binary file - return metadata only
            (let ((attrs (file-attributes path)))
              (efrit-tool-success
               `((path . ,path)
                 (path_relative . ,path-relative)
                 (is_binary . t)
                 (size . ,(file-attribute-size attrs))
                 (mtime . ,(efrit-tool-format-time
                            (file-attribute-modification-time attrs)))
                 (mime_type . ,(or (efrit-tool-read-file--mime-type path)
                                   "application/octet-stream"))
                 (content . :json-null))
               (cons "Binary file detected, content not returned" warnings)))

          ;; Text file - read contents
          (let* ((encoding (if encoding-override
                               (efrit-tool-read-file--coding-system encoding-override)
                             (efrit-tool-read-file--detect-encoding path)))
                 (read-result (efrit-tool-read-file--read-lines
                               path start-line end-line encoding max-size))
                 (attrs (file-attributes path)))

            (when (plist-get read-result :truncated)
              (push (format "Content truncated at %dKB. Use start_line/end_line for specific sections."
                            (/ max-size 1000))
                    warnings))
            (when (plist-get read-result :unsaved)
              (push "Content is from the live buffer, which has UNSAVED changes; the file on disk differs. edit_file operates on the buffer."
                    warnings))

            (efrit-tool-success
             `((path . ,path)
               (path_relative . ,path-relative)
               (content . ,(plist-get read-result :content))
               (encoding . ,(symbol-name encoding))
               (size . ,(file-attribute-size attrs))
               (mtime . ,(efrit-tool-format-time
                          (file-attribute-modification-time attrs)))
               (total_lines . ,(or (plist-get read-result :total-lines) :json-null))
               (lines_returned . ,(plist-get read-result :lines-read))
               (truncated . ,(if (plist-get read-result :truncated) t :json-false))
               (from_live_buffer . ,(if (plist-get read-result :from-buffer) t :json-false)))
             warnings)))))))

(provide 'efrit-tool-read-file)

;;; efrit-tool-read-file.el ends here
