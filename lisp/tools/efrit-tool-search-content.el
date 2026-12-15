;;; efrit-tool-search-content.el --- Content search tool -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Keywords: ai, tools
;; Version: 0.12.12

;;; Commentary:
;;
;; This tool provides grep-like content search across the codebase.
;; It uses ripgrep when available for best performance.
;;
;; Key features:
;; - Literal and regex search
;; - Context lines (before/after)
;; - File pattern filtering
;; - Case sensitivity control
;; - Pagination support

;;; Code:

(require 'efrit-tool-utils)
(require 'efrit-common)
(require 'efrit-tool-introspect)   ; the model-regexp guards of buffer_scan
(require 'project)
(require 'cl-lib)
(require 'json)

;;; Customization

(defcustom efrit-tool-search-max-results 50
  "Default maximum number of search results."
  :type 'integer
  :group 'efrit-tool-utils)

(defcustom efrit-tool-search-context-lines 2
  "Default number of context lines before and after matches."
  :type 'integer
  :group 'efrit-tool-utils)

(defcustom efrit-tool-search-max-line-length 500
  "Maximum line length before truncation in search results."
  :type 'integer
  :group 'efrit-tool-utils)

(defcustom efrit-tool-search-max-files 5000
  "Maximum files the Elisp fallback search will scan (ef-b10b).
The fallback runs synchronously on the UI thread; without a cap a
big search root (observed: a 27-clone container dir) freezes Emacs
for minutes.  When the cap is hit the search returns partial results
plus a warning telling Claude to narrow the scope."
  :type 'integer
  :group 'efrit-tool-utils)

(defcustom efrit-tool-search-max-seconds 10
  "Wall-clock budget in seconds for the Elisp fallback search (ef-b10b).
On timeout the search stops and returns whatever it found, with a
warning telling Claude to narrow the scope."
  :type 'number
  :group 'efrit-tool-utils)

(defconst efrit-tool-search--prune-dirs
  '(".git" ".hg" ".svn" "node_modules" "build" "dist" "target"
    ".gradle" "eln-cache" "elpa" "straight" ".beads" "__pycache__"
    ".venv" "venv" ".next" ".cache")
  "Directory basenames the Elisp fallback never descends into (ef-b10b).")

;;; Tool Detection

(defvar efrit-tool-search--ripgrep-available (make-hash-table :test 'equal)
  "Cache for ripgrep availability, keyed by host (`file-remote-p' or nil).")

(defun efrit-tool-search--ripgrep-available-p (&optional directory)
  "Check if ripgrep (rg) is available on the host of DIRECTORY.
DIRECTORY defaults to `default-directory'; for a Tramp path the
remote PATH is consulted.  Results are cached per host."
  (let* ((dir (or directory default-directory))
         (host (or (file-remote-p dir) "local"))
         (cached (gethash host efrit-tool-search--ripgrep-available 'unknown)))
    (if (eq cached 'unknown)
        (puthash host (and (efrit-tool-executable-find "rg" dir) t)
                 efrit-tool-search--ripgrep-available)
      cached)))

(defun efrit-tool-search--grep-available-p (&optional directory)
  "Check if grep is available on the host of DIRECTORY."
  (and (efrit-tool-executable-find "grep" (or directory default-directory)) t))

;;; Ripgrep Implementation

(defun efrit-tool-search--escape-pattern (pattern is-regex)
  "Escape PATTERN for search.
If IS-REGEX is nil, escape regex special characters."
  (if is-regex
      pattern
    ;; Escape regex special chars for literal search
    (regexp-quote pattern)))

(defun efrit-tool-search--build-rg-args (pattern path file-pattern context-lines
                                                  max-results case-sensitive is-regex)
  "Build ripgrep command arguments."
  (let ((args (list "--json"
                    "--line-number"
                    "--column"
                    (format "--context=%d" context-lines)
                    (format "--max-count=%d" (* max-results 2)))))  ; Get extra for context dedup
    (unless case-sensitive
      (push "--ignore-case" args))
    (when file-pattern
      (push (format "--glob=%s" file-pattern) args))
    (unless is-regex
      (push "--fixed-strings" args))
    ;; The pattern goes after -e and the path after --, so neither is
    ;; ever read as an option: a model pattern of "--pre=sh" would
    ;; otherwise make rg run sh on every file it searched
    (nconc (nreverse args) (list "-e" pattern "--" path))))

(defun efrit-tool-search--truncate-line (line max-length)
  "Truncate LINE if longer than MAX-LENGTH.
Uses `efrit-truncate-string'."
  (efrit-truncate-string line max-length))

(defun efrit-tool-search--parse-rg-output (output project-root max-results)
  "Parse ripgrep JSON output into structured results.
Returns a plist with :matches and :files-searched."
  (let ((matches '())
        (files-seen (make-hash-table :test 'equal))
        (current-file nil)
        (context-before '())
        (match-count 0))
    (dolist (line (split-string output "\n" t))
      (when (string-prefix-p "{" line)
        (condition-case nil
            (let* ((json-object-type 'alist)
                   (json-key-type 'symbol)  ; Ensure symbol keys for alist-get
                   (obj (json-read-from-string line))
                   (type (alist-get 'type obj)))
              (pcase type
                ("begin"
                 ;; Path can be a string or an object with 'text' key
                 (let ((path-data (alist-get 'path (alist-get 'data obj))))
                   (setq current-file (if (stringp path-data)
                                          path-data
                                        (alist-get 'text path-data))))
                 (puthash current-file t files-seen)
                 (setq context-before '()))
                ("context"
                 (let ((text (alist-get 'text (alist-get 'lines (alist-get 'data obj)))))
                   (when text
                     (push (efrit-tool-search--truncate-line
                            (string-trim-right text)
                            efrit-tool-search-max-line-length)
                           context-before)
                     (when (> (length context-before) efrit-tool-search-context-lines)
                       (setq context-before
                             (seq-take context-before efrit-tool-search-context-lines))))))
                ("match"
                 (when (< match-count max-results)
                   (let* ((data (alist-get 'data obj))
                          ;; Path can be string or object with 'text' key
                          (path-data (alist-get 'path data))
                          (path (if (stringp path-data)
                                    path-data
                                  (alist-get 'text path-data)))
                          (line-num (alist-get 'line_number data))
                          (submatches (alist-get 'submatches data))
                          (column (when submatches
                                    (1+ (alist-get 'start (aref submatches 0)))))
                          (text (alist-get 'text (alist-get 'lines data))))
                     (push `((file . ,(expand-file-name path project-root))
                             (file_relative . ,path)
                             (line . ,line-num)
                             (column . ,column)
                             (content . ,(efrit-tool-search--truncate-line
                                          (string-trim-right (or text ""))
                                          efrit-tool-search-max-line-length))
                             (context_before . ,(vconcat (nreverse context-before))))
                           matches)
                     (setq match-count (1+ match-count))
                     (setq context-before '()))))))
          (error nil))))
    (list :matches (vconcat (nreverse matches))
          :files-searched (hash-table-count files-seen)
          :total-matches match-count)))

(defun efrit-tool-search--rg-search (pattern path file-pattern context-lines
                                             max-results case-sensitive is-regex)
  "Search using ripgrep."
  (let* ((default-directory path)
         (args (efrit-tool-search--build-rg-args
                pattern "." file-pattern context-lines
                max-results case-sensitive is-regex))
         (output-buffer (generate-new-buffer " *efrit-rg-output*"))
         exit-code output)
    (unwind-protect
        (progn
          ;; default-directory is PATH, so on a remote root this runs
          ;; rg on the remote host over "."
          (setq exit-code
                (apply #'efrit-tool-call-process "rg" nil output-buffer nil args))
          (setq output (with-current-buffer output-buffer (buffer-string)))
          (if (memq exit-code '(0 1))  ; 0=matches, 1=no matches
              (efrit-tool-search--parse-rg-output output path max-results)
            (list :matches []
                  :files-searched 0
                  :total-matches 0
                  :error (format "rg failed with exit code %d" exit-code))))
      (kill-buffer output-buffer))))

;;; Elisp Fallback Implementation

(defun efrit-tool-search--elisp-search (pattern path file-pattern context-lines
                                                max-results case-sensitive is-regex)
  "Search using Emacs Lisp (slow fallback).
Runs synchronously on the UI thread, so it is bounded (ef-b10b):
VCS/build/dependency dirs are pruned, at most
`efrit-tool-search-max-files' files are scanned, and the whole scan
stops after `efrit-tool-search-max-seconds'.  Partial results carry
a :warnings list telling Claude to narrow the scope.  A regexp that
nests a quantifier is refused, and the pattern is matched one line at
a time unless it can match a newline (`efrit-tool-introspect-re-search'),
so the time budget also ends a slow pattern between the lines of one
file."
  (let* ((matches '())
         (files-searched 0)
         (match-count 0)
         (warnings '())
         (deadline (+ (float-time) efrit-tool-search-max-seconds))
         (regex (if is-regex
                    (efrit-tool-introspect-check-regexp pattern)
                  (regexp-quote pattern)))
         (case-fold-search (not case-sensitive))
         ;; Get file list.  The git test must be about PATH, not the
         ;; project root: gating on the project root and running
         ;; ls-files there returned garbage paths (and silent zero
         ;; matches) whenever path pointed elsewhere (ef-b10b).
         (files (or (when-let* ((project (project-current nil path)))
                      ;; the project's own file list (VC-aware,
                      ;; ignores honoured), narrowed to PATH
                      (cl-remove-if-not
                       (lambda (f) (string-prefix-p (file-name-as-directory path) f))
                       (project-files project)))
                    ;; Never descend into VCS/build/dependency dirs: on a
                    ;; big non-git root (observed: a 27-clone container
                    ;; dir) the unpruned walk froze Emacs for minutes.
                    (directory-files-recursively
                     path "." nil
                     (lambda (dir)
                       (not (member (file-name-nondirectory
                                     (directory-file-name dir))
                                    efrit-tool-search--prune-dirs)))))))
    ;; Filter by file pattern
    (when file-pattern
      (let ((file-regex (wildcard-to-regexp file-pattern)))
        (setq files (cl-remove-if-not
                     (lambda (f) (string-match-p file-regex f))
                     files))))
    ;; Cap the number of files scanned
    (when (> (length files) efrit-tool-search-max-files)
      (push (format "Scanned only the first %d of %d candidate files - narrow the search with path or file_pattern"
                    efrit-tool-search-max-files (length files))
            warnings)
      (setq files (seq-take files efrit-tool-search-max-files)))
    ;; Search each file
    (catch 'done
      (dolist (file files)
        (when (and (file-regular-p file)
                   ;; a symlink to a file outside the search root is
                   ;; outside the grant the root's check gave (ripgrep
                   ;; skips symlinks; the two must agree on the boundary)
                   (or (not (file-symlink-p file))
                       (efrit-tool--path-in-directory-p (file-truename file) path))
                   (not (efrit-tool-binary-file-p file)))
          (setq files-searched (1+ files-searched))
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (let ((more t))
              (while (and more (< match-count max-results)
                          (efrit-tool-introspect-re-search regex nil deadline))
                (let* ((line-num (line-number-at-pos (match-beginning 0)))
                       (col (- (match-beginning 0) (line-beginning-position)))
                       (line-content (buffer-substring-no-properties
                                      (line-beginning-position)
                                      (line-end-position)))
                       (context-before (efrit-tool-search--get-context-lines
                                        (- line-num context-lines) (1- line-num))))
                  (push `((file . ,file)
                          (file_relative . ,(file-relative-name file path))
                          (line . ,line-num)
                          (column . ,(1+ col))
                          (content . ,(efrit-tool-search--truncate-line
                                       line-content
                                       efrit-tool-search-max-line-length))
                          (context_before . ,(vconcat context-before)))
                        matches)
                  (setq match-count (1+ match-count))
                  (when (>= match-count max-results)
                    (throw 'done nil)))
                ;; an empty match must still advance, or the same spot
                ;; is reported until max-results is reached
                (when (= (match-beginning 0) (match-end 0))
                  (if (eobp) (setq more nil) (forward-char 1)))))))
        ;; Wall-clock budget: stop with partial results rather than
        ;; freezing the UI.  Inside a file the search helper gives up
        ;; between lines at the same deadline.
        (when (> (float-time) deadline)
          (push (format "Search stopped after %ds time budget (%d files scanned) - narrow the search with path or file_pattern, or install ripgrep"
                        efrit-tool-search-max-seconds files-searched)
                warnings)
          (throw 'done nil))))
    (list :matches (vconcat (nreverse matches))
          :files-searched files-searched
          :total-matches match-count
          :warnings (nreverse warnings))))

(defun efrit-tool-search--get-context-lines (start-line end-line)
  "Get context lines from START-LINE to END-LINE in current buffer."
  (let ((lines '()))
    (save-excursion
      (goto-char (point-min))
      (forward-line (1- (max 1 start-line)))
      (dotimes (_ (- (min end-line (line-number-at-pos (point-max))) start-line -1))
        (push (efrit-tool-search--truncate-line
               (buffer-substring-no-properties
                (line-beginning-position) (line-end-position))
               efrit-tool-search-max-line-length)
              lines)
        (forward-line 1)))
    (nreverse lines)))

;;; Main Tool Function

(defun efrit-tool-search-content (args)
  "Search for content across the codebase.

ARGS is an alist with:
  pattern        - search pattern (required)
  is_regex       - treat pattern as regex (default: false)
  path           - search scope (default: project root)
  file_pattern   - glob filter (e.g., \"*.el\")
  context_lines  - lines before/after (default: 2)
  max_results    - limit results (default: 50)
  case_sensitive - case sensitivity (default: false)
  offset         - pagination offset (default: 0)

Returns a standard tool response with search results."
  (efrit-tool-execute search_content args
    (let* ((pattern (alist-get 'pattern args))
           (is-regex (efrit-json-bool (alist-get 'is_regex args)))
           (path-input (alist-get 'path args))
           (file-pattern (alist-get 'file_pattern args))
           (context-lines (or (alist-get 'context_lines args)
                              efrit-tool-search-context-lines))
           (max-results (or (alist-get 'max_results args)
                            efrit-tool-search-max-results))
           (case-sensitive (efrit-json-bool (alist-get 'case_sensitive args)))
           (offset (or (alist-get 'offset args) 0))
           (warnings '()))

      ;; Validate pattern
      (unless (and pattern (not (string-empty-p pattern)))
        (signal 'user-error (list "Search pattern is required")))
      ;; A glob never starts with "-"; one that does is an attempt at
      ;; an rg option (it is one argument today, but say so)
      (when (and (stringp file-pattern) (string-prefix-p "-" file-pattern))
        (signal 'user-error (list "file_pattern must be a glob, not an option" file-pattern)))

      ;; Resolve path
      (let* ((path-info (efrit-resolve-path path-input 'read "search_content"))
             (path (plist-get path-info :path)))

        ;; Ensure path is a directory
        (unless (file-directory-p path)
          (signal 'user-error (list "Search path must be a directory" path)))

        ;; Run search - request extra to support offset
        (let* ((fetch-count (+ max-results offset 1))  ; +1 to detect if more available
               (result (if (efrit-tool-search--ripgrep-available-p path)
                           (efrit-tool-search--rg-search
                            pattern path file-pattern context-lines
                            fetch-count case-sensitive is-regex)
                         (progn
                           (push "Using slow Elisp fallback (ripgrep not available - install it, e.g. brew install ripgrep)" warnings)
                           (efrit-tool-search--elisp-search
                            pattern path file-pattern context-lines
                            fetch-count case-sensitive is-regex)))))

          ;; Surface fallback bounding warnings (file cap / time budget,
          ;; ef-b10b) so Claude knows the scan was partial and narrows
          (setq warnings (append warnings (plist-get result :warnings)))

          ;; Apply offset pagination
          (let* ((all-matches (append (plist-get result :matches) nil))
                 (matches-after-offset (seq-drop all-matches offset))
                 (returned-matches (seq-take matches-after-offset max-results))
                 (has-more (> (length matches-after-offset) max-results))
                 (total-fetched (length all-matches)))

            (efrit-tool-success
             `((matches . ,(vconcat returned-matches))
               (total_fetched . ,total-fetched)
               (returned . ,(length returned-matches))
               (offset . ,offset)
               (files_searched . ,(plist-get result :files-searched))
               (truncated . ,(if has-more t :json-false))
               ,@(when has-more
                   `((continuation_hint . ,(format "Use offset=%d to get more"
                                                   (+ offset (length returned-matches))))))
               (search_tool . ,(if (efrit-tool-search--ripgrep-available-p path)
                                   "ripgrep" "elisp")))
             warnings)))))))

(provide 'efrit-tool-search-content)

;;; efrit-tool-search-content.el ends here
