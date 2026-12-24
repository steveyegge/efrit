;;; efrit-tool-utils.el --- Standardized utilities for efrit tools -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Keywords: ai, tools
;; Version: 0.12.12

;;; Commentary:
;;
;; This module provides standardized infrastructure for efrit tools:
;;
;; 1. PATH HANDLING
;;    - Project root detection via project.el
;;    - Resolution of absolute and project-relative paths
;;    - Sandbox enforcement (paths must stay within project root)
;;
;; 2. RESPONSE FORMAT
;;    - Consistent success/error response structure
;;    - Standardized error types
;;    - Warning accumulation
;;
;; 3. LARGE RESULT HANDLING
;;    - Truncation indicators
;;    - Pagination support (offset/limit)
;;
;; All new tools should use these utilities to ensure consistency.

;;; Code:

(require 'project)
(require 'vc)
(require 'json)
(require 'cl-lib)
(require 'url-parse)
(require 'efrit-config)
(require 'dom)
(declare-function efrit-sandbox-check "efrit-sandbox")
(declare-function efrit-vcs-diff-strings "efrit-vcs" (old new &optional old-label new-label))
(declare-function efrit-sandbox-abbreviate "efrit-sandbox")
(defvar efrit-sandbox-enabled)

;;; Customization

(defgroup efrit-tool-utils nil
  "Utilities for efrit tools."
  :group 'efrit
  :prefix "efrit-tool-")

(defcustom efrit-project-sandbox t
  "When non-nil, restrict file tools to project root.
This prevents accidental access to files outside the project."
  :type 'boolean
  :group 'efrit-tool-utils)

(defvar efrit-project-root nil
  "Explicitly set project root directory.
When non-nil, this takes precedence over `project-current' detection.
This is useful for daemon mode where `default-directory' may be `~/'
and there's no file visiting to provide project context.

Can be set via:
- The `set_project_root' tool
- Programmatically via `(setq efrit-project-root \"/path/to/project\")'
- Automatically from file-visiting buffers")

(defcustom efrit-sensitive-file-patterns
  '("\\.env\\'" "\\.env\\.[^/]*\\'"
    "credentials" "\\.pem\\'" "\\.key\\'"
    "\\.authinfo\\'" "\\.netrc\\'"
    "id_rsa" "id_ed25519" "id_ecdsa"
    "\\.gnupg/" "password" "secret")
  "Patterns for files that require extra caution.
These patterns are matched against file paths.
Matched files will trigger warnings or require confirmation."
  :type '(repeat string)
  :group 'efrit-tool-utils)

;;; Error Types

(defconst efrit-tool-error-types
  '(not_found
    permission_denied
    timeout
    invalid_input
    sandbox_violation
    sensitive_file
    parse_error
    execution_error
    rate_limited)
  "Standard error types for tool responses.")

;;; Path Handling

;;; HTML text
(defun efrit-tool--dom-text (node &optional separator)
  "The text under DOM NODE, joined by SEPARATOR.
`dom-inner-text' arrived in Emacs 31.1; `dom-texts' works everywhere
this package supports and is kept behind this name."
  (with-suppressed-warnings ((obsolete dom-texts))
    (dom-texts node separator)))

;;; Canonical paths

(defun efrit-canonical-path (path)
  "Canonical form of PATH: the one spelling a root or a grant target is keyed on.
Expanded, symlinks resolved where the path exists, directories with a
trailing slash.  Remote identity is preserved.  The sandbox's grants
and the settings registry both key on this form, so a project reached
through a symlink is one project.

A remote PATH is canonicalized lexically only: deciding whether to
ask must not open a TRAMP connection (that made the sandbox itself
connect to a host, or hang on one that is down, 2026-09-28), and the
policy is per host anyway, so symlinks there do not change the
answer.  The remote identity is kept as written."
  (if (file-remote-p path)
      (let* ((remote (file-remote-p path))
             (local (file-remote-p path 'localname))
             (clean (if (and local (file-name-absolute-p local))
                        (let ((file-name-handler-alist nil))
                          (expand-file-name local "/"))
                      (or local "/"))))
        (concat remote (if (and (string-suffix-p "/" (or local "")) (not (string= clean "/")))
                           (file-name-as-directory clean)
                         clean)))
    (efrit--canonical-local-path path)))

(defun efrit--canonical-local-path (path)
  "`efrit-canonical-path' for a local PATH (may touch the filesystem)."
  (let* ((expanded (expand-file-name path))
         (resolved (if (file-exists-p expanded)
                       (condition-case nil (file-truename expanded) (error expanded))
                     ;; resolve the deepest existing ancestor so a new
                     ;; path under a symlinked dir canonicalizes right.
                     ;; All the way up, not one level: `mkdir -p
                     ;; old/files' under a symlinked checkout left the
                     ;; symlink unresolved, the grant (on the truename)
                     ;; did not match, and the user's `p' looked
                     ;; ignored (tzz, 2026-10-15: "note I DID grant
                     ;; write access")
                     (let ((dir (directory-file-name expanded)) (tail nil))
                       (while (and dir (not (file-exists-p dir))
                                   (not (equal dir (directory-file-name (file-name-directory dir)))))
                         (push (file-name-nondirectory dir) tail)
                         (setq dir (directory-file-name (file-name-directory dir))))
                       (if (and dir (file-exists-p dir) tail)
                           (concat (file-name-as-directory
                                    (condition-case nil (file-truename dir) (error dir)))
                                   (mapconcat #'identity tail "/")
                                   (if (directory-name-p expanded) "/" ""))
                         expanded)))))
    (if (file-directory-p resolved)
        (file-name-as-directory resolved)
      resolved)))

;;; Checkouts
;;
;; The top-level function, its cache and the forget command keep the
;; `efrit-sandbox' prefix.  The eval inspector refuses that prefix, so
;; an eval_sexp form cannot write the cache and move a root to a
;; checkout that holds wider grants.

(defvar efrit-sandbox--git-toplevel-cache (make-hash-table :test 'equal)
  "Directory -> its git top-level (or `none'), for `efrit-sandbox--git-toplevel'.")

(defun efrit-sandbox--git-toplevel (dir)
  "The canonical git work-tree root containing DIR, or nil.
Cached per directory; a repository created after the first lookup is
seen after `efrit-sandbox-forget-git-toplevels'."
  (let ((cached (gethash dir efrit-sandbox--git-toplevel-cache)))
    (cond
     ((eq cached 'none) nil)
     (cached cached)
     (t
      ;; VC finds the work tree without running git (the backend walks
      ;; up for its marker directory); a remote DIR is never probed
      (let* ((top (and (not (file-remote-p dir))
                       (file-directory-p dir)
                       (let* ((backend (ignore-errors (vc-responsible-backend dir)))
                              (root (and backend (ignore-errors (vc-call-backend backend 'root dir)))))
                         (and root (efrit-canonical-path (expand-file-name root)))))))
        (puthash dir (or top 'none) efrit-sandbox--git-toplevel-cache)
        top)))))

(defun efrit-sandbox-forget-git-toplevels ()
  "Drop the git top-level cache."
  (clrhash efrit-sandbox--git-toplevel-cache))

(defun efrit-checkout-root (dir)
  "The checkout that contains directory DIR when it counts as a project, or nil.
The one place that decides it: for the project root, for where a
project grant is kept and for where a project setting is kept.  The
home directory or / as a work tree (a dotfiles checkout) is not a
project: a grant or a setting on it would cover everything."
  (let ((top (efrit-sandbox--git-toplevel dir)))
    (and top
         (not (string= top (efrit-canonical-path "~")))
         (not (string= top "/"))
         top)))

(defcustom efrit-default-project-root 'user-emacs-directory
  "Where efrit's project is when the current directory is in no repository.
Used when `efrit-project-root' is unset and neither project.el nor VC
finds a root for `default-directory': the agent opened from ~ or a
scratch buffer.  Before 2026-10-21 that fell back to `default-directory'
itself, so grants were keyed on ~/ and \"the project\" was the home
directory.  The usual home of an Emacs user's own configuration is the
default; set a directory for a checkout that holds it (tzz: ~/autodist)."
  :type '(choice (const :tag "user-emacs-directory (~/.emacs.d or ~/.config/emacs)" user-emacs-directory)
                 (const :tag "~/.config/emacs" config-emacs)
                 (const :tag "the current directory (old behaviour)" default-directory)
                 (directory :tag "a directory"))
  :group 'efrit-tool-utils)

(defun efrit-default-project-root ()
  "The directory `efrit-default-project-root' names, expanded; nil for the old behaviour."
  (pcase efrit-default-project-root
    ('user-emacs-directory (expand-file-name user-emacs-directory))
    ('config-emacs (expand-file-name "~/.config/emacs/"))
    ('default-directory nil)
    ((and (pred stringp) dir) (file-name-as-directory (expand-file-name dir)))
    (_ nil)))

(defun efrit-tool--get-project-root ()
  "Get the project root directory.

Priority order:
1. `efrit-project-root' if explicitly set
2. `project-current' via project.el
3. the VC checkout containing `default-directory'
4. `efrit-default-project-root' (the user's configuration directory)
5. `default-directory' as a last resort

Returns the expanded absolute path."
  (expand-file-name
   (cond
    ;; Explicit project root takes precedence
    ((and efrit-project-root
          (file-directory-p efrit-project-root))
     efrit-project-root)
    ;; Try project.el detection
    ((when-let* ((proj (project-current)))
       (project-root proj)))
    ;; A directory inside a checkout that project.el does not claim
    ;; (its own markers missing, a subdirectory opened without the
    ;; repo): the checkout is still the project.  Without this an
    ;; agent buffer in ~/autodist/files/ saved its grants to
    ;; files/.efrit/ while the same checkout's other grants lived in
    ;; autodist/.efrit/ (2026-10-07).
    ;; Cached per directory (`efrit-sandbox--git-toplevel'): this runs from
    ;; header and context code, and a VC probe per call was part of
    ;; the per-keystroke cost (2026-10-16)
    ((and (not (file-remote-p default-directory))
          (efrit-checkout-root (file-name-as-directory (expand-file-name default-directory)))))
    ;; Not in any repository: the user's configuration directory, or
    ;; the directory itself when they chose the old behaviour
    ((let ((dir (and (not (file-remote-p default-directory)) (efrit-default-project-root))))
       (and dir (file-directory-p dir) dir)))
    (t default-directory))))

;;;###autoload
(defun efrit-set-project-root (path)
  "Set `efrit-project-root' to PATH (interactively: read a directory).
The sandbox is keyed on this root: reads inside it are allowed by
default, and per-project grants live in its .efrit/sandbox.json.
Returns the normalized path, or nil if PATH is invalid."
  (interactive "DProject root for efrit: ")
  (let ((expanded (expand-file-name path)))
    (if (file-directory-p expanded)
        (progn
          (setq efrit-project-root expanded)
          (message "Efrit project root set to: %s" expanded)
          expanded)
      (message "Warning: Path does not exist: %s" path)
      nil)))

(defun efrit-clear-project-root ()
  "Clear explicit project root, returning to auto-detection."
  (interactive)
  (setq efrit-project-root nil)
  (message "Efrit project root cleared, using auto-detection"))

(defun efrit-tool--path-in-directory-p (path directory)
  "Check if PATH is within DIRECTORY.
Handles the case where PATH equals DIRECTORY (same directory).
Symlinks on both sides are resolved via `file-truename' before
comparison: callers pass truename-resolved paths, so a root that
is itself reached through a symlink (e.g. /tmp -> /private/tmp on
macOS) must be resolved too or it never prefix-matches (ef-0cm).

Remote (Tramp) paths are contained only within a root on the same
host: the remote identities (`file-remote-p') must match exactly, so
a local path can never satisfy a remote root or vice versa, and
/ssh:a:/x is never inside /ssh:b:/."
  (let ((remote-path (file-remote-p path))
        (remote-dir (file-remote-p directory)))
    (and (equal remote-path remote-dir)
         (let ((true-path (file-truename (expand-file-name path)))
               (true-dir (file-name-as-directory
                          (file-truename (expand-file-name directory)))))
           ;; Either path is a prefix match, or they're the same directory
           (or (string-prefix-p true-dir true-path)
               (file-equal-p true-path (directory-file-name true-dir)))))))

(defun efrit-tool--is-sensitive-file (path)
  "Check if PATH matches any sensitive file pattern."
  (let ((path-str (expand-file-name path)))
    (cl-some (lambda (pattern)
               (string-match-p pattern path-str))
             efrit-sensitive-file-patterns)))

(defun efrit-resolve-path (path &optional access tool)
  "Resolve PATH relative to project root with sandbox enforcement.

If PATH is absolute, use as-is (with sandbox check).
If PATH is relative, resolve against project root.
If PATH is nil or empty, return project root.

ACCESS is `read' (default) or `write': the capability the caller
needs on the resolved path.  TOOL names the caller for the prompt.
The scope sandbox (`efrit-sandbox-check') decides: inside the project
root, reads are allowed by default and writes ask; outside it, both
ask.  A refusal signals `efrit-sandbox-denied'.  For compatibility,
ACCESS may also be the legacy ALLOW-OUTSIDE flag t, meaning `read'
with the old prefix check skipped.

When `efrit-sandbox-enabled' is nil the legacy behaviour applies:
`efrit-project-sandbox' non-nil signals `efrit-sandbox-violation'
for paths outside the root.

Symlinks are resolved via `file-truename' for sandbox enforcement,
preventing escape via symlinks pointing outside the project.

Tramp: when the project root is remote (e.g. /ssh:host:/src/proj),
a plain absolute PATH such as /etc/hosts is interpreted on that
remote host, since the model sees only host-local paths in listings
and the system prompt.  A PATH that already carries a Tramp prefix
is used as given.

Returns a plist with:
  :path - the absolute resolved path (symlinks resolved)
  :path-relative - path relative to project root (or nil if outside)
  :project-root - the project root directory
  :is-sensitive - t if path matches sensitive file patterns
  :outside-project - t if path is outside project root
  :remote - the Tramp remote identity of :path (e.g. \"/ssh:host:\"), or nil"
  (let* ((project-root (efrit-tool--get-project-root))
         (root-remote (file-remote-p project-root))
         (expanded (cond
                    ;; Empty or nil path -> project root
                    ((or (null path) (string-empty-p path))
                     project-root)
                    ;; Already a remote path -> use as-is
                    ((file-remote-p path)
                     (expand-file-name path))
                    ;; Absolute host-local path under a remote root ->
                    ;; same host as the root
                    ((and (file-name-absolute-p path) root-remote)
                     (expand-file-name (concat root-remote path)))
                    ;; Absolute path -> use as-is
                    ((file-name-absolute-p path)
                     (expand-file-name path))
                    ;; Relative path -> resolve against project root
                    (t
                     (expand-file-name path project-root))))
         ;; A path on a different host than the root can never be
         ;; inside it.  Decide that before any file operation, so we
         ;; don't open a Tramp connection to a host just to reject it.
         (same-host (equal (file-remote-p expanded) root-remote))
         ;; Resolve symlinks for sandbox enforcement
         (resolved (if (and same-host (file-exists-p expanded))
                       (file-truename expanded)
                     expanded))
         (in-project (and same-host
                          (efrit-tool--path-in-directory-p resolved project-root)))
         ;; Relative to the resolved root: RESOLVED has symlinks
         ;; expanded, so a raw root (e.g. /tmp/...) would yield a
         ;; ../../private/tmp/... path (ef-0cm)
         (relative-path (when in-project
                          (file-relative-name resolved
                                              (file-truename project-root)))))

    ;; Sandbox enforcement.  The scope sandbox subsumes the old
    ;; prefix check when enabled; otherwise the prefix check stands.
    (let ((cap (if (eq access 'write) 'write 'read))
          (legacy-allow-outside (eq access t)))
      (if (bound-and-true-p efrit-sandbox-enabled)
          ;; The detail is the exact path the tool asked for; the
          ;; request's target may be wider (its directory), and the
          ;; prompt should show both
          (efrit-sandbox-check cap resolved tool
                               (format "%s %s" (if (eq cap 'write) "write" "read")
                                       (efrit-sandbox-abbreviate resolved)))
        (when (and efrit-project-sandbox
                   (not legacy-allow-outside)
                   (not in-project))
          (signal 'efrit-sandbox-violation
                  (list (format "Path '%s' is outside project root '%s'"
                               path project-root))))))

    (list :path resolved
          :path-relative relative-path
          :project-root project-root
          :is-sensitive (efrit-tool--is-sensitive-file resolved)
          :outside-project (not in-project)
          :remote (file-remote-p resolved))))

;; Define the error type
(define-error 'efrit-sandbox-violation "Sandbox violation")

(defun efrit-resolve-path-simple (path &optional access tool)
  "Simplified path resolution - returns just the absolute path string.
See `efrit-resolve-path' for ACCESS and TOOL."
  (plist-get (efrit-resolve-path path access tool) :path))

;;; Response Building

(defun efrit-tool-success (result &optional warnings)
  "Build a standard success response.

RESULT is the tool-specific result data (can be any type).
WARNINGS is an optional list of warning strings.

Returns an alist suitable for JSON encoding:
  ((success . t)
   (result . RESULT)
   (warnings . WARNINGS))"
  `((success . t)
    (result . ,result)
    ,@(when warnings `((warnings . ,(vconcat warnings))))))

(defun efrit-tool-error (error-type message &optional details)
  "Build a standard error response.

ERROR-TYPE should be one of `efrit-tool-error-types'.
MESSAGE is a human-readable error message.
DETAILS is an optional alist of additional error context.

Returns an alist suitable for JSON encoding:
  ((success . :json-false)
   (error . ((type . ERROR-TYPE)
             (message . MESSAGE)
             (details . DETAILS))))"
  (let ((error-obj `((type . ,(symbol-name error-type))
                     (message . ,message))))
    (when details
      (setq error-obj (append error-obj `((details . ,details)))))
    `((success . :json-false)
      (error . ,error-obj))))

(defun efrit-tool-response-to-json (response)
  "Encode RESPONSE alist to JSON string."
  (json-encode response))

;;; Truncation and Pagination

(defun efrit-tool-truncation-info (total-available returned &optional offset)
  "Build truncation metadata for large results.

TOTAL-AVAILABLE is the total count of items available.
RETURNED is the count of items actually returned.
OFFSET is the starting offset (default 0).

Returns an alist with truncation info if truncated, nil otherwise."
  (let ((offset (or offset 0)))
    (when (> total-available returned)
      `((truncated . t)
        (total_available . ,total-available)
        (returned . ,returned)
        (offset . ,offset)
        (continuation_hint . ,(format "Use offset=%d to get more"
                                      (+ offset returned)))))))

(defun efrit-tool-paginate (items offset limit)
  "Paginate ITEMS list using OFFSET and LIMIT.

Returns a plist with:
  :items - the paginated items
  :total - total count before pagination
  :offset - the offset used
  :limit - the limit used
  :truncated - t if more items available"
  (let* ((total (length items))
         ;; an offset past the end (the list shrank since the previous
         ;; page) is an empty page, not a `cl-subseq' bounds error
         (offset (min (max 0 (or offset 0)) total))
         (limit (or limit 50))
         (end (min (+ offset limit) total))
         (paginated (cl-subseq items offset end)))
    (list :items paginated
          :total total
          :offset offset
          :limit limit
          :truncated (< end total))))

;;; Timeout Support

(defcustom efrit-tool-default-timeout 30
  "Default timeout in seconds for tool execution."
  :type 'integer
  :group 'efrit-tool-utils)

(defcustom efrit-tool-timeouts
  '((search_content . 60)
    (project_files . 30)
    (fetch_url . 30)
    (vcs_blame . 45)
    (vcs_log . 30)
    (read_file . 15))
  "Timeout in seconds for specific tools.
Tools not listed use `efrit-tool-default-timeout'."
  :type '(alist :key-type symbol :value-type integer)
  :group 'efrit-tool-utils)

(defun efrit-tool-get-timeout (tool-name)
  "Get the timeout in seconds for TOOL-NAME."
  (or (alist-get tool-name efrit-tool-timeouts)
      efrit-tool-default-timeout))

(defmacro efrit-with-tool-timeout (tool-name &rest body)
  "Execute BODY with timeout appropriate for TOOL-NAME.
Returns the result of BODY, or a timeout error response if timeout occurs."
  (declare (indent 1))
  `(let ((timeout (efrit-tool-get-timeout ,tool-name)))
     (with-timeout (timeout
                    (efrit-tool-error 'timeout
                                      (format "Tool execution timed out after %d seconds"
                                              timeout)
                                      `((tool . ,(symbol-name ,tool-name))
                                        (timeout_seconds . ,timeout))))
       ,@body)))

;;; Project Type Detection

(defun efrit-tool-detect-project-type ()
  "Detect the type of project in the current directory.
Returns a symbol: \\='git, \\='npm, \\='cargo, \\='python, \\='make, or \\='unknown."
  (let ((root (efrit-tool--get-project-root)))
    (cond
     ((file-exists-p (expand-file-name ".git" root)) 'git)
     ((file-exists-p (expand-file-name "package.json" root)) 'npm)
     ((file-exists-p (expand-file-name "Cargo.toml" root)) 'cargo)
     ((or (file-exists-p (expand-file-name "setup.py" root))
          (file-exists-p (expand-file-name "pyproject.toml" root))) 'python)
     ((file-exists-p (expand-file-name "Makefile" root)) 'make)
     (t 'unknown))))

;;; Remote-aware process helpers (Tramp)
;;
;; Tools must reach for these instead of `call-process' /
;; `executable-find' / `make-temp-file' so that they do the right
;; thing when `default-directory' (normally the project root) is a
;; Tramp path: the program then runs on the remote host, is looked
;; up on the remote PATH, and temp files live in the remote /tmp.

(defun efrit-tool-executable-find (program &optional directory)
  "Find PROGRAM on the host that owns DIRECTORY (default `default-directory').
Uses the remote PATH when DIRECTORY is a Tramp path."
  (let ((default-directory (or directory default-directory)))
    (if (file-remote-p default-directory)
        (executable-find program t)
      (executable-find program))))

(defun efrit-tool-call-process (program &optional infile destination display &rest args)
  "Like `call-process', but run PROGRAM on the host of `default-directory'.
Signature and return value are identical to `call-process'; when
`default-directory' is remote this delegates to `process-file'.
DESTINATION may not be a remote file name; a stderr file, if given,
must be local (as `process-file' requires)."
  (if (file-remote-p default-directory)
      (apply #'process-file program infile destination display args)
    (apply #'call-process program infile destination display args)))

(defun efrit-tool-make-temp-file (prefix &optional dir-flag suffix text)
  "Like `make-temp-file', but in the temp dir of the host of `default-directory'.
Returns a Tramp file name when `default-directory' is remote, so the
file is visible to a remote `efrit-tool-call-process'."
  (let ((temporary-file-directory
         (if (file-remote-p default-directory)
             (concat (file-remote-p default-directory)
                     (file-name-as-directory
                      (or (file-remote-p default-directory 'localname)
                          "/tmp")))
           temporary-file-directory)))
    (if (file-remote-p default-directory)
        ;; make-nearby-temp-file (Emacs 26+) picks the remote /tmp
        (make-nearby-temp-file prefix dir-flag suffix)
      (make-temp-file prefix dir-flag suffix text))))

(defun efrit-tool-local-name (path)
  "Return PATH without its Tramp prefix, e.g. \"/ssh:h:/a/b\" -> \"/a/b\".
Use this when passing a path as an argument to a remote process."
  (or (file-remote-p path 'localname) path))

;;; Unified diff between two strings

(defun efrit-tool-unified-diff (old-content new-content file-path)
  "Return a unified diff of OLD-CONTENT -> NEW-CONTENT labelled with FILE-PATH.
Through the `diff' library (`efrit-vcs-diff-strings'), so the user's
`diff-command' and switches apply and it works wherever Emacs does."
  (require 'efrit-vcs)
  (let ((label (file-name-nondirectory (efrit-tool-local-name file-path))))
    (condition-case nil
        (efrit-vcs-diff-strings old-content new-content
                                (concat "a/" label) (concat "b/" label))
      (error ""))))

;;; Binary File Detection

(defconst efrit-tool-binary-extensions
  '("png" "jpg" "jpeg" "gif" "bmp" "ico" "webp" "svg"  ; Images
    "pdf" "doc" "docx" "xls" "xlsx" "ppt" "pptx"      ; Documents
    "zip" "tar" "gz" "bz2" "xz" "7z" "rar"            ; Archives
    "exe" "dll" "so" "dylib" "o" "a"                  ; Binaries
    "mp3" "mp4" "wav" "avi" "mkv" "mov" "flac"        ; Media
    "ttf" "otf" "woff" "woff2" "eot"                  ; Fonts
    "sqlite" "db" "pyc" "elc" "class")                ; Other
  "File extensions that are definitely binary.")

(defun efrit-tool-binary-extension-p (path)
  "Check if PATH has a binary file extension."
  (let ((ext (file-name-extension path)))
    (and ext (member (downcase ext) efrit-tool-binary-extensions))))

(defun efrit-tool-binary-file-p (path &optional check-bytes)
  "Check if PATH is a binary file.
If CHECK-BYTES is non-nil (default 8192), also check for null bytes
in the first CHECK-BYTES of the file."
  (or (efrit-tool-binary-extension-p path)
      (when (and check-bytes (file-exists-p path))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally path nil 0 (or check-bytes 8192))
          (goto-char (point-min))
          (search-forward "\0" nil t)))))

;;; JSON Boolean Handling

(defconst efrit-json-false-strings '("false" "no" "off" "0")
  "What a model writes when it sends a boolean as a string.")

(defun efrit-json-bool (value)
  "Normalize a JSON boolean VALUE to an Elisp boolean.
`json-parse-string' (the API stream) gives `:false' and `:null',
json.el gives `:json-false' and nil; the model sometimes sends the
word as a string (\"recursive\": \"false\", 2026-12-09 live drive,
which the glob_files slot type then refused as `:false').  All of
those are nil here; anything else is t."
  (cond
   ((memq value '(nil :false :json-false :null)) nil)
   ((stringp value) (not (member (downcase (string-trim value)) efrit-json-false-strings)))
   (t t)))

;;; Timestamp Formatting

(defun efrit-tool-format-time (time)
  "Format TIME as ISO 8601 string.
TIME can be a time value or nil (uses current time)."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" (or time (current-time)) t))

(defun efrit-tool-file-mtime (path)
  "Get the modification time of PATH as ISO 8601 string."
  (when (file-exists-p path)
    (efrit-tool-format-time (file-attribute-modification-time
                             (file-attributes path)))))

;;; Visiting a model-named file for a read

(defun efrit-tool-visit-file-for-read (file)
  "The buffer visiting FILE, made the way a read tool must make it.
A buffer already visiting FILE is returned as is.  Otherwise FILE is
visited with only the safe file-local variables applied, no local
`eval', no large-file question and no \"reread?\" question: any of
those prompts from a tool call stops the turn, and a repository's
`.dir-locals.el' is untrusted input."
  (or (find-buffer-visiting file)
      (let ((enable-local-variables :safe)
            (enable-local-eval nil)
            (large-file-warning-threshold nil)
            (revert-without-query '("")))
        (find-file-noselect file t))))

(defun efrit-tool-with-file-buffer (file function)
  "Call FUNCTION with a buffer visiting FILE current; return its value.
The buffer is made by `efrit-tool-visit-file-for-read'.  A buffer this
call created is killed afterwards, whatever FUNCTION did; one the
user already had stays."
  (let* ((existing (find-buffer-visiting file))
         (buffer (or existing (efrit-tool-visit-file-for-read file))))
    (unwind-protect
        (with-current-buffer buffer (funcall function))
      (unless (or existing (not (buffer-live-p buffer)))
        (kill-buffer buffer)))))

;;; Audit Logging

(defvar efrit-tool-audit-log nil
  "In-memory audit log of tool invocations.
Each entry is a plist with :timestamp, :tool, :inputs, :result, :duration.")

(defcustom efrit-tool-audit-max-entries 1000
  "Maximum number of entries to keep in the audit log."
  :type 'integer
  :group 'efrit-tool-utils)

(defcustom efrit-tool-audit-to-file nil
  "When non-nil, also write audit log entries to a file.
The file path is determined by `efrit-tool-audit-file'."
  :type 'boolean
  :group 'efrit-tool-utils)

(defcustom efrit-tool-audit-file
  (expand-file-name "logs/tool-audit.log" efrit-data-directory)
  "File path for tool audit log when `efrit-tool-audit-to-file' is non-nil."
  :type 'file
  :group 'efrit-tool-utils)

(defun efrit-tool-audit (tool-name inputs result &optional duration)
  "Record an audit log entry for tool invocation.
TOOL-NAME is the tool that was called.
INPUTS is the input parameters (will be sanitized).
RESULT is :success, :error, or :blocked.
DURATION is the execution time in seconds (optional)."
  (let ((entry (list :timestamp (efrit-tool-format-time nil)
                     :tool tool-name
                     :inputs (efrit-tool--sanitize-audit-inputs inputs)
                     :result result
                     :duration duration)))
    ;; Add to in-memory log
    (push entry efrit-tool-audit-log)
    ;; Trim if too large
    (when (> (length efrit-tool-audit-log) efrit-tool-audit-max-entries)
      (setq efrit-tool-audit-log
            (seq-take efrit-tool-audit-log efrit-tool-audit-max-entries)))
    ;; Optionally write to file
    (when efrit-tool-audit-to-file
      (efrit-tool--write-audit-to-file entry))
    ;; Also log via efrit-log
    (efrit-tool-log 'info tool-name "result=%s duration=%.2fs"
                    result (or duration 0))))

(defun efrit-tool--sanitize-audit-inputs (inputs)
  "Sanitize INPUTS for audit logging.
Removes or truncates sensitive data."
  (cond
   ((stringp inputs)
    (if (> (length inputs) 200)
        (concat (substring inputs 0 200) "...")
      inputs))
   ((listp inputs)
    (mapcar (lambda (item)
              (if (and (consp item)
                       (memq (car item) '(password secret key token)))
                  (cons (car item) "[REDACTED]")
                item))
            inputs))
   (t inputs)))

(defun efrit-tool--write-audit-to-file (entry)
  "Write ENTRY to the audit log file."
  (let ((file (expand-file-name efrit-tool-audit-file)))
    (make-directory (file-name-directory file) t)
    (with-temp-buffer
      (insert (format "%s [%s] %s inputs=%S duration=%s\n"
                      (plist-get entry :timestamp)
                      (plist-get entry :tool)
                      (plist-get entry :result)
                      (plist-get entry :inputs)
                      (or (plist-get entry :duration) "N/A")))
      (write-region (point-min) (point-max) file t 'quiet))))

(defun efrit-tool-get-audit-log (&optional limit)
  "Get recent audit log entries.
LIMIT defaults to 50."
  (seq-take efrit-tool-audit-log (or limit 50)))

(defun efrit-tool-clear-audit-log ()
  "Clear the in-memory audit log."
  (interactive)
  (setq efrit-tool-audit-log nil)
  (message "Audit log cleared"))

;;; Tool Execution Wrapper

(defmacro efrit-tool-execute (tool-name inputs &rest body)
  "Execute BODY as TOOL-NAME with audit logging.
INPUTS are the tool inputs (for audit log).
Handles errors, timeouts, and audit logging automatically.

Returns the result of BODY, which should be a tool response."
  (declare (indent 2))
  `(let ((start-time (current-time))
         result)
     (condition-case err
         (progn
           (setq result
                 (efrit-with-tool-timeout ',tool-name
                   ,@body))
           (efrit-tool-audit ',tool-name ,inputs
                             (if (eq (cdr (assoc 'success result)) t)
                                 :success :error)
                             (float-time (time-subtract (current-time) start-time)))
           result)
       (efrit-sandbox-violation
        (efrit-tool-audit ',tool-name ,inputs :blocked)
        (efrit-tool-error 'sandbox_violation
                          (cadr err)
                          `((tool . ,(symbol-name ',tool-name)))))
       (efrit-sandbox-denied
        (efrit-tool-audit ',tool-name ,inputs :blocked)
        ;; Re-signal: the dispatcher turns this into the turn-ending
        ;; tool result so the model stops instead of retrying
        (signal (car err) (cdr err)))
       (error
        (efrit-tool-audit ',tool-name ,inputs :error
                          (float-time (time-subtract (current-time) start-time)))
        (efrit-tool-error 'execution_error
                          (error-message-string err)
                          `((tool . ,(symbol-name ',tool-name))))))))

;;; Logging Integration

(declare-function efrit-log "efrit-log")

(defun efrit-tool-log (level tool-name message &rest args)
  "Log MESSAGE for TOOL-NAME at LEVEL.
ARGS are passed to `format'."
  (when (fboundp 'efrit-log)
    (efrit-log level (format "[%s] %s" tool-name (apply #'format message args)))))



;;; Deprecated - moved to efrit-common.el

(define-obsolete-function-alias 'efrit-utils-count-words 'efrit-common-count-words "0.4.2"
  "Use efrit-common-count-words instead.")

(provide 'efrit-tool-utils)

;;; efrit-tool-utils.el ends here
