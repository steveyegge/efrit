;;; efrit-agent-mentions.el --- @file mentions, /commands, drag and drop -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Three things the input region of the agent buffer understands
;; besides plain text:
;;
;; `@path' mentions.  Typing `@' at the start of a word completes over
;; the project's files (git ls-files, else a directory walk, cached
;; per completion).  When the input is sent, each mention that names a
;; readable file is expanded for the model: the text keeps the
;; mention, and the file's contents follow in a fenced block, cut at
;; `efrit-agent-mention-max-chars'.  Paths with spaces are written
;; `@"the path"'.  Images are not inlined as text; they become image
;; content blocks (see `efrit-agent-mentions-content-blocks').
;;
;; `/command' at the very start of the input.  These are efrit's own
;; commands, not the model's: `/new', `/model', `/mode', `/help' and so
;; on, from `efrit-agent-slash-commands'.  A slash command runs at
;; once and sends nothing.  `/' anywhere else is text.  Completion
;; offers the commands, with their descriptions, only at the input
;; start (a `/' after other text is a path or a division).
;;
;; Drag and drop.  A file dropped on the buffer from a file manager is
;; inserted as a mention; an image gets a small preview in the input.
;; Files from a temporary directory (a screenshot the OS offers as a
;; drag) are copied under `efrit-agent-dropped-directory' first, so the
;; mention still resolves after the OS deletes the original.  That is
;; `~/.emacs.d/.efrit/dropped/<project>/', not the project: a paste
;; landed in a code checkout as .efrit/dropped/paste-….png (2026-10-20,
;; tzz: "why is the file in my code repo?").  Files older than
;; `efrit-agent-dropped-keep-days' are deleted when a new one arrives.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'dnd)
(require 'image)
(declare-function image-convert "image-converter")
(declare-function image-convert-p "image-converter")
(require 'efrit-log)
(require 'efrit-config)
(require 'efrit-tool-utils)
(require 'efrit-vcs)
(require 'efrit-brief)
(require 'imenu)

(declare-function efrit-agent--in-input-region-p "efrit-agent-core")
(declare-function efrit-agent--get-input "efrit-agent-core")
(declare-function efrit-agent--clear-input "efrit-agent-core")
(declare-function efrit-agent--in-input-region-p "efrit-agent-core")
(declare-function efrit-agent-set-directory "efrit-agent-instances")
(declare-function efrit-agent-new-conversation "efrit-agent-input")
(declare-function efrit-agent-regenerate "efrit-agent-input")
(declare-function efrit-preset-apply "efrit-presets")
(declare-function efrit-approval-menu-open "efrit-presets")
(declare-function efrit-select-session-model "efrit-models")
(declare-function efrit-session-set-model "efrit-approval" (model &optional session))
(declare-function efrit-session-model "efrit-approval" (&optional session))
(declare-function efrit-agent-restart "efrit-agent-input")
(declare-function efrit-agent-queue-show "efrit-agent-input")
(declare-function efrit-agent-copy-last-output "efrit-agent-input")
(declare-function efrit-agent-help "efrit-agent")
(declare-function efrit-agent-cycle-display-mode "efrit-agent")
(declare-function efrit-agent-cycle-verbosity "efrit-agent")
(declare-function efrit-agent-cancel "efrit-agent")
(declare-function efrit-agent-expand-all "efrit-agent")
(declare-function efrit-agent-collapse-all "efrit-agent")
(declare-function efrit-select-model "efrit-models")
(declare-function efrit-session-diff-show "efrit-session-diff" (&optional session-id))
(declare-function efrit-tool-defs-show "efrit-tool-defs")
(declare-function efrit-repl-session-id "efrit-repl-session")
(defvar efrit-agent--repl-session)
(declare-function efrit-menu "efrit-menu")
(declare-function efrit-prompts-manage "efrit-prompts")
(declare-function efrit-scope-insert-prompt "efrit-scope" (prompt))
(declare-function efrit-permissions "efrit-permissions-ui")
(declare-function efrit-resume "efrit-agent")
(declare-function efrit-resume-session "efrit-agent" (session-id))
(declare-function efrit-resume-match-session-id "efrit-agent" (input))
(declare-function efrit-doctor "efrit-doctor")
(defvar efrit-agent--input-start)

(defgroup efrit-agent-mentions nil
  "@file mentions, /commands and drag and drop in the agent buffer."
  :group 'efrit-agent
  :prefix "efrit-agent-mention")

(defcustom efrit-agent-mention-max-chars 40000
  "Characters of one mentioned file inlined for the model; the rest is cut with a note."
  :type 'integer)

(defcustom efrit-agent-mention-max-files 2000
  "Most project files offered by `@' completion; larger projects complete by prefix only."
  :type 'integer)

(defcustom efrit-agent-mention-files-cache-seconds 5
  "Seconds the project file listing of `@' completion is reused.
Long enough for the keystrokes of one completion, short enough that a
file created meanwhile is offered next time, whichever completion UI
is in use."
  :type 'number)

(defcustom efrit-agent-mention-image-max-width 200
  "Pixel width of the preview an image mention gets in the input."
  :type 'integer)

(defconst efrit-agent-mention-image-max-bytes (* 5 1024 1024)
  "Largest image attached for a mention, in bytes: the API's limit per image.")

(defconst efrit-agent-mention-regexp
  "\\(?:^\\|[^[:alnum:]_.@]\\)@\\(?:\"\\([^\"\n]+\\)\"\\|\\([^[:space:]\"\n]+\\)\\)"
  "A mention: `@path' or `@\"path with spaces\"', at a word boundary.
Group 1 is a quoted path, group 2 a bare one.  An email address does
not match: the character before the @ must not be a word character.")

;;;; Mentions

(defun efrit-agent-mention-text (path)
  "The mention for PATH: quoted when it has whitespace."
  (if (string-match-p "[[:space:]]" path)
      (format "@\"%s\"" path)
    (concat "@" path)))

(defconst efrit-agent-mention-range-regexp "\\`\\(.+?\\)#L\\([0-9]+\\)\\(?:-L?\\([0-9]+\\)\\)?\\'"
  "A path with a line range: `path#L10-L20' or `path#L10' (GitHub's form).")

(defun efrit-agent-mention-split (path)
  "PATH split as (FILE START END): the range when it has one, else nils."
  (if (string-match efrit-agent-mention-range-regexp path)
      (list (match-string 1 path)
            (string-to-number (match-string 2 path))
            (if (match-string 3 path) (string-to-number (match-string 3 path))
              (string-to-number (match-string 2 path))))
    (list path nil nil)))

(defun efrit-agent-mentions-in (text)
  "The paths mentioned in TEXT, in order, duplicates removed.
A path may carry a range, `path#L10-L20'; `efrit-agent-mention-split'
takes it apart."
  (let ((out nil) (start 0))
    (while (string-match efrit-agent-mention-regexp text start)
      (let ((path (or (match-string 1 text) (match-string 2 text)))
            (at (or (match-beginning 1) (match-beginning 2))))
        ;; Trailing punctuation of the sentence is not part of a bare path
        (setq path (string-trim-right path "[.,;:!?)]+"))
        ;; verbatim text (a pasted diff, a quoted error) is data: an @
        ;; inside it is not a mention
        (unless (or (member path out) (efrit-verbatim-p text at))
          (push path out)))
      (setq start (match-end 0)))
    (nreverse out)))

(defun efrit-agent-mention--read-limit ()
  "Bytes read of a mentioned file: enough for the clip, not the whole file."
  (* 4 efrit-agent-mention-max-chars))

(defun efrit-agent-mention-range-text (file start end)
  "The text for a range mention: what to say and which lines of FILE.
Returns (LABEL . TEXT); TEXT is lines START..END of FILE, read within
`efrit-agent-mention--read-limit' bytes."
  (with-temp-buffer
    (insert-file-contents file nil 0 (efrit-agent-mention--read-limit))
    (let* ((total (count-lines (point-min) (point-max)))
           (start (max 1 (min start total)))
           (end (max start (min end total))))
      (goto-char (point-min)) (forward-line (1- start))
      (let ((b (point)))
        (forward-line (- end start -1))
        (cons (format "lines %d-%d of %d" start end total)
              (string-trim-right (buffer-substring-no-properties b (point))))))))

;;;###autoload
(defun efrit-agent-mention-range (start end)
  "Put a mention of the region's lines of this file into the agent input.
`@path#L10-L20': the model gets those lines, not the whole file, and
not a quote of the text (cheaper than `efrit-agent-quote-region' for a
long region, and the model can read around it)."
  (interactive "r")
  (unless buffer-file-name (user-error "This buffer visits no file"))
  (require 'efrit-agent)
  (require 'efrit-agent-input)
  ;; relative to the AGENT buffer's root: the mention is resolved
  ;; there when it is sent (`efrit-agent-mention--resolve'), so a path
  ;; made relative to this file's own project named another project's
  ;; file of the same name, or none
  (let* ((buf (efrit-agent-target-buffer))
         (root (with-current-buffer buf (ignore-errors (efrit-tool--get-project-root))))
         (path (if (and root (string-prefix-p (file-name-as-directory root) buffer-file-name))
                   (file-relative-name buffer-file-name root)
                 buffer-file-name))
         (l1 (line-number-at-pos start))
         (l2 (line-number-at-pos (max start (1- end))))
         (mention (efrit-agent-mention-text (format "%s#L%d-L%d" path l1 l2))))
    (deactivate-mark)
    (with-current-buffer buf
      (goto-char (point-max))
      (unless (or (bobp) (memq (char-before) '(?\s ?\n))) (insert " "))
      (insert mention " "))
    (efrit-agent-display buf t)))

(declare-function efrit-agent-target-buffer "efrit-agent-input")
(declare-function efrit-agent-display "efrit-agent-core")

(defun efrit-agent-mention--resolve (path)
  "PATH as an absolute file name, relative to the project root when relative."
  (expand-file-name path (ignore-errors (efrit-tool--get-project-root))))

(defun efrit-agent-mention--image-p (file)
  "Non-nil when FILE is an image Emacs can show."
  (and (fboundp 'image-supported-file-p)
       (image-supported-file-p file)))

(defun efrit-agent-mention--readable-p (file)
  "Non-nil when FILE may be read for a mention.
A local regular file the user can read that is not a sensitive one
\(`efrit-sensitive-file-patterns').  Mention text is not always typed
by the user: `efrit-agent-quote-region' copies the model's own output
into the input, and a `> ' prefix does not stop the mention regexp.
So a remote name is refused (it would open a connection from the
input, past the per-host policy) and a key or credentials file is
refused.  Any error in the checks refuses too."
  (condition-case nil
      (and (stringp file)
           (not (file-remote-p file))
           (file-regular-p file)
           (file-readable-p file)
           (not (efrit-tool--is-sensitive-file file))
           t)
    (error nil)))

(defun efrit-agent-mention--image-size-ok-p (file)
  "Non-nil when image FILE is within `efrit-agent-mention-image-max-bytes'."
  (let ((size (file-attribute-size (file-attributes file))))
    (and size (<= size efrit-agent-mention-image-max-bytes))))

(defun efrit-agent-mention--clip (text)
  "TEXT cut to `efrit-agent-mention-max-chars', with a note when cut."
  (if (<= (length text) efrit-agent-mention-max-chars)
      text
    (concat (substring text 0 efrit-agent-mention-max-chars)
            (format "\n[... %d more characters not shown ...]"
                    (- (length text) efrit-agent-mention-max-chars)))))

(defun efrit-agent-mentions-expand (text)
  "TEXT with the contents of every mentioned, readable, non-image file appended.
Each file follows as a fenced block headed by its mention.  Mentions
of files that do not exist stay as written: the model can ask.
Images are left to `efrit-agent-mentions-content-blocks'; one over
the size limit gets a note here instead.  Remote and sensitive files
are not read (`efrit-agent-mention--readable-p'); a file is read up to
`efrit-agent-mention--read-limit' bytes, never whole."
  (let ((blocks nil))
    (dolist (path (efrit-agent-mentions-in text))
      (pcase-let* ((`(,bare ,start ,end) (efrit-agent-mention-split path))
                   (file (efrit-agent-mention--resolve bare)))
        (cond
         ((not (efrit-agent-mention--readable-p file)) nil)
         ((efrit-agent-mention--image-p file)
          (unless (efrit-agent-mention--image-size-ok-p file)
            (push (format "%s: image not attached, %d bytes is over the %d byte limit"
                          (efrit-agent-mention-text path)
                          (file-attribute-size (file-attributes file))
                          efrit-agent-mention-image-max-bytes)
                  blocks)))
         (t
          (condition-case err
              (push (if start
                        ;; a range: only those lines, labelled
                        (let ((r (efrit-agent-mention-range-text file start end)))
                          (format "%s (%s)\n```%s\n%s\n```"
                                  (efrit-agent-mention-text path) (car r)
                                  (or (file-name-extension file) "")
                                  (efrit-agent-mention--clip (cdr r))))
                      (format "%s\n```%s\n%s\n```"
                              (efrit-agent-mention-text path)
                              (or (file-name-extension file) "")
                              (efrit-agent-mention--clip
                               (string-trim-right
                                (with-temp-buffer
                                  (insert-file-contents file nil 0 (efrit-agent-mention--read-limit))
                                  (buffer-string))))))
                    blocks)
            (error
             (efrit-log 'warn "mention: cannot read %s: %s" file (error-message-string err))))))))
    (if blocks
        (concat text "\n\nThe files mentioned above:\n\n" (string-join (nreverse blocks) "\n\n"))
      text)))

(defun efrit-agent-mentions-content-blocks (text)
  "Image content blocks for the images mentioned in TEXT, for the API.
Each is ((type . \"image\") (source . ((type . \"base64\") (media_type . M) (data . D)))).
An image over `efrit-agent-mention-image-max-bytes' is skipped with a
message; `efrit-agent-mentions-expand' tells the model so."
  (let (blocks)
    (dolist (path (efrit-agent-mentions-in text))
      (let ((file (efrit-agent-mention--resolve (car (efrit-agent-mention-split path)))))
        (when (and (efrit-agent-mention--readable-p file)
                   (efrit-agent-mention--image-p file)
                   (or (efrit-agent-mention--image-size-ok-p file)
                       (progn (message "efrit: %s not attached: over the %d byte image limit"
                                       path efrit-agent-mention-image-max-bytes)
                              nil)))
          (let ((type (pcase (downcase (or (file-name-extension file) ""))
                        ("jpg" "image/jpeg") ("jpeg" "image/jpeg") ("png" "image/png")
                        ("gif" "image/gif") ("webp" "image/webp") (_ nil))))
            (when type
              (push `((type . "image")
                      (source . ((type . "base64")
                                 (media_type . ,type)
                                 (data . ,(with-temp-buffer
                                            (set-buffer-multibyte nil)
                                            (insert-file-contents-literally file)
                                            (base64-encode-string (buffer-string) t))))))
                    blocks))))))
    (nreverse blocks)))

;;;; @ completion over project files

(cl-defstruct (efrit-agent-mention--listing (:constructor efrit-agent-mention--listing-make))
  "The project file listing of one `@' completion."
  root      ; the project root the files are relative to
  time      ; `float-time' of the listing
  files)    ; relative paths, at most `efrit-agent-mention-max-files'

(defvar efrit-agent-mention--files-cache nil
  "The last file listing, an `efrit-agent-mention--listing' or nil.
Reused for its root within `efrit-agent-mention-files-cache-seconds'.
Completion UIs that bypass `completion-in-region-mode' (company,
corfu) never signal the end of a completion, so the listing expires
by time rather than by a hook.")

(defun efrit-agent-mention--walk-files (root limit)
  "Up to LIMIT files under ROOT, relative to it, breadth first.
Directories whose own name starts with a dot, and node_modules, are
not entered; a dot elsewhere in the path (`~/.emacs.d/lisp/') is
fine.  The cap holds during the walk: a listing of the whole tree
first (`directory-files-recursively') blocked Emacs on the first TAB
in a large tree, and `/\\.' matched the root's own path, so nothing
under a dot directory was ever listed."
  (let ((out nil) (count 0)
        (dirs (list (file-name-as-directory root))))
    (while (and dirs (< count limit))
      (let ((dir (pop dirs)))
        (dolist (entry (ignore-errors (directory-files dir t directory-files-no-dot-files-regexp t)))
          (let ((leaf (file-name-nondirectory entry)))
            (cond
             ((file-directory-p entry)
              (unless (or (string-prefix-p "." leaf) (equal leaf "node_modules"))
                (setq dirs (nconc dirs (list entry)))))
             ((< count limit)
              (push (file-relative-name entry root) out)
              (cl-incf count)))))))
    (nreverse out)))

(defun efrit-agent-mention--project-files ()
  "Relative paths of the project's files, cached for this completion.
At most `efrit-agent-mention-max-files', from the VCS listing or a walk.
A listing of the same root younger than
`efrit-agent-mention-files-cache-seconds' is reused."
  (let ((root (ignore-errors (efrit-tool--get-project-root)))
        (cache efrit-agent-mention--files-cache))
    (when root
      (if (and cache
               (equal root (efrit-agent-mention--listing-root cache))
               (< (- (float-time) (efrit-agent-mention--listing-time cache))
                  efrit-agent-mention-files-cache-seconds))
          (efrit-agent-mention--listing-files cache)
        (let* ((default-directory root)
               (files (or (seq-take (efrit-vcs-files root) efrit-agent-mention-max-files)
                          (efrit-agent-mention--walk-files root efrit-agent-mention-max-files))))
          (setq efrit-agent-mention--files-cache
                (efrit-agent-mention--listing-make :root root :time (float-time) :files files))
          files)))))

(defun efrit-agent-mention--at-word-start-p (pos)
  "Non-nil when POS is at the start of a word: input start, or after whitespace."
  (or (<= pos (or (and (boundp 'efrit-agent--input-start)
                       (marker-position efrit-agent--input-start))
                  (point-min)))
      (memq (char-before pos) '(?\s ?\t ?\n))))

(defun efrit-agent-mention--file-symbols (file)
  "The definitions of FILE as ((LABEL START END) ...), from imenu.
LABEL is the symbol name (\"Class.method\" for nested entries), START
and END its 1-based line range (END: the line before the next
definition, or the file's last line).

A buffer already visiting FILE is read as it is, with its imenu cache
left alone.  Otherwise the file is indexed in a temporary buffer in
its major mode, with file-local variables off and the mode hooks
delayed: `find-file-noselect' ran the hooks and `.dir-locals.el' of an
untrusted checkout from TAB, could prompt mid-completion, and left a
visiting buffer behind each time."
  (cl-flet ((index-here ()
              (let* ((index (condition-case nil
                                (let ((imenu--index-alist nil) (imenu-auto-rescan t))
                                  (imenu--make-index-alist t))
                              (error nil)))
                     (flat (efrit-agent-mention--flatten-imenu index))
                     (sorted (sort flat (lambda (a b) (< (cdr a) (cdr b)))))
                     (last-line (line-number-at-pos (point-max)))
                     (out nil))
                (while sorted
                  (let* ((this (pop sorted))
                         (start (line-number-at-pos (cdr this)))
                         (end (if sorted (max start (1- (line-number-at-pos (cdr (car sorted))))) last-line)))
                    (push (list (car this) start end) out)))
                (nreverse out))))
    (if-let* ((existing (get-file-buffer file)))
        (with-current-buffer existing (index-here))
      (with-temp-buffer
        (insert-file-contents file)
        ;; the mode is chosen by the file's name; the buffer visits
        ;; nothing, so the name is unset again before the index runs
        (let ((enable-local-variables nil))
          (setq-local buffer-file-name file)
          (delay-mode-hooks (set-auto-mode))
          (setq-local buffer-file-name nil))
        (set-buffer-modified-p nil)
        (index-here)))))

(defun efrit-agent-mention--flatten-imenu (index &optional prefix)
  "INDEX as a flat list of (LABEL . POSITION)."
  (let (out)
    (dolist (entry index)
      (let ((name (car entry)) (val (cdr entry)))
        (cond
         ((or (equal entry imenu--rescan-item) (equal name (car-safe imenu--rescan-item))) nil)
         ((imenu--subalist-p entry)
          (setq out (nconc out (efrit-agent-mention--flatten-imenu val name))))
         ((or (number-or-marker-p val) (overlayp val))
          (push (cons (if prefix (concat prefix "." name) name)
                      (if (overlayp val) (overlay-start val) val))
                out))
         ((and (consp val) (number-or-marker-p (car val)))
          (push (cons (if prefix (concat prefix "." name) name) (car val)) out)))))
    (nreverse out)))

(defun efrit-agent-mention-symbol-completion-at-point ()
  "After `@path', complete `#symbol' from the file's definitions.
Accepting rewrites the mention as `@path#Lstart-Lend', the range of
that definition (after ai-code-interface, 2026-09-28)."
  (when (efrit-agent--in-input-region-p)
    (save-excursion
      (let ((end (point)))
        (when (re-search-backward "@\\([^[:space:]\"\n#]+\\)#\\([^[:space:]\n]*\\)\\=" (line-beginning-position) t)
          (let* ((at (match-beginning 0))
                 (path (match-string-no-properties 1))
                 (start (match-beginning 2))
                 (file (efrit-agent-mention--resolve path)))
            (when (and (efrit-agent-mention--at-word-start-p at)
                       (file-regular-p file))
              (let ((symbols (efrit-agent-mention--file-symbols file)))
                (list start end
                      (completion-table-dynamic (lambda (_) (mapcar #'car symbols)))
                      :exclusive 'no
                      :annotation-function
                      (lambda (label) (when-let* ((s (assoc label symbols)))
                                        (format "  lines %d-%d" (nth 1 s) (nth 2 s))))
                      :exit-function
                      (lambda (label status)
                        (when (eq status 'finished)
                          (when-let* ((s (assoc label symbols)))
                            (delete-region at (point))
                            (insert (efrit-agent-mention-text (format "%s#L%d-L%d" path (nth 1 s) (nth 2 s)))))
                          (insert " "))))))))))))

(defun efrit-agent-mention-completion-at-point ()
  "Complete `@path' from the project's files."
  (when (efrit-agent--in-input-region-p)
    (save-excursion
      (let ((end (point)))
        (when (re-search-backward "@\\(\"[^\"\n]*\\|[^[:space:]\"\n#]*\\)\\=" (line-beginning-position) t)
          (let ((at (match-beginning 0)))
            (when (efrit-agent-mention--at-word-start-p at)
              (let ((start (1+ at))
                    (quoted (eq (char-after (1+ at)) ?\")))
                (list (if quoted (1+ start) start) end
                      (completion-table-dynamic
                       (lambda (_) (efrit-agent-mention--project-files)))
                      :exclusive 'no
                      :exit-function
                      (lambda (path status)
                        (when (eq status 'finished)
                          ;; Rewrite as a quoted mention when the path needs it
                          (let ((mention (efrit-agent-mention-text path)))
                            (unless (equal mention (concat "@" path))
                              (delete-region at (point))
                              (insert mention)))
                          (insert " "))))))))))))

;;;; Slash commands

(defvar efrit-agent-slash-commands nil
  "The `/commands' of the input: (NAME DESCRIPTION FUNCTION).
FUNCTION is called with the rest of the line (a string, maybe empty).
Add with `efrit-agent-define-slash-command'.")

(defun efrit-agent-define-slash-command (name description function)
  "Define the slash command NAME (no slash) as FUNCTION with DESCRIPTION.
FUNCTION takes the argument text after the command."
  (setq efrit-agent-slash-commands
        (cons (list name description function)
              (cl-remove name efrit-agent-slash-commands :key #'car :test #'equal)))
  name)

(defun efrit-agent-slash-parse (input)
  "The (NAME . ARGS) of INPUT when it is a slash command, else nil.
Only at the very start of the input, so a `/' later in a sentence is text."
  (when (string-match "\\`/\\([[:alnum:]_-]+\\)\\(?:[[:space:]]+\\(.*\\)\\)?[[:space:]]*\\'" input)
    (cons (match-string 1 input) (or (match-string 2 input) ""))))

(defun efrit-agent-slash-run (input)
  "Run INPUT as a slash command.  Returns non-nil when it was one.
An unknown command is reported and not sent to the model either: a
typo should not cost a turn."
  (when-let* ((parsed (efrit-agent-slash-parse input)))
    (let ((entry (assoc (car parsed) efrit-agent-slash-commands)))
      (if entry
          (progn
            (efrit-agent--clear-input)
            (funcall (nth 2 entry) (cdr parsed)))
        (message "Efrit: no command /%s; /help lists them" (car parsed)))
      t)))

(defun efrit-agent-slash-completion-at-point ()
  "Complete `/command' at the start of the input."
  (when (efrit-agent--in-input-region-p)
    (let* ((input-start (and (boundp 'efrit-agent--input-start)
                             (marker-position efrit-agent--input-start)))
           (slash (and input-start
                       (save-excursion
                         (goto-char input-start)
                         (skip-chars-forward " \t\n")
                         (and (eq (char-after) ?/) (point))))))
      (when slash
        (let ((word-end (save-excursion (goto-char slash) (skip-chars-forward "/[:alnum:]_-") (point))))
          (when (and (<= (point) word-end) (> (point) slash))
            (list (1+ slash) word-end
                  (mapcar #'car efrit-agent-slash-commands)
                  :exclusive 'no
                  :annotation-function
                  (lambda (name) (concat "  " (nth 1 (assoc name efrit-agent-slash-commands))))
                  :exit-function (lambda (_ status) (when (eq status 'finished) (insert " "))))))))))

(defun efrit-agent-slash-help (&rest _)
  "List the slash commands."
  (interactive)
  (let ((width (apply #'max 4 (mapcar (lambda (c) (length (car c))) efrit-agent-slash-commands))))
    (with-help-window "*efrit slash commands*"
      (princ "Slash commands, typed at the start of the input:\n\n")
      (dolist (c (sort (copy-sequence efrit-agent-slash-commands)
                       (lambda (a b) (string< (car a) (car b)))))
        (princ (format (format "  /%%-%ds  %%s\n" width) (car c) (nth 1 c)))))))

(defun efrit-agent-slash--define-builtins ()
  "The built-in slash commands.  Called at load; safe to call again."
  (efrit-agent-define-slash-command "help" "List these commands" #'efrit-agent-slash-help)
  (efrit-agent-define-slash-command "keys" "The agent buffer's keys" (lambda (_) (efrit-agent-help)))
  (efrit-agent-define-slash-command "new" "Fresh conversation in this buffer" (lambda (_) (efrit-agent-new-conversation)))
  (efrit-agent-define-slash-command "restart" "Fresh session, same windows" (lambda (_) (efrit-agent-restart)))
  (efrit-agent-define-slash-command "resume" "Resume a saved session (/resume ID, or choose)"
                                    (lambda (arg)
                                      (if (and arg (not (string-empty-p (string-trim arg))))
                                          (efrit-resume-session
                                           (efrit-resume-match-session-id (string-trim arg)))
                                        (efrit-resume))))
  (efrit-agent-define-slash-command "cancel" "Cancel the running turn" (lambda (_) (efrit-agent-cancel)))
  (efrit-agent-define-slash-command "queue" "Show or drop queued inputs" (lambda (_) (efrit-agent-queue-show)))
  (efrit-agent-define-slash-command "copy" "Copy the last answer" (lambda (_) (efrit-agent-copy-last-output)))
  (efrit-agent-define-slash-command "model" "This agent's model (/model NAME sets it; /model default goes back)"
                                    (lambda (args)
                                      (require 'efrit-models)
                                      (let ((args (string-trim args)))
                                        (cond
                                         ((string-empty-p args) (efrit-select-session-model))
                                         ((equal args "default") (efrit-session-set-model nil)
                                          (message "Model: %s (the default)" (efrit-session-model)))
                                         (t (efrit-session-set-model args)
                                            (message "Model: %s" args))))))
  (efrit-agent-define-slash-command "mode" "Cycle the tool display mode" (lambda (_) (efrit-agent-cycle-display-mode)))
  (efrit-agent-define-slash-command "cd" "Work in another directory (/cd DIR, or choose)"
                                    (lambda (args)
                                      (require 'efrit-agent-instances)
                                      (if (string-empty-p args)
                                          (call-interactively #'efrit-agent-set-directory)
                                        (efrit-agent-set-directory args))))
  (efrit-agent-define-slash-command "preset" "Approval level: manual, verify, auto, YOLO (/preset LEVEL, or the dialog)"
                                    (lambda (args)
                                      (require 'efrit-presets)
                                      (if (string-empty-p (string-trim args))
                                          (efrit-approval-menu-open)
                                        (efrit-preset-apply (intern (string-trim args))))))
  (efrit-agent-define-slash-command "approval" "Same as /preset"
                                    (lambda (args)
                                      (require 'efrit-presets)
                                      (if (string-empty-p (string-trim args))
                                          (efrit-approval-menu-open)
                                        (efrit-preset-apply (intern (string-trim args))))))
  (efrit-agent-define-slash-command "regenerate" "Ask the last question again" (lambda (_) (efrit-agent-regenerate)))
  (efrit-agent-define-slash-command "verbosity" "Cycle the verbosity" (lambda (_) (efrit-agent-cycle-verbosity)))
  (efrit-agent-define-slash-command "expand" "Expand every tool row" (lambda (_) (efrit-agent-expand-all)))
  (efrit-agent-define-slash-command "collapse" "Collapse every tool row" (lambda (_) (efrit-agent-collapse-all)))
  (efrit-agent-define-slash-command "prompts" "The prompt library" (lambda (_) (efrit-prompts-manage)))
  (efrit-agent-define-slash-command "prompt" "Insert a library prompt into the input (/prompt NAME, or choose)"
                                    (lambda (args)
                                      (require 'efrit-scope)
                                      (if (string-empty-p (string-trim args))
                                          (call-interactively #'efrit-scope-insert-prompt)
                                        (efrit-scope-insert-prompt (string-trim args)))))
  (efrit-agent-define-slash-command "permissions" "Sandbox grants, review, limits" (lambda (_) (efrit-permissions)))
  (efrit-agent-define-slash-command "paste" "Paste the clipboard image as a mention" (lambda (_) (efrit-agent-paste-dwim)))
  (efrit-agent-define-slash-command "menu" "The efrit menu" (lambda (_) (efrit-menu)))
  (efrit-agent-define-slash-command "diff" "The diff of everything this session wrote"
                                    (lambda (_)
                                      (require 'efrit-session-diff)
                                      (efrit-session-diff-show
                                       (and efrit-agent--repl-session
                                            (efrit-repl-session-id efrit-agent--repl-session)))))
  (efrit-agent-define-slash-command "tools" "The tools you and the model defined (define_tool)"
                                    (lambda (_) (require 'efrit-tool-defs) (efrit-tool-defs-show)))
  (efrit-agent-define-slash-command "doctor" "Check the setup" (lambda (_) (efrit-doctor))))

(efrit-agent-slash--define-builtins)

;;;; Drag and drop

(defun efrit-agent-dnd--local-file (url)
  "The local file URL names, or a user error."
  (let ((file (dnd-get-local-file-name url t)))
    (unless (and file (file-regular-p file))
      (user-error "Not a local file: %s" url))
    file))

(defcustom efrit-agent-dropped-directory
  (expand-file-name "dropped" efrit-data-directory)
  "Where pasted images and dragged temporary files are kept, by project.
Outside the project tree: a file the user pasted into the conversation
is efrit's record, not the project's."
  :type 'directory
  :group 'efrit-agent-mentions)

(defcustom efrit-agent-dropped-keep-days 14
  "Days a pasted or dropped file is kept before `efrit-agent-dropped-prune' deletes it.
The transcript keeps the mention text; the API call that used the
bytes is long over.  nil keeps them forever."
  :type '(choice (const :tag "forever" nil) natnum)
  :group 'efrit-agent-mentions)

(defun efrit-agent-dropped-dir ()
  "The directory this project's pasted and dropped files go to, created."
  (let* ((root (or (ignore-errors (efrit-tool--get-project-root)) default-directory))
         (name (file-name-nondirectory (directory-file-name root)))
         (dir (file-name-as-directory
               (expand-file-name (format "%s-%s" name (substring (md5 (expand-file-name root)) 0 8))
                                 efrit-agent-dropped-directory))))
    ;; private: a screenshot of a terminal or a password manager is a
    ;; secret as often as not, and it stays here for days
    (with-file-modes #o700
      (make-directory dir t))
    (efrit-agent-dropped-prune dir)
    dir))

(defun efrit-agent-dropped-prune (dir)
  "Delete files in DIR older than `efrit-agent-dropped-keep-days'."
  (when efrit-agent-dropped-keep-days
    (let ((cutoff (time-subtract nil (days-to-time efrit-agent-dropped-keep-days))))
      (dolist (f (directory-files dir t "\\`[^.]"))
        (when (and (file-regular-p f)
                   (time-less-p (file-attribute-modification-time (file-attributes f)) cutoff))
          (ignore-errors (delete-file f)))))))

(defun efrit-agent-dnd--keep (file)
  "FILE, or a copy under `efrit-agent-dropped-dir' when FILE is temporary.
The OS deletes a dragged screenshot soon after the drop.  Truenames
are compared: on macOS `temporary-file-directory' is /var/folders/…
and the dropped URL names /private/var/folders/…, so a prefix test
on the raw names never matched (ef-0cm had the same mismatch)."
  (let* ((root (ignore-errors (efrit-tool--get-project-root)))
         (tmp (file-name-as-directory (file-truename (expand-file-name temporary-file-directory))))
         (true (file-truename (expand-file-name file))))
    (if (and (string-prefix-p tmp true)
             (not (and root (string-prefix-p (file-name-as-directory (file-truename root)) true))))
        (let ((dest (expand-file-name
                     (format "%s-%s.%s" (format-time-string "%Y%m%d-%H%M%S")
                             (substring (md5 file) 0 6)
                             (or (file-name-extension file) "bin"))
                     (efrit-agent-dropped-dir))))
          (with-file-modes #o600
            (copy-file file dest t))
          dest)
      file)))

(defun efrit-agent-dnd--insert-mention (file)
  "Insert a mention of FILE in the input; an image gets a preview."
  (let* ((root (ignore-errors (efrit-tool--get-project-root)))
         (path (if (and root (string-prefix-p (file-name-as-directory root) file))
                   (file-relative-name file root)
                 (abbreviate-file-name file)))
         (mention (efrit-agent-mention-text path)))
    (goto-char (point-max))
    (unless (or (bobp) (memq (char-before) '(?\s ?\n))) (insert " "))
    (if (and (efrit-agent-mention--image-p file) (display-images-p))
        (let ((image (ignore-errors
                       (create-image file nil nil :max-width efrit-agent-mention-image-max-width))))
          (insert (if image
                      (propertize mention 'display image 'efrit-mention-image t
                                  'help-echo mention)
                    mention)))
      (insert mention))
    (insert " ")))

(defun efrit-agent-dnd-handle (urls _action)
  "Handle files dropped on the agent buffer: each becomes a mention."
  (let ((files (mapcar #'efrit-agent-dnd--local-file (ensure-list urls))))
    (dolist (file files)
      (efrit-agent-dnd--insert-mention (efrit-agent-dnd--keep file)))
    'private))

(put 'efrit-agent-dnd-handle 'dnd-multiple-handler t)

(defun efrit-agent-dnd-enable ()
  "Route file drops on this buffer to `efrit-agent-dnd-handle'."
  (setq-local dnd-protocol-alist
              (append '(("^file:///" . efrit-agent-dnd-handle)
                        ("^file:/[^/]" . efrit-agent-dnd-handle)
                        ("^file:[^/]" . efrit-agent-dnd-handle))
                      (cl-remove 'efrit-agent-dnd-handle dnd-protocol-alist :key #'cdr))))

;;;; Pasting images
;;
;; A screenshot in the clipboard (Cmd-Ctrl-Shift-4 on macOS, a snip
;; tool on Linux) is `image/png' on X and PGTK, `image/png' or
;; `image/tiff' on NS (Emacs 29+ `yank-media').  The bytes go to a
;; file under `efrit-agent-dropped-dir', the same place a dragged
;; screenshot is kept, and the file becomes an image mention with a
;; preview, exactly as a drop does.  C-y in the input tries the
;; clipboard's media first and falls back to the ordinary yank, so
;; one key pastes text or picture (tzz, 2026-10-19).

(defcustom efrit-agent-paste-image-format 'png
  "Format pasted images are stored in.  TIFF from the macOS clipboard is
converted with `image-convert' when the image library can; otherwise it
is kept as TIFF, which the API does not accept, and the mention says so."
  :type '(choice (const png) (const jpeg))
  :group 'efrit-agent-mentions)

(defun efrit-agent-paste--write-image (data mime)
  "Write image DATA (a unibyte string of MIME type) to a new file; return its path.
TIFF is converted to `efrit-agent-paste-image-format' when
`image-convert' is available (ImageMagick or GraphicsMagick)."
  (let* ((dir (efrit-agent-dropped-dir))
         (ext (pcase mime
                ("image/png" "png") ("image/jpeg" "jpg") ("image/gif" "gif")
                ("image/webp" "webp") ("image/tiff" "tiff") ("image/bmp" "bmp")
                (_ "img")))
         (stamp (format "%s-%s" (format-time-string "%Y%m%d-%H%M%S") (substring (md5 data) 0 6)))
         (path (expand-file-name (format "paste-%s.%s" stamp ext) dir)))
    (let ((coding-system-for-write 'binary))
      (with-file-modes #o600
        (with-temp-file path (set-buffer-multibyte nil) (insert data))))
    ;; the API takes png/jpeg/gif/webp; convert the rest when we can
    (if (and (member ext '("tiff" "bmp" "img"))
             (fboundp 'image-convert-p)
             (ignore-errors (image-convert-p path efrit-agent-paste-image-format)))
        (let* ((converted (ignore-errors (image-convert path efrit-agent-paste-image-format)))
               (dest (concat (file-name-sans-extension path) "." (if (eq efrit-agent-paste-image-format 'jpeg) "jpg" "png"))))
          (if (and converted (image-property converted :data))
              (progn
                (let ((coding-system-for-write 'binary))
                  (with-file-modes #o600
                    (with-temp-file dest (set-buffer-multibyte nil) (insert (image-property converted :data)))))
                (delete-file path)
                dest)
            path))
      path)))

(defun efrit-agent-paste-image (mime data)
  "`yank-media' handler: keep the image DATA of MIME in `efrit-agent-dropped-dir', mention it.
MIME is the type symbol (`image/png'), DATA the bytes, in that order
\(`yank-media-handler'); 0.12.27 to 0.12.30 had them swapped and
failed with \"Invalid object argument: image/png\"."
  (let ((file (efrit-agent-paste--write-image (if (multibyte-string-p data) (encode-coding-string data 'binary) data)
                                              (if (symbolp mime) (symbol-name mime) mime))))
    (unless (efrit-agent--in-input-region-p)
      (goto-char (point-max)))
    (efrit-agent-dnd--insert-mention file)
    (when (member (file-name-extension file) '("tiff" "bmp" "img"))
      (message "efrit: pasted as %s; the model accepts png/jpeg/gif/webp, install ImageMagick for conversion"
               (file-name-extension file)))
    file))

(defun efrit-agent-paste-dwim ()
  "Paste: an image from the clipboard when there is one, else the ordinary `yank'.
`/paste' and M-x; the keys need nothing: `yank' itself does this in the
input (`efrit-agent-paste--around-yank')."
  (interactive)
  (if (efrit-agent-paste--clipboard-has-image-p)
      (yank-media)
    (call-interactively #'yank)))

(defun efrit-agent-paste--around-yank (orig &rest args)
  "Around `yank': in an agent input with an image on the clipboard, paste the image.
Every paste key the user has reaches `yank' in the end (C-y,
`cua-paste' on C-v / S-insert / Command-v, `mouse-yank-primary',
`clipboard-yank'), so this is the one place to look, and efrit binds
no paste keys of its own (tzz, 2026-10-19: \"Efrit shouldn't need
special code if I already have that as paste\").  A prefix argument
means the plain yank, with its own meaning kept.  The advice is
installed by `efrit-agent--ensure-global-hooks' (efrit-agent.el) with
the first agent buffer."
  (if (and (null current-prefix-arg)
           (derived-mode-p 'efrit-agent-mode)
           (efrit-agent--in-input-region-p)
           (efrit-agent-paste--clipboard-has-image-p))
      (progn (efrit-agent-paste-enable) (yank-media))
    (apply orig args)))

(defun efrit-agent-paste--clipboard-has-image-p ()
  "Non-nil when the clipboard offers an image type Emacs can read."
  (and (display-graphic-p)
       (fboundp 'yank-media)
       (ignore-errors
    (cl-some (lambda (type)
               (let ((name (symbol-name type)))
                 (and (string-prefix-p "image/" name)
                      (image-type-available-p
                       (intern (let ((sub (substring name 6)))
                                 (if (string= sub "svg+xml") "svg" sub)))))))
             (gui-get-selection 'CLIPBOARD 'TARGETS)))))

(defun efrit-agent-paste-enable ()
  "Register the image handler for `yank-media' in this buffer."
  (when (fboundp 'yank-media-handler)
    (yank-media-handler "image/.*" #'efrit-agent-paste-image)))

;; The handler table is buffer-local and set by the mode function; a
;; reload does not re-run the mode in live agent buffers, which then
;; said "hasn't registered any handlers" (tzz, 2026-10-19).  Also guard
;; the advice: when no handler is registered yet, register now.
(defun efrit-agent-paste-enable-everywhere ()
  "Register the paste handler in every live agent buffer."
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (derived-mode-p 'efrit-agent-mode)
        (efrit-agent-paste-enable)))))

(efrit-agent-paste-enable-everywhere)

;;;; Wiring

(defun efrit-agent-mentions-setup ()
  "Install the completion functions and drop handling in the agent buffer."
  (add-hook 'completion-at-point-functions #'efrit-agent-slash-completion-at-point -10 t)
  ;; the symbol capf first: it matches only "@path#…", the file one
  ;; stops at "#"
  (add-hook 'completion-at-point-functions #'efrit-agent-mention-symbol-completion-at-point -6 t)
  (add-hook 'completion-at-point-functions #'efrit-agent-mention-completion-at-point -5 t)
  (efrit-agent-dnd-enable)
  (efrit-agent-paste-enable))

(provide 'efrit-agent-mentions)

;;; efrit-agent-mentions.el ends here
