;;; efrit-session-diff.el --- The whole change of a session, in one diff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; The model edits in fragments and the reviewer judges fragments.
;; Neither sees the change as a whole: by the thirteenth edit of a
;; turn (2026-11-11, two files) nobody had the diff of the file in
;; view, and the agent and the reviewer re-derived the state of the
;; file from memory, call after call.
;;
;; This keeps, per session, the files a write tool touched, and
;; produces one unified diff of all of them against where they
;; started: the VC HEAD when the file is under version control, else
;; a snapshot of the text taken before the session's first write (a
;; new file diffs against nothing).  The diff goes two places:
;;
;;   - the `session-diff' context source: the editor-context block of
;;     each user turn carries it, so the model starts a request with
;;     its own change in front of it, not a memory of it;
;;   - the reviewer's message: a CHANGES THIS SESSION section, so an
;;     edit is judged against the change it continues.
;;
;; Both are budgeted (`efrit-session-diff-max-chars'); over budget,
;; whole files drop from the end, last touched first kept, and the
;; omitted ones are named.  A file outside VC larger than
;; `efrit-session-diff-max-snapshot-bytes' keeps no snapshot and is
;; named as too large to diff.  Each file's diff is cached under a
;; stamp (file, buffer, HEAD) and recomputed only when the stamp
;; moves.  Nothing here is sent until a write tool has touched a
;; file: a read-only session carries no diff.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-events)   ; efrit-session-forget-functions
(require 'efrit-vcs)

(defgroup efrit-session-diff nil
  "The session's change as one diff, for the model and the reviewer."
  :group 'efrit)

(defcustom efrit-session-diff-enabled t
  "Non-nil sends the session's diff with each request and each review."
  :type 'boolean
  :group 'efrit-session-diff)

(defcustom efrit-session-diff-max-chars 12000
  "Longest session diff sent in one place.
Files past the budget are named, not shown; the most recently touched
files are kept."
  :type 'integer
  :group 'efrit-session-diff)

(defcustom efrit-session-diff-max-snapshot-bytes (* 256 1024)
  "Largest file outside version control whose pre-session text is kept.
A file not under VC diffs against a copy of its text taken before the
session's first write, and that copy lives for the session.  A larger
file keeps no copy: it is named in the diff as too large to diff."
  :type 'integer
  :group 'efrit-session-diff)

(defconst efrit-session-diff-write-tools
  '("edit_file" "create_file" "write_file" "edit_buffer" "format_file" "undo_edit")
  "Tools whose target file is tracked after they run.")

(defvar efrit-session-diff--files (make-hash-table :test 'equal)
  "SESSION-ID -> list of (TRUENAME . ORIGIN), most recently touched first.
ORIGIN is (vc . ROOT) when the file diffs against the HEAD of the
work tree at ROOT, else the text the file had before the session's
first write (a string), or `new' for a file that did not exist then,
or `too-large' for a file outside VC over
`efrit-session-diff-max-snapshot-bytes'.")

(defvar efrit-session-diff--cache (make-hash-table :test 'equal)
  "SESSION-ID -> (TRUENAME -> (STAMP . DIFF)): the last diff of each tracked file.
STAMP is what the diff depends on (`efrit-session-diff--stamp'); DIFF
is the text, or nil when the file did not differ from its origin.  A
request diffs a file again only when its stamp moved.")

(defvar efrit-current-session-id)
(declare-function efrit-resolve-path-simple "efrit-tool-utils")

;;;; Tracking

(defun efrit-session-diff--file-of (tool input)
  "The file TOOL's INPUT writes, absolute, or nil."
  (when (hash-table-p input)
    (let ((path (or (gethash "path" input) (gethash "file" input) (gethash "file_path" input))))
      (cond
       ((and (stringp path) (not (string-empty-p path)))
        (if (fboundp 'efrit-resolve-path-simple)
            (ignore-errors (efrit-resolve-path-simple path))
          (expand-file-name path)))
       ((equal tool "edit_buffer")
        (when-let* ((name (gethash "buffer" input)) (buf (get-buffer name)))
          (buffer-file-name buf)))))))

(defun efrit-session-diff--origin (file)
  "How FILE will be diffed: (vc . ROOT) under version control, `new' when
absent, `too-large' over the snapshot cap, else its text."
  (let* ((size (file-attribute-size (file-attributes file)))
         (root (and size
                    (ignore-errors (vc-backend file))
                    (ignore-errors (efrit-vcs-root (file-name-directory file))))))
    (cond
     ((null size) 'new)
     (root (cons 'vc root))
     ((> size efrit-session-diff-max-snapshot-bytes) 'too-large)
     (t (with-temp-buffer (insert-file-contents file) (buffer-string))))))

(defun efrit-session-diff-before-tool (tool input &optional session-id)
  "Before TOOL writes INPUT's file: remember where the file starts from.
The origin is taken once per file per session, before the first write;
later writes only move the file to the front."
  (when (and efrit-session-diff-enabled (member tool efrit-session-diff-write-tools))
    (condition-case err
        (when-let* ((file (efrit-session-diff--file-of tool input)))
          (let* ((id (or session-id (bound-and-true-p efrit-current-session-id)))
                 (key (if (file-exists-p file) (file-truename file) (expand-file-name file)))
                 (files (gethash id efrit-session-diff--files))
                 (entry (assoc key files)))
            (unless entry
              (setq entry (cons key (efrit-session-diff--origin file))))
            (puthash id (cons entry (cl-remove key files :key #'car :test #'equal))
                     efrit-session-diff--files)))
      (error (efrit-log 'warn "session diff: %s" (error-message-string err))))))

(defun efrit-session-diff-files (&optional session-id)
  "The files SESSION-ID touched, most recent first, as absolute names."
  (mapcar #'car (gethash (or session-id (bound-and-true-p efrit-current-session-id))
                         efrit-session-diff--files)))

(defun efrit-session-diff-forget (&optional session-id)
  "Drop SESSION-ID's tracked files: a new conversation starts clean, or the session is gone."
  (let ((id (or session-id (bound-and-true-p efrit-current-session-id))))
    (remhash id efrit-session-diff--files)
    (remhash id efrit-session-diff--cache)))

(add-hook 'efrit-session-forget-functions #'efrit-session-diff-forget)

;;;; The diff

(defun efrit-session-diff--current-text (file)
  "FILE's text as it is now: the visiting buffer's when there is one (unsaved
edits included, that is what edit_buffer leaves), else the file's."
  (cond
   ((find-buffer-visiting file)
    (with-current-buffer (find-buffer-visiting file)
      (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
   ((file-exists-p file)
    (with-temp-buffer (insert-file-contents file) (buffer-string)))
   (t "")))

(defun efrit-session-diff--one (file origin)
  "The unified diff of FILE from ORIGIN to now, or nil when nothing changed."
  (let* ((label (abbreviate-file-name file))
         (text
          (condition-case err
              (pcase origin
                (`(vc . ,root)
                 (let ((buf (find-buffer-visiting file)))
                   ;; a buffer edit not yet saved is not in the working
                   ;; tree: diff the buffer's text against HEAD by hand
                   (if (and buf (buffer-modified-p buf))
                       (efrit-vcs-diff-strings
                        (or (ignore-errors
                              (with-temp-buffer
                                (vc-call-backend (vc-backend file) 'find-revision file nil (current-buffer))
                                (buffer-string)))
                            "")
                        (efrit-session-diff--current-text file)
                        (concat "a/" label) (concat "b/" label))
                     (efrit-vcs-diff (list file) nil nil root))))
                ('new
                 (let ((now (efrit-session-diff--current-text file)))
                   (unless (string-empty-p now)
                     (efrit-vcs-diff-strings "" now "/dev/null" (concat "b/" label)))))
                ((pred stringp)
                 (efrit-vcs-diff-strings origin (efrit-session-diff--current-text file)
                                         (concat "a/" label) (concat "b/" label))))
            (error (efrit-log 'warn "session diff of %s: %s" label (error-message-string err))
                   nil))))
    (when (and (stringp text) (string-match-p "^[-+]" text))
      (string-trim-right text))))

;;;; The cache
;;
;; Every request and every review asks for the diff of every tracked
;; file, and each `vc' diff is a subprocess, each other one two temp
;; files and a subprocess.  A file's diff changes only when the file,
;; its visiting buffer, or (for a `vc' origin) HEAD changes, so the
;; last diff is kept under a stamp of those and reused while the
;; stamp holds.

(defun efrit-session-diff--head-revision (root heads)
  "The HEAD revision of the work tree at ROOT, or nil when unknown.
HEADS memoizes the answer per root for one request: the VC call is a
subprocess, and it is the same for every file of the tree."
  (let ((known (gethash root heads 'unknown)))
    (if (eq known 'unknown)
        (puthash root (ignore-errors (efrit-vcs-working-revision root)) heads)
      known)))

(defun efrit-session-diff--stamp (file origin heads)
  "What FILE's diff from ORIGIN depends on: a list to compare with `equal'.
The file's modification time and size, the visiting buffer's modified
tick, and for a (vc . ROOT) origin the HEAD revision (via HEADS).
Nil, and so no caching, when the file is absent or HEAD is unknown: a
stale diff after a commit costs more than one more subprocess."
  (when-let* ((attributes (file-attributes file)))
    (let* ((vc (eq (car-safe origin) 'vc))
           (head (and vc (cdr origin) (efrit-session-diff--head-revision (cdr origin) heads))))
      (unless (and vc (null head))
        (list (file-attribute-modification-time attributes)
              (file-attribute-size attributes)
              (when-let* ((buf (find-buffer-visiting file)))
                (buffer-chars-modified-tick buf))
              head)))))

(defun efrit-session-diff--entry-origin (entry)
  "ENTRY's origin, upgraded in place when it predates the (vc . ROOT) shape.
A session alive across a reload still holds entries whose origin is
the bare symbol `vc'; without the root they would diff no more."
  (when (eq (cdr entry) 'vc)
    (setcdr entry (cons 'vc (ignore-errors (efrit-vcs-root (file-name-directory (car entry)))))))
  (cdr entry))

(defun efrit-session-diff--cached-one (session-id file origin heads)
  "`efrit-session-diff--one' of FILE from ORIGIN, from SESSION-ID's cache while its stamp holds.
The stamp is taken before the diff, so a write that lands between the
two moves the stamp and the next request diffs again."
  (let* ((table (or (gethash session-id efrit-session-diff--cache)
                    (puthash session-id (make-hash-table :test 'equal) efrit-session-diff--cache)))
         (stamp (efrit-session-diff--stamp file origin heads))
         (row (and stamp (gethash file table))))
    (if (and row (equal (car row) stamp))
        (cdr row)
      (let ((diff (efrit-session-diff--one file origin)))
        (if stamp
            (puthash file (cons stamp diff) table)
          (remhash file table))
        diff))))

(defun efrit-session-diff-text (&optional session-id budget)
  "SESSION-ID's change as one unified diff within BUDGET chars, or nil.
Files are diffed most recently touched first; those past the budget
are named in a trailing line, and so are files too large to diff.
Nil when no tracked file differs from its origin."
  (when efrit-session-diff-enabled
    (let* ((id (or session-id (bound-and-true-p efrit-current-session-id)))
           (budget (or budget efrit-session-diff-max-chars))
           (heads (make-hash-table :test 'equal))
           (parts nil) (omitted nil) (too-large nil) (used 0))
      (dolist (entry (gethash id efrit-session-diff--files))
        (let ((file (car entry))
              (origin (efrit-session-diff--entry-origin entry)))
          (cond
           ((eq origin 'too-large)
            (push (abbreviate-file-name file) too-large))
           ;; past the budget nothing more is shown, so nothing more is
           ;; diffed: each diff is temp files and a subprocess, and a
           ;; session over thirty files ran them all on every request
           (omitted
            (push (abbreviate-file-name file) omitted))
           (t
            (when-let* ((diff (efrit-session-diff--cached-one id file origin heads)))
              (if (> (+ used (length diff) 1) budget)
                  (push (abbreviate-file-name file) omitted)
                (push diff parts)
                (cl-incf used (1+ (length diff)))))))))
      (when (or parts omitted too-large)
        (concat (mapconcat #'identity (nreverse parts) "\n")
                (when omitted
                  (format "%s[%d more file%s this session wrote not shown for size: %s]"
                          (if parts "\n" "") (length omitted) (if (cdr omitted) "s" "")
                          (mapconcat #'identity (nreverse omitted) ", ")))
                (when too-large
                  (format "%s[%d file%s this session wrote too large to diff (over %d bytes): %s]"
                          (if (or parts omitted) "\n" "") (length too-large) (if (cdr too-large) "s" "")
                          efrit-session-diff-max-snapshot-bytes
                          (mapconcat #'identity (nreverse too-large) ", "))))))))

;;;; Context source

(defun efrit-session-diff-context-source (_buf)
  "The `session-diff' entry of `efrit-context-sources'."
  (when-let* ((diff (efrit-session-diff-text)))
    (concat "Your changes so far this session (unified diff of every file you wrote, "
            "against where it started; the state you continue from):\n"
            "```diff\n" diff "\n```")))

;;;; Showing the user

(defun efrit-session-diff-show (&optional session-id)
  "Show SESSION-ID's diff (the current session's) in a popup."
  (interactive)
  (let ((diff (efrit-session-diff-text session-id efrit-session-diff-max-chars)))
    (if (not diff)
        (message "Efrit: this session wrote no file yet")
      (require 'efrit-ui-helpers)
      (efrit-show-popup "*efrit session diff*" diff 'diff-mode))))

(declare-function efrit-show-popup "efrit-ui-helpers" (name text &optional mode))

(provide 'efrit-session-diff)

;;; efrit-session-diff.el ends here
