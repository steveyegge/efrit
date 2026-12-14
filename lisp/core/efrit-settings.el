;;; efrit-settings.el --- Per-project settings file and project registry -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; One file per project, <project>/.efrit/settings.json, holds the
;; user's per-project choices: loop limits, review policy, default
;; sandbox grants.  Each subsystem owns one top-level section and
;; validates its own values; this file only reads, writes and caches
;; the JSON.  Sections it does not know are kept across a save, so an
;; older efrit never drops what a newer one wrote.
;;
;;   {"version": 1,
;;    "limits":  {"max-iterations": 200},
;;    "review":  {"enabled": false, "classes": ["write", "exec"]},
;;    "sandbox": {"default-grants": ["read", "write"]}}
;;
;; Like the sandbox store: data, not code, validated on load, written
;; 0600, and never model-writable (`.efrit/' is in
;; `efrit-sandbox-always-deny').  A file is honoured only in a project
;; this machine registered (`efrit-settings-trusted-p'); one that came
;; with a checkout is ignored until `efrit-settings-trust-project'.
;;
;; The registry, <efrit-data-directory>/projects.json, lists every
;; project root that ever got a grant or a setting, so the permissions
;; editor can show all projects rather than only the current one.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'efrit-log)
(require 'efrit-config)       ; efrit-data-directory
(require 'efrit-tool-utils)   ; efrit-tool--get-project-root

(defconst efrit-settings-file-name "settings.json")
(defconst efrit-settings-dir ".efrit")
(defconst efrit-settings-version 1)
(defconst efrit-settings-registry-file-name "projects.json")

(defun efrit-settings-project-root ()
  "The project root settings are keyed on: expanded, with a trailing slash."
  (file-name-as-directory (expand-file-name (efrit-tool--get-project-root))))

(defun efrit-settings-file (root)
  "Path of ROOT's settings file."
  (expand-file-name efrit-settings-file-name (expand-file-name efrit-settings-dir root)))

;;; Cache: root -> hash table of section name -> parsed JSON value

(defvar efrit-settings--cache (make-hash-table :test 'equal)
  "Project root -> hash table (string section -> value), as read from disk.")

(defun efrit-settings--read (file)
  "Parse FILE into a hash table of sections, or an empty one.  Never signals."
  (or (and (file-readable-p file)
           (condition-case err
               (let ((obj (with-temp-buffer
                            (insert-file-contents file)
                            (json-parse-buffer :object-type 'hash-table :array-type 'list))))
                 (if (hash-table-p obj)
                     ;; the version is file metadata, not a section
                     (progn (remhash "version" obj) obj)
                   (efrit-log 'warn "settings %s: not an object, ignoring" file)
                   nil))
             (error
              (efrit-log 'warn "settings %s: unreadable (%s), ignoring" file (error-message-string err))
              nil)))
      (make-hash-table :test 'equal)))

(defun efrit-settings-load (root)
  "Read ROOT's settings file into the cache; return the sections table.
In a root this Emacs never registered the file is not honoured
\(`efrit-settings-trusted-p'): the table is empty, and a setting
saved here starts the file over with efrit's own sections."
  (let* ((root (file-name-as-directory root))
         (sections (efrit-settings--read (efrit-settings-file root))))
    (when (and (> (hash-table-count sections) 0)
               (not (efrit-settings-trusted-p root)))
      (let (names)
        (maphash (lambda (k _) (push k names)) sections)
        (efrit-log 'warn "settings: %s was not saved by efrit on this machine; its sections (%s) are ignored until `efrit-settings-trust-project' registers %s, and a setting saved here drops them"
                   (efrit-settings-file root) (mapconcat #'identity (nreverse names) ", ") root))
      (setq sections (make-hash-table :test 'equal)))
    (puthash root sections efrit-settings--cache)))

(defun efrit-settings--sections (root)
  "The cached sections table for ROOT, loading it on first use."
  (let ((root (file-name-as-directory root)))
    (or (gethash root efrit-settings--cache)
        (efrit-settings-load root))))

(defun efrit-settings-forget (&optional root)
  "Drop the cache for ROOT (all projects when nil) so the next read hits disk."
  (if root (remhash (file-name-as-directory root) efrit-settings--cache)
    (clrhash efrit-settings--cache)))

;;; Sections

(defun efrit-settings-get (root section)
  "The parsed JSON value of SECTION (a string) in ROOT's settings, or nil.
Objects are hash tables with string keys, arrays are lists."
  (gethash section (efrit-settings--sections root)))

(defun efrit-settings-put (root section value)
  "Set SECTION of ROOT's settings to VALUE and write the file.
VALUE is anything `json-encode' accepts; nil removes the section.
A file with no sections left is deleted.  ROOT is added to the
project registry."
  (let* ((root (file-name-as-directory root))
         (sections (efrit-settings--sections root)))
    (if value
        (puthash section value sections)
      (remhash section sections))
    (efrit-settings--write root sections)
    (efrit-settings-register-project root)
    value))

(defun efrit-settings--serializable (value)
  "VALUE with lists turned into vectors, recursively, for `json-serialize'.
The parser gives arrays back as lists; `json-serialize' wants vectors
and rejects lists, but it does write `:false' and `:null' the way the
parser reads them (json.el's `json-encode' would write \"false\")."
  (cond
   ((hash-table-p value)
    (let ((out (make-hash-table :test 'equal)))
      (maphash (lambda (k v) (puthash k (efrit-settings--serializable v) out)) value)
      out))
   ((vectorp value) (vconcat (mapcar #'efrit-settings--serializable value)))
   ((and (listp value) value) (vconcat (mapcar #'efrit-settings--serializable value)))
   ((null value) [])
   (t value)))

(defun efrit-settings-write-json (file obj)
  "Write OBJ as JSON to FILE (mode 0600), UTF-8, no prompt, in one step.
`json-serialize' returns a unibyte string of UTF-8 bytes; inserted
into an ordinary (multibyte) buffer those bytes become raw-byte
characters that no coding system can encode, and `with-temp-file'
stops to ask which one to use.  The first verdict with an em dash in
it hit that prompt.  So the buffer is unibyte and written as is.

The bytes go to a temporary file next to FILE, which then takes
FILE's place by rename: another Emacs reading the same file (timers
and notes share theirs over a synced home) sees the old content or
the new, never a truncated file in between."
  (make-directory (file-name-directory file) t)
  (let ((temp (make-temp-file (concat file ".") nil ".tmp")))
    (condition-case err
        (progn
          (with-file-modes #o600
            (with-temp-file temp
              (set-buffer-multibyte nil)
              (setq buffer-file-coding-system 'no-conversion)
              (insert (json-serialize obj) "\n")))
          (set-file-modes temp #o600)
          (rename-file temp file t))
      (error
       (ignore-errors (delete-file temp))
       (signal (car err) (cdr err)))))
  file)

(defun efrit-settings--write (root sections)
  "Write SECTIONS for ROOT (mode 0600); delete the file when empty.
Bypasses the sandbox deliberately: this is efrit persisting the
user's own choice, never a tool acting."
  (let ((file (efrit-settings-file root)))
    (if (zerop (hash-table-count sections))
        (when (file-exists-p file) (delete-file file))
      (let ((obj (make-hash-table :test 'equal)))
        (puthash "version" efrit-settings-version obj)
        (maphash (lambda (k v) (puthash k (efrit-settings--serializable v) obj)) sections)
        (efrit-settings-write-json file obj)))
    (efrit-log 'info "settings: saved %s" file)
    file))

;;; Helpers for section owners

(defun efrit-settings-symbol-list (value allowed)
  "VALUE (a JSON array of strings) as a list of symbols, each in ALLOWED.
Nil when VALUE is not a list or holds anything else, so a hand-edited
file with a typo falls back to the default instead of half-applying."
  (when (and (listp value)
             (cl-every (lambda (s) (and (stringp s) (memq (intern s) allowed))) value))
    (mapcar #'intern value)))

(defun efrit-settings-json-bool (value)
  "VALUE (JSON true/false as parsed) as t or nil; `unset' when it is neither."
  (cond ((eq value t) t)
        ((memq value '(:false nil)) nil)
        (t 'unset)))

;;; Project registry

(defun efrit-settings-registry-file ()
  "Path of the project registry."
  (expand-file-name efrit-settings-registry-file-name efrit-data-directory))

(defun efrit-settings--registry-roots ()
  "The roots in the registry file as recorded, most recent first; nil on any problem."
  (let ((file (efrit-settings-registry-file)))
    (and (file-readable-p file)
         (condition-case err
             (let ((obj (with-temp-buffer
                          (insert-file-contents file)
                          (json-parse-buffer :object-type 'hash-table :array-type 'list))))
               (and (hash-table-p obj)
                    (cl-remove-if-not #'stringp (gethash "projects" obj))))
           (error
            (efrit-log 'warn "settings registry %s: unreadable (%s)" file (error-message-string err))
            nil)))))

(defun efrit-settings-known-projects ()
  "Project roots recorded in the registry, most recent first.
Roots whose directory no longer exists are dropped from the result
but kept in the file until the next write.  A remote root is kept
without a look: `file-directory-p' on it opens the connection, and a
host that is down would hold every grant until TRAMP gives up."
  (cl-remove-if-not
   (lambda (r) (or (file-remote-p r) (file-directory-p r)))
   (efrit-settings--registry-roots)))

(defun efrit-settings-trusted-p (root)
  "Non-nil when ROOT's settings file is honoured: ROOT is in the project registry.
The registry holds the roots where efrit on this machine saved a
setting or a grant.  A file that came with a checkout is in no
registry here, and it is the repository author's data, like
`.dir-locals.el': it could turn the reviewer off and widen the
sandbox's default grants for whoever opens the checkout."
  (and (member (file-name-as-directory (expand-file-name root))
               (efrit-settings--registry-roots))
       t))

(defun efrit-settings-trust-project (root)
  "Honour ROOT's settings file from now on: register ROOT and read the file again.
Read the file before this: the review and sandbox sections decide
what runs without a prompt in that project."
  (interactive (list (read-directory-name
                      "Trust the settings file of project: "
                      (or (ignore-errors (efrit-settings-project-root)) default-directory))))
  (efrit-settings-register-project root)
  (efrit-settings-forget root)
  (efrit-settings--sections root))

(defun efrit-settings-register-project (root)
  "Record ROOT in the project registry (moved to the front if present)."
  (let* ((root (file-name-as-directory (expand-file-name root)))
         (file (efrit-settings-registry-file))
         (known (cons root (delete root (efrit-settings-known-projects)))))
    (make-directory (file-name-directory file) t)
    (with-file-modes #o600
      (with-temp-file file
        (insert (json-encode `((version . ,efrit-settings-version)
                               (projects . ,(vconcat known))))
                "\n")))
    known))

(provide 'efrit-settings)

;;; efrit-settings.el ends here
