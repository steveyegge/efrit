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
;; editor can show all projects rather than only the current one.  It
;; also records, per root, the SHA-256 of each `.efrit/' file as last
;; confirmed: settings.json, sandbox.json (efrit-sandbox-store) and
;; tools.json (efrit-tool-defs) are read through one gate,
;; `efrit-settings-file-honoured-p'.  A registered project's file whose
;; bytes differ from the recorded hash (a `git pull' brought a new one)
;; is not honoured until the user confirms it through
;; `efrit-settings-confirm-function'; the bytes last confirmed are kept
;; under <efrit-data-directory>/trusted/<hash>.json so the prompt can
;; show what changed.  Files efrit writes itself are recorded as it
;; writes them.

;;; Code:

(require 'cl-lib)
(require 'subr-x)             ; string-trim on Emacs 28
(require 'json)
(require 'efrit-log)
(require 'efrit-config)       ; efrit-data-directory
(require 'efrit-tool-utils)   ; efrit-tool--get-project-root
(require 'efrit-events)       ; efrit-publish, efrit-with-user-waiting

(defconst efrit-settings-file-name "settings.json")
(defconst efrit-settings-grants-file-name "sandbox.json"
  "The project grants file efrit-sandbox-store reads and writes.")
(defconst efrit-settings-tools-file-name "tools.json"
  "The tool definitions file efrit-tool-defs reads and writes.")
(defconst efrit-settings-project-file-names
  (list efrit-settings-file-name efrit-settings-grants-file-name efrit-settings-tools-file-name)
  "The files under a project's `.efrit/' that efrit honours only after confirmation.")
(defconst efrit-settings-dir ".efrit")
(defconst efrit-settings-version 1)
(defconst efrit-settings-registry-file-name "projects.json")
(defconst efrit-settings-trusted-copies-directory "trusted"
  "Subdirectory of `efrit-data-directory' holding the bytes last confirmed of each project file, by hash.")

(defun efrit-settings-root-key (root)
  "ROOT as the settings cache and the project registry key it.
The canonical path (`efrit-canonical-path': symlinks resolved, a remote
root left as written) with a trailing slash, which is the form the
sandbox keys its grants on.  Every root that enters this file goes
through here: with a second spelling as a second key, a project
registered through a symlink was \"not registered\" for the sandbox,
which asks with the real path, and its grants file was ignored."
  (file-name-as-directory (efrit-canonical-path root)))

(defun efrit-settings-project-file (root name)
  "Path of ROOT's `.efrit/NAME', under ROOT's key (`efrit-settings-root-key')."
  (expand-file-name name (expand-file-name efrit-settings-dir (efrit-settings-root-key root))))

(defun efrit-settings-root-for (directory)
  "The root whose `.efrit/settings.json' holds the settings of DIRECTORY.
The checkout that contains DIRECTORY (`efrit-checkout-root'), else
DIRECTORY itself, as a key (`efrit-settings-root-key').  A session
rooted in a subdirectory of a checkout saves a setting in the checkout,
where its project grants go.  A settings file in the subdirectory is
not read: there is no fallback below the checkout."
  (let ((root (efrit-settings-root-key directory)))
    (or (efrit-checkout-root root) root)))

(defun efrit-settings-project-root ()
  "The root the current project's settings are keyed on (`efrit-settings-root-for')."
  (efrit-settings-root-for (efrit-tool--get-project-root)))

(defun efrit-settings-file (root)
  "Path of ROOT's settings file."
  (efrit-settings-project-file root efrit-settings-file-name))

(defvar efrit-settings-confirm-inhibited nil
  "Non-nil while a report or a listing reads project files: no prompt opens.
An unconfirmed file is then not honoured for that read, nothing is
remembered about it and the readers do not cache the empty result, so
the next read from a turn asks as usual.  The doctor binds it around
its checks: its rows offer the confirmation as a fix instead of
opening it from inside the report.")

(defun efrit-settings-confirm-suppressed-p ()
  "Non-nil when an unconfirmed project file cannot be asked about now.
Either `efrit-settings-confirm-inhibited' is bound (a report or a
listing is reading) or another session's modal prompt is open
\(`efrit-prompt-held-by-other-p': the question would wait on that
menu's command loop and freeze it).  The one test the confirmation
gate and the readers' caches share: such a read is not honoured, not
remembered as declined and not cached, so the next read asks."
  (or efrit-settings-confirm-inhibited
      (efrit-prompt-held-by-other-p)))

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
A file that is not honoured (`efrit-settings-file-honoured-p': the
root is not registered, or the content changed since the user
confirmed it) reads as an empty table, and a setting saved here
starts the file over with efrit's own sections."
  (let* ((root (efrit-settings-root-key root))
         (honoured (efrit-settings-file-honoured-p root efrit-settings-file-name))
         (sections (if honoured
                       (efrit-settings--read (efrit-settings-file root))
                     (make-hash-table :test 'equal))))
    ;; a file nobody could be asked about now (`efrit-settings-confirm-suppressed-p')
    ;; is not cached as empty: the next read, from a turn, asks
    (unless (and (not honoured) (efrit-settings-confirm-suppressed-p))
      (puthash root sections efrit-settings--cache))
    sections))

(defun efrit-settings--sections (root)
  "The cached sections table for ROOT, loading it on first use."
  (let ((root (efrit-settings-root-key root)))
    (or (gethash root efrit-settings--cache)
        (efrit-settings-load root))))

(defun efrit-settings-forget (&optional root)
  "Drop the cache for ROOT (all projects when nil) so the next read hits disk."
  (if root (remhash (efrit-settings-root-key root) efrit-settings--cache)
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
project registry and the file recorded as confirmed."
  (let* ((root (efrit-settings-root-key root))
         (sections (efrit-settings--sections root)))
    (if value
        (puthash section value sections)
      (remhash section sections))
    (efrit-settings--write root sections)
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
it hit that prompt.  So the buffer is unibyte and written as is."
  (efrit-settings-write-bytes file (concat (json-serialize obj) "\n")))

(defun efrit-settings-write-bytes (file bytes)
  "Write BYTES (a unibyte string) to FILE (mode 0600) in one step.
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
              (insert bytes)))
          (set-file-modes temp #o600)
          (rename-file temp file t))
      (error
       (ignore-errors (delete-file temp))
       (signal (car err) (cdr err)))))
  file)

(defun efrit-settings-read-bytes (file)
  "The bytes of FILE as a unibyte string, or nil when it cannot be read."
  (when (file-readable-p file)
    (condition-case nil
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file)
          (buffer-string))
      (error nil))))

;;; Ids in a file several Emacsen write
;;
;; Timers (efrit-timers) and notes (efrit-notes) each live in one JSON
;; file that several Emacsen may write, and both merge by id.  An id
;; taken as "the largest in the file plus one" is the same in two
;; Emacsen that each add an entry before seeing the other's, and the
;; merge then keeps one entry and drops the other.  So an id is a
;; per-writer prefix plus a counter: the prefix is fixed once per Emacs
;; process from its pid and start time, five base-36 characters, and
;; the counter runs past every id this process minted or holds with
;; that prefix.  A note reads `#k3x9a-7'.  Ids written before this
;; scheme are plain digits: they load as the strings "5" and stay
;; valid, compared with `equal' and never renumbered.

(defconst efrit-shared-id-prefix-length 5
  "Base-36 characters in a writer prefix: 36^5 is sixty million writers.")

(defun efrit-shared-id--base36 (n width)
  "N as WIDTH base-36 digits, the most significant first."
  (let ((digits "0123456789abcdefghijklmnopqrstuvwxyz") (out nil))
    (dotimes (_ width)
      (push (aref digits (% n 36)) out)
      (setq n (/ n 36)))
    (concat out)))

(defun efrit-shared-id--make-prefix ()
  "A writer prefix for this Emacs process, from its pid and start time."
  (efrit-shared-id--base36
   (% (logxor (* (emacs-pid) 2654435761)
              (floor (float-time (or before-init-time (current-time)))))
      (expt 36 efrit-shared-id-prefix-length))
   efrit-shared-id-prefix-length))

(defvar efrit-shared-id-prefix (efrit-shared-id--make-prefix)
  "This Emacs process's part of every timer and note id it mints.
Fixed for the life of the process: a reload keeps it, and the
counters it is paired with run on, so ids stay unique.")

(defun efrit-shared-id-new (counter)
  "The id of the entry numbered COUNTER by this writer."
  (format "%s-%d" efrit-shared-id-prefix counter))

(defun efrit-shared-id-floor (ids)
  "The largest counter among IDS that carry this writer's prefix, else 0.
A new counter starts past it, so a reload or a second Emacs that
happens to share the prefix does not mint an id the file holds."
  (let ((prefix (concat efrit-shared-id-prefix "-")) (floor 0))
    (dolist (id ids floor)
      (when (and (stringp id) (string-prefix-p prefix id))
        (setq floor (max floor (string-to-number (substring id (length prefix)))))))))

(defun efrit-shared-id-normalize (value)
  "VALUE, an id as a tool or the user wrote it, as the string the store holds; nil when it is none.
A number (an old plain id, or one the model sent as a number) is its
integer digits; a string loses surrounding blanks and a leading `#'."
  (cond ((integerp value) (number-to-string value))
        ((floatp value) (number-to-string (truncate value)))
        ((stringp value)
         (let ((s (string-trim value)))
           (when (string-prefix-p "#" s) (setq s (substring s 1)))
           (and (not (string-empty-p s)) s)))
        (t nil)))

(defun efrit-settings--write (root sections)
  "Write SECTIONS for ROOT (mode 0600); delete the file when empty.
Bypasses the sandbox deliberately: this is efrit persisting the
user's own choice, never a tool acting.  What efrit wrote is what the
user chose, so the file is recorded as confirmed."
  (let ((file (efrit-settings-file root)))
    (if (zerop (hash-table-count sections))
        (when (file-exists-p file) (delete-file file))
      (let ((obj (make-hash-table :test 'equal)))
        (puthash "version" efrit-settings-version obj)
        (maphash (lambda (k v) (puthash k (efrit-settings--serializable v) obj)) sections)
        (efrit-settings-write-json file obj)))
    (efrit-settings-record-file root efrit-settings-file-name)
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

(defun efrit-settings--registry ()
  "The registry file parsed: a hash table, or nil on any problem.
Shape: {\"version\": 1, \"projects\": [ROOT ...], \"files\": {ROOT: {NAME: HASH}}}."
  (let ((file (efrit-settings-registry-file)))
    (and (file-readable-p file)
         (condition-case err
             (let ((obj (with-temp-buffer
                          (insert-file-contents file)
                          (json-parse-buffer :object-type 'hash-table :array-type 'list))))
               (and (hash-table-p obj) obj))
           (error
            (efrit-log 'warn "settings registry %s: unreadable (%s)" file (error-message-string err))
            nil)))))

(defun efrit-settings--registry-written-roots (obj)
  "The roots of the parsed registry OBJ as the file spells them, most recent first."
  (cl-remove-if-not #'stringp (gethash "projects" obj)))

(defun efrit-settings--registry-roots ()
  "The roots in the registry file as keys, most recent first; nil on any problem.
The file may hold a root as an earlier efrit wrote it, through a
symlink; each is read through `efrit-settings-root-key' and two
spellings of one root are one entry, at the place of the more recent."
  (when-let* ((obj (efrit-settings--registry)))
    (delete-dups (mapcar #'efrit-settings-root-key (efrit-settings--registry-written-roots obj)))))

(defun efrit-settings--registry-files ()
  "The confirmed-file hashes in the registry: ROOT -> (NAME -> HASH), a fresh table when none.
ROOT is a key (`efrit-settings-root-key').  Two spellings of one root
in the file are merged; where both recorded a hash for the same NAME,
the spelling registered more recently wins, since it holds the content
confirmed last.  Entries whose shape is not that are dropped: the file
is data efrit wrote, but a hand edit must not make a later read signal."
  (let* ((out (make-hash-table :test 'equal))
         (obj (efrit-settings--registry))
         (files (and obj (gethash "files" obj))))
    (when (hash-table-p files)
      (let* ((recent-first (efrit-settings--registry-written-roots obj))
             (written (append recent-first
                              (cl-remove-if (lambda (root) (member root recent-first))
                                            (hash-table-keys files)))))
        (dolist (root written)
          (let ((names (gethash root files)))
            (when (and (stringp root) (hash-table-p names))
              (let* ((key (efrit-settings-root-key root))
                     (kept (or (gethash key out) (puthash key (make-hash-table :test 'equal) out))))
                (maphash (lambda (name hash)
                           (when (and (stringp name) (stringp hash) (not (gethash name kept)))
                             (puthash name hash kept)))
                         names)))))))
    out))

(defun efrit-settings--registry-save (roots files)
  "Write ROOTS (most recent first) and FILES (ROOT -> (NAME -> HASH)) as the registry.
Hashes of roots not in ROOTS are dropped with them, and a confirmed
copy no hash refers to any more is deleted."
  (let ((obj (make-hash-table :test 'equal))
        (kept (make-hash-table :test 'equal)))
    (maphash (lambda (root names)
               (when (and (member root roots) (> (hash-table-count names) 0))
                 (puthash root names kept)))
             files)
    (puthash "version" efrit-settings-version obj)
    (puthash "projects" (vconcat roots) obj)
    (puthash "files" kept obj)
    (efrit-settings-write-json (efrit-settings-registry-file) obj)
    (efrit-settings--prune-trusted-copies kept)
    roots))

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
  (and (member (efrit-settings-root-key root) (efrit-settings--registry-roots))
       t))

(defun efrit-settings-trust-project (root &optional confirm)
  "Honour ROOT's `.efrit/' files from now on: register ROOT, then confirm or record the files present.
With CONFIRM non-nil (the interactive call, the doctor's button) each
file present goes through the confirmation prompt, which shows it
\(`efrit-settings-confirm-project-file'), and only the files the user
accepts are recorded; with nobody to ask (no
`efrit-settings-confirm-function', or `noninteractive') that gate
records nothing and says so.  From Lisp with CONFIRM nil (tests, the
drive, the live harness) the files are recorded as they are now: read
them before such a call, since the review and sandbox sections, the
grants and the tool definitions decide what runs without a prompt in
that project.  A later change asks again.  Returns the names of the
files recorded."
  (interactive (list (read-directory-name
                      "Trust the .efrit files of project: "
                      (or (ignore-errors (efrit-settings-project-root)) default-directory))
                     t))
  (efrit-settings-register-project root)
  (let ((recorded nil))
    (dolist (name efrit-settings-project-file-names)
      (when (and (file-exists-p (efrit-settings-project-file root name))
                 (if confirm
                     (efrit-settings-confirm-project-file root name)
                   (efrit-settings-record-file root name)))
        (push name recorded)))
    (efrit-settings-forget root)
    (efrit-settings--sections root)
    (nreverse recorded)))

(defun efrit-settings-register-project (root)
  "Record ROOT in the project registry (moved to the front if present)."
  (let ((root (efrit-settings-root-key root)))
    (efrit-settings--registry-save (cons root (delete root (efrit-settings-known-projects)))
                                   (efrit-settings--registry-files))))

;;; Per-file confirmation
;;
;; Registration says the user trusts the project; the hash says which
;; content of each file the user saw.  A `git pull' that rewrites a
;; registered project's `.efrit/settings.json' therefore changes
;; nothing until the user confirms the new bytes, like a new value in
;; `.dir-locals.el' against `safe-local-variable-values'.

(defvar efrit-settings-confirm-function nil
  "Function that asks the user to confirm a changed project file, or nil.
Called with (ROOT FILE KIND OLD-HASH NEW-HASH): ROOT is the project
root, FILE the path of the file, KIND its name under `.efrit/' (one of
`efrit-settings-project-file-names'), OLD-HASH the SHA-256 of the
content last confirmed (nil when none was) and NEW-HASH that of the
content on disk.  Non-nil means the user accepted: the new hash is
recorded and the file is honoured.  Nil, no function, or a
noninteractive Emacs means the file is not honoured.  efrit-sandbox-ui
installs the prompt.")

(defvar efrit-settings--untrusted-warned nil
  "Files in an unregistered root already named in a warning this session.")

(defvar efrit-settings--declined nil
  "(FILE . HASH) pairs not confirmed this session: declined, or nobody could be asked.
The same content is not asked about again; new content is.")

(defun efrit-settings-file-hash (file)
  "The SHA-256 (hex) of FILE's bytes, or nil when it cannot be read."
  (when-let* ((bytes (efrit-settings-read-bytes file)))
    (secure-hash 'sha256 bytes)))

(defun efrit-settings-confirmed-hash (root name)
  "The hash recorded for ROOT's `.efrit/NAME', or nil."
  (when-let* ((names (gethash (efrit-settings-root-key root) (efrit-settings--registry-files))))
    (gethash name names)))

(defun efrit-settings--trusted-copy-file (hash)
  "Where the bytes confirmed under HASH are kept."
  (expand-file-name (concat hash ".json")
                    (expand-file-name efrit-settings-trusted-copies-directory efrit-data-directory)))

(defun efrit-settings-confirmed-copy (hash)
  "The bytes (a unibyte string) confirmed under HASH, or nil when no copy is kept."
  (and (stringp hash) (efrit-settings-read-bytes (efrit-settings--trusted-copy-file hash))))

(defun efrit-settings--prune-trusted-copies (files)
  "Delete the confirmed copies no entry of FILES (ROOT -> (NAME -> HASH)) refers to."
  (let ((dir (expand-file-name efrit-settings-trusted-copies-directory efrit-data-directory))
        (live nil))
    (maphash (lambda (_root names) (maphash (lambda (_name hash) (push hash live)) names)) files)
    (when (file-directory-p dir)
      (dolist (copy (directory-files dir t "\\.json\\'" t))
        (unless (member (file-name-base copy) live)
          (ignore-errors (delete-file copy)))))))

(defun efrit-settings--record (root name hash bytes)
  "Record HASH as the confirmed content of ROOT's `.efrit/NAME' and keep BYTES under it.
A nil HASH removes the record (the file is gone).  ROOT is registered."
  (let* ((root (efrit-settings-root-key root))
         (files (efrit-settings--registry-files))
         (names (or (gethash root files) (puthash root (make-hash-table :test 'equal) files))))
    (if hash
        (progn
          (puthash name hash names)
          (let ((copy (efrit-settings--trusted-copy-file hash)))
            (unless (file-exists-p copy)
              (with-file-modes #o700 (make-directory (file-name-directory copy) t))
              (efrit-settings-write-bytes copy bytes))))
      (remhash name names))
    (setq efrit-settings--declined
          (cl-remove-if (lambda (pair) (equal (car pair) (efrit-settings-project-file root name)))
                        efrit-settings--declined))
    (efrit-settings--registry-save (cons root (delete root (efrit-settings-known-projects))) files)
    hash))

(defun efrit-settings-record-file (root name)
  "Record ROOT's `.efrit/NAME' as it is on disk as confirmed; forget it when absent.
For the files efrit writes itself: what it wrote is what the user
chose at a prompt.  Returns the hash recorded, or nil."
  (let ((bytes (efrit-settings-read-bytes (efrit-settings-project-file root name))))
    (efrit-settings--record root name (and bytes (secure-hash 'sha256 bytes)) bytes)))

(defun efrit-settings-file-status (root name)
  "How ROOT's `.efrit/NAME' stands, without asking anyone.
`absent' (no readable file), `untrusted' (the root is not registered),
`unconfirmed' (registered, but the bytes differ from the hash last
confirmed, or none was recorded) or `confirmed'."
  (let ((file (efrit-settings-project-file root name)))
    (cond
     ((not (file-readable-p file)) 'absent)
     ((not (efrit-settings-trusted-p root)) 'untrusted)
     ((let ((hash (efrit-settings-file-hash file)))
        (and hash (equal hash (efrit-settings-confirmed-hash root name))))
      'confirmed)
     (t 'unconfirmed))))

(defun efrit-settings-note (text)
  "Say TEXT in the log and, as a note, in the agent buffer."
  (efrit-log 'warn "%s" text)
  (efrit-publish 'note `((:text . ,(concat "⛨ " text)) (:face . warning) (:kind . sandbox))))

(defun efrit-settings--confirm (root name)
  "Ask the user about ROOT's unconfirmed `.efrit/NAME'; non-nil when it is now honoured.
The same content is asked about once per session: a refusal, or an
Emacs with nobody to ask (no `efrit-settings-confirm-function', or
batch), is remembered in `efrit-settings--declined' and noted once.
While nobody can be asked (`efrit-settings-confirm-suppressed-p': a
report or listing is reading, or another session's modal prompt is
open and the question would wait on that menu's command loop and
freeze it) nothing is asked and nothing is remembered: the file is not
honoured for this read and the next read asks.  The bytes hashed
before the question are the bytes recorded after a yes: a file
rewritten while the prompt was up is asked about again."
  (let* ((file (efrit-settings-project-file root name))
         (bytes (efrit-settings-read-bytes file))
         (new (and bytes (secure-hash 'sha256 bytes)))
         (old (efrit-settings-confirmed-hash root name))
         (key (cons file new))
         (shown (abbreviate-file-name file)))
    (cond
     ((null new) nil)
     ((member key efrit-settings--declined) nil)
     ((efrit-settings-confirm-suppressed-p)
      ;; quiet under a report (it reads every file on every run), a
      ;; line in the log when a turn's read went unanswered
      (if efrit-settings-confirm-inhibited
          (efrit-log 'debug "settings: %s unconfirmed, not asked now (a report or listing is reading it)" shown)
        (efrit-log 'info "settings: %s unconfirmed, not asked now (another session's prompt is open); not honoured for this read"
                   shown))
      nil)
     ((or noninteractive (null efrit-settings-confirm-function))
      (push key efrit-settings--declined)
      (efrit-settings-note (format "%s %s and nobody here can confirm it: it is ignored (M-x efrit-doctor offers to confirm)"
                                    shown (if old "changed since it was confirmed" "was never confirmed")))
      nil)
     (t
      ;; Declined while the question is up: a read of the same file
      ;; from inside the prompt (a header line that shows the review
      ;; policy, redrawn as the prompt reads a key) is a quiet no
      ;; instead of a second prompt from inside redisplay.  A yes
      ;; removes the entry (`efrit-settings--record').
      (push key efrit-settings--declined)
      (let ((accepted
             ;; as the sandbox prompt: quits re-enabled under a process
             ;; sentinel so C-g is a way out, and the wait does not count
             ;; against the turn's clocks
             (let ((inhibit-quit nil))
               (efrit-with-user-waiting
                 (condition-case err
                     (funcall efrit-settings-confirm-function root file name old new)
                   (quit nil)
                   (error
                    (efrit-log 'warn "settings: the confirmation prompt for %s failed: %s"
                               shown (error-message-string err))
                    nil))))))
        (if accepted
            (progn
              ;; the user's yes stands for this read even when the
              ;; registry cannot be written (the doctor flags a data
              ;; directory that is not writable); the next read asks again
              (condition-case err
                  (efrit-settings--record root name new bytes)
                (error
                 (setq efrit-settings--declined (delete key efrit-settings--declined))
                 (efrit-log 'warn "settings: %s confirmed but not recorded: %s"
                            shown (error-message-string err))))
              (efrit-log 'info "settings: %s confirmed (%s)" shown new)
              (efrit-publish 'note `((:text . ,(format "✓ %s confirmed; it applies from now on" shown))
                                     (:face . success) (:kind . sandbox)))
              t)
          (efrit-settings-note (format "%s not confirmed: it is ignored until it changes or M-x efrit-doctor confirms it" shown))
          nil))))))

(defun efrit-settings-file-honoured-p (root name)
  "Non-nil when ROOT's `.efrit/NAME' may be read: registered root, confirmed content.
The one gate for settings.json, sandbox.json and tools.json.  An
unregistered root's file is named once per session, in the log and
as a note in the agent buffer; an unconfirmed one goes through
`efrit-settings--confirm'."
  (pcase (efrit-settings-file-status root name)
    ('confirmed t)
    ('unconfirmed (efrit-settings--confirm root name))
    ('untrusted
     (let ((file (efrit-settings-project-file root name)))
       (unless (member file efrit-settings--untrusted-warned)
         (push file efrit-settings--untrusted-warned)
         (efrit-settings-note
          (format "%s is ignored: the project is not registered on this machine (M-x efrit-settings-trust-project %s, or M-x efrit-doctor)"
                  (abbreviate-file-name file) (abbreviate-file-name root)))))
     nil)
    (_ nil)))

(defun efrit-settings-confirm-project-file (root name)
  "Ask about ROOT's `.efrit/NAME' now, even if it was declined this session.
Non-nil when the file is honoured afterwards.  The doctor's fix action."
  (let ((file (efrit-settings-project-file root name)))
    (setq efrit-settings--declined
          (cl-remove-if (lambda (pair) (equal (car pair) file)) efrit-settings--declined))
    (efrit-settings-file-honoured-p root name)))

(provide 'efrit-settings)

;;; efrit-settings.el ends here
