;;; efrit-notes.el --- What a project learned, kept across sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; A conclusion worth keeping ("the tests need EMACS=… to find the
;; build", "we decided against a global keymap", "that approach was
;; tried and failed because …") used to live in one session's history
;; and die with it.  Notes are those conclusions, kept per project in
;; `notes.json' under `efrit-data-directory' and read into every
;; request's system prompt, newest first, under a budget.
;;
;; A note has a kind: `fact' (how the project is), `decision' (what
;; was chosen and why), `rejected' (what was tried or considered and
;; dropped, so it is not proposed again; superchat's rejected.eld).
;; A note may cite earlier notes it replaces: cite a note only to
;; correct it or to merge it with others; the cited notes drop out of
;; the live set but stay in the file.  Nothing is ever deleted by the
;; model; `efrit-notes-forget' is the user's.
;;
;; Consolidation (`efrit-notes-consolidate', also once a day for every
;; project in the file when `efrit-notes-consolidate-daily' is set)
;; asks the model, in a side request, to merge duplicates and mark
;; stale notes; it writes replacement notes through the same path, so
;; the result is one more generation, never a lost one.  The model
;; writes notes with the `note' tool and reads them with `notes'; the
;; user with `efrit-notes-add' and `efrit-notes-show'.
;;
;; Several Emacsen may share one `notes.json' (one data directory over
;; a synced home): the file is read again before every write and
;; merged per project by id, so one Emacs's note does not drop the
;; other's.  Ids are strings unique per writer (`efrit-shared-id-new'
;; in efrit-timers.el, which shares the scheme), so two Emacsen never
;; mint the same one; ids written as numbers by earlier versions load
;; as strings of digits.  A file that does not parse is moved aside,
;; never overwritten with an empty set.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'efrit-log)
(require 'efrit-config)
(require 'efrit-events)
(require 'efrit-settings)   ; efrit-settings-write-json
(require 'efrit-tool-utils) ; efrit-tool--get-project-root
(require 'efrit-timers)     ; efrit-shared-id-new and friends

(defgroup efrit-notes nil
  "Conclusions a project keeps across sessions."
  :group 'efrit)

(defcustom efrit-notes-enabled t
  "Non-nil keeps notes, offers the note tools and reads notes into the prompt."
  :type 'boolean
  :group 'efrit-notes)

(defcustom efrit-notes-prompt-max-chars 3000
  "Longest notes section in the system prompt; the oldest live notes drop first."
  :type 'integer
  :group 'efrit-notes)

(defcustom efrit-notes-consolidate-daily nil
  "When a string \"HH:MM\", every project's notes are consolidated daily at that time.
A plain Emacs timer (`efrit-notes-ensure-daily-consolidation'), no
session needed; the request is a side request.  nil: only by hand
\(`efrit-notes-consolidate')."
  :type '(choice (const nil) string)
  :group 'efrit-notes)

(defcustom efrit-notes-max-chars 2000
  "Longest text one note may hold; a longer one is refused at `efrit-notes-add'.
The prompt section would otherwise be one note long."
  :type 'integer
  :group 'efrit-notes)

(defcustom efrit-notes-max-refs 20
  "Most earlier notes one note may replace."
  :type 'integer
  :group 'efrit-notes)

(defconst efrit-notes-file-name "notes.json")
(defconst efrit-notes-kinds '("fact" "decision" "rejected"))

(defvar efrit-notes--store nil
  "Project root -> list of notes (plists, oldest first), as loaded.
A note: (:id STRING :kind K :title T :text X :refs (ID ...) :at ISO :by WHO).")
(defvar efrit-notes--loaded nil)
(defvar efrit-notes--id-counter 0
  "The counter of the last note id this Emacs minted (see `efrit-shared-id-new').")
(defvar efrit-notes--file-mtime nil "The file's modification time at the last read or write.")
(defvar efrit-notes--removed nil
  "Alist ROOT -> ids this Emacs forgot since the last save; a merge must not bring them back.")
(defvar efrit-notes--daily nil "The daily consolidation timer, or nil.")
(defvar efrit-notes--read-failures 0
  "How many reads of the file in a row failed to parse.")
(defvar efrit-notes--dirty nil
  "Non-nil when a save was held back because the file did not parse; the next load tries again.")

(defconst efrit-notes-read-failures-max 3
  "Failed reads in a row after which the file is moved aside (`notes.json.broken').
One failure is not enough: a file a sync tool is still writing parses
again a moment later, and moving it aside would lose the other
Emacs's notes.")

;;;; Storage

(defun efrit-notes-file ()
  (efrit-config-data-file efrit-notes-file-name))

(defun efrit-notes-root (&optional root)
  "The key notes are filed under: ROOT or the project root, abbreviated, with a slash."
  (abbreviate-file-name
   (file-name-as-directory
    (expand-file-name (or root (ignore-errors (efrit-tool--get-project-root)) default-directory)))))

(defun efrit-notes--from-json (obj)
  "A note plist from the hash table OBJ (arrays were parsed as lists).
An id, or a ref, written as a number by an earlier version becomes
its digits as a string: ids are strings, compared with `equal'."
  (let (out)
    (maphash (lambda (k v)
               (setq out (plist-put out (intern (concat ":" k))
                                    (cond ((eq v :null) nil)
                                          ((equal k "id") (efrit-shared-id-normalize v))
                                          ((and (equal k "refs") (listp v))
                                           (delq nil (mapcar #'efrit-shared-id-normalize v)))
                                          (t v)))))
             obj)
    out))

(defun efrit-notes--to-json (note)
  (let (out)
    (while note
      (let ((k (pop note)) (v (pop note)))
        (when v
          (push (cons (intern (substring (symbol-name k) 1))
                      (if (and (eq k :refs) (listp v)) (vconcat v) v))
                out))))
    (nreverse out)))

(defun efrit-notes--read-file ()
  "The store in the file, or nil; the file's mtime is remembered.
A file that does not parse is left in place, so the next read tries
again (`efrit-notes--file-unreadable-p' is non-nil meanwhile and no
merge or save touches it); after `efrit-notes-read-failures-max'
failures in a row it is moved aside (`notes.json.broken'), so the
next save does not overwrite the user's notes with an empty set."
  (let ((file (efrit-notes-file)))
    (when (file-readable-p file)
      (condition-case err
          (let ((obj (with-temp-buffer
                       (insert-file-contents file)
                       (json-parse-buffer :object-type 'hash-table :array-type 'list
                                          :null-object :null)))
                (out nil))
            (maphash (lambda (root notes)
                       (push (cons root (mapcar #'efrit-notes--from-json notes)) out))
                     (gethash "projects" obj (make-hash-table)))
            (setq efrit-notes--file-mtime (file-attribute-modification-time (file-attributes file))
                  efrit-notes--read-failures 0)
            out)
        (error
         (cl-incf efrit-notes--read-failures)
         ;; no remembered mtime: the file counts as changed, so the
         ;; next load reads it again.  Comparing against the last good
         ;; mtime is not enough: a broken write in the same clock tick
         ;; as our save has the same mtime and looked unchanged.
         (setq efrit-notes--file-mtime nil)
         (if (< efrit-notes--read-failures efrit-notes-read-failures-max)
             (efrit-log 'warn "notes: %s unreadable (%s); read again next time (%d of %d)"
                        file (error-message-string err) efrit-notes--read-failures efrit-notes-read-failures-max)
           (efrit-log 'warn "notes: %s unreadable (%s) %d times in a row; moved to %s.broken"
                      file (error-message-string err) efrit-notes--read-failures file)
           (ignore-errors (rename-file file (concat file ".broken") t))
           (setq efrit-notes--read-failures 0))
         nil)))))

(defun efrit-notes--file-unreadable-p ()
  "Non-nil when the last read of the file failed and the file is still there.
Nothing is remembered about a file that failed to parse, so it counts
as changed until it parses again, is written here, or is gone."
  (and (> efrit-notes--read-failures 0) (efrit-notes--file-changed-p)))

(defun efrit-notes--file-changed-p ()
  "Whether another process wrote the file since this Emacs read or wrote it."
  (let ((file (efrit-notes-file)))
    (and (file-readable-p file)
         (not (equal efrit-notes--file-mtime
                     (file-attribute-modification-time (file-attributes file)))))))

(defun efrit-notes--merge (ours theirs removed)
  "OURS and THEIRS (stores: alists ROOT -> notes) merged per project by id.
A note in both is one note; one only in THEIRS (another Emacs wrote
it) is kept unless REMOVED (ROOT -> ids) says this Emacs forgot it;
one only in OURS is kept (it is new here).  Notes come out oldest
first by their `:at' time, ours before theirs when equal."
  (let ((roots (delete-dups (append (mapcar #'car ours) (mapcar #'car theirs))))
        (out nil))
    (dolist (root roots)
      (let* ((mine (cdr (assoc root ours)))
             (gone (cdr (assoc root removed)))
             (notes (copy-sequence mine)))
        (dolist (tm (cdr (assoc root theirs)))
          (let ((id (plist-get tm :id)))
            (unless (or (member id gone)
                        (cl-find id notes :key (lambda (n) (plist-get n :id)) :test #'equal))
              (setq notes (append notes (list tm))))))
        (when notes
          (push (cons root (sort notes (lambda (a b) (string< (or (plist-get a :at) "") (or (plist-get b :at) "")))))
                out))))
    (nreverse out)))

(defun efrit-notes-load (&optional force)
  "Read the notes file once (again with FORCE, or when the file changed).  Never signals.
A file another Emacs changed is merged with what this one holds.  A
file that does not parse changes nothing here until it parses again
or is moved aside; a save held back by it is tried again then."
  (cond
   ((or force (not efrit-notes--loaded))
    (setq efrit-notes--loaded t
          efrit-notes--store (efrit-notes--read-file)))
   ((efrit-notes--file-changed-p)
    (let ((theirs (efrit-notes--read-file)))
      (unless (efrit-notes--file-unreadable-p)
        (setq efrit-notes--store (efrit-notes--merge efrit-notes--store theirs
                                                     efrit-notes--removed))))))
  (when (and efrit-notes--dirty (not (efrit-notes--file-unreadable-p)))
    (efrit-notes-save))
  efrit-notes--store)

(defun efrit-notes-save ()
  "Write the store to the file, merged with what another Emacs wrote meanwhile.
The write is one rename (`efrit-settings-write-json'), so the other
Emacs never reads half a file.  A file that does not parse is not
written over: the save waits (`efrit-notes--dirty') for the next load,
when the file parses again or has been moved aside."
  (condition-case err
      (progn
        (when (efrit-notes--file-changed-p)
          (let ((theirs (efrit-notes--read-file)))
            (unless (efrit-notes--file-unreadable-p)
              (setq efrit-notes--store (efrit-notes--merge efrit-notes--store theirs
                                                           efrit-notes--removed)))))
        (if (efrit-notes--file-unreadable-p)
            (progn
              (setq efrit-notes--dirty t)
              (efrit-log 'warn "notes: %s does not parse; not written over, the next load tries again"
                         (efrit-notes-file)))
          (setq efrit-notes--removed nil
                efrit-notes--dirty nil)
          (efrit-settings-write-json
           (efrit-notes-file)
           (list (cons 'version 1)
                 (cons 'projects
                       (or (mapcar (lambda (cell)
                                     (cons (intern (car cell))
                                           (vconcat (mapcar #'efrit-notes--to-json (cdr cell)))))
                                   efrit-notes--store)
                           (make-hash-table)))))
          (setq efrit-notes--file-mtime
                (file-attribute-modification-time (file-attributes (efrit-notes-file)))
                efrit-notes--read-failures 0)))
    (error (efrit-log 'warn "notes: cannot write %s: %s" (efrit-notes-file) (error-message-string err)))))

;;;; Queries

(defun efrit-notes-all (&optional root)
  "Every note of ROOT's project, oldest first, replaced ones included."
  (efrit-notes-load)
  (cdr (assoc (efrit-notes-root root) efrit-notes--store)))

(defun efrit-notes-replaced-ids (&optional root)
  "The ids of notes some later note of ROOT's project cites."
  (let (ids)
    (dolist (n (efrit-notes-all root))
      (dolist (r (plist-get n :refs)) (push r ids)))
    ids))

(defun efrit-notes-live (&optional root)
  "The notes of ROOT's project no later note replaces, oldest first."
  (let ((replaced (efrit-notes-replaced-ids root)))
    (cl-remove-if (lambda (n) (member (plist-get n :id) replaced)) (efrit-notes-all root))))

(defun efrit-notes-get (id &optional root)
  "The note of ROOT's project whose id is ID (a string, or a number for an old plain id), or nil."
  (let ((id (efrit-shared-id-normalize id)))
    (and id (cl-find id (efrit-notes-all root) :key (lambda (n) (plist-get n :id)) :test #'equal))))

(defun efrit-notes--next-id ()
  "A fresh note id: this writer's prefix and a counter no note here carries.
One counter for every project in the file: the prefix is what keeps
two Emacsen apart, the counter only this Emacs's own notes."
  (setq efrit-notes--id-counter
        (1+ (max efrit-notes--id-counter
                 (efrit-shared-id-floor
                  (mapcan (lambda (cell) (mapcar (lambda (n) (plist-get n :id)) (cdr cell)))
                          efrit-notes--store)))))
  (efrit-shared-id-new efrit-notes--id-counter))

;;;; Writing

(defun efrit-notes-add (title text &optional kind refs by root)
  "Keep a note TITLE / TEXT of KIND (\"fact\" by default) for ROOT's project.
REFS are ids of earlier notes this one corrects or merges: they leave
the live set.  BY names the writer (\"model\", a device label, nil
for the user).  Returns the note.  Signals on an unknown kind or ref."
  (interactive
   (list (read-string "Note title: ")
         (read-string "Note text: ")
         (completing-read "Kind: " efrit-notes-kinds nil t nil nil "fact")))
  (efrit-notes-load)
  (let* ((root (efrit-notes-root root))
         (kind (or kind "fact")))
    (unless (member kind efrit-notes-kinds)
      (error "A note is one of %s, not %S" (mapconcat #'identity efrit-notes-kinds ", ") kind))
    (unless (and (stringp title) (not (string-empty-p (string-trim title))))
      (error "A note needs a title"))
    (unless (and (stringp text) (not (string-empty-p (string-trim text))))
      (error "A note needs text"))
    (when (> (length text) efrit-notes-max-chars)
      (error "A note's text is at most %d characters (this one has %d); keep the conclusion, not the transcript"
             efrit-notes-max-chars (length text)))
    (setq refs (delete-dups (delq nil (mapcar #'efrit-shared-id-normalize refs))))
    (when (> (length refs) efrit-notes-max-refs)
      (error "A note may replace at most %d earlier notes" efrit-notes-max-refs))
    (dolist (r refs)
      (unless (efrit-notes-get r root)
        (error "No note #%s to cite" r)))
    (let ((note (list :id (efrit-notes--next-id) :kind kind
                      :title (string-trim title) :text (string-trim text)
                      :refs refs
                      :at (format-time-string "%Y-%m-%dT%H:%M:%S%z") :by by)))
      (let ((cell (assoc root efrit-notes--store)))
        (if cell
            (setcdr cell (append (cdr cell) (list note)))
          (push (cons root (list note)) efrit-notes--store)))
      (efrit-notes-save)
      (efrit-log 'info "notes: #%s (%s) added for %s%s" (plist-get note :id) kind root
                 (if refs (format ", replacing %s" (mapconcat #'identity refs ", ")) ""))
      (efrit-publish 'note-added `((:id . ,(plist-get note :id)) (:kind . ,kind)
                                   (:title . ,(plist-get note :title)) (:refs . ,refs)))
      (efrit-publish 'note `((:kind . notes) (:face . shadow)
                             (:text . ,(format "✎ note #%s (%s): %s%s" (plist-get note :id) kind (plist-get note :title)
                                               (if refs (format " — replaces #%s" (mapconcat #'identity refs ", #")) "")))))
      (when (called-interactively-p 'any)
        (message "efrit: note #%s kept" (plist-get note :id)))
      note)))

(defun efrit-notes-forget (id &optional root)
  "Remove note ID from ROOT's project for good.  The user's command; the model cannot."
  (interactive
   (list (let* ((notes (efrit-notes-all))
                (choices (mapcar (lambda (n) (cons (format "#%s %s" (plist-get n :id) (plist-get n :title)) (plist-get n :id)))
                                 notes)))
           (unless choices (user-error "No notes for this project"))
           (cdr (assoc (completing-read "Forget note: " choices nil t) choices)))))
  (efrit-notes-load)
  (let* ((root (efrit-notes-root root))
         (id (efrit-shared-id-normalize id))
         (cell (assoc root efrit-notes--store)))
    (unless (and id cell (efrit-notes-get id root))
      (user-error "No note #%s in %s" id root))
    ;; the note goes, and so does every citation of it: a later note
    ;; that only merged it with others still replaces the others
    (setcdr cell (mapcar (lambda (n)
                           (if (member id (plist-get n :refs))
                               (plist-put (copy-sequence n) :refs (remove id (plist-get n :refs)))
                             n))
                         (cl-remove id (cdr cell) :key (lambda (n) (plist-get n :id)) :test #'equal)))
    (push id (alist-get root efrit-notes--removed nil nil #'equal))
    (efrit-notes-save)
    (message "efrit: note #%s forgotten" id)))

;;;; Rendering

(defun efrit-notes-format (note &optional long)
  "NOTE as a line (or a paragraph with LONG)."
  (let ((head (format "#%s [%s] %s" (plist-get note :id) (plist-get note :kind) (plist-get note :title))))
    (if long
        (concat head
                (if (plist-get note :refs)
                    (format " (replaces #%s)" (mapconcat #'identity (plist-get note :refs) ", #"))
                  "")
                "\n  " (replace-regexp-in-string "\n" "\n  " (plist-get note :text)))
      (concat head ": " (truncate-string-to-width
                         (replace-regexp-in-string "\n" " " (plist-get note :text)) 160 nil nil "…")))))

(defconst efrit-notes--prompt-header
  "\n\nPROJECT NOTES (what earlier sessions concluded; kinds: fact, decision, rejected = tried or considered and dropped, do not propose it again without new reasons; the newest first; correct a wrong one with the note tool, citing its id):\n"
  "What opens the notes section of the system prompt; counted in the budget.")

(defun efrit-notes-prompt-section (&optional root)
  "The live notes of ROOT's project for the system prompt, newest first under the budget, or \"\"."
  (if (not efrit-notes-enabled) ""
    (let* ((live (reverse (efrit-notes-live root)))
           (lines nil)
           (size (length efrit-notes--prompt-header))
           (left 0))
      ;; newest first until one does not fit; the rest are "older",
      ;; so the model never sees a gap in the middle of the list
      (while live
        (let ((line (efrit-notes-format (car live) t)))
          (if (<= (+ size (length line) 1) efrit-notes-prompt-max-chars)
              (progn (push line lines) (cl-incf size (1+ (length line))) (pop live))
            (setq left (length live) live nil))))
      (if (null lines) ""
        (concat efrit-notes--prompt-header
                (string-join (nreverse lines) "\n")
                (if (> left 0) (format "\n[%d older note%s not shown; the notes tool lists them]" left (if (= left 1) "" "s")) "")
                "\n")))))

;;;; The tools

(defun efrit-notes--ids (value)
  "VALUE (a vector, list, number or comma string of ids) as a list of id strings."
  (cond ((null value) nil)
        ((numberp value) (list (efrit-shared-id-normalize value)))
        ((stringp value) (delq nil (mapcar #'efrit-shared-id-normalize (split-string value "[#, \t]+" t))))
        ((vectorp value) (efrit-notes--ids (append value nil)))
        ((listp value) (delq nil (mapcar #'efrit-shared-id-normalize value)))))

(defun efrit-notes-handle-note (input)
  "The note tool: title, text, kind, replaces."
  (let ((note (efrit-notes-add (cdr (assoc "title" input)) (cdr (assoc "text" input))
                               (or (cdr (assoc "kind" input)) "fact")
                               (efrit-notes--ids (cdr (assoc "replaces" input)))
                               "model")))
    (format "Note #%s kept (%s). It is in the system prompt from the next request on." (plist-get note :id) (plist-get note :kind))))

(defun efrit-notes-handle-notes (input)
  "The notes tool: all (also replaced ones), kind, query."
  (let* ((all (efrit-json-bool (cdr (assoc "all" input))))
         (kind (cdr (assoc "kind" input)))
         (query (cdr (assoc "query" input)))
         (notes (if all (efrit-notes-all) (efrit-notes-live)))
         (replaced (efrit-notes-replaced-ids)))
    (when (and (stringp kind) (not (string-empty-p kind)))
      (setq notes (cl-remove-if-not (lambda (n) (equal (plist-get n :kind) kind)) notes)))
    (when (and (stringp query) (not (string-empty-p query)))
      (let ((case-fold-search t))
        (setq notes (cl-remove-if-not (lambda (n) (or (string-match-p (regexp-quote query) (plist-get n :title))
                                                      (string-match-p (regexp-quote query) (plist-get n :text))))
                                      notes))))
    (if (null notes) "No notes match."
      (mapconcat (lambda (n)
                   (concat (efrit-notes-format n t)
                           (if (and all (member (plist-get n :id) replaced)) "\n  (replaced by a later note)" "")))
                 (reverse notes) "\n\n"))))

(declare-function efrit-register-tool "efrit-tool-registry")

;;;###autoload
(defun efrit-notes-ensure-tools ()
  "Register the note and notes tools.  Idempotent."
  (interactive)
  (require 'efrit-tool-registry)
  (efrit-notes-ensure-daily-consolidation)
  (when efrit-notes-enabled
    (efrit-register-tool "note"
                         :description "Keep a conclusion for this project across sessions: a fact about how it is, a decision and why, or something rejected (tried or considered and dropped, with the reason) so nobody proposes it again. Short title, the conclusion in text. To correct or merge earlier notes, name their ids in replaces: they drop out of the live set. Not for progress of the current task."
                         :input-schema '(("type" . "object")
                                         ("properties" . (("title" . (("type" . "string") ("description" . "Short title")))
                                                          ("text" . (("type" . "string") ("description" . "The conclusion, with the reason")))
                                                          ("kind" . (("type" . "string") ("enum" . ["fact" "decision" "rejected"]) ("description" . "Default fact")))
                                                          ("replaces" . (("type" . "array") ("items" . (("type" . "string"))) ("description" . "Ids of notes this one corrects or merges, as the notes show them (\"k3x9a-7\" for #k3x9a-7)")))))
                                         ("required" . ["title" "text"]))
                         :function #'efrit-notes-handle-note :class 'write :package 'efrit-notes)
    (efrit-register-tool "notes"
                         :description "The project's notes in full (the system prompt shows the newest under a budget). kind filters; query matches title or text; all includes notes a later note replaced."
                         :input-schema '(("type" . "object")
                                         ("properties" . (("kind" . (("type" . "string") ("enum" . ["fact" "decision" "rejected"])))
                                                          ("query" . (("type" . "string")))
                                                          ("all" . (("type" . "boolean")))))
                                         ("required" . []))
                         :function #'efrit-notes-handle-notes :class 'read :package 'efrit-notes)))

;;;; Consolidation

(defconst efrit-notes--consolidate-system
  "You tidy a project's notes. You see numbered notes, newest first, each with a kind (fact, decision, rejected). Find notes that say the same thing, contradict each other, or are plainly out of date. For each group, write ONE replacement note. Answer with a JSON array only, no prose: [{\"title\": …, \"text\": …, \"kind\": \"fact\"|\"decision\"|\"rejected\", \"replaces\": [ids]}]. Each replaces list names at least two notes, or one note you are correcting; never name a note twice across the array. When nothing needs merging, answer []. Keep the facts; drop nothing a note knows unless a newer note contradicts it. Keep every rejected note's reason."
  "The system prompt of the consolidation request.")

(declare-function efrit-ask-once "efrit-ask")

(defun efrit-notes--parse-consolidation (text)
  "The replacement notes TEXT describes: a list of alists, or nil."
  (condition-case nil
      (let* ((start (string-match "\\[" text))
             (end (and start (cl-position ?\] text :from-end t)))
             (json (and start end (substring text start (1+ end))))
             (parsed (and json (json-parse-string json :object-type 'alist :array-type 'list :null-object nil))))
        (and (listp parsed) parsed))
    (error nil)))

(defun efrit-notes-consolidate (&optional root callback)
  "Ask the model to merge duplicate or stale notes of ROOT's project, in a side request.
Replacement notes are written through `efrit-notes-add' with their
refs, so the merged notes leave the live set and stay in the file.
CALLBACK, when given, gets the number of replacements written (or nil
on failure and the message)."
  (interactive)
  (require 'efrit-ask)
  (let* ((root (efrit-notes-root root))
         (live (reverse (efrit-notes-live root))))
    (if (< (length live) 2)
        (progn (when callback (funcall callback 0 nil))
               (when (called-interactively-p 'any) (message "efrit: fewer than two live notes; nothing to merge")))
      (efrit-ask-once
       (concat "Project: " root "\n\nNotes:\n\n" (mapconcat (lambda (n) (efrit-notes-format n t)) live "\n\n"))
       (lambda (text err)
         (if err
             (progn (efrit-log 'warn "notes: consolidation failed: %s" err)
                    (when callback (funcall callback nil err)))
           (let ((written 0) (used nil))
             (dolist (item (efrit-notes--parse-consolidation text))
               (condition-case e
                   (let* ((refs (efrit-notes--ids (alist-get 'replaces item)))
                          ;; each note replaced once, each existing and live
                          (refs (cl-remove-if (lambda (r) (or (member r used)
                                                              (not (cl-find r live :key (lambda (n) (plist-get n :id))
                                                                            :test #'equal))))
                                              refs))
                          (kinds (delete-dups (mapcar (lambda (r) (plist-get (efrit-notes-get r root) :kind)) refs)))
                          (kind (or (alist-get 'kind item) (car kinds))))
                     ;; a replacement keeps the kind of what it replaces:
                     ;; a merged "rejected" must not come back as a "fact"
                     ;; and be proposed again
                     (when (and refs (> (length refs) 0)
                                (stringp (alist-get 'title item)) (stringp (alist-get 'text item)))
                       (unless (member kind kinds)
                         (error "replacement of %s notes cannot be a %s" (mapconcat #'identity kinds "/") kind))
                       (efrit-notes-add (alist-get 'title item) (alist-get 'text item) kind refs "consolidation" root)
                       (setq used (append used refs))
                       (cl-incf written)))
                 (error (efrit-log 'warn "notes: consolidation note refused: %s" (error-message-string e)))))
             (efrit-log 'info "notes: consolidation of %s wrote %d note(s)" root written)
             (efrit-publish 'note `((:kind . notes) (:face . shadow)
                                    (:text . ,(format "✎ notes consolidated: %d replacement%s" written (if (= written 1) "" "s")))))
             (when callback (funcall callback written nil)))))
       :system efrit-notes--consolidate-system
       :purpose (format "consolidating the notes of %s" root)
       :key (concat "notes-consolidate-" root)))))

(defun efrit-notes-consolidate-all ()
  "Consolidate the notes of every project in the file, one side request each."
  (interactive)
  (efrit-notes-load)
  (dolist (cell efrit-notes--store)
    (efrit-notes-consolidate (car cell))))

(defun efrit-notes--daily-first-time (hhmm)
  "The next time of day HHMM, as a time value, for `run-at-time'."
  (let* ((hm (mapcar #'string-to-number (split-string hhmm ":")))
         (d (decode-time))
         (today (encode-time (list 0 (cadr hm) (car hm) (decoded-time-day d)
                                   (decoded-time-month d) (decoded-time-year d) nil -1 nil))))
    (if (time-less-p (current-time) today) today (time-add today (* 24 3600)))))

(defun efrit-notes-ensure-daily-consolidation ()
  "Start (or stop) the daily consolidation timer per `efrit-notes-consolidate-daily'.
A plain Emacs timer: it needs no session, and one timer serves every
project in the file.  Called when the tools are set up; call it again
after changing the option."
  (when (timerp efrit-notes--daily) (cancel-timer efrit-notes--daily))
  (setq efrit-notes--daily nil)
  (when (and efrit-notes-enabled (stringp efrit-notes-consolidate-daily))
    (if (not (string-match-p "\\`\\([01]?[0-9]\\|2[0-3]\\):[0-5][0-9]\\'" efrit-notes-consolidate-daily))
        (efrit-log 'warn "notes: efrit-notes-consolidate-daily is %S, not \"HH:MM\"; no daily consolidation"
                   efrit-notes-consolidate-daily)
      (setq efrit-notes--daily
            (run-at-time (efrit-notes--daily-first-time efrit-notes-consolidate-daily) (* 24 3600)
                         (lambda ()
                           (condition-case err (efrit-notes-consolidate-all)
                             (error (efrit-log 'warn "notes: daily consolidation failed: %s"
                                               (error-message-string err))))))))))

;;;; The user's view

;;;###autoload
(defun efrit-notes-show (&optional all)
  "Show this project's live notes (every note with ALL, prefix argument)."
  (interactive "P")
  (let ((notes (if all (efrit-notes-all) (efrit-notes-live)))
        (replaced (efrit-notes-replaced-ids)))
    (if (null notes)
        (message "efrit: no notes for %s" (efrit-notes-root))
      (with-current-buffer (get-buffer-create "*efrit notes*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "Notes of %s (%d live%s)\n\n" (efrit-notes-root) (length (efrit-notes-live))
                          (if all (format ", %d in all" (length (efrit-notes-all))) "")))
          (dolist (n (reverse notes))
            (insert (efrit-notes-format n t))
            (when (member (plist-get n :id) replaced) (insert "\n  (replaced by a later note)"))
            (insert (format "\n  %s by %s\n\n" (plist-get n :at) (or (plist-get n :by) "you"))))
          (insert "M-x efrit-notes-add, efrit-notes-forget, efrit-notes-consolidate.")
          (goto-char (point-min))
          (special-mode))
        (pop-to-buffer (current-buffer))))))

(provide 'efrit-notes)

;;; efrit-notes.el ends here
