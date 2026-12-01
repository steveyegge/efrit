;;; efrit-notes.el --- What a project learned, kept across sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.0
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
;; Consolidation (`efrit-notes-consolidate', also a daily timer when
;; `efrit-notes-consolidate-daily' is set) asks the model, in a side
;; request, to merge duplicates and mark stale notes; it writes
;; replacement notes through the same path, so the result is one
;; more generation, never a lost one.  The model writes notes with the
;; `note' tool and reads them with `notes'; the user with
;; `efrit-notes-add' and `efrit-notes-show'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'efrit-log)
(require 'efrit-config)
(require 'efrit-events)
(require 'efrit-settings)   ; efrit-settings-write-json
(require 'efrit-tool-utils) ; efrit-tool--get-project-root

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
  "When a string \"HH:MM\", a timer consolidates each project's notes daily at that time.
Needs efrit-timers.  nil: only by hand (`efrit-notes-consolidate')."
  :type '(choice (const nil) string)
  :group 'efrit-notes)

(defconst efrit-notes-file-name "notes.json")
(defconst efrit-notes-kinds '("fact" "decision" "rejected"))

(defvar efrit-notes--store nil
  "Project root -> list of notes (plists, oldest first), as loaded.")
(defvar efrit-notes--loaded nil)

;;;; Storage

(defun efrit-notes-file ()
  (efrit-config-data-file efrit-notes-file-name))

(defun efrit-notes-root (&optional root)
  "The key notes are filed under: ROOT or the project root, abbreviated, with a slash."
  (abbreviate-file-name
   (file-name-as-directory
    (expand-file-name (or root (ignore-errors (efrit-tool--get-project-root)) default-directory)))))

(defun efrit-notes--from-json (obj)
  (let (out)
    (maphash (lambda (k v)
               (setq out (plist-put out (intern (concat ":" k))
                                    (cond ((eq v :null) nil)
                                          ((and (equal k "refs") (listp v)) v)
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

(defun efrit-notes-load (&optional force)
  "Read the notes file once (again with FORCE).  Never signals."
  (when (or force (not efrit-notes--loaded))
    (setq efrit-notes--loaded t
          efrit-notes--store
          (let ((file (efrit-notes-file)))
            (and (file-readable-p file)
                 (condition-case err
                     (let ((obj (with-temp-buffer
                                  (insert-file-contents file)
                                  (json-parse-buffer :object-type 'hash-table :array-type 'list
                                                     :null-object :null)))
                           (out nil))
                       (maphash (lambda (root notes)
                                  (push (cons root (mapcar #'efrit-notes--from-json notes)) out))
                                (gethash "projects" obj (make-hash-table)))
                       out)
                   (error (efrit-log 'warn "notes: %s unreadable (%s)" file (error-message-string err))
                          nil))))))
  efrit-notes--store)

(defun efrit-notes-save ()
  (condition-case err
      (efrit-settings-write-json
       (efrit-notes-file)
       (list (cons 'version 1)
             (cons 'projects
                   (or (mapcar (lambda (cell)
                                 (cons (intern (car cell))
                                       (vconcat (mapcar #'efrit-notes--to-json (cdr cell)))))
                               efrit-notes--store)
                       (make-hash-table)))))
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
    (cl-remove-if (lambda (n) (memql (plist-get n :id) replaced)) (efrit-notes-all root))))

(defun efrit-notes-get (id &optional root)
  (cl-find id (efrit-notes-all root) :key (lambda (n) (plist-get n :id))))

(defun efrit-notes--next-id (root)
  (1+ (apply #'max 0 (mapcar (lambda (n) (or (plist-get n :id) 0)) (efrit-notes-all root)))))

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
    (dolist (r refs)
      (unless (efrit-notes-get r root)
        (error "No note #%s to cite" r)))
    (let ((note (list :id (efrit-notes--next-id root) :kind kind
                      :title (string-trim title) :text (string-trim text)
                      :refs (delete-dups (copy-sequence refs))
                      :at (format-time-string "%Y-%m-%dT%H:%M:%S%z") :by by)))
      (let ((cell (assoc root efrit-notes--store)))
        (if cell
            (setcdr cell (append (cdr cell) (list note)))
          (push (cons root (list note)) efrit-notes--store)))
      (efrit-notes-save)
      (efrit-log 'info "notes: #%d (%s) added for %s%s" (plist-get note :id) kind root
                 (if refs (format ", replacing %s" (mapconcat #'number-to-string refs ", ")) ""))
      (efrit-publish 'note-added `((:id . ,(plist-get note :id)) (:kind . ,kind)
                                   (:title . ,(plist-get note :title)) (:refs . ,refs)))
      (efrit-publish 'note `((:kind . notes) (:face . shadow)
                             (:text . ,(format "✎ note #%d (%s): %s%s" (plist-get note :id) kind (plist-get note :title)
                                               (if refs (format " — replaces #%s" (mapconcat #'number-to-string refs ", #")) "")))))
      (when (called-interactively-p 'any)
        (message "efrit: note #%d kept" (plist-get note :id)))
      note)))

(defun efrit-notes-forget (id &optional root)
  "Remove note ID from ROOT's project for good.  The user's command; the model cannot."
  (interactive
   (list (let* ((notes (efrit-notes-all))
                (choices (mapcar (lambda (n) (cons (format "#%d %s" (plist-get n :id) (plist-get n :title)) (plist-get n :id)))
                                 notes)))
           (unless choices (user-error "No notes for this project"))
           (cdr (assoc (completing-read "Forget note: " choices nil t) choices)))))
  (let* ((root (efrit-notes-root root))
         (cell (assoc root efrit-notes--store)))
    (when cell
      (setcdr cell (cl-remove id (cdr cell) :key (lambda (n) (plist-get n :id))))
      (efrit-notes-save)
      (message "efrit: note #%d forgotten" id))))

;;;; Rendering

(defun efrit-notes-format (note &optional long)
  "NOTE as a line (or a paragraph with LONG)."
  (let ((head (format "#%d [%s] %s" (plist-get note :id) (plist-get note :kind) (plist-get note :title))))
    (if long
        (concat head
                (if (plist-get note :refs)
                    (format " (replaces #%s)" (mapconcat #'number-to-string (plist-get note :refs) ", #"))
                  "")
                "\n  " (replace-regexp-in-string "\n" "\n  " (plist-get note :text)))
      (concat head ": " (truncate-string-to-width
                         (replace-regexp-in-string "\n" " " (plist-get note :text)) 160 nil nil "…")))))

(defun efrit-notes-prompt-section (&optional root)
  "The live notes of ROOT's project for the system prompt, newest first under the budget, or \"\"."
  (if (not efrit-notes-enabled) ""
    (let* ((live (reverse (efrit-notes-live root)))
           (lines nil) (size 0) (left 0))
      (dolist (n live)
        (let ((line (efrit-notes-format n t)))
          (if (<= (+ size (length line) 1) efrit-notes-prompt-max-chars)
              (progn (push line lines) (cl-incf size (1+ (length line))))
            (cl-incf left))))
      (if (null lines) ""
        (concat "\n\nPROJECT NOTES (what earlier sessions concluded; kinds: fact, decision, rejected = tried or considered and dropped, do not propose it again without new reasons; the newest first; correct a wrong one with the note tool, citing its id):\n"
                (string-join (nreverse lines) "\n")
                (if (> left 0) (format "\n[%d older note%s not shown; the notes tool lists them]" left (if (= left 1) "" "s")) "")
                "\n")))))

;;;; The tools

(defun efrit-notes--ids (value)
  "VALUE (a vector, list, number or comma string of ids) as a list of integers."
  (cond ((null value) nil)
        ((numberp value) (list (truncate value)))
        ((stringp value) (mapcar #'string-to-number (split-string value "[#, \t]+" t)))
        ((vectorp value) (efrit-notes--ids (append value nil)))
        ((listp value) (mapcar (lambda (v) (if (numberp v) (truncate v) (string-to-number (format "%s" v)))) value))))

(defun efrit-notes-handle-note (input)
  "The note tool: title, text, kind, replaces."
  (let ((note (efrit-notes-add (cdr (assoc "title" input)) (cdr (assoc "text" input))
                               (or (cdr (assoc "kind" input)) "fact")
                               (efrit-notes--ids (cdr (assoc "replaces" input)))
                               "model")))
    (format "Note #%d kept (%s). It is in the system prompt from the next request on." (plist-get note :id) (plist-get note :kind))))

(defun efrit-notes-handle-notes (input)
  "The notes tool: all (also replaced ones), kind, query."
  (let* ((all (and (cdr (assoc "all" input)) (not (eq (cdr (assoc "all" input)) :json-false))))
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
                           (if (and all (memql (plist-get n :id) replaced)) "\n  (replaced by a later note)" "")))
                 (reverse notes) "\n\n"))))

(declare-function efrit-register-tool "efrit-tool-registry")

;;;###autoload
(defun efrit-notes-ensure-tools ()
  "Register the note and notes tools.  Idempotent."
  (interactive)
  (require 'efrit-tool-registry)
  (when efrit-notes-enabled
    (efrit-register-tool "note"
                         :description "Keep a conclusion for this project across sessions: a fact about how it is, a decision and why, or something rejected (tried or considered and dropped, with the reason) so nobody proposes it again. Short title, the conclusion in text. To correct or merge earlier notes, name their ids in replaces: they drop out of the live set. Not for progress of the current task."
                         :input-schema '(("type" . "object")
                                         ("properties" . (("title" . (("type" . "string") ("description" . "Short title")))
                                                          ("text" . (("type" . "string") ("description" . "The conclusion, with the reason")))
                                                          ("kind" . (("type" . "string") ("enum" . ["fact" "decision" "rejected"]) ("description" . "Default fact")))
                                                          ("replaces" . (("type" . "array") ("items" . (("type" . "integer"))) ("description" . "Ids of notes this one corrects or merges")))))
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
               (let ((refs (efrit-notes--ids (alist-get 'replaces item))))
                 ;; each note replaced once, each existing and live
                 (setq refs (cl-remove-if (lambda (r) (or (memql r used) (not (cl-find r live :key (lambda (n) (plist-get n :id))))))
                                          refs))
                 (when (and refs (stringp (alist-get 'title item)) (stringp (alist-get 'text item)))
                   (condition-case e
                       (progn
                         (efrit-notes-add (alist-get 'title item) (alist-get 'text item)
                                          (or (alist-get 'kind item) "fact") refs "consolidation" root)
                         (setq used (append used refs))
                         (cl-incf written))
                     (error (efrit-log 'warn "notes: consolidation note refused: %s" (error-message-string e)))))))
             (efrit-log 'info "notes: consolidation of %s wrote %d note(s)" root written)
             (efrit-publish 'note `((:kind . notes) (:face . shadow)
                                    (:text . ,(format "✎ notes consolidated: %d replacement%s" written (if (= written 1) "" "s")))))
             (when callback (funcall callback written nil)))))
       :system efrit-notes--consolidate-system
       :purpose (format "consolidating the notes of %s" root)
       :key (concat "notes-consolidate-" root)))))

(declare-function efrit-timers-set "efrit-timers")
(declare-function efrit-timers-list "efrit-timers")

(defun efrit-notes-ensure-daily-consolidation (&optional root)
  "When `efrit-notes-consolidate-daily' is set, make sure ROOT's project has the timer.
The timer's turn tells the model to run the consolidation; it is set
by \"efrit\", so it never lapses."
  (when (and efrit-notes-consolidate-daily (require 'efrit-timers nil t))
    (let* ((root (efrit-notes-root root))
           (text (format "Consolidate this project's notes: call (efrit-notes-consolidate) through eval_sexp, then end the turn. Project: %s" root))
           (session (bound-and-true-p efrit-current-session-id)))
      (when (and session
                 (not (cl-some (lambda (tm) (equal (plist-get tm :text) text)) (efrit-timers-list session))))
        (efrit-timers-set session text (list :daily efrit-notes-consolidate-daily) "efrit")))))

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
            (when (memql (plist-get n :id) replaced) (insert "\n  (replaced by a later note)"))
            (insert (format "\n  %s by %s\n\n" (plist-get n :at) (or (plist-get n :by) "you"))))
          (insert "M-x efrit-notes-add, efrit-notes-forget, efrit-notes-consolidate.")
          (goto-char (point-min))
          (special-mode))
        (pop-to-buffer (current-buffer))))))

(provide 'efrit-notes)

;;; efrit-notes.el ends here
