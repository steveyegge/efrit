;;; efrit-provenance.el --- Tool results have ids; answers cite them -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; Every tool result the model reads begins with an id: `#12 '.  When
;; the model's answer rests on tool results, it ends with one line
;; `Sources: #12 #15'.  efrit reads that line back: the ids that name
;; a result of this turn that did not fail are the answer's
;; references; the rest (an id from another turn, a failed call, a
;; number the model made up) are counted as dropped.  The references
;; are published (`sources' event), shown as a note, and listed to
;; the reviewer next to the calls, so "per #12" in the agent's words
;; can be checked against what #12 was (superchat's `#ID' results and
;; `:refs', 0.33.0).
;;
;; Ids count up per session across turns, and continue after a resume
;; \(the next id is read from the history), so a reference is unique
;; in a conversation.  The record of what each id was (tool, target,
;; outcome, the tool_use id) lives in memory for the current turn:
;; that is all a Sources line may name.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-events)
(require 'efrit-chat-response)   ; efrit-content-block-get

(defgroup efrit-provenance nil
  "Ids on tool results and the Sources line of an answer."
  :group 'efrit)

(defcustom efrit-provenance-enabled t
  "Non-nil stamps tool results with ids and reads the answer's Sources line."
  :type 'boolean
  :group 'efrit-provenance)

(defconst efrit-provenance-sources-line-regexp
  "\\`\\(?:[-*][ \t]+\\)?\\*?\\*?Sources?:?\\*?\\*?[ \t]*\\(.*\\)\\'"
  "The last line of an answer when it is a Sources line; group 1 holds what follows the word.
A model may set the word in bold, drop the colon, or make it a list item.")

(defconst efrit-provenance-prompt-rule
  "PROVENANCE:\n- Every tool result begins with an id such as #12. When your final answer rests on tool\n  results (facts you read, searched, ran), end it with one line: Sources: #12 #15\n  naming the results it rests on. Only ids of this turn count; efrit checks the line\n  and shows the user what each id was. No line when the answer rests on nothing.\n\n"
  "What the system prompt says about ids and the Sources line.")

(defconst efrit-provenance--target-keys '("path" "file" "buffer" "command" "url" "expr" "pattern" "symbol" "query" "program")
  "Input keys that name what a call acts on, first match wins.")

(cl-defstruct (efrit-provenance-entry (:constructor efrit-provenance-entry-create) (:copier nil))
  id tool-id tool target success)

(defvar efrit-provenance--next (make-hash-table :test 'equal)
  "Session id -> the next result id.")

(defvar efrit-provenance--turn (make-hash-table :test 'equal)
  "Session id -> list of `efrit-provenance-entry' of this turn, newest first.")

;;;; Ids

(defun efrit-provenance-highest-id (messages)
  "The highest result id stamped in MESSAGES (API shape, a list or vector), or 0.
Read at the start of a turn, so ids continue across turns and after a
resume instead of starting again at 1."
  (let ((top 0))
    (dolist (m (append messages nil))
      (let ((content (efrit-content-block-get m "content")))
        (when (or (vectorp content) (and (listp content) content (not (stringp content))))
          (dolist (b (append content nil))
            (when (equal (efrit-content-block-get b "type") "tool_result")
              ;; the content is a string, or text and other blocks (an
              ;; image): the id is at the start of the text either way
              (let ((c (efrit-content-text (efrit-content-block-get b "content"))))
                (when (string-match "\\`#\\([0-9]+\\) " c)
                  (setq top (max top (string-to-number (match-string 1 c)))))))))))
    top))

(defun efrit-provenance-begin-turn (session-id messages)
  "Start SESSION-ID's turn: forget the last turn's entries, continue the ids after MESSAGES."
  (remhash session-id efrit-provenance--turn)
  (puthash session-id (1+ (efrit-provenance-highest-id messages)) efrit-provenance--next))

(defun efrit-provenance-forget (session-id)
  "Drop everything kept for SESSION-ID: the session is gone."
  (remhash session-id efrit-provenance--next)
  (remhash session-id efrit-provenance--turn))

(add-hook 'efrit-session-forget-functions #'efrit-provenance-forget)

(defun efrit-provenance--target (input)
  "What a call with INPUT acts on, as short text, or nil."
  (cl-some (lambda (k)
             (let ((v (efrit-content-block-get input k)))
               (and v (truncate-string-to-width
                       (car (split-string (format "%s" v) "\n")) 60 nil nil "…"))))
           efrit-provenance--target-keys))

(defun efrit-provenance-stamp (session-id tool-id tool input text success)
  "Record the result TEXT of TOOL (tool_use TOOL-ID, INPUT) for SESSION-ID; return TEXT with its id.
SUCCESS says whether the call succeeded.  With the feature off, or a
TEXT that is not a string, TEXT comes back as it is."
  (if (not (and efrit-provenance-enabled (stringp text)))
      text
    (let* ((id (gethash session-id efrit-provenance--next 1))
           (entry (efrit-provenance-entry-create
                   :id id :tool-id tool-id :tool tool
                   :target (efrit-provenance--target input) :success (and success t))))
      (puthash session-id (1+ id) efrit-provenance--next)
      (push entry (gethash session-id efrit-provenance--turn))
      (format "#%d %s" id text))))

(defun efrit-provenance-strip (text)
  "TEXT without the leading result id, when it has one.
For readers of the API history that match a result by its prefix
\(a refusal, a denial): the id came first since 0.33.0."
  (if (and (stringp text) (string-match "\\`#[0-9]+ " text))
      (substring text (match-end 0))
    text))

(defun efrit-provenance-entries (session-id)
  "SESSION-ID's entries of this turn, oldest first."
  (reverse (gethash session-id efrit-provenance--turn)))

(defun efrit-provenance-id-for-tool-use (session-id tool-id)
  "The result id of the call whose tool_use id is TOOL-ID in SESSION-ID's turn, or nil."
  (when-let* ((entry (cl-find tool-id (gethash session-id efrit-provenance--turn)
                              :key #'efrit-provenance-entry-tool-id :test #'equal)))
    (efrit-provenance-entry-id entry)))

(defun efrit-provenance-describe (entry)
  "ENTRY as `#12 read_file a.el'."
  (format "#%d %s%s" (efrit-provenance-entry-id entry) (efrit-provenance-entry-tool entry)
          (if (efrit-provenance-entry-target entry)
              (format " %s" (efrit-provenance-entry-target entry))
            "")))

;;;; The Sources line

(defun efrit-provenance-parse-sources (text)
  "The ids the trailing Sources line of TEXT names, in order, without repeats; nil when none.
The last non-blank line must begin with the word.  When what follows
is ids only (\"#12 #15\", \"4, 5\"), every number counts, with or
without `#'.  When the model wrote around them (\"#12 (the file),
#15 (the grep)\", 0.33.2), only the `#N' tokens count: a bare number
there is a line number or a count, not an id."
  (when (stringp text)
    (let* ((lines (split-string text "\n" t "[ \t]+"))
           (last (car (last lines)))
           (case-fold-search t))
      (when (and last (string-match efrit-provenance-sources-line-regexp last))
        (let ((rest (string-trim (match-string 1 last) nil "[ \t.]+")))
          (delete-dups
           (mapcar #'string-to-number
                   (if (string-match-p "\\`#?[0-9][#0-9, \t]*\\'" rest)
                       (split-string rest "[#, \t]+" t)
                     (let ((ids nil) (start 0))
                       (while (string-match "#\\([0-9]+\\)" rest start)
                         (push (match-string 1 rest) ids)
                         (setq start (match-end 0)))
                       (nreverse ids))))))))))

(defun efrit-provenance-resolve (session-id ids)
  "Split IDS into (REFS . DROPPED): REFS the entries of SESSION-ID's turn that
succeeded and IDS name, oldest first; DROPPED how many ids named nothing
of the kind."
  (let ((refs nil))
    (dolist (id ids)
      (when-let* ((entry (cl-find id (gethash session-id efrit-provenance--turn)
                                  :key #'efrit-provenance-entry-id)))
        (when (efrit-provenance-entry-success entry)
          (push entry refs))))
    (setq refs (nreverse refs))
    (cons refs (- (length ids) (length refs)))))

(defun efrit-provenance--last-text (content)
  "The last text block of CONTENT (a response content vector), or nil."
  (let ((text nil))
    (dolist (item (append content nil))
      (when (and (hash-table-p item) (equal (gethash "type" item) "text"))
        (setq text (gethash "text" item))))
    text))

(defun efrit-provenance-note-answer (session-id content &optional text)
  "Read the Sources line of SESSION-ID's answer: CONTENT (a content vector) or TEXT.
Publishes the `sources' event (the references and the dropped count,
for the agent buffer, the transcript and any watcher) and a note.
Returns (REFS . DROPPED), or nil when the answer names no sources.
Nothing is kept past the event: the turn's entries go at the next
`efrit-provenance-begin-turn'."
  (when efrit-provenance-enabled
    (let ((ids (efrit-provenance-parse-sources
                (or text (efrit-provenance--last-text content)))))
      (when ids
        (pcase-let ((`(,refs . ,dropped) (efrit-provenance-resolve session-id ids)))
          (efrit-log 'info "provenance %s: answer names %d id(s), %d kept, %d dropped"
                     session-id (length ids) (length refs) dropped)
          (efrit-publish 'sources
                         `((:session-id . ,session-id)
                           (:refs . ,(mapcar (lambda (e) (list :id (efrit-provenance-entry-id e)
                                                               :tool (efrit-provenance-entry-tool e)
                                                               :target (efrit-provenance-entry-target e)))
                                             refs))
                           (:dropped . ,dropped)))
          (efrit-publish 'note
                         `((:session-id . ,session-id) (:kind . sources) (:face . shadow)
                           (:text . ,(concat "⌁ sources: "
                                             (if refs (mapconcat #'efrit-provenance-describe refs ", ") "none of this turn")
                                             (if (> dropped 0)
                                                 (format "; %d id%s dropped (not this turn, failed, or unknown)"
                                                         dropped (if (= dropped 1) "" "s"))
                                               "")))))
          (cons refs dropped))))))

(provide 'efrit-provenance)

;;; efrit-provenance.el ends here
