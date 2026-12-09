;;; efrit-guard.el --- A turn going round, and its one redirect -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; A turn that goes round spends calls without getting closer: the
;; same file changed again and again, the same failure coming back.
;; This file counts those signals over a turn's tool calls and, when
;; they hold, writes the one redirect the turn gets: the turn's own
;; counts and a line to change the approach.  It never stops a turn.
;;
;; What efrit had before: `efrit-loop-stall-rounds' (rounds with no
;; tool call and no new text) and the circuit breaker (identical
;; calls, per-target budgets, the same error text N times in a row).
;; Neither saw "the same failure, worded a little differently, for
;; the fifth time" or "this file edited four times in one turn".
;; The signals and the thresholds follow superchat's guard, which
;; follows Microsoft's TokenEconomizer loop guard (0.33.0).
;;
;; The counts are also the facts a look-back reads
;; (`efrit-guard-digest', efrit-loop's round limit): calls per tool
;; and how many failed, the files changed most, the calls made more
;; than once, the last failures.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-log)
(require 'efrit-events)

(defgroup efrit-guard nil
  "Noticing a turn that goes round."
  :group 'efrit)

(defcustom efrit-guard-enabled t
  "Non-nil tells the model once, per turn, when its calls look like going round."
  :type 'boolean
  :group 'efrit-guard)

(defcustom efrit-guard-min-calls 18
  "Tool calls a turn makes before the guard looks: a loop needs time to form."
  :type 'integer
  :group 'efrit-guard)

(defcustom efrit-guard-churn 4
  "Changes to one file that, past `efrit-guard-min-calls', mean going round."
  :type 'integer
  :group 'efrit-guard)

(defcustom efrit-guard-errors 8
  "Failed calls that, past `efrit-guard-min-calls', mean going round."
  :type 'integer
  :group 'efrit-guard)

(defconst efrit-guard-edit-tools
  '("edit_file" "edit_buffer" "create_file" "format_file")
  "Tools whose target counts as a file changed.")

(defconst efrit-guard--target-keys '("path" "file" "buffer" "command" "url" "expr" "pattern" "symbol")
  "Input keys that name what a call acts on, first match wins.")

(defconst efrit-guard--failures-kept 5
  "How many of the latest failures the digest names.")

(cl-defstruct (efrit-guard-record (:constructor efrit-guard-record-create) (:copier nil))
  (calls 0)        ; tool calls this turn
  (errors 0)       ; of them, failed
  (repeats 0)      ; failures whose signature was seen before this turn
  (seen nil)       ; failure signatures seen
  (files nil)      ; alist FILE -> edits
  (tools nil)      ; alist TOOL -> (CALLS . FAILED)
  (same nil)       ; alist "TOOL TARGET" -> calls
  (failures nil)   ; latest failures first: "TOOL: first line"
  (redirected nil) ; the one redirect was given
  (pending nil))   ; the redirect text while it rides in the system prompt

(defvar efrit-guard--records (make-hash-table :test 'equal)
  "Session id -> `efrit-guard-record' for the current turn.")

(defun efrit-guard-reset (session-id)
  "Forget SESSION-ID's record: a turn begins, or the session is gone."
  (remhash session-id efrit-guard--records))

(add-hook 'efrit-session-forget-functions #'efrit-guard-reset)

(defun efrit-guard-record (session-id)
  "SESSION-ID's record for this turn, created."
  (or (gethash session-id efrit-guard--records)
      (puthash session-id (efrit-guard-record-create) efrit-guard--records)))

;;;; Reading a call

(defun efrit-guard--input-get (input key)
  "KEY of INPUT (a hash table or an alist), or nil."
  (cond ((hash-table-p input) (gethash key input))
        ((listp input) (or (cdr (assoc key input)) (cdr (assq (intern key) input))))))

(defun efrit-guard--target (input)
  "What a call with INPUT acts on: the first of `efrit-guard--target-keys' present, as text."
  (cl-some (lambda (k)
             (let ((v (efrit-guard--input-get input k)))
               (and v (truncate-string-to-width
                       (car (split-string (format "%s" v) "\n")) 80 nil nil "…"))))
           efrit-guard--target-keys))

(declare-function efrit-tool--get-project-root "efrit-tool-utils")

(defun efrit-guard--file (tool input)
  "The file (or buffer) TOOL with INPUT changes, or nil when TOOL is not an edit.
A path is expanded against the project root, as the tools expand it,
so \"a.el\" and \"/project/a.el\" count as one file."
  (when (member tool efrit-guard-edit-tools)
    (let ((path (or (efrit-guard--input-get input "path")
                    (efrit-guard--input-get input "file")))
          (buffer (efrit-guard--input-get input "buffer")))
      (cond
       (path (expand-file-name (format "%s" path)
                               (and (fboundp 'efrit-tool--get-project-root)
                                    (ignore-errors (efrit-tool--get-project-root)))))
       (buffer (format "%s" buffer))))))

(defconst efrit-guard--signature-noise
  (concat "0x[0-9a-fA-F]+"                                 ; hex
          "\\|[^ \t\"'(:]+\\.[A-Za-z0-9_]+:[0-9]+\\(?::[0-9]+\\)?"   ; FILE.ext:LINE[:COL]
          "\\|\\(?:line\\|column\\|col\\|at\\|:\\)[ \t]*[0-9]+\\(?::[0-9]+\\)?"  ; positions: line 12, :40, at 7:3
          "\\|[^ \t\"'(]*/[^ \t\"')]*")                    ; path tokens
  "What `efrit-guard-signature' takes out of a failure line.
Positions and paths differ between two attempts at the same fix;
other numbers are kept, so \"expected 3, got 4\" and \"expected 3,
got 5\" stay two failures (0.33.2; until then every digit went, and
one exit code read as any other).")

(defun efrit-guard-signature (text)
  "The first line of TEXT that names a failure, else its first line, with
line and column positions, hex and paths taken out, so that two calls
failing the same way match even when a line number or a file name
differs; other numbers (an exit status, a count) stay."
  (let* ((lines (split-string (or text "") "\n" t "[ \t]+"))
         (line (or (seq-find (lambda (l) (string-match-p "[Ee]rror\\|FAIL\\|[Ff]ailed\\|exit status\\|[Dd]enied\\|void-\\|wrong-type" l))
                             lines)
                   (car lines) "")))
    (string-trim
     (replace-regexp-in-string
      "[ \t]+" " "
      (replace-regexp-in-string efrit-guard--signature-noise "" line)))))

(defconst efrit-guard--nonzero-exit-regexp "^\\[Exit: \\([1-9][0-9]*\\)\\]"
  "A program that ran and exited non-zero, as run_program reports it.")

(defun efrit-guard--failed-p (text failed)
  "Non-nil when a call failed: FAILED (the result's status) or TEXT reports a non-zero exit.
The tool ran, so its result is ok; the program did not do what was
asked, so for the loop detector it is a failure (2026-12-09 live
drive: `false' three times was three successes to the guard)."
  (or failed
      (and (stringp text) (string-match-p efrit-guard--nonzero-exit-regexp text) t)))

(defun efrit-guard-note-call (session-id tool input text failed)
  "Count one call of TOOL with INPUT for SESSION-ID; TEXT is its result, FAILED whether it failed.
A result whose text reports a non-zero exit status counts as failed
too, see `efrit-guard--failed-p'.  Returns the record."
  (let* ((rec (efrit-guard-record session-id))
         (failed (efrit-guard--failed-p text failed))
         (target (efrit-guard--target input))
         (file (efrit-guard--file tool input))
         (cell (or (assoc tool (efrit-guard-record-tools rec))
                   (car (push (cons tool (cons 0 0)) (efrit-guard-record-tools rec))))))
    (cl-incf (efrit-guard-record-calls rec))
    (cl-incf (cadr cell))
    (cl-incf (alist-get (if target (format "%s %s" tool target) tool)
                        (efrit-guard-record-same rec) 0 nil #'equal))
    (when file
      (cl-incf (alist-get file (efrit-guard-record-files rec) 0 nil #'equal)))
    (when failed
      (cl-incf (efrit-guard-record-errors rec))
      (cl-incf (cddr cell))
      (let ((sig (efrit-guard-signature text)))
        (if (member sig (efrit-guard-record-seen rec))
            (cl-incf (efrit-guard-record-repeats rec))
          (push sig (efrit-guard-record-seen rec))))
      (push (format "%s: %s" tool
                    (truncate-string-to-width (car (split-string (or text "") "\n" t)) 120 nil nil "…"))
            (efrit-guard-record-failures rec))
      (when (> (length (efrit-guard-record-failures rec)) efrit-guard--failures-kept)
        (setf (efrit-guard-record-failures rec)
              (seq-take (efrit-guard-record-failures rec) efrit-guard--failures-kept))))
    rec))

;;;; Signals

(defun efrit-guard-signals (session-id)
  "The signals of SESSION-ID's turn: a plist of :calls, :errors (failed
calls), :repeats (failures that repeat an earlier one), :churn (the
most changes to one file) and :file (that file)."
  (let* ((rec (efrit-guard-record session-id))
         (top (car (sort (copy-sequence (efrit-guard-record-files rec))
                         (lambda (a b) (> (cdr a) (cdr b)))))))
    (list :calls (efrit-guard-record-calls rec)
          :errors (efrit-guard-record-errors rec)
          :repeats (efrit-guard-record-repeats rec)
          :churn (or (cdr top) 0) :file (car top))))

(defun efrit-guard-going-round-p (signals)
  "Non-nil when SIGNALS, of `efrit-guard-signals', show a turn going round."
  (and (>= (plist-get signals :calls) efrit-guard-min-calls)
       (or (>= (plist-get signals :repeats) 1)
           (>= (plist-get signals :errors) efrit-guard-errors)
           (>= (plist-get signals :churn) efrit-guard-churn))))

(defun efrit-guard-counts (signals)
  "SIGNALS as one line a person and a model can read."
  (string-join
   (delq nil (list (format "%d calls" (plist-get signals :calls))
                   (and (> (plist-get signals :churn) 1)
                        (format "%s changed %d times"
                                (file-name-nondirectory (directory-file-name (plist-get signals :file)))
                                (plist-get signals :churn)))
                   (and (> (plist-get signals :errors) 0)
                        (format "%d failed, %d of them the same failure again"
                                (plist-get signals :errors) (plist-get signals :repeats)))))
   "; "))

(defun efrit-guard-redirect-text (signals)
  "The text a turn going round gets once, from its SIGNALS."
  (format "Process check, counted from this turn's tool calls: %s. That looks like going round. Do not stop: say in one line why the approach is not working, then try a materially different one: read again what the failing check expects, consider another cause or another file, and test the new idea before changing files again."
          (efrit-guard-counts signals)))

(defun efrit-guard-check (session-id)
  "After a tool round of SESSION-ID: arm the one redirect when the turn is going round.
Returns the redirect text when it was armed now, else nil.  The text
goes into the system prompt of the requests until the next tool round
\(`efrit-guard-prompt-section'), not into a user message: a text block
there would read as the user's words to the reviewer and to the
answer-first guard.  One cache miss, once a turn.  Publishes a `note'
and a `guard-redirect' event."
  (when efrit-guard-enabled
    (let ((rec (efrit-guard-record session-id)))
      ;; the previous round's redirect was delivered: take it down
      (setf (efrit-guard-record-pending rec) nil)
      (unless (efrit-guard-record-redirected rec)
        (let ((signals (efrit-guard-signals session-id)))
          (when (efrit-guard-going-round-p signals)
            (let ((counts (efrit-guard-counts signals))
                  (text (efrit-guard-redirect-text signals)))
              (setf (efrit-guard-record-redirected rec) t
                    (efrit-guard-record-pending rec) text)
              (efrit-log 'info "guard %s: going round (%s); told once" session-id counts)
              (efrit-publish 'guard-redirect `((:session-id . ,session-id) (:counts . ,counts)))
              (efrit-publish 'note `((:session-id . ,session-id) (:kind . guard) (:face . warning)
                                     (:text . ,(format "⟲ going round: %s; told the model once to change the approach" counts))))
              text)))))))

(defun efrit-guard-prompt-section (session-id)
  "The system-prompt section carrying SESSION-ID's armed redirect, or nil.
Present from the tool round that armed it to the next one."
  (when-let* ((rec (and session-id (gethash session-id efrit-guard--records)))
              (text (efrit-guard-record-pending rec)))
    (concat "\n\nPROCESS CHECK:\n" text "\n")))

;;;; The digest: facts for a look-back

(defun efrit-guard-digest (session-id)
  "Facts of SESSION-ID's turn, counted: how many calls each tool had and how
many failed, the files changed most, the calls made more than once, the
last failures.  Lines of text; \"No tool calls.\" when none."
  (let* ((rec (efrit-guard-record session-id))
         (tools (reverse (efrit-guard-record-tools rec)))
         (files (efrit-guard-record-files rec))
         (same (efrit-guard-record-same rec))
         (failures (efrit-guard-record-failures rec)))
    (cl-flet ((top (alist n) (seq-take (sort (copy-sequence alist) (lambda (a b) (> (cdr a) (cdr b)))) n)))
      (string-join
       (delq nil
             (list (if tools
                       (concat "Calls: "
                               (mapconcat (pcase-lambda (`(,name ,n . ,bad))
                                            (if (> bad 0) (format "%s %d (%d failed)" name n bad)
                                              (format "%s %d" name n)))
                                          tools ", ")
                               ".")
                     "No tool calls.")
                   (and files (concat "Files changed: "
                                      (mapconcat (lambda (f) (format "%s %d time%s" (car f) (cdr f) (if (= 1 (cdr f)) "" "s")))
                                                 (top files 5) ", ")
                                      "."))
                   (when-let* ((again (seq-filter (lambda (c) (> (cdr c) 1)) same)))
                     (concat "Same call made more than once: "
                             (mapconcat (lambda (c) (format "%s, %d times" (car c) (cdr c))) (top again 3) "; ")
                             "."))
                   (and failures (concat "Last failures:\n  " (string-join (reverse failures) "\n  ")))))
       "\n"))))

(provide 'efrit-guard)

;;; efrit-guard.el ends here
