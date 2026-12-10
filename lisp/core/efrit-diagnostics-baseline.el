;;; efrit-diagnostics-baseline.el --- New diagnostics after each edit, mechanically -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; "Done" for a code change should mean: no diagnostics that were not
;; there before.  ai-code-interface asks the model to keep a baseline
;; and compare; efrit owns its loop, so it does it itself.
;;
;; Before a write tool touches a file the first time in a turn, the
;; file's Flymake/Flycheck diagnostics are recorded.  After each write
;; the checker gets a moment to run, the diagnostics are read again,
;; and the ones not in the baseline are appended to the tool result:
;;
;;   [new diagnostics in greet.el: 12: error: void-variable nme]
;;
;; The model sees the damage in the same result that reported the
;; edit, and fixes it before saying it is done.  Per turn: the
;; baseline is dropped at the next turn's start
;; (`efrit-diagnostics-baseline-begin-turn').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-tool-get-diagnostics)

(defgroup efrit-diagnostics-baseline nil
  "New diagnostics reported after each edit."
  :group 'efrit)

(defcustom efrit-diagnostics-baseline-enabled t
  "Non-nil appends the new diagnostics of an edited file to the edit's result."
  :type 'boolean
  :group 'efrit-diagnostics-baseline)

(defcustom efrit-diagnostics-baseline-wait 5.0
  "Most seconds given to the checker after an edit before diagnostics are read.
The checker is started at once and the read happens as soon as its
backends have reported, so a buffer without a checker costs nothing
and a fast one costs what it takes.  The ceiling covers a backend that
runs a subprocess: Flymake's elisp byte-compile starts a whole Emacs,
and on a Mac that took longer than the fixed 0.6 s this used to wait
(2026-12-09: the live drive's `nme' typo came back without its note)."
  :type 'number
  :group 'efrit-diagnostics-baseline)

(defconst efrit-diagnostics-baseline-poll 0.1
  "Seconds between looks at whether the checker's backends are still running.")

(declare-function flymake-running-backends "flymake")
(declare-function flycheck-running-p "flycheck")

(defun efrit-diagnostics-baseline--checker-running-p ()
  "Non-nil while a Flymake or Flycheck backend of the current buffer is still running."
  (or (and (bound-and-true-p flymake-mode) (fboundp 'flymake-running-backends)
           (ignore-errors (flymake-running-backends)))
      (and (bound-and-true-p flycheck-mode) (fboundp 'flycheck-running-p)
           (ignore-errors (flycheck-running-p)))))

(defun efrit-diagnostics-baseline--await-checker ()
  "Start the current buffer's checker and wait for its backends, up to the ceiling.
Each poll is an `accept-process-output', which runs the subprocess
sentinels, Flymake's report and the timers whatever the keyboard is
doing; a `sit-for' returns at once while input is pending, and with
the user typing or clicking the polls spun for the whole ceiling
without reading the checker's process once (2026-12-09 live drive,
second run: no note after the 3 s ceiling).  The first poll always
happens, so a backend that reports on a timer rather than a process
gets its moment too.  Returns the seconds waited."
  (when (bound-and-true-p flymake-mode) (ignore-errors (flymake-start)))
  (when (and (bound-and-true-p flycheck-mode) (fboundp 'flycheck-buffer))
    (ignore-errors (flycheck-buffer)))
  (let* ((start (float-time))
         (deadline (+ start efrit-diagnostics-baseline-wait)))
    (accept-process-output nil efrit-diagnostics-baseline-poll)
    (while (and (efrit-diagnostics-baseline--checker-running-p)
                (< (float-time) deadline))
      (accept-process-output nil efrit-diagnostics-baseline-poll))
    (- (float-time) start)))

(defcustom efrit-diagnostics-baseline-max 12
  "Most new diagnostics listed in one result."
  :type 'integer
  :group 'efrit-diagnostics-baseline)

(defconst efrit-diagnostics-baseline-write-tools
  '("edit_file" "create_file" "edit_buffer" "format_file")
  "Tools whose result gets the new-diagnostics note.")

(defvar efrit-diagnostics-baseline--per-turn (make-hash-table :test 'equal)
  "File name -> list of diagnostic keys recorded before the first write this turn.")

(defun efrit-diagnostics-baseline-begin-turn ()
  "Forget the baselines: the next write starts a new comparison."
  (clrhash efrit-diagnostics-baseline--per-turn))

(declare-function efrit-resolve-path-simple "efrit-tool-utils")

(defun efrit-diagnostics-baseline--read (buffer)
  "The diagnostics of BUFFER as a list of (KEY . LINE-TEXT).
KEY ignores the line number (an edit shifts lines; the same message
on a moved line is not new)."
  (when (buffer-live-p buffer)
    (mapcar (lambda (d)
              (cons (format "%s|%s|%s" (alist-get 'source d) (alist-get 'severity d) (alist-get 'message d))
                    (format "%s: %s: %s" (alist-get 'line d) (alist-get 'severity d)
                            (string-trim (or (alist-get 'message d) "")))))
            (append (efrit-tool-get-diagnostics--from-flymake buffer)
                    (efrit-tool-get-diagnostics--from-flycheck buffer)))))

(defun efrit-diagnostics-baseline--file-of (tool input)
  "The file TOOL's INPUT touches, absolute, or nil."
  (let ((path (cond ((hash-table-p input)
                     (or (gethash "path" input) (gethash "file" input) (gethash "file_path" input)))
                    ((stringp input) nil))))
    (cond
     ((and (stringp path) (not (string-empty-p path)))
      (ignore-errors (efrit-resolve-path-simple path)))
     ((and (equal tool "edit_buffer") (hash-table-p input))
      (when-let* ((name (gethash "buffer" input))
                  (buf (get-buffer name)))
        (buffer-file-name buf))))))

(defun efrit-diagnostics-baseline-record (file)
  "Record FILE's diagnostics as this turn's baseline, once, before its first write."
  (when-let* ((buf (or (find-buffer-visiting file)
                       (and (file-exists-p file) (find-file-noselect file)))))
    (let ((key (file-truename file)))
      (unless (gethash key efrit-diagnostics-baseline--per-turn)
        (puthash key (or (mapcar #'car (efrit-diagnostics-baseline--read buf)) '(none))
                 efrit-diagnostics-baseline--per-turn)))))

(defun efrit-diagnostics-baseline-before-tool (tool input)
  "Before TOOL runs on INPUT: take the baseline of the file it will write."
  (when (and efrit-diagnostics-baseline-enabled
             (member tool efrit-diagnostics-baseline-write-tools))
    (condition-case err
        (when-let* ((file (efrit-diagnostics-baseline--file-of tool input)))
          (efrit-diagnostics-baseline-record file))
      (error (when (fboundp 'efrit-log)
               (efrit-log 'warn "diagnostics baseline: %s" (error-message-string err)))))))

(defvar efrit-diagnostics-baseline-last nil
  "What the last note computed, for a report that outlives the log:
\(:file :waited :checker :backends :running :diagnostics :baseline :new).
The debug line says the same, but `*efrit-log*' rolls over in minutes
under a test drive and the line was gone when it was wanted (2026-12-10).")

(declare-function flymake-disabled-backends "flymake")
(declare-function trusted-content-p "files")

(defun efrit-diagnostics-baseline--checker-facts (buf)
  "A plist of BUF's checker: which one, its backends, which are disabled, whether it still runs.
`:trusted' is `trusted-content-p' for BUF on an Emacs that has it
\(30+): Flymake runs its elisp backends only on trusted content and
disables them otherwise, with a message and nothing in the buffer.
Three live drives read \"no diagnostics\" before that was seen
\(2026-12-09/10: a throwaway project is not in `trusted-content')."
  (with-current-buffer buf
    (list :checker (cond ((bound-and-true-p flymake-mode) 'flymake)
                         ((bound-and-true-p flycheck-mode) 'flycheck)
                         (t 'none))
          :backends (cond ((bound-and-true-p flymake-mode)
                           (bound-and-true-p flymake-diagnostic-functions))
                          ((bound-and-true-p flycheck-mode)
                           (bound-and-true-p flycheck-checker)))
          :disabled (and (bound-and-true-p flymake-mode) (fboundp 'flymake-disabled-backends)
                         (ignore-errors (flymake-disabled-backends)))
          :trusted (if (fboundp 'trusted-content-p) (and (trusted-content-p) t) 'n/a)
          :running (efrit-diagnostics-baseline--checker-running-p))))

(defun efrit-diagnostics-baseline-note (file)
  "The diagnostics of FILE not in this turn's baseline, as a note string, or nil.
A file with no baseline (created this turn) compares against nothing."
  (when-let* ((buf (or (find-buffer-visiting file)
                       (and (file-exists-p file) (find-file-noselect file)))))
    (let ((key (file-truename file)))
      (unless (gethash key efrit-diagnostics-baseline--per-turn)
        (puthash key '(none) efrit-diagnostics-baseline--per-turn))
      (progn
        ;; edit_file wrote to disk: a visiting buffer that has no
        ;; unsaved changes of its own must show the new text, or the
        ;; checker judges the old one
        (with-current-buffer buf
          (when (and buffer-file-name (not (buffer-modified-p))
                     (not (verify-visited-file-modtime)))
            (revert-buffer t t t)))
        ;; the checker runs on an idle timer and reports when its
        ;; backends are done: start it now and wait for them
        (let* ((waited (if (> efrit-diagnostics-baseline-wait 0)
                           (with-current-buffer buf
                             (efrit-diagnostics-baseline--await-checker))
                         0))
               (base (gethash key efrit-diagnostics-baseline--per-turn))
               (now (efrit-diagnostics-baseline--read buf))
               (new (cl-remove-if (lambda (d) (member (car d) base)) now))
               (facts (efrit-diagnostics-baseline--checker-facts buf)))
          (setq efrit-diagnostics-baseline-last
                (append (list :file file :waited waited
                              :diagnostics (mapcar #'cdr now) :baseline (remq 'none base)
                              :new (mapcar #'cdr new))
                        facts))
          (when (fboundp 'efrit-log)
            (efrit-log 'debug "diagnostics baseline: %s waited %.1fs; checker %s %S, disabled %S, trusted %S, still running %S, %d diagnostic(s), %d in the baseline, %d new"
                       (file-name-nondirectory file) waited
                       (plist-get facts :checker) (plist-get facts :backends)
                       (plist-get facts :disabled) (plist-get facts :trusted) (plist-get facts :running)
                       (length now) (length (remq 'none base)) (length new)))
          (when new
            (format "\n[new diagnostics in %s since your first edit this turn (%d): %s%s]"
                    (file-name-nondirectory file) (length new)
                    (mapconcat #'cdr (seq-take new efrit-diagnostics-baseline-max) "; ")
                    (if (> (length new) efrit-diagnostics-baseline-max) "; …" ""))))))))

(declare-function flymake-start "flymake")
(declare-function flycheck-buffer "flycheck")

;;; Characters rarely meant in a source file
;;
;; A model that pastes from a rendered page, or escapes badly, leaves
;; a control character, a private-use glyph or U+FFFD in the file.
;; No checker reports them and they survive until something odd
;; breaks.  After a write the file is scanned once; the lines are
;; named in the same result (after superchat's lint, 0.33.0).

(defcustom efrit-diagnostics-baseline-odd-characters t
  "Non-nil names the lines a written file has with control, private-use or replacement characters."
  :type 'boolean
  :group 'efrit-diagnostics-baseline)

(defconst efrit-diagnostics-baseline--odd-characters-regexp
  (rx (any (0 . 8) 11 (14 . 31) 127 (#xE000 . #xF8FF) #xFFFD))
  "A character rarely meant in a file: control (tab, newline and form feed excepted),
DEL, private use, or the replacement character.")

(defun efrit-diagnostics-baseline-odd-characters (file &optional max)
  "Lines of FILE (a path or buffer) with a character rarely meant, at most MAX (3).
Each is (LINE . CODE).  nil when none or FILE is unreadable."
  (let ((buf (cond ((bufferp file) file)
                   ((stringp file) (or (find-buffer-visiting file)
                                       (and (file-readable-p file) (find-file-noselect file))))))
        (found nil) (max (or max 3)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-min))
            (while (and (< (length found) max)
                        (re-search-forward efrit-diagnostics-baseline--odd-characters-regexp nil t))
              (push (cons (line-number-at-pos) (char-before)) found))))))
    (nreverse found)))

(defun efrit-diagnostics-baseline-odd-characters-note (file)
  "The note for FILE's odd characters, or nil."
  (when-let* ((hits (and efrit-diagnostics-baseline-odd-characters
                         (efrit-diagnostics-baseline-odd-characters file))))
    (format "\n[odd characters in %s: %s; a control, private-use or replacement character is rarely meant in a file. Check them.]"
            (file-name-nondirectory (if (bufferp file) (buffer-name file) file))
            (mapconcat (lambda (h) (format "line %d U+%04X" (car h) (cdr h))) hits ", "))))

(defun efrit-diagnostics-baseline-after-tool (tool input result)
  "RESULT of TOOL on INPUT, with the new-diagnostics note when there is one.
Called by the dispatcher for every tool; only the write tools do
anything.  The baseline was taken by `efrit-diagnostics-baseline-before-tool'
before the file's first write this turn.  The odd-characters note
\(`efrit-diagnostics-baseline-odd-characters-note') follows it."
  (if (and (member tool efrit-diagnostics-baseline-write-tools)
           (stringp result)
           (not (string-match-p "\\`\\(?:\n\\)?\\[?Error" result)))
      (condition-case err
          (let* ((file (efrit-diagnostics-baseline--file-of tool input))
                 (diagnostics (and file efrit-diagnostics-baseline-enabled
                                   (efrit-diagnostics-baseline-note file)))
                 (odd (and file (efrit-diagnostics-baseline-odd-characters-note file))))
            (concat result (or diagnostics "") (or odd "")))
        (error (when (fboundp 'efrit-log)
                 (efrit-log 'warn "diagnostics baseline: %s" (error-message-string err)))
               result))
    result))

(provide 'efrit-diagnostics-baseline)

;;; efrit-diagnostics-baseline.el ends here
