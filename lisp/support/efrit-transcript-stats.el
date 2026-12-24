;;; efrit-transcript-stats.el --- What the model does with its tools, from the transcripts -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.34.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; A design question about the agent interface needs a number, not a
;; guess: of the `eval_sexp' calls the model makes, how many are
;; compositions of what the tools already do (loops and branches over
;; file, search and edit results), and how many are Emacs-internal
;; work no tool covers?  And how often does a turn chain several tool
;; calls, each costing a model round trip?
;;
;; `M-x efrit-transcript-stats' reads every transcript under
;; `efrit-transcript-directory' (Markdown written by efrit-transcript:
;; a "## HH:MM:SS You" heading per turn, a "### tool `NAME`" heading
;; with a fenced JSON input per call), counts the calls per tool, puts
;; each `eval_sexp' form in one class by the symbols it uses, and
;; shows the calls-per-turn histogram.  The summary is copied to the
;; kill ring.  Nothing is sent anywhere.
;;
;; The classes, decided in this order (the first that applies wins):
;;
;;   lisp-dev     defines, advises, hooks, binds keys, stubs with
;;                cl-letf, loads or requires, runs ERT: Lisp development
;;   composition  a loop over a file, search, shell or VC primitive:
;;                what a script over the tools could do
;;   file-op      a file, search, shell or VC primitive without a
;;                loop (a branch on one result included): what one
;;                tool call could do
;;   buffer-edit  inserts, deletes or saves buffer text
;;   ui           shows a buffer or a message, asks the user: display work
;;   inspect      everything else: reading state (buffers, variables,
;;                functions, windows, the environment)
;;
;; A form longer than `efrit-transcript-result-max-chars' is clipped
;; in the transcript; it is classified from the part that is there
;; and counted as clipped.  Transcripts whose project is under the
;; temporary directory are test drives (`efrit-testdrive' makes its
;; project there); they are skipped and counted, so the numbers are
;; the user's own sessions.  The classes are a heuristic over symbol
;; names; the examples in the report are there so the reader can
;; judge how well it fits their transcripts.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'efrit-transcript)

;;;; Symbol tables

(defconst efrit-transcript-stats--lisp-dev-symbols
  '(defun defmacro defvar defcustom defconst defalias defsubst define-minor-mode define-derived-mode
    cl-defun cl-defmacro cl-defmethod cl-defgeneric cl-defstruct cl-letf cl-letf* fset
    advice-add advice-remove add-function remove-function add-hook remove-hook
    define-key global-set-key local-set-key keymap-set keymap-global-set keymap-local-set bind-key
    load load-file eval-buffer eval-region byte-compile
    ert ert-deftest ert-run-tests-interactively ert-run-tests-batch should should-not should-error
    use-package setq-default custom-set-variables)
  "Symbols that mark a form as Lisp development.")

(defconst efrit-transcript-stats--loop-symbols
  '(dolist dotimes while mapc mapcar mapcan mapconcat cl-loop cl-mapcar cl-mapc cl-remove-if cl-remove-if-not
    cl-find-if cl-some cl-every cl-reduce seq-do seq-map seq-filter seq-remove seq-reduce seq-find seq-some
    maphash cl-dolist named-let)
  "Symbols that iterate.")

(defconst efrit-transcript-stats--file-op-symbols
  '(directory-files directory-files-recursively directory-files-and-attributes file-expand-wildcards
    insert-file-contents insert-file-contents-literally find-file-noselect with-temp-file write-region
    append-to-file delete-file rename-file copy-file make-directory delete-directory
    file-exists-p file-readable-p file-directory-p file-attributes file-newer-than-file-p
    re-search-forward re-search-backward search-forward search-backward
    replace-regexp replace-string
    shell-command shell-command-to-string call-process process-lines start-process make-process process-file
    vc-git-root vc-root-dir vc-call vc-diff vc-print-log magit-git-string magit-git-lines
    grep rgrep lgrep xref-find-references xref-find-definitions project-files locate-dominating-file)
  "Symbols a file, search, shell or VC tool covers.")

(defconst efrit-transcript-stats--buffer-edit-symbols
  '(insert insert-before-markers delete-region delete-char erase-buffer replace-match
    save-buffer write-file kill-buffer kill-region kill-line yank indent-region comment-region
    set-buffer-modified-p revert-buffer)
  "Symbols that change buffer text or buffer existence.")

(defconst efrit-transcript-stats--ui-symbols
  '(switch-to-buffer pop-to-buffer display-buffer find-file find-file-other-window
    delete-other-windows split-window select-window
    message read-string completing-read y-or-n-p)
  "Symbols that show something to the user or ask them.
Point motion (`goto-char', `save-excursion') is not here: a read that
walks a buffer is inspection.")

;;;; Parsing transcripts

(defun efrit-transcript-stats--tokens (text)
  "Symbol-like tokens in TEXT that name an existing symbol, as symbols.
The classifier only tests membership in fixed tables, so a token that
is not a symbol yet is dropped rather than interned: the forms are
model output, and interning them would grow the obarray for good."
  (let ((tokens nil) (start 0))
    (while (string-match "[A-Za-z][A-Za-z0-9+*/<>=!?:_-]*" text start)
      (when-let* ((sym (intern-soft (match-string 0 text))))
        (push sym tokens))
      (setq start (match-end 0)))
    (nreverse tokens)))

(defun efrit-transcript-stats--expr (json-text)
  "The `expr' of an eval_sexp input JSON-TEXT: (EXPR . CLIPPED-P).
A clipped input is not valid JSON; the expression is recovered from
the text after the key, with JSON escapes undone where they are whole."
  (condition-case nil
      (let ((obj (json-parse-string json-text :object-type 'alist)))
        (cons (or (alist-get 'expr obj) "") nil))
    (error
     (if (string-match "\"expr\"\\s-*:\\s-*\"" json-text)
         (let ((raw (substring json-text (match-end 0))))
           (setq raw (replace-regexp-in-string "\\\\n" "\n" raw t t))
           (setq raw (replace-regexp-in-string "\\\\\"" "\"" raw t t))
           (cons raw t))
       (cons json-text t)))))

(defun efrit-transcript-stats-classify (expr)
  "The class of eval_sexp form EXPR (a string), a symbol; see the Commentary."
  (let* ((tokens (efrit-transcript-stats--tokens expr))
         (has (lambda (set) (cl-some (lambda (s) (memq s set)) tokens))))
    (cond
     ((funcall has efrit-transcript-stats--lisp-dev-symbols) 'lisp-dev)
     ((and (funcall has efrit-transcript-stats--file-op-symbols)
           (funcall has efrit-transcript-stats--loop-symbols))
      'composition)
     ((funcall has efrit-transcript-stats--file-op-symbols) 'file-op)
     ((funcall has efrit-transcript-stats--buffer-edit-symbols) 'buffer-edit)
     ((funcall has efrit-transcript-stats--ui-symbols) 'ui)
     (t 'inspect))))

(defconst efrit-transcript-stats-classes '(composition file-op buffer-edit inspect ui lisp-dev)
  "The classes, in report order.")

(defun efrit-transcript-stats--test-drive-p (file)
  "Non-nil when FILE's session ran in a project under the temporary directory.
That is where `efrit-testdrive' and `efrit-live' make theirs; the
header line efrit-transcript writes names the project."
  (with-temp-buffer
    (insert-file-contents file nil 0 2000)
    (goto-char (point-min))
    (when (re-search-forward "^Started .* in `\\([^`\n]+\\)`\\.$" nil t)
      (let ((root (file-name-as-directory (expand-file-name (match-string 1))))
            (tmp (file-name-as-directory (expand-file-name temporary-file-directory))))
        (string-prefix-p tmp root)))))

(defun efrit-transcript-stats--parse-file (file)
  "FILE's turns and calls: (TURNS . CALLS).
CALLS is a list of (TURN-INDEX TOOL INPUT-TEXT), in order; TURN-INDEX
counts the \"You\" headings and calls before the first are turn 0.
Headings count only at the top level: a tool result, a pasted
transcript or the model's prose can carry `## 10:00:00 You' and
`### tool' lines inside a fence, and those are text, not structure.
A fence is a line of three or more backticks (an info string may
follow); it closes at the next line that is a run at least as long and
nothing else."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((turn 0) (calls nil) (pending-tool nil))
      (while (not (eobp))
        (cond
         ((looking-at "^\\(`\\{3,\\}\\)[^`\n]*$")
          (let ((fence (match-string 1))
                (start (progn (forward-line 1) (point))))
            (if (re-search-forward (format "^%s`*[ \t]*$" fence) nil t)
                (progn
                  ;; the first fence after a tool heading is its input
                  (when pending-tool
                    (push (list turn pending-tool
                                (buffer-substring-no-properties start (match-beginning 0)))
                          calls)
                    (setq pending-tool nil))
                  (forward-line 1))
              ;; an unclosed fence runs to the end of the file
              (goto-char (point-max)))))
         ((looking-at "^## [0-9:]+ You$")
          (cl-incf turn)
          (setq pending-tool nil)
          (forward-line 1))
         ((looking-at "^### tool `\\([^`\n]+\\)`$")
          (setq pending-tool (match-string 1))
          (forward-line 1))
         (t (forward-line 1))))
      (cons turn (nreverse calls)))))

;;;; Statistics

(defun efrit-transcript-stats-collect (&optional directory)
  "Statistics over the transcripts in DIRECTORY (default the transcript directory).
Returns a plist: :files :drives (test-drive transcripts skipped) :turns
:calls (alist tool -> count), :classes
\(alist class -> count), :clipped, :examples (alist class -> list of
expression heads), :per-turn (alist calls-in-turn -> number of turns),
:turns-with-tools."
  (let* ((dir (or directory (efrit-transcript-directory)))
         (all (and (file-directory-p dir) (directory-files dir t "\\.md\\'")))
         (files (cl-remove-if #'efrit-transcript-stats--test-drive-p all))
         (calls (make-hash-table :test 'equal))
         (classes (make-hash-table :test 'eq))
         (examples (make-hash-table :test 'eq))
         (per-turn (make-hash-table :test 'eql))
         (turns 0) (clipped 0) (turns-with-tools 0))
    (dolist (file files)
      (let* ((parsed (efrit-transcript-stats--parse-file file))
             (rows (cdr parsed))
             (counts (make-hash-table :test 'eql))
             (last-turn 0))
        ;; turns are counted from the headings, whether or not they called tools
        (setq turns (+ turns (car parsed)))
        (dolist (row rows)
          (pcase-let ((`(,turn ,tool ,input) row))
            (setq last-turn (max last-turn turn))
            (puthash tool (1+ (gethash tool calls 0)) calls)
            (puthash turn (1+ (gethash turn counts 0)) counts)
            (when (equal tool "eval_sexp")
              (pcase-let* ((`(,expr . ,was-clipped) (efrit-transcript-stats--expr input))
                           (class (efrit-transcript-stats-classify expr)))
                (when was-clipped (cl-incf clipped))
                (puthash class (1+ (gethash class classes 0)) classes)
                (when (< (length (gethash class examples)) 5)
                  (push (truncate-string-to-width (replace-regexp-in-string "[ \t\n]+" " " (string-trim expr)) 110 nil nil "…")
                        (gethash class examples)))))))
        (maphash (lambda (_turn n)
                   (cl-incf turns-with-tools)
                   (puthash n (1+ (gethash n per-turn 0)) per-turn))
                 counts)))
    (let ((to-alist (lambda (h key-less) (let (out) (maphash (lambda (k v) (push (cons k v) out)) h)
                                           (sort out key-less)))))
      (list :files (length files) :drives (- (length all) (length files))
            :turns turns :turns-with-tools turns-with-tools :clipped clipped
            :calls (funcall to-alist calls (lambda (a b) (> (cdr a) (cdr b))))
            :classes (mapcar (lambda (c) (cons c (gethash c classes 0))) efrit-transcript-stats-classes)
            :examples (mapcar (lambda (c) (cons c (reverse (gethash c examples)))) efrit-transcript-stats-classes)
            :per-turn (funcall to-alist per-turn (lambda (a b) (< (car a) (car b))))))))

(defun efrit-transcript-stats-summary (stats)
  "STATS (from `efrit-transcript-stats-collect') as the text a reader pastes."
  (let* ((total (apply #'+ (mapcar #'cdr (plist-get stats :calls))))
         (evals (or (cdr (assoc "eval_sexp" (plist-get stats :calls))) 0))
         (pct (lambda (n d) (if (> d 0) (format "%3d%%" (round (* 100.0 (/ (float n) d)))) "  -%"))))
    (with-temp-buffer
      (insert (format "efrit transcript stats: %d transcript(s), %d turn(s), %d with tool calls, %d tool call(s)%s\n\n"
                      (plist-get stats :files) (plist-get stats :turns) (plist-get stats :turns-with-tools) total
                      (let ((d (or (plist-get stats :drives) 0)))
                        (if (> d 0) (format " (%d test-drive transcript(s) skipped)" d) ""))))
      (insert "Tool calls by tool:\n")
      (dolist (c (plist-get stats :calls))
        (insert (format "  %5d %s %s\n" (cdr c) (funcall pct (cdr c) total) (car c))))
      (insert (format "\neval_sexp forms by class (%d, %d clipped in the transcript):\n" evals (plist-get stats :clipped)))
      (dolist (c (plist-get stats :classes))
        (insert (format "  %5d %s %s\n" (cdr c) (funcall pct (cdr c) evals) (car c))))
      (insert "\nTool calls per turn (turns that called any tool):\n")
      (dolist (c (plist-get stats :per-turn))
        (insert (format "  %3d call%s: %d turn%s\n" (car c) (if (= (car c) 1) " " "s") (cdr c) (if (= (cdr c) 1) "" "s"))))
      (let ((chained (apply #'+ (mapcar (lambda (c) (if (>= (car c) 3) (cdr c) 0)) (plist-get stats :per-turn)))))
        (insert (format "  turns with 3 or more calls (composition paid in round trips): %d of %d\n"
                        chained (plist-get stats :turns-with-tools))))
      (insert "\nExamples per class (first 110 characters):\n")
      (dolist (c (plist-get stats :examples))
        (when (cdr c)
          (insert (format "  %s:\n" (car c)))
          (dolist (e (cdr c)) (insert (format "    %s\n" e)))))
      (buffer-string))))

;;;###autoload
(defun efrit-transcript-stats (&optional directory)
  "Report what the model did with its tools, from the transcripts in DIRECTORY.
Interactively the transcript directory; with a prefix argument, ask
for one.  Shows the report and copies it to the kill ring."
  (interactive (list (and current-prefix-arg
                          (read-directory-name "Transcripts: " (efrit-transcript-directory)))))
  (let ((text (efrit-transcript-stats-summary (efrit-transcript-stats-collect directory))))
    (with-current-buffer (get-buffer-create "*efrit-transcript-stats*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (goto-char (point-min))
        (special-mode)))
    (kill-new text)
    (pop-to-buffer "*efrit-transcript-stats*")
    (message "efrit transcript stats copied to the kill ring")
    text))

(provide 'efrit-transcript-stats)

;;; efrit-transcript-stats.el ends here
