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
;;   composition  a loop or a branch over a file, search, shell or VC
;;                primitive: what a script over the tools could do
;;   file-op      a file, search, shell or VC primitive called once:
;;                what one tool call could do
;;   buffer-edit  inserts, deletes or saves buffer text
;;   ui           shows a buffer, moves point, messages: display work
;;   inspect      everything else: reading state (buffers, variables,
;;                functions, windows, the environment)
;;
;; A form longer than `efrit-transcript-result-max-chars' is clipped
;; in the transcript; it is classified from the part that is there
;; and counted as clipped.  The classes are a heuristic over symbol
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
    load load-file require provide eval-buffer eval-region byte-compile
    ert ert-deftest ert-run-tests-interactively ert-run-tests-batch should should-not should-error
    use-package setq-default custom-set-variables)
  "Symbols that mark a form as Lisp development.")

(defconst efrit-transcript-stats--loop-symbols
  '(dolist dotimes while mapc mapcar mapcan mapconcat cl-loop cl-mapcar cl-mapc cl-remove-if cl-remove-if-not
    cl-find-if cl-some cl-every cl-reduce seq-do seq-map seq-filter seq-remove seq-reduce seq-find seq-some
    maphash cl-dolist named-let)
  "Symbols that iterate.")

(defconst efrit-transcript-stats--branch-symbols
  '(if when unless cond pcase if-let if-let* when-let when-let* and-let* condition-case ignore-errors)
  "Symbols that branch.")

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
    goto-char goto-line recenter delete-other-windows split-window select-window
    message read-string completing-read y-or-n-p)
  "Symbols that show something or move the user.")

;;;; Parsing transcripts

(defun efrit-transcript-stats--tokens (text)
  "Symbol-like tokens in TEXT, as symbols."
  (let ((tokens nil) (start 0))
    (while (string-match "[A-Za-z][A-Za-z0-9+*/<>=!?:_-]*" text start)
      (push (intern (match-string 0 text)) tokens)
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
           (or (funcall has efrit-transcript-stats--loop-symbols)
               (funcall has efrit-transcript-stats--branch-symbols)))
      'composition)
     ((funcall has efrit-transcript-stats--file-op-symbols) 'file-op)
     ((funcall has efrit-transcript-stats--buffer-edit-symbols) 'buffer-edit)
     ((funcall has efrit-transcript-stats--ui-symbols) 'ui)
     (t 'inspect))))

(defconst efrit-transcript-stats-classes '(composition file-op buffer-edit inspect ui lisp-dev)
  "The classes, in report order.")

(defun efrit-transcript-stats--parse-file (file)
  "FILE's calls as a list of (TURN-INDEX TOOL INPUT-TEXT), in order.
TURN-INDEX counts the \"You\" headings; calls before the first are turn 0."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((turn 0) (calls nil))
      (while (re-search-forward "^\\(## [0-9:]+ You\\|### tool `\\([^`\n]+\\)`\\)$" nil t)
        (if (match-beginning 2)
            (let ((tool (match-string 2)))
              ;; the fenced input follows: a run of backticks, the text, the same run
              (when (re-search-forward "^\\(`+\\)\n" nil t)
                (let ((fence (match-string 1)) (start (point)))
                  (when (re-search-forward (concat "^" (regexp-quote fence) "\n") nil t)
                    (push (list turn tool (buffer-substring-no-properties start (match-beginning 0))) calls)))))
          (cl-incf turn)))
      (nreverse calls))))

;;;; Statistics

(defun efrit-transcript-stats-collect (&optional directory)
  "Statistics over the transcripts in DIRECTORY (default the transcript directory).
Returns a plist: :files :turns :calls (alist tool -> count), :classes
\(alist class -> count), :clipped, :examples (alist class -> list of
expression heads), :per-turn (alist calls-in-turn -> number of turns),
:turns-with-tools."
  (let* ((dir (or directory (efrit-transcript-directory)))
         (files (and (file-directory-p dir) (directory-files dir t "\\.md\\'")))
         (calls (make-hash-table :test 'equal))
         (classes (make-hash-table :test 'eq))
         (examples (make-hash-table :test 'eq))
         (per-turn (make-hash-table :test 'eql))
         (turns 0) (clipped 0) (turns-with-tools 0))
    (dolist (file files)
      (let ((rows (efrit-transcript-stats--parse-file file))
            (counts (make-hash-table :test 'eql))
            (last-turn 0))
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
        ;; turns are counted from the headings, whether or not they called tools
        (with-temp-buffer
          (insert-file-contents file)
          (setq turns (+ turns (count-matches "^## [0-9:]+ You$" (point-min) (point-max)))))
        (maphash (lambda (_turn n)
                   (cl-incf turns-with-tools)
                   (puthash n (1+ (gethash n per-turn 0)) per-turn))
                 counts)))
    (let ((to-alist (lambda (h key-less) (let (out) (maphash (lambda (k v) (push (cons k v) out)) h)
                                           (sort out key-less)))))
      (list :files (length files) :turns turns :turns-with-tools turns-with-tools :clipped clipped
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
      (insert (format "efrit transcript stats: %d transcript(s), %d turn(s), %d with tool calls, %d tool call(s)\n\n"
                      (plist-get stats :files) (plist-get stats :turns) (plist-get stats :turns-with-tools) total))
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
