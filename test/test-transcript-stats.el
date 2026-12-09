;;; test-transcript-stats.el --- the transcript classifier on synthetic transcripts -*- lexical-binding: t; -*-

;;; Commentary:

;; Synthetic transcripts in a temp directory, in the exact shape
;; efrit-transcript writes: the classifier never reads the user's own.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'efrit-transcript-stats)

(defun test-ts--tool (name input)
  "A tool block as efrit-transcript writes it for NAME with INPUT (an alist)."
  (format "\n### tool `%s`\n\n```\n%s\n```\nok in 0.1s:\n\n```\nresult\n```\n" name (json-encode input)))

(defun test-ts--turn (text &rest blocks)
  (apply #'concat (format "\n## 10:00:00 You\n\n%s\n" text) blocks))

(defmacro test-ts--with-transcripts (files &rest body)
  "FILES is a list of (NAME . CONTENT); BODY runs with `dir' bound to their directory."
  (declare (indent 1))
  `(let ((dir (make-temp-file "efrit-ts-" t)))
     (unwind-protect
         (progn
           (dolist (f ,files)
             (with-temp-file (expand-file-name (car f) dir)
               (insert "# efrit session x\n\nStarted now in `/projects/p/`.\n")
               (insert (cdr f))))
           ,@body)
       (delete-directory dir t))))

(ert-deftest test-ts-classify-by-symbols ()
  (should (eq 'lisp-dev (efrit-transcript-stats-classify "(defun foo () 1)")))
  (should (eq 'lisp-dev (efrit-transcript-stats-classify "(cl-letf (((symbol-function 'x) #'ignore)) (x))")))
  (should (eq 'composition (efrit-transcript-stats-classify
                            "(dolist (f (directory-files \"~/p\" t \"\\\\.el$\")) (with-temp-buffer (insert-file-contents f) (when (re-search-forward \"TODO\" nil t) (push f hits))))")))
  ;; a branch on one result is still one tool call's worth; only a loop composes
  (should (eq 'file-op (efrit-transcript-stats-classify "(if (file-exists-p \"x\") (delete-file \"x\") 'none)")))
  ;; requiring a library to look at it is inspection, walking a buffer to read it too
  (should (eq 'inspect (efrit-transcript-stats-classify "(progn (require 'repeat) (list (bound-and-true-p repeat-mode)))")))
  (should (eq 'inspect (efrit-transcript-stats-classify "(with-current-buffer \"a\" (save-excursion (goto-char (point-min)) (buffer-substring (point) (line-end-position))))")))
  (should (eq 'file-op (efrit-transcript-stats-classify "(shell-command-to-string \"git status\")")))
  (should (eq 'file-op (efrit-transcript-stats-classify "(directory-files \"~/p\")")))
  (should (eq 'buffer-edit (efrit-transcript-stats-classify "(with-current-buffer \"a.el\" (goto-char (point-min)) (insert \"x\"))")))
  (should (eq 'ui (efrit-transcript-stats-classify "(switch-to-buffer \"*scratch*\")")))
  (should (eq 'inspect (efrit-transcript-stats-classify "(with-current-buffer \"a.el\" (buffer-string))")))
  (should (eq 'inspect (efrit-transcript-stats-classify "(list emacs-version (featurep 'gnus) (symbol-value 'fill-column))"))))

(ert-deftest test-ts-counts-tools-classes-and-chains ()
  (test-ts--with-transcripts
      (list (cons "2026-12-01-a.md"
                  (concat
                   (test-ts--turn "do one thing" (test-ts--tool "read_file" '((path . "a.txt"))))
                   (test-ts--turn "do many"
                                  (test-ts--tool "search_content" '((pattern . "x")))
                                  (test-ts--tool "read_file" '((path . "b.txt")))
                                  (test-ts--tool "edit_file" '((path . "b.txt") (old_str . "a") (new_str . "b")))
                                  (test-ts--tool "eval_sexp" '((expr . "(buffer-string)"))))
                   (test-ts--turn "no tools at all")))
            (cons "2026-12-02-b.md"
                  (test-ts--turn "lisp"
                                 (test-ts--tool "eval_sexp" '((expr . "(defun f () 1)")))
                                 (test-ts--tool "eval_sexp" '((expr . "(dolist (f (directory-files \".\")) (when (string-suffix-p \".el\" f) (message f)))"))))))
    (let* ((stats (efrit-transcript-stats-collect dir))
           (calls (plist-get stats :calls)))
      (should (= 2 (plist-get stats :files)))
      (should (= 4 (plist-get stats :turns)))
      (should (= 3 (plist-get stats :turns-with-tools)))
      (should (= 3 (cdr (assoc "eval_sexp" calls))))
      (should (= 2 (cdr (assoc "read_file" calls))))
      (should (equal '((composition . 1) (file-op . 0) (buffer-edit . 0) (inspect . 1) (ui . 0) (lisp-dev . 1))
                     (plist-get stats :classes)))
      (should (= 0 (plist-get stats :clipped)))
      ;; per turn: 1 call x1, 2 calls x1, 4 calls x1
      (should (equal '((1 . 1) (2 . 1) (4 . 1)) (plist-get stats :per-turn)))
      (let ((text (efrit-transcript-stats-summary stats)))
        (should (string-match-p "2 transcript(s), 4 turn(s), 3 with tool calls, 7 tool call(s)" text))
        (should (string-match-p "turns with 3 or more calls (composition paid in round trips): 1 of 3" text))
        (should (string-match-p "composition:\n    (dolist" text))))))

(ert-deftest test-ts-clipped-input-is-classified-from-what-is-there ()
  "A long form is cut in the transcript with a note; the JSON no longer
parses, and the classifier still reads the symbols that remain."
  (test-ts--with-transcripts
      (list (cons "2026-12-03-c.md"
                  (test-ts--turn "long"
                                 (format "\n### tool `eval_sexp`\n\n```\n%s\n… 900 more characters\n```\n"
                                         (substring (json-encode `((expr . ,(concat "(dolist (f (directory-files \"x\")) "
                                                                                      (make-string 300 ?a) ")"))))
                                                    0 120)))))
    (let ((stats (efrit-transcript-stats-collect dir)))
      (should (= 1 (plist-get stats :clipped)))
      (should (= 1 (cdr (assq 'composition (plist-get stats :classes))))))))

(ert-deftest test-ts-test-drive-transcripts-are-skipped-and-counted ()
  "A session whose project is under the temporary directory is a test
drive's, not the user's; it is left out and the summary says so."
  (test-ts--with-transcripts
      (list (cons "2026-12-04-real.md" (test-ts--turn "real" (test-ts--tool "read_file" '((path . "a"))))))
    (with-temp-file (expand-file-name "2026-12-04-drive.md" dir)
      (insert (format "# efrit session d\n\nStarted now in `%s`.\n"
                      (file-name-as-directory (expand-file-name "efrit-testdrive-xyz" temporary-file-directory))))
      (insert (test-ts--turn "drive" (test-ts--tool "eval_sexp" '((expr . "(+ 1 1)"))))))
    (let ((stats (efrit-transcript-stats-collect dir)))
      (should (= 1 (plist-get stats :files)))
      (should (= 1 (plist-get stats :drives)))
      (should-not (assoc "eval_sexp" (plist-get stats :calls)))
      (should (string-match-p "1 test-drive transcript(s) skipped" (efrit-transcript-stats-summary stats))))))

(ert-deftest test-ts-empty-directory ()
  (let ((dir (make-temp-file "efrit-ts-" t)))
    (unwind-protect
        (let ((stats (efrit-transcript-stats-collect dir)))
          (should (= 0 (plist-get stats :files)))
          (should (string-match-p "0 transcript(s)" (efrit-transcript-stats-summary stats))))
      (delete-directory dir t))))

(provide 'test-transcript-stats)
;;; test-transcript-stats.el ends here
