;;; test-followup-G.el --- B9.14, B9.15, B9.5, B9.23 of the adversarial review -*- lexical-binding: t; -*-

;;; Commentary:
;; Regexp guards and line-bounded search (search_content fallback,
;; buffer_scan); get_last_error frames at the signal without
;; debug-on-error; undo directory pruned by age; @ completion cache
;; expiring by time.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-test-sandbox-helpers)
(require 'efrit-tool-introspect)
(require 'efrit-tool-search-content)
(require 'efrit-tool-last-error)
(require 'efrit-tool-undo-edit)
(require 'efrit-agent-mentions)

;;;; B9.14 regexp guards

(ert-deftest test-followup-G-regexp-guard-refuses-the-two-nested-shapes ()
  "A quantified group quantified again, and a quantifier before an
interval, are refused with the pattern in the message; a literal
star before the group close and a plain quantified group pass."
  (dolist (bad '("\\(a*\\)*b" "\\(?:a+\\)+" "a+\\{2,\\}" "x\\(ab*\\)+"))
    (let ((err (should-error (efrit-tool-introspect-check-regexp bad) :type 'user-error)))
      (should (string-search bad (cadr err)))))
  (dolist (ok '("\\(x\\*\\)*" "\\(ab\\)*c" "a*b+" "\\*\\{2\\}" "foo\\|bar"))
    (should (equal ok (efrit-tool-introspect-check-regexp ok))))
  (should-error (efrit-tool-introspect-check-regexp "\\(") :type 'user-error)
  ;; through buffer_scan: the tool answers with the error, no scan
  (with-temp-buffer
    (insert "aaaa\n")
    (let ((r (efrit-tool-buffer-scan `((pattern . "\\(a*\\)*b") (buffer . ,(buffer-name))))))
      (should (eq :json-false (alist-get 'success r)))
      (should (string-search "\\(a*\\)*b" (alist-get 'message (alist-get 'error r))))))
  ;; through the search_content fallback, for a regexp only
  (let ((dir (make-temp-file "efrit-followup-G-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.txt" dir) (insert "aaa \\(a*\\)*b\n"))
          (should-error (efrit-tool-search--elisp-search "\\(a*\\)*b" dir nil 0 10 nil t)
                        :type 'user-error)
          ;; the same text as a literal is quoted, not judged
          (should (= 1 (plist-get (efrit-tool-search--elisp-search "\\(a*\\)*b" dir nil 0 10 nil nil)
                                  :total-matches))))
      (delete-directory dir t))))

(ert-deftest test-followup-G-line-bounded-search-stops-at-the-time-budget ()
  "A slow pattern over one big file returns at the time budget with
the budget warning, instead of after the whole file: the search comes
back to Lisp after every line."
  (let ((dir (make-temp-file "efrit-followup-G-" t))
        (efrit-tool-search-max-seconds 1))
    (unwind-protect
        (progn
          ;; 2^27 backtracking steps per line (measured 30 ms); 600 lines
          (with-temp-file (expand-file-name "slow.txt" dir)
            (dotimes (_ 600) (insert (make-string 27 ?a) "\n")))
          (let* ((t0 (float-time))
                 (result (efrit-tool-search--elisp-search "\\(a\\|aa\\)*c" dir nil 0 10 nil t))
                 (elapsed (- (float-time) t0)))
            (message "line-bounded slow search: %.2fs, warnings %S" elapsed (plist-get result :warnings))
            (should (< elapsed 5))
            (should (cl-some (lambda (w) (string-search "time budget" w))
                             (plist-get result :warnings)))))
      (delete-directory dir t))))

(ert-deftest test-followup-G-search-keeps-cross-line-matches-and-order ()
  "A pattern that can match a newline is searched without the line
bound and matches across lines; a single-line pattern does not.
Forward and backward line-bounded searches find the same matches, an
empty match never repeats, and the search_content fallback reports
each line's matches with their columns."
  (should (efrit-tool-introspect-regexp-spans-lines-p "bar\nbaz"))
  (should (efrit-tool-introspect-regexp-spans-lines-p "bar[^x]*baz"))
  (should (efrit-tool-introspect-regexp-spans-lines-p "a\\s-b"))
  (should-not (efrit-tool-introspect-regexp-spans-lines-p "bar.baz"))
  (with-temp-buffer
    (insert "foo bar\nbaz foo\n\nqux foo")
    (let* ((name (buffer-name))
           (scan (lambda (pattern &optional from-end)
                   (let ((r (efrit-tool-buffer-scan `((pattern . ,pattern) (buffer . ,name)
                                                     (from_end . ,(if from-end t :json-false))))))
                     (should (eq t (alist-get 'success r)))
                     (mapcar (lambda (m) (cons (alist-get 'line m) (alist-get 'column m)))
                             (append (alist-get 'matches (aref (alist-get 'results (alist-get 'result r)) 0)) nil))))))
      (should (equal '((1 . 0) (2 . 4) (4 . 4)) (funcall scan "foo")))
      (should (equal '((4 . 4) (2 . 4) (1 . 0)) (funcall scan "foo" t)))
      (should (equal '((1 . 4)) (funcall scan "bar\nbaz")))
      (should (equal '((1 . 4)) (funcall scan "bar[^x]baz")))
      (should (eq 0 (alist-get 'total_matches
                               (alist-get 'result (efrit-tool-buffer-scan
                                                   `((pattern . "bar.baz") (buffer . ,name)))))))
      ;; "$" once per line, forward and backward
      (should (equal '((1 . 7) (2 . 7) (3 . 0) (4 . 7)) (funcall scan "$")))
      (should (equal '((4 . 7) (3 . 0) (2 . 7) (1 . 7)) (funcall scan "$" t)))))
  (let ((dir (make-temp-file "efrit-followup-G-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "f.txt" dir) (insert "ab ab\nxx\nab\n"))
          (let ((matches (append (plist-get (efrit-tool-search--elisp-search "ab" dir nil 0 10 nil nil)
                                            :matches)
                                 nil)))
            (should (equal '((1 . 1) (1 . 4) (3 . 1))
                           (mapcar (lambda (m) (cons (alist-get 'line m) (alist-get 'column m))) matches))))
          (should (= 1 (plist-get (efrit-tool-search--elisp-search "ab\nxx" dir nil 0 10 nil t)
                                  :total-matches)))
          ;; an empty match on every line, never twice at one spot
          (should (= 3 (plist-get (efrit-tool-search--elisp-search "^" dir nil 0 10 nil t)
                                  :total-matches))))
      (delete-directory dir t))))

;;;; B9.15 get_last_error frames

(defvar test-followup-G--secret "hunter2-not-for-the-model")

(defun test-followup-G--inner (token)
  "Fail with TOKEN's length, never its value."
  (error "inner failed with %d chars" (length token)))

(defun test-followup-G--failing-command ()
  "A command that fails two frames down."
  (interactive)
  (test-followup-G--inner test-followup-G--secret))

(ert-deftest test-followup-G-last-error-frames-at-the-signal-names-only ()
  "An error that escapes a command is recorded with the frames at the
signal (the failing functions, not the command loop), as names only;
`debug-on-error', `debug-ignored-errors' and `debugger' are left alone
and the advice is gone after the mode is off."
  (skip-unless (fboundp 'handler-bind-1))
  (let ((efrit-last-error--ring nil)
        (efrit-last-error--signalled nil)
        (debug-on-error nil)
        (debug-ignored-errors '(user-error))
        (debugger #'debug))
    (efrit-last-error-mode 1)
    (unwind-protect
        (progn
          ;; the command loop's handler, which calls
          ;; `command-error-default-function' and so the recorder
          (condition-case data
              (command-execute #'test-followup-G--failing-command)
            (error (efrit-last-error--record data "" 'test-followup-G--failing-command)))
          (let* ((entry (car efrit-last-error--ring))
                 (frames (plist-get entry :frames)))
            (message "frames: %S" frames)
            (should (member "test-followup-G--inner" frames))
            (should (member "test-followup-G--failing-command" frames))
            (should-not (cl-some (lambda (f) (string-search "hunter2" f)) frames))
            (should (equal "inner failed with 25 chars" (plist-get entry :error))))
          (should-not efrit-last-error--signalled)
          (should-not debug-on-error)
          (should (equal '(user-error) debug-ignored-errors))
          (should (eq #'debug debugger))
          (let ((frames (alist-get 'frames (aref (alist-get 'errors (alist-get 'result (efrit-tool-get-last-error nil))) 0))))
            (should (member "test-followup-G--inner" (append frames nil)))))
      (efrit-last-error-mode -1))
    (should-not (advice-member-p #'efrit-last-error--around-command-execute 'command-execute))
    (should-not (advice-member-p #'efrit-last-error--record 'command-error-default-function))
    (should-not debug-on-error)
    (should (eq #'debug debugger))))

(ert-deftest test-followup-G-last-error-drops-a-stale-capture ()
  "Frames captured for one error are not attached to a different one,
and an error caught inside the command leaves no capture behind."
  (skip-unless (fboundp 'handler-bind-1))
  (let ((efrit-last-error--ring nil)
        (efrit-last-error--signalled nil))
    (efrit-last-error-mode 1)
    (unwind-protect
        (progn
          (efrit-last-error--capture '(error "first"))
          (should efrit-last-error--signalled)
          (efrit-last-error--record '(error "second") "" 'other)
          (should (equal [] (vconcat (plist-get (car efrit-last-error--ring) :frames))))
          (should-not efrit-last-error--signalled)
          ;; caught inside the command: the handler-bind handler never runs
          (command-execute (lambda () (interactive) (ignore-errors (error "caught"))))
          (should-not efrit-last-error--signalled))
      (efrit-last-error-mode -1))))

;;;; B9.5 undo directory pruned by age

(ert-deftest test-followup-G-undo-register-prunes-entries-by-age ()
  "Registering an edit deletes the undo and metadata files of keys
whose files are all older than `efrit-undo-edit-max-age-days'; a key
with one fresh file keeps both; nil keeps everything."
  (let* ((dir (make-temp-file "efrit-followup-G-undo-" t))
         (efrit-undo-edit-dir (expand-file-name "undo" dir))
         (efrit-undo-edit-max-age-days 30)
         (old (time-subtract (current-time) (* 40 24 60 60)))
         (stale (expand-file-name "stale.el" dir))
         (half (expand-file-name "half.el" dir))
         (fresh (expand-file-name "fresh.el" dir))
         (files (lambda (path) (list (efrit-undo-edit--undo-file-for-path path)
                                     (efrit-undo-edit--metadata-file-for-path path)))))
    (unwind-protect
        (progn
          (dolist (path (list stale half fresh))
            (efrit-undo-edit--register-edit path "old" :new-content "new"))
          (dolist (f (funcall files stale)) (set-file-times f old))
          (set-file-times (efrit-undo-edit--metadata-file-for-path half) old)
          ;; an orphan metadata file of a history already undone
          (let ((orphan (expand-file-name "0123456789ab.meta" efrit-undo-edit-dir)))
            (with-temp-file orphan (insert "{}"))
            (set-file-times orphan old)
            (let ((efrit-undo-edit-max-age-days nil))
              (efrit-undo-edit--register-edit fresh "old" :new-content "new")
              (should (cl-every #'file-exists-p (funcall files stale)))
              (should (file-exists-p orphan)))
            (efrit-undo-edit--register-edit fresh "old" :new-content "new")
            (should-not (cl-some #'file-exists-p (funcall files stale)))
            (should-not (file-exists-p orphan)))
          (should (cl-every #'file-exists-p (funcall files half)))
          (should (cl-every #'file-exists-p (funcall files fresh)))
          (should (= 3 (length (efrit-undo-edit--read-versions fresh))))
          (should-not (efrit-undo-edit--read-versions stale))
          ;; a stale history of the edited file itself starts again
          (dolist (f (funcall files fresh)) (set-file-times f old))
          (efrit-undo-edit--register-edit fresh "old" :new-content "new")
          (should (= 1 (length (efrit-undo-edit--read-versions fresh)))))
      (delete-directory dir t))))

;;;; B9.23 @ completion cache

(ert-deftest test-followup-G-mention-file-cache-expires-by-time ()
  "The project file listing is reused within
`efrit-agent-mention-files-cache-seconds' and refreshed after, so a
new file is offered without a root change and without the
`completion-in-region-mode' hook, which no longer exists."
  (let* ((root (file-name-as-directory (make-temp-file "efrit-followup-G-root-" t)))
         (efrit-project-root root)
         (default-directory root)
         (efrit-agent-mention--files-cache nil)
         (efrit-agent-mention-files-cache-seconds 1000))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "one.el" root) (insert "1"))
          (should (equal '("one.el") (efrit-agent-mention--project-files)))
          (with-temp-file (expand-file-name "two.el" root) (insert "2"))
          ;; within the window: the listing is reused
          (should (equal '("one.el") (efrit-agent-mention--project-files)))
          ;; after it: the new file is there
          (setf (efrit-agent-mention--listing-time efrit-agent-mention--files-cache)
                (- (float-time) 2000))
          (should (equal '("one.el" "two.el") (sort (efrit-agent-mention--project-files) #'string<)))
          ;; another root is never served from the cache
          (let* ((other (file-name-as-directory (make-temp-file "efrit-followup-G-other-" t)))
                 (efrit-project-root other)
                 (default-directory other))
            (unwind-protect
                (should-not (efrit-agent-mention--project-files))
              (delete-directory other t))))
      (delete-directory root t)))
  (should-not (memq 'efrit-agent-mention--forget-files completion-in-region-mode-hook))
  (should-not (fboundp 'efrit-agent-mention--forget-files)))

(provide 'test-followup-G)
;;; test-followup-G.el ends here
