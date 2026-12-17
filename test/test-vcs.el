;;; test-vcs.el --- efrit-vcs: version control through VC -*- lexical-binding: t; -*-

;;; Commentary:
;; A temp Git repository per test; no `git' subprocess in the code under
;; test (the tests use git only to build the fixture).

;;; Code:

(require 'ert)
(require 'efrit-vcs)

(defmacro test-vcs--with-repo (&rest body)
  "Run BODY with ROOT bound to a fresh repository with one commit and
uncommitted changes (a.txt edited, new.txt untracked)."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-vcs-" t))))
     (skip-unless (executable-find "git"))
     (unwind-protect
         (let ((default-directory root))
           (call-process "git" nil nil nil "init" "-q")
           (call-process "git" nil nil nil "config" "user.email" "t@example.invalid")
           (call-process "git" nil nil nil "config" "user.name" "t")
           (with-temp-file "a.txt" (insert "one\ntwo\n"))
           (make-directory "sub")
           (with-temp-file "sub/b.txt" (insert "b\n"))
           (call-process "git" nil nil nil "add" ".")
           (call-process "git" nil nil nil "commit" "-q" "-m" "first")
           (with-temp-file "a.txt" (insert "one\nTWO\n"))
           (with-temp-file "new.txt" (insert "n\n"))
           ,@body)
       (delete-directory root t))))

(defun test-vcs--git (directory &rest args)
  "Run git with ARGS in DIRECTORY; return its lines, signal on failure.
The identity and the signing setting go on the command line, so a
commit works in a clone that has no configuration of its own."
  (let ((default-directory (file-name-as-directory directory)))
    (apply #'process-lines "git" "-c" "user.email=t@example.invalid" "-c" "user.name=t"
           "-c" "commit.gpgsign=false" args)))

(defun test-vcs--commit (directory file)
  "Commit a new FILE in the repository DIRECTORY."
  (with-temp-file (expand-file-name file directory) (insert file "\n"))
  (test-vcs--git directory "add" "--" file)
  (test-vcs--git directory "commit" "-q" "-m" (concat "add " file)))

(defmacro test-vcs--with-upstream (&rest body)
  "Run BODY as `test-vcs--with-repo' does, with the branch pushed.
REMOTE is bound to a bare repository; the branch of ROOT tracks its
copy there."
  (declare (indent 0))
  `(test-vcs--with-repo
     (let ((remote (file-name-as-directory (make-temp-file "efrit-vcs-remote-" t))))
       (unwind-protect
           (progn
             (test-vcs--git remote "init" "-q" "--bare")
             (test-vcs--git root "remote" "add" "origin" remote)
             (test-vcs--git root "push" "-q" "-u" "origin" "HEAD")
             ,@body)
         (delete-directory remote t)))))

(defmacro test-vcs--with-warnings (&rest body)
  "Run BODY with WARNED bound to the texts `efrit-log' gets at level warn."
  (declare (indent 0))
  `(let ((warned nil))
     (cl-letf (((symbol-function 'efrit-log)
                (lambda (level fmt &rest args)
                  (when (eq level 'warn) (push (apply #'format fmt args) warned)))))
       ,@body)))

(ert-deftest test-vcs-reads-leave-the-callers-buffer-current ()
  "Each read returns with the caller's buffer current.
`default-directory' is per buffer, so a read that leaves another
buffer current moves the caller's next process to the directory of
that buffer.  `vc-git-print-log' makes the log buffer current, and
`efrit-vcs-log' killed it while it was current: the caller went on in
*Messages*, and a git call of a test ran in the checkout (2026-12-17)."
  (test-vcs--with-repo
    (with-temp-buffer
      (setq default-directory root)
      (let ((caller (current-buffer))
            (file (expand-file-name "a.txt" root))
            (moved nil))
        (pcase-dolist (`(,name . ,read)
                       `((efrit-vcs-log . ,(lambda () (efrit-vcs-log nil 5 nil root)))
                         (efrit-vcs-log-of-a-file . ,(lambda () (efrit-vcs-log (list file) 5 nil root)))
                         (efrit-vcs-annotate . ,(lambda () (efrit-vcs-annotate file nil root)))
                         (efrit-vcs-diff . ,(lambda () (efrit-vcs-diff nil nil nil root)))
                         (efrit-vcs-diff-staged . ,(lambda () (efrit-vcs-diff-staged nil root)))
                         (efrit-vcs-diff-strings . ,(lambda () (efrit-vcs-diff-strings "a\n" "b\n")))
                         (efrit-vcs-status-files . ,(lambda () (efrit-vcs-status-files root)))
                         (efrit-vcs-branch . ,(lambda () (efrit-vcs-branch root)))
                         (efrit-vcs-upstream . ,(lambda () (efrit-vcs-upstream root)))
                         (efrit-vcs-working-revision . ,(lambda () (efrit-vcs-working-revision root)))
                         (efrit-vcs-ahead-behind . ,(lambda () (efrit-vcs-ahead-behind root)))
                         (efrit-vcs-special-state . ,(lambda () (efrit-vcs-special-state root)))
                         (efrit-vcs-stash-list . ,(lambda () (efrit-vcs-stash-list root)))
                         (efrit-vcs-files . ,(lambda () (efrit-vcs-files root)))))
          (funcall read)
          ;; every read runs, so one failure names all the reads that
          ;; move the caller, not the first one
          (unless (and (eq caller (current-buffer)) (equal root default-directory))
            (push (list name (buffer-name) default-directory) moved)
            (set-buffer caller)
            (setq default-directory root)))
        (ert-info ((format "reads that moved the caller (read, buffer after, directory after): %S"
                           (reverse moved)))
          (should-not moved))))))

(ert-deftest test-vcs-ahead-behind-counts-commits-against-the-upstream ()
  "The pair is (AHEAD . BEHIND) from the local refs.  A commit that
another clone pushed counts only after a fetch: a status read does
not contact the remote."
  (test-vcs--with-upstream
    (should (equal '(0 . 0) (efrit-vcs-ahead-behind root)))
    (test-vcs--commit root "local.txt")
    (should (equal '(1 . 0) (efrit-vcs-ahead-behind root)))
    (let ((clone (file-name-as-directory (make-temp-file "efrit-vcs-clone-" t))))
      (unwind-protect
          (progn
            (test-vcs--git clone "clone" "-q" remote ".")
            (test-vcs--commit clone "theirs.txt")
            (test-vcs--git clone "push" "-q" "origin" "HEAD")
            (should (equal '(1 . 0) (efrit-vcs-ahead-behind root)))
            (test-vcs--git root "fetch" "-q")
            (should (equal '(1 . 1) (efrit-vcs-ahead-behind root))))
        (delete-directory clone t)))))

(ert-deftest test-vcs-ahead-counts-each-commit-of-a-merge-once ()
  "A merge commit and the commits it brings count as git counts them:
VC's short log draws a graph, and its lines are not commits."
  (test-vcs--with-upstream
    (let ((branch (efrit-vcs-branch root)))
      (test-vcs--git root "checkout" "-q" "-b" "side")
      (test-vcs--commit root "side.txt")
      (test-vcs--git root "checkout" "-q" branch)
      (test-vcs--commit root "trunk.txt")
      (test-vcs--git root "merge" "-q" "--no-ff" "-m" "merge side" "side")
      (should (equal '("3") (test-vcs--git root "rev-list" "--count" "@{upstream}..HEAD")))
      (should (equal '(3 . 0) (efrit-vcs-ahead-behind root))))))

(ert-deftest test-vcs-ahead-behind-is-unknown-without-an-upstream ()
  "A branch with no upstream has no counts: nil, with no git run to
fail and nothing logged.  The same outside a Git tree."
  (test-vcs--with-repo
    (test-vcs--with-warnings
      (should-not (efrit-vcs-ahead-behind root))
      (should-not (efrit-vcs-ahead-behind temporary-file-directory))
      (should-not warned))))

(ert-deftest test-vcs-ahead-behind-logs-a-git-failure-and-is-unknown ()
  "When git cannot count (the remote-tracking ref is gone), the pair is
nil and the log holds git's own words once."
  (test-vcs--with-upstream
    (test-vcs--git root "update-ref" "-d" (concat "refs/remotes/" (efrit-vcs-upstream root)))
    (test-vcs--with-warnings
      (should-not (efrit-vcs-ahead-behind root))
      (ert-info ((format "warnings: %S" warned))
        (should (= 1 (length warned)))
        (should (string-match-p "ahead and behind are unknown: counting commits against origin/"
                                (car warned)))
        (should (string-match-p "failed (git exit [0-9]+): ." (car warned)))))))

(ert-deftest test-vcs-repo-facts ()
  (test-vcs--with-repo
    (should (eq 'Git (efrit-vcs-backend root)))
    (should (equal (file-truename root) (efrit-vcs-root root)))
    (should (equal (file-truename root) (efrit-vcs-root (expand-file-name "sub" root))))
    (should (member (efrit-vcs-branch root) '("master" "main")))
    (should (= 40 (length (efrit-vcs-working-revision root))))
    (should-not (efrit-vcs-special-state root))
    (should-not (efrit-vcs-upstream root))
    (should-error (efrit-vcs-require temporary-file-directory) :type 'efrit-vcs-error)))

(ert-deftest test-vcs-status-diff-log-annotate-files ()
  (test-vcs--with-repo
    (let ((status (efrit-vcs-status-files root)))
      (should (equal '(("a.txt" edited) ("new.txt" unregistered))
                     (sort status (lambda (x y) (string< (car x) (car y)))))))
    (let ((diff (efrit-vcs-diff nil nil nil root)))
      (should (string-match-p "^-two$" diff))
      (should (string-match-p "^\\+TWO$" diff)))
    (should (string-empty-p (efrit-vcs-diff-staged nil root)))
    (should (string-match-p "first" (efrit-vcs-log nil 5 nil root)))
    (let ((blame (efrit-vcs-annotate (expand-file-name "a.txt" root) nil root)))
      ;; full ids and ISO dates were asked for
      (should (string-match-p "\\`[0-9a-f]\\{40\\} " blame))
      (should (string-match-p "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}T" blame))
      (should (string-match-p "Not Committed Yet" blame)))
    (should (equal '("a.txt" "new.txt" "sub/b.txt") (sort (efrit-vcs-files root) #'string<)))))

(ert-deftest test-vcs-stash-named-and-round-trips ()
  "A checkpoint stash carries the efrit prefix, the id and the
description; apply with pop restores the tree and removes it."
  (test-vcs--with-repo
    ;; a buffer visits the changed file, as in the user's Emacs: after
    ;; the push it must show the clean text, or its next save would
    ;; make the pop fail
    (let* ((visiting (find-file-noselect (expand-file-name "a.txt" root)))
           (ref (efrit-vcs-stash-push "efrit-20260928-abc123" "before the risky edit" root)))
      (should (equal "stash@{0}" ref))
      (should (equal "one\ntwo\n" (with-current-buffer visiting (buffer-string))))
      (should-not (buffer-modified-p visiting))
      (let ((entry (car (efrit-vcs-stash-list root))))
        (should (string-match-p "efrit-checkpoint efrit-20260928-abc123: before the risky edit" (cdr entry))))
      ;; tracked changes stashed; the untracked file stays where it is
      (should (equal '(("new.txt" unregistered)) (efrit-vcs-status-files root)))
      (should (equal ref (efrit-vcs-stash-find "efrit-20260928-abc123" root)))
      ;; a save hook writes the old buffer text back before the pop
      ;; (what the user's Emacs did): the pop must still succeed
      (with-current-buffer visiting
        (goto-char (point-max)) (insert "TWO-again\n") (save-buffer))
      (should (member '("a.txt" edited) (efrit-vcs-status-files root)))
      (efrit-vcs-stash-apply "efrit-20260928-abc123" t root)
      (should (equal "one\nTWO\n" (with-temp-buffer (insert-file-contents (expand-file-name "a.txt" root)) (buffer-string))))
      (should (equal "one\nTWO\n" (with-current-buffer visiting (buffer-string))))
      (kill-buffer visiting)
      (should (= 2 (length (efrit-vcs-status-files root))))
      (should-not (efrit-vcs-stash-list root))
      ;; nothing to stash now that... there is: push again, then drop
      (efrit-vcs-stash-push "efrit-2" "x" root)
      (should (efrit-vcs-stash-drop "efrit-2" root))
      (should-not (efrit-vcs-stash-drop "efrit-2" root))
      ;; a clean tree cannot be checkpointed
      (should-error (efrit-vcs-stash-push "efrit-3" "y" root) :type 'efrit-vcs-error))))

(ert-deftest test-vcs-snapshot-fallback ()
  "Without Git the checkpoint is a file snapshot that restores."
  (let ((root (file-name-as-directory (make-temp-file "efrit-snap-" t))))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "f.txt" root) (insert "v1\n"))
          (should-not (efrit-vcs-git-p root))
          (should-error (efrit-vcs-stash-push "id" "d" root) :type 'efrit-vcs-error)
          ;; not a project either: every file is snapshotted
          (cl-letf (((symbol-function 'efrit-vcs-files) (lambda (&optional _) '("f.txt"))))
            (should (= 1 (efrit-vcs-snapshot-create "id1" root))))
          (with-temp-file (expand-file-name "f.txt" root) (insert "v2\n"))
          (should (= 1 (efrit-vcs-snapshot-restore "id1" root)))
          (should (equal "v1\n" (with-temp-buffer (insert-file-contents (expand-file-name "f.txt" root)) (buffer-string))))
          (should (efrit-vcs-snapshot-delete "id1" root))
          (should-error (efrit-vcs-snapshot-restore "id1" root) :type 'efrit-vcs-error))
      (delete-directory root t))))

(ert-deftest test-vcs-diff-strings ()
  (let ((d (efrit-vcs-diff-strings "a\nb\n" "a\nc\n" "a/x" "b/x")))
    (should (string-match-p "^--- a/x" d))
    (should (string-match-p "^-b$" d))
    (should (string-match-p "^\\+c$" d))
    (should-not (string-match-p "Diff finished" d)))
  (should (string-empty-p (efrit-vcs-diff-strings "same\n" "same\n"))))

(ert-deftest test-vcs-diff-strings-keeps-the-users-diff-command ()
  "The user's `diff-switches' go to the diff program with `-u' added once;
a `git' with (\"diff\" \"--no-index\") then works, and git's own
header lines are not in the result (the mini, 2026-12-10: `git -u a b',
\"unknown option: -u\" recorded as the edit history)."
  (let ((diff-switches '("diff" "--no-index")))
    (should (equal '("diff" "--no-index" "-u") (efrit-vcs--unified-switches))))
  (let ((diff-switches "-U3"))
    (should (equal '("-U3") (efrit-vcs--unified-switches))))
  (let ((diff-switches nil))
    (should (equal '("-u") (efrit-vcs--unified-switches))))
  (should (equal "--- a/x\n+++ b/x\n@@ -1 +1 @@\n-b\n+c"
                 (efrit-vcs--relabel
                  (efrit-vcs--strip-diff-chrome
                   "git diff --no-index -u /tmp/old /tmp/new\ndiff --git a/tmp/old b/tmp/new\nindex 1..2 100644\n--- a/tmp/old\n+++ b/tmp/new\n@@ -1 +1 @@\n-b\n+c\n\nDiff finished.  Thu Dec 10 19:00:00 2026\n")
                  "a/x" "b/x")))
  (skip-unless (executable-find "git"))
  (let ((diff-command "git") (diff-switches '("diff" "--no-index")))
    (let ((d (efrit-vcs-diff-strings "a\nb\n" "a\nc\n" "a/x" "b/x")))
      (should (string-match-p "^--- a/x" d))
      (should (string-match-p "^-b$" d))
      (should (string-match-p "^\\+c$" d))
      (should-not (string-match-p "^diff --git" d))
      (should-not (string-match-p "unknown option" d)))))

(ert-deftest test-vcs-diff-strings-falls-back-when-diff-command-cannot-diff ()
  "A `diff-command' that is no diff program (\"git\" with the default
switches: `git -u -r a b' is a usage error -- one Emacs had exactly
this, 2026-12-10) still yields the diff: plain `diff -u' runs in its
place, the log says so once, and an unchanged text still reads as
no differences."
  (skip-unless (executable-find "git"))
  (let ((diff-command "git") (diff-switches '("-u" "-r"))
        (efrit-vcs--diff-command-warned nil)
        (warned nil))
    (cl-letf (((symbol-function 'efrit-log)
               (lambda (level fmt &rest args)
                 (when (eq level 'warn) (push (apply #'format fmt args) warned)))))
      (let ((d (efrit-vcs-diff-strings "a\nb\n" "a\nc\n" "a/x" "b/x")))
        (should (string-match-p "^--- a/x" d))
        (should (string-match-p "^-b$" d))
        (should (string-match-p "^\\+c$" d)))
      (should (string-empty-p (efrit-vcs-diff-strings "same\n" "same\n")))
      (should (= 1 (length warned)))
      (should (string-match-p "unknown option: -u" (car warned)))
      (should efrit-vcs--diff-command-warned)))
  ;; the verdict helper on the raw shapes
  (should-not (efrit-vcs--diff-failed-p "diff -u a b\n\nDiff finished (no differences).  now\n"))
  (should-not (efrit-vcs--diff-failed-p "diff -u a b\n--- a\n+++ b\n@@ -1 +1 @@\n-x\n+y\n\nDiff finished.  now\n"))
  (should (efrit-vcs--diff-failed-p "git -u a b\nunknown option: -u\nusage: git\n\nDiff finished.  now\n")))

(provide 'test-vcs)
;;; test-vcs.el ends here
