;;; test-tool-vcs-write.el --- vcs_stage, vcs_unstage, vcs_commit, vcs_push -*- lexical-binding: t; -*-

;;; Commentary:
;; A temp Git repository per test, and a bare repository as the remote
;; for the push test.  The tests call git only to build the fixture and
;; to read the state back.  The sandbox is on, with its own tables: the
;; grants are the subject.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sandbox)
(require 'efrit-sandbox-store)
(require 'efrit-vcs)
(require 'efrit-tool-vcs-write)
(require 'efrit-do)

(defvar efrit-project-root)

(defun test-vcs-write--git (&rest args)
  "Run git with ARGS in `default-directory'; return its lines, signal on failure."
  (apply #'process-lines "git" args))

(defun test-vcs-write--staged ()
  "The names with staged changes in the repository of `default-directory'."
  (test-vcs-write--git "diff" "--cached" "--name-only"))

(defun test-vcs-write--committed ()
  "The names that the HEAD commit of `default-directory' changed."
  (test-vcs-write--git "diff-tree" "--no-commit-id" "--name-only" "-r" "HEAD"))

(defun test-vcs-write--head (dir)
  "The commit id of HEAD in the repository DIR."
  (let ((default-directory dir))
    (car (test-vcs-write--git "rev-parse" "HEAD"))))

(defun test-vcs-write--error (response)
  "The error message of tool RESPONSE, or the empty string for a success."
  (or (alist-get 'message (alist-get 'error response)) ""))

(defmacro test-vcs-write--with-repo (&rest body)
  "Run BODY in a fresh repository ROOT that is the project.
ROOT has one commit (a.txt, sub/b.txt), an edit to a.txt and an
untracked new.txt.  Reads under ROOT are free; nothing else is
granted and nobody answers a prompt."
  (declare (indent 0))
  `(progn
     (skip-unless (executable-find "git"))
     (let* ((root (file-name-as-directory (file-truename (make-temp-file "efrit-vw-" t))))
            (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-vw-data-" t)))
            (efrit-project-root root)
            (default-directory root)
            (efrit-sandbox-enabled t)
            (efrit-sandbox-default-project-grants '(read))
            (efrit-sandbox-request-function nil)
            (efrit-sandbox--session-grants (make-hash-table :test 'equal))
            (efrit-sandbox--project-grants (make-hash-table :test 'equal))
            (efrit-sandbox--turn-state (make-hash-table :test 'equal))
            (efrit-sandbox-store--loaded (make-hash-table :test 'equal))
            ;; the fixture is under the temporary directory, which the
            ;; expected-request rules would wave through
            (efrit-sandbox-expected-read-roots nil)
            (efrit-sandbox-expected-write-roots nil)
            (efrit-sandbox-expected-shell-commands nil))
       (unwind-protect
           (progn
             (test-vcs-write--git "init" "-q")
             (test-vcs-write--git "config" "user.email" "t@example.invalid")
             (test-vcs-write--git "config" "user.name" "t")
             (test-vcs-write--git "config" "commit.gpgsign" "false")
             (with-temp-file "a.txt" (insert "one\n"))
             (make-directory "sub")
             (with-temp-file "sub/b.txt" (insert "b\n"))
             (test-vcs-write--git "add" ".")
             (test-vcs-write--git "commit" "-q" "-m" "first")
             (with-temp-file "a.txt" (insert "ONE\n"))
             (with-temp-file "new.txt" (insert "n\n"))
             (efrit-sandbox-forget-git-toplevels)
             ,@body)
         (delete-directory root t)
         (delete-directory efrit-data-directory t)))))

(ert-deftest test-vcs-write-stage-and-unstage-use-the-write-grant ()
  "Without the write grant on the repository a stage is denied and the
index stays empty.  With it, vcs_stage and vcs_unstage change the
index and nothing asks.  The handler takes the array as a vector."
  (test-vcs-write--with-repo
    (should-error (efrit-tool-vcs-stage '((files . ("a.txt")))) :type 'efrit-sandbox-denied)
    (should-not (test-vcs-write--staged))
    (efrit-sandbox-grant 'write root 'session)
    (let ((response (efrit-tool-vcs-stage '((files . ("a.txt" "new.txt"))))))
      (message "stage: %S" response)
      (should (eq t (alist-get 'success response)))
      (should (equal ["a.txt" "new.txt"] (alist-get 'staged (alist-get 'result response)))))
    (should (equal '("a.txt" "new.txt") (test-vcs-write--staged)))
    (let ((response (efrit-tool-vcs-unstage '((files . ("new.txt"))))))
      (message "unstage: %S" response)
      (should (equal ["new.txt"] (alist-get 'unstaged (alist-get 'result response)))))
    (should (equal '("a.txt") (test-vcs-write--staged)))
    (let ((input (make-hash-table :test 'equal)))
      (puthash "files" ["new.txt"] input)
      (let ((text (efrit-do--handle-vcs-stage input)))
        (message "handler: %s" text)
        (should (string-match-p "VCS Stage Result" text))
        (should (string-match-p "new\\.txt" text))))
    (should (equal '("a.txt" "new.txt") (test-vcs-write--staged)))))

(ert-deftest test-vcs-write-names-that-do-not-reach-the-index ()
  "A directory is refused: it stands for files that nobody named.  git
reads a name literally, so `*.txt' stages nothing.  A protected path
is denied by the sandbox before git sees it."
  (test-vcs-write--with-repo
    (efrit-sandbox-grant 'write root 'session)
    (let ((response (efrit-tool-vcs-stage '((files . ("sub"))))))
      (message "directory: %S" response)
      (should (eq :json-false (alist-get 'success response)))
      (should (string-match-p "is a directory" (test-vcs-write--error response))))
    (let ((response (efrit-tool-vcs-stage '((files . ("*.txt"))))))
      (message "glob: %S" response)
      (should (eq :json-false (alist-get 'success response))))
    (make-directory ".ssh")
    (with-temp-file ".ssh/config" (insert "Host *\n"))
    (should-error (efrit-tool-vcs-stage '((files . (".ssh/config")))) :type 'efrit-sandbox-denied)
    (should-not (test-vcs-write--staged))))

(ert-deftest test-vcs-write-commit-holds-the-named-files-only ()
  "vcs_commit with files commits those files and leaves other staged
changes staged.  Without files it commits what is staged.  An empty
index and a blank message are errors, and no commit is made."
  (test-vcs-write--with-repo
    (efrit-sandbox-grant 'write root 'session)
    (efrit-tool-vcs-stage '((files . ("new.txt"))))
    (let* ((response (efrit-tool-vcs-commit '((message . "second: a.txt only") (files . ("a.txt")))))
           (result (alist-get 'result response)))
      (message "commit: %S" response)
      (should (eq t (alist-get 'success response)))
      (should (equal (test-vcs-write--head root) (alist-get 'commit result)))
      (should (equal '("a.txt") (test-vcs-write--committed)))
      (should (equal '("second: a.txt only") (test-vcs-write--git "log" "-1" "--format=%s"))))
    (should (equal '("new.txt") (test-vcs-write--staged)))
    (should (eq t (alist-get 'success (efrit-tool-vcs-commit '((message . "third"))))))
    (should (equal '("new.txt") (test-vcs-write--committed)))
    (let ((empty (efrit-tool-vcs-commit '((message . "fourth"))))
          (silent (efrit-tool-vcs-commit '((message . "  ") (files . ("a.txt"))))))
      (message "empty index: %S\nblank message: %S" empty silent)
      (should (string-match-p "nothing is staged" (test-vcs-write--error empty)))
      (should (string-match-p "needs a message" (test-vcs-write--error silent))))
    (should (equal '("third") (test-vcs-write--git "log" "-1" "--format=%s")))))

(ert-deftest test-vcs-write-push-asks-every-time ()
  "vcs_push asks the user at each call, with a write grant and a grant
for every shell command in force.  A yes holds for one push.  A no
leaves the remote as it was.  A branch with no upstream is an error
before any question."
  (test-vcs-write--with-repo
    (let* ((remote (file-name-as-directory (file-truename (make-temp-file "efrit-vw-remote-" t))))
           (asked nil)
           (answer 'once)
           (efrit-sandbox-request-function
            (lambda (request) (push (efrit-sandbox-request-detail request) asked) answer)))
      (unwind-protect
          (progn
            (efrit-sandbox-grant 'write root 'session)
            (efrit-sandbox-grant 'shell t 'session)
            (let ((response (efrit-tool-vcs-push nil)))
              (message "no upstream: %S" response)
              (should (string-match-p "needs an upstream branch" (test-vcs-write--error response))))
            (should-not asked)
            (let ((default-directory remote)) (test-vcs-write--git "init" "-q" "--bare"))
            (test-vcs-write--git "remote" "add" "origin" remote)
            (test-vcs-write--git "push" "-q" "-u" "origin" "HEAD")
            (efrit-tool-vcs-commit '((message . "second") (files . ("a.txt"))))
            (should-not asked)
            (let ((response (efrit-tool-vcs-push nil)))
              (message "push: %S\nasked: %S" response asked)
              (should (eq t (alist-get 'success response)))
              (should (string-prefix-p "origin/" (alist-get 'upstream (alist-get 'result response)))))
            (should (= 1 (length asked)))
            (should (string-match-p "\\`push .* to origin/" (car asked)))
            (should (equal (test-vcs-write--head root) (test-vcs-write--head remote)))
            ;; the yes was for one push
            (should (eq t (alist-get 'success (efrit-tool-vcs-push nil))))
            (should (= 2 (length asked)))
            ;; a no: the new commit stays here
            (efrit-tool-vcs-commit '((message . "third") (files . ("new.txt"))))
            (setq answer nil)
            (should-error (efrit-tool-vcs-push nil) :type 'efrit-sandbox-denied)
            (should (= 3 (length asked)))
            (should-not (equal (test-vcs-write--head root) (test-vcs-write--head remote))))
        (delete-directory remote t)))))

(provide 'test-tool-vcs-write)
;;; test-tool-vcs-write.el ends here
