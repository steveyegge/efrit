;;; efrit-vcs.el --- Version control through VC, never a git subprocess -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, vc

;;; Commentary:

;; Everything efrit needs from version control, in one place, done
;; through Emacs's VC layer (and `project' for file lists).  No caller
;; runs `git' itself: VC already knows how to talk to the backend, on
;; the local host or over TRAMP, with the user's settings
;; (`vc-git-program', switches, coding systems), and it keeps VC's own
;; state (`vc-dir', mode lines) in sync after a stash.  Reinventing
;; that with `call-process "git"' was wrong (tzz, 2026-09-28).
;;
;; The API is backend-neutral where VC is: root, state, files, diff,
;; log, annotate.  Stashes are Git-only; `efrit-vcs-stash-*' fall back
;; to a file snapshot under .efrit/checkpoints/ elsewhere, so
;; `checkpoint' works on any tree.
;;
;; Asynchronous VC operations (log, annotate) are awaited here, so
;; callers get strings.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'vc)
(require 'vc-dir)
(require 'project)
(require 'diff)
(require 'efrit-log)

(declare-function vc-git-root "vc-git")
(declare-function vc-git-stash "vc-git")
(declare-function vc-git-stash-apply "vc-git")
(declare-function vc-git-stash-pop "vc-git")
(declare-function vc-git-stash-delete "vc-git")
(declare-function vc-git--run-command-string "vc-git")
(declare-function vc-git-command "vc-git")
(declare-function vc-git--symbolic-ref "vc-git")
(declare-function vc-git--git-path "vc-git")
(declare-function magit-status-setup-buffer "magit-status")
(declare-function magit-diff-working-tree "magit-diff")
(declare-function magit-diff-staged "magit-diff")

(defgroup efrit-vcs nil
  "Version control access for efrit's tools."
  :group 'efrit)

(defcustom efrit-vcs-async-timeout 45
  "Seconds to wait for an asynchronous VC command (log, annotate)."
  :type 'integer
  :group 'efrit-vcs)

(define-error 'efrit-vcs-error "Version control error")

;;;; Repository

(defun efrit-vcs-backend (&optional dir)
  "The VC backend responsible for DIR (default `default-directory'), or nil."
  (let ((dir (or dir default-directory)))
    (and (file-directory-p dir)
         (ignore-errors (vc-responsible-backend dir)))))

(defun efrit-vcs-root (&optional dir)
  "The work tree root DIR is in, as a directory name, or nil."
  (let* ((dir (or dir default-directory))
         (backend (efrit-vcs-backend dir))
         (root (and backend (ignore-errors (vc-call-backend backend 'root dir)))))
    (and root (file-name-as-directory (expand-file-name root)))))

(defun efrit-vcs-git-p (&optional dir)
  "Non-nil when DIR is in a Git work tree."
  (eq (efrit-vcs-backend dir) 'Git))

(defun efrit-vcs-require (&optional dir)
  "The (BACKEND . ROOT) of DIR, or signal `efrit-vcs-error'."
  (let* ((dir (or dir default-directory))
         (backend (efrit-vcs-backend dir))
         (root (and backend (efrit-vcs-root dir))))
    (unless root
      (signal 'efrit-vcs-error
              (list (format "%s is not inside a version-controlled tree"
                            (abbreviate-file-name dir)))))
    (cons backend root)))

;;;; Status

(declare-function vc-dir-status-files "vc" (directory &optional files backend))

(defun efrit-vcs--dir-status-files (directory backend)
  "The (FILE STATE EXTRA) entries of BACKEND's `dir-status-files' for DIRECTORY.
`vc-dir-status-files' does this from Emacs 31; before it the
asynchronous backend call is driven here the same way: the update
function collects entries until the backend says there are no more."
  (if (fboundp 'vc-dir-status-files)
      (vc-dir-status-files directory nil backend)
    (let ((morep t) results)
      (with-temp-buffer
        (setq default-directory (expand-file-name directory))
        (vc-call-backend backend 'dir-status-files default-directory nil
                         (lambda (entries &optional more-to-come)
                           (dolist (entry entries)
                             (unless (memq (cadr entry) '(up-to-date ignored))
                               (push entry results)))
                           (setq morep more-to-come)))
        (while morep (accept-process-output)))
      (nreverse results))))

(defun efrit-vcs-status-files (&optional dir)
  "Files with a state of interest under DIR: a list of (FILE STATE).
STATE is a VC state symbol: edited, added, removed, unregistered,
conflict, missing, ...  FILE is relative to the root."
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (let ((default-directory root))
      (mapcar (lambda (entry)
                (list (file-relative-name (expand-file-name (car entry) root) root)
                      (nth 1 entry)))
              (efrit-vcs--dir-status-files root backend)))))

(defun efrit-vcs-upstream (&optional dir)
  "The upstream branch (\"origin/main\") of DIR's current branch, or nil.
Git only, read from the repository configuration, no subprocess."
  (when-let* ((branch (and (efrit-vcs-git-p dir) (efrit-vcs-branch dir))))
    (require 'vc-git)
    (let* ((default-directory (efrit-vcs-root dir))
           (config (vc-git--git-path "config")))
      (when (file-readable-p config)
        (with-temp-buffer
          (insert-file-contents config)
          (goto-char (point-min))
          (when (re-search-forward (format "^\\[branch \"%s\"\\]" (regexp-quote branch)) nil t)
            (let ((end (save-excursion (or (re-search-forward "^\\[" nil t) (point-max))))
                  remote merge)
              (save-excursion
                (when (re-search-forward "^\\s-*remote\\s-*=\\s-*\\(.+\\)$" end t)
                  (setq remote (string-trim (match-string 1)))))
              (save-excursion
                (when (re-search-forward "^\\s-*merge\\s-*=\\s-*refs/heads/\\(.+\\)$" end t)
                  (setq merge (string-trim (match-string 1)))))
              (and remote merge (format "%s/%s" remote merge)))))))))

(defun efrit-vcs-branch (&optional dir)
  "The current branch name of DIR's tree, or nil (detached, or not Git)."
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (let ((default-directory root))
      (pcase backend
        ('Git (require 'vc-git)
              (let ((ref (vc-git--symbolic-ref root)))
                (and ref (string-remove-prefix "refs/heads/" ref))))
        (_ (ignore-errors (vc-call-backend backend 'working-revision root)))))))

(defun efrit-vcs-working-revision (&optional dir)
  "The working revision (commit id) of DIR's tree, or nil."
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (let ((default-directory root))
      (ignore-errors (vc-call-backend backend 'working-revision root)))))

(defun efrit-vcs-ahead-behind (&optional dir)
  "(AHEAD . BEHIND) commit counts against the upstream, or nil when unknown.
The counts are unknown outside a Git tree, on a detached HEAD, on a
branch with no upstream, and when git fails; a git failure is logged
with git's own words.

git counts from the local refs, so BEHIND is as of the last fetch.
VC's incoming log is not the source: it fetches, and a status read
must not contact the remote.  Its lines are not commits either, since
the short log draws a graph."
  (when-let* ((upstream (efrit-vcs-upstream dir))
              (root (efrit-vcs-root dir)))
    (condition-case err
        (let* ((operation (format "counting commits against %s" upstream))
               (output (efrit-vcs--git root operation "rev-list" "--left-right" "--count"
                                       "HEAD...@{upstream}")))
          (unless (string-match "\\`\\([0-9]+\\)[ \t]+\\([0-9]+\\)[ \t\n]*\\'" output)
            (signal 'efrit-vcs-error
                    (list (format "%s failed: git printed %S, not two counts" operation output))))
          (cons (string-to-number (match-string 1 output))
                (string-to-number (match-string 2 output))))
      (efrit-vcs-error
       (efrit-log 'warn "vcs: ahead and behind are unknown: %s" (cadr err))
       nil))))

(defun efrit-vcs-special-state (&optional dir)
  "Which multi-step Git operation is in progress in DIR's tree, or nil.
One of `rebasing', `merging', `cherry-picking', `reverting', `bisecting'."
  (when (efrit-vcs-git-p dir)
    (require 'vc-git)
    (let ((default-directory (efrit-vcs-root dir)))
      (cl-loop for (marker . state) in '(("rebase-merge" . rebasing) ("rebase-apply" . rebasing)
                                          ("MERGE_HEAD" . merging) ("CHERRY_PICK_HEAD" . cherry-picking)
                                          ("REVERT_HEAD" . reverting) ("BISECT_LOG" . bisecting))
               when (file-exists-p (vc-git--git-path marker))
               return state))))

;;;; Diff, log, annotate

(defconst efrit-vcs-revision-regexp "\\`[A-Za-z0-9_./~^@{}-]+\\'"
  "What a revision argument may look like: a hash, a ref, HEAD~3, stash@{0}.")

(defun efrit-vcs-check-revision (revision)
  "Return REVISION when it is a revision name; signal `efrit-vcs-error' otherwise.
VC hands the revision to the backend as one argv element before the
`--', so one that starts with `-' is a git option: `--output=FILE'
makes a read-only diff write FILE.  nil (no revision) passes."
  (when revision
    (unless (and (stringp revision)
                 (not (string-prefix-p "-" revision))
                 (string-match-p efrit-vcs-revision-regexp revision))
      (signal 'efrit-vcs-error (list (format "not a revision: %S" revision)))))
  revision)

(defun efrit-vcs-diff (&optional files rev1 rev2 dir)
  "The unified diff of FILES (default the whole tree) in DIR's tree.
With REV1 only: that revision against the work tree.  With both: REV1
against REV2.  Neither: uncommitted changes.  Returns a string."
  (efrit-vcs-check-revision rev1)
  (efrit-vcs-check-revision rev2)
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (let ((default-directory root)
          (files (or (mapcar #'expand-file-name files) (list root))))
      (with-temp-buffer
        (let ((status (vc-call-backend backend 'diff files rev1 rev2 (current-buffer) nil)))
          (ignore status)
          (efrit-vcs--await-buffer (current-buffer))
          (buffer-string))))))

(defun efrit-vcs-diff-staged (&optional files dir)
  "The diff of the index against HEAD (Git), as a string."
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (unless (eq backend 'Git)
      (signal 'efrit-vcs-error (list "staged changes exist only in Git")))
    (require 'vc-git)
    (let ((default-directory root))
      (or (apply #'vc-git--run-command-string nil "diff" "--cached" "--"
                 (mapcar (lambda (f) (file-relative-name (expand-file-name f) root))
                         (or files (list root))))
          ""))))

(defun efrit-vcs-log (&optional files limit start-revision dir)
  "The log of FILES (default the tree) in DIR's tree, newest first, as a string.
LIMIT caps the number of entries; START-REVISION is the newest shown."
  (efrit-vcs-check-revision start-revision)
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (let ((default-directory root)
          (files (or (mapcar #'expand-file-name files) (list root))))
      (efrit-vcs--command-output
       " *efrit-vcs-log*"
       (lambda (buffer)
         (vc-call-backend backend 'print-log files buffer nil start-revision limit))))))

(defvar vc-git-annotate-switches)

(defun efrit-vcs-annotate (file &optional rev dir)
  "The annotate (blame) output of FILE at REV, as a string.
For Git the full commit id and the ISO date are requested (VC's
default abbreviates both) so callers can report them."
  (efrit-vcs-check-revision rev)
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require (or dir (file-name-directory (expand-file-name file))))))
    (let ((default-directory root)
          (vc-git-annotate-switches (if (eq backend 'Git)
                                        '("-l" "--root" "--date=iso-strict")
                                      vc-git-annotate-switches))
          (file (expand-file-name file)))
      (efrit-vcs--command-output
       " *efrit-vcs-annotate*"
       (lambda (buffer)
         (vc-call-backend backend 'annotate-command file buffer rev))))))

(defun efrit-vcs--command-output (buffer-name command)
  "The text that COMMAND, a VC backend command, writes to a new buffer.
COMMAND is called with that buffer, which is named BUFFER-NAME.  A
process that COMMAND leaves running is awaited, and the buffer is
killed.

The caller's buffer is current again on return.  A backend can make
the output buffer current (`vc-git-print-log' does, through
`vc-setup-buffer').  When that buffer is killed while it is current,
the caller goes on in a buffer that Emacs picks, with the
`default-directory' of that buffer."
  (let ((buffer (generate-new-buffer buffer-name)))
    (unwind-protect
        (save-current-buffer
          (funcall command buffer)
          (efrit-vcs--await-buffer buffer)
          (with-current-buffer buffer (buffer-string)))
      (kill-buffer buffer))))

(defun efrit-vcs--await-buffer (buffer)
  "Wait for the VC process writing BUFFER to finish, up to the timeout."
  (let ((deadline (+ (float-time) efrit-vcs-async-timeout)))
    (while (and (< (float-time) deadline)
                (let ((proc (get-buffer-process buffer)))
                  (and proc (process-live-p proc))))
      (accept-process-output nil 0.05))
    (when-let* ((proc (get-buffer-process buffer)))
      (when (process-live-p proc)
        (delete-process proc)
        (signal 'efrit-vcs-error
                (list (format "version control command timed out after %ds"
                              efrit-vcs-async-timeout)))))))

;;;; Index, commit and push (Git)
;;
;; The operations that change a repository.  The index exists only in
;; Git, so each of them signals `efrit-vcs-error' on another backend.
;; Paths reach git relative to the root and after a `--': a name that
;; starts with `-' stays a path.

(defcustom efrit-vcs-push-timeout 90
  "Seconds `efrit-vcs-push' waits for git before it stops the push.
A push talks to another host.  git runs as an asynchronous process,
so Emacs stays responsive meanwhile; this is how long a host that
does not answer is waited for.  Raise it for a slow link or a large
push."
  :type 'integer
  :group 'efrit-vcs)

(defun efrit-vcs--git-root (operation &optional dir)
  "The root of DIR's tree when it is a Git tree.
Otherwise signal `efrit-vcs-error': OPERATION, a noun phrase, needs Git."
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (unless (eq backend 'Git)
      (signal 'efrit-vcs-error
              (list (format "%s needs Git, and %s is a %s tree"
                            operation (abbreviate-file-name root) backend))))
    (require 'vc-git)
    root))

(defun efrit-vcs--git (root operation &rest args)
  "Run git with ARGS in ROOT and return its output.
A failure signals `efrit-vcs-error' that names OPERATION, the exit
status and what git printed.  `vc-git-command' is told never to
signal: its own error carries the command line and not git's words.
git reads each path argument as a literal name
\(GIT_LITERAL_PATHSPECS).  Without that, git itself expands `*' and
the `:(' forms, and one argument stages files that nobody named."
  (with-temp-buffer
    (setq default-directory root)
    (let* ((process-environment (cons "GIT_LITERAL_PATHSPECS=1" process-environment))
           (status (apply #'vc-git-command t t nil args)))
      (unless (eql status 0)
        (signal 'efrit-vcs-error
                (list (format "%s failed (git exit %s): %s"
                              operation status (string-trim (buffer-string))))))
      (buffer-string))))

(defun efrit-vcs--relative-files (files root)
  "FILES as names relative to ROOT.
Signal `efrit-vcs-error' for a name that is not below ROOT.  ROOT
itself is refused too: it would stand for every file in the tree."
  (mapcar (lambda (file)
            (let ((relative (file-relative-name (expand-file-name file root) root)))
              (when (or (file-name-absolute-p relative)
                        (member relative '("." ".."))
                        (string-prefix-p "../" relative))
                (signal 'efrit-vcs-error
                        (list (format "%s is not a file below the repository root %s"
                                      file (abbreviate-file-name root)))))
              relative))
          files))

(defun efrit-vcs--change-index (operation git-arguments files dir)
  "Run git with GIT-ARGUMENTS on FILES of DIR's Git tree.
OPERATION names the change for an error: \"staging\", \"unstaging\".
Returns FILES relative to the root."
  (let* ((root (efrit-vcs--git-root operation dir))
         (files (efrit-vcs--relative-files files root)))
    (unless files
      (signal 'efrit-vcs-error (list (format "%s needs at least one file" operation))))
    (apply #'efrit-vcs--git root (format "%s %s" operation (string-join files ", "))
           (append git-arguments (list "--") files))
    files))

(defun efrit-vcs-stage (files &optional dir)
  "Stage FILES in DIR's Git tree for the next commit.
A file that no longer exists is staged as a deletion.  Returns the
names relative to the root."
  (efrit-vcs--change-index "staging" '("add") files dir))

(defun efrit-vcs-unstage (files &optional dir)
  "Take FILES out of the index of DIR's Git tree.
The work tree keeps its content.  Returns the names relative to the root."
  (efrit-vcs--change-index "unstaging" '("reset" "-q") files dir))

(defun efrit-vcs--staged-files (root)
  "The names of the files with staged changes in ROOT, relative to it."
  (split-string (efrit-vcs--git root "listing the staged files"
                                "diff" "--cached" "--name-only" "-z")
                "\0" t))

(defun efrit-vcs-commit (message &optional files dir)
  "Commit to DIR's Git tree with MESSAGE; return the id of the new commit.
With FILES, they are staged and the commit holds them only: other
staged changes stay staged.  Without FILES the commit holds what is
staged, and an empty index is an error.  MESSAGE goes to git as
given.  git runs the user's hooks and uses their identity and signing
settings.  Nothing is amended."
  (unless (and (stringp message) (not (string-blank-p message)))
    (signal 'efrit-vcs-error (list "a commit needs a message")))
  (let* ((root (efrit-vcs--git-root "a commit" dir))
         (named (and files (efrit-vcs-stage files root)))
         (committed (or named (efrit-vcs--staged-files root))))
    (unless committed
      (signal 'efrit-vcs-error
              (list (format "a commit in %s needs staged changes, and nothing is staged"
                            (abbreviate-file-name root)))))
    (apply #'efrit-vcs--git root "the commit" "commit" "-m" message
           (and named (cons "--" named)))
    ;; A buffer that visits a committed file shows the state from
    ;; before the commit in its mode line until VC reads it again.
    ;; The commit exists by now: a failure here is logged, not signalled.
    (dolist (file committed)
      (when-let* ((buffer (find-buffer-visiting (expand-file-name file root))))
        (condition-case err
            (with-current-buffer buffer (vc-refresh-state))
          (error (efrit-log 'warn "vcs: the VC state of %s was not refreshed after the commit: %s"
                            file (error-message-string err))))))
    (efrit-vcs-working-revision root)))

(defun efrit-vcs-push-target (&optional dir)
  "What a push from DIR's Git tree would push: (BRANCH . UPSTREAM).
Signal `efrit-vcs-error' on a detached HEAD or a branch with no
upstream: `efrit-vcs-push' does not choose a remote."
  (let* ((root (efrit-vcs--git-root "a push" dir))
         (branch (or (efrit-vcs-branch root)
                     (signal 'efrit-vcs-error
                             (list (format "a push needs a branch, and %s is on a detached HEAD"
                                           (abbreviate-file-name root))))))
         (upstream (or (efrit-vcs-upstream root)
                       (signal 'efrit-vcs-error
                               (list (format "a push of %s needs an upstream branch, and it has none (git push -u REMOTE %s sets one)"
                                             branch branch))))))
    (cons branch upstream)))

(defun efrit-vcs-push (&optional dir)
  "Push the current branch of DIR's Git tree as a bare `git push' does.
Never forced.  The branch must have an upstream
\(`efrit-vcs-push-target').  git runs as an asynchronous process and
is waited for up to `efrit-vcs-push-timeout' seconds while timers and
redisplay run.  git may not ask for a password on a terminal
\(GIT_TERMINAL_PROMPT=0): there is none, and the question would hang
until the timeout.  A remote that needs a password and has no
credential helper or agent fails with git's own message.  Returns
git's output."
  (pcase-let* ((root (efrit-vcs--git-root "a push" dir))
               (`(,branch . ,upstream) (efrit-vcs-push-target root)))
    (let ((buffer (generate-new-buffer " *efrit-vcs-push*"))
          (process nil))
      (unwind-protect
          (let ((default-directory root)
                (process-environment (cons "GIT_TERMINAL_PROMPT=0" process-environment))
                (efrit-vcs-async-timeout efrit-vcs-push-timeout))
            (setq process (vc-git-command buffer 'async nil "push"))
            (set-process-query-on-exit-flag process nil)
            (condition-case err
                (efrit-vcs--await-buffer buffer)
              (efrit-vcs-error
               (signal 'efrit-vcs-error
                       (list (format "the push of %s to %s was stopped: %s" branch upstream (cadr err))))))
            (let ((output (with-current-buffer buffer (string-trim (buffer-string))))
                  (status (process-exit-status process)))
              (unless (eql status 0)
                (signal 'efrit-vcs-error
                        (list (format "the push of %s to %s failed (git exit %s): %s"
                                      branch upstream status output))))
              output))
        (when (process-live-p process) (delete-process process))
        (kill-buffer buffer)))))

;;;; Worktrees (Git)

(defun efrit-vcs-worktree-add (branch destination &optional dir)
  "Make a new Git worktree at DESTINATION on new BRANCH from DIR's HEAD.
DESTINATION must not exist and BRANCH must not: an agent gets a fresh
checkout, never someone else's (after M-x Machina, 2026-10-14).
Returns the worktree root as a directory name.  Signals
`efrit-vcs-error' with the reason otherwise."
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (unless (eq backend 'Git)
      (signal 'efrit-vcs-error (list "worktrees need Git")))
    (require 'vc-git)
    (let ((destination (directory-file-name (expand-file-name destination root)))
          (default-directory root))
      (when (file-remote-p destination)
        (signal 'efrit-vcs-error (list "only local worktrees are supported")))
      (when (or (file-exists-p destination) (file-symlink-p destination))
        (signal 'efrit-vcs-error (list (format "%s exists; choose a new directory" (abbreviate-file-name destination)))))
      (when (or (string-empty-p branch) (string-match-p "[[:space:]]" branch))
        (signal 'efrit-vcs-error (list "the branch name must be one word")))
      (when (vc-git--run-command-string nil "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch))
        (signal 'efrit-vcs-error (list (format "branch %s exists; choose a new name" branch))))
      (unless (vc-git--run-command-string nil "rev-parse" "--verify" "--quiet" "HEAD")
        (signal 'efrit-vcs-error (list "the repository has no commit yet")))
      (condition-case err
          (with-temp-buffer
            (setq default-directory root)
            (vc-git-command (current-buffer) 0 nil "worktree" "add" "-b" branch "--" destination "HEAD"))
        (error (signal 'efrit-vcs-error
                       (list (format "git worktree add failed: %s" (error-message-string err))))))
      (file-name-as-directory destination))))

(defun efrit-vcs-worktree-list (&optional dir)
  "The worktrees of DIR's repository: a list of (PATH BRANCH-OR-NIL)."
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (when (eq backend 'Git)
      (require 'vc-git)
      (let ((default-directory root) (out nil) (path nil) (branch nil))
        (dolist (line (split-string (or (vc-git--run-command-string nil "worktree" "list" "--porcelain") "") "\n"))
          (cond
           ((string-prefix-p "worktree " line) (setq path (file-name-as-directory (substring line 9)) branch nil))
           ((string-prefix-p "branch refs/heads/" line) (setq branch (substring line 18)))
           ((string-empty-p line)
            (when path (push (list path branch) out))
            (setq path nil branch nil))))
        (when path (push (list path branch) out))
        (nreverse out)))))

;;;; Files

(defun efrit-vcs-files (&optional dir)
  "The tracked (and untracked, not ignored) files of the project at DIR.
Relative to the project root.  Through `project-files', so any project
backend works; nil when DIR is not in a project."
  (when-let* ((project (project-current nil (or dir default-directory))))
    (let ((root (project-root project)))
      (mapcar (lambda (f) (file-relative-name f root))
              (project-files project)))))

;;;; Stashes (checkpoints)
;;
;; Git: real stashes through `vc-git-stash', named so the user can see
;; in `git stash list' where they came from.  Anywhere else: a snapshot
;; of the changed files under .efrit/checkpoints/ID/.

(defconst efrit-vcs-stash-prefix "efrit-checkpoint"
  "Every stash efrit creates is named `efrit-checkpoint ID: DESCRIPTION'.")

(defun efrit-vcs-stash-name (id description)
  "The stash message for checkpoint ID with DESCRIPTION."
  (format "%s %s: %s" efrit-vcs-stash-prefix id description))

(defun efrit-vcs-stash-list (&optional dir)
  "Git stashes of DIR's tree, as (REF . MESSAGE), newest first; nil if not Git."
  (when (efrit-vcs-git-p dir)
    (require 'vc-git)
    (let ((default-directory (efrit-vcs-root dir)))
      (mapcar (lambda (line)
                (if (string-match "\\`\\(stash@{[0-9]+}\\): \\(.*\\)\\'" line)
                    (cons (match-string 1 line) (match-string 2 line))
                  (cons line "")))
              (split-string (or (vc-git--run-command-string nil "stash" "list") "") "\n" t)))))

(defun efrit-vcs-stash-find (id &optional dir)
  "The stash ref whose message carries checkpoint ID, or nil."
  (car (cl-find-if (lambda (e) (string-match-p (regexp-quote id) (cdr e)))
                   (efrit-vcs-stash-list dir))))

(defun efrit-vcs-stash-push (id description &optional dir)
  "Stash the tree's uncommitted changes as checkpoint ID.
Returns the stash ref.  Signals `efrit-vcs-error' when there is
nothing to stash or the backend is not Git."
  (pcase-let ((`(,backend . ,root) (efrit-vcs-require dir)))
    (unless (eq backend 'Git)
      (signal 'efrit-vcs-error (list "stashes need Git")))
    (unless (cl-remove-if (lambda (e) (memq (nth 1 e) '(unregistered ignored)))
                          (efrit-vcs-status-files root))
      (signal 'efrit-vcs-error (list "nothing to checkpoint: no tracked file has changed")))
    (require 'vc-git)
    (let ((default-directory root)
          (name (efrit-vcs-stash-name id description)))
      ;; vc-git-stash deduces the fileset from the current buffer; from
      ;; a non-file buffer that is the whole tree, which is what a
      ;; checkpoint means.  Untracked files are included so a restore
      ;; brings back everything the model may have created.
      ;; Tracked changes only, as `vc-git-stash' does.  With
      ;; --include-untracked the pop refuses whenever an untracked
      ;; file it would recreate exists again, and the user's Emacs
      ;; (backups, save hooks, dired refreshes) recreates them between
      ;; push and pop (2026-09-28 testdrive: red.png, greet.el~).  New
      ;; files the model made stay on disk; the checkpoint protects
      ;; what a bad edit would break, the tracked files.
      (with-temp-buffer
        (setq default-directory root)
        (vc-git-command nil 0 nil "stash" "push" "-m" name))
      ;; What `vc-git-stash' does after its push: buffers visiting the
      ;; stashed files still show the change while the disk is clean;
      ;; the first save (the user's, or an auto-save mode) would write
      ;; it back and the later pop would refuse (2026-09-28, testdrive).
      ;; Not `vc-resynch-buffer' on the root: it matches visited names
      ;; by string prefix, and on macOS the root is /private/var/...
      ;; while buffers visit /var/..., so nothing was resynched.
      (efrit-vcs--resynch-tree root)
      (or (efrit-vcs-stash-find id root)
          (signal 'efrit-vcs-error (list "the stash was not created"))))))

(defun efrit-vcs--resynch-tree (root)
  "Revert every unmodified buffer visiting a file under ROOT, by truename.
After a stash push or pop the disk changed under them."
  (let ((root (file-truename root)))
    (dolist (buffer (buffer-list))
      (when-let* ((file (buffer-file-name buffer)))
        (when (and (string-prefix-p root (file-truename file))
                   (not (buffer-modified-p buffer)))
          (with-current-buffer buffer
            (vc-resynch-buffer buffer-file-name t t)))))))

(defun efrit-vcs-stash-apply (id &optional pop dir)
  "Apply the stash of checkpoint ID; with POP, drop it afterwards."
  (let* ((root (efrit-vcs-root dir))
         (ref (or (efrit-vcs-stash-find id root)
                  (signal 'efrit-vcs-error (list (format "no stash for checkpoint %s" id))))))
    (require 'vc-git)
    (let ((default-directory root))
      ;; Buffers that still hold the pre-stash text (a save hook wrote
      ;; them back) make the tree dirty on the stashed paths and git
      ;; refuses.  Those files' content is the stash's own, so restore
      ;; the index/work tree from HEAD for the stashed paths first,
      ;; then pop.  Anything the user changed since is not touched:
      ;; only paths in the stash are reset.
      (let ((dirty (cl-intersection (efrit-vcs--stash-paths ref root)
                                    (mapcar #'car (efrit-vcs-status-files root))
                                    :test #'equal)))
        (when dirty
          (efrit-log 'info "vcs: resetting %S before applying %s (a save wrote them back)" dirty ref)
          (apply #'vc-git-command nil 0 nil "checkout" "--" dirty)))
      (condition-case err
          (if pop (vc-git-stash-pop ref) (vc-git-stash-apply ref))
        (error
         (signal 'efrit-vcs-error
                 (list (format "%s (%s; dirty: %S)"
                               (if pop "stash pop failed" "stash apply failed")
                               (error-message-string err)
                               (mapcar #'car (efrit-vcs-status-files root)))))))
      ;; vc-git's own resynch has the same prefix problem
      (efrit-vcs--resynch-tree root))
    ref))

(defun efrit-vcs--stash-paths (ref root)
  "The tracked paths stash REF touches, relative to ROOT."
  (let ((default-directory root))
    (split-string (or (vc-git--run-command-string nil "stash" "show" "--name-only" ref) "")
                  "\n" t)))

(defun efrit-vcs-stash-drop (id &optional dir)
  "Drop the stash of checkpoint ID.  Returns the ref, or nil if none."
  (when-let* ((root (efrit-vcs-root dir))
              (ref (efrit-vcs-stash-find id root)))
    (require 'vc-git)
    (let ((default-directory root))
      (vc-git-stash-delete ref))
    ref))

;;;; File snapshot fallback (no Git)

(defun efrit-vcs-snapshot-directory (id root)
  "Where checkpoint ID's snapshot of ROOT lives."
  (expand-file-name (concat ".efrit/checkpoints/" id "/") root))

(defun efrit-vcs-snapshot-check-entry (rel root)
  "The absolute path REL names under ROOT; signal `efrit-vcs-error' otherwise.
A snapshot entry is a relative path from the VC state or the MANIFEST
file; an absolute one, or one whose true name leaves ROOT (`..', a
symlink), would make the restore write outside the tree."
  (let* ((root (file-name-as-directory (file-truename root)))
         (target (expand-file-name rel root))
         ;; the file may not exist yet; resolve the nearest existing
         ;; ancestor so a symlinked directory counts as its target
         (existing target))
    (while (not (file-exists-p existing))
      (setq existing (directory-file-name (file-name-directory existing))))
    (unless (and (not (file-name-absolute-p rel))
                 (string-prefix-p root (file-name-as-directory (file-truename existing)))
                 (string-prefix-p root target))
      (signal 'efrit-vcs-error
              (list (format "snapshot entry %S is outside the tree %s" rel (abbreviate-file-name root)))))
    target))

(defun efrit-vcs-snapshot-create (id root)
  "Copy ROOT's changed files (per VC state, else every file) under the snapshot dir.
Returns the number of files copied."
  (let* ((dir (efrit-vcs-snapshot-directory id root))
         (files (condition-case nil
                    (mapcar #'car (efrit-vcs-status-files root))
                  (efrit-vcs-error (efrit-vcs-files root))))
         (count 0))
    (make-directory dir t)
    (dolist (rel files)
      (efrit-vcs-snapshot-check-entry rel root)
      (let ((src (expand-file-name rel root)))
        (when (file-regular-p src)
          (let ((dst (expand-file-name rel dir)))
            (make-directory (file-name-directory dst) t)
            (copy-file src dst t t)
            (cl-incf count)))))
    (with-temp-file (expand-file-name "MANIFEST" dir)
      (insert (mapconcat #'identity files "\n") "\n"))
    count))

(defun efrit-vcs-snapshot-restore (id root)
  "Copy checkpoint ID's snapshot back over ROOT.  Returns the file count."
  (let* ((dir (efrit-vcs-snapshot-directory id root))
         (manifest (expand-file-name "MANIFEST" dir)))
    (unless (file-exists-p manifest)
      (signal 'efrit-vcs-error (list (format "no snapshot for checkpoint %s" id))))
    (let ((files (with-temp-buffer (insert-file-contents manifest)
                                   (split-string (buffer-string) "\n" t)))
          (count 0))
      ;; every entry is checked before the first copy: a MANIFEST a
      ;; granted shell wrote must not restore half a tree and then
      ;; write outside it
      (dolist (rel files)
        (efrit-vcs-snapshot-check-entry rel root))
      (dolist (rel files)
        (let ((src (expand-file-name rel dir)))
          (when (file-regular-p src)
            (let ((dst (expand-file-name rel root)))
              (make-directory (file-name-directory dst) t)
              (copy-file src dst t t)
              (cl-incf count)))))
      count)))

(defun efrit-vcs-snapshot-delete (id root)
  "Remove checkpoint ID's snapshot."
  (let ((dir (efrit-vcs-snapshot-directory id root)))
    (when (file-directory-p dir)
      (delete-directory dir t)
      t)))

;;;; Plain diffs between two texts (no repository)

(defvar efrit-vcs--diff-command-warned nil
  "Non-nil after the warning that `diff-command' produced no diff; once per Emacs.")

(defun efrit-vcs-diff-strings (old new &optional old-label new-label)
  "The unified diff of OLD against NEW (strings), via the `diff' library.
OLD-LABEL and NEW-LABEL name the sides.  The user's `diff-command' and
`diff-switches' run first; when they produce neither a hunk nor the
no-differences verdict (a `diff-command' of \"git\" cannot diff two
files: `git -u -r a b' is a usage error, as one Emacs had it,
2026-12-10), plain `diff -u' runs instead and the log says so once."
  (let ((old-file (make-temp-file "efrit-old-"))
        (new-file (make-temp-file "efrit-new-")))
    (unwind-protect
        (progn
          (with-temp-file old-file (insert old))
          (with-temp-file new-file (insert new))
          (let ((raw (efrit-vcs--diff-files old-file new-file diff-command (efrit-vcs--unified-switches))))
            (when (efrit-vcs--diff-failed-p raw)
              (unless efrit-vcs--diff-command-warned
                (setq efrit-vcs--diff-command-warned t)
                (efrit-log 'warn "diff-command %S with switches %S produced no diff (%s); efrit uses plain `diff -u' instead. Set `diff-command' to a diff program."
                           diff-command (efrit-vcs--unified-switches) (efrit-vcs--first-output-line raw)))
              (setq raw (efrit-vcs--diff-files old-file new-file "diff" '("-u"))))
            (efrit-vcs--relabel (efrit-vcs--strip-diff-chrome raw)
                                (or old-label "a") (or new-label "b"))))
      (ignore-errors (delete-file old-file))
      (ignore-errors (delete-file new-file)))))

(defun efrit-vcs--diff-files (old-file new-file command switches)
  "What `diff-no-select' writes for OLD-FILE against NEW-FILE under COMMAND and SWITCHES."
  ;; No --label switches of our own: `diff-no-select' splices switches
  ;; into the shell line unquoted, and when `diff-use-labels' is t it
  ;; adds its own --label pair, so a diff that accepts two labels took
  ;; ours as file names ("diff: notes.txt: No such file", 2026-09-28
  ;; live run).  The library labels with the temp names; the caller
  ;; rewrites the header lines to the labels asked for.
  (let ((diff-use-labels nil)
        (diff-command command))
    (with-current-buffer (diff-no-select old-file new-file switches t
                                         (generate-new-buffer " *efrit-vcs-diff*"))
      (efrit-vcs--await-buffer (current-buffer))
      (prog1 (buffer-string) (kill-buffer)))))

(defun efrit-vcs--diff-failed-p (raw)
  "Non-nil when RAW, a `diff-no-select' buffer's text, is neither a diff nor a clean no-differences run.
`diff-sentinel' writes \"(no differences)\" after a zero exit; a diff
has a `--- ' header line; anything else is the program failing."
  (not (or (string-match-p "^--- " raw)
           (string-match-p "^Diff finished (no differences)" raw))))

(defun efrit-vcs--first-output-line (raw)
  "The program's first line in RAW: the one after the command line `diff-no-select' writes."
  (or (nth 1 (split-string raw "\n")) ""))

(defvar diff-switches)

(defun efrit-vcs--unified-switches ()
  "The user's `diff-switches' with `-u' added unless they select unified output already.
Switches given to `diff-no-select' replace `diff-switches', so a bare
\"-u\" threw away the user's own: with `diff-command' \"git\" and
switches (\"diff\" \"--no-index\") the command became `git -u a b'
\(the mini's drive, 2026-12-10: \"unknown option: -u\" in the edit
history)."
  (let ((switches (cond ((null diff-switches) nil)
                        ((listp diff-switches) diff-switches)
                        (t (split-string diff-switches)))))
    (if (cl-some (lambda (s) (or (member s '("-u" "--unified"))
                                 (string-prefix-p "-U" s)
                                 (string-prefix-p "--unified=" s)))
                 switches)
        switches
      (append switches (list "-u")))))

(defun efrit-vcs--relabel (text old-label new-label)
  "TEXT with its ---/+++ header lines naming OLD-LABEL and NEW-LABEL."
  (let ((lines (split-string text "\n")) (done-old nil) (done-new nil))
    (mapconcat (lambda (l)
                 (cond
                  ((and (not done-old) (string-prefix-p "--- " l))
                   (setq done-old t) (concat "--- " old-label))
                  ((and (not done-new) (string-prefix-p "+++ " l))
                   (setq done-new t) (concat "+++ " new-label))
                  (t l)))
               lines "\n")))

(defun efrit-vcs--strip-diff-chrome (text)
  "TEXT from its first `--- ' header line, without the `Diff finished' trailer.
What comes before the header is the command line `diff-no-select'
writes, and whatever the diff program says about itself first (git's
`diff --git' and `index' lines).  No header means no differences."
  (let* ((lines (split-string text "\n"))
         (from (cl-position-if (lambda (l) (string-prefix-p "--- " l)) lines)))
    (if (null from)
        ""
      (string-trim-right
       (mapconcat #'identity
                  (cl-remove-if (lambda (l) (string-prefix-p "Diff finished" l))
                                (nthcdr from lines))
                  "\n")))))

;;;; Showing the user

(defun efrit-vcs-show-status (&optional dir)
  "Show DIR's tree to the user: Magit when loaded, else `vc-dir'."
  (interactive)
  (let ((root (efrit-vcs-root dir)))
    (unless root (user-error "Not in a version-controlled tree"))
    (if (fboundp 'magit-status-setup-buffer)
        (magit-status-setup-buffer root)
      (vc-dir root))))

(defun efrit-vcs-show-diff (&optional staged dir)
  "Show the uncommitted diff of DIR's tree: Magit when loaded, else `vc-diff'."
  (interactive "P")
  (let ((root (efrit-vcs-root dir)))
    (unless root (user-error "Not in a version-controlled tree"))
    (let ((default-directory root))
      (cond
       ((and staged (fboundp 'magit-diff-staged)) (magit-diff-staged))
       ((fboundp 'magit-diff-working-tree) (magit-diff-working-tree))
       (t (vc-root-diff nil))))))

(provide 'efrit-vcs)

;;; efrit-vcs.el ends here
