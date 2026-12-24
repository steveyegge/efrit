;;; efrit-tool-vcs-write.el --- Stage, commit and push tools -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Package-Requires: ((emacs "29.1"))
;; Keywords: ai, tools, vc

;;; Commentary:

;; The four tools that change a Git repository: vcs_stage, vcs_unstage,
;; vcs_commit and vcs_push.  They run git through VC (efrit-vcs) from a
;; tool handler.  eval_sexp may not start git, so a model that must
;; commit calls these tools.
;;
;; The sandbox decides as follows.  Staging, unstaging and a commit
;; change the repository, so each needs `write' on the repository
;; root.  Each named file also needs `read': a commit publishes the
;; content of the file, and the check keeps a protected file
;; (`efrit-sandbox-always-deny') out of the index.  A directory is
;; refused for the same reason: it stands for files that nobody named.
;; A push leaves the machine and no local command takes it back, so it
;; is asked about every time, whatever the grants
;; (`efrit-sandbox-shell-ask-every-time-lines').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-tool-utils)
(require 'efrit-sandbox)
(require 'efrit-vcs)

(defun efrit-tool-vcs-write--checked (tool checks run)
  "Call CHECKS, then RUN with the value of CHECKS; return the response of TOOL.
CHECKS resolves the paths and puts the sandbox's questions.  RUN does
the work inside `efrit-tool-execute'.  The questions come first: the
time a prompt waits for the user must not count against the tool's
timeout.  An error in CHECKS becomes an error response; a denial goes
on to the dispatcher."
  (condition-case err
      (funcall run (funcall checks))
    (efrit-sandbox-denied (signal (car err) (cdr err)))
    (error (efrit-tool-error 'execution_error (error-message-string err)
                             `((tool . ,tool))))))

(defun efrit-tool-vcs-write--root (args tool)
  "The root of the repository that the call ARGS of TOOL names.
The repository is the one that holds the `path' argument, by default
the project root.  The path gets a `read' check."
  (let ((path (plist-get (efrit-resolve-path (alist-get 'path args) 'read tool) :path)))
    (cdr (efrit-vcs-require (if (file-directory-p path) path (file-name-directory path))))))

(defun efrit-tool-vcs-write--files (args tool)
  "The files that the call ARGS of TOOL names, as absolute names.
Each file gets a `read' check.  A directory signals `efrit-vcs-error'."
  (let ((files (alist-get 'files args)))
    (unless (and (listp files) (cl-every #'stringp files))
      (signal 'efrit-vcs-error (list (format "%s: 'files' must be an array of file names" tool))))
    (mapcar (lambda (file)
              (let* ((info (efrit-resolve-path file 'read tool))
                     (resolved (plist-get info :path))
                     (named (expand-file-name file (plist-get info :project-root))))
                (when (file-directory-p resolved)
                  (signal 'efrit-vcs-error
                          (list (format "%s: %s is a directory; name each file" tool file))))
                ;; The resolved name of a symbolic link is its target,
                ;; and git would get the target in place of the link.
                (if (file-symlink-p named)
                    (expand-file-name (file-name-nondirectory named)
                                      (file-truename (file-name-directory named)))
                  resolved)))
            files)))

(defun efrit-tool-vcs-write--names (files root)
  "FILES relative to ROOT, in one string for a prompt."
  (mapconcat (lambda (file) (file-relative-name file root)) files ", "))

(defun efrit-tool-vcs-write--check-files (args tool verb)
  "The checks of TOOL for a change of named files: (ROOT . FILES).
ARGS is the call.  VERB says what happens to the files in the
sandbox's question: \"stage\", \"unstage\", \"commit\"."
  (let ((root (efrit-tool-vcs-write--root args tool))
        (files (efrit-tool-vcs-write--files args tool)))
    (unless files
      (signal 'efrit-vcs-error (list (format "%s needs at least one file in 'files'" tool))))
    (efrit-sandbox-check 'write root tool
                         (format "%s %s in %s" verb (efrit-tool-vcs-write--names files root)
                                 (abbreviate-file-name root)))
    (cons root files)))

(defun efrit-tool-vcs-stage (args)
  "Stage files for the next commit.

ARGS is an alist with:
  files - the files to stage (required)
  path  - a path inside the repository (default: project root)

Returns a standard tool response with the staged names."
  (efrit-tool-vcs-write--checked
   "vcs_stage"
   (lambda () (efrit-tool-vcs-write--check-files args "vcs_stage" "stage"))
   (lambda (checked)
     (efrit-tool-execute vcs_stage args
       (efrit-tool-success
        `((staged . ,(vconcat (efrit-vcs-stage (cdr checked) (car checked))))
          (root . ,(car checked))))))))

(defun efrit-tool-vcs-unstage (args)
  "Take files out of the index; the work tree keeps its content.

ARGS is an alist with:
  files - the files to unstage (required)
  path  - a path inside the repository (default: project root)

Returns a standard tool response with the unstaged names."
  (efrit-tool-vcs-write--checked
   "vcs_unstage"
   (lambda () (efrit-tool-vcs-write--check-files args "vcs_unstage" "unstage"))
   (lambda (checked)
     (efrit-tool-execute vcs_unstage args
       (efrit-tool-success
        `((unstaged . ,(vconcat (efrit-vcs-unstage (cdr checked) (car checked))))
          (root . ,(car checked))))))))

(defun efrit-tool-vcs-commit (args)
  "Commit to the repository.

ARGS is an alist with:
  message - the commit message (required)
  files   - the files the commit holds; they are staged first
            (default: what is staged)
  path    - a path inside the repository (default: project root)

Returns a standard tool response with the id of the new commit."
  (efrit-tool-vcs-write--checked
   "vcs_commit"
   (lambda ()
     (if (alist-get 'files args)
         (efrit-tool-vcs-write--check-files args "vcs_commit" "commit")
       (let ((root (efrit-tool-vcs-write--root args "vcs_commit")))
         (efrit-sandbox-check 'write root "vcs_commit"
                              (format "commit the staged changes in %s"
                                      (abbreviate-file-name root)))
         (list root))))
   (lambda (checked)
     (efrit-tool-execute vcs_commit args
       (let* ((root (car checked))
              (id (efrit-vcs-commit (alist-get 'message args) (cdr checked) root)))
         (efrit-tool-success
          `((commit . ,id)
            (branch . ,(or (efrit-vcs-branch root) "HEAD"))
            (root . ,root))))))))

(defun efrit-tool-vcs-push (args)
  "Push the current branch to its upstream branch.

ARGS is an alist with:
  path - a path inside the repository (default: project root)

The user is asked every time.  Returns a standard tool response with
the branch, its upstream and git's output."
  (efrit-tool-vcs-write--checked
   "vcs_push"
   (lambda ()
     (let* ((root (efrit-tool-vcs-write--root args "vcs_push"))
            (target (efrit-vcs-push-target root))
            (line "git push")
            (efrit-sandbox-shell-ask-every-time-lines
             (cons line efrit-sandbox-shell-ask-every-time-lines)))
       (efrit-sandbox-check 'shell line "vcs_push"
                            (format "push %s to %s from %s" (car target) (cdr target)
                                    (abbreviate-file-name root)))
       (cons root target)))
   (lambda (checked)
     ;; `efrit-vcs-push' has its own limit; the tool's limit must not
     ;; end the push before it.
     (let ((efrit-tool-timeouts (cons (cons 'vcs_push (+ efrit-vcs-push-timeout 10))
                                      efrit-tool-timeouts)))
       (efrit-tool-execute vcs_push args
         (efrit-tool-success
          `((branch . ,(cadr checked))
            (upstream . ,(cddr checked))
            (output . ,(efrit-vcs-push (car checked))))))))))

(provide 'efrit-tool-vcs-write)

;;; efrit-tool-vcs-write.el ends here
