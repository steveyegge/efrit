;;; efrit-tool-beads.el --- Beads issue tracking tool for Efrit -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Free Software Foundation, Inc.

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:
;; This module provides Efrit access to beads (bd) CLI for issue tracking.
;; Allows Claude to check ready work, create/update/close issues, and query status.

;;; Code:

(require 'json)
(require 'efrit-log)
(require 'efrit-tool-utils)

(declare-function efrit-sandbox-check "efrit-sandbox" (cap target &optional tool detail))
(defvar efrit-sandbox-enabled)

(defvar efrit-tool-beads-workspace nil
  "Workspace root for beads commands. If nil, uses current default-directory.")

(defconst efrit-tool-beads-program "bd"
  "The beads command-line program.")

(defun efrit-tool-beads--build-argv (command &optional args positional-args)
  "Build the argument vector of a beads CLI call, `bd' first.
COMMAND is the beads command (ready, create, list, etc).
ARGS is an optional hash table of flag arguments, each written as one
--KEY=VALUE word so a value is never read as a flag.
POSITIONAL-ARGS is an optional list of positional arguments (issue
IDs, from the model); they come after `--', so an ID that starts with
a dash cannot become an option.  No shell is involved: the list goes
to the program as given."
  (let ((flags '()))
    (when args
      (maphash
       (lambda (key value)
         (unless (null value)
           (cond
            ((eq value t) (push (format "--%s" key) flags))
            ((stringp value) (push (format "--%s=%s" key value) flags))
            ((numberp value) (push (format "--%s=%s" key value) flags))
            ((listp value) (dolist (v value) (push (format "--%s=%s" key v) flags)))
            (t (push (format "--%s=%S" key value) flags)))))
       args))
    (append (list efrit-tool-beads-program command)
            (nreverse flags)
            (and positional-args
                 (cons "--" (mapcar (lambda (a) (format "%s" a)) positional-args))))))

(defun efrit-tool-beads--execute (command &optional args positional-args)
  "Execute a beads command and return the result.
COMMAND is the beads command name (ready, create, list, etc).
ARGS is an optional hash table of flag arguments.
POSITIONAL-ARGS is an optional list of positional arguments (e.g., issue IDs).
Returns (result . success) where result is the output and success is t/nil.

The program runs without a shell, in the workspace, under the
sandbox's shell capability with the whole command line shown, as
run_program does.  A refusal signals `efrit-sandbox-denied'."
  (let* ((argv (efrit-tool-beads--build-argv command args positional-args))
         (default-directory (file-name-as-directory
                             (expand-file-name (or efrit-tool-beads-workspace default-directory))))
         (line (mapconcat #'shell-quote-argument argv " ")))
    (when (bound-and-true-p efrit-sandbox-enabled)
      (require 'efrit-sandbox)
      (efrit-sandbox-check 'shell line "beads" line))
    (condition-case err
        (let* ((exit-code nil)
               (output (with-temp-buffer
                         (setq exit-code (apply #'efrit-tool-call-process (car argv) nil t nil (cdr argv)))
                         (buffer-string))))
          (if (not (and (integerp exit-code) (zerop exit-code)))
              (cons (format "bd exited with %s: %s" exit-code (string-trim output)) nil)
            ;; Try to parse as JSON if it looks like it
            (let ((trimmed (string-trim output)))
              (if (or (string-prefix-p "{" trimmed)
                      (string-prefix-p "[" trimmed))
                  (condition-case json-err
                      (cons (json-read-from-string output) t)
                    ;; raw output is still useful; say why it is raw
                    (error
                     (efrit-log 'warn "beads %s: output looked like JSON but did not parse (%s)"
                                command (error-message-string json-err))
                     (cons output t)))
                (cons output t)))))
      (efrit-sandbox-denied (signal (car err) (cdr err)))
      (error
       (let ((err-msg (error-message-string err)))
         (cons (format "Error executing beads command: %s" err-msg) nil))))))

;;;###autoload
(defun efrit-tool-beads-ready (&optional args)
  "Get ready work (unblocked issues).
ARGS is an optional hash table with:
  - limit: max results to return
  - priority: filter by priority level
  - assignee: filter by assignee"
  (let* ((result (efrit-tool-beads--execute "ready" args))
         (success (cdr result))
         (output (car result)))
    (if success
        (format "[Beads Ready Work]\n%s" output)
      (format "[Beads Error]\n%s" output))))

;;;###autoload
(defun efrit-tool-beads-create (title &optional args)
  "Create a new issue.
TITLE is the issue title.
ARGS is an optional hash table with:
  - type: bug, feature, task, epic, chore
  - priority: 0-4 (critical to backlog)
  - description: detailed description
  - acceptance: acceptance criteria"
  (let ((create-args (or args (make-hash-table :test 'equal))))
    (puthash "title" title create-args)
    (let* ((result (efrit-tool-beads--execute "create" create-args))
           (success (cdr result))
           (output (car result)))
      (if success
          (format "[Beads Issue Created]\n%s" output)
        (format "[Beads Error]\n%s" output)))))

;;;###autoload
(defun efrit-tool-beads-update (issue-id &optional args)
  "Update an issue.
ISSUE-ID is the issue identifier.
ARGS is an optional hash table with:
  - status: open, in_progress, blocked, closed
  - priority: 0-4
  - assignee: person to assign to
  - description: new description"
  (let* ((update-args (or args (make-hash-table :test 'equal)))
         (result (efrit-tool-beads--execute "update" update-args (list issue-id)))
         (success (cdr result))
         (output (car result)))
    (if success
        (format "[Beads Issue Updated]\n%s" output)
      (format "[Beads Error]\n%s" output))))

;;;###autoload
(defun efrit-tool-beads-close (issue-id &optional reason)
  "Close an issue.
ISSUE-ID is the issue identifier.
REASON is an optional close reason."
  (let ((close-args (make-hash-table :test 'equal)))
    (when reason
      (puthash "reason" reason close-args))
    (let* ((result (efrit-tool-beads--execute "close" close-args (list issue-id)))
           (success (cdr result))
           (output (car result)))
      (if success
          (format "[Beads Issue Closed]\n%s" output)
        (format "[Beads Error]\n%s" output)))))

;;;###autoload
(defun efrit-tool-beads-list (&optional args)
  "List issues with optional filtering.
ARGS is an optional hash table with:
  - status: open, in_progress, blocked, closed
  - priority: specific priority (0-4)
  - type: issue type (bug, feature, task, etc)
  - assignee: filter by assignee
  - limit: max results"
  (let* ((result (efrit-tool-beads--execute "list" args))
         (success (cdr result))
         (output (car result)))
    (if success
        (format "[Beads Issues]\n%s" output)
      (format "[Beads Error]\n%s" output))))

;;;###autoload
(defun efrit-tool-beads-show (issue-id)
  "Show detailed information about an issue.
ISSUE-ID is the issue identifier."
  (let* ((result (efrit-tool-beads--execute "show" nil (list issue-id)))
         (success (cdr result))
         (output (car result)))
    (if success
        (format "[Beads Issue Details]\n%s" output)
      (format "[Beads Error]\n%s" output))))

(provide 'efrit-tool-beads)

;;; efrit-tool-beads.el ends here
