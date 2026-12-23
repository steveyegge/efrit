;;; efrit-tui-setup.el --- Isolate the efrit-tui test Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; bin/efrit-tui runs a second Emacs inside tmux, and a scenario
;; drives it with real keys.  That Emacs runs as the user.  This file
;; keeps it away from the user's state: it works in a scratch
;; directory, efrit keeps its data there, and no API key is reachable
;; unless the start asked for the real API.
;;
;; The file requires nothing of efrit, and bin/efrit-tui-init.el calls
;; it before efrit loads: efrit takes its data directory from
;; `user-emacs-directory' when efrit-config loads.

;;; Code:

(require 'seq)

(defvar auth-sources)

(defun efrit-tui-setup-isolate (scratch &optional real-api)
  "Make this Emacs work under directory SCRATCH; return the project directory.
`user-emacs-directory' becomes SCRATCH/emacs.d/, so efrit keeps its
data, grants and sessions there.  Every live buffer works in
SCRATCH/project/, which is the project of the test Emacs.

Unless REAL-API is non-nil, no API key is reachable after the call:
ANTHROPIC_API_KEY leaves the environment of this Emacs, and
`auth-sources' is nil.  `efrit-common-get-api-key' then finds no key.

Call it before efrit loads.  With efrit-config loaded the data
directory is decided, so the function signals an error and makes
nothing."
  (when (featurep 'efrit-config)
    (error "Isolating the efrit-tui test Emacs in %s: efrit-config is loaded, so the data directory of efrit is decided; call this before efrit loads"
           scratch))
  (make-directory scratch t)
  (let* ((root (file-name-as-directory (file-truename scratch)))
         (emacs-directory (expand-file-name "emacs.d/" root))
         (project (expand-file-name "project/" root)))
    (make-directory emacs-directory t)
    (make-directory project t)
    (setq user-emacs-directory emacs-directory)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (setq default-directory project)))
    (unless real-api
      ;; every entry: an environment can hold a variable twice, and
      ;; `setenv' with nil removes the first entry only
      (setq process-environment
            (seq-remove (lambda (entry) (string-prefix-p "ANTHROPIC_API_KEY=" entry))
                        process-environment))
      (setq auth-sources nil))
    project))

(defun efrit-tui-setup-scratch-directory (given)
  "GIVEN as the scratch directory, or a new temporary directory.
GIVEN is a directory name, or nil or the empty string for none.  A
directory that this function makes is deleted when Emacs exits, after
the other functions of `kill-emacs-hook' wrote what they write."
  (if (and (stringp given) (not (string= given "")))
      given
    (let ((made (make-temp-file "efrit-tui-" t)))
      (add-hook 'kill-emacs-hook (lambda () (delete-directory made t)) 90)
      made)))

(defun efrit-tui-setup-from-environment ()
  "Isolate this Emacs as bin/efrit-tui asks in the environment.
Returns the project directory, or nil when nothing was changed.

EFRIT_TUI_INIT=user: the init file of the user ran, so the state of
the user is wanted, and nothing is changed.  EFRIT_TUI_SCRATCH names
the scratch directory; without it a temporary directory is made and
deleted at exit.  EFRIT_TUI_API=real keeps the API key reachable."
  (unless (equal (getenv "EFRIT_TUI_INIT") "user")
    (efrit-tui-setup-isolate
     (efrit-tui-setup-scratch-directory (getenv "EFRIT_TUI_SCRATCH"))
     (equal (getenv "EFRIT_TUI_API") "real"))))

(provide 'efrit-tui-setup)

;;; efrit-tui-setup.el ends here
