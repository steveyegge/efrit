;;; efrit-do-init-legacy.el --- efrit-do's load-time context setup -*- lexical-binding: t; -*-

;; Parked 2026-12-15 (adversarial review, finding D21).  Requiring
;; efrit-do ran `efrit-do--initialize' at load (or from
;; `after-init-hook'): it read the context ring file a second time,
;; beside the read `efrit-session-ensure' does, so every persisted item
;; sat in the ring twice, and it put `efrit-do--save-context' on
;; `kill-emacs-hook' beside `efrit-session-end', which already persists
;; the ring (lisp/core/efrit-session-metrics.el).  The replacement is
;; `efrit-session-ensure' in lisp/core/efrit-session.el: called from
;; `efrit-do--ensure-context-ring' and from `efrit-agent-mode', it
;; installs the hooks and reads the context once per Emacs.  Nothing
;; else called the four functions.  See attic/README.md.

;;; Code:

(require 'efrit-session-context)

;;; Context persistence

(defun efrit-do--save-context ()
  "Save context ring to file."
  (efrit-context-ring-persist))

(defun efrit-do--load-context ()
  "Load context ring from file."
  (efrit-context-ring-restore))

;;; Initialization

(defun efrit-do--initialize ()
  "Initialize the efrit-do context system."
  (efrit-do--load-context)
  (add-hook 'kill-emacs-hook #'efrit-do--save-context))

(defun efrit-do--uninitialize ()
  "Uninitialize the efrit-do context system."
  (efrit-do--save-context)
  (remove-hook 'kill-emacs-hook #'efrit-do--save-context))

;; efrit-do is loaded lazily, long after init: a hook added then never
;; runs, and the kill-emacs save was never installed
(if after-init-time
    (efrit-do--initialize)
  (add-hook 'after-init-hook #'efrit-do--initialize))

(provide 'efrit-do-init-legacy)

;;; efrit-do-init-legacy.el ends here
