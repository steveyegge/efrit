;;; efrit-ui.el --- Unified UI, monitoring, and performance for Efrit -*- lexical-binding: t -*-

;; Parked 2026-12-14 with the whole efrit-ui-* stack (adversarial
;; review, finding Q16).  Nothing under lisp/ required any of the five
;; files; they were reachable only through generated autoloads.  This
;; file defines `efrit-data-directory' a second time, without the
;; `defcustom' and its :set in lisp/core/efrit-config.el, and starts a
;; timer at load.  The live UI is lisp/interfaces/efrit-agent*.el; the
;; live dashboard is lisp/interfaces/efrit-agent-dashboard.el.
;; See attic/README.md.

;; Copyright (C) 2025 Steven Yegge

;; Author: Steven Yegge
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module consolidates all UI, monitoring, and performance functionality:
;; - Dashboard with session/TODO management (efrit-ui-dashboard)
;; - Performance optimization (caching, memory management) (efrit-ui-performance)
;; - Live TODO buffer and mode line indicator (efrit-ui-todos)
;; - Face definitions (efrit-ui-faces)
;;
;; Progress display lives in core/efrit-progress.el (event stream) and
;; interfaces/efrit-progress-buffer.el (per-session buffers); the legacy
;; efrit-ui-progress.el duplicate was removed (ef-d89).

;;; Code:

(require 'efrit-ui-faces)
(require 'efrit-ui-performance)
(require 'efrit-ui-dashboard)
(require 'efrit-ui-todos)

(defvar efrit-data-directory (expand-file-name ".efrit" user-emacs-directory)
  "Directory for efrit data storage.")

;;; Initialization

;; Start cleanup timer
(efrit-performance-start-cleanup-timer)

(provide 'efrit-ui)

;;; efrit-ui.el ends here
