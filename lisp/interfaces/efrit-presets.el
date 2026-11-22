;;; efrit-presets.el --- Choosing the approval level -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.23.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, convenience

;;; Commentary:

;; The dialog over `efrit-approval-levels' (efrit-approval.el): one
;; row per level with its explanation, the current one marked, and
;; the decision-model advisor as a checkbox, greyed out when no
;; decision backend is configured.  `efrit-preset-apply' (menu `P',
;; `/preset NAME') keeps its name from the days of careful / fast,
;; which it replaced (tzz, 2026-11-21: "manual, verify, auto, YOLO;
;; these 4 levels apply everywhere").

;;; Code:

(require 'cl-lib)
(require 'efrit-approval)

;;;; Commands

(defvar efrit-preset-current nil
  "Obsolete: the level is per session; see `efrit-approval-level'.")
(make-obsolete-variable 'efrit-preset-current 'efrit-approval-level "0.23.0")

(defun efrit-preset-apply (level)
  "Set this agent's approval LEVEL (manual, verify, auto, YOLO).
Interactively, the dialog (`efrit-approval-menu') when one can be
shown, else completion."
  (interactive
   (list (if (and (not noninteractive) (efrit-approval--menu-available-p))
             'menu
           (intern (completing-read
                    (format "Approval level (now %s): " (efrit-approval-level))
                    (mapcar (lambda (name) (format "%-7s %s" name (efrit-approval-level-property name :summary)))
                            (efrit-approval-level-names))
                    nil t nil nil (symbol-name (efrit-approval-level)))))))
  (efrit-approval-ensure-session)
  (cond
   ((eq level 'menu) (efrit-approval-menu-open))
   (t
    ;; a completion line "verify  edits free…" names the level first
    (let ((name (if (symbolp level) level (intern (car (split-string (format "%s" level)))))))
      (efrit-approval-set name)
      (message "efrit: %s" (efrit-approval-describe name))
      name))))

(defalias 'efrit-approval-choose #'efrit-preset-apply)

(defun efrit-approval-cycle ()
  "Move this agent to the next approval level, wrapping from YOLO to manual."
  (interactive)
  (let* ((names (efrit-approval-level-names))
         (next (or (cadr (memq (efrit-approval-level) names)) (car names))))
    (efrit-approval-set next)
    (message "efrit: %s" (efrit-approval-describe next))))

;;;; The dialog
;;
;; A transient: one row per level, the key, the name, and the
;; explanation wrapped under it, the current level marked; below, the
;; advisor checkbox, greyed out (inapt) when no decision backend
;; exists.  Choosing a level applies it and closes; the checkbox
;; toggles and stays.

(declare-function transient-define-prefix "transient")
(declare-function transient-setup "transient")
(declare-function efrit-approval-menu "efrit-presets")

(defvar efrit-approval--menu-buffer nil
  "The agent buffer the open dialog belongs to.")

(defun efrit-approval--menu-available-p ()
  "Non-nil when the transient dialog can be shown."
  (and (display-graphic-p) (require 'transient nil t) (efrit-approval--define-menu)))

(defcustom efrit-approval-menu-fill-column 72
  "Width the level explanations are wrapped to in the dialog."
  :type 'integer
  :group 'efrit-approval)

(defun efrit-approval--wrap (text indent)
  "TEXT filled to `efrit-approval-menu-fill-column', each line after INDENT."
  (with-temp-buffer
    (insert text)
    (let ((fill-column (- efrit-approval-menu-fill-column (length indent))))
      (fill-region (point-min) (point-max)))
    (replace-regexp-in-string "\n" (concat "\n" indent) (buffer-string))))

(defun efrit-approval--level-description (level)
  "The dialog row for LEVEL: name, summary, explanation; the current one marked."
  (let* ((current (with-current-buffer (or efrit-approval--menu-buffer (current-buffer))
                    (efrit-approval-level)))
         (now (eq level current))
         (title (format "%-7s %s%s" level (efrit-approval-level-property level :summary)
                        (if now "   ← now" ""))))
    (concat (propertize title 'face (if now 'transient-value 'transient-heading))
            "\n      "
            (propertize (efrit-approval--wrap (efrit-approval-level-property level :explain) "      ")
                        'face 'transient-inactive-value))))

(defun efrit-approval--advisor-description ()
  "The checkbox row: [x] / [ ], or the reason it is greyed out."
  (let* ((possible (efrit-approval-advisor-possible-p))
         (wanted (with-current-buffer (or efrit-approval--menu-buffer (current-buffer))
                   (efrit-approval-advisor-wanted-p)))
         (box (if (and possible wanted) "[x]" "[ ]"))
         (text (if possible
                   "ask the decision model as the reviewer's advisor (ADVISOR lines; the reviewer still decides)"
                 "decision model advisor: no decision backend configured (efrit-decisions-add-backend)")))
    (concat (propertize box 'face (if possible 'transient-value 'transient-inactive-value))
            " "
            (propertize text 'face (if possible 'default 'transient-inactive-value)))))

(defun efrit-approval--menu-heading ()
  "The dialog's first line."
  (with-current-buffer (or efrit-approval--menu-buffer (current-buffer))
    (format "Approval level for %s" (buffer-name))))

(defun efrit-approval--choose-and-close (level)
  "Apply LEVEL in the dialog's buffer."
  (with-current-buffer (or efrit-approval--menu-buffer (current-buffer))
    (efrit-approval-set level)
    (message "efrit: %s" (efrit-approval-describe level))))

(defun efrit-approval--menu-toggle-advisor ()
  "The checkbox's command, in the dialog's buffer; the dialog stays open."
  (interactive)
  (with-current-buffer (or efrit-approval--menu-buffer (current-buffer))
    (efrit-approval-toggle-advisor)))

(defun efrit-approval--define-menu ()
  "Define `efrit-approval-menu' once transient is loaded; non-nil when defined."
  (when (require 'transient nil t)
    (unless (fboundp 'efrit-approval-menu)
      (eval
       '(transient-define-prefix efrit-approval-menu ()
          "How much this agent may do without asking."
          [:description efrit-approval--menu-heading
           ["Level  (a key chooses and closes)"
            ("1" (lambda () (interactive) (efrit-approval--choose-and-close 'manual))
             :description (lambda () (efrit-approval--level-description 'manual)))
            ("2" (lambda () (interactive) (efrit-approval--choose-and-close 'verify))
             :description (lambda () (efrit-approval--level-description 'verify)))
            ("3" (lambda () (interactive) (efrit-approval--choose-and-close 'auto))
             :description (lambda () (efrit-approval--level-description 'auto)))
            ("4" (lambda () (interactive) (efrit-approval--choose-and-close 'YOLO))
             :description (lambda () (efrit-approval--level-description 'YOLO)))]
           ["Add-on"
            ("d" efrit-approval--menu-toggle-advisor
             :description efrit-approval--advisor-description
             :inapt-if-not efrit-approval-advisor-possible-p
             :transient t)]])
       t))
    (fboundp 'efrit-approval-menu)))

(defun efrit-approval-menu-open (&optional buffer)
  "Open the approval dialog for BUFFER (default the current agent buffer)."
  (interactive)
  (let ((buffer (or buffer (current-buffer))))
    (with-current-buffer buffer
      (efrit-approval-ensure-session)
      (unless (efrit-approval--session)
        (user-error "efrit: no agent session here")))
    (setq efrit-approval--menu-buffer buffer)
    (if (efrit-approval--menu-available-p)
        (transient-setup 'efrit-approval-menu)
      (with-current-buffer buffer (call-interactively #'efrit-preset-apply)))))

(defun efrit-approval-explain (&optional buffer)
  "Show what each approval level allows, for BUFFER's agent.
The dialog (`efrit-approval-menu') when it can be shown: its keys
still choose a level; `q' closes.  Else the explanations in a help
buffer.  Reached from the approval dropdown's \"Explain the levels…\"."
  (interactive)
  (let ((buffer (or buffer (current-buffer))))
    (if (with-current-buffer buffer (efrit-approval--menu-available-p))
        (efrit-approval-menu-open buffer)
      (with-help-window "*efrit approval levels*"
        (with-current-buffer standard-output
          (insert (format "Approval level of %s: %s\n\n" (buffer-name buffer)
                          (with-current-buffer buffer (efrit-approval-level))))
          (dolist (level (efrit-approval-level-names))
            (insert (format "%-7s %s\n" level (efrit-approval-level-property level :summary)))
            (insert "        " (efrit-approval--wrap (efrit-approval-level-property level :explain) "        ")
                    "\n\n")))))))

(provide 'efrit-presets)

;;; efrit-presets.el ends here
