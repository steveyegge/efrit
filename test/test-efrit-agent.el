;;; test-efrit-agent.el --- Tests for efrit-agent buffer -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;;; Commentary:
;; Comprehensive tests for the efrit-agent buffer module.
;; Tests cover:
;; - Buffer creation and mode activation
;; - Header rendering with all status types
;; - Task section with various TODO states
;; - Activity section with tool calls
;; - Input section interaction
;; - Session lifecycle
;; - Status transitions

;;; Code:

(require 'ert)
(require 'efrit-agent)

;;; Test helpers

(defmacro with-efrit-agent-test-buffer (&rest body)
  "Execute BODY with a clean efrit-agent buffer."
  (declare (indent 0) (debug t))
  `(let ((efrit-agent-auto-show nil))  ; Don't try to display buffer
     (with-current-buffer (efrit-agent--get-buffer)
       (let ((inhibit-read-only t))
         (erase-buffer))
       (efrit-agent-mode)
       ;; Reset state
       (setq efrit-agent--session-id nil)
       (setq efrit-agent--command nil)
       (setq efrit-agent--status 'idle)
       (setq efrit-agent--start-time nil)
       (setq efrit-agent--todos nil)
       (setq efrit-agent--activities nil)
       (setq efrit-agent--pending-question nil)
       (setq efrit-agent--expanded-items (make-hash-table :test 'equal))
       ,@body)))

;;; Submitting while a turn runs

(defun efrit-agent--get-input-raw ()
  "The input text with trailing whitespace kept (the trimmed getter hides list edits)."
  (buffer-substring-no-properties efrit-agent--input-start (point-max)))

(defun test-efrit-agent--type (text)
  "Put TEXT into the input region."
  (efrit-agent--clear-input)
  (goto-char (point-max))
  (insert text))

(ert-deftest test-efrit-agent-past-turn-folds-under-one-header ()
  "When a turn ends, its tool rows and notes fold under one summary line
placed where the first of them was; the answer after them stays
visible; RET on the header opens them (between header and answer) and
closes them again; a turn paused on a question is not folded; the
next turn's rows are untouched by the previous fold."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session))
          (efrit-agent-question-menu nil))
      (cl-letf (((symbol-function 'efrit-agent--auto-save-session) #'ignore))
        (efrit-agent--add-user-message "fix the spinner")
        (let ((id (efrit-agent-show-tool-start "read_file" nil)))
          (efrit-agent-show-tool-result id "ok" t 0.1))
        (efrit-agent--append-to-conversation
         (concat (propertize "  ⛨ eval_sexp: granted" 'face 'shadow) "\n") '(efrit-type sandbox-note))
        (let ((id (efrit-agent-show-tool-start "review" nil)))
          (efrit-agent-show-tool-result id "approved" t 0.3))
        (efrit-agent-stream-content "The spinner is gone.")
        (efrit-agent-stream-end)
        (efrit-repl-session-set-status session 'idle)
        (efrit-agent--on-turn-complete session "end_turn")
        (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
               (header (text-property-any (point-min) (point-max) 'efrit-type 'turn-fold))
               (tool (text-property-any (point-min) (point-max) 'efrit-type 'tool-call)))
          (should header)
          (should (string-match-p "1 step · 1 review" text))
          ;; the rows are hidden, the answer and the user line are not
          (should (eq 'efrit-turn-work (get-text-property tool 'invisible)))
          (should-not (get-text-property (text-property-any (point-min) (point-max) 'efrit-type 'claude-message) 'invisible))
          (should-not (get-text-property (text-property-any (point-min) (point-max) 'efrit-type 'user-message) 'invisible))
          ;; the header sits before the rows, after the user line
          (should (< (text-property-any (point-min) (point-max) 'efrit-type 'user-message) header tool))
          ;; open: rows visible, header glyph flips; close again
          (goto-char header)
          (efrit-agent-toggle-expand)
          (should-not (get-text-property (text-property-any (point-min) (point-max) 'efrit-type 'tool-call) 'invisible))
          (should (get-text-property (text-property-any (point-min) (point-max) 'efrit-type 'turn-fold) 'efrit-fold-open))
          (goto-char (text-property-any (point-min) (point-max) 'efrit-type 'turn-fold))
          (efrit-agent-toggle-expand)
          (should (eq 'efrit-turn-work (get-text-property (text-property-any (point-min) (point-max) 'efrit-type 'tool-call) 'invisible))))
        ;; work after the answer (the session_complete row) does not
        ;; pull the answer into the fold: only the work before it folds
        (efrit-agent--add-user-message "which option?")
        (let ((id (efrit-agent-show-tool-start "read_file" nil)))
          (efrit-agent-show-tool-result id "ok" t 0.1))
        (efrit-agent-stream-content "Options: 1) keep; 2) drop.")
        (efrit-agent-stream-end)
        (let ((id (efrit-agent-show-tool-start "session_complete" nil)))
          (efrit-agent-show-tool-result id "done" t 0.1))
        (efrit-repl-session-set-status session 'idle)
        (efrit-agent--on-turn-complete session "end_turn")
        (let ((answers nil) (pos (point-min)))
          (while (setq pos (text-property-any pos (point-max) 'efrit-type 'claude-message))
            (push (get-text-property pos 'invisible) answers)
            (setq pos (or (next-single-property-change pos 'efrit-type) (point-max))))
          (should (= 2 (length answers)))
          (should-not (cl-some #'identity answers))
          (should (string-match-p "Options: 1) keep" (buffer-substring-no-properties (point-min) (point-max)))))
        ;; a third turn that pauses on a question is left open
        (efrit-agent--add-user-message "and the header?")
        (let ((id (efrit-agent-show-tool-start "read_file" nil)))
          (efrit-agent-show-tool-result id "ok" t 0.1))
        (efrit-agent--on-turn-complete session "waiting-for-user")
        (let ((folds 0) (pos (point-min)))
          (while (setq pos (text-property-any pos (point-max) 'efrit-type 'turn-fold))
            (cl-incf folds) (setq pos (or (next-single-property-change pos 'efrit-id) (point-max))))
          (should (= 2 folds)))))))

(ert-deftest test-efrit-agent-fold-keeps-long-prose-between-tool-rounds ()
  "A long answer between two tool rounds stays visible: the work before
it and the work after it fold separately, short narration folds with
the work next to it, and the sign-off at the end is never folded.
The gnus batch turns (clock in, analysis, clock out, one-line sign-off)
showed only the sign-off on 2026-10-26."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session))
          (efrit-agent-question-menu nil)
          (efrit-agent-fold-narration-max-lines 3))
      (cl-letf (((symbol-function 'efrit-agent--auto-save-session) #'ignore))
        (efrit-agent--add-user-message "analyze articles 1-12")
        (let ((id (efrit-agent-show-tool-start "review" nil)))
          (efrit-agent-show-tool-result id "approved" t 0.1))
        (efrit-agent-stream-content "Clocking in.")
        (efrit-agent-stream-end)
        (let ((id (efrit-agent-show-tool-start "eval_sexp" nil)))
          (efrit-agent-show-tool-result id "t" t 0.1))
        (efrit-agent-stream-content
         (mapconcat (lambda (n) (format "Sep %d — digest %d summary line." n n))
                    (number-sequence 15 26) "\n\n"))
        (efrit-agent-stream-end)
        (let ((id (efrit-agent-show-tool-start "review" nil)))
          (efrit-agent-show-tool-result id "approved" t 0.1))
        (let ((id (efrit-agent-show-tool-start "eval_sexp" nil)))
          (efrit-agent-show-tool-result id "t" t 0.1))
        (efrit-agent-stream-content "Batch 1 done; clock closed.")
        (efrit-agent-stream-end)
        (efrit-repl-session-set-status session 'idle)
        (efrit-agent--on-turn-complete session "end_turn")
        (let ((prose nil) (folds 0) (pos (point-min)))
          (while (setq pos (text-property-any pos (point-max) 'efrit-type 'claude-message))
            (push (cons (string-trim (buffer-substring-no-properties
                                      pos (next-single-property-change pos 'efrit-type)))
                        (get-text-property pos 'invisible))
                  prose)
            (setq pos (next-single-property-change pos 'efrit-type)))
          (setq prose (nreverse prose))
          (should (= 3 (length prose)))
          ;; narration folds, the analysis and the sign-off do not
          (should (eq 'efrit-turn-work (cdr (nth 0 prose))))
          (should (string-prefix-p "Clocking in" (car (nth 0 prose))))
          (should-not (cdr (nth 1 prose)))
          (should (string-match-p "Sep 26 — digest 26" (car (nth 1 prose))))
          (should-not (cdr (nth 2 prose)))
          (should (string-prefix-p "Batch 1 done" (car (nth 2 prose))))
          (setq pos (point-min))
          (while (setq pos (text-property-any pos (point-max) 'efrit-type 'turn-fold))
            (cl-incf folds) (setq pos (or (next-single-property-change pos 'efrit-id) (point-max))))
          (should (= 2 folds))
          ;; every tool row is hidden under one of the two folds
          (setq pos (point-min))
          (while (setq pos (text-property-any pos (point-max) 'efrit-type 'tool-call))
            (should (eq 'efrit-turn-work (get-text-property pos 'invisible)))
            (should (get-text-property pos 'efrit-fold))
            (setq pos (or (next-single-property-change pos 'efrit-type) (point-max)))))))))

(ert-deftest test-efrit-agent-heading-split-over-chunks-is-one-colour ()
  "Under `global-font-lock-mode' the agent buffer keeps font-lock off, and
a bold heading that arrives in two stream chunks ends with the same
composed face on both halves even when `face' was stripped between
them (what a font-lock pass with no keywords does)."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((global-font-lock-mode t))
      (efrit-agent-mode)
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (should-not font-lock-mode))
    (cl-letf (((symbol-function 'efrit-agent--auto-save-session) #'ignore))
      (efrit-agent--add-user-message "q")
      (efrit-agent-stream-content "Intro.\n\n**Oct 23 (the one to read in ")
      (let ((inhibit-read-only t))
        (remove-list-of-text-properties (point-min) (point-max) '(face)))
      (efrit-agent-stream-content "full):**\n• Bloomberg.\n")
      (efrit-agent-stream-end))
    (goto-char (point-min))
    (search-forward "Oct 23")
    (let ((head (get-text-property (match-beginning 0) 'face)))
      (search-forward "full")
      (should (equal head (get-text-property (match-beginning 0) 'face)))
      (should (memq 'efrit-markdown-bold head))
      (should (memq 'efrit-agent-claude-message head)))))

(ert-deftest test-efrit-agent-fold-keeps-tool-body-state ()
  "Folding a turn and opening it again leaves each tool row as it was:
a collapsed body stays hidden under its own `efrit-tool-body'
invisibility with the arrow pointing right, an expanded body stays
shown with the arrow down.  The first fold wrote `efrit-turn-work'
over the body's own invisibility, so opening the turn showed every
body while the arrows said collapsed (2026-11-10)."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session))
          (efrit-agent-question-menu nil)
          (efrit-agent-display-mode 'smart))
      (cl-letf (((symbol-function 'efrit-agent--auto-save-session) #'ignore))
        (efrit-agent--add-user-message "scan")
        (let ((a (efrit-agent-show-tool-start "buffer_scan" nil))
              (b (efrit-agent-show-tool-start "read_file" nil)))
          (efrit-agent-show-tool-result a "ok a" t 0.1)
          (efrit-agent-show-tool-result b "ok b" t 0.1)
          ;; the user expands b before the turn ends
          (goto-char (car (efrit-agent--find-tool-region b)))
          (efrit-agent--toggle-tool-expansion)
          (should (get-text-property (point) 'efrit-tool-expanded))
          (efrit-agent-stream-content "Done.")
          (efrit-agent-stream-end)
          (efrit-repl-session-set-status session 'idle)
          (efrit-agent--on-turn-complete session "end_turn")
          ;; open the turn fold
          (goto-char (text-property-any (point-min) (point-max) 'efrit-type 'turn-fold))
          (efrit-agent-fold-toggle)
          (cl-flet ((row-state (id)
                      (let* ((region (efrit-agent--find-tool-region id))
                             (body (efrit-agent--tool-body-bounds (car region) (cdr region)))
                             (glyph (save-excursion (goto-char (car region)) (skip-chars-forward " ")
                                                    (string (char-after)))))
                        (list (get-text-property (car region) 'efrit-tool-expanded)
                              (and body (get-text-property (car body) 'invisible))
                              glyph))))
            ;; a: collapsed, body hidden by its own property, arrow right
            (should (equal (list nil 'efrit-tool-body (efrit-agent--char 'expand-collapsed)) (row-state a)))
            ;; b: expanded, body visible, arrow down
            (should (equal (list t nil (efrit-agent--char 'expand-expanded)) (row-state b)))
            ;; one click on a opens it: arrow and body agree
            (goto-char (car (efrit-agent--find-tool-region a)))
            (efrit-agent--toggle-tool-expansion)
            (should (equal (list t nil (efrit-agent--char 'expand-expanded)) (row-state a)))))))))

(ert-deftest test-efrit-agent-fold-toggle-recursive-follows-the-rows ()
  "C-u RET on a folded turn opens it and expands every tool row inside;
C-u RET again closes it and collapses them.  Plain RET leaves the rows
as they were.  The user's per-row choice is recorded, as a single
toggle records it."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session))
          (efrit-agent-question-menu nil)
          (efrit-agent-display-mode 'smart))
      (cl-letf (((symbol-function 'efrit-agent--auto-save-session) #'ignore))
        (efrit-agent--add-user-message "scan")
        (let ((a (efrit-agent-show-tool-start "buffer_scan" nil))
              (b (efrit-agent-show-tool-start "read_file" nil)))
          (efrit-agent-show-tool-result a "ok a" t 0.1)
          (efrit-agent-show-tool-result b "ok b" t 0.1)
          (efrit-agent-stream-content "Done.")
          (efrit-agent-stream-end)
          (efrit-repl-session-set-status session 'idle)
          (efrit-agent--on-turn-complete session "end_turn")
          (cl-flet ((expanded (id) (and (get-text-property (car (efrit-agent--find-tool-region id))
                                                           'efrit-tool-expanded)
                                        t))
                    (fold () (goto-char (text-property-any (point-min) (point-max) 'efrit-type 'turn-fold))))
            (should-not (expanded a))
            (should-not (expanded b))
            ;; C-u RET: open and expand all
            (fold)
            (efrit-agent-toggle-expand '(4))
            (should (get-text-property (point) 'efrit-fold-open))
            (should (expanded a))
            (should (expanded b))
            (when efrit-agent--expansion-state
              (should (gethash a efrit-agent--expansion-state)))
            ;; C-u RET: close and collapse all
            (fold)
            (efrit-agent-toggle-expand '(4))
            (should-not (get-text-property (point) 'efrit-fold-open))
            (should-not (expanded a))
            (should-not (expanded b))
            ;; plain RET opens the turn, the rows stay collapsed
            (fold)
            (efrit-agent-toggle-expand)
            (should (get-text-property (point) 'efrit-fold-open))
            (should-not (expanded a))
            (should-not (expanded b))))))))

(ert-deftest test-efrit-agent-question-options-are-widgets ()
  "A question's options are wid-edit widgets, one per line: a push-button
each for a single choice (pressing one answers), checkboxes plus a
Submit button for a multi question (Submit answers with the checked
set)."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session)) (sent nil)
          (efrit-agent-question-menu nil))
      (cl-letf (((symbol-function 'efrit-agent--repl-send)
                 (lambda (input &optional _api) (push input sent) t)))
        (efrit-repl-session-set-status session 'waiting)
        (efrit-agent-show-question "Colour?" '("red" "blue" "green") (current-buffer))
        (let ((buttons nil))
          (save-excursion
            (goto-char (point-min))
            (while (let ((w (widget-at (point))))
                     (when (and w (eq (widget-type w) 'push-button)) (push w buttons))
                     (not (eobp)))
              (forward-char)))
          (should (= 3 (length (cl-remove-duplicates buttons))))
          ;; one per line
          (should (string-match-p "1  red\\][^\n]*\n[^\n]*2  blue\\][^\n]*\n[^\n]*3  green\\]"
                                  (buffer-substring-no-properties (point-min) (point-max))))
          (widget-apply (car (last buttons)) :notify (car (last buttons)) nil))
        (should (equal '("red") sent))
        ;; multi: checkboxes and Submit
        (setq sent nil)
        (efrit-repl-session-set-status session 'waiting)
        (efrit-agent-show-question "Which?" '("a" "b" "c") (current-buffer) t)
        (should (= 3 (length efrit-agent--option-widgets)))
        ;; the keys on a checkbox toggle it (RET/SPC/x -> widget-button-press)
        (let ((box (nth 0 efrit-agent--option-widgets)))
          (goto-char (widget-get box :from))
          (dolist (key '("RET" "SPC" "x"))
            (should (eq #'widget-button-press (key-binding (kbd key)))))
          (should (eq #'widget-button-click (key-binding [mouse-1])))
          (widget-button-press (point))
          (should (eq t (widget-value box))))
        (widget-value-set (nth 2 efrit-agent--option-widgets) t)
        ;; All: checks the rest; All again: clears; None: clears
        (efrit-agent--toggle-all-options)
        (should (cl-every #'widget-value efrit-agent--option-widgets))
        (efrit-agent--toggle-all-options)
        (should (cl-notany #'widget-value efrit-agent--option-widgets))
        (efrit-agent--toggle-all-options)
        (efrit-agent--toggle-all-options 'none)
        (should (cl-notany #'widget-value efrit-agent--option-widgets))
        (should (string-match-p "\\[Submit\\]  \\[All\\]  \\[None\\]" (buffer-substring-no-properties (point-min) (point-max))))
        (widget-value-set (nth 0 efrit-agent--option-widgets) t)
        (widget-value-set (nth 2 efrit-agent--option-widgets) t)
        ;; typing in the input still works: no widget-before-change guard
        (goto-char (point-max))
        (should-not (memq #'widget-before-change before-change-functions))
        (insert "all")
        (should (equal "all" (efrit-agent--get-input)))
        (efrit-agent--clear-input)
        (efrit-agent--submit-checked-options)
        (should (equal '("a; c") sent))))))

(ert-deftest test-efrit-agent-multi-question-answers-with-the-chosen-set ()
  "A multi question opens the chooser with toggles; the menu's answer (a
list) is sent as the options joined by \"; \"; an empty set says none;
a single-choice menu answer maps to the option number."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session))
          (sent nil) (opened nil)
          (efrit-agent-question-menu t))
      (cl-letf (((symbol-function 'efrit-agent--repl-send)
                 (lambda (input &optional _api) (push input sent) t))
                ((symbol-function 'efrit-agent-question-menu-available-p) (lambda () t))
                ((symbol-function 'efrit-choice-open)
                 (cl-function (lambda (heading items cb &key multi &allow-other-keys)
                                (setq opened (list heading (mapcar (lambda (i) (nth 1 i)) items) multi cb))
                                t)))
                ((symbol-function 'run-at-time) (lambda (_s _r fn &rest args) (apply fn args) nil)))
        (efrit-repl-session-set-status session 'waiting)
        (efrit-agent-show-question "Which to adopt?" '("alpha" "beta" "gamma") (current-buffer) t)
        (should (eq t (nth 2 opened)))
        (should (equal '("alpha" "beta" "gamma") (nth 1 opened)))
        ;; the menu answers with a set
        (funcall (nth 3 opened) '("alpha" "gamma"))
        (should (equal '("alpha; gamma") sent))
        ;; single choice: the menu's value is the option text -> its number
        (setq sent nil)
        (efrit-repl-session-set-status session 'waiting)
        (efrit-agent-show-question "Colour?" '("red" "blue") (current-buffer))
        (should-not (nth 2 opened))
        (funcall (nth 3 opened) "blue")
        (should (equal '("blue") sent))))))

(ert-deftest test-efrit-agent-fold-history-folds-earlier-turns ()
  "A buffer with several finished turns and no folds (a transcript from
before the fold, or across a reload) gets one fold per earlier turn
from `efrit-agent-fold-history'; the last turn stays open unless asked;
the invisibility spec is restored when missing."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (remove-from-invisibility-spec 'efrit-turn-work)
    (dotimes (i 3)
      (efrit-agent--add-user-message (format "turn %d" i))
      (let ((id (efrit-agent-show-tool-start "read_file" nil)))
        (efrit-agent-show-tool-result id "ok" t 0.1))
      (efrit-agent-stream-content (format "answer %d" i))
      (efrit-agent-stream-end))
    (should (= 2 (efrit-agent-fold-history)))
    (should (memq 'efrit-turn-work buffer-invisibility-spec))
    (let ((folds 0) (pos (point-min)))
      (while (setq pos (text-property-any pos (point-max) 'efrit-type 'turn-fold))
        (cl-incf folds) (setq pos (or (next-single-property-change pos 'efrit-id) (point-max))))
      (should (= 2 folds)))
    ;; the last turn's row is still visible
    (let ((last-user (car (last (efrit-agent-fold--turn-starts)))))
      (should-not (get-text-property (text-property-any last-user (point-max) 'efrit-type 'tool-call) 'invisible)))
    (should (= 1 (efrit-agent-fold-history t)))
    (should (= 0 (efrit-agent-fold-history t)))))

(ert-deftest test-efrit-agent-prose-choices-become-a-question ()
  "A turn whose final message lists choices and asks which leaves the
session waiting with a pending question built from the list, so 1
answers it as an option; a final message without choices does not."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session))
          (sent nil)
          (efrit-agent-question-menu nil))
      (cl-letf (((symbol-function 'efrit-agent--repl-send)
                 (lambda (input &optional _api) (push input sent) t))
                ((symbol-function 'efrit-agent--auto-save-session) #'ignore))
        (efrit-repl-session-add-assistant-message
         session "Two ways:\n1. Enable it globally. Cheap.\n2. Skip it.\nWhich one?")
        (efrit-agent--on-turn-complete session "end_turn")
        (should (eq 'waiting (efrit-repl-session-status session)))
        (should (equal '("Enable it globally" "Skip it") (cadr efrit-agent--pending-question)))
        (should (efrit-agent-input--option-available-p 2))
        ;; 1 picks the first option and sends it as the answer
        (efrit-agent-input-select-option 1)
        (should (equal '("Enable it globally") sent))
        ;; a plain ending leaves nothing pending (the loop, not this
        ;; callback, sets the session idle)
        (setq efrit-agent--pending-question nil)
        (efrit-repl-session-set-status session 'idle)
        (efrit-repl-session-add-assistant-message session "All done. Nothing else to change.")
        (efrit-agent--on-turn-complete session "end_turn")
        (should (eq 'idle (efrit-repl-session-status session)))
        (should-not efrit-agent--pending-question)))))

(ert-deftest test-efrit-agent-busy-submit-steers-then-queues ()
  "RET on a busy session steers, M-RET queues, both show the line at once
with their own prefix; the queue drains in order when the turn ends,
turning the waiting mark into a sent one, and keeps the user's draft;
a failed turn holds the queue.  `efrit-submit' from Lisp returns nil
on a busy session without drawing anything."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session))
          (sent nil) (events nil))
      (cl-letf (((symbol-function 'efrit-agent--repl-send)
                 (lambda (input &optional _api) (push input sent) t))
                ((symbol-function 'run-at-time)
                 (lambda (_s _r fn &rest args) (apply fn args) nil))
                ((symbol-function 'efrit-agent-display) #'ignore))
        (efrit-subscribe 'steer (lambda (e) (push (cons 'steer (alist-get :text e)) events)))
        (efrit-subscribe 'queued (lambda (e) (push (cons 'queued (alist-get :text e)) events)))
        (unwind-protect
            (progn
              (efrit-repl-loop-hold session)
              ;; M-RET: queued, drawn with the waiting prefix, input cleared
              (test-efrit-agent--type "second thing")
              (efrit-agent-input-send-override)
              (should (equal '("second thing") (efrit-repl-session-queue session)))
              (should (equal "" (efrit-agent--get-input)))
              (should (efrit-agent--find-user-message "second thing" 'queued))
              (should (equal '(queued . "second thing") (car events)))
              (should-not sent)
              ;; RET: steer event, drawn as a steer line (the default
              ;; since 2026-10-20: mid-turn input is a correction)
              (test-efrit-agent--type "and be brief")
              (efrit-agent-input-send)
              (should (equal '(steer . "and be brief") (car events)))
              (should (efrit-agent--find-user-message "and be brief" 'steer))
              (should-not sent)
              ;; Lisp callers get nil and nothing drawn
              (should-not (efrit-submit "from lisp"))
              (should-not (efrit-agent--find-user-message "from lisp" nil))
              ;; Another queued one, then a draft the user is typing
              (test-efrit-agent--type "third thing")
              (efrit-agent-input-send-override)
              (test-efrit-agent--type "draft in progress")
              ;; A failed turn holds the queue
              (efrit-repl-loop-release session)
              (efrit-agent--on-turn-complete session "api-error")
              (should-not sent)
              (should (= 2 (length (efrit-repl-session-queue session))))
              ;; A good turn sends the oldest, keeps the draft, remarks the line
              ;; (one per turn with merging off)
              (let ((efrit-agent-queue-merge nil))
                (efrit-agent--on-turn-complete session "end_turn"))
              (should (equal '("second thing") sent))
              (should (equal '("third thing") (efrit-repl-session-queue session)))
              (should (equal "draft in progress" (efrit-agent--get-input)))
              (should-not (efrit-agent--find-user-message "second thing" 'queued))
              (should (efrit-agent--find-user-message "second thing" nil))
              ;; Resume sends the next by hand
              (efrit-agent-queue-resume)
              (should (equal '("third thing" "second thing") sent))
              (should-not (efrit-repl-session-queue session))
              ;; Undo history holds only the draft
              (should (equal (list (cons (marker-position efrit-agent--input-start) (point-max)))
                             buffer-undo-list))
              ;; Merging on (the default): the whole queue is one turn,
              ;; joined with blank lines, every line remarked as sent
              (setq sent nil)
              (efrit-repl-loop-hold session)
              (dolist (text '("part one" "part two" "part three"))
                (test-efrit-agent--type text)
                (efrit-agent-input-send-override))
              (should (= 3 (length (efrit-repl-session-queue session))))
              (efrit-repl-loop-release session)
              (let ((efrit-agent-queue-merge t))
                (efrit-agent--on-turn-complete session "end_turn"))
              (should (equal '("part one\n\npart two\n\npart three") sent))
              (should-not (efrit-repl-session-queue session))
              (dolist (text '("part one" "part two" "part three"))
                (should-not (efrit-agent--find-user-message text 'queued))
                (should (efrit-agent--find-user-message text nil)))
              ;; A single queued input is sent as itself either way
              (setq sent nil)
              (efrit-repl-session-enqueue session "alone")
              (let ((efrit-agent-queue-merge t))
                (efrit-agent-queue-resume))
              (should (equal '("alone") sent)))
          (dolist (type '(steer queued))
            (dolist (fn (cdr (assq type efrit-events--subscribers)))
              (unless (symbolp fn) (efrit-unsubscribe type fn)))))))))

(ert-deftest test-efrit-agent-fold-is-invisible-and-isearch-opens ()
  "A collapsed tool body stays in the buffer as invisible text; toggling
flips visibility and the glyph in place; the isearch predicate skips,
opens, or accepts hidden matches per `search-invisible', and cleanup
folds back what it opened unless point is there."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let* ((efrit-agent-display-mode 'minimal)
           (id (efrit-agent--add-tool-call "eval_sexp" '(("expr" . "(+ 1 1)")))))
      (efrit-agent--update-tool-result id "the-hidden-answer" t 0.2)
      (let* ((region (efrit-agent--find-tool-region id))
             (body (efrit-agent--tool-body-bounds (car region) (cdr region))))
        (should body)
        (should (string-match-p "the-hidden-answer" (buffer-substring (car body) (cdr body))))
        (should (eq 'efrit-tool-body (get-text-property (car body) 'invisible)))
        (should-not (get-text-property (car region) 'efrit-tool-expanded))
        ;; Toggle in place: same region start, glyph flips, body visible
        (goto-char (car region))
        (should (efrit-agent--toggle-tool-expansion))
        (should (get-text-property (car region) 'efrit-tool-expanded))
        (should-not (get-text-property (car body) 'invisible))
        (should (string-match-p (regexp-quote (efrit-agent--char 'expand-expanded))
                                (buffer-substring (car region) (+ (car region) 6))))
        (efrit-agent--toggle-tool-expansion)
        (should (eq 'efrit-tool-body (get-text-property (car body) 'invisible)))
        ;; isearch predicate
        (let ((m (save-excursion (goto-char (car body)) (search-forward "hidden") (point))))
          (let ((search-invisible nil))
            (should-not (efrit-agent--isearch-filter (- m 6) m)))
          (let ((search-invisible t))
            (should (efrit-agent--isearch-filter (- m 6) m))
            (should (get-text-property (car body) 'invisible)))
          (let ((search-invisible 'open))
            (should (efrit-agent--isearch-filter (- m 6) m))
            (should-not (get-text-property (car body) 'invisible))
            (should (equal (list id) efrit-agent--isearch-opened)))
          ;; Cleanup with point elsewhere folds it back
          (goto-char (point-max))
          (efrit-agent--isearch-cleanup)
          (should (get-text-property (car body) 'invisible))
          (should-not efrit-agent--isearch-opened)
          ;; Cleanup with point on the match keeps it open
          (let ((search-invisible 'open)) (efrit-agent--isearch-filter (- m 6) m))
          (goto-char m)
          (efrit-agent--isearch-cleanup)
          (should-not (get-text-property (car body) 'invisible)))
        ;; The mode set the buffer up
        (should (eq isearch-filter-predicate #'efrit-agent--isearch-filter))
        (should (memq 'efrit-tool-body buffer-invisibility-spec))))))

(ert-deftest test-efrit-agent-prompt-region-survives-tool-rerenders-and-folds ()
  "A tool row's region never reaches past the conversation end, so a
re-render (display hint, result update) cannot delete the separator,
the prompt or typed input; and a stray `invisible' property on the tail
is removed by the next render (2026-10-16: the bottom of the buffer went
blank until the next send)."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let* ((efrit-agent-display-mode 'minimal)
           (id (efrit-agent--add-tool-call "eval_sexp" '(("expr" . "(+ 1 1)")))))
      (test-efrit-agent--type "half-typed question")
      ;; the last row in the buffer: without the clamp its region would
      ;; run to point-max
      (let ((region (efrit-agent--find-tool-region id)))
        (should (<= (cdr region) (marker-position efrit-agent--conversation-end))))
      (efrit-agent--update-tool-result id "two" t 0.1)
      (should (equal "half-typed question" (efrit-agent--get-input-raw)))
      (should (save-excursion (goto-char efrit-agent--input-start)
                              (looking-back "> " (- (point) 2))))
      (should (text-property-any (point-min) (point-max) 'efrit-agent-separator t))
      ;; invisibility that leaks onto the tail is uncovered by a render
      (let ((inhibit-read-only t))
        (put-text-property efrit-agent--conversation-end (point-max) 'invisible 'efrit-tool-body))
      (efrit-agent--append-to-conversation "note\n")
      (should-not (text-property-not-all efrit-agent--conversation-end (point-max) 'invisible nil))
      (should (equal "half-typed question" (efrit-agent--get-input-raw))))))

(ert-deftest test-efrit-agent-merges-a-run-of-the-same-read-tool ()
  "Three elisp_docs calls in a row become one row `elisp_docs ×3' whose
summary lists each call's target and whose body holds each call; the
row keeps the first call's id, so its fold toggles as one.  The
read-only review notes between them merge into one note naming each
tool once.  A different tool, an eval, or a failed call starts a new
row.  tzz, 2026-11-12: \"merge sequential calls to the same tool\"."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let* ((efrit-agent-display-mode 'minimal)
           (efrit-agent-merge-tool-runs t)
           (efrit-agent-show-review-skips t)
           (sym (lambda (name) (let ((h (make-hash-table :test 'equal))) (puthash "symbol" name h) h)))
           (note (lambda (reason) (efrit-agent--on-review-skipped `((:reason . ,reason)))))
           (call (lambda (tool input result &optional ok)
                   (let ((id (efrit-agent--add-tool-call tool input)))
                     (efrit-agent--update-tool-result id result (if (eq ok 'fail) nil t) 0.1)
                     id)))
           (rows (lambda ()
                   (let ((ids nil) (pos (point-min)))
                     (while (< pos (marker-position efrit-agent--conversation-end))
                       (when (and (eq (get-text-property pos 'efrit-type) 'tool-call)
                                  (not (member (get-text-property pos 'efrit-id) ids)))
                         (push (get-text-property pos 'efrit-id) ids))
                       (setq pos (or (next-single-property-change pos 'efrit-id) (point-max))))
                     (nreverse ids))))
           (text (lambda () (buffer-substring-no-properties (point-min) (marker-position efrit-agent--conversation-end)))))
      (efrit-agent--add-user-message "how do I set up doc-view?")
      (funcall note "read-only turn (search_content, elisp_docs)")
      (funcall call "search_content" '(("pattern" . "doc-view") ("path" . "/x/emacs")) "{\"matches\":[]}")
      (let ((first (funcall call "elisp_docs" (funcall sym "doc-view-pdf->png-converter-function") "{\"docstring\":\"Function to call\"}")))
        (funcall note "read-only turn (elisp_docs, read_file)")
        (funcall call "elisp_docs" (funcall sym "doc-view-mupdf-use-svg") "{\"docstring\":\"Whether svg\"}")
        (funcall call "elisp_docs" (funcall sym "doc-view-pdfdraw-program") "{\"docstring\":\"Name of mutool\"}")
        ;; one row for the three, under the first id
        (should (= 2 (length (funcall rows))))
        (should (equal first (cadr (funcall rows))))
        ;; the row is chopped to the window; the full summary is in
        ;; the row's property
        (should (string-match-p "elisp_docs ×3 .*doc-view-pdf->png-converter-function, doc-view-mu" (funcall text)))
        (should (equal "doc-view-pdf->png-converter-function, doc-view-mupdf-use-svg, doc-view-pdfdraw-program"
                       (efrit-agent--merged-summary "elisp_docs"
                                                    (get-text-property (car (efrit-agent--find-tool-region first)) 'efrit-tool-merged))))
        ;; the body carries each call
        (let ((region (efrit-agent--find-tool-region first)))
          (should (= 3 (length (get-text-property (car region) 'efrit-tool-merged))))
          (should (string-match-p "1/3" (buffer-substring-no-properties (car region) (cdr region))))
          (should (string-match-p "Name of mutool" (buffer-substring-no-properties (car region) (cdr region)))))
        ;; the two notes became one, each tool once
        (should (= 1 (cl-count-if (lambda (l) (string-match-p "not reviewed" l))
                                  (split-string (funcall text) "\n"))))
        (should (string-match-p "not reviewed: read-only turn (search_content, elisp_docs, read_file)" (funcall text)))
        ;; the merged row folds and unfolds as one
        (should (efrit-agent--set-tool-expanded first t))
        (let ((region (efrit-agent--find-tool-region first)))
          (should-not (text-property-any (car region) (cdr region) 'invisible 'efrit-tool-body)))
        ;; a different read tool: its own row; a fourth elisp_docs after it: a new run
        (funcall call "read_file" '(("path" . "/x/a.el")) "text")
        (funcall call "elisp_docs" (funcall sym "mailcap-user-mime-data") "{}")
        (should (= 4 (length (funcall rows))))
        ;; an eval never merges, even with an eval before it
        (funcall call "eval_sexp" '(("expr" . "(+ 1 1)")) "2")
        (funcall call "eval_sexp" '(("expr" . "(+ 2 2)")) "4")
        (should (= 6 (length (funcall rows))))
        ;; a failed call stays apart from the successful one before it
        (funcall call "elisp_docs" (funcall sym "a") "{}")
        (funcall call "elisp_docs" (funcall sym "b") "Error: no such symbol" 'fail)
        (should (= 8 (length (funcall rows))))
        ;; the fold summary counts the merged row once
        (let ((bounds (efrit-agent-fold--last-turn-bounds)))
          (should (string-match-p "\\`8 steps" (efrit-agent-fold--summary (car bounds) (cdr bounds)))))))))

(ert-deftest test-efrit-agent-copy-last-output-and-restart ()
  "Copy-last-output takes the newest answer wherever point is; restart
gives a fresh session in the same windows and drops the queue."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session))
          (kill-ring nil))
      (efrit-agent--add-user-message "q1")
      (efrit-agent--add-claude-message "first answer")
      (efrit-agent--stream-end-message)
      (efrit-agent--add-user-message "q2")
      (efrit-agent--add-claude-message "second ")
      (efrit-agent--add-claude-message "answer")
      (efrit-agent--stream-end-message)
      (goto-char (point-min))
      (efrit-agent-copy-last-output)
      (should (equal "second answer" (car kill-ring)))
      (should (equal (efrit-repl-session-id session) (efrit-agent-session-id)))
      (efrit-agent-copy-session-id)
      (should (equal (efrit-repl-session-id session) (car kill-ring)))
      (efrit-repl-session-enqueue session "later")
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (efrit-agent-restart))
      (should-not (equal session efrit-agent--repl-session))
      (should-not (efrit-repl-session-queue efrit-agent--repl-session))
      (should-not (string-match-p "second answer" (buffer-string)))
      (should (efrit-agent--in-input-region-p)))))

(ert-deftest test-efrit-agent-stream-deltas-are-coalesced ()
  "Deltas within `efrit-agent-stream-flush-seconds' render as one pass;
the timer renders them; a note, a tool row, the thinking line or the
end of the message render what is held first, so the buffer order is
the event order; nil renders every delta at once."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((renders 0) (efrit-markdown-enabled nil))
      (cl-letf* ((real (symbol-function 'efrit-agent--stream-render))
                 ((symbol-function 'efrit-agent--stream-render)
                  (lambda (text) (cl-incf renders) (funcall real text))))
        ;; held: nothing in the buffer yet, one timer
        (let ((efrit-agent-stream-flush-seconds 60))
          (efrit-agent--add-claude-message "one ")
          (efrit-agent--add-claude-message "two ")
          (should (= 0 renders))
          (should (timerp efrit-agent--stream-timer))
          (should-not (string-search "one" (buffer-string)))
          ;; a note flushes first and lands after the text
          (efrit-agent--append-to-conversation "NOTE\n" '(efrit-type note))
          (should (= 1 renders))
          (should-not efrit-agent--stream-timer)
          (let ((s (buffer-string)))
            (should (< (string-search "one two" s) (string-search "NOTE" s))))
          ;; more text, then the thinking line: text first
          (efrit-agent--add-claude-message "three")
          (efrit-agent--show-thinking "waiting")
          (should (= 2 renders))
          (let ((s (buffer-string)))
            (should (< (string-search "three" s) (string-search "waiting" s))))
          (efrit-agent--hide-thinking)
          ;; the end of the message flushes too
          (efrit-agent--add-claude-message " four")
          (efrit-agent--stream-end-message)
          (should (= 3 renders))
          (should (string-search "three four" (buffer-string)))
          (should-not efrit-agent--streaming-message))
        ;; the timer: a short window, deltas, then the timer fires
        (let ((efrit-agent-stream-flush-seconds 0.01))
          (efrit-agent--add-claude-message "tick ")
          (efrit-agent--add-claude-message "tock")
          (should (= 3 renders))
          (let ((deadline (+ (float-time) 2)))
            (while (and efrit-agent--stream-timer (< (float-time) deadline))
              (sleep-for 0.02)))
          (should (= 4 renders))
          (should (string-search "tick tock" (buffer-string)))
          (efrit-agent--stream-end-message))
        ;; nil: every delta renders at once, no timer
        (let ((efrit-agent-stream-flush-seconds nil))
          (efrit-agent--add-claude-message "a")
          (efrit-agent--add-claude-message "b")
          (should (= 6 renders))
          (should-not efrit-agent--stream-timer)
          (efrit-agent--stream-end-message))))))

(ert-deftest test-efrit-agent-streamed-markdown-renders-in-place ()
  "Chunks of Markdown streamed into the agent buffer come out rendered:
markup gone, faces on, the conversation-end marker after the message,
the user's draft in the input untouched, no undo entries for it."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (goto-char (point-max))
    (insert "my draft")
    (let ((efrit-markdown-enabled t))
      (dolist (c '("## Plan\n\nFirst **do" "** this:\n\n```elisp\n(setq x" " 1)\n```\n\nThen *rest*"))
        (efrit-agent--add-claude-message c))
      (efrit-agent--stream-end-message))
    (let* ((end (marker-position efrit-agent--conversation-end))
           (text (buffer-substring-no-properties (point-min) end)))
      (should-not (string-match-p "[#*`]" text))
      (should (string-match-p "Plan\n\nFirst do this:\n\nelisp\n(setq x 1)\n\nThen rest" text))
      ;; buffer positions are 1-based: string-search + 1
      (cl-flet ((at (needle) (1+ (string-search needle (buffer-string)))))
        (should (memq 'efrit-markdown-bold (ensure-list (get-text-property (at "do this") 'face))))
        (should-not (memq 'efrit-markdown-bold (ensure-list (get-text-property (at "this:") 'face))))
        (should (get-text-property (at "(setq") 'efrit-markdown-frozen))
        ;; still tagged as the model's message, read-only
        (should (eq 'claude-message (get-text-property (at "Plan") 'efrit-type)))
        (should (get-text-property (at "Plan") 'read-only)))
      (should (equal "my draft" (efrit-agent--get-input)))
      (should (equal (list (cons (marker-position efrit-agent--input-start) (point-max)))
                     buffer-undo-list)))))

(ert-deftest test-efrit-agent-cancel-ends-a-waiting-turn ()
  "Cancel on a session waiting for an answer ends the turn as interrupted,
withdraws the question, and leaves the session idle; on a working
session it sets the interrupt flag for the loop."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session)) (ended nil))
      (cl-letf (((symbol-function 'efrit-api-stream-cancel) #'ignore)
                ((symbol-function 'efrit-session-active) (lambda () nil))
                ((symbol-function 'efrit-agent--refresh-status-line) #'ignore))
        (efrit-subscribe 'turn-complete (lambda (e) (push (alist-get :stop-reason e) ended)))
        (unwind-protect
            (progn
              (efrit-repl-session-set-status session 'waiting)
              (setf (efrit-repl-session-pending-question session) '(:q "which?"))
              (setq efrit-agent--status 'waiting)
              (efrit-agent-cancel)
              (should (eq 'idle (efrit-repl-session-status session)))
              (should-not (efrit-repl-session-pending-question session))
              (should (member "interrupted" ended))
              ;; working: only the flag, the loop finishes on its own
              (efrit-repl-loop-hold session)
              (setq efrit-agent--status 'working)
              (efrit-agent-cancel)
              (should (efrit-repl-session-interrupt-requested session))
              (should (eq 'working (efrit-repl-session-status session))))
          (dolist (fn (cdr (assq 'turn-complete efrit-events--subscribers)))
            (unless (symbolp fn) (efrit-unsubscribe 'turn-complete fn))))))))

(ert-deftest test-efrit-agent-cancel-ends-a-turn-with-nothing-in-flight ()
  "A working session whose loop sent a request (iteration 1) but has no
stream in flight and no tool running has nothing left to read a cancel
flag: cancel ends the turn at once.  With a stream in flight, or inside
a tool, cancel only sets the flag.  2026-11-10: a C-g inside the
reviewer's preparation killed the callback and the buffer showed
`reviewing...' for good; C-c C-k then said nothing."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let* ((session (efrit-agent-repl-session))
           (id (efrit-repl-session-id session))
           (ended nil)
           (listener (lambda (e) (push (alist-get :stop-reason e) ended))))
      (cl-letf (((symbol-function 'efrit-api-stream-cancel) #'ignore)
                ((symbol-function 'efrit-session-active) (lambda () nil))
                ((symbol-function 'efrit-agent--refresh-status-line) #'ignore))
        (efrit-subscribe 'turn-complete listener)
        (unwind-protect
            (progn
              ;; nothing in flight: the turn ends
              (puthash id (list session nil 1) efrit-repl-loop--active)
              (efrit-repl-session-set-status session 'working)
              (setq efrit-agent--status 'working)
              (efrit-agent-cancel)
              (should (equal '("interrupted") ended))
              (should (eq 'idle (efrit-repl-session-status session)))
              (should-not (efrit-repl-loop-active-p session))
              ;; a stream of this session in flight: only the flag
              (puthash id (list session nil 1) efrit-repl-loop--active)
              (efrit-repl-session-set-status session 'working)
              (setq efrit-agent--status 'working)
              (cl-letf (((symbol-function 'efrit-api-stream-active-p)
                         (lambda (sid) (equal sid id))))
                (efrit-agent-cancel))
              (should (efrit-repl-session-interrupt-requested session))
              (should (eq 'working (efrit-repl-session-status session)))
              (should (= 1 (length ended)))
              ;; inside a tool of this session: only the flag
              (setf (efrit-repl-session-interrupt-requested session) nil)
              (let ((efrit-repl-loop--tool-session session))
                (efrit-agent-cancel))
              (should (efrit-repl-session-interrupt-requested session))
              (should (eq 'working (efrit-repl-session-status session)))
              (should (= 1 (length ended))))
          (remhash id efrit-repl-loop--active)
          (efrit-repl-session-set-status session 'idle)
          (efrit-unsubscribe 'turn-complete listener))))))

(ert-deftest test-efrit-agent-resume-renders-block-entries-and-matches-ids ()
  "A saved session whose assistant entries are content blocks (text and
tool_use) resumes: the text shows, the tools show as one dim line, the
order is oldest first.  2026-11-11 the first such entry crashed the
restore (`stringp') and the id could not be typed at the chooser.
`efrit-resume-match-session-id' takes a label, a full id or a unique
part of one, and refuses an ambiguous part."
  (require 'efrit-session-persist)
  (let* ((efrit-session-persist-dir (make-temp-file "efrit-resume-" t))
         (efrit-agent-instances-mode nil)
         (efrit-agent-auto-show nil)
         (session (efrit-repl-session-create default-directory))
         (id (efrit-repl-session-id session))
         (block (lambda (type &rest kv)
                  (let ((h (make-hash-table :test 'equal)))
                    (puthash "type" type h)
                    (while kv (puthash (pop kv) (pop kv) h))
                    h))))
    (unwind-protect
        (progn
          (efrit-repl-session-add-user-message session "analyze the articles")
          (efrit-repl-session-add-assistant-message
           session (vector (funcall block "text" "text" "The articles are bare links.")
                           (funcall block "tool_use" "id" "t1" "name" "fetch_url" "input" (make-hash-table))
                           (funcall block "tool_use" "id" "t2" "name" "fetch_url" "input" (make-hash-table))))
          (efrit-repl-session-add-assistant-message session "Here is the list:\n1. mdired")
          (should (efrit-session-persist-save session))
          ;; matching
          (should (equal id (efrit-resume-match-session-id id)))
          (should (equal id (efrit-resume-match-session-id (substring id -6))))
          (should (equal id (efrit-resume-match-session-id (car (car (efrit-resume-candidates))))))
          (should-error (efrit-resume-match-session-id "no-such-session") :type 'user-error)
          (let ((twin (efrit-repl-session-create default-directory)))
            (efrit-repl-session-add-user-message twin "other")
            (efrit-session-persist-save twin)
            (should-error (efrit-resume-match-session-id "repl-") :type 'user-error))
          ;; the candidate label carries the id and the first words
          (let ((label (car (rassoc id (efrit-resume-candidates)))))
            (should (string-prefix-p id label))
            (should (string-match-p "analyze the articles" label)))
          ;; restore: a new buffer, the one we are in is left alone
          (let ((before (efrit-agent-buffers)) (restored nil))
            (cl-letf (((symbol-function 'efrit-agent-display)
                       (lambda (buf &rest _) (setq restored buf))))
              (efrit-resume-session id))
            (should (buffer-live-p restored))
            (should-not (memq restored before))
            (should (string-match-p (substring id -6) (buffer-name restored)))
            (with-current-buffer restored
              (let ((text (buffer-substring-no-properties (point-min) (point-max))))
                (should (string-match-p "analyze the articles" text))
                (should (string-match-p "The articles are bare links\\." text))
                (should (string-match-p "⚙ fetch_url" text))
                (should (string-match-p "1\\. mdired" text))
                (should (< (string-match "analyze the articles" text)
                           (string-match "bare links" text)
                           (string-match "mdired" text))))
              (should (eq 'idle efrit-agent--status))
              (should (equal id (efrit-repl-session-id efrit-agent--repl-session))))
            (with-current-buffer restored
              (setq efrit-agent--repl-session nil)
              (remove-hook 'kill-buffer-query-functions #'efrit-agent--kill-buffer-query t))
            (kill-buffer restored)))
      (ignore-errors (delete-directory efrit-session-persist-dir t)))))

(ert-deftest test-efrit-agent-resume-directory-choice ()
  "A resumed session works in its saved directory or the current one per
`efrit-resume-directory'; with `ask' and two different directories the
user chooses, and nothing is asked when they are the same or the saved
one is gone."
  (require 'efrit-session-persist)
  (let* ((saved (file-name-as-directory (make-temp-file "efrit-resume-saved-" t)))
         (here (file-name-as-directory (make-temp-file "efrit-resume-here-" t)))
         (session (efrit-repl-session-create saved))
         (asked 0) (answer nil))
    (unwind-protect
        (cl-letf (((symbol-function 'efrit-choice-read)
                   (lambda (&rest _) (cl-incf asked) answer)))
          (let ((default-directory here))
            (let ((efrit-resume-directory 'saved))
              (should (equal saved (efrit-resume--choose-directory session))))
            (let ((efrit-resume-directory 'current))
              (should (equal here (efrit-resume--choose-directory session))))
            (let ((efrit-resume-directory 'ask))
              (setq answer saved)
              (should (equal saved (efrit-resume--choose-directory session)))
              (setq answer here)
              (should (equal here (efrit-resume--choose-directory session)))
              (should (= 2 asked))
              (setq answer 'cancelled)
              (should-error (efrit-resume--choose-directory session) :type 'user-error)))
          ;; same directory: no question
          (let ((default-directory saved) (efrit-resume-directory 'ask) (asked 0))
            (should (equal saved (efrit-resume--choose-directory session)))
            (should (= 0 asked)))
          ;; saved directory gone: the current one, no question
          (let ((default-directory here) (efrit-resume-directory 'ask) (asked 0))
            (setf (efrit-repl-session-project-root session) (concat saved "gone/"))
            (should (equal here (efrit-resume--choose-directory session)))
            (should (= 0 asked))))
      (ignore-errors (delete-directory saved t))
      (ignore-errors (delete-directory here t)))))

(ert-deftest test-efrit-agent-agents-hint-appears-with-a-second-agent ()
  "The header's agent-switching hint is absent with one agent buffer and
names the keys and the count once a second exists."
  (with-efrit-agent-test-buffer
    (let ((others (cl-remove (current-buffer) (efrit-agent-buffers))))
      (skip-unless (null others))
      (should-not (efrit-agent-agents-hint))
      (let ((second (generate-new-buffer "*efrit[other]*")))
        (unwind-protect
            (progn
              (with-current-buffer second (efrit-agent-mode))
              (let ((hint (efrit-agent-agents-hint)))
                (should hint)
                (should (string-match-p "C-c \\]/\\[" hint))
                (should (string-match-p "of 2 agents" hint))))
          (with-current-buffer second
            (remove-hook 'kill-buffer-query-functions #'efrit-agent--kill-buffer-query t))
          (kill-buffer second))))))

(ert-deftest test-efrit-agent-cancel-offers-the-queue ()
  "A turn that ends as interrupted with inputs queued asks whether to
send them: yes sends (merged), no keeps them for `efrit-agent-queue-resume'.
An api-error still only prints.  Nothing is asked once the queue is empty."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session))
          (sent nil) (asked nil) (answer nil))
      (cl-letf (((symbol-function 'efrit-agent--repl-send)
                 (lambda (input &optional _api) (push input sent) t))
                ((symbol-function 'run-at-time)
                 (lambda (_s _r fn &rest args) (apply fn args) nil))
                ((symbol-function 'y-or-n-p)
                 (lambda (prompt) (push prompt asked) answer))
                ((symbol-function 'efrit-agent--auto-save-session) #'ignore))
        (efrit-repl-session-enqueue session "do a")
        (efrit-repl-session-enqueue session "do b")
        ;; no: kept, asked once, count in the prompt
        (efrit-agent--on-turn-complete session "interrupted")
        (should (= 1 (length asked)))
        (should (string-match-p "2 queued inputs" (car asked)))
        (should-not sent)
        (should (= 2 (length (efrit-repl-session-queue session))))
        ;; an API error does not ask
        (efrit-agent--on-turn-complete session "api-error")
        (should (= 1 (length asked)))
        ;; yes: the queue goes, merged
        (setq answer t)
        (efrit-agent--on-turn-complete session "interrupted")
        (should (= 2 (length asked)))
        (should (equal '("do a\n\ndo b") sent))
        (should-not (efrit-repl-session-queue session))
        ;; empty queue: no question
        (efrit-agent--on-turn-complete session "interrupted")
        (should (= 2 (length asked)))))))

(ert-deftest test-efrit-agent-kill-asks-about-pending-work ()
  "Killing an agent buffer with a running turn or queued inputs asks;
no keeps the buffer, yes cancels the turn and kills.  An idle buffer
with an empty queue is killed without a question."
  (let ((efrit-agent-auto-show nil))
    (with-current-buffer (generate-new-buffer "*efrit-agent kill test*")
      (efrit-agent-mode)
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (let ((session (efrit-agent-repl-session))
            (buffer (current-buffer))
            (asked nil) (answer nil) (cancelled nil))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (push prompt asked) answer))
                  ((symbol-function 'efrit-agent-cancel)
                   (lambda () (setq cancelled t)
                     (efrit-repl-session-set-status session 'idle)))
                  ((symbol-function 'efrit-agent--save-session-on-kill) #'ignore))
          (should (memq #'efrit-agent--kill-buffer-query kill-buffer-query-functions))
          ;; queued only
          (efrit-repl-session-enqueue session "later")
          (kill-buffer buffer)
          (should (buffer-live-p buffer))
          (should (string-match-p "1 queued input;" (car asked)))
          (should-not cancelled)
          ;; running and queued: the phrase names both
          (efrit-repl-session-set-status session 'working)
          (kill-buffer buffer)
          (should (buffer-live-p buffer))
          (should (string-match-p "a running turn and 1 queued input" (car asked)))
          ;; yes: cancelled, then gone
          (setq answer t)
          (kill-buffer buffer)
          (should cancelled)
          (should-not (buffer-live-p buffer)))))
    ;; nothing pending: no question
    (with-current-buffer (generate-new-buffer "*efrit-agent kill test 2*")
      (efrit-agent-mode)
      (efrit-agent--init-regions)
      (efrit-agent--setup-regions)
      (efrit-agent-repl-session)
      (let ((buffer (current-buffer)) (asked nil))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (push prompt asked) nil))
                  ((symbol-function 'efrit-agent--save-session-on-kill) #'ignore))
          (kill-buffer buffer)
          (should-not asked)
          (should-not (buffer-live-p buffer)))))))

(ert-deftest test-efrit-agent-last-answer-bounds-span-rendered-chrome ()
  "The last answer's bounds cover the whole message even after the
Markdown pass inserted a code label and bullets inside it."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (efrit-agent--add-user-message "q")
    (efrit-agent--add-claude-message "## Report\n\nA **bold** word.\n\n- a\n- b\n\n```elisp\n(defun ok () t)\n```\n\nSee x.")
    (efrit-agent--stream-end-message)
    (let* ((b (efrit-agent--last-claude-message-bounds))
           (text (buffer-substring-no-properties (car b) (cdr b))))
      (should (string-prefix-p "Report" text))
      (should (string-suffix-p "See x." (string-trim text)))
      (should (memq 'efrit-markdown-header (ensure-list (get-text-property (car b) 'face))))
      ;; the bullet and the code label carry the message's id
      (let ((id (get-text-property (car b) 'efrit-id)))
        (should (equal id (get-text-property (1+ (string-search "•" (buffer-string))) 'efrit-id)))
        (should (equal id (get-text-property (1+ (string-search "elisp\n(defun" (buffer-string))) 'efrit-id)))))))

(ert-deftest test-efrit-agent-user-line-during-stream-closes-the-message ()
  "A steer or queued line drawn while the model streams ends the message
first; the next chunk starts a new one below the line, and the line
keeps its text and kind (it used to land inside the message and get
rendered as Markdown)."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session)))
      (efrit-repl-loop-hold session)
      (efrit-agent--add-claude-message "I will now")
      (efrit-agent-busy-submit-steer "Change *of* plan?")
      (efrit-agent--add-claude-message " compute **it**.")
      (efrit-agent--stream-end-message)
      (let ((text (buffer-substring-no-properties (point-min) (marker-position efrit-agent--conversation-end))))
        (should (string-search "I will now\n\n↳ Change *of* plan?\n\n compute it." text)))
      (should (efrit-agent--find-user-message "Change *of* plan?" 'steer))
      ;; the thinking indicator was not touched by the steer line
      (efrit-repl-loop-hold session)
      (efrit-agent--show-thinking "waiting")
      (efrit-agent-busy-submit-queue "later")
      (should efrit-agent--thinking-indicator)
      (efrit-agent--hide-thinking))))

(ert-deftest test-efrit-agent-m-ret-on-empty-input-steers-the-newest-queued ()
  "M-RET with nothing typed while a turn runs offers to steer the newest
queued input: it leaves the queue, its transcript line turns from ⋯
into ↳ in place, and a `steer' event carries it to the loop.  With text
typed, M-RET sends that text the override way as before; idle, or with
an empty queue, it says so and changes nothing."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session)) (steered nil))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        ;; idle: nothing happens
        (should-error (efrit-agent-steer-last-queued) :type 'user-error)
        (efrit-repl-loop-hold session)
        ;; busy, empty queue
        (should-error (efrit-agent-steer-last-queued) :type 'user-error)
        (efrit-agent-busy-submit-queue "first")
        (efrit-agent-busy-submit-queue "second")
        (should (equal '("first" "second") (efrit-repl-session-queue session)))
        (let ((sub (lambda (e) (push (alist-get :text e) steered))))
          (efrit-subscribe 'steer sub)
          (unwind-protect
              (progn
                ;; the key path: empty input, M-RET
                (efrit-agent--clear-input)
                (efrit-agent-input-send-override)
                (should (equal '("second") steered))
                (should (equal '("first") (efrit-repl-session-queue session)))
                (should (efrit-agent--find-user-message "second" 'steer))
                (should-not (efrit-agent--find-user-message "second" 'queued))
                (should (efrit-agent--find-user-message "first" 'queued))
                ;; the line stayed where it was: after "first"
                (should (< (car (efrit-agent--find-user-message "first" 'queued))
                           (car (efrit-agent--find-user-message "second" 'steer))))
                ;; with text typed, M-RET sends the text the override way
                (goto-char (point-max)) (insert "typed")
                (efrit-agent-input-send-override)
                (should (equal '("first" "typed") (efrit-repl-session-queue session)))
                (should (equal '("second") steered)))
            (efrit-unsubscribe 'steer sub)))))))

(ert-deftest test-efrit-agent-lines-drawn-under-the-thinking-indicator-survive-it ()
  "A queued or steer line (or a note) drawn while the thinking indicator
shows goes above the indicator and is still there after the indicator
is hidden.  It used to land inside the indicator's span and be deleted
with it: every mark drawn mid-turn vanished (2026-09-25)."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((session (efrit-agent-repl-session)))
      (efrit-repl-loop-hold session)
      (efrit-agent--show-thinking "waiting for Claude...")
      (should efrit-agent--thinking-indicator)
      (efrit-agent-busy-submit-queue "later please")
      (efrit-agent-busy-submit-steer "and now this")
      (efrit-agent--append-to-conversation "  a note\n" '(efrit-type note))
      (should efrit-agent--thinking-indicator)
      ;; the indicator is still the last thing
      (should (< (car (efrit-agent--find-user-message "and now this" 'steer))
                 (marker-position (car efrit-agent--thinking-indicator))))
      (efrit-agent--hide-thinking)
      (should (efrit-agent--find-user-message "later please" 'queued))
      (should (efrit-agent--find-user-message "and now this" 'steer))
      (should (string-search "a note" (buffer-string)))
      ;; and the sent-mark rewrite still finds it afterwards
      (efrit-agent--unmark-queued-message "later please")
      (should (efrit-agent--find-user-message "later please" nil)))))

(ert-deftest test-efrit-agent-question-menu-does-not-open-after-the-answer ()
  "The question menu opens from a timer; an answer before the timer runs
cancels it, so no menu appears over an answered question."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let ((opened nil) (timers nil))
      (cl-letf (((symbol-function 'efrit-agent-question-menu-available-p) (lambda () t))
                ((symbol-function 'efrit-agent--open-question-menu)
                 (lambda (&rest _) (setq opened t)))
                ((symbol-function 'run-at-time)
                 (lambda (_s _r fn &rest args)
                   (let ((tm (timer-create)))
                     (timer-set-function tm fn args)
                     (push tm timers) tm)))
                ((symbol-function 'cancel-timer)
                 (lambda (tm) (setq timers (delq tm timers)))))
        (efrit-agent--add-question "Which colour?" '("red" "blue"))
        (should efrit-agent--question-menu-timer)
        ;; answer arrives before the timer fires
        (efrit-agent--on-question-answered '((:response . "blue")))
        (should-not efrit-agent--question-menu-timer)
        (should-not timers)
        (should-not opened)))))

;;; Buffer creation tests

(ert-deftest test-efrit-agent-buffer-creation ()
  "Test that agent buffer can be created."
  (with-efrit-agent-test-buffer
    (should (eq major-mode 'efrit-agent-mode))
    (should (equal (buffer-name) "*efrit-agent*"))))

(ert-deftest test-efrit-agent-start-session ()
  "Test session initialization."
  (with-efrit-agent-test-buffer
    (efrit-agent-start-session "test-session-123" "Tell me a joke")
    (should (equal efrit-agent--session-id "test-session-123"))
    (should (equal efrit-agent--command "Tell me a joke"))
    (should (eq efrit-agent--status 'working))
    (should efrit-agent--start-time)))

;;; Spinner

(ert-deftest test-efrit-agent-e-spinner-frames-are-distinct-and-open ()
  "The e spinner (tzz 2026-10-03): every frame is a different SVG, each
holds the faint letter plus a highlight, and no highlight segment draws
a chord across the counter (the stroke is not a closed curve, so a
segment never spans the wrap point)."
  (require 'efrit-agent-spinner)
  (require 'svg)
  (let* ((efrit-agent-spinner-shape 'e)
         (efrit-agent-spinner-steps 12)
         (frames (mapcar (lambda (i)
                           (with-temp-buffer
                             (svg-print (efrit-agent-spinner--svg 40 "#ff0000" i "#000000"))
                             (buffer-string)))
                         (number-sequence 0 11))))
    (should (= 12 (length (delete-dups (copy-sequence frames)))))
    (dolist (f frames)
      ;; letter + tail + head, possibly split at the wrap: 3 to 5 paths
      (should (<= 3 (1- (length (split-string f "<path"))) 5)))
    ;; the ring is still there for those who want it
    (let ((efrit-agent-spinner-shape 'ring))
      (should (string-match-p "<circle" (with-temp-buffer
                                           (svg-print (efrit-agent-spinner--svg 40 "#ff0000" 0 "#000000"))
                                           (buffer-string)))))))

(ert-deftest test-efrit-agent-thinking-start-runs-spinner ()
  "A thinking-start event starts the spinner timer: the label is set and a
repeating timer exists, so the in-buffer line and the mode-line glyph
animate.  thinking-stop clears both."
  (with-efrit-agent-test-buffer
    (efrit-agent--spinner-stop)
    (efrit-publish 'thinking-start '((:session-id . "s") (:label . "waiting for Claude...")))
    (unwind-protect
        (progn
          (should (equal efrit-agent--thinking-label "waiting for Claude..."))
          (should (timerp efrit-agent--spinner-timer))
          (should (memq efrit-agent--spinner-timer timer-list))
          (efrit-publish 'thinking-stop '((:session-id . "s")))
          (should-not efrit-agent--thinking-label)
          (should-not efrit-agent--spinner-timer))
      (efrit-agent--spinner-stop))))

;;; Status rendering tests

(ert-deftest test-efrit-agent-status-idle ()
  "Test idle status rendering."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'idle)
    (efrit-agent--render)
    (should (string-match-p "Idle" (buffer-string)))))

(ert-deftest test-efrit-agent-status-working ()
  "Test working status rendering."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'working)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Working" (buffer-string)))))

(ert-deftest test-efrit-agent-status-waiting ()
  "Test waiting status rendering."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Waiting" (buffer-string)))))

(ert-deftest test-efrit-agent-status-complete ()
  "Test complete status rendering."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'complete)
    (efrit-agent--render)
    (should (string-match-p "Complete" (buffer-string)))))

(ert-deftest test-efrit-agent-status-failed ()
  "Test failed status rendering."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'failed)
    (efrit-agent--render)
    (should (string-match-p "Failed" (buffer-string)))))

;;; Task section tests

(ert-deftest test-efrit-agent-no-tasks ()
  "Test rendering with no tasks."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--todos nil)
    (efrit-agent--render)
    (should (string-match-p "No tasks yet" (buffer-string)))))

(ert-deftest test-efrit-agent-tasks-complete ()
  "Test rendering completed tasks."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--todos
          (list '(:id "1" :content "Task one" :status completed)))
    (efrit-agent--render)
    (should (string-match-p "Task one" (buffer-string)))
    (should (string-match-p "1/1 complete" (buffer-string)))))

(ert-deftest test-efrit-agent-tasks-in-progress ()
  "Test rendering in-progress tasks."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--todos
          (list '(:id "1" :content "Current task" :status in_progress)))
    (efrit-agent--render)
    (should (string-match-p "Current task" (buffer-string)))
    (should (string-match-p "<- current" (buffer-string)))))

(ert-deftest test-efrit-agent-tasks-mixed ()
  "Test rendering mixed task states."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--todos
          (list '(:id "1" :content "Done task" :status completed)
                '(:id "2" :content "Current task" :status in_progress)
                '(:id "3" :content "Pending task" :status pending)))
    (efrit-agent--render)
    (should (string-match-p "Done task" (buffer-string)))
    (should (string-match-p "Current task" (buffer-string)))
    (should (string-match-p "Pending task" (buffer-string)))
    (should (string-match-p "1/3 complete" (buffer-string)))))

;;; Activity section tests

(ert-deftest test-efrit-agent-no-activity ()
  "Test rendering with no activity."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--activities nil)
    (efrit-agent--render)
    (should (string-match-p "No activity yet" (buffer-string)))))

(ert-deftest test-efrit-agent-tool-activity ()
  "Test rendering tool call activity."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--activities
          (list (list :id "tool-1"
                      :type 'tool
                      :tool "read_file"
                      :result "file contents"
                      :success t
                      :timestamp (current-time))))
    (efrit-agent--render)
    (should (string-match-p "read_file" (buffer-string)))
    (should (string-match-p "file contents" (buffer-string)))))

(ert-deftest test-efrit-agent-message-activity ()
  "Test rendering Claude message activity."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--activities
          (list (list :id "msg-1"
                      :type 'message
                      :text "I'll help you with that"
                      :timestamp (current-time))))
    (efrit-agent--render)
    (should (string-match-p "I'll help you with that" (buffer-string)))))

(ert-deftest test-efrit-agent-error-activity ()
  "Test rendering error activity."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--activities
          (list (list :id "err-1"
                      :type 'error
                      :text "Something went wrong"
                      :timestamp (current-time))))
    (efrit-agent--render)
    (should (string-match-p "Something went wrong" (buffer-string)))))

;;; Input section tests

(ert-deftest test-efrit-agent-input-hidden-when-not-waiting ()
  "Test that input section is hidden when not in waiting state."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'working)
    (efrit-agent--render)
    (should-not (string-match-p "Input" (buffer-string)))))

(ert-deftest test-efrit-agent-input-shown-when-waiting ()
  "Test that input section appears when waiting."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Input" (buffer-string)))))

(ert-deftest test-efrit-agent-input-shows-question ()
  "Test that pending question is displayed."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--start-time (current-time))
    (setq efrit-agent--pending-question
          '("Which approach?" nil "2025-01-01T00:00:00"))
    (efrit-agent--render)
    (should (string-match-p "Question:" (buffer-string)))
    (should (string-match-p "Which approach?" (buffer-string)))))

(ert-deftest test-efrit-agent-input-shows-options ()
  "Test that options are displayed when available."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--start-time (current-time))
    (setq efrit-agent--pending-question
          '("Which one?" ("Option A" "Option B" "Option C") "2025-01-01T00:00:00"))
    (efrit-agent--render)
    (should (string-match-p "Options:" (buffer-string)))
    (should (string-match-p "\\[1\\] Option A" (buffer-string)))
    (should (string-match-p "\\[2\\] Option B" (buffer-string)))
    (should (string-match-p "\\[3\\] Option C" (buffer-string)))))

;;; Status transition tests

(ert-deftest test-efrit-agent-status-transition-working-to-waiting ()
  "Test transition from working to waiting state."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'working)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Working" (buffer-string)))

    ;; Transition to waiting
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--pending-question '("Continue?" nil "ts"))
    (efrit-agent--render)
    (should (string-match-p "Waiting" (buffer-string)))
    (should (string-match-p "Input" (buffer-string)))))

(ert-deftest test-efrit-agent-status-transition-working-to-complete ()
  "Test transition from working to complete state."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'working)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Working" (buffer-string)))

    ;; Transition to complete
    (efrit-agent-end-session t)
    (should (string-match-p "Complete" (buffer-string)))))

(ert-deftest test-efrit-agent-status-transition-working-to-failed ()
  "Test transition from working to failed state."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--status 'working)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)

    ;; Transition to failed
    (efrit-agent-end-session nil)
    (should (string-match-p "Failed" (buffer-string)))))

;;; API function tests

(ert-deftest test-efrit-agent-add-activity ()
  "Test adding activity entries."
  (with-efrit-agent-test-buffer
    (should (null efrit-agent--activities))
    (efrit-agent-add-activity
     (list :type 'tool :tool "test_tool" :timestamp (current-time)))
    (should (= 1 (length efrit-agent--activities)))))

(ert-deftest test-efrit-agent-update-todos ()
  "Test updating TODO list."
  (with-efrit-agent-test-buffer
    (should (null efrit-agent--todos))
    (efrit-agent-update-todos
     (list '(:id "1" :content "New task" :status pending)))
    (should (= 1 (length efrit-agent--todos)))))

(ert-deftest test-efrit-agent-set-status ()
  "Test setting session status."
  (with-efrit-agent-test-buffer
    (should (eq efrit-agent--status 'idle))
    (efrit-agent-set-status 'working)
    (should (eq efrit-agent--status 'working))))

;;; Display style tests

(ert-deftest test-efrit-agent-unicode-display ()
  "Test Unicode display characters."
  (let ((efrit-agent-display-style 'unicode))
    (should (equal "●" (efrit-agent--char 'status-working)))
    (should (equal "✓" (efrit-agent--char 'task-complete)))
    (should (equal "▶" (efrit-agent--char 'task-in-progress)))))

(ert-deftest test-efrit-agent-ascii-display ()
  "Test ASCII display characters."
  (let ((efrit-agent-display-style 'ascii))
    (should (equal "*" (efrit-agent--char 'status-working)))
    (should (equal "[x]" (efrit-agent--char 'task-complete)))
    (should (equal "->" (efrit-agent--char 'task-in-progress)))))

;;; Verbosity tests

(ert-deftest test-efrit-agent-cycle-verbosity ()
  "Test verbosity cycling."
  (with-efrit-agent-test-buffer
    (setq efrit-agent-verbosity 'minimal)
    (efrit-agent-cycle-verbosity)
    (should (eq efrit-agent-verbosity 'normal))
    (efrit-agent-cycle-verbosity)
    (should (eq efrit-agent-verbosity 'verbose))
    (efrit-agent-cycle-verbosity)
    (should (eq efrit-agent-verbosity 'minimal))))

;;; Expansion tests

(ert-deftest test-efrit-agent-expand-collapse ()
  "Test tool call expansion and collapse."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--activities
          (list (list :id "tool-1"
                      :type 'tool
                      :tool "test_tool"
                      :input "{\"key\": \"value\"}"
                      :result "output"
                      :success t
                      :timestamp (current-time))))
    (efrit-agent--render)

    ;; Initially collapsed
    (should-not (gethash "tool-1" efrit-agent--expanded-items))

    ;; Expand
    (puthash "tool-1" t efrit-agent--expanded-items)
    (efrit-agent--render)
    (should (string-match-p "Input:" (buffer-string)))

    ;; Collapse
    (remhash "tool-1" efrit-agent--expanded-items)
    (efrit-agent--render)
    (should-not (string-match-p "Input:" (buffer-string)))))

;;; Elapsed time formatting tests

(ert-deftest test-efrit-agent-format-elapsed-seconds ()
  "Test elapsed time formatting for seconds."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--start-time (time-subtract (current-time) 5))
    (let ((elapsed (efrit-agent--format-elapsed)))
      (should (string-match-p "\\`[0-9]+\\.[0-9]s\\'" elapsed)))))

(ert-deftest test-efrit-agent-format-elapsed-minutes ()
  "Test elapsed time formatting for minutes."
  (with-efrit-agent-test-buffer
    (setq efrit-agent--start-time (time-subtract (current-time) 90))
    (let ((elapsed (efrit-agent--format-elapsed)))
      (should (string-match-p "\\`[0-9]+:[0-9][0-9]\\'" elapsed)))))

;;; Inline diff display tests

(ert-deftest test-efrit-agent-diff-content-detection ()
  "Test detection of diff content in strings."
  ;; Git diff format
  (should (efrit-agent--diff-content-p "diff --git a/test.el b/test.el"))
  ;; Unified diff headers
  (should (efrit-agent--diff-content-p "--- a/test.el\n+++ b/test.el"))
  ;; Hunk headers
  (should (efrit-agent--diff-content-p "@@ -1,3 +1,4 @@\n context"))
  ;; Not a diff
  (should-not (efrit-agent--diff-content-p "This is regular text"))
  (should-not (efrit-agent--diff-content-p "function returns nil")))

(ert-deftest test-efrit-agent-diff-extraction-from-alist ()
  "Test extraction of diff content from vcs_diff style results."
  (let ((vcs-result '((diff . "--- a/test.el\n+++ b/test.el")
                      (summary . ((files_changed . 1))))))
    (should (equal (efrit-agent--extract-diff-from-result vcs-result)
                   "--- a/test.el\n+++ b/test.el"))))

(ert-deftest test-efrit-agent-diff-extraction-from-string ()
  "Test extraction of diff content from string results."
  (let ((diff-string "diff --git a/test.el b/test.el\n--- a/test.el"))
    (should (equal (efrit-agent--extract-diff-from-result diff-string)
                   diff-string))))

(ert-deftest test-efrit-agent-diff-line-faces ()
  "Test that diff lines get appropriate faces."
  (let ((added (efrit-agent--format-diff-line "+new line" ""))
        (removed (efrit-agent--format-diff-line "-old line" ""))
        (context (efrit-agent--format-diff-line " same line" ""))
        (hunk (efrit-agent--format-diff-line "@@ -1,3 +1,4 @@" "")))
    (should (eq (get-text-property 0 'face added) 'efrit-agent-diff-added))
    (should (eq (get-text-property 0 'face removed) 'efrit-agent-diff-removed))
    (should (eq (get-text-property 0 'face context) 'efrit-agent-diff-context))
    (should (eq (get-text-property 0 'face hunk) 'efrit-agent-diff-hunk-header))))

(ert-deftest test-efrit-agent-diff-formatting-integration ()
  "Test full diff formatting in tool expansion."
  (let ((efrit-agent-show-diff t)
        (efrit-agent-verbosity 'normal)  ; Ensure consistent verbosity
        (result '((diff . "diff --git a/test.el b/test.el\n--- a/test.el\n+++ b/test.el\n@@ -1 +1 @@\n-old\n+new"))))
    (let ((formatted (efrit-agent--format-tool-expansion nil result t)))
      ;; Should contain the diff content
      (should (string-match-p "diff --git" formatted))
      ;; Should have diff faces applied
      (let ((has-added-face nil))
        (dotimes (i (length formatted))
          (when (eq (get-text-property i 'face formatted) 'efrit-agent-diff-added)
            (setq has-added-face t)))
        (should has-added-face)))))

(ert-deftest test-efrit-agent-denial-row-says-who-refused ()
  "A denial row says \"You declined\" only when the user was asked; a
rule's refusal says so (0.22.2: the package-install refusal read as the
user's no)."
  (let ((efrit-agent-verbosity 'normal))
    (let ((rule (efrit-agent--format-tool-expansion
                 nil (concat efrit-sandbox-denied-prefix "evaluate Emacs Lisp (x). "
                             efrit-sandbox-refused-by-rule ". Do not retry this.")
                 nil))
          (user (efrit-agent--format-tool-expansion
                 nil (concat efrit-sandbox-denied-prefix "run shell commands. The user declined. Do not retry this.")
                 nil)))
      (should (string-match-p "Refused by efrit's rules, without asking you" rule))
      (should-not (string-match-p "You declined" rule))
      (should (string-match-p "You declined" user)))))

(ert-deftest test-efrit-agent-diff-disabled ()
  "Test that diff highlighting can be disabled."
  (let ((efrit-agent-show-diff nil)
        (efrit-agent-verbosity 'normal)  ; Ensure consistent verbosity
        (result '((diff . "diff --git a/test.el b/test.el\n+new"))))
    (let ((formatted (efrit-agent--format-tool-expansion nil result t)))
      ;; Should contain diff text but NOT have diff-specific faces
      (should (string-match-p "diff" formatted))
      (let ((has-diff-face nil))
        (dotimes (i (length formatted))
          (when (memq (get-text-property i 'face formatted)
                      '(efrit-agent-diff-added efrit-agent-diff-removed))
            (setq has-diff-face t)))
        (should-not has-diff-face)))))

(ert-deftest test-efrit-agent-clip-line ()
  "A line over `efrit-agent-max-line-length' is cut and ends in a count marker.
Short lines come back as they are, with their properties."
  (let ((efrit-agent-max-line-length 20))
    (let ((short (propertize "abc" 'face 'bold)))
      (should (eq short (efrit-agent--clip-line short))))
    (should (equal "" (efrit-agent--clip-line "")))
    (let* ((long (propertize (make-string 100 ?x) 'face 'bold))
           (cut (efrit-agent--clip-line long)))
      (message "clip-line: %d chars -> %S" (length long) cut)
      (should (string-prefix-p (make-string 20 ?x) cut))
      (should (string-suffix-p "+80 chars" cut))
      (should (< (length cut) 40))
      ;; the kept text keeps the caller's face, the marker is dim
      (should (eq (get-text-property 0 'face cut) 'bold))
      (should (eq (get-text-property (1- (length cut)) 'face cut) 'shadow)))))

(ert-deftest test-efrit-agent-expansion-clips-long-single-line-result ()
  "A 100k single-line result stays under `long-line-threshold' when rendered.
A fetch_url result of 213069 characters on one line put the whole
agent buffer into long-line display mode (2026-10-19)."
  (let* ((efrit-agent-verbosity 'normal)
         (efrit-agent-show-diff t)
         (result (concat "{\"content\":\"" (make-string 100000 ?a) "\"}"))
         (expansion (efrit-agent--format-tool-expansion nil result t))
         (longest (apply #'max (mapcar #'length (split-string expansion "\n")))))
    (message "expansion: longest line %d, max %d" longest efrit-agent-max-line-length)
    (should (< longest (+ efrit-agent-max-line-length 40)))
    (should (string-match-p "\\+[0-9]+ chars" expansion))))

(ert-deftest test-efrit-agent-diff-lines-are-clipped ()
  "Diff lines go through the same cap; the face survives the cut."
  (let* ((efrit-agent-max-line-length 30)
         (line (concat "+" (make-string 200 ?y)))
         (out (efrit-agent--format-diff-line line "")))
    (should (< (length out) 70))
    (should (string-match-p "\\+171 chars" out))
    (should (eq (get-text-property 2 'face out) 'efrit-agent-diff-added))))

(ert-deftest test-efrit-agent-prompt-cannot-be-deleted ()
  "Backspace at the start of the input, or a kill over the prompt, is refused.
The prompt text is read-only with front-sticky read-only, both at
buffer setup and after `efrit-agent--set-input-prompt' rewrites it."
  (require 'efrit-agent-input)
  (efrit)
  (with-current-buffer (efrit-agent--get-buffer)
    (unwind-protect
        (progn
          (goto-char (point-max))
          (insert "abc")
          (goto-char efrit-agent--input-start)
          (should-error (delete-char -1) :type 'text-read-only)
          ;; the field keeps line-beginning-position after the prompt,
          ;; so a kill over "the line" no longer reaches it; a region
          ;; that explicitly spans the prompt is still refused
          (goto-char (point-max))
          (should (= (line-beginning-position) efrit-agent--input-start))
          (should-error (delete-region (let ((inhibit-field-text-motion t)) (line-beginning-position))
                                       (point))
                        :type 'text-read-only)
          (should (equal (efrit-agent--get-input) "abc"))
          ;; a question rewrites the prompt; still protected
          (efrit-agent--set-input-prompt "Answer (or 1/2): ")
          (goto-char efrit-agent--input-start)
          (should-error (delete-char -1) :type 'text-read-only)
          (should (get-text-property (1- efrit-agent--input-start) 'efrit-agent-prompt))
          ;; typing at the marker still works and lands in the input
          (goto-char (point-max))
          (insert "d")
          (should (equal (efrit-agent--get-input) "abcd")))
      (efrit-agent--clear-input))))

(ert-deftest test-efrit-agent-input-is-a-field-like-comint ()
  "Transcript and prompt are the output field; C-a/kill-line stop at the prompt,
C-p still crosses into the transcript, C-c C-u kills the whole input."
  (require 'efrit-agent-input)
  (efrit)
  (with-current-buffer (efrit-agent--get-buffer)
    (unwind-protect
        (progn
          (efrit-agent--append-to-conversation "earlier output\n" nil)
          (should (eq (get-text-property (1- efrit-agent--input-start) 'field) 'output))
          (should (eq (get-text-property (point-min) 'field) 'output))
          (goto-char (point-max)) (insert "hello world")
          ;; plain beginning-of-line honours the field
          (beginning-of-line)
          (should (= (point) efrit-agent--input-start))
          ;; input-bol: after the prompt; again: the true line start
          (goto-char (point-max)) (efrit-agent-input-bol)
          (should (= (point) efrit-agent--input-start))
          (efrit-agent-input-bol)
          (should (= (point) (let ((inhibit-field-text-motion t)) (line-beginning-position))))
          ;; kill-line from input start kills the input and nothing else
          (goto-char efrit-agent--input-start) (kill-line)
          (should (equal (efrit-agent--get-input) ""))
          (should (get-text-property (1- efrit-agent--input-start) 'efrit-agent-prompt))
          ;; line motion crosses fields (inhibit-line-move-field-capture)
          (insert "xyz") (forward-line -1)
          (should (eq (get-text-property (point) 'field) 'output))
          ;; C-c C-u
          (goto-char (point-max)) (efrit-agent-input-kill)
          (should (equal (efrit-agent--get-input) ""))
          (should (equal (car kill-ring) "xyz")))
      (efrit-agent--clear-input))))

(ert-deftest test-efrit-agent-prompt-does-not-accumulate ()
  "Resetting the prompt replaces it; it used to append one \"> \" per reset."
  (require 'efrit-agent-input)
  (efrit)
  (with-current-buffer (efrit-agent--get-buffer)
    (dotimes (_ 3) (efrit-agent--reset-input-prompt))
    (efrit-agent--set-input-prompt "Answer: ")
    (efrit-agent--reset-input-prompt)
    (let ((line (buffer-substring-no-properties
                 (let ((inhibit-field-text-motion t))
                   (save-excursion (goto-char (point-max)) (line-beginning-position)))
                 (point-max))))
      (should (equal line "> ")))))

(ert-deftest test-efrit-agent-arrows-move-history-on-m-p ()
  "The arrows are movement: <up> from the first input line enters the
transcript and the draft is untouched; M-p/M-n recall history, saving
the draft (2026-10-01: before, <up> recalled history and the
transcript could not be reached)."
  (require 'efrit-agent-input)
  (efrit)
  (with-current-buffer (efrit-agent--get-buffer)
    (unwind-protect
        (let ((efrit-agent--input-history (list "second cmd" "first cmd"))
              (efrit-agent--global-history nil)
              (efrit-agent--history-index -1)
              (efrit-agent--history-temp nil))
          (efrit-agent--add-claude-message "an earlier answer")
          (goto-char (point-max)) (insert "draft")
          ;; up leaves the input; the draft stays
          (efrit-agent-input-up)
          (should (< (point) efrit-agent--input-start))
          (should (equal (efrit-agent--get-input) "draft"))
          ;; history is on M-p / M-n
          (goto-char (point-max))
          (efrit-agent-input-history-prev)
          (should (equal (efrit-agent--get-input) "second cmd"))
          (efrit-agent-input-history-prev)
          (should (equal (efrit-agent--get-input) "first cmd"))
          (efrit-agent-input-history-next)
          (efrit-agent-input-history-next)
          (should (equal (efrit-agent--get-input) "draft"))
          ;; multi-line input: up from the second line is line motion
          (efrit-agent--clear-input)
          (goto-char (point-max)) (insert "line one\nline two")
          (efrit-agent-input-up)
          (should (equal (efrit-agent--get-input) "line one\nline two"))
          (should (efrit-agent--input-first-line-p))
          ;; the hint names the history keys
          (should (string-match-p "M-p/M-n history" (efrit-agent-input-hint))))
      (efrit-agent--clear-input))))

(ert-deftest test-efrit-agent-ret-sends-multiline-input-and-shift-selects ()
  "RET sends from any line of a multi-line input (S-RET made the lines);
S-<up> on the first line extends the selection instead of recalling history;
the header hint names the keys."
  (require 'efrit-agent-input)
  (efrit)
  (with-current-buffer (efrit-agent--get-buffer)
    (let ((sent nil) (efrit-agent--input-history (list "old")))
      (cl-letf (((symbol-function 'efrit-agent--repl-send) (lambda (input &optional _api) (setq sent input))))
        (unwind-protect
            (progn
              (goto-char (point-max)) (insert "line one")
              (efrit-agent-input-newline) (insert "line two")
              (should (efrit-agent--in-input-region-p))
              ;; point is on the last line; RET sends the whole thing
              (efrit-agent-input-send-or-newline)
              (should (equal sent "line one\nline two"))
              (should (equal (efrit-agent--get-input) ""))
              ;; from the first line too
              (setq sent nil)
              (goto-char (point-max)) (insert "a") (efrit-agent-input-newline) (insert "b")
              (goto-char efrit-agent--input-start) (forward-char 1)
              (efrit-agent-input-send-or-newline)
              (should (equal sent "a\nb"))
              ;; shift-up on a one-line input: selection, not history
              (goto-char (point-max)) (insert "x") (efrit-agent-input-newline) (insert "keep me")
              (goto-char (point-max))
              (let ((this-command-keys-shift-translated t)
                    (shift-select-mode t)
                    (transient-mark-mode t)
                    (start (point)))
                ;; the command loop runs this for an (interactive "^") command
                (handle-shift-selection)
                (efrit-agent-input-up)
                (should (equal (efrit-agent--get-input) "x\nkeep me"))
                (should (region-active-p))
                (should (= (mark) start))
                (should (< (point) start)))
              (deactivate-mark)
              ;; the hint names both keys
              (let ((hint (efrit-agent-input-hint)))
                (should (string-match-p "RET sends" hint))
                (should (string-match-p "S-<return> newline" hint))))
          (efrit-agent--clear-input))))))

(ert-deftest test-efrit-agent-buffers-does-not-switch-buffers ()
  "`efrit-agent-buffers' finds agent buffers by `major-mode' without `set-buffer'.
Each switch went through the sandbox's `set-buffer' advice from the
header, mode and tab lines on every redisplay (2026-10-20: 34 ms per
call, the main steady cost while typing)."
  (let ((agent (generate-new-buffer " *agent-buffers-test*"))
        (other (generate-new-buffer " *agent-buffers-other*"))
        (switched nil))
    (unwind-protect
        (progn
          (with-current-buffer agent (efrit-agent-mode))
          (with-current-buffer other (fundamental-mode))
          (let ((found (cl-letf* ((orig (symbol-function 'set-buffer))
                                  ((symbol-function 'set-buffer)
                                   (lambda (b) (setq switched t) (funcall orig b))))
                         (efrit-agent-buffers))))
            (message "agent-buffers: %d found, switched=%s" (length found) switched)
            (should (memq agent found))
            (should-not (memq other found))
            (should-not switched)))
      (kill-buffer agent)
      (kill-buffer other))))

(ert-deftest test-efrit-agent-input-hint-is-cached-per-keymap ()
  "The hint is computed once per keymap object and recomputed when the map changes."
  (require 'efrit-agent-input)
  (let ((efrit-agent--input-hint-cache nil)
        (computed 0))
    (cl-letf* ((orig (symbol-function 'efrit-agent--compute-input-hint))
               ((symbol-function 'efrit-agent--compute-input-hint)
                (lambda (map) (cl-incf computed) (funcall orig map))))
      (let ((first (efrit-agent-input-hint)))
        (should (string-match-p "sends" first))
        (should (eq first (efrit-agent-input-hint)))
        (should (= computed 1))
        ;; a different keymap object: recomputed, with its own bindings
        (let ((efrit-agent-input-mode-map (make-sparse-keymap)))
          (define-key efrit-agent-input-mode-map (kbd "C-c C-c") #'efrit-agent-input-send)
          (let ((second (efrit-agent-input-hint)))
            (message "hint for a fresh map: %s" second)
            (should (= computed 2))
            (should (string-match-p "C-c C-c sends" second))))))))

(ert-deftest test-efrit-agent-quote-region ()
  "A region of the transcript lands in the input as a `> ' quote when
idle; when busy it is queued with an optional trailer."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (efrit-agent--add-user-message "earlier question")
    (let* ((session (efrit-agent-repl-session))
           (start (progn (goto-char (point-min)) (search-forward "earlier") (match-beginning 0)))
           (end (line-end-position)))
      (efrit-agent-quote-region start end)
      (should (equal "> earlier question" (efrit-agent--get-input)))
      (should (= (point) (point-max)))
      (efrit-agent--clear-input)
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "why?"))
                ((symbol-function 'efrit-agent-display) #'ignore))
        (efrit-repl-loop-hold session)
        (efrit-agent-quote-region start end)
        (should (equal '("> earlier question\n\nwhy?") (efrit-repl-session-queue session)))
        (should (efrit-agent--find-user-message "> earlier question\n\nwhy?" 'queued))
        ;; the quote line is drawn with a bar in place of the `> '
        (goto-char (point-min))
        (search-forward "why?")
        (search-backward "> earlier")
        (should (get-text-property (point) 'display))
        (efrit-repl-loop-release session)))))

(ert-deftest test-efrit-agent-narrow-to-turns ()
  "C-c C-z shows the last N turns; the input stays; C-c C-a widens."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (dolist (q '("first" "second" "third"))
      (efrit-agent--add-user-message q))
    (should (= 3 (length (efrit-agent--turn-starts))))
    (efrit-agent-narrow-to-turns 1)
    (should (buffer-narrowed-p))
    (let ((visible (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "third" visible))
      (should-not (string-match-p "second" visible))
      (should (>= (point-max) (marker-position efrit-agent--input-start))))
    (efrit-agent-narrow-to-turns 2)
    (should (string-match-p "second" (buffer-substring-no-properties (point-min) (point-max))))
    (efrit-agent-widen)
    (should-not (buffer-narrowed-p))))

(ert-deftest test-efrit-agent-input-list-edit ()
  "S-RET continues a list item, ends it when empty; TAB / S-TAB move an item."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (test-efrit-agent--type "- one")
    (efrit-agent-input-newline)
    (should (equal "- one\n- " (efrit-agent--get-input-raw)))
    (insert "two")
    (efrit-agent-input-indent-item)
    (should (equal "- one\n  - two" (efrit-agent--get-input-raw)))
    (efrit-agent-input-dedent-item)
    (should (equal "- one\n- two" (efrit-agent--get-input-raw)))
    ;; empty item: the marker goes and the list ends
    (efrit-agent-input-newline)
    (efrit-agent-input-newline)
    (should (equal "- one\n- two\n\n" (efrit-agent--get-input-raw)))
    ;; numbered
    (test-efrit-agent--type "3. c")
    (efrit-agent-input-newline)
    (should (equal "3. c\n4. " (efrit-agent--get-input-raw)))
    ;; plain text: a plain newline, and TAB completes rather than indents
    (test-efrit-agent--type "plain")
    (efrit-agent-input-newline)
    (should (equal "plain\n" (efrit-agent--get-input-raw)))
    (efrit-agent--clear-input)))

(ert-deftest test-efrit-agent-keys-resolve-by-context ()
  "RET, TAB and the digits are menu-item filters: `key-binding' shows
the command that will run, and a key that does not apply falls
through to the next map (the major mode's RET, self-insert for digits)."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    ;; in the input: RET sends, a digit types itself, TAB completes
    (goto-char (point-max))
    (efrit-agent-input-mode 1)
    (should (eq (key-binding (kbd "RET")) #'efrit-agent-input-send))
    (should (eq (key-binding (kbd "1")) #'self-insert-command))
    (should (eq (key-binding (kbd "TAB")) #'completion-at-point))
    ;; on a list item TAB indents
    (insert "- item")
    (should (eq (key-binding (kbd "TAB")) #'efrit-agent-input-indent-item))
    (efrit-agent--clear-input)
    ;; a pending question with two options: 1 and 2 answer, 3 types
    (setq efrit-agent--status 'waiting
          efrit-agent--pending-question (list "Which?" '("red" "blue") "now"))
    (should (commandp (key-binding (kbd "1"))))
    (should-not (eq (key-binding (kbd "1")) #'self-insert-command))
    (should (eq (key-binding (kbd "3")) #'self-insert-command))
    (setq efrit-agent--status 'idle efrit-agent--pending-question nil)
    ;; in the conversation: the major mode's RET
    (efrit-agent-input-mode -1)
    (goto-char (point-min))
    (should (eq (key-binding (kbd "RET")) #'efrit-agent-toggle-expand))))

(ert-deftest test-efrit-agent-cancel-key-is-not-shadowed-in-the-input ()
  "C-c C-k cancels the turn wherever point is.  The input map used to
bind it to a clear of the input, which shadowed cancel where point
always is and threw the draft away (2026-11-11).  C-c C-u kills the
input to the kill ring, and the clear command is a kill too."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (goto-char (point-max))
    (efrit-agent-input-mode 1)
    (should (eq (key-binding (kbd "C-c C-k")) #'efrit-agent-cancel))
    (should (eq (key-binding (kbd "C-c C-u")) #'efrit-agent-input-kill))
    (let ((kill-ring nil))
      (insert "a long draft")
      (efrit-agent-input-clear)
      (should (equal "" (efrit-agent--get-input)))
      (should (equal "a long draft" (car kill-ring))))))

(ert-deftest test-efrit-agent-regenerate-rewinds-before-the-human-message-not-a-tool-result ()
  "The rewind mark is the last HUMAN message; tool_result user messages
after it are skipped, so no tool_use is left without its result."
  (let ((session (efrit-repl-session-create default-directory)))
    (efrit-repl-session-add-user-message session "q1")
    ;; assistant tool_use, then its tool_result (a user message), then the answer
    (setf (efrit-repl-session-api-messages session)
          (append (efrit-repl-session-api-messages session)
                  (list `((role . "assistant")
                          (content . ,(vector `((type . "tool_use") (id . "t1") (name . "read_file") (input . nil))))))))
    (efrit-repl-session-add-tool-result session "t1" "contents")
    (efrit-repl-session-add-assistant-message session "answer")
    (should (= 4 (length (efrit-repl-session-api-messages session))))
    (should (efrit-repl-session-tool-result-message-p (nth 2 (efrit-repl-session-api-messages session))))
    ;; the mark is before q1 (index 0), not before the tool result (index 2)
    (should (equal '(0) (efrit-agent--history-mark-before-last-user session)))))

(ert-deftest test-efrit-agent-regenerate-replaces-only-on-success ()
  "Regenerate rewinds the history to before the last user message and
resends it; the old exchange is deleted when the new turn ends well
and kept when it fails."
  (with-efrit-agent-test-buffer
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions)
    (let* ((session (efrit-repl-session-create default-directory))
           (sent nil))
      (setq efrit-agent--repl-session session)
      (setf (efrit-repl-session-buffer session) (current-buffer))
      ;; a prior exchange in history and transcript
      (efrit-repl-session-add-user-message session "first q")
      (efrit-repl-session-add-assistant-message session "old answer")
      (efrit-agent--add-user-message "first q")
      (efrit-agent--append-to-conversation "old answer\n" '(efrit-type claude-message efrit-id "m1"))
      ;; the send stub does what the real one does to the history
      (cl-letf (((symbol-function 'efrit-agent--repl-send)
                 (lambda (input &optional _api)
                   (setq sent input)
                   (efrit-repl-session-add-user-message session input)
                   t)))
        (efrit-agent-regenerate))
      (should (equal "first q" sent))
      ;; history rewound to before the old pair, then the question re-added
      (should (= 1 (length (efrit-repl-session-api-messages session))))
      ;; transcript: old exchange still there plus the new user line
      (should (= 2 (length (efrit-agent--turn-starts))))
      (should (string-match-p "old answer" (buffer-string)))
      ;; a failed turn keeps it: both user lines stay
      (efrit-agent--on-turn-complete session "api-error")
      (should (string-match-p "old answer" (buffer-string)))
      (should-not efrit-agent--regenerate)
      (should (= 2 (length (efrit-agent--turn-starts))))
      ;; a fresh exchange, regenerated with success: only it is replaced
      (efrit-repl-session-add-assistant-message session "second answer")
      (efrit-agent--append-to-conversation "second answer\n" '(efrit-type claude-message efrit-id "m2"))
      (cl-letf (((symbol-function 'efrit-agent--repl-send)
                 (lambda (input &optional _api) (efrit-repl-session-add-user-message session input) t)))
        (efrit-agent-regenerate))
      (efrit-agent--on-turn-complete session "end_turn")
      (should-not (string-match-p "second answer" (buffer-string)))
      (should (string-match-p "old answer" (buffer-string)))
      (should (= 2 (length (efrit-agent--turn-starts)))))))

(ert-deftest test-efrit-agent-user-turn-keeps-prefix-and-text-faces ()
  "The user block background is layered under the prompt/text faces, not over them."
  (efrit)
  (with-current-buffer (efrit-agent--get-buffer)
    (efrit-agent--add-user-message "check limits")
    (goto-char (point-min)) (search-forward "check")
    (let ((face (get-text-property (point) 'face)))
      (should (memq 'efrit-agent-user-message (ensure-list face)))
      (should (memq 'efrit-agent-user-block (ensure-list face))))
    (goto-char (point-min)) (search-forward "❯")
    (should (memq 'efrit-agent-user-prefix (ensure-list (get-text-property (1- (point)) 'face))))))

(ert-deftest test-efrit-agent-review-rows-show-approve-and-reject ()
  "The reviewer's start and verdict events render as a tool-style row."
  (require 'efrit-review)
  (efrit)
  (with-current-buffer (efrit-agent--get-buffer)
    (efrit-publish 'review-start '((:session-id . "s") (:calls . 2) (:model . "m") (:prompt . "P")))
    (efrit-publish 'review-verdict '((:session-id . "s") (:verdict . approve)))
    (efrit-publish 'review-start '((:session-id . "s") (:calls . 1) (:model . "m") (:prompt . "P")))
    (efrit-publish 'review-verdict '((:session-id . "s") (:verdict . reject) (:reason . "wrong file")))
    (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
           ;; header rows only: the rejected one auto-expands and its
           ;; body mentions the reviewer too
           (rows (seq-filter (lambda (l) (string-match-p "[✓✗] review:" l)) (split-string text "\n"))))
      (should (= (length rows) 2))
      (should (string-match-p "✓ review: 2 tool calls · m · approved" (nth 0 rows)))
      (should (string-match-p "✗ review: 1 tool call · m · rejected · wrong file" (nth 1 rows))))
    ;; d expands in the transcript, inserts in the input
    (goto-char (point-min)) (search-forward "review")
    (should (eq (key-binding "d") 'efrit-agent-toggle-expand))
    (goto-char (point-max)) (efrit-agent--maybe-enable-input-mode)
    (should (eq (key-binding "d") 'self-insert-command))))

(ert-deftest test-efrit-agent-report-buffer-quits-and-opens-from-row ()
  (require 'efrit-tool-edit-buffer)
  (efrit)
  (unwind-protect
      (progn
        (efrit-tool-create-buffer '((name . "*efrit-report: T*") (content . "x\n") (mode . "text-mode")))
        (with-current-buffer "*efrit-report: T*"
          (should (eq (key-binding "q") 'quit-window))
          (should efrit-tool-report-buffer))
        (with-current-buffer (efrit-agent--get-buffer)
          (let ((h (make-hash-table :test 'equal)))
            (puthash "name" "*efrit-report: T*" h)
            (let ((id (efrit-agent-show-tool-start "buffer_create" h)))
              (efrit-agent-show-tool-result id "Created buffer '*efrit-report: T*' with 2 characters" t 0.0)))
          (let ((row (seq-find (lambda (l) (string-match-p "buffer_create" l))
                               (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n"))))
            (should (string-match-p "\\*efrit-report: T\\* (2 chars) · o opens" row)))
          ;; not shown until asked
          (should-not (get-buffer-window "*efrit-report: T*"))
          (goto-char (point-min)) (search-forward "buffer_create")
          (cl-letf (((symbol-function 'select-window) (lambda (w &rest _) w)))
            (efrit-agent-open-at-point))
          (should (get-buffer-window "*efrit-report: T*"))))
    (when (get-buffer "*efrit-report: T*")
      (ignore-errors (delete-window (get-buffer-window "*efrit-report: T*")))
      (kill-buffer "*efrit-report: T*"))))

(ert-deftest test-efrit-agent-display-reuses-window ()
  "Showing the agent buffer twice does not create a second window for it."
  (efrit)
  (let* ((buf (efrit-agent--get-buffer))
         (before (length (window-list))))
    (efrit-agent-display buf)
    (let ((after-first (length (window-list))))
      (efrit-agent-display buf)
      (efrit-agent-display buf t)
      (should (= (length (window-list)) after-first))
      (should (= 1 (length (get-buffer-window-list buf nil t))))
      (should (<= (- after-first before) 1)))))

(ert-deftest test-efrit-agent-quit-removes-the-split-eshell-style ()
  "The window efrit made for itself goes away on quit, in every path:
plain open, redisplay while visible, and reopen after switching away.
Batch Emacs may refuse to split a tiny frame; skip then."
  (set-frame-height nil 60)
  (delete-other-windows)
  (switch-to-buffer "*scratch*")
  (let ((buf (progn (efrit) (efrit-agent--get-buffer))))
    (skip-unless (> (length (window-list)) 1))
    (cl-flet ((quit-agent ()
                (select-window (get-buffer-window buf))
                (efrit-agent-quit)))
      ;; open + quit
      (quit-agent)
      (should (= 1 (length (window-list))))
      ;; open, show again while visible (a session does this), quit
      (efrit) (efrit-agent-display buf t) (efrit-agent--show-buffer)
      (quit-agent)
      (should (= 1 (length (window-list))))
      ;; the window is dedicated and carries a delete-window quit-restore
      (efrit)
      (let ((w (get-buffer-window buf)))
        (should (window-dedicated-p w))
        (should (eq 'window (car (window-parameter w 'quit-restore)))))
      (quit-agent)
      (should (= 1 (length (window-list))))
      ;; a side-by-side layout: quitting removes only efrit's split
      (split-window-right)
      (efrit)
      (should (= 3 (length (window-list))))
      (quit-agent)
      (should (= 2 (length (window-list))))
      (delete-other-windows)
      ;; killing the buffer (not quit-window) also removes the split
      (efrit)
      (should (= 2 (length (window-list))))
      (select-window (get-buffer-window buf))
      (kill-current-buffer)
      (should (= 1 (length (window-list))))
      ;; a window made by older code (plain split, not dedicated) is
      ;; upgraded when M-x efrit finds the buffer already in it
      (let* ((buf2 (progn (efrit) (efrit-agent--get-buffer)))
             (w (get-buffer-window buf2)))
        (set-window-dedicated-p w nil)
        (efrit)
        (should (window-dedicated-p w))
        (select-window w) (kill-current-buffer)
        (should (= 1 (length (window-list))))))))

(provide 'test-efrit-agent)

;;; test-efrit-agent.el ends here

(ert-deftest test-agent-note-replaces-earlier-note-with-same-key ()
  "A note carrying `:replaces' rewrites the earlier note with that key in place;
notes without a key, or with another key, are appended (sandbox ask +
outcome were two lines, 2026-09-30)."
  (with-temp-buffer
    (efrit-agent-mode)
    (efrit-agent--init-regions) (efrit-agent--setup-regions)
    (let* ((req (list 'req 1))
           (session (efrit-repl-session-create default-directory))
           (id (efrit-repl-session-id session)))
      (setq efrit-agent--repl-session session)
      (setf (efrit-repl-session-buffer session) (current-buffer))
      (efrit-agent--on-note `((:session-id . ,id) (:text . "⛨ shell_exec asks to run echo") (:kind . sandbox) (:replaces . ,req)))
      (efrit-agent--on-note `((:session-id . ,id) (:text . "⛨ other line") (:kind . sandbox)))
      (efrit-agent--on-note `((:session-id . ,id) (:text . "⛨ shell_exec: granted once, run echo") (:kind . sandbox) (:replaces . ,req)))
      (let ((text (buffer-substring-no-properties (point-min) efrit-agent--conversation-end)))
        (should-not (string-match-p "asks to run" text))
        (should (string-match-p "granted once, run echo" text))
        (should (string-match-p "other line" text))
        (should (< (string-match "granted once" text) (string-match "other line" text)))))))

(ert-deftest test-agent-shell-summary-counts-only-the-command-output ()
  "The row summary for shell_exec ignores the [Executed]/[Duration]/[Result] wrapper."
  (require 'efrit-agent-tools)
  (should (equal "TWO" (efrit-agent--smart-result-summary
                        "shell_exec" "\n[Executed: echo TWO]\n[Duration: 0.01s]\n[Result: TWO\n]" t)))
  (should (equal "2 lines output" (efrit-agent--smart-result-summary
                                   "shell_exec" "\n[Executed: ls]\n[Duration: 0.01s]\n[Result: a\nb\n]" t)))
  (should (equal "no output" (efrit-agent--smart-result-summary
                              "shell_exec" "\n[Executed: true]\n[Duration: 0.01s]\n[Result: ]" t)))
  (should (equal "3 lines output" (efrit-agent--smart-result-summary "bash" "a\nb\nc" t))))
