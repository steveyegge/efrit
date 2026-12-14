;;; efrit-agent.el --- Agentic session buffer for Efrit -*- lexical-binding: t -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; This module provides a structured, real-time view of agentic Efrit sessions.
;; Unlike the raw `*Efrit Progress*` buffer which shows all events linearly,
;; this buffer organizes information for interactive agentic workflows.
;;
;; The buffer shows:
;; - Session status and elapsed time
;; - Task progress from TODO tracking
;; - Activity log with expandable tool calls
;; - Input area for user interaction
;;
;; Following the Zero Client-Side Intelligence principle, this module
;; only DISPLAYS state - it does not make decisions about it.
;;
;; Module Structure:
;; - efrit-agent-core.el: State variables, region management, buffer lifecycle
;; - efrit-agent-render.el: Message rendering, streaming, thinking indicator
;; - efrit-agent-tools.el: Tool call display, expansion, diff formatting
;; - efrit-agent-input.el: Input minor mode, question handling
;; - efrit-agent-integration.el: Hook integrations with efrit-do/progress
;; - efrit-agent.el: Public API, faces, mode definition, keymaps (this file)

;;; Code:

(require 'cl-lib)
(require 'efrit-agent-core)
(require 'efrit-agent-render)
(require 'efrit-agent-svg-header)
(require 'efrit-sandbox-ui)
(declare-function efrit-api-stream-cancel "efrit-api-stream")
(declare-function efrit-http-cancel "efrit-http" (&optional request))
(autoload 'efrit-menu "efrit-menu" nil t)
(require 'efrit-agent-tools)
(require 'efrit-agent-input)
(require 'efrit-agent-menu)
(require 'efrit-transcript)
(require 'efrit-notify)
(require 'efrit-presets)
(require 'efrit-scope)
(require 'efrit-rewrite)
(require 'efrit-commit)
(require 'efrit-edit-history)
(require 'efrit-agent-instances)
(require 'efrit-commands)
(require 'efrit-prompts-library)
(require 'efrit-tool-last-error)
(require 'efrit-next-steps)
(require 'efrit-agent-dashboard)
(require 'efrit-agent-ring)
(require 'efrit-agent-diagnose)
(require 'efrit-agent-tab-line)
(require 'efrit-agent-consult)
(require 'efrit-tool-media)
(require 'efrit-tool-decisions)
(require 'efrit-timers)
(efrit-timers-ensure-tools)
;; timers saved by an earlier Emacs fire at the next look
(efrit-timers-ensure-poll)
(require 'efrit-notes)
(efrit-notes-ensure-tools)
(require 'efrit-handoff)   ; /handoff, /fork
(require 'efrit-magit)
;; the recorder costs nothing until an error happens; on by default so
;; "why did that fail?" has an answer
(efrit-last-error-mode 1)
(require 'efrit-repl-loop)
(require 'efrit-choice)   ; efrit-resume--choose-directory
(declare-function efrit-session-active "efrit-session")
(require 'efrit-agent-integration)
(require 'efrit-agent-fold)

;; Forward declarations to silence byte-compiler
(declare-function efrit-executor-cancel "efrit-executor")
(declare-function efrit-executor-respond "efrit-executor")
(declare-function efrit-progress-inject "efrit-progress")

;;; Faces

(defface efrit-agent-header
  '((t :weight bold :height 1.1))
  "Face for the buffer header."
  :group 'efrit-agent)

(defface efrit-agent-session-id
  '((t :foreground "gray60"))
  "Face for session ID display."
  :group 'efrit-agent)

(defface efrit-agent-command
  '((t :foreground "SkyBlue" :slant italic))
  "Face for the command summary."
  :group 'efrit-agent)

(defface efrit-agent-status-working
  '((t :foreground "green3" :weight bold))
  "Face for working status indicator."
  :group 'efrit-agent)

(defface efrit-agent-status-paused
  '((t :foreground "gold" :weight bold))
  "Face for paused status indicator."
  :group 'efrit-agent)

(defface efrit-agent-status-waiting
  '((t :foreground "DeepSkyBlue" :weight bold))
  "Face for waiting-for-input status indicator."
  :group 'efrit-agent)

(defface efrit-agent-status-complete
  '((t :foreground "green3" :weight bold))
  "Face for completed status indicator."
  :group 'efrit-agent)

(defface efrit-agent-status-failed
  '((t :foreground "red3" :weight bold))
  "Face for failed status indicator."
  :group 'efrit-agent)

(defface efrit-agent-section-header
  '((t :weight bold :foreground "DeepSkyBlue"))
  "Face for section headers."
  :group 'efrit-agent)

(defface efrit-agent-task-complete
  '((t :foreground "gray60"))
  "Face for completed tasks."
  :group 'efrit-agent)

(defface efrit-agent-task-current
  '((t :weight bold :foreground "yellow"))
  "Face for the current in-progress task."
  :group 'efrit-agent)

(defface efrit-agent-task-pending
  '((t :foreground "gray80"))
  "Face for pending tasks."
  :group 'efrit-agent)

(defface efrit-agent-timestamp
  '((t :foreground "gray60"))
  "Face for timestamps."
  :group 'efrit-agent)

(defface efrit-agent-tool-name
  '((t :weight bold :foreground "DarkOrange"))
  "Face for tool names."
  :group 'efrit-agent)

(defface efrit-agent-claude-message
  '((t :foreground "RoyalBlue"))
  "Face for Claude's messages."
  :group 'efrit-agent)

(defface efrit-agent-user-message
  '((t :foreground "gray90"))
  "Face for user messages (excluding the > prefix)."
  :group 'efrit-agent)

(defface efrit-agent-user-prefix
  '((t :foreground "gold" :weight bold))
  "Face for the > prefix on user messages."
  :group 'efrit-agent)

(defface efrit-agent-error
  '((t :foreground "red3"))
  "Face for error messages."
  :group 'efrit-agent)

(defface efrit-agent-button
  '((t :box (:line-width -1 :style released-button) :foreground "gray80"))
  "Face for clickable buttons."
  :group 'efrit-agent)

(defface efrit-agent-button-hover
  '((t :box (:line-width -1 :style released-button) :foreground "white" :background "gray30"))
  "Face for buttons on mouse hover."
  :group 'efrit-agent)

(defface efrit-agent-question
  '((t :weight bold :foreground "cyan"))
  "Face for pending questions from Claude."
  :group 'efrit-agent)

(defface efrit-agent-option
  '((t :box (:line-width -1 :style released-button) :foreground "LightGreen"))
  "Face for clickable option buttons."
  :group 'efrit-agent)

(defface efrit-agent-option-hover
  '((t :box (:line-width -1 :style released-button) :foreground "white" :background "DarkGreen"))
  "Face for option buttons on hover."
  :group 'efrit-agent)

(defface efrit-agent-input-prompt
  '((t :foreground "gold"))
  "Face for the input prompt."
  :group 'efrit-agent)

(defface efrit-agent-thinking
  '((t :foreground "gray60" :slant italic))
  "Face for thinking indicator."
  :group 'efrit-agent)

;; Diff-related faces (inherit from diff-mode where appropriate)
(defface efrit-agent-diff-header
  '((t :inherit diff-file-header))
  "Face for diff file headers."
  :group 'efrit-agent)

(defface efrit-agent-diff-hunk-header
  '((t :inherit diff-hunk-header))
  "Face for diff hunk headers (@@ ... @@)."
  :group 'efrit-agent)

(defface efrit-agent-diff-added
  '((t :inherit diff-added))
  "Face for added lines in diffs."
  :group 'efrit-agent)

(defface efrit-agent-diff-removed
  '((t :inherit diff-removed))
  "Face for removed lines in diffs."
  :group 'efrit-agent)

(defface efrit-agent-diff-context
  '((t :inherit diff-context))
  "Face for context lines in diffs."
  :group 'efrit-agent)

;; Importance level faces (for tool results)
(defface efrit-agent-importance-normal
  '((t :foreground "gray80"))
  "Face for normal importance tool results."
  :group 'efrit-agent)

(defface efrit-agent-importance-success
  '((t :foreground "green3" :weight bold))
  "Face for successful tool results."
  :group 'efrit-agent)

(defface efrit-agent-importance-warning
  '((t :foreground "gold" :weight bold))
  "Face for warning-level tool results."
  :group 'efrit-agent)

(defface efrit-agent-importance-error
  '((t :foreground "red3" :weight bold))
  "Face for error-level tool results, visually prominent."
  :group 'efrit-agent)

(defface efrit-agent-success
  '((t :foreground "green3"))
  "Face for success messages."
  :group 'efrit-agent)

(defface efrit-agent-warning
  '((t :foreground "gold"))
  "Face for warning messages."
  :group 'efrit-agent)

;;; Keymap

(defvar efrit-agent-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Navigation
    (define-key map (kbd "TAB") #'efrit-agent-next-section)
    (define-key map (kbd "<backtab>") #'efrit-agent-prev-section)
    (define-key map (kbd "S-TAB") #'efrit-agent-prev-section)
    (define-key map (kbd "M-n") #'efrit-agent-next-tool)
    (define-key map (kbd "M-p") #'efrit-agent-previous-tool)

    ;; Actions.  These live under the C-c prefix so they never shadow
    ;; fundamental editing/control keys (C-g, C-h, C-M-*, ...), which must
    ;; keep their standard meaning everywhere in the buffer, including the
    ;; editable input region.  The bare C-q/C-k convenience keys below stay
    ;; bound for the read-only conversation region and are shadowed back to
    ;; standard editing in `efrit-agent-input-mode-map'.
    (define-key map (kbd "C-q") #'efrit-agent-quit)
    (define-key map (kbd "C-k") #'efrit-agent-cancel)

    ;; Session management (canonical keybindings)
    (define-key map (kbd "C-c C-c") #'efrit-agent-send-input)  ; Send input
    (define-key map (kbd "C-c C-k") #'efrit-agent-cancel)      ; Kill/pause session
    (define-key map (kbd "C-c C-q") #'efrit-agent-quit)        ; Quit buffer
    (define-key map (kbd "C-c C-n") #'efrit-agent-new-session) ; New session
    (define-key map (kbd "C-c C-r") #'efrit-agent-resume)      ; Resume session
    (define-key map (kbd "C-c C-p") #'efrit-agent-pause)       ; Pause session
    (define-key map (kbd "C-c C-g") #'efrit-agent-refresh)     ; Refresh display
    (define-key map (kbd "C-c C-h") #'efrit-agent-browse-sessions) ; Browse sessions history
    (define-key map (kbd "C-c ?")   #'efrit-agent-menu)        ; The buffer's menu
    ;; Between agent buffers: next/previous in creation order, the
    ;; ones that need you, and by number (after the Claude desktop
    ;; app's chat keys and M-x Machina's ], 2026-10-14)
    (define-key map (kbd "C-c ]") #'efrit-agent-next)
    (define-key map (kbd "C-c [") #'efrit-agent-previous)
    (define-key map (kbd "C-c }") #'efrit-agent-next-attention)
    (define-key map (kbd "C-c {") #'efrit-agent-previous-attention)
    (define-key map (kbd "C-c C-z") #'efrit-agent-focus)
    (define-key map (kbd "C-c u") #'efrit-agent-toggle-unread)
    (dotimes (i 9)
      (define-key map (kbd (format "C-c %d" (1+ i)))
                  (intern (format "efrit-agent-switch-to-%d" (1+ i)))))
    ;; `?' in the read-only conversation opens the menu; in the input
    ;; it types a ? (the input minor mode shadows it)
    (define-key map (kbd "?") #'efrit-agent-menu)

    ;; Tool-call expansion.  `d' (details) works in the transcript,
    ;; which is read-only; in the input region it inserts a d as usual
    ;; because the input minor-mode map shadows it.
    ;; RET in the read-only conversation toggles the row at point (the
    ;; input minor mode shadows it with send); it used to fall through
    ;; to `newline' and say "text is read-only"
    (define-key map (kbd "RET") #'efrit-agent-toggle-expand)
    (define-key map (kbd "d") #'efrit-agent-toggle-expand)
    (define-key map (kbd "o") #'efrit-agent-open-at-point)
    (define-key map (kbd "C-c C-t") #'efrit-agent-toggle-expand)
    (define-key map (kbd "C-c C-e") #'efrit-agent-expand-all)
    (define-key map (kbd "C-c C-d") #'efrit-agent-collapse-all)
    (define-key map (kbd "C-c C-v") #'efrit-agent-cycle-verbosity)
    (define-key map (kbd "C-c C-o") #'efrit-agent-cycle-display-mode)
    (define-key map (kbd "C-c C-l") #'efrit-agent-cycle-header-style)
    (define-key map (kbd "C-c C-m") #'efrit-menu)
    (define-key map (kbd "C-c C-w") #'efrit-agent-copy-last-output)
    (define-key map (kbd "C-c C-i") #'efrit-agent-copy-session-id)
    (define-key map (kbd "C-c C-x") #'efrit-agent-restart)
    ;; several agent buffers (efrit-agent-instances); the C-c C-<letter>
    ;; space is full, the menu (C-c ?) has them too
    (define-key map (kbd "C-c l") #'efrit-agent-switch-instance)
    (define-key map (kbd "C-c t") #'efrit-agent-toggle)
    (define-key map (kbd "C-c I") #'efrit-agent-open-instance)
    ;; editor context: drop the current file's until you move on
    (define-key map (kbd "C-c C-;") #'efrit-context-dismiss)
    ;; the last answer's numbered next steps
    (define-key map (kbd "M-1") #'efrit-next-step-1)
    (define-key map (kbd "M-2") #'efrit-next-step-2)
    (define-key map (kbd "M-3") #'efrit-next-step-3)
    (define-key map (kbd "M-4") #'efrit-next-step-4)
    (define-key map (kbd "C-c g") #'efrit-grill-me)
    (define-key map (kbd "C-c C-,") #'efrit-agent-checkpoint)
    (define-key map (kbd "C-c ;") #'efrit-context-restore)
    (define-key map (kbd "C-c C-y") #'efrit-agent-quote-region)
    (define-key map (kbd "C-c p") #'efrit-scope-insert-prompt)
    (define-key map (kbd "C-c C-.") #'efrit-agent-regenerate)
    (define-key map (kbd "C-c C-b") #'efrit-markdown-copy-block)
    (define-key map (kbd "C-c C-j") #'efrit-markdown-insert-block-other-window)
    (define-key map (kbd "C-c C-f") #'efrit-transcript-open)
    (define-key map (kbd "C-c C-z") #'efrit-agent-narrow-to-turns)
    (define-key map (kbd "C-c C-a") #'efrit-agent-widen)
    ;; Image size: bare keys in the read-only transcript (the input
    ;; minor mode shadows them back to self-insert), C-c forms anywhere
    (define-key map (kbd "+") #'efrit-markdown-image-scale-increase)
    (define-key map (kbd "-") #'efrit-markdown-image-scale-decrease)
    (define-key map (kbd "=") #'efrit-markdown-image-scale-reset)
    (define-key map (kbd "C-c +") #'efrit-markdown-image-scale-increase)
    (define-key map (kbd "C-c -") #'efrit-markdown-image-scale-decrease)
    (define-key map (kbd "C-c =") #'efrit-markdown-image-scale-reset)

    ;; Input handling
    (define-key map (kbd "C-c C-s") #'efrit-agent-send-input)
    ;; Number keys 1-4 for option selection are handled separately in input mode
    ;; to avoid interfering with normal typing

    map)
  "Keymap for `efrit-agent-mode'.")

;;; Major Mode Definition

(defun efrit-agent--disarm-font-lock ()
  "Make font-lock a no-op in this buffer, whatever turns it on.
Every face in an agent buffer is placed by the renderers; font-lock's
keyword-less pass only erases.  `(font-lock-mode -1)' from the mode
body is undone by `global-font-lock-mode' on
`after-change-major-mode-hook', so the fontify and unfontify
functions are replaced instead, and `jit-lock' gets nothing to run."
  (setq-local font-lock-function #'ignore
              font-lock-fontify-region-function #'ignore
              font-lock-unfontify-region-function #'ignore
              font-lock-fontify-buffer-function #'ignore
              font-lock-unfontify-buffer-function #'ignore
              font-lock-defaults nil)
  (when (bound-and-true-p jit-lock-mode)
    (jit-lock-mode -1))
  (setq-local jit-lock-functions nil)
  ;; Redisplay fontifies through `fontification-functions'; a later
  ;; `jit-lock-register' (bug-reference, rainbow...) puts
  ;; `jit-lock-function' back, so that function is what the buffer
  ;; must defeat: text it visits is marked fontified and handed to
  ;; `jit-lock-functions', which stays empty here through the advice
  (setq-local fontification-functions nil)
  (font-lock-mode -1))

(defun efrit-agent--no-jit-lock-functions (fn &rest args)
  "Around `jit-lock-register': an agent buffer takes no fontifiers."
  (unless (derived-mode-p 'efrit-agent-mode)
    (apply fn args)))

(advice-add 'jit-lock-register :around #'efrit-agent--no-jit-lock-functions)

(defun efrit-agent--disarm-font-lock-when-enabled ()
  "On `font-lock-mode-hook': an agent buffer stays without fontification."
  (when (and font-lock-mode (derived-mode-p 'efrit-agent-mode))
    (efrit-agent--disarm-font-lock)))

(add-hook 'font-lock-mode-hook #'efrit-agent--disarm-font-lock-when-enabled)

;; Buffers alive across a reload
(dolist (b (buffer-list))
  (when (and (buffer-live-p b) (eq (buffer-local-value 'major-mode b) 'efrit-agent-mode))
    (with-current-buffer b (efrit-agent--disarm-font-lock))))

(define-derived-mode efrit-agent-mode text-mode "Efrit-Agent"
  "Major mode for Efrit agentic session display.

This buffer provides a conversation-first view of an Efrit agent session.
The buffer is divided into:
- Conversation region (read-only via text properties)
- Input region (editable): where you type responses

Status is shown in the header-line at top of window.

\\{efrit-agent-mode-map}"
  :group 'efrit-agent
  ;; Display settings
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local line-spacing 0.1)
  ;; The comint/eshell input model: the transcript and the prompt are
  ;; the `output' field, the typed text is the input.  `beginning-of-line'
  ;; then stops at the prompt and `kill-line' stops at the field edge.
  ;; Line motion (C-n/C-p) must still cross fields, as in comint.
  (setq-local inhibit-line-move-field-capture t)
  ;; Don't let cursor jump around during updates
  (setq-local cursor-in-non-selected-windows nil)
  ;; Every face here is placed by the renderers; there are no keywords.
  ;; Under `global-font-lock-mode' font-lock still marks each render
  ;; `fontified' nil and strips `face' at the next redisplay (the
  ;; `font-lock-face' mirror kept the display right, the renderers
  ;; composing on `face' did not; a heading split over two chunks came
  ;; out two colours, 2026-10-26).  `(font-lock-mode -1)' here is
  ;; undone by `global-font-lock-mode' from `after-change-major-mode-hook'
  ;; (and a `bug-reference-mode' jit function then erased the image
  ;; `display' of a generated picture, 2026-11-10).  So make font-lock
  ;; a no-op in this buffer instead: no fontification, no unfontify.
  (efrit-agent--disarm-font-lock)
  ;; the efrit logo stands for the mode name (tzz, 2026-10-14: "remove
  ;; the efrit-agent text, the e is enough"); `mode-name' stays
  ;; "Efrit-Agent" for `describe-mode' and `derived-mode-p' users
  (setq mode-name '(:eval (concat (or (efrit-agent-ring-mode-line-string) "Efrit-Agent")
                                        (efrit-agent-settings-mode-line))))
  ;; Initialize state
  (setq efrit-agent--expanded-items (make-hash-table :test 'equal))
  ;; Folded tool bodies are `invisible' text; let ellipses off and
  ;; make isearch honour `search-invisible' over them
  (add-to-invisibility-spec 'efrit-tool-body)
  ;; A finished turn's work rows fold the same way, under one header
  (add-to-invisibility-spec 'efrit-turn-work)
  (efrit-agent--setup-isearch)
  ;; @file mentions, /commands, drag and drop
  (efrit-agent-mentions-setup)
  ;; Initialize user expansion state tracking (persists across buffer updates)
  (unless efrit-agent--expansion-state
    (setq efrit-agent--expansion-state (make-hash-table :test 'equal)))
  ;; Initialize region markers
  (efrit-agent--init-regions)
  ;; Set up header-line for status display
  (efrit-agent--setup-header-line)
  ;; Load global history on first use
  (unless efrit-agent--global-history
    (efrit-agent--load-history))
  ;; Enable input mode when point moves to input region
  (add-hook 'post-command-hook #'efrit-agent--maybe-enable-input-mode nil t)
  ;; Remember which windows follow the output before each insert, so
  ;; streaming only scrolls those (efrit-agent--scroll-to-bottom)
  (add-hook 'before-change-functions #'efrit-agent--note-followers nil t)
  ;; Save session and clean up timer when buffer is killed; then drop
  ;; the session's in-memory tables (appended, so it runs after the
  ;; save whatever else joins the hook)
  (add-hook 'kill-buffer-hook #'efrit-agent--save-session-on-kill nil t)
  (add-hook 'kill-buffer-hook #'efrit-agent--cleanup-timer nil t)
  ;; an open question's menu sits in the minibuffer area and would
  ;; outlive the buffer it asks for
  (add-hook 'kill-buffer-hook #'efrit-agent--close-question-on-kill nil t)
  (add-hook 'kill-buffer-hook #'efrit-agent--forget-session-on-kill t t)
  ;; A running turn or queued inputs die with the buffer: ask first
  (add-hook 'kill-buffer-query-functions #'efrit-agent--kill-buffer-query nil t)
  ;; M-. on a rendered file reference visits it, M-, comes back
  (add-hook 'xref-backend-functions #'efrit-markdown-xref-backend nil t))

(defun efrit-agent--pending-work-description ()
  "What killing this agent buffer would lose, as a phrase, or nil.
Names the running turn, the queued inputs, or both."
  (let* ((session efrit-agent--repl-session)
         (running (and session (eq (efrit-repl-session-status session) 'working)))
         (queued (if session (length (efrit-repl-session-queue session)) 0)))
    (cond
     ((and running (> queued 0))
      (format "a running turn and %d queued input%s" queued (if (= queued 1) "" "s")))
     (running "a running turn")
     ((> queued 0) (format "%d queued input%s" queued (if (= queued 1) "" "s"))))))

(defun efrit-agent--kill-buffer-query ()
  "Confirm before killing an agent buffer with a running turn or a queue.
On `kill-buffer-query-functions', buffer-local.  Non-nil lets the
kill proceed; a running turn is cancelled first so its request stops
with the buffer."
  (let ((pending (efrit-agent--pending-work-description)))
    (or (null pending)
        (when (yes-or-no-p (format "%s has %s; kill it anyway? " (buffer-name) pending))
          (when (eq (efrit-repl-session-status efrit-agent--repl-session) 'working)
            (ignore-errors (efrit-agent-cancel)))
          t))))

;;; Interactive Commands

(defun efrit-agent-quit ()
  "Quit the agent buffer without canceling the session."
  (interactive)
  (quit-window))

(defun efrit-agent-cancel ()
  "Cancel the running turn.
For the REPL session: an in-flight request is aborted, a turn between
requests or running a tool is asked to stop at the next check, and a
turn waiting on a question is ended so the next input is a new turn
\(the model's question is withdrawn).  The efrit-do session, when one
is active, is cancelled as before."
  (interactive)
  (if (or (memq efrit-agent--status '(working paused waiting))
          ;; The UI may read idle while the session is stuck working
          ;; (a turn that never sent its first request, 2026-10-21);
          ;; the session's own status decides
          (and efrit-agent--repl-session
               (memq (efrit-repl-session-status efrit-agent--repl-session)
                     '(working waiting paused))))
      (let ((session efrit-agent--repl-session))
        ;; Abort this session's in-flight streaming request first so
        ;; the model actually stops, not just the UI.  Only this
        ;; session's: other agent buffers keep running, and with no
        ;; REPL session nothing in flight is touched (nil cancels
        ;; nothing; `all' is the interactive sweep).
        (when (and session (fboundp 'efrit-api-stream-cancel))
          (efrit-api-stream-cancel (efrit-repl-session-id session)))
        ;; A tool waiting on its own request (image or video
        ;; generation, a decision batch) ends it too: the tool returns
        ;; "cancelled" and the loop goes on to read the flag
        (when (and session (fboundp 'efrit-http-cancel))
          (efrit-http-cancel (efrit-repl-session-id session)))
        (when session
          (pcase (efrit-repl-session-status session)
            ;; Inside a tool: the loop checks the flag before its next
            ;; request and finishes "paused".  Nothing in flight at
            ;; all (a turn that never started, or a callback that died
            ;; between the response and the next request): nothing
            ;; will ever read the flag, end the turn now
            ('working
             (if (or (efrit-repl-loop--entry-dead-p session)
                     (efrit-repl-loop-idle-between-requests-p session))
                 (progn (efrit-repl-loop-abandon-turn session)
                        (message "Efrit: turn ended (nothing was in flight)"))
               (setf (efrit-repl-session-interrupt-requested session) t)
               (message "Efrit: stopping; the turn ends when the running %s returns"
                        (if (eq efrit-repl-loop--tool-session session) "tool" "request"))))
            ;; Waiting on request_user_input: nothing is in flight,
            ;; the loop is gone; just end the turn
            ((or 'waiting 'paused)
             (setf (efrit-repl-session-pending-question session) nil)
             (setq efrit-agent--pending-question nil)
             (efrit-agent--reset-input-prompt)
             (efrit-repl-loop-abandon-turn session)
             (message "Efrit: turn ended; the question is withdrawn"))))
        ;; The efrit-do session, only when this buffer is its surface
        (when (and (efrit-session-active) (null session) efrit-agent--session-id)
          (efrit-executor-cancel))
        ;; A cancel is the user's choice, not a failure: `failed' kept
        ;; an earlier turn's error text in the header (ef-1xb)
        (setq efrit-agent--failure-reason nil)
        (efrit-agent-set-status 'interrupted (current-buffer))
        ;; Update status in place: a full render here erased the
        ;; incrementally rendered conversation (ef-7t0)
        (efrit-agent--refresh-status-line))
    (message "No active session to cancel")))

(defun efrit-agent-resume ()
  "Resume a paused/waiting session by prompting for user input.
If the session is waiting for user input, prompts for a response."
  (interactive)
  (cond
   ((eq efrit-agent--status 'waiting)
    ;; Session is waiting for user input - use efrit-executor-respond
    (call-interactively #'efrit-executor-respond)
    (efrit-agent-set-status 'working)
    (efrit-agent--refresh-status-line))
   ((eq efrit-agent--status 'paused)
    (message "Session resume not yet implemented"))
   (t
    (message "Session is not paused or waiting for input"))))

(defun efrit-agent-new-session ()
  "Start a new conversation session in the current agent buffer.
Clears the conversation history and starts fresh with a new prompt."
  (interactive)
  (let ((command (read-string "Enter command for new session: " nil 'efrit-do-history)))
    (when (and command (not (string-empty-p (string-trim command))))
      ;; Create a new session using the REPL input path
      (require 'efrit-agent-input)
      (efrit-agent--clear-conversation)
      (efrit-agent--reset-input-prompt)
      ;; Start the new session through the input handler
      ;; which will use the persistent REPL session model
      (when efrit-agent--input-start
        (goto-char (marker-position efrit-agent--input-start))
        (insert command)
        (efrit-agent-input-send)))))

(defun efrit-agent--clear-conversation ()
  "Clear the conversation history from the agent buffer.
Resets the display while preserving session state."
  (when (and efrit-agent--conversation-end
             (marker-position efrit-agent--conversation-end))
    (let ((inhibit-read-only t))
      ;; Delete from point-min to conversation-end
      (delete-region (point-min)
                    (marker-position efrit-agent--conversation-end))))
  ;; Reset state
  (setq efrit-agent--activities nil)
  (setq efrit-agent--todos nil)
  (setq efrit-agent--pending-question nil)
  (setq efrit-agent--streaming-message nil))

(defun efrit-agent-browse-sessions ()
  "Open a browser of recent sessions.
Shows a list of recent agent buffer sessions with timestamps and summaries."
  (interactive)
  (efrit-resume))

(defun efrit-resume--first-user-text (session)
  "The first human message of SESSION as one line, or nil."
  (let ((entry (cl-find-if (lambda (e) (and (eq (plist-get e :role) 'user)
                                            (stringp (plist-get e :content))))
                           (efrit-repl-session-conversation session))))
    (and entry (replace-regexp-in-string "[\n\r]+" " " (plist-get entry :content)))))

(defun efrit-resume-candidates ()
  "The saved sessions as (LABEL . ID), newest activity first.
LABEL is \"ID | time | project | first words\", so the id and any
part of it complete; 2026-11-11 the id was not in the label and
typing it got \"match required\"."
  (require 'efrit-session-persist)
  (let ((rows nil))
    (dolist (s (efrit-session-persist-list))
      (let* ((id (car s))
             (session (ignore-errors (efrit-session-persist-load id)))
             (project (and session (efrit-repl-session-project-root session)))
             (preview (or (and session (efrit-resume--first-user-text session)) "(empty)")))
        (push (cons (format "%s | %s | %s | %s"
                            id
                            (or (nth 2 s) (nth 1 s) "?")
                            (or (and project (not (string-empty-p project))
                                     (abbreviate-file-name project))
                                "?")
                            (truncate-string-to-width preview 40 nil nil "…"))
                    id)
              rows)))
    (sort rows (lambda (a b) (string> (car a) (car b))))))

(defun efrit-resume-match-session-id (input &optional choices)
  "The saved session id INPUT names: a candidate label, a full id, or a unique part of one.
CHOICES defaults to `efrit-resume-candidates'.  Signals a `user-error'
when nothing or more than one matches."
  (let ((choices (or choices (efrit-resume-candidates))))
    (or (cdr (assoc input choices))
        (and (rassoc input choices) input)
        (let ((hits (cl-remove-if-not (lambda (c) (string-search input (cdr c))) choices)))
          (cond ((= 1 (length hits)) (cdar hits))
                ((null hits) (user-error "No saved session matches %S" input))
                (t (user-error "%d saved sessions match %S; give more of the id"
                               (length hits) input)))))))

(defun efrit-resume-read-session-id (&optional prompt)
  "Read a saved session with completion; return its id.
Typing a full id, or an unambiguous tail of one such as \"232956\",
is accepted even when the completion table did not match it."
  (let ((choices (efrit-resume-candidates)))
    (efrit-resume-match-session-id
     (completing-read (or prompt "Resume session: ") choices nil nil)
     choices)))

;;;###autoload
(defun efrit-resume ()
  "Resume a previous Efrit session from disk.
Shows a list of recent sessions, newest activity first, as
\"id | time | project | first words\"; any part of a line completes,
and a bare id or a unique tail of one is accepted as typed."
  (interactive)
  (if (null (efrit-resume-candidates))
      (message "No saved sessions found")
    (efrit-resume-session (efrit-resume-read-session-id))))

(defun efrit-resume--render-entry (role content)
  "Draw one restored conversation ENTRY of ROLE in the current agent buffer.
A string renders as the live turn did.  Assistant content kept as
blocks (a vector or list of text and tool_use blocks) renders its text
and one dim line naming the tools; before 2026-11-11 a restore
crashed on the first such entry (`stringp')."
  (pcase role
    ('user (when (stringp content) (efrit-agent--add-user-message content)))
    ('assistant
     (cond
      ((stringp content) (efrit-agent--add-claude-message content))
      ((or (vectorp content) (listp content))
       (let ((text (string-trim (efrit-repl-session--content-text content)))
             (tools (delq nil (mapcar (lambda (b)
                                        (and (equal (efrit-content-block-get b "type") "tool_use")
                                             (efrit-content-block-get b "name")))
                                      (append content nil)))))
         (unless (string-empty-p text)
           (efrit-agent--add-claude-message text)
           (efrit-agent--stream-end-message))
         (when tools
           (efrit-agent--append-to-conversation
            (concat "  ⚙ " (mapconcat #'identity (delete-dups tools) ", ") "\n")
            '(face shadow)))))))))

(defcustom efrit-resume-directory 'ask
  "Where a resumed session works when its saved directory is not the current one.
`saved': the directory the session worked in.  `current': the
directory of the buffer you resume from (a remote root saved with a
Gnus analysis would otherwise come back with it, 2026-11-11).  `ask':
choose each time; this is the default.  When the two are the same, or
the saved one no longer exists, nothing is asked."
  :type '(choice (const :tag "Ask when they differ" ask)
                 (const :tag "The session's saved directory" saved)
                 (const :tag "The current directory" current))
  :group 'efrit-agent)

(defun efrit-resume--choose-directory (session)
  "The directory the resumed SESSION works in, per `efrit-resume-directory'."
  (let* ((saved (let ((r (efrit-repl-session-project-root session)))
                  (and r (not (string-empty-p r)) (file-directory-p r)
                       (file-name-as-directory (expand-file-name r)))))
         (current (file-name-as-directory (expand-file-name default-directory))))
    (cond
     ((null saved) current)
     ;; the same place under two spellings (a symlinked home, "~/"
     ;; against the expanded form) is not a choice
     ((or (equal saved current)
          (equal (file-truename saved) (file-truename current)))
      saved)
     ((eq efrit-resume-directory 'saved) saved)
     ((eq efrit-resume-directory 'current) current)
     (t
      (let ((answer (efrit-choice-read
                     "Resume where?"
                     (list (list "s" (format "its saved directory  %s" (abbreviate-file-name saved)) saved)
                           (list "c" (format "the current directory  %s" (abbreviate-file-name current)) current))
                     :detail "The session's tools, grants and shell run there; /cd changes it later."
                     :allow-typed nil
                     :label "where a resumed session works")))
        (if (stringp answer) answer (user-error "Resume cancelled")))))))

(defun efrit-resume-session (session-id)
  "Resume session with SESSION-ID in a new agent buffer.
The buffer the command was given in is left as it is (tzz,
2026-11-11: a resume into the current buffer lost it).  Where the new
buffer works is the session's saved directory, or the one you are in,
per `efrit-resume-directory'; when they differ and the option is
`ask', you choose.  Interactively, reads the id with completion
\(`efrit-resume-read-session-id')."
  (interactive (list (efrit-resume-read-session-id)))
  (require 'efrit-session-persist)
  (require 'efrit-agent-instances)
  (let* ((session (efrit-session-persist-load session-id))
         (worktree (and session (fboundp 'efrit-repl-session-meta-get)
                        (efrit-repl-session-meta-get session :worktree))))
    (cond
     ((null session)
      (message "Failed to load session %s" session-id))
     ;; a session made for a worktree that is gone: say so, start
     ;; nothing in its place (after M-x Machina: a failed resume must
     ;; never silently become a new conversation, 2026-10-14)
     ((and worktree (not (file-directory-p worktree)))
      (user-error "Session %s worked in %s, which no longer exists; M-x efrit-agent-relocate-session to point it elsewhere"
                  session-id (abbreviate-file-name worktree)))
     (t
      (let* ((root (efrit-resume--choose-directory session))
             (buffer (efrit-agent-instance-create root (substring session-id -6))))
        (with-current-buffer buffer
          ;; Restore the REPL session into the fresh buffer; the
          ;; session's own buffer and root follow the choice
          (setq efrit-agent--repl-session session)
          (setf (efrit-repl-session-buffer session) buffer)
          (setf (efrit-repl-session-project-root session) root)
          (efrit-agent--clear-conversation)
          ;; Restore conversation to display.  The conversation is
          ;; kept oldest first (add-* append); the old `reverse' here
          ;; drew it backwards, which went unnoticed while the
          ;; first block entry crashed the loop.
          (dolist (entry (efrit-repl-session-conversation session))
            (efrit-resume--render-entry (plist-get entry :role)
                                        (plist-get entry :content)))
          (efrit-agent--stream-end-message)
          ;; Set status to idle (ready for more input), unless a
          ;; permission waited for the user when Emacs stopped
          ;; (efrit-deferred, 0.33.0): then the question is asked again
          ;; and the next input answers it
          (let ((pending (efrit-repl-session-pending-question session)))
            (if (and pending (eq (plist-get (nth 3 pending) :kind) 'permission))
                (progn
                  (efrit-repl-session-set-status session 'waiting)
                  (setq efrit-agent--status 'waiting)
                  (efrit-agent-show-question (nth 0 pending) (nth 1 pending) buffer)
                  (efrit-publish 'question `((:session-id . ,session-id) (:question . ,(nth 0 pending))
                                             (:options . ,(nth 1 pending)) (:kind . permission))))
              (setq efrit-agent--status 'idle)
              (when (fboundp 'efrit-agent-set-status)
                (efrit-agent-set-status 'idle))))
          ;; Update header
          (setq efrit-agent--session-id session-id)
          (force-mode-line-update))
        ;; Display and focus
        (efrit-agent-display buffer t)
        (with-current-buffer buffer
          (when (and efrit-agent--input-start
                     (marker-position efrit-agent--input-start))
            (goto-char efrit-agent--input-start)))
        (message "Resumed session %s" session-id))))))

(defun efrit-agent-refresh ()
  "Refresh the status display.
The conversation is rendered incrementally and cannot be rebuilt
from session data, so only the status line and header-line are
refreshed; a full render destroyed the transcript (ef-7t0)."
  (interactive)
  (efrit-agent--refresh-status-line)
  (force-mode-line-update))

(defun efrit-agent--turn-starts ()
  "Positions where user turns start, in buffer order."
  ;; Two user lines in a row share `efrit-type', so the run boundary
  ;; is the message id, not the type
  (let ((starts nil) (pos (point-min)))
    (while (setq pos (text-property-any pos (point-max) 'efrit-type 'user-message))
      (push pos starts)
      (setq pos (or (next-single-property-change pos 'efrit-id) (point-max))))
    (nreverse starts)))

(defun efrit-agent-narrow-to-turns (count)
  "Narrow the buffer to the last COUNT turns (prefix argument, default 1).
A turn is a user line and everything after it up to the next one;
the input stays visible.  `efrit-agent-widen' undoes it."
  (interactive "p")
  (widen)
  (let* ((starts (efrit-agent--turn-starts))
         (n (max 1 (or count 1)))
         (start (or (nth (max 0 (- (length starts) n)) starts) (point-min))))
    (unless starts (user-error "No turns yet"))
    (narrow-to-region start (point-max))
    (message "Showing the last %d turn%s; C-c C-a widens" (min n (length starts))
             (if (= 1 (min n (length starts))) "" "s"))))

(defun efrit-agent-widen ()
  "Show the whole conversation again."
  (interactive)
  (widen)
  (goto-char (point-max)))

(defun efrit-agent-next-section ()
  "Move to the next section in the buffer."
  (interactive)
  (let ((pos (next-single-property-change (point) 'efrit-agent-section)))
    (when pos
      (goto-char pos)
      (when (get-text-property pos 'efrit-agent-section)
        (forward-line 1)))))

(defun efrit-agent-prev-section ()
  "Move to the previous section in the buffer."
  (interactive)
  (let ((pos (previous-single-property-change (point) 'efrit-agent-section)))
    (when pos
      (goto-char pos)
      (when-let* ((prev (previous-single-property-change pos 'efrit-agent-section)))
        (goto-char prev)))))

(defun efrit-agent-next-tool ()
  "Move to the next tool call in the buffer."
  (interactive)
  (let ((start (point))
        (found nil))
    ;; First, move past current tool if we're on one
    (when (get-text-property (point) 'efrit-id)
      (goto-char (or (next-single-property-change (point) 'efrit-id)
                     (point-max))))
    ;; Search for next tool-call
    (while (and (< (point) (point-max)) (not found))
      (let ((id (get-text-property (point) 'efrit-id))
            (type (get-text-property (point) 'efrit-type)))
        (if (and id (eq type 'tool-call))
            (setq found t)
          (goto-char (or (next-single-property-change (point) 'efrit-id)
                         (point-max))))))
    (if found
        (message "Tool: %s" (get-text-property (point) 'efrit-tool-name))
      (goto-char start)
      (message "No more tool calls"))))

(defun efrit-agent-previous-tool ()
  "Move to the previous tool call in the buffer."
  (interactive)
  (let ((start (point))
        (found nil))
    ;; Move before current position
    (when (> (point) (point-min))
      (goto-char (1- (point))))
    ;; Search backwards for tool-call
    (while (and (> (point) (point-min)) (not found))
      (let ((id (get-text-property (point) 'efrit-id))
            (type (get-text-property (point) 'efrit-type)))
        (if (and id (eq type 'tool-call))
            (setq found t)
          (goto-char (or (previous-single-property-change (point) 'efrit-id)
                         (point-min))))))
    ;; If we found one, make sure we're at the start of it
    (when found
      (let ((id (get-text-property (point) 'efrit-id)))
        (while (and (> (point) (point-min))
                    (equal (get-text-property (1- (point)) 'efrit-id) id))
          (goto-char (1- (point))))))
    (if found
        (message "Tool: %s" (get-text-property (point) 'efrit-tool-name))
      (goto-char start)
      (message "No more tool calls"))))

(defun efrit-agent-copy-tool-output ()
  "Copy the current tool's full result to the kill ring."
  (interactive)
  (let* ((tool-id (get-text-property (point) 'efrit-id))
         (tool-type (get-text-property (point) 'efrit-type)))
    (unless (and tool-id (eq tool-type 'tool-call))
      (user-error "No tool at point"))
    (let ((result (get-text-property (point) 'efrit-tool-result))
          (name (get-text-property (point) 'efrit-tool-name)))
      (if result
          (progn
            (kill-new (format "%s" result))
            (message "Copied %s result (%d chars)" name (length (format "%s" result))))
        (message "Tool %s has no result yet" name)))))

(defun efrit-agent-open-at-point ()
  "Open what the tool row at point produced: a report buffer or a file.
For `buffer_create' rows that is the report buffer, shown as a popup
\(`q' closes it); for file tools it is the file.  Other rows expand."
  (interactive)
  (let* ((name (get-text-property (point) 'efrit-tool-name))
         (input (get-text-property (point) 'efrit-tool-input))
         (buffer-name (and input (member name '("buffer_create" "create_buffer"))
                           (efrit-agent--input-field input "name")))
         (path (and input (efrit-agent--input-field input "path" "file_path" "file"))))
    (cond
     ((and buffer-name (get-buffer buffer-name))
      (require 'efrit-ui-helpers)
      (let ((win (display-buffer (get-buffer buffer-name)
                                 '((display-buffer-reuse-window display-buffer-at-bottom)
                                   (window-height . 0.4)
                                   (dedicated . t)))))
        (when (window-live-p win) (select-window win))))
     (buffer-name (message "Buffer %s no longer exists" buffer-name))
     ;; The path is the model's tool input, shown even on a denied row:
     ;; `file-exists-p' on a TRAMP name opens the connection (a
     ;; `/sudo::' prefix asks for the root password), so a remote path
     ;; is opened only on the host the agent already works on
     ((and (stringp path) (file-remote-p path)
           (not (equal (file-remote-p path) (file-remote-p default-directory))))
      (message "Not opening %s: a remote path outside the agent's host" path))
     ((and (stringp path) (or (file-regular-p path) (file-directory-p path)))
      (find-file-other-window path))
     ;; a FIFO or a device blocks `find-file' until C-g
     ((and (stringp path) (file-exists-p path))
      (message "Not opening %s: not a regular file or a directory" path))
     (t (efrit-agent-toggle-expand)))))

(defun efrit-agent-toggle-expand (&optional recursive)
  "Toggle expansion of the tool call at point.
In conversation region, expands/collapses tool calls to show input and
results.  On a folded turn, RECURSIVE (\\[universal-argument]) opens or
closes every tool row inside along with it."
  (interactive "P")
  ;; Legacy activity items (efrit-agent-item-id) only existed in the
  ;; full-render layout, which no session path produces anymore; the
  ;; old fallback's full render destroyed the transcript (ef-7t0).
  (cond
   ((eq (get-text-property (point) 'efrit-type) 'turn-fold) (efrit-agent-fold-toggle recursive))
   ((efrit-agent--toggle-tool-expansion))
   (t (message "No expandable tool call at point"))))

(defun efrit-agent--row-in-closed-fold-p (pos)
  "Non-nil when the row at POS is hidden under a closed turn fold.
Expanding such a row lifts its body out of the fold while the row's
own line stays hidden: an orphan block under the fold header."
  (and (get-text-property pos 'efrit-fold)
       (eq (get-text-property pos 'invisible) 'efrit-turn-work)))

(defun efrit-agent-expand-all ()
  "Expand all tool calls in the buffer.
Sets user expansion state for all tools, overriding display-mode and hints.
Rows under a closed turn fold are left alone; open the fold first."
  (interactive)
  (let ((count 0))
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (let ((tool-id (get-text-property (point) 'efrit-id))
              (tool-type (get-text-property (point) 'efrit-type))
              (expanded (get-text-property (point) 'efrit-tool-expanded)))
          (when (and tool-id (eq tool-type 'tool-call)
                     (not (efrit-agent--row-in-closed-fold-p (point))))
            ;; Record user preference for expansion
            (when efrit-agent--expansion-state
              (puthash tool-id t efrit-agent--expansion-state))
            ;; Expand if not already
            (unless expanded
              (efrit-agent--toggle-tool-expansion)
              (cl-incf count))))
        (goto-char (or (next-single-property-change (point) 'efrit-id)
                       (point-max)))))
    (message "Expanded %d tool call%s" count (if (= count 1) "" "s"))))

(defun efrit-agent-collapse-all ()
  "Collapse all tool calls in the buffer.
Sets user expansion state for all tools, overriding display-mode and hints.
Rows under a closed turn fold are left alone."
  (interactive)
  (let ((count 0))
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (let ((tool-id (get-text-property (point) 'efrit-id))
              (tool-type (get-text-property (point) 'efrit-type))
              (expanded (get-text-property (point) 'efrit-tool-expanded)))
          (when (and tool-id (eq tool-type 'tool-call)
                     (not (efrit-agent--row-in-closed-fold-p (point))))
            ;; Record user preference for collapse
            (when efrit-agent--expansion-state
              (puthash tool-id nil efrit-agent--expansion-state))
            ;; Collapse if expanded
            (when expanded
              (efrit-agent--toggle-tool-expansion)
              (cl-incf count))))
        (goto-char (or (next-single-property-change (point) 'efrit-id)
                       (point-max)))))
    (message "Collapsed %d tool call%s" count (if (= count 1) "" "s"))))

(defun efrit-agent-cycle-verbosity ()
  "Cycle through verbosity levels."
  (interactive)
  (setq efrit-agent-verbosity
        (pcase efrit-agent-verbosity
          ('minimal 'normal)
          ('normal 'verbose)
          ('verbose 'minimal)))
  ;; Affects future tool rendering only; re-rendering the existing
  ;; conversation destroyed it (ef-7t0)
  (message "Verbosity: %s" efrit-agent-verbosity))

(defun efrit-agent-cycle-display-mode ()
  "Cycle through display modes (minimal/smart/verbose).
minimal: All tool results collapsed, ignore auto_expand hints.
smart: Respect Claude's auto_expand hints.
verbose: All tool results expanded, ignore auto_expand hints."
  (interactive)
  (setq efrit-agent-display-mode
        (pcase efrit-agent-display-mode
          ('minimal 'smart)
          ('smart 'verbose)
          ('verbose 'minimal)))
  (message "Display mode: %s" efrit-agent-display-mode)
  (force-mode-line-update))

(defun efrit-agent-help ()
  "Show help for agent buffer key bindings."
  (interactive)
  (let ((help-text
         (format "Efrit Agent Buffer Help
%s

Navigation:
   TAB / S-TAB    Move between sections
   M-n            Next tool call
   M-p            Previous tool call (when not in input)
   RET            Expand/collapse tool call at point

 Actions (C-c prefix keeps standard editing keys free):
   C-c C-g        Refresh display
   C-c C-q        Quit buffer (session continues)
   C-c C-t        Toggle expand tool call at point
   C-c C-e        Expand all tool calls
   C-c C-d        Collapse all tool calls
   C-c C-v        Cycle verbosity (minimal/normal/verbose)
   C-c C-o        Cycle display mode (minimal/smart/verbose)
   C-c ?  (or ? in the transcript)  The command menu
   M-x efrit-agent-help             This text

 Session Management (canonical keybindings):
   C-c C-c        Send input / Continue session
   C-c C-k        Kill/pause session
   C-c C-n        New session
   C-c C-r        Resume paused session
   C-c C-p        Pause session
   C-c C-h        Browse session history

Verbosity Levels:
  minimal        Show 20 chars result, 3 lines when expanded
  normal         Show 40 chars result, 10 lines when expanded
  verbose        Show 80 chars result, 50 lines when expanded

Display Modes:
  minimal        All tool results collapsed (ignore hints)
  smart          Respect Claude's auto_expand hints (default)
  verbose        All tool results expanded (ignore hints)

Expand/Collapse:
  Tool calls show %s (collapsed) or %s (expanded)
  Press RET on a tool call to toggle details
  Expanded view shows input parameters and full result

Display Style:
  Current: %s
  Set `efrit-agent-display-style' to 'ascii for terminal compatibility

Input (when in input region):
  RET            Send the input (from any line of it)
  S-RET          Insert a newline (also C-j); on a list item, the next item
  TAB / S-TAB    On a list item: indent / dedent it (TAB completes elsewhere)
  S-<arrows>     Extend the selection (shift-select works in the input)
  C-c C-c        Send input
  C-c C-s        Send input
  C-c C-u        Kill the input (C-y brings it back); C-c C-k cancels the turn
  M-p            Previous input history
  M-n            Next input history (or restore what you were typing)
  TAB            Context-aware completion
  1-4            Select option 1-4 (when options available)
  i              Inject guidance to Claude mid-session

Completion:
  TAB completes based on conversation context:
  - File paths from tool calls (read_file, write_file, etc.)
  - Options from pending questions (1, 2, 3, 4 and option text)
  - Common responses (yes, no, continue, cancel, skip)

History:
  Input history is saved per-session and globally.
  Global history persists across Emacs restarts.
  Configure with `efrit-agent-history-file' and
  `efrit-agent-history-max-size'.

Press q to close this help."
                 (make-string 43 ?=)
                 (efrit-agent--char 'expand-collapsed)
                 (efrit-agent--char 'expand-expanded)
                 efrit-agent-display-style)))
    (with-help-window "*Efrit Agent Help*"
      (princ help-text))))

(defun efrit-agent-send-input ()
  "Send user input to the session by delegating to the input module.
Reads from the input region and routes to appropriate handler
(respond to question, inject guidance, or start new session)."
  (interactive)
  (require 'efrit-agent-input)
  (call-interactively #'efrit-agent-input-send))

(defun efrit-agent-abort ()
  "Abort the current operation."
  (interactive)
  (efrit-agent-cancel))

(defun efrit-agent-inject-guidance ()
  "Inject guidance into the current session.
This allows you to provide hints or direction to Claude mid-session,
even when not waiting for explicit input."
  (interactive)
  (unless efrit-agent--session-id
    (user-error "No active session"))
  (let ((guidance (read-string "Guidance for Claude: ")))
    (when (and guidance (not (string-empty-p guidance)))
      (efrit-progress-inject efrit-agent--session-id 'guidance guidance)
      ;; Add to activity log
      (efrit-agent-add-activity
       (list :type 'message
             :text (format "💡 Guidance: %s" guidance)
             :timestamp (current-time)))
      (message "Guidance injected"))))

;;; Rendering (legacy full-buffer render)

(defun efrit-agent--render ()
  "Render the entire buffer (legacy scaffold layout).
Destructive: erases the incrementally rendered conversation, which
cannot be rebuilt from session data.  No session or command path
calls this anymore (ef-yqv, ef-ts3, ef-7t0); it remains only for
the legacy-layout unit tests."
  (let ((inhibit-read-only t)
        (pos (point)))
    (erase-buffer)
    (efrit-agent--render-header)
    (efrit-agent--render-tasks)
    (efrit-agent--render-activity)
    (efrit-agent--render-input)
    ;; Restore point approximately
    (goto-char (min pos (point-max)))))

(defun efrit-agent--render-status-line ()
  "Insert the boxed Status: line at point.
The whole line carries the `efrit-agent-status-line' text property so
`efrit-agent--refresh-status-line' can rewrite it in place without a
destructive full-buffer render."
  (let ((v-char (efrit-agent--char 'box-vertical))
        (start (point)))
    (insert (propertize v-char 'face 'efrit-agent-header))
    (insert " Status: ")
    (insert (efrit-agent--status-string))
    ;; Mark elapsed time position for efficient partial updates
    (let ((elapsed-start (point)))
      (insert (format " (%s)" (efrit-agent--format-elapsed)))
      (put-text-property elapsed-start (point) 'efrit-agent-elapsed t))
    ;; Show tool call count
    (let ((tool-count (length (cl-remove-if-not
                               (lambda (a) (eq (plist-get a :type) 'tool))
                               efrit-agent--activities))))
      (when (> tool-count 0)
        (insert (propertize (format " [%d tools]" tool-count)
                            'face 'efrit-agent-session-id))))
    ;; Add action buttons for active sessions
    (when (memq efrit-agent--status '(working paused waiting))
      (insert "  ")
      (if (eq efrit-agent--status 'paused)
          (insert (efrit-agent--make-button "Resume" #'efrit-agent-resume "Resume the paused session"))
        (insert (efrit-agent--make-button "Pause" #'efrit-agent-pause "Pause the session")))
      (insert " ")
      (insert (efrit-agent--make-button "Cancel" #'efrit-agent-cancel "Cancel the session")))
    (insert (make-string (max 1 (- 58 (current-column))) ? ))
    (insert (propertize (concat v-char "\n") 'face 'efrit-agent-header))
    (put-text-property start (point) 'efrit-agent-status-line t)))

(defun efrit-agent--refresh-status-line ()
  "Rewrite the boxed Status: line in place, if one is rendered.
Used for status changes during/after a session so the incrementally
rendered conversation is preserved; the legacy full render erased it
\(ef-yqv)."
  (when-let* ((anchor (text-property-any (point-min) (point-max)
                                         'efrit-agent-status-line t)))
    (efrit-agent--with-render
      (goto-char anchor)
      ;; Replace the whole physical line: in-place edits (elapsed
      ;; ticks, padding) can split the property span mid-line
      (let ((start (line-beginning-position))
            (end (min (point-max) (1+ (line-end-position)))))
        (delete-region start end)
        (goto-char start)
        (efrit-agent--render-status-line)))))

(defun efrit-agent--render-header ()
  "Render the header section."
  (let ((h-char (efrit-agent--char 'box-horizontal))
        (v-char (efrit-agent--char 'box-vertical)))
    (insert (propertize (efrit-agent--char 'box-top-left) 'face 'efrit-agent-header))
    (insert (make-string 58 h-char))
    (insert (propertize (concat (efrit-agent--char 'box-top-right) "\n")
                        'face 'efrit-agent-header))

    ;; Session line
    (insert (propertize v-char 'face 'efrit-agent-header))
    (insert " ")
    (insert (propertize "Efrit Agent" 'face 'efrit-agent-header))
    (when efrit-agent--session-id
      (insert " ")
      (insert (propertize (truncate-string-to-width efrit-agent--session-id 30)
                          'face 'efrit-agent-session-id)))
    (insert (make-string (max 1 (- 58 (current-column))) ? ))
    (insert (propertize (concat v-char "\n") 'face 'efrit-agent-header))

    ;; Command line
    (insert (propertize v-char 'face 'efrit-agent-header))
    (insert " Command: ")
    (insert (propertize (or (truncate-string-to-width (or efrit-agent--command "") 45) "")
                        'face 'efrit-agent-command))
    (insert (make-string (max 1 (- 58 (current-column))) ? ))
    (insert (propertize (concat v-char "\n") 'face 'efrit-agent-header))

    ;; Status line with buttons
    (efrit-agent--render-status-line)

    ;; Bottom border
    (insert (propertize (efrit-agent--char 'box-bottom-left) 'face 'efrit-agent-header))
    (insert (make-string 58 h-char))
    (insert (propertize (concat (efrit-agent--char 'box-bottom-right) "\n\n")
                        'face 'efrit-agent-header))))

(defun efrit-agent--render-tasks ()
  "Render the tasks section."
  (let ((start (point))
        (s-char (efrit-agent--char 'section-line)))
    (insert (propertize (format "%c%c%c Tasks " s-char s-char s-char)
                        'face 'efrit-agent-section-header
                        'efrit-agent-section 'tasks))
    ;; Task count
    (when efrit-agent--todos
      (let* ((total (length efrit-agent--todos))
             (complete (cl-count-if (lambda (item) (eq (plist-get item :status) 'completed))
                                    efrit-agent--todos)))
        (insert (propertize (format "(%d/%d complete) " complete total)
                            'face 'efrit-agent-section-header))))
    (insert (propertize (make-string (max 1 (- 60 (- (point) start))) s-char)
                        'face 'efrit-agent-section-header))
    (insert "\n")

    ;; Task list
    (if efrit-agent--todos
        (dolist (todo efrit-agent--todos)
          (when todo  ; Skip nil entries from failed conversions
            (let* ((status (plist-get todo :status))
                   (content (plist-get todo :content))
                   (indicator (pcase status
                                ('completed (format "  %s " (efrit-agent--char 'task-complete)))
                                ('in_progress (format "  %s " (efrit-agent--char 'task-in-progress)))
                                ('pending (format "  %s " (efrit-agent--char 'task-pending)))
                                (_ (format "  %s " (efrit-agent--char 'task-pending)))))
                   (face (pcase status
                           ('completed 'efrit-agent-task-complete)
                           ('in_progress 'efrit-agent-task-current)
                           (_ 'efrit-agent-task-pending))))
              (insert (propertize indicator 'face face))
              (insert (propertize (or content "") 'face face))
              (when (eq status 'in_progress)
                (insert (propertize " <- current" 'face 'efrit-agent-timestamp)))
              (insert "\n"))))
      (insert (propertize "  No tasks yet\n" 'face 'efrit-agent-timestamp)))
    (insert "\n")))

(defun efrit-agent--render-activity ()
  "Render the activity section."
  (let ((start (point))
        (s-char (efrit-agent--char 'section-line)))
    (insert (propertize (format "%c%c%c Activity " s-char s-char s-char)
                        'face 'efrit-agent-section-header
                        'efrit-agent-section 'activity))
    (insert (propertize (make-string (max 1 (- 60 (- (point) start))) s-char)
                        'face 'efrit-agent-section-header))
    (insert "\n")

    ;; Activity list
    (if efrit-agent--activities
        (dolist (activity efrit-agent--activities)
          (efrit-agent--render-activity-item activity))
      (insert (propertize "  No activity yet\n" 'face 'efrit-agent-timestamp)))
    (insert "\n")))

(defun efrit-agent--render-activity-item (activity)
  "Render a single ACTIVITY item."
  (let* ((type (plist-get activity :type))
         (timestamp (plist-get activity :timestamp))
         (time-str (if timestamp
                       (format-time-string "[%M:%S]" timestamp)
                     "[--:--]"))
         (item-id (plist-get activity :id))
         (success (plist-get activity :success))
         (elapsed (plist-get activity :elapsed))
         (expanded (and item-id (gethash item-id efrit-agent--expanded-items)))
         (line-start (point)))
    (insert (propertize time-str 'face 'efrit-agent-timestamp))
    (insert " ")
    (pcase type
      ('tool
       (let ((tool-name (plist-get activity :tool))
             (result (plist-get activity :result))
             (input (plist-get activity :input)))
         ;; Show expand/collapse indicator for tool calls with details
         (when item-id
           (insert (propertize (format "%s "
                                       (if expanded
                                           (efrit-agent--char 'expand-expanded)
                                         (efrit-agent--char 'expand-collapsed)))
                               'face 'efrit-agent-timestamp)))
         ;; Show success/failure indicator when result is available
         (if result
             (insert (format "%s " (if success
                                       (efrit-agent--char 'tool-success)
                                     (efrit-agent--char 'tool-failure))))
           ;; Running tool - show elapsed time if available
           (let ((running-elapsed (and timestamp
                                       (float-time (time-subtract
                                                    (current-time) timestamp)))))
             (if (and running-elapsed (> running-elapsed 0.1))
                 (insert (format "%s %.1fs "
                                (efrit-agent--char 'tool-running)
                                running-elapsed))
               (insert (format "%s " (efrit-agent--char 'tool-running))))))
         (insert (propertize tool-name 'face 'efrit-agent-tool-name))
         ;; Show elapsed time for completed tools
         (when (and result elapsed)
           (insert (propertize (format " (%.2fs)" elapsed)
                               'face 'efrit-agent-timestamp)))
         ;; Summary line based on verbosity (single line, no newlines)
         (when result
           (insert " -> ")
           (let* ((result-face (if success nil 'efrit-agent-error))
                  (max-len (pcase efrit-agent-verbosity
                            ('minimal 30)
                            ('normal 70)
                            ('verbose 120)))
                  ;; Flatten result to single line for summary
                  (result-str (replace-regexp-in-string
                               "[\n\r]+" " "
                               (format "%s" result))))
             ;; session_complete carries Claude's final answer - never
             ;; truncate it (ef-gi82)
             (insert (propertize (if (equal tool-name "session_complete")
                                     result-str
                                   (truncate-string-to-width result-str max-len))
                                 'face result-face))))
         ;; Mark the line with item-id for toggle functionality
         (when item-id
           (put-text-property line-start (point) 'efrit-agent-item-id item-id))
         (insert "\n")
         ;; Render expanded details if expanded
         (when (and expanded (or input result))
           (efrit-agent--render-tool-details tool-name input result success))))
      ('message
       (insert (format "%s " (efrit-agent--char 'message-icon)))
       (insert (propertize "Claude: " 'face 'efrit-agent-claude-message))
       (insert (or (plist-get activity :text) ""))
       (insert "\n"))
      ('error
       (insert (format "%s " (efrit-agent--char 'error-icon)))
       (insert (propertize "Error: " 'face 'efrit-agent-error))
       (insert (propertize (or (plist-get activity :text) "") 'face 'efrit-agent-error))
       (insert "\n"))
      ('status
       (insert (propertize (or (plist-get activity :text) "")
                           'face 'efrit-agent-timestamp))
       (insert "\n")))))

(defun efrit-agent--render-tool-details (_tool-name input result success)
  "Render expanded details for a tool call.
_TOOL-NAME is the tool (unused, shown in summary line), INPUT is the input
parameters, RESULT is the output, SUCCESS indicates whether the tool succeeded."
  (let ((indent "       "))  ; Align with content after timestamp and indicator
    ;; Input section
    (when input
      (insert indent)
      (insert (propertize "Input: " 'face 'efrit-agent-section-header))
      (insert "\n")
      (efrit-agent--render-indented-content input (concat indent "  ")))
    ;; Result section
    (when result
      (insert indent)
      (insert (propertize (if success "Result: " "Error: ")
                          'face (if success 'efrit-agent-section-header 'efrit-agent-error)))
      (insert "\n")
      (efrit-agent--render-indented-content result (concat indent "  ")))
    ;; Separator
    (insert indent)
    (insert (propertize (make-string 50 (efrit-agent--char 'box-horizontal))
                        'face 'efrit-agent-timestamp))
    (insert "\n")))

(defun efrit-agent--render-indented-content (content indent)
  "Render CONTENT with INDENT prefix on each line.
CONTENT can be a string or a complex object (will be pretty-printed)."
  (let* ((content-str (if (stringp content)
                          content
                        (pp-to-string content)))
         ;; Limit displayed content based on verbosity
         (max-lines (pcase efrit-agent-verbosity
                      ('minimal 3)
                      ('normal 10)
                      ('verbose 50)))
         (lines (split-string content-str "\n" t))
         (truncated (> (length lines) max-lines))
         (display-lines (seq-take lines max-lines)))
    (dolist (line display-lines)
      (insert indent)
      (insert (efrit-agent--clip-line (propertize line 'face 'efrit-agent-session-id)))
      (insert "\n"))
    (when truncated
      (insert indent)
      (insert (propertize (format "... (%d more lines)" (- (length lines) max-lines))
                          'face 'efrit-agent-timestamp))
      (insert "\n"))))

(defun efrit-agent--render-input ()
  "Render the input section.
Shows pending question from Claude with options if available."
  (when (eq efrit-agent--status 'waiting)
    (let ((start (point))
          (s-char (efrit-agent--char 'section-line))
          (question (car efrit-agent--pending-question))
          (options (cadr efrit-agent--pending-question)))
      ;; Section header
      (insert (propertize (format "%c%c%c Input " s-char s-char s-char)
                          'face 'efrit-agent-section-header
                          'efrit-agent-section 'input))
      (insert (propertize (make-string (max 1 (- 60 (- (point) start))) s-char)
                          'face 'efrit-agent-section-header))
      (insert "\n")

      ;; Question from Claude
      (when question
        (insert (propertize "Question: " 'face 'efrit-agent-timestamp))
        (insert (propertize question 'face 'efrit-agent-question))
        (insert "\n"))

      ;; Options (if available)
      (when options
        (insert (propertize "Options: " 'face 'efrit-agent-timestamp))
        (let ((idx 1))
          (dolist (opt options)
            (insert (efrit-agent--make-option-button opt idx))
            (insert " ")
            (cl-incf idx)))
        (insert "\n"))

      ;; Instructions
      (insert "\n")
      (if options
          (insert (propertize "Press 1-4 to select, or type custom response:\n"
                              'face 'efrit-agent-timestamp))
        (insert (propertize "Type response (C-c C-s to send, C-c C-c to cancel):\n"
                            'face 'efrit-agent-timestamp)))

      ;; Input prompt
      (insert (propertize "> " 'face 'efrit-agent-input-prompt)))))

;;; Public API

;;;###autoload
(defun efrit (&optional new)
  "Open the Efrit REPL-style agent buffer.
Type at the > prompt to start a session, or continue an active one.
With `efrit-agent-instances-mode' on, the current project's buffer;
a prefix argument (NEW) makes another instance of it.

This is the recommended way to interact with Efrit.
For one-off commands without the REPL UI, use \\[efrit-do] instead."
  (interactive "P")
  (efrit-agent-open new))

;;;###autoload
(defun efrit-agent-open (&optional new)
  "Open or switch to the Efrit agent buffer in idle mode.
Provides a persistent prompt buffer for interacting with Efrit.
Type at the > prompt to start a session.  With
`efrit-agent-instances-mode', the current project's instance (NEW:
a new one) in its side window.

This is the recommended entry point for the REPL-style Efrit interface."
  (interactive "P")
  (let ((buffer (if (bound-and-true-p efrit-agent-instances-mode)
                    (if new (efrit-agent-instance-create) (efrit-agent-instance-for-project nil t))
                  (efrit-agent--get-buffer))))
    (with-current-buffer buffer
      ;; Initialize mode if not already done
      (unless (derived-mode-p 'efrit-agent-mode)
        (efrit-agent-mode))
      ;; The header is set by the mode; a buffer that kept the mode
      ;; across an efrit-reload (or lost the header any other way)
      ;; gets it again here, so opening always shows the logo
      (unless header-line-format
        (efrit-agent--setup-header-line))
      ;; Initialize regions if not set up
      (unless (and efrit-agent--conversation-end
                   (marker-position efrit-agent--conversation-end))
        (efrit-agent--init-regions)
        (efrit-agent--setup-regions))
      ;; Set idle state if no active session
      (unless efrit-agent--session-id
        (setq efrit-agent--status 'idle)
        (setq efrit-agent--start-time nil))
      (force-mode-line-update))
    ;; Display (reusing an existing window) and focus
    (efrit-agent-display buffer t)
    ;; Move point to input region
    (with-current-buffer buffer
      (when (and efrit-agent--input-start
                 (marker-position efrit-agent--input-start))
        (goto-char efrit-agent--input-start)))))

;;;###autoload
(defun efrit-agent ()
  "Open or switch to the Efrit agent buffer."
  (interactive)
  (efrit-agent-open))

(defun efrit-agent--target-buffer (buffer)
  "BUFFER, else the current buffer when it is an agent buffer, else the default.
The public wrappers below render on behalf of whoever calls them:
a caller already inside a session's buffer (a tool, a loop callback
wrapped by `efrit-agent-with-session-buffer') gets that buffer."
  (or buffer
      (and (derived-mode-p 'efrit-agent-mode) (current-buffer))
      (get-buffer efrit-agent-buffer-name)))

(defun efrit-agent-add-activity (activity &optional buffer)
  "Add an ACTIVITY entry to the activity log of BUFFER.
ACTIVITY is a plist with :type, :timestamp, and type-specific fields."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; Add unique ID if not present
        (unless (plist-get activity :id)
          (setq activity (plist-put activity :id (format "act-%d" (length efrit-agent--activities)))))
        ;; Append to end of list (O(1) with nconc when keeping tail pointer,
        ;; but for simplicity we use nconc which is O(n) but only traverses once)
        (setq efrit-agent--activities (nconc efrit-agent--activities (list activity)))
        ;; In-place status update only: a full render here erased the
        ;; conversation region (ef-yqv)
        (efrit-agent--refresh-status-line)))))

(defun efrit-agent-set-status (status &optional buffer)
  "Set the session STATUS in BUFFER.
STATUS should be one of: working, paused, waiting, complete, failed,
interrupted, idle.  A turn that starts (`working') forgets the last
failure's reason; a status with nothing in flight stops the spinner,
whose label would otherwise be drawn beside \"Failed\" until the next
turn (the SVG header carried the error text in an attribute)."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq efrit-agent--status status)
        (when (eq status 'working)
          (setq efrit-agent--failure-reason nil))
        (when (memq status '(complete failed interrupted idle))
          (efrit-agent--spinner-stop))
        ;; Force header-line update instead of full re-render
        (force-mode-line-update)))))

(defun efrit-agent-end-session (success-p &optional stop-reason error-message
                                          completion-message buffer)
  "End the agent session shown in BUFFER.
SUCCESS-P determines whether to show complete or failed status.
STOP-REASON is the loop's stop reason string (e.g. \"end_turn\",
\"api-error\", \"unknown-stop-reason\").  ERROR-MESSAGE is shown to
the user when the session failed.  COMPLETION-MESSAGE is Claude's
final answer (the session_complete tool's message); when non-nil it
is rendered in the conversation (ef-ter)."
  (let* ((interrupted (equal stop-reason "interrupted"))
         (buffer (efrit-agent--target-buffer buffer))
         (reason (if (or success-p interrupted) nil
                   (or error-message stop-reason "unknown error"))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; A user-requested interrupt is a deliberate cancel, not a
        ;; failure; render it neutrally (ef-1xb)
        (setq efrit-agent--status (cond (success-p 'complete)
                                        (interrupted 'interrupted)
                                        (t 'failed)))
        (setq efrit-agent--failure-reason reason)
        ;; Stop the spinner and elapsed timer so the display settles
        (efrit-agent--spinner-stop)
        (when efrit-agent--elapsed-timer
          (cancel-timer efrit-agent--elapsed-timer)
          (setq efrit-agent--elapsed-timer nil))
        ;; Record the stop reason in the Activity section
        (setq efrit-agent--activities
              (nconc efrit-agent--activities
                     (list (cond
                            (success-p
                             (list :type 'status
                                   :text (format "Session complete (%s)"
                                                 (or stop-reason "end_turn"))
                                   :timestamp (current-time)))
                            (interrupted
                             (list :type 'status
                                   :text "Session interrupted by user"
                                   :timestamp (current-time)))
                            (t
                             (list :type 'error
                                   :text (format "Session failed (%s)%s"
                                                 (or stop-reason "unknown")
                                                 (if error-message
                                                     (format ": %s" error-message)
                                                   ""))
                                   :timestamp (current-time)))))))
        ;; Surface the outcome in the conversation, where the user is
        ;; reading.  A full re-render here used to erase the whole
        ;; conversation (ef-yqv).
        (efrit-agent--append-to-conversation
         (concat "\n"
                 (cond
                  ((and success-p completion-message)
                   (propertize (format "%s %s"
                                       (efrit-agent--char 'task-complete)
                                       completion-message)
                               'face 'efrit-agent-status-complete))
                  (success-p
                   (propertize (format "%s Session complete"
                                       (efrit-agent--char 'task-complete))
                               'face 'efrit-agent-status-complete))
                  (interrupted
                   (propertize "Session interrupted by user"
                               'face 'efrit-agent-timestamp))
                  (t
                   (propertize (format "%s Session failed: %s"
                                       (efrit-agent--char 'error-icon)
                                       reason)
                               'face 'efrit-agent-error)))
                 "\n"))
        ;; Update the boxed Status: line in place
        (efrit-agent--refresh-status-line)
        (force-mode-line-update)))
    ;; The outcome must reach the user even if the buffer is buried
    (cond (interrupted (message "Efrit session interrupted"))
          ((not success-p) (message "Efrit session failed: %s" reason)))))

(defun efrit-agent-start-session (session-id command)
  "Start agent buffer for SESSION-ID with COMMAND.
Creates and displays the agent buffer, attaches it to the session,
and sets status to working.  Prior sessions' conversation text is
preserved (ef-ts3): when the buffer is already attached to
SESSION-ID (e.g. by `efrit-agent--begin-session' on the efrit-do
path), the layout it set up is left untouched."
  (let ((buffer (efrit-agent-buffer-for-do-session session-id)))
    (with-current-buffer buffer
      ;; Initialize mode if not already done
      (unless (derived-mode-p 'efrit-agent-mode)
        (efrit-agent-mode))
      (unless (equal efrit-agent--session-id session-id)
        (efrit-agent--attach-session session-id command)))
    ;; Display the buffer
    (efrit-agent-display buffer t)))

(defun efrit-agent-add-message (text &optional type buffer)
  "Add a message with TEXT to the conversation.
TYPE can be:
  nil or `user' - User message with > prefix
  `claude' - Claude's response
  `error' - Error message with error styling"
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (pcase type
          ((or 'nil 'user) (efrit-agent--add-user-message text))
          ('claude (efrit-agent--add-claude-message text))
          ('error
           (efrit-agent--append-to-conversation
            (concat (propertize (format "%s Error: " (efrit-agent--char 'error-icon))
                                'face 'efrit-agent-error)
                    (propertize text 'face 'efrit-agent-error)
                    "\n\n")
            (list 'efrit-type 'error-message
                  'efrit-id (format "err-%d" (cl-incf efrit-agent--message-counter))))))))))

(defun efrit-agent-show-tool-start (tool-name &optional input buffer)
  "Show that TOOL-NAME has started with optional INPUT.
Returns a tool-id that can be used with `efrit-agent-show-tool-result'.
Uses incremental update - does not trigger full re-render."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (efrit-agent--add-tool-call tool-name input)))))

(defun efrit-agent-show-tool-result (tool-id result success-p &optional elapsed buffer)
  "Update tool TOOL-ID with RESULT, SUCCESS-P status, and optional ELAPSED time.
Uses in-place update - does not trigger full re-render."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (efrit-agent--update-tool-result tool-id result success-p elapsed)))))

(defun efrit-agent-show-question (question &optional options buffer multi)
  "Display a QUESTION from Claude with optional OPTIONS for the user to select.
OPTIONS is a list of strings representing the available choices.
MULTI makes them toggles (several may be chosen).
Returns a question-id for tracking.
Uses incremental update - does not trigger full re-render."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; Store for keyboard shortcut handling
        (setq efrit-agent--pending-question-multi (and multi t))
        (setq efrit-agent--pending-question
              (list question options (format-time-string "%Y-%m-%dT%H:%M:%S%z")))
        (setq efrit-agent--status 'waiting)
        ;; Add to conversation incrementally
        (efrit-agent--add-question question options)))))

(defun efrit-agent-stream-content (text &optional buffer)
  "Stream TEXT content from Claude to the conversation.
Consecutive calls append to the same message until a non-text event occurs.
This provides smooth character-by-character or chunk-by-chunk display."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (efrit-agent--add-claude-message text)))))

(defun efrit-agent-stream-end (&optional buffer)
  "End the current streaming message.
Call this when Claude's text response is complete."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (efrit-agent--stream-end-message)))))

(defun efrit-agent-show-thinking (&optional text buffer)
  "Show the thinking indicator with optional TEXT description.
Call this when Claude is processing but no tool is running.
The indicator will automatically hide when content starts arriving."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; Header-line spinner works in both render architectures;
        ;; the in-buffer indicator needs the incremental regions
        (efrit-agent--spinner-start text)
        (efrit-agent--show-thinking text)))))

(defun efrit-agent-hide-thinking (&optional buffer)
  "Hide the thinking indicator.
Usually not needed as it hides automatically when content arrives."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (efrit-agent--hide-thinking)))))

(defun efrit-agent-update-thinking (text &optional buffer)
  "Update the thinking indicator with new TEXT.
Use this to show progress during thinking, e.g., \"analyzing code...\"."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (efrit-agent--update-thinking text)))))

(defun efrit-agent-show-todos (todos &optional buffer)
  "Display or update TODOS inline in the conversation.
TODOS is a list of plists with :status, :content, :id.
Status can be: pending, in_progress, completed.
Updates in-place if TODOs already exist in the conversation."
  (let ((buffer (efrit-agent--target-buffer buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq efrit-agent--todos todos)
        (efrit-agent--add-todos-inline todos)))))

;;; Integration Setup
;;
;; Set up hooks to connect with efrit-do, efrit-progress, and session lifecycle.
;; This happens on module load to ensure real-time updates are connected.
;; efrit-agent-integration itself is required at the top of this file.

(efrit-agent-setup-integration)

(provide 'efrit-agent)

;;; efrit-agent.el ends here
