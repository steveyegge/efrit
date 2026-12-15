;;; efrit-agent-core.el --- Core state and region management for efrit-agent -*- lexical-binding: t -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Core module for efrit-agent providing:
;; - Buffer-local state variables
;; - Region markers and management (conversation/input regions)
;; - Buffer creation and lifecycle management
;; - Display style character tables

;;; Code:

(require 'cl-lib)

;;; Forward declarations
(declare-function efrit-agent-mode "efrit-agent")
(declare-function efrit-agent--add-user-message "efrit-agent-render")
(declare-function efrit-session-id "efrit-session-core" (session))
(declare-function efrit-session-get-api-messages-for-continuation
                  "efrit-session-worklog"
                  (session))
(declare-function efrit-transcript-save "efrit-session-transcript" (session))
(declare-function efrit-log "efrit-log" (level format-string &rest args))
(declare-function efrit-session-forget "efrit-events" (session-id))
(declare-function efrit-repl-session-id "efrit-repl-session" (session))

;; Owned by efrit-agent-render; reset here on session start.
(defvar efrit-agent--todos-region)
;; Loaded on demand in `efrit-agent--save-session-on-kill'.
(defvar efrit-do-async--loops)

;;; Customization (shared across modules)

(defgroup efrit-agent nil
  "Agentic session buffer for Efrit."
  :group 'efrit
  :prefix "efrit-agent-")

(defface efrit-agent-separator
  '((((background dark)) :overline "#4c566a" :height 0.4)
    (t :overline "#c0c6d0" :height 0.4))
  "The hairline between the transcript and the input.
Drawn as an overline on a short empty line, so it spans the window."
  :group 'efrit-agent)

(defcustom efrit-agent-buffer-name "*efrit-agent*"
  "Name of the agent session buffer."
  :type 'string
  :group 'efrit-agent)

(defcustom efrit-agent-auto-show t
  "Whether to automatically show the agent buffer when a session starts.
If nil, use `M-x efrit-agent' to open the buffer manually."
  :type 'boolean
  :group 'efrit-agent)

(defcustom efrit-agent-verbosity 'normal
  "Verbosity level for the agent buffer display.
- minimal: Show only major events
- normal: Show operations and key results
- verbose: Show full tool inputs and outputs"
  :type '(choice (const :tag "Minimal" minimal)
                 (const :tag "Normal" normal)
                 (const :tag "Verbose" verbose))
  :group 'efrit-agent)

(defcustom efrit-agent-max-line-length 1000
  "Longest line, in characters, rendered from a tool input or result.
Longer lines are cut and end in a dim marker with the number of
characters dropped; `w' on the row still copies the full output.
A single line above `long-line-threshold' (50000) makes Emacs switch
the whole agent buffer to long-line display shortcuts, which clip the
left edge of every row; a 213069-character fetch_url result did that
on 2026-10-19.  Lines in the low thousands only wrap into unreadable
blocks.  Raise this if you read minified or JSON results in place."
  :type 'natnum
  :group 'efrit-agent)

(defun efrit-agent--clip-line (line)
  "LINE cut to `efrit-agent-max-line-length' characters, or LINE unchanged.
The cut line ends in a dim marker with the number of characters dropped.
Text properties of LINE are kept; callers apply their face first."
  (let ((max efrit-agent-max-line-length))
    (if (<= (length line) max)
        line
      (concat (substring line 0 max)
              (propertize (format " … +%d chars" (- (length line) max))
                          'face 'shadow
                          'help-echo "Line cut at `efrit-agent-max-line-length'; `w' copies the full output")))))

(defcustom efrit-agent-display-style 'unicode
  "Display style for the agent buffer.
- unicode: Use Unicode box-drawing characters and symbols
- ascii: Use plain ASCII characters for terminal compatibility"
  :type '(choice (const :tag "Unicode (modern)" unicode)
                 (const :tag "ASCII (compatible)" ascii))
  :group 'efrit-agent)

(defcustom efrit-agent-show-diff t
  "Whether to show inline diffs for tool results containing diff content.
When enabled, unified diff output is syntax-highlighted with diff-mode faces."
  :type 'boolean
  :group 'efrit-agent)

(defcustom efrit-agent-display-mode 'smart
  "Display mode controlling tool result expansion.
- minimal: All tool results collapsed, ignore auto_expand hints
- smart: Respect Claude's auto_expand hints from display_hint tool
- verbose: All tool results expanded, ignore auto_expand hints"
  :type '(choice (const :tag "Minimal (all collapsed)" minimal)
                 (const :tag "Smart (respect hints)" smart)
                 (const :tag "Verbose (all expanded)" verbose))
  :group 'efrit-agent)

(defcustom efrit-agent-diff-context-lines 3
  "Number of context lines to show in diffs.
Only affects newly generated diffs, not pre-formatted diff output."
  :type 'integer
  :group 'efrit-agent)

(defcustom efrit-agent-history-file
  (expand-file-name "efrit-agent-history" user-emacs-directory)
  "File for persisting input history across restarts."
  :type 'file
  :group 'efrit-agent)

(defcustom efrit-agent-history-max-size 100
  "Maximum number of entries to keep in input history."
  :type 'integer
  :group 'efrit-agent)

;;; Display Style Character Tables

(defconst efrit-agent--unicode-chars
  '((box-top-left . "╭")
    (box-top-right . "╮")
    (box-bottom-left . "╰")
    (box-bottom-right . "╯")
    (box-horizontal . ?─)
    (box-vertical . "│")
    (section-line . ?━)
    (status-idle . "○")
    (status-working . "●")
    (status-paused . "⏸")
    (status-waiting . "⏳")
    (status-complete . "✓")
    (status-failed . "✗")
    (status-interrupted . "⏹")
    (task-complete . "✓")
    (task-in-progress . "▶")
    (task-pending . "○")
    (expand-collapsed . "▶")
    (expand-expanded . "▼")
    (tool-running . "⟳")
    (tool-success . "✓")
    (tool-failure . "✗")
    (tool-denied . "⊘")
    (lisp-marker . "λ")
    (message-icon . "💬")
    (error-icon . "❌"))
  "Unicode characters for display elements.")

(defconst efrit-agent--ascii-chars
  '((box-top-left . "+")
    (box-top-right . "+")
    (box-bottom-left . "+")
    (box-bottom-right . "+")
    (box-horizontal . ?-)
    (box-vertical . "|")
    (section-line . ?=)
    (status-idle . "o")
    (status-working . "*")
    (status-paused . "||")
    (status-waiting . "...")
    (status-complete . "[x]")
    (status-failed . "[!]")
    (status-interrupted . "[stop]")
    (task-complete . "[x]")
    (task-in-progress . "->")
    (task-pending . "[ ]")
    (expand-collapsed . ">")
    (expand-expanded . "v")
    (tool-running . "~")
    (tool-success . "[x]")
    (tool-failure . "[!]")
    (tool-denied . "[-]")
    (lisp-marker . ";")
    (message-icon . "[C]")
    (error-icon . "[E]"))
  "ASCII characters for display elements (terminal compatible).")

(defun efrit-agent--char (name)
  "Get the display character/string for NAME based on current style."
  (let ((table (if (eq efrit-agent-display-style 'unicode)
                   efrit-agent--unicode-chars
                 efrit-agent--ascii-chars)))
    (alist-get name table)))

;;; Buffer-local State Variables

(defvar-local efrit-agent--session-id nil
  "The session ID for this agent buffer.")

(defvar-local efrit-agent--command nil
  "The original command that started this session.")

(defvar-local efrit-agent--status 'idle
  "Current session status.
One of: idle, working, paused, waiting, complete, failed.")

(defvar-local efrit-agent--failure-reason nil
  "Error message or stop reason for a failed session, or nil.
Shown in the status line and header-line when status is `failed'.")

(defvar-local efrit-agent--start-time nil
  "Time when the session started (from `current-time').")

(defvar-local efrit-agent--elapsed-timer nil
  "Timer for updating elapsed time display.")

(defvar-local efrit-agent--todos nil
  "List of TODO items from the session.")

(defvar-local efrit-agent--activities nil
  "List of activity entries (tool calls, messages, errors).")

(defvar-local efrit-agent--expanded-items nil
  "Set of activity item IDs that are expanded.")

(defvar-local efrit-agent--pending-question nil
  "The current pending question from Claude.
Format: (question options timestamp) or nil.")
(defvar-local efrit-agent--pending-question-multi nil
  "Non-nil when the pending question takes several answers (toggles + RET).")

(defvar-local efrit-agent--input-text ""
  "Current text in the input area.")

(defvar-local efrit-agent--input-history nil
  "Session-local input history (list of strings, most recent first).")

(defvar-local efrit-agent--history-index -1
  "Current position in input history (-1 means not navigating).
When navigating, 0 is the most recent entry, 1 is second most recent, etc.")

(defvar-local efrit-agent--history-temp nil
  "Temporary storage for current input when navigating history.
Stores what the user was typing before pressing M-p.")

(defvar-local efrit-agent--pending-tools nil
  "Hash table mapping tool-name to list of pending tool-ids.
Each tool-name maps to a list of (tool-id . start-time) for in-flight calls.
Uses a list per tool-name to handle parallel calls to the same tool.")

(defvar-local efrit-agent--streaming-message nil
  "Info about current streaming Claude message, or nil if not streaming.
Format: (message-id start-marker end-marker) when active.
Used to append content to an ongoing message stream.")

(defvar-local efrit-agent--thinking-indicator nil
  "Marker positions for the thinking indicator, or nil if not showing.
Format: (start-marker . end-marker) when active.
The indicator is removed when content arrives.")

(defvar-local efrit-agent--thinking-label nil
  "Label shown next to the header-line spinner, or nil when idle.
Non-nil means an API call is in flight and the spinner is animating.")

(defvar-local efrit-agent--spinner-timer nil
  "Timer animating the header-line spinner, or nil.")

(defvar-local efrit-agent--spinner-index 0
  "Current frame index of the header-line spinner.")

(defvar-local efrit-agent--message-counter 0
  "Counter for generating unique message IDs.")

(defvar-local efrit-agent--expansion-state nil
  "Hash table mapping tool-id to user-specified expansion state.
When a user explicitly toggles a tool with RET, their preference
is stored here and overrides both display-mode and Claude's auto_expand hints.
Values are t (expanded) or nil (collapsed).")

(defvar efrit-agent--activity-counter 0
  "Counter for generating unique activity IDs.")

(defvar efrit-agent--global-history nil
  "Global input history shared across all sessions.
Persists across restarts via `efrit-agent-history-file'.")

;;; Region Markers (Conversation-first architecture)
;;
;; The buffer is divided into two regions:
;; 1. Conversation region: read-only, contains all messages and tool calls
;; 2. Input region: editable, where user types their input
;;
;; Layout:
;;   (point-min)
;;   [Conversation content - read-only]
;;   efrit-agent--conversation-end (marker)
;;   [Separator line]
;;   efrit-agent--input-start (marker)
;;   [Input area - editable]
;;   (point-max)

(defvar-local efrit-agent--conversation-end nil
  "Marker at the end of the conversation region.
All new conversation content is inserted before this marker.")

(defvar-local efrit-agent--input-start nil
  "Marker at the start of the input region.
Text after this marker is editable by the user.")

(defun efrit-agent--init-regions ()
  "Initialize the conversation and input region markers.
Call this when setting up a new agent buffer."
  ;; Create markers if they don't exist
  ;; conversation-end: insertion-type t means marker stays AFTER inserted text
  ;; So when we insert before this marker, the marker moves forward to stay at the end.
  (unless efrit-agent--conversation-end
    (setq efrit-agent--conversation-end (make-marker))
    (set-marker-insertion-type efrit-agent--conversation-end t))
  ;; input-start: insertion-type nil means marker stays BEFORE inserted text
  ;; So when user types at point-max (after the marker), marker stays put.
  (unless efrit-agent--input-start
    (setq efrit-agent--input-start (make-marker))
    (set-marker-insertion-type efrit-agent--input-start nil)))

(defun efrit-agent--setup-regions ()
  "Set up the initial buffer layout with conversation and input regions.
Should be called after `efrit-agent--init-regions' when the buffer is empty."
  (let ((inhibit-read-only t)
        conversation-end-pos
        input-start-pos)
    (erase-buffer)
    ;; Insert initial conversation area (empty for now)
    (insert "\n")
    ;; Remember where conversation ends (before separator)
    (setq conversation-end-pos (point))
    ;; Separator between conversation and input: one full-width hairline
    ;; drawn as a display-space overline, not a row of box characters
    (insert (propertize " \n"
                        'display '(space :align-to right)
                        'face 'efrit-agent-separator
                        'efrit-agent-separator t
                        'read-only t
                        'field 'output
                        'rear-nonsticky t))
    ;; Insert input prompt.  The comint/eshell model: the prompt is
    ;; read-only, front-sticky so a backspace at the start of the input
    ;; cannot eat it, and in the `output' field so C-a, C-e, kill-line
    ;; and line motion stop at the prompt instead of crossing it.
    (insert (propertize "> " 'face 'efrit-agent-input-prompt
                        'efrit-agent-prompt t 'read-only t
                        'field 'output
                        'front-sticky '(read-only field) 'rear-nonsticky t))
    ;; Mark start of user input (AFTER the prompt)
    (setq input-start-pos (point))
    ;; Set markers at the saved positions (after all inserts to avoid insertion-type issues)
    (set-marker efrit-agent--conversation-end conversation-end-pos)
    (set-marker efrit-agent--input-start input-start-pos)
    ;; Make conversation region read-only and part of the output field
    (add-text-properties (point-min) efrit-agent--conversation-end
                         '(read-only t field output front-sticky (read-only field)))))

;;; Rendering discipline
;;
;; Every programmatic edit of the conversation goes through
;; `efrit-agent--with-render'.  It binds `buffer-undo-list' to t, so
;; streamed chunks, spinner ticks and tool re-renders never enter the
;; undo list (they used to: C-/ in the input walked back through the
;; model's output), and afterwards resets the list to one entry that
;; re-records the input as a single insertion -- undo entries are
;; absolute positions, and the render moved the input.  It also mirrors
;; `face' to `font-lock-face' and marks the range `fontified', so a
;; font-lock pass over the buffer neither wipes nor recomputes it.

(defmacro efrit-agent--with-render (&rest body)
  "Run BODY as a render of the conversation: no undo, read-only lifted.
Point is preserved.  After BODY the undo list is reset to record the
input region as one insertion (see the commentary above)."
  (declare (indent 0) (debug t))
  `(prog1
       (let ((inhibit-read-only t)
             (buffer-undo-list t)
             (inhibit-modification-hooks nil))
         (save-excursion ,@body))
     (efrit-agent--uncover-tail)
     (efrit-agent--reset-undo-history)))

(defun efrit-agent--reset-undo-history ()
  "Make the undo list hold only the input region, as one insertion.
A no-op when undo is disabled in the buffer."
  (unless (eq buffer-undo-list t)
    (setq buffer-undo-list
          (if (and efrit-agent--input-start
                   (marker-position efrit-agent--input-start)
                   (< efrit-agent--input-start (point-max)))
              (list (cons (marker-position efrit-agent--input-start) (point-max)))
            nil))))

(defun efrit-agent--uncover-tail ()
  "Make sure nothing from the conversation end onward is `invisible'.
The separator, the prompt and the input are never folded text; a fold
property that reached them hid the bottom of the buffer until the next
send rewrote the prompt (2026-10-16).  Cheap, called after renders."
  (when (and efrit-agent--conversation-end
             (marker-position efrit-agent--conversation-end)
             (text-property-not-all efrit-agent--conversation-end (point-max) 'invisible nil))
    (let ((inhibit-read-only t) (buffer-undo-list t))
      (efrit-log 'warn "agent: invisible text reached the prompt region; uncovered")
      (remove-list-of-text-properties efrit-agent--conversation-end (point-max) '(invisible)))))

(defun efrit-agent--seal-rendered (start end)
  "Mark START..END as rendered output: read-only, in the output field,
faces mirrored to `font-lock-face', and `fontified' so font-lock leaves it."
  (add-text-properties start end '(read-only t field output fontified t))
  (let ((pos start))
    (while (< pos end)
      (let ((next (or (next-single-property-change pos 'face nil end) end))
            (face (get-text-property pos 'face)))
        (when face (put-text-property pos next 'font-lock-face face))
        (setq pos next)))))

(declare-function efrit-agent--stream-flush "efrit-agent-render" (&optional buffer))

(defun efrit-agent--append-to-conversation (text &optional properties)
  "Append TEXT with optional PROPERTIES to the conversation region.
Inserts just before the conversation-end marker, preserving read-only.
Does nothing if the conversation-end marker is not initialized.
Streamed text the coalescer still holds is rendered first, so a note
or a row never lands ahead of the words that came before it."
  (when (and efrit-agent--conversation-end
             (marker-position efrit-agent--conversation-end))
    (when (fboundp 'efrit-agent--stream-flush)
      (efrit-agent--stream-flush))
    (efrit-agent--with-render
      ;; Insert BEFORE the thinking indicator when it is showing.  The
      ;; indicator is the last thing in the conversation, its end
      ;; marker advances on insertion, so text put at conversation-end
      ;; landed inside it and vanished with it on the next hide: every
      ;; queued or steer line drawn while the model worked was erased
      ;; (2026-09-25).
      (goto-char (efrit-agent--insertion-point))
      (let ((start (point)))
        (insert text)
        (when properties
          (add-text-properties start (point) properties))
        (efrit-agent--seal-rendered start (point))
        ;; The indicator's start marker does not advance; when we
        ;; inserted at it, move it past the new text
        (when-let* ((ind (bound-and-true-p efrit-agent--thinking-indicator)))
          (when (and (marker-position (car ind)) (= (marker-position (car ind)) start))
            (set-marker (car ind) (point))))))))

(defun efrit-agent--insertion-point ()
  "Where new conversation content goes: the end, or before the thinking line."
  (let ((ind (bound-and-true-p efrit-agent--thinking-indicator)))
    (if (and ind (marker-position (car ind))
             (<= (marker-position (car ind)) (marker-position efrit-agent--conversation-end)))
        (marker-position (car ind))
      (marker-position efrit-agent--conversation-end))))

(defun efrit-agent--get-input ()
  "Get the current user input from the input region.
Returns the text after the input-start marker."
  (when (and efrit-agent--input-start
             (marker-position efrit-agent--input-start))
    (string-trim-right
     (buffer-substring-no-properties efrit-agent--input-start (point-max)))))

(defun efrit-agent--clear-input ()
  "Clear the input region, leaving just the prompt.
Deletes from input-start marker to end of buffer."
  (when (and efrit-agent--input-start
             (marker-position efrit-agent--input-start))
    (let ((inhibit-read-only t))
      (delete-region efrit-agent--input-start (point-max)))))

(defun efrit-agent--in-input-region-p ()
  "Return non-nil if point is in the input region."
  (and efrit-agent--input-start
       (marker-position efrit-agent--input-start)
       (>= (point) efrit-agent--input-start)))

;;; Turns

(defun efrit-agent-turn-starts (&optional end)
  "Positions where user turns start, in buffer order, before END.
END defaults to `point-max'; the scan starts at `point-min', so a
narrowed buffer reports the turns it shows.  A turn starts at a user
line whose `efrit-id' differs from the previous user line's: two
user lines in a row with different ids (a turn and a steer or a
queued line drawn right after it) are two turns, and lines that share
one id are one.  Every reader of turn boundaries (narrowing, folding,
the attention ring) uses this rule."
  (let ((end (min (or end (point-max)) (point-max)))
        (starts nil) (pos (point-min)))
    (while (setq pos (text-property-any pos end 'efrit-type 'user-message))
      (push pos starts)
      (setq pos (or (next-single-property-change pos 'efrit-id nil end) end)))
    (nreverse starts)))

;;; Buffer Creation and Management

(defun efrit-agent--get-buffer ()
  "Get or create the default agent buffer.
Interactive entry points open this one.  Anything that renders on
behalf of a session must use `efrit-agent-buffer-for' instead: with
several sessions, each has its own buffer."
  (get-buffer-create efrit-agent-buffer-name))

(declare-function efrit-repl-session-get "efrit-repl-session")
(declare-function efrit-repl-session-buffer "efrit-repl-session")
(defvar efrit-agent--repl-session)
(defvar-local efrit-agent--instance nil
  "This buffer's instance when made by efrit-agent-instances:
a plist (:project ROOT :name NAME :number N); nil for the default buffer.")
(declare-function efrit-agent-display-in-side-window "efrit-agent-instances")

(defun efrit-agent-buffers ()
  "Every live agent buffer.
Reads each buffer's `major-mode' without switching into it: this runs
from the header line, the mode line, the tab line and the ring
heartbeat, and a `set-buffer' per buffer goes through the sandbox's
`set-buffer' advice once any eval has run.  Measured 2026-10-20: 34 ms
per call over 67 buffers with the switch, under 1 ms without."
  (cl-remove-if-not (lambda (b) (provided-mode-derived-p (buffer-local-value 'major-mode b)
                                                         'efrit-agent-mode))
                    (buffer-list)))

(defun efrit-agent-buffer-for (session-id)
  "The agent buffer that shows SESSION-ID, or nil.
A REPL session names its buffer; an efrit-do session is found by the
buffer's `efrit-agent--session-id'.  With SESSION-ID nil, the default
buffer when it exists.  Never creates a buffer."
  (cond
   ((null session-id) (get-buffer efrit-agent-buffer-name))
   ((when-let* ((session (and (fboundp 'efrit-repl-session-get)
                              (efrit-repl-session-get session-id)))
                (buf (efrit-repl-session-buffer session)))
      (and (buffer-live-p buf) buf)))
   (t (or (cl-find-if (lambda (b) (equal (buffer-local-value 'efrit-agent--session-id b) session-id))
                      (efrit-agent-buffers))
          ;; an efrit-do session not yet attached anywhere: the default
          ;; buffer, unless instances are on (then it gets its own, see
          ;; `efrit-agent-buffer-for-do-session')
          (and (not (bound-and-true-p efrit-agent-instances-mode))
               (let ((b (get-buffer efrit-agent-buffer-name)))
                 (and b (with-current-buffer b
                          (or (null efrit-agent--session-id) (null efrit-agent--repl-session)))
                      b)))))))

(declare-function efrit-agent-instance-for-project "efrit-agent-instances")

(defun efrit-agent-buffer-for-do-session (session-id &optional root)
  "The agent buffer an efrit-do SESSION-ID renders into, created when needed.
The buffer already attached to SESSION-ID when there is one; else,
with `efrit-agent-instances-mode', the instance of ROOT's project
\(default the current project) so `efrit-do' output lands beside the
project's REPL buffer instead of in a `*efrit-agent*' nobody has
open (multi-session gap, closed 2026-09-30); else the default buffer."
  (or (cl-find-if (lambda (b) (equal (buffer-local-value 'efrit-agent--session-id b) session-id))
                  (efrit-agent-buffers))
      (if (bound-and-true-p efrit-agent-instances-mode)
          (progn (require 'efrit-agent-instances)
                 (efrit-agent-instance-for-project root t))
        (efrit-agent--get-buffer))))

(defmacro efrit-agent-with-session-buffer (session-id &rest body)
  "Run BODY in the agent buffer of SESSION-ID when there is one."
  (declare (indent 1))
  `(let ((buffer (efrit-agent-buffer-for ,session-id)))
     (when (buffer-live-p buffer)
       (with-current-buffer buffer
         ,@body))))

(defun efrit-agent--create-buffer (session-id command)
  "Create and initialize the agent buffer for SESSION-ID with COMMAND."
  (let ((buffer (efrit-agent--get-buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer))
      (efrit-agent-mode)
      ;; Initialize session state
      (setq efrit-agent--session-id session-id)
      (setq efrit-agent--command command)
      (setq efrit-agent--status 'working)
      (setq efrit-agent--failure-reason nil)
      (setq efrit-agent--start-time (current-time))
      (setq efrit-agent--todos nil)
      (setq efrit-agent--activities nil)
      ;; Initialize pending tools hash table for incremental updates
      (setq efrit-agent--pending-tools (make-hash-table :test 'equal))
      ;; Set up conversation/input regions (incremental architecture)
      (efrit-agent--setup-regions)
      ;; Start elapsed time timer (updates header-line only, not buffer)
      (when efrit-agent--elapsed-timer
        (cancel-timer efrit-agent--elapsed-timer))
      (setq efrit-agent--elapsed-timer
            (run-at-time 1 1 #'efrit-agent--update-elapsed buffer)))
    buffer))

(defcustom efrit-agent-display-buffer-action
  '((display-buffer-reuse-window
     display-buffer-at-bottom)
    (window-height . 0.4)
    (reusable-frames . visible)
    (dedicated . t))
  "How the agent buffer is shown (a `display-buffer' action).
The default reuses a window already showing it (in any visible frame),
otherwise splits off a bottom window -- the eshell model: the window
is created for the buffer and `quit-window' deletes it again.

`display-buffer-in-previous-window' is deliberately absent.  It
reuses whatever window the buffer was last in, and a reused window
carries no record that it was made for this buffer, so quitting
swapped buffers and left the split behind.  The window is dedicated
for the same reason: nothing else moves in, so quit means close."
  :type 'sexp
  :group 'efrit-agent)

(defun efrit-agent--dedicate-window (window)
  "Dedicate WINDOW to its buffer unless it is the frame's only window.
A dedicated window is deleted by `kill-buffer' as well as by
`quit-window'.  `display-buffer' only honours the `dedicated' entry
for a window it created, so a reused window (one made by older code,
by `switch-to-buffer', or by an action list from before a reload)
is brought under the contract here."
  (when (and (window-live-p window)
             (not (window-dedicated-p window))
             (not (eq window (frame-root-window window))))
    (set-window-dedicated-p window t)))

(defun efrit-agent-display (&optional buffer select)
  "Show the agent BUFFER (default the current one) per `efrit-agent-display-buffer-action'.
With SELECT, select its window and put point in the input region.
Returns the window.  Every path that shows the agent buffer goes
through here so window behaviour is consistent.

Showing a buffer that is already visible leaves the window's
`quit-restore' alone: `display-buffer' would otherwise downgrade it
from delete-the-window to show-the-previous-buffer, and the next quit
would leave the split behind."
  (let* ((buffer (or buffer (efrit-agent--get-buffer)))
         (existing (get-buffer-window buffer 'visible))
         (win (cond
               (existing)
               ;; an instance buffer (efrit-agent-instances) has a
               ;; side-window slot of its own
               ((and (fboundp 'efrit-agent-display-in-side-window)
                     (buffer-local-value 'efrit-agent--instance buffer))
                (efrit-agent-display-in-side-window buffer))
               (t (display-buffer buffer efrit-agent-display-buffer-action)))))
    (efrit-agent--dedicate-window win)
    (when (and select (window-live-p win))
      (select-window win)
      (with-current-buffer buffer
        (when (and efrit-agent--input-start
                   (marker-position efrit-agent--input-start))
          (goto-char (point-max)))))
    win))

(defun efrit-agent--show-buffer ()
  "Display the agent buffer.
Does nothing in batch mode or when `efrit-agent-auto-show' is nil."
  (when (and efrit-agent-auto-show
             (not noninteractive))
    (efrit-agent-display (efrit-agent--get-buffer))))

(defvar efrit-agent--stream-timer)

(defun efrit-agent--cleanup-timer ()
  "Clean up the elapsed, spinner and stream-flush timers when buffer is killed."
  (when efrit-agent--elapsed-timer
    (cancel-timer efrit-agent--elapsed-timer)
    (setq efrit-agent--elapsed-timer nil))
  (when efrit-agent--spinner-timer
    (cancel-timer efrit-agent--spinner-timer)
    (setq efrit-agent--spinner-timer nil))
  (when (bound-and-true-p efrit-agent--stream-timer)
    (cancel-timer efrit-agent--stream-timer)
    (setq efrit-agent--stream-timer nil)))

;;; Header-line Spinner
;;
;; Animated "thinking" indicator shown in the header-line while an API
;; call is in flight.  Works in both render architectures because it
;; never touches buffer text.

(defcustom efrit-agent-spinner-interval 0.15
  "Seconds between header-line spinner frame updates."
  :type 'float
  :group 'efrit-agent)

(defconst efrit-agent--spinner-frames-unicode
  ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"]
  "Spinner animation frames (unicode display style).")

(defconst efrit-agent--spinner-frames-ascii
  ["-" "\\" "|" "/"]
  "Spinner animation frames (ascii display style).")

(declare-function efrit-agent-spinner-frame "efrit-agent-spinner")
(declare-function efrit-agent--refresh-thinking-line "efrit-agent-render")

(defun efrit-agent--spinner-frame (&optional text-only)
  "Return the current spinner frame: an SVG arc, or a text glyph.
TEXT-ONLY forces the glyph (for places that cannot show an image)."
  (or (and (not text-only)
           (require 'efrit-agent-spinner nil t)
           (efrit-agent-spinner-frame))
      (let ((frames (if (eq efrit-agent-display-style 'unicode)
                        efrit-agent--spinner-frames-unicode
                      efrit-agent--spinner-frames-ascii)))
        (aref frames (mod efrit-agent--spinner-index (length frames))))))

(defun efrit-agent--spinner-tick (buffer timer)
  "Advance the spinner in BUFFER and refresh its header-line.
TIMER is the timer this tick belongs to: a tick that finds its buffer
dead or its label cleared cancels that exact timer, so no repeating
timer outlives the buffer (the buffer-local variable that held it is
gone with the buffer; after copilot-chat's thinking indicator,
2026-09-28)."
  (if (not (buffer-live-p buffer))
      (cancel-timer timer)
    (with-current-buffer buffer
      (if efrit-agent--thinking-label
          (progn
            (setq efrit-agent--spinner-index (1+ efrit-agent--spinner-index))
            (when (fboundp 'efrit-agent--refresh-thinking-line)
              (efrit-agent--refresh-thinking-line))
            ;; every window: the agent buffer's mode-name e animates
            ;; wherever that buffer is shown (efrit-agent-ring-mode-line-string)
            (force-mode-line-update t))
        ;; Stale tick after the label was cleared: stop this timer
        (cancel-timer timer)
        (when (eq efrit-agent--spinner-timer timer)
          (setq efrit-agent--spinner-timer nil))))))

(defun efrit-agent--spinner-start (&optional label)
  "Show LABEL with an animated spinner in the header-line.
Call in the agent buffer when an API call starts."
  ;; Load the SVG spinner even where it will fall back to text, so
  ;; the mode-name e animates from the first request onward.
  (require 'efrit-agent-spinner nil t)
  (setq efrit-agent--thinking-label (or label "thinking..."))
  (setq efrit-agent--spinner-index 0)
  (when efrit-agent--spinner-timer
    (cancel-timer efrit-agent--spinner-timer))
  ;; The timer is created idle, then pointed at itself, so each tick
  ;; can cancel the very timer that fired it
  (let ((timer (run-at-time 0 efrit-agent-spinner-interval #'ignore))
        (buffer (current-buffer)))
    (timer-set-function timer #'efrit-agent--spinner-tick (list buffer timer))
    (setq efrit-agent--spinner-timer timer))
  (force-mode-line-update))

(defun efrit-agent--spinner-stop ()
  "Stop the header-line spinner.  Idempotent."
  (setq efrit-agent--thinking-label nil)
  (when efrit-agent--spinner-timer
    (cancel-timer efrit-agent--spinner-timer)
    (setq efrit-agent--spinner-timer nil))
  ;; all windows: every window showing this buffer must redraw the
  ;; mode-name e at rest
  (force-mode-line-update t))

(defun efrit-agent--attach-session (session-id command)
  "Attach this agent buffer to SESSION-ID for COMMAND.
Resets per-session state but preserves existing conversation text.
Inserts a visible delimiter between sessions."
  ;; Set new session context
  (setq efrit-agent--session-id session-id)
  (setq efrit-agent--command command)
  (setq efrit-agent--status 'working)
  (setq efrit-agent--failure-reason nil)
  (setq efrit-agent--start-time (current-time))
  ;; Reset per-session state
  (setq efrit-agent--todos nil)
  (setq efrit-agent--activities nil)
  (setq efrit-agent--pending-question nil)
  (setq efrit-agent--pending-tools (make-hash-table :test 'equal))
  (setq efrit-agent--streaming-message nil)
  (setq efrit-agent--thinking-indicator nil)
  (setq efrit-agent--todos-region nil)
  (setq efrit-agent--expansion-state (make-hash-table :test 'equal))
  ;; Ensure region markers still exist
  (unless (and efrit-agent--conversation-end
               (marker-position efrit-agent--conversation-end))
    (efrit-agent--init-regions)
    (efrit-agent--setup-regions))
  ;; Start/restart elapsed timer
  (when efrit-agent--elapsed-timer
    (cancel-timer efrit-agent--elapsed-timer))
  (setq efrit-agent--elapsed-timer
        (run-at-time 1 1 #'efrit-agent--update-elapsed (current-buffer)))
  ;; Insert visible delimiter between sessions (only if there's prior
  ;; content; the blank line from `efrit-agent--setup-regions' doesn't
  ;; count, else a fresh buffer's first session gets a delimiter too)
  (when (and efrit-agent--conversation-end
             (marker-position efrit-agent--conversation-end)
             (string-match-p "[^ \t\n]"
                             (buffer-substring-no-properties
                              (point-min)
                              (marker-position efrit-agent--conversation-end))))
    (efrit-agent--append-to-conversation
     (propertize (format "\n══════════════════════════════════════════════════════════
Session: %s
══════════════════════════════════════════════════════════\n\n"
                         (truncate-string-to-width command 50))
                 'face 'efrit-agent-section-header
                 'efrit-type 'session-delimiter))))

(defun efrit-agent--begin-session (session command)
  "Attach this agent buffer to SESSION for COMMAND.
See `efrit-agent--attach-session'."
  (efrit-agent--attach-session (efrit-session-id session) command))

(declare-function efrit-session-persist-save "efrit-session-persist")
(declare-function efrit-repl-session-api-messages "efrit-repl-session")

(defun efrit-agent--save-session-on-kill ()
  "Save the buffer's session when the agent buffer is killed.
A REPL session (the buffer-local `efrit-agent--repl-session') is
saved through the persist layer when it has messages; an efrit-do
session through the transcript.  Before 2026-09-28 the REPL case was
looked up in the efrit-do table and never found, so nothing was saved."
  (when (and (bound-and-true-p efrit-agent--repl-session)
             (fboundp 'efrit-repl-session-api-messages)
             (efrit-repl-session-api-messages efrit-agent--repl-session)
             (bound-and-true-p efrit-session-persist-auto-save))
    (condition-case err
        (progn (require 'efrit-session-persist)
               (efrit-session-persist-save efrit-agent--repl-session))
      (error (efrit-log 'warn "Failed to save REPL session on kill: %s" (error-message-string err)))))
  (when (and efrit-agent--session-id (not (bound-and-true-p efrit-agent--repl-session)))
    (condition-case err
        (progn
          (require 'efrit-do-async-loop)
          (require 'efrit-session-transcript)
          (let* ((session-id efrit-agent--session-id)
                 ;; Get session from async loop state
                 (loop-state (gethash session-id efrit-do-async--loops))
                 (session (and loop-state (car loop-state))))
            ;; Only save if we have a session object and it has content
            (when (and session
                       (> (length (efrit-session-get-api-messages-for-continuation session)) 0))
              (efrit-transcript-save session)
              (require 'efrit-log)
              (efrit-log 'info "Saved agent session %s on buffer kill" session-id))))
      (error
       (require 'efrit-log)
       (efrit-log 'warn "Failed to save session on kill: %s" (error-message-string err))))))

(defun efrit-agent--forget-session-on-kill ()
  "Drop what the modules keep in memory for this buffer's session.
The session file (saved above) is what a resume reads; the per-session
tables (session-local variables, guard, look-back, provenance, review
rejections, stall rounds, session diff) have nothing to say to a
resumed session and grew with every buffer opened and closed
\(0.33.2).  Runs after `efrit-agent--save-session-on-kill' on
`kill-buffer-hook'.

Only the session's own buffer forgets it.  A buffer that renders a
session it does not own (a sync peer showing a host session under
`efrit-agent--session-id') leaves the owner's tables and registry
entry alone: forgetting them dropped a live session's level, review
switch and deferral while its agent buffer went on using it."
  (when-let* ((session-id (or (and (bound-and-true-p efrit-agent--repl-session)
                                   (fboundp 'efrit-repl-session-id)
                                   (efrit-repl-session-id efrit-agent--repl-session))
                              efrit-agent--session-id)))
    (let ((owner (and (fboundp 'efrit-repl-session-get)
                      (when-let* ((session (efrit-repl-session-get session-id)))
                        (efrit-repl-session-buffer session)))))
      (if (and (buffer-live-p owner) (not (eq owner (current-buffer))))
          (efrit-log 'debug "agent: %s killed; session %s belongs to %s and is kept"
                     (buffer-name) session-id (buffer-name owner))
        (efrit-session-forget session-id)))))

(defun efrit-agent--update-elapsed (buffer)
  "Update the elapsed time display in BUFFER.
Forces a redisplay of the header-line which contains the elapsed
time, and rewrites the elapsed text in the boxed status header
\(marked with the `efrit-agent-elapsed' text property) in place."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (memq efrit-agent--status '(working paused waiting))
        ;; Force header-line redisplay (it uses :eval so this triggers update)
        (force-mode-line-update)
        ;; Update the boxed in-buffer elapsed text, if rendered
        (when-let* ((start (text-property-any (point-min) (point-max)
                                              'efrit-agent-elapsed t)))
          (let ((end (or (next-single-property-change start 'efrit-agent-elapsed)
                         (point-max))))
            (efrit-agent--with-render
              (goto-char start)
              (delete-region start end)
              (let ((new-start (point)))
                (insert (format " (%s)" (efrit-agent--format-elapsed)))
                ;; Keep the status-line property contiguous: the whole
                ;; line carries it so the status can be rewritten in
                ;; place (ef-yqv)
                (add-text-properties new-start (point)
                                     '(efrit-agent-elapsed t
                                       efrit-agent-status-line t)))
              ;; Re-pad so the box's right border stays at column 58
              (let* ((v-str (efrit-agent--char 'box-vertical))
                     (eol (line-end-position)))
                (when (re-search-forward (concat " +" (regexp-quote v-str))
                                         eol t)
                  (let ((border (match-beginning 0)))
                    (delete-region border (match-end 0))
                    (goto-char border)
                    (let ((pad-start (point)))
                      (insert (make-string (max 1 (- 58 (current-column))) ?\s))
                      (insert (propertize v-str 'face 'efrit-agent-header))
                      ;; Same property-contiguity requirement as above
                      (put-text-property pad-start (point)
                                         'efrit-agent-status-line t))))))))))))

(defun efrit-agent--format-elapsed ()
  "Format elapsed time since session start."
  (if efrit-agent--start-time
      (let* ((elapsed (float-time (time-subtract (current-time) efrit-agent--start-time)))
             (mins (floor (/ elapsed 60)))
             (secs (floor (mod elapsed 60))))
        (if (> mins 0)
            (format "%d:%02d" mins secs)
          (format "%.1fs" elapsed)))
    "0.0s"))

(defun efrit-agent--status-string ()
  "Return the status string with appropriate face."
  (pcase efrit-agent--status
    ('idle (propertize (format "%s Idle" (efrit-agent--char 'status-idle))
                       'face 'efrit-agent-session-id))
    ('working (propertize (format "%s Working" (efrit-agent--char 'status-working))
                          'face 'efrit-agent-status-working))
    ('paused (propertize (format "%s Paused" (efrit-agent--char 'status-paused))
                         'face 'efrit-agent-status-paused))
    ('waiting (propertize (format "%s Waiting" (efrit-agent--char 'status-waiting))
                          'face 'efrit-agent-status-waiting))
    ('complete (propertize (format "%s Complete" (efrit-agent--char 'status-complete))
                           'face 'efrit-agent-status-complete))
    ('failed (propertize (concat (format "%s Failed" (efrit-agent--char 'status-failed))
                                 (when efrit-agent--failure-reason
                                   (format ": %s" (truncate-string-to-width
                                                   efrit-agent--failure-reason 35 nil nil t))))
                         'face 'efrit-agent-status-failed))
    ;; A user-requested cancel is not a failure; render neutrally (ef-1xb)
    ('interrupted (propertize (format "%s Interrupted" (efrit-agent--char 'status-interrupted))
                              'face 'efrit-agent-status-paused))
    (_ (format "? %s" efrit-agent--status))))

(defun efrit-agent--init-pending-tools ()
  "Initialize the pending tools hash table if needed."
  (unless efrit-agent--pending-tools
    (setq efrit-agent--pending-tools (make-hash-table :test 'equal))))

(provide 'efrit-agent-core)

;;; efrit-agent-core.el ends here
