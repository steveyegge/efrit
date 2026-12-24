;;; efrit-session-metrics.el --- Session metrics tracking -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Metrics tracking for Efrit sessions.
;; Provides:
;; - Metrics session start/end/tracking
;; - Command, TODO, API call, error, buffer, file tracking
;; - Session persistence (save/load)
;; - Auto-save timer
;;
;; This is the legacy metrics system that tracks aggregate statistics
;; across commands, separate from the multi-step session tracking.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'efrit-log)
(require 'efrit-config)

;; Forward declarations
(declare-function efrit-unified-context-persist "efrit-session-context")
(declare-function efrit-context-ring-persist "efrit-session-context")

;;; Customization

(defcustom efrit-session-tracking-enabled t
  "Whether session tracking and metrics are enabled."
  :type 'boolean
  :group 'efrit-session)

(defcustom efrit-session-save-interval 60
  "Interval in seconds between automatic session saves."
  :type 'number
  :group 'efrit-session)

;;; Metrics Tracking State Variables

(defvar efrit-session-id nil
  "Current metrics tracking session identifier.")

(defvar efrit-session-start-time nil
  "When the current metrics tracking session started.")

(defun efrit-session-metrics--fresh ()
  "A new metrics alist with every counter at zero.
Built with `list', not quoted: `cl-incf' on `alist-get' sets the cdr
in place, and a quoted literal is one object shared by every session,
so the next session started with the last one's counts."
  (list (cons 'commands-executed 0)
        (cons 'todos-created 0)
        (cons 'todos-completed 0)
        (cons 'api-calls 0)
        (cons 'errors-encountered 0)
        (cons 'buffers-created nil)
        (cons 'files-modified nil)
        (cons 'tools-used nil)))

(defvar efrit-session-metrics (efrit-session-metrics--fresh)
  "Current session metrics.")

(defvar efrit-session-save-timer nil
  "Timer for periodic session saves.")

(defconst efrit-session-log-max-bytes (* 5 1024 1024)
  "Size at which `logs/session.log' is started over.
It records every command in full, one line per tool call, and nothing
else ever trimmed it.")

;;; Metrics Session Lifecycle

(defun efrit-session-generate-id ()
  "Generate a unique session ID for metrics tracking."
  (format "efrit-%s-%04x"
          (format-time-string "%Y%m%d-%H%M%S")
          (random 65536)))

;;;###autoload
(defun efrit-session-start ()
  "Start a new Efrit metrics tracking session."
  (interactive)
  (efrit-session-metrics-ensure)
  (setq efrit-session-id (efrit-session-generate-id))
  ;; a float, not a Lisp time: the summary is written as JSON, and
  ;; `json-encode' cannot take the (TICKS . HZ) pair `current-time'
  ;; returns since Emacs 30
  (setq efrit-session-start-time (float-time))
  (setq efrit-session-metrics (efrit-session-metrics--fresh))
  (efrit-session-log "Session started" 'info)
  ;; Only show message in interactive sessions, not during compilation
  (unless noninteractive
    (message "Efrit session started: %s" efrit-session-id)))

(defun efrit-session-end ()
  "End the current Efrit metrics tracking session."
  (interactive)
  (when efrit-session-id
    ;; on `kill-emacs-hook': a failed write here must not stop the
    ;; context persist below
    (condition-case err
        (efrit-session-save-final)
      (error (efrit-log 'warn "Metrics session %s: final save failed: %s"
                        efrit-session-id (error-message-string err))))
    (efrit-session-log "Session ended" 'info)
    ;; Only show message in interactive sessions, not during compilation
    (unless noninteractive
      (message "Efrit session ended: %s" efrit-session-id))
    (setq efrit-session-id nil)
    (setq efrit-session-start-time nil))
  ;; Always persist unified context and context ring on session end
  (when (fboundp 'efrit-unified-context-persist)
    (efrit-unified-context-persist))
  (when (fboundp 'efrit-context-ring-persist)
    (efrit-context-ring-persist)))

;;; Tracking Functions

(defun efrit-session-track-command (command)
  "Track execution of COMMAND."
  (when efrit-session-tracking-enabled
    (efrit-session-increment-metric 'commands-executed)
    (efrit-session-log (format "Command executed: %s" command) 'debug)))

(defun efrit-session-track-todo-created (todo)
  "Track creation of TODO item."
  (when efrit-session-tracking-enabled
    (efrit-session-increment-metric 'todos-created)
    (efrit-session-log (format "TODO created: %s" (truncate-string-to-width todo 50)) 'debug)))

(defun efrit-session-track-todo-completed (todo)
  "Track completion of TODO item."
  (when efrit-session-tracking-enabled
    (efrit-session-increment-metric 'todos-completed)
    (efrit-session-log (format "TODO completed: %s" (truncate-string-to-width todo 50)) 'debug)))

(defun efrit-session-track-api-call (endpoint)
  "Track API call to ENDPOINT."
  (when efrit-session-tracking-enabled
    (efrit-session-increment-metric 'api-calls)
    (efrit-session-log (format "API call: %s" endpoint) 'debug)))

(defun efrit-session-track-error (error-msg)
  "Track ERROR-MSG encountered."
  (when efrit-session-tracking-enabled
    (efrit-session-increment-metric 'errors-encountered)
    (efrit-session-log (format "Error: %s" error-msg) 'error)))

(defun efrit-session-track-buffer-created (buffer-name)
  "Track creation of BUFFER-NAME."
  (when efrit-session-tracking-enabled
    (let ((buffers (alist-get 'buffers-created efrit-session-metrics)))
      (unless (member buffer-name buffers)
        (setf (alist-get 'buffers-created efrit-session-metrics)
              (cons buffer-name buffers))))
    (efrit-session-log (format "Buffer created: %s" buffer-name) 'debug)))

(defun efrit-session-track-file-modified (file-path)
  "Track modification of FILE-PATH."
  (when efrit-session-tracking-enabled
    (let ((files (alist-get 'files-modified efrit-session-metrics)))
      (unless (member file-path files)
        (setf (alist-get 'files-modified efrit-session-metrics)
              (cons file-path files))))
    (efrit-session-log (format "File modified: %s" file-path) 'debug)))

(defun efrit-session-track-tool-used (tool-name)
  "Track usage of TOOL-NAME."
  (when efrit-session-tracking-enabled
    (let* ((tools (alist-get 'tools-used efrit-session-metrics))
           (existing (assoc tool-name tools))
           (count (if existing (1+ (cdr existing)) 1)))
      (setf (alist-get 'tools-used efrit-session-metrics)
            (cons (cons tool-name count)
                  (delq existing tools))))
    (efrit-session-log (format "Tool used: %s" tool-name) 'debug)))

;;; Metric Accessors

(defun efrit-session-increment-metric (metric-key)
  "Increment the counter for METRIC-KEY."
  (cl-incf (alist-get metric-key efrit-session-metrics 0)))

(defun efrit-session-get-metric (metric-key)
  "Get the value of METRIC-KEY."
  (alist-get metric-key efrit-session-metrics))

(defun efrit-session-get-duration ()
  "Get the duration of the current session in seconds."
  (if efrit-session-start-time
      (float-time (time-subtract (current-time) efrit-session-start-time))
    0))

(defun efrit-session-get-summary ()
  "Get a summary of the current session."
  (when efrit-session-id
    (list :id efrit-session-id
          :start-time efrit-session-start-time
          :duration (efrit-session-get-duration)
          :metrics efrit-session-metrics)))

;;; Persistence

(defun efrit-session-save ()
  "Save current metrics session state to disk."
  (when (and efrit-session-id efrit-session-tracking-enabled)
    (let* ((sessions-dir (expand-file-name "sessions" efrit-data-directory))
           (session-file (expand-file-name (concat efrit-session-id "-legacy.json") sessions-dir))
           (session-data (efrit-session-get-summary)))
      (make-directory sessions-dir t)
      ;; the summary names files and buffers: owner-only, like the
      ;; REPL session files
      (with-file-modes #o600
        (with-temp-file session-file
          (insert (json-encode session-data)))))))

(defun efrit-session-save-final ()
  "Save final session state with completion marker."
  (when efrit-session-id
    (efrit-session-save)
    ;; Also save to a 'completed' subdirectory
    (let* ((completed-dir (expand-file-name "completed"
                                           (expand-file-name "sessions" efrit-data-directory)))
           (completed-file (expand-file-name (concat efrit-session-id ".json") completed-dir))
           (session-data (append (efrit-session-get-summary)
                                (list :completed-at (float-time)))))
      (make-directory completed-dir t)
      (with-file-modes #o600
        (with-temp-file completed-file
          (insert (json-encode session-data)))))))

(defun efrit-session-load (session-id)
  "Load session SESSION-ID from disk."
  (let* ((sessions-dir (expand-file-name "sessions" efrit-data-directory))
         (session-file (expand-file-name (concat session-id ".json") sessions-dir)))
    (when (file-exists-p session-file)
      (with-temp-buffer
        (insert-file-contents session-file)
        (condition-case nil
            (json-read-from-string (buffer-string))
          (error nil))))))

(defun efrit-session-list-sessions ()
  "List all available sessions."
  (let ((sessions-dir (expand-file-name "sessions" efrit-data-directory)))
    (when (file-directory-p sessions-dir)
      (mapcar (lambda (file)
                (file-name-sans-extension file))
              (directory-files sessions-dir nil "\\.json$")))))

(declare-function efrit-session-active "efrit-session-core")
(declare-function efrit-session-id "efrit-session-core")

(defun efrit-session-log (message level)
  "Log MESSAGE at LEVEL."
  (let* ((logs-dir (expand-file-name "logs" efrit-data-directory))
         (log-file (expand-file-name "session.log" logs-dir))
         (timestamp (format-time-string "%Y-%m-%d %H:%M:%S"))
         ;; This module's metrics session (the efrit-session-id
         ;; VARIABLE) is rarely started; fall back to the live efrit-do
         ;; session so log lines carry a usable id (ef-6dt). The
         ;; efrit-session-id FUNCTION is the struct accessor from
         ;; efrit-session-core - same name, different namespace.
         (live-id (or efrit-session-id
                      (when-let* ((s (and (fboundp 'efrit-session-active)
                                          (efrit-session-active))))
                        (efrit-session-id s))))
         (session-prefix (if live-id
                             (format "[%s] " live-id)
                           "[no-session] "))
         (log-entry (format "%s %s%s: %s\n"
                           timestamp
                           session-prefix
                           (upcase (symbol-name level))
                           message)))
    (make-directory logs-dir t)
    ;; the log holds every command in full: owner-only, and started
    ;; over past `efrit-session-log-max-bytes' (the last lines go to
    ;; session.log.1) so it does not grow for ever
    (with-file-modes #o600
      (when-let* ((size (file-attribute-size (file-attributes log-file))))
        (when (> size efrit-session-log-max-bytes)
          (ignore-errors (rename-file log-file (concat log-file ".1") t))))
      ;; `append-to-file' echoes "Added to FILE" on every line, which is
      ;; noise in the echo area (tzz 2026-10-04); `write-region' with
      ;; VISIT `quiet' appends silently
      (write-region log-entry nil log-file t 'quiet))))

(defun efrit-session-ensure-active ()
  "Ensure there's an active metrics session, creating one if needed."
  (unless efrit-session-id
    (efrit-session-start)))

;;; Hooks and the auto-save timer
;;
;; Installed by `efrit-session-metrics-ensure' when a session starts
;; (`efrit-session-ensure' from efrit-do and the agent buffer, or
;; `efrit-session-start'), not when the file loads: a `require', a
;; byte-compile or `efrit-reload' must leave no hook or timer behind.

(defun efrit-session-track-mode-change ()
  "Track major mode changes for new buffers."
  (when (and (buffer-name)
             (string-prefix-p "*efrit-" (buffer-name)))
    (efrit-session-track-buffer-created (buffer-name))))

(defun efrit-session-metrics-ensure ()
  "Install the metrics hooks and the auto-save timer; a second call changes nothing.
`efrit-session-end' runs on `kill-emacs-hook', efrit buffers are
counted from `after-change-major-mode-hook', and `efrit-session-save'
runs every `efrit-session-save-interval' seconds."
  (add-hook 'kill-emacs-hook #'efrit-session-end)
  (add-hook 'after-change-major-mode-hook #'efrit-session-track-mode-change)
  (unless (memq efrit-session-save-timer timer-list)
    (setq efrit-session-save-timer
          (run-with-timer efrit-session-save-interval
                          efrit-session-save-interval
                          #'efrit-session-save))))

(defun efrit-session-metrics-disable ()
  "Remove the metrics hooks and the auto-save timer."
  (remove-hook 'kill-emacs-hook #'efrit-session-end)
  (remove-hook 'after-change-major-mode-hook #'efrit-session-track-mode-change)
  (when (timerp efrit-session-save-timer)
    (cancel-timer efrit-session-save-timer))
  (setq efrit-session-save-timer nil))

(provide 'efrit-session-metrics)

;;; efrit-session-metrics.el ends here
