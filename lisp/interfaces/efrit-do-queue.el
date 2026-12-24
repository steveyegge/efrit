;;; efrit-do-queue.el --- Command queueing integration for async execution -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Command queueing integration for Efrit's async execution.
;; Allows users to queue multiple `efrit-do` commands for sequential execution.
;;
;; When a session completes, `efrit-do' starts the next queued command
;; (see `efrit-do--on-async-complete' in efrit-do.el).
;; Users can:
;; - Queue commands with `efrit-do-queue-command`
;; - View queue with `efrit-do-show-queue`
;; - Clear queue with `efrit-do-clear-queue`
;; - Run the next command now with `efrit-do-next`

;;; Code:

(require 'cl-lib)
(require 'efrit-log)
(require 'efrit-common)
(require 'efrit-session)

(declare-function efrit-do "efrit-do" (command))

;;; Customization

(defgroup efrit-do-queue nil
  "Command queueing for Efrit async execution."
  :group 'efrit
  :prefix "efrit-do-queue-")

(defcustom efrit-do-queue-auto-process t
  "Whether to automatically process queued commands after session completes."
  :type 'boolean
  :group 'efrit-do-queue)

(defcustom efrit-do-queue-max-size 100
  "Maximum number of commands that can be queued."
  :type 'integer
  :group 'efrit-do-queue)

;;; Global Queue State

(defvar efrit-do-queue--global-queue nil
  "Global queue of pending commands (separate from per-session queues).
Each entry is a command string.")

;;; Queue Management

(defun efrit-do-queue-add-command (command &optional session)
  "Add COMMAND to queue for SESSION (or global queue if SESSION is nil).
Returns t if added successfully, nil if queue is full."
  (cond
   (session
    ;; Per-session queue
    (if (>= (efrit-session-command-queue-length session)
            efrit-do-queue-max-size)
        (progn
          (efrit-log 'warn "Session %s queue is full" (efrit-session-id session))
          nil)
      (efrit-session-queue-command session command)
      t))
   (t
    ;; Global queue
    (if (>= (length efrit-do-queue--global-queue) efrit-do-queue-max-size)
        (progn
          (efrit-log 'warn "Global queue is full")
          nil)
      (setq efrit-do-queue--global-queue
            (append efrit-do-queue--global-queue (list command)))
      (efrit-log 'info "Command queued (total: %d)"
                 (length efrit-do-queue--global-queue))
      t))))

(defun efrit-do-queue-pop-command (&optional session)
  "Pop and return next command from SESSION's queue (or global if nil)."
  (if session
      (efrit-session-dequeue-command session)
    (let ((cmd (car efrit-do-queue--global-queue)))
      (when cmd
        (setq efrit-do-queue--global-queue (cdr efrit-do-queue--global-queue))
        (efrit-log 'debug "Popped command from global queue (remaining: %d)"
                   (length efrit-do-queue--global-queue)))
      cmd)))

(defun efrit-do-queue-clear (&optional session)
  "Clear queue for SESSION (or global if nil)."
  (if session
      (progn
        (setf (efrit-session-command-queue session) nil)
        (efrit-log 'info "Cleared session %s queue" (efrit-session-id session)))
    (let ((count (length efrit-do-queue--global-queue)))
      (setq efrit-do-queue--global-queue nil)
      (efrit-log 'info "Cleared global queue (%d commands)" count)
      count)))

(defun efrit-do-queue-size (&optional session)
  "Get size of queue for SESSION (or global if nil)."
  (if session
      (efrit-session-command-queue-length session)
    (length efrit-do-queue--global-queue)))

;;;###autoload
(defun efrit-do-queue-command (command)
  "Queue COMMAND for later execution."
  (interactive "sCommand: ")
  (if (efrit-do-queue-add-command command)
      (message "Queued: %s (queue size: %d)"
               (efrit-truncate-string command 60)
               (efrit-do-queue-size))
    (message "Queue is full, cannot add command")))

;;;###autoload
(defun efrit-do-show-queue ()
  "Display the current command queue."
  (interactive)
  (let ((buffer (get-buffer-create "*Efrit Queue*")))
    (with-current-buffer buffer
      (erase-buffer)
      (insert "Efrit Command Queue\n")
      (insert "===================\n\n")
      
      (let ((queue efrit-do-queue--global-queue))
        (if (null queue)
            (insert "Queue is empty\n")
          (insert (format "Queued commands (%d):\n\n" (length queue)))
          (cl-loop for cmd in queue
                   for i from 1
                   do (insert (format "%d. %s\n"
                                     i
                                     (efrit-truncate-string cmd 70)))))))
    
    (display-buffer buffer)))

;;;###autoload
(defun efrit-do-clear-queue ()
  "Clear all queued commands."
  (interactive)
  (let ((count (efrit-do-queue-clear)))
    (message "Cleared %d commands from queue" count)))

;;;###autoload
(defun efrit-do-queue-show-size ()
  "Show the size of the command queue."
  (interactive)
  (let ((size (efrit-do-queue-size)))
    (message "Queue size: %d" size)))

;;;###autoload
(defun efrit-do-next ()
  "Run the next queued command now with `efrit-do'.
While a session runs the queue is left as it is and the message says
so: `efrit-do' starts the next command itself when the session ends,
and a command handed to it now would only be queued again, at the
back."
  (interactive)
  (cond
   ((null efrit-do-queue--global-queue)
    (message "No queued commands"))
   ((efrit-session-active)
    (message "Efrit: a session is running; %d command%s stay queued"
             (length efrit-do-queue--global-queue)
             (if (= 1 (length efrit-do-queue--global-queue)) "" "s")))
   (t
    (let ((cmd (efrit-do-queue-pop-command)))
      (message "Executing: %s" (efrit-truncate-string cmd 60))
      (efrit-do cmd)))))

(provide 'efrit-do-queue)

;;; efrit-do-queue.el ends here
