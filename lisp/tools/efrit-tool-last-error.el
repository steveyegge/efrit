;;; efrit-tool-last-error.el --- What just went wrong in this Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai

;;; Commentary:

;; "Why did my last command fail?" needs the error, and the error is
;; gone by the time the user asks.  `efrit-last-error-mode' keeps it:
;; `command-error-default-function' is advised to record every
;; command error with the command, the buffer and the time, and
;; `command-execute' is advised to catch the backtrace at the signal,
;; before the stack unwinds (the error handler runs after it, when
;; only the command loop is left).  The frames are function names
;; only: an argument can be a password.  The `get_last_error' tool
;; returns the recent ones, newest first, so the model can answer
;; without a reproduction (after ai-code-interface's debug tools,
;; 2026-09-28).
;;
;; The frames come from `handler-bind' (Emacs 30), not from the
;; `debugger' hook with `debug-on-error' set: Gnus, jsonrpc, smie and
;; `cl-assert' read `debug-on-error' as "the user is debugging" and
;; stop catching their own errors (`cl--assertion-failed' then only
;; calls the debugger and never signals).  Under Emacs 29 the record
;; has no frames and the tool says so.
;;
;; `efrit-eval-observe' is the other half: around an evaluation it
;; collects the new `*Messages*' lines and the buffers whose text
;; changed, for `eval_sexp' to report alongside the value.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'efrit-tool-utils)

(defgroup efrit-last-error nil
  "Recorded command errors for the model."
  :group 'efrit)

(defcustom efrit-last-error-keep 10
  "How many command errors are kept."
  :type 'integer
  :group 'efrit-last-error)

(defcustom efrit-last-error-frames 12
  "Backtrace frames summarised per error."
  :type 'integer
  :group 'efrit-last-error)

(defvar efrit-last-error--ring nil
  "Recorded errors, newest first: plists (:time :command :buffer :error :frames).")

(defvar efrit-last-error--signalled nil
  "(ERROR . FRAMES) caught at the last signal that escaped a command.
ERROR is the error object; `efrit-last-error--record' takes the FRAMES
when it is handed the same error and drops them otherwise.")

(declare-function handler-bind-1 "eval.c")

(defun efrit-last-error--frame-summary (caller)
  "The innermost frames outside CALLER's own, function names only.
Frames inside CALLER (the recorder's own work) and the signal
machinery are skipped.  Arguments are never printed: a frame of
`auth-source-search' or `url-retrieve' carries credentials."
  (let ((out nil) (n 0) (outside nil))
    (mapbacktrace
     (lambda (_evald func _args _flags)
       (cond
        ((not outside) (setq outside (eq func caller)))
        ((and (< n efrit-last-error-frames)
              (not (memq func '(handler-bind-1 signal error user-error apply funcall))))
         (cl-incf n)
         (push (format "%S" (if (symbolp func) func (type-of func))) out)))))
    (nreverse out)))

(defun efrit-last-error--capture (error)
  "Keep the frames of ERROR at its signal; a `handler-bind' handler.
Returns normally, so the command loop's handler runs as before."
  (condition-case nil
      (setq efrit-last-error--signalled
            (cons error (efrit-last-error--frame-summary #'efrit-last-error--capture)))
    (error nil)))

(defun efrit-last-error--around-command-execute (orig &rest args)
  "Run ORIG with ARGS under the frame capture of `efrit-last-error--capture'."
  (if (fboundp 'handler-bind-1)
      (handler-bind-1 (lambda () (apply orig args)) '(error) #'efrit-last-error--capture)
    (apply orig args)))

(defun efrit-last-error--record (data context caller)
  "Around `command-error-default-function': keep the error, then behave as before.
The frames are those `efrit-last-error--capture' kept for DATA, the
same error object; a stale capture from another error is dropped."
  (condition-case nil
      (let* ((signalled (car efrit-last-error--signalled))
             ;; the same error object, or one consed again around the
             ;; same data list
             (frames (and (or (eq data signalled)
                              (and (consp data) (consp signalled) (cdr data)
                                   (eq (cdr data) (cdr signalled))))
                          (cdr efrit-last-error--signalled))))
        (setq efrit-last-error--signalled nil)
        (push (list :time (current-time)
                    :command (format "%S" (or caller this-command))
                    :buffer (buffer-name)
                    :error (error-message-string data)
                    :condition (format "%S" (car-safe data))
                    :context (and context (format "%s" context))
                    :frames frames)
              efrit-last-error--ring))
    (error nil))
  (when (> (length efrit-last-error--ring) efrit-last-error-keep)
    (setcdr (nthcdr (1- efrit-last-error-keep) efrit-last-error--ring) nil)))

;;;###autoload
(define-minor-mode efrit-last-error-mode
  "Keep the recent command errors with their backtraces for `get_last_error'.
Neither `debug-on-error' nor `debugger' is touched: the frames come
from a `handler-bind' around `command-execute'."
  :global t
  :group 'efrit-last-error
  (if efrit-last-error-mode
      ;; Only when absent: the eval sandbox refuses an advice installer
      ;; inside an eval, and a call with the mode on must change nothing.
      (progn
        (unless (advice-member-p #'efrit-last-error--around-command-execute 'command-execute)
          (advice-add 'command-execute :around #'efrit-last-error--around-command-execute))
        (unless (advice-member-p #'efrit-last-error--record 'command-error-default-function)
          (advice-add 'command-error-default-function :before #'efrit-last-error--record)))
    (advice-remove 'command-execute #'efrit-last-error--around-command-execute)
    (advice-remove 'command-error-default-function #'efrit-last-error--record)
    (setq efrit-last-error--signalled nil)))

(defun efrit-last-error-list ()
  "The recorded errors, newest first."
  efrit-last-error--ring)

(defun efrit-tool-get-last-error (args)
  "The recent command errors of this Emacs, newest first.
ARGS: count (default 1, most `efrit-last-error-keep')."
  (efrit-tool-execute get_last_error args
    (let* ((count (or (alist-get 'count args) 1))
           (errors (seq-take efrit-last-error--ring count)))
      (efrit-tool-success
       `((recording . ,(if efrit-last-error-mode t :json-false))
         (count . ,(length errors))
         (errors . ,(vconcat
                     (mapcar (lambda (e)
                               `((when . ,(format-time-string "%H:%M:%S" (plist-get e :time)))
                                 (ago_seconds . ,(round (float-time (time-since (plist-get e :time)))))
                                 (command . ,(plist-get e :command))
                                 (buffer . ,(plist-get e :buffer))
                                 (error . ,(plist-get e :error))
                                 (condition . ,(plist-get e :condition))
                                 (frames . ,(vconcat (plist-get e :frames)))))
                             errors)))
         ,@(unless efrit-last-error-mode
             '((note . "efrit-last-error-mode is off: only errors since it was last on are here; suggest the user turn it on")))
         ,@(unless (fboundp 'handler-bind-1)
             '((frames_note . "this Emacs is older than 30: frames are not captured; reproduce_command still gets a backtrace"))))))))

;;;; Observing an evaluation

(defconst efrit-eval-observe-ignored-buffers
  '("*Native-compile-Log*" "*Async-native-compile-log*")
  "Buffers Emacs itself writes to while code loads; not an evaluation's doing.
Native compilation logs there whenever a newly loaded function gets a
trampoline (2026-12-09: a defined tool's first call reported
\"buffers changed: *Native-compile-Log*\").  `*Warnings*' stays
reported: a warning raised by what was evaluated is the model's
business.")

(defun efrit-eval-observe (thunk)
  "Call THUNK; return (VALUE MESSAGES CHANGED-BUFFERS).
MESSAGES are the `*Messages*' lines written during the call,
CHANGED-BUFFERS the names of buffers whose text changed, less
`*Messages*', hidden buffers and `efrit-eval-observe-ignored-buffers'."
  (let* ((msgbuf (messages-buffer))
         (msg-start (with-current-buffer msgbuf (point-max)))
         (ticks (mapcar (lambda (b) (cons b (buffer-chars-modified-tick b))) (buffer-list)))
         (value (funcall thunk))
         (messages (with-current-buffer msgbuf
                     (split-string (buffer-substring-no-properties (min msg-start (point-max)) (point-max))
                                   "\n" t)))
         (changed (cl-loop for (b . tick) in ticks
                           when (and (buffer-live-p b)
                                     (/= tick (buffer-chars-modified-tick b))
                                     (not (eq b msgbuf))
                                     (not (string-prefix-p " " (buffer-name b)))
                                     (not (member (buffer-name b) efrit-eval-observe-ignored-buffers)))
                           collect (buffer-name b))))
    (list value messages changed)))

(provide 'efrit-tool-last-error)

;;; efrit-tool-last-error.el ends here
