;;; efrit-session-leftovers.el --- Session helpers with no caller -*- lexical-binding: t; -*-

;; Parked 2026-12-15 (adversarial review, finding D23, the parts B7 did
;; not name).  Nothing under lisp/, test/ or bin/ called these three:
;;
;; - `efrit-session-add-work-item' (lisp/core/efrit-session-core.el)
;;   built a work item and returned it without storing it anywhere; the
;;   work log is written by `efrit-session-add-work'
;;   (lisp/core/efrit-session-worklog.el) and read by
;;   `efrit-session-get-work-log'.
;; - `efrit-unified-context-get-for-api' and
;;   `efrit-unified-context-format-for-system-prompt'
;;   (lisp/core/efrit-session-context.el) shaped the unified message
;;   history for a request and a system prompt; the request path builds
;;   its messages from the REPL session (`efrit-repl-session-api-messages')
;;   and the prompt from `efrit-prompts' and the context sources.
;;
;; See attic/README.md.

;;; Code:

(require 'efrit-common)
(require 'efrit-session-core)
(require 'efrit-session-context)

;;; Work Log and Event Management

(defun efrit-session-add-work-item (session action result &optional timestamp)
  "Add work item to SESSION tracking what Claude accomplished.
ACTION is a string describing what was done.
RESULT is the outcome of the action.
TIMESTAMP defaults to current time if not provided.
Returns the work item entry."
  (when session
    (let ((ts (or timestamp (current-time)))
          (work-item (list action result nil)))
      ;; Work items are tracked alongside the work-log
      ;; This stores simplified tracking for progress visibility
      (setcar (cddr work-item) ts)
      work-item)))

;;; Unified context shapes

(defun efrit-unified-context-get-for-api (n &optional include-metadata)
  "Get N recent messages formatted for Claude API.
Returns a vector suitable for the \\='messages field.
If INCLUDE-METADATA is nil, strips metadata fields."
  (let ((messages (efrit-unified-context-get-messages n)))
    (vconcat
     (mapcar (lambda (msg)
              (if include-metadata
                  `(("role" . ,(symbol-name (alist-get 'role msg)))
                   ("content" . ,(alist-get 'content msg))
                   ("metadata" . ,(alist-get 'metadata msg)))
                `(("role" . ,(symbol-name (alist-get 'role msg)))
                 ("content" . ,(alist-get 'content msg)))))
            messages))))

(defun efrit-unified-context-format-for-system-prompt (&optional n)
  "Format N recent messages as a string for system prompt inclusion.
Returns a compressed summary suitable for system prompt context."
  (let ((messages (efrit-unified-context-get-messages (or n 5))))
    (if (null messages)
        ""
      (concat
       "\n\nRECENT CONTEXT:\n"
       (mapconcat
        (lambda (msg)
          (let ((role (alist-get 'role msg))
                (content (alist-get 'content msg))
                (mode (alist-get 'mode msg))
                (timestamp (alist-get 'timestamp msg)))
            (format "[%s|%s] %s: %s"
                    (format-time-string "%H:%M:%S" timestamp)
                    mode
                    (capitalize (symbol-name role))
                    (efrit-truncate-string content 150))))
        messages
        "\n")))))

(provide 'efrit-session-leftovers)

;;; efrit-session-leftovers.el ends here
