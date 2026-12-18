;;; efrit-result-struct.el --- The result of one tool call -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; A tool call used to return a bare string, and every layer above
;; sniffed it: "^Error " for failure, "[SESSION-COMPLETE: ...]" for
;; the end of a task, "[WAITING-FOR-USER]" for a pause, one exact
;; string for a C-g.  Fourteen sites depended on those spellings, a
;; tool whose legitimate output began with "Error " was recorded as a
;; failure, and the completion regexp was greedy enough to swallow a
;; trailing "]" of the user's own text.
;;
;; `efrit-do--execute-tool' now returns an `efrit-tool-result'.  The
;; handlers still return strings (there are forty of them and their
;; text is what the model reads); the dispatcher is the one place that
;; classifies a handler's string into a status and a control signal.
;; The loop engine reads slots.  The string form is produced only at
;; the API boundary (`efrit-api-build-tool-result') and for display.
;;
;;   status   ok | error | denied | interrupted
;;   signal   nil | complete | waiting
;;   text     what the model is told (the handler's string)
;;   message  the completion message (signal complete), or the
;;            question (signal waiting)
;;   blocks   content blocks that go to the model after the text (an
;;            image from read_image); nil for most tools

;;; Code:

(require 'cl-lib)
(require 'efrit-log)

(cl-defstruct (efrit-tool-result (:constructor efrit-tool-result-create)
                                 (:copier nil))
  (status 'ok)      ; ok | error | denied | interrupted
  (signal nil)      ; nil | complete | waiting
  (text "")         ; the tool_result text the model sees
  (message nil)     ; completion message or question, per signal
  (blocks nil))     ; content blocks sent to the model after the text

(defvar efrit-tool-result-attached-blocks 'no-call
  "Content blocks the tool call in progress attached to its result, newest first.
`efrit-do--execute-tool' binds it to nil around a call and moves the
blocks to the `blocks' slot of the result.  Outside a call it holds
the symbol `no-call'.")

(defun efrit-tool-result-attach-block (block)
  "Attach BLOCK, a content block, to the result of the tool call in progress.
A handler returns a string, and that string is the text of its
result.  A block that is not text (an image) reaches the model this
way.  Outside a tool call nothing takes the block: it is dropped, and
the log says so."
  (if (listp efrit-tool-result-attached-blocks)
      (push block efrit-tool-result-attached-blocks)
    (efrit-log 'warn "tool result: a content block of type %s was attached outside a tool call and is dropped"
               (alist-get 'type block))))

(defun efrit-tool-result-error-p (result)
  "Non-nil if RESULT is a failure of any kind (error, denied, interrupted)."
  (not (eq (efrit-tool-result-status result) 'ok)))

(defun efrit-tool-result-complete-p (result)
  "Non-nil if RESULT asks to end the task (session_complete)."
  (eq (efrit-tool-result-signal result) 'complete))

(defun efrit-tool-result-waiting-p (result)
  "Non-nil if RESULT pauses the turn for the user (request_user_input)."
  (eq (efrit-tool-result-signal result) 'waiting))

(defun efrit-tool-result-interrupted-p (result)
  "Non-nil if the user ended the tool with C-g."
  (eq (efrit-tool-result-status result) 'interrupted))

(defun efrit-tool-result-ok (text)
  "A successful RESULT carrying TEXT."
  (efrit-tool-result-create :status 'ok :text text))

(defun efrit-tool-result-fail (text &optional status)
  "A failed result carrying TEXT; STATUS defaults to `error'."
  (efrit-tool-result-create :status (or status 'error) :text text))

(provide 'efrit-result-struct)

;;; efrit-result-struct.el ends here
