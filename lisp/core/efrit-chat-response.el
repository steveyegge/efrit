;;; efrit-chat-response.el --- API response accessors for Claude API -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Centralizes access patterns for Claude API response structures.
;; 
;; The Anthropic API returns deeply nested hash tables. Rather than
;; repeatedly using gethash patterns throughout the executor, this module
;; provides typed accessors that:
;; - Document the API contract in one place
;; - Handle missing fields gracefully with sensible defaults
;; - Make response handling testable
;; - Reduce mental friction when reading code

;;; Code:

(require 'cl-lib)

;;; API Error Handling

(defun efrit-response-error (response)
  "Extract error object from API RESPONSE, or nil if successful.
Returns: error object hash-table or nil."
  (when (hash-table-p response)
    (gethash "error" response)))

(defun efrit-error-type (error-obj)
  "Get the type string from ERROR-OBJ.
Common types: `invalid_request_error', `authentication_error',
`rate_limit_error'. Returns type string or `unknown'."
  (if (hash-table-p error-obj)
      (or (gethash "type" error-obj) "unknown")
    "unknown"))

(defun efrit-error-message (error-obj)
  "Get the message string from ERROR-OBJ.
Returns message string or `unknown error'."
  (if (hash-table-p error-obj)
      (or (gethash "message" error-obj) "unknown error")
    "unknown error"))

;;; Response Content

(defun efrit-response-content (response)
  "Extract content vector from API RESPONSE.
Content is a vector of content blocks (text, tool_use, etc.)
Returns: vector or nil if missing."
  (when (hash-table-p response)
    (gethash "content" response)))

(defun efrit-response-stop-reason (response)
  "Extract stop_reason from API RESPONSE.
Common values: `end_turn' (finished normally), `max_tokens' (token limit).
Returns string or nil."
  (when (hash-table-p response)
    (gethash "stop_reason" response)))

(defun efrit-response-partial-p (response)
  "Non-nil if RESPONSE was cut short: the stream ended early or was cancelled."
  (and (hash-table-p response)
       (or (gethash "efrit_partial" response) (gethash "efrit_cancelled" response))))

(defun efrit-response-cancelled-p (response)
  "Non-nil if RESPONSE is what had arrived when the user cancelled."
  (and (hash-table-p response) (gethash "efrit_cancelled" response)))

(defun efrit-response-usage (response)
  "Extract usage object from API RESPONSE containing token counts.
Returns: usage object hash-table or nil."
  (when (hash-table-p response)
    (gethash "usage" response)))

(defun efrit-usage-input-tokens (usage-obj)
  "Get input token count from USAGE-OBJ.
Returns: positive integer or 0 if missing."
  (if (hash-table-p usage-obj)
      (or (gethash "input_tokens" usage-obj) 0)
    0))

(defun efrit-usage-output-tokens (usage-obj)
  "Get output token count from USAGE-OBJ.
Returns: positive integer or 0 if missing."
  (if (hash-table-p usage-obj)
      (or (gethash "output_tokens" usage-obj) 0)
    0))

;;; Content Block Accessors

(defun efrit-content-item-type (item)
  "Get the type of content ITEM.
Types: `text', `tool_use'.
Returns type string or nil."
  (when (hash-table-p item)
    (gethash "type" item)))

(defun efrit-content-item-text (item)
  "Extract text content from ITEM.
Only present for text content blocks.
Returns: string or nil."
  (when (and (hash-table-p item)
             (string= (efrit-content-item-type item) "text"))
    (gethash "text" item)))

(defun efrit-content-item-as-tool-use (item)
  "Parse ITEM as a tool_use block.
Returns: (tool-id tool-name input-hash) or nil if not a tool_use block."
  (when (and (hash-table-p item)
             (string= (efrit-content-item-type item) "tool_use"))
    (list (gethash "id" item)
          (gethash "name" item)
          (gethash "input" item))))

;;; Thinking blocks in history
;;
;; A response can carry `thinking' blocks (the stream assembles them;
;; a persisted session reloads them as alists).  The API takes such a
;; block back only whole: text and signature, unmodified.  One with no
;; text, or no signature, fails the whole request with
;; "messages.N.content.M.thinking: each thinking block must contain
;; thinking" -- and once it sits in the history, every request after
;; it (the mini's drive of 2026-12-10, 37 requests in a row; the model
;; had returned an empty thinking block to a request that had not asked
;; for thinking).  `redacted_thinking' blocks carry `data' and replay
;; as they are.

(defun efrit-content-block-get (block key)
  "KEY (a string) of BLOCK: a hash table, or an alist with string or symbol keys."
  (cond ((hash-table-p block) (gethash key block))
        ((consp block) (or (cdr (assoc key block))
                           (cdr (assq (intern key) block))))))

(defun efrit-content-text (content)
  "The text of CONTENT, the content of a message or of a tool_result.
A string is returned as it is.  Of a vector or a list of content
blocks, the text blocks are joined; a block of another type (an
image, a tool call) adds nothing."
  (cond ((stringp content) content)
        ((or (vectorp content) (listp content))
         (mapconcat (lambda (block)
                      (if (equal (efrit-content-block-get block "type") "text")
                          (or (efrit-content-block-get block "text") "")
                        ""))
                    (append content nil) ""))
        (t "")))

(defun efrit-content-dead-thinking-p (block)
  "Non-nil when BLOCK is a thinking block the API refuses on replay.
That is a `thinking' block with no text or no signature."
  (and (equal (efrit-content-block-get block "type") "thinking")
       (let ((text (efrit-content-block-get block "thinking"))
             (signature (efrit-content-block-get block "signature")))
         (or (not (stringp text)) (string-empty-p text)
             (not (stringp signature)) (string-empty-p signature)))))

(defun efrit-content-replayable-blocks (content)
  "CONTENT (a vector or list of blocks) without its dead thinking blocks, as a vector.
Returns CONTENT itself when nothing is dropped, nil when nothing is left."
  (let* ((blocks (if (vectorp content) (append content nil) content))
         (kept (cl-remove-if #'efrit-content-dead-thinking-p blocks)))
    (cond ((= (length kept) (length blocks)) content)
          (kept (vconcat kept))
          (t nil))))

(defun efrit-content-replayable-messages (messages)
  "MESSAGES (a list of role/content alists) with dead thinking blocks removed.
An assistant message that held nothing else is dropped: the API
combines the user messages on either side of it into one turn.
Returns (MESSAGES . DROPPED-BLOCKS); MESSAGES is the same list when
nothing changed."
  (let ((dropped 0) (changed nil) (out nil))
    (dolist (m messages)
      (let ((content (efrit-content-block-get m "content")))
        (if (or (not (equal (efrit-content-block-get m "role") "assistant"))
                (stringp content) (null content))
            (push m out)
          (let ((kept (efrit-content-replayable-blocks content)))
            (cond ((eq kept content) (push m out))
                  (t (setq changed t
                           dropped (+ dropped (- (length content) (length kept))))
                     (when kept
                       (push (if (hash-table-p m)
                                 (let ((copy (copy-hash-table m))) (puthash "content" kept copy) copy)
                               (mapcar (lambda (cell)
                                         (if (member (car cell) '(content "content"))
                                             (cons (car cell) kept)
                                           cell))
                                       m))
                             out))))))))
    (cons (if changed (nreverse out) messages) dropped)))

;;; Tool Use Accessors

(defun efrit-tool-use-id (tool-use-item)
  "Get the ID of a tool_use ITEM.
This ID is used in tool_result blocks to link results back.
Returns: string or nil."
  (when (hash-table-p tool-use-item)
    (gethash "id" tool-use-item)))

(defun efrit-tool-use-name (tool-use-item)
  "Get the tool name from a tool_use ITEM.
Returns: string or nil."
  (when (hash-table-p tool-use-item)
    (gethash "name" tool-use-item)))

(defun efrit-tool-use-input (tool-use-item)
  "Get the input object from a tool_use ITEM.
Returns: hash-table or nil."
  (when (hash-table-p tool-use-item)
    (gethash "input" tool-use-item)))

(defconst efrit-tool-use-bad-input-key "efrit_bad_input"
  "Key inside a tool_use input that says the input JSON did not parse.
The streaming transport puts the parse error there when a call's
input arrived broken (`efrit-api-stream--tool-input').  It sits
inside `input', not beside it: the block goes back to the API in the
history as it is, and a tool_use block takes no field of efrit's own,
while `input' is free-form.")

(defun efrit-tool-use-bad-input (tool-use-item)
  "The parse error of a tool_use ITEM whose input JSON did not parse, or nil.
A call marked this way must not run: answer its id with an error
result that carries the text."
  (when-let* ((input (efrit-tool-use-input tool-use-item)))
    (and (hash-table-p input)
         (gethash efrit-tool-use-bad-input-key input))))

;;; Helper for API Error Classification

(defun efrit-classify-error (error-obj)
  "Classify an ERROR-OBJ for user-friendly error handling.
Returns: one of (:rate-limit :auth :invalid :server :unknown)"
  (let ((type (efrit-error-type error-obj)))
    (cond
     ((string-match-p "rate_limit" type) :rate-limit)
     ((string-match-p "auth" type) :auth)
     ((string-match-p "invalid" type) :invalid)
     ((string-match-p "api_error" type) :server)
     (t :unknown))))

(provide 'efrit-chat-response)
;;; efrit-chat-response.el ends here
