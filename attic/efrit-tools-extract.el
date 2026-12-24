;;; efrit-tools-extract.el --- The <elisp> block extractor cut out of efrit-tools.el -*- lexical-binding: t; -*-

;; Parked 2026-12-15 (adversarial review, finding E15).  Nothing under
;; lisp/, test/ or bin/ called `efrit-tools-extract-tools-from-response'
;; or its helper `efrit-tools--elisp-results-or-empty'.  The regexp
;; "<elisp>\\([\\s\\S]+?\\)</elisp>" never matched a block: in an
;; Emacs regexp `[\\s\\S]' is a bracket expression over the three
;; characters backslash, `s' and `S' (the `\\s' syntax class needs a
;; class character after it and is not valid inside brackets), so the
;; body had to consist of those characters only.  The model's tool
;; calls arrive as `tool_use' content blocks and go through
;; `efrit-do--dispatch-tool' in lisp/interfaces/efrit-do-dispatch.el;
;; no text-embedded protocol is read.  See attic/README.md.

;;; Code:

(require 'efrit-tools)

;;; Utility functions

(defun efrit-tools--elisp-results-or-empty (result)
  "Return an empty string for nil or blank RESULT, otherwise format it."
  (if (or (null result)
          (equal result "")
          (equal result "nil")
          (and (stringp result) (string-empty-p (string-trim result))))
      ""
    (format "%S" result)))

;;; Tool Extraction

(defun efrit-tools-extract-tools-from-response (text)
  "Extract and process tool calls from assistant response TEXT.

This function parses the response text, looking for Elisp code blocks,
executes them, and replaces them with their results. It handles:

1. Elisp evaluation: <elisp>ELISP_CODE</elisp>

The function processes all code blocks in the text, evaluates them,
and embeds their results in the response.

If any errors occur during extraction or execution, they are caught and
properly formatted in the result text.

Return:
  A cons cell (PROCESSED-TEXT . RESULTS) where:
  - PROCESSED-TEXT is the original text with tool calls replaced by results
  - RESULTS is a list of all tool execution results in order of appearance

Arguments:
  TEXT - The text containing Elisp code blocks and/or tool calls to process."
  (unless (stringp text)
    (error "Response text must be a string"))

  (let ((results nil)
        (processed-text (or text ""))
        (elisp-regex "<elisp>\\([\\s\\S]+?\\)</elisp>"))

    (condition-case-unless-debug extraction-err
        (progn
          ;; Process Elisp evaluation requests
          (while (string-match elisp-regex processed-text)
            (let* ((elisp-code (match-string 1 processed-text))
                   (call-start (match-beginning 0))
                   (call-end (match-end 0))
                   (result (condition-case eval-err
                               (efrit-tools-eval-sexp elisp-code)
                             (error
                              (format "Error in Elisp evaluation: %s"
                                     (error-message-string eval-err))))))

              ;; Add result to the list
              (push result results)

              ;; Replace the Elisp call with its result in the text
              (setq processed-text
                    (concat (substring processed-text 0 call-start)
                            (efrit-tools--elisp-results-or-empty result)
                            (substring processed-text call-end))))))

      ;; Handle extraction errors
      (error
       (message "Error extracting tools: %s" (or (error-message-string extraction-err) "Unknown error"))
       (setq processed-text (concat processed-text
                                  "\n[Error processing tool calls: "
                                  (or (error-message-string extraction-err) "Unknown error") "]"))))

    ;; Return both the processed text and results
    (cons processed-text (nreverse results))))

(provide 'efrit-tools-extract)

;;; efrit-tools-extract.el ends here
