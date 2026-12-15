;;; efrit-agent-legacy-renderer.el --- The agent buffer's old full-buffer renderer -*- lexical-binding: t; -*-

;; Parked 2026-12-14 (adversarial review, finding K14).  These eight
;; functions drew the whole agent buffer from scratch (box header, task
;; list, activity log, input section).  The incremental renderer in
;; lisp/interfaces/efrit-agent-render.el replaced them; no session or
;; command path called `efrit-agent--render' any more (ef-yqv, ef-ts3,
;; ef-7t0), only 20 unit tests, now in
;; attic/test/test-efrit-agent-legacy-renderer.el.
;;
;; `efrit-agent--render-status-line' and `efrit-agent--refresh-status-line'
;; followed on 2026-12-15 (fixer X, after K's note): the second had five
;; callers (cancel, resume, refresh, add-activity, end-session) but no
;; line to rewrite in the incremental layout, so each call was one
;; `text-property-any' scan over the whole buffer that found nothing.
;; They are at the end of this file; `efrit-agent--render-header' calls
;; the first.
;;
;; To use this file again, load it after efrit-agent; it reads the
;; buffer-local state of efrit-agent-core (`efrit-agent--status',
;; `efrit-agent--todos', `efrit-agent--activities',
;; `efrit-agent--pending-question', `efrit-agent--expanded-items') and
;; the helpers `efrit-agent--char', `efrit-agent--make-button',
;; `efrit-agent--make-option-button', `efrit-agent--clip-line'.
;; See attic/README.md.

;;; Code:

(require 'cl-lib)
(require 'efrit-agent)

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

;;; Status line (the boxed Status: line, rewritten in place)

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

(provide 'efrit-agent-legacy-renderer)
;;; efrit-agent-legacy-renderer.el ends here
