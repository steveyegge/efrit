;;; efrit-complete.el --- Completion at point, shown as ghost text -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, convenience

;;; Commentary:

;; `efrit-complete-mode': when typing pauses for
;; `efrit-complete-delay', one side request asks the model for the
;; text to insert at point; the answer shows dimmed after the cursor.
;; TAB inserts it, typing through it keeps it, any other command drops
;; it (C-g included: it is a command like the others, no binding of
;; its own, so quit keeps its meaning everywhere).
;; No session, nothing recorded, no tools: the request is the code
;; around point and nothing else, and the sandbox is not involved
;; because nothing runs.  A model that answers for text that is no
;; longer there (the buffer or point moved) is dropped unseen.
;; After superchat-complete (0.33.0).
;;
;; `efrit-complete' asks once, by hand, in any buffer.

;;; Code:

(require 'subr-x)
(require 'efrit-log)
(require 'efrit-ask)

(defgroup efrit-complete nil
  "Ghost-text completion from the model."
  :group 'efrit)

(defcustom efrit-complete-delay 0.3
  "Seconds of idleness after an edit before a completion is asked for."
  :type 'number
  :group 'efrit-complete)

(defcustom efrit-complete-lines-before 60
  "Lines before point sent with the request, outside Lisp modes."
  :type 'integer
  :group 'efrit-complete)

(defcustom efrit-complete-lines-after 20
  "Lines after point sent with the request, outside Lisp modes."
  :type 'integer
  :group 'efrit-complete)

(defcustom efrit-complete-model nil
  "The model completions use; nil means `efrit-ask-model' (then `efrit-default-model')."
  :type '(choice (const nil) string)
  :group 'efrit-complete)

(defface efrit-complete-ghost
  '((t :inherit shadow))
  "The suggestion shown after point."
  :group 'efrit-complete)

(defconst efrit-complete--marker "<CURSOR>")

(defconst efrit-complete--system
  "You complete code in an editor. The user message is a piece of a file with the marker <CURSOR> where the cursor is. Reply with only the text to insert at <CURSOR>: no explanation, no code fence, no text that is already before or after the marker. Finish the current line or statement; at most 5 lines. Keep the file's indentation and style. If nothing fits, reply with nothing."
  "The system prompt of a completion request.")

(defvar-local efrit-complete--text nil
  "The suggestion shown at point, or nil; while non-nil its keys are on.")
(defvar-local efrit-complete--overlay nil)
(defvar-local efrit-complete--ask nil "The `efrit-ask' handle in flight, or nil.")
(defvar-local efrit-complete--timer nil)
(defvar-local efrit-complete--tick nil
  "The buffer's modification tick after the last command.")
(defvar efrit-complete-mode)   ; the minor mode, defined below

(defvar efrit-complete--map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'efrit-complete-accept)
    (define-key map (kbd "<tab>") #'efrit-complete-accept)
    map)
  "Keys while a suggestion is shown.  TAB only: every other command
drops the suggestion from `post-command-hook', C-g among them.")

;; An empty overlay's `keymap' never applies at point, so the keys are
;; an emulation map, above the minor modes whose TAB (company, corfu,
;; yasnippet) would otherwise come first.
(defvar efrit-complete--emulation
  `((efrit-complete--text . ,efrit-complete--map)))
(add-to-list 'emulation-mode-map-alists 'efrit-complete--emulation)

;;;; The request

(defun efrit-complete--region ()
  "Start and end of the text sent.  In a Lisp mode: the top-level form at
point and the two before it, to the line that starts the next one (the
form being typed is unbalanced, so its end is that line).  Elsewhere:
`efrit-complete-lines-before' and `-after'."
  (if (derived-mode-p 'lisp-data-mode)
      (cons (save-excursion
              (end-of-line)
              (dotimes (_ 3) (re-search-backward "^\\s(" nil 'move))
              (point))
            (save-excursion
              (forward-line 1)
              (if (re-search-forward "^\\s(" nil t) (line-end-position) (point-max))))
    (cons (save-excursion (forward-line (- efrit-complete-lines-before)) (point))
          (save-excursion (forward-line efrit-complete-lines-after) (line-end-position)))))

(defun efrit-complete--prompt ()
  "The user message for a completion at point."
  (let ((region (efrit-complete--region)))
    (format "File: %s (%s)\n\n%s%s%s"
            (if buffer-file-name (file-name-nondirectory buffer-file-name) (buffer-name))
            major-mode
            (buffer-substring-no-properties (car region) (point))
            efrit-complete--marker
            (buffer-substring-no-properties (point) (cdr region)))))

(defun efrit-complete--clean (text before)
  "TEXT made fit to insert after BEFORE, the line's text before point.
A fence around the whole answer goes; a repeat of the line typed so
far goes; leading blanks go when the line already ends in one."
  (let ((s (string-trim-right (or text "")))
        (typed (string-trim-left before)))
    (let ((lines (split-string s "\n")))
      (when (and (cdr lines) (string-prefix-p "```" (string-trim-left (car lines)))
                 (equal (string-trim (car (last lines))) "```"))
        (setq s (string-join (butlast (cdr lines)) "\n"))))
    (setq s (string-replace efrit-complete--marker "" s))
    (when (and (> (length typed) 0) (string-prefix-p typed (string-trim-left s)))
      (setq s (substring (string-trim-left s) (length typed))))
    (if (string-match-p "[ \t]\\'" before) (string-trim-left s "[ \t]+") s)))

;;;; Showing

(defun efrit-complete-dismiss ()
  "Hide the suggestion and drop the request in flight.
Outside `efrit-complete-mode' (a one-off `efrit-complete'), the
post-command hook goes with the suggestion."
  (interactive)
  (when efrit-complete--overlay (delete-overlay efrit-complete--overlay))
  (setq efrit-complete--overlay nil efrit-complete--text nil)
  (when efrit-complete--ask
    (efrit-ask-cancel efrit-complete--ask)
    (setq efrit-complete--ask nil))
  (unless efrit-complete-mode
    (remove-hook 'post-command-hook #'efrit-complete--post-command t)))

(defun efrit-complete-accept ()
  "Insert the suggestion shown."
  (interactive)
  (when-let* ((text efrit-complete--text))
    (efrit-complete-dismiss)
    (barf-if-buffer-read-only)
    (insert text)))

(defun efrit-complete--show (text)
  "Show TEXT at point, dimmed, after the cursor."
  (efrit-complete-dismiss)
  (unless (string-empty-p text)
    (setq efrit-complete--overlay (make-overlay (point) (point) nil t)
          efrit-complete--text text)
    (overlay-put efrit-complete--overlay 'efrit-complete-at (point))
    (overlay-put efrit-complete--overlay 'after-string
                 (propertize text 'face 'efrit-complete-ghost 'cursor 0))))

;;;###autoload
(defun efrit-complete ()
  "Ask for a completion at point and show it as ghost text.
Outside `efrit-complete-mode' the suggestion is still dropped by the
next command: the hook that does that is put on for this one
suggestion and taken off with it."
  (interactive)
  (when buffer-read-only
    (user-error "efrit-complete: the buffer is read-only; nothing could be inserted"))
  (efrit-complete-dismiss)
  (unless efrit-complete-mode
    (setq efrit-complete--tick (buffer-chars-modified-tick))
    (add-hook 'post-command-hook #'efrit-complete--post-command nil t))
  (let ((buffer (current-buffer))
        (tick (buffer-chars-modified-tick))
        (point (point))
        (before (buffer-substring-no-properties (line-beginning-position) (point))))
    (setq efrit-complete--ask
          (efrit-ask-once
           (efrit-complete--prompt)
           (lambda (text err)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq efrit-complete--ask nil)
                 (cond
                  (err (unless (equal err "superseded")
                         (efrit-log 'debug "complete: %s" err)))
                  ;; an answer for text that is no longer there is dropped
                  ((and (= tick (buffer-chars-modified-tick)) (= point (point)))
                   (efrit-complete--show (efrit-complete--clean text before)))))))
           :system efrit-complete--system
           :purpose "a completion at point"
           :key (format "complete-%s" (buffer-name buffer))
           :max-tokens 256
           :model efrit-complete-model))))

;;;; The mode

(defun efrit-complete--worth-asking-p ()
  "Non-nil where a completion is worth a request: not before a word or
symbol, and after a space or at the end of the line, closing
delimiters after point counting as its end."
  (and (not (minibufferp))
       (not (looking-at-p "\\sw\\|\\s_"))
       (or (memq (char-before) '(?\s ?\t))
           (looking-at-p "\\s)*[ \t]*$"))))

(defun efrit-complete--typed-through-p (changed)
  "Non-nil when the last command, which CHANGED the buffer, typed the next
character of the suggestion; the suggestion is then shown without it."
  (when-let* (((and changed efrit-complete--overlay))
              (text efrit-complete--text)
              ((> (length text) 0))
              ((= (point) (1+ (overlay-get efrit-complete--overlay 'efrit-complete-at))))
              ((eq (char-before) (aref text 0))))
    (efrit-complete--show (substring text 1))
    t))

(defun efrit-complete--ask-later (buffer)
  "Ask in BUFFER when it is still the selected window's; timers run in any buffer."
  (when (and (buffer-live-p buffer) (eq buffer (window-buffer (selected-window))))
    (with-current-buffer buffer
      (setq efrit-complete--timer nil)
      (efrit-complete))))

(defun efrit-complete--post-command ()
  "After a command: keep, drop or ask for a suggestion.
Asks again only under `efrit-complete-mode'; a one-off `efrit-complete'
shows one suggestion and the next command ends it."
  (let ((changed (not (eql efrit-complete--tick (buffer-chars-modified-tick)))))
    (setq efrit-complete--tick (buffer-chars-modified-tick))
    (unless (or (memq this-command '(nil efrit-complete-accept efrit-complete))
                (efrit-complete--typed-through-p changed))
      (efrit-complete-dismiss)
      (when efrit-complete--timer (cancel-timer efrit-complete--timer))
      (setq efrit-complete--timer
            (and efrit-complete-mode changed (efrit-complete--worth-asking-p)
                 (run-with-idle-timer efrit-complete-delay nil
                                      #'efrit-complete--ask-later (current-buffer)))))))

;;;###autoload
(define-minor-mode efrit-complete-mode
  "Ask the model for a completion when typing pauses; show it as ghost text.
\\<efrit-complete--map>\\[efrit-complete-accept] inserts it; any other
command (typing included) goes on past it, and typing the suggestion's
next character keeps the rest."
  :lighter " ✦"
  :group 'efrit-complete
  (if efrit-complete-mode
      (progn (setq efrit-complete--tick (buffer-chars-modified-tick))
             (add-hook 'post-command-hook #'efrit-complete--post-command nil t))
    (remove-hook 'post-command-hook #'efrit-complete--post-command t)
    (when efrit-complete--timer (cancel-timer efrit-complete--timer))
    (setq efrit-complete--timer nil)
    (efrit-complete-dismiss)))

(provide 'efrit-complete)

;;; efrit-complete.el ends here
