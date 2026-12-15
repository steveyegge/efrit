;;; efrit-channel.el --- Eval+snapshot channel for external agents -*- lexical-binding: t; -*-

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Keywords: tools, processes

;;; Commentary:

;; A playwright-style channel into a live Emacs for external agents
;; (e.g. Claude Code).  The agent calls bin/efrit, which calls
;; `emacsclient --eval' on the functions below.  Every call returns a
;; JSON envelope containing the eval result, any error, new *Messages*
;; output, and a snapshot of editor state (selected buffer, text around
;; point, windows, buffer list) -- so each action returns a perception.
;;
;; This file is deliberately standalone: it requires nothing from the
;; rest of efrit and can be loaded into any Emacs.  Code and responses
;; cross the emacsclient boundary base64-encoded in both directions, so
;; there are no shell/elisp escaping issues.
;;
;; Two modes, decided by whether the user loaded efrit into this Emacs
;; (`efrit-channel--efrit-loaded-p'), never by this file loading it:
;;
;; - efrit loaded: an eval is one call of efrit's eval_sexp tool
;;   (`efrit-do-execute-tool-as-turn'), so the eval walker, the grants,
;;   the sandbox prompt, the circuit breaker and the audit apply as
;;   they do to the model, and the user can be asked.  The envelope
;;   says "sandbox": "efrit".  A raw eval next to the guarded tool was
;;   a second, unguarded way to run model-driven code (0.34.0 closed
;;   the same hole in the MCP queue).
;; - bare Emacs (bin/efrit's own -Q daemon, a test harness): forms are
;;   evaluated as they are and the envelope says "sandbox": "none".

;;; Code:

(require 'subr-x)

(defconst efrit-channel-version "0.2.0")

(defconst efrit-channel-origin "bin/efrit"
  "How the channel names itself to efrit: in its log, its transcript and its prompt.")

(defconst efrit-channel-session-id "efrit-channel"
  "The session id the channel's tool calls run under when efrit is loaded.
Not a model session: it keys the dispatcher's per-turn state and
counters so the channel shares them with no session of the model's.")

(declare-function efrit-do-execute-tool-as-turn "efrit-do-dispatch")
(declare-function efrit-tool-result-status "efrit-result-struct")
(declare-function efrit-tool-result-text "efrit-result-struct")

(defvar efrit-channel-max-value-chars 20000
  "Truncate printed eval values beyond this many characters.")

(defvar efrit-channel-max-messages-chars 4000
  "Truncate captured *Messages* output beyond this many characters.")

(defvar efrit-channel-visible-lines 60
  "Total lines of buffer content around point included in snapshots.")

(defvar efrit-channel-max-visible-chars 8000
  "Truncate snapshot buffer content beyond this many characters.")

(defvar efrit-channel-buffer-list-limit 15
  "Maximum number of buffers listed in snapshots.")

;;; Encoding helpers

(defun efrit-channel--b64-decode (s)
  "Decode base64 string S as UTF-8 text."
  (decode-coding-string (base64-decode-string s) 'utf-8))

(defun efrit-channel--b64-encode (s)
  "Encode string S as single-line base64 of its UTF-8 bytes."
  (base64-encode-string (encode-coding-string s 'utf-8) t))

(defun efrit-channel--bool (x)
  "Convert X to a `json-serialize' boolean."
  (if x t :false))

(defun efrit-channel--truncate (s n)
  "Truncate string S to N characters, noting how much was dropped."
  (if (> (length s) n)
      (concat (substring s 0 n)
              (format "...[truncated %d chars]" (- (length s) n)))
    s))

(defun efrit-channel--print (value)
  "Print VALUE readably, bounded in depth and length."
  (let ((print-length 200)
        (print-level 10))
    (efrit-channel--truncate (prin1-to-string value)
                             efrit-channel-max-value-chars)))

(defun efrit-channel--respond (data)
  "Serialize alist DATA to JSON and return it base64-encoded."
  (efrit-channel--b64-encode (json-serialize data)))

;;; *Messages* capture

(defun efrit-channel--messages-tail-pos ()
  "Return current end position of the *Messages* buffer."
  (let ((buf (get-buffer "*Messages*")))
    (if buf (with-current-buffer buf (point-max)) 1)))

(defun efrit-channel--messages-since (pos)
  "Return *Messages* content added after position POS."
  (let ((buf (get-buffer "*Messages*")))
    (if (not buf)
        ""
      (with-current-buffer buf
        (efrit-channel--truncate
         (buffer-substring-no-properties (min pos (point-max)) (point-max))
         efrit-channel-max-messages-chars)))))

;;; Snapshot

(defun efrit-channel--buffer-point (buf win)
  "Return point in BUF, preferring WIN's window-point when WIN shows BUF."
  (if (and win (window-live-p win) (eq (window-buffer win) buf))
      (window-point win)
    (with-current-buffer buf (point))))

(defun efrit-channel--buffer-info (buf win)
  "Return detailed info alist for BUF as shown in WIN."
  (with-current-buffer buf
    (let ((pt (efrit-channel--buffer-point buf win)))
      (save-excursion
        (goto-char pt)
        `((name . ,(buffer-name))
          (file . ,(or buffer-file-name :null))
          (mode . ,(symbol-name major-mode))
          (line . ,(line-number-at-pos pt))
          (column . ,(current-column))
          (point . ,pt)
          (size . ,(buffer-size))
          (modified . ,(efrit-channel--bool (buffer-modified-p)))
          (read_only . ,(efrit-channel--bool buffer-read-only))
          (narrowed . ,(efrit-channel--bool (buffer-narrowed-p))))))))

(defun efrit-channel--context-text (buf win)
  "Return text around point in BUF, with point marked as <|point|>."
  (with-current-buffer buf
    (let ((pt (efrit-channel--buffer-point buf win))
          (half (max 1 (/ efrit-channel-visible-lines 2))))
      (save-excursion
        (goto-char pt)
        (let ((top (line-beginning-position (- 1 half)))
              (bot (line-end-position half)))
          (efrit-channel--truncate
           (concat (buffer-substring-no-properties top pt)
                   "<|point|>"
                   (buffer-substring-no-properties pt bot))
           efrit-channel-max-visible-chars))))))

(defun efrit-channel--window-info (w)
  "Return info alist for window W."
  `((buffer . ,(buffer-name (window-buffer w)))
    (selected . ,(efrit-channel--bool (eq w (selected-window))))
    (width . ,(window-width w))
    (height . ,(window-height w))))

(defun efrit-channel--buffer-brief (buf)
  "Return brief info alist for BUF for the snapshot buffer list."
  (with-current-buffer buf
    `((name . ,(buffer-name))
      (mode . ,(symbol-name major-mode))
      (file . ,(or buffer-file-name :null))
      (modified . ,(efrit-channel--bool (buffer-modified-p))))))

(defun efrit-channel--snapshot ()
  "Return an alist describing current editor state."
  (let* ((win (selected-window))
         (buf (window-buffer win))
         (visible-buffers
          (seq-take (seq-remove (lambda (b)
                                  (string-prefix-p " " (buffer-name b)))
                                (buffer-list))
                    efrit-channel-buffer-list-limit)))
    `((buffer . ,(efrit-channel--buffer-info buf win))
      (content . ,(efrit-channel--context-text buf win))
      (windows . ,(vconcat (mapcar #'efrit-channel--window-info
                                   (window-list nil 'no-mini))))
      (buffers . ,(vconcat (mapcar #'efrit-channel--buffer-brief
                                   visible-buffers)))
      (echo . ,(or (current-message) :null)))))

;;; Eval

(defun efrit-channel--read-forms (source)
  "Read all elisp forms from string SOURCE.
Signals an error on malformed input, including unbalanced forms."
  (let ((pos 0)
        (len (length source))
        forms)
    (while (progn
             (setq pos (or (string-match "[^ \t\n\r]" source pos) len))
             (< pos len))
      (let ((result (read-from-string source pos)))
        (push (car result) forms)
        (setq pos (cdr result))))
    (nreverse forms)))

(defun efrit-channel--efrit-loaded-p ()
  "Non-nil when the user loaded efrit into this Emacs.
`efrit' is the entry feature; the dispatcher alone is loaded by the
efrit-do and agent interfaces.  An Emacs with only this file loaded
\(bin/efrit's own -Q daemon, a test harness) is bare."
  (or (featurep 'efrit) (fboundp 'efrit-do--execute-tool)))

(defun efrit-channel--sandbox-name (routed)
  "The envelope's `sandbox' value: \"efrit\" when ROUTED through efrit's tool, else \"none\"."
  (if routed "efrit" "none"))

(defun efrit-channel--eval-bare (forms)
  "Evaluate FORMS in turn in the selected window's buffer; the last value."
  (let ((value nil))
    (dolist (form forms value)
      (setq value (with-current-buffer (window-buffer (selected-window))
                    (eval form t))))))

(defun efrit-channel--source-expression (source forms)
  "SOURCE, the text of FORMS, as the one expression the eval_sexp tool reads.
One form is passed as written; several are wrapped in `progn', which
evaluates them in turn and returns the last value, as the bare mode
does."
  (let ((text (string-trim source)))
    (if (cdr forms) (concat "(progn\n" text "\n)") text)))

(defun efrit-channel--eval-through-efrit (expression)
  "EXPRESSION through efrit's eval_sexp tool, as one call from the channel.
Returns the dispatcher's `efrit-tool-result'.  Runs in the selected
window's buffer, where the bare mode evaluates too: the sandbox takes
the project from it.  Efrit is loaded, so a dispatcher that cannot be
loaded is an error, not a reason to evaluate bare."
  (unless (require 'efrit-do-dispatch nil t)
    (error "efrit is loaded but its tool dispatcher (efrit-do-dispatch) could not be loaded; eval refused"))
  (let ((input (make-hash-table :test 'equal)))
    (puthash "expr" expression input)
    (with-current-buffer (window-buffer (selected-window))
      (efrit-do-execute-tool-as-turn efrit-channel-session-id "eval_sexp" input
                                     efrit-channel-origin))))

;;; Public entry points (called via emacsclient by bin/efrit)

(defun efrit-channel-eval-b64 (b64 &optional no-snapshot)
  "Eval base64-encoded elisp source B64; return base64 JSON envelope.
Every form of the payload is read first; a reader error is the whole
answer.  With efrit loaded the payload is one call of its eval_sexp
tool (see the Commentary): `value' is the tool's text, `ok' is its
status, and a denial or a tool error puts the status and the text in
`error'.  Without efrit the forms are evaluated bare, in turn, in the
buffer of the selected window, and `value' is the last value printed.
`sandbox' says which (\"efrit\" or \"none\").  A q at efrit's prompt
is reported as `quit'.  Captures new *Messages* output.  Includes a
snapshot unless NO-SNAPSHOT."
  (let ((msg-start (efrit-channel--messages-tail-pos))
        (routed (efrit-channel--efrit-loaded-p))
        (ok nil)
        (value :null)
        (err :null))
    (condition-case e
        (let* ((source (efrit-channel--b64-decode b64))
               (forms (efrit-channel--read-forms source)))
          (if routed
              (let* ((result (efrit-channel--eval-through-efrit
                              (efrit-channel--source-expression source forms)))
                     (status (efrit-tool-result-status result)))
                (setq ok (eq status 'ok)
                      value (efrit-tool-result-text result))
                (unless ok
                  (setq err `((type . ,(symbol-name status)) (message . ,value)))))
            (setq value (efrit-channel--print (efrit-channel--eval-bare forms))
                  ok t)))
      (quit (setq err '((type . "quit")
                        (message . "the user stopped this request at efrit's prompt"))))
      (error (setq err `((type . ,(symbol-name (car e)))
                         (message . ,(error-message-string e))))))
    (efrit-channel--respond
     `((ok . ,(efrit-channel--bool ok))
       (sandbox . ,(efrit-channel--sandbox-name routed))
       (value . ,value)
       (error . ,err)
       (messages . ,(efrit-channel--messages-since msg-start))
       (snapshot . ,(if no-snapshot :null (efrit-channel--snapshot)))))))

(defun efrit-channel-snapshot-b64 ()
  "Return base64 JSON envelope containing only an editor snapshot."
  (efrit-channel--respond
   `((ok . t)
     (snapshot . ,(efrit-channel--snapshot)))))

(defun efrit-channel-ping-b64 ()
  "Return base64 JSON envelope identifying this Emacs.
`sandbox' says how an eval would run here (see `efrit-channel-eval-b64');
bin/efrit reads it before an eval."
  (efrit-channel--respond
   `((ok . t)
     (channel_version . ,efrit-channel-version)
     (emacs_version . ,emacs-version)
     (pid . ,(emacs-pid))
     (server . ,(or (bound-and-true-p server-name) :null))
     (sandbox . ,(efrit-channel--sandbox-name (efrit-channel--efrit-loaded-p)))
     (uptime_seconds . ,(floor (float-time
                                (time-subtract (current-time)
                                               before-init-time)))))))

(provide 'efrit-channel)
;;; efrit-channel.el ends here
