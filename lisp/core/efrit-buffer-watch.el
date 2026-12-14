;;; efrit-buffer-watch.el --- Has this buffer changed since the model read it? -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools

;;; Commentary:

;; The model reads a buffer, thinks, and edits it by position.  If
;; the user typed in between, the positions are stale and the edit
;; lands in the wrong place.  This file remembers, per buffer, what
;; the model last saw, and tells an edit tool whether the buffer moved
;; since, and where.
;;
;; With `track-changes' (Emacs 30, or GNU ELPA) the report is exact:
;; the changed region and its old text, coalesced safely even for
;; edits made with hooks inhibited.  Without it, the fallback is
;; `buffer-chars-modified-tick': changed or not, no region.
;;
;; `efrit-buffer-watch-note-read' after a read; `efrit-buffer-watch-changes'
;; before an edit returns nil (unchanged) or a plist describing the
;; change; the edit tool puts it in its result so the model re-reads.

;;; Code:

(require 'cl-lib)
(require 'efrit-events)   ; efrit-session-forget-functions

(defvar efrit-current-session-id)

(defvar efrit-buffer-watch--trackers (make-hash-table :test 'eq :weakness 'key)
  "Buffer -> alist of (SESSION-ID . (TICK . TRACKER-ID-OR-NIL)) at each session's last read.
Per session: two sessions on one buffer each compare against their own
read, not the other's (one session's read_buffer reset the other's
watch, and its positional edit then passed against a stale read).")

(defun efrit-buffer-watch--session ()
  "The session the read or edit belongs to; nil outside a session."
  (bound-and-true-p efrit-current-session-id))

(defun efrit-buffer-watch-available-p ()
  "Non-nil when `track-changes' can give exact change regions."
  (and (require 'track-changes nil t) (fboundp 'track-changes-register)))

(declare-function track-changes-register "track-changes")
(declare-function track-changes-fetch "track-changes")
(declare-function track-changes-unregister "track-changes")

(defun efrit-buffer-watch-note-read (buffer)
  "Remember that the model of the current session read BUFFER as it is now."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((session (efrit-buffer-watch--session))
             (entries (gethash buffer efrit-buffer-watch--trackers))
             (old (assoc session entries)))
        (when-let* ((id (cddr old)))
          (ignore-errors (track-changes-unregister id)))
        (puthash buffer
                 (cons (cons session
                             (cons (buffer-chars-modified-tick)
                                   (and (efrit-buffer-watch-available-p)
                                        (condition-case nil
                                            (track-changes-register #'ignore :nobefore nil)
                                          (error nil)))))
                       (if old (delq old entries) entries))
                 efrit-buffer-watch--trackers)))))

(defun efrit-buffer-watch-forget (session-id)
  "Drop SESSION-ID's reads of every buffer: the session is gone."
  (maphash (lambda (buffer entries)
             (when-let* ((old (assoc session-id entries)))
               (when-let* ((id (cddr old)))
                 (ignore-errors (track-changes-unregister id)))
               (puthash buffer (delq old entries) efrit-buffer-watch--trackers)))
           efrit-buffer-watch--trackers))

(add-hook 'efrit-session-forget-functions #'efrit-buffer-watch-forget)

(defun efrit-buffer-watch-changes (buffer)
  "How BUFFER changed since the model of the current session last read it, or nil.
nil also when the model never read it (nothing to be stale against).
Otherwise a plist: :begin :end (the changed region now), :before
\(the text that was there, when known), :lines (the first changed
line number)."
  (when-let* ((entry (and (buffer-live-p buffer)
                          (cdr (assoc (efrit-buffer-watch--session)
                                      (gethash buffer efrit-buffer-watch--trackers))))))
    (with-current-buffer buffer
      (let ((tick (car entry)) (id (cdr entry)))
        (cond
         ((= tick (buffer-chars-modified-tick)) nil)
         (id
          (let (report)
            (condition-case nil
                (track-changes-fetch
                 id (lambda (begin end before)
                      (setq report (list :begin begin :end end
                                         :before (if (stringp before) before nil)
                                         :line (line-number-at-pos begin)))))
              (error nil))
            (or report (list :begin (point-min) :end (point-max) :before nil :line nil))))
         (t (list :begin (point-min) :end (point-max) :before nil :line nil)))))))

(defun efrit-buffer-watch-describe (change buffer)
  "CHANGE (from `efrit-buffer-watch-changes') as one line for a tool result."
  (if (plist-get change :line)
      (format "buffer %s changed since you read it: lines from %d (%d chars now%s); positions may be stale, read it again"
              (buffer-name buffer) (plist-get change :line)
              (- (plist-get change :end) (plist-get change :begin))
              (if (plist-get change :before)
                  (format ", was %d chars" (length (plist-get change :before))) ""))
    (format "buffer %s changed since you read it; positions may be stale, read it again"
            (buffer-name buffer))))

(provide 'efrit-buffer-watch)

;;; efrit-buffer-watch.el ends here
