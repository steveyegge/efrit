;;; efrit-buffer-watch.el --- Has this buffer changed since the model read it? -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools

;;; Commentary:

;; The model reads a buffer, thinks, and edits it by position.  If
;; the user typed in between, the positions are stale and the edit
;; lands in the wrong place.  This file remembers, per buffer and per
;; session, the buffer's `buffer-chars-modified-tick' at the model's
;; last read, and tells an edit tool whether the buffer changed since.
;;
;; The answer is changed or not, with no region.  `track-changes' can
;; give the region, but a tracker lives on the buffer's change hooks.
;; A change made while `inhibit-modification-hooks' is bound (a
;; renderer does that) can leave the tracker's saved range outside the
;; buffer.  The tracker's `before-change-functions' entry then fails
;; an assertion, and Emacs answers an error in that hook by emptying
;; the buffer's whole `before-change-functions'.  One read of a buffer
;; took away hook functions that other code depends on.  The region
;; only made the refusal more exact: the model reads the buffer again
;; in both cases.
;;
;; `efrit-buffer-watch-note-read' after a read;
;; `efrit-buffer-watch-changed-p' before an edit by position; the edit
;; tool refuses with `efrit-buffer-watch-describe', so the model reads
;; again.

;;; Code:

(require 'efrit-events)   ; efrit-session-forget-functions

(defvar efrit-current-session-id)

(defvar efrit-buffer-watch--reads (make-hash-table :test 'eq :weakness 'key)
  "Buffer -> alist of (SESSION-ID . TICK): the buffer's modification tick at each session's last read.
Per session: two sessions on one buffer each compare against their own
read, not the other's (one session's read_buffer reset the other's
watch, and its positional edit then passed against a stale read).")

(defun efrit-buffer-watch--session ()
  "The session the read or edit belongs to; nil outside a session."
  (bound-and-true-p efrit-current-session-id))

(defun efrit-buffer-watch-note-read (buffer)
  "Remember that the model of the current session read BUFFER as it is now."
  (when (buffer-live-p buffer)
    (let ((session (efrit-buffer-watch--session)))
      (puthash buffer
               (cons (cons session (buffer-chars-modified-tick buffer))
                     (assoc-delete-all session (gethash buffer efrit-buffer-watch--reads)))
               efrit-buffer-watch--reads))))

(defun efrit-buffer-watch-forget (session-id)
  "Drop SESSION-ID's reads of every buffer: the session is gone."
  (maphash (lambda (buffer reads)
             (puthash buffer (assoc-delete-all session-id reads) efrit-buffer-watch--reads))
           efrit-buffer-watch--reads))

(add-hook 'efrit-session-forget-functions #'efrit-buffer-watch-forget)

(defun efrit-buffer-watch-changed-p (buffer)
  "Non-nil when BUFFER changed since the model of the current session last read it.
Nil also when that model never read BUFFER: there is no read to be
stale against."
  (let ((read (and (buffer-live-p buffer)
                   (assoc (efrit-buffer-watch--session)
                          (gethash buffer efrit-buffer-watch--reads)))))
    (and read (/= (cdr read) (buffer-chars-modified-tick buffer)))))

(defun efrit-buffer-watch-describe (buffer)
  "One line for a tool result: BUFFER changed since the model read it."
  (format "buffer %s changed since you read it; positions may be stale, read it again"
          (buffer-name buffer)))

(provide 'efrit-buffer-watch)

;;; efrit-buffer-watch.el ends here
