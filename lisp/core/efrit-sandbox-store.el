;;; efrit-sandbox-store.el --- Persist project grants as JSON -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Project-scoped grants live in <project>/.efrit/sandbox.json:
;;
;;   {"version": 1,
;;    "grants": [{"cap": "write", "target": "/home/u/proj/", "scope": "project"},
;;               {"cap": "elisp", "target": true,          "scope": "project"}]}
;;
;; JSON on purpose: it cannot carry code.  An earlier design used a
;; custom theme, which is an elisp file that `load-theme' evaluates;
;; keeping that safe meant validating the file's shape on every load
;; and hoping nobody ever pointed `load-theme' at it.  A JSON file has
;; no evaluation path -- `json-parse-string' returns data or signals.
;;
;; The file is still validated field by field (unknown caps, relative
;; paths, non-project scopes are dropped, not trusted) and written
;; 0600.  `.efrit/' is in `efrit-sandbox-always-deny', so no tool,
;; including eval_sexp, can write it; only the user's explicit grant
;; through the prompt does.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'efrit-sandbox)
(require 'efrit-settings)
(require 'efrit-log)

(defconst efrit-sandbox-store--version 1)

(defun efrit-sandbox-store-file (root)
  "Path of the grants file for project ROOT."
  (efrit-settings-project-file root efrit-settings-grants-file-name))

;;; Validation

(defconst efrit-sandbox-store--buffer-target-prefix "buffer:"
  "A JSON target string with this prefix is a fileless-buffer grant.
The remainder is the buffer name; it deserializes to (buffer . NAME).
Chosen because it cannot be confused with an absolute file path.")

(defconst efrit-sandbox-store--shell-target-prefix "shell:"
  "A JSON target string with this prefix is a command-list shell grant.
The remainder is the command names separated by spaces; it
deserializes to (shell NAME...).  Command names cannot contain spaces.")

(defconst efrit-sandbox-store--host-target-prefix "host:"
  "Prefix of a serialized network host target; the rest is the host name.")

(defun efrit-sandbox-store--target-to-json (target)
  "Serialize grant TARGET (t, a path, (buffer . NAME), (host . NAME), or (shell NAME...)) for JSON."
  (cond
   ((and (consp target) (eq (car target) 'buffer))
    (concat efrit-sandbox-store--buffer-target-prefix (cdr target)))
   ((and (consp target) (eq (car target) 'host))
    (concat efrit-sandbox-store--host-target-prefix (cdr target)))
   ((efrit-sandbox-shell-target-p target)
    (concat efrit-sandbox-store--shell-target-prefix (mapconcat #'identity (cdr target) " ")))
   (t target)))

(defun efrit-sandbox-store--target-from-json (target)
  "Deserialize a JSON TARGET back to t, a path, (buffer . NAME), or (shell NAME...)."
  (cond
   ((and (stringp target)
         (string-prefix-p efrit-sandbox-store--buffer-target-prefix target))
    (cons 'buffer (substring target (length efrit-sandbox-store--buffer-target-prefix))))
   ((and (stringp target)
         (string-prefix-p efrit-sandbox-store--shell-target-prefix target))
    (cons 'shell (split-string (substring target (length efrit-sandbox-store--shell-target-prefix))
                               " " t)))
   ((and (stringp target)
         (string-prefix-p efrit-sandbox-store--host-target-prefix target))
    (cons 'host (substring target (length efrit-sandbox-store--host-target-prefix))))
   (t target)))

(defun efrit-sandbox-store--valid-grant (g)
  "Return a grant plist for JSON object G (a hash table), or nil if invalid."
  (when (hash-table-p g)
    (let* ((cap (gethash "cap" g))
           (raw-target (gethash "target" g))
           (scope (gethash "scope" g))
           (cap-sym (and (stringp cap) (intern cap)))
           (target (efrit-sandbox-store--target-from-json raw-target)))
      (when (and (memq cap-sym '(read write elisp shell net buffer))
                 (equal scope "project")
                 (or (eq target t)
                     (and (stringp target) (file-name-absolute-p target))
                     ;; a fileless-buffer target
                     (and (eq cap-sym 'buffer) (consp target)
                          (stringp (cdr target)) (not (string-empty-p (cdr target))))
                     ;; a command-list shell target with at least one name
                     (and (eq cap-sym 'shell) (efrit-sandbox-shell-target-p target)
                          (cdr target))
                     ;; a network host
                     (and (eq cap-sym 'net) (efrit-sandbox-host-target-p target)
                          (not (string-empty-p (cdr target))))))
        (list :cap cap-sym :target target :scope 'project)))))

(defun efrit-sandbox-store--parse (file)
  "Read FILE; return its valid grants (possibly nil).  Never signals."
  (condition-case err
      (let* ((obj (with-temp-buffer
                    (insert-file-contents file)
                    (json-parse-buffer :object-type 'hash-table :array-type 'list)))
             (grants (and (hash-table-p obj) (gethash "grants" obj))))
        (unless (hash-table-p obj)
          (efrit-log 'warn "sandbox store %s: not an object, ignoring" file))
        (delq nil (mapcar #'efrit-sandbox-store--valid-grant
                          (if (listp grants) grants nil))))
    (error
     (efrit-log 'warn "sandbox store %s: unreadable (%s), ignoring"
                file (error-message-string err))
     nil)))

;;; Load / save

(defvar efrit-sandbox-store--loaded (make-hash-table :test 'equal)
  "Roots whose grants file was read this session (`efrit-sandbox-store-ensure-loaded').")

(defun efrit-sandbox-store-load (root)
  "Load ROOT's project grants from disk into the sandbox; return them.
The file counts only when `efrit-settings-file-honoured-p' says so:
the root is in the project registry (efrit registers a root when it
saves a grant there) and the content is the one confirmed, so a
`.efrit/sandbox.json' that came with a checkout, or one a pull
rewrote, grants nothing until the user confirms it.  A file nobody
could be asked about now (`efrit-settings-confirm-suppressed-p': a
report or a listing is reading, or another session's prompt is open)
leaves ROOT unloaded, so the next check reads it again and asks."
  (let* ((file (efrit-sandbox-store-file root))
         (honoured (efrit-settings-file-honoured-p root efrit-settings-grants-file-name))
         (grants (and honoured (efrit-sandbox-store--parse file))))
    (puthash root grants efrit-sandbox--project-grants)
    (when (and (not honoured) (efrit-settings-confirm-suppressed-p))
      (remhash root efrit-sandbox-store--loaded))
    grants))

(defun efrit-sandbox-store--keep-for-session (root file status)
  "Move ROOT's unsaved project grants to the session; say that FILE was not written.
STATUS is why FILE is not honoured: `untrusted' or `unconfirmed'.
The grants in memory are then only the ones made since FILE was
refused, so they are the session's.  As session grants they also
outlive the reload that follows a later confirmation of FILE."
  (let ((kept (gethash root efrit-sandbox--project-grants)))
    (dolist (grant (reverse kept))
      (puthash root
               (efrit-sandbox--absorb (list :cap (plist-get grant :cap)
                                            :target (plist-get grant :target)
                                            :scope 'session)
                                      (gethash root efrit-sandbox--session-grants))
               efrit-sandbox--session-grants))
    (remhash root efrit-sandbox--project-grants)
    (efrit-settings-note
     (format "%s was not written: it %s, and a save would replace the grants it holds. %s. Confirm the file in M-x efrit-doctor, then grant again to save"
             (abbreviate-file-name file)
             (if (eq status 'untrusted)
                 "belongs to a project that is not registered on this machine"
               "holds content that was not confirmed on this machine")
             (if kept
                 (format "%d grant(s) stand for this session only" (length kept))
               "Nothing changed on disk")))
    nil))

(defun efrit-sandbox-store-save (root)
  "Write ROOT's project grants to disk (mode 0600); return the file, or nil when nothing was written.
Bypasses the sandbox deliberately: this is efrit persisting its own
state on the user's explicit instruction, never a tool acting.

A grants file that is present but not honoured is not written.  The
grants in memory are empty when the file was refused at load, so a
save would replace every grant in the file with the one just made and
record the result as confirmed.  The new grants stand for the session
\(`efrit-sandbox-store--keep-for-session')."
  (let* ((file (efrit-sandbox-store-file root))
         (grants (gethash root efrit-sandbox--project-grants))
         (status (efrit-settings-file-status root efrit-settings-grants-file-name)))
    (cond
     ((memq status '(untrusted unconfirmed))
      (efrit-sandbox-store--keep-for-session root file status))
     ((and (null grants) (not (file-exists-p file)))
      ;; nothing to say and no file yet: do not create one that holds
      ;; only a version (tzz, 2026-10-07).  An existing file is
      ;; rewritten (possibly to no grants) and never removed by efrit.
      (efrit-log 'debug "sandbox: no project grants for %s; %s not created" root (file-name-nondirectory file))
      nil)
     (t
      (prog1 (efrit-sandbox-store--write file grants)
        ;; a file efrit writes is the user's own: the root is registered
        ;; and the content recorded as confirmed, so
        ;; `efrit-sandbox-store-load' reads it back
        (efrit-settings-record-file root efrit-settings-grants-file-name))))))

(defun efrit-sandbox-store--write (file grants)
  "Write GRANTS to FILE as JSON (mode 0600)."
  (let* ((json (json-encode
                `((version . ,efrit-sandbox-store--version)
                  (grants . ,(vconcat
                              (mapcar (lambda (g)
                                        `((cap . ,(symbol-name (plist-get g :cap)))
                                          (target . ,(efrit-sandbox-store--target-to-json
                                                      (plist-get g :target)))
                                          (scope . "project")))
                                      grants)))))))
    (make-directory (file-name-directory file) t)
    (with-file-modes #o600
      (with-temp-file file
        (insert json "\n")))
    (efrit-log 'info "sandbox: saved %d project grant(s) to %s" (length grants) file)
    file))

;;; Auto-load per project

(defun efrit-sandbox-store-ensure-loaded (&optional root)
  "Load ROOT's grants once per session (idempotent)."
  (let ((root (or root (efrit-sandbox-project-root))))
    (unless (gethash root efrit-sandbox-store--loaded)
      (puthash root t efrit-sandbox-store--loaded)
      (efrit-sandbox-store-load root))))

(defun efrit-sandbox-store-forget (&optional root)
  "Drop the loaded flag so the next check re-reads ROOT's file."
  (if root (remhash root efrit-sandbox-store--loaded)
    (clrhash efrit-sandbox-store--loaded)))

(provide 'efrit-sandbox-store)

;;; efrit-sandbox-store.el ends here
