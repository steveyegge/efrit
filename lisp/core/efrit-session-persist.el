;;; efrit-session-persist.el --- Session persistence and serialization -*- lexical-binding: t -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Session persistence for Efrit REPL sessions.
;;
;; Provides serialization format and I/O functions for saving/loading
;; REPL sessions. Sessions are stored as JSON files in:
;;   ~/.emacs.d/efrit/sessions/{id}.json
;;
;; Format:
;; {
;;   "version": 1,
;;   "id": "session-20250105-143015-001",
;;   "created": "2025-01-15T14:30:15Z",
;;   "last_activity": "2025-01-15T14:45:22Z",
;;   "project": "/home/user/my-project",
;;   "title": "Optional session title",
;;   "conversation": [
;;     {"role": "user", "content": "...", "timestamp": "2025-01-15T14:30:20Z"},
;;     {"role": "assistant", "content": "...", "timestamp": "2025-01-15T14:30:25Z"}
;;   ],
;;   "api_messages": [
;;     {"role": "user", "content": "..."},
;;     {"role": "assistant", "content": "..."}
;;   ],
;;   "metadata": {
;;     "turn_count": 5,
;;     "total_tokens_used": 1234,
;;     "status": "idle"
;;   }
;; }

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'efrit-log)
(require 'efrit-repl-session)

;;; Customization

(defgroup efrit-session-persist nil
  "Session persistence for Efrit REPL."
  :group 'efrit
  :prefix "efrit-session-persist-")

(defcustom efrit-session-persist-dir
  (expand-file-name "efrit/sessions" user-emacs-directory)
  "Directory where REPL session files are stored."
  :type 'directory
  :group 'efrit-session-persist)

(defcustom efrit-session-persist-auto-save t
  "Whether to automatically save sessions after each turn."
  :type 'boolean
  :group 'efrit-session-persist)

(defcustom efrit-session-persist-retention-days 30
  "Number of days to retain session files. Older sessions are deleted."
  :type 'integer
  :group 'efrit-session-persist)

(defcustom efrit-session-persist-version 1
  "Session persistence format version."
  :type 'integer
  :group 'efrit-session-persist)

;;; Directory Management

(defun efrit-session-persist--ensure-directory ()
  "Ensure the session persistence directory exists."
  (unless (file-directory-p efrit-session-persist-dir)
    (make-directory efrit-session-persist-dir t))
  efrit-session-persist-dir)

(defun efrit-session-persist--get-file-path (session-id)
  "Return the file path for SESSION-ID."
  (expand-file-name
   (concat session-id ".json")
   (efrit-session-persist--ensure-directory)))

;;; Serialization

(defun efrit-session-persist--deferred-json (session)
  "SESSION's deferred-permission question as a JSON object, or an empty one.
The pending question is (QUESTION OPTIONS TIME META); only one whose
META is `efrit-deferred-meta' shaped (kind permission) is kept.
\"on_allow\" is the meta's :on-allow string; a meta without one
\(written before the slot existed) is a sandbox request, whose allow
grants, as `efrit-deferred-from-meta' reads a missing key."
  (let* ((pending (efrit-repl-session-pending-question session))
         (meta (nth 3 pending)))
    (if (and pending (eq (plist-get meta :kind) 'permission))
        (list (cons "question" (nth 0 pending))
              (cons "options" (vconcat (nth 1 pending)))
              (cons "cap" (plist-get meta :cap))
              (cons "target" (plist-get meta :target))
              (cons "tool" (plist-get meta :tool))
              (cons "detail" (or (plist-get meta :detail) ""))
              (cons "tool_id" (plist-get meta :tool-id))
              (cons "on_allow" (or (plist-get meta :on-allow) "grant"))
              (cons "uses" (vconcat (mapcar (lambda (u)
                                              (list (cons "id" (nth 0 u)) (cons "name" (nth 1 u))
                                                    (cons "input" (or (nth 2 u) (make-hash-table :test 'equal)))))
                                            (plist-get meta :uses)))))
      (make-hash-table :test 'equal))))

(defun efrit-session-persist--deferred-pending (data)
  "The pending question a saved \"deferred\" object DATA describes, or nil.
The meta's :on-allow is the file's \"on_allow\" as it is (nil when the
file has none): `efrit-deferred-from-meta' decides what it means."
  (when (and (consp data) (cdr (assoc "question" data)))
    (list (cdr (assoc "question" data))
          (append (cdr (assoc "options" data)) nil)
          (current-time)
          (list :kind 'permission
                :cap (cdr (assoc "cap" data))
                :target (let ((target (cdr (assoc "target" data))))
                          (if (eq target t) t target))
                :tool (cdr (assoc "tool" data))
                :detail (let ((d (cdr (assoc "detail" data)))) (and (stringp d) (not (string-empty-p d)) d))
                :tool-id (cdr (assoc "tool_id" data))
                :on-allow (cdr (assoc "on_allow" data))
                :uses (mapcar (lambda (u)
                                (list (cdr (assoc "id" u)) (cdr (assoc "name" u))
                                      ;; `{}' reads as nil; the tool gets an object
                                      (let ((input (cdr (assoc "input" u))))
                                        (if (consp input) input (make-hash-table :test 'equal)))))
                              (append (cdr (assoc "uses" data)) nil))))))

(defun efrit-session-persist--time (string)
  "STRING, an ISO 8601 time as the file holds it, as a Lisp time value.
Now when STRING is missing or does not parse: a session with no usable
time is still worth resuming."
  (or (and (stringp string) (ignore-errors (date-to-time string)))
      (current-time)))

(defun efrit-session-persist--time-string (time)
  "TIME as the file holds it: ISO 8601 in UTC, which the `Z' suffix claims."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" time t))

(defun efrit-session-persist--restore-block (block)
  "BLOCK (a content block read from the file) with a tool_use input that is an object.
json.el reads `{}' as nil and `json-encode' writes nil as null; the API
requires an object, so a tool called with no arguments broke every
request of the resumed session."
  (if (and (consp block)
           (equal (cdr (assoc "type" block)) "tool_use")
           (null (cdr (assoc "input" block))))
      (cons (cons "input" (make-hash-table :test 'equal))
            (cl-remove "input" block :key #'car :test #'equal))
    block))

(defun efrit-session-persist--restore-content (content)
  "CONTENT of a message read from the file in the shape the session keeps:
a string as it is, blocks as a vector with every tool_use input an
object (`efrit-session-persist--restore-block')."
  (if (and content (sequencep content) (not (stringp content)))
      (vconcat (mapcar #'efrit-session-persist--restore-block content))
    content))

(defun efrit-session-persist--serialize-session (session)
  "Serialize REPL SESSION to JSON-compatible alist."
  (list
   (cons "version" efrit-session-persist-version)
   (cons "id" (efrit-repl-session-id session))
   (cons "created" (efrit-session-persist--time-string (efrit-repl-session-created-at session)))
   (cons "last_activity" (efrit-session-persist--time-string (efrit-repl-session-last-activity session)))
   (cons "project" (or (efrit-repl-session-project-root session) ""))
   (cons "title" (or (efrit-repl-session-title session) ""))
   (cons "status" (symbol-name (efrit-repl-session-status session)))
   (cons "meta" (let ((meta (efrit-repl-session-meta session)) (out nil))
                  (while meta
                    (when (cadr meta)
                      (push (cons (substring (symbol-name (car meta)) 1) (cadr meta)) out))
                    (setq meta (cddr meta)))
                  (or (nreverse out) (make-hash-table :test 'equal))))
   ;; A permission that waits for the user (efrit-deferred, 0.33.0)
   ;; survives a restart: the question, its options and the batch to
   ;; run again.  Other pending questions (the model's own, the
   ;; reviewer's) are not kept: their turn is gone with the loop.
   (cons "deferred" (efrit-session-persist--deferred-json session))
   
   ;; Conversation history (human-readable)
   (cons "conversation"
         (mapcar (lambda (entry)
                   (list
                    (cons "role" (symbol-name (plist-get entry :role)))
                    (cons "content" (plist-get entry :content))
                    (cons "timestamp"
                          (efrit-session-persist--time-string
                           (or (plist-get entry :timestamp) (current-time))))))
                 (reverse (efrit-repl-session-conversation session))))
   
   ;; API messages (for continuations).  The session keeps them with
   ;; symbol keys ((role . "user") (content . ...)); `assoc' on a
   ;; string key found nothing and every message was saved as null.
   (cons "api_messages"
         (mapcar (lambda (msg)
                   (list
                    (cons "role" (efrit-content-block-get msg "role"))
                    (cons "content" (efrit-content-block-get msg "content"))))
                 (efrit-repl-session-api-messages session)))
   
   ;; Metadata
   (cons "metadata"
         (let ((budget (efrit-repl-session-budget session)))
           (list
            (cons "turn_count" (length (efrit-repl-session-conversation session)))
            (cons "total_tokens_used"
                  (+ (efrit-budget-system-used budget)
                     (efrit-budget-history-used budget)
                     (efrit-budget-tool-results-used budget)
                     (efrit-budget-user-message-used budget))))))))

;;; Deserialization

(defun efrit-session-persist--deserialize-session (data)
  "Deserialize SESSION from JSON data alist."
  (let* ((id (cdr (assoc "id" data)))
         (created (efrit-session-persist--time (cdr (assoc "created" data))))
         (last-activity (efrit-session-persist--time (cdr (assoc "last_activity" data))))
         (project (cdr (assoc "project" data)))
         (title (cdr (assoc "title" data)))
         ;; no loop survives a restart: a session saved mid-turn (its
         ;; buffer killed while working) must not refuse every input
         ;; as busy, as `efrit-repl-session-upgrade' says for a reload
         (status (let ((saved (cdr (assoc "status" data))))
                   (if (or (not (stringp saved)) (member saved '("" "working" "paused")))
                       'idle
                     (intern saved))))
         (meta (let ((obj (cdr (assoc "meta" data))) (out nil))
                 (when (consp obj)
                   (dolist (pair obj)
                     (when (and (consp pair) (stringp (cdr pair)) (not (string-empty-p (cdr pair))))
                       (setq out (append out (list (intern (concat ":" (format "%s" (car pair)))) (cdr pair)))))))
                 out))
         (conversation-data (cdr (assoc "conversation" data)))
         (api-messages-data (cdr (assoc "api_messages" data)))
         
         ;; Build conversation history.  The file holds it newest
         ;; first (the serializer reverses); a live session keeps it
         ;; oldest first (`efrit-repl-session-add-user-message'
         ;; appends).  Give the loaded session the live order, so
         ;; every reader sees one order (2026-11-11: resume drew a
         ;; restored conversation backwards).
         (conversation
          (nreverse
           (mapcar (lambda (entry)
                     (list
                      :role (intern (cdr (assoc "role" entry)))
                      :content (efrit-session-persist--restore-content (cdr (assoc "content" entry)))
                      :timestamp (efrit-session-persist--time (cdr (assoc "timestamp" entry)))))
                   conversation-data)))

         ;; Build API messages, in the shape the session keeps them:
         ;; symbol keys, content blocks as vectors, tool_use inputs as
         ;; objects (`efrit-session-persist--restore-block')
         (api-messages
          (mapcar (lambda (msg)
                    (list
                     (cons 'role (cdr (assoc "role" msg)))
                     (cons 'content (efrit-session-persist--restore-content (cdr (assoc "content" msg))))))
                  api-messages-data))
         
         ;; a permission that waited for the user when Emacs stopped
         ;; (efrit-deferred): the session comes back waiting on it
         (pending (efrit-session-persist--deferred-pending (cdr (assoc "deferred" data))))
         ;; Create session
         (session (make-efrit-repl-session
                   :id id
                   :created-at created
                   :last-activity last-activity
                   :project-root project
                   :title title
                   :status (if pending 'waiting status)
                   :conversation conversation
                   :api-messages api-messages
                   :pending-question pending
                   :meta meta)))

    session))

;;; I/O Operations

(defvar efrit-session-persist--cleaned-up nil
  "Non-nil once this Emacs ran `efrit-session-persist-cleanup-old' from a save.")

(defun efrit-session-persist-save (session)
  "Save REPL SESSION to disk.
The first save of an Emacs session also drops the files past
`efrit-session-persist-retention-days'; nothing else ever did."
  (let* ((session-id (efrit-repl-session-id session))
         (file-path (efrit-session-persist--get-file-path session-id))
         (json-data (efrit-session-persist--serialize-session session))
         (json-str (json-encode json-data)))

    (prog1
        (condition-case err
            (progn
              ;; Sessions hold buffer text and tool output: owner-only
              (with-file-modes #o600
                (with-temp-file file-path
                  (insert json-str)))
              (efrit-log 'debug "Saved session %s to %s" session-id file-path)
              t)
          (error
           (efrit-log 'error "Failed to save session %s: %s" session-id (error-message-string err))
           nil))
      (unless efrit-session-persist--cleaned-up
        (setq efrit-session-persist--cleaned-up t)
        (condition-case err
            (efrit-session-persist-cleanup-old)
          (error (efrit-log 'warn "Session cleanup failed: %s" (error-message-string err))))))))

(defun efrit-session-persist-load (session-id)
  "Load REPL session with SESSION-ID from disk.
Returns the deserialized session, or nil if not found."
  (let ((file-path (efrit-session-persist--get-file-path session-id)))
    (if (not (file-exists-p file-path))
        (progn
          (efrit-log 'warn "Session file not found: %s" file-path)
          nil)
      (condition-case err
          (let* ((json-str (with-temp-buffer
                            (insert-file-contents file-path)
                            (buffer-string)))
                 (json-object-type 'alist)
                 ;; arrays as vectors, the live shape: a list would
                 ;; reach a tool as a list after a restart, and an
                 ;; empty one as nil, which `json-encode' writes as null
                 (json-array-type 'vector)
                 (json-key-type 'string)
                 (data (json-read-from-string json-str)))
            (efrit-log 'debug "Loaded session %s from %s" session-id file-path)
            (efrit-session-persist--deserialize-session data))
        (error
         (efrit-log 'error "Failed to load session %s: %s" session-id (error-message-string err))
         nil)))))

(defun efrit-session-persist-delete (session-id)
  "Delete the session file for SESSION-ID."
  (let ((file-path (efrit-session-persist--get-file-path session-id)))
    (when (file-exists-p file-path)
      (delete-file file-path)
      (efrit-log 'debug "Deleted session file: %s" file-path)
      t)))

(defun efrit-session-persist-list ()
  "Return a list of all saved session IDs.
Returns list of (id . (created-time last-activity))."
  (let ((dir (efrit-session-persist--ensure-directory))
        (sessions nil))
    (dolist (file (directory-files dir nil "\\.json$"))
      (let* ((session-id (file-name-sans-extension file))
             (file-path (expand-file-name file dir)))
        (condition-case nil
            (let* ((json-str (with-temp-buffer
                              (insert-file-contents file-path)
                              (buffer-string)))
                   (json-object-type 'alist)
                   (json-array-type 'list)
                   (json-key-type 'string)
                   (data (json-read-from-string json-str)))
              (push (cons session-id
                         (list
                          (cdr (assoc "created" data))
                          (cdr (assoc "last_activity" data))))
                    sessions))
          (error nil))))
    (reverse sessions)))

;;; Cleanup

(defun efrit-session-persist-cleanup-old ()
  "Delete session files older than retention period."
  (let ((cutoff-time (time-subtract (current-time)
                                     (days-to-time efrit-session-persist-retention-days)))
        (dir (efrit-session-persist--ensure-directory))
        (deleted-count 0))
    (dolist (file (directory-files dir nil "\\.json$"))
      (let ((file-path (expand-file-name file dir)))
        (when (time-less-p (nth 5 (file-attributes file-path)) cutoff-time)
          (delete-file file-path)
          (cl-incf deleted-count))))
    (when (> deleted-count 0)
      (efrit-log 'info "Cleaned up %d old session files" deleted-count))
    deleted-count))

(provide 'efrit-session-persist)

;;; efrit-session-persist.el ends here
