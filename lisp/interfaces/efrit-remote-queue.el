;;; efrit-remote-queue.el --- File-based remote queue for AI interaction -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Free Software Foundation, Inc.

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1") (filenotify "0.2"))
;; Keywords: tools, convenience, ai, queue
;; URL: https://github.com/stevey/efrit

;;; Commentary:
;; This provides a file-based remote queue system that allows AI systems
;; to interact with Efrit by writing JSON request files to a watched directory.
;; Efrit processes these requests and writes JSON response files.

;;; Code:

(require 'filenotify)
(require 'json)
(require 'efrit-tools)
(require 'efrit-config)

;; Conditional requires for efrit subsystems
(declare-function efrit-do "efrit-do")
(declare-function efrit-execute "efrit-executor")
(declare-function efrit-do-execute-tool-as-turn "efrit-do-dispatch" (session-id tool-name tool-input origin))
(declare-function efrit-tool-spec-get "efrit-tool-spec" (name))
(declare-function efrit-registered-tool-get "efrit-tool-registry" (name &optional root))
(declare-function efrit-tool-result-text "efrit-result-struct" (result))

;; Forward declarations for efrit-session functions
(declare-function efrit-session-active "efrit-session")
(declare-function efrit-session-id "efrit-session")
(declare-function efrit-session-command "efrit-session")
(declare-function efrit-session-status "efrit-session")
(declare-function efrit-session-start-time "efrit-session")
(declare-function efrit-session-continuation-count "efrit-session")
(declare-function efrit-session-work-log "efrit-session")
(declare-function efrit-session-last-tool-called "efrit-session")
(declare-function efrit-session-buffer-modifications "efrit-session")
(declare-function efrit-session-todo-status-changes "efrit-session")
(declare-function efrit-session-buffers-created "efrit-session")
(declare-function efrit-session-files-modified "efrit-session")
(declare-function efrit-session-execution-outputs "efrit-session")
(declare-function efrit-session-last-error "efrit-session")
(declare-function efrit-session-queue-length "efrit-session")

;; Forward declarations for efrit-progress functions
(declare-function efrit-progress-get-status "efrit-progress")

;; bound by the REPL loop around a turn's tool dispatch; a queue
;; request must not run under it (see `efrit-remote-queue--process-request')
(defvar efrit-repl-loop--tool-session)

;;; Customization

(defgroup efrit-remote-queue nil
  "File-based remote queue for AI interaction with Efrit."
  :group 'efrit
  :prefix "efrit-remote-queue-")

(defcustom efrit-remote-queue-directory nil
  "Root directory for the remote queue system.
If nil, uses the default location in the efrit data directory."
  :type '(choice (const :tag "Default location" nil)
                 (directory :tag "Custom directory"))
  :group 'efrit-remote-queue)

(defcustom efrit-remote-queue-max-file-size (* 1024 1024)
  "Maximum size in bytes for request/response files (1MB default)."
  :type 'integer
  :group 'efrit-remote-queue)

(defcustom efrit-remote-queue-timeout 30
  "Default timeout in seconds for request processing."
  :type 'integer
  :group 'efrit-remote-queue)

(defcustom efrit-remote-queue-cleanup-delay 300
  "Seconds to wait before cleaning up processed files (5 minutes default)."
  :type 'integer
  :group 'efrit-remote-queue)

(defcustom efrit-remote-queue-max-concurrent 10
  "Maximum number of concurrent requests to process."
  :type 'integer
  :group 'efrit-remote-queue)

(defcustom efrit-remote-queue-debug nil
  "Enable debug logging for queue operations."
  :type 'boolean
  :group 'efrit-remote-queue)

(defcustom efrit-remote-queue-auto-start nil
  "Whether to automatically start the remote queue when Emacs loads.
When non-nil, the queue system will be started automatically during
module initialization. When nil (default), manual start is required."
  :type 'boolean
  :group 'efrit-remote-queue)

;;; Internal variables

(defvar efrit-remote-queue--watcher nil
  "File watcher descriptor for the requests directory.")

(defvar efrit-remote-queue--active nil
  "Whether the queue system is currently active.")

(defvar efrit-remote-queue--processing (make-hash-table :test 'equal)
  "Hash table of currently processing requests.")

(defvar efrit-remote-queue--pending-timers (make-hash-table :test 'equal)
  "Hash table tracking pending timers for debouncing file events.
  Maps file-path -> timer object for deduplication.")

(defun efrit-remote-queue--fresh-stats ()
  "A new statistics alist.
Built with `list': the counters are changed in place, and a quoted
literal is one constant shared by every load of the file."
  (list (cons 'requests-processed 0)
        (cons 'requests-succeeded 0)
        (cons 'requests-failed 0)
        (cons 'total-processing-time 0.0)
        (cons 'started-at nil)))

(defvar efrit-remote-queue--stats (efrit-remote-queue--fresh-stats)
  "Statistics for queue operations.")

;;; Protocol constants

(defconst efrit-remote-queue-schema-version "1.0.0"
  "Current schema version for request/response protocol.
Must match EFRIT_SCHEMA_VERSION in mcp/src/types.ts.")

(defconst efrit-remote-queue-valid-statuses '("success" "error" "timeout")
  "Valid response status values.
Must match EfritResponseStatus in mcp/src/types.ts.")

(defconst efrit-remote-queue-valid-request-types '("command" "tool" "status")
  "Valid request type values.
Must match EfritRequestType in mcp/src/types.ts.  Until 0.34.0 the
third was `eval', a raw Elisp form; a remote client now calls a tool
of the catalog by name (`tool'), `eval_sexp' included, and gets the
same circuit breaker, consent and sandbox checks as the model does.")

;;; Directory management

(defun efrit-remote-queue--get-base-directory ()
  "Get the base queue directory, using default if not configured."
  (or efrit-remote-queue-directory 
      (efrit-config-queue-dir)))

(defun efrit-remote-queue--ensure-directories ()
  "Ensure all required queue directories exist, private to this user (0700).
Requests and responses carry tool results and file contents."
  (let ((queue-dir (efrit-remote-queue--get-base-directory)))
    (dolist (subdir '("requests" "responses" "processing" "archive"))
      (let ((dir (expand-file-name subdir queue-dir)))
        (unless (file-directory-p dir)
          (with-file-modes #o700 (make-directory dir t)))))))

(defun efrit-remote-queue--get-directory (type)
  "Get the full path for a queue directory of TYPE."
  (expand-file-name 
   type 
   (efrit-remote-queue--get-base-directory)))

;;; Request/Response file handling

(defun efrit-remote-queue--generate-id ()
  "Generate a unique request ID."
  (format "efrit_%d_%d" 
          (floor (float-time))
          (random 10000)))

(defun efrit-remote-queue--parse-request-file (file-path)
  "Parse a request file at FILE-PATH and return the request object."
  (when (and (file-readable-p file-path)
             (< (file-attribute-size (file-attributes file-path))
                efrit-remote-queue-max-file-size))
    (condition-case err
        (with-temp-buffer
          (insert-file-contents file-path)
          (let ((json-object-type 'hash-table)
                (json-array-type 'vector)
                (json-key-type 'string))
            (json-read-from-string (buffer-string))))
      (error
       (when efrit-remote-queue-debug
         (message "Error parsing request file %s: %s" file-path (error-message-string err)))
       nil))))

(defconst efrit-remote-queue-id-regexp "\\`[A-Za-z0-9_.-]+\\'"
  "What a request id may look like: it names the response file.")

(defun efrit-remote-queue--valid-id-p (id)
  "Non-nil when ID is a string that may name a response file."
  (and (stringp id) (string-match-p efrit-remote-queue-id-regexp id) t))

(defun efrit-remote-queue--response-id (request)
  "The id to answer REQUEST under: its own when it is well-formed, else \"unknown\"."
  (let ((id (and (hash-table-p request) (gethash "id" request))))
    (if (efrit-remote-queue--valid-id-p id) id "unknown")))

(defconst efrit-remote-queue-partial-suffix ".tmp"
  "What a queue file is called while it is being written.
Both sides write `NAME.json.tmp' in the queue directory and rename it
to `NAME.json' once it is whole, so the reader (the MCP client polling
for a response, this watcher for a request) never parses a half-written
file.  A name with this suffix is not a request or a response.")

(defun efrit-remote-queue--queue-file-p (filename)
  "Whether FILENAME (no directory) is a finished queue file: `*.json', not hidden, not partial."
  (and (string-match-p "\\.json\\'" filename)
       (not (string-prefix-p "." filename))))

(defun efrit-remote-queue--write-response-file (request-id response-data)
  "Write RESPONSE-DATA to a response file for REQUEST-ID; return the file's path.
Nil when nothing was written: the id is checked again here, and the
path must stay inside the responses directory, so a request cannot
name a file elsewhere (`expand-file-name' folds `..' away).  The
bytes go to the file's `efrit-remote-queue-partial-suffix' name first
and are renamed into place, so the client never reads a part of them."
  (let* ((responses (efrit-remote-queue--get-directory "responses"))
         (response-file (expand-file-name (format "resp_%s.json" request-id) responses))
         (partial-file (concat response-file efrit-remote-queue-partial-suffix))
         (json-encoding-pretty-print t))
    (cond
     ((not (and (efrit-remote-queue--valid-id-p request-id)
                (file-in-directory-p response-file responses)))
      (when efrit-remote-queue-debug
        (message "Refusing to write a response for id %S outside %s" request-id responses))
      nil)
     (t
      (condition-case err
          (progn
            (with-file-modes #o600
              (with-temp-file partial-file
                (insert (json-encode response-data))))
            (rename-file partial-file response-file t)
            response-file)
        (error
         (ignore-errors (delete-file partial-file))
         (when efrit-remote-queue-debug
           (message "Error writing response file %s: %s" response-file (error-message-string err)))
         nil))))))

(defun efrit-remote-queue--move-to-processing (file-path)
  "Move request file from requests to processing directory."
  (let* ((filename (file-name-nondirectory file-path))
           (processing-path (expand-file-name filename (efrit-remote-queue--get-directory "processing"))))
    (condition-case err
        (progn
          (rename-file file-path processing-path)
          processing-path)
      (error
       (when efrit-remote-queue-debug
         (message "Error moving file to processing: %s" (error-message-string err)))
       nil))))

(defun efrit-remote-queue--move-to-archive (file-path)
  "Move a processed file from processing to archive directory."
  (condition-case err
      (when (file-exists-p file-path)
        (let* ((filename (file-name-nondirectory file-path))
               (archive-path (expand-file-name filename (efrit-remote-queue--get-directory "archive"))))
          (rename-file file-path archive-path t)
          (when efrit-remote-queue-debug
            (message "Archived processed file: %s" filename))))
    (error
     (when efrit-remote-queue-debug
       (message "Error archiving file %s: %s" file-path (error-message-string err))))))

(defun efrit-remote-queue--cleanup-processed-file (file-path &optional delay)
  "Clean up a processed file after optional DELAY seconds.
Moves file to archive directory instead of deleting."
  (if delay
      (run-at-time delay nil #'efrit-remote-queue--cleanup-processed-file file-path)
    (efrit-remote-queue--move-to-archive file-path)))

(defun efrit-remote-queue--startup-cleanup ()
  "Clean up any stale files from previous sessions on startup."
  (let ((cleanup-count 0))
    (dolist (subdir '("processing" "requests" "responses"))
      (let ((dir (efrit-remote-queue--get-directory subdir)))
        (when (file-directory-p dir)
          ;; a partial file is a writer that died mid-way: as stale as any
          (dolist (file (directory-files dir t (concat "\\.json\\(?:" (regexp-quote efrit-remote-queue-partial-suffix) "\\)?\\'")))
            (when (file-regular-p file)
              ;; Clean up files older than cleanup delay
              (let* ((file-time (nth 5 (file-attributes file)))
                     (age (float-time (time-subtract (current-time) file-time))))
                (when (> age efrit-remote-queue-cleanup-delay)
                  (condition-case err
                      (progn
                        (delete-file file)
                        (cl-incf cleanup-count)
                        (when efrit-remote-queue-debug
                          (message "Cleaned up stale file: %s" file)))
                    (error
                     (when efrit-remote-queue-debug
                       (message "Error cleaning up stale file %s: %s" 
                               file (error-message-string err))))))))))))
    (when (and efrit-remote-queue-debug (> cleanup-count 0))
      (message "Startup cleanup: removed %d stale files" cleanup-count))))

;;; Request processing

(defun efrit-remote-queue--check-version-compatibility (version)
  "Check if VERSION is compatible with current schema version.
Currently enforces exact version match, but could be extended
to support semantic versioning compatibility rules."
  (string= version efrit-remote-queue-schema-version))

(defun efrit-remote-queue--validate-status (status)
  "Validate that STATUS is one of the allowed response status values.
Returns STATUS if valid, signals an error otherwise."
  (unless (member status efrit-remote-queue-valid-statuses)
    (error "Invalid response status: %s (must be one of: %s)"
           status
           (mapconcat 'identity efrit-remote-queue-valid-statuses ", ")))
  status)

(defun efrit-remote-queue--validate-request (request)
  "Validate a REQUEST object. Return (valid-p . error-message)."
  (cond
   ((not (hash-table-p request))
    (cons nil "Request is not a valid JSON object"))

   ((not (gethash "id" request))
    (cons nil "Request missing required 'id' field"))

   ((not (efrit-remote-queue--valid-id-p (gethash "id" request)))
    (cons nil "Request 'id' must be letters, digits, '_', '.' or '-' (it names the response file)"))

   ((not (gethash "version" request))
    (cons nil "Request missing required 'version' field"))

   ((not (efrit-remote-queue--check-version-compatibility (gethash "version" request)))
    (cons nil (format "Incompatible schema version: %s (expected %s)"
                      (gethash "version" request)
                      efrit-remote-queue-schema-version)))

   ((not (gethash "content" request))
    (cons nil "Request missing required 'content' field"))

   ((not (member (gethash "type" request) efrit-remote-queue-valid-request-types))
    (cons nil (format "Request 'type' must be one of: %s"
                      (mapconcat 'identity efrit-remote-queue-valid-request-types ", "))))

   (t (cons t nil))))

(defun efrit-remote-queue--create-response (request-id status &optional result error execution-time context)
  "Create a response hash table for REQUEST-ID.
STATUS must be one of the valid response status values.
Includes schema version for protocol compatibility."
  (let ((response (make-hash-table :test 'equal)))
    (puthash "id" request-id response)
    (puthash "version" efrit-remote-queue-schema-version response)
    (puthash "timestamp" (format-time-string "%Y-%m-%dT%H:%M:%SZ") response)
    (puthash "status" (efrit-remote-queue--validate-status status) response)
    (when result (puthash "result" result response))
    (when error (puthash "error" error response))
    (when execution-time (puthash "execution_time" execution-time response))
    (when context (puthash "context" context response))
    response))

(defun efrit-remote-queue--process-request (request _file-path)
  "Process a REQUEST from FILE-PATH and return response data."
  (let* ((request-id (gethash "id" request))
         (request-type (gethash "type" request))
         (content (gethash "content" request))
         (options (gethash "options" request))
         (timeout (or (and options (gethash "timeout" options)) efrit-remote-queue-timeout))
         (return-context (and options (gethash "return_context" options)))
         (start-time (float-time))
         response)
    
    (when efrit-remote-queue-debug
      (message "Processing %s request %s: %s" request-type request-id content))
    
    ;; Mark as processing
    (puthash request-id start-time efrit-remote-queue--processing)
    
    (condition-case err
        (let ((result
               ;; The timer that runs this may fire inside another
               ;; session's tool wait, where the REPL loop has its
               ;; session bound: the request would then be checked
               ;; against that session's grants and approval level.
               ;; A queue request has no session of its own.
               (let ((efrit-repl-loop--tool-session nil))
                 (with-timeout (timeout (error "Request timed out"))
                   (cond
                    ((string= request-type "command")
                     (efrit-remote-queue--execute-command content))


                    ((string= request-type "tool")
                     (efrit-remote-queue--execute-tool content))

                    ((string= request-type "status")
                     (efrit-remote-queue--execute-status content))

                    (t (error "Unknown request type: %s" request-type)))))))
          
          (let ((execution-time (- (float-time) start-time))
                (context (when return-context (efrit-tools-get-context))))
            
            (setq response (efrit-remote-queue--create-response 
                           request-id "success" result nil execution-time context))
            
            ;; Update stats
            (cl-incf (alist-get 'requests-succeeded efrit-remote-queue--stats))
            (cl-incf (alist-get 'total-processing-time efrit-remote-queue--stats) execution-time)))
      
      (error
       (let ((execution-time (- (float-time) start-time))
             (error-msg (error-message-string err)))
         (setq response (efrit-remote-queue--create-response 
                        request-id "error" nil error-msg execution-time))
         
         ;; Update stats
         (cl-incf (alist-get 'requests-failed efrit-remote-queue--stats))
         (cl-incf (alist-get 'total-processing-time efrit-remote-queue--stats) execution-time)
         
         (when efrit-remote-queue-debug
           (message "Error processing request %s: %s" request-id error-msg)))))
    
    ;; Clean up processing tracking
    (remhash request-id efrit-remote-queue--processing)
    (cl-incf (alist-get 'requests-processed efrit-remote-queue--stats))
    
    response))

;;; Request execution handlers

(defun efrit-remote-queue--execute-command (content)
  "Execute a command-type request with CONTENT.
Uses efrit-execute which has proper agentic continuation loop support.
Returns the result string."
  ;; Load efrit-executor for continuation loop support
  (require 'efrit-executor nil t)
  ;; Try efrit-execute first (has continuation loop), fall back to efrit-do
  (cond
   ((fboundp 'efrit-execute)
    (condition-case err
        (let ((original-show-results (and (boundp 'efrit-do-show-results)
                                          efrit-do-show-results)))
          ;; Don't show UI during remote execution
          (when (boundp 'efrit-do-show-results)
            (setq efrit-do-show-results nil))
          (unwind-protect
              ;; efrit-execute handles the continuation loop
              (let ((result (efrit-execute content)))
                (if (and result (not (string-empty-p result)))
                    result
                  "Command executed successfully"))
            ;; Restore original value if variable exists
            (when (boundp 'efrit-do-show-results)
              (setq efrit-do-show-results original-show-results))))
      (error
       (format "Command execution failed: %s" (error-message-string err)))))

   ((fboundp 'efrit-do)
    ;; Fallback to efrit-do (no continuation support)
    (condition-case err
        (let ((original-show-results (and (boundp 'efrit-do-show-results)
                                          efrit-do-show-results)))
          (when (boundp 'efrit-do-show-results)
            (setq efrit-do-show-results nil))
          (unwind-protect
              (let ((result (efrit-do content)))
                (if (and result (not (string-empty-p result)))
                    result
                  "Command executed successfully"))
            (when (boundp 'efrit-do-show-results)
              (setq efrit-do-show-results original-show-results))))
      (error
       (format "Command execution failed: %s" (error-message-string err)))))

   (t (error "Neither efrit-execute nor efrit-do available"))))

(defconst efrit-remote-queue-session-id "efrit-remote-queue"
  "The session the queue's tool calls run as.
One session for the channel: its per-turn state, breaker and tool
counters start afresh at every call (`efrit-do-execute-tool-as-turn'),
and a grant for the session is a grant to the queue's clients.")

(defun efrit-remote-queue--execute-tool (content)
  "Run one tool of the catalog for a `tool' request with CONTENT.
CONTENT is JSON text {\"name\": TOOL, \"input\": OBJECT}, the shape
of a tool call from the model.  The call is a turn of its own
\(`efrit-do-execute-tool-as-turn' under `efrit-remote-queue-session-id',
origin \"mcp\"): the circuit breaker, the consent prompt and the
sandbox treat it as they treat the model's, the transcript says who
called, and no state of an earlier call reaches it; the result is the
tool's text.  A name that is neither a built-in tool nor a registered
one is an error before anything runs."
  (require 'efrit-do-dispatch)
  (let* ((item (condition-case err
                   (json-parse-string content :object-type 'hash-table :null-object nil :false-object :json-false)
                 (error (error "tool request is not JSON {\"name\", \"input\"}: %s" (error-message-string err)))))
         (name (and (hash-table-p item) (gethash "name" item)))
         (input (and (hash-table-p item) (gethash "input" item))))
    (unless (stringp name)
      (error "tool request needs a \"name\" string"))
    (unless (or (efrit-tool-spec-get name) (efrit-registered-tool-get name))
      (error "unknown tool: %s" name))
    (unless (hash-table-p input)
      (setq input (make-hash-table :test 'equal)))
    (efrit-tool-result-text
     (efrit-do-execute-tool-as-turn efrit-remote-queue-session-id name input "mcp"))))

(defun efrit-remote-queue--execute-status (_content)
  "Execute a status query request.
CONTENT is ignored - status queries return current state.
Returns a JSON-encodable hash table with session and queue status."
  (require 'efrit-session)
  (require 'efrit-progress)
  (let ((result (make-hash-table :test 'equal)))
    ;; Queue status
    (puthash "queue_active" (if efrit-remote-queue--active t :json-false) result)
    (puthash "queue_stats"
             (let ((stats (make-hash-table :test 'equal)))
               (puthash "requests_processed" (alist-get 'requests-processed efrit-remote-queue--stats) stats)
               (puthash "requests_succeeded" (alist-get 'requests-succeeded efrit-remote-queue--stats) stats)
               (puthash "requests_failed" (alist-get 'requests-failed efrit-remote-queue--stats) stats)
               (puthash "processing_count" (hash-table-count efrit-remote-queue--processing) stats)
               stats)
             result)

    ;; Active session info
    (if-let* ((session (efrit-session-active)))
        (let ((session-info (make-hash-table :test 'equal)))
          (puthash "has_active_session" t result)
          (puthash "session_id" (efrit-session-id session) session-info)
          (puthash "command" (efrit-session-command session) session-info)
          (puthash "status" (symbol-name (efrit-session-status session)) session-info)
          (puthash "elapsed_seconds"
                   (float-time (time-since (efrit-session-start-time session)))
                   session-info)
          (puthash "continuation_count"
                   (or (efrit-session-continuation-count session) 0)
                   session-info)
          (puthash "work_log_entries"
                   (length (efrit-session-work-log session))
                   session-info)
          (puthash "last_tool"
                   (or (efrit-session-last-tool-called session) "none")
                   session-info)
          ;; Progress metrics
          (let ((progress (make-hash-table :test 'equal)))
            (puthash "buffer_modifications"
                     (or (efrit-session-buffer-modifications session) 0)
                     progress)
            (puthash "todo_status_changes"
                     (or (efrit-session-todo-status-changes session) 0)
                     progress)
            (puthash "buffers_created"
                     (or (efrit-session-buffers-created session) 0)
                     progress)
            (puthash "files_modified"
                     (or (efrit-session-files-modified session) 0)
                     progress)
            (puthash "execution_outputs"
                     (or (efrit-session-execution-outputs session) 0)
                     progress)
            (puthash "progress" progress session-info))
          (when (efrit-session-last-error session)
            (puthash "last_error" (efrit-session-last-error session) session-info))
          (puthash "session" session-info result))
      (puthash "has_active_session" :json-false result))

    ;; Command queue info
    (puthash "queued_commands" (efrit-session-queue-length) result)

    ;; Progress file info (for external tail -f)
    (when-let* ((progress-status (efrit-progress-get-status)))
      (when-let* ((progress-file (alist-get 'progress-file progress-status)))
        (puthash "progress_file" progress-file result)))

    ;; Return as JSON string for consistency with other handlers
    (json-encode result)))

;;; File monitoring and event handling

(defun efrit-remote-queue--on-file-event (event)
  "Handle file system EVENT in the requests directory.
Uses debouncing to prevent timer accumulation under heavy file I/O.
A client writes `req_ID.json.tmp' and renames it to `req_ID.json'
once whole: that arrives as a `renamed' event whose new name is the
request, while the `created' and `changed' events of the partial name
are not."
  (let* ((event-type (nth 1 event))
         (file-path (if (eq event-type 'renamed) (nth 3 event) (nth 2 event)))
         (filename (and (stringp file-path) (file-name-nondirectory file-path))))

    (when (and filename
               (member event-type '(created changed renamed))
               (efrit-remote-queue--queue-file-p filename))

      (when efrit-remote-queue-debug
        (message "Queue event: %s on %s" event-type filename))
      
      ;; Debounce: cancel any existing timer for this file and create a new one
      (let ((existing-timer (gethash file-path efrit-remote-queue--pending-timers)))
        (when existing-timer
          (cancel-timer existing-timer)
          (when efrit-remote-queue-debug
            (message "Queue: cancelled duplicate timer for %s" filename))))
      
      ;; Create new timer and track it
      (let ((timer (run-at-time 0.1 nil #'efrit-remote-queue--process-file file-path)))
        (puthash file-path timer efrit-remote-queue--pending-timers)))))

(defun efrit-remote-queue--process-file (file-path)
  "Process a single request FILE-PATH.
Removes the timer from tracking when processing begins."
  ;; Clean up the timer entry for this file (timer is now executing)
  (remhash file-path efrit-remote-queue--pending-timers)
  
  (when (and (file-exists-p file-path)
             (< (hash-table-count efrit-remote-queue--processing)
                efrit-remote-queue-max-concurrent))
    
    (let ((request (efrit-remote-queue--parse-request-file file-path)))
      (if request
          (let ((validation (efrit-remote-queue--validate-request request)))
            (if (car validation)
                ;; Valid request - process it
                (let ((processing-path (efrit-remote-queue--move-to-processing file-path)))
                  (when processing-path
                    (let ((response (efrit-remote-queue--process-request request processing-path)))
                      (when response
                        (efrit-remote-queue--write-response-file 
                         (gethash "id" request) response))
                      ;; Clean up processing file
                      (efrit-remote-queue--cleanup-processed-file 
                       processing-path efrit-remote-queue-cleanup-delay))))
              
              ;; Invalid request - write error response
              (let* ((request-id (efrit-remote-queue--response-id request))
                     (error-response (efrit-remote-queue--create-response
                                     request-id "error" nil (cdr validation))))
                (efrit-remote-queue--write-response-file request-id error-response)
                (efrit-remote-queue--cleanup-processed-file file-path 1))))
        
        ;; Failed to parse - clean up malformed file
        (efrit-remote-queue--cleanup-processed-file file-path 1)))))

;;; Public API

;;;###autoload
(defun efrit-remote-queue-start ()
  "Start the remote queue system."
  (interactive)
  (when efrit-remote-queue--active
    (user-error "Remote queue is already active"))
  
  (condition-case err
      (progn
        ;; Ensure directories exist
        (efrit-remote-queue--ensure-directories)
        
        ;; Clean up any stale files from previous sessions
        (efrit-remote-queue--startup-cleanup)
        
        ;; Set up file watcher
        (let ((requests-dir (efrit-remote-queue--get-directory "requests")))
          (setq efrit-remote-queue--watcher
                (file-notify-add-watch requests-dir
                                     '(change attribute-change)
                                     #'efrit-remote-queue--on-file-event)))
        
        ;; Mark as active and reset stats
        (setq efrit-remote-queue--active t)
        (setf (alist-get 'started-at efrit-remote-queue--stats) (current-time))
        
        (message "Efrit remote queue started - watching %s" 
                 (efrit-remote-queue--get-directory "requests")))
    
    (error
     (efrit-remote-queue-stop)
     (user-error "Failed to start remote queue: %s" (error-message-string err)))))

;;;###autoload
(defun efrit-remote-queue-stop ()
  "Stop the remote queue system."
  (interactive)
  (when efrit-remote-queue--watcher
    (file-notify-rm-watch efrit-remote-queue--watcher)
    (setq efrit-remote-queue--watcher nil))
  
  ;; Cancel all pending timers
  (maphash
   (lambda (_file-path timer)
     (when (timerp timer)
       (cancel-timer timer)))
   efrit-remote-queue--pending-timers)
  
  (setq efrit-remote-queue--active nil)
  (clrhash efrit-remote-queue--processing)
  (clrhash efrit-remote-queue--pending-timers)
  
  (message "Efrit remote queue stopped"))

;;;###autoload
(defun efrit-remote-queue-status ()
  "Show status of the remote queue system."
  (interactive)
  (if efrit-remote-queue--active
      (let* ((stats efrit-remote-queue--stats)
             (processed (alist-get 'requests-processed stats))
             (succeeded (alist-get 'requests-succeeded stats))
             (failed (alist-get 'requests-failed stats))
             (total-time (alist-get 'total-processing-time stats))
             (started-at (alist-get 'started-at stats))
             (uptime (if started-at (float-time (time-subtract (current-time) started-at)) 0))
             (avg-time (if (> processed 0) (/ total-time processed) 0))
             (processing-count (hash-table-count efrit-remote-queue--processing)))
        
        (message "Queue Status: %d processed (%d ok, %d failed), %d processing, %.1fs avg, %.0fs uptime"
                 processed succeeded failed processing-count avg-time uptime))
    (message "Remote queue is not active")))

;;;###autoload
(defun efrit-remote-queue-process (request-file)
  "Process a single REQUEST-FILE and return the response file path.
This is the main entry point for external AI systems to communicate with Efrit.
The response goes to `responses/resp_ID.json' under the queue
directory, as the watcher's do; the path returned is the file that
was written, or nil when none could be."
  (when (not (file-exists-p request-file))
    (error "Request file does not exist: %s" request-file))

  (let ((request (efrit-remote-queue--parse-request-file request-file)))
    (if request
        (let ((validation (efrit-remote-queue--validate-request request)))
          (if (car validation)
              ;; Valid request - process it
              (let ((response (efrit-remote-queue--process-request request request-file)))
                (when response
                  (efrit-remote-queue--write-response-file
                   (gethash "id" request) response)))
            ;; Invalid request
            (let* ((request-id (efrit-remote-queue--response-id request))
                   (error-response (efrit-remote-queue--create-response
                                   request-id "error" nil (cdr validation))))
              (efrit-remote-queue--write-response-file request-id error-response))))
      ;; Failed to parse
      (let ((error-response (efrit-remote-queue--create-response
                            "unknown" "error" nil "Failed to parse request file")))
        (efrit-remote-queue--write-response-file "unknown" error-response)))))

;;;###autoload
(defun efrit-remote-queue-reset ()
  "Reset queue statistics and clean up old files."
  (interactive)
  (when (y-or-n-p "Reset queue statistics and clean up files? ")
    ;; Reset stats
    (setq efrit-remote-queue--stats (efrit-remote-queue--fresh-stats))
    
    ;; Clean up directories
    (dolist (dir-type '("responses" "processing" "archive"))
      (let ((dir (efrit-remote-queue--get-directory dir-type)))
        (when (file-directory-p dir)
          (dolist (file (directory-files dir t "\\.json$"))
            (delete-file file)))))
    
    (message "Queue reset complete")))

;;; Auto-start

(when efrit-remote-queue-auto-start
  (efrit-remote-queue-start))

(provide 'efrit-remote-queue)
;;; efrit-remote-queue.el ends here
