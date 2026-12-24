;;; efrit-repl-session.el --- Persistent REPL session model -*- lexical-binding: t -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Version: 0.33.2
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Persistent REPL session model for efrit-agent.
;;
;; Unlike `efrit-session' which is designed for single-command execution,
;; `efrit-repl-session' persists across multiple user inputs, maintaining
;; full conversation context.
;;
;; Key differences from efrit-session:
;; - Never "completes" - transitions between idle/working states
;; - Conversation history accumulates across turns
;; - API messages grow with each interaction (full context to Claude)
;; - Designed for the REPL interaction model
;;
;; Usage:
;;   (efrit-repl-session-create)          ; Create new session
;;   (efrit-repl-session-continue sess input) ; Add user input, continue
;;   (efrit-repl-session-pause sess)      ; Pause gracefully
;;   (efrit-repl-session-reset sess)      ; Clear conversation, start fresh

;;; Code:

(require 'cl-lib)
(require 'efrit-log)
(require 'efrit-common)
(require 'efrit-budget)
(require 'efrit-usage)
(require 'efrit-events)
(require 'efrit-chat-response)   ; efrit-content-replayable-messages

;;; Customization

(defgroup efrit-repl nil
  "REPL session management for Efrit."
  :group 'efrit
  :prefix "efrit-repl-")

(defcustom efrit-repl-max-history 100
  "Maximum number of conversation turns to retain.
Older turns are compressed/summarized when this limit is exceeded."
  :type 'integer
  :group 'efrit-repl)

(defcustom efrit-repl-context-budget nil
  "Most input tokens one request may carry, or nil for the model's window.
The size of a request is the input count that a response reported,
corrected by an estimate from characters for what changed after it.
When the size is over this budget the oldest tool results are
elided, then the oldest user messages, down to
`efrit-repl-context-compress-to' of that size.  Assistant
messages stay.  nil means `efrit-usage-window' less
`efrit-repl-context-headroom'."
  :type '(choice (const :tag "From efrit-usage-context-window" nil) integer)
  :group 'efrit-repl)

(defcustom efrit-repl-context-headroom 0.15
  "Fraction of the context window that the context guard keeps free.
The answer needs room, and the messages added after the last measured
request are counted by an estimate that can be low."
  :type 'number
  :group 'efrit-repl)

(defcustom efrit-repl-context-compress-to 0.5
  "Fraction of its message text that a request over the context budget keeps.
A request that is over the budget (`efrit-repl-session-context-budget')
loses old tool results, then old user messages, until the text of its
messages is this fraction of its size.  The system prompt and the
tools are in every request and are not part of the fraction, so the
whole request shrinks by less.  Assistant messages and the last
message stay, so the result can be larger.

The default of 0.5 gives a long session room for many requests before
the next elision.  Each elision changes the start of the history, and
the prompt cache of the API holds only an unchanged start, so an
elision before every request also loses the cache every time.  nil
elides only until the request fits the budget."
  :type '(choice (const :tag "Only until the request fits" nil) number)
  :group 'efrit-repl)

(defcustom efrit-repl-steering-frame
  "INSTRUCTION FROM THE USER, sent while you were working. It takes priority over the original request and over the tool results above: follow it from your very next step on, and honor it in your final message. The instruction: "
  "Text put before what the user typed to steer a running turn.
It arrives in the same message as the tool results, which models
weight low; a plain \"the user says\" was ignored three runs out of
three (2026-09-25), hence the emphasis."
  :type 'string
  :group 'efrit-repl)

(defcustom efrit-repl-image-tokens 1600
  "Tokens the context guard counts for one image in the history.
The guard estimates tokens from characters, and the base64 data of an
image is many times longer than what the image costs.  Counted by the
length of its data, a screenshot of 240 kB is about 90 thousand tokens
to the guard, which then elides older tool results to make room.

The default is an estimate and was not measured.  The count of a real
request is in the usage of its response.  Raise the value when
requests with images fail because the context is too long; lower it
when the guard elides history too early."
  :type 'integer
  :group 'efrit-repl)

(defconst efrit-repl-elided-marker "[elided: %s, %d characters, to fit the context window]"
  "Text that replaces a message body the context guard removed.")

;;; REPL Session Data Structure

(cl-defstruct efrit-repl-session
  "Persistent REPL session for multi-turn conversation.

Unlike `efrit-session' which completes after one command, this
session persists and accumulates conversation context."
  ;; Identity
  (id (efrit-repl-session--generate-id))  ; Unique session ID
  (created-at (current-time))             ; Session creation time
  (last-activity (current-time))          ; For auto-save triggers

  ;; Session state (never 'complete - use 'idle instead)
  (status 'idle)                          ; idle/working/paused/waiting

  ;; Buffer association
  buffer                                  ; Associated agent buffer

  ;; Conversation history (human-readable format)
  ;; Each entry: (:role user|assistant :content "..." :timestamp time)
  (conversation nil)

  ;; API messages (Claude format for continuations)
  ;; Grows with each turn - contains full history for context
  ;; Format: list of ((role . "user"|"assistant") (content . ...))
  (api-messages nil)

  ;; Token budget tracking
  (budget (efrit-budget-create))

  ;; Current turn tracking (reset each turn)
  (current-turn-tools nil)                ; Tools used this turn
  (current-turn-start nil)                ; When current turn started

  ;; Metadata
  (project-root nil)                      ; Associated project
  (title nil)                             ; Optional session title

  ;; Pending input handling
  (pending-question nil)                  ; Question waiting for answer

  ;; Interrupt control
  (interrupt-requested nil)               ; Signal graceful pause

  ;; Added 2026-09-25 -- new slots go at the end, see the upgrade
  ;; section below
  (queue nil)                             ; Inputs to send after this turn, oldest first
  (steering nil)                          ; Texts to inject before the next request, oldest first
  ;; Added 2026-09-27
  (turn-waiting-mark 0)                   ; `efrit-user-waiting-seconds' when the turn began
  ;; Added 2026-10-14: small persisted facts about where the session
  ;; lives: :worktree (a checkout efrit made for it), :branch, :folder
  ;; (a logical group in the dashboard)
  (meta nil)
  ;; What the context guard needs to count a request as the API does
  ;; (see "Context guard" below)
  (request-estimate nil)                  ; The guard's estimate, in tokens, of the request sent last
  (context-offset nil))                   ; Input tokens the API reported for a request, less that estimate

;;; Session ID Generation

(defvar efrit-repl-session--counter 0
  "Counter for generating unique session IDs within an Emacs session.")

(defun efrit-repl-session--generate-id ()
  "Generate a unique session ID."
  (format "repl-%s-%04d"
          (format-time-string "%Y%m%d-%H%M%S")
          (cl-incf efrit-repl-session--counter)))

;;; Session Registry

(defvar efrit-repl-session--registry (make-hash-table :test 'equal)
  "Hash table of all REPL sessions by ID.")

(defvar efrit-repl-session--active nil
  "The currently active REPL session (if any).")

;;; Upgrading a session from an older struct definition
;;
;; `efrit-reload' loads this file again while sessions exist.  A
;; `cl-defstruct' instance is a record whose slots are indexed by
;; position; an instance made before a slot was added is shorter than
;; the new accessors expect and the first new accessor signals
;; args-out-of-range (2026-09-26: `queue' and `steering' added, and
;; `efrit-repl-session-should-interrupt-p' broke every turn until the
;; buffer was recreated).  Records are fixed-size, so an old instance
;; cannot grow: `efrit-repl-session-upgrade' builds a fresh one with
;; the old values copied BY SLOT NAME (positions differ between the
;; layouts) and re-points the registry at it; `efrit-reload' then
;; swaps the agent buffers' references.  Add new slots at the END of
;; the struct and list every historical layout here.

(defconst efrit-repl-session--layouts
  '((14 id created-at last-activity status buffer conversation api-messages budget
        current-turn-tools current-turn-start project-root title pending-question
        interrupt-requested)
    (16 id created-at last-activity status buffer conversation api-messages budget
        current-turn-tools current-turn-start project-root title pending-question
        interrupt-requested queue steering)
    (17 id created-at last-activity status buffer conversation api-messages budget
        current-turn-tools current-turn-start project-root title pending-question
        interrupt-requested queue steering turn-waiting-mark)
    (18 id created-at last-activity status buffer conversation api-messages budget
        current-turn-tools current-turn-start project-root title pending-question
        interrupt-requested queue steering turn-waiting-mark meta))
  "Slot names of earlier `efrit-repl-session' definitions, by slot count.
The current definition is read from `cl-struct-slot-info'.")

(defun efrit-repl-session--slot-names (record)
  "The slot names of RECORD's layout, current or historical, or nil."
  (let ((n (1- (length record))))
    (if (= n (length (cdr (cl-struct-slot-info 'efrit-repl-session))))
        (mapcar #'car (cdr (cl-struct-slot-info 'efrit-repl-session)))
      (cdr (assq n efrit-repl-session--layouts)))))

(defun efrit-repl-session-upgrade (session)
  "A fresh `efrit-repl-session' with SESSION's values, when SESSION is an old record.
Returns nil when SESSION already has the current layout (or is not a
record this file knows).  The fresh session replaces the old one in
the registry and as the active session."
  (let ((current (mapcar #'car (cdr (cl-struct-slot-info 'efrit-repl-session)))))
    (when (and (recordp session)
               (eq (type-of session) 'efrit-repl-session)
               (/= (1- (length session)) (length current)))
      (let ((old-names (efrit-repl-session--slot-names session)))
        (unless old-names
          (error "efrit-repl-session: no known layout with %d slots" (1- (length session))))
        (let ((fresh (make-efrit-repl-session)))
          (cl-loop for name in old-names
                   for i from 1
                   for j = (cl-position name current)
                   when j do (aset fresh (1+ j) (aref session i)))
          ;; No loop survives a reload (`efrit-repl-loop--active' is a
          ;; fresh table), so a `working' status would never be
          ;; cleared and every later submit would be refused as busy
          (when (eq (efrit-repl-session-status fresh) 'working)
            (setf (efrit-repl-session-status fresh) 'idle)
            (efrit-log 'warn "REPL session %s: was working across the reload; now idle"
                       (efrit-repl-session-id fresh)))
          (puthash (efrit-repl-session-id fresh) fresh efrit-repl-session--registry)
          (when (eq efrit-repl-session--active session)
            (setq efrit-repl-session--active fresh))
          (efrit-log 'info "REPL session %s: upgraded from %d to %d slots"
                     (efrit-repl-session-id fresh) (length old-names) (length current))
          fresh)))))

(defun efrit-repl-session-upgrade-all ()
  "Upgrade every registered session whose record predates the current definition.
Returns an alist (OLD . NEW) of the sessions that were rebuilt, so
holders of the old object (the agent buffer's local variable) can swap."
  (let (swapped)
    (maphash (lambda (_id session)
               (when-let* ((fresh (efrit-repl-session-upgrade session)))
                 (push (cons session fresh) swapped)))
             efrit-repl-session--registry)
    swapped))

;;; Session Lifecycle

(defun efrit-repl-session-create (&optional project-root)
  "Create a new REPL session.
Optional PROJECT-ROOT associates the session with a project."
  (let ((session (make-efrit-repl-session
                  :project-root (or project-root default-directory))))
    (puthash (efrit-repl-session-id session) session efrit-repl-session--registry)
    (efrit-log 'info "Created REPL session %s" (efrit-repl-session-id session))
    session))

(defun efrit-repl-session-meta-get (session key)
  "SESSION's meta fact KEY (:worktree, :branch, :folder), or nil."
  (plist-get (efrit-repl-session-meta session) key))

(defun efrit-repl-session-meta-put (session key value)
  "Set SESSION's meta fact KEY to VALUE (nil removes it)."
  (let ((meta (copy-sequence (efrit-repl-session-meta session))))
    (setq meta (if value (plist-put meta key value)
                 (let ((out nil))
                   (while meta
                     (unless (eq (car meta) key) (setq out (append out (list (car meta) (cadr meta)))))
                     (setq meta (cddr meta)))
                   out)))
    (setf (efrit-repl-session-meta session) meta)
    value))

(defun efrit-repl-session-get (id)
  "Get REPL session by ID, or nil if not found."
  (gethash id efrit-repl-session--registry))

(defun efrit-repl-session-active ()
  "Return the currently active REPL session, or nil."
  efrit-repl-session--active)

(defun efrit-repl-session-set-active (session)
  "Set SESSION as the active REPL session."
  (setq efrit-repl-session--active session)
  (when session
    (efrit-log 'debug "Active REPL session: %s" (efrit-repl-session-id session))))

;;; Conversation Management

(defun efrit-repl-session-add-user-message (session content &optional api-content)
  "Add a user message to SESSION's conversation.
CONTENT is what the user typed and is stored in the human-readable
conversation.  API-CONTENT, when non-nil, is what is actually sent to
Claude in its place -- typically CONTENT with an editor-context block
prepended (see `efrit-context-wrap-user-input')."
  (when (and session content (not (string-empty-p content)))
    (let ((timestamp (current-time))
          (api-content (or api-content content)))
      ;; Update human-readable conversation
      (setf (efrit-repl-session-conversation session)
            (append (efrit-repl-session-conversation session)
                    (list (list :role 'user
                                :content content
                                :timestamp timestamp))))
      ;; Update API messages (what gets sent to Claude)
      (setf (efrit-repl-session-api-messages session)
            (append (efrit-repl-session-api-messages session)
                    (list `((role . "user")
                            (content . ,api-content)))))
      ;; Track tokens
      (efrit-budget-record-usage (efrit-repl-session-budget session)
                                 'user-message
                                 (efrit-budget-estimate-tokens
                                  (if (stringp api-content) api-content
                                    (efrit-content-text api-content))))
      ;; Update activity timestamp
      (setf (efrit-repl-session-last-activity session) timestamp)
      (efrit-log 'debug "REPL session %s: added user message (%d chars)"
                 (efrit-repl-session-id session)
                 (length content)))))

(defun efrit-repl-session-last-user-text (session)
  "The API text of SESSION's latest user message that is not a tool-results message, or nil.
What the sandbox reads for the paths and hosts the user named, when a
turn is taken up again without a new message (efrit-deferred)."
  (cl-loop for m in (reverse (efrit-repl-session-api-messages session))
           when (and (equal (efrit-content-block-get m "role") "user")
                     (not (efrit-repl-session-tool-result-message-p m)))
           return (let ((content (efrit-content-block-get m "content")))
                    (if (stringp content) content (efrit-content-text content)))))

(defun efrit-repl-session-add-assistant-message (session content)
  "Add an assistant message to SESSION's conversation.
CONTENT can be a string or a list of content blocks."
  (when (and session content)
    (let ((timestamp (current-time)))
      ;; Update human-readable conversation
      (setf (efrit-repl-session-conversation session)
            (append (efrit-repl-session-conversation session)
                    (list (list :role 'assistant
                                :content content
                                :timestamp timestamp))))
      ;; Update API messages
      (setf (efrit-repl-session-api-messages session)
            (append (efrit-repl-session-api-messages session)
                    (list `((role . "assistant")
                            (content . ,content)))))
      ;; Update activity timestamp
      (setf (efrit-repl-session-last-activity session) timestamp)
      (efrit-log 'debug "REPL session %s: added assistant message"
                 (efrit-repl-session-id session)))))

(defun efrit-repl-session-add-tool-result (session tool-use-id result &optional is-error)
  "Add a tool result to SESSION's API messages.
TOOL-USE-ID is the ID from the tool_use block.
RESULT is the tool output string.
IS-ERROR indicates if this is an error result."
  (when session
    ;; Tool results are added as user messages with tool_result content
    (let ((tool-result `((type . "tool_result")
                         (tool_use_id . ,tool-use-id)
                         (content . ,result))))
      (when is-error
        (setf (alist-get 'is_error tool-result) t))
      (setf (efrit-repl-session-api-messages session)
            (append (efrit-repl-session-api-messages session)
                    (list `((role . "user")
                            (content . ,(vector tool-result))))))
      (setf (efrit-repl-session-last-activity session) (current-time)))))

(defconst efrit-repl-session-orphan-tool-result
  "Error: interrupted. Emacs stopped (or the turn died) while this call ran, before its result was recorded; it may have had effects. Do not assume it ran, and do not assume it did not: check the state it would have changed before repeating it."
  "The tool_result written for a tool_use that never got one.
\"Treat it as not run\" was the old wording; a write or a shell line
that was half done then got done twice (superchat's crash recovery
says \"it may have had effects\", 0.33.0).")

(defun efrit-repl-session--content-blocks (message)
  "The content blocks of API MESSAGE as a list, or nil for a string."
  (let ((c (alist-get 'content message)))
    (cond ((vectorp c) (append c nil))
          ((and (listp c) (not (stringp c))) c))))

(defun efrit-repl-session-repair-thinking-blocks (session)
  "Drop from SESSION's API history the thinking blocks the API refuses on replay.
A thinking block with no text or no signature fails the whole request
\(\"each thinking block must contain thinking\"), and every request after
it: 37 in a row on the first drive against the direct API, 2026-12-10,
after the model returned an empty one.  The stream drops such blocks
as they arrive (0.35.12); this covers histories made before that and
sessions reloaded from disk.  An assistant message left with nothing
is dropped too.  Returns the number of blocks dropped."
  (when session
    (pcase-let ((`(,messages . ,dropped)
                 (efrit-content-replayable-messages (efrit-repl-session-api-messages session))))
      (when (> dropped 0)
        (setf (efrit-repl-session-api-messages session) messages)
        (efrit-log 'info "REPL session %s: dropped %d thinking block(s) without text or signature from the history"
                   (efrit-repl-session-id session) dropped))
      dropped)))

(defun efrit-repl-session-repair-tool-results (session)
  "Give every tool_use in SESSION's API history a tool_result right after it.
The API rejects the whole conversation when an assistant message's
tool_use ids are not all answered by tool_result blocks in the very
next message, and equally when a tool_result sits anywhere else.  A
turn that died between the tool call and its result left the first
shape, and the next user input then landed right after the tool_use,
so every later request failed (2026-10-22).  The missing results go
into the message that directly follows the tool_use when that message
is tool results already; otherwise a new tool_result message is put
between the two.  Stray tool_results whose tool_use is not in the
message before them are dropped.  Each orphan gets
`efrit-repl-session-orphan-tool-result', which says the call may have
had effects; a `note' names the tools so the user knows what to check
\(0.33.0).  Returns the number of edits."
  (when session
    (let ((msgs (efrit-repl-session-api-messages session))
          (out nil) (edits 0) (prev-uses nil) (prev-names nil) (orphans nil))
      (cl-flet ((orphan (ids)
                  (dolist (id ids)
                    (push (or (cdr (assoc id prev-names)) "a tool") orphans))
                  (mapcar #'efrit-repl-session--orphan-result ids)))
        (while msgs
          (let* ((m (car msgs))
                 (role (alist-get 'role m))
                 (blocks (efrit-repl-session--content-blocks m))
                 (use-blocks (and (equal role "assistant")
                                  (cl-remove-if-not
                                   (lambda (b) (equal (efrit-content-block-get b "type") "tool_use"))
                                   blocks)))
                 (uses (mapcar (lambda (b) (efrit-content-block-get b "id")) use-blocks))
                 (names (mapcar (lambda (b) (cons (efrit-content-block-get b "id")
                                                  (efrit-content-block-get b "name")))
                                use-blocks))
                 (results (and (equal role "user")
                               (cl-loop for b in blocks
                                        when (equal (efrit-content-block-get b "type") "tool_result")
                                        collect b))))
            (cond
             ;; a user message of tool results: must answer prev-uses, all of them, nothing else
             (results
              (let* ((keep (cl-remove-if-not
                            (lambda (b) (member (efrit-content-block-get b "tool_use_id") prev-uses))
                            results))
                     (have (mapcar (lambda (b) (efrit-content-block-get b "tool_use_id")) keep))
                     (missing (cl-remove-if (lambda (id) (member id have)) prev-uses))
                     (others (cl-remove-if (lambda (b) (equal (efrit-content-block-get b "type") "tool_result"))
                                           blocks)))
                (let ((content (append keep (orphan missing) others)))
                  (when (or missing (< (length keep) (length results)))
                    (cl-incf edits)
                    (setq m (and content `((role . "user") (content . ,(vconcat content))))))
                  ;; a message of nothing but stray results vanishes
                  (when m (push m out)))
                (setq prev-uses nil prev-names nil)))
             ;; anything else right after a tool_use message: answer first
             (prev-uses
              (cl-incf edits)
              (push `((role . "user") (content . ,(vconcat (orphan prev-uses)))) out)
              (push m out)
              (setq prev-uses uses prev-names names))
             (t
              (push m out)
              (setq prev-uses uses prev-names names))))
          (setq msgs (cdr msgs)))
        ;; a tool_use at the very end
        (when prev-uses
          (cl-incf edits)
          (push `((role . "user") (content . ,(vconcat (orphan prev-uses)))) out)))
      (when (> edits 0)
        (efrit-log 'warn "REPL session %s: tool_use/tool_result pairing repaired (%d edit(s))"
                   (efrit-repl-session-id session) edits)
        (setf (efrit-repl-session-api-messages session) (nreverse out))
        (when orphans
          (efrit-publish 'note
                         `((:session-id . ,(efrit-repl-session-id session))
                           (:kind . interrupted) (:face . warning)
                           (:text . ,(format "⏹ %d tool call%s never got a result (%s); the model is told each may have had effects"
                                             (length orphans) (if (cdr orphans) "s" "")
                                             (mapconcat #'identity (delete-dups (reverse orphans)) ", ")))))))
      edits)))

(defun efrit-repl-session--orphan-result (id)
  `((type . "tool_result") (tool_use_id . ,id)
    (content . ,efrit-repl-session-orphan-tool-result) (is_error . t)))

(defun efrit-repl-session-rewrite-tool-result (session tool-use-id text &optional error-p)
  "Replace TOOL-USE-ID's tool_result in SESSION's history with TEXT, an error when ERROR-P.
Returns non-nil when it was found.  After a deferred permission
\(efrit-deferred) the call's result, which said it waits, becomes
what the call did when run again, or the user's denial.  The result
id the old text carried (`#12 ') is kept in front of TEXT when TEXT
has none, so ids stay unique in the history."
  (let ((found nil))
    (setf (efrit-repl-session-api-messages session)
          (mapcar
           (lambda (m)
             (if (not (efrit-repl-session-tool-result-message-p m))
                 m
               (let* ((content (efrit-content-block-get m "content"))
                      (blocks (mapcar
                               (lambda (b)
                                 (if (and (equal (efrit-content-block-get b "type") "tool_result")
                                          (equal (efrit-content-block-get b "tool_use_id") tool-use-id))
                                     (let* ((old (efrit-content-block-get b "content"))
                                            (new (efrit-repl-session--keep-result-id old text)))
                                       (setq found t)
                                       (if (hash-table-p b)
                                           (let ((copy (copy-hash-table b)))
                                             (puthash "content" new copy)
                                             (if error-p (puthash "is_error" t copy) (remhash "is_error" copy))
                                             copy)
                                         `((type . "tool_result") (tool_use_id . ,tool-use-id)
                                           (content . ,new) ,@(when error-p '((is_error . t))))))
                                   b))
                               (append content nil))))
                 (if (vectorp content)
                     (let ((copy (copy-alist m)))
                       (setf (alist-get 'content copy) (vconcat blocks))
                       copy)
                   m))))
           (efrit-repl-session-api-messages session)))
    found))

(defun efrit-repl-session--keep-result-id (old new)
  "NEW with OLD's leading result id (`#12 ') in front, when OLD has one and NEW does not."
  (if (and (stringp old) (stringp new)
           (string-match "\\`#[0-9]+ " old)
           (not (string-match-p "\\`#[0-9]+ " new)))
      (concat (match-string 0 old) new)
    new))

(defun efrit-repl-session-get-api-messages (session)
  "Get API messages from SESSION for sending to Claude.
Returns the most recent messages, limited by `efrit-repl-max-history'
turns (`efrit-repl-session--sent-messages') and by
`efrit-repl-context-budget' tokens (see
`efrit-repl-session-fit-context').  Thinking blocks the API would
refuse are dropped first (`efrit-repl-session-repair-thinking-blocks'),
then dangling tool_use blocks are answered
\(`efrit-repl-session-repair-tool-results')."
  (when session
    (efrit-repl-session-repair-thinking-blocks session)
    (efrit-repl-session-repair-tool-results session)
    (efrit-repl-session-fit-context session)
    (efrit-repl-session--sent-messages session)))

(defun efrit-repl-session--sent-messages (session)
  "The messages of SESSION that a request carries.
Those are the newest messages, from a turn boundary on: two messages
for each of `efrit-repl-max-history' turns at most.  The result
shares its cells with the stored history, so a change to a cell
changes the history."
  (let ((all-messages (efrit-repl-session-api-messages session))
        (max-messages (* 2 efrit-repl-max-history)))
    (if (<= (length all-messages) max-messages)
        all-messages
      (nthcdr (efrit-repl-session--turn-start all-messages
                                              (- (length all-messages) max-messages))
              all-messages))))

(defun efrit-repl-session--turn-start (messages at)
  "Index of the turn boundary in MESSAGES at or before index AT.
That is the latest user message up to AT that is not a tool-results
message; 0 when there is none.  A cut at a plain message count lands
anywhere in a turn, and the API wants the first message from the
user and every tool_result right after its tool_use."
  (let ((index 0) (start 0))
    (dolist (m messages)
      (when (and (<= index at)
                 (equal (efrit-content-block-get m "role") "user")
                 (not (efrit-repl-session-tool-result-message-p m)))
        (setq start index))
      (cl-incf index))
    start))

;;; History marks: a caller can run turns and then drop them again

(defun efrit-repl-session-history-mark (session)
  "A mark for the current end of SESSION's API history.
`efrit-repl-session-rewind' takes the history back to it.  A package
that runs several turns over separate data (a batch of mail each) and
wants each turn to start from the same point uses this, so the model
does not read every earlier batch again."
  (length (efrit-repl-session-api-messages session)))

(defun efrit-repl-session-rewind (session mark)
  "Drop the API messages SESSION accumulated after MARK.
The human-readable conversation is kept: the user saw those turns.
Returns the number of messages dropped."
  (let* ((messages (efrit-repl-session-api-messages session))
         (dropped (max 0 (- (length messages) mark))))
    (when (> dropped 0)
      (setf (efrit-repl-session-api-messages session) (seq-take messages mark))
      (efrit-log 'debug "REPL session %s: rewound %d API messages to mark %d"
                 (efrit-repl-session-id session) dropped mark))
    dropped))

(defun efrit-repl-session-tool-result-message-p (message)
  "Non-nil when MESSAGE is a user message carrying tool_result blocks.
The API represents tool results as `user' messages; a human's input
is a string or text blocks."
  (and (equal (efrit-content-block-get message "role") "user")
       (let ((content (efrit-content-block-get message "content")))
         (and (or (vectorp content) (and (listp content) content (not (stringp content))))
              (cl-some (lambda (b) (equal (efrit-content-block-get b "type") "tool_result"))
                       (append content nil))))))

(defun efrit-repl-session-turn-text (session mark)
  "Everything the assistant said in SESSION after history MARK, joined.
Each assistant message with text contributes, in order, separated by a
blank line; tool-use messages between them are skipped.  nil when
none has text.  `efrit-repl-session-last-answer' keeps only the newest
message, which lost a batch analysis when the model followed it with
tool calls and a one-line sign-off (2026-10-26)."
  (let ((texts nil))
    (dolist (msg (nthcdr (or mark 0) (efrit-repl-session-api-messages session)))
      (when (equal (efrit-content-block-get msg "role") "assistant")
        (let ((text (string-trim
                     (efrit-content-text
                      (efrit-content-block-get msg "content")))))
          (unless (string-empty-p text)
            (push text texts)))))
    (and texts (mapconcat #'identity (nreverse texts) "\n\n"))))

(defun efrit-repl-session-last-answer (session &optional mark)
  "The text of the assistant's most recent message in SESSION, or nil.
With MARK, only messages after that history mark count, so a caller
gets the answer of the turns it started and never an older one."
  (let ((messages (nthcdr (or mark 0) (efrit-repl-session-api-messages session)))
        (answer nil))
    (dolist (msg messages)
      (when (equal (efrit-content-block-get msg "role") "assistant")
        (let ((text (efrit-content-text
                     (efrit-content-block-get msg "content"))))
          (unless (string-empty-p text)
            (setq answer text)))))
    answer))

;;; Context guard: keep the history under the model's window

(defun efrit-repl-session--message-chars (msg)
  "Characters of MSG's content, tool inputs and results included."
  (let ((content (efrit-content-block-get msg "content")))
    (cond ((stringp content) (length content))
          ((or (vectorp content) (listp content))
           (let ((n 0))
             (dolist (block (append content nil))
               (cl-incf n (efrit-repl-session--block-chars block)))
             n))
          (t 0))))

(defun efrit-repl-session--block-chars (block)
  "Characters of one content BLOCK, as the context guard counts them.
An image counts as `efrit-repl-image-tokens' tokens, not as the
length of its base64 data.  A tool_result whose content is a list of
blocks counts as the sum of those blocks."
  (pcase (efrit-content-block-get block "type")
    ("text" (length (or (efrit-content-block-get block "text") "")))
    ("image" (ceiling (* efrit-repl-image-tokens efrit-budget--chars-per-token)))
    ("tool_result"
     (let ((c (efrit-content-block-get block "content")))
       (cond ((stringp c) (length c))
             ((or (vectorp c) (consp c))
              (cl-loop for inner in (append c nil)
                       sum (efrit-repl-session--block-chars inner)))
             (t 0))))
    ("tool_use" (length (format "%S" (efrit-content-block-get block "input"))))
    (_ (length (format "%S" block)))))

(defun efrit-repl-session--window-budget (window)
  "Tokens of WINDOW that a request may fill: WINDOW less `efrit-repl-context-headroom'."
  (floor (* window (- 1 efrit-repl-context-headroom))))

(defun efrit-repl-session-context-budget ()
  "Tokens one request may carry.
`efrit-repl-context-budget', or the model's window less the headroom."
  (or efrit-repl-context-budget
      (efrit-repl-session--window-budget (efrit-usage-window))))

(defun efrit-repl-session--chars (messages)
  "Characters of MESSAGES, as the context guard counts them."
  (cl-loop for msg in messages sum (efrit-repl-session--message-chars msg)))

(defun efrit-repl-session--estimate-tokens (chars)
  "Estimated tokens of message text that is CHARS characters long."
  (ceiling (/ chars efrit-budget--chars-per-token)))

(defun efrit-repl-session--tokens (session chars)
  "Tokens of a request of SESSION whose messages hold CHARS characters.
The estimate from CHARS, plus the session's `context-offset': the input
count that the API reported for a request, less the estimate of that
request.  The offset holds the system prompt, the tools, and the
tokens that the estimate missed in the messages.  The estimate alone
is low for text with many tokens per character, such as tool results.
A negative offset counts as 0, so the result is never below the
estimate: a gateway that reports only a part of the input must not
switch the guard off."
  (+ (efrit-repl-session--estimate-tokens chars)
     (max 0 (or (efrit-repl-session-context-offset session) 0))))

(defun efrit-repl-session-forget-context-count (session)
  "Drop what the API counted for SESSION's requests.
For a caller that replaces the history: the count belongs to the
history that it measured."
  (setf (efrit-repl-session-request-estimate session) nil
        (efrit-repl-session-context-offset session) nil))

(defun efrit-repl-session--on-api-response (event)
  "Subscriber: keep what the API counted for the request that EVENT answers.
The difference between that count and the guard's estimate of the same
request becomes the session's `context-offset'.  An event relayed from
another Emacs (`:remote') belongs to a session of that Emacs."
  (when-let* ((session (and (not (alist-get :remote event))
                            (efrit-repl-session-get (alist-get :session-id event))))
              (estimate (efrit-repl-session-request-estimate session))
              (reported (efrit-usage-input-total (alist-get :usage event))))
    ;; a response with no usage reports 0, which is not a count
    (when (> reported 0)
      (setf (efrit-repl-session-context-offset session) (- reported estimate))
      (efrit-log 'debug "REPL session %s: the API counted %d input tokens for a request estimated at %d"
                 (efrit-repl-session-id session) reported estimate))))

(efrit-subscribe 'api-response #'efrit-repl-session--on-api-response)

(defun efrit-repl-session--elided-p (text)
  "Non-nil when TEXT is already an elision marker."
  (and (stringp text) (string-prefix-p "[elided: " text)))

(defun efrit-repl-session--elide-block (block what)
  "BLOCK with its body replaced by `efrit-repl-elided-marker' naming WHAT.
Returns nil when BLOCK has nothing worth eliding, or is elided already."
  (let ((chars (efrit-repl-session--block-chars block))
        (body (pcase (efrit-content-block-get block "type")
                ("tool_result" (efrit-content-block-get block "content"))
                ("text" (efrit-content-block-get block "text")))))
    (when (and (> chars (length efrit-repl-elided-marker))
               (not (efrit-repl-session--elided-p body)))
      (let ((marker (format efrit-repl-elided-marker what chars)))
        (pcase (efrit-content-block-get block "type")
          ("tool_result"
           (if (hash-table-p block)
               (let ((copy (copy-hash-table block)))
                 (puthash "content" marker copy)
                 copy)
             (let ((copy (copy-alist block)))
               (if (assq 'content copy)
                   (setf (alist-get 'content copy) marker)
                 (setf (alist-get "content" copy nil nil #'equal) marker))
               copy)))
          ("text"
           (if (hash-table-p block)
               (let ((copy (copy-hash-table block)))
                 (puthash "text" marker copy)
                 copy)
             (let ((copy (copy-alist block)))
               (if (assq 'text copy)
                   (setf (alist-get 'text copy) marker)
                 (setf (alist-get "text" copy nil nil #'equal) marker))
               copy))))))))

(defun efrit-repl-session--elide-message (msg kind)
  "MSG with the bodies of KIND (`tool-result' or `user-text') elided.
Returns (NEW-MSG . CHARS-SAVED); NEW-MSG is MSG itself when nothing changed."
  (let* ((content (efrit-content-block-get msg "content"))
         (saved 0)
         (new-content
          (cond
           ((and (stringp content) (eq kind 'user-text)
                 (not (efrit-repl-session--elided-p content)))
            (let ((marker (format efrit-repl-elided-marker "a user message" (length content))))
              (when (> (length content) (length marker))
                (setq saved (- (length content) (length marker)))
                marker)))
           ((or (vectorp content) (listp content))
            (let* ((changed nil)
                   (blocks (mapcar
                           (lambda (block)
                             (let* ((type (efrit-content-block-get block "type"))
                                    (new (cond
                                          ((and (eq kind 'tool-result) (equal type "tool_result"))
                                           (efrit-repl-session--elide-block block "a tool result"))
                                          ((and (eq kind 'user-text) (equal type "text"))
                                           (efrit-repl-session--elide-block block "a user message")))))
                               (if new
                                   (progn
                                     (cl-incf saved (- (efrit-repl-session--block-chars block)
                                                       (efrit-repl-session--block-chars new)))
                                     (setq changed t)
                                     new)
                                 block)))
                           (append content nil))))
              (when changed
                (if (vectorp content) (vconcat blocks) blocks)))))))
    (if (and new-content (> saved 0))
        (let ((copy (copy-alist msg)))
          (if (assq 'content copy)
              (setf (alist-get 'content copy) new-content)
            (setf (alist-get "content" copy nil nil #'equal) new-content))
          (cons copy saved))
      (cons msg 0))))

(defun efrit-repl-session--compress-target (session chars budget)
  "The size in tokens that a request of SESSION is elided down to.
CHARS is the length of the messages of the request.  BUDGET when the
request fits it.  For a request over BUDGET, the fraction
`efrit-repl-context-compress-to' applies to the text of the messages.
The rest of the count stays whole: the system prompt, the tools and
the tokens that the estimate missed are in every request, and no
elision removes them.  A fraction of the whole count asked for more
than the messages hold, and every old body was elided.  The result is
never more than BUDGET."
  (let* ((estimate (efrit-repl-session--estimate-tokens chars))
         (tokens (efrit-repl-session--tokens session chars)))
    (if (and efrit-repl-context-compress-to (> tokens budget))
        (min budget
             (+ (- tokens estimate)
                (floor (* estimate efrit-repl-context-compress-to))))
      budget)))

(defun efrit-repl-session--elide-to-budget (session budget)
  "Elide old message bodies of SESSION when its request is over BUDGET tokens.
The request is elided down to `efrit-repl-session--compress-target'.
Only the messages that a request carries are counted and changed
\(`efrit-repl-session--sent-messages').  Oldest tool results go first,
then the oldest user messages; assistant messages and the last message
\(the current input) are never touched.  The elision is permanent in
the stored history, so it costs nothing on the next request.  Returns
\(CHANGED BEFORE AFTER): the number of messages changed, and the tokens
of the request before and after."
  (let* ((messages (efrit-repl-session--sent-messages session))
         (chars (efrit-repl-session--chars messages))
         (before (efrit-repl-session--tokens session chars))
         (target (efrit-repl-session--compress-target session chars budget))
         (tokens before)
         (changed 0))
    (when (and (> tokens budget) (cdr messages))
      (let ((protected (car (last messages))))
        (catch 'fits
          (dolist (kind '(tool-result user-text))
            (let ((cell messages))
              (while cell
                (let ((msg (car cell)))
                  (when (and (not (eq msg protected))
                             (equal (efrit-content-block-get msg "role") "user"))
                    (pcase-let ((`(,new . ,saved) (efrit-repl-session--elide-message msg kind)))
                      (when (> saved 0)
                        (setcar cell new)
                        (cl-incf changed)
                        (cl-decf chars saved)
                        (setq tokens (efrit-repl-session--tokens session chars))
                        (when (<= tokens target) (throw 'fits nil))))))
                (setq cell (cdr cell))))))))
    ;; The estimate of the request that goes out next.  The input count
    ;; of its response is compared with it.
    (setf (efrit-repl-session-request-estimate session)
          (efrit-repl-session--estimate-tokens chars))
    (list changed before tokens)))

(defun efrit-repl-session-fit-context (session)
  "Elide old message bodies in SESSION until its next request fits the budget.
`efrit-repl-session--elide-to-budget' says what is elided.  Publishes a
`note' event and returns the number of messages changed, 0 when
nothing was needed."
  (pcase-let* ((budget (efrit-repl-session-context-budget))
               (`(,changed ,before ,after)
                (efrit-repl-session--elide-to-budget session budget)))
    (when (> changed 0)
      (efrit-log 'info "REPL session %s: elided %d old message bodies, ~%d -> ~%d tokens (budget %d)"
                 (efrit-repl-session-id session) changed before after budget)
      (efrit-publish 'note
                     `((:session-id . ,(efrit-repl-session-id session))
                       (:kind . limits) (:face . warning)
                       (:text . ,(format "⏱ elided %d old message bodies to fit the context window (~%s -> ~%s tokens); ask again for anything you still need"
                                         changed
                                         (efrit-usage-compact-number before)
                                         (efrit-usage-compact-number after))))))
    changed))

(defun efrit-repl-session-shrink-after-overflow (session tokens maximum)
  "Elide old message bodies in SESSION after the API refused its request as too long.
TOKENS is the size of the request as the API counted it, and MAXIMUM
is the most that the API accepts.  TOKENS replaces the guard's own
count, and the history is elided down to MAXIMUM less
`efrit-repl-context-headroom'.  Returns the number of messages
changed.  0 means that nothing is left to elide."
  (setf (efrit-repl-session-context-offset session)
        (- tokens (efrit-repl-session--estimate-tokens
                   (efrit-repl-session--chars (efrit-repl-session--sent-messages session)))))
  (let ((window (efrit-usage-window)))
    (unless (= maximum window)
      (efrit-publish 'note
                     `((:session-id . ,(efrit-repl-session-id session))
                       (:kind . limits) (:face . warning)
                       (:text . ,(format "⏱ the API accepts %s tokens for this model and efrit counts on %s; set `efrit-usage-context-windows'"
                                         (efrit-usage-compact-number maximum)
                                         (efrit-usage-compact-number window)))))))
  (pcase-let* ((budget (min (efrit-repl-session-context-budget)
                            (efrit-repl-session--window-budget maximum)))
               (`(,changed ,before ,after)
                (efrit-repl-session--elide-to-budget session budget)))
    (efrit-log 'info "REPL session %s: the API counted %d tokens (maximum %d); elided %d old message bodies, %d -> ~%d tokens (budget %d)"
               (efrit-repl-session-id session) tokens maximum changed before after budget)
    changed))

;;; Queue and steering
;;
;; Two ways to talk to a busy session.  The QUEUE holds whole inputs
;; that start their own turn once this one ends (`efrit-repl-session-
;; dequeue' is called by the turn-complete handler).  STEERING holds
;; text the loop folds into the running turn: `efrit-loop-execute-tools'
;; drains it into the user message that carries the tool results, so
;; the model reads it before its next step.  Both are lists of strings,
;; oldest first.

(defun efrit-repl-session-set-queue (session inputs)
  "Make INPUTS (strings, oldest first) SESSION's queue and say so.
Every change of the queue goes through here so `queue-changed'
carries the whole queue: another Emacs watching the session shows
what waits (efrit-sync)."
  (setf (efrit-repl-session-queue session) inputs)
  (efrit-publish 'queue-changed `((:session-id . ,(efrit-repl-session-id session))
                                  (:texts . ,(mapcar #'substring-no-properties inputs))))
  inputs)

(defun efrit-repl-session-enqueue (session input)
  "Queue INPUT to start a turn after SESSION's current turn ends.
Returns the queue length."
  (efrit-repl-session-set-queue session (append (efrit-repl-session-queue session) (list input)))
  (efrit-log 'debug "REPL session %s: queued input (%d waiting)"
             (efrit-repl-session-id session) (length (efrit-repl-session-queue session)))
  (length (efrit-repl-session-queue session)))

(defun efrit-repl-session-dequeue (session)
  "Pop the oldest queued input of SESSION, or nil."
  (when-let* ((input (car (efrit-repl-session-queue session))))
    (efrit-repl-session-set-queue session (cdr (efrit-repl-session-queue session)))
    input))

(defun efrit-repl-session-steer (session text)
  "Add TEXT to what SESSION's running turn reads before its next request.
Returns the number of steering texts pending."
  (setf (efrit-repl-session-steering session)
        (append (efrit-repl-session-steering session) (list text)))
  (length (efrit-repl-session-steering session)))

(defun efrit-repl-session-take-steering (session)
  "Return and clear SESSION's pending steering texts, oldest first."
  (prog1 (efrit-repl-session-steering session)
    (setf (efrit-repl-session-steering session) nil)))

(defun efrit-repl-session-add-steering-blocks (session texts)
  "Append TEXTS as text blocks to the last user message of SESSION.
That message carries the tool results of the step that just ran, so
the steering arrives with them; when the last message is not a user
message (nothing ran yet), a new user message is added.  This is how
`efrit-loop-execute-tools' delivers steering."
  (when texts
    (let* ((messages (efrit-repl-session-api-messages session))
           (last (car (last messages)))
           (blocks (mapcar (lambda (text)
                             `((type . "text")
                               (text . ,(concat efrit-repl-steering-frame text))))
                           texts)))
      (if (and last (equal (efrit-content-block-get last "role") "user")
               (vectorp (efrit-content-block-get last "content")))
          (setf (efrit-repl-session-api-messages session)
                (append (butlast messages)
                        (list `((role . "user")
                                (content . ,(vconcat (efrit-content-block-get last "content")
                                                     blocks))))))
        (setf (efrit-repl-session-api-messages session)
              (append messages
                      (list `((role . "user") (content . ,(vconcat blocks)))))))
      (dolist (text texts)
        (setf (efrit-repl-session-conversation session)
              (append (efrit-repl-session-conversation session)
                      (list (list :role 'user :content text :steer t
                                  :timestamp (current-time))))))
      (efrit-log 'info "REPL session %s: %d steering text(s) delivered"
                 (efrit-repl-session-id session) (length texts)))))

;;; Session State Management

(defun efrit-repl-session-set-status (session status)
  "Set SESSION's status to STATUS.
STATUS should be one of: idle, working, paused, waiting."
  (when session
    (setf (efrit-repl-session-status session) status)
    (setf (efrit-repl-session-last-activity session) (current-time))
    (efrit-log 'debug "REPL session %s: status -> %s"
               (efrit-repl-session-id session)
               status)))

(defun efrit-repl-session-pause (session)
  "Pause SESSION gracefully.
Sets interrupt flag and transitions to paused state."
  (when session
    (setf (efrit-repl-session-interrupt-requested session) t)
    (efrit-repl-session-set-status session 'paused)
    (efrit-log 'info "REPL session %s: paused" (efrit-repl-session-id session))))

(defun efrit-repl-session-resume (session)
  "Resume SESSION from paused state."
  (when session
    (setf (efrit-repl-session-interrupt-requested session) nil)
    (efrit-repl-session-set-status session 'idle)
    (efrit-log 'info "REPL session %s: resumed" (efrit-repl-session-id session))))

(defun efrit-repl-session-reset (session)
  "Reset SESSION, clearing conversation but keeping the session alive.
Use this to start a fresh conversation in the same buffer."
  (when session
    (setf (efrit-repl-session-conversation session) nil)
    (setf (efrit-repl-session-api-messages session) nil)
    (setf (efrit-repl-session-current-turn-tools session) nil)
    (setf (efrit-repl-session-pending-question session) nil)
    (efrit-repl-session-set-queue session nil)
    (setf (efrit-repl-session-steering session) nil)
    (setf (efrit-repl-session-interrupt-requested session) nil)
    (setf (efrit-repl-session-budget session) (efrit-budget-create))
    (efrit-repl-session-forget-context-count session)
    (when (fboundp 'efrit-session-diff-forget)
      (efrit-session-diff-forget (efrit-repl-session-id session)))
    (when (fboundp 'efrit-tool-defs-forget)
      (efrit-tool-defs-forget (efrit-repl-session-id session)))
    (efrit-repl-session-set-status session 'idle)
    (efrit-log 'info "REPL session %s: reset" (efrit-repl-session-id session))))

(defun efrit-repl-session-should-interrupt-p (session)
  "Check if SESSION has been requested to pause."
  (when session
    (efrit-repl-session-interrupt-requested session)))

;;; Turn Management

(defun efrit-repl-session-begin-turn (session)
  "Mark the beginning of a new turn in SESSION.
Resets per-turn state."
  (when session
    (setf (efrit-repl-session-current-turn-tools session) nil)
    (setf (efrit-repl-session-current-turn-start session) (current-time))
    (setf (efrit-repl-session-turn-waiting-mark session)
          (efrit-user-waiting-seconds-of (efrit-repl-session-id session)))
    (efrit-repl-session-set-status session 'working)))

(defun efrit-repl-session-end-turn (session)
  "Mark the end of a turn in SESSION.
Transitions back to idle state."
  (when session
    (setf (efrit-repl-session-interrupt-requested session) nil)
    (efrit-repl-session-set-status session 'idle)))

(defun efrit-repl-session-record-tool (session tool-name)
  "Record that TOOL-NAME was used in SESSION's current turn."
  (when session
    (push (cons tool-name (current-time))
          (efrit-repl-session-current-turn-tools session))))

;;; Session Info

(defun efrit-repl-session-turn-count (session)
  "Return the number of conversation turns in SESSION."
  (when session
    (/ (length (efrit-repl-session-conversation session)) 2)))

(defun efrit-repl-session-elapsed (session)
  "Return elapsed time since SESSION was created, in seconds."
  (when session
    (float-time (time-subtract (current-time)
                               (efrit-repl-session-created-at session)))))

(defun efrit-repl-session-summary (session)
  "Return a one-line summary of SESSION."
  (when session
    (format "[%s] %s - %d turns, %s"
            (efrit-repl-session-id session)
            (efrit-repl-session-status session)
            (efrit-repl-session-turn-count session)
            (efrit-repl-session--format-elapsed session))))

(defun efrit-repl-session--format-elapsed (session)
  "Format elapsed time for SESSION."
  (let ((elapsed (efrit-repl-session-elapsed session)))
    (cond
     ((< elapsed 60) (format "%.0fs" elapsed))
     ((< elapsed 3600) (format "%.0fm" (/ elapsed 60)))
     (t (format "%.1fh" (/ elapsed 3600))))))

;;; Cleanup

(defun efrit-repl-session-forget (session-id)
  "Drop SESSION-ID from the registry: its buffer is gone, or a handoff renamed it.
A resume reads the saved file; the struct, with the whole API history,
has nothing left to do in memory.  On `efrit-session-forget-functions'."
  (when-let* ((session (gethash session-id efrit-repl-session--registry)))
    (remhash session-id efrit-repl-session--registry)
    (when (eq efrit-repl-session--active session)
      (setq efrit-repl-session--active nil))))

(add-hook 'efrit-session-forget-functions #'efrit-repl-session-forget)

(defun efrit-repl-session-cleanup-old (&optional max-age-hours)
  "Clean up REPL sessions older than MAX-AGE-HOURS (default 24).
Only removes sessions not associated with a live buffer."
  (let* ((max-age (or max-age-hours 24))
         (cutoff-time (time-subtract (current-time) (* max-age 3600)))
         (removed 0))
    (maphash (lambda (id session)
               (when (and (time-less-p (efrit-repl-session-last-activity session)
                                       cutoff-time)
                          (not (buffer-live-p (efrit-repl-session-buffer session))))
                 (remhash id efrit-repl-session--registry)
                 (cl-incf removed)))
             efrit-repl-session--registry)
    (when (> removed 0)
      (efrit-log 'info "Cleaned up %d old REPL sessions" removed))
    removed))

(provide 'efrit-repl-session)

;;; efrit-repl-session.el ends here
