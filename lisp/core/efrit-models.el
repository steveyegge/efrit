;;; efrit-models.el --- Discover, probe and select models -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; `efrit-default-model' is a free-form string, and the failure mode
;; when it is wrong for the endpoint is an opaque API error such as
;;
;;   API Error (api_error): no keys found that support model: X
;;   API Error (not_found_error): model: X
;;
;; This module gives efrit a way to answer "then which models *do*
;; work here?":
;;
;; - `efrit-models-list' asks the endpoint's GET /v1/models (served
;;   by Anthropic and by most Anthropic-compatible gateways).  When
;;   that is unavailable it falls back to `efrit-models-fallback'.
;; - `efrit-models-probe' sends a one-token request with a given model
;;   and returns `ok' or the error string.
;; - `efrit-select-model' is the interactive command: completing-read
;;   over the list (with a "probe all" option that filters to the
;;   ones that actually answer), then sets `efrit-default-model' for
;;   the session and offers to persist it with `customize-save-variable'.
;;
;; `efrit-models-model-error-p' recognises the error strings, so the
;; doctor and the loop can route the user here instead of showing raw
;; JSON.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'url)
(require 'efrit-common)
(require 'efrit-log)
(require 'efrit-config)                ; efrit-default-model

(declare-function efrit-api-request-async "efrit-api")
(declare-function efrit-api-build-headers "efrit-api")
(declare-function efrit-api-describe-failure "efrit-api")
(declare-function efrit-api-cacheable-system "efrit-api")
(defvar efrit-api-prompt-caching)

(defgroup efrit-models nil
  "Model discovery and selection."
  :group 'efrit
  :prefix "efrit-models-")

(defcustom efrit-models-fallback
  '("claude-sonnet-5-5" "claude-sonnet-5" "claude-opus-5-5" "claude-haiku-4-5"
    "claude-sonnet-4-5" "claude-opus-4-1")
  "Model ids offered when the endpoint has no /v1/models.
Anthropic's public ids; gateways frequently use different ones, so
this is only a starting point for `efrit-select-model'."
  :type '(repeat string)
  :group 'efrit-models)

(defcustom efrit-models-probe-timeout 15
  "Seconds to wait for one model probe."
  :type 'integer
  :group 'efrit-models)

;;; Error recognition

(defconst efrit-models--error-regexps
  '("no keys found that support model"      ; Bifrost-style gateways
    "not_found_error.*model"                ; Anthropic 404
    "model[: ]+[^ ]+ +\\(?:is \\)?not found"
    "model .* does not exist"               ; OpenAI-style gateways
    "unknown model" "unsupported model" "invalid model"
    "model_not_found")
  "Substrings/regexps that mean: the model id is not accepted here.")

(defun efrit-models-model-error-p (message)
  "Non-nil if MESSAGE (an API/HTTP error string) is about an unknown model."
  (and (stringp message)
       (cl-some (lambda (re) (string-match-p re message))
                efrit-models--error-regexps)))

;;; Listing

(defun efrit-models--models-url ()
  (concat (efrit-common-get-base-url) "/v1/models"))

(defun efrit-models--parse-list (body)
  "Extract model ids from a /v1/models BODY (Anthropic or OpenAI shape)."
  (condition-case nil
      (let* ((obj (json-parse-string body :object-type 'hash-table
                                     :array-type 'list))
             (data (or (gethash "data" obj) (gethash "models" obj))))
        (delq nil
              (mapcar (lambda (m)
                        (and (hash-table-p m)
                             (or (gethash "id" m) (gethash "name" m))))
                      data)))
    (error nil)))

(defun efrit-models-list (&optional timeout)
  "Return model ids from the endpoint's /v1/models, or nil.
Synchronous; waits at most TIMEOUT (default 10) seconds.  Never
signals: a missing route, auth failure or parse failure yields nil so
callers fall back to `efrit-models-fallback'."
  (require 'efrit-api)
  (condition-case err
      (let* ((url-request-method "GET")
             (url-request-extra-headers
              (efrit-api-build-headers (efrit-common-get-api-key)))
             (buf (url-retrieve-synchronously (efrit-models--models-url)
                                              t nil (or timeout 10))))
        (unless buf
          (efrit-log 'info "%s"
                     (efrit-api-describe-failure
                      (format "no response within %ds; using efrit-models-fallback" (or timeout 10))
                      (efrit-models--models-url) "-" "url-retrieve (sync)" "listing models")))
        (when buf
          (unwind-protect
              (with-current-buffer buf
                (goto-char (point-min))
                (when (and (re-search-forward "^HTTP/[0-9.]+ 2" (line-end-position) t)
                           (search-forward "\n\n" nil t))
                  (efrit-models--parse-list
                   (decode-coding-region (point) (point-max) 'utf-8 t))))
            (kill-buffer buf))))
    (error
     (efrit-log 'info "%s" (efrit-api-describe-failure
                            (format "%s; using efrit-models-fallback" (error-message-string err))
                            (efrit-models--models-url) "-" "url-retrieve (sync)" "listing models"))
     nil)))

(defcustom efrit-models-cache-seconds 3600
  "How long the endpoint's model list is kept before it is asked again.
The list is asked for synchronously (up to `efrit-models-probe-timeout'
seconds); a dropdown that asked on every click took seconds to open
\(2026-11-21).  nil asks every time."
  :type '(choice (const :tag "Ask every time" nil) integer)
  :group 'efrit-models)

(defvar efrit-models--cache nil
  "(TIME . IDS): the endpoint's model list and when it was fetched.")

(defun efrit-models-list-cached (&optional refresh)
  "The endpoint's model ids, from the cache when it is fresh; nil when none.
REFRESH asks the endpoint again whatever the cache's age.  A fetch
that returned nothing is cached too, so a gateway without /v1/models
is not asked on every click."
  (if (and (not refresh) efrit-models--cache efrit-models-cache-seconds
           (< (float-time (time-since (car efrit-models--cache))) efrit-models-cache-seconds))
      (cdr efrit-models--cache)
    (let ((ids (efrit-models-list)))
      (setq efrit-models--cache (cons (current-time) ids))
      ids)))

(defun efrit-models-forget ()
  "Drop the cached model list; the next use asks the endpoint again."
  (interactive)
  (setq efrit-models--cache nil)
  (message "efrit: the model list will be fetched again on the next use"))

(defun efrit-models-name< (a b)
  "Order model ids A and B as a reader expects: letters before case.
`string<' puts every uppercase id (Qwen/…, DeepSeek-…) before every
lowercase one; the menu looked unsorted (tzz 2026-11-21)."
  (let ((da (downcase a)) (db (downcase b)))
    (or (string< da db)
        (and (string= da db) (string< a b)))))

(defun efrit-models-candidates (&optional refresh cached-only)
  "Model ids to offer: the endpoint's list if it has one, else the fallback.
The current `efrit-default-model' is always included, first.  The
list is cached (`efrit-models-cache-seconds'); REFRESH asks again.
With CACHED-ONLY the endpoint is not asked: the list is the one
fetched last, whatever its age.  A menu that opens inside another menu
uses it, so the outer menu never waits for the network."
  (let ((remote (if cached-only
                    (cdr efrit-models--cache)
                  (efrit-models-list-cached refresh))))
    (delete-dups
     (cons efrit-default-model
           (or (and remote (sort (copy-sequence remote) #'efrit-models-name<))
               (copy-sequence efrit-models-fallback))))))

;;; Grouping, for a menu

(defcustom efrit-models-menu-flat-max 12
  "Up to this many models the menu is one flat list; more are grouped into submenus."
  :type 'integer
  :group 'efrit-models)

(defcustom efrit-models-recent-max 5
  "How many recently chosen models the menu shows at the top."
  :type 'integer
  :group 'efrit-models)

(defvar efrit-models--recent nil
  "Model ids chosen through the menu or /model, most recent first.")

(defun efrit-models-note-chosen (model)
  "Remember MODEL as recently chosen, for the menu's top group."
  (when (and (stringp model) (not (string-empty-p model)))
    (setq efrit-models--recent
          (seq-take (cons model (delete model efrit-models--recent)) efrit-models-recent-max))))

(defun efrit-models-group-of (id)
  "The family a model ID belongs to, for the menu: the leading word of
its name, downcased.  A gateway or vendor prefix does not count,
neither vendor/name nor region.vendor.name, so acme-ai/Acme-V4-Flash,
us.acme.acme-v4-pro and Acme-V4-Pro are one family (tzz 2026-11-21: a
vendor-prefixed model sat outside its family's submenu).  A one-letter
word keeps its digits: o3-batch is o3."
  (let ((name (car (last (split-string id "/" t)))))
    (when name
      (setq name (replace-regexp-in-string "\\`\\(?:[A-Za-z]+\\.\\)+" "" name t t)))
    (if (and name (string-match "\\`\\([A-Za-z]\\(?:[0-9]+\\|[A-Za-z]*\\)\\)" name))
        (downcase (match-string 1 name))
      "other")))

(defun efrit-models-alias-p (id)
  "Non-nil when model ID is a gateway alias, not a concrete model.
An alias has no vendor path and no digit: `smart', `fast', `decision',
`voice-design'.  The gateway routes it to a model of its choosing, so
the list cannot say which; the menu shows them apart (tzz 2026-11-21:
what is `decision' next to the vendor's decision models, and what is
`fast'?)."
  (and (stringp id) (not (string-match-p "[/0-9]" id))))

(defun efrit-models-grouped (ids)
  "IDS as an alist (GROUP . IDS), groups and ids in `efrit-models-name<' order."
  (let ((groups nil))
    (dolist (id ids)
      (let* ((g (efrit-models-group-of id))
             (cell (assoc g groups)))
        (if cell (setcdr cell (cons id (cdr cell)))
          (push (cons g (list id)) groups))))
    (sort (mapcar (lambda (cell) (cons (car cell) (sort (cdr cell) #'efrit-models-name<)))
                  groups)
          (lambda (a b) (efrit-models-name< (car a) (car b))))))

;;; Probing

(defun efrit-models-probe (model)
  "Send a one-token request with MODEL.  Return `ok' or an error string.
Synchronous with a deadline of `efrit-models-probe-timeout'."
  (require 'efrit-api)
  (let* ((efrit-api-prompt-caching nil)
         (req `(("model" . ,model)
                ("max_tokens" . 1)
                ("messages" . [(("role" . "user") ("content" . "ping"))])))
         (result nil) (done nil))
    (condition-case err
        (progn
          (efrit-api-request-async
           req
           (lambda (_resp) (setq result 'ok done t))
           (lambda (msg) (setq result msg done t)))
          (with-timeout (efrit-models-probe-timeout
                         (unless done (setq result "timed out")))
            (while (not done) (accept-process-output nil 0.1))))
      (error (setq result (error-message-string err))))
    result))

(defun efrit-models-probe-all (models)
  "Probe each of MODELS; return an alist (MODEL . RESULT) in order."
  (let ((n 0) (total (length models)))
    (mapcar (lambda (m)
              (cl-incf n)
              (message "efrit: probing model %d/%d: %s" n total m)
              (cons m (efrit-models-probe m)))
            models)))

;;; Selection

(defun efrit-models--persist-maybe (model)
  "Set MODEL for this session and offer to save it in the custom file."
  (setq efrit-default-model model)
  (efrit-models-note-chosen model)
  (when (and (not noninteractive)
             (y-or-n-p (format "Save efrit-default-model = %S in your custom file? " model)))
    (customize-save-variable 'efrit-default-model model))
  (message "efrit-default-model is now %s" model))

;;;###autoload
(defun efrit-select-model (&optional probe)
  "Choose `efrit-default-model' from what the endpoint offers.
Lists /v1/models when the endpoint has it, else a built-in list.
With prefix argument PROBE (or when the current model is failing),
each candidate is probed with a one-token request first and only the
ones that answer are offered.  The choice is set for the session and
optionally saved with `customize-save-variable'."
  (interactive "P")
  (let* ((candidates (efrit-models-candidates))
         (choices
          (if probe
              (let ((results (efrit-models-probe-all candidates)))
                (or (mapcar #'car (cl-remove-if-not (lambda (r) (eq (cdr r) 'ok)) results))
                    (user-error "None of %d candidate models answered; check the endpoint and key (M-x efrit-doctor)"
                                (length candidates))))
            candidates))
         (choice (completing-read
                  (format "Model%s: " (if probe " (verified)" ""))
                  choices nil nil nil nil
                  (if (member efrit-default-model choices) efrit-default-model (car choices)))))
    (when (and (not probe) (not (member choice candidates)))
      ;; Free-form entry: check it before committing
      (let ((r (efrit-models-probe choice)))
        (unless (eq r 'ok)
          (user-error "Model %s did not answer: %s" choice r))))
    (efrit-models--persist-maybe choice)
    choice))

;;; One agent's model

(declare-function efrit-session-model "efrit-approval" (&optional session))
(declare-function efrit-session-set-model "efrit-approval" (model &optional session))
(declare-function efrit-approval-ensure-session "efrit-approval")

(defconst efrit-models-default-choice "the default"
  "The completion entry that clears a session's own model.")

(defun efrit-models-session-candidates (current fallback)
  "Choices for one agent: the endpoint's models, CURRENT first, and
`efrit-models-default-choice', which names FALLBACK."
  (append (delete-dups (cons current (efrit-models-candidates)))
          (list (format "%s (%s)" efrit-models-default-choice fallback))))

(defun efrit-models--choose-for-session (model what prompt current fallback set-function)
  "Set one of this agent's models through SET-FUNCTION; return the model in force.
MODEL, when given, is set without a question.  Else the user chooses
with completion under PROMPT: the endpoint's list with CURRENT first,
and \"the default\", which names FALLBACK and clears the session's own
choice.  A typed name that is not in the list is probed first.
SET-FUNCTION takes the model, or nil for the default, and returns the
model in force.  WHAT completes the message \"efrit: WHAT MODEL\"."
  (require 'efrit-approval)
  (unless (efrit-approval-ensure-session)
    (user-error "efrit: no agent session here; M-x efrit-select-model sets the default"))
  (let* ((choice (or model
                     (completing-read (format "%s (now %s): " prompt current)
                                      (efrit-models-session-candidates current fallback)
                                      nil nil nil nil current)))
         (default-p (string-prefix-p efrit-models-default-choice choice)))
    (unless (or default-p model (member choice (efrit-models-candidates)))
      (let ((r (efrit-models-probe choice)))
        (unless (eq r 'ok)
          (user-error "Model %s did not answer: %s" choice r))))
    (unless default-p (efrit-models-note-chosen choice))
    (let ((in-force (funcall set-function (and (not default-p) choice))))
      (message "efrit: %s %s%s" what in-force (if default-p " (the default)" ""))
      in-force)))

;;;###autoload
(defun efrit-select-session-model (&optional model)
  "Choose the model for this agent's session; other agents keep theirs.
With completion: the endpoint's list (`efrit-models-candidates') and
\"the default\", which clears the session's choice so it follows
`efrit-default-model' again.  A typed name not in the list is probed
first.  MODEL, when given, is set without asking."
  (interactive)
  (require 'efrit-approval)
  (efrit-models--choose-for-session
   model "this agent uses" "Model for this agent"
   (efrit-session-model) efrit-default-model #'efrit-session-set-model))

(declare-function efrit-session-review-model "efrit-approval" (&optional session))
(declare-function efrit-session-set-review-model "efrit-approval" (model &optional session))
(defvar efrit-review-model)

;;;###autoload
(defun efrit-select-session-review-model (&optional model)
  "Choose the model that reviews this agent's tool calls; other agents keep theirs.
With completion, as `efrit-select-session-model'.  \"The default\"
clears the choice, and the reviewer follows `efrit-review-model' again
\(`efrit-default-model' when that option is nil).  MODEL, when given,
is set without a question."
  (interactive)
  (require 'efrit-approval)
  (efrit-models--choose-for-session
   model "the reviewer of this agent uses" "Reviewer model for this agent"
   (efrit-session-review-model)
   (or (bound-and-true-p efrit-review-model) efrit-default-model)
   #'efrit-session-set-review-model))

(provide 'efrit-models)

;;; efrit-models.el ends here
