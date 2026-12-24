;;; efrit-doctor.el --- Verify every layer of the configuration -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.12.12
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai

;;; Commentary:

;; `M-x efrit-doctor' walks the configuration from the bottom up and
;; reports each layer as OK / WARN / FAIL with a concrete suggestion,
;; and where a fix is mechanical, a button that applies it:
;;
;;   1. Installation   load-path, shadowed copies, byte-compiled staleness
;;   2. Variables      obsolete names still set, type mismatches
;;   3. Credentials    key resolves, format matches the auth scheme
;;   4. Endpoint       URL shape, TCP/TLS reachability
;;   4b. Transport     streaming on/off, curl present and new enough
;;   5. Model          a real one-token request round-trips (opt-in)
;;   6. Caching        cache_control accepted by the endpoint (with 5)
;;   7. Sandbox        project root, remote host, data directory
;;   8. Tramp          remote root has git/rg/sh on the remote PATH
;;   8b. Review        second-model review on/off, model, failure policy
;;   9. Permissions    policy sane, responder callable
;;  10. Context        sources resolve, snapshot renders
;;  11. UI             agent buffer mode, SVG header support
;;
;; Layers 5 and 6 spend a few tokens; they run only with a prefix
;; argument (C-u M-x efrit-doctor) or `efrit-doctor-live-checks'.
;;
;; The report is written so that pasting it into a bug report is
;; safe: URLs are shown as scheme://host only, keys are never shown.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'efrit-config)
(require 'efrit-common)
(require 'efrit-models)
;; Modules whose variables the layers inspect.  Loaded eagerly: a
;; lazy (require ...) inside a layer that `let'-binds one of these
;; variables would define it as special while it is lexically bound.
(require 'efrit-api-stream)
(require 'efrit-context-sources)
(require 'efrit-do-prompt)
(require 'efrit-permissions)
(require 'efrit-tool-utils)
(require 'efrit-sandbox)
(require 'efrit-settings)
(require 'efrit-review)
(require 'efrit-instructions)
(require 'efrit-reload)

(declare-function efrit-api-request-async "efrit-api")
(declare-function efrit-sandbox-store-forget "efrit-sandbox-store")
(declare-function efrit-tool-defs-load "efrit-tool-defs")
(declare-function efrit-api-build-headers "efrit-api")
(declare-function efrit-api-cacheable-system "efrit-api")
(declare-function efrit-tool--get-project-root "efrit-tool-utils")
(declare-function efrit-tool-executable-find "efrit-tool-utils")
(declare-function efrit-context-snapshot "efrit-context-sources")
(declare-function efrit-context-target-buffer "efrit-context-sources")
(declare-function efrit-permission-tool-class "efrit-permissions")
(declare-function efrit-permission-summarize "efrit-permissions")
(declare-function efrit-config--ensure-directories "efrit-config")
(declare-function efrit-sandbox-ui-prompt "efrit-sandbox-ui")
(declare-function efrit-sandbox-store-file "efrit-sandbox-store")
(declare-function efrit-sandbox-store-ensure-loaded "efrit-sandbox-store")
;; `gnutls-boot-parameters' is Lisp in gnutls.el, loaded by the first
;; network stream, not by Emacs itself: in a session that has not
;; connected yet (or a batch one) the endpoint probe called it void and
;; reported "Cannot connect" (2026-12-09, macOS test run).
(require 'gnutls)

(defvar efrit-api-auth-scheme)
(defvar efrit-api-base-url)
(defvar efrit-api-url)
(defvar efrit-api-key)
(defvar efrit-api-custom-headers)
(defvar efrit-api-excluded-headers)
(defvar efrit-api-prompt-caching)
(defvar efrit-default-model)
(defvar efrit-agent-header-style)
(defvar efrit-package-review-mode)
(defvar efrit-package-review-action)
(defvar package-review-policy)
(declare-function efrit-package-review-model "efrit-package-review")
(declare-function efrit-package-review-mode "efrit-package-review")

(defgroup efrit-doctor nil
  "Configuration verifier."
  :group 'efrit
  :prefix "efrit-doctor-")

(defcustom efrit-doctor-live-checks nil
  "When non-nil, `efrit-doctor' always makes a real API request.
Otherwise the live model/caching checks run only with a prefix arg."
  :type 'boolean
  :group 'efrit-doctor)

(defcustom efrit-doctor-timeout 20
  "Seconds to wait for the live API check."
  :type 'integer
  :group 'efrit-doctor)

;;; Report plumbing

(defvar efrit-doctor--findings nil
  "List of (LEVEL TITLE DETAIL FIX-LABEL FIX-FN) in reverse order.")

(defun efrit-doctor--add (level title &optional detail fix-label fix-fn)
  "Record a finding.  LEVEL is `ok', `warn', `fail' or `info'."
  (push (list level title detail fix-label fix-fn) efrit-doctor--findings))

(defun efrit-doctor--ok (title &optional detail) (efrit-doctor--add 'ok title detail))
(defun efrit-doctor--info (title &optional detail) (efrit-doctor--add 'info title detail))
(defun efrit-doctor--warn (title detail &optional fix-label fix-fn)
  (efrit-doctor--add 'warn title detail fix-label fix-fn))
(defun efrit-doctor--fail (title detail &optional fix-label fix-fn)
  (efrit-doctor--add 'fail title detail fix-label fix-fn))

(defun efrit-doctor--redact-url (url)
  "Return URL reduced to scheme://host[:port] for safe display."
  (condition-case nil
      (let ((u (url-generic-parse-url url)))
        (format "%s://%s%s" (url-type u) (url-host u)
                (if-let* ((p (url-port-if-non-default u))) (format ":%d" p) "")))
    (error "<unparsable>")))

(defmacro efrit-doctor--layer (name &rest body)
  "Run BODY as layer NAME; an unexpected error becomes a FAIL, not a crash."
  (declare (indent 1))
  `(condition-case err
       (progn ,@body)
     (error (efrit-doctor--fail ,(format "%s: check itself failed" name)
                                (error-message-string err)))))

;;; 1. Installation

(defun efrit-doctor--check-install ()
  (efrit-doctor--layer "Installation"
    ;; the loaded copy, not the first on load-path: with a shadowing
    ;; install (warned about below) the two differ
    (let* ((lib (or (symbol-file 'efrit 'provide) (locate-library "efrit")))
           (dir (and lib (file-name-directory lib))))
      (if (not lib)
          (efrit-doctor--fail "efrit.el not on load-path"
                              "Add the lisp/ directory of your checkout to load-path.")
        (efrit-doctor--ok "efrit.el found" (abbreviate-file-name dir))
        ;; Subdirectories reachable?
        (dolist (sub '("core" "interfaces" "support" "tools"))
          (let ((d (expand-file-name sub dir)))
            (cond
             ((not (file-directory-p d))
              (efrit-doctor--fail (format "lisp/%s/ missing" sub)
                                  "This is not a complete checkout, or you installed with :files (\"lisp/*.el\") which drops the subdirectories.  Use :load-path to the checkout's lisp/ dir, or :files with lisp/*/*.el as well."))
             ((not (member (directory-file-name d)
                           (mapcar #'directory-file-name load-path)))
              (efrit-doctor--warn (format "lisp/%s/ not on load-path" sub)
                                  "efrit.el adds it when loaded; if you see void-function errors, (require 'efrit) earlier."
                                  "Add to load-path now"
                                  (lambda () (add-to-list 'load-path d)))))))
        ;; Shadowed copies: another efrit-*.el elsewhere on load-path?
        (let ((others (cl-remove-if
                       (lambda (p) (string-prefix-p (file-truename dir) (file-truename p)))
                       (delete-dups
                        (delq nil (mapcar (lambda (p)
                                            (let ((f (expand-file-name "efrit-common.el" p)))
                                              (and (file-exists-p f) p)))
                                          load-path))))))
          (when others
            (efrit-doctor--warn "Another efrit copy is on load-path"
                                (format "%s\nWhichever comes first wins; an old package.el/:vc install can shadow this checkout.  M-x package-delete efrit, or put :load-path first."
                                        (mapconcat #'abbreviate-file-name others ", ")))))
        ;; Stale .elc next to newer .el
        (let ((stale (cl-loop for f in (directory-files-recursively dir "\\.el\\'")
                              for c = (concat f "c")
                              when (and (file-exists-p c) (file-newer-than-file-p f c))
                              collect f)))
          (when stale
            (efrit-doctor--warn (format "%d stale .elc file(s)" (length stale))
                                "Byte-compiled files are older than their sources; Emacs will load the stale code."
                                "Delete stale .elc"
                                (lambda () (dolist (f stale) (delete-file (concat f "c")))))))
        ;; Loaded code older than its source: the mixed state after a
        ;; pull or an edit, where a file autoloaded later runs the new
        ;; code against neighbours that still run the old
        (let ((stale (efrit-reload-stale-features)))
          (when stale
            (efrit-doctor--warn
             (format "%d efrit file(s) changed on disk after this Emacs loaded them" (length stale))
             (format "%s.  Anything autoloaded from now on runs the new code against the old; a wrong-number-of-arguments error from a button or a tool is this.  M-x efrit-reload (or a restart when structs changed) brings them in line."
                     (mapconcat (lambda (e) (symbol-name (car e))) stale ", "))
             "Reload efrit now"
             (lambda () (efrit-reload))))))
      (if (version<= "28.1" emacs-version)
          (efrit-doctor--ok (format "Emacs %s" emacs-version))
        (efrit-doctor--fail (format "Emacs %s too old" emacs-version) "28.1 or later is required."))
      (efrit-doctor--check-diff-command))))

;;; 2. Variables

(defconst efrit-doctor--obsolete-vars
  '((efrit-custom-headers . efrit-api-custom-headers)
    (efrit-excluded-headers . efrit-api-excluded-headers)
    (efrit-model . efrit-default-model)
    (efrit-api-url . efrit-api-base-url)
    (efrit-max-tokens . efrit-default-max-tokens))
  "Old variable names people still have in their init files.")

(defun efrit-doctor--check-variables ()
  (efrit-doctor--layer "Variables"
    (dolist (pair efrit-doctor--obsolete-vars)
      (let ((old (car pair)) (new (cdr pair)))
        (when (and (boundp old) (symbol-value old)
                   ;; an alias IS the new variable; nothing to migrate
                   (not (eq (indirect-variable old) new))
                   ;; efrit-api-url is still honoured; only nag if the new one is also set
                   (not (and (eq old 'efrit-api-url)
                             (equal efrit-api-base-url "https://api.anthropic.com"))))
          (efrit-doctor--warn (format "%s is set but obsolete" old)
                              (format "Use %s instead.%s" new
                                      (if (eq old 'efrit-api-url)
                                          "  efrit-api-url is a full URL; efrit-api-base-url takes the base only (no /v1/messages)."
                                        "  The old name is ignored."))
                              (unless (eq old 'efrit-api-url)
                                (format "Copy value to %s" new))
                              (unless (eq old 'efrit-api-url)
                                (lambda () (set new (symbol-value old))))))))
    (when (and (boundp 'efrit-api-excluded-headers) efrit-api-excluded-headers)
      (efrit-doctor--info "efrit-api-excluded-headers is set"
                          "Usually unnecessary now: with efrit-api-auth-scheme 'bearer no x-api-key header is sent at all."))
    (unless (memq efrit-api-auth-scheme '(x-api-key bearer))
      (efrit-doctor--fail (format "efrit-api-auth-scheme has bad value %S" efrit-api-auth-scheme)
                          "Must be 'x-api-key (Anthropic) or 'bearer (proxies)."
                          "Set to x-api-key" (lambda () (setq efrit-api-auth-scheme 'x-api-key))))
    (if (and (stringp efrit-default-model) (not (string-empty-p efrit-default-model)))
        (efrit-doctor--ok (format "Model: %s" efrit-default-model))
      (efrit-doctor--fail "efrit-default-model is not a string" ""))))

;;; 3. Credentials

(defun efrit-doctor--check-credentials ()
  (efrit-doctor--layer "Credentials"
    (let ((source (cond ((stringp efrit-api-key) "literal string in efrit-api-key (not recommended)")
                        ((functionp efrit-api-key)
                         (format "function %s in efrit-api-key"
                                 (if (symbolp efrit-api-key) efrit-api-key "(lambda)")))
                        ((and efrit-api-key (symbolp efrit-api-key))
                         (format "environment variable %s" efrit-api-key))
                        ((getenv "ANTHROPIC_API_KEY") "ANTHROPIC_API_KEY")
                        (t (format "auth-source (machine %s login %s)"
                                   efrit-api-auth-source-host efrit-api-auth-source-user)))))
      (condition-case err
          (let ((key (efrit-common-get-api-key)))
            (efrit-doctor--ok (format "API key resolves (%d chars) via %s" (length key) source))
            (when (and (eq efrit-api-auth-scheme 'bearer) (string-prefix-p "sk-ant-" key))
              (efrit-doctor--warn "Bearer scheme with an Anthropic key"
                                  "sk-ant- keys are for api.anthropic.com, which expects x-api-key.  If you are not going through a proxy, set efrit-api-auth-scheme to 'x-api-key."
                                  "Switch to x-api-key" (lambda () (setq efrit-api-auth-scheme 'x-api-key)))))
        (error
         (let ((msg (error-message-string err)))
           (if (string-match-p "Invalid API key format" msg)
               (efrit-doctor--fail "Key does not look like an Anthropic key"
                                   (format "Source: %s.  If this is a proxy/gateway token, set efrit-api-auth-scheme to 'bearer; the sk- format check then no longer applies." source)
                                   "Switch to bearer" (lambda () (setq efrit-api-auth-scheme 'bearer)))
             (efrit-doctor--fail "No API key found"
                                 (format "%s\nTried: %s.  Options: put it in ~/.authinfo.gpg as\n  machine %s login %s password KEY\nor set ANTHROPIC_API_KEY, or set efrit-api-key to a function returning it."
                                         msg source efrit-api-auth-source-host efrit-api-auth-source-user)))))))))

;;; 4. Endpoint

(defun efrit-doctor--check-endpoint ()
  (efrit-doctor--layer "Endpoint"
    (let* ((url (efrit-common-get-api-url))
           (u (url-generic-parse-url url))
           (host (url-host u))
           (port (or (url-port-if-non-default u)
                     (url-scheme-get-property (url-type u) 'default-port))))
      (efrit-doctor--info (format "Messages endpoint: %s/…/v1/messages" (efrit-doctor--redact-url url)))
      (cond
       ((not (member (url-type u) '("https" "http")))
        (efrit-doctor--fail "Endpoint is not http(s)" url))
       ((string-match-p "/v1/messages/v1/messages\\'" url)
        (efrit-doctor--fail "Double /v1/messages in endpoint"
                            "efrit-api-base-url must be the base only; efrit appends /v1/messages."
                            "Strip suffix from efrit-api-base-url"
                            (lambda () (setq efrit-api-base-url
                                             (string-remove-suffix "/v1/messages" efrit-api-base-url)))))
       ((equal (url-type u) "http")
        (efrit-doctor--warn "Endpoint is plain http" "Your key travels unencrypted.")))
      (when (and (eq efrit-api-auth-scheme 'x-api-key)
                 (not (equal host "api.anthropic.com")))
        (efrit-doctor--warn "Non-Anthropic host with x-api-key scheme"
                            (format "%s is not api.anthropic.com.  Most gateways want Authorization: Bearer; set efrit-api-auth-scheme to 'bearer." host)
                            "Switch to bearer" (lambda () (setq efrit-api-auth-scheme 'bearer))))
      (when (and (eq efrit-api-auth-scheme 'bearer) (equal host "api.anthropic.com"))
        (efrit-doctor--fail "api.anthropic.com with bearer scheme"
                            "Anthropic's API requires x-api-key."
                            "Switch to x-api-key" (lambda () (setq efrit-api-auth-scheme 'x-api-key))))
      ;; Reachability: TCP+TLS handshake only, no request
      (when host
        (condition-case err
            (let* ((tls (and (equal (url-type u) "https")
                             (fboundp 'gnutls-available-p) (gnutls-available-p)
                             (cons 'gnutls-x509pki
                                   (gnutls-boot-parameters :type 'gnutls-x509pki
                                                           :hostname host))))
                   (why (efrit-doctor--probe-connect host port tls)))
              (if why
                  (efrit-doctor--fail (format "Cannot connect to %s:%d" host port)
                                      (format "%s\nCheck VPN/proxy (url-proxy-services, HTTPS_PROXY) and that the host name is right."
                                              why))
                (efrit-doctor--ok (format "%s to %s:%d succeeds" (if tls "TCP/TLS" "TCP")
                                          host port)))
              (when (and (equal (url-type u) "https") (not tls))
                (efrit-doctor--warn "This Emacs has no GnuTLS"
                                    "https requests will fall back to an external tls program or fail; check (gnutls-available-p).")))
          (error
           (efrit-doctor--fail (format "Cannot connect to %s:%d" host port)
                               (format "%s\nCheck VPN/proxy (url-proxy-services, HTTPS_PROXY) and that the host name is right."
                                       (error-message-string err)))))))))

(defconst efrit-doctor--probe-seconds 5
  "Seconds the endpoint probe waits for the connection before it gives up.")

(defun efrit-doctor--probe-connect (host port tls)
  "Connect to HOST:PORT (with TLS parameters TLS) without blocking Emacs.
Returns nil when the connection opened, else a string saying why not.
A blocking connect sits in the OS for its own timeout (over a minute)
when a firewall drops the packets, which is the usual reason the
doctor is run; the asynchronous connect is given
`efrit-doctor--probe-seconds' and then abandoned."
  (let* ((event nil)
         (proc (make-network-process
                :name "efrit-doctor-probe" :host host :service port
                :nowait t :noquery t :tls-parameters tls
                :sentinel (lambda (_proc text) (setq event (string-trim text)))))
         (deadline (+ (float-time) efrit-doctor--probe-seconds)))
    (unwind-protect
        (progn
          (while (and (eq (process-status proc) 'connect) (< (float-time) deadline))
            (accept-process-output nil 0.1))
          (pcase (process-status proc)
            ('open nil)
            ('connect (format "no answer within %d seconds" efrit-doctor--probe-seconds))
            (status (or event (format "%s" status)))))
      (delete-process proc))))

;;; 5+6. Live request

(defun efrit-doctor--live-request (with-cache callback)
  "POST a one-token request; CALLBACK gets (STATUS . DETAIL).
STATUS is `ok', `http', or `net'.  With WITH-CACHE the system prompt
carries a cache_control block, which is the caching probe."
  (require 'efrit-api)
  (let* ((efrit-api-prompt-caching with-cache)
         (system "You are a connectivity probe. Reply with the single word: pong")
         (req `(("model" . ,efrit-default-model)
                ("max_tokens" . 5)
                ("system" . ,(efrit-api-cacheable-system system))
                ("messages" . [(("role" . "user") ("content" . "ping"))])))
         (done nil))
    (efrit-api-request-async
     req
     (lambda (resp)
       (setq done t)
       (funcall callback (cons 'ok (or (ignore-errors
                                         (gethash "text" (aref (gethash "content" resp) 0)))
                                       "(no text)"))))
     (lambda (msg)
       (setq done t)
       (funcall callback (cons (if (string-match-p "HTTP\\|API Error" msg) 'http 'net) msg))))
    (with-timeout (efrit-doctor-timeout
                   (unless done (funcall callback (cons 'net "timed out"))))
      (while (not done) (accept-process-output nil 0.1)))))

(defun efrit-doctor--check-live ()
  (efrit-doctor--layer "Live request"
    (let (result)
      (efrit-doctor--live-request nil (lambda (r) (setq result r)))
      (pcase (car result)
        ('ok (efrit-doctor--ok (format "Model %s answered: %S" efrit-default-model
                                       (string-trim (cdr result)))))
        ('http
         (let ((m (cdr result)))
           (cond
            ((string-match-p "401\\|authentication\\|invalid x-api-key\\|Unauthorized" m)
             (efrit-doctor--fail "Endpoint rejected the credentials (401)"
                                 (format "%s\nKey resolves locally but the server refuses it: expired/rotated key, wrong auth scheme (%s), or wrong environment." m efrit-api-auth-scheme)))
            ((efrit-models-model-error-p m)
             (efrit-doctor--fail (format "Model %s not available at this endpoint" efrit-default-model)
                                 (format "%s\nGateways expose their own model ids and per-key entitlements.  Pick one that answers here." m)
                                 "Select a working model"
                                 (lambda () (efrit-select-model t))))
            ((string-match-p "404" m)
             (efrit-doctor--fail "404 from endpoint"
                                 (format "%s\nThe base URL is probably wrong (does the gateway need a path prefix?)." m)))
            ((string-match-p "403" m)
             (efrit-doctor--fail "403 Forbidden" (format "%s\nKey valid but not entitled to this model/route." m)))
            ;; Unclassified but names a model: still offer the picker,
            ;; since gateways phrase entitlement errors many ways
            ((string-match-p "model" m)
             (efrit-doctor--fail "API request failed (mentions the model)" m
                                 "Select a working model"
                                 (lambda () (efrit-select-model t))))
            (t (efrit-doctor--fail "API request failed" m)))))
        (_ (efrit-doctor--fail "No response" (format "%s\nNetwork-level failure after the TLS probe succeeded: proxy in the middle, or the endpoint hung." (cdr result))))))
    ;; Caching probe only if the plain request worked and caching is on
    (when (and efrit-api-prompt-caching
               (eq (car (car efrit-doctor--findings)) 'ok))
      (let (result)
        (efrit-doctor--live-request t (lambda (r) (setq result r)))
        (if (eq (car result) 'ok)
            (efrit-doctor--ok "Endpoint accepts cache_control (prompt caching works)")
          (efrit-doctor--warn "Endpoint rejects cache_control"
                              (format "%s\nefrit-api-prompt-caching is on; every real request will fail like this." (cdr result))
                              "Disable prompt caching" (lambda () (setq efrit-api-prompt-caching nil))))))))

;;; 7. Sandbox and data

(defun efrit-doctor--check-sandbox ()
  (efrit-doctor--layer "Sandbox"
    (let* ((root (efrit-tool--get-project-root))
           (remote (file-remote-p root)))
      (efrit-doctor--info (format "Project root: %s%s" (abbreviate-file-name root)
                                  (cond (efrit-project-root " (efrit-project-root)")
                                        ((project-current) " (project.el)")
                                        (t " (default-directory fallback)"))))
      (unless (file-directory-p root)
        (efrit-doctor--fail "Project root does not exist" root))
      (when (and (not efrit-project-root) (not (project-current)))
        (efrit-doctor--info "No project detected here"
                            "Tools will be sandboxed to default-directory.  Run efrit from inside a project, or set efrit-project-root."))
      (if efrit-project-sandbox
          (efrit-doctor--ok "Path sandbox enabled")
        (efrit-doctor--warn "efrit-project-sandbox is nil"
                            "File tools may touch anything on disk." "Enable sandbox"
                            (lambda () (setq efrit-project-sandbox t))))
      (when remote (efrit-doctor--info (format "Root is remote via Tramp: %s" remote))))
    (let ((d (expand-file-name efrit-data-directory)))
      (cond ((not (file-directory-p d))
             (efrit-doctor--warn "Data directory missing" d "Create it"
                                 (lambda () (efrit-config--ensure-directories))))
            ((not (file-writable-p d))
             (efrit-doctor--fail "Data directory not writable" d))
            (t (efrit-doctor--ok (format "Data directory: %s" (abbreviate-file-name d))))))
    (efrit-doctor--check-old-image-cache)))

(defconst efrit-doctor--old-image-cache-name "efrit-images"
  "Name of the image cache directory under `temporary-file-directory' before it moved.")

(defun efrit-doctor--check-old-image-cache ()
  "Say so when the image cache's former place still holds files.
The cache lives under `efrit-data-directory'/images now; what is left
in the shared temporary directory is dead weight nobody prunes."
  (let* ((old (expand-file-name efrit-doctor--old-image-cache-name temporary-file-directory))
         (files (and (file-directory-p old) (directory-files old t "\\`[^.]" t))))
    (when files
      (efrit-doctor--warn (format "The image cache moved to %s"
                                  (abbreviate-file-name (expand-file-name "images" efrit-data-directory)))
                          (format "%d file(s) are left in the old cache %s; efrit no longer reads or prunes them."
                                  (length files) (abbreviate-file-name old))
                          "Delete the old cache"
                          (lambda () (delete-directory old t))))))

;;; 8. Tramp

(defun efrit-doctor--check-tramp ()
  (efrit-doctor--layer "Tramp"
    (let* ((root (efrit-tool--get-project-root))
           (remote (file-remote-p root)))
      (if (not remote)
          (efrit-doctor--info "Project root is local; Tramp checks skipped"
                              "Open a /ssh: file and rerun to verify remote tooling.")
        ;; git is not needed: version control goes through VC
        (dolist (prog '("sh" "rg"))
          (if (efrit-tool-executable-find prog root)
              (efrit-doctor--ok (format "%s found on %s" prog remote))
            (if (equal prog "rg")
                (efrit-doctor--warn (format "rg not on remote PATH (%s)" remote)
                                    "search_content will use the slow elisp fallback over Tramp.  Install ripgrep remotely, or extend tramp-remote-path.")
              (efrit-doctor--fail (format "%s not on remote PATH (%s)" prog remote)
                                  "Remote tools cannot run.  Check tramp-remote-path (try adding 'tramp-own-remote-path)."))))
        (let ((default-directory root))
          (condition-case err
              (with-temp-buffer
                (if (eq 0 (process-file "sh" nil t nil "-c" "echo efrit-ok"))
                    (efrit-doctor--ok "process-file runs on the remote host")
                  (efrit-doctor--fail "process-file returned non-zero" (buffer-string))))
            (error (efrit-doctor--fail "process-file failed" (error-message-string err)))))))))

;;; 9. Permissions

(defun efrit-doctor--check-sandbox-scope ()
  (efrit-doctor--layer "Sandbox scope"
    (require 'efrit-sandbox-store)
    (if (not efrit-sandbox-enabled)
        (efrit-doctor--fail "Scope sandbox is OFF"
                            "Every tool -- eval_sexp, shell_exec, file writes anywhere -- runs unchecked.  Only the legacy per-call permission prompt stands between the model and your disk."
                            "Enable sandbox" (lambda () (setq efrit-sandbox-enabled t)))
      (let* ((root (efrit-sandbox-project-root))
             (file (efrit-sandbox-store-file root))
             (grants (progn (efrit-sandbox-store-ensure-loaded root) (efrit-sandbox-grants root)))
             (project (cl-remove-if-not (lambda (g) (eq (plist-get g :scope) 'project)) grants))
             (session (cl-remove-if-not (lambda (g) (eq (plist-get g :scope) 'session)) grants)))
        (efrit-doctor--ok (format "Sandbox on: read inside %s by default" (abbreviate-file-name root)))
        (efrit-doctor--check-project-files root)
        (efrit-doctor--info (format "%d project grant(s) in %s, %d session grant(s)"
                                    (length project)
                                    (if (file-exists-p file) (abbreviate-file-name file) "(no file yet)")
                                    (length session))
                            (if grants
                                (mapconcat (lambda (g) (format "%s %s %s" (plist-get g :scope) (plist-get g :cap)
                                                               (let ((tg (plist-get g :target)))
                                                                 (if (eq tg t) "" (efrit-sandbox--target-label tg)))))
                                           grants "\n")
                              "M-x efrit-permissions to review, add or edit grants."))
        (when (and (file-exists-p file) (/= (logand (file-modes file) #o077) 0))
          (efrit-doctor--warn (format "%s is group/world readable" (abbreviate-file-name file))
                              "It lists what the model may touch; keep it private." "chmod 600"
                              (lambda () (set-file-modes file #o600))))
        (dolist (g project)
          (when (and (eq (plist-get g :cap) 'shell) (eq (plist-get g :target) t))
            (efrit-doctor--warn "Project grant: any shell command"
                                "Every shell line runs without asking (always-ask lines excepted).  Replace it with per-command grants in M-x efrit-permissions."))
          (when (and (memq (plist-get g :cap) '(read write))
                     (stringp (plist-get g :target))
                     (member (plist-get g :target)
                             (list "/" (efrit-sandbox-canonical "~"))))
            (efrit-doctor--warn (format "Project grant: %s under %s" (plist-get g :cap) (plist-get g :target))
                                "That is the whole filesystem / home directory.  Narrow it in M-x efrit-permissions.")))
        (unless (or (null efrit-sandbox-request-function)
                    (functionp efrit-sandbox-request-function))
          (efrit-doctor--fail "efrit-sandbox-request-function is not a function"
                              "Requests would all be denied."))
        (when (null efrit-sandbox-request-function)
          (efrit-doctor--warn "No sandbox prompt installed"
                              "Anything outside the default scope is silently denied.  (require 'efrit-sandbox-ui) installs the prompt."
                              "Install prompt"
                              (lambda () (require 'efrit-sandbox-ui)
                                (setq efrit-sandbox-request-function #'efrit-sandbox-ui-prompt))))
        (efrit-doctor--check-trusted-content root)))))

(defun efrit-doctor--refresh-project-file (root name)
  "Make the reader of ROOT's `.efrit/NAME' read it again at its next use."
  (cond
   ((equal name efrit-settings-file-name) (efrit-settings-forget root))
   ((equal name efrit-settings-grants-file-name)
    (require 'efrit-sandbox-store)
    (efrit-sandbox-store-forget root))
   ((equal name efrit-settings-tools-file-name)
    (require 'efrit-tool-defs)
    (efrit-tool-defs-load root t))))

(defun efrit-doctor--confirm-project-file (root name)
  "Ask about ROOT's `.efrit/NAME' and, on a yes, make its reader read it again."
  (when (efrit-settings-confirm-project-file root name)
    (efrit-doctor--refresh-project-file root name)))

(defun efrit-doctor--check-project-files (root)
  "One row per `.efrit/' file of ROOT that efrit has but does not honour.
A file in an unregistered project is ignored until the project is
registered; one whose content is not the content last confirmed is
ignored until the user confirms it (`efrit-settings-file-honoured-p').
Each row's fix leads to the confirmation prompt, which shows the
file: the register button does not bless the files unseen, it
registers the root and then asks about each file present."
  (dolist (name efrit-settings-project-file-names)
    (let ((shown (abbreviate-file-name (efrit-settings-project-file root name))))
      (pcase (efrit-settings-file-status root name)
        ('untrusted
         (efrit-doctor--warn (format "%s is present but the project is not registered: it is ignored" shown)
                             (format "efrit registers a project when it saves a grant or a setting there; a file that came with the checkout counts for nothing until then.  The button registers %s and asks about each .efrit file, showing it, as M-x efrit-settings-trust-project does."
                                     (abbreviate-file-name root))
                             "Register this project and confirm its files"
                             (lambda ()
                               (dolist (n (efrit-settings-trust-project root t))
                                 (efrit-doctor--refresh-project-file root n)))))
        ('unconfirmed
         (let ((confirmed-before (efrit-settings-confirmed-hash root name)))
           (efrit-doctor--warn (format "%s %s: it is ignored until confirmed" shown
                                       (if confirmed-before "changed since it was confirmed" "was never confirmed"))
                               (if confirmed-before
                                   "The content differs from the one you confirmed (a pull, or a hand edit outside efrit).  The confirmation prompt shows the difference; a no leaves it ignored."
                                 "The project is registered but this file was not confirmed on this machine.  The confirmation prompt shows the file; a no leaves it ignored.")
                               "Confirm now"
                               (lambda () (efrit-doctor--confirm-project-file root name)))))))))

(declare-function trusted-content-p "files")

(defun efrit-doctor--project-trusted-p (root)
  "Non-nil when a file under ROOT counts as trusted content, or `n/a' before Emacs 30.
Judged as `trusted-content-p' would judge a buffer visiting such a file."
  (if (not (fboundp 'trusted-content-p))
      'n/a
    (with-temp-buffer
      (let ((buffer-file-truename (file-truename (expand-file-name "efrit-doctor-probe.el" root))))
        (and (trusted-content-p) t)))))

(defun efrit-doctor--check-trusted-content (root)
  "Warn when Emacs will not run Flymake's elisp backends on ROOT's files.
Since Emacs 30 `flymake--run-backend' refuses a backend on untrusted
content (`trusted-content-p'), disables it, and says so once in the
echo area; the buffer shows no diagnostic, and efrit's new-diagnostics
note after an edit has nothing to report.  Three live drives read that
as a slow checker (2026-12-09/10)."
  (when (eq nil (efrit-doctor--project-trusted-p root))
    (efrit-doctor--warn (format "Not trusted content: %s" (abbreviate-file-name root))
                        (concat "Emacs 30+ runs Flymake's elisp backends (byte-compile, checkdoc) only on files under `trusted-content', and disables them elsewhere with a one-line message.  "
                                "Edits to .el files here come back without the new-diagnostics note and get_diagnostics sees nothing from Flymake.  "
                                "If you trust this project, add its directory (with a trailing slash) to `trusted-content'."))))

(defvar diff-command)
(declare-function efrit-vcs--diff-files "efrit-vcs" (old-file new-file command switches))
(declare-function efrit-vcs--unified-switches "efrit-vcs" ())
(declare-function efrit-vcs--diff-failed-p "efrit-vcs" (raw))
(declare-function efrit-vcs--first-output-line "efrit-vcs" (raw))

(defun efrit-doctor--check-diff-command ()
  "Warn when the user's `diff-command' cannot diff two files.
efrit's edit history, rewrite preview and edit results go through
`diff-no-select'.  One Emacs had `diff-command' set to \"git\": every
such diff was git's usage text (2026-12-10).  efrit falls back to
plain `diff -u' and logs it once; this says so up front."
  (require 'efrit-vcs)
  (let* ((old (make-temp-file "efrit-doctor-old-"))
         (new (make-temp-file "efrit-doctor-new-"))
         (raw (unwind-protect
                  (progn (with-temp-file old (insert "a\n"))
                         (with-temp-file new (insert "b\n"))
                         (condition-case err
                             (efrit-vcs--diff-files old new diff-command (efrit-vcs--unified-switches))
                           (error (format "\n%s" (error-message-string err)))))
                (ignore-errors (delete-file old))
                (ignore-errors (delete-file new)))))
    (if (efrit-vcs--diff-failed-p raw)
        (efrit-doctor--warn (format "diff-command %S cannot diff two files" diff-command)
                            (format "It said: %s.  efrit's edit history, rewrite preview and edit_file results use `diff-no-select'; efrit runs plain `diff -u' instead and logs it once.  Set `diff-command' to a diff program (\"diff\")."
                                    (efrit-vcs--first-output-line raw)))
      (efrit-doctor--ok (format "diff-command %S diffs" diff-command)))))

(defun efrit-doctor--check-review ()
  (efrit-doctor--layer "Review"
    (if (not (efrit-review-enabled-p))
        (let ((project-off (not (eq (plist-get (efrit-review-project-override) :enabled) 'unset))))
          (efrit-doctor--warn (if project-off
                                  "Second-model review is off for this project"
                                "Second-model review is off")
                              (if project-off
                                  "The project's .efrit/settings.json turns it off.  Change it in M-x efrit-permissions."
                                "Write/exec tool calls run without a reviewer call judging them against your request first.  On by default; you turned it off.")
                              "Enable review"
                              (if project-off
                                  (lambda () (efrit-review-set-project-override
                                              'unset (plist-get (efrit-review-project-override) :classes)))
                                (lambda () (setq efrit-review-enabled t)))))
      (let ((model (or efrit-review-model efrit-default-model)))
        (efrit-doctor--ok (format "Review on: %s judges %s tool calls%s"
                                  model
                                  (mapconcat #'symbol-name (efrit-review-effective-classes) "/")
                                  (if (plist-get (efrit-review-project-override) :classes)
                                      " (project override)" "")))
        (when (equal model efrit-default-model)
          (efrit-doctor--info "Reviewer is the same model as the proposer"
                              "It catches slips and misread intent, not shared misjudgement.  Set efrit-review-model to a different model for a more independent second opinion."))
        (when (eq (efrit-review-failure-policy '(exec)) 'approve)
          (efrit-doctor--warn "A failed review call approves shell and eval calls"
                              "efrit-review-on-failure approves exec on a review outage: a shell command nobody reviewed runs anyway.  The default rejects exec and approves the rest."
                              "Reject exec on failure"
                              (lambda () (setq efrit-review-on-failure '((exec . reject) (t . approve))))))
        (when (< efrit-review-max-rejections 1)
          (efrit-doctor--fail "efrit-review-max-rejections is below 1"
                              "Every rejection would hand the turn to you at once; the proposer never gets to revise."
                              "Set to 2" (lambda () (setq efrit-review-max-rejections 2))))))
    ;; package review (Emacs 31's package-review, or on demand)
    (cond
     ((not (fboundp 'package-review))
      (efrit-doctor--info "Package review: this Emacs has no package-review (needs 31)"
                          "M-x efrit-review-package still reviews an installed package on demand, and M-x efrit-review-all-packages reviews everything installed."))
     ((not (bound-and-true-p efrit-package-review-mode))
      (efrit-doctor--warn "Package review off"
                          "M-x efrit-package-review-mode has a model read each incoming package (source, diff, changelog) and report risks before package.el asks you."
                          "Turn on" (lambda () (require 'efrit-package-review) (efrit-package-review-mode 1))))
     ((null (bound-and-true-p package-review-policy))
      (efrit-doctor--warn "Package review mode is on but package-review-policy is nil"
                          "package.el never calls the review, so efrit never sees a package."
                          "Review all packages" (lambda () (setq package-review-policy t))))
     (t
      (efrit-doctor--ok (format "Package review on: %s reviews packages matching %S"
                                (if (fboundp 'efrit-package-review-model) (efrit-package-review-model) "?")
                                package-review-policy))
      (when (and (boundp 'efrit-package-review-action)
                 (eq efrit-package-review-action 'auto-approve-clean))
        (efrit-doctor--info "A clean verdict installs without asking"
                            "efrit-package-review-action is auto-approve-clean; flagged packages still ask."))))))

(defun efrit-doctor--check-permissions ()
  (efrit-doctor--layer "Permissions"
    (cond
     ((bound-and-true-p efrit-sandbox-enabled)
      (efrit-doctor--info "Per-call permission prompt inactive: the scope sandbox owns consent"))
     ((null efrit-permission-policy)
      (efrit-doctor--warn "Permission policy is nil"
                          "Every tool, including eval_sexp and shell_exec, runs without asking."
                          "Use default '(write exec)"
                          (lambda () (setq efrit-permission-policy '(write exec)))))
     ((cl-every (lambda (c) (memq c '(write exec))) efrit-permission-policy)
      (efrit-doctor--ok (format "Permission policy: %S" efrit-permission-policy)))
     (t (efrit-doctor--fail (format "Bad efrit-permission-policy %S" efrit-permission-policy)
                            "Only 'write and 'exec are meaningful.")))
    (when efrit-permission-responder-function
      (if (functionp efrit-permission-responder-function)
          (condition-case err
              (let ((r (funcall efrit-permission-responder-function
                                `((:tool . "eval_sexp") (:class . exec)
                                  (:input . ,(make-hash-table :test 'equal))
                                  (:summary . "(doctor probe)")
                                  (:project-root . ,default-directory)
                                  (:session-id . "doctor")))))
                (if (memq r '(nil allow deny allow-tool allow-all))
                    (efrit-doctor--ok (format "Responder callable; probe returned %S" r))
                  (efrit-doctor--fail (format "Responder returned unexpected %S" r)
                                      "Must return allow/deny/allow-tool/allow-all or nil.")))
            (error (efrit-doctor--fail "Responder signalled on a probe" (error-message-string err))))
        (efrit-doctor--fail "efrit-permission-responder-function is not a function" "")))))

;;; 10. Context and prompt hooks

(defun efrit-doctor--check-context ()
  (efrit-doctor--layer "Context"
    (let ((bad (cl-remove-if (lambda (s) (or (functionp s)
                                             (assq s efrit-context--builtin-sources)))
                             efrit-context-sources)))
      (when bad (efrit-doctor--warn (format "Unknown context sources: %S" bad)
                                    "They are silently skipped.")))
    (if (null efrit-context-sources)
        (efrit-doctor--info "Proactive editor context disabled" "efrit-context-sources is nil.")
      (let ((snap (efrit-context-snapshot (efrit-context-target-buffer))))
        (if snap
            (efrit-doctor--ok (format "Editor context renders (%d chars)" (length snap)))
          (efrit-doctor--warn "Editor context produced nothing" "All sources returned nil for the current buffer."))))
    (dolist (fn efrit-system-prompt-functions)
      (condition-case err
          (let ((r (funcall fn "doctor")))
            (unless (or (null r) (stringp r))
              (efrit-doctor--warn (format "Prompt hook %S returned %s" fn (type-of r)) "Must return a string or nil.")))
        (error (efrit-doctor--warn (format "Prompt hook %S signalled" fn) (error-message-string err)))))
    (when efrit-system-prompt-functions
      (efrit-doctor--ok (format "%d system-prompt hook(s) callable" (length efrit-system-prompt-functions))))
    ;; Instruction files (AGENTS.md / CLAUDE.md), layered like Claude Code
    (let* ((located (efrit-instructions-locate))
           (text (and located (efrit-instructions-text))))
      (cond
       ((null located)
        (efrit-doctor--info "No AGENTS.md / CLAUDE.md applies"
                            (format "Looked in the user files, each directory above the project, and the project root for %s."
                                    (mapconcat #'identity efrit-instructions-files ", "))))
       (t
        (efrit-doctor--ok (format "%d instruction file(s), %d chars in the prompt"
                                  (length located) (length (or text "")))
                          (mapconcat (lambda (e) (format "%-9s %s" (cdr e) (abbreviate-file-name (car e))))
                                     located "\n"))
        (when (and text (string-match-p "\\[omitted:" text))
          (efrit-doctor--warn "Instruction files exceed efrit-instructions-max-total-size"
                              "Less specific files were replaced by a stub.  Raise the limit or shorten the files."))
        (when (and text (string-match-p "\\[import not found:" text))
          (efrit-doctor--warn "An @import in an instruction file points at a missing file"
                              "M-x efrit-instructions-show lists the imports as the model sees them.")))))))

;;; 11. UI

(defun efrit-doctor--check-transport ()
  (efrit-doctor--layer "Transport"
    (if (not (bound-and-true-p efrit-api-streaming))
        (efrit-doctor--info "Streaming transport off; using url-retrieve"
                            "Responses render only when complete and cannot be cancelled mid-flight.  Set efrit-api-streaming to t (needs curl).")
      (let ((curl (executable-find (symbol-value 'efrit-api-stream-curl-program))))
        (if (not curl)
            (efrit-doctor--fail (format "efrit-api-streaming is on but %s is not found"
                                        (symbol-value 'efrit-api-stream-curl-program))
                                "Install curl or set efrit-api-streaming to nil."
                                "Disable streaming" (lambda () (setq efrit-api-streaming nil)))
          (let ((ver (with-temp-buffer
                       (call-process curl nil t nil "--version")
                       (buffer-substring (point-min) (line-end-position)))))
            (efrit-doctor--ok (format "Streaming via %s" ver))
            ;; --fail-with-body needs curl 7.76+
            (when (and (string-match "curl \\([0-9]+\\)\\.\\([0-9]+\\)" ver)
                       (version< (format "%s.%s" (match-string 1 ver) (match-string 2 ver)) "7.76"))
              (efrit-doctor--fail "curl too old for --fail-with-body (needs 7.76+)"
                                  "Upgrade curl or disable streaming."
                                  "Disable streaming" (lambda () (setq efrit-api-streaming nil))))))))))

(declare-function efrit-emacs-index-status "efrit-emacs-index")
(declare-function efrit-emacs-index-rebuild "efrit-emacs-index")

(defun efrit-doctor--check-emacs-index ()
  (efrit-doctor--layer "Emacs library index"
    (if (not (require 'efrit-emacs-index nil t))
        (efrit-doctor--warn "efrit-emacs-index not loadable" "lisp/core/ is incomplete.")
      (let ((st (efrit-emacs-index-status)))
        (cond
         ((plist-get st :problem)
          (efrit-doctor--warn "No index"
                              (concat (plist-get st :problem)
                                      ".  The index is advisory: library_profile, info_lookup and the sandbox's library rules work without it, knowing less.")
                              "Build one for this Emacs now"
                              (lambda () (efrit-emacs-index-rebuild))))
         ((not (plist-get st :matches))
          (efrit-doctor--warn (format "Index built for Emacs %s, this is %s" (plist-get st :emacs) emacs-version)
                              (format "%s.  Most of it still holds; options and nodes added since are missing." (abbreviate-file-name (plist-get st :file)))
                              "Rebuild for this Emacs"
                              (lambda () (efrit-emacs-index-rebuild))))
         (t (efrit-doctor--ok (format "%d libraries, %d manuals" (plist-get st :libraries) (plist-get st :manuals))
                              (format "Emacs %s%s, built %s, %s" (plist-get st :emacs)
                                      (if (plist-get st :revision) (format " (%s)" (plist-get st :revision)) "")
                                      (plist-get st :built) (abbreviate-file-name (plist-get st :file))))))))))

(defun efrit-doctor--check-ui ()
  (efrit-doctor--layer "UI"
    (if (fboundp 'efrit-agent-mode)
        (efrit-doctor--ok "efrit-agent-mode available (M-x efrit)")
      (efrit-doctor--warn "efrit-agent not loaded" "(require 'efrit) or M-x efrit will autoload it."))
    (when (boundp 'efrit-agent-header-style)
      (pcase efrit-agent-header-style
        ('graphical
         (cond ((not (display-graphic-p))
                (efrit-doctor--info "Graphical header requested on a text terminal; text header will be used"))
               ((not (image-type-available-p 'svg))
                (efrit-doctor--warn "Graphical header requested but this Emacs has no SVG support"
                                    "Falls back to the text header.  Rebuild with librsvg, or set efrit-agent-header-style to 'text."
                                    "Use text header" (lambda () (setq efrit-agent-header-style 'text))))
               (t (efrit-doctor--ok "SVG header supported"))))
        (s (efrit-doctor--ok (format "Header style: %s" s)))))
    (when (and (fboundp 'efrit-setup-keybindings) (boundp 'efrit-enable-global-keymap)
               (not (symbol-value 'efrit-enable-global-keymap)))
      (efrit-doctor--info "Global keymap disabled" "Set efrit-enable-global-keymap or bind M-x efrit yourself."))))

;;; Sync: several Emacsen, TLS, T3 Code, shared buffers

(declare-function efrit-sync-auth-directory "efrit-sync-auth")
(declare-function efrit-sync-auth-key-file "efrit-sync-auth")
(declare-function efrit-sync-auth-public-key "efrit-sync-auth")
(declare-function efrit-sync-auth-fingerprint "efrit-sync-auth" (public-key-line))
(declare-function efrit-sync-auth-devices "efrit-sync-auth")
(declare-function efrit-sync-auth-device-scopes "efrit-sync-auth" (record))
(declare-function efrit-sync-auth-device-revoked-p "efrit-sync-auth" (record))
(declare-function efrit-sync-host-socket-path "efrit-sync-host")
(declare-function efrit-sync-host-peers "efrit-sync-host")
(declare-function efrit-sync-tls-bind-allowed-p "efrit-sync-tls" (address))
(declare-function efrit-sync-tls-certificate-file "efrit-sync-tls")
(declare-function efrit-sync-tls-certificate-fingerprint "efrit-sync-tls")
(declare-function efrit-sync-peer-links "efrit-sync-peer")
(declare-function efrit-sync-link-name "efrit-sync-peer" (link))
(declare-function efrit-sync-link-scopes "efrit-sync-peer" (link))
(declare-function efrit-sync-share-names "efrit-sync-share")
(defvar efrit-sync-host-mode)
(defvar efrit-sync-ssh-keygen)
(defvar efrit-sync-tls-bind)
(defvar efrit-sync-tls-port)
(defvar efrit-sync-tls--listener)
(defvar efrit-sync-socat-program)
(defvar efrit-sync-openssl-program)
(defvar efrit-data-directory)

(defun efrit-doctor--program-version (program &rest args)
  "The first line PROGRAM prints with ARGS, or nil when it is not found or fails."
  (when-let* ((exe (executable-find program)))
    (with-temp-buffer
      (when (zerop (apply #'call-process exe nil t nil args))
        (string-trim (buffer-substring (point-min) (line-end-position)))))))

(defun efrit-doctor--check-sync ()
  "The pieces the sync layers need, in the order the live test plan uses them."
  (efrit-doctor--layer "Sync"
    (if (not (require 'efrit-sync-auth nil t))
        (efrit-doctor--info "efrit-sync not loadable" "lisp/core/efrit-sync-*.el missing; the several-Emacsen features are off.")
      ;; ssh-keygen -Y: OpenSSH 8.1 (2019) or later
      (let ((ver (or (efrit-doctor--program-version "ssh" "-V") "")))
        (cond
         ((not (executable-find efrit-sync-ssh-keygen))
          (efrit-doctor--fail (format "%s not found" efrit-sync-ssh-keygen)
                              "Device keys and handshake signatures use ssh-keygen -Y.  Install OpenSSH 8.1+."))
         ((and (string-match "OpenSSH_\\([0-9]+\\)\\.\\([0-9]+\\)" ver)
               (version< (format "%s.%s" (match-string 1 ver) (match-string 2 ver)) "8.1"))
          (efrit-doctor--fail (format "OpenSSH too old for ssh-keygen -Y (%s)" ver) "Needs 8.1 or later."))
         (t (efrit-doctor--ok (format "ssh-keygen with -Y sign/verify (%s)" (if (string-empty-p ver) "version unknown" ver))))))
      ;; the device key
      (let ((key (efrit-sync-auth-key-file)))
        (if (not (file-exists-p key))
            (efrit-doctor--info "No device key yet" "Made on the first efrit-sync-host-mode or efrit-sync-connect.")
          (let ((modes (file-modes key)))
            (if (/= 0 (logand modes #o077))
                (efrit-doctor--fail (format "Device key %s is mode %o" (abbreviate-file-name key) modes)
                                    "The private key must be 0600." "chmod 600" (lambda () (set-file-modes key #o600)))
              (efrit-doctor--ok (format "Device key %s" (efrit-sync-auth-fingerprint (efrit-sync-auth-public-key)))
                                (abbreviate-file-name key))))))
      ;; the host side
      (when (require 'efrit-sync-host nil t)
        (let ((path (efrit-sync-host-socket-path)))
          (if (bound-and-true-p efrit-sync-host-mode)
              (let ((modes (and (file-exists-p path) (file-modes path))))
                (if (and modes (/= 0 (logand modes #o077)))
                    (efrit-doctor--fail (format "Host socket %s is mode %o" (abbreviate-file-name path) modes)
                                        "Anyone on this machine could connect; it must be 0600.")
                  (efrit-doctor--ok (format "Hosting on %s, %d peer(s) connected" (abbreviate-file-name path)
                                            (length (efrit-sync-host-peers))))))
            (efrit-doctor--info "Not hosting" (format "M-x efrit-sync-host-mode listens on %s" (abbreviate-file-name path)))))
        (let* ((devices (efrit-sync-auth-devices))
               (live (cl-remove-if #'efrit-sync-auth-device-revoked-p devices)))
          (if (null devices)
              (efrit-doctor--info "No paired devices" "M-x efrit-sync-pair shows a code for another Emacs or for efrit-acp.")
            (efrit-doctor--ok (format "%d paired device(s), %d revoked" (length live) (- (length devices) (length live)))
                              (mapconcat (lambda (d) (format "%s: %s" (alist-get 'label d)
                                                             (string-join (efrit-sync-auth-device-scopes d) " ")))
                                         live "\n")))))
      ;; TLS, when asked for
      (when (and (boundp 'efrit-sync-tls-bind) efrit-sync-tls-bind (require 'efrit-sync-tls nil t))
        (cond
         ((not (efrit-sync-tls-bind-allowed-p efrit-sync-tls-bind))
          (efrit-doctor--fail (format "efrit-sync-tls-bind is %s" efrit-sync-tls-bind)
                              "Every-interface addresses are refused; use a loopback or VPN address of this machine."))
         ((not (executable-find efrit-sync-socat-program))
          (efrit-doctor--fail (format "%s not found" efrit-sync-socat-program) "The TLS listener is socat in front of the Unix socket."))
         ((not (executable-find efrit-sync-openssl-program))
          (efrit-doctor--fail (format "%s not found" efrit-sync-openssl-program) "The self-signed certificate is made with openssl."))
         (t
          (efrit-doctor--ok (format "TLS listener %s:%d (%s)" efrit-sync-tls-bind efrit-sync-tls-port
                                    (if (and (boundp 'efrit-sync-tls--listener) (process-live-p efrit-sync-tls--listener)) "up" "not running"))
                            (if (file-exists-p (efrit-sync-tls-certificate-file))
                                (format "certificate fingerprint %s…" (substring (efrit-sync-tls-certificate-fingerprint) 0 16))
                              "no certificate yet; made when the listener starts"))
          (unless (gnutls-available-p)
            (efrit-doctor--warn "This Emacs has no GnuTLS" "It can host over TLS (socat does the TLS) but cannot connect to a TLS host.")))))
      ;; the peer side
      (when (require 'efrit-sync-peer nil t)
        (let ((links (efrit-sync-peer-links)))
          (when links
            (efrit-doctor--ok (format "%d link(s) up" (length links))
                              (mapconcat (lambda (l) (format "%s: %s" (efrit-sync-link-name l)
                                                             (string-join (efrit-sync-link-scopes l) " ")))
                                         links "\n")))))
      ;; shared buffers
      (when (and (require 'efrit-sync-share nil t) (efrit-sync-share-names))
        (efrit-doctor--ok (format "Sharing %s" (string-join (efrit-sync-share-names) ", "))))
      ;; T3 Code: what the client and the provider shim need
      (let ((t3dir (expand-file-name "t3" efrit-data-directory)))
        (when (file-directory-p t3dir)
          (let ((creds (directory-files t3dir nil "\\.json\\'")))
            (dolist (f creds)
              (let ((modes (file-modes (expand-file-name f t3dir))))
                (when (/= 0 (logand modes #o077))
                  (efrit-doctor--fail (format "T3 token %s is mode %o" f modes) "Access tokens must be 0600."))))
            (when creds
              (efrit-doctor--ok (format "T3 Code token(s) for %s" (mapconcat #'file-name-sans-extension creds ", ")))))))
      (let ((shim (and (locate-library "efrit")
                       (expand-file-name "../bin/efrit-acp" (file-name-directory (locate-library "efrit"))))))
        (cond
         ((not (and shim (file-exists-p shim)))
          (efrit-doctor--info "No bin/efrit-acp" "The T3 Code provider shim is not in this checkout (it is not part of the repository)."))
         ((not (file-executable-p shim))
          (efrit-doctor--fail "bin/efrit-acp is not executable" "T3 spawns it directly." "chmod +x" (lambda () (set-file-modes shim #o755))))
         ((not (executable-find "python3"))
          (efrit-doctor--fail "python3 not found" "bin/efrit-acp is a Python 3 script."))
         (t (efrit-doctor--ok (format "bin/efrit-acp with %s" (or (efrit-doctor--program-version "python3" "--version") "python3")))))))))

;;; Report

(defun efrit-doctor--insert-report (live)
  (let* ((findings (reverse efrit-doctor--findings))
         (fails (cl-count 'fail findings :key #'car))
         (warns (cl-count 'warn findings :key #'car)))
    (insert (propertize "Efrit doctor\n" 'face 'bold))
    (insert (format "%s  •  Emacs %s  •  %s\n"
                    (format-time-string "%Y-%m-%d %H:%M") emacs-version
                    (if live "with live API check" "static checks only (C-u for live check)")))
    ;; Which doctor is this?  Stale .elc and half-reloaded sessions are
    ;; the most common reason a fix "isn't there".
    (let* ((src (or (symbol-file 'efrit-doctor 'provide) (locate-library "efrit-doctor") "?"))
           (el (and (string-suffix-p ".elc" src) (substring src 0 -1))))
      (insert (propertize
               (format "doctor source: %s (%s)%s\n\n"
                       (abbreviate-file-name src)
                       (format-time-string "%Y-%m-%d %H:%M"
                                           (file-attribute-modification-time (file-attributes src)))
                       (if (and el (file-exists-p el) (file-newer-than-file-p el src))
                           "  STALE .elc -- the .el is newer; M-x load-file it or make compile"
                         ""))
               'face 'shadow)))
    (dolist (f findings)
      (pcase-let ((`(,level ,title ,detail ,fix-label ,fix-fn) f))
        (insert (propertize (pcase level ('ok "  ✓ ") ('warn "  ⚠ ") ('fail "  ✗ ") (_ "  · "))
                            'face (pcase level ('ok 'success) ('warn 'warning) ('fail 'error) (_ 'shadow))))
        (insert title)
        (when (and fix-label fix-fn)
          (insert "  ")
          (insert-text-button (format "[%s]" fix-label)
                              'action (lambda (_)
                                        (funcall fix-fn)
                                        (message "Applied: %s — rerunning doctor" fix-label)
                                        (efrit-doctor live))
                              'follow-link t
                              'help-echo "Apply this fix and rerun"))
        (insert "\n")
        (when (and detail (not (string-empty-p detail)))
          (dolist (line (split-string detail "\n"))
            (insert (propertize (concat "      " line "\n") 'face 'shadow))))))
    (insert "\n")
    (insert (cond ((> fails 0) (propertize (format "%d problem(s), %d warning(s).  Fix the ✗ items first.\n" fails warns) 'face 'error))
                  ((> warns 0) (propertize (format "No blockers; %d warning(s) worth a look.\n" warns) 'face 'warning))
                  (t (propertize "Everything checks out.  M-x efrit to start.\n" 'face 'success))))
    (insert (propertize "\nFix buttons only change the running Emacs; put the corresponding setq in your init file to keep them.\n" 'face 'shadow))))

;;;###autoload
(defun efrit-doctor (&optional live)
  "Verify every layer of the efrit configuration and suggest fixes.
With a prefix argument LIVE (or when `efrit-doctor-live-checks' is
non-nil), also make a real one-token API request to confirm the key,
endpoint, model and prompt-caching setting work end to end."
  (interactive "P")
  (setq live (or live efrit-doctor-live-checks))
  (setq efrit-doctor--findings nil)
  ;; the checks read the project's .efrit files; an unconfirmed one must
  ;; not open its prompt from inside the report, its row offers that
  (let ((efrit-settings-confirm-inhibited t))
    (efrit-doctor--check-install)
    (efrit-doctor--check-variables)
    (efrit-doctor--check-credentials)
    (efrit-doctor--check-endpoint)
    (when live
      ;; Only worth the tokens if nothing above already failed
      (if (cl-some (lambda (f) (eq (car f) 'fail)) efrit-doctor--findings)
          (efrit-doctor--info "Live request skipped: fix the failures above first")
        (efrit-doctor--check-live)))
    (efrit-doctor--check-transport)
    (efrit-doctor--check-sandbox)
    (efrit-doctor--check-sandbox-scope)
    (efrit-doctor--check-review)
    (efrit-doctor--check-tramp)
    (efrit-doctor--check-permissions)
    (efrit-doctor--check-context)
    (efrit-doctor--check-emacs-index)
    (efrit-doctor--check-ui)
    (efrit-doctor--check-sync))
  (with-current-buffer (get-buffer-create "*efrit-doctor*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (efrit-doctor--insert-report live)
      (goto-char (point-min))
      (special-mode))
    (display-buffer (current-buffer)))
  (let ((fails (cl-count 'fail efrit-doctor--findings :key #'car)))
    (message "efrit-doctor: %s" (if (zerop fails) "OK" (format "%d problem(s)" fails)))
    (zerop fails)))

(provide 'efrit-doctor)

;;; efrit-doctor.el ends here
