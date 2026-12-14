;;; efrit-tool-fetch-url.el --- Fetch URL content tool -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Steve Yegge

;; Author: Steve Yegge <steve.yegge@gmail.com>
;; Keywords: ai, tools, web
;; Version: 0.12.12

;;; Commentary:
;;
;; Tool for fetching content from specific URLs.
;;
;; Use cases:
;; - Fetch documentation pages found via web_search
;; - Read README from GitHub repos
;; - Access API documentation
;;
;; Security:
;; - Domain allowlist by default
;; - Optional per-request confirmation
;; - Configurable security level

;;; Code:

(require 'efrit-tool-utils)
(require 'efrit-sandbox)
(require 'efrit-events)   ; efrit-with-user-waiting
(require 'url)
(require 'url-http)
(require 'url-parse)
(declare-function libxml-parse-html-region "xml.c")
(require 'shr)
(require 'dom)
(require 'cl-lib)
(require 'efrit-api)   ; efrit-api-display-url

;; Declare url-http-target-url which is set during URL fetching
(defvar url-http-target-url nil
  "The URL being fetched in url-http.")

(defconst efrit-fetch-url-max-redirects 5
  "How many redirects one fetch follows.
Each hop is fetched on its own (`url-max-redirections' 0) and its
host goes through the same permission check as the first URL, so an
allowed host cannot redirect the request to a private or refused one.")

;;; Customization

(defcustom efrit-fetch-url-security-level 'allowlist
  "Security level for URL fetching.
Options:
  allowlist - Domains in `efrit-fetch-url-allowed-domains' fetch without
              a prompt; any other domain goes through the sandbox, which
              asks once / this session / this project for that host
              (default)
  confirm - Ask user before each fetch
  open - Fetch any URL (not recommended)"
  :type '(choice (const :tag "Allowlist only" allowlist)
                 (const :tag "Confirm each" confirm)
                 (const :tag "Open (not recommended)" open))
  :group 'efrit-tool-utils)

(defcustom efrit-fetch-url-allowed-domains
  '("gnu.org" "emacs.org" "www.gnu.org"
    "stackoverflow.com" "emacs.stackexchange.com" "stackexchange.com"
    "github.com" "raw.githubusercontent.com" "gist.github.com"
    "gitlab.com"
    "docs.python.org" "developer.mozilla.org" "mdn.io"
    "en.wikipedia.org"
    "melpa.org" "stable.melpa.org"
    "orgmode.org"
    "www.emacswiki.org" "emacswiki.org")
  "List of allowed domains for URL fetching.
Only used when `efrit-fetch-url-security-level' is \\='allowlist."
  :type '(repeat string)
  :group 'efrit-tool-utils)

(defcustom efrit-fetch-url-max-length 50000
  "Maximum content length in characters."
  :type 'integer
  :group 'efrit-tool-utils)

(defcustom efrit-fetch-url-timeout 15
  "Timeout for URL fetches in seconds."
  :type 'integer
  :group 'efrit-tool-utils)

;;; URL Validation

(defun efrit-fetch-url--extract-domain (url)
  "The host of URL as the URL library connects to it, lowercased, or nil.
Parsed, not matched: a hand-rolled \"up to the next slash\" took
\"evil.example?x=.github.com\" for a github.com subdomain."
  (let ((host (url-host (url-generic-parse-url url))))
    (and (stringp host) (not (string-empty-p host)) (downcase host))))

(defun efrit-fetch-url--domain-allowed-p (domain)
  "Check if DOMAIN is in the allowlist."
  (and domain
       (cl-some (lambda (allowed)
                  (let ((allowed (downcase allowed)))
                    (or (string= domain allowed)
                        (string-suffix-p (concat "." allowed) domain))))
                efrit-fetch-url-allowed-domains)))

(defun efrit-fetch-url--check-permission (url)
  "Check if fetching URL is permitted. Return t if allowed, nil otherwise.
May prompt user depending on security level.  A URL without a host, or
an unknown level, is not permitted."
  (let ((domain (efrit-fetch-url--extract-domain url)))
    (and domain
         (pcase efrit-fetch-url-security-level
           ('open t)
           ;; the user's answer takes as long as it takes: the clocks
           ;; stop, so the tool's timeout cannot answer for them
           ('confirm
            (efrit-with-user-waiting
              (y-or-n-p (format "Fetch content from %s? " domain))))
           ;; Not on the list: the sandbox asks for the host, with the usual
           ;; once / session / project scopes, instead of a dead end that
           ;; told the user to edit a variable (2026-09-27)
           ('allowlist
            (or (efrit-fetch-url--domain-allowed-p domain)
                (efrit-sandbox-check 'net (cons 'host domain) "fetch_url" (format "GET %s" url))))
           (_ nil)))))

;;; Content Fetching

(defun efrit-fetch-url--charset-coding-system (content-type-header)
  "The coding system named by the charset= parameter of CONTENT-TYPE-HEADER, else utf-8."
  (or (and (stringp content-type-header)
           (string-match "charset=\"?\\([^\"; \r\n]+\\)" content-type-header)
           (let ((name (intern (downcase (match-string 1 content-type-header)))))
             (and (coding-system-p name) name)))
      'utf-8))

(defun efrit-fetch-url--fetch (url)
  "Fetch URL and return plist with :success, :content, :content-type, :url.
A redirect is not followed here: the plist is (:success nil :redirect
LOCATION ...) and the caller decides, after checking the new host's
permission, whether to fetch it.  The body is decoded by the
response's charset (utf-8 when it names none).  Cookies are neither
sent nor stored: the user's jar is theirs."
  (let* ((start-time (float-time))
         (url-request-extra-headers
          '(("User-Agent" . "Mozilla/5.0 (compatible; Emacs Efrit)")))
         (url-max-redirections 0)
         (buffer (url-retrieve-synchronously url t t efrit-fetch-url-timeout)))
    (if (not buffer)
        (list :success nil
              :error (format "No response from %s within %ds (timeout, DNS failure, or connection refused)"
                             (efrit-api-display-url url) efrit-fetch-url-timeout)
              :fetch-time 0)
      (unwind-protect
          (with-current-buffer buffer
            (goto-char (point-min))
            ;; Parse HTTP status
            (if (not (looking-at "HTTP/[0-9.]+ \\([0-9]+\\)"))
                (list :success nil :error "Invalid HTTP response"
                      :fetch-time (- (float-time) start-time))
              (let* ((status (string-to-number (match-string 1)))
                     ;; headers only: a body line that starts with
                     ;; "Location:" is page text
                     (headers-end (save-excursion
                                    (or (re-search-forward "\r?\n\r?\n" nil t) (point-max))))
                     (location (save-excursion
                                 (and (re-search-forward "^Location: \\([^\r\n]+\\)" headers-end t)
                                      (string-trim (match-string 1))))))
                (cond
                 ((and (>= status 300) (< status 400) location)
                  (list :success nil :redirect location :status status
                        :error (format "HTTP %d from %s redirects to %s" status
                                       (efrit-api-display-url url) (efrit-api-display-url location))
                        :fetch-time (- (float-time) start-time)))
                 ((not (and (>= status 200) (< status 300)))
                  (list :success nil
                        :error (format "HTTP %d from %s" status (efrit-api-display-url url))
                        :fetch-time (- (float-time) start-time)))
                 (t
                  ;; Extract content-type and its charset
                  (let ((content-type "text/html")
                        (coding 'utf-8))
                    (when (re-search-forward "^Content-Type: \\([^\r\n]+\\)" headers-end t)
                      (let ((header (match-string 1)))
                        (setq content-type (string-trim (car (split-string header ";"))))
                        (setq coding (efrit-fetch-url--charset-coding-system header))))
                    ;; Move to body
                    (goto-char (point-min))
                    (if (not (re-search-forward "\r?\n\r?\n" nil t))
                        (list :success nil :error "No content body"
                              :fetch-time (- (float-time) start-time))
                      (let ((body (buffer-substring (point) (point-max))))
                        (list :success t
                              :content (if (multibyte-string-p body) body
                                         (decode-coding-string body coding t))
                              :content-type content-type
                              :url url
                              :fetch-time (- (float-time) start-time))))))))))
        (kill-buffer buffer)))))

(defun efrit-fetch-url--fetch-following (url)
  "Fetch URL, following up to `efrit-fetch-url-max-redirects' redirects.
Every hop's host passes `efrit-fetch-url--check-permission' before it
is fetched; a refused hop ends the fetch with :permission-denied."
  (let ((result (efrit-fetch-url--fetch url))
        (current url)
        (hops 0))
    (while (and (plist-get result :redirect) (< hops efrit-fetch-url-max-redirects))
      (setq current (url-expand-file-name (plist-get result :redirect) current))
      (cl-incf hops)
      (setq result
            (if (and (string-match-p "\\`https?://" current)
                     (efrit-fetch-url--check-permission current))
                (efrit-fetch-url--fetch current)
              (list :success nil :permission-denied t :url current
                    :error (format "Redirect to %s not permitted" (efrit-api-display-url current))
                    :fetch-time (plist-get result :fetch-time)))))
    (if (plist-get result :redirect)
        (plist-put result :error (format "Too many redirects (%d), last to %s" hops
                                         (efrit-api-display-url (plist-get result :redirect))))
      result)))

;;; Content Conversion

(defun efrit-fetch-url--html-to-text (html)
  "Convert HTML to plain text using shr."
  (with-temp-buffer
    (insert html)
    (let ((shr-inhibit-images t)
          (shr-use-fonts nil)
          (shr-width 80))
      (shr-render-region (point-min) (point-max)))
    (buffer-string)))

(defun efrit-fetch-url--html-to-markdown (html)
  "Convert HTML to markdown.
Uses pandoc if available, otherwise falls back to simple conversion."
  (if (executable-find "pandoc")
      (with-temp-buffer
        (insert html)
        (if (zerop (call-process-region (point-min) (point-max)
                                        "pandoc" t t nil
                                        "-f" "html" "-t" "markdown"
                                        "--wrap=none"))
            (buffer-string)
          ;; Fallback if pandoc fails
          (efrit-fetch-url--html-to-text html)))
    ;; No pandoc - use simple conversion
    (efrit-fetch-url--simple-html-to-markdown html)))

(defun efrit-fetch-url--simple-html-to-markdown (html)
  "Simple HTML to markdown conversion without pandoc.
Every replacement is literal (FIXEDCASE and LITERAL): the text comes
from the page, and a backslash in it is not a `replace-match'
directive."
  (with-temp-buffer
    (insert html)
    ;; Remove scripts and styles
    (goto-char (point-min))
    (while (re-search-forward "<\\(script\\|style\\)[^>]*>.*?</\\1>" nil t)
      (replace-match "" t t))
    ;; Convert headers
    (goto-char (point-min))
    (while (re-search-forward "<h\\([1-6]\\)[^>]*>\\(.*?\\)</h[1-6]>" nil t)
      (let ((level (string-to-number (match-string 1)))
            (text (match-string 2)))
        (replace-match (concat "\n" (make-string level ?#) " "
                               (efrit-fetch-url--strip-tags text) "\n")
                       t t)))
    ;; Convert links
    (goto-char (point-min))
    (while (re-search-forward "<a[^>]*href=\"\\([^\"]+\\)\"[^>]*>\\(.*?\\)</a>" nil t)
      (let ((url (match-string 1))
            (text (match-string 2)))
        (replace-match (format "[%s](%s)" (efrit-fetch-url--strip-tags text) url) t t)))
    ;; Convert paragraphs
    (goto-char (point-min))
    (while (re-search-forward "<p[^>]*>\\(.*?\\)</p>" nil t)
      (replace-match (concat "\n" (efrit-fetch-url--strip-tags (match-string 1)) "\n") t t))
    ;; Convert code blocks
    (goto-char (point-min))
    (while (re-search-forward "<pre[^>]*>\\(.*?\\)</pre>" nil t)
      (replace-match (concat "\n```\n" (efrit-fetch-url--strip-tags (match-string 1)) "\n```\n") t t))
    ;; Convert inline code
    (goto-char (point-min))
    (while (re-search-forward "<code[^>]*>\\(.*?\\)</code>" nil t)
      (replace-match (concat "`" (efrit-fetch-url--strip-tags (match-string 1)) "`") t t))
    ;; Convert lists
    (goto-char (point-min))
    (while (re-search-forward "<li[^>]*>\\(.*?\\)</li>" nil t)
      (replace-match (concat "\n- " (efrit-fetch-url--strip-tags (match-string 1))) t t))
    ;; Remove remaining tags
    (goto-char (point-min))
    (while (re-search-forward "<[^>]+>" nil t)
      (replace-match "" t t))
    ;; Decode entities
    (goto-char (point-min))
    (while (re-search-forward "&\\([a-z]+\\);" nil t)
      (let ((entity (match-string 1)))
        (replace-match
         (pcase entity
           ("amp" "&") ("lt" "<") ("gt" ">")
           ("quot" "\"") ("apos" "'") ("nbsp" " ")
           (_ " "))
         t t)))
    ;; Clean up whitespace
    (goto-char (point-min))
    (while (re-search-forward "\n\n\n+" nil t)
      (replace-match "\n\n" t t))
    (string-trim (buffer-string))))

(defun efrit-fetch-url--strip-tags (text)
  "Remove HTML tags from TEXT."
  (replace-regexp-in-string "<[^>]+>" "" text))

(defun efrit-fetch-url--extract-title (html)
  "Extract title from HTML."
  (when (string-match "<title[^>]*>\\([^<]+\\)</title>" html)
    (string-trim (match-string 1 html))))

(defun efrit-fetch-url--apply-selector (html selector)
  "Extract content matching CSS SELECTOR from HTML.
Currently supports simple selectors: tag, #id, .class"
  (with-temp-buffer
    (insert html)
    (let ((dom (libxml-parse-html-region (point-min) (point-max))))
      (when dom
        (let ((nodes (cond
                      ;; ID selector
                      ((string-prefix-p "#" selector)
                       (dom-by-id dom (substring selector 1)))
                      ;; Class selector
                      ((string-prefix-p "." selector)
                       (dom-by-class dom (substring selector 1)))
                      ;; Tag selector
                      (t (dom-by-tag dom (intern selector))))))
          (when nodes
            (mapconcat (lambda (node) (efrit-tool--dom-text node))
                       (if (listp nodes) nodes (list nodes))
                       "\n\n")))))))

;;; Main Tool Function

(defun efrit-tool-fetch-url (args)
  "Retrieve content from a specific URL.

ARGS is an alist with:
   url - page to fetch (required)
   selector - optional CSS selector to extract specific content
   format - \\='text\\=', \\='markdown\\=', or \\='html\\=' (default: markdown)
   max_length - truncate if longer (default: 50000)

Returns standard tool response with:
  content - the page content in requested format
  title - page title
  url - final URL (after redirects)
  content_type - MIME type
  truncated - whether content was truncated
  fetch_time - how long it took"
  (efrit-tool-execute fetch_url args
    (let* ((url (alist-get 'url args))
           (selector (alist-get 'selector args))
           (format-type (or (alist-get 'format args) "markdown"))
           ;; the model may ask for less than the ceiling, never more
           (max-length (let ((asked (alist-get 'max_length args)))
                         (if (and (natnump asked) (> asked 0))
                             (min asked efrit-fetch-url-max-length)
                           efrit-fetch-url-max-length))))

      ;; Validate URL
      (unless url
        (signal 'user-error (list "url is required")))

      (unless (string-match-p "^https?://" url)
        (signal 'user-error (list "url must start with http:// or https://")))

      ;; Check permission; a refusal is the result, the fetch never
      ;; runs (until 0.35.19 the error value was dropped and the
      ;; fetch went ahead)
      (if (not (efrit-fetch-url--check-permission url))
          (efrit-tool-error 'permission_denied
                            "URL fetch not permitted"
                            `((url . ,url)))

      ;; Fetch the URL
      (let ((fetch-result (efrit-fetch-url--fetch-following url)))
        (if (not (plist-get fetch-result :success))
            (efrit-tool-error (if (plist-get fetch-result :permission-denied)
                                  'permission_denied
                                'fetch_failed)
                              (plist-get fetch-result :error)
                              `((url . ,url)))

          ;; Process content
          (let* ((html (plist-get fetch-result :content))
                 (title (efrit-fetch-url--extract-title html))
                 ;; Apply selector if provided
                 (selected-html (if selector
                                    (or (efrit-fetch-url--apply-selector html selector)
                                        html)
                                  html))
                 ;; Convert to requested format
                 (content (pcase format-type
                            ("html" selected-html)
                            ("text" (efrit-fetch-url--html-to-text selected-html))
                            (_ (efrit-fetch-url--html-to-markdown selected-html))))
                 ;; Check truncation
                 (truncated (> (length content) max-length))
                 (final-content (if truncated
                                    (substring content 0 max-length)
                                  content)))

            (efrit-tool-success
             `((content . ,final-content)
               (title . ,(or title ""))
               (url . ,(plist-get fetch-result :url))
               (content_type . ,(plist-get fetch-result :content-type))
               (truncated . ,(if truncated t :json-false))
               (fetch_time . ,(plist-get fetch-result :fetch-time))
               (format . ,format-type)
               ,@(when selector `((selector . ,selector))))))))))))

(provide 'efrit-tool-fetch-url)

;;; efrit-tool-fetch-url.el ends here
