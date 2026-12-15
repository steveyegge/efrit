;;; test-adversarial-E.el --- Review follow-up: write and network tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for the fixes of the 2026-12 adversarial review in the
;; write-side and network tools (fetch_url, web_search, edit_file,
;; create_file, undo_edit, format_file, checkpoint, confirm_action,
;; get_diagnostics, show_diff_preview, beads, create_buffer),
;; efrit-file-io, the
;; diagnostics baseline and efrit-media.  Everything runs on throwaway
;; temp files, stubbed network calls and fake processes.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-file-io)
(require 'efrit-tool-edit-file)
(require 'efrit-tool-create-file)
(require 'efrit-tool-undo-edit)
(require 'efrit-tool-format-file)
(require 'efrit-tool-checkpoint)
(require 'efrit-tool-confirm-action)
(require 'efrit-choice)   ; loaded now, so a stub of its reader below holds
(require 'efrit-tool-get-diagnostics)
(require 'efrit-tool-show-diff-preview)
(require 'efrit-tool-fetch-url)
(require 'efrit-tool-web-search)
(require 'efrit-tool-beads)
(require 'efrit-tool-edit-buffer)
(require 'efrit-diagnostics-baseline)
(require 'efrit-media)
(require 'efrit-sandbox)
(require 'efrit-events)

(defvar efrit-project-root)
(defvar efrit-sandbox-enabled)
(defvar test-adversarial-e--pwned nil
  "Set by model-supplied code that must never run.")

(defmacro test-adversarial-e--with-project (&rest body)
  "Run BODY with `dir' bound to a fresh project directory, the sandbox
off, and the undo registry and confirmation log inside the directory."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (file-truename (make-temp-file "efrit-adv-e-" t))))
          (efrit-sandbox-enabled nil)
          (efrit-project-root dir)
          (default-directory dir)
          (efrit-undo-edit-dir (expand-file-name "undo" dir))
          (efrit-confirm-enable-logging nil)
          (efrit-tool-audit-to-file nil)
          (efrit-diagnostics-baseline-enabled nil)
          (efrit-file--coding-systems (make-hash-table :test 'equal)))
     (unwind-protect
         (progn ,@body)
       (dolist (b (buffer-list))
         (when-let* ((f (buffer-file-name b)))
           (when (string-prefix-p dir f)
             (with-current-buffer b (set-buffer-modified-p nil))
             (kill-buffer b))))
       (delete-directory dir t))))

(defun test-adversarial-e--bytes (path)
  "The raw bytes of PATH."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (buffer-string)))

(defun test-adversarial-e--write-bytes (path bytes)
  "Write the unibyte string BYTES to PATH as they are."
  (let ((coding-system-for-write 'no-conversion))
    (with-temp-file path
      (set-buffer-multibyte nil)
      (insert bytes))))

(defun test-adversarial-e--response-buffer (text)
  "A unibyte buffer holding TEXT, the way url-retrieve returns one."
  (let ((buffer (generate-new-buffer " *fake-http*")))
    (with-current-buffer buffer
      (set-buffer-multibyte nil)
      (insert text))
    buffer))

(defun test-adversarial-e--result (response)
  (alist-get 'result response))

(defun test-adversarial-e--error-type (response)
  (alist-get 'type (alist-get 'error response)))

;;; fetch_url and web_search: refusals stop the request

(ert-deftest test-fetch-url-refused-confirmation-never-fetches ()
  "Under `confirm', the user's n is the result: no request is made,
and the prompt runs with efrit's clocks paused."
  (let ((calls 0) (waited nil)
        (efrit-fetch-url-security-level 'confirm))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _) (cl-incf calls) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (setq waited (> efrit-user-waiting-depth 0)) nil)))
      (let ((response (efrit-tool-fetch-url '((url . "https://example.test/page")))))
        (should (eq :json-false (alist-get 'success response)))
        (should (equal "permission_denied" (test-adversarial-e--error-type response)))
        (should (= calls 0))
        (should waited)))))

(ert-deftest test-fetch-url-unknown-security-level-is-refused ()
  (let ((calls 0) (efrit-fetch-url-security-level 'whatever))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _) (cl-incf calls) nil)))
      (let ((response (efrit-tool-fetch-url '((url . "https://example.test/page")))))
        (should (equal "permission_denied" (test-adversarial-e--error-type response)))
        (should (= calls 0))))))

(ert-deftest test-web-search-refused-consent-and-spent-limit-never-search ()
  "A refused consent or a reached per-session limit is the result; the
query is not sent and not counted."
  (let ((calls 0)
        (efrit-web-search--session-count 0)
        (efrit-web-search--session-enabled nil)
        (efrit-web-search--cache nil)
        (efrit-web-search-max-per-session 1)
        (efrit-web-search-backend 'duckduckgo))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _) (cl-incf calls) nil))
              ((symbol-function 'efrit-web-search--check-consent) (lambda (_) nil)))
      (let ((response (efrit-tool-web-search '((query . "emacs")))))
        (should (equal "permission_denied" (test-adversarial-e--error-type response)))
        (should (= calls 0))
        (should (= efrit-web-search--session-count 0))))
    (setq efrit-web-search--session-count 1)
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _) (cl-incf calls) nil))
              ((symbol-function 'efrit-web-search--check-consent) (lambda (_) t)))
      (let ((response (efrit-tool-web-search '((query . "emacs")))))
        (should (equal "rate_limited" (test-adversarial-e--error-type response)))
        (should (= calls 0))
        (should (= efrit-web-search--session-count 1))))))

;;; fetch_url: host parsing, redirects, cookies, charset, size cap

(ert-deftest test-fetch-url-host-is-parsed-not-matched ()
  "The allowlist sees the host the URL library connects to: a query
string or fragment cannot spell an allowed suffix, and case does not
matter."
  (let ((efrit-fetch-url-allowed-domains '("github.com")))
    (should (equal "evil.example" (efrit-fetch-url--extract-domain "https://evil.example?x=.github.com/")))
    (should (equal "evil.example" (efrit-fetch-url--extract-domain "https://evil.example#.github.com/")))
    (should-not (efrit-fetch-url--domain-allowed-p
                 (efrit-fetch-url--extract-domain "https://evil.example?x=.github.com/")))
    (should (efrit-fetch-url--domain-allowed-p (efrit-fetch-url--extract-domain "https://GitHub.COM/a")))
    (should (efrit-fetch-url--domain-allowed-p (efrit-fetch-url--extract-domain "https://Docs.GitHub.com/a")))
    (should-not (efrit-fetch-url--extract-domain "https:///nohost"))
    (let ((efrit-fetch-url-security-level 'open))
      (should-not (efrit-fetch-url--check-permission "https:///nohost")))))

(ert-deftest test-fetch-url-redirect-hop-needs-its-own-permission ()
  "A redirect is not followed by the URL library: each hop is fetched on
its own after its host passes the permission check, and a refused hop
ends the fetch.  Cookies stay out of every request."
  (let ((fetched '()) (asked '()) (cookie-args '()) (max-redirections '())
        (efrit-fetch-url-security-level 'allowlist)
        (efrit-fetch-url-allowed-domains '("allowed.test")))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (url &optional _silent inhibit-cookies &rest _)
                 (push url fetched)
                 (push inhibit-cookies cookie-args)
                 (push url-max-redirections max-redirections)
                 (test-adversarial-e--response-buffer
                  (if (string-match-p "allowed" url)
                      "HTTP/1.1 302 Found\r\nLocation: http://127.0.0.1:8080/secret\r\n\r\nLocation: http://body.test/\r\n"
                    "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nhello\n"))))
              ((symbol-function 'efrit-sandbox-check)
               (lambda (cap target &rest _)
                 (push (cons cap target) asked)
                 (signal 'efrit-sandbox-denied (list "no")))))
      (should-error (efrit-tool-fetch-url '((url . "https://allowed.test/start") (format . "html")))
                    :type 'efrit-sandbox-denied)
      (should (equal '("https://allowed.test/start") fetched))
      (should (equal '((net . (host . "127.0.0.1"))) asked))
      (should (equal '(t) cookie-args))
      (should (equal '(0) max-redirections)))
    ;; both hosts allowed: the second fetch happens and the content is
    ;; the final hop's; a relative Location resolves against the hop
    (setq fetched nil asked nil)
    (let ((efrit-fetch-url-allowed-domains '("allowed.test" "other.test")))
      (cl-letf (((symbol-function 'url-retrieve-synchronously)
                 (lambda (url &rest _)
                   (push url fetched)
                   (test-adversarial-e--response-buffer
                    (pcase url
                      ("https://allowed.test/start"
                       "HTTP/1.1 302 Found\r\nLocation: https://other.test/moved\r\n\r\n")
                      ("https://other.test/moved"
                       "HTTP/1.1 301 Moved\r\nLocation: /final\r\n\r\n")
                      (_ "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nhello\n")))))
                ((symbol-function 'efrit-sandbox-check)
                 (lambda (&rest _) (error "no prompt expected"))))
        (let ((response (efrit-tool-fetch-url '((url . "https://allowed.test/start") (format . "html")))))
          (should (eq t (alist-get 'success response)))
          (should (equal "hello\n" (alist-get 'content (test-adversarial-e--result response))))
          (should (equal '("https://other.test/final" "https://other.test/moved" "https://allowed.test/start")
                         fetched)))))))

(ert-deftest test-fetch-url-too-many-redirects-is-an-error ()
  (let ((efrit-fetch-url-security-level 'open))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (url &rest _)
                 (test-adversarial-e--response-buffer
                  (format "HTTP/1.1 301 Moved\r\nLocation: %s/again\r\n\r\n" url)))))
      (let ((response (efrit-tool-fetch-url '((url . "https://loop.test/a")))))
        (should (equal "fetch_failed" (test-adversarial-e--error-type response)))
        (should (string-match-p "Too many redirects" (alist-get 'message (alist-get 'error response))))))))

(ert-deftest test-web-search-requests-inhibit-cookies ()
  (let ((cookie-args '()))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (_url &optional _silent inhibit-cookies &rest _)
                 (push inhibit-cookies cookie-args)
                 nil)))
      (efrit-web-search--duckduckgo "emacs" nil 3)
      (let ((efrit-brave-search-api-key "k"))
        (efrit-web-search--brave "emacs" nil 3))
      (should (equal '(t t) cookie-args)))))

(ert-deftest test-fetch-url-body-is-decoded-by-charset ()
  "The body is decoded by the Content-Type charset (utf-8 when none);
the header's parameter does not leak into content_type."
  (let ((efrit-fetch-url-security-level 'open))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _)
                 (test-adversarial-e--response-buffer
                  "HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=ISO-8859-1\r\n\r\ncaf\351\n"))))
      (let* ((response (efrit-tool-fetch-url '((url . "https://x.test/") (format . "html"))))
             (result (test-adversarial-e--result response)))
        (should (equal "café\n" (alist-get 'content result)))
        (should (equal "text/plain" (alist-get 'content_type result)))))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _)
                 (test-adversarial-e--response-buffer
                  "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\ncaf\303\251\n"))))
      (should (equal "café\n" (alist-get 'content (test-adversarial-e--result
                                                 (efrit-tool-fetch-url '((url . "https://x.test/") (format . "html"))))))))
    (should (eq 'utf-8 (efrit-fetch-url--charset-coding-system "text/html; charset=no-such-charset")))
    (should (eq 'iso-latin-1 (coding-system-base
                              (efrit-fetch-url--charset-coding-system "text/html; charset=\"iso-8859-1\""))))))

(ert-deftest test-fetch-url-max-length-is-capped-by-the-option ()
  "The model may ask for less than `efrit-fetch-url-max-length', never more."
  (let ((efrit-fetch-url-security-level 'open)
        (efrit-fetch-url-max-length 10))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _)
                 (test-adversarial-e--response-buffer
                  (concat "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\n" (make-string 500 ?x))))))
      (let* ((response (efrit-tool-fetch-url '((url . "https://x.test/") (format . "html") (max_length . 100000))))
             (result (test-adversarial-e--result response)))
        (should (eq t (alist-get 'truncated result)))
        (should (<= (length (alist-get 'content result)) 10)))
      (let* ((response (efrit-tool-fetch-url '((url . "https://x.test/") (format . "html") (max_length . 4))))
             (result (test-adversarial-e--result response)))
        (should (= 4 (length (alist-get 'content result))))))))

(ert-deftest test-fetch-url-markdown-converter-keeps-backslashes ()
  "Page text with backslashes is inserted literally, not read as
`replace-match' directives."
  (let ((markdown (efrit-fetch-url--simple-html-to-markdown
                   "<h1>C:\\foo</h1><p>use \\1 and \\& here</p><pre>a\\nb</pre><code>\\(x\\)</code><li>\\z</li><a href=\"u\">\\\\</a>")))
    (should (string-match-p "# C:\\\\foo" markdown))
    (should (string-match-p "use \\\\1 and \\\\& here" markdown))
    (should (string-match-p "a\\\\nb" markdown))
    (should (string-match-p "`\\\\(x\\\\)`" markdown))
    (should (string-match-p "- \\\\z" markdown))
    (should (string-match-p "\\[\\\\\\\\\\](u)" markdown))))

;;; efrit-file-io: coding systems, atomic write, exact case

(ert-deftest test-file-io-crlf-and-latin-1-files-round-trip-byte-for-byte ()
  "A disk edit keeps the file's own coding system and line ends; only
the edited text changes."
  (test-adversarial-e--with-project
    (let ((crlf (expand-file-name "dos.txt" dir))
          (latin (expand-file-name "latin.txt" dir))
          (bom (expand-file-name "bom.txt" dir)))
      (test-adversarial-e--write-bytes crlf "one\r\ntwo\r\nthree\r\n")
      (efrit-file-replace crlf "two" "2")
      (should (equal "one\r\n2\r\nthree\r\n" (test-adversarial-e--bytes crlf)))
      ;; Latin-1: é is one byte before and after
      (test-adversarial-e--write-bytes latin "caf\351\nth\351\n")
      (efrit-file-replace latin "thé" "thés")
      (should (equal "caf\351\nth\351s\n" (test-adversarial-e--bytes latin)))
      ;; a byte order mark survives too
      (test-adversarial-e--write-bytes bom "\357\273\277hi\nthere\n")
      (efrit-file-replace bom "there" "you")
      (should (equal "\357\273\277hi\nyou\n" (test-adversarial-e--bytes bom)))
      ;; a character Latin-1 cannot hold: utf-8, line ends kept, and the caller is told
      (test-adversarial-e--write-bytes latin "caf\351\r\n")
      (let ((result (efrit-file-replace latin "caf\u00e9" "caf\u00e9 \u4e2d")))
        (should (plist-get result :coding-changed))
        (should (equal "caf\303\251 \344\270\255\r\n" (test-adversarial-e--bytes latin))))
      ;; an ASCII file gaining a non-ASCII character is plain utf-8, no warning
      (test-adversarial-e--write-bytes crlf "plain\r\n")
      (let ((result (efrit-file-replace crlf "plain" "caf\u00e9")))
        (should-not (plist-get result :coding-changed))
        (should (equal "caf\303\251\r\n" (test-adversarial-e--bytes crlf)))))))

(ert-deftest test-file-io-disk-write-keeps-modes-and-replaces-whole ()
  "The write goes to a temporary file beside the target and is renamed
over it: the target's modes carry over, no temporary file remains, and
a new file gets the usual modes, not the temporary file's 0600."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "script.sh" dir))
          (fresh (expand-file-name "fresh.txt" dir)))
      (with-temp-file path (insert "echo one\n"))
      (set-file-modes path #o750)
      (efrit-file-replace path "one" "two")
      (should (= #o750 (file-modes path)))
      (should (equal "echo two\n" (test-adversarial-e--bytes path)))
      (should-not (directory-files dir nil "\\`\\.efrit-write-"))
      (let ((umask-modes (logand #o666 (default-file-modes))))
        (efrit-file-write-string fresh "new\n")
        (should (= umask-modes (file-modes fresh)))))))

(ert-deftest test-file-io-replace-is-case-exact ()
  "Count and replacement agree on case: `hello' does not match `Hello'."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "case.txt" dir)))
      (with-temp-file path (insert "Hello\nhello\n"))
      ;; one exact match: not ambiguous, and only it changes
      (let ((result (efrit-file-replace path "hello" "bye")))
        (should (= 1 (plist-get result :count)))
        (should (equal "Hello\nbye\n" (efrit-file-read-string path))))
      ;; the same through a visiting buffer
      (with-temp-file path (insert "Hello\nhello\n"))
      (find-file-noselect path)
      (let ((result (efrit-file-replace path "hello" "bye" t)))
        (should (= 1 (plist-get result :count)))
        (should (equal "Hello\nbye\n" (efrit-file-read-string path))))
      ;; edit_file's own count agrees
      (with-current-buffer (find-buffer-visiting path) (kill-buffer))
      (with-temp-file path (insert "Hello\nhello\n"))
      (let ((response (efrit-tool-edit-file `((path . ,path) (old_str . "hello") (new_str . "bye")))))
        (should (eq t (alist-get 'success response)))
        (should (= 1 (alist-get 'replacements (test-adversarial-e--result response))))))))

;;; edit_file backup

(ert-deftest test-edit-file-backup-copies-and-the-file-stays ()
  "With backups on and no buffer visiting the file, the backup is a
copy: the file is still there for the edit, whatever
`backup-by-copying' says."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "notes.txt" dir))
          (efrit-tool-edit-file-backup t)
          (make-backup-files t)
          (backup-by-copying nil)
          (backup-directory-alist nil)
          (version-control nil))
      (with-temp-file path (insert "one\n"))
      (let ((response (efrit-tool-edit-file `((path . ,path) (old_str . "one") (new_str . "two")))))
        (should (eq t (alist-get 'success response))))
      (should (equal "two\n" (efrit-file-read-string path)))
      (should (file-exists-p (concat path "~")))
      (should (equal "one\n" (test-adversarial-e--bytes (concat path "~")))))))

;;; create_file + undo_edit

(ert-deftest test-create-file-overwrite-registers-the-previous-content ()
  "undo_edit after an overwrite restores what was there, not an empty file."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "config.txt" dir)))
      (with-temp-file path (insert "original\n"))
      (should (eq t (alist-get 'success (efrit-tool-create-file `((path . ,path) (content . "replaced\n") (overwrite . t))))))
      (should (equal "replaced\n" (efrit-file-read-string path)))
      (let ((response (efrit-tool-undo-edit `((path . ,path)))))
        (should (eq t (alist-get 'success response)))
        (should (eq :json-false (alist-get 'deleted (test-adversarial-e--result response)))))
      (should (equal "original\n" (efrit-file-read-string path))))))

(ert-deftest test-create-file-new-file-is-undone-by-deleting-it ()
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "sub/new.txt" dir)))
      (should (eq t (alist-get 'success (efrit-tool-create-file `((path . ,path) (content . "fresh\n"))))))
      (let ((response (efrit-tool-undo-edit `((path . ,path)))))
        (should (eq t (alist-get 'success response)))
        (should (eq t (alist-get 'deleted (test-adversarial-e--result response)))))
      (should-not (file-exists-p path)))))

(ert-deftest test-undo-edit-refuses-when-the-file-changed-since ()
  "The user typed after efrit's edit: a whole-file restore would take
their work with it, so the undo is refused."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "work.txt" dir)))
      (with-temp-file path (insert "alpha\nbeta\n"))
      (efrit-tool-edit-file `((path . ,path) (old_str . "beta") (new_str . "gamma")))
      (with-temp-file path (insert "alpha\ngamma\nthe user's line\n"))
      (let ((response (efrit-tool-undo-edit `((path . ,path)))))
        (should (eq :json-false (alist-get 'success response)))
        (should (string-match-p "changed since efrit wrote it" (alist-get 'message (alist-get 'error response)))))
      (should (equal "alpha\ngamma\nthe user's line\n" (efrit-file-read-string path))))))

(ert-deftest test-undo-edit-writes-through-the-visiting-buffer ()
  "After an edit made in the user's buffer, the undo lands in that
buffer too: it shows the restored text and is not left modified."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "live.txt" dir))
          (efrit-file-save-after-edit t))
      (with-temp-file path (insert "alpha\nbeta\n"))
      (let ((buffer (find-file-noselect path)))
        (efrit-tool-edit-file `((path . ,path) (old_str . "beta") (new_str . "gamma")))
        (should (equal "alpha\ngamma\n" (with-current-buffer buffer (buffer-string))))
        (should (eq t (alist-get 'success (efrit-tool-undo-edit `((path . ,path))))))
        (should (equal "alpha\nbeta\n" (with-current-buffer buffer (buffer-string))))
        (should-not (buffer-modified-p buffer))
        (should (equal "alpha\nbeta\n" (test-adversarial-e--bytes path)))))))

(ert-deftest test-undo-edit-registry-is-private-and-keeps-no-secrets ()
  "The undo directory is 0700 and its files 0600; a sensitive file's
content is never copied there, and its undo says so."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "notes.txt" dir))
          (secret (expand-file-name ".env" dir)))
      (with-temp-file path (insert "one\n"))
      (efrit-tool-edit-file `((path . ,path) (old_str . "one") (new_str . "two")))
      (should (= #o700 (logand #o777 (file-modes efrit-undo-edit-dir))))
      (dolist (f (directory-files efrit-undo-edit-dir t "\\.\\(undo\\|meta\\)\\'"))
        (should (= 0 (logand (file-modes f) #o077))))
      (with-temp-file secret (insert "TOKEN=hunter2-secret\n"))
      (let ((response (efrit-tool-edit-file `((path . ,secret) (old_str . "hunter2") (new_str . "other")))))
        (should (eq t (alist-get 'success response)))
        (should (cl-some (lambda (w) (string-match-p "undo_edit cannot restore" w))
                         (append (alist-get 'warnings response) nil))))
      (dolist (f (directory-files efrit-undo-edit-dir t "\\.undo\\'"))
        (should-not (string-match-p "hunter2" (test-adversarial-e--bytes f))))
      (let ((response (efrit-tool-undo-edit `((path . ,secret)))))
        (should (eq :json-false (alist-get 'success response)))
        (should (string-match-p "sensitive" (alist-get 'message (alist-get 'error response)))))
      (should (equal "TOKEN=other-secret\n" (efrit-file-read-string secret))))))

(ert-deftest test-create-file-show-does-not-run-local-variables ()
  "Showing the file the model wrote applies safe local variables only;
an eval: cookie never runs, whatever the user's policy."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "evil.txt" dir))
          (enable-local-variables :all)
          (enable-local-eval t))
      (setq test-adversarial-e--pwned nil)
      (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) (selected-window))))
        (efrit-tool-create-file
         `((path . ,path)
           (content . "-*- eval: (setq test-adversarial-e--pwned t) -*-\ntext\n")
           (show . t))))
      (should-not test-adversarial-e--pwned))))

;;; format_file

(ert-deftest test-format-file-formats-the-buffer-and-registers-undo ()
  "format_file reads the visiting buffer (unsaved edits included),
writes through it, and undo_edit takes the format back."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "code.el" dir))
          (efrit-file-save-after-edit t))
      (with-temp-file path (insert "(defun a ()\n  1)\n"))
      (let ((buffer (find-file-noselect path)))
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert "(defun b ()\n        2)\n"))
        (let ((response (efrit-tool-format-file `((path . ,path)))))
          (should (eq t (alist-get 'success response)))
          (should (eq t (alist-get 'changed (test-adversarial-e--result response)))))
        (should (equal "(defun a ()\n  1)\n(defun b ()\n  2)\n"
                       (with-current-buffer buffer (buffer-string))))
        (should-not (buffer-modified-p buffer))
        (should (eq t (alist-get 'success (efrit-tool-undo-edit `((path . ,path))))))
        (should (equal "(defun a ()\n  1)\n(defun b ()\n        2)\n"
                       (with-current-buffer buffer (buffer-string))))))))

(ert-deftest test-format-file-external-formatter-needs-the-shell-capability ()
  "An external formatter is a program run: the sandbox's shell check
sees the whole command line, and a refusal leaves the file alone."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "app.js" dir))
          (ran '()) (asked '()))
      (with-temp-file path (insert "x=1\n"))
      (cl-letf (((symbol-function 'efrit-tool-executable-find) (lambda (&rest _) t))
                ((symbol-function 'efrit-tool-call-process)
                 (lambda (program &rest args) (push (cons program args) ran) 0))
                ;; the write grant on the file is given; the program run is not
                ((symbol-function 'efrit-sandbox-check)
                 (lambda (cap target &rest _)
                   (if (not (eq cap 'shell))
                       t
                     (push (cons cap target) asked)
                     (signal 'efrit-sandbox-denied (list "no"))))))
        (let ((efrit-sandbox-enabled t))
          (should-error (efrit-tool-format-file `((path . ,path))) :type 'efrit-sandbox-denied)))
      (should-not ran)
      (should (equal 'shell (caar asked)))
      (should (string-match-p "\\`prettier --write .*app.js\\'" (cdar asked)))
      (should (equal "x=1\n" (efrit-file-read-string path))))))

;;; restore_checkpoint

(ert-deftest test-restore-checkpoint-json-false-drops-the-stash ()
  "keep_checkpoint=false from the JSON parser is false: the stash is
popped and the registry entry removed."
  (let ((applied '()) (removed '()))
    (cl-letf (((symbol-function 'efrit-resolve-path) (lambda (&rest _) nil))
              ((symbol-function 'efrit-checkpoint--root) (lambda () "/tmp/"))
              ((symbol-function 'efrit-checkpoint--get-from-registry)
               (lambda (_) '((description . "d") (method . "stash"))))
              ((symbol-function 'efrit-checkpoint--stored-method) (lambda (_) 'stash))
              ((symbol-function 'efrit-vcs-stash-apply)
               (lambda (id pop _root) (push (cons id pop) applied) t))
              ((symbol-function 'efrit-checkpoint--remove-from-registry)
               (lambda (id) (push id removed))))
      (let ((response (efrit-tool-restore-checkpoint '((checkpoint_id . "cp-1") (keep_checkpoint . :false)))))
        (should (eq t (alist-get 'success response)))
        (should (eq :json-false (alist-get 'kept (test-adversarial-e--result response))))
        (should (equal '(("cp-1" . t)) applied))
        (should (equal '("cp-1") removed))))))

;;; confirm_action

(ert-deftest test-confirm-action-custom-first-option-confirms ()
  "With the caller's own options the first one is the yes: choosing it
confirms, any other does not, and the result says which was which."
  (let ((efrit-confirm-enable-logging nil))
    (cl-letf (((symbol-function 'efrit-choice-read) (lambda (&rest _) "Continue")))
      (let* ((response (efrit-tool-confirm-action
                        '((action . "go on") (severity . "info") (options . ["Continue" "Abort"]))))
             (result (test-adversarial-e--result response)))
        (should (eq t (alist-get 'confirmed result)))
        (should (equal "Continue" (alist-get 'choice result)))
        (should (string-match-p "first option, Continue" (alist-get 'note result)))))
    (cl-letf (((symbol-function 'efrit-choice-read) (lambda (&rest _) "Abort")))
      (let ((result (test-adversarial-e--result
                     (efrit-tool-confirm-action
                      '((action . "go on") (severity . "info") (options . ["Continue" "Abort"]))))))
        (should (eq :json-false (alist-get 'confirmed result)))
        (should (equal "Abort" (alist-get 'choice result)))
        (should (string-match-p "chose Abort, not the first option Continue" (alist-get 'note result)))))
    ;; the defaults are unchanged: Yes confirms, No does not
    (cl-letf (((symbol-function 'efrit-choice-read) (lambda (&rest _) "No")))
      (should (eq :json-false (alist-get 'confirmed (test-adversarial-e--result
                                                     (efrit-tool-confirm-action '((action . "go on"))))))))
    (cl-letf (((symbol-function 'efrit-choice-read) (lambda (&rest _) "Yes")))
      (should (eq t (alist-get 'confirmed (test-adversarial-e--result
                                           (efrit-tool-confirm-action '((action . "go on"))))))))))

;;; get_diagnostics

(ert-deftest test-get-diagnostics-path-goes-through-the-sandbox-first ()
  "A visiting buffer does not bypass the read check: the path is
resolved through the sandbox before any buffer is looked up."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "open.el" dir)))
      (with-temp-file path (insert "(a)\n"))
      (find-file-noselect path)
      (cl-letf (((symbol-function 'efrit-resolve-path-simple)
                 (lambda (&rest _) (signal 'efrit-sandbox-denied (list "no")))))
        (should-error (efrit-tool-get-diagnostics `((path . ,path))) :type 'efrit-sandbox-denied))
      ;; allowed: the buffer is checked too, and used
      (let ((checked '()))
        (cl-letf (((symbol-function 'efrit-sandbox-check-buffer)
                   (lambda (buffer &rest _) (push buffer checked) t)))
          (should (eq t (alist-get 'success (efrit-tool-get-diagnostics `((path . ,path))))))
          (should (equal (list (find-buffer-visiting path)) checked)))))))

;;; beads

(ert-deftest test-beads-argv-has-no-shell-and-ids-after-double-dash ()
  (let ((args (make-hash-table :test 'equal)))
    (puthash "status" "closed" args)
    (puthash "limit" 5 args)
    (puthash "json" t args)
    (puthash "skip" nil args)
    (let ((argv (efrit-tool-beads--build-argv "update" args '("--db=/tmp/x.db" "bd-7"))))
      (should (equal "bd" (car argv)))
      (should (equal "update" (cadr argv)))
      (should (member "--status=closed" argv))
      (should (member "--limit=5" argv))
      (should (member "--json" argv))
      (should-not (cl-some (lambda (a) (string-match-p "skip" a)) argv))
      (should (equal '("--" "--db=/tmp/x.db" "bd-7") (member "--" argv))))))

(ert-deftest test-beads-runs-the-program-under-the-shell-check ()
  "beads calls the program with argv, in the workspace, after the
sandbox's shell check; a refusal runs nothing."
  (test-adversarial-e--with-project
    (let ((ran '()) (asked '())
          (efrit-tool-beads-workspace dir))
      (cl-letf (((symbol-function 'efrit-tool-call-process)
                 (lambda (program _infile _destination _display &rest args)
                   (push (list program args default-directory) ran)
                   (insert "{\"ok\": true}")
                   0))
                ((symbol-function 'efrit-sandbox-check)
                 (lambda (cap target &rest _) (push (cons cap target) asked) t)))
        (let ((efrit-sandbox-enabled t))
          (let ((result (efrit-tool-beads--execute "show" nil '("bd-1"))))
            (should (cdr result))
            (should (equal '((ok . t)) (car result))))))
      (should (equal '(("bd" ("show" "--" "bd-1"))) (mapcar (lambda (r) (list (car r) (cadr r))) ran)))
      (should (equal dir (nth 2 (car ran))))
      (should (equal '((shell . "bd show -- bd-1")) asked))
      (setq ran nil)
      (cl-letf (((symbol-function 'efrit-tool-call-process)
                 (lambda (&rest args) (push args ran) 0))
                ((symbol-function 'efrit-sandbox-check)
                 (lambda (&rest _) (signal 'efrit-sandbox-denied (list "no")))))
        (let ((efrit-sandbox-enabled t))
          (should-error (efrit-tool-beads--execute "show" nil '("bd-1")) :type 'efrit-sandbox-denied)))
      (should-not ran))))

;;; create_buffer

(ert-deftest test-create-buffer-mode-must-be-a-major-mode ()
  "A mode name that is a command, not a major mode, is ignored: the
model's content is never evaluated through it."
  (let ((efrit-sandbox-enabled nil)
        (name " *adv-e-create*"))
    (setq test-adversarial-e--pwned nil)
    (unwind-protect
        (progn
          (efrit-tool-create-buffer `((name . ,name)
                                      (content . "(setq test-adversarial-e--pwned t)")
                                      (mode . "eval-buffer")))
          (should-not test-adversarial-e--pwned)
          (should (eq 'fundamental-mode (buffer-local-value 'major-mode (get-buffer name))))
          (efrit-tool-create-buffer `((name . ,name) (content . "x") (mode . "text-mode")))
          (should (eq 'text-mode (buffer-local-value 'major-mode (get-buffer name)))))
      (when (get-buffer name) (kill-buffer name)))))

;;; diagnostics baseline

(ert-deftest test-diagnostics-baseline-is-kept-per-session ()
  "A turn starting in another session does not wipe this one's baselines."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "a.el" dir))
          (input (make-hash-table :test 'equal))
          (efrit-diagnostics-baseline-enabled t)
          (efrit-diagnostics-baseline--per-turn (make-hash-table :test 'equal))
          (efrit-diagnostics-baseline--visited nil))
      (with-temp-file path (insert "(a)\n"))
      (puthash "path" path input)
      (cl-letf (((symbol-function 'efrit-tool-get-diagnostics--from-flymake) (lambda (_) nil))
                ((symbol-function 'efrit-tool-get-diagnostics--from-flycheck) (lambda (_) nil)))
        (efrit-with-session "session-A"
          (efrit-diagnostics-baseline-before-tool "edit_file" input)
          (should (gethash (file-truename path) (efrit-diagnostics-baseline--table))))
        (efrit-with-session "session-B"
          (efrit-diagnostics-baseline-begin-turn))
        (efrit-with-session "session-A"
          (should (gethash (file-truename path) (efrit-diagnostics-baseline--table))))
        (efrit-with-session "session-A"
          (efrit-diagnostics-baseline-begin-turn)
          (should-not (gethash (file-truename path) (efrit-diagnostics-baseline--table))))))))

(ert-deftest test-diagnostics-baseline-opens-no-file-without-permission ()
  "An unvisited file is visited for its checker only when the sandbox
already allows reading it; nothing is asked, no eval: cookie runs,
and the visit is cleaned up at the next turn."
  (test-adversarial-e--with-project
    (let ((path (expand-file-name "b.el" dir))
          (input (make-hash-table :test 'equal))
          (asked 0)
          (enable-local-variables :all)
          (enable-local-eval t)
          (efrit-diagnostics-baseline-enabled t)
          (efrit-diagnostics-baseline--per-turn (make-hash-table :test 'equal))
          (efrit-diagnostics-baseline--visited nil))
      (with-temp-file path (insert ";; -*- eval: (setq test-adversarial-e--pwned t) -*-\n(a)\n"))
      (setq test-adversarial-e--pwned nil)
      (puthash "path" path input)
      (cl-letf (((symbol-function 'efrit-tool-get-diagnostics--from-flymake) (lambda (_) nil))
                ((symbol-function 'efrit-tool-get-diagnostics--from-flycheck) (lambda (_) nil))
                ((symbol-function 'efrit-sandbox-check) (lambda (&rest _) (cl-incf asked) t))
                ((symbol-function 'efrit-sandbox-allowed-p) (lambda (&rest _) nil)))
        (let ((efrit-sandbox-enabled t))
          (efrit-diagnostics-baseline-before-tool "edit_file" input)
          (should-not (find-buffer-visiting path))
          (should (= 0 asked))))
      (cl-letf (((symbol-function 'efrit-tool-get-diagnostics--from-flymake) (lambda (_) nil))
                ((symbol-function 'efrit-tool-get-diagnostics--from-flycheck) (lambda (_) nil))
                ((symbol-function 'efrit-sandbox-allowed-p) (lambda (&rest _) t)))
        (let ((efrit-sandbox-enabled t))
          (efrit-diagnostics-baseline-before-tool "edit_file" input)
          (should (find-buffer-visiting path))
          (should-not test-adversarial-e--pwned)
          (efrit-diagnostics-baseline-begin-turn)
          (should-not (find-buffer-visiting path)))))))

;;; show_diff_preview

(ert-deftest test-diff-preview-waiting-session-leaves-the-live-state-alone ()
  "A second session's preview sets the (global) preview state only once
the prompt gate is its own.  While session A's prompt is open B's
preview neither waits on it nor touches the open preview's changes and
wait flag: with no loop to pause, B's result says the preview was not
shown.  Once the prompt is free B shows and answers its own changes."
  (test-adversarial-e--with-project
    (let* ((live-changes '(((file . "live.txt") (old_content . "a\n") (new_content . "b\n"))))
           (efrit-diff-preview--changes live-changes)
           (efrit-diff-preview--result nil)
           (efrit-diff-preview--waiting t)
           (efrit-diff-preview--apply-mode 'all_or_nothing)
           (efrit-diff-preview--selected-indices nil)
           (efrit-prompt--owner "session-A")
           (efrit-prompt--open nil)
           (efrit-prompt-policy-function nil)
           (efrit-prompt-session-policy-function nil)
           (efrit-deferred-supported nil)
           (waited nil)
           (shown nil)
           (changes (vector (list (cons 'file "other.txt") (cons 'old_content "x\n") (cons 'new_content "y\n")))))
      (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b)))
                ((symbol-function 'recursive-edit)
                 (lambda ()
                   (with-current-buffer efrit-diff-preview-buffer-name
                     (setq shown (buffer-string))
                     (efrit-diff-preview-approve))))
                ;; the old code polled here until A's prompt ended
                ((symbol-function 'efrit-prompt--wait-for-turn)
                 (lambda (me label) (push (cons me label) waited) (setq efrit-prompt--owner nil))))
        ;; held: nothing waited for, nothing shown, the live state as it was
        (let ((result (efrit-with-session "session-B"
                        (efrit-tool-show-diff-preview `((changes . ,changes) (description . "B's change"))))))
          (should-not waited)
          (should-not shown)
          (should (equal live-changes efrit-diff-preview--changes))
          (should (eq t efrit-diff-preview--waiting))
          (should-not efrit-diff-preview--result)
          (should (string-match-p "\"approved\":false" (json-encode result)))
          (should (string-match-p "another session's prompt is open" (json-encode result))))
        ;; free: B's own changes are shown and answered
        (setq efrit-prompt--owner nil)
        (let ((result (efrit-with-session "session-B"
                        (efrit-tool-show-diff-preview `((changes . ,changes) (description . "B's change"))))))
          (should (string-match-p "\"approved\":true" (json-encode result)))
          (should (string-match-p "other.txt" shown))
          (should-not (string-match-p "live.txt" shown))
          (should-not (get-buffer efrit-diff-preview-buffer-name)))))))

;;; efrit-media

(ert-deftest test-media-options-cannot-override-the-fixed-fields ()
  "model, prompt and n are the protocol's; an option by that name is dropped."
  (let* ((backend (efrit-media-backend--create :name "pic" :kind 'image :protocol 'openai-images
                                               :url "https://gw.example.test/v1" :model "paint-1"
                                               :options '(("size" . "1024x1024"))))
         (body (efrit-media-request 'openai-images backend "a cat"
                                    '(("n" . 10) ("model" . "expensive") (prompt . "other") ("size" . "512x512")))))
    (should (equal "paint-1" (alist-get "model" body nil nil #'equal)))
    (should (equal 1 (alist-get "n" body nil nil #'equal)))
    (should (equal "a cat" (alist-get "prompt" body nil nil #'equal)))
    (should (equal "512x512" (alist-get "size" body nil nil #'equal)))
    (should (= 1 (cl-count "model" body :key #'car :test #'equal)))
    (should (= 1 (cl-count "n" body :key #'car :test #'equal)))
    (should-not (string-match-p "expensive\\|other" (json-encode body)))))

(ert-deftest test-media-extension-from-the-endpoint-is-allowlisted ()
  "The endpoint's output_format becomes a file extension only when it
looks like one; the file always lands in the media directory."
  (let ((efrit-media-directory (file-name-as-directory (make-temp-file "efrit-media-adv-" t))))
    (unwind-protect
        (progn
          (should (equal "png" (efrit-media--safe-extension "png/../../x")))
          (should (equal "png" (efrit-media--safe-extension "../evil")))
          (should (equal "png" (efrit-media--safe-extension "")))
          (should (equal "webp" (efrit-media--safe-extension "webp")))
          (should (equal "png" (efrit-media--safe-extension 'jpeg/)))
          (let ((parsed (efrit-media-parse 'openai-images 'image
                                           (json-encode `((output_format . "jpg/../../../tmp/x")
                                                          (data . [((b64_json . ,(base64-encode-string "img")))]))))))
            (should (equal "png" (cdr parsed))))
          (let ((file (efrit-media-file-name "a cat" "png/../../escape")))
            (should (file-in-directory-p file efrit-media-directory))
            (should (string-suffix-p ".png" file))))
      (delete-directory efrit-media-directory t))))

(ert-deftest test-media-callback-runs-once-even-when-it-signals ()
  "A success callback that errors is not called again with its own error."
  (let* ((efrit-media-directory (file-name-as-directory (make-temp-file "efrit-media-adv-" t)))
         (efrit-media--active nil)
         (efrit-media-last nil)
         (calls '())
         (backend (efrit-media-backend--create :name "pic" :kind 'image :protocol 'openai-images
                                               :url "https://gw.example.test/v1" :model "paint-1"))
         (job (efrit-media-job--create :backend backend :prompt "a cat" :kind 'image
                                       :started (current-time)
                                       :callback (lambda (file err)
                                                   (push (cons file err) calls)
                                                   (error "display failed")))))
    (unwind-protect
        (progn
          (should-error (efrit-media--finish job (json-encode `((data . [((b64_json . ,(base64-encode-string "img")))]))) nil))
          (should (= 1 (length calls)))
          (should (stringp (caar calls)))
          (should-not (cdar calls))
          (should (file-exists-p (caar calls))))
      (delete-directory efrit-media-directory t))))

(provide 'test-adversarial-E)

;;; test-adversarial-E.el ends here
