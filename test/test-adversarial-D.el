;;; test-adversarial-D.el --- fixes from the adversarial review, batch G -*- lexical-binding: t; -*-

;;; Commentary:

;; One test per behaviour change in the read-side tools (read_file,
;; search_content, the navigate tools, introspection, library_contract,
;; the lisp-dev tools, elisp_docs, emacs_apropos, outlines,
;; project_files, file_info, vcs_diff) and their helpers in
;; efrit-tool-utils and efrit-vcs.  Fixtures are throwaway temp
;; directories.  The sandbox is the permissive test one
;; (efrit-test-sandbox-helpers); a test that wants a denial binds
;; `efrit-sandbox-request-function' to nil.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-test-sandbox-helpers)
(require 'efrit-tools)
(require 'efrit-tool-utils)
(require 'efrit-tool-read-file)
(require 'efrit-tool-search-content)
(require 'efrit-tool-navigate)
(require 'efrit-tool-introspect)
(require 'efrit-tool-contract)
(require 'efrit-tool-lisp-dev)
(require 'efrit-tool-elisp-docs)
(require 'efrit-tool-emacs-apropos)
(require 'efrit-tool-outline)
(require 'efrit-tool-project-files)
(require 'efrit-tool-file-info)
(require 'efrit-tool-vcs-diff)
(require 'efrit-vcs)

(defvar efrit-data-directory)

(defmacro test-adv-d--with-root (root &rest body)
  "Run BODY with ROOT bound to a fresh project root under a temp dir.
The root is the sandbox's project; efrit's data directory is a
sibling, so nothing a check records lands in the user's files."
  (declare (indent 1))
  `(let* ((,root (file-name-as-directory (file-truename (make-temp-file "efrit-adv-d-" t))))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-adv-d-data-" t)))
          (efrit-project-root ,root)
          (default-directory ,root))
     (unwind-protect (progn ,@body)
       (ignore-errors (delete-directory efrit-data-directory t))
       (delete-directory ,root t))))

(defvar test-adv-d-ran nil
  "Set by the fixtures below when code the tool must not run ran.")

(defun test-adv-d-set-ran ()
  "A command whose only effect is observable."
  (interactive)
  (setq test-adv-d-ran t))

(defun test-adv-d-not-a-mode ()
  "Any zero-argument function is `fboundp'; this one is not a major mode."
  (setq test-adv-d-ran t))

(defun test-adv-d-asks ()
  "A command that reads the minibuffer."
  (interactive)
  (read-string "Name: "))

(defun test-adv-d-signalling-mode ()
  "A mode function that fails, as a ts mode without its grammar does."
  (error "No grammar for this mode here"))

(defvar test-adv-d-api-key "sk-placeholder-not-a-real-key"
  "A secret-bearing name with a value the tools must never print.")

(defvar test-adv-d-plain "plainly-visible-value"
  "An ordinary variable: its value is printed.")

;;;; search_content

(ert-deftest test-search-content-rg-pattern-and-path-cannot-be-options ()
  "The model's pattern follows -e and the path follows --, so a pattern
such as --pre=sh is a pattern to rg, never an option; a file_pattern
that starts with - is refused before anything runs."
  (let ((args (efrit-tool-search--build-rg-args "--pre=sh" "/tmp/project" "*.py" 2 10 nil nil)))
    (should (equal '("-e" "--pre=sh" "--" "/tmp/project") (last args 4)))
    (should (cl-every (lambda (a) (string-prefix-p "-" a)) (butlast args 4)))
    (should (member "--glob=*.py" args)))
  (let ((r (efrit-tool-search-content '((pattern . "x") (file_pattern . "--pre=sh")))))
    (should-not (eq t (alist-get 'success r)))
    (should (string-match-p "glob" (format "%S" r)))))

(ert-deftest test-search-content-fallback-skips-symlinks-out-of-the-root ()
  "The Elisp fallback reads no symlink whose target is outside the
search root: ripgrep skips symlinks, and the root's sandbox check
covered the root only."
  (test-adv-d--with-root root
    (let* ((outside-dir (file-name-as-directory (file-truename (make-temp-file "efrit-adv-d-out-" t))))
           (outside (expand-file-name "secret.txt" outside-dir)))
      (unwind-protect
          (progn
            (with-temp-file outside (insert "aws_secret_access_key = placeholder\n"))
            (with-temp-file (expand-file-name "inside.txt" root) (insert "aws_secret in the project\n"))
            (make-symbolic-link outside (expand-file-name "link.txt" root))
            ;; a symlink that stays inside the root is still searched
            (make-symbolic-link (expand-file-name "inside.txt" root) (expand-file-name "twin.txt" root))
            (let* ((found (efrit-tool-search--elisp-search "aws_secret" root nil 0 50 nil nil))
                   (files (mapcar (lambda (m) (alist-get 'file_relative m))
                                  (append (plist-get found :matches) nil))))
              (should (member "inside.txt" files))
              (should (member "twin.txt" files))
              (should-not (member "link.txt" files))
              (should-not (string-match-p "placeholder" (format "%S" found)))))
        (delete-directory outside-dir t)))))

;;;; file_info

(ert-deftest test-file-info-checks-every-path-with-the-sandbox ()
  "Each path of file_info passes the sandbox as a read: a protected
name is refused with `efrit-sandbox-denied' and its first line never
read; an ordinary project file is described."
  (test-adv-d--with-root root
    (with-temp-file (expand-file-name ".netrc" root)
      (insert "machine example.invalid login placeholder password placeholder\n"))
    (with-temp-file (expand-file-name "ok.txt" root) (insert "first line\nsecond\n"))
    (should-error (efrit-tool-file-info '((paths . [".netrc"]))) :type 'efrit-sandbox-denied)
    (should-error (efrit-tool-file-info `((paths . [,(expand-file-name ".netrc" root)])))
                  :type 'efrit-sandbox-denied)
    (let* ((r (efrit-tool-file-info '((paths . ["ok.txt"]))))
           (entry (aref (alist-get 'files (alist-get 'result r)) 0)))
      (should (eq t (alist-get 'success r)))
      (should (eq t (alist-get 'exists entry)))
      (should (equal "first line" (alist-get 'first_line entry))))))

;;;; lisp-dev tools

(ert-deftest test-lisp-dev-reproduce-command-needs-the-elisp-capability ()
  "reproduce_command runs its form or command under the eval sandbox:
with no prompt function installed the `elisp' check fails, the call
signals `efrit-sandbox-denied' and nothing was evaluated."
  (test-adv-d--with-root root
    (setq test-adv-d-ran nil)
    (let ((efrit-sandbox-enabled t)
          (efrit-sandbox-request-function nil))
      (cl-letf (((symbol-function 'efrit-sandbox-check-buffer) #'ignore))
        (should-error (efrit-tool-reproduce-command '((form . "(setq test-adv-d-ran t)")))
                      :type 'efrit-sandbox-denied)
        (should-not test-adv-d-ran)
        (should-error (efrit-tool-reproduce-command '((command . "test-adv-d-set-ran")))
                      :type 'efrit-sandbox-denied)
        (should-not test-adv-d-ran)))))

(ert-deftest test-lisp-dev-load-project-file-and-run-ert-need-the-elisp-capability ()
  "A project file's top-level forms and a test's body are code from
disk: both run inside `efrit-sandbox-eval-form', so a refused `elisp'
capability stops them before anything is defined or run."
  (test-adv-d--with-root root
    (with-temp-file (expand-file-name "adv-d-lib.el" root)
      (insert ";;; adv-d-lib.el -*- lexical-binding: t; -*-\n"
              "(defun test-adv-d-loaded-function () 1)\n(provide 'adv-d-lib)\n"))
    (setq test-adv-d-ran nil)
    (eval '(ert-deftest test-adv-d-ert-fixture () (setq test-adv-d-ran t)) t)
    (unwind-protect
        (let ((efrit-sandbox-enabled t)
              (efrit-sandbox-request-function nil))
          (should-error (efrit-tool-load-project-file '((path . "adv-d-lib.el")))
                        :type 'efrit-sandbox-denied)
          (should-not (fboundp 'test-adv-d-loaded-function))
          (should-error (efrit-tool-run-ert '((selector . "\\`test-adv-d-ert-fixture\\'")))
                        :type 'efrit-sandbox-denied)
          (should-not test-adv-d-ran))
      (ert-delete-test 'test-adv-d-ert-fixture)
      (fmakunbound 'test-adv-d-loaded-function)
      (setq features (delq 'adv-d-lib features)))))

(ert-deftest test-lisp-dev-run-ert-reports-a-failing-test-under-the-guards ()
  "A failing test is a result, not a sandbox denial: the batch
listener's backtrace printer (`backtrace-mode' advises a local
variable) is not used, the stats carry the condition."
  (test-adv-d--with-root root
    (eval '(ert-deftest test-adv-d-ert-fails () (should (= 1 2))) t)
    (unwind-protect
        (let* ((efrit-sandbox-enabled t)
               (r (efrit-tool-run-ert '((selector . "\\`test-adv-d-ert-fails\\'"))))
               (res (alist-get 'result r)))
          (should (eq t (alist-get 'success r)))
          (should (= 1 (alist-get 'failed res)))
          (should (string-match-p "ert-test-failed" (alist-get 'message (aref (alist-get 'failures res) 0)))))
      (ert-delete-test 'test-adv-d-ert-fails))))

(ert-deftest test-lisp-dev-probe-command-mode-must-be-a-major-mode ()
  "probe_command turns on `mode' only when it is a major mode: a plain
function or a minor mode of the same shape is refused unrun; a real
major mode still works."
  (let ((efrit-sandbox-enabled nil))
    (setq test-adv-d-ran nil)
    (let ((r (efrit-tool-probe-command '((command . "forward-char") (text . "ab")
                                         (mode . "test-adv-d-not-a-mode")))))
      (should-not (eq t (alist-get 'success r)))
      (should (string-match-p "not a major mode" (format "%S" r)))
      (should-not test-adv-d-ran))
    (should-not (eq t (alist-get 'success (efrit-tool-probe-command
                                           '((command . "forward-char") (text . "ab")
                                             (mode . "auto-fill-mode"))))))
    (let ((r (efrit-tool-probe-command '((command . "forward-char") (text . "ab") (mode . "text-mode")))))
      (should (eq t (alist-get 'success r)))
      (should (= 2 (alist-get 'point_after (alist-get 'result r)))))))

(ert-deftest test-lisp-dev-reproduce-command-blocks-minibuffer-reads ()
  "A command that reads the minibuffer fails with the input block's
message instead of reading (and, in a live Emacs, wedging the loop)."
  (let ((efrit-sandbox-enabled nil))
    (cl-letf (((symbol-function 'efrit-sandbox-check-buffer) #'ignore))
      (let* ((r (efrit-tool-reproduce-command '((command . "test-adv-d-asks"))))
             (res (alist-get 'result r)))
        (should (eq t (alist-get 'success r)))
        (should (eq t (alist-get 'failed res)))
        (should (string-match-p "blocked" (alist-get 'error res)))))))

;;;; VCS revisions

(ert-deftest test-vcs-revision-arguments-that-look-like-options-are-refused ()
  "A revision that starts with - or holds characters no ref has is
refused with `efrit-vcs-error' by diff, log and annotate; vcs_diff
refuses the commit before any VC call, and the named file stays."
  (dolist (bad '("--output=/tmp/x" "-p" "HEAD; rm -rf x" "a b" "" "$(x)" "`x`"))
    (should-error (efrit-vcs-check-revision bad) :type 'efrit-vcs-error))
  (dolist (good '("HEAD" "HEAD~3" "HEAD^" "main" "origin/main" "stash@{0}" "v1.2.3" "abc1234" "a..b" "@"))
    (should (equal good (efrit-vcs-check-revision good))))
  (should-not (efrit-vcs-check-revision nil))
  (should-error (efrit-vcs-diff nil "--output=/tmp/x" nil "/") :type 'efrit-vcs-error)
  (should-error (efrit-vcs-diff nil "HEAD" "--output=/tmp/x" "/") :type 'efrit-vcs-error)
  (should-error (efrit-vcs-log nil nil "-p" "/") :type 'efrit-vcs-error)
  (should-error (efrit-vcs-annotate "/x" "-p") :type 'efrit-vcs-error)
  (test-adv-d--with-root root
    (let ((victim (expand-file-name "precious.txt" root)))
      (with-temp-file victim (insert "precious\n"))
      (let ((r (efrit-tool-vcs-diff `((commit . ,(concat "--output=" victim))))))
        (should-not (eq t (alist-get 'success r)))
        (should (string-match-p "not a revision" (format "%S" r))))
      (should (equal "precious\n"
                     (with-temp-buffer (insert-file-contents victim) (buffer-string)))))))

;;;; secrets in introspection

(ert-deftest test-introspect-secret-bearing-variables-are-redacted ()
  "symbol_info, live_state and emacs_apropos print a redaction note for
a variable whose name matches the secret pattern; emacs_apropos prints
no value at all unless asked."
  (dolist (secret '(efrit-api-key process-environment initial-environment
                    efrit-auth--tokens efrit-sync-auth--pairings url-cookie-storage
                    test-adv-d-api-key))
    (should (efrit-tool-introspect-secret-variable-p secret)))
  (should-not (efrit-tool-introspect-secret-variable-p 'fill-column))
  (should-not (efrit-tool-introspect-secret-variable-p 'test-adv-d-plain))
  (let* ((r (efrit-tool-symbol-info '((symbol . "test-adv-d-api-key") (include_source . nil))))
         (text (format "%S" r)))
    (should (eq t (alist-get 'success r)))
    (should (string-match-p "redacted" text))
    (should-not (string-match-p "sk-placeholder" text)))
  (let* ((r (efrit-tool-live-state '((names . ["test-adv-d-api-key" "test-adv-d-plain"]))))
         (text (format "%S" r)))
    (should (eq t (alist-get 'success r)))
    (should (string-match-p "redacted" text))
    (should-not (string-match-p "sk-placeholder" text))
    (should (string-match-p "plainly-visible-value" text)))
  ;; emacs_apropos: no values by default
  (let ((text (format "%S" (efrit-tool-emacs-apropos '((query . "\\`test-adv-d-plain\\'") (kind . "variable"))))))
    (should (string-match-p "test-adv-d-plain" text))
    (should-not (string-match-p "plainly-visible-value" text)))
  ;; asked for: the plain one is printed, the secret one redacted
  (let ((text (format "%S" (efrit-tool-emacs-apropos '((query . "\\`test-adv-d-plain\\'") (kind . "variable")
                                                        (include_values . t))))))
    (should (string-match-p "plainly-visible-value" text)))
  (let ((text (format "%S" (efrit-tool-emacs-apropos '((query . "\\`test-adv-d-api-key\\'") (kind . "variable")
                                                        (include_values . t))))))
    (should (string-match-p "redacted" text))
    (should-not (string-match-p "sk-placeholder" text))))

;;;; library_contract booleans

(ert-deftest test-contract-explicit-false-include-callers-is-not-the-default ()
  "include_callers absent means the default (callers listed); an
explicit false, which the dispatcher delivers as nil, means no callers."
  (let ((with-default (efrit-tool-library-contract '((symbol . "efrit-json-bool"))))
        (explicit-false (efrit-tool-library-contract '((symbol . "efrit-json-bool") (include_callers . nil)))))
    (should (eq t (alist-get 'success with-default)))
    (should (assq 'callers (alist-get 'result with-default)))
    (should (eq t (alist-get 'success explicit-false)))
    (should-not (assq 'callers (alist-get 'result explicit-false)))))

;;;; visiting files for a read

(ert-deftest test-tool-utils-file-buffer-for-a-read-ignores-unsafe-locals-and-goes-away ()
  "A read tool's visit applies safe file-local variables only (an
`eval:' cookie never runs), asks nothing, and the buffer it made is
killed afterwards; a buffer the user already had stays."
  (test-adv-d--with-root root
    (let ((file (expand-file-name "evil.el" root)))
      (with-temp-file file
        (insert ";;; evil.el -*- lexical-binding: t; eval: (setq test-adv-d-ran t) -*-\n"
                "(defun evil-one () 1)\n"))
      (setq test-adv-d-ran nil)
      (should (equal "(defun evil-one () 1)"
                     (efrit-tool-with-file-buffer
                      file (lambda ()
                             (goto-char (point-min)) (forward-line 1)
                             (buffer-substring-no-properties (point) (line-end-position))))))
      (should-not test-adv-d-ran)
      (should-not (find-buffer-visiting file))
      ;; through a navigate tool: same visit, same cleanup
      (let* ((r (efrit-tool-imenu-symbols '((file . "evil.el"))))
             (names (mapcar (lambda (s) (alist-get 'name s))
                            (append (alist-get 'symbols (alist-get 'result r)) nil))))
        (should (eq t (alist-get 'success r)))
        (should (member "evil-one" names))
        (should-not test-adv-d-ran)
        (should-not (find-buffer-visiting file)))
      (let ((buf (let ((enable-local-variables nil)) (find-file-noselect file))))
        (unwind-protect
            (progn
              (efrit-tool-with-file-buffer file (lambda () (point-min)))
              (should (buffer-live-p buf))
              (should (eq buf (find-buffer-visiting file))))
          (kill-buffer buf))))))

(ert-deftest test-elisp-docs-face-source-does-not-switch-the-users-window ()
  "The source of a face comes from `find-definition-noselect': the
file and line are reported, the selected window keeps its buffer and
the library's buffer is not left behind."
  (let ((shown (window-buffer (selected-window)))
        (before (buffer-list)))
    (let ((loc (efrit-tool-elisp-docs--get-source-location 'font-lock-keyword-face 'face)))
      (should (plist-get loc :file))
      (should (string-match-p "font-lock" (plist-get loc :file)))
      (should (integerp (plist-get loc :line)))
      (should (eq shown (window-buffer (selected-window))))
      (should-not (cl-some (lambda (b) (and (not (memq b before))
                                            (buffer-file-name b)
                                            (string-match-p "font-lock" (buffer-file-name b))))
                           (buffer-list))))))

;;;; outlines

(ert-deftest test-outline-of-file-whose-mode-signals-leaves-a-clean-temp-buffer ()
  "When the mode function or imenu signals, the temp buffer is killed
with no file name and no modified flag, so `kill-buffer' has no
question to ask; the outline is nil."
  (test-adv-d--with-root root
    (let ((file (expand-file-name "x.advdbad" root))
          (auto-mode-alist (cons '("\\.advdbad\\'" . test-adv-d-signalling-mode) auto-mode-alist))
          (would-ask nil)
          (orig (symbol-function 'kill-buffer)))
      (with-temp-file file (insert "some text\n"))
      (cl-letf (((symbol-function 'kill-buffer)
                 (lambda (&optional buffer-or-name)
                   (let ((buf (if buffer-or-name (get-buffer buffer-or-name) (current-buffer))))
                     (when (and (buffer-live-p buf)
                                (equal (buffer-file-name buf) file)
                                (buffer-modified-p buf))
                       (setq would-ask t)))
                   (funcall orig buffer-or-name))))
        (should-not (efrit-tool-outline-of-file file)))
      (should-not would-ask)
      (should-not (cl-some (lambda (b) (equal (buffer-file-name b) file)) (buffer-list))))))

(ert-deftest test-outline-cache-follows-unsaved-edits-of-the-visiting-buffer ()
  "The outline cache is keyed on the visiting buffer's modified tick
as well as the file's mtime: an unsaved edit changes the outline."
  (test-adv-d--with-root root
    (let ((file (expand-file-name "o.el" root)))
      (with-temp-file file (insert "(defun adv-d-one () 1)\n"))
      (should (equal '("adv-d-one") (mapcar #'car (efrit-tool-outline-of-file file))))
      (let ((buf (find-file-noselect file)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (goto-char (point-max))
                (insert "(defun adv-d-two () 2)\n"))
              (should (member "adv-d-two" (mapcar #'car (efrit-tool-outline-of-file file)))))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(ert-deftest test-read-files-widens-a-narrowed-visiting-buffer ()
  "The multi-path read_file returns the whole file when the user's
buffer is narrowed, as the single-path read does."
  (test-adv-d--with-root root
    (let ((file (expand-file-name "narrow.txt" root)))
      (with-temp-file file (insert "alpha\nbeta\ngamma\n"))
      (let ((buf (find-file-noselect file)))
        (unwind-protect
            (progn
              (with-current-buffer buf (narrow-to-region 7 11))
              (let* ((r (efrit-tool-read-files '((paths . ["narrow.txt"]))))
                     (entry (aref (alist-get 'files (alist-get 'result r)) 0)))
                (should (eq t (alist-get 'success r)))
                (should (equal "alpha\nbeta\ngamma\n" (alist-get 'content entry)))
                (should (= 3 (alist-get 'total_lines entry)))))
          (kill-buffer buf))))))

;;;; read_file

(ert-deftest test-read-file-range-reads-are-capped-and-start-line-alone-reads-to-the-end ()
  "A line range returns at most max_size characters and says it was
cut; start_line without end_line reads from there to the end; the
model's max_size can lower the cap, never raise it, and a file over
the cap reports no total line count rather than reading twice."
  (test-adv-d--with-root root
    (let ((file (expand-file-name "lines.txt" root)))
      (with-temp-file file (dotimes (i 200) (insert (format "line %03d\n" (1+ i)))))
      (let* ((r (efrit-tool-read-file '((path . "lines.txt") (start_line . 1) (end_line . 99999) (max_size . 45))))
             (res (alist-get 'result r)))
        (should (eq t (alist-get 'success r)))
        (should (eq t (alist-get 'truncated res)))
        (should (<= (length (alist-get 'content res)) 45))
        (should (equal "1-5" (alist-get 'lines_returned res)))
        (should (= 200 (alist-get 'total_lines res))))
      (let ((res (alist-get 'result (efrit-tool-read-file '((path . "lines.txt") (start_line . 198))))))
        (should (equal "line 198\nline 199\nline 200\n" (alist-get 'content res)))
        (should (equal "198-200" (alist-get 'lines_returned res)))
        (should (eq :json-false (alist-get 'truncated res))))
      (let ((efrit-tool-read-file-max-size 100))
        (let ((res (alist-get 'result (efrit-tool-read-file '((path . "lines.txt") (max_size . 1000000))))))
          (should (eq t (alist-get 'truncated res)))
          (should (<= (length (alist-get 'content res)) 100))
          (should (eq :json-null (alist-get 'total_lines res))))))))

(ert-deftest test-read-file-coding-names-are-validated-and-the-cookie-is-anchored ()
  "A coding name from the model or a file cookie that names no coding
system falls back to utf-8 (and is not interned); `encoding: whatever'
on a -*- line is not a coding cookie; a real cookie is honoured."
  (should (eq 'utf-8 (efrit-tool-read-file--coding-system "UTF-8")))
  (should (eq 'utf-8 (efrit-tool-read-file--coding-system "whatever")))
  (should (eq 'utf-8 (efrit-tool-read-file--coding-system nil)))
  (should (eq 'latin-1 (efrit-tool-read-file--coding-system "latin-1")))
  (should (eq 'utf-8 (efrit-tool-read-file--coding-system "test-adv-d-never-a-coding-system")))
  (should-not (intern-soft "test-adv-d-never-a-coding-system"))
  (test-adv-d--with-root root
    (let ((readme (expand-file-name "README" root))
          (cookie (expand-file-name "cookie.txt" root)))
      (with-temp-file readme (insert "# -*- mode: org -*- notes on encoding: whatever\nbody\n"))
      (with-temp-file cookie (insert "# -*- mode: text; coding: latin-1 -*-\nbody\n"))
      (should (eq 'utf-8 (efrit-tool-read-file--detect-encoding readme)))
      (should (eq 'latin-1 (efrit-tool-read-file--detect-encoding cookie)))
      (should (eq t (alist-get 'success (efrit-tool-read-file '((path . "README"))))))
      (let ((r (efrit-tool-read-file '((path . "cookie.txt") (encoding . "UTF-8")))))
        (should (eq t (alist-get 'success r)))
        (should (equal "utf-8" (alist-get 'encoding (alist-get 'result r))))))))

;;;; navigate helpers

(ert-deftest test-navigate-whole-tree-stops-at-the-node-cap ()
  "treesit_info whole_tree lists at most `efrit-tool-navigate-max-results'
nodes; the children past the budget are counted under `omitted'.
A fake tree stands in for tree-sitter: (TYPE . CHILDREN)."
  (let* ((leaf (lambda (i) (cons (format "leaf%d" i) nil)))
         (mid (lambda (i) (cons (format "mid%d" i) (mapcar leaf (number-sequence 1 50)))))
         (tree (cons "root" (mapcar mid (number-sequence 1 50))))
         (efrit-tool-navigate-max-results 10))
    (cl-letf (((symbol-function 'treesit-node-type) #'car)
              ((symbol-function 'treesit-node-children) (lambda (node &optional _named) (cdr node)))
              ((symbol-function 'treesit-node-start) (lambda (_) 1))
              ((symbol-function 'treesit-node-end) (lambda (_) 1))
              ((symbol-function 'treesit-node-field-name) #'ignore))
      (let* ((budget (list efrit-tool-navigate-max-results))
             (out (efrit-tool-navigate--tree tree 20 budget))
             (count 0))
        (cl-labels ((walk (node)
                      (cl-incf count)
                      (mapc #'walk (append (alist-get 'children node) nil))))
          (walk out))
        (should (= 10 count))
        (should (<= (car budget) 0))
        (should (= 49 (alist-get 'omitted out)))))))

(ert-deftest test-navigate-language-for-a-compressed-file-is-nil-not-an-error ()
  "An `auto-mode-alist' entry whose value is a list (jka-compr's) is
not a mode: the language lookup returns nil instead of signalling."
  (let ((auto-mode-alist (cons '("\\.gz\\'" nil jka-compr) auto-mode-alist)))
    (should-not (efrit-tool-navigate--language-for "src/a.c.gz"))
    (should (eq 'c (efrit-tool-navigate--language-for "src/a.c")))))

;;;; buffer_scan

(ert-deftest test-buffer-scan-empty-match-at-the-buffer-edge-stops ()
  "An empty match at the end (or, from the end, at the start) of the
buffer ends the scan instead of signalling `end-of-buffer'."
  (with-temp-buffer
    (insert "one\ntwo\nthree")
    (should (= 3 (length (efrit-tool-introspect--scan-one (current-buffer) "$" 0 200 nil))))
    (should (= 3 (length (efrit-tool-introspect--scan-one (current-buffer) "^" 0 200 t))))))

;;;; pagination

(ert-deftest test-tool-paginate-clamps-an-offset-past-the-end ()
  "An offset past the end is an empty page; a negative one starts at 0."
  (let ((page (efrit-tool-paginate '(a b c) 10 2)))
    (should (null (plist-get page :items)))
    (should (= 3 (plist-get page :total)))
    (should-not (plist-get page :truncated)))
  (let ((page (efrit-tool-paginate '(a b c) -4 2)))
    (should (equal '(a b) (plist-get page :items)))
    (should (= 0 (plist-get page :offset)))
    (should (plist-get page :truncated))))

;;;; emacs_apropos state

(ert-deftest test-emacs-apropos-leaves-the-users-apropos-state-alone ()
  "A tool call does not overwrite apropos.el's globals, which the
user's last M-x apropos and its *Apropos* buffer's revert rely on."
  (let ((apropos-pattern "sentinel-value")
        (apropos-regexp "sentinel-value")
        (apropos-words '("sentinel-value")))
    (should (efrit-tool-emacs-apropos--matches "find file" "command" nil))
    (should (equal "sentinel-value" apropos-pattern))
    (should (equal "sentinel-value" apropos-regexp))
    (should (equal '("sentinel-value") apropos-words))))

;;;; project_files

(ert-deftest test-project-files-walk-matches-the-pattern-on-the-relative-path ()
  "The directory walk matches the glob against the project-relative
path, as the project.el listing does: sub/*.el finds sub/a.el in both."
  (test-adv-d--with-root root
    (make-directory (expand-file-name "sub" root))
    (with-temp-file (expand-file-name "sub/a.el" root) (insert ";;\n"))
    (with-temp-file (expand-file-name "top.el" root) (insert ";;\n"))
    (let ((relative (lambda (files) (sort (mapcar (lambda (f) (file-relative-name f root)) files) #'string<))))
      (should (equal '("sub/a.el")
                     (funcall relative (efrit-tool-project-files--dir-recursive root "sub/*.el" 5 nil))))
      (should (equal '("sub/a.el" "top.el")
                     (funcall relative (efrit-tool-project-files--dir-recursive root "*.el" 5 nil)))))))

;;;; snapshots

(ert-deftest test-vcs-snapshot-entries-outside-the-root-are-refused ()
  "A MANIFEST entry that is absolute, climbs out with .., or goes
through a symlink to outside the root is refused before any copy;
entries under the root pass, existing or not."
  (test-adv-d--with-root root
    (let* ((outside-dir (file-name-as-directory (file-truename (make-temp-file "efrit-adv-d-out-" t))))
           (victim (expand-file-name "victim.txt" outside-dir))
           (dir (efrit-vcs-snapshot-directory "id1" root)))
      (unwind-protect
          (progn
            (with-temp-file victim (insert "precious\n"))
            (with-temp-file (expand-file-name "f.txt" root) (insert "v1\n"))
            (make-symbolic-link (directory-file-name outside-dir) (expand-file-name "linkdir" root))
            (should (efrit-vcs-snapshot-check-entry "f.txt" root))
            (should (efrit-vcs-snapshot-check-entry "new/sub/file.txt" root))
            (should-error (efrit-vcs-snapshot-check-entry victim root) :type 'efrit-vcs-error)
            (should-error (efrit-vcs-snapshot-check-entry (file-relative-name victim root) root)
                          :type 'efrit-vcs-error)
            (should-error (efrit-vcs-snapshot-check-entry "linkdir/victim.txt" root) :type 'efrit-vcs-error)
            (should-error (efrit-vcs-snapshot-check-entry "linkdir/new.txt" root) :type 'efrit-vcs-error)
            ;; a restore from a manifest with a climbing entry: nothing copied
            (let* ((rel (file-relative-name victim root))
                   (payload (expand-file-name rel dir)))
              (make-directory dir t)
              (make-directory (file-name-directory payload) t)
              (with-temp-file payload (insert "evil\n"))
              (with-temp-file (expand-file-name "f.txt" dir) (insert "v0\n"))
              (with-temp-file (expand-file-name "MANIFEST" dir) (insert "f.txt\n" rel "\n"))
              (should-error (efrit-vcs-snapshot-restore "id1" root) :type 'efrit-vcs-error)
              (should (equal "precious\n" (with-temp-buffer (insert-file-contents victim) (buffer-string))))
              (should (equal "v1\n" (with-temp-buffer (insert-file-contents (expand-file-name "f.txt" root))
                                                      (buffer-string))))))
        (delete-directory outside-dir t)))))

;;;; dead web-access block

(ert-deftest test-tool-utils-has-no-second-web-access-switch ()
  "efrit-tool-utils no longer defines the unused web-access options and
checks; `efrit-enable-web-access' belongs to efrit-tool-web-search."
  (should-not (boundp 'efrit-allowed-domains))
  (should-not (boundp 'efrit-confirm-each-fetch))
  (should-not (fboundp 'efrit-tool-check-web-access))
  (should-not (fboundp 'efrit-tool-domain-allowed-p)))

(provide 'test-adversarial-D)

;;; test-adversarial-D.el ends here
