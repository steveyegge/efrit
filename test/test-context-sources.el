;;; test-context-sources.el --- Tests for efrit-context-sources -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'efrit-test-sandbox-helpers)
(require 'efrit-context-sources)
(require 'efrit-repl-session)

(defmacro test-ctx--with-buffer (name content &rest body)
  "Run BODY in a fresh emacs-lisp-mode buffer NAME containing CONTENT."
  (declare (indent 2))
  `(with-temp-buffer
     (rename-buffer ,name t)
     (emacs-lisp-mode)
     (insert ,content)
     (goto-char (point-min))
     ,@body))

(ert-deftest test-ctx-snapshot-basic-fields ()
  (test-ctx--with-buffer "ctx-basic.el" "(defun foo ()\n  (bar))\n"
    (forward-line 1)
    (let* ((efrit-context-sources '(buffer position))
           (snap (efrit-context-snapshot (current-buffer))))
      (should (string-prefix-p "<editor-context>" snap))
      (should (string-suffix-p "</editor-context>" snap))
      (should (string-match-p "Buffer: ctx-basic.el" snap))
      (should (string-match-p "Mode: emacs-lisp-mode" snap))
      (should (string-match-p "Point: line 2, column 0" snap))
      (should (string-match-p "State: modified" snap)))))

(ert-deftest test-ctx-snapshot-region ()
  (test-ctx--with-buffer "ctx-region" "alpha\nbeta\ngamma\n"
    (transient-mark-mode 1)
    (set-mark 7)                        ; start of "beta"
    (goto-char 11)                      ; end of "beta"
    (activate-mark)
    (let* ((efrit-context-sources '(region))
           (snap (efrit-context-snapshot (current-buffer))))
      (should (string-match-p "Active region: line 2 col 0 to line 2 col 4 (4 chars)" snap))
      (should (string-match-p "<<<REGION\nbeta\n>>>" snap)))))

(ert-deftest test-ctx-snapshot-region-truncated ()
  (test-ctx--with-buffer "ctx-region-big" (make-string 100 ?x)
    (transient-mark-mode 1)
    (set-mark (point-min))
    (goto-char (point-max))
    (activate-mark)
    (let* ((efrit-context-sources '(region))
           (efrit-context-region-max-chars 10)
           (snap (efrit-context-snapshot (current-buffer))))
      (should (string-match-p "\\[truncated around point\\]" snap))
      ;; point is at the end: the window keeps the last 10 chars
      (should (string-match-p "<<<REGION\n\\.\\.\\.\nxxxxxxxxxx\n>>>" snap)))))

(ert-deftest test-ctx-snapshot-nil-when-no-sources ()
  (test-ctx--with-buffer "ctx-none" "x"
    (let ((efrit-context-sources nil))
      (should-not (efrit-context-snapshot (current-buffer))))))

(ert-deftest test-ctx-custom-source-function-and-error-isolation ()
  (test-ctx--with-buffer "ctx-custom" "x"
    (let* ((efrit-context-sources
            (list (lambda (_b) (error "kaboom"))
                  (lambda (b) (format "Custom: %s" (buffer-name b)))
                  'nonexistent-source))
           (snap (efrit-context-snapshot (current-buffer))))
      (should (string-match-p "Custom: ctx-custom" snap))
      (should-not (string-match-p "kaboom" snap)))))

(ert-deftest test-ctx-snapshot-does-not-move-point-or-narrowing ()
  (test-ctx--with-buffer "ctx-pure" "one\ntwo\nthree\n"
    (goto-char 5)
    (narrow-to-region 5 9)
    (let ((efrit-context-sources '(buffer position region project)))
      (efrit-context-snapshot (current-buffer))
      (should (= (point) 5))
      (should (buffer-narrowed-p)))))

(ert-deftest test-ctx-target-buffer-skips-agent-buffer ()
  "From an efrit UI buffer, the target is another buffer, never efrit's own."
  (let ((efrit-context--agent-buffer-p-function
         (lambda (b) (string-prefix-p "*efrit-fake*" (buffer-name b)))))
    (with-temp-buffer
      (rename-buffer "ctx-user-buffer" t)
      (let ((user (current-buffer)))
        (with-temp-buffer
          (rename-buffer "*efrit-fake*" t)
          (let ((target (efrit-context-target-buffer (current-buffer))))
            (should-not (string-prefix-p "*efrit-fake*" (buffer-name target)))))
        ;; From a normal buffer, the target is itself
        (should (eq (efrit-context-target-buffer user) user))))))

(ert-deftest test-ctx-wrap-user-input ()
  (test-ctx--with-buffer "ctx-wrap" "x"
    (let ((efrit-context-sources '(buffer)))
      (let ((wrapped (efrit-context-wrap-user-input "hello" (current-buffer))))
        (should (string-prefix-p "<editor-context>" wrapped))
        (should (string-suffix-p "\n\nhello" wrapped))))
    (let ((efrit-context-sources nil))
      (should (string= (efrit-context-wrap-user-input "hello" (current-buffer))
                       "hello")))))

(ert-deftest test-ctx-repl-session-keeps-plain-text-in-conversation ()
  "Conversation shows what the user typed; api-messages carry the wrapped text."
  (let ((session (efrit-repl-session-create default-directory)))
    (efrit-repl-session-add-user-message session "plain" "<editor-context>..</editor-context>\n\nplain")
    (should (string= (plist-get (car (last (efrit-repl-session-conversation session)))
                                :content)
                     "plain"))
    (should (string-prefix-p "<editor-context>"
                             (alist-get 'content
                                        (car (last (efrit-repl-session-api-messages session))))))))

(ert-deftest test-ctx-target-outside-the-agents-directory ()
  "The agent's directory (where tools and grants run) and the target
file (what \"this file\" means) are two things.  When the target is
outside the directory, the label says so, the editor context carries a
note for the model, and the ⧉ menu offers to adopt the file's project
\(tzz 2026-11-21: the two were confused; 2026-10-16: grants saved
against the wrong project)."
  (require 'efrit-agent)
  (require 'efrit-agent-settings)
  (require 'efrit-tool-utils)
  (let* ((root (make-temp-file "efrit-root-" t))
         (elsewhere (make-temp-file "efrit-elsewhere-" t))
         (inside (expand-file-name "in.el" root))
         (outside (expand-file-name "out.el" elsewhere)))
    (unwind-protect
        (progn
          (with-temp-file inside (insert ";; in\n"))
          (with-temp-file outside (insert ";; out\n"))
          (let ((in-buf (find-file-noselect inside))
                (out-buf (find-file-noselect outside))
                (efrit-project-root (file-name-as-directory root))
                (efrit-context-sources '(buffer project)))
            (unwind-protect
                (progn
                  ;; inside: nothing special
                  (should-not (efrit-context-target-outside-root-p in-buf))
                  (should-not (string-match-p "outside" (efrit-context-describe in-buf)))
                  (should-not (string-match-p "OUTSIDE" (efrit-context-snapshot in-buf)))
                  ;; outside: the label, the note, the warning face in the header model
                  (should (efrit-context-target-outside-root-p out-buf))
                  (should (string-match-p "out\\.el:1 (outside the agent's directory)"
                                          (efrit-context-describe out-buf)))
                  (let ((snap (efrit-context-snapshot out-buf)))
                    (should (string-match-p "OUTSIDE the project root" snap))
                    (should (string-match-p (format "Project root: %s" (regexp-quote (abbreviate-file-name efrit-project-root))) snap)))
                  ;; a buffer with no file is never outside
                  (with-temp-buffer
                    (should-not (efrit-context-target-outside-root-p (current-buffer))))
                  ;; the ⧉ menu, with the outside file as the target: an
                  ;; "adopt its project" entry; adopting moves the agent
                  (with-temp-buffer
                    (efrit-agent-mode)
                    (setq default-directory (file-name-as-directory root))
                    (cl-letf (((symbol-function 'efrit-context-target-buffer) (lambda (&optional _) out-buf))
                              ((symbol-function 'efrit-agent-set-directory)
                               (lambda (d) (setq efrit-project-root (file-name-as-directory d)) d)))
                      (let* ((menu (efrit-agent-settings--target-menu))
                             (keys (delq nil (mapcar (lambda (e) (and (consp e) (car e))) (cdr menu)))))
                        (should (memq 'adopt keys))
                        (should (memq 'visit keys))
                        (should (memq 'dismiss keys))
                        (should (string-match-p "outside the agent's" (nth 1 (cdr (assq 'what (cdr menu))))))
                        ;; the directory menu names the problem too
                        (let ((dmenu (efrit-agent-settings--directory-menu)))
                          (should (assq 'adopt (cdr dmenu)))
                          (should (string-match-p "NOT in it" (nth 1 (cdr (assq 'what (cdr dmenu)))))))
                        (efrit-agent-settings-adopt-target-project)
                        (should (file-equal-p efrit-project-root elsewhere))
                        ;; now the target is inside: no adopt entry
                        (should-not (assq 'adopt (cdr (efrit-agent-settings--target-menu))))))))
              (kill-buffer in-buf) (kill-buffer out-buf))))
      (delete-directory root t) (delete-directory elsewhere t))))

(provide 'test-context-sources)
;;; test-context-sources.el ends here
