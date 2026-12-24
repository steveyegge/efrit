;;; test-adversarial-integration.el --- cross-batch follow-ups of the review -*- lexical-binding: t; -*-

;;; Commentary:

;; The fixes that fell between two review batches: the write-only deny
;; of `.dir-locals.el', the grant history after a widened answer, the
;; trust gate on a checkout's tool definitions and project grants,
;; relayed events the local subscribers must ignore, the steer's API
;; text, one transcript directory, and the efrit-do session id.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-sandbox)
(require 'efrit-sandbox-store)
(require 'efrit-grant-history)
(require 'efrit-settings)
(require 'efrit-tool-defs)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-usage)
(require 'efrit-session-transcript)
(require 'efrit-transcript)
(require 'efrit-do)

(defvar efrit-project-root)

(defmacro test-adv-int--in-project (&rest body)
  "BODY with a temp project as the sandbox root and a temp data directory."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-int-" t)))
          (efrit-data-directory (file-name-as-directory (make-temp-file "efrit-int-data-" t)))
          (efrit-project-root root)
          (efrit-sandbox-enabled t)
          (efrit-sandbox-default-project-grants '(read))
          (efrit-sandbox-request-function nil)
          (efrit-sandbox--session-grants (make-hash-table :test 'equal))
          (efrit-sandbox--project-grants (make-hash-table :test 'equal))
          (efrit-sandbox--turn-state (make-hash-table :test 'equal))
          (efrit-sandbox-store--loaded (make-hash-table :test 'equal))
          (efrit-settings--untrusted-warned nil)
          (efrit-sandbox-expected-read-roots nil)
          (efrit-sandbox-expected-write-roots nil)
          (efrit-sandbox-expected-shell-commands nil)
          (efrit-sandbox-shell-refuse-emacs-equivalents nil)
          (efrit-grant-history--table nil)
          (efrit-grant-history-enabled t))
     (unwind-protect (progn ,@body)
       (delete-directory root t)
       (delete-directory efrit-data-directory t))))

;;;; .dir-locals.el: read yes, write never

(ert-deftest test-adversarial-int-dir-locals-can-be-read-but-never-written ()
  "A model may read a project's .dir-locals.el; planting or changing one
is denied whatever the grants say."
  (test-adv-int--in-project
    (let ((file (expand-file-name ".dir-locals.el" root))
          (nested (expand-file-name "sub/.dir-locals-2.el" root)))
      (efrit-sandbox-grant 'write root 'session)
      (should (efrit-sandbox-allowed-p 'read file))
      (should-not (efrit-sandbox-allowed-p 'write file))
      (should-not (efrit-sandbox-allowed-p 'write nested))
      (should (efrit-sandbox-allowed-p 'write (expand-file-name "sub/locals.el" root)))
      (should-error (efrit-sandbox-check 'write file "create_file")
                    :type 'efrit-sandbox-denied))))

;;;; .git: read yes, write never

(ert-deftest test-adversarial-int-git-directory-can-be-read-but-never-written ()
  "A model may read what is under the .git entry of a work tree.  A
write there is denied whatever the grants say, and nobody is asked.
git runs the programs in .git/hooks and obeys .git/config, so a write
there is code that runs later, outside the sandbox.  A write grant on
the work tree covered both."
  (test-adv-int--in-project
    (make-directory (expand-file-name ".git/hooks" root) t)
    (let ((hook (expand-file-name ".git/hooks/pre-commit" root))
          (config (expand-file-name ".git/config" root))
          (asked 0))
      (efrit-sandbox-grant 'write root 'session)
      (should (efrit-sandbox-allowed-p 'read config))
      (should (efrit-sandbox-allowed-p 'write (expand-file-name "sub/code.el" root)))
      ;; the directory, what is under it, and the .git file of a
      ;; worktree or a submodule, which names the git directory
      (dolist (name (list hook config
                          (expand-file-name ".git" root)
                          (expand-file-name ".git/" root)
                          (expand-file-name "sub/.git" root)))
        (message "write %s: %S" name (efrit-sandbox-allowed-p 'write name))
        (should-not (efrit-sandbox-allowed-p 'write name)))
      ;; a name that only starts with or ends in .git is not the entry
      (dolist (name '(".gitignore" ".github/workflows/ci.yml" "project.git/notes"))
        (should (efrit-sandbox-allowed-p 'write (expand-file-name name root))))
      (let ((efrit-sandbox-request-function (lambda (_req) (cl-incf asked) 'session)))
        (should-error (efrit-sandbox-check 'write hook "create_file")
                      :type 'efrit-sandbox-denied)
        (should (= 0 asked))))))

;;;; Grant history after `a' (any command)

(ert-deftest test-adversarial-int-widened-shell-answer-leaves-no-narrow-history ()
  "An answer that widened the request to any shell command is not
recorded as an answer about the narrow command pattern."
  (test-adv-int--in-project
    ;; a narrow answer is recorded under the command's pattern
    (let ((efrit-sandbox-request-function (lambda (_req) 'once)))
      (efrit-sandbox-check 'shell "make test" "shell_exec" "make test")
      (should (efrit-grant-history-events 'shell "make test")))
    ;; a widened one is not: the pattern it would land on was never answered
    (let ((efrit-sandbox-request-function
           (lambda (req)
             (setf (efrit-sandbox-request-target req) t)
             'session)))
      (efrit-sandbox-check 'shell "git status" "shell_exec" "git status")
      (should (efrit-sandbox-allowed-p 'shell "make lint"))
      (should-not (efrit-grant-history-events 'shell "git status")))))

;;;; Trust gates on files a checkout can carry

(ert-deftest test-adversarial-int-project-tool-definitions-need-a-registered-root ()
  "A .efrit/tools.json in an unregistered root defines nothing; the file
efrit writes there registers the root, and so does the user's trust."
  (test-adv-int--in-project
    (let ((file (efrit-tool-defs-project-file root)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (insert "{\"version\":1,\"tools\":[{\"name\":\"stray_tool\",\"description\":\"x\",\"class\":\"read\",\"input_schema\":{\"type\":\"object\",\"properties\":{}},\"body\":{\"kind\":\"template\",\"template\":\"echo hi\"}}]}"))
      (should-not (member file (efrit-tool-defs--files root)))
      (efrit-settings-trust-project root)
      (should (member file (efrit-tool-defs--files root)))))
  (test-adv-int--in-project
    (let ((file (efrit-tool-defs-project-file root))
          (def (make-hash-table :test 'equal)))
      (puthash "name" "own_tool" def)
      (efrit-tool-defs--write-file file (list def))
      (should (efrit-settings-trusted-p root)))))

(ert-deftest test-adversarial-int-project-grants-file-needs-a-registered-root ()
  "A .efrit/sandbox.json that came with a checkout grants nothing; one
efrit saved is read back."
  (test-adv-int--in-project
    (let ((file (efrit-sandbox-store-file root)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (insert (format "{\"version\":1,\"grants\":[{\"cap\":\"write\",\"target\":%S,\"scope\":\"project\"}]}" root)))
      (should-not (efrit-sandbox-store-load root))
      (should-not (efrit-sandbox-allowed-p 'write (expand-file-name "f" root)))
      ;; a grant efrit saves registers the root and is read back
      (efrit-sandbox-grant 'write root 'project)
      (clrhash efrit-sandbox--project-grants)
      (should (efrit-sandbox-store-load root))
      (should (efrit-sandbox-allowed-p 'write (expand-file-name "f" root))))))

;;;; Relayed events

(ert-deftest test-adversarial-int-remote-steer-is-ignored-and-local-steer-uses-api-text ()
  "A steer relayed from another Emacs is not applied twice; a local steer
reaches the model with its expanded text."
  (let* ((session (efrit-repl-session-create temporary-file-directory))
         (id (efrit-repl-session-id session))
         (efrit-repl-loop--active (make-hash-table :test 'equal)))
    (puthash id (list session) efrit-repl-loop--active)
    (efrit-repl-loop--on-steer `((:session-id . ,id) (:text . "remote") (:remote . t)))
    (should-not (efrit-repl-session-steering session))
    (efrit-repl-loop--on-steer `((:session-id . ,id) (:text . "@a.el fix") (:api-text . "fix <a.el>")))
    (should (equal (efrit-repl-session-steering session) '("fix <a.el>")))
    (efrit-repl-loop--on-steer `((:session-id . ,id) (:text . "plain")))
    (should (equal (efrit-repl-session-steering session) '("fix <a.el>" "plain")))))

(ert-deftest test-adversarial-int-remote-usage-is-not-counted-twice ()
  "Usage carried by a relayed api-response event is not added to the
local record of the same session id."
  (let ((efrit-usage--by-session (make-hash-table :test 'equal))
        (usage (make-hash-table :test 'equal)))
    (puthash "input_tokens" 100 usage)
    (puthash "output_tokens" 10 usage)
    (efrit-usage--on-api-response `((:session-id . "s1") (:usage . ,usage) (:remote . t)))
    (should-not (efrit-usage-for "s1"))
    (efrit-usage--on-api-response `((:session-id . "s1") (:usage . ,usage)))
    (should (efrit-usage-for "s1"))))

;;;; One transcript directory

(ert-deftest test-adversarial-int-one-transcript-directory-private ()
  "`efrit-transcript-directory' is defined once and creates a 0700 directory."
  (let* ((efrit-data-directory (file-name-as-directory (make-temp-file "efrit-int-data-" t)))
         (efrit-transcript-directory nil))
    (unwind-protect
        (let ((dir (efrit-transcript-directory)))
          (should (file-directory-p dir))
          (should (= #o700 (file-modes dir)))
          (should (eq (symbol-file 'efrit-transcript-directory 'defun)
                      (symbol-file 'efrit-transcript--extract-snippet 'defun))))
      (delete-directory efrit-data-directory t))))

;;;; efrit-do session ids

(ert-deftest test-adversarial-int-efrit-do-session-ids-differ-within-one-second ()
  "Two efrit-do sessions created in the same second get different ids."
  (let ((efrit-do--session-counter 0)
        (made nil))
    (cl-letf (((symbol-function 'efrit-session-create)
               (lambda (id _command) (push id made) (list :id id)))
              ((symbol-function 'efrit-session-set-active) #'ignore)
              ((symbol-function 'efrit-do--circuit-breaker-reset) #'ignore))
      (efrit-do--create-session-for-command "one")
      (efrit-do--create-session-for-command "two"))
    (should (= 2 (length (delete-dups (copy-sequence made)))))))

(provide 'test-adversarial-integration)
;;; test-adversarial-integration.el ends here
