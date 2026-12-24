;;; test-tui.el --- the efrit-tui test Emacs: isolation -*- lexical-binding: t; -*-

;;; Commentary:
;; bin/efrit-tui runs a second Emacs, and a scenario drives it with
;; real keys.  These tests cover what that Emacs does before efrit
;; loads (lisp/dev/efrit-tui-setup.el).  Each check starts a fresh
;; batch Emacs, because the data directory of efrit is decided when
;; efrit loads.  No test starts tmux or bin/efrit-tui.

;;; Code:

(require 'ert)
(require 'efrit-test-fresh-emacs)

(defconst test-tui--key "not-a-key-for-the-test"
  "What the tests put in ANTHROPIC_API_KEY of the fresh Emacs.")

(defconst test-tui--probe
  '(progn
     (require 'efrit-agent)
     (require 'auth-source)
     (list :emacs-directory user-emacs-directory
           :data-directory efrit-data-directory
           :directory default-directory
           :key (getenv "ANTHROPIC_API_KEY")
           :auth-sources auth-sources
           :lookup (condition-case err
                       (progn (efrit-common-get-api-key) 'found)
                     (error (error-message-string err)))))
  "A form that loads efrit and says where it keeps data and how it finds a key.")

(defmacro test-tui--with-scratch (&rest body)
  "Run BODY with SCRATCH bound to a new directory, which is deleted after."
  (declare (indent 0))
  `(let ((scratch (file-name-as-directory (file-truename (make-temp-file "efrit-tui-test-" t)))))
     (unwind-protect (progn ,@body)
       (delete-directory scratch t))))

(defun test-tui--environment (&rest pairs)
  "The environment of a fresh Emacs: the test key, and PAIRS as \"NAME=VALUE\" strings.
The three variables of bin/efrit-tui are always given, so a value in
the environment of the test run does not reach the fresh Emacs."
  (append pairs
          (list "EFRIT_TUI_SCRATCH=" "EFRIT_TUI_INIT=" "EFRIT_TUI_API="
                (concat "ANTHROPIC_API_KEY=" test-tui--key))))

(ert-deftest test-tui-setup-isolates-before-efrit-loads ()
  "After `efrit-tui-setup-isolate', efrit keeps its data under the scratch
directory, the buffers work in the scratch project, and no API key is
reachable.  Without it the test Emacs used the data directory of the
user, worked where the script started, and sent requests with the key
of the user."
  (test-tui--with-scratch
    (let ((result (efrit-test-fresh-emacs
                   '(efrit-tui-setup)
                   `(progn (efrit-tui-setup-isolate ,scratch) ,test-tui--probe)
                   (test-tui--environment))))
      (message "isolated: %S" result)
      (should (equal (expand-file-name "emacs.d/" scratch) (plist-get result :emacs-directory)))
      (should (string-prefix-p (expand-file-name "emacs.d/" scratch)
                               (or (plist-get result :data-directory) "")))
      (should (equal (expand-file-name "project/" scratch) (plist-get result :directory)))
      (should (file-directory-p (expand-file-name "project/" scratch)))
      (should-not (plist-get result :key))
      (should-not (plist-get result :auth-sources))
      ;; efrit's own lookup finds no key
      (should (stringp (plist-get result :lookup)))
      (should (string-match-p "No API key found" (plist-get result :lookup))))))

(ert-deftest test-tui-setup-keeps-the-key-for-the-real-api ()
  "With REAL-API the directories are the scratch ones, and the key stays."
  (test-tui--with-scratch
    (let ((result (efrit-test-fresh-emacs
                   '(efrit-tui-setup)
                   `(progn (efrit-tui-setup-isolate ,scratch t) ,test-tui--probe)
                   (test-tui--environment))))
      (message "real API: %S" result)
      (should (equal (expand-file-name "emacs.d/" scratch) (plist-get result :emacs-directory)))
      (should (equal (expand-file-name "project/" scratch) (plist-get result :directory)))
      (should (equal test-tui--key (plist-get result :key)))
      (should (plist-get result :auth-sources)))))

(ert-deftest test-tui-setup-refuses-after-efrit-loaded ()
  "With efrit-config loaded the data directory is decided, so the
isolation signals an error and makes nothing."
  (test-tui--with-scratch
    (let ((result (efrit-test-fresh-emacs
                   '(efrit-tui-setup efrit-config)
                   `(condition-case err
                        (progn (efrit-tui-setup-isolate ,scratch) 'isolated)
                      (error (error-message-string err)))
                   (test-tui--environment))))
      (message "after efrit-config: %S" result)
      (should (stringp result))
      (should (string-match-p "efrit-config is loaded" result))
      (should-not (file-exists-p (expand-file-name "emacs.d/" scratch))))))

(ert-deftest test-tui-setup-reads-the-environment-of-the-script ()
  "`efrit-tui-setup-from-environment' isolates in EFRIT_TUI_SCRATCH.  With
EFRIT_TUI_INIT=user it changes nothing.  With no scratch directory it
makes one, and that directory is gone when the Emacs has exited."
  (test-tui--with-scratch
    (let ((given (efrit-test-fresh-emacs
                  '(efrit-tui-setup)
                  `(progn (efrit-tui-setup-from-environment) ,test-tui--probe)
                  (test-tui--environment (concat "EFRIT_TUI_SCRATCH=" scratch))))
          (user (efrit-test-fresh-emacs
                 '(efrit-tui-setup)
                 '(list :before user-emacs-directory
                        :returned (efrit-tui-setup-from-environment)
                        :after user-emacs-directory
                        :key (getenv "ANTHROPIC_API_KEY"))
                 ;; its own directory: the run above made emacs.d/ in SCRATCH
                 (test-tui--environment
                  (concat "EFRIT_TUI_SCRATCH=" (expand-file-name "untouched/" scratch))
                  "EFRIT_TUI_INIT=user")))
          (made (efrit-test-fresh-emacs
                 '(efrit-tui-setup)
                 '(list :project (efrit-tui-setup-from-environment)
                        :exists (file-directory-p default-directory))
                 (test-tui--environment))))
      (message "given: %S\nuser: %S\nmade: %S" given user made)
      (should (equal (expand-file-name "project/" scratch) (plist-get given :directory)))
      (should-not (plist-get given :key))
      ;; the init file of the user ran: nothing is changed
      (should (stringp (plist-get user :before)))
      (should (equal (plist-get user :before) (plist-get user :after)))
      (should-not (plist-get user :returned))
      (should (equal test-tui--key (plist-get user :key)))
      (should-not (file-exists-p (expand-file-name "untouched/" scratch)))
      ;; a directory that the test Emacs made is deleted at its exit
      (should (stringp (plist-get made :project)))
      (should (eq t (plist-get made :exists)))
      (should-not (file-exists-p (plist-get made :project))))))

(defconst test-tui--init-file
  (expand-file-name "bin/efrit-tui-init.el" efrit-test-fresh-emacs-root)
  "The init file that bin/efrit-tui loads into the test Emacs.")

(ert-deftest test-tui-init-file-isolates-before-it-loads-efrit ()
  "bin/efrit-tui-init.el isolates the test Emacs before it loads efrit.
The data directory of efrit is decided at its load, so the order in
the init file is what the test covers.  `server-start' is a stub: the
test starts no server."
  (test-tui--with-scratch
    (let ((result (efrit-test-fresh-emacs
                   '(server)
                   `(progn (fset 'server-start #'ignore)
                           (load ,test-tui--init-file nil t)
                           ,test-tui--probe)
                   (test-tui--environment (concat "EFRIT_TUI_SCRATCH=" scratch)))))
      (message "init file: %S" result)
      (should (string-prefix-p (expand-file-name "emacs.d/" scratch)
                               (or (plist-get result :data-directory) "")))
      (should (equal (expand-file-name "project/" scratch) (plist-get result :directory)))
      (should-not (plist-get result :key)))))

(provide 'test-tui)

;;; test-tui.el ends here
