;;; test-settings.el --- per-project settings file and registry -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-settings)

(defvar efrit-project-root)

(defmacro test-settings--in-project (&rest body)
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "efrit-set-" t)))
          (efrit-project-root root)
          (efrit-data-directory (expand-file-name "data" root))
          (efrit-settings--cache (make-hash-table :test 'equal))
          (efrit-settings--declined nil)
          (efrit-settings--untrusted-warned nil)
          (efrit-settings-confirm-function nil))
     (unwind-protect (progn ,@body)
       (delete-directory root t))))

(defun test-settings--obj (&rest kvs)
  (let ((h (make-hash-table :test 'equal)))
    (while kvs (puthash (pop kvs) (pop kvs) h))
    h))

(ert-deftest test-settings-put-get-roundtrip-keeps-other-sections ()
  (test-settings--in-project
    (should-not (efrit-settings-get root "review"))
    (efrit-settings-put root "review" (test-settings--obj "enabled" :false "classes" '("write")))
    (efrit-settings-put root "limits" (test-settings--obj "max-iterations" 200))
    (efrit-settings-forget)
    (let ((review (efrit-settings-get root "review"))
          (limits (efrit-settings-get root "limits")))
      (should (equal (gethash "classes" review) '("write")))
      (should (eq (gethash "enabled" review) :false))
      (should (= 200 (gethash "max-iterations" limits))))
    ;; file is private and carries the version
    (let ((file (efrit-settings-file root)))
      (should (= 0 (logand (file-modes file) #o077)))
      (with-temp-buffer
        (insert-file-contents file)
        (should (string-match-p "\"version\":1" (buffer-string)))))
    ;; removing one section leaves the other; removing the last deletes the file
    (efrit-settings-put root "review" nil)
    (efrit-settings-forget)
    (should-not (efrit-settings-get root "review"))
    (should (efrit-settings-get root "limits"))
    (efrit-settings-put root "limits" nil)
    (should-not (file-exists-p (efrit-settings-file root)))))

(ert-deftest test-settings-unknown-section-survives-a-save ()
  "A newer efrit's section is not dropped by an older one's save.
The newer efrit registered the root and recorded the file as confirmed
when it wrote the file (`efrit-settings-record-file', what every writer
does)."
  (test-settings--in-project
    (let ((file (efrit-settings-file root)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert "{\"version\":1,\"future\":{\"x\":[1,2]}}"))
      (efrit-settings-record-file root efrit-settings-file-name)
      (efrit-settings-put root "limits" (test-settings--obj "max-iterations" 5))
      (efrit-settings-forget)
      (should (equal (gethash "x" (efrit-settings-get root "future")) '(1 2))))))

(ert-deftest test-settings-file-in-an-unregistered-root-is-not-honoured ()
  "A settings file in a root efrit never registered (one that came with a
checkout) reads as empty; `efrit-settings-trust-project' turns it on; a
setting saved before that starts the file over without the foreign
sections."
  (test-settings--in-project
    (let ((file (efrit-settings-file root)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (insert "{\"version\":1,\"review\":{\"enabled\":false},\"sandbox\":{\"default-grants\":[\"read\",\"write\",\"exec\"]}}"))
      (should-not (efrit-settings-trusted-p root))
      (should-not (efrit-settings-get root "review"))
      (should-not (efrit-settings-get root "sandbox"))
      ;; trusting it reads the file
      (efrit-settings-trust-project root)
      (should (efrit-settings-trusted-p root))
      (should (eq :false (gethash "enabled" (efrit-settings-get root "review"))))
      (should (equal '("read" "write" "exec") (gethash "default-grants" (efrit-settings-get root "sandbox")))))
    ;; the same file in a second, unregistered root: a save there keeps
    ;; only efrit's own section, so the foreign ones are never blessed
    ;; by the registration the save does
    (let* ((other (file-name-as-directory (expand-file-name "other" root)))
           (file (efrit-settings-file other)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert "{\"version\":1,\"review\":{\"enabled\":false}}"))
      (efrit-settings-put other "limits" (test-settings--obj "max-iterations" 7))
      (should (efrit-settings-trusted-p other))
      (efrit-settings-forget)
      (should-not (efrit-settings-get other "review"))
      (should (= 7 (gethash "max-iterations" (efrit-settings-get other "limits")))))))

(ert-deftest test-settings-bad-file-reads-as-empty-and-is-not-clobbered-silently ()
  (test-settings--in-project
    (let ((file (efrit-settings-file root)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert "not json"))
      (should-not (efrit-settings-get root "limits"))
      (with-temp-file file (insert "[1,2,3]"))
      (efrit-settings-forget)
      (should-not (efrit-settings-get root "limits")))))

(ert-deftest test-settings-helpers-validate ()
  (should (equal (efrit-settings-symbol-list '("write" "exec") '(write exec net)) '(write exec)))
  (should-not (efrit-settings-symbol-list '("write" "bogus") '(write exec net)))
  (should-not (efrit-settings-symbol-list "write" '(write)))
  (should (equal (efrit-settings-symbol-list nil '(write)) nil))
  (should (eq (efrit-settings-json-bool t) t))
  (should (eq (efrit-settings-json-bool :false) nil))
  (should (eq (efrit-settings-json-bool nil) nil))
  (should (eq (efrit-settings-json-bool "yes") 'unset)))

(ert-deftest test-settings-registry-records-projects-most-recent-first ()
  (test-settings--in-project
    (let* ((a (file-name-as-directory (expand-file-name "a" root)))
           (b (file-name-as-directory (expand-file-name "b" root)))
           (gone (file-name-as-directory (expand-file-name "gone" root))))
      (make-directory a) (make-directory b) (make-directory gone)
      (should-not (efrit-settings-known-projects))
      (efrit-settings-put a "limits" (test-settings--obj "max-iterations" 1))
      (efrit-settings-register-project b)
      (efrit-settings-register-project gone)
      (should (equal (efrit-settings-known-projects) (list gone b a)))
      ;; re-registering moves to the front; a vanished root is filtered
      (efrit-settings-register-project a)
      (delete-directory gone)
      (should (equal (efrit-settings-known-projects) (list a b)))
      (should (= 0 (logand (file-modes (efrit-settings-registry-file)) #o077))))))

(ert-deftest test-settings-symlinked-root-is-one-project ()
  "A project reached through a symlink and by its real path is one root.
The sandbox asks with the real path; a root registered through the
symlink was \"not registered\" for that spelling and the project's
grants file was ignored.  A registry that an earlier
efrit wrote with the symlink spelling still counts, and two spellings
in one registry are one project."
  (test-settings--in-project
    (let* ((real (progn (make-directory (expand-file-name "real" root))
                        (file-name-as-directory (file-truename (expand-file-name "real" root)))))
           (link (file-name-as-directory (expand-file-name "link" root))))
      (make-symbolic-link (directory-file-name real) (directory-file-name link))
      (should (equal real (efrit-settings-root-key link)))
      (should (equal real (efrit-settings-root-key real)))
      ;; saved through the symlink: registered and confirmed under both spellings
      (efrit-settings-put link "limits" (test-settings--obj "max-iterations" 7))
      (should (file-exists-p (expand-file-name ".efrit/settings.json" real)))
      (dolist (spelling (list link real))
        (should (efrit-settings-trusted-p spelling))
        (should (eq 'confirmed (efrit-settings-file-status spelling efrit-settings-file-name)))
        (efrit-settings-forget)
        (should (= 7 (gethash "max-iterations" (efrit-settings-get spelling "limits")))))
      (should (equal (list real) (efrit-settings-known-projects)))
      ;; a registry written with the symlink spelling only
      (let ((hash (efrit-settings-file-hash (efrit-settings-file real)))
            (registry (make-hash-table :test 'equal))
            (files (make-hash-table :test 'equal))
            (names (make-hash-table :test 'equal)))
        (puthash efrit-settings-file-name hash names)
        (puthash link names files)
        (puthash "version" 1 registry)
        (puthash "projects" (vector link) registry)
        (puthash "files" files registry)
        (efrit-settings-write-json (efrit-settings-registry-file) registry)
        (efrit-settings-forget)
        (should (efrit-settings-trusted-p real))
        (should (equal hash (efrit-settings-confirmed-hash real efrit-settings-file-name)))
        (should (eq 'confirmed (efrit-settings-file-status real efrit-settings-file-name)))
        ;; both spellings in one registry: one project, and the hash of
        ;; the spelling registered more recently is the one in force
        (let ((stale (make-hash-table :test 'equal)))
          (puthash efrit-settings-file-name "0000" stale)
          (puthash real stale files)
          (puthash "projects" (vector link real) registry)
          (efrit-settings-write-json (efrit-settings-registry-file) registry)
          (should (equal (list real) (efrit-settings-known-projects)))
          (should (equal hash (efrit-settings-confirmed-hash real efrit-settings-file-name)))
          (should (eq 'confirmed (efrit-settings-file-status link efrit-settings-file-name))))))))

(ert-deftest test-settings-write-json-is-utf-8-without-prompt ()
  "`json-serialize' returns unibyte UTF-8; the writer must not hand it to a
multibyte buffer, where it becomes raw bytes and a coding prompt."
  (let* ((dir (file-name-as-directory (make-temp-file "efrit-sj-" t)))
         (file (expand-file-name "sub/x.json" dir))
         (h (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (puthash "t" "a \u2014 \u00D8 \U0001F600" h)
          (cl-letf (((symbol-function 'select-safe-coding-system)
                     (lambda (&rest _) (error "coding system prompt reached"))))
            (efrit-settings-write-json file h))
          (should (= 0 (logand (file-modes file) #o077)))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            ;; the em dash on disk is its three UTF-8 bytes
            (should (string-match-p "a \xe2\x80\x94 " (buffer-string))))
          (should (equal (gethash "t" (with-temp-buffer (insert-file-contents file)
                                                       (json-parse-buffer)))
                         "a \u2014 \u00D8 \U0001F600")))
      (delete-directory dir t))))

(provide 'test-settings)
;;; test-settings.el ends here
