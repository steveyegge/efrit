;;; test-notes.el --- project notes with supersession -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-notes)
;; loaded here, not inside the consolidation call, so the test's stub
;; of `efrit-ask-once' is not replaced by the real definition
(require 'efrit-ask)

(defmacro test-notes--with-store (&rest body)
  "Run BODY with notes in a throwaway data directory, under a fixed project root."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-notes" t))
          (root (file-name-as-directory (make-temp-file "efrit-notes-proj" t)))
          (efrit-notes--store nil) (efrit-notes--loaded nil))
     (unwind-protect
         (cl-letf (((symbol-function 'efrit-tool--get-project-root) (lambda () root)))
           ,@body)
       (delete-directory efrit-data-directory t)
       (delete-directory root t))))

(ert-deftest test-notes-add-replace-live-and-persist ()
  "Notes are kept per project; a note citing earlier ones takes them out of
the live set but not the file; kinds and refs are checked; the file
round-trips."
  (test-notes--with-store
    (let ((a (efrit-notes-add "tests" "run make check" "fact" nil "model"))
          (b (efrit-notes-add "keymap" "no global keymap" "decision" nil nil))
          (c (efrit-notes-add "tried X" "X failed: no sync" "rejected" nil "model")))
      (should (equal '(1 2 3) (mapcar (lambda (n) (plist-get n :id)) (list a b c))))
      (should (= 3 (length (efrit-notes-live))))
      (should-error (efrit-notes-add "x" "y" "opinion"))
      (should-error (efrit-notes-add "x" "y" "fact" '(99)))
      (should-error (efrit-notes-add "" "y"))
      ;; a correction replaces #1
      (let ((d (efrit-notes-add "tests" "run make test, not check" "fact" '(1) "model")))
        (should (= 4 (plist-get d :id)))
        (should (equal '(2 3 4) (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live))))
        (should (= 4 (length (efrit-notes-all))))
        (should (memql 1 (efrit-notes-replaced-ids))))
      ;; reload from the file
      (setq efrit-notes--store nil efrit-notes--loaded nil)
      (should (equal '(2 3 4) (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live))))
      (should (equal '(1) (plist-get (efrit-notes-get 4) :refs)))
      (should (equal "rejected" (plist-get (efrit-notes-get 3) :kind)))
      ;; another project sees nothing
      (cl-letf (((symbol-function 'efrit-tool--get-project-root) (lambda () "/elsewhere/")))
        (should (null (efrit-notes-live))))
      ;; the user forgets one for good
      (efrit-notes-forget 3)
      (should (= 3 (length (efrit-notes-all))))
      (should-not (efrit-notes-get 3)))))

(ert-deftest test-notes-prompt-section-newest-first-under-budget ()
  (test-notes--with-store
    (should (equal "" (efrit-notes-prompt-section)))
    (dotimes (i 5)
      (efrit-notes-add (format "note %d" i) (make-string 400 ?x) "fact" nil "model"))
    (let* ((efrit-notes-prompt-max-chars 1000)
           (section (efrit-notes-prompt-section)))
      (should (string-match-p "PROJECT NOTES" section))
      ;; the newest two fit (about 450 chars each); older ones are counted
      (should (string-match-p "#5 \\[fact\\] note 4" section))
      (should (string-match-p "#4 \\[fact\\] note 3" section))
      (should-not (string-match-p "#1 " section))
      (should (string-match-p "3 older notes not shown" section))
      ;; newest first
      (should (< (string-match "#5 " section) (string-match "#4 " section))))
    (let ((efrit-notes-enabled nil))
      (should (equal "" (efrit-notes-prompt-section))))))

(ert-deftest test-notes-tools ()
  (test-notes--with-store
    (should (string-match-p "Note #1 kept (fact)" (efrit-notes-handle-note '(("title" . "a") ("text" . "b")))))
    (should (string-match-p "Note #2 kept (rejected)"
                            (efrit-notes-handle-note '(("title" . "no X") ("text" . "X breaks Y") ("kind" . "rejected")))))
    (should (string-match-p "Note #3 kept" (efrit-notes-handle-note '(("title" . "a2") ("text" . "b2") ("replaces" . [1])))))
    (should-error (efrit-notes-handle-note '(("title" . "a") ("text" . "b") ("kind" . "fiction"))))
    (let ((all (efrit-notes-handle-notes '(("all" . t))))
          (live (efrit-notes-handle-notes nil))
          (rejected (efrit-notes-handle-notes '(("kind" . "rejected")))))
      (should (string-match-p "#1 \\[fact\\] a" all))
      (should (string-match-p "replaced by a later note" all))
      (should-not (string-match-p "#1 \\[fact\\] a:" live))
      (should (string-match-p "#3 \\[fact\\] a2 (replaces #1)" live))
      (should (string-match-p "#2 \\[rejected\\] no X" rejected))
      (should-not (string-match-p "#3" rejected)))
    (should (equal "No notes match." (efrit-notes-handle-notes '(("query" . "zzz")))))
    (should (string-match-p "no X" (efrit-notes-handle-notes '(("query" . "breaks")))))))

(ert-deftest test-notes-consolidation-writes-replacements ()
  "The consolidation request's JSON becomes replacement notes citing the
merged ones, each id used once, unknown ids ignored; a failed request
writes nothing."
  (test-notes--with-store
    (efrit-notes-add "tests" "run make check" "fact" nil "model")
    (efrit-notes-add "tests again" "make check runs the tests" "fact" nil "model")
    (efrit-notes-add "keymap" "none" "decision" nil nil)
    (let ((result nil) (asks nil))
      (cl-letf (((symbol-function 'efrit-ask-once)
                 (lambda (prompt callback &rest _)
                   (push prompt asks)
                   (funcall callback "Here you go:\n[{\"title\": \"tests\", \"text\": \"make check runs the tests\", \"kind\": \"fact\", \"replaces\": [1, 2, 1, 77]}]" nil)
                   nil)))
        (efrit-notes-consolidate nil (lambda (n err) (setq result (cons n err)))))
      (should (equal '(1 . nil) result))
      (should (string-match-p "#3 \\[decision\\] keymap" (car asks)))
      (should (equal '(3 4) (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live))))
      (should (equal '(1 2) (plist-get (efrit-notes-get 4) :refs)))
      (should (equal "consolidation" (plist-get (efrit-notes-get 4) :by)))
      ;; failure
      (cl-letf (((symbol-function 'efrit-ask-once)
                 (lambda (_prompt callback &rest _) (funcall callback nil "boom") nil)))
        (efrit-notes-consolidate nil (lambda (n err) (setq result (cons n err)))))
      (should (equal '(nil . "boom") result))
      (should (= 4 (length (efrit-notes-all)))))))

(ert-deftest test-notes-register-tools ()
  (require 'efrit-tool-registry)
  (let ((efrit-tool-registry nil))
    (efrit-notes-ensure-tools)
    (should (eq 'write (efrit-tool-registry-class "note")))
    (should (eq 'read (efrit-tool-registry-class "notes")))))

(provide 'test-notes)
;;; test-notes.el ends here
