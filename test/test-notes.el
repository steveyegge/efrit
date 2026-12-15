;;; test-notes.el --- project notes with supersession -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-notes)
;; loaded here, not inside the consolidation call, so the test's stub
;; of `efrit-ask-once' is not replaced by the real definition
(require 'efrit-ask)

(defmacro test-notes--with-store (&rest body)
  "Run BODY with notes in a throwaway data directory, under a fixed project root.
This Emacs mints ids na-1, na-2, ..."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-notes" t))
          (root (file-name-as-directory (make-temp-file "efrit-notes-proj" t)))
          (efrit-notes--store nil) (efrit-notes--loaded nil)
          (efrit-notes--file-mtime nil) (efrit-notes--removed nil)
          (efrit-notes--read-failures 0) (efrit-notes--dirty nil)
          (efrit-shared-id-prefix "na") (efrit-notes--id-counter 0)
          (efrit-notes--daily nil) (efrit-notes-consolidate-daily nil))
     (unwind-protect
         (cl-letf (((symbol-function 'efrit-tool--get-project-root) (lambda () root)))
           ,@body)
       (when (timerp efrit-notes--daily) (cancel-timer efrit-notes--daily))
       (delete-directory efrit-data-directory t)
       (delete-directory root t))))

(defmacro test-notes--as-other-emacs (&rest body)
  "Run BODY as a second Emacs on the same file: fresh memory, same data directory.
The other Emacs mints ids nb-1, nb-2, ..."
  (declare (indent 0))
  `(let ((efrit-notes--store nil) (efrit-notes--loaded nil)
         (efrit-notes--file-mtime nil) (efrit-notes--removed nil)
         (efrit-shared-id-prefix "nb") (efrit-notes--id-counter 0))
     ,@body))

(defvar test-notes--touch-count 0)

(defun test-notes--touch-file-older ()
  "Give the notes file an mtime this test never saw, as another writer's would be."
  (cl-incf test-notes--touch-count)
  (set-file-times (efrit-notes-file) (time-subtract (current-time) (* 1000 test-notes--touch-count))))

(ert-deftest test-notes-add-replace-live-and-persist ()
  "Notes are kept per project; a note citing earlier ones takes them out of
the live set but not the file; kinds and refs are checked; the file
round-trips."
  (test-notes--with-store
    (let ((a (efrit-notes-add "tests" "run make check" "fact" nil "model"))
          (b (efrit-notes-add "keymap" "no global keymap" "decision" nil nil))
          (c (efrit-notes-add "tried X" "X failed: no sync" "rejected" nil "model")))
      (should (equal '("na-1" "na-2" "na-3") (mapcar (lambda (n) (plist-get n :id)) (list a b c))))
      (should (= 3 (length (efrit-notes-live))))
      (should-error (efrit-notes-add "x" "y" "opinion"))
      (should-error (efrit-notes-add "x" "y" "fact" '("na-99")))
      (should-error (efrit-notes-add "" "y"))
      ;; a correction replaces na-1
      (let ((d (efrit-notes-add "tests" "run make test, not check" "fact" '("na-1") "model")))
        (should (equal "na-4" (plist-get d :id)))
        (should (equal '("na-2" "na-3" "na-4") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live))))
        (should (= 4 (length (efrit-notes-all))))
        (should (member "na-1" (efrit-notes-replaced-ids))))
      ;; reload from the file
      (setq efrit-notes--store nil efrit-notes--loaded nil)
      (should (equal '("na-2" "na-3" "na-4") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live))))
      (should (equal '("na-1") (plist-get (efrit-notes-get "na-4") :refs)))
      (should (equal "rejected" (plist-get (efrit-notes-get "na-3") :kind)))
      ;; another project sees nothing
      (cl-letf (((symbol-function 'efrit-tool--get-project-root) (lambda () "/elsewhere/")))
        (should (null (efrit-notes-live))))
      ;; the user forgets one for good; a citation of it goes too
      (efrit-notes-forget "na-3")
      (should (= 3 (length (efrit-notes-all))))
      (should-not (efrit-notes-get "na-3"))
      (should-error (efrit-notes-forget "na-99"))
      (efrit-notes-forget "na-1")
      (should (null (plist-get (efrit-notes-get "na-4") :refs)))
      (should (equal '("na-2" "na-4") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live)))))))

(ert-deftest test-notes-limits-and-broken-file ()
  "A note's text and its refs are bounded; an unreadable file is left
for two more reads, never written over meanwhile, then moved aside, and
the store starts empty rather than being overwritten later."
  (test-notes--with-store
    (let ((efrit-notes-max-chars 50) (efrit-notes-max-refs 1))
      (should-error (efrit-notes-add "long" (make-string 51 ?x)))
      (should (efrit-notes-add "a" "1"))
      (should (efrit-notes-add "b" "2"))
      (should-error (efrit-notes-add "c" "3" "fact" '("na-1" "na-2")))
      (should (efrit-notes-add "c" "3" "fact" '("na-1" "na-1"))))
    (cl-flet ((file-text () (with-temp-buffer (insert-file-contents (efrit-notes-file)) (buffer-string))))
      (with-temp-file (efrit-notes-file) (insert "{broken"))
      (setq efrit-notes--loaded nil)
      ;; the first failed read keeps the file: a sync tool may still be writing it
      (should (null (efrit-notes-all)))
      (should-not (file-exists-p (concat (efrit-notes-file) ".broken")))
      ;; a save after the second failed read is held back, not written over it
      (efrit-notes-save)
      (should efrit-notes--dirty)
      (should (equal "{broken" (file-text)))
      (should-not (file-exists-p (concat (efrit-notes-file) ".broken")))
      ;; the third failed read moves the file aside; the held save and
      ;; the new note then reach the file
      (efrit-notes-add "fresh" "start")
      (should (file-exists-p (concat (efrit-notes-file) ".broken")))
      (should-not efrit-notes--dirty)
      (should (= 1 (length (efrit-notes-all))))
      (should (string-match-p "fresh" (file-text))))))

(ert-deftest test-notes-two-emacsen-share-the-file ()
  "A note another Emacs wrote survives this one's save; a note this Emacs
forgot does not come back from the other's write."
  (test-notes--with-store
    (efrit-notes-add "ours-1" "x")
    (efrit-notes-add "ours-2" "y")
    (test-notes--as-other-emacs
      (should (= 2 (length (efrit-notes-all))))
      (efrit-notes-add "theirs-3" "z")
      (test-notes--touch-file-older))
    ;; this Emacs adds na-3 beside the other's nb-1; both stay
    (efrit-notes-forget "na-1")
    (let ((n (efrit-notes-add "ours-4" "w")))
      (should (equal "na-3" (plist-get n :id))))
    (should (equal '("na-2" "nb-1" "na-3") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-all))))
    (test-notes--as-other-emacs
      (should (equal '("na-2" "nb-1" "na-3") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-all)))))))

(ert-deftest test-notes-prompt-section-newest-first-under-budget ()
  (test-notes--with-store
    (should (equal "" (efrit-notes-prompt-section)))
    (dotimes (i 5)
      (efrit-notes-add (format "note %d" i) (make-string 400 ?x) "fact" nil "model"))
    (let* ((efrit-notes-prompt-max-chars 1200)
           (section (efrit-notes-prompt-section)))
      (should (string-match-p "PROJECT NOTES" section))
      ;; the header (about 250 chars) counts; the newest two fit (about
      ;; 420 chars each); older ones are counted
      (should (string-match-p "#na-5 \\[fact\\] note 4" section))
      (should (string-match-p "#na-4 \\[fact\\] note 3" section))
      (should-not (string-match-p "#na-1 " section))
      (should (string-match-p "3 older notes not shown" section))
      (should (<= (length section) (+ efrit-notes-prompt-max-chars 80)))
      ;; newest first
      (should (< (string-match "#na-5 " section) (string-match "#na-4 " section))))
    ;; a short newer note after a long one: the list stops at the first
    ;; that does not fit, no gap in the middle
    (efrit-notes-add "short" "s" "fact" nil "model")
    (let* ((efrit-notes-prompt-max-chars 700)
           (section (efrit-notes-prompt-section)))
      (should (string-match-p "#na-6 \\[fact\\] short" section))
      (should (string-match-p "#na-5 \\[fact\\] note 4" section))
      (should-not (string-match-p "#na-4 " section))
      (should (string-match-p "4 older notes not shown" section)))
    (let ((efrit-notes-enabled nil))
      (should (equal "" (efrit-notes-prompt-section))))))

(ert-deftest test-notes-tools ()
  (test-notes--with-store
    (should (string-match-p "Note #na-1 kept (fact)" (efrit-notes-handle-note '(("title" . "a") ("text" . "b")))))
    (should (string-match-p "Note #na-2 kept (rejected)"
                            (efrit-notes-handle-note '(("title" . "no X") ("text" . "X breaks Y") ("kind" . "rejected")))))
    (should (string-match-p "Note #na-3 kept" (efrit-notes-handle-note '(("title" . "a2") ("text" . "b2") ("replaces" . ["na-1"])))))
    (should-error (efrit-notes-handle-note '(("title" . "a") ("text" . "b") ("kind" . "fiction"))))
    (let ((all (efrit-notes-handle-notes '(("all" . t))))
          (live (efrit-notes-handle-notes nil))
          (rejected (efrit-notes-handle-notes '(("kind" . "rejected")))))
      (should (string-match-p "#na-1 \\[fact\\] a" all))
      (should (string-match-p "replaced by a later note" all))
      (should-not (string-match-p "#na-1 \\[fact\\] a:" live))
      (should (string-match-p "#na-3 \\[fact\\] a2 (replaces #na-1)" live))
      (should (string-match-p "#na-2 \\[rejected\\] no X" rejected))
      (should-not (string-match-p "#na-3" rejected)))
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
                   (funcall callback "Here you go:\n[{\"title\": \"tests\", \"text\": \"make check runs the tests\", \"kind\": \"fact\", \"replaces\": [\"na-1\", \"na-2\", \"na-1\", \"na-77\"]}]" nil)
                   nil)))
        (efrit-notes-consolidate nil (lambda (n err) (setq result (cons n err)))))
      (should (equal '(1 . nil) result))
      (should (string-match-p "#na-3 \\[decision\\] keymap" (car asks)))
      (should (equal '("na-3" "na-4") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live))))
      (should (equal '("na-1" "na-2") (plist-get (efrit-notes-get "na-4") :refs)))
      (should (equal "consolidation" (plist-get (efrit-notes-get "na-4") :by)))
      ;; a replacement must keep the kind of what it replaces: a merged
      ;; "rejected" cannot come back as a "fact"; one bad item does not
      ;; stop the others
      (efrit-notes-add "tried Z" "Z: no" "rejected" nil "model")
      (cl-letf (((symbol-function 'efrit-ask-once)
                 (lambda (_prompt callback &rest _)
                   (funcall callback "[{\"title\": \"Z\", \"text\": \"Z is fine\", \"kind\": \"fact\", \"replaces\": [\"na-5\"]}, {\"title\": \"k\", \"text\": \"keymap: none, tests: make check\", \"replaces\": [\"na-3\", \"na-4\"]}, 7]" nil)
                   nil)))
        (efrit-notes-consolidate nil (lambda (n err) (setq result (cons n err)))))
      (should (equal '(1 . nil) result))
      (should (equal "rejected" (plist-get (efrit-notes-get "na-5") :kind)))
      (should (member "na-5" (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live))))
      ;; the merged decision+fact without a kind took the first replaced kind
      (should (equal "decision" (plist-get (efrit-notes-get "na-6") :kind)))
      ;; failure
      (cl-letf (((symbol-function 'efrit-ask-once)
                 (lambda (_prompt callback &rest _) (funcall callback nil "boom") nil)))
        (efrit-notes-consolidate nil (lambda (n err) (setq result (cons n err)))))
      (should (equal '(nil . "boom") result))
      (should (= 6 (length (efrit-notes-all)))))))

(ert-deftest test-notes-daily-consolidation-timer ()
  "The option starts one Emacs timer for every project; nil or a bad
value leaves none."
  (test-notes--with-store
    (let ((efrit-notes-consolidate-daily "07:30"))
      (efrit-notes-ensure-daily-consolidation)
      (should (timerp efrit-notes--daily))
      (let ((efrit-notes-consolidate-daily "25:99"))
        (efrit-notes-ensure-daily-consolidation)
        (should-not efrit-notes--daily))
      (let ((efrit-notes-consolidate-daily nil))
        (efrit-notes-ensure-daily-consolidation)
        (should-not efrit-notes--daily)))))

(ert-deftest test-notes-register-tools ()
  (require 'efrit-tool-registry)
  (let ((efrit-tool-registry nil))
    (efrit-notes-ensure-tools)
    (should (eq 'write (efrit-tool-registry-class "note")))
    (should (eq 'read (efrit-tool-registry-class "notes")))))

(provide 'test-notes)
;;; test-notes.el ends here
