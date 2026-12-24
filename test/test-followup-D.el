;;; test-followup-D.el --- B9.9, B9.10, B9.24: shared files written by several Emacsen -*- lexical-binding: t; -*-

;;; Commentary:
;; B9.9 (E12): the tool-defs history is written once at the turn's end,
;; merged with what another Emacs wrote, and keeps a bounded number of
;; project roots.  B9.10 (D10): timer and note ids are strings unique
;; per writer; plain numeric ids from older files stay valid.  B9.24
;; (C20) is covered by test-stream-deltas-join-once-per-block in
;; test/test-api-stream.el.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'efrit-events)
(require 'efrit-tool-defs)
(require 'efrit-timers)
(require 'efrit-notes)

;;;; B9.9: the tool-defs history

(defmacro test-followup-d--with-history (&rest body)
  "BODY with a fresh data directory and project root and an empty, clean history.
`root' and `efrit-data-directory' are bound; the idle timer is left
armed only when BODY binds `efrit-tool-defs-history-idle-seconds'."
  (declare (indent 0))
  `(let* ((efrit-data-directory (file-name-as-directory (make-temp-file "efrit-fd-data-" t)))
          (root (file-name-as-directory (make-temp-file "efrit-fd-root-" t)))
          (efrit-project-root root)
          (default-directory root)
          (efrit-tool-defs--active-by-root (make-hash-table :test 'equal))
          (efrit-tool-defs--loaded-by-root (make-hash-table :test 'equal))
          (efrit-tool-defs--recent (make-hash-table :test 'equal))
          (efrit-tool-defs--noted (make-hash-table :test 'equal))
          (efrit-tool-defs--history nil)
          (efrit-idle-delay nil)
          (efrit-tool-defs--history-dirty nil)
          (efrit-tool-defs--history-idle-timer nil)
          (efrit-tool-defs-history-idle-seconds nil)
          (efrit-tool-defs-enabled t)
          (efrit-tool-defs-session-threshold 100)
          (efrit-current-session-id "fd-s1"))
     (unwind-protect (progn ,@body)
       (when (timerp efrit-tool-defs--history-idle-timer)
         (cancel-timer efrit-tool-defs--history-idle-timer))
       (delete-directory efrit-data-directory t)
       (delete-directory root t))))

(defun test-followup-d--watch (session &rest shapes)
  "Record one eval_sexp call per head in SHAPES for SESSION."
  (let ((efrit-current-session-id session))
    (dolist (head shapes)
      (let ((input (make-hash-table :test 'equal)))
        (puthash "expr" (format "(%s)" head) input)
        (efrit-tool-defs-watch "eval_sexp" input session)))))

(defun test-followup-d--history-on-disk ()
  "The history file parsed, or nil."
  (and (file-exists-p (efrit-tool-defs-history-file))
       (with-temp-buffer
         (insert-file-contents (efrit-tool-defs-history-file))
         (json-parse-buffer :object-type 'hash-table :array-type 'list))))

(ert-deftest test-followup-d-history-writes-once-at-turn-end ()
  "Recording marks the history dirty and writes nothing; the turn-complete
event writes it once; a clean history is not written again; the exit
hook and, when enabled, an idle timer are in place while it is dirty."
  (test-followup-d--with-history
    (let ((writes 0) (real (symbol-function 'efrit-settings-write-json)))
      (cl-letf (((symbol-function 'efrit-settings-write-json)
                 (lambda (&rest args) (cl-incf writes) (apply real args))))
        (let ((efrit-tool-defs-history-idle-seconds 30))
          (test-followup-d--watch "fd-s1" "vc-git-branch" "project-root" "buffer-list")
          (should efrit-tool-defs--history-dirty)
          (should (= 0 writes))
          (should-not (file-exists-p (efrit-tool-defs-history-file)))
          (should (memq #'efrit-tool-defs-history-save kill-emacs-hook))
          (should (timerp efrit-tool-defs--history-idle-timer))
          ;; the turn ends: one write, the timer is gone
          (efrit-publish 'turn-complete '((:session-id . "fd-s1") (:stop-reason . "end_turn")))
          (should (= 1 writes))
          (should-not efrit-tool-defs--history-dirty)
          (should-not efrit-tool-defs--history-idle-timer)
          (should (gethash "eval_sexp(vc-git-branch) → eval_sexp(project-root)"
                           (gethash (efrit-tool-defs--history-root) (test-followup-d--history-on-disk))))
          ;; nothing changed: the next turn end writes nothing
          (efrit-publish 'turn-complete '((:session-id . "fd-s1") (:stop-reason . "end_turn")))
          (should (= 1 writes))
          ;; a new pair in a second session: dirty again, one more write
          (test-followup-d--watch "fd-s2" "vc-git-branch" "project-root")
          (should efrit-tool-defs--history-dirty)
          (efrit-tool-defs-history-save)
          (should (= 2 writes))
          (should (equal '("fd-s2" "fd-s1")
                         (gethash "sessions"
                                  (gethash "eval_sexp(vc-git-branch) → eval_sexp(project-root)"
                                           (gethash (efrit-tool-defs--history-root)
                                                    (test-followup-d--history-on-disk)))))))))))

(ert-deftest test-followup-d-history-save-merges-the-other-writers-entries ()
  "A save reads the file first and merges another Emacs's table into
ours: its sequences, its sessions on a shared sequence, its noted flag
and its other projects all survive our write."
  (test-followup-d--with-history
    (test-followup-d--watch "fd-s1" "vc-git-branch" "project-root")
    (efrit-tool-defs-history-save)
    (let* ((our-root (efrit-tool-defs--history-root))
           (shared "eval_sexp(vc-git-branch) → eval_sexp(project-root)")
           (theirs (make-hash-table :test 'equal))
           (per-root (make-hash-table :test 'equal))
           (other-root (make-hash-table :test 'equal)))
      ;; the other Emacs writes: the shared sequence with its own
      ;; session and noted, a sequence of its own, another project
      (dolist (spec `((,shared ("other-1") t "2030-01-01T00:00:00Z")
                      ("eval_sexp(a) → eval_sexp(b)" ("other-2") :false "2029-01-01T00:00:00Z")))
        (let ((entry (make-hash-table :test 'equal)))
          (puthash "sessions" (nth 1 spec) entry)
          (puthash "noted" (nth 2 spec) entry)
          (puthash "last" (nth 3 spec) entry)
          (puthash (car spec) entry per-root)))
      (puthash our-root per-root theirs)
      (let ((entry (make-hash-table :test 'equal)))
        (puthash "sessions" '("elsewhere") entry) (puthash "noted" :false entry)
        (puthash "last" "2029-06-01T00:00:00Z" entry)
        (puthash "eval_sexp(c) → eval_sexp(d)" entry other-root))
      (puthash "~/other/" other-root theirs)
      (efrit-settings-write-json (efrit-tool-defs-history-file) (efrit-settings--serializable theirs))
      ;; this Emacs records one more pair and saves
      (test-followup-d--watch "fd-s2" "vc-git-branch" "project-root")
      (efrit-tool-defs-history-save)
      (let* ((disk (test-followup-d--history-on-disk))
             (ours (gethash our-root disk))
             (merged (gethash shared ours)))
        (should (equal '("fd-s2" "fd-s1" "other-1") (gethash "sessions" merged)))
        (should (eq t (gethash "noted" merged)))
        (should (equal "2030-01-01T00:00:00Z" (gethash "last" merged)))
        (should (equal '("other-2") (gethash "sessions" (gethash "eval_sexp(a) → eval_sexp(b)" ours))))
        (should (gethash "eval_sexp(c) → eval_sexp(d)" (gethash "~/other/" disk)))
        ;; and the merged table is what this Emacs now holds
        (should (efrit-tool-defs--history-noted-p (gethash shared (gethash our-root (efrit-tool-defs--history)))))))))

(ert-deftest test-followup-d-history-caps-the-roots ()
  "Past `efrit-tool-defs-history-max-roots' the project least recently
seen is dropped, at record time and at save time."
  (test-followup-d--with-history
    (let ((efrit-tool-defs-history-max-roots 2)
          (roots (list root
                       (file-name-as-directory (make-temp-file "efrit-fd-root2-" t))
                       (file-name-as-directory (make-temp-file "efrit-fd-root3-" t))))
          (keys nil))
      (unwind-protect
          (progn
            (dolist (r roots)
              (let ((efrit-project-root r) (default-directory r))
                ;; a fresh session memory per project, or the second
                ;; project's pair is filed under a rotation of the first's
                (clrhash efrit-tool-defs--recent)
                (test-followup-d--watch "fd-s1" "vc-git-branch" "project-root")
                (push (efrit-tool-defs--history-root) keys)
                ;; push each project into the past, the first furthest
                (puthash "last" (format "2020-01-0%dT00:00:00Z" (length keys))
                         (gethash "eval_sexp(vc-git-branch) → eval_sexp(project-root)"
                                  (gethash (efrit-tool-defs--history-root) (efrit-tool-defs--history))))))
            (setq keys (nreverse keys))
            ;; the third record trimmed the table to two roots; the
            ;; first (oldest "last") is the one that went
            (should (= 2 (hash-table-count (efrit-tool-defs--history))))
            (should-not (gethash (nth 0 keys) (efrit-tool-defs--history)))
            (should (gethash (nth 1 keys) (efrit-tool-defs--history)))
            (should (gethash (nth 2 keys) (efrit-tool-defs--history)))
            ;; the file holds the same two after the save
            (efrit-tool-defs-history-save)
            (should (= 2 (hash-table-count (test-followup-d--history-on-disk)))))
        (dolist (r (cdr roots)) (delete-directory r t))))))

;;;; B9.10: ids unique per writer

(defmacro test-followup-d--with-timers (&rest body)
  "BODY with timers in a throwaway data directory; this Emacs is writer ta."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-fd-timers" t))
          (efrit-timers--list nil) (efrit-timers--loaded nil)
          (efrit-timers--file-mtime nil) (efrit-timers--base-ids nil) (efrit-timers--removed nil)
          (efrit-timers--read-failures 0) (efrit-timers--dirty nil)
          (efrit-timers--poll nil)
          (efrit-shared-id-prefix "ta") (efrit-timers--id-counter 0)
          (efrit-timers-start-turn-function nil)
          (efrit-timers-queued-p-function nil)
          (efrit-timers-current-chain nil))
     (unwind-protect (progn ,@body)
       (efrit-timers-stop-poll)
       (delete-directory efrit-data-directory t))))

(defmacro test-followup-d--as-other-timers-emacs (&rest body)
  "BODY as a second Emacs (writer tb) on the same timers file, fresh memory."
  (declare (indent 0))
  `(let ((efrit-timers--list nil) (efrit-timers--loaded nil)
         (efrit-timers--file-mtime nil) (efrit-timers--base-ids nil) (efrit-timers--removed nil)
         (efrit-shared-id-prefix "tb") (efrit-timers--id-counter 0))
     ,@body))

(defun test-followup-d--touch-older (file)
  "Give FILE an mtime no reader of this test saw before."
  (set-file-times file (time-subtract (current-time) (+ 1000 (random 100000)))))

(ert-deftest test-followup-d-timer-ids-are-unique-per-writer ()
  "Two Emacsen each mint a timer before seeing the other's write; the
save that then merges keeps both.  With ids taken from the file's
largest plus one, both would be #2 and one would be dropped."
  (test-followup-d--with-timers
    (let ((now (float-time)))
      (efrit-timers-set "s1" "ours-1" (list :at (+ now 600)))
      ;; this Emacs mints its second timer and holds it unsaved
      (let ((mine (list :id (efrit-timers--next-id) :session "s1" :text "ours-2" :at (+ now 700) :set (float-time))))
        (should (equal "ta-2" (plist-get mine :id)))
        (setq efrit-timers--list (append efrit-timers--list (list mine))))
      ;; the other Emacs, from the file as it is, mints and saves
      (test-followup-d--as-other-timers-emacs
        (should (= 1 (length (efrit-timers-list))))
        (should (equal "tb-1" (plist-get (efrit-timers-set "s2" "theirs" (list :at (+ now 800))) :id)))
        (test-followup-d--touch-older (efrit-timers-file)))
      ;; this Emacs saves: the merge keeps all three
      (efrit-timers-save)
      (should (equal '("ours-1" "ours-2" "theirs") (mapcar (lambda (tm) (plist-get tm :text)) (efrit-timers-list))))
      (test-followup-d--as-other-timers-emacs
        (should (equal '("ta-1" "ta-2" "tb-1") (mapcar (lambda (tm) (plist-get tm :id)) (efrit-timers-list)))))
      ;; the counter never reuses an id: a reload that resets it starts
      ;; past what the file holds
      (let ((efrit-timers--id-counter 0))
        (should (equal "ta-3" (efrit-timers--next-id)))))))

(defmacro test-followup-d--with-notes (&rest body)
  "BODY with notes in a throwaway data directory under a fixed root; this Emacs is writer na."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-fd-notes" t))
          (root (file-name-as-directory (make-temp-file "efrit-fd-notes-proj" t)))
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

(defmacro test-followup-d--as-other-notes-emacs (&rest body)
  "BODY as a second Emacs (writer nb) on the same notes file, fresh memory."
  (declare (indent 0))
  `(let ((efrit-notes--store nil) (efrit-notes--loaded nil)
         (efrit-notes--file-mtime nil) (efrit-notes--removed nil)
         (efrit-shared-id-prefix "nb") (efrit-notes--id-counter 0))
     ,@body))

(ert-deftest test-followup-d-note-ids-are-unique-per-writer ()
  "Two Emacsen each mint a note before seeing the other's write; both
notes survive the merge, and a note citing the other writer's id
resolves it."
  (test-followup-d--with-notes
    (efrit-notes-add "ours-1" "x")
    ;; this Emacs mints and holds a note unsaved
    (let* ((root-key (efrit-notes-root))
           (mine (list :id (efrit-notes--next-id) :kind "fact" :title "ours-2" :text "y"
                       :refs nil :at (format-time-string "%Y-%m-%dT%H:%M:%S%z") :by nil)))
      (should (equal "na-2" (plist-get mine :id)))
      (setcdr (assoc root-key efrit-notes--store) (append (cdr (assoc root-key efrit-notes--store)) (list mine))))
    (test-followup-d--as-other-notes-emacs
      (should (= 1 (length (efrit-notes-all))))
      (should (equal "nb-1" (plist-get (efrit-notes-add "theirs" "z") :id)))
      (test-followup-d--touch-older (efrit-notes-file)))
    (efrit-notes-save)
    (should (equal '("ours-1" "ours-2" "theirs") (mapcar (lambda (n) (plist-get n :title)) (efrit-notes-all))))
    ;; a correction here may cite the other writer's note
    (let ((fix (efrit-notes-add "theirs, fixed" "zz" "fact" '("nb-1") "model")))
      (should (equal "na-3" (plist-get fix :id)))
      (should (equal '("nb-1") (plist-get fix :refs)))
      (should-not (member "nb-1" (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live)))))
    (test-followup-d--as-other-notes-emacs
      (should (equal '("na-1" "na-2" "nb-1" "na-3") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-all))))
      (should (equal '("na-1" "na-2" "na-3") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live)))))))

(ert-deftest test-followup-d-old-numeric-ids-load-and-resolve ()
  "A file written before ids were strings holds numbers: they load as
their digits, are found by number, by string and with a leading #,
refs resolve, and new ids do not continue the numbering."
  (test-followup-d--with-notes
    (make-directory (file-name-directory (efrit-notes-file)) t)
    (with-temp-file (efrit-notes-file)
      (insert (json-serialize
               `((version . 1)
                 (projects . ((,(intern (efrit-notes-root))
                               . [((id . 1) (kind . "fact") (title . "one") (text . "t1") (at . "2026-01-01T10:00:00+0000"))
                                  ((id . 2) (kind . "fact") (title . "two") (text . "t2") (refs . [1]) (at . "2026-01-02T10:00:00+0000"))])))))))
    (should (equal '("1" "2") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-all))))
    (should (equal '("1") (plist-get (efrit-notes-get "2") :refs)))
    (should (equal "one" (plist-get (efrit-notes-get 1) :title)))
    (should (equal "one" (plist-get (efrit-notes-get "1") :title)))
    (should (equal "one" (plist-get (efrit-notes-get "#1") :title)))
    (should (equal '("2") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-live))))
    (should (string-match-p "#2 \\[fact\\] two (replaces #1)" (efrit-notes-format (efrit-notes-get "2") t)))
    ;; the tool's id lists take numbers, strings and #-prefixed strings
    (should (equal '("1" "na-2" "na-3") (efrit-notes--ids [1 "na-2" "#na-3"])))
    (should (equal '("1" "2") (efrit-notes--ids "#1, 2")))
    ;; a new note gets this writer's id, not 3; it may cite the old one
    (let ((n (efrit-notes-add "three" "t3" "fact" '(2) "model")))
      (should (equal "na-1" (plist-get n :id)))
      (should (equal '("2") (plist-get n :refs))))
    ;; the user forgets the old one by its number
    (efrit-notes-forget 1)
    (should-not (efrit-notes-get "1"))
    (should (equal '("2" "na-1") (mapcar (lambda (n) (plist-get n :id)) (efrit-notes-all)))))
  (test-followup-d--with-timers
    (let ((now (float-time)))
      (make-directory (file-name-directory (efrit-timers-file)) t)
      (with-temp-file (efrit-timers-file)
        (insert (json-serialize `((version . 1)
                                  (timers . [((id . 7) (session . "s1") (text . "old") (at . ,(+ now 600)) (set . ,now))])))))
      (should (equal "old" (plist-get (efrit-timers-get 7) :text)))
      (should (equal "old" (plist-get (efrit-timers-get "7") :text)))
      (should (equal "[timer #7, set" (substring (efrit-timers-turn-text (efrit-timers-get "7")) 0 14)))
      ;; a new timer is this writer's, not #8
      (should (equal "ta-1" (plist-get (efrit-timers-set "s1" "new" (list :at (+ now 700))) :id)))
      (let ((efrit-current-session-id "s1"))
        (should (equal "Timer #7 cancelled." (efrit-timers-handle-cancel '(("id" . 7)))))
        (should (equal "Timer #ta-1 cancelled." (efrit-timers-handle-cancel '(("id" . "#ta-1")))))
        (should-error (efrit-timers-handle-cancel '(("id" . "")))))
      (should (null (efrit-timers-list))))))

(ert-deftest test-followup-d-shared-id-helpers ()
  "The writer prefix is five base-36 characters; ids are PREFIX-N; the
floor reads only this writer's ids; normalization accepts the shapes a
tool sends."
  (should (string-match-p "\\`[0-9a-z]\\{5\\}\\'" efrit-shared-id-prefix))
  (should (string-match-p "\\`[0-9a-z]\\{5\\}\\'" (efrit-shared-id--make-prefix)))
  (let ((efrit-shared-id-prefix "k3x9a"))
    (should (equal "k3x9a-7" (efrit-shared-id-new 7)))
    (should (= 12 (efrit-shared-id-floor '("k3x9a-3" "zzzzz-40" "12" "k3x9a-12" nil))))
    (should (= 0 (efrit-shared-id-floor '("12" "other-9")))))
  (should (equal "5" (efrit-shared-id-normalize 5)))
  (should (equal "5" (efrit-shared-id-normalize 5.0)))
  (should (equal "k3x9a-7" (efrit-shared-id-normalize " #k3x9a-7 ")))
  (should-not (efrit-shared-id-normalize "#"))
  (should-not (efrit-shared-id-normalize nil))
  (should-not (efrit-shared-id-normalize :null)))

(provide 'test-followup-D)
;;; test-followup-D.el ends here
