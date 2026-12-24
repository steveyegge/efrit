;;; test-adversarial-F.el --- session state, persistence, stores, context sources -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the fixes of review batch D (plus the settings half of
;; B2): the timer chain bound, the session persist round trip, the
;; history cut, the shared-file stores, the metrics session, the
;; registry, buffer watch, the git branch, file modes, diff headers
;; and the transcript's project directory.  Every test fails on the
;; code before the fix.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'efrit-repl-session)
(require 'efrit-session-persist)
(require 'efrit-session-core)
(require 'efrit-session-worklog)
(require 'efrit-session-context)
(require 'efrit-session-metrics)
(require 'efrit-session-transcript)
(require 'efrit-session-diff)
(require 'efrit-context-sources)
(require 'efrit-edit-history)
(require 'efrit-provenance)
(require 'efrit-notes)
(require 'efrit-timers)
(require 'efrit-settings)
(require 'efrit-text-window)
(require 'efrit-buffer-watch)
(require 'efrit-events)

(defvar efrit-current-session-id)
(defvar efrit-project-root)

;;;; Fixtures

(defmacro test-adv-f--with-timers (&rest body)
  "Run BODY with the timers in a throwaway data directory and no poll."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-adv-f-timers" t))
          (efrit-timers--list nil) (efrit-timers--loaded nil)
          (efrit-timers--file-mtime nil) (efrit-timers--base-ids nil) (efrit-timers--removed nil)
          (efrit-timers--read-failures 0) (efrit-timers--dirty nil)
          (efrit-timers--poll nil)
          (efrit-timers-start-turn-function nil)
          (efrit-timers-queued-p-function nil)
          (efrit-timers-current-chain nil))
     (unwind-protect (progn ,@body)
       (efrit-timers-stop-poll)
       (delete-directory efrit-data-directory t))))

(defmacro test-adv-f--with-notes (&rest body)
  "Run BODY with notes in a throwaway data directory, under a fixed project root."
  (declare (indent 0))
  `(let* ((efrit-data-directory (make-temp-file "efrit-adv-f-notes" t))
          (root (file-name-as-directory (make-temp-file "efrit-adv-f-notes-proj" t)))
          (efrit-notes--store nil) (efrit-notes--loaded nil)
          (efrit-notes--file-mtime nil) (efrit-notes--removed nil)
          (efrit-notes--read-failures 0) (efrit-notes--dirty nil)
          (efrit-notes--daily nil) (efrit-notes-consolidate-daily nil))
     (unwind-protect
         (cl-letf (((symbol-function 'efrit-tool--get-project-root) (lambda () root)))
           ,@body)
       (when (timerp efrit-notes--daily) (cancel-timer efrit-notes--daily))
       (delete-directory efrit-data-directory t)
       (delete-directory root t))))

(defmacro test-adv-f--with-persist-dir (&rest body)
  "Run BODY with REPL session files in a throwaway directory and no cleanup pass."
  (declare (indent 0))
  `(let ((efrit-session-persist-dir (make-temp-file "efrit-adv-f-persist-" t))
         (efrit-session-persist--cleaned-up t))
     (unwind-protect (progn ,@body)
       (delete-directory efrit-session-persist-dir t))))

(defun test-adv-f--file-text (file)
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun test-adv-f--tool-round (session id &optional input)
  "Add a tool_use ID with INPUT and its result to SESSION, as a turn does."
  (efrit-repl-session-add-assistant-message
   session (vector `((type . "tool_use") (id . ,id) (name . "read_file")
                     (input . ,(or input '(("path" . "a.el")))))))
  (efrit-repl-session-add-tool-result session id "ok"))

;;;; D1 / D7: timers

(ert-deftest test-adversarial-f-timers-huge-in-is-refused-before-anything-is-saved ()
  "A one-shot past `efrit-timers-max-seconds' and a repeat longer than it
are refused in the spec check; a timer whose description fails is not
in the file either (the description once came after the save, and a
time `format-time-string' cannot show broke every later listing)."
  (test-adv-f--with-timers
    (let ((now (float-time)))
      (should-error (efrit-timers-set "s1" "check the build" (list :at (+ now 1e300)) "model"))
      (should-error (efrit-timers-set "s1" "check the build" (list :at (+ now efrit-timers-max-seconds 86400)) "model"))
      (should-error (efrit-timers-set "s1" "poll" (list :every (+ efrit-timers-max-seconds 1)) "model"))
      (should-not (file-exists-p (efrit-timers-file)))
      (should (null (efrit-timers-list)))
      ;; a description that fails keeps the timer out of the file
      (cl-letf (((symbol-function 'efrit-timers-describe) (lambda (&rest _) (error "not representable"))))
        (should-error (efrit-timers-set "s1" "later" (list :at (+ now 600)) "model")))
      (should-not (file-exists-p (efrit-timers-file)))
      (should (null (efrit-timers-list)))
      ;; the bound leaves a year alone
      (should (efrit-timers-set "s1" "yearly" (list :at (+ now (* 300 86400))) "model"))
      (should (= 1 (length (efrit-timers-list)))))))

(ert-deftest test-adversarial-f-timers-broken-file-in-the-same-clock-tick-is-read-again ()
  "A broken file whose mtime equals the last good one (a write in the
same clock tick as our save) still counts as unreadable: it is read
again at each load and moved aside after the third failure, and a save
meanwhile is held back rather than written over it."
  (test-adv-f--with-timers
    (let ((now (float-time)))
      (efrit-timers-set "s1" "a" (list :at (+ now 600)))
      (let ((good (file-attribute-modification-time (file-attributes (efrit-timers-file)))))
        (with-temp-file (efrit-timers-file) (insert "{not json"))
        (set-file-times (efrit-timers-file) good)
        (setq efrit-timers--loaded nil)
        (should (null (efrit-timers-list)))
        (should-not (file-exists-p (concat (efrit-timers-file) ".broken")))
        ;; a save is held back, the file is untouched
        (efrit-timers-save)
        (should efrit-timers--dirty)
        (should (equal "{not json" (test-adv-f--file-text (efrit-timers-file))))
        ;; the third failed read moves it aside
        (should (null (efrit-timers-list)))
        (should (file-exists-p (concat (efrit-timers-file) ".broken")))
        (should-not (file-exists-p (efrit-timers-file)))))))

;;;; D3 / D4 / D6 / D19: the persist round trip

(ert-deftest test-adversarial-f-persist-empty-input-and-arrays-survive-a-round-trip ()
  "A tool_use whose input was {} comes back as an object and is written
as {} again, never null; arrays inside an input stay vectors and an
empty one stays [] (json.el read {} and [] as nil, and the request
encoder wrote null, which the API refuses)."
  (test-adv-f--with-persist-dir
    (let ((session (efrit-repl-session-create)))
      (efrit-repl-session-add-user-message session "list" "list")
      (test-adv-f--tool-round session "t1" (make-hash-table :test 'equal))
      (test-adv-f--tool-round session "t2" '(("paths" . ["a.el" "b.el"]) ("flags" . [])))
      (should (efrit-session-persist-save session))
      (let* ((loaded (efrit-session-persist-load (efrit-repl-session-id session)))
             (messages (efrit-repl-session-api-messages loaded))
             (block1 (aref (cdr (assq 'content (nth 1 messages))) 0))
             (block2 (aref (cdr (assq 'content (nth 3 messages))) 0))
             (input2 (efrit-content-block-get block2 "input")))
        (should (hash-table-p (efrit-content-block-get block1 "input")))
        (should (string-match-p "\"input\":{}" (json-encode block1)))
        (should (equal ["a.el" "b.el"] (cdr (assoc "paths" input2))))
        (should (equal [] (cdr (assoc "flags" input2))))
        ;; the second save writes the same shapes
        (should (efrit-session-persist-save loaded))
        (let ((text (test-adv-f--file-text
                     (efrit-session-persist--get-file-path (efrit-repl-session-id session)))))
          (should (string-match-p "\"input\":{}" text))
          (should (string-match-p "\"flags\":\\[\\]" text))
          (should-not (string-match-p "\"input\":null" text)))))))

(ert-deftest test-adversarial-f-persist-deferred-batch-keeps-objects-and-vectors ()
  "A deferred permission's tool batch loads with {} inputs as objects and
arrays as vectors, the shapes the live stream gives the re-run path."
  (test-adv-f--with-persist-dir
    (let ((file (efrit-session-persist--get-file-path "adv-f-deferred")))
      (with-temp-file file
        (insert (concat "{\"version\":1,\"id\":\"adv-f-deferred\","
                        "\"created\":\"2026-12-11T23:53:00Z\",\"last_activity\":\"2026-12-11T23:53:00Z\","
                        "\"project\":\"\",\"title\":\"\",\"status\":\"idle\",\"conversation\":[],\"api_messages\":[],"
                        "\"deferred\":{\"question\":\"Allow?\",\"options\":[\"yes\",\"no\"],\"cap\":\"read\","
                        "\"target\":\"x\",\"tool\":\"read_file\",\"detail\":\"\",\"tool_id\":\"t2\","
                        "\"uses\":[{\"id\":\"t1\",\"name\":\"list_timers\",\"input\":{}},"
                        "{\"id\":\"t2\",\"name\":\"read_file\",\"input\":{\"paths\":[\"a\",\"b\"],\"flags\":[]}}]}}")))
      (let* ((loaded (efrit-session-persist-load "adv-f-deferred"))
             (pending (efrit-repl-session-pending-question loaded))
             (uses (plist-get (nth 3 pending) :uses)))
        (should (eq 'waiting (efrit-repl-session-status loaded)))
        (should (equal '("yes" "no") (nth 1 pending)))
        (should (hash-table-p (nth 2 (nth 0 uses))))
        (should (equal ["a" "b"] (cdr (assoc "paths" (nth 2 (nth 1 uses))))))
        (should (equal [] (cdr (assoc "flags" (nth 2 (nth 1 uses))))))))))

(ert-deftest test-adversarial-f-persist-timestamps-survive-a-round-trip-in-utc ()
  "The file holds UTC times with the Z suffix; created-at and last-activity
load as Lisp times within a second of what was saved (they were decoded
time lists and read back as 1970)."
  (test-adv-f--with-persist-dir
    (let* ((session (efrit-repl-session-create))
           (created (efrit-repl-session-created-at session)))
      (efrit-repl-session-add-user-message session "hi" "hi")
      (should (efrit-session-persist-save session))
      (let ((text (test-adv-f--file-text
                   (efrit-session-persist--get-file-path (efrit-repl-session-id session)))))
        (should (string-match-p
                 (concat "\"created\":\"" (regexp-quote (format-time-string "%Y-%m-%dT%H:%M:%SZ" created t)) "\"")
                 text)))
      (let ((loaded (efrit-session-persist-load (efrit-repl-session-id session))))
        (should (< (abs (float-time (time-subtract (efrit-repl-session-created-at loaded) created))) 1.0))
        (should (< (abs (float-time (time-subtract (efrit-repl-session-last-activity loaded)
                                                   (efrit-repl-session-last-activity session))))
                   1.0))
        (should (< (efrit-repl-session-elapsed loaded) 60))))))

(ert-deftest test-adversarial-f-persist-working-status-loads-as-idle ()
  "A session saved mid-turn (`working') or `paused' resumes idle: no loop
survives a restart, and a working session refused every input."
  (dolist (saved '("working" "paused" ""))
    (let ((loaded (efrit-session-persist--deserialize-session
                   `(("id" . "s1") ("created" . "2026-12-11T23:53:00Z")
                     ("last_activity" . "2026-12-11T23:53:00Z") ("status" . ,saved)
                     ("conversation" . []) ("api_messages" . [])))))
      (should (eq 'idle (efrit-repl-session-status loaded)))))
  (let ((loaded (efrit-session-persist--deserialize-session
                 '(("id" . "s2") ("created" . "2026-12-11T23:53:00Z")
                   ("last_activity" . "2026-12-11T23:53:00Z") ("status" . "waiting")
                   ("conversation" . []) ("api_messages" . [])))))
    (should (eq 'waiting (efrit-repl-session-status loaded)))))

;;;; D5: the history cut

(ert-deftest test-adversarial-f-history-cut-lands-on-a-turn-boundary ()
  "Past `efrit-repl-max-history' the history sent begins with a user
message that is not a tool result, and nothing inside a turn is
skipped (a cut at a plain count began with an assistant message or an
orphan tool_result and the API refused it)."
  (let ((efrit-repl-max-history 3) (session (efrit-repl-session-create)))
    (efrit-repl-session-add-user-message session "q1" "q1")
    (dotimes (i 3) (test-adv-f--tool-round session (format "a%d" i)))
    (efrit-repl-session-add-user-message session "q2" "q2")
    (dotimes (i 3) (test-adv-f--tool-round session (format "b%d" i)))
    (let* ((all (efrit-repl-session-api-messages session))
           (sent (efrit-repl-session-get-api-messages session)))
      (should (= 14 (length all)))
      (should (equal "user" (cdr (assq 'role (car sent)))))
      (should-not (efrit-repl-session-tool-result-message-p (car sent)))
      (should (equal "q2" (cdr (assq 'content (car sent)))))
      (should (= 7 (length sent)))
      ;; a suffix of the history, nothing dropped from the middle
      (should (equal sent (nthcdr 7 all))))))

;;;; D8: the text window and the region source

(ert-deftest test-adversarial-f-text-window-bounds-keep-the-region-source-inside-the-region ()
  "With :bounds the window never reaches outside them, and the region
source reports text from the region only (it narrowed to the region,
the window widened, and the model was shown text outside the selection
as the selection)."
  (with-temp-buffer
    (dotimes (_ 200) (insert "outside-before\n"))
    (let ((beg (point)))
      (dotimes (i 300) (insert (format "inside-%03d\n" i)))
      (let ((end (point)))
        (dotimes (_ 200) (insert "outside-after\n"))
        (let ((w (efrit-text-window :start beg :chars 500 :bounds (cons beg end))))
          (should (string-empty-p (plist-get w :before)))
          (should-not (plist-get w :before-cut))
          (should (string-prefix-p "inside-000" (plist-get w :after)))
          (should (plist-get w :after-cut))
          (should-not (string-match-p "outside" (plist-get w :after))))
        (let ((w (efrit-text-window :start end :chars 500 :bounds (cons beg end))))
          (should (string-empty-p (plist-get w :after)))
          (should-not (plist-get w :after-cut))
          (should (string-suffix-p "inside-299\n" (plist-get w :before)))
          (should-not (string-match-p "outside" (plist-get w :before))))
        (let ((transient-mark-mode t) (efrit-context-region-max-chars 500))
          (set-mark end)
          (goto-char beg)
          (setq mark-active t)
          (let ((block (efrit-context--source-region (current-buffer))))
            (should (string-match-p "truncated around point" block))
            (should (string-match-p "inside-000" block))
            (should-not (string-match-p "outside" block))))))))

;;;; D9 / D13: the notes store

(ert-deftest test-adversarial-f-notes-broken-file-in-the-same-clock-tick-is-not-written-over ()
  "A broken notes file whose mtime equals the last good one still counts
as unreadable: the save is held back, the file is left as it is, and
the third failed read moves it aside."
  (test-adv-f--with-notes
    (efrit-notes-add "a" "1")
    (let ((good (file-attribute-modification-time (file-attributes (efrit-notes-file)))))
      (with-temp-file (efrit-notes-file) (insert "{broken"))
      (set-file-times (efrit-notes-file) good)
      (setq efrit-notes--loaded nil)
      (should (null (efrit-notes-all)))
      (should-not (file-exists-p (concat (efrit-notes-file) ".broken")))
      (efrit-notes-save)
      (should efrit-notes--dirty)
      (should (equal "{broken" (test-adv-f--file-text (efrit-notes-file))))
      (efrit-notes-add "fresh" "start")
      (should (file-exists-p (concat (efrit-notes-file) ".broken")))
      (should-not efrit-notes--dirty)
      (should (string-match-p "fresh" (test-adv-f--file-text (efrit-notes-file)))))))

(ert-deftest test-adversarial-f-notes-tool-reads-an-explicit-false-all-as-false ()
  "The notes tool's `all' flag is false for `:false' (the stream parser's
false) as for `:json-false'; it listed replaced notes on an explicit
false."
  (test-adv-f--with-notes
    (let ((first (efrit-notes-add "first" "old text")))
      (efrit-notes-add "second" "new text" "fact" (list (plist-get first :id))))
    (dolist (false '(:false :json-false nil "false"))
      (let ((out (efrit-notes-handle-notes (list (cons "all" false)))))
        (should (string-match-p "second" out))
        (should-not (string-match-p "first" out))))
    (should (string-match-p "first" (efrit-notes-handle-notes '(("all" . t)))))))

;;;; D11: the metrics session

(ert-deftest test-adversarial-f-metrics-session-starts-fresh-and-ends-even-when-the-save-fails ()
  "A new metrics session starts with every counter at zero (the counters
lived in a quoted literal that `cl-incf' mutated); the summary is JSON
(a Lisp time is not); a failing final save does not stop the context
persist that follows it on `kill-emacs-hook'."
  (let ((efrit-data-directory (make-temp-file "efrit-adv-f-metrics-" t))
        (efrit-session-tracking-enabled t)
        (efrit-session-id nil) (efrit-session-start-time nil)
        (efrit-session-metrics nil)
        (efrit-unified-context--message-history nil)
        (efrit-context--ring nil))
    (unwind-protect
        (progn
          (efrit-session-start)
          (efrit-session-track-command "first")
          (efrit-session-track-command "second")
          (should (= 2 (efrit-session-get-metric 'commands-executed)))
          (should (numberp (plist-get (efrit-session-get-summary) :start-time)))
          (should (stringp (json-encode (efrit-session-get-summary))))
          (efrit-session-end)
          (efrit-session-start)
          (should (= 0 (efrit-session-get-metric 'commands-executed)))
          (should (null (efrit-session-get-metric 'tools-used)))
          ;; the final save fails: the session still ends, the persist still runs
          (let ((persisted nil))
            (cl-letf (((symbol-function 'efrit-session-save-final) (lambda () (error "disk full")))
                      ((symbol-function 'efrit-unified-context-persist) (lambda () (setq persisted t))))
              (efrit-session-end))
            (should persisted)
            (should-not efrit-session-id)))
      (delete-directory efrit-data-directory t))))

;;;; D12: memory of sessions

(ert-deftest test-adversarial-f-forgetting-a-session-drops-it-from-the-registry ()
  "`efrit-session-forget' removes the REPL session from the registry and
clears the active pointer when it was the active one."
  (let* ((efrit-repl-session--registry (make-hash-table :test 'equal))
         (efrit-repl-session--active nil)
         (session (efrit-repl-session-create))
         (id (efrit-repl-session-id session)))
    (setq efrit-repl-session--active session)
    (should (gethash id efrit-repl-session--registry))
    (efrit-session-forget id)
    (should-not (gethash id efrit-repl-session--registry))
    (should-not efrit-repl-session--active)
    ;; forgetting an id no session has is quiet
    (efrit-session-forget "no-such-session")))

(ert-deftest test-adversarial-f-first-save-of-an-emacs-session-drops-old-session-files ()
  "The first save in an Emacs session runs the retention cleanup once;
later saves do not."
  (test-adv-f--with-persist-dir
    (let ((efrit-session-persist--cleaned-up nil)
          (efrit-session-persist-retention-days 1)
          (old (expand-file-name "stale-one.json" efrit-session-persist-dir))
          (later (expand-file-name "stale-two.json" efrit-session-persist-dir))
          (session (efrit-repl-session-create))
          (two-days-ago (time-subtract (current-time) (days-to-time 2))))
      (with-temp-file old (insert "{}"))
      (set-file-times old two-days-ago)
      (efrit-repl-session-add-user-message session "hi" "hi")
      (should (efrit-session-persist-save session))
      (should-not (file-exists-p old))
      (should (file-exists-p (efrit-session-persist--get-file-path (efrit-repl-session-id session))))
      (with-temp-file later (insert "{}"))
      (set-file-times later two-days-ago)
      (should (efrit-session-persist-save session))
      (should (file-exists-p later)))))

(ert-deftest test-adversarial-f-tool-history-is-capped ()
  "A session's tool history keeps at most
`efrit-session-max-tool-history-entries' entries, the newest."
  (let ((efrit-session-max-tool-history-entries 5)
        (session (efrit-session-create "adv-f-cap" "cmd")))
    (dotimes (i 8)
      (efrit-session-track-tool session (format "tool-%d" i) nil "result"))
    (should (= 5 (length (efrit-session-tool-history session))))
    (should (equal "tool-7" (car (car (efrit-session-tool-history session)))))
    (should (equal "tool-3" (car (car (last (efrit-session-tool-history session))))))))

;;;; D14 / D24: edit history

(ert-deftest test-adversarial-f-edit-history-snapshot-covers-the-whole-buffer ()
  "The snapshot and the diff read the whole buffer: a mode turned on in a
narrowed buffer recorded the fragment, and the first burst after a
widen diffed the whole file against it."
  (skip-unless (executable-find diff-command))
  (with-temp-buffer
    (rename-buffer "adv-f-narrowed" t)
    (insert "one\ntwo\nthree\nfour\n")
    (goto-char (point-min)) (forward-line 1)
    (narrow-to-region (point) (progn (forward-line 2) (point)))
    (efrit-edit-history-mode 1)
    (widen)
    (goto-char (point-max)) (insert "five\n")
    (let ((entry (efrit-edit-history-record)))
      (should entry)
      (should (string-match-p "^\\+five" (plist-get entry :diff)))
      (should-not (string-match-p "^\\+one\\|^\\+four" (plist-get entry :diff))))
    (efrit-edit-history-mode -1)))

(ert-deftest test-adversarial-f-edit-history-keeps-removed-comment-lines-in-hunks ()
  "Only the two file lines before the first hunk are stripped; a removed
`-- ' comment line, which renders as `--- ', stays in the hunk."
  (let ((diff "--- a/x.sql\n+++ b/x.sql\n@@ -1,2 +1,1 @@\n--- TODO: remove\n keep\n"))
    (should (equal "@@ -1,2 +1,1 @@\n--- TODO: remove\n keep\n"
                   (efrit-edit-history--strip-headers diff))))
  ;; a diff with no header lines at all is left alone
  (should (equal "@@ -1 +1 @@\n-a\n+b" (efrit-edit-history--strip-headers "@@ -1 +1 @@\n-a\n+b"))))

;;;; D15: the session diff

(ert-deftest test-adversarial-f-session-diff-stops-diffing-past-the-budget ()
  "Once a file is omitted for size no later file is diffed: each diff is
temp files and a subprocess, and every tracked file ran on every
request."
  (let ((efrit-session-diff--files (make-hash-table :test 'equal))
        (efrit-session-diff-enabled t)
        (diffed nil))
    (puthash "adv-f" '(("/tmp/adv-f/one.el" . "old") ("/tmp/adv-f/two.el" . "old")
                       ("/tmp/adv-f/three.el" . "old") ("/tmp/adv-f/four.el" . "old"))
             efrit-session-diff--files)
    (cl-letf (((symbol-function 'efrit-session-diff--one)
               (lambda (file _origin) (push file diffed) (make-string 100 ?+))))
      (let ((text (efrit-session-diff-text "adv-f" 150)))
        (should (string-match-p "3 more files this session wrote not shown for size" text))
        (should (equal '("/tmp/adv-f/one.el" "/tmp/adv-f/two.el") (reverse diffed)))))))

;;;; D16: the project registry

(ert-deftest test-adversarial-f-known-projects-does-not-stat-a-remote-root ()
  "A remote root in the registry is listed without `file-directory-p',
which would open the connection (and hang on a host that is down)
inside every grant."
  (let* ((efrit-data-directory (make-temp-file "efrit-adv-f-registry-" t))
         (local (file-name-as-directory (expand-file-name "local" efrit-data-directory)))
         (remote "/ssh:example.invalid:/home/someone/project/"))
    (unwind-protect
        (progn
          (make-directory local)
          (with-temp-file (efrit-settings-registry-file)
            (insert (json-encode `((version . 1) (projects . ,(vector remote local))))))
          (cl-letf (((symbol-function 'file-directory-p)
                     (lambda (name)
                       (when (file-remote-p name) (error "connected to %s" name))
                       (file-exists-p name))))
            (should (equal (list remote local) (efrit-settings-known-projects)))))
      (delete-directory efrit-data-directory t))))

;;;; D17: buffer watch per session

(ert-deftest test-adversarial-f-buffer-watch-is-per-session ()
  "Two sessions reading one buffer each compare against their own read:
a second session's read does not reset the first one's watch; forgetting
a session drops its reads."
  (let ((efrit-buffer-watch--reads (make-hash-table :test 'eq :weakness 'key)))
    (with-temp-buffer
      (insert "abc")
      (let ((buffer (current-buffer)))
        (let ((efrit-current-session-id "adv-f-A")) (efrit-buffer-watch-note-read buffer))
        (insert "d")
        (let ((efrit-current-session-id "adv-f-B")) (efrit-buffer-watch-note-read buffer))
        (let ((efrit-current-session-id "adv-f-A")) (should (efrit-buffer-watch-changed-p buffer)))
        (let ((efrit-current-session-id "adv-f-B")) (should-not (efrit-buffer-watch-changed-p buffer)))
        (insert "e")
        (let ((efrit-current-session-id "adv-f-B")) (should (efrit-buffer-watch-changed-p buffer)))
        (efrit-session-forget "adv-f-A")
        (let ((efrit-current-session-id "adv-f-A")) (should-not (efrit-buffer-watch-changed-p buffer)))
        (let ((efrit-current-session-id "adv-f-B")) (should (efrit-buffer-watch-changed-p buffer)))))))

;;;; D18: the git branch of a worktree

(ert-deftest test-adversarial-f-git-branch-of-a-worktree-is-found ()
  "In a worktree `.git' is a file naming the git directory; the branch
comes from the HEAD there (the main work tree's `.git/HEAD' is still
read as before)."
  (let* ((top (file-name-as-directory (make-temp-file "efrit-adv-f-git-" t)))
         (main (expand-file-name "main/" top))
         (worktree (expand-file-name "wt/" top))
         (worktree-git (expand-file-name ".git/worktrees/wt/" main)))
    (unwind-protect
        (progn
          (make-directory worktree-git t)
          (make-directory worktree t)
          (with-temp-file (expand-file-name ".git/HEAD" main) (insert "ref: refs/heads/main\n"))
          (with-temp-file (expand-file-name "HEAD" worktree-git) (insert "ref: refs/heads/feature\n"))
          (with-temp-file (expand-file-name ".git" worktree)
            (insert "gitdir: ../main/.git/worktrees/wt\n"))
          (should (equal "main" (efrit-context--git-branch main)))
          (should (equal "feature" (efrit-context--git-branch worktree))))
      (delete-directory top t))))

;;;; D20: owner-only files and the capped log

(ert-deftest test-adversarial-f-data-files-are-owner-only-and-the-log-is-capped ()
  "session.log, the unified-context and context-ring files and the
metrics session files are written 0600 whatever the umask; session.log
past `efrit-session-log-max-bytes' is moved to session.log.1."
  (let* ((efrit-data-directory (make-temp-file "efrit-adv-f-modes-" t))
         (efrit-session-tracking-enabled t)
         (efrit-session-id "adv-f-metrics") (efrit-session-start-time (float-time))
         (efrit-session-metrics nil)
         (efrit-session-log-max-bytes 120)
         (efrit-unified-context--message-history nil)
         (efrit-context--ring nil)
         (efrit-context-persist-file nil)
         (log (expand-file-name "logs/session.log" efrit-data-directory)))
    (unwind-protect
        ;; a umask of 022: new files 0644, new directories 0755
        (with-file-modes #o755
          (efrit-session-log "one command in full" 'info)
          (should (= 0 (logand (file-modes log) #o077)))
          (dotimes (_ 4) (efrit-session-log "another command in full" 'info))
          (should (file-exists-p (concat log ".1")))
          (should (< (file-attribute-size (file-attributes log)) 120))
          ;; the context directory is made at efrit's setup, not by the persist
          (make-directory (file-name-directory (efrit-config-context-file "x")) t)
          (efrit-unified-context-add-message 'user "a command" 'do)
          (efrit-unified-context-persist)
          (should (= 0 (logand (file-modes (efrit-config-context-file "efrit-unified-context.el")) #o077)))
          (efrit-context-ring-add "a command" "a result")
          (efrit-context-ring-persist)
          (should (= 0 (logand (file-modes (efrit-config-context-file "efrit-context-ring.el")) #o077)))
          (setq efrit-session-metrics (list (cons 'commands-executed 1)))
          (efrit-session-save)
          (should (= 0 (logand (file-modes (expand-file-name "sessions/adv-f-metrics-legacy.json" efrit-data-directory)) #o077)))
          (efrit-session-save-final)
          (should (= 0 (logand (file-modes (expand-file-name "sessions/completed/adv-f-metrics.json" efrit-data-directory)) #o077))))
      (delete-directory efrit-data-directory t))))

;;;; D22: one block accessor

(ert-deftest test-adversarial-f-one-content-block-accessor ()
  "The private block accessors are gone; every caller uses the shared
`efrit-content-block-get'."
  (should-not (fboundp 'efrit-provenance--block-get))
  (should-not (fboundp 'efrit-repl-session--block-get))
  (should (fboundp 'efrit-content-block-get)))

;;;; D25: the transcript's project directory

(ert-deftest test-adversarial-f-transcript-project-dir-is-the-sessions ()
  "The transcript records the session buffer's directory, not that of
whatever buffer is current when the completion hook fires."
  (let* ((dir (file-name-as-directory (make-temp-file "efrit-adv-f-transcript-" t)))
         (buffer (generate-new-buffer "adv-f-project-buffer"))
         (session (efrit-session-create "adv-f-transcript" "do a thing")))
    (unwind-protect
        (progn
          (with-current-buffer buffer (setq default-directory dir))
          (setf (efrit-session-buffer session) buffer)
          (let ((default-directory temporary-file-directory))
            (should (equal dir (cdr (assq 'project_dir (efrit-transcript--session-to-transcript session))))))
          ;; a dead buffer: the current directory, as before
          (kill-buffer buffer)
          (let ((default-directory temporary-file-directory))
            (should (equal temporary-file-directory
                           (cdr (assq 'project_dir (efrit-transcript--session-to-transcript session)))))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory dir t))))

(provide 'test-adversarial-F)

;;; test-adversarial-F.el ends here
