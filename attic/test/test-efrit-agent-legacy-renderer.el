;;; test-efrit-agent-legacy-renderer.el --- Tests for the parked full-buffer renderer -*- lexical-binding: t; -*-

;; Parked 2026-12-14 with attic/efrit-agent-legacy-renderer.el.  These
;; twenty-one tests came from test/test-efrit-agent.el; every one calls
;; `efrit-agent--render', which no longer exists under lisp/.  Not
;; picked up by the test runner; run them by hand with the recipe in
;; attic/README.md.

;;; Code:

(require 'ert)

;; Add load paths: the attic for the parked renderer, the checkout for the rest
(let ((here (file-name-directory (or load-file-name buffer-file-name))))
  (dolist (dir '(".." "../../lisp" "../../lisp/core" "../../lisp/interfaces"
                 "../../lisp/support" "../../lisp/tools"))
    (add-to-list 'load-path (expand-file-name dir here))))

(require 'efrit-agent)
(require 'efrit-agent-legacy-renderer)

(defmacro test-legacy--with-agent-buffer (&rest body)
  "Execute BODY with a clean efrit-agent buffer."
  (declare (indent 0) (debug t))
  `(let ((efrit-agent-auto-show nil))  ; Don't try to display buffer
     (with-current-buffer (efrit-agent--get-buffer)
       (let ((inhibit-read-only t))
         (erase-buffer))
       (efrit-agent-mode)
       ;; Reset state
       (setq efrit-agent--session-id nil)
       (setq efrit-agent--command nil)
       (setq efrit-agent--status 'idle)
       (setq efrit-agent--start-time nil)
       (setq efrit-agent--todos nil)
       (setq efrit-agent--activities nil)
       (setq efrit-agent--pending-question nil)
       (setq efrit-agent--expanded-items (make-hash-table :test 'equal))
       ,@body)))

;;; Status rendering tests

(ert-deftest test-efrit-agent-status-idle ()
  "Test idle status rendering."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'idle)
    (efrit-agent--render)
    (should (string-match-p "Idle" (buffer-string)))))

(ert-deftest test-efrit-agent-status-working ()
  "Test working status rendering."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'working)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Working" (buffer-string)))))

(ert-deftest test-efrit-agent-status-waiting ()
  "Test waiting status rendering."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Waiting" (buffer-string)))))

(ert-deftest test-efrit-agent-status-complete ()
  "Test complete status rendering."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'complete)
    (efrit-agent--render)
    (should (string-match-p "Complete" (buffer-string)))))

(ert-deftest test-efrit-agent-status-failed ()
  "Test failed status rendering."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'failed)
    (efrit-agent--render)
    (should (string-match-p "Failed" (buffer-string)))))

;;; Task section tests

(ert-deftest test-efrit-agent-no-tasks ()
  "Test rendering with no tasks."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--todos nil)
    (efrit-agent--render)
    (should (string-match-p "No tasks yet" (buffer-string)))))

(ert-deftest test-efrit-agent-tasks-complete ()
  "Test rendering completed tasks."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--todos
          (list '(:id "1" :content "Task one" :status completed)))
    (efrit-agent--render)
    (should (string-match-p "Task one" (buffer-string)))
    (should (string-match-p "1/1 complete" (buffer-string)))))

(ert-deftest test-efrit-agent-tasks-in-progress ()
  "Test rendering in-progress tasks."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--todos
          (list '(:id "1" :content "Current task" :status in_progress)))
    (efrit-agent--render)
    (should (string-match-p "Current task" (buffer-string)))
    (should (string-match-p "<- current" (buffer-string)))))

(ert-deftest test-efrit-agent-tasks-mixed ()
  "Test rendering mixed task states."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--todos
          (list '(:id "1" :content "Done task" :status completed)
                '(:id "2" :content "Current task" :status in_progress)
                '(:id "3" :content "Pending task" :status pending)))
    (efrit-agent--render)
    (should (string-match-p "Done task" (buffer-string)))
    (should (string-match-p "Current task" (buffer-string)))
    (should (string-match-p "Pending task" (buffer-string)))
    (should (string-match-p "1/3 complete" (buffer-string)))))

;;; Activity section tests

(ert-deftest test-efrit-agent-no-activity ()
  "Test rendering with no activity."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--activities nil)
    (efrit-agent--render)
    (should (string-match-p "No activity yet" (buffer-string)))))

(ert-deftest test-efrit-agent-tool-activity ()
  "Test rendering tool call activity."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--activities
          (list (list :id "tool-1"
                      :type 'tool
                      :tool "read_file"
                      :result "file contents"
                      :success t
                      :timestamp (current-time))))
    (efrit-agent--render)
    (should (string-match-p "read_file" (buffer-string)))
    (should (string-match-p "file contents" (buffer-string)))))

(ert-deftest test-efrit-agent-message-activity ()
  "Test rendering Claude message activity."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--activities
          (list (list :id "msg-1"
                      :type 'message
                      :text "I'll help you with that"
                      :timestamp (current-time))))
    (efrit-agent--render)
    (should (string-match-p "I'll help you with that" (buffer-string)))))

(ert-deftest test-efrit-agent-error-activity ()
  "Test rendering error activity."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--activities
          (list (list :id "err-1"
                      :type 'error
                      :text "Something went wrong"
                      :timestamp (current-time))))
    (efrit-agent--render)
    (should (string-match-p "Something went wrong" (buffer-string)))))

;;; Input section tests

(ert-deftest test-efrit-agent-input-hidden-when-not-waiting ()
  "Test that input section is hidden when not in waiting state."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'working)
    (efrit-agent--render)
    (should-not (string-match-p "Input" (buffer-string)))))

(ert-deftest test-efrit-agent-input-shown-when-waiting ()
  "Test that input section appears when waiting."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Input" (buffer-string)))))

(ert-deftest test-efrit-agent-input-shows-question ()
  "Test that pending question is displayed."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--start-time (current-time))
    (setq efrit-agent--pending-question
          '("Which approach?" nil "2025-01-01T00:00:00"))
    (efrit-agent--render)
    (should (string-match-p "Question:" (buffer-string)))
    (should (string-match-p "Which approach?" (buffer-string)))))

(ert-deftest test-efrit-agent-input-shows-options ()
  "Test that options are displayed when available."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--start-time (current-time))
    (setq efrit-agent--pending-question
          '("Which one?" ("Option A" "Option B" "Option C") "2025-01-01T00:00:00"))
    (efrit-agent--render)
    (should (string-match-p "Options:" (buffer-string)))
    (should (string-match-p "\\[1\\] Option A" (buffer-string)))
    (should (string-match-p "\\[2\\] Option B" (buffer-string)))
    (should (string-match-p "\\[3\\] Option C" (buffer-string)))))

;;; Status transition tests

(ert-deftest test-efrit-agent-status-transition-working-to-waiting ()
  "Test transition from working to waiting state."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'working)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Working" (buffer-string)))

    ;; Transition to waiting
    (setq efrit-agent--status 'waiting)
    (setq efrit-agent--pending-question '("Continue?" nil "ts"))
    (efrit-agent--render)
    (should (string-match-p "Waiting" (buffer-string)))
    (should (string-match-p "Input" (buffer-string)))))

(ert-deftest test-efrit-agent-status-transition-working-to-complete ()
  "Test transition from working to complete state."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'working)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)
    (should (string-match-p "Working" (buffer-string)))

    ;; Transition to complete
    (efrit-agent-end-session t)
    (should (string-match-p "Complete" (buffer-string)))))

(ert-deftest test-efrit-agent-status-transition-working-to-failed ()
  "Test transition from working to failed state."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--status 'working)
    (setq efrit-agent--start-time (current-time))
    (efrit-agent--render)

    ;; Transition to failed
    (efrit-agent-end-session nil)
    (should (string-match-p "Failed" (buffer-string)))))

;;; Expansion tests

(ert-deftest test-efrit-agent-expand-collapse ()
  "Test tool call expansion and collapse."
  (test-legacy--with-agent-buffer
    (setq efrit-agent--activities
          (list (list :id "tool-1"
                      :type 'tool
                      :tool "test_tool"
                      :input "{\"key\": \"value\"}"
                      :result "output"
                      :success t
                      :timestamp (current-time))))
    (efrit-agent--render)

    ;; Initially collapsed
    (should-not (gethash "tool-1" efrit-agent--expanded-items))

    ;; Expand
    (puthash "tool-1" t efrit-agent--expanded-items)
    (efrit-agent--render)
    (should (string-match-p "Input:" (buffer-string)))

    ;; Collapse
    (remhash "tool-1" efrit-agent--expanded-items)
    (efrit-agent--render)
    (should-not (string-match-p "Input:" (buffer-string)))))

(provide 'test-efrit-agent-legacy-renderer)
;;; test-efrit-agent-legacy-renderer.el ends here
