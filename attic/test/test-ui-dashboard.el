;;; test-ui-dashboard.el --- The legacy dashboard tolerates a malformed todos.json -*- lexical-binding: t; -*-

;; Parked 2026-12-14 with attic/efrit-ui-dashboard.el.  This test came
;; from test/test-adversarial-K.el (finding Q10).  Not picked up by the
;; test runner; run it by hand with the recipe in attic/README.md.

;;; Code:

(require 'ert)
(require 'cl-lib)

;; Add load paths: the attic for the parked module, the checkout for the rest
(let ((here (file-name-directory (or load-file-name buffer-file-name))))
  (dolist (dir '(".." "../../lisp" "../../lisp/core" "../../lisp/interfaces"
                 "../../lisp/support" "../../lisp/tools"))
    (add-to-list 'load-path (expand-file-name dir here))))

(require 'efrit-config)
(require 'efrit-ui-dashboard)

(ert-deftest test-ui-dashboard-tolerates-a-malformed-todos-file ()
  "A todos.json that does not parse shows as no TODO data and is left
as it is by `c'; neither path signals."
  (let* ((efrit-data-directory (file-name-as-directory (make-temp-file "efrit-k-dash-" t)))
         (context (expand-file-name "context" efrit-data-directory))
         (file (expand-file-name "todos.json" context)))
    (unwind-protect
        (cl-letf (((symbol-function 'message) #'ignore))
          (make-directory context t)
          (with-temp-file file (insert "{not json"))
          (with-temp-buffer
            (efrit-dashboard-insert-todo-panel)
            (should (string-match-p "No TODO data available" (buffer-string))))
          (cl-letf (((symbol-function 'efrit-dashboard-refresh) #'ignore))
            (efrit-dashboard-clear-todos))
          (should (equal "{not json"
                         (with-temp-buffer (insert-file-contents file) (buffer-string)))))
      (delete-directory efrit-data-directory t))))

(provide 'test-ui-dashboard)
;;; test-ui-dashboard.el ends here
