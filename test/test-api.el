;;; test-api.el --- request context in API failures -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-api)
(require 'efrit-config)

(ert-deftest test-api-describe-failure-names-endpoint-purpose-model ()
  (let ((efrit-api-request-purpose nil) (efrit-default-model "m-default"))
    (let ((s (efrit-api-describe-failure "curl exit 7 (connection refused)"
                                         "https://gw.example.com/v1/messages?key=SECRET"
                                         "m-1" "curl (streaming)" "the model's next turn")))
      (should (string-match-p "\\`the model's next turn → https://gw.example.com/v1/messages (model m-1, via curl (streaming)) failed\\.\n" s))
      (should (string-match-p "connection refused" s))
      ;; the query string never appears
      (should-not (string-match-p "SECRET\\|key=" s)))
    ;; defaults: purpose from the dynamic var, model from efrit-default-model
    (let ((efrit-api-request-purpose "listing models"))
      (should (string-match-p "\\`listing models → .*model m-default" (efrit-api-describe-failure "x"))))))

(ert-deftest test-api-async-failure-carries-context ()
  "An error before the request leaves (no key) still says what was attempted."
  (let ((efrit-api-key nil) (got nil)
        (efrit-api-request-purpose "reviewing 2 proposed tool call(s)"))
    (cl-letf (((symbol-function 'efrit-common-get-api-key) (lambda () (error "No API key found"))))
      (efrit-api-request-async '(("model" . "m-2")) #'ignore (lambda (e) (setq got e)))
      (should got)
      (should (string-match-p "reviewing 2 proposed tool call" got))
      (should (string-match-p "model m-2" got))
      (should (string-match-p "No API key found" got)))))

(ert-deftest test-api-async-callbacks-run-outside-the-url-filter ()
  "The url-retrieve callback parses the response and hands it to the
caller's callback from a timer, so a callback that opens a prompt never
waits for keys inside a process filter (Emacs hung past SIGUSR2 on
2026-11-10).  The error path takes the same route."
  (let ((efrit-api-key "sk-test-key-1234567890abcdefghij")
        (efrit-api-auth-scheme 'x-api-key)
        (efrit-api-async-timeout nil)
        (url-callback nil) (timers nil) (got nil) (err nil))
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url cb &rest _) (setq url-callback cb) 'transfer))
              ((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args) (push (cons fn args) timers) 'timer))
              ((symbol-function 'efrit-api-parse-response)
               (lambda () (let ((h (make-hash-table :test 'equal))) (puthash "stop_reason" "end_turn" h) h)))
              ((symbol-function 'efrit-api--log-response) #'ignore))
      (efrit-api--request-async-1 '(("model" . "m")) (lambda (r) (setq got r)) (lambda (e) (setq err e)))
      (should url-callback)
      ;; the filter runs the callback: nothing delivered yet, a timer queued
      (setq timers nil)
      (with-temp-buffer (funcall url-callback nil))
      (should-not got)
      (let ((call (seq-find (lambda (c) (eq (car c) #'efrit-api--deliver-async)) timers)))
        (should call)
        (apply (car call) (cdr call)))
      (should (hash-table-p got))
      (setq timers nil)
      ;; an HTTP error: the error callback, from a timer too (a request
      ;; settles once, so this is a second request)
      (efrit-api--request-async-1 '(("model" . "m")) (lambda (r) (setq got r)) (lambda (e) (setq err e)))
      (setq timers nil)
      (with-temp-buffer
        (insert "HTTP/1.1 400\n\n{\"error\":{\"message\":\"bad\"}}")
        (funcall url-callback '(:error (error http 400))))
      (should-not err)
      (let ((call (seq-find (lambda (c) (eq (car c) #'efrit-api--deliver-async)) timers)))
        (should call)
        (apply (car call) (cdr call)))
      (should (stringp err))
      (should (string-match-p "bad\\|HTTP error" err)))))

(ert-deftest test-api-refusal-retries-with-inlined-system ()
  "A pre-generation refusal of a request with a system prompt is retried
once with the prompt folded into the first user message; the retry's
response is marked.  A refusal without a system prompt is returned as is."
  (let ((sent nil) (efrit-api-inline-system-on-refusal t))
    (cl-letf (((symbol-function 'efrit-api--request-sync-1)
               (lambda (req &optional _timeout)
                 (push req sent)
                 (let ((r (make-hash-table :test 'equal)))
                   (if (alist-get "system" req nil nil #'equal)
                       (progn (puthash "stop_reason" "refusal" r) (puthash "content" (vector) r))
                     (puthash "stop_reason" "end_turn" r))
                   r))))
      (let ((r (efrit-api-request-sync '(("model" . "m") ("system" . "Be brief.")
                                         ("messages" . [(("role" . "user") ("content" . "hi"))])))))
        (should (equal (gethash "stop_reason" r) "end_turn"))
        (should (gethash "efrit-inlined-system" r))
        (should (= 2 (length sent)))
        (let* ((retry (car sent))
               (first (aref (alist-get "messages" retry nil nil #'equal) 0)))
          (should-not (alist-get "system" retry nil nil #'equal))
          (should (string-match-p "\\`Be brief\\.\n\n---\n\nhi\\'" (alist-get "content" first nil nil #'equal)))))
      ;; a cacheable (vector) system prompt is flattened to its text
      (setq sent nil)
      (let ((r (efrit-api-request-sync `(("model" . "m")
                                         ("system" . ,(vector '(("type" . "text") ("text" . "Sys A")) '(("type" . "text") ("text" . "Sys B"))))
                                         ("messages" . [(("role" . "user") ("content" . "hi"))])))))
        (should (gethash "efrit-inlined-system" r))
        (should (string-prefix-p "Sys A\nSys B" (alist-get "content" (aref (alist-get "messages" (car sent) nil nil #'equal) 0) nil nil #'equal))))
      ;; no system prompt: no retry
      (setq sent nil)
      (cl-letf (((symbol-function 'efrit-api--request-sync-1)
                 (lambda (&rest _) (let ((r (make-hash-table :test 'equal))) (puthash "stop_reason" "refusal" r) r))))
        (let ((r (efrit-api-request-sync '(("model" . "m") ("messages" . [(("role" . "user") ("content" . "hi"))])))))
          (should (equal (gethash "stop_reason" r) "refusal")))))))

(ert-deftest test-api-custom-headers-replace-defaults-of-the-same-name ()
  "A custom header replaces the default of the same name, whatever the
case; two authorization headers in one request left the gateway to pick."
  (let ((efrit-api-auth-scheme 'bearer)
        (efrit-api-excluded-headers nil)
        (efrit-api-custom-headers '(("Authorization" . "Bearer gateway-token")
                                    ("x-gateway" . "yes"))))
    (let* ((headers (efrit-api-build-headers "sk-ant-test-key-0123456789"))
           (auth (cl-remove-if-not (lambda (h) (string-equal-ignore-case (car h) "authorization")) headers)))
      (should (= 1 (length auth)))
      (should (equal (cdar auth) "Bearer gateway-token"))
      (should (equal (cdr (assoc "x-gateway" headers)) "yes"))
      (should (assoc "anthropic-version" headers)))))

(ert-deftest test-api-transform-failure-logs-the-name-not-the-closure ()
  "A transform that signals is logged by name, or as \"a lambda\": a
closure prints with its captured environment, and the documented use
of the hook holds a token."
  (let ((logged nil)
        (efrit-api-request-transforms
         (let ((token "sk-captured-secret-0123456789"))
           (list (lambda (_req) (error "boom %s" (length token)))
                 #'test-api--failing-transform))))
    (cl-letf (((symbol-function 'efrit-log)
               (lambda (_level fmt &rest args) (push (apply #'format fmt args) logged))))
      (let ((req (efrit-api-apply-transforms "https://x/v1/messages" '(("a" . "b")) '(("model" . "m")))))
        (should (equal (plist-get req :url) "https://x/v1/messages"))))
    (should (= 2 (length logged)))
    (should-not (cl-some (lambda (l) (string-match-p "sk-captured" l)) logged))
    (should (cl-some (lambda (l) (string-match-p "a lambda signalled: boom" l)) logged))
    (should (cl-some (lambda (l) (string-match-p "test-api--failing-transform signalled" l)) logged))))

(defun test-api--failing-transform (_req)
  (error "named boom"))

(ert-deftest test-api-refusal-retry-keeps-the-callers-timeout ()
  "The retry after a refusal runs from the first request's callback,
outside the caller's `let'; it must see the same `efrit-api-async-timeout'
the caller bound (a 90 s review held the turn 300 s)."
  (let ((seen nil) (efrit-api-inline-system-on-refusal t) (got nil))
    (cl-letf (((symbol-function 'efrit-api--request-async-1)
               (lambda (req callback &optional _error-callback)
                 (push efrit-api-async-timeout seen)
                 (let ((r (make-hash-table :test 'equal)))
                   (if (alist-get "system" req nil nil #'equal)
                       (progn (puthash "stop_reason" "refusal" r) (puthash "content" (vector) r))
                     (puthash "stop_reason" "end_turn" r))
                   ;; the callback runs later, as the transport's would
                   (run-at-time 0 nil callback r)))))
      (let ((efrit-api-async-timeout 90)
            (efrit-api-request-purpose "reviewing 1 proposed tool call(s)"))
        (efrit-api-request-async '(("model" . "m") ("system" . "Be brief.")
                                   ("messages" . [(("role" . "user") ("content" . "hi"))]))
                                 (lambda (r) (setq got r))))
      (with-timeout (5 (ert-fail "no response"))
        (while (not got) (sleep-for 0.05)))
      (should (gethash "efrit-inlined-system" got))
      (should (equal seen '(90 90))))))

(ert-deftest test-api-sync-wait-keeps-emacs-alive ()
  "The synchronous wait runs the event loop: the callback set from a
timer lands, the status line is redrawn with the purpose and elapsed
seconds, and the response buffer comes back."
  (let ((messages nil) (efrit-api-sync-status t))
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url callback &rest _)
                 (let ((buf (generate-new-buffer " *fake-response*")))
                   (run-at-time 0.3 nil (lambda () (with-current-buffer buf (funcall callback nil))))
                   buf)))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)) nil)))
      (let ((buf (efrit-api--retrieve-and-wait "https://x" 5 "reviewing package foo" (float-time))))
        (should (buffer-live-p buf))
        (kill-buffer buf))
      (should (cl-some (lambda (m) (string-match-p "reviewing package foo… [0-9]+s/5s" m)) messages))
      ;; more than one frame was drawn: the spinner moved
      (should (> (length (delete-dups (mapcar (lambda (m) (substring m 0 1)) messages))) 1)))))

(ert-deftest test-api-sync-wait-times-out-and-stops-the-transfer ()
  (let ((deleted nil) (efrit-api-sync-status nil))
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (&rest _)
                 (let ((buf (generate-new-buffer " *fake-response*")))
                   (start-process "fake-transfer" buf "sleep" "30")
                   buf)))
              ((symbol-function 'delete-process)
               (lambda (p) (setq deleted t) (set-process-query-on-exit-flag p nil)
                 (ignore-errors (kill-process p)))))
      (should-not (efrit-api--retrieve-and-wait "https://x" 1 "slow thing" (float-time)))
      (should deleted)
      (should-not (get-buffer " *fake-response*"))))
  ;; the caller turns the nil into the usual failure message
  (cl-letf (((symbol-function 'efrit-api--retrieve-and-wait) (lambda (&rest _) nil))
            ((symbol-function 'efrit-common-get-api-key) (lambda () "sk-ant-test-key-0123456789"))
            ((symbol-function 'efrit-common-get-api-url) (lambda () "https://x/v1/messages")))
    (let ((err (should-error (efrit-api--request-sync-1 '(("model" . "m") ("messages" . [])) 7))))
      (should (string-match-p "No response within 7s" (cadr err))))))

(ert-deftest test-api-sync-status-line ()
  (should (equal (efrit-api--sync-status "probe x" (- (float-time) 12.4) 120 0)
                 "⠋ probe x… 12s/120s  (C-g stops the wait)"))
  (should (string-match-p "\\`⠙ waiting for the API… 0s  " (efrit-api--sync-status nil (float-time) nil 1))))

(ert-deftest test-api-invalid-json-error-keeps-the-body ()
  "An api_error about invalid JSON carries a report on the body that was
sent and the file it was saved to, so the parser at the other end can
be checked against the same bytes."
  (let* ((root (file-name-as-directory (make-temp-file "efrit-api-" t)))
         (efrit-data-directory root))
    (unwind-protect
        (progn
          (efrit-api-encode-request '(("model" . "m") ("messages" . [(("role" . "user") ("content" . "hé \U0001F600"))])))
          (with-temp-buffer
            (insert "HTTP/1.1 400 Bad Request\nContent-Type: application/json\n\n"
                    "{\"type\":\"error\",\"error\":{\"type\":\"api_error\",\"message\":\"Invalid JSON\"}}")
            (let ((err (should-error (efrit-api-parse-response))))
              (should (string-match-p "API Error (api_error): Invalid JSON -- last request body: [0-9]+ bytes, parses by Emacs" (cadr err)))
              (should (string-match-p "non-ASCII 0, raw controls 0, 5\\+ digit escapes 0, lone high surrogates 0" (cadr err)))
              (should (string-match-p (regexp-quote root) (cadr err))))
            (should (string-match-p "Invalid JSON -- last request body" (efrit-api--error-from-body))))
          (let ((files (directory-files root nil "request-body-.*\\.json\\'")))
            (should files)
            (should (= 0 (logand (file-modes (expand-file-name (car files) root)) #o077)))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally (expand-file-name (car files) root))
              (should (equal (buffer-string) efrit-api--last-body)))))
      (delete-directory root t))))

(ert-deftest test-api-async-request-times-out-and-reports ()
  "A stalled async request is abandoned after `efrit-api-async-timeout':
the transfer is deleted, the error callback gets a timeout message, and a
late response is ignored."
  (let ((efrit-api-async-timeout 1) (got nil) (deleted nil) (late-callback nil))
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url callback &rest _)
                 (setq late-callback callback)
                 (let ((buf (generate-new-buffer " *stalled*")))
                   (start-process "stall" buf "sleep" "30")
                   buf)))
              ((symbol-function 'delete-process)
               (lambda (p) (setq deleted t) (set-process-query-on-exit-flag p nil)
                 (ignore-errors (kill-process p))))
              ((symbol-function 'efrit-common-get-api-key) (lambda () "sk-ant-test-key-0123456789"))
              ((symbol-function 'efrit-common-get-api-url) (lambda () "https://x/v1/messages")))
      (efrit-api--request-async-1 '(("model" . "m") ("messages" . []))
                                  (lambda (_r) (setq got 'response))
                                  (lambda (msg) (setq got msg)))
      (should-not got)
      (with-timeout (5 (ert-fail "watchdog did not fire"))
        (while (not got) (sleep-for 0.1)))
      (should (stringp got))
      (should (string-match-p "No response within 1s" got))
      (should deleted)
      ;; the connection answering afterwards changes nothing
      (with-temp-buffer
        (insert "HTTP/1.1 200 OK\n\n{\"content\":[]}")
        (funcall late-callback nil))
      (should (stringp got))))
  ;; a normal answer cancels the watchdog: no late timeout message
  (let ((efrit-api-async-timeout 1) (got nil))
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url callback &rest _)
                 (let ((buf (generate-new-buffer " *quick*")))
                   (run-at-time 0.05 nil (lambda ()
                                          (with-current-buffer buf
                                            (insert "HTTP/1.1 200 OK\n\n{\"content\":[],\"stop_reason\":\"end_turn\"}")
                                            (funcall callback nil))))
                   buf)))
              ((symbol-function 'efrit-common-get-api-key) (lambda () "sk-ant-test-key-0123456789"))
              ((symbol-function 'efrit-common-get-api-url) (lambda () "https://x/v1/messages")))
      (efrit-api--request-async-1 '(("model" . "m") ("messages" . []))
                                  (lambda (_r) (push 'response got))
                                  (lambda (msg) (push msg got)))
      (with-timeout (5 (ert-fail "no response"))
        (while (not got) (sleep-for 0.05)))
      (sleep-for 1.3)
      (should (equal got '(response))))))

(provide 'test-api)
;;; test-api.el ends here
