;;; test-adversarial-B.el --- Review follow-up: efrit-http, efrit-usage, efrit-auth, efrit-config -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for the fixes of the 2026-12 adversarial review that belong to
;; modules without a test file of their own.  Everything runs on
;; throwaway temp files and fake processes; no network.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-http)
(require 'efrit-usage)
(require 'efrit-auth)
(require 'efrit-config)

(defun test-adversarial-b--wait (pred &optional secs)
  (let ((deadline (+ (float-time) (or secs 5))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun test-adversarial-b--sleeping-curl (directory)
  "A stand-in for curl under DIRECTORY that ignores its arguments and sleeps."
  (let ((script (expand-file-name "sleeping-curl" directory)))
    (with-temp-file script (insert "#!/bin/sh\nsleep 30\n"))
    (set-file-modes script #o700)
    script))

;;; efrit-http

(ert-deftest test-http-config-file-holds-url-and-headers-argv-has-neither ()
  "The URL goes into the curl config file with the headers: a gateway URL
can carry a key in its query string, and argv is readable by every process."
  (let* ((temporary-file-directory (file-name-as-directory (make-temp-file "efrit-http-t-" t)))
         (config (efrit-http-write-curl-config
                  "efrit-http-" "https://gw.example.test/v1/images?api-key=SECRET-IN-QUERY"
                  '(("content-type" . "application/json") ("authorization" . "Bearer sk-test-token")))))
    (unwind-protect
        (progn
          (should (= (logand (file-modes config) #o077) 0))
          (with-temp-buffer
            (insert-file-contents config)
            (should (string-match-p (concat "\\`url = " (regexp-quote "\"https://gw.example.test/v1/images?api-key=SECRET-IN-QUERY\"") "\n")
                                    (buffer-string)))
            (should (string-match-p "^header = \"authorization: Bearer sk-test-token\"$" (buffer-string)))))
      (delete-directory temporary-file-directory t)))
  ;; the command line of a real request
  (let* ((temporary-file-directory (file-name-as-directory (make-temp-file "efrit-http-t-" t)))
         (efrit-http-curl-program (test-adversarial-b--sleeping-curl temporary-file-directory))
         (efrit-api-request-transforms nil)
         (efrit-http--active nil)
         (request (efrit-http-post-json "https://gw.example.test/v1/images?api-key=SECRET-IN-QUERY"
                                        '(("prompt" . "x")) #'ignore
                                        :auth '(("authorization" . "Bearer sk-test-token")))))
    (unwind-protect
        (let ((argv (process-command (efrit-http-request-process request))))
          (should-not (cl-some (lambda (a) (string-match-p "SECRET-IN-QUERY\\|sk-test-token\\|^https?:" a)) argv))
          (should (member "--config" argv)))
      (efrit-http-cancel request)
      (test-adversarial-b--wait (lambda () (null efrit-http--active)))
      (delete-directory temporary-file-directory t))))

(ert-deftest test-http-missing-curl-leaves-no-temp-files ()
  "When curl cannot start, the request signals and the config (credentials)
and body files are deleted, the capture buffer killed, nothing left active."
  (let* ((temporary-file-directory (file-name-as-directory (make-temp-file "efrit-http-t-" t)))
         (efrit-http-curl-program (expand-file-name "no-such-curl" temporary-file-directory))
         (efrit-api-request-transforms nil)
         (efrit-http--active nil)
         (buffers-before (length (buffer-list))))
    (unwind-protect
        (progn
          (should-error (efrit-http-post-json "https://gw.example.test/v1/x" '(("a" . 1)) #'ignore
                                              :auth '(("authorization" . "Bearer sk-test-token"))))
          (should (equal (directory-files temporary-file-directory nil "\\`efrit-http-") nil))
          (should-not efrit-http--active)
          (should (= buffers-before (length (buffer-list)))))
      (delete-directory temporary-file-directory t))))

(ert-deftest test-http-cancel-scopes-by-session-nil-cancels-nothing ()
  "`efrit-http-cancel' with nil ends nothing, with a session id only that
session's requests, with `all' every request in flight."
  (let* ((temporary-file-directory (file-name-as-directory (make-temp-file "efrit-http-t-" t)))
         (efrit-http-curl-program (test-adversarial-b--sleeping-curl temporary-file-directory))
         (efrit-api-request-transforms nil)
         (efrit-http--active nil)
         (outcomes nil)
         (post (lambda (session)
                 (let ((efrit-current-session-id session))
                   (efrit-http-post-json "https://gw.example.test/v1/x" '(("a" . 1))
                                         (lambda (_text err) (push (cons session err) outcomes))
                                         :auth '(("authorization" . "Bearer sk-test-token"))
                                         :label session)))))
    (unwind-protect
        (let ((one (funcall post "session-one"))
              (two (funcall post "session-two")))
          (should (equal (efrit-http-request-session-id one) "session-one"))
          (should (= 0 (efrit-http-cancel)))
          (should (= 0 (efrit-http-cancel nil)))
          (should (= 0 (efrit-http-cancel "session-three")))
          (should-not (efrit-http-request-cancelled one))
          (should-not (efrit-http-request-cancelled two))
          (should (= 1 (efrit-http-cancel "session-one")))
          (should (efrit-http-request-cancelled one))
          (should-not (efrit-http-request-cancelled two))
          ;; a cancelled request stays active until its sentinel ran
          (should (test-adversarial-b--wait (lambda () (not (memq one efrit-http--active))) 10))
          (should (= 1 (efrit-http-cancel 'all)))
          (should (efrit-http-request-cancelled two))
          (should (test-adversarial-b--wait (lambda () (= 2 (length outcomes))) 10))
          (should (cl-every (lambda (o) (equal (cdr o) "cancelled")) outcomes)))
      (efrit-http-cancel 'all)
      (test-adversarial-b--wait (lambda () (null efrit-http--active)))
      (delete-directory temporary-file-directory t))))

;;; efrit-usage

(ert-deftest test-usage-null-fields-count-as-zero ()
  "The streaming parser hands `:null' for nullable usage fields; the
record still updates instead of the arithmetic signalling inside the
event bus (where the error is swallowed and the indicator freezes)."
  (let ((usage (make-hash-table :test 'equal))
        (id "usage-test-null"))
    (puthash "input_tokens" 1200 usage)
    (puthash "output_tokens" 30 usage)
    (puthash "cache_read_input_tokens" :null usage)
    (puthash "cache_creation_input_tokens" "7" usage)
    (unwind-protect
        (progn
          (efrit-usage--on-api-response `((:session-id . ,id) (:usage . ,usage)))
          (let ((record (efrit-usage-for id)))
            (should record)
            (should (= 1200 (efrit-usage-context record)))
            (should (= 30 (efrit-usage-output record)))
            (should (= 0 (efrit-usage-cache-read record)))
            (should (= 0 (efrit-usage-cache-write record)))
            (should (= 1 (efrit-usage-requests record)))))
      (efrit-usage-reset id))))

;;; efrit-auth

(unless (require 'oauth2 nil t)
  ;; the slots of oauth2.el's struct, for a sandbox without the package
  (cl-defstruct oauth2-token
    plist-id client-id client-secret access-token refresh-token
    token-url access-response request-cache))

(ert-deftest test-auth-force-refresh-clears-the-request-cache-without-eval ()
  "`efrit-auth--force-refresh' empties the token's request cache through
the struct slot, so the next lookup refreshes; no `eval' of a built form."
  (let ((token (make-oauth2-token :access-token "old" :request-cache (list "cached")))
        (key (cons "test-auth-host" "test-user")))
    (unwind-protect
        (progn
          (puthash key token efrit-auth--tokens)
          (efrit-auth--force-refresh "test-auth-host" "test-user")
          (should-not (oauth2-token-request-cache token))
          (should (equal (oauth2-token-access-token token) "old"))
          ;; no token for the host: nothing happens
          (efrit-auth--force-refresh "no-such-host" nil))
      (remhash key efrit-auth--tokens))))

;;; efrit-config

(ert-deftest test-config-provides-its-feature-last ()
  "`provide' is the last form of efrit-config.el: a circular `require'
during load must not see the feature while `efrit-default-model' and
`efrit-default-max-tokens' are still void."
  (let ((forms nil))
    (with-temp-buffer
      (insert-file-contents (locate-library "efrit-config.el"))
      (goto-char (point-min))
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil)))
    (should (equal (car forms) '(provide 'efrit-config)))
    (should (cl-some (lambda (f) (and (eq (car-safe f) 'defcustom) (eq (cadr f) 'efrit-default-model)))
                     (cdr forms)))))

(provide 'test-adversarial-B)
;;; test-adversarial-B.el ends here
