;;; efrit-executor-url-response.el --- The executor's old url-retrieve callback -*- lexical-binding: t; -*-

;; Parked 2026-12-14 (adversarial review, finding E16).  Nothing called
;; `efrit-executor--handle-url-response' after the API layer moved to
;; lisp/core/efrit-api.el (commit 9361d11): the executor's requests go
;; through `efrit-api-request-async', whose transport and parser live in
;; efrit-api.el and efrit-http.el.  This copy parsed the response with
;; json.el (`json-read-from-string', `json-array-type' vector) where the
;; live path uses `json-parse-string'.  See attic/README.md.

;;; Code:

(require 'json)
(require 'url)
(require 'efrit-log)

(defun efrit-executor--handle-url-response (status callback)
  "Handle url-retrieve STATUS and call CALLBACK with parsed response."
  ;; The callback can change the current buffer (tools may call
  ;; pop-to-buffer etc.), so capture the HTTP response buffer now
  ;; lest the cleanup kill whatever buffer the callback left current.
  (let ((response-buffer (current-buffer)))
    (unwind-protect
        (condition-case err
            (progn
              (when (plist-get status :error)
                (error "HTTP error: %s" (plist-get status :error)))

              (goto-char (point-min))
              (when (search-forward-regexp "^$" nil t)
                (let ((response-text (buffer-substring-no-properties (point) (point-max))))
                  (if (string-empty-p (string-trim response-text))
                      (funcall callback nil)
                    (let* ((json-object-type 'hash-table)
                           (json-array-type 'vector)
                           (json-key-type 'string)
                           (parsed-response (json-read-from-string response-text)))
                      (funcall callback parsed-response))))))
          (error
           (efrit-log 'error "Response handling failed: %s" (error-message-string err))
           (funcall callback nil)))
      (when (buffer-live-p response-buffer)
        (kill-buffer response-buffer)))))

(provide 'efrit-executor-url-response)
;;; efrit-executor-url-response.el ends here
