;;; test-read-image.el --- read_image sends the image to the model -*- lexical-binding: t; -*-

;;; Commentary:

;; read_image answered with a line of JSON about the file and a note
;; that the image was loaded.  The image never left the handler: on
;; 2026-12-18 a pasted screenshot was "read" as 237793 bytes of
;; image/png and nothing else.  These tests follow the image from the
;; file to the request: the handler, the tool_result block, a REPL
;; turn with the API stubbed, and the readers of the history that
;; took the content of a tool_result for a string.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'efrit-test-sandbox-helpers)
(require 'efrit-do)
(require 'efrit-repl-session)
(require 'efrit-repl-loop)
(require 'efrit-provenance)
(require 'efrit-session-persist)
(require 'efrit-executor)

(defconst test-read-image--bytes
  (unibyte-string #x89 ?P ?N ?G #x0d #x0a #x1a #x0a 0 1 2 3 #xfe #xff)
  "The content of the fixture file: the PNG signature and six more bytes.
read_image does not decode the file, so these bytes stand for an image.")

(defconst test-read-image--block
  '((type . "image")
    (source . ((type . "base64") (media_type . "image/png") (data . "AAAA"))))
  "An image content block as read_image builds it, with four characters of data.")

(defmacro test-read-image--with-file (&rest body)
  "Run BODY with FILE bound to a .png fixture and DIR to its directory."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (file-truename (make-temp-file "efrit-read-image-" t))))
          (file (expand-file-name "shot.png" dir)))
     (unwind-protect
         (progn
           (let ((coding-system-for-write 'no-conversion))
             (write-region test-read-image--bytes nil file nil 'silent))
           ,@body)
       (delete-directory dir t))))

(defun test-read-image--tool-use (id path)
  "A tool_use block with ID that calls read_image on PATH."
  (let ((block (make-hash-table :test 'equal))
        (input (make-hash-table :test 'equal)))
    (puthash "path" path input)
    (puthash "type" "tool_use" block)
    (puthash "id" id block)
    (puthash "name" "read_image" block)
    (puthash "input" input block)
    block))

(defun test-read-image--response (content stop-reason)
  "A mock API response with the CONTENT vector and STOP-REASON."
  (let ((response (make-hash-table :test 'equal)))
    (puthash "content" content response)
    (puthash "stop_reason" stop-reason response)
    response))

(defun test-read-image--call (path)
  "Run read_image on PATH as the model's call runs; the `efrit-tool-result'."
  (efrit-do--circuit-breaker-reset)
  (efrit-do--execute-tool (test-read-image--tool-use "tool-1" path)))

(defun test-read-image--json (text)
  "The JSON object in the handler's TEXT, as a hash table."
  (should (string-match "\\`\n\\[Read Image Result\\]\n" text))
  (json-parse-string (substring text (match-end 0)) :object-type 'hash-table))

(ert-deftest test-read-image-result-holds-the-image-block ()
  "The result of read_image holds the image as a content block: the
base64 of the file's bytes and its media type.  The text names the
file."
  (test-read-image--with-file
    (let* ((result (test-read-image--call file))
           (blocks (efrit-tool-result-blocks result))
           (source (alist-get 'source (car blocks)))
           (parsed (test-read-image--json (efrit-tool-result-text result))))
      (message "read_image text: %s\nblocks: %d" (efrit-tool-result-text result) (length blocks))
      (should-not (efrit-tool-result-error-p result))
      (should (= 1 (length blocks)))
      (should (equal "image" (alist-get 'type (car blocks))))
      (should (equal "base64" (alist-get 'type source)))
      (should (equal "image/png" (alist-get 'media_type source)))
      (should (equal test-read-image--bytes (base64-decode-string (alist-get 'data source))))
      (should (equal file (gethash "path" parsed)))
      (should (= (length test-read-image--bytes) (gethash "size" parsed))))))

(ert-deftest test-read-image-of-a-missing-file-is-not-a-success ()
  "A file that does not exist gives a result that says so and holds no
image.  The handler read the `:json-false' of a failed read as true
and answered success with a null path."
  (test-read-image--with-file
    (let* ((result (test-read-image--call (expand-file-name "absent.png" dir)))
           (parsed (test-read-image--json (efrit-tool-result-text result))))
      (message "missing file: %s" (efrit-tool-result-text result))
      (should-not (efrit-tool-result-blocks result))
      (should (eq :false (gethash "success" parsed)))
      (should (string-match-p "File not found" (gethash "message" (gethash "error" parsed)))))))

(ert-deftest test-read-image-failed-call-carries-no-block ()
  "A call that failed after its handler attached a block has no blocks:
the model gets the error text only."
  (efrit-do--circuit-breaker-reset)
  (cl-letf (((symbol-function 'efrit-do--execute-tool-string)
             (lambda (_item)
               (efrit-tool-result-attach-block test-read-image--block)
               "Error: the read failed late")))
    (let ((result (efrit-do--execute-tool (test-read-image--tool-use "tool-1" "/tmp/x.png"))))
      (should (efrit-tool-result-error-p result))
      (should-not (efrit-tool-result-blocks result)))))

(ert-deftest test-read-image-block-attached-outside-a-call-is-dropped ()
  "Outside a tool call no result takes an attached block.  The block is
dropped, the log says so, and nothing is left for the next call."
  (let ((warned nil))
    (cl-letf (((symbol-function 'efrit-log)
               (lambda (level fmt &rest args)
                 (when (eq level 'warn) (push (apply #'format fmt args) warned)))))
      (efrit-tool-result-attach-block test-read-image--block))
    (ert-info ((format "warnings: %S" warned))
      (should (eq 'no-call efrit-tool-result-attached-blocks))
      (should (= 1 (length warned)))
      (should (string-match-p "block of type image was attached outside a tool call" (car warned))))))

(ert-deftest test-read-image-tool-result-block-holds-the-text-then-the-blocks ()
  "A tool_result with blocks has a content vector: the text block, then
the blocks.  Without blocks its content is the text, as before."
  (should (equal "plain" (alist-get 'content (efrit-api-build-tool-result "id-1" "plain"))))
  (should (equal (vector '((type . "text") (text . "#7 about the file")) test-read-image--block)
                 (alist-get 'content (efrit-api-build-tool-result
                                      "id-1" "#7 about the file" nil
                                      (list test-read-image--block))))))

(ert-deftest test-read-image-reaches-the-model-in-the-next-request ()
  "In a turn, the request after a read_image call carries the image in
the tool_result of that call, after the text with the result id."
  (test-read-image--with-file
    (let* ((session (efrit-repl-session-create))
           (efrit-review-enabled nil)
           (requests nil)
           (answer (make-hash-table :test 'equal))
           (responses nil)
           (reason nil))
      (puthash "type" "text" answer)
      (puthash "text" "A screenshot." answer)
      (setq responses (list (test-read-image--response
                             (vector (test-read-image--tool-use "tool-1" file)) "tool_use")
                            (test-read-image--response (vector answer) "end_turn")))
      (cl-letf (((symbol-function 'efrit-repl-loop--api-call)
                 (lambda (_session messages callback)
                   (push messages requests)
                   (funcall callback (pop responses) nil)))
                ((symbol-function 'efrit-agent-set-status) #'ignore))
        (unwind-protect
            (efrit-repl-continue session "what is in the screenshot?"
                                 (lambda (_session stop) (setq reason stop)))
          (clrhash efrit-repl-loop--active)))
      (should (equal "end_turn" reason))
      (should (= 2 (length requests)))
      (let* ((request (car requests))
             (last-message (aref request (1- (length request))))
             (result-block (aref (alist-get 'content last-message) 0))
             (content (alist-get 'content result-block)))
        (message "tool_result content: %S"
                 (if (vectorp content) (mapcar (lambda (b) (alist-get 'type b)) content) content))
        (should (equal "tool_result" (alist-get 'type result-block)))
        (should (equal "tool-1" (alist-get 'tool_use_id result-block)))
        (should (vectorp content))
        (should (= 2 (length content)))
        (should (string-match-p "\\`#[0-9]+ \n\\[Read Image Result\\]"
                                (alist-get 'text (aref content 0))))
        (should (equal test-read-image--bytes
                       (base64-decode-string
                        (alist-get 'data (alist-get 'source (aref content 1))))))
        ;; the request is what goes to the API: it must be JSON
        (should (string-match-p "\"media_type\":\"image/png\"" (json-encode request)))))))

(ert-deftest test-read-image-result-id-is-read-from-a-result-with-an-image ()
  "Result ids continue after a result whose content is text and an
image, so the next turn does not give the same id out again."
  (let ((messages (list '((role . "user") (content . "go"))
                        `((role . "user")
                          (content . ,(vector (efrit-api-build-tool-result "a" "#11 one")
                                              (efrit-api-build-tool-result
                                               "b" "#12 two" nil
                                               (list test-read-image--block))))))))
    (should (= 12 (efrit-provenance-highest-id messages)))))

(ert-deftest test-read-image-context-guard-counts-an-image-by-its-token-estimate ()
  "The context guard counts an image block as `efrit-repl-image-tokens'
tokens.  Counted by the length of its base64 data, the 237793 bytes of
one screenshot are 317060 characters, about 90 thousand tokens by the
guard's own formula, and the guard elides old results to make room."
  (let* ((efrit-repl-image-tokens 1600)
         (image `((type . "image")
                  (source . ((type . "base64") (media_type . "image/png")
                             (data . ,(make-string 317060 ?A))))))
         (text "#12 about the file")
         (image-chars (ceiling (* 1600 efrit-budget--chars-per-token))))
    (should (= image-chars (efrit-repl-session--block-chars image)))
    (should (= (+ (length text) image-chars)
               (efrit-repl-session--block-chars
                (efrit-api-build-tool-result "b" text nil (list image)))))))

(ert-deftest test-read-image-result-survives-a-save-and-a-load ()
  "A saved session comes back with the image in its tool_result and
with the result id readable."
  (let ((session (efrit-repl-session-create)))
    (efrit-repl-session-add-user-message session "look")
    (setf (efrit-repl-session-api-messages session)
          (append (efrit-repl-session-api-messages session)
                  (list `((role . "assistant")
                          (content . ,(vector (test-read-image--tool-use "b" "/tmp/x.png"))))
                        `((role . "user")
                          (content . ,(vector (efrit-api-build-tool-result
                                               "b" "#12 two" nil
                                               (list test-read-image--block))))))))
    (let* ((json (json-encode (efrit-session-persist--serialize-session session)))
           (loaded (let ((json-object-type 'alist) (json-array-type 'vector)
                         (json-key-type 'string))
                     (efrit-session-persist--deserialize-session (json-read-from-string json))))
           (messages (efrit-repl-session-api-messages loaded))
           (result-block (aref (efrit-content-block-get (car (last messages)) "content") 0))
           (content (efrit-content-block-get result-block "content")))
      (should (= 12 (efrit-provenance-highest-id messages)))
      (should (vectorp content))
      (should (equal "AAAA" (efrit-content-block-get
                             (efrit-content-block-get (aref content 1) "source") "data"))))))

(ert-deftest test-read-image-handoff-transcript-keeps-the-text-of-the-result ()
  "The handoff transcript shows the text of a result with an image, and
none of the image data.  It printed the content with `format', which
for a list of blocks is the Lisp form of the blocks."
  (require 'efrit-handoff)
  (let ((line (efrit-handoff--block-text
               (efrit-api-build-tool-result "b" "#12 two" nil (list test-read-image--block)))))
    (should (equal "[result: #12 two]" line))))

(ert-deftest test-read-image-executor-passes-the-blocks-to-the-tool-result ()
  "The efrit-do executor builds its tool_result blocks from the same
result: both of its paths pass the blocks on."
  (efrit-do--circuit-breaker-reset)
  (cl-letf (((symbol-function 'efrit-executor--execute-tool)
             (lambda (_item _session)
               (efrit-tool-result-create :text "about the file"
                                         :blocks (list test-read-image--block)))))
    (let ((content (vector (test-read-image--tool-use "tool-1" "/tmp/x.png")))
          (expected (vector '((type . "text") (text . "about the file")) test-read-image--block)))
      (dolist (process (list #'efrit-executor--process-sync-content
                             #'efrit-executor--process-content))
        (let ((blocks (plist-get (funcall process content nil) :tool-result-blocks)))
          (ert-info ((format "%s gave %S" process blocks))
            (should (= 1 (length blocks)))
            (should (equal expected (alist-get 'content (car blocks))))))))))

(provide 'test-read-image)
;;; test-read-image.el ends here
