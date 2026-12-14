;;; test-adversarial-H.el --- fixes from the adversarial review, batches K and M -*- lexical-binding: t; -*-

;;; Commentary:

;; One test per behaviour change in the agent buffer (render, fold,
;; markdown, SVG header, ring), the sandbox and permission UIs, the
;; progress file and buffer, the prompt queue and the edit helper.
;; Every test fails on the code before the fix.  Temp directories
;; stand in for the data directory and the project; no network, no
;; user files.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-agent)
(require 'efrit-agent-input)
(require 'efrit-agent-ring)
(require 'efrit-agent-svg-header)
(require 'efrit-markdown)
(require 'efrit-sandbox)
(require 'efrit-sandbox-ui)
(require 'efrit-progress)
(require 'efrit-progress-buffer)
(require 'efrit-events)
(require 'efrit-ui-helpers)
(require 'efrit-tool-utils)

(defvar efrit-project-root)
(defvar url-http-response-status)

;;;; Harness

(defmacro test-h--with-temp-dir (var &rest body)
  "BODY with VAR bound to a fresh directory, deleted afterwards."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "efrit-h-" t))))
     (unwind-protect (progn ,@body)
       (ignore-errors (delete-directory ,var t)))))

(defmacro test-h--in-agent-buffer (&rest body)
  "BODY in a named agent buffer (undo enabled) with its regions set up."
  (declare (indent 0))
  `(let ((buffer (generate-new-buffer "*efrit-H-test*"))
         (efrit-agent-auto-show nil))
     (unwind-protect
         (with-current-buffer buffer
           (efrit-agent-mode)
           (efrit-agent--init-regions)
           (efrit-agent--setup-regions)
           ,@body)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when efrit-agent--spinner-timer (cancel-timer efrit-agent--spinner-timer))
           (when efrit-agent--elapsed-timer (cancel-timer efrit-agent--elapsed-timer)))
         (kill-buffer buffer)))))

(defun test-h--property-start (property value)
  "The first position in the buffer where PROPERTY is VALUE."
  (text-property-any (point-min) (point-max) property value))

(defun test-h--request (cap target tool detail)
  "A sandbox request for the UI tests."
  (efrit-sandbox-request-create :cap cap :target target :tool tool :detail detail))

;;;; K1: remote images are a link, not a request

(ert-deftest test-markdown-remote-image-is-a-link-until-asked ()
  "Under the default, `![alt](https://…)' in model text makes no request;
the alt text is a link whose RET fetches.  Only t fetches as the text
renders."
  (test-h--with-temp-dir cache
    (let ((fetched nil)
          (efrit-markdown-image-cache-directory cache)
          (efrit-markdown--image-cache-pruned t))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                ((symbol-function 'url-retrieve)
                 (lambda (url &rest _) (push url fetched) nil)))
        (should (eq efrit-markdown-images 'local))
        (let* ((rendered (efrit-markdown-render-string
                          "See ![the shot](https://example.invalid/x.png?d=secret) here."))
               (label (string-search "the shot" rendered)))
          (should-not fetched)
          (should label)
          (should (equal '(image "https://example.invalid/x.png?d=secret")
                         (get-text-property label 'efrit-markdown-target rendered)))
          ;; RET on the label is the user's request
          (with-temp-buffer
            (insert rendered)
            (goto-char (1+ label))
            (efrit-markdown-follow-link)
            (should (equal fetched '("https://example.invalid/x.png?d=secret")))))
        ;; the opt-in keeps the old behaviour
        (setq fetched nil)
        (let ((efrit-markdown-images t))
          (efrit-markdown-render-string "![x](https://example.invalid/y.png)")
          (should (equal fetched '("https://example.invalid/y.png"))))))))

;;;; K2: a fence language reaches a major mode or nothing

(ert-deftest test-markdown-fence-language-reaches-only-major-modes ()
  "A fence named after a global minor mode, a reader mode or org does not
run it; a real major mode still fontifies."
  (should (eq (efrit-markdown-mode-for-language "emacs-lisp") 'emacs-lisp-mode))
  (should (eq (efrit-markdown-mode-for-language "elisp") 'emacs-lisp-mode))
  (should-not (efrit-markdown-mode-for-language "auto-save-visited"))
  (should-not (efrit-markdown-mode-for-language "server"))
  (should-not (efrit-markdown-mode-for-language "cua"))
  (should-not (efrit-markdown-mode-for-language "image"))
  (should-not (efrit-markdown-mode-for-language "tar"))
  (should-not (efrit-markdown-mode-for-language "org"))
  (should-not (efrit-markdown-mode-for-language "no-such-language-xyz"))
  (should-not (efrit-markdown-mode-for-language nil))
  (should-not (efrit-markdown-mode-for-language ""))
  ;; the fontifier returns the text untouched for a refused name
  (should (equal "x" (efrit-markdown-fontify-string "x" "auto-save-visited")))
  (should (get-text-property 1 'face (efrit-markdown-fontify-string "(defun f ())" "emacs-lisp")))
  ;; and a rendered fence named after a global minor mode leaves it off
  (unwind-protect
      (progn
        (efrit-markdown-render-string "```auto-save-visited\nx\n```\n")
        (should-not (bound-and-true-p auto-save-visited-mode)))
    (when (bound-and-true-p auto-save-visited-mode)
      (auto-save-visited-mode -1))))

;;;; K3: image sources are local regular files under the project

(ert-deftest test-markdown-image-source-must-be-a-local-regular-file-in-the-project ()
  "A remote name is refused without touching it; a directory, and a file
outside the project, the media directory and the cache, are refused."
  (test-h--with-temp-dir root
    (test-h--with-temp-dir elsewhere
      (let ((inside (expand-file-name "a.png" root))
            (outside (expand-file-name "b.png" elsewhere))
            (efrit-project-root root)
            (default-directory root)
            (efrit-media-directory nil)
            (efrit-markdown-image-cache-directory (expand-file-name "cache" root)))
        (with-temp-file inside (insert "not really a png"))
        (with-temp-file outside (insert "not really a png"))
        (should (equal inside (efrit-markdown--image-file "a.png")))
        (should (equal inside (efrit-markdown--image-file (concat "file://" inside))))
        (should-not (efrit-markdown--image-file outside))
        (should-not (efrit-markdown--image-file root))
        ;; a TRAMP name must not reach the file-name handler's
        ;; existence checks (that is where the connection opens)
        (cl-letf (((symbol-function 'file-exists-p)
                   (lambda (file) (if (file-remote-p file) (error "touched %s" file) nil)))
                  ((symbol-function 'file-regular-p)
                   (lambda (file) (if (file-remote-p file) (error "touched %s" file) nil))))
          (should-not (efrit-markdown--image-file "/ssh:nobody@host.invalid:/x.png"))
          (should-not (efrit-markdown--image-file "/sudo::/etc/shadow")))))))

(ert-deftest test-agent-open-at-point-refuses-remote-and-non-regular-paths ()
  "`o' on a tool row whose path is a remote name on another host, or an
existing FIFO or device, does not touch or open it; a regular file
under the row still opens."
  (test-h--with-temp-dir root
    (test-h--in-agent-buffer
      (let ((default-directory root)
            (opened nil) (said nil)
            (regular (expand-file-name "notes.txt" root)))
        (with-temp-file regular (insert "x"))
        (cl-letf (((symbol-function 'find-file-other-window) (lambda (file) (push file opened)))
                  ((symbol-function 'message) (lambda (format &rest args) (push (apply #'format format args) said)))
                  ((symbol-function 'efrit-agent-toggle-expand) #'ignore))
          (cl-flet ((row-with-path (path)
                      (let ((input (make-hash-table :test 'equal)))
                        (puthash "path" path input)
                        (let ((id (efrit-agent-show-tool-start "read_file" input)))
                          (efrit-agent-show-tool-result id "denied" nil 0.0)
                          (goto-char (car (efrit-agent--find-tool-region id)))))))
            ;; a remote name: refused before any file-name handler runs
            (cl-letf (((symbol-function 'file-exists-p)
                       (lambda (file) (if (file-remote-p file) (error "touched %s" file) nil)))
                      ((symbol-function 'file-regular-p)
                       (lambda (file) (if (file-remote-p file) (error "touched %s" file) nil)))
                      ((symbol-function 'file-directory-p)
                       (lambda (file) (if (file-remote-p file) (error "touched %s" file) nil))))
              (row-with-path "/sudo::/etc/shadow")
              (efrit-agent-open-at-point)
              (should-not opened)
              (should (string-match-p "remote path outside" (car said))))
            ;; an existing FIFO or device: not opened
            (cl-letf (((symbol-function 'file-exists-p) (lambda (_file) t))
                      ((symbol-function 'file-regular-p) (lambda (_file) nil))
                      ((symbol-function 'file-directory-p) (lambda (_file) nil)))
              (row-with-path (expand-file-name "pipe" root))
              (efrit-agent-open-at-point)
              (should-not opened)
              (should (string-match-p "not a regular file" (car said))))
            ;; a regular file opens
            (row-with-path regular)
            (efrit-agent-open-at-point)
            (should (equal (list regular) opened))))))))

;;;; K4 + K9: the image cache is private, symlink-safe and pruned

(ert-deftest test-markdown-image-cache-is-private-and-never-writes-through-a-symlink ()
  "Decoded data: images land under the data directory, mode 0700/0600;
a symlink planted under the cache name is not written through."
  (test-h--with-temp-dir data
    (let* ((efrit-data-directory data)
           (efrit-markdown-image-cache-directory nil)
           (efrit-markdown--image-cache-pruned nil)
           (source (concat "data:image/png;base64," (base64-encode-string "hello" t)))
           (file (efrit-markdown--image-file source)))
      (should file)
      (should (file-in-directory-p file data))
      (should (= #o700 (logand #o777 (file-modes (file-name-directory file)))))
      (should (= #o600 (logand #o777 (file-modes file))))
      (should (equal "hello" (with-temp-buffer (insert-file-contents file) (buffer-string))))
      ;; a dangling link under the predictable name: refused, target untouched
      (let ((target (expand-file-name "victim" data)))
        (delete-file file)
        (make-symbolic-link target file)
        (should-not (efrit-markdown--image-file source))
        (should-not (file-exists-p target))))))

(ert-deftest test-markdown-image-cache-prunes-by-age-and-size ()
  "Files past the age limit go; then the oldest go until the rest fits."
  (test-h--with-temp-dir cache
    (let ((efrit-markdown-image-cache-max-age-days 30)
          (efrit-markdown-image-cache-max-megabytes 1)
          (now (current-time)))
      (cl-flet ((plant (name days-old kilobytes)
                  (let ((file (expand-file-name name cache)))
                    (with-temp-file file (insert (make-string (* 1024 kilobytes) ?x)))
                    (set-file-times file (time-subtract now (* days-old 86400)))
                    file)))
        (let ((stale (plant "url-stale.png" 40 1))
              (oldest (plant "url-old.png" 10 600))
              (middle (plant "url-mid.png" 5 600))
              (newest (plant "url-new.png" 1 600)))
          (efrit-markdown--prune-image-cache cache)
          (should-not (file-exists-p stale))
          (should-not (file-exists-p oldest))
          (should-not (file-exists-p middle))
          (should (file-exists-p newest)))))))

(ert-deftest test-markdown-image-fetch-caches-only-2xx-and-drops-undecodable-files ()
  "A 404 body is not cached under the image's name; a cached file Emacs
cannot decode is deleted so the URL is fetched again."
  (test-h--with-temp-dir cache
    (let* ((efrit-markdown-image-cache-directory cache)
           (efrit-markdown--image-cache-pruned t)
           (url "https://example.invalid/missing.png")
           (file (efrit-markdown--image-cache-file url))
           (status-code 404))
      (cl-letf (((symbol-function 'url-retrieve)
                 (lambda (_url callback &rest _)
                   (with-current-buffer (generate-new-buffer " *fake http*")
                     (insert "HTTP/1.1 " (number-to-string status-code) "\n\n<html>no</html>")
                     (setq-local url-http-response-status status-code)
                     (funcall callback nil))
                   nil)))
        (with-temp-buffer
          (insert "[alt]")
          (efrit-markdown--fetch-image url (current-buffer) (copy-marker 1) (copy-marker 6 t))
          (should-not (file-exists-p file))
          ;; 2xx: the body is cached (and then found undecodable: dropped)
          (setq status-code 200)
          (efrit-markdown--fetch-image url (current-buffer) (copy-marker 1) (copy-marker 6 t))
          (should-not (file-exists-p file))))
      ;; a stale undecodable cache file is removed when shown
      (with-temp-file file (insert "<html>cached error page</html>"))
      (with-temp-buffer
        (insert "[alt]")
        (efrit-markdown--show-image 1 6 file)
        (should-not (file-exists-p file))))))

;;;; K5: the typing cursor stays where it is

(ert-deftest test-agent-render-flush-keeps-point-in-the-input ()
  "A follower window that is the selected one, with point in the input,
is scrolled but its point is not moved to the end."
  (test-h--in-agent-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (goto-char (point-max))
    (insert "hello")
    (goto-char (- (point-max) 2))
    (setq efrit-agent--follow-windows (list (selected-window)))
    (efrit-agent--append-to-conversation "a line of output\n" nil)
    (efrit-agent--scroll-to-bottom)
    (should (efrit-agent--in-input-region-p))
    (should (= 2 (- (point-max) (point))))
    ;; point before the input is still brought to the end
    (goto-char (point-min))
    (setq efrit-agent--follow-windows (list (selected-window)))
    (efrit-agent--scroll-to-bottom)
    (should (= (point) (point-max)))))

;;;; K6: expand-all leaves closed folds alone

(ert-deftest test-agent-expand-all-skips-rows-under-a-closed-fold ()
  "C-c C-e on a transcript with a folded turn does not lift the fold's
tool bodies out from under it."
  (test-h--in-agent-buffer
    (let ((session (efrit-agent-repl-session))
          (efrit-agent-question-menu nil))
      (cl-letf (((symbol-function 'efrit-agent--auto-save-session) #'ignore))
        (efrit-agent--add-user-message "fix the spinner")
        (let ((id (efrit-agent-show-tool-start "read_file" nil)))
          (efrit-agent-show-tool-result id "ok\nmore" t 0.1))
        (efrit-agent-stream-content "The spinner is gone.")
        (efrit-agent-stream-end)
        (efrit-repl-session-set-status session 'idle)
        (efrit-agent--on-turn-complete session "end_turn")
        (let ((row (test-h--property-start 'efrit-type 'tool-call))
              (body (test-h--property-start 'efrit-tool-body t)))
          (should row)
          (should body)
          (should (eq 'efrit-turn-work (get-text-property row 'invisible)))
          (should (eq 'efrit-tool-body (get-text-property body 'invisible)))
          (efrit-agent-expand-all)
          (let ((row (test-h--property-start 'efrit-type 'tool-call))
                (body (test-h--property-start 'efrit-tool-body t)))
            ;; row still hidden, body still hidden, nothing marked expanded
            (should (eq 'efrit-turn-work (get-text-property row 'invisible)))
            (should (get-text-property body 'invisible))
            (should-not (get-text-property row 'efrit-tool-expanded))))))))

;;;; K7 + K8: status, spinner and failure reason move together

(ert-deftest test-svg-header-spinner-slot-never-reaches-an-attribute ()
  "The printed header SVG carries no `efrit-spinner' attribute: its value
was Lisp data holding the status word, printed unescaped."
  (test-h--in-agent-buffer
    (setq efrit-agent--status 'failed
          efrit-agent--start-time (current-time)
          efrit-agent--thinking-label "waiting"
          efrit-agent--failure-reason "HTTP 400 {\"type\":\"error\"} <bad>")
    (let* ((svg (efrit-agent-svg--build (efrit-agent-svg--model)))
           (xml (with-temp-buffer (svg-print svg) (buffer-string))))
      (should-not (string-match-p "efrit-spinner=" xml))
      ;; the error text is in a text node, encoded; the document parses
      (should (string-match-p "&lt;bad&gt;" xml))
      (should (with-temp-buffer
                (insert xml)
                (car (xml-parse-region (point-min) (point-max))))))))

(ert-deftest test-agent-set-status-stops-the-spinner-and-forgets-the-reason ()
  "A terminal status stops the spinner; a new turn clears the last reason."
  (test-h--in-agent-buffer
    (setq efrit-agent--thinking-label "waiting"
          efrit-agent--failure-reason "old error")
    (efrit-agent-set-status 'failed (current-buffer))
    (should-not efrit-agent--thinking-label)
    (should (equal "old error" efrit-agent--failure-reason))
    (efrit-agent-set-status 'working (current-buffer))
    (should-not efrit-agent--failure-reason)))

(ert-deftest test-agent-cancel-is-interrupted-and-scoped-to-the-session ()
  "C-c C-k ends as `interrupted' with no failure reason; with no REPL
session it cancels no stream and no side request of anyone."
  (test-h--in-agent-buffer
    (let ((stream-cancels nil) (http-cancels nil))
      (cl-letf (((symbol-function 'efrit-api-stream-cancel) (lambda (&optional st) (push st stream-cancels)))
                ((symbol-function 'efrit-http-cancel) (lambda (&optional request) (push request http-cancels)))
                ((symbol-function 'efrit-session-active) #'ignore))
        (setq efrit-agent--repl-session nil
              efrit-agent--status 'working
              efrit-agent--failure-reason "HTTP 400 from an earlier turn")
        (efrit-agent-cancel)
        (should (eq efrit-agent--status 'interrupted))
        (should-not efrit-agent--failure-reason)
        (should-not stream-cancels)
        (should-not http-cancels)))))

;;;; K10: the attention state of an efrit-do buffer

(ert-deftest test-agent-ring-attention-state-reads-the-buffer-status-without-a-session ()
  "A buffer without a REPL session reports `working' and `failed' from
`efrit-agent--status', not `idle'."
  (test-h--in-agent-buffer
    (setq efrit-agent--repl-session nil
          efrit-agent--waiting nil
          efrit-agent--unread nil)
    (setq efrit-agent--status 'working)
    (should (eq 'working (efrit-agent-attention-state (current-buffer))))
    (setq efrit-agent--status 'failed)
    (should (eq 'failed (efrit-agent-attention-state (current-buffer))))
    (setq efrit-agent--status 'complete)
    (should (eq 'idle (efrit-agent-attention-state (current-buffer))))))

;;;; K11: the header style is decided per frame

(ert-deftest test-svg-header-style-defaults-to-graphical-and-degrades-per-frame ()
  "The default is `graphical' whatever frame loaded efrit; a frame that
cannot show images gets the text header at render time."
  (should (eq 'graphical (eval (car (get 'efrit-agent-header-style 'standard-value)) t)))
  (test-h--in-agent-buffer
    (setq efrit-agent--status 'idle)
    (let ((efrit-agent-header-style 'graphical))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
        (should (stringp (efrit-agent-svg--header-1)))))))

;;;; K12: edits outside the stream keep the undo entry fresh

(ert-deftest test-agent-render-thinking-line-keeps-the-input-undo-entry-fresh ()
  "After the thinking line is inserted before the input, the one undo
entry still names the input region (C-/ used to hit read-only text)."
  (test-h--in-agent-buffer
    (buffer-enable-undo)
    (goto-char (point-max))
    (insert "abc")
    (efrit-agent--reset-undo-history)
    (efrit-agent--show-thinking "thinking")
    (should (equal (list (cons (marker-position efrit-agent--input-start) (point-max)))
                   buffer-undo-list))
    (efrit-agent--hide-thinking)
    (should (equal (list (cons (marker-position efrit-agent--input-start) (point-max)))
                   buffer-undo-list))))

;;;; M1: the prompt-queue wait does not spin on pending input

(ert-deftest test-events-prompt-wait-yields-instead-of-spinning-on-pending-input ()
  "With input pending, the wait for another session's prompt uses
`accept-process-output', never `sit-for' (which returns at once then)."
  (let ((efrit-prompt--owner "other-session")
        (efrit-prompt-queue-poll-seconds 0.01)
        (pending t))
    (cl-letf (((symbol-function 'input-pending-p) (lambda (&optional _) pending))
              ((symbol-function 'sit-for)
               (lambda (&rest _) (if pending (error "sit-for with input pending")
                                   (setq efrit-prompt--owner nil))))
              ((symbol-function 'accept-process-output)
               (lambda (&rest _) (setq efrit-prompt--owner nil) t))
              ((symbol-function 'efrit-publish) #'ignore))
      (efrit-prompt--wait-for-turn "me" "test")
      (should-not efrit-prompt--owner)
      ;; without input the quiet poll is still sit-for
      (setq efrit-prompt--owner "other-session" pending nil)
      (efrit-prompt--wait-for-turn "me" "test")
      (should-not efrit-prompt--owner))))

;;;; M2: an unparsable injection file is set aside

(ert-deftest test-progress-unparsable-inject-file-is-set-aside-and-not-pending ()
  "A file that does not parse, or whose message is not a string, is
renamed `.bad' and no longer counts as pending, so the drain loop ends."
  (test-h--with-temp-dir data
    (let ((efrit-data-directory data)
          (efrit-progress-enabled t)
          (efrit-progress--current-session "sess-1")
          (efrit-progress--inject-files-skipped nil))
      (cl-letf (((symbol-function 'efrit-publish) #'ignore))
        (efrit-progress--ensure-session-dir "sess-1")
        (let ((dir (efrit-progress--inject-dir "sess-1")))
          (with-temp-file (expand-file-name "001.json" dir) (insert "{not json"))
          (with-temp-file (expand-file-name "002.json" dir)
            (insert "{\"type\": \"guidance\", \"message\": 42}"))
          (with-temp-file (expand-file-name "003.json" dir)
            (insert "{\"type\": \"guidance\", \"message\": \"go on\"}"))
          (should (efrit-progress-has-pending-injection-p))
          (should-not (efrit-progress-check-inject-queue))
          (should (file-exists-p (expand-file-name "001.json.bad" dir)))
          (should-not (file-exists-p (expand-file-name "001.json" dir)))
          (should-not (efrit-progress-check-inject-queue))
          (should (file-exists-p (expand-file-name "002.json.bad" dir)))
          (should (equal "go on" (cdr (assoc "message" (efrit-progress-check-inject-queue)))))
          (should-not (efrit-progress-has-pending-injection-p)))))))

;;;; M4: progress.jsonl and its directories are private

(ert-deftest test-progress-file-and-directories-are-private ()
  "The session directory and the inject queue are 0700, progress.jsonl 0600."
  (test-h--with-temp-dir data
    (let ((efrit-data-directory data)
          (efrit-progress-enabled t)
          (efrit-progress--current-session nil)
          (efrit-progress--current-file nil))
      (cl-letf (((symbol-function 'efrit-publish) #'ignore))
        (efrit-progress-start-session "sess-2" "do a thing")
        (efrit-progress--emit-event 'tool-result '((result . "a token")))
        (let ((dir (efrit-progress--session-dir "sess-2")))
          (should (= #o700 (logand #o777 (file-modes dir))))
          (should (= #o700 (logand #o777 (file-modes (efrit-progress--inject-dir "sess-2")))))
          (should (= #o600 (logand #o777 (file-modes (efrit-progress--progress-file "sess-2"))))))))))

;;;; M5 + M13 + M14: the progress buffer registry

(ert-deftest test-progress-buffer-killed-by-the-user-is-forgotten ()
  "After C-x k the registry answers nil and an event is dropped, not an error."
  (let ((efrit-progress-buffers (make-hash-table :test 'equal)))
    (let ((buffer (efrit-progress-create-buffer "sess-3")))
      (kill-buffer buffer)
      (should-not (efrit-progress-get-buffer "sess-3"))
      (should (= 0 (hash-table-count efrit-progress-buffers)))
      (should (= 0 (efrit-progress-insert-event "sess-3" 'message '((:text . "late"))))))))

(ert-deftest test-progress-buffer-archiving-starts-a-fresh-buffer ()
  "When the size limit archives the buffer, the session keeps recording
in a new one."
  (let ((efrit-progress-buffers (make-hash-table :test 'equal))
        (efrit-progress-keep-archived-buffers t)
        (efrit-progress-scroll-to-bottom nil))
    (let* ((first (efrit-progress-create-buffer "sess-4"))
           ;; room for the banner and one short line, not for a long one
           (efrit-progress-max-buffer-size (+ (buffer-size first) 60)))
      (unwind-protect
          (progn
            (should (> (efrit-progress-insert-event
                        "sess-4" 'message (list (cons :text (make-string 200 ?o))))
                       0))
            (let ((second (efrit-progress-get-buffer "sess-4")))
              (should (buffer-live-p second))
              (should-not (eq first second))
              (should (buffer-live-p first))
              (should (> (efrit-progress-insert-event "sess-4" 'message '((:text . "two"))) 0))
              (should (string-match-p "two" (with-current-buffer (efrit-progress-get-buffer "sess-4")
                                               (buffer-string))))))
        (dolist (b (buffer-list))
          (when (string-prefix-p "*efrit-progress-" (buffer-name b))
            (kill-buffer b)))))))

(ert-deftest test-progress-buffer-is-read-only-for-the-user ()
  "A stray key in the progress window does not edit the record."
  (let ((efrit-progress-buffers (make-hash-table :test 'equal)))
    (let ((buffer (efrit-progress-create-buffer "sess-5")))
      (unwind-protect
          (with-current-buffer buffer
            (should-not inhibit-read-only)
            (should-error (progn (goto-char (point-max)) (insert "x"))
                          :type 'buffer-read-only))
        (kill-buffer buffer)))))

;;;; M6 + M10: the menu opener gives up and falls back

(ert-deftest test-sandbox-ui-menu-open-failures-are-counted-then-fall-back ()
  "A menu that fails to open is retried a bounded number of times, then
the wait is released and the echo-area prompt asks instead."
  (let ((efrit-sandbox-ui--request (test-h--request 'shell '(shell "git") "shell_exec" "git status"))
        (efrit-sandbox-ui--answer 'pending)
        (efrit-sandbox-ui--depth (recursion-depth))
        (efrit-sandbox-ui--open-attempts 0)
        (efrit-sandbox-ui-open-attempts 2)
        (scheduled nil) (exits 0))
    (cl-letf (((symbol-function 'efrit-sandbox-ask) (lambda () (interactive) (error "transient mismatch")))
              ((symbol-function 'run-at-time) (lambda (_time _repeat function &rest args) (push (cons function args) scheduled) nil))
              ((symbol-function 'exit-recursive-edit) (lambda () (cl-incf exits))))
      (efrit-sandbox-ui--open-menu "open")
      (should (= 1 efrit-sandbox-ui--open-attempts))
      (should (equal (car scheduled) (list #'efrit-sandbox-ui--open-menu "reopen")))
      (should (eq efrit-sandbox-ui--answer 'pending))
      (should (= 0 exits))
      (efrit-sandbox-ui--open-menu "reopen")
      (should (= 2 efrit-sandbox-ui--open-attempts))
      (should (eq efrit-sandbox-ui--answer 'menu-failed))
      (should (= 1 exits))
      ;; no third attempt was scheduled
      (should (= 1 (length scheduled)))))
  ;; the wait's caller then asks the plain way
  (let ((req (test-h--request 'shell '(shell "git") "shell_exec" "git status"))
        (asked nil))
    (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) nil))
              ((symbol-function 'recursive-edit) (lambda () (setq efrit-sandbox-ui--answer 'menu-failed)))
              ((symbol-function 'efrit-sandbox-ui--ask-in-echo-area) (lambda (r) (setq asked r) 'once))
              ((symbol-function 'efrit-prompt-register-answerer) #'ignore))
      (should (eq 'once (efrit-sandbox-ui--ask-with-menu req)))
      (should (eq asked req)))))

;;;; M7: e is greyed out for a cut form

(ert-deftest test-sandbox-ui-edit-is-refused-for-a-cut-form ()
  "A request whose detail ends in the cut note cannot be edited: the
suffix is inapt with the reason, and the command refuses without
opening the editor."
  (let* ((cut (concat "(progn (foo) (bar)" "\n… [812 more chars]"))
         (req (test-h--request 'elisp t "eval_sexp" cut))
         (efrit-sandbox-ui--request req)
         (efrit-sandbox-ui--answer 'pending)
         (efrit-sandbox-ui--depth nil)
         (edits nil) (chosen 'none))
    (should (efrit-sandbox-ui--editable-p))
    (should (efrit-sandbox-ui--open-detail-cut-p))
    (should (string-match-p "cut short" (efrit-sandbox-ui--edit-label)))
    (cl-letf (((symbol-function 'efrit-edit-in-buffer) (lambda (text &rest _) (push text edits) text))
              ((symbol-function 'efrit-sandbox-ui--choose) (lambda (answer) (setq chosen answer))))
      (efrit-sandbox-ui-edit-then-allow)
      (should-not edits)
      (should (null chosen)))
    ;; a whole form is still editable
    (let ((efrit-sandbox-ui--request (test-h--request 'elisp t "eval_sexp" "(foo)")))
      (should-not (efrit-sandbox-ui--open-detail-cut-p))
      (should-not (string-match-p "cut short" (efrit-sandbox-ui--edit-label))))))

;;;; M8: the outcome line names the widened target

(ert-deftest test-sandbox-ui-outcome-note-names-the-target-after-the-menu ()
  "After `a' widened the request to any shell command, the transcript
line says so instead of repeating the original command list."
  (let ((req (test-h--request 'shell '(shell "git" "sed") "shell_exec" "git status | sed q"))
        (notes nil)
        (efrit-prompt--owner nil))
    (cl-letf (((symbol-function 'efrit-sandbox-ui-use-menu-p) #'ignore)
              ((symbol-function 'efrit-sandbox-ui--ask-in-echo-area)
               (lambda (r) (setf (efrit-sandbox-request-target r) t) 'session))
              ((symbol-function 'efrit-sandbox-ui--note) (lambda (text &rest _) (push text notes)))
              ((symbol-function 'efrit-publish) #'ignore))
      (should (eq 'session (efrit-sandbox-ui-prompt req)))
      (should (string-match-p "granted for this session, run any shell command" (car notes)))
      (should-not (string-match-p "git, sed" (car notes))))))

;;;; M9: the grants listing does not take the keyboard from the menu

(ert-deftest test-sandbox-ui-grants-listing-leaves-the-selected-window ()
  "`l' shows the listing without selecting its window."
  (let ((before (selected-window))
        (other nil))
    (cl-letf (((symbol-function 'efrit-sandbox)
               (lambda (&rest _) (setq other (split-window)) (select-window other)))
              ((symbol-function 'efrit-sandbox-project-root) (lambda () default-directory)))
      (unwind-protect
          (progn
            (efrit-sandbox-ui-show-grants)
            (should (eq before (selected-window))))
        (when (window-live-p other) (delete-window other))))))

;;;; M16: the menu is redefined on every load

(ert-deftest test-sandbox-ui-menu-is-redefined-on-reload ()
  "A stale `efrit-sandbox-ask' is replaced when the file loads again."
  (skip-unless (featurep 'transient))
  (let ((file (locate-library "efrit-sandbox-ui"))
        (stale (lambda () (interactive) 'stale)))
    (should file)
    (fset 'efrit-sandbox-ask stale)
    (load file nil t)
    (should (get 'efrit-sandbox-ask 'transient--prefix))
    (should-not (eq stale (symbol-function 'efrit-sandbox-ask)))))

;;;; M17: a killed edit buffer is a refusal, not an error

(ert-deftest test-ui-helpers-edit-in-buffer-killed-buffer-signals-quit ()
  "C-x k on the editor, then C-M-c, is a quit (the sandbox treats it as no)."
  ;; `should-error' catches `error' conditions only; `quit' is not one
  (cl-letf (((symbol-function 'recursive-edit) (lambda () (kill-buffer (current-buffer))))
            ((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (set-buffer buffer))))
    (should (eq 'quit (condition-case err
                          (progn (efrit-edit-in-buffer "ls" "the shell command") 'returned)
                        (quit 'quit)
                        (error (car err)))))))

(ert-deftest test-sandbox-ui-edit-error-is-a-refusal-and-releases-the-wait ()
  "An error inside the editor refuses the request and still leaves the
menu's recursive edit."
  (let* ((req (test-h--request 'shell '(shell "ls") "shell_exec" "ls -l"))
         (efrit-sandbox-ui--request req)
         (efrit-sandbox-ui--answer 'pending)
         (efrit-sandbox-ui--depth nil)
         (chosen 'none) (released 0))
    (cl-letf (((symbol-function 'efrit-edit-in-buffer) (lambda (&rest _) (error "Selecting deleted buffer")))
              ((symbol-function 'efrit-sandbox-ui--choose) (lambda (answer) (setq chosen answer)))
              ((symbol-function 'efrit-sandbox-ui--exit-recursive-edit) (lambda () (cl-incf released))))
      (efrit-sandbox-ui-edit-then-allow)
      (should (null chosen))
      (should (= 1 released)))))

(provide 'test-adversarial-H)

;;; test-adversarial-H.el ends here
