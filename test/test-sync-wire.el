;;; test-sync-wire.el --- efrit-sync frames and event serialization -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'efrit-sync-wire)

(defun test-sw--inbox ()
  (let ((b (generate-new-buffer " *sw inbox*")))
    (with-current-buffer b (set-buffer-multibyte nil))
    b))

(ert-deftest test-sync-wire-frames-round-trip-and-split ()
  "A frame encodes to length + JSON and feeds back as the same object;
frames may arrive split across feeds or several per feed; a partial
tail waits.  Non-ASCII survives.  Values keep their JSON kinds."
  (let* ((inbox (test-sw--inbox))
         (f1 (efrit-sync-wire-encode (efrit-sync-wire-frame "hello" "protocol" 1 "device" "ab:cd" "name" "münchen ⇄")))
         (f2 (efrit-sync-wire-encode (efrit-sync-wire-frame "event" "ev" "note" "text" "hi" "flag" t "none" :null
                                                            "items" ["a" 2] "obj" '((k . "v"))))))
    (unwind-protect
        (progn
          ;; unibyte, length prefix is big-endian
          (should-not (multibyte-string-p f1))
          (should (= (- (length f1) 4) (logior (ash (aref f1 0) 24) (ash (aref f1 1) 16) (ash (aref f1 2) 8) (aref f1 3))))
          ;; split: first 3 bytes, then the rest of f1 plus half of f2, then the rest
          (should (null (efrit-sync-wire-feed inbox (substring f1 0 3))))
          (let* ((half (/ (length f2) 2))
                 (got (efrit-sync-wire-feed inbox (concat (substring f1 3) (substring f2 0 half)))))
            (should (= 1 (length got)))
            (should (equal "hello" (efrit-sync-wire-type (car got))))
            (should (equal "münchen ⇄" (efrit-sync-wire-get (car got) "name")))
            (should (equal 1 (efrit-sync-wire-get (car got) "protocol")))
            (let ((rest (efrit-sync-wire-feed inbox (substring f2 half))))
              (should (= 1 (length rest)))
              (let ((e (car rest)))
                (should (equal "event" (efrit-sync-wire-type e)))
                (should (eq t (efrit-sync-wire-get e "flag")))
                (should (eq :null (efrit-sync-wire-get e "none")))
                (should (equal ["a" 2] (efrit-sync-wire-get e "items")))
                (should (equal "v" (alist-get 'k (efrit-sync-wire-get e "obj")))))))
          ;; two in one feed
          (should (= 2 (length (efrit-sync-wire-feed inbox (concat f1 f2)))))
          (with-current-buffer inbox (should (= 0 (buffer-size)))))
      (kill-buffer inbox))))

(ert-deftest test-sync-wire-refuses-oversize-and-bad-json ()
  "A length over the cap signals before any bytes are buffered further;
JSON that does not parse signals; no `read' is ever involved."
  (let ((inbox (test-sw--inbox)))
    (unwind-protect
        (progn
          (let ((efrit-sync-max-frame-bytes 16))
            (should-error (efrit-sync-wire-encode (efrit-sync-wire-frame "x" "pad" (make-string 40 ?a)))
                          :type 'efrit-sync-protocol-error)
            ;; a forged header claiming 1 GiB
            (should-error (efrit-sync-wire-feed inbox (unibyte-string 64 0 0 0 ?x))
                          :type 'efrit-sync-protocol-error))
          (with-current-buffer inbox (erase-buffer))
          ;; valid length, invalid JSON (looks like Lisp: must not be read)
          (let* ((text "(progn (delete-file \"x\"))")
                 (n (length text)))
            (should-error (efrit-sync-wire-feed inbox (concat (unibyte-string 0 0 0 n) text))
                          :type 'efrit-sync-protocol-error)))
      (kill-buffer inbox))))

(ert-deftest test-sync-wire-events-are-allowlisted ()
  "Only listed fields leave; unknown fields, markers, closures and faces
with properties are dropped or flattened; text-delta is not an event
on the wire; the inverse gives the renderers what they compare with."
  (let* ((m (with-temp-buffer (insert "abc") (point-marker)))
         (ev `((:type . tool-result) (:session-id . "repl-1") (:time . ,(current-time))
               (:tool . "read_file") (:tool-id . "t1") (:result . ,(propertize "ok" 'face 'bold))
               (:success . t) (:elapsed . 0.25)
               (:secret . "never") (:marker . ,m) (:fn . ,(lambda () 1))))
         (json (efrit-sync-event-json ev)))
    (should (equal "event" (alist-get 't json)))
    (should (equal "tool-result" (alist-get 'ev json)))
    (should (equal "repl-1" (alist-get 'session json)))
    (should (numberp (alist-get 'time json)))
    (should (equal "ok" (alist-get 'result json)))
    (should-not (text-properties-at 0 (alist-get 'result json)))
    (should (eq t (alist-get 'success json)))
    (should (= 0.25 (alist-get 'elapsed json)))
    (should-not (assq 'secret json))
    (should-not (assq 'marker json))
    (should-not (assq 'fn json))
    ;; it serializes: this is what goes on the wire
    (should (stringp (json-serialize json)))
    ;; text-delta: local only
    (should-not (efrit-sync-event-json '((:type . text-delta) (:session-id . "s") (:text . "x"))))
    ;; the review prompt (code) never leaves
    (should-not (assq 'prompt (efrit-sync-event-json '((:type . review-verdict) (:session-id . "s")
                                                        (:verdict . approved) (:reason . "fine") (:prompt . "SECRET")))))
    ;; symbols become strings and come back as symbols where it matters
    (let* ((note (efrit-sync-event-json '((:type . note) (:session-id . "s") (:kind . sandbox)
                                          (:face . warning) (:text . "⛨ ok") (:replaces . sb-1))))
           (back (efrit-sync-event-from-json
                  ;; through real JSON, as a peer would see it
                  (json-parse-string (json-serialize note) :object-type 'alist :array-type 'array
                                     :null-object :null :false-object :false))))
      (should (equal "sandbox" (alist-get 'kind note)))
      (should (eq 'note (alist-get :type back)))
      (should (eq 'sandbox (alist-get :kind back)))
      (should (eq 'warning (alist-get :face back)))
      (should (equal "⛨ ok" (alist-get :text back)))
      (should (equal "s" (alist-get :session-id back)))
      (should (eq t (alist-get :remote back)))
      (should (listp (alist-get :time back))))
    ;; options arrays come back as lists; a question renders from them
    (let* ((q (efrit-sync-event-json '((:type . question) (:session-id . "s") (:question . "which?")
                                       (:options . ("a" "b")) (:kind . review))))
           (back (efrit-sync-event-from-json
                  (json-parse-string (json-serialize q) :object-type 'alist :array-type 'array
                                     :null-object :null :false-object :false))))
      (should (equal '("a" "b") (alist-get :options back)))
      (should (eq 'review (alist-get :kind back))))
    ;; an unknown event type from the wire is nil (skipped by the caller)
    (should-not (efrit-sync-event-from-json '((t . "event") (ev . "launch-missiles") (session . "s"))))))

(provide 'test-sync-wire)
;;; test-sync-wire.el ends here
