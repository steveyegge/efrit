;;; test-crdt.el --- efrit-crdt: two replicas converge -*- lexical-binding: t; -*-

;;; Commentary:

;; Replicas are buffers in this Emacs; "the wire" is a list of ops.
;; `test-crdt--replicas' makes N of them with the same initial text,
;; each site's ops collected; `test-crdt--deliver' applies the pending
;; ops of every other site to a replica in one of the orders the host
;; would use (per source in order, sources interleaved).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'efrit-crdt)

(defvar test-crdt--outbox nil
  "Site → list of ops (newest first) produced by that site's replica.")

(defun test-crdt--replica (site text)
  "A replica buffer for SITE holding TEXT (idded by site 0's attach, then loaded)."
  (let ((buf (generate-new-buffer (format " *crdt-%d*" site))))
    (with-current-buffer buf
      (setq efrit-crdt-op-function
            (lambda (op) (push op (alist-get site test-crdt--outbox))))
      (if (= site 0)
          (progn (insert text) (efrit-crdt-attach 0))
        (efrit-crdt-attach-empty site)))
    buf))

(defun test-crdt--replicas (n text)
  "N replicas of TEXT: site 0 ids it, the others load its dump."
  (setq test-crdt--outbox nil)
  (let* ((first (test-crdt--replica 0 text))
         (runs (with-current-buffer first (efrit-crdt-dump)))
         (others (cl-loop for site from 1 below n
                          collect (let ((b (test-crdt--replica site text)))
                                    (with-current-buffer b (efrit-crdt-load runs))
                                    b))))
    (cons first others)))

(defun test-crdt--text (buf)
  (with-current-buffer buf (buffer-substring-no-properties (point-min) (point-max))))

(defvar test-crdt--delivered nil
  "(RECEIVER-SITE . SOURCE-SITE) → how many of SOURCE's ops RECEIVER has applied.")

(defun test-crdt--deliver (bufs &optional order)
  "Apply every op each replica has not yet seen from the others.
ORDER is a list of source sites, the order in which sources are drained
\(default ascending); within a source, ops go in production order."
  (dolist (buf bufs)
    (let ((me (buffer-local-value 'efrit-crdt-site buf)))
      (dolist (src (or order (mapcar (lambda (b) (buffer-local-value 'efrit-crdt-site b)) bufs)))
        (unless (= src me)
          (let* ((all (reverse (alist-get src test-crdt--outbox)))
                 (key (cons me src))
                 (seen (or (alist-get key test-crdt--delivered nil nil #'equal) 0)))
            (dolist (op (nthcdr seen all))
              (with-current-buffer buf (efrit-crdt-apply op)))
            (setf (alist-get key test-crdt--delivered nil nil #'equal) (length all))))))))

(defmacro test-crdt--with (vars n text &rest body)
  "Bind VARS to N replicas of TEXT around BODY, killing them after."
  (declare (indent 3))
  `(let* ((test-crdt--delivered nil)
          (bufs (test-crdt--replicas ,n ,text))
          ,@(cl-loop for v in vars for i from 0 collect `(,v (nth ,i bufs))))
     (unwind-protect (progn ,@body)
       (mapc #'kill-buffer bufs))))

(defun test-crdt--check-ids (buf)
  "Every character has an id and ids increase strictly left to right."
  (with-current-buffer buf
    (let ((prev nil))
      (dotimes (i (buffer-size))
        (let ((id (efrit-crdt-id-at (+ (point-min) i))))
          (should id)
          (when prev (should (efrit-crdt-id< prev id)))
          (setq prev id))))))

(ert-deftest test-crdt-ids-order-and-generation ()
  "Ids compare lexicographically with a prefix first; a generated id sits
strictly between its neighbours at any depth; the buffer ends are
nil."
  (should (efrit-crdt-id< [1 0 0] [2 0 0]))
  (should (efrit-crdt-id< [1 0] [1 0 0]))
  (should-not (efrit-crdt-id< [1 0 0] [1 0]))
  (should-not (efrit-crdt-id< [3 1 0] [3 1 0]))
  (dotimes (_ 200)
    (let* ((a (vector (random 60000) 1 0))
           (b (vector (+ (aref a 0) 2 (random 100)) 2 0))
           (m (efrit-crdt-generate-id a b 7)))
      (should (efrit-crdt-id< a m))
      (should (efrit-crdt-id< m b))
      (should (= 7 (efrit-crdt-id-site m)))
      (should (= 0 (efrit-crdt-id-offset m)))))
  ;; no room at the first level: a deeper id
  (let ((m (efrit-crdt-generate-id [5 1 0] [6 2 0] 3)))
    (should (efrit-crdt-id< [5 1 0] m))
    (should (efrit-crdt-id< m [6 2 0]))
    (should (> (length m) 3)))
  ;; the ends
  (let ((m (efrit-crdt-generate-id nil nil 1)))
    (should (= 3 (length m)))
    (should (efrit-crdt-id< m [65535 0 0])))
  (should (efrit-crdt-id< (efrit-crdt-generate-id nil [10 0 0] 1) [10 0 0]))
  (should (efrit-crdt-id< [10 0 0] (efrit-crdt-generate-id [10 0 0] nil 1))))

(ert-deftest test-crdt-typing-extends-one-block-and-converges ()
  "Characters typed in a row share one block (one op per insert
command, consecutive offsets); the other replica gets the same text;
a delete in the middle splits the block and both sides agree."
  (test-crdt--with (a b) 2 "hello world"
    (test-crdt--check-ids a) (test-crdt--check-ids b)
    (should (equal "hello world" (test-crdt--text b)))
    (with-current-buffer a (goto-char (point-max)) (insert "!") (insert "?"))
    ;; the two inserts extended the initial block: same base, offsets 11 and 12
    (let ((ops (reverse (alist-get 0 test-crdt--outbox))))
      (should (= 2 (length ops)))
      (should (equal (efrit-crdt-id-base (cdr (assoc "id" (nth 0 ops))))
                     (efrit-crdt-id-base (cdr (assoc "id" (nth 1 ops))))))
      (should (= 11 (efrit-crdt-id-offset (cdr (assoc "id" (nth 0 ops))))))
      (should (= 12 (efrit-crdt-id-offset (cdr (assoc "id" (nth 1 ops)))))))
    (test-crdt--deliver (list a b))
    (should (equal "hello world!?" (test-crdt--text b)))
    ;; one block still on both sides
    (should (= 1 (length (with-current-buffer b (efrit-crdt-dump)))))
    ;; delete " wor" in the middle on b
    (with-current-buffer b (delete-region 6 10))
    (should (equal "hellold!?" (test-crdt--text b)))
    (test-crdt--deliver (list a b))
    (should (equal "hellold!?" (test-crdt--text a)))
    (test-crdt--check-ids a) (test-crdt--check-ids b)
    ;; typing at the end of the closed left part makes a new block, not an extension
    (with-current-buffer a (goto-char 6) (insert "X"))
    (test-crdt--deliver (list a b))
    (should (equal "helloXld!?" (test-crdt--text b)))
    (should (equal (with-current-buffer a (efrit-crdt-dump)) (with-current-buffer b (efrit-crdt-dump))))))

(ert-deftest test-crdt-concurrent-inserts-at-one-spot-converge-in-any-order ()
  "Both sides insert at the same place before seeing each other; after the
exchange, in either delivery order, the texts are equal and the
relative order is by id, so deterministic."
  (dolist (order '((0 1) (1 0)))
    (test-crdt--with (a b) 2 "ab"
      (with-current-buffer a (goto-char 2) (insert "AAA"))
      (with-current-buffer b (goto-char 2) (insert "BB"))
      (test-crdt--deliver (list a b) order)
      (should (equal (test-crdt--text a) (test-crdt--text b)))
      (should (member (test-crdt--text a) '("aAAABBb" "aBBAAAb")))
      (test-crdt--check-ids a) (test-crdt--check-ids b)
      (should (equal (with-current-buffer a (efrit-crdt-dump)) (with-current-buffer b (efrit-crdt-dump)))))))

(ert-deftest test-crdt-delete-of-unknown-id-is-a-no-op-and-duplicates-are-stale ()
  "A delete naming ids this replica never had removes nothing (never a
neighbour); a delete of ids already deleted is stale; an insert seen
twice is stale."
  (test-crdt--with (a b) 2 "abcdef"
    (with-current-buffer b
      (should (eq 'stale (efrit-crdt-apply `(("op" . "delete") ("ids" . [[[9 9 0] 3]]) ("hint" . 2)))))
      (should (equal "abcdef" (test-crdt--text b))))
    (with-current-buffer a (delete-region 2 4))
    (let ((op (car (alist-get 0 test-crdt--outbox))))
      (with-current-buffer b
        (should (eq 'applied (efrit-crdt-apply op)))
        (should (equal "adef" (test-crdt--text b)))
        (should (eq 'stale (efrit-crdt-apply op)))
        (should (equal "adef" (test-crdt--text b)))))
    (with-current-buffer a (goto-char (point-max)) (insert "Z"))
    (let ((op (car (alist-get 0 test-crdt--outbox))))
      (with-current-buffer b
        (should (eq 'applied (efrit-crdt-apply op)))
        (should (eq 'stale (efrit-crdt-apply op)))
        (should (equal "adefZ" (test-crdt--text b)))))))

(ert-deftest test-crdt-remote-edits-stay-out-of-undo-and-shift-it ()
  "The user's own insert is undoable after a remote insert before it and
a remote delete before it; the remote text is not undone."
  (test-crdt--with (a b) 2 "0123456789"
    (with-current-buffer b
      (buffer-enable-undo)
      (setq buffer-undo-list nil)
      (goto-char 6) (insert "ME")           ; "01234ME56789"
      (undo-boundary))
    ;; a inserts before b's text and deletes before it; b applies both
    (with-current-buffer a (goto-char 2) (insert "RR"))        ; "0RR123456789"
    (with-current-buffer a (delete-region 1 2))                 ; "RR123456789"
    (test-crdt--deliver (list a b))
    (should (equal "RR1234ME56789" (test-crdt--text b)))
    (with-current-buffer b
      ;; the entry was shifted with the remote text: (6 . 8) → (7 . 9)
      (should (equal '(7 . 9) (car (delq nil (copy-sequence buffer-undo-list)))))
      ;; undo one change group (as `undo' does: past the leading boundary)
      (primitive-undo 1 (delq nil (copy-sequence buffer-undo-list)))
      (should (equal "RR123456789" (test-crdt--text b))))
    ;; and a's side converges with b's undo (a plain local delete there)
    (test-crdt--deliver (list a b))
    (should (equal "RR123456789" (test-crdt--text a)))))

(ert-deftest test-crdt-random-concurrent-edits-converge ()
  "Three replicas, 60 rounds of random local inserts and deletes each
with ops exchanged every few rounds in a rotating order: same text,
same runs, ids monotone, everywhere."
  (let ((random-state (random "efrit-crdt-fixed-seed")))
    (ignore random-state)
    (test-crdt--with (a b c) 3 "The quick brown fox jumps over the lazy dog"
      (dotimes (round 60)
        (dolist (buf (list a b c))
          (with-current-buffer buf
            (let ((size (buffer-size)))
              (if (and (> size 4) (< (random 10) 4))
                  (let* ((start (+ (point-min) (random size)))
                         (end (min (point-max) (+ start 1 (random 5)))))
                    (delete-region start end))
                (goto-char (+ (point-min) (random (1+ size))))
                (insert (make-string (1+ (random 4)) (+ ?a (random 26))))))))
        (when (zerop (mod round 3))
          (test-crdt--deliver (list a b c) (nth (mod (/ round 3) 3) '((0 1 2) (2 1 0) (1 2 0))))))
      (test-crdt--deliver (list a b c))
      (should (equal (test-crdt--text a) (test-crdt--text b)))
      (should (equal (test-crdt--text b) (test-crdt--text c)))
      (should (equal (with-current-buffer a (efrit-crdt-digest)) (with-current-buffer c (efrit-crdt-digest))))
      (test-crdt--check-ids a) (test-crdt--check-ids b) (test-crdt--check-ids c)
      (should (equal (with-current-buffer a (efrit-crdt-dump)) (with-current-buffer b (efrit-crdt-dump))))
      (should (equal (with-current-buffer b (efrit-crdt-dump)) (with-current-buffer c (efrit-crdt-dump)))))))

(ert-deftest test-crdt-dump-load-roundtrip-and-json ()
  "A dump loads into an equal replica; the dump survives JSON (ids are
vectors of numbers, text strings, open a boolean)."
  (test-crdt--with (a b) 2 "alpha\nbeta\n"
    (with-current-buffer a (goto-char 3) (insert "XY") (goto-char (point-max)) (delete-char -1))
    (let* ((runs (with-current-buffer a (efrit-crdt-dump)))
           (json (json-serialize runs))
           (back (json-parse-string json :object-type 'alist :array-type 'array :false-object :false)))
      (with-current-buffer b (efrit-crdt-load back))
      (should (equal (test-crdt--text a) (test-crdt--text b)))
      (should (equal runs (with-current-buffer b (efrit-crdt-dump))))
      (test-crdt--check-ids b)
      ;; and b keeps editing on top of the loaded ids
      (with-current-buffer b (goto-char (point-max)) (insert "tail"))
      (test-crdt--deliver (list a b))
      (should (equal (test-crdt--text a) (test-crdt--text b))))))

(ert-deftest test-crdt-silent-edit-is-caught-by-the-digest-and-the-next-change ()
  "Text changed under `with-silent-modifications' is not seen by the hooks:
the digests differ, and a later ordinary change over that text yields
a desync op rather than a wrong delete."
  (test-crdt--with (a b) 2 "abcdef"
    (with-current-buffer a
      (with-silent-modifications (goto-char 3) (insert "!!")))
    (should-not (equal (with-current-buffer a (efrit-crdt-digest)) (with-current-buffer b (efrit-crdt-digest))))
    ;; deleting over the un-idded text: the hooks cannot describe it
    (with-current-buffer a (delete-region 2 6))
    (should (equal "desync" (cdr (assoc "op" (car (alist-get 0 test-crdt--outbox))))))))

(ert-deftest test-crdt-detach-removes-ids-and-hooks ()
  (test-crdt--with (a) 1 "text"
    (with-current-buffer a
      (efrit-crdt-detach)
      (should-not efrit-crdt-site)
      (should-not (efrit-crdt-id-at 1))
      (insert "more")
      (should-not (alist-get 0 test-crdt--outbox)))))

(provide 'test-crdt)
;;; test-crdt.el ends here
