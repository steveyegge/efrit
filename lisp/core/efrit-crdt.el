;;; efrit-crdt.el --- A text CRDT for Emacs buffers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.31.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, comm

;;; Commentary:

;; Two Emacsen editing one buffer at once need an order of characters
;; that does not depend on who typed first: every character gets a
;; position id that sorts between its neighbours' and never changes,
;; so an insert or a delete names ids, not offsets, and applies the
;; same way everywhere (Logoot, with LogootSplit's blocks, the model
;; crdt.el uses).  This file is the data structure and the two
;; directions through it; it knows nothing about links or peers.
;;
;; An id is a vector of 16-bit words `[d1 s1 d2 s2 ... OFF]': digits
;; interleaved with site numbers, the last word an offset.  Ids
;; compare lexicographically, a prefix first.  Characters typed in a
;; row by one site share a *block*: one base (all words but the
;; offset) with consecutive offsets, kept as one text property value
;; (`efrit-crdt-id', an `efrit-crdt-block') over the run, so a
;; thousand typed characters are one id and one op.  A block that was
;; split or shortened is closed: nothing extends it again, so an
;; offset is never reused once a peer may have seen it deleted.
;;
;; Local edits are captured in the change hooks: `before-change'
;; records the ids about to go, `after-change' assigns ids to what
;; came and hands ops to `efrit-crdt-op-function'.  Remote ops are
;; applied with `efrit-crdt-apply': an insert goes where its id sorts
;; (duplicates are stale), a delete removes only characters whose ids
;; match (an unknown id is skipped, never a neighbour).  Remote edits
;; stay out of `buffer-undo-list'; the list's positions are shifted
;; instead, so `C-/' undoes your own typing only.
;;
;; Ops must arrive in order from one source, and a delete after the
;; insert it names; a host that sequences every peer's ops gives that.
;; Edits made with modification hooks inhibited are not seen; the
;; digest (`efrit-crdt-digest') lets the owner notice and re-sync.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst efrit-crdt-word-max 65536
  "One more than the largest word in an id: digits, sites and offsets are 16-bit.")

(defconst efrit-crdt-block-max 60000
  "Longest run of consecutive offsets one block holds; longer inserts are several blocks.")

(define-error 'efrit-crdt-desync "efrit-crdt: the replica diverged; a re-sync is needed")

;;;; Ids

(defun efrit-crdt--word (id i default)
  "Word I of ID (a vector), or DEFAULT past its end."
  (if (< i (length id)) (aref id i) default))

(defun efrit-crdt-id< (a b)
  "Non-nil when id A sorts before id B: lexicographic, a prefix first."
  (let ((i 0) (la (length a)) (lb (length b)) (done nil) (result nil))
    (while (not done)
      (cond ((and (>= i la) (>= i lb)) (setq done t result nil))
            ((>= i la) (setq done t result t))
            ((>= i lb) (setq done t result nil))
            ((< (aref a i) (aref b i)) (setq done t result t))
            ((> (aref a i) (aref b i)) (setq done t result nil))
            (t (cl-incf i))))
    result))

(defun efrit-crdt-id-base (id)
  "ID without its offset word."
  (substring id 0 -1))

(defun efrit-crdt-id-offset (id)
  (aref id (1- (length id))))

(defun efrit-crdt-id-site (id)
  "The site word of ID: the one before the offset."
  (aref id (- (length id) 2)))

(defun efrit-crdt-make-id (base offset)
  (vconcat base (vector offset)))

(defun efrit-crdt-generate-id (low high site)
  "A fresh id for SITE strictly between ids LOW and HIGH.
LOW nil is the start of the buffer, HIGH nil its end.  Walks the two
ids word by word while there is no room between them, copying LOW's
word; at the first gap picks a word inside it at random, then SITE
and an offset of 0.  LOW pads with 0 and HIGH with `efrit-crdt-word-max'
past their ends, so a gap always comes."
  (let ((prefix nil) (i 0) (l 0) (h 0) (done nil))
    (while (not done)
      (setq l (if low (efrit-crdt--word low i 0) 0)
            h (if high (efrit-crdt--word high i efrit-crdt-word-max) efrit-crdt-word-max))
      (if (< (- h l) 2)
          (progn (push l prefix) (cl-incf i))
        (setq done t)))
    (vconcat (nreverse prefix) (vector (+ l 1 (random (- h l 1))) site 0))))

;;;; Blocks in the buffer

(cl-defstruct (efrit-crdt-block (:constructor efrit-crdt-block--make))
  "One run of consecutive offsets: the text property value over the run."
  base            ; id words without the offset
  start           ; offset of the run's first character
  (open t))       ; may the run grow at its end?  nil once split or shortened

(defvar-local efrit-crdt-site nil
  "This replica's site number in the buffer, or nil when not attached.")

(defvar-local efrit-crdt-op-function nil
  "Called with each op a local edit produced: an alist with string keys.")

(defvar-local efrit-crdt--pending nil
  "What `before-change' saw of the text about to be deleted, for `after-change'.")

(defvar-local efrit-crdt--applying nil
  "Non-nil while a remote op is applied: the change hooks stand down.")

;; A major-mode change (`M-x text-mode', `revert-buffer') runs
;; `kill-all-local-variables': the ids in the text survive it, so the
;; replica's site, op function and hooks must too, or the buffer goes
;; on looking shared while nothing it types is sent.
(dolist (v '(efrit-crdt-site efrit-crdt-op-function efrit-crdt--pending))
  (put v 'permanent-local t))

(defun efrit-crdt--block-at (pos)
  "The block of the character at POS, or nil."
  (get-text-property pos 'efrit-crdt-id))

;; The limits are the whole buffer, not the accessible part: a run
;; that crosses a narrowing boundary is still one run.

(defun efrit-crdt--run-start (pos)
  "Where the run of the character at POS starts."
  (or (previous-single-property-change (1+ pos) 'efrit-crdt-id nil 1) 1))

(defun efrit-crdt--run-end (pos)
  "One past the run of the character at POS."
  (let ((end (1+ (buffer-size))))
    (or (next-single-property-change pos 'efrit-crdt-id nil end) end)))

(defun efrit-crdt--offset-at (pos)
  "The offset of the character at POS within its block."
  (let ((block (efrit-crdt--block-at pos)))
    (+ (efrit-crdt-block-start block) (- pos (efrit-crdt--run-start pos)))))

(defun efrit-crdt-id-at (pos)
  "The id of the character at POS, or nil when it has none (the buffer end)."
  (when-let* ((block (and (< pos (point-max)) (efrit-crdt--block-at pos))))
    (efrit-crdt-make-id (efrit-crdt-block-base block) (efrit-crdt--offset-at pos))))

(defun efrit-crdt--set-block (start end block)
  "Make [START, END) one run of BLOCK, without touching undo or modified state."
  (with-silent-modifications
    (put-text-property start end 'efrit-crdt-id block)))

(defun efrit-crdt--split-run (pos left-block left-offset)
  "If the run at POS continues LEFT-BLOCK (whose last character before the
gap has LEFT-OFFSET), give it a block of its own starting at LEFT-OFFSET+1.
The tail keeps the block's openness; LEFT-BLOCK is closed, its end is a
hole now.  Returns non-nil when a split happened.  The characters
between LEFT-BLOCK's last and POS may be new text without ids yet."
  (when (and left-block (< pos (point-max)) (eq (efrit-crdt--block-at pos) left-block))
    (let ((new (efrit-crdt-block--make :base (efrit-crdt-block-base left-block)
                                       :start (1+ left-offset)
                                       :open (efrit-crdt-block-open left-block))))
      (efrit-crdt--set-block pos (efrit-crdt--run-end pos) new)
      (setf (efrit-crdt-block-open left-block) nil)
      t)))

;;;; Where an id lives

(defun efrit-crdt-position-of (id &optional hint)
  "The position of ID in the buffer: (POS . EXACT).
EXACT non-nil means the character at POS has ID; otherwise POS is
where a character with ID would go.  HINT is a position to start the
walk from (the sender's), any position is fine."
  (save-restriction
    (widen)
    (if (= (point-min) (point-max))
        (cons (point-min) nil)
      (let* ((pos (min (max (or hint (point-min)) (point-min)) (1- (point-max))))
             (run-start (efrit-crdt--run-start pos))
             (done nil) (result nil))
        (while (not done)
          (let* ((block (efrit-crdt--block-at run-start))
                 (run-end (efrit-crdt--run-end run-start))
                 (base (efrit-crdt-block-base block))
                 (start (efrit-crdt-block-start block))
                 (len (- run-end run-start))
                 (first (efrit-crdt-make-id base start))
                 (next-first (and (< run-end (point-max)) (efrit-crdt-id-at run-end))))
            (cond
             ((efrit-crdt-id< id first)
              (if (= run-start (point-min))
                  (setq done t result (cons (point-min) nil))
                (setq run-start (efrit-crdt--run-start (1- run-start)))))
             ((and next-first (not (efrit-crdt-id< id next-first)))
              (setq run-start run-end))
             (t
              ;; first <= id < next-first: inside this run's span
              (let ((nb (length base)))
                (setq done t
                      result
                      (if (and (> (length id) nb)
                               (cl-every #'= base (substring id 0 nb)))
                          (let ((k (aref id nb)))
                            (cond
                             ;; the same base, an offset in the run: the character itself
                             ((and (= (length id) (1+ nb)) (< k (+ start len)))
                              (cons (+ run-start (- k start)) t))
                             ;; a longer id below char k+1: between characters k and k+1
                             ((and (> (length id) (1+ nb)) (< k (+ start len)))
                              (cons (+ run-start (- k start) 1) nil))
                             (t (cons run-end nil))))
                        (cons run-end nil))))))))
        result))))

;;;; Local edits

(defun efrit-crdt--runs (start end)
  "The id runs of [START, END) as a list of (ID LEN BLOCK), ID the run's first id."
  (let ((pos start) (out nil))
    (while (< pos end)
      (let* ((block (efrit-crdt--block-at pos))
             (run-end (min end (efrit-crdt--run-end pos))))
        (unless block (signal 'efrit-crdt-desync (list "text without an id" pos)))
        (push (list (efrit-crdt-make-id (efrit-crdt-block-base block) (efrit-crdt--offset-at pos))
                    (- run-end pos) block)
              out)
        (setq pos run-end)))
    (nreverse out)))

;; A change hook that signals is removed from the hook by Emacs, and
;; the replica would drift in silence from then on: every error in
;; these two becomes a `desync' op instead, which the owner answers
;; with a re-sync.

;; Both hooks widen: a narrowed buffer (`C-x n s', `narrow-to-defun')
;; must not cut a run at the restriction, or the ids of the first run
;; inside it come out wrong and peers delete other text.

(defun efrit-crdt--before-change (beg end)
  (unless (or efrit-crdt--applying (not efrit-crdt-site))
    (save-restriction
      (widen)
      (setq efrit-crdt--pending
            (when (> end beg)
              (condition-case err
                  (list beg end (efrit-crdt--runs beg end))
                (error (list beg end nil (error-message-string err)))))))))

(defun efrit-crdt--after-change (beg end old-len)
  (unless (or efrit-crdt--applying (not efrit-crdt-site))
    (let ((pending efrit-crdt--pending)
          (ops nil))
      (setq efrit-crdt--pending nil)
      (condition-case err
          (save-restriction
            (widen)
            (when (> old-len 0)
              (let ((runs (efrit-crdt--pending-runs pending beg old-len)))
                (if runs
                    (push (efrit-crdt--local-delete beg runs) ops)
                  (signal 'efrit-crdt-desync
                          (list (or (nth 3 pending) "a change the hooks did not see whole"))))))
            (when (> end beg)
              (setq ops (append (reverse (efrit-crdt--local-insert beg end)) ops)))
            (when efrit-crdt-op-function
              (dolist (op (nreverse ops))
                (funcall efrit-crdt-op-function op))))
        (error (efrit-crdt--desync (error-message-string err)))))))
(put 'efrit-crdt--before-change 'permanent-local-hook t)
(put 'efrit-crdt--after-change 'permanent-local-hook t)

(defun efrit-crdt--pending-runs (pending beg old-len)
  "The id runs of the OLD-LEN characters that went at BEG, from PENDING.
`before-change' may have been told a larger region than what changed:
the recorded runs are cut to the span the change reports.  Nil when
PENDING does not cover it."
  (when (and pending (nth 2 pending)
             (<= (nth 0 pending) beg)
             (<= (+ beg old-len) (nth 1 pending)))
    (let ((skip (- beg (nth 0 pending))) (take old-len) (out nil))
      (dolist (run (nth 2 pending))
        (let* ((id (nth 0 run)) (len (nth 1 run)) (block (nth 2 run))
               (drop (min skip len)))
          (setq skip (- skip drop))
          (when (and (> take 0) (> (- len drop) 0))
            (let ((n (min take (- len drop))))
              (push (list (efrit-crdt-make-id (efrit-crdt-id-base id) (+ (efrit-crdt-id-offset id) drop))
                          n block)
                    out)
              (setq take (- take n))))))
      (nreverse out))))

(defun efrit-crdt--desync (why)
  "Tell the owner the replica needs a re-sync: the op function gets a `desync' op."
  (when efrit-crdt-op-function
    (funcall efrit-crdt-op-function (list (cons "op" "desync") (cons "why" why)))))

;; When may a block still grow at its end?  Only while every offset
;; it ever had is still there in one run: a deleted tail or a hole in
;; the middle closes it, on every replica alike, so no side extends a
;; block another side has cut.  A deleted head leaves the tail as the
;; block's end, so the tail keeps the flag.

(defun efrit-crdt--local-delete (beg runs)
  "Fix the blocks around BEG after RUNS (the deleted id runs) went; the delete op."
  (let* ((first-block (nth 2 (car runs)))
         (last (car (last runs)))
         (last-block (nth 2 last))
         (last-offset (+ (efrit-crdt-id-offset (car last)) (nth 1 last) -1))
         (left (and (> beg (point-min)) (efrit-crdt--block-at (1- beg))))
         (right (and (< beg (point-max)) (efrit-crdt--block-at beg))))
    (cond
     ;; the middle of one run went: the right part is a run of its own,
     ;; the left part is closed
     ((and left right (eq left right) (eq left first-block))
      (let ((new (efrit-crdt-block--make :base (efrit-crdt-block-base right)
                                         :start (1+ last-offset) :open (efrit-crdt-block-open right))))
        (efrit-crdt--set-block beg (efrit-crdt--run-end beg) new)
        (setf (efrit-crdt-block-open left) nil)))
     (t
      ;; the tail of the left block went: closed
      (when (and left (eq left first-block))
        (setf (efrit-crdt-block-open left) nil))
      ;; the head of the right block went: its run starts later now
      (when (and right (eq right last-block))
        (setf (efrit-crdt-block-start right) (1+ last-offset)))))
    (list (cons "op" "delete")
          (cons "ids" (vconcat (mapcar (lambda (r) (vector (car r) (nth 1 r))) runs)))
          (cons "hint" beg))))

(defun efrit-crdt--local-insert (beg end)
  "Give the new text in [BEG, END) ids; the insert ops (one per block)."
  (let* ((left (and (> beg (point-min)) (efrit-crdt--block-at (1- beg))))
         (left-id (and left (efrit-crdt-id-at (1- beg))))
         (right-id nil)
         (ops nil))
    ;; the new text landed inside a block: the part after it is its own
    ;; run (and the block is closed, so the new text never extends it)
    (when left
      (efrit-crdt--split-run end left (efrit-crdt-id-offset left-id)))
    (setq right-id (and (< end (point-max)) (efrit-crdt-id-at end)))
    (let ((pos beg))
      (while (< pos end)
        (let* ((len (min (- end pos) efrit-crdt-block-max))
               (chunk-end (+ pos len))
               (text (buffer-substring-no-properties pos chunk-end)))
          (if (and (= pos beg) left (efrit-crdt-block-open left)
                   (= (efrit-crdt-id-site left-id) efrit-crdt-site)
                   (< (+ (efrit-crdt-id-offset left-id) len) efrit-crdt-word-max))
              ;; my own open block ends right here: extend it
              (progn
                (efrit-crdt--set-block pos chunk-end left)
                (push (list (cons "op" "insert")
                            (cons "id" (efrit-crdt-make-id (efrit-crdt-block-base left) (1+ (efrit-crdt-id-offset left-id))))
                            (cons "text" text) (cons "hint" pos))
                      ops))
            (let* ((low (if (= pos beg) left-id (efrit-crdt-id-at (1- pos))))
                   (id (efrit-crdt-generate-id low right-id efrit-crdt-site))
                   (block (efrit-crdt-block--make :base (efrit-crdt-id-base id) :start 0 :open t)))
              (efrit-crdt--set-block pos chunk-end block)
              (push (list (cons "op" "insert") (cons "id" id) (cons "text" text) (cons "hint" pos)) ops)))
          (setq pos chunk-end))))
    (nreverse ops)))

;;;; Remote ops

(defun efrit-crdt--shift-position (p pos delta)
  "Undo position P after DELTA characters came (or went, DELTA < 0) at POS.
A negative P (a deleted-text entry's \"point was at the end\" mark)
shifts by its magnitude; a position inside a removed span lands at POS."
  (cond ((not (integerp p)) p)
        ((< p 0) (- (efrit-crdt--shift-position (- p) pos delta)))
        ((< p pos) p)
        ((and (< delta 0) (< p (- pos delta))) pos)
        (t (+ p delta))))

(defun efrit-crdt--adjust-undo (pos delta)
  "Shift `buffer-undo-list' positions for DELTA characters inserted (or removed) at POS.
Remote edits are not recorded in the list; the list's positions move
instead, so the user's own undo still names the right text."
  (when (listp buffer-undo-list)
    (setq buffer-undo-list
          (mapcar (lambda (e)
                    (pcase e
                      ((pred integerp) (efrit-crdt--shift-position e pos delta))
                      (`(,(and b (pred integerp)) . ,(and en (pred integerp)))
                       (cons (efrit-crdt--shift-position b pos delta) (efrit-crdt--shift-position en pos delta)))
                      (`(,(and text (pred stringp)) . ,(and p (pred integerp)))
                       (cons text (efrit-crdt--shift-position p pos delta)))
                      (`(nil ,prop ,val ,(and b (pred integerp)) . ,(and en (pred integerp)))
                       `(nil ,prop ,val ,(efrit-crdt--shift-position b pos delta)
                             . ,(efrit-crdt--shift-position en pos delta)))
                      (_ e)))
                  buffer-undo-list))))

(defmacro efrit-crdt--as-remote (&rest body)
  "Run BODY as a remote edit: hooks stand down, undo not recorded, read-only lifted.
The undo list is bound to t inside BODY; `efrit-crdt--adjust-undo'
must run outside this form, on the real list."
  (declare (indent 0))
  `(let ((efrit-crdt--applying t)
         (inhibit-read-only t)
         (buffer-undo-list t))
     (save-excursion ,@body)))

(defun efrit-crdt-apply (op)
  "Apply OP (an alist with string keys, as `efrit-crdt-op-function' gets them).
Returns `applied', or `stale' when nothing changed (a duplicate
insert, a delete of ids already gone)."
  (let ((kind (cdr (assoc "op" op))))
    (save-restriction
      (widen)
      (pcase kind
        ("insert" (efrit-crdt--remote-insert (efrit-crdt--vector (cdr (assoc "id" op)))
                                             (cdr (assoc "text" op)) (cdr (assoc "hint" op))))
        ("delete" (efrit-crdt--remote-delete (cdr (assoc "ids" op)) (cdr (assoc "hint" op))))
        (_ (signal 'efrit-crdt-desync (list "unknown op" kind)))))))

(defun efrit-crdt--word-p (word)
  "Non-nil when WORD is one an id may hold: a fixnum below `efrit-crdt-word-max'."
  (and (fixnump word) (<= 0 word) (< word efrit-crdt-word-max)))

(defun efrit-crdt--vector (v)
  "V from the wire as an id vector, or `efrit-crdt-desync'.
An id is at least a digit, a site and an offset, every one a word; a
string or an oversized number in it would sort in, stay in the text
and break the next local edit beside it."
  (let ((id (cond ((vectorp v) v) ((listp v) (vconcat v)))))
    (unless (and id (>= (length id) 3) (cl-every #'efrit-crdt--word-p id))
      (signal 'efrit-crdt-desync (list "bad id" v)))
    id))

(defun efrit-crdt--remote-insert (id text hint)
  (let* ((found (efrit-crdt-position-of id hint))
         (pos (car found)))
    (if (cdr found)
        'stale
      (let* ((base (efrit-crdt-id-base id))
             (offset (efrit-crdt-id-offset id))
             (left (and (> pos (point-min)) (efrit-crdt--block-at (1- pos))))
             (left-id (and left (efrit-crdt-id-at (1- pos))))
             ;; the continuation of the left block: same base, next offset,
             ;; the block still open (its end never deleted)
             (extends (and left (efrit-crdt-block-open left)
                           (equal (efrit-crdt-id-base left-id) base)
                           (= (1+ (efrit-crdt-id-offset left-id)) offset))))
        (efrit-crdt--as-remote
          ;; inside a block: the part after the insert becomes its own run
          (unless extends
            (when left (efrit-crdt--split-run pos left (efrit-crdt-id-offset left-id))))
          (goto-char pos)
          (insert text)
          (let ((end (+ pos (length text))))
            (if extends
                (efrit-crdt--set-block pos end left)
              (efrit-crdt--set-block pos end (efrit-crdt-block--make :base base :start offset :open t)))))
        (efrit-crdt--adjust-undo pos (length text))
        'applied))))

(defun efrit-crdt--remote-delete (runs hint)
  "Delete the characters RUNS name: each (ID LEN) a run of consecutive offsets.
Only characters whose ids match go; ids not found are skipped."
  (let ((removed 0))
    (dolist (run (append runs nil))
      (let* ((run (append run nil))
             (id (efrit-crdt--vector (car run)))
             (len (nth 1 run))
             (base (efrit-crdt-id-base id))
             (first-offset (efrit-crdt-id-offset id))
             (k 0))
        ;; the length bounds a walk over the buffer per missing id, and
        ;; it comes from the wire: a run never exceeds one block
        (unless (and (fixnump len) (< 0 len) (<= len efrit-crdt-word-max))
          (signal 'efrit-crdt-desync (list "bad run length" len)))
        (while (< k len)
          (let* ((target (efrit-crdt-make-id base (+ first-offset k)))
                 (found (efrit-crdt-position-of target hint)))
            (if (not (cdr found))
                (cl-incf k)
              ;; take as many consecutive matching characters as the run has here
              (let* ((pos (car found))
                     (block (efrit-crdt--block-at pos))
                     (run-start (efrit-crdt--run-start pos))
                     (run-end (efrit-crdt--run-end pos))
                     (n (min (- run-end pos) (- len k)))
                     (block-end (+ pos n))
                     (head (= pos run-start))
                     (tail (= block-end run-end)))
                (efrit-crdt--as-remote
                  (cond
                   ((and head tail) nil)        ; the whole run goes
                   (head                        ; the head: the rest starts later
                    (setf (efrit-crdt-block-start block) (+ (efrit-crdt-block-start block) n)))
                   (tail                        ; the tail: closed
                    (setf (efrit-crdt-block-open block) nil))
                   (t                           ; the middle: right part its own run, left closed
                    (let ((rest (efrit-crdt-block--make :base (efrit-crdt-block-base block)
                                                        :start (+ (efrit-crdt--offset-at pos) n)
                                                        :open (efrit-crdt-block-open block))))
                      (efrit-crdt--set-block block-end run-end rest))
                    (setf (efrit-crdt-block-open block) nil)))
                  (delete-region pos block-end))
                (efrit-crdt--adjust-undo pos (- n))
                (setq hint pos)
                (cl-incf removed n)
                (cl-incf k n)))))))
    (if (> removed 0) 'applied 'stale)))

;;;; Snapshots

(defun efrit-crdt-dump ()
  "The buffer as runs: a vector of [ID LEN OPEN TEXT], ID the run's first id.
The whole buffer, narrowed or not: a snapshot of the accessible part
would never match the replicas' digests."
  (save-restriction
    (widen)
    (let ((out nil) (pos (point-min)))
      (while (< pos (point-max))
        (let* ((block (efrit-crdt--block-at pos))
               (end (efrit-crdt--run-end pos)))
          (unless block (signal 'efrit-crdt-desync (list "text without an id" pos)))
          (push (vector (efrit-crdt-make-id (efrit-crdt-block-base block) (efrit-crdt--offset-at pos))
                        (- end pos) (if (efrit-crdt-block-open block) t :false)
                        (buffer-substring-no-properties pos end))
                out)
          (setq pos end)))
      (vconcat (nreverse out)))))

(defun efrit-crdt-load (runs)
  "Replace the buffer's text and ids with RUNS (from `efrit-crdt-dump', or parsed JSON).
Point stays at the same offset when it can; undo is not recorded."
  (let ((where (point)))
    (save-restriction
      (widen)
      (efrit-crdt--as-remote
        (erase-buffer)
        (dolist (run (append runs nil))
          (let* ((run (append run nil))
                 (id (efrit-crdt--vector (nth 0 run)))
                 (text (nth 3 run))
                 (open (eq (nth 2 run) t))
                 (start (point)))
            (insert text)
            (efrit-crdt--set-block start (point) (efrit-crdt-block--make :base (efrit-crdt-id-base id)
                                                                        :start (efrit-crdt-id-offset id)
                                                                        :open open)))))
      (setq buffer-undo-list nil)
      (goto-char (min where (point-max))))))

(defun efrit-crdt-digest ()
  "A short digest of the text: replicas with the same digest hold the same text."
  (save-restriction
    (widen)
    (format "%d:%s" (buffer-size)
            (substring (secure-hash 'sha1 (buffer-substring-no-properties (point-min) (point-max))) 0 20))))

;;;; Attaching

(defun efrit-crdt-attach (site &optional buffer)
  "Track BUFFER (default current) as replica SITE: id its text, install the hooks.
Text already there gets ids of SITE's own.  Returns the buffer."
  (with-current-buffer (or buffer (current-buffer))
    (setq efrit-crdt-site site)
    (save-restriction
      (widen)
      (efrit-crdt--as-remote
        (with-silent-modifications
          (remove-list-of-text-properties (point-min) (point-max) '(efrit-crdt-id)))
        (let ((pos (point-min)) (low nil))
          (while (< pos (point-max))
            (let* ((end (min (point-max) (+ pos efrit-crdt-block-max)))
                   (id (efrit-crdt-generate-id low nil site)))
              (efrit-crdt--set-block pos end (efrit-crdt-block--make :base (efrit-crdt-id-base id) :start 0 :open t))
              (setq low (efrit-crdt-id-at (1- end)) pos end))))))
    (add-hook 'before-change-functions #'efrit-crdt--before-change nil t)
    (add-hook 'after-change-functions #'efrit-crdt--after-change nil t)
    (current-buffer)))

(defun efrit-crdt-attach-empty (site &optional buffer)
  "Track BUFFER as replica SITE without idding its text (a `efrit-crdt-load' follows)."
  (with-current-buffer (or buffer (current-buffer))
    (setq efrit-crdt-site site)
    (add-hook 'before-change-functions #'efrit-crdt--before-change nil t)
    (add-hook 'after-change-functions #'efrit-crdt--after-change nil t)
    (current-buffer)))

(defun efrit-crdt-detach (&optional buffer)
  "Stop tracking BUFFER; its ids are removed."
  (with-current-buffer (or buffer (current-buffer))
    (remove-hook 'before-change-functions #'efrit-crdt--before-change t)
    (remove-hook 'after-change-functions #'efrit-crdt--after-change t)
    (save-restriction
      (widen)
      (with-silent-modifications
        (remove-list-of-text-properties (point-min) (point-max) '(efrit-crdt-id))))
    (setq efrit-crdt-site nil efrit-crdt--pending nil)))

(defun efrit-crdt-attached-p (&optional buffer)
  (buffer-local-value 'efrit-crdt-site (or buffer (current-buffer))))

(provide 'efrit-crdt)

;;; efrit-crdt.el ends here
