;;; test-svg-header.el --- Tests for efrit-agent-svg-header -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'efrit-agent)
(require 'efrit-agent-svg-header)

(defmacro test-svg--in-agent-buffer (&rest body)
  (declare (indent 0))
  `(with-temp-buffer
     (efrit-agent-mode)
     (setq efrit-agent--status 'working
           efrit-agent--start-time (current-time)
           efrit-agent--thinking-label "waiting for Claude...")
     ,@body))

(ert-deftest test-svg-header-model-has-core-fields ()
  (test-svg--in-agent-buffer
    (let ((m (efrit-agent-svg--model)))
      (should (equal (alist-get :name m) "efrit"))
      (should (stringp (alist-get :model m)))
      (should (string-match-p "Working" (alist-get :status m)))
      ;; while a request is in flight the arc replaces the status
      ;; glyph and the label is the status word, not the thinking text
      (should (equal (alist-get :spinner m) "Working"))
      (should (numberp (alist-get :width m)))
      (should (numberp (alist-get :font-size m))))))

(ert-deftest test-svg-header-model-repeats-while-running ()
  "While a turn runs the model must repeat across spinner cycles, or the
raster cache never hits: the elapsed time is coarse (every
`efrit-agent-header-elapsed-step' seconds), and exact once idle."
  (test-svg--in-agent-buffer
    (let ((efrit-agent-header-elapsed-step 10))
      (setq efrit-agent--start-time (time-subtract (current-time) 13))
      (should (equal "0:10" (alist-get :elapsed (efrit-agent-svg--model))))
      (setq efrit-agent--start-time (time-subtract (current-time) 19))
      (should (equal "0:10" (alist-get :elapsed (efrit-agent-svg--model))))
      ;; Same spinner frame + same coarse elapsed = same key
      (let ((a (efrit-agent-svg--model)))
        (setq efrit-agent--start-time (time-subtract (current-time) 17))
        (should (equal a (efrit-agent-svg--model))))
      (setq efrit-agent--start-time (time-subtract (current-time) 75))
      (should (equal "1:10" (alist-get :elapsed (efrit-agent-svg--model))))
      ;; Idle: exact
      (setq efrit-agent--thinking-label nil)
      (should (equal (efrit-agent--format-elapsed) (alist-get :elapsed (efrit-agent-svg--model)))))))

(ert-deftest test-svg-header-build-produces-valid-svg ()
  "The DOM is checked directly so this runs on an Emacs without image support."
  (test-svg--in-agent-buffer
    (let* ((model (efrit-agent-svg--model))
           (svg (efrit-agent-svg--build model))
           (xml (with-temp-buffer (svg-print svg) (buffer-string))))
      (should (eq (dom-tag svg) 'svg))
      (should (string-match-p "<svg" xml))
      (should (string-match-p ">efrit<" xml))
      (should (string-match-p "Working\\|waiting for Claude" xml))
      ;; two text rows plus the icon glyph
      (should (= 3 (length (dom-by-tag svg 'text))))
      ;; colours are hex, never X11 names ("none" is the unfilled arc)
      (let ((case-fold-search nil))
        (should-not (string-match-p "fill=\"\\(?:[A-Za-mo-z]\\|n[^o]\\)" xml)))
      ;; the spinner arc is drawn while a request is in flight
      (should (string-match-p "<path" xml))
      ;; The spinner slot is read and removed when the arc is placed:
      ;; attributes are printed unescaped, and the slot carried the
      ;; status word (with a failed turn's error text)
      (should-not (string-match-p "efrit-spinner" xml))
      ;; Every run has an absolute x.  The arc marker (the empty run
      ;; before the status word) sits at the arc's left edge; the
      ;; status word must start at or beyond x + font-size, so the two
      ;; never overlap whatever the renderer's font metrics.
      (let* ((row (seq-find (lambda (n) (seq-some (lambda (c) (and (consp c) (equal (car (dom-children c)) "Working")))
                                                   (dom-children n)))
                            (dom-by-tag svg 'text)))
             (fs (string-to-number (format "%s" (dom-attr row 'font-size))))
             (marker (seq-find (lambda (c) (and (consp c) (equal (dom-children c) '(""))))
                               (dom-children row)))
             (label (seq-find (lambda (c) (and (consp c) (equal (car (dom-children c)) "Working")))
                              (dom-children row)))
             (arc (car (dom-by-tag svg 'g))))
        (should marker) (should label) (should arc)
        (let ((mx (string-to-number (dom-attr marker 'x)))
              (lx (string-to-number (dom-attr label 'x))))
          (should (>= lx (+ mx fs)))
          ;; the arc group is translated to the marker's x
          (should (string-match-p (format "translate(%.1f," mx) (dom-attr arc 'transform))))
        ;; runs are pinned to Emacs's measured width
        (should (dom-attr label 'textLength)))
      (should-not (string-match-p "waiting for Claude" xml))
      ;; the canvas is the window's width: the border reaches the edge
      ;; and the rasteriser's wider text is not cut (2026-10-20)
      (should (= (string-to-number (format "%s" (dom-attr svg 'width)))
                 (alist-get :width model))))))

(ert-deftest test-svg-header-cache-hits-on-identical-model ()
  (test-svg--in-agent-buffer
    (let ((efrit-agent-header-style 'graphical)
          (renders 0))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'image-type-available-p) (lambda (&rest _) t))
                ((symbol-function 'efrit-agent-svg--render)
                 (lambda (_m) (cl-incf renders) "rendered")))
        (should (equal (efrit-agent-svg-header) "rendered"))
        (should (equal (efrit-agent-svg-header) "rendered"))
        (should (= renders 1))
        ;; A model change re-renders
        (setq efrit-agent--status 'idle)
        (efrit-agent-svg-header)
        (should (= renders 2))
        ;; Resize drops the cache
        (efrit-agent-svg--resize)
        (efrit-agent-svg-header)
        (should (= renders 3))))))

(ert-deftest test-svg-header-xml-is-well-formed-with-special-chars ()
  "Text runs are escaped: the key hint contains S-<return>, which
turned the header into unparsable XML (blank header on every open)."
  (test-svg--in-agent-buffer
    (setq efrit-agent--status 'idle efrit-agent--thinking-label nil)
    (let* ((m (efrit-agent-svg--model))
           (svg (efrit-agent-svg--build m))
           (xml (with-temp-buffer (svg-print svg) (buffer-string))))
      (should (string-match-p "S-<return>" (alist-get :hint m)))
      (should (string-match-p "S-&lt;return&gt;" xml))
      ;; the whole document parses
      (should (with-temp-buffer
                (insert xml)
                (car (xml-parse-region (point-min) (point-max))))))))

(ert-deftest test-svg-header-shows-a-working-hint-during-a-request ()
  "While a request is in flight the graphical header names the key that
cancels the turn, and the two menus.  The header had a key hint only
when nothing ran.  The text header named \"k\" for cancel, and that key
inserts a letter."
  (test-svg--in-agent-buffer
    (let* ((m (efrit-agent-svg--model))
           (hint (alist-get :hint m))
           (xml (with-temp-buffer (svg-print (efrit-agent-svg--build m)) (buffer-string))))
      (message "working hint: %S" hint)
      (should (stringp hint))
      (should (string-match "\\`\\(.+\\) cancels · C-c \\? buffer menu · C-c C-m efrit menu\\'" hint))
      ;; the key that the hint names cancels, with point in the input too
      (let* ((key (kbd (match-string 1 hint)))
             (in-input (lookup-key efrit-agent-input-mode-map key)))
        (should (eq 'efrit-agent-cancel (lookup-key efrit-agent-mode-map key)))
        (should (or (null in-input) (numberp in-input) (eq in-input 'efrit-agent-cancel))))
      (should (string-match-p "cancels" xml))
      ;; the text header names the same keys
      (let ((efrit-agent-header-style 'text))
        (should (string-match-p (regexp-quote hint) (efrit-agent-svg-header)))))
    ;; nothing in flight: the input hint, as before
    (setq efrit-agent--status 'idle efrit-agent--thinking-label nil)
    (should (string-match-p "sends/steers" (alist-get :hint (efrit-agent-svg--model))))))

(ert-deftest test-svg-header-failed-render-is-not-cached ()
  "A render error shows the text header for that redisplay only; the
next redisplay tries the SVG again.  Caching the fallback left the
header blank on startup until the model changed (first RET)."
  (test-svg--in-agent-buffer
    (let ((efrit-agent-header-style 'graphical)
          (fail t) (renders 0))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'image-type-available-p) (lambda (&rest _) t))
                ;; the text fallback's spinner would also try SVG under the stubs
                ((symbol-function 'efrit-agent-spinner-frame) (lambda (&rest _) nil))
                ((symbol-function 'efrit-agent-svg--render)
                 (lambda (_m) (cl-incf renders) (if fail (error "no display yet") "rendered"))))
        (let ((h (efrit-agent-svg-header)))
          (should (stringp h))
          (should (string-match-p "Working" h)))
        (setq fail nil)
        (should (equal (efrit-agent-svg-header) "rendered"))
        (should (= renders 2))))))

(ert-deftest test-svg-header-fresh-open-has-a-header ()
  "M-x efrit on a new buffer, and on one whose header was lost, shows the header."
  (let ((efrit-agent-buffer-name "*efrit-agent-test-header*"))
    (unwind-protect
        (progn
          (efrit)
          (with-current-buffer efrit-agent-buffer-name
            (should (equal header-line-format '(:eval (efrit-agent-svg-header))))
            ;; format-mode-line yields "" for :eval in batch; call the value fn
            (should (string-match-p "Idle" (efrit-agent-svg-header)))
            ;; lost header (a reload that re-ran the mode elsewhere): restored on open
            (setq header-line-format nil))
          (efrit)
          (with-current-buffer efrit-agent-buffer-name
            (should header-line-format)))
      (when (get-buffer efrit-agent-buffer-name) (kill-buffer efrit-agent-buffer-name)))))

(ert-deftest test-svg-header-falls-back-to-text ()
  (test-svg--in-agent-buffer
    (let ((efrit-agent-header-style 'text))
      (should (string-match-p "Working" (efrit-agent-svg-header))))
    (let ((efrit-agent-header-style 'none))
      (should-not (efrit-agent-svg-header)))
    ;; graphical requested but no SVG support -> text
    (let ((efrit-agent-header-style 'graphical))
      (cl-letf (((symbol-function 'image-type-available-p) (lambda (&rest _) nil)))
        (should (string-match-p "Working" (efrit-agent-svg-header)))))))

(ert-deftest test-svg-header-hex-colours ()
  (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'" (efrit-agent-svg--hex 'default)))
  (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'" (efrit-agent-svg--hex 'success)))
  (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'"
                          (efrit-agent-svg--hex 'efrit-agent-header-icon :background))))

(provide 'test-svg-header)
;;; test-svg-header.el ends here

;;; Spinner

(ert-deftest test-spinner-svg-frames-rotate-and-blend ()
  (require 'efrit-agent-spinner)
  (let* ((efrit-agent-spinner-shape 'ring)   ; the arc geometry under test
         (a (with-temp-buffer (svg-print (efrit-agent-spinner--svg 16 "#88c0d0" 0 "#2e3440")) (buffer-string)))
         (b (with-temp-buffer (svg-print (efrit-agent-spinner--svg 16 "#88c0d0" 3 "#2e3440")) (buffer-string))))
    ;; two arcs and a reference ring, different geometry per index
    (should (= 2 (cl-count ?A a)))
    (should-not (equal a b))
    ;; opacity is baked into the colours: no opacity attributes
    (should-not (string-match-p "opacity" a))
    (should (string-match-p "stroke=\"#88c0d0\"" a))
    (should (equal (efrit-agent-spinner--blend "#ffffff" "#000000" 0.5) "#808080"))))

(ert-deftest test-spinner-frame-falls-back-without-display ()
  (require 'efrit-agent-spinner)
  (should-not (efrit-agent-spinner-frame 0))       ; batch: no SVG
  (with-temp-buffer
    (efrit-agent-mode)
    (setq efrit-agent--spinner-index 0)
    (should (stringp (efrit-agent--spinner-frame)))
    (should (member (efrit-agent--spinner-frame t)
                    (append efrit-agent--spinner-frames-unicode nil)))))

(ert-deftest test-svg-header-extra-functions-follow-the-header ()
  "Strings from `efrit-agent-header-extra-functions' are appended after efrit's
own header; a function that errors or returns nil is skipped."
  (test-svg--in-agent-buffer
    (let ((efrit-agent-header-style 'text)
          (efrit-agent-header-extra-functions
           (list (lambda () (propertize "G 3 unread" 'face 'bold))
                 (lambda () nil)
                 (lambda () (error "boom"))
                 (lambda () "second"))))
      (cl-letf (((symbol-function 'efrit-agent--format-header-line) (lambda () " efrit-own")))
        (let ((h (efrit-agent-svg-header)))
          (should (string-prefix-p " efrit-own  " h))
          (should (string-search "G 3 unread second" h))
          (should (eq 'bold (get-text-property (string-search "G 3" h) 'face h)))))
      ;; Style none: only the extras, so a hidden efrit header still shows them.
      (let ((efrit-agent-header-style 'none))
        (should (equal " G 3 unread second" (substring-no-properties (efrit-agent-svg-header))))))))



(ert-deftest test-svg-header-settings-pills-are-click-targets ()
  "The model, the approval level and the folder glyph are buttons in the
header: the build records each one's x extent, a click's x maps back to
it, the targets survive a cache hit, and a change of level rebuilds
\(the level is in the model alist).  The mode-line segment names the
same three."
  (require 'efrit-agent-settings)
  (test-svg--in-agent-buffer
    (let ((efrit-default-model "m-default")
          (efrit-approval-default 'verify)
          (efrit-current-session-id nil))
      (setq efrit-agent--repl-session (efrit-repl-session-create default-directory))
      (efrit-session-set-model "m-own")
      (let* ((model (efrit-agent-svg--model))
             (svg (efrit-agent-svg--build model))
             (targets efrit-agent-settings--header-targets))
        (should (equal "m-own" (alist-get :model model)))
        (should (equal "verify" (alist-get :approval model)))
        ;; row 0: model, approval (boxes); row 1: directory, mode,
        ;; target (boxes) and session (plain); the usage is absent
        ;; (no request yet) and so is its target
        (should (equal '(session target mode directory approval model) (mapcar #'cdr targets)))
        ;; every extent is non-empty; the row is recorded with it
        ;; (the folder button on row 1 spans the directory name, so its x
        ;; overlaps row 0's buttons: the lookup needs the y, as a click has)
        (pcase-dolist (`((,x0 ,x1 . ,row) . ,what) targets)
          (should (< x0 x1))
          (should (= row (if (memq what '(model approval usage)) 0 1)))
          (should (eq what (efrit-agent-settings-header-target-at (1+ x0) nil (if (= row 0) 5 35) 40))))
        (should-not (efrit-agent-settings-header-target-at 0))
        ;; the folder button spans the glyph AND the directory name,
        ;; so it is wider than the glyph alone
        (pcase-let ((`((,x0 ,x1 . ,_) . ,_) (rassq 'directory targets)))
          (should (> (- x1 x0) (* 3 (string-pixel-width efrit-agent-settings-folder-glyph)))))
        ;; the rows carry the texts
        (let ((texts (mapconcat (lambda (n) (format "%S" n)) (dom-by-tag svg 'text) " ")))
          (should (string-match-p "m-own" texts))
          (should (string-match-p "verify" texts))
          ;; `svg--encode-text' writes non-ASCII as a character reference
          (should (string-match-p (regexp-quote (svg--encode-text efrit-agent-settings-folder-glyph)) texts))))
      ;; the cache keeps the targets with the string
      (when (and (display-graphic-p) (image-type-available-p 'svg))
        (let ((efrit-agent-header-style 'graphical))
          (efrit-agent-svg-header)
          (let ((targets efrit-agent-settings--header-targets))
            (setq efrit-agent-settings--header-targets nil)
            (efrit-agent-svg-header)
            (should (equal targets efrit-agent-settings--header-targets)))))
      ;; a new level is a new model alist, so a new image
      (let ((before (efrit-agent-svg--model)))
        (efrit-approval-set 'auto)
        (should-not (equal before (efrit-agent-svg--model)))
        (should (equal "auto" (alist-get :approval (efrit-agent-svg--model)))))
      ;; the mode-line segment: [level ▾] [model ▾] [folder ▾], each boxed with a mouse map
      (let ((segment (efrit-agent-settings-mode-line))
            (c efrit-agent-settings-chevron))
        (should (equal (format "  auto %s   m-own %s   %s %s   ⧉ %s " c c efrit-agent-settings-folder-glyph c c)
                       (substring-no-properties segment)))
        (should (get-text-property 1 'local-map segment))
        (should (string-match-p "approval level" (get-text-property 1 'help-echo segment)))
        (should (memq 'efrit-agent-settings-button (ensure-list (get-text-property 1 'face segment))))))))

(ert-deftest test-svg-header-pills-scale-clicks-and-make-a-session ()
  "A click's x is in screen pixels of the image as shown; the targets are
in canvas units (0.23.2: the buttons are boxes with chevrons).  The lookup scales by the rendered width, so a header
drawn 900 wide and shown 1800 wide (HiDPI, a resize) still finds the
pill (2026-11-21: a click on `verify' opened the model menu).  The
lozenges are drawn before the row's text; a button used before the
first message creates the agent's session instead of refusing."
  (require 'efrit-agent-settings)
  (test-svg--in-agent-buffer
    (let ((efrit-approval-default 'verify) (efrit-current-session-id nil))
      (setq efrit-agent--repl-session (efrit-repl-session-create default-directory))
      (let* ((svg (efrit-agent-svg--build (efrit-agent-svg--model)))
             (canvas efrit-agent-settings--header-width)
             (approval (car (rassq 'approval efrit-agent-settings--header-targets)))
             (model (car (rassq 'model efrit-agent-settings--header-targets)))
             (directory (car (rassq 'directory efrit-agent-settings--header-targets)))
             (mid (lambda (ext) (/ (+ (car ext) (cadr ext)) 2.0))))
        (should (numberp canvas))
        ;; canvas units: each pill's middle is itself.  The row goes
        ;; with the x, as a real click's does: a long directory name
        ;; makes the folder button on row 1 span the model's x on row 0
        ;; (macOS temp dirs under /private/var/folders, 2026-12-09).
        (should (eq 'approval (efrit-agent-settings-header-target-at (funcall mid approval) canvas 5 40)))
        (should (eq 'model (efrit-agent-settings-header-target-at (funcall mid model) canvas 5 40)))
        ;; shown at twice the size: a screen x of 2*mid still lands on it
        (should (eq 'approval (efrit-agent-settings-header-target-at (* 2 (funcall mid approval)) (* 2 canvas) 10 80)))
        (should (eq 'model (efrit-agent-settings-header-target-at (* 2 (funcall mid model)) (* 2 canvas) 10 80)))
        ;; without scaling, that screen x would miss or hit the wrong pill
        (should-not (eq 'approval (efrit-agent-settings-header-target-at (* 2 (funcall mid approval)))))
        ;; the row: the model button is on row 0, the folder button on
        ;; row 1.  With a y the lookup honours it: the model's x on the
        ;; bottom row is not the model (2026-11-21: the directory name
        ;; opened the model menu), the folder's x on the top row is not
        ;; the folder.  A 40 px tall image: y 5 is row 0, y 35 row 1.
        (should (eq 'model (efrit-agent-settings-header-target-at (funcall mid model) canvas 5 40)))
        (should-not (eq 'model (efrit-agent-settings-header-target-at (funcall mid model) canvas 35 40)))
        (should (eq 'directory (efrit-agent-settings-header-target-at (funcall mid directory) canvas 35 40)))
        (should-not (eq 'directory (efrit-agent-settings-header-target-at (funcall mid directory) canvas 5 40)))
        ;; each button is a rounded box drawn before its row's text and a
        ;; chevron (a polygon) drawn after it
        (let* ((kids (dom-children svg))
               (boxes (cl-remove-if-not (lambda (n) (and (consp n) (eq (dom-tag n) 'rect) (dom-attr n 'rx)
                                                         (dom-attr n 'stroke)))
                                        kids))
               (chevrons (cl-remove-if-not (lambda (n) (and (consp n) (eq (dom-tag n) 'polygon))) kids))
               (first-box (cl-position (car boxes) kids))
               (first-row (cl-position-if (lambda (n) (and (consp n) (eq (dom-tag n) 'text)
                                                           (not (equal (car (dom-children n)) efrit-agent-header-icon-text))))
                                          kids))
               (last-chevron (cl-position (car (last chevrons)) kids)))
          ;; five boxed buttons: model, approval, folder, mode, target;
          ;; the session id is a plain click target without a box
          (should (= 5 (length boxes)))
          (should (= 5 (length chevrons)))
          (should (< first-box first-row last-chevron))
          (should (rassq 'session efrit-agent-settings--header-targets))
          ;; every chevron sits inside its button's recorded extent
          (dolist (c chevrons)
            ;; points "X Y, X Y, X Y": the first number is the left corner
            (let ((x (string-to-number (dom-attr c 'points))))
              (should (efrit-agent-settings-header-target-at (1+ x))))))))
    ;; a fresh agent buffer: the button makes the session, then sets on it
    (with-temp-buffer
      (efrit-agent-mode)
      (should-not efrit-agent--repl-session)
      (let ((efrit-current-session-id nil) (efrit-approval-default 'verify))
        (efrit-agent-settings--in-buffer nil (lambda () (efrit-approval-set 'auto)))
        (should efrit-agent--repl-session)
        (should (eq 'auto (efrit-approval-level efrit-agent--repl-session)))))))
