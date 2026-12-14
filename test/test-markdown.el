;;; test-markdown.el --- efrit-markdown, the in-place renderer -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'xref)
(require 'efrit-markdown)
(defvar efrit-project-root)

(defun test-md--faces (text)
  "The faces of the rendered TEXT, as ((SUBSTRING . FACE) ...) per run."
  (let ((s (efrit-markdown-render-string text)) (out nil) (pos 0))
    (while (< pos (length s))
      (let ((next (or (next-single-property-change pos 'face s) (length s))))
        (push (cons (substring-no-properties s pos next) (get-text-property pos 'face s)) out)
        (setq pos next)))
    (nreverse out)))

(defun test-md--has-face (s face &optional substring)
  "Non-nil when S carries FACE (on SUBSTRING when given)."
  (let ((start (if substring (string-search substring s) 0)))
    (and start
         (let ((f (get-text-property start 'face s)))
           (if (listp f) (memq face f) (eq f face))))))

(ert-deftest test-markdown-inline-constructs ()
  "Headers, bold, italic, strike, inline code, links, bullets, rules render
in place; the markup is gone and faces are on the right characters."
  (let ((s (efrit-markdown-render-string
            "# Title\n\nSome **bold** and *italic* and ~~gone~~ and `code *x*`.\n\n- item one\n- item two\n\n---\n\nSee [efrit](https://example.org/x) or https://example.org/y.")))
    ;; Markup gone, except the literal * inside the code span
    (should (string-prefix-p "Title\n\nSome bold and italic and gone and code *x*.\n\n• item one\n• item two\n\n"
                             (substring-no-properties s)))
    (should-not (string-match-p "[#~`]" (substring-no-properties s)))
    (should (test-md--has-face s 'efrit-markdown-header "Title"))
    (should (test-md--has-face s 'efrit-markdown-bold "bold"))
    (should (test-md--has-face s 'efrit-markdown-italic "italic"))
    (should (test-md--has-face s 'efrit-markdown-strike "gone"))
    (should (test-md--has-face s 'efrit-markdown-inline-code "code *x*"))
    ;; the * inside the code span stayed frozen: no italic face there
    (should-not (test-md--has-face s 'efrit-markdown-italic "x"))
    (should (string-match-p "• item one\n• item two" (substring-no-properties s)))
    (should (test-md--has-face s 'efrit-markdown-bullet "•"))
    (should (test-md--has-face s 'efrit-markdown-rule "    "))
    (should (equal "https://example.org/x"
                   (get-text-property (string-search "efrit" s) 'efrit-markdown-target s)))
    (should (equal "https://example.org/y"
                   (get-text-property (string-search "https://example.org/y" s) 'efrit-markdown-target s)))
    ;; the sentence's final dot is not part of the bare url
    (should-not (get-text-property (1- (length s)) 'efrit-markdown-target s))
    ;; faces are mirrored for font-lock, and the range is fontified
    (should (equal (get-text-property (string-search "bold" s) 'face s)
                   (get-text-property (string-search "bold" s) 'font-lock-face s)))
    (should (get-text-property 0 'fontified s))))

(ert-deftest test-markdown-code-block ()
  "A fenced block loses its fences, keeps its body on a block background,
fontified per language, with a label; its content is frozen."
  (let ((s (efrit-markdown-render-string
            "Before\n\n```elisp\n(defun f () \"str\" *not-italic*)\n```\n\nAfter **b**")))
    (should-not (string-match-p "```" (substring-no-properties s)))
    (should (string-match-p "Before\n\nelisp\n(defun f () \"str\" \\*not-italic\\*)\n\nAfter b" (substring-no-properties s)))
    (should (test-md--has-face s 'efrit-markdown-code-label "elisp"))
    (should (test-md--has-face s 'efrit-markdown-code-block "(defun"))
    ;; emacs-lisp-mode fontified the string
    (should (test-md--has-face s 'font-lock-doc-face "\"str\""))
    (should (get-text-property (string-search "(defun" s) 'efrit-markdown-frozen s))
    (should-not (test-md--has-face s 'efrit-markdown-italic "not-italic"))
    (should (test-md--has-face s 'efrit-markdown-bold "b"))))

(ert-deftest test-markdown-streaming-watermark ()
  "Rendered in chunks: text before the watermark is not touched again, the
last line and an open fence are held back until complete, and the
result equals rendering the whole text at once."
  (let ((whole "# Head\n\nA **bold** word.\n\n```sh\necho *hi*\n```\n\nTail *it*")
        (chunks '("# He" "ad\n\nA **bo" "ld** word.\n\n```sh\necho *hi*\n" "```\n\nTail *it" "*")))
    (with-temp-buffer
      (let ((start (point-min-marker)) (end (point-max-marker)))
        (set-marker-insertion-type end t)
        (dolist (c chunks)
          (goto-char end)
          (insert c)
          (efrit-markdown-render start end nil))
        ;; Before the final pass: the open fence was rendered only when
        ;; its close arrived; the last line "Tail *it*" is still raw
        (should (string-match-p "Tail \\*it\\*" (buffer-string)))
        (should (string-match-p "\necho \\*hi\\*\n" (buffer-string)))
        (should (test-md--has-face (buffer-string) 'efrit-markdown-code-block "echo"))
        (should (test-md--has-face (buffer-string) 'efrit-markdown-bold "bold"))
        (efrit-markdown-render start end t)
        (should (test-md--has-face (buffer-string) 'efrit-markdown-italic "it"))
        (should (equal (substring-no-properties (buffer-string))
                       (substring-no-properties (efrit-markdown-render-string whole))))))))

(ert-deftest test-markdown-bold-rebuilt-from-the-font-lock-mirror ()
  "A chunk whose `face' font-lock stripped between two renders (its
`font-lock-face' mirror intact) gets the same composed face as the
chunk that kept it: one heading, one colour."
  (with-temp-buffer
    (insert (propertize "x **Oct 23 (the one to read in " 'face 'shadow 'font-lock-face 'shadow))
    (efrit-markdown-render (point-min) (point-max) nil)
    ;; what font-lock does to a buffer with no keywords
    (remove-list-of-text-properties (point-min) (point-max) '(face))
    (goto-char (point-max))
    (insert (propertize "full):** rest" 'face 'shadow 'font-lock-face 'shadow))
    (efrit-markdown-render (point-min) (point-max) t)
    (goto-char (point-min))
    (search-forward "Oct 23")
    (let ((head (get-text-property (match-beginning 0) 'face)))
      (search-forward "full")
      (should (equal head (get-text-property (match-beginning 0) 'face)))
      (should (memq 'efrit-markdown-bold head))
      (should (memq 'shadow head)))))

(ert-deftest test-markdown-file-references ()
  "Paths that exist become links, with line and column, also inside code
spans; paths that do not exist stay text."
  (let* ((dir (make-temp-file "efrit-md-" t))
         (file (expand-file-name "thing.el" dir))
         (default-directory (file-name-as-directory dir)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "1\n2\n3\n"))
          (cl-letf (((symbol-function 'efrit-tool--get-project-root) (lambda () dir)))
            (let ((s (efrit-markdown-render-string
                      "Fix `thing.el:2:1` and thing.el:3, not missing.el:9.")))
              (should (equal (list file 2 1)
                             (get-text-property (string-search "thing.el:2" s) 'efrit-markdown-target s)))
              (should (equal (list file 3 nil)
                             (get-text-property (string-search "thing.el:3" s) 'efrit-markdown-target s)))
              (should-not (get-text-property (string-search "missing" s) 'efrit-markdown-target s))
              (should (test-md--has-face s 'efrit-markdown-link "thing.el:3"))
              ;; following opens the file at the line
              (let* ((opened nil)
                     (efrit-markdown-open-file-function
                      (lambda (f) (setq opened f) (set-buffer (find-file-noselect f)))))
                (progn
                  (with-temp-buffer
                    (insert s)
                    (goto-char (1+ (string-search "thing.el:3" s)))
                    (efrit-markdown-follow-link)
                    (should (equal file opened))
                    (should (= 3 (line-number-at-pos))))))
              ;; xref: the backend answers on a file link only; its
              ;; definition is the file location, column 0-based; the
              ;; help names the keys
              (require 'xref)
              (with-temp-buffer
                (insert s)
                (goto-char (1+ (string-search "thing.el:2" s)))
                (should (eq 'efrit-markdown (efrit-markdown-xref-backend)))
                (should (equal (concat file ":2:1") (xref-backend-identifier-at-point 'efrit-markdown)))
                (let* ((defs (xref-backend-definitions 'efrit-markdown (concat file ":2:1")))
                       (loc (xref-item-location (car defs))))
                  (should (= 1 (length defs)))
                  (should (equal file (xref-file-location-file loc)))
                  (should (= 2 (xref-file-location-line loc)))
                  (should (= 0 (xref-file-location-column loc))))
                (should (string-match-p "M-\\." (get-text-property (point) 'help-echo)))
                ;; off a link, and on a web link: not ours
                (goto-char (1+ (string-search "not missing" s)))
                (should-not (efrit-markdown-xref-backend)))
              (with-temp-buffer
                (insert (efrit-markdown-render-string "see https://example.org/x now"))
                (goto-char (1+ (string-search "example" (buffer-string))))
                (should (stringp (efrit-markdown-link-at-point)))
                (should-not (efrit-markdown-xref-backend))
                (should-not (string-match-p "M-\\." (get-text-property (point) 'help-echo)))))))
      (delete-directory dir t))))

(ert-deftest test-markdown-block-quotes ()
  "`> ' lines keep their text, show a bar for the marker, and take the quote face."
  (let ((s (efrit-markdown-render-string "a\n> quoted\n>bare\nb")))
    (should (equal "a\n> quoted\n>bare\nb" (substring-no-properties s)))
    (should (get-text-property (string-search "> quoted" s) 'display s))
    (should (get-text-property (string-search ">bare" s) 'display s))
    (should (test-md--has-face s 'efrit-markdown-quote "quoted"))
    (should-not (get-text-property (string-search "b" s) 'display s))))

(ert-deftest test-markdown-tables ()
  "A pipe table becomes aligned columns: header face, dim bars, a
rule, alignment per the separator, inline markup inside cells; an
unfinished table is held back while streaming."
  (let ((s (efrit-markdown-render-string
            "| Name | Qty |\n|:-----|----:|\n| apple | 3 |\n| **kiwi** | 12 |\n\nafter")))
    ;; widths come from the rendered cells: `kiwi', not `**kiwi**'
    (should (equal "Name  │ Qty\n───────────\napple │   3\nkiwi  │  12\n\nafter"
                   (substring-no-properties s)))
    (should (test-md--has-face s 'efrit-markdown-table-header "Name"))
    (should (test-md--has-face s 'efrit-markdown-bold "kiwi"))
    (should (test-md--has-face s 'efrit-markdown-table-border "│")))
  (with-temp-buffer
    (insert "| a | b |\n|---|---|\n| 1 | 2 |")
    (efrit-markdown-render (point-min) (point-max) nil)
    (should (equal "| a | b |\n|---|---|\n| 1 | 2 |" (buffer-string)))
    (goto-char (point-max)) (insert "\n\nend\n")
    (efrit-markdown-render (point-min) (point-max) t)
    (should (string-prefix-p "a │ b\n─────\n1 │ 2\n" (substring-no-properties (buffer-string)))))
  ;; mixed borders: header with outer bars, rows without a leading one
  (let ((s (efrit-markdown-render-string "| Fruit | Count |\n|---|---|\napple | 3 |\nkiwi | 12 |")))
    (should (equal "Fruit │ Count\n─────────────\napple │ 3\nkiwi  │ 12\n" (substring-no-properties s)))
    (should (test-md--has-face s 'efrit-markdown-table-header "Fruit")))
  ;; streaming: the header row arrives before its separator; the
  ;; frontier must wait there or the header is rendered as prose and
  ;; the table never forms (2026-09-28 live: "│ Fruit │ Count")
  (with-temp-buffer
    (dolist (chunk '("Here:\n\n| Fruit " "| Count |\n" "|---|---|\n" "apple | 3 |\n" "kiwi | 12 |" "\n\nend\n"))
      (goto-char (point-max)) (insert chunk)
      (efrit-markdown-render (point-min) (point-max) nil))
    (efrit-markdown-render (point-min) (point-max) t)
    (should (equal "Here:\n\nFruit │ Count\n─────────────\napple │ 3\nkiwi  │ 12\n\nend\n"
                   (substring-no-properties (buffer-string)))))
  ;; a lone bar line without a separator is not a table
  (should (equal "| not | table |" (substring-no-properties (efrit-markdown-render-string "| not | table |"))))
  (let ((efrit-markdown-tables nil))
    (should (equal "| a |\n|---|\n| 1 |"
                   (substring-no-properties (efrit-markdown-render-string "| a |\n|---|\n| 1 |"))))))

(ert-deftest test-markdown-images ()
  "![alt](src): the alt stays as text carrying the source; on a graphic
display a local file is drawn over it and +/-/= scale it; a missing
file or a text display shows the alt only; a remote source is a link
under the default `local', and fetched only with `efrit-markdown-images' t."
  (let* ((dir (make-temp-file "efrit-md-img-" t))
         (png (expand-file-name "pic.png" dir))
         (default-directory dir)
         (efrit-markdown-image-cache-directory (expand-file-name "cache" dir))
         (fetched nil))
    (unwind-protect
        (progn
          (with-temp-file png (insert "not really a png"))
          ;; t: the old behaviour, remote images fetched as the text renders
          (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                    ((symbol-function 'url-retrieve)
                     (lambda (url &rest _) (setq fetched url) nil)))
            (let ((efrit-markdown-images t))
              (efrit-markdown-render-string "![r](https://example.invalid/auto.png)")
              (should (equal "https://example.invalid/auto.png" fetched))
              (setq fetched nil)))
          ;; text display: alt only
          (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
            (let ((s (efrit-markdown-render-string "see ![the pic](pic.png).")))
              (should (equal "see [the pic]." (substring-no-properties s)))
              (should (equal "pic.png" (get-text-property 5 'efrit-markdown-image-source s)))
              (should-not (get-text-property 5 'display s))))
          ;; graphic display, image creation stubbed
          (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                    ((symbol-function 'create-image)
                     (lambda (file &rest props) (list 'image :file file :max-width (plist-get props :max-width)
                                                      :width (plist-get props :width))))
                    ((symbol-function 'url-retrieve)
                     (lambda (url &rest _) (setq fetched url) nil)))
            (with-temp-buffer
              (insert "a ![p](pic.png) b ![](missing.png) c ![r](https://example.invalid/i.png)")
              (efrit-markdown-render (point-min) (point-max) t)
              (should (equal "a [p] b [missing.png] c [r]" (substring-no-properties (buffer-string))))
              (let ((img (get-text-property 4 'display)))
                (should (equal png (plist-get (cdr img) :file)))
                (should (= efrit-markdown-image-max-width (plist-get (cdr img) :max-width))))
              (should-not (get-text-property 10 'display))
              ;; the remote image: no request went out; the label is a
              ;; link whose target names the image, and RET fetches it
              (should-not fetched)
              (should (equal '(image "https://example.invalid/i.png")
                             (get-text-property 26 'efrit-markdown-target)))
              (save-excursion
                (goto-char 26)
                (efrit-markdown-follow-link)
                (should (equal "https://example.invalid/i.png" fetched)))
              ;; scaling at point sets the width outright (a cap would
              ;; never enlarge a small picture), reset caps again
              (goto-char 4)
              (efrit-markdown-image-scale-increase)
              (let ((img (cdr (get-text-property 4 'display))))
                (should (= (round (* efrit-markdown-image-scale-step efrit-markdown-image-max-width))
                           (plist-get img :width)))
                (should-not (plist-get img :max-width)))
              (efrit-markdown-image-scale-decrease)
              (efrit-markdown-image-scale-reset)
              (let ((img (cdr (get-text-property 4 'display))))
                (should (= efrit-markdown-image-max-width (plist-get img :max-width)))
                (should-not (plist-get img :width)))))
          ;; data: URL lands in the cache
          (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                    ((symbol-function 'create-image) (lambda (file &rest _) (list 'image :file file))))
            (let* ((s (efrit-markdown-render-string
                       (concat "![d](data:image/png;base64," (base64-encode-string "xyz") ")"))))
              (should (file-exists-p (plist-get (cdr (get-text-property 1 'display s)) :file))))))
      (delete-directory dir t))))

(ert-deftest test-markdown-disabled-and-plain ()
  "Disabled, nothing changes; text without markup is returned as is."
  (let ((efrit-markdown-enabled nil))
    (should (equal "**raw**" (substring-no-properties (efrit-markdown-render-string "**raw**")))))
  (should (equal "just words 2*3=6 and a_b_c"
                 (substring-no-properties (efrit-markdown-render-string "just words 2*3=6 and a_b_c")))))

(ert-deftest test-markdown-file-reference-ranges ()
  "`path#L3-L5' and `path:L3-L5' link with an end line; a single line does not."
  (let* ((dir (file-name-as-directory (make-temp-file "efrit-md-" t)))
         (file (expand-file-name "r.el" dir))
         (default-directory dir)
         ;; relative refs resolve against the project root when
         ;; efrit-tool-utils is loaded (another test file may load it)
         (efrit-project-root dir))
    (unwind-protect
        (progn
          (with-temp-file file (insert "a\nb\nc\nd\ne\n"))
          (let ((s (efrit-markdown-render-string "see r.el#L3-L5 and r.el:L2-L4 and r.el:4")))
            (should (equal (list file 3 nil 5) (get-text-property (string-search "r.el#" s) 'efrit-markdown-target s)))
            (should (equal (list file 2 nil 4) (get-text-property (string-search "r.el:L2" s) 'efrit-markdown-target s)))
            (should (equal (list file 4 nil) (get-text-property (string-search "r.el:4" s) 'efrit-markdown-target s)))))
      (delete-directory dir t))))

(provide 'test-markdown)
;;; test-markdown.el ends here
