;;; efrit-agent-settings.el --- Model, approval and directory as buttons -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Ted Zlatanov <tzz@lifelogs.com>
;; Version: 0.23.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, convenience

;;; Commentary:

;; The three per-agent settings a person changes while working: which
;; model answers, how much efrit may do unasked (the approval level,
;; efrit-approval), and the directory the agent works in.  Each is a
;; button: a click opens a popup menu that lists the choices with the
;; current one marked, or, for the directory, asks for a directory.
;; The buttons appear twice, from one source of truth:
;;
;;   - in the SVG header (efrit-agent-svg-header), where the model and
;;     the approval level are pills and the directory is the folder
;;     glyph before the path.  The header is one image, so a click is
;;     mapped to a pill by its x within the image
;;     (`efrit-agent-settings-header-click'); the row builder records
;;     each clickable segment's extent.
;;
;;   - in the mode line (`efrit-agent-settings-mode-line'), as a text
;;     segment after the logo: "verify · claude-sonnet · 📁".  For a
;;     header style of `text' or `none', and for the terminal.
;;
;; tzz, 2026-11-21: "a mouse-activated popup menu with a button
;; (modeline or not, it will be per agent buffer) that shows the
;; current model, approval mode, working directory, and all of them can
;; be changed by clicking on it.  The directory can be just a folder
;; icon."

;;; Code:

(require 'cl-lib)
(require 'efrit-events)
(require 'efrit-log)
(require 'efrit-approval)

(declare-function efrit-repl-session-id "efrit-repl-session" (session))
(defvar efrit-agent--repl-session)

(declare-function efrit-models-candidates "efrit-models" (&optional refresh cached-only))
(declare-function efrit-select-session-review-model "efrit-models" (&optional model))
(defvar efrit-review-model)
(declare-function efrit-models-grouped "efrit-models" (ids))
(declare-function efrit-models-name< "efrit-models" (a b))
(declare-function efrit-models-alias-p "efrit-models" (id))
(declare-function efrit-models-forget "efrit-models")
(defvar efrit-models--recent)
(defvar efrit-models-menu-flat-max)
(declare-function efrit-select-session-model "efrit-models" (&optional model))
(declare-function efrit-approval-menu-open "efrit-presets" (&optional buffer))
(declare-function efrit-approval-explain "efrit-presets")
(declare-function efrit-preset-apply "efrit-presets" (level))
(declare-function efrit-agent-set-directory "efrit-agent-instances" (directory))
(declare-function efrit-tool--get-project-root "efrit-tool-utils")
(declare-function efrit-agent-menu "efrit-agent-menu")

(defgroup efrit-agent-settings nil
  "The model, approval and directory buttons of an agent buffer."
  :group 'efrit-agent)

(defcustom efrit-agent-settings-folder-glyph "📁"
  "The glyph that stands for the working directory in the buttons.
A string the frame's font can show; \"⌂\" or \"dir\" for fonts without emoji."
  :type 'string
  :group 'efrit-agent-settings)

(defcustom efrit-agent-settings-model-width 24
  "Longest model name shown in a button before it is cut with an ellipsis."
  :type 'integer
  :group 'efrit-agent-settings)

(defface efrit-agent-settings-approval
  '((t :inherit efrit-agent-header-model :weight bold))
  "The approval level in the buttons."
  :group 'efrit-agent-settings)

(defface efrit-agent-settings-button
  '((((background dark)) :background "#3a3a3a" :box (:line-width (4 . -1) :color "#6a6a6a"))
    (t :background "#e8e8e8" :box (:line-width (4 . -1) :color "#b0b0b0")))
  "A dropdown button in the mode line: boxed, with a ▾ at the end.
Negative box height keeps the mode line from growing."
  :group 'efrit-agent-settings)

(defcustom efrit-agent-settings-chevron "▾"
  "The glyph that marks a button as a dropdown."
  :type 'string
  :group 'efrit-agent-settings)

;;;; A buffer that shows another Emacs's session (efrit-sync)
;;
;; Its buttons read the host's meta and set the host's settings; the
;; peer module tells us how through two buffer-local functions, so
;; this file does not depend on it.

(defvar-local efrit-agent-settings-remote-meta-function nil
  "When non-nil, a function of no arguments returning the host's session meta.
An alist with symbol keys `model', `approval', `directory', `status',
`title': the buttons show these instead of a local session's.")

(defvar-local efrit-agent-settings-remote-set-function nil
  "When non-nil, a function (KEY VALUE) that asks the host to change a setting.
KEY is \"model\", \"approval\" or \"directory\"; the host decides and
its `session-meta' event redraws.  The menus call it instead of
setting anything here.")

(defun efrit-agent-settings--remote-meta ()
  "The host's meta when this buffer shows a remote session, else nil."
  (and efrit-agent-settings-remote-meta-function
       (funcall efrit-agent-settings-remote-meta-function)))

(defun efrit-agent-settings-remote-p ()
  "Non-nil in a buffer whose settings belong to another Emacs's session."
  (and efrit-agent-settings-remote-set-function t))

;;;; What the buttons show

(defun efrit-agent-settings-model-label (&optional buffer)
  "The model BUFFER's agent uses, cut to `efrit-agent-settings-model-width'."
  (with-current-buffer (or buffer (current-buffer))
    (let ((model (or (alist-get 'model (efrit-agent-settings--remote-meta))
                     (efrit-session-model) "model?")))
      (truncate-string-to-width model efrit-agent-settings-model-width nil nil "…"))))

(defun efrit-agent-settings-approval-label (&optional buffer)
  "The approval level of BUFFER's agent, as text."
  (with-current-buffer (or buffer (current-buffer))
    (or (alist-get 'approval (efrit-agent-settings--remote-meta))
        (symbol-name (efrit-approval-buffer-level)))))

(defun efrit-agent-settings-directory (&optional buffer)
  "The directory BUFFER's agent works in, abbreviated.
For a remote session, the name the host sent (its last component)."
  (with-current-buffer (or buffer (current-buffer))
    (or (alist-get 'directory (efrit-agent-settings--remote-meta))
        (abbreviate-file-name (or (ignore-errors (efrit-tool--get-project-root)) default-directory)))))

(defun efrit-agent-settings-help (what &optional buffer)
  "The tooltip for button WHAT in BUFFER (see `efrit-agent-settings-click')."
  (with-current-buffer (or buffer (current-buffer))
    (pcase what
      ('model (format "model: %s%s\nmouse-1: choose this agent's model"
                      (efrit-session-model)
                      (if (efrit-approval--meta :model) "" " (the default)")))
      ;; the reviewer's model is the host's own setting: a buffer that
      ;; shows a remote session does not know it
      ('approval (if (efrit-agent-settings-remote-p)
                     (format "%s\nmouse-1: choose the approval level"
                             (efrit-approval-describe (efrit-approval-buffer-level)))
                   (format "%s\nreviewer model: %s\nmouse-1: choose the approval level and the reviewer's model"
                           (efrit-approval-describe (efrit-approval-buffer-level))
                           (efrit-session-review-model))))
      ('directory (format "the agent's directory: %s\ntools, shell and grants run here; not the file you edit\nmouse-1: change it"
                          (efrit-agent-settings-directory)))
      ('target (format "the buffer you work in: %s\n\"this file\", \"here\" and the region mean it%s\nmouse-1: go to it, change it, dismiss its context"
                       (if-let* ((b (efrit-context-target-buffer))) (buffer-name b) "none")
                       (if (efrit-context-target-outside-root-p) "\nit is OUTSIDE the agent's directory" "")))
      ('mode (format "tool results: %s\nmouse-1: minimal, smart or verbose" (bound-and-true-p efrit-agent-display-mode)))
      ('session "the session id\nmouse-1: copy it, rename the agent, the dashboard")
      ('usage "context used of the model's window\nmouse-1: the usage report")
      ('link (or (and (efrit-agent-settings-link-label)
                      (get-text-property 0 'help-echo (efrit-agent-settings-link-label)))
                 "this session runs on another Emacs\nmouse-1: the link's menu"))
      (_ ""))))

;;;; The menus

(declare-function efrit-agent-repl-session "efrit-agent-input" (&optional buffer))

(defun efrit-agent-settings--in-buffer (event thunk)
  "Call THUNK in the agent buffer of mouse EVENT (or the current one).
A fresh agent buffer has no REPL session until its first message; the
buttons give it one, so a level or model chosen first is kept for the
turn that follows (2026-11-21: every click said \"no agent session\")."
  (let ((buffer (or (and event (window-buffer (posn-window (event-start event))))
                    (current-buffer))))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'efrit-agent-mode)
                 (boundp 'efrit-agent--repl-session) (null efrit-agent--repl-session)
                 (require 'efrit-agent-input nil t))
        (efrit-agent-repl-session buffer))
      (funcall thunk))))

(defun efrit-agent-settings--set (key value)
  "Set KEY (\"model\", \"approval\", \"directory\") to VALUE for this buffer's agent.
A remote session's goes to its host (`efrit-agent-settings-remote-set-function');
a local one is set here through the same functions the keys use."
  (if efrit-agent-settings-remote-set-function
      (funcall efrit-agent-settings-remote-set-function key value)
    (pcase key
      ("model" (if value (efrit-select-session-model value) (efrit-session-set-model nil)))
      ("approval" (require 'efrit-presets) (efrit-preset-apply (intern value)))
      ("directory" (require 'efrit-agent-instances) (efrit-agent-set-directory value)))))

(defun efrit-agent-settings--model-item (menu name current choose &optional key-prefix)
  "Add NAME to MENU as a model choice, marked when it is CURRENT.
The entry calls CHOOSE with NAME.  KEY-PREFIX makes the binding
distinct from NAME's own: `define-key'
replaces an existing key in place, so a model listed twice (recent
and in the full list) needs two keys.  Every model key starts with
`model:' for the same reason: a gateway alias named `default',
`other' or `refresh' replaced the fixed entry of that name."
  (define-key menu (vector (intern (concat "model:" key-prefix name)))
              `(menu-item ,(if (equal name current) (format "● %s" name) (format "   %s" name))
                          ,(lambda () (interactive) (funcall choose name)))))

(cl-defun efrit-agent-settings--models-menu (&key title current default-label choose other reopen
                                                  refresh cached-only)
  "A popup menu of models titled TITLE, with the model CURRENT marked.
CHOOSE is called with the chosen model, or with nil for the entry
DEFAULT-LABEL.  OTHER, when non-nil, is the command of the entry
\"other…\".  REOPEN is a function of one argument that builds this menu
again; \"refresh the list\" calls it with t.  With CACHED-ONLY the
endpoint is not asked (`efrit-models-candidates').
Opens at once: the endpoint's list is cached (`efrit-models-list-cached').
The recently chosen models first (most recent on top); then the
gateway's aliases (`efrit-models-alias-p': `smart', `fast'), labelled
as such, since the list cannot say what is behind them; then the
concrete models in name order.  Up to `efrit-models-menu-flat-max'
models that is one list.  More: one list of families
\(`efrit-models-grouped': the leading word of the model name,
prefixes dropped), where a family of two or more is a submenu and a
family of one is the model itself.  A recent model stays in its
family too, so choosing one never moves a family (tzz 2026-11-21).
Then the default, other… and refresh the list.  REFRESH asks the
endpoint again before building."
  (require 'efrit-models)
  (let* ((menu (make-sparse-keymap title))
         (all (sort (copy-sequence (efrit-models-candidates refresh cached-only)) #'efrit-models-name<))
         (aliases (cl-remove-if-not #'efrit-models-alias-p all))
         (names (cl-remove-if #'efrit-models-alias-p all))
         (grouped (> (length names) efrit-models-menu-flat-max))
         (recent (cl-remove-if-not (lambda (m) (member m all)) efrit-models--recent)))
    ;; define-key prepends, so add the last entries first
    (define-key menu [refresh]
                `(menu-item ,(format "   refresh the list (%d model%s)" (length all) (if (= 1 (length all)) "" "s"))
                            ,(lambda () (interactive)
                               (efrit-models-forget)
                               (popup-menu (funcall reopen t)))))
    (when other
      (define-key menu [other] `(menu-item "   other…" ,other)))
    (define-key menu [default]
                `(menu-item ,default-label ,(lambda () (interactive) (funcall choose nil))))
    (define-key menu [sep-tail] '(menu-item "--"))
    (if (not grouped)
        (dolist (name (reverse (cl-set-difference names recent :test #'equal)))
          (efrit-agent-settings--model-item menu name current choose))
      ;; one list in family order: a family of two or more is a submenu
      ;; (marked when it holds the current model), a model alone in its
      ;; family is a plain entry in the same list (tzz 2026-11-21: no
      ;; submenu for one entry, and no separate block for them)
      (dolist (group (reverse (efrit-models-grouped names)))
        (if (null (cddr group))
            (efrit-agent-settings--model-item menu (cadr group) current choose)
          (let ((sub (make-sparse-keymap (car group))))
            (dolist (name (reverse (cdr group)))
              (efrit-agent-settings--model-item sub name current choose))
            (define-key menu (vector (intern (concat "group-" (car group))))
                        `(menu-item ,(format "%s%s (%d)" (if (member current (cdr group)) "● " "   ")
                                             (car group) (length (cdr group)))
                                    ,sub))))))
    ;; the gateway's aliases, under a label: `smart' routes to whatever
    ;; the gateway picks, so they are not models of any family
    (when aliases
      (define-key menu [sep-aliases] '(menu-item "--"))
      (dolist (name (reverse aliases))
        (efrit-agent-settings--model-item menu name current choose))
      (define-key menu [aliases-label]
                  `(menu-item ,(format "   aliases (the gateway picks the model)") ignore :enable nil)))
    (when recent
      (define-key menu [sep-recent] '(menu-item "--"))
      (dolist (name (reverse recent))
        (efrit-agent-settings--model-item menu name current choose "recent:")))
    menu))

(defun efrit-agent-settings--model-menu (&optional refresh)
  "The popup menu of models for this agent (`efrit-agent-settings--models-menu').
REFRESH asks the endpoint again before building."
  (let* ((remote (efrit-agent-settings--remote-meta))
         (own (if remote t (and (efrit-approval--meta :model) t))))
    (efrit-agent-settings--models-menu
     :title (if remote "Model for the host's agent" "Model for this agent")
     :current (or (alist-get 'model remote) (efrit-session-model))
     :default-label (if remote "   the host's default"
                      (format "%sthe default (%s)" (if own "   " "● ") efrit-default-model))
     :choose (lambda (model) (efrit-agent-settings--set "model" model))
     ;; "other…" probes a typed name against this Emacs's endpoint:
     ;; for a remote session the host's list is the only truth
     :other (and (not remote) #'efrit-select-session-model)
     :reopen #'efrit-agent-settings--model-menu
     :refresh refresh)))

(defun efrit-agent-settings--review-model-menu (&optional refresh cached-only)
  "The menu of models for the reviewer of this agent's tool calls.
The same list as the agent's own model menu.  The default entry
clears the agent's choice: the reviewer then follows
`efrit-review-model', else `efrit-default-model'.  REFRESH and
CACHED-ONLY as in `efrit-agent-settings--models-menu'."
  (let ((own (efrit-approval--meta :review-model))
        (fallback (or (bound-and-true-p efrit-review-model) efrit-default-model)))
    (efrit-agent-settings--models-menu
     :title "Reviewer model for this agent"
     :current (efrit-session-review-model)
     :default-label (format "%sthe default (%s)" (if own "   " "● ") fallback)
     :choose (lambda (model)
               (if model
                   (efrit-select-session-review-model model)
                 (efrit-session-set-review-model nil)))
     :other #'efrit-select-session-review-model
     :reopen #'efrit-agent-settings--review-model-menu
     :refresh refresh :cached-only cached-only)))

(defun efrit-agent-settings-model-click (&optional event)
  "mouse-1 on the model button: the model menu at EVENT."
  (interactive "e")
  (efrit-agent-settings--in-buffer
   event
   (lambda ()
     (if (and event (display-popup-menus-p))
         (popup-menu (efrit-agent-settings--model-menu) event)
       (efrit-select-session-model)))))

(defun efrit-agent-settings--approval-menu ()
  "The popup menu of approval levels, the same shape as the model menu:
one line per level with its summary, the current one marked; the
decision-model advisor as a toggle (disabled with no decision
backend); the reviewer's model as a submenu
\(`efrit-agent-settings--review-model-menu'); and \"Explain the
levels…\", the dialog, as a reference."
  (require 'efrit-presets)
  (let* ((remote (efrit-agent-settings--remote-meta))
         (current (if remote (intern (or (alist-get 'approval remote) "verify")) (efrit-approval-buffer-level)))
         (menu (make-sparse-keymap (if remote "Approval level for the host's agent" "Approval level for this agent"))))
    (dolist (level (reverse (efrit-approval-level-names)))
      (define-key menu (vector level)
                  `(menu-item ,(format "%s %-7s %s" (if (eq level current) "●" "  ") level
                                       (efrit-approval-level-property level :summary))
                              (lambda () (interactive) (efrit-agent-settings--set "approval" ,(symbol-name level))))))
    (define-key menu [sep] '(menu-item "--"))
    ;; the advisor toggle and the reviewer's model are the host's own
    ;; settings, not sent over.  The submenu is built with the model
    ;; list at hand, so this menu never waits for the endpoint.
    (unless remote
      (define-key menu [review-model]
                  `(menu-item ,(format "reviewer model: %s" (efrit-session-review-model))
                              ,(efrit-agent-settings--review-model-menu nil t)))
      (define-key menu [advisor]
                  `(menu-item ,(if (efrit-approval-advisor-possible-p)
                                   "ask the decision model as the reviewer's advisor"
                                 "decision model advisor (no decision backend configured)")
                              efrit-approval-toggle-advisor
                              :button (:toggle . ,(efrit-approval-advisor-p))
                              :enable ,(efrit-approval-advisor-possible-p)))
      (define-key menu [sep2] '(menu-item "--")))
    (define-key menu [explain]
                '(menu-item "Explain the levels…" efrit-approval-explain))
    menu))

(defun efrit-agent-settings-approval-click (&optional event)
  "mouse-1 on the approval button: the level menu at EVENT, like the model's.
Without a display for popup menus, the dialog."
  (interactive "e")
  (efrit-agent-settings--in-buffer
   event
   (lambda ()
     (require 'efrit-presets)
     (if (and event (display-popup-menus-p))
         (popup-menu (efrit-agent-settings--approval-menu) event)
       (efrit-approval-menu-open (current-buffer))))))

(defun efrit-agent-settings-read-directory ()
  "Ask for the directory this agent works in and set it."
  (interactive)
  (require 'efrit-agent-instances)
  (efrit-agent-set-directory
   (read-directory-name (format "Agent directory (now %s): " (efrit-agent-settings-directory))
                        nil nil t)))

(declare-function efrit-context-target-buffer "efrit-context-sources" (&optional from-buffer))
(declare-function efrit-context-target-outside-root-p "efrit-context-sources" (&optional target root))
(declare-function efrit-context-dismissed-p "efrit-context-sources" (&optional target))
(declare-function efrit-context-dismiss "efrit-context-sources")
(declare-function efrit-context-restore "efrit-context-sources")
(declare-function efrit-context-pins "efrit-context-sources")
(declare-function efrit-context-clear-pins "efrit-context-sources")
(declare-function efrit-context-describe "efrit-context-sources" (&optional target))
(defvar efrit-agent--projects)
(declare-function project-root "project" (project))
(declare-function project-current "project" (&optional maybe-prompt directory))

(defun efrit-agent-settings--target-root ()
  "The project of the target buffer's file, or nil without a file.
The project.el project or the VC checkout that holds the file; a file
in neither has its own directory as the project.  Not
`efrit-tool--get-project-root': that falls back to the agent's root
and then to `efrit-default-project-root', neither of which is the
file's."
  (when-let* ((buf (efrit-context-target-buffer))
              (file (and (buffer-live-p buf) (buffer-local-value 'buffer-file-name buf))))
    (with-current-buffer buf
      (file-name-as-directory
       (expand-file-name
        (or (when-let* ((p (ignore-errors (project-current)))) (project-root p))
            (ignore-errors (vc-call-backend (vc-responsible-backend file) 'root file))
            (file-name-directory file)))))))

(defun efrit-agent-settings-adopt-target-project ()
  "Make the target file's project this agent's directory.
The fix for an agent that came up in the wrong place: the file you are
editing is in one project, the agent runs its tools and saves its
grants in another (2026-10-16; tzz 2026-11-21: the two are confused)."
  (interactive)
  (require 'efrit-agent-instances)
  (if-let* ((root (efrit-agent-settings--target-root)))
      (efrit-agent-set-directory root)
    (user-error "The target buffer has no file, so no project to adopt")))

(defun efrit-agent-settings--remote-directory-menu (meta)
  "The folder menu of a remote session: the host's directory, and the others it works in.
The host sends labels (a directory's last component, with its parent
when two agree), never paths; picking one sends `session.set' with
the label and the host maps it back.  A directory the host does not
already work in cannot be chosen from here, by design."
  (let* ((current (alist-get 'directory meta))
         (choices (let ((d (alist-get 'directories meta)))
                    (cl-remove-if (lambda (l) (equal l current)) (if (vectorp d) (append d nil) d))))
         (menu (make-sparse-keymap "Where the host's agent works")))
    ;; define-key prepends: last entries first
    (when choices
      (dolist (label (reverse choices))
        (define-key menu (vector (intern (concat "dir:" label)))
                    `(menu-item ,(format "   %s" label)
                                (lambda () (interactive) (efrit-agent-settings--set "directory" ,label)))))
      (define-key menu [choices-label] '(menu-item "   the host's other agent directories:" ignore :enable nil))
      (define-key menu [sep] '(menu-item "--")))
    (define-key menu [what]
                `(menu-item ,(format "📁 %s (on the host)" current) ignore :enable nil))
    (define-key menu [explain]
                '(menu-item "   tools, shell and grants of the host's agent run there" ignore :enable nil))
    menu))

(defun efrit-agent-settings--directory-menu ()
  "The popup menu of the folder button: the agent's directory and ways to change it.
The first line says what the directory IS (tools, shell, grants run
there), since the target file next to it is a different thing."
  (if-let* ((remote (efrit-agent-settings--remote-meta)))
      (efrit-agent-settings--remote-directory-menu remote)
    (efrit-agent-settings--local-directory-menu)))

(defun efrit-agent-settings--local-directory-menu ()
  "The folder menu of a local agent (see `efrit-agent-settings--directory-menu')."
  (require 'efrit-agent-instances)
  (let* ((dir (efrit-agent-settings-directory))
         (target-root (efrit-agent-settings--target-root))
         (outside (efrit-context-target-outside-root-p))
         (menu (make-sparse-keymap "Where this agent works")))
    ;; define-key prepends: last entries first
    (let ((others (cl-remove-if (lambda (p) (equal (file-name-as-directory (expand-file-name p))
                                                   (file-name-as-directory (expand-file-name dir))))
                                (bound-and-true-p efrit-agent--projects))))
      (when others
        (dolist (p (reverse others))
          (define-key menu (vector (intern (concat "project:" p)))
                      `(menu-item ,(format "   %s" (abbreviate-file-name p))
                                  (lambda () (interactive) (efrit-agent-set-directory ,p)))))
        (define-key menu [projects-label] '(menu-item "   other agents' directories:" ignore :enable nil))
        (define-key menu [sep-projects] '(menu-item "--"))))
    (define-key menu [dired]
                `(menu-item "   open it in Dired" (lambda () (interactive) (dired ,dir))))
    (define-key menu [change]
                '(menu-item "   change the directory…" efrit-agent-settings-read-directory))
    (when (and outside target-root)
      (define-key menu [adopt]
                  `(menu-item ,(format "   work in the target file's project instead (%s)"
                                       (abbreviate-file-name target-root))
                              efrit-agent-settings-adopt-target-project)))
    (define-key menu [sep-head] '(menu-item "--"))
    (define-key menu [what]
                `(menu-item ,(format "📁 %s%s" dir (if outside "  — the target file is NOT in it" ""))
                            ignore :enable nil))
    (define-key menu [explain]
                '(menu-item "   tools, shell and grants of this agent run here" ignore :enable nil))
    menu))

(defun efrit-agent-settings-directory-click (&optional event)
  "mouse-1 on the folder button: the directory menu at EVENT."
  (interactive "e")
  (efrit-agent-settings--in-buffer
   event
   (lambda ()
     (if (and event (display-popup-menus-p))
         (popup-menu (efrit-agent-settings--directory-menu) event)
       (efrit-agent-settings-read-directory)))))

;;;; The target buffer (⧉): what "this file" means to the model

(defun efrit-agent-settings-visit-target ()
  "Select the target buffer's window, or show the buffer."
  (interactive)
  (if-let* ((buf (efrit-context-target-buffer)))
      (if-let* ((win (get-buffer-window buf t)))
          (select-window win)
        (pop-to-buffer buf))
    (user-error "No target buffer")))

(defun efrit-agent-settings-pick-target ()
  "Show another buffer in the most recently used other window, so it becomes the target.
The target is \"the buffer the user is working in\" (the most recently
used window that is not an agent); efrit does not pin it, it follows
where you are."
  (interactive)
  (let ((buf (read-buffer "Target buffer (shown in the other window): "
                          (efrit-context-target-buffer) t
                          (lambda (b) (with-current-buffer (if (consp b) (cdr b) b)
                                        (not (derived-mode-p 'efrit-agent-mode)))))))
    (if-let* ((win (get-mru-window nil nil t)))
        (set-window-buffer win buf)
      (pop-to-buffer buf))))

(defun efrit-agent-settings--target-menu ()
  "The popup menu of the ⧉ button: the buffer the next turn's context describes."
  (let* ((buf (efrit-context-target-buffer))
         (file (and buf (buffer-live-p buf) (buffer-local-value 'buffer-file-name buf)))
         (outside (efrit-context-target-outside-root-p))
         (target-root (and outside (efrit-agent-settings--target-root)))
         (pins (length (ignore-errors (efrit-context-pins))))
         (menu (make-sparse-keymap "What \"this file\" means")))
    (define-key menu [pick] '(menu-item "   show another buffer there…" efrit-agent-settings-pick-target))
    (when (> pins 0)
      (define-key menu [clear-pins]
                  `(menu-item ,(format "   clear the %d pinned reference%s" pins (if (= pins 1) "" "s"))
                              efrit-context-clear-pins)))
    (if (efrit-context-dismissed-p)
        (define-key menu [restore] '(menu-item "   send its context again" efrit-context-restore))
      (define-key menu [dismiss] '(menu-item "   dismiss its context for the next turns" efrit-context-dismiss)))
    (when target-root
      (define-key menu [adopt]
                  `(menu-item ,(format "   make its project the agent's directory (%s)"
                                       (abbreviate-file-name target-root))
                              efrit-agent-settings-adopt-target-project)))
    (define-key menu [visit] '(menu-item "   go to it" efrit-agent-settings-visit-target))
    (define-key menu [sep-head] '(menu-item "--"))
    (define-key menu [what]
                `(menu-item ,(format "⧉ %s%s"
                                     (if file (abbreviate-file-name file) (if buf (buffer-name buf) "none"))
                                     (if outside "  — outside the agent's 📁" ""))
                            ignore :enable nil))
    (define-key menu [explain]
                '(menu-item "   the buffer you work in: \"this file\", \"here\" and the region mean it" ignore :enable nil))
    menu))

(defun efrit-agent-settings-target-click (&optional event)
  "mouse-1 on the ⧉ button: the target menu at EVENT."
  (interactive "e")
  (efrit-agent-settings--in-buffer
   event
   (lambda ()
     (if (and event (display-popup-menus-p))
         (popup-menu (efrit-agent-settings--target-menu) event)
       (efrit-agent-settings-visit-target)))))

;;;; Display mode, session, usage

(defvar efrit-agent-display-mode)
(declare-function efrit-agent-rename-instance "efrit-agent-instances" (name))
(declare-function efrit-agent-copy-session-id "efrit-agent-input")
(declare-function efrit-agent-dashboard "efrit-agent-dashboard")
(declare-function efrit-agent-open-transcript "efrit-agent-transcript")
(declare-function efrit-usage-for "efrit-usage" (session-id))
(declare-function efrit-usage-window "efrit-usage" (&optional model))

(defun efrit-agent-settings-set-display-mode (mode)
  "Set `efrit-agent-display-mode' to MODE in this agent buffer only."
  (interactive (list (intern (completing-read "Display mode: " '("minimal" "smart" "verbose") nil t))))
  (setq-local efrit-agent-display-mode mode)
  (message "Display mode: %s (this agent)" mode)
  (force-mode-line-update))

(defun efrit-agent-settings--mode-menu ()
  "The popup menu of the display mode: minimal, smart, verbose."
  (let ((menu (make-sparse-keymap "Tool results in this agent"))
        (current (bound-and-true-p efrit-agent-display-mode)))
    (pcase-dolist (`(,mode . ,what) (reverse '((minimal . "all tool results collapsed")
                                               (smart . "expanded when the model asks (display_hint)")
                                               (verbose . "all tool results expanded"))))
      (define-key menu (vector mode)
                  `(menu-item ,(format "%s %-8s %s" (if (eq mode current) "●" "  ") mode what)
                              (lambda () (interactive) (efrit-agent-settings-set-display-mode ',mode)))))
    menu))

(defun efrit-agent-settings-mode-click (&optional event)
  "mouse-1 on the mode button: the display-mode menu at EVENT."
  (interactive "e")
  (efrit-agent-settings--in-buffer
   event
   (lambda ()
     (if (and event (display-popup-menus-p))
         (popup-menu (efrit-agent-settings--mode-menu) event)
       (call-interactively #'efrit-agent-settings-set-display-mode)))))

(defun efrit-agent-settings--session-menu ()
  "The popup menu of the session id: copy, rename, transcript, dashboard."
  (let ((menu (make-sparse-keymap "This session"))
        (id (and efrit-agent--repl-session (efrit-repl-session-id efrit-agent--repl-session))))
    (define-key menu [dashboard] '(menu-item "   all agents (dashboard)" efrit-agent-dashboard))
    (when (fboundp 'efrit-agent-open-transcript)
      (define-key menu [transcript] '(menu-item "   open the transcript file" efrit-agent-open-transcript)))
    (define-key menu [rename] '(menu-item "   rename this agent…" efrit-agent-rename-instance))
    (define-key menu [copy] '(menu-item "   copy the session id" efrit-agent-copy-session-id))
    (define-key menu [sep-head] '(menu-item "--"))
    (define-key menu [what] `(menu-item ,(format "session %s" (or id "(none yet)")) ignore :enable nil))
    menu))

(defun efrit-agent-settings-session-click (&optional event)
  "mouse-1 on the session id: the session menu at EVENT."
  (interactive "e")
  (efrit-agent-settings--in-buffer
   event
   (lambda ()
     (if (and event (display-popup-menus-p))
         (popup-menu (efrit-agent-settings--session-menu) event)
       (efrit-agent-copy-session-id)))))

(defun efrit-agent-settings-usage-report ()
  "Show this session's token usage: context, requests, input, output, cache."
  (interactive)
  (require 'efrit-usage)
  (let* ((id (and efrit-agent--repl-session (efrit-repl-session-id efrit-agent--repl-session)))
         (u (and id (efrit-usage-for id))))
    (if (not u)
        (message "efrit: no usage recorded for this session yet")
      (let* ((ctx (efrit-usage-context u))
             (window (efrit-usage-window)))
        (message "context %s of %s (%.0f%%) · %d request%s · in %s · out %s · cache read %s · cache write %s"
                 (efrit-usage-compact-number ctx) (efrit-usage-compact-number window)
                 (* 100.0 (/ ctx (float window)))
                 (efrit-usage-requests u) (if (= 1 (efrit-usage-requests u)) "" "s")
                 (efrit-usage-compact-number (efrit-usage-input u))
                 (efrit-usage-compact-number (efrit-usage-output u))
                 (efrit-usage-compact-number (efrit-usage-cache-read u))
                 (efrit-usage-compact-number (efrit-usage-cache-write u)))))))

(declare-function efrit-usage-context "efrit-usage" (u))
(declare-function efrit-usage-requests "efrit-usage" (u))
(declare-function efrit-usage-input "efrit-usage" (u))
(declare-function efrit-usage-output "efrit-usage" (u))
(declare-function efrit-usage-cache-read "efrit-usage" (u))
(declare-function efrit-usage-cache-write "efrit-usage" (u))
(declare-function efrit-usage-compact-number "efrit-usage" (n))

(defun efrit-agent-settings-usage-click (&optional event)
  "mouse-1 on the usage: the usage report, in the echo area."
  (interactive "e")
  (efrit-agent-settings--in-buffer event #'efrit-agent-settings-usage-report))

(defvar-local efrit-agent-settings-link-menu-function nil
  "When non-nil, a function of no arguments returning the ⇄ button's keymap menu.
Set in a buffer that shows another Emacs's session (efrit-sync); the
header then draws a ⇄ button naming the host.")

(defvar-local efrit-agent-settings-link-label-function nil
  "When non-nil, a function of no arguments returning the ⇄ button's text.")

(defun efrit-agent-settings-link-label ()
  "The text of the ⇄ button, or nil when this buffer has no link."
  (and efrit-agent-settings-link-label-function
       (funcall efrit-agent-settings-link-label-function)))

(defun efrit-agent-settings-link-click (&optional event)
  "mouse-1 on the ⇄ button: the link's menu at EVENT."
  (interactive "e")
  (efrit-agent-settings--in-buffer
   event
   (lambda ()
     (when efrit-agent-settings-link-menu-function
       (if (and event (display-popup-menus-p))
           (popup-menu (funcall efrit-agent-settings-link-menu-function) event)
         (message "%s" (efrit-agent-settings-help 'link)))))))

(defun efrit-agent-settings-click (what &optional event)
  "Open the menu of button WHAT at EVENT.
WHAT is `model', `approval', `directory', `target', `mode', `session',
`usage' or `link'."
  (pcase what
    ('model (efrit-agent-settings-model-click event))
    ('approval (efrit-agent-settings-approval-click event))
    ('directory (efrit-agent-settings-directory-click event))
    ('target (efrit-agent-settings-target-click event))
    ('mode (efrit-agent-settings-mode-click event))
    ('session (efrit-agent-settings-session-click event))
    ('usage (efrit-agent-settings-usage-click event))
    ('link (efrit-agent-settings-link-click event))))

;;;; The mode-line segment

(defun efrit-agent-settings--button (text what)
  "TEXT as a mode-line dropdown button for WHAT: boxed, TEXT then a chevron."
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1]
                (lambda (event) (interactive "e") (efrit-agent-settings-click what event)))
    (propertize (concat " " text " " efrit-agent-settings-chevron " ")
                'face (if (get-text-property 0 'face text)
                          (list (get-text-property 0 'face text) 'efrit-agent-settings-button)
                        'efrit-agent-settings-button)
                'help-echo (efrit-agent-settings-help what)
                'mouse-face 'mode-line-highlight
                'local-map map)))

(defun efrit-agent-settings-mode-line ()
  "The segment: [approval ▾] [model ▾] [📁 ▾] [⧉ ▾], each a button; nil outside an agent buffer.
Follows the logo in `mode-name' (efrit-agent-ring).  The ⧉ button is
the target buffer, in the warning face when its file is outside the
agent's directory."
  (when (and (derived-mode-p 'efrit-agent-mode) (boundp 'efrit-agent--repl-session))
    (concat
     " "
     ;; a session on another Emacs: say whose, first
     (when-let* ((link (efrit-agent-settings-link-label)))
       (concat (efrit-agent-settings--button (substring-no-properties link) 'link) " "))
     (efrit-agent-settings--button
      (propertize (efrit-agent-settings-approval-label) 'face 'efrit-agent-settings-approval)
      'approval)
     " "
     (efrit-agent-settings--button (efrit-agent-settings-model-label) 'model)
     " "
     (efrit-agent-settings--button efrit-agent-settings-folder-glyph 'directory)
     " "
     (efrit-agent-settings--button
      (if (ignore-errors (efrit-context-target-outside-root-p))
          (propertize "⧉" 'face 'warning)
        "⧉")
      'target))))

;;;; The SVG header: a click lands on a pill by its x

(defvar-local efrit-agent-settings--header-targets nil
  "The clickable extents of the last rendered header: ((X0 X1 . ROW) . WHAT).
Recorded by the header's row builder; read by
`efrit-agent-settings-header-click'.  X is in the SVG's own units
\(its canvas width is `efrit-agent-settings--header-width'); a click's
pixel x is scaled to them, since the image on screen may be wider
or narrower than the canvas (HiDPI, `image-scaling-factor', a
window resized since the build).  ROW is 0 for the top row, 1 for
the bottom one: without it a click on row 2 under row 1's model
button opened the model menu (2026-11-21, the directory name).")

(defvar-local efrit-agent-settings--header-width nil
  "The canvas width of the last rendered header, in SVG units.")

(defvar-local efrit-agent-settings--header-rows 2
  "How many rows the last rendered header has; a click's y picks one.")

(defun efrit-agent-settings-header-record (x0 x1 what &optional row)
  "Remember that WHAT occupies X0..X1 on ROW (0 by default) of the header being built."
  (push (cons (cons x0 (cons x1 (or row 0))) what) efrit-agent-settings--header-targets))

(defun efrit-agent-settings-header-record-width (width &optional rows)
  "Remember the canvas WIDTH and the number of ROWS of the header being built."
  (setq efrit-agent-settings--header-width width)
  (when rows (setq efrit-agent-settings--header-rows rows)))

(defun efrit-agent-settings-header-reset ()
  "Forget the recorded extents before a header is rebuilt."
  (setq efrit-agent-settings--header-targets nil
        efrit-agent-settings--header-width nil))

(defun efrit-agent-settings-header-target-at (x &optional rendered-width y rendered-height)
  "The button WHAT under column X (and row of Y), or nil.
X is a pixel offset into the image as shown; RENDERED-WIDTH is the
image's width on screen in pixels.  Without RENDERED-WIDTH, or when
the canvas width is unknown, X is taken as canvas units.  Y and
RENDERED-HEIGHT pick the row (the rows split the height evenly);
without them only the x counts, as it did before rows were recorded."
  (let* ((canvas efrit-agent-settings--header-width)
         (cx (if (and rendered-width canvas (> rendered-width 0))
                 (* x (/ (float canvas) rendered-width))
               x))
         (row (and y rendered-height (> rendered-height 0)
                   (min (1- efrit-agent-settings--header-rows)
                        (floor (* efrit-agent-settings--header-rows (/ (float y) rendered-height)))))))
    (cdr (cl-find-if (lambda (cell)
                       (pcase-let ((`((,x0 ,x1 . ,r) . ,_) cell))
                         (and (<= x0 cx) (< cx x1)
                              (or (null row) (= r row)))))
                     efrit-agent-settings--header-targets))))

(defun efrit-agent-settings--header-target-of-posn (posn)
  "The button WHAT under POSN, a position in the header image, or nil."
  (pcase-let ((`(,x . ,y) (posn-object-x-y posn))
              (`(,w . ,h) (posn-object-width-height posn)))
    (efrit-agent-settings-header-target-at x w y h)))

(defun efrit-agent-settings-header-click (event)
  "mouse-1 in the header image: open the menu of the button under the pointer.
Off every button, the agent buffer's menu (`efrit-agent-menu').  The
button is found by the click's x and y within the image glyph
\(`posn-object-x-y'), scaled from screen pixels to the canvas by the
glyph's size (`posn-object-width-height')."
  (interactive "e")
  (let* ((start (event-start event))
         (window (posn-window start)))
    (with-selected-window window
      (let ((what (efrit-agent-settings--header-target-of-posn start)))
        (efrit-log 'debug "header click: x,y %s of %s px, canvas %s → %s"
                   (posn-object-x-y start) (posn-object-width-height start)
                   efrit-agent-settings--header-width what)
        (if what
            (efrit-agent-settings-click what event)
          (require 'efrit-agent-menu)
          (call-interactively #'efrit-agent-menu))))))

(defvar efrit-agent-settings-header-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] #'efrit-agent-settings-header-click)
    map)
  "Mouse bindings of the SVG header.")

(defun efrit-agent-settings-header-help (window _object pos)
  "`help-echo' of the header image: the tooltip of the pill under the pointer.
POS is a buffer position for a string in the header line, which says
nothing about the x; the pointer's position does (`mouse-pixel-position',
mapped into the image by `posn-at-x-y')."
  (let* ((posn (ignore-errors
                 (pcase-let ((`(,frame ,x . ,y) (mouse-pixel-position)))
                   (and frame x y (posn-at-x-y x y frame t)))))
         (what (and posn (eq (posn-window posn) window)
                    (with-selected-window window
                      (efrit-agent-settings--header-target-of-posn posn)))))
    (ignore pos)
    (if what (efrit-agent-settings-help what) "efrit agent · mouse-1: the agent's menu")))

;;;; Redraw when a setting changes

(defun efrit-agent-settings--on-change (event)
  "A setting of EVENT's session changed: redraw its header and mode line."
  (let ((id (alist-get :session-id event)))
    (dolist (b (buffer-list))
      (with-current-buffer b
        (when (and (derived-mode-p 'efrit-agent-mode)
                   (boundp 'efrit-agent--repl-session) efrit-agent--repl-session
                   (equal id (efrit-repl-session-id efrit-agent--repl-session)))
          ;; the header is cached by its model alist, which now carries
          ;; the new value: the next redisplay rebuilds it
          (force-mode-line-update))))))

(efrit-subscribe 'approval-changed #'efrit-agent-settings--on-change)
(efrit-subscribe 'model-changed #'efrit-agent-settings--on-change)

(provide 'efrit-agent-settings)

;;; efrit-agent-settings.el ends here
