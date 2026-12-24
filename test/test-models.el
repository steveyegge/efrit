;;; test-models.el --- Tests for efrit-models -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'efrit-models)
(require 'efrit-api)

(ert-deftest test-models-error-recognition ()
  (dolist (m '("API Error (api_error): no keys found that support model: claude-sonnet-4-5"
               "API Error (not_found_error): model: foo"
               "HTTP 400: The model `x` does not exist"
               "unknown model bar" "model_not_found"))
    (should (efrit-models-model-error-p m)))
  (dolist (m '("HTTP error: (error http 401)" "rate_limit_error" nil ""))
    (should-not (efrit-models-model-error-p m))))

(ert-deftest test-models-parse-list-shapes ()
  (should (equal (efrit-models--parse-list
                  "{\"data\":[{\"id\":\"a\",\"type\":\"model\"},{\"id\":\"b\"}]}")
                 '("a" "b")))
  (should (equal (efrit-models--parse-list "{\"models\":[{\"name\":\"n1\"}]}") '("n1")))
  (should-not (efrit-models--parse-list "not json")))

(ert-deftest test-models-candidates-fallback-and-current-first ()
  (let ((efrit-default-model "mine") (efrit-models-fallback '("z" "a"))
        (efrit-models--cache nil))
    (cl-letf (((symbol-function 'efrit-models-list) (lambda (&rest _) nil)))
      (should (equal (efrit-models-candidates) '("mine" "z" "a"))))
    (setq efrit-models--cache nil)
    (cl-letf (((symbol-function 'efrit-models-list) (lambda (&rest _) '("q" "mine" "b"))))
      (should (equal (efrit-models-candidates) '("mine" "b" "q"))))))

(ert-deftest test-models-probe-ok-and-error ()
  (cl-letf (((symbol-function 'efrit-api-request-async)
             (lambda (req ok err)
               (if (equal (cdr (assoc "model" req)) "good")
                   (funcall ok (make-hash-table))
                 (funcall err "no keys found that support model: bad")))))
    (should (eq (efrit-models-probe "good") 'ok))
    (should (string-match-p "no keys" (efrit-models-probe "bad")))
    (should (equal (mapcar #'cdr (efrit-models-probe-all '("good" "bad")))
                   (list 'ok "no keys found that support model: bad")))))

(ert-deftest test-models-select-with-probe-filters-and-sets ()
  (let ((efrit-default-model "bad") (efrit-models-fallback '("good" "bad2")) (noninteractive t))
    (cl-letf (((symbol-function 'efrit-models-list) (lambda (&rest _) nil))
              ((symbol-function 'efrit-api-request-async)
               (lambda (req ok err)
                 (if (equal (cdr (assoc "model" req)) "good")
                     (funcall ok (make-hash-table))
                   (funcall err "unknown model"))))
              ((symbol-function 'completing-read)
               (lambda (_p choices &rest _) (should (equal choices '("good"))) "good")))
      (should (equal (efrit-select-model t) "good"))
      (should (equal efrit-default-model "good")))))

(ert-deftest test-models-select-rejects-freeform-that-fails ()
  (let ((efrit-default-model "m") (efrit-models-fallback '("m")) (noninteractive t))
    (cl-letf (((symbol-function 'efrit-models-list) (lambda (&rest _) nil))
              ((symbol-function 'efrit-api-request-async)
               (lambda (_req _ok err) (funcall err "unknown model")))
              ((symbol-function 'completing-read) (lambda (&rest _) "typed-in")))
      (should-error (efrit-select-model) :type 'user-error)
      (should (equal efrit-default-model "m")))))

(provide 'test-models)
;;; test-models.el ends here

(ert-deftest test-models-list-is-cached-and-grouped ()
  "The endpoint is asked once per `efrit-models-cache-seconds', an empty
answer included; refresh asks again.  Ids group by gateway prefix or
vendor word, and the menu goes to submenus above the flat maximum
\(2026-11-21: a dropdown that fetched on every click took seconds)."
  (let ((calls 0) (answer '("b-2" "a-1"))
        (efrit-models--cache nil) (efrit-models-cache-seconds 3600)
        (efrit-default-model "a-1") (efrit-models-fallback '("fb")))
    (cl-letf (((symbol-function 'efrit-models-list) (lambda (&rest _) (cl-incf calls) answer)))
      (should (equal '("a-1" "b-2") (efrit-models-candidates)))
      (should (equal '("a-1" "b-2") (efrit-models-candidates)))
      (should (= 1 calls))
      (setq answer nil)
      (should (equal '("a-1" "b-2") (efrit-models-candidates)))
      (should (= 1 calls))
      ;; refresh asks again; an empty answer is cached too
      (should (equal '("a-1" "fb") (efrit-models-candidates t)))
      (should (equal '("a-1" "fb") (efrit-models-candidates)))
      (should (= 2 calls))
      ;; an old cache is asked again
      (setq efrit-models--cache (cons (time-subtract nil 7200) '("old")))
      (efrit-models-candidates)
      (should (= 3 calls))
      ;; nil TTL: every time
      (let ((efrit-models-cache-seconds nil))
        (efrit-models-candidates) (efrit-models-candidates)
        (should (= 5 calls)))))
  ;; the family is the leading word of the model's own name: vendor
  ;; and region prefixes do not count, case does not count
  (should (equal "example" (efrit-models-group-of "azure/Example-Decision-1")))
  (should (equal "example" (efrit-models-group-of "bedrock/vendor/example-decider-v1")))
  (should (equal "claude" (efrit-models-group-of "claude-sonnet-4-5")))
  (should (equal "claude" (efrit-models-group-of "us.anthropic.claude-sonnet-4-5")))
  (should (equal "gpt" (efrit-models-group-of "gpt-5.1")))
  (should (equal "gemini" (efrit-models-group-of "gemini-omni-1.2-flash")))
  (should (equal "deepseek" (efrit-models-group-of "deepseek-ai/DeepSeek-V4.1-Flash-1017")))
  (should (equal "deepseek" (efrit-models-group-of "deepseek-r1-0528")))
  (should (equal "kimi" (efrit-models-group-of "Kimi-K2.6")))
  (should (equal "kimi" (efrit-models-group-of "moonshotai/Kimi-K3.1-Pro")))
  (should (equal "glm" (efrit-models-group-of "zai-org/GLM-5.3")))
  (should (equal "glm" (efrit-models-group-of "glm-5.3")))
  (should (equal "o3" (efrit-models-group-of "o3-batch")))
  (should (equal "o4" (efrit-models-group-of "o4-mini")))
  (should (equal "other" (efrit-models-group-of "1234")))
  ;; an alias: no vendor path, no digit
  (dolist (a '("smart" "fast" "decision" "voice-design" "tts"))
    (should (efrit-models-alias-p a)))
  (dolist (m '("gpt-5.1" "o3-batch" "azure/x" "Kimi-K2.6" "claude-1"))
    (should-not (efrit-models-alias-p m)))
  ;; families and ids in name order, case-insensitive (Qwen/ sorted with the q's)
  (should (equal '(("claude" "claude-1" "claude-2") ("gpt" "gpt-1") ("qwen" "Qwen/Qwen3-7") ("x" "azure/x"))
                 (efrit-models-grouped '("claude-2" "Qwen/Qwen3-7" "gpt-1" "azure/x" "claude-1"))))
  (should (equal '("alpha" "Beta" "gamma") (sort (list "gamma" "Beta" "alpha") #'efrit-models-name<)))
  ;; the menu: flat under the limit, submenus over it, recents on top
  (require 'efrit-agent-settings)
  (require 'efrit-repl-session)
  (with-temp-buffer
    (let* ((efrit-models--cache (cons (current-time) nil))
           (efrit-models--recent '("gpt-2" "claude-2"))
           (efrit-default-model "claude-1")
           ;; `smart' and `fast' are the gateway's aliases: no path, no digit
           (efrit-models-fallback '("claude-2" "smart" "gpt-1" "gpt-2" "azure/x" "fast"))
           (efrit-current-session-id nil)
           (efrit-agent--repl-session (efrit-repl-session-create temporary-file-directory))
           (names (lambda (menu) (delq nil (mapcar (lambda (e) (and (consp e) (symbol-name (car e))))
                                                   (cdr menu))))))
      (let* ((flat (let ((efrit-models-menu-flat-max 12)) (efrit-agent-settings--model-menu)))
             (keys (funcall names flat)))
        (should (member "refresh" keys))
        ;; recents first, most recent on top, under their own keys;
        ;; then the aliases under their label; then the models
        (should (equal '("model:recent:gpt-2" "model:recent:claude-2" "sep-recent"
                         "aliases-label" "model:fast" "model:smart" "sep-aliases")
                       (seq-take keys 7)))
        ;; the label does nothing and is greyed out
        (should (eq 'ignore (lookup-key flat [aliases-label])))
        (should (eq nil (plist-get (nthcdr 3 (cdr (assq 'aliases-label (cdr flat)))) :enable)))
        ;; the rest in name order, without the recents and the aliases
        (should (equal '("model:azure/x" "model:claude-1" "model:gpt-1")
                       (cl-remove-if (lambda (k) (or (string-prefix-p "model:recent:" k) (string-prefix-p "sep-" k)
                                                     (member k '("default" "other" "refresh" "aliases-label" "model:fast" "model:smart"))))
                                     keys))))
      (let* ((grouped (let ((efrit-models-menu-flat-max 2)) (efrit-agent-settings--model-menu)))
             (keys (funcall names grouped)))
        (should (equal '("model:recent:gpt-2" "model:recent:claude-2" "sep-recent"
                         "aliases-label" "model:fast" "model:smart" "sep-aliases")
                       (seq-take keys 7)))
        ;; aliases never form a family
        (should-not (member "group-smart" keys))
        ;; one list in family order: claude ▸, gpt ▸, azure/x (family
        ;; "x", alone, so the model itself, in the same list); a recent
        ;; model stays in its family, so choosing one never moves a family
        (should-not (member "group-x" keys))
        (should (equal '("group-claude" "group-gpt" "model:azure/x" "sep-tail")
                       (seq-take (seq-drop keys 7) 4)))
        (should-not (member "model:gpt-2" keys))
        ;; the submenu holds the models
        ;; `lookup-key' resolves a menu-item binding to its submenu keymap
        (let ((sub (lookup-key grouped [group-gpt])))
          (should (keymapp sub))
          (should (lookup-key sub [model:gpt-1]))
          (should (lookup-key sub [model:gpt-2]))
          (should (lookup-key grouped [group-claude model:claude-2])))))))
