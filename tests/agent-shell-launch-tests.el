;;; agent-shell-launch-tests.el --- Quick launch tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for launch routing and remembering successfully initialized sessions.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell)

(defmacro agent-shell-launch-tests--with-session (&rest body)
  "Run BODY in a shell with an initialized fake ACP client."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (let ((agent-shell--last-launch 'previous-launch)
           (agent-shell-session-strategy 'prompt))
       (setq major-mode 'agent-shell-mode)
       (setq-local comint-last-prompt nil)
       (setq-local agent-shell--state
                   (agent-shell--make-state
                    :buffer (current-buffer)
                    :agent-config (agent-shell-make-agent-config :identifier 'test)))
       (map-put! agent-shell--state :client
                 '((:request-handlers . (ready))
                   (:notification-handlers . (ready))
                   (:error-handlers . (ready))))
       (map-put! agent-shell--state :initialized t)
       (cl-letf (((symbol-function 'agent-shell--update-bootstrapping-fragment) #'ignore)
                 ((symbol-function 'agent-shell--finish-output) #'ignore)
                 ((symbol-function 'agent-shell--shutdown) #'ignore)
                 ((symbol-function 'agent-shell--prompt-input) (lambda () nil))
                 ((symbol-function 'agent-shell--update-header-and-mode-line) #'ignore)
                 ((symbol-function 'agent-shell--display-session-options) #'ignore)
                 ((symbol-function 'agent-shell--render-pending-restore) #'ignore)
                 ((symbol-function 'agent-shell--mcp-servers) (lambda () [])))
         ,@body))))

(ert-deftest agent-shell-launch-remembers-new-after-success-test ()
  "Remember a prompted new action only when initialization finishes."
  (agent-shell-launch-tests--with-session
    (let ((success nil))
      (cl-letf (((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (should (equal (map-elt (plist-get args :request) :method)
                                  "session/new"))
                   (setq success (plist-get args :on-success)))))
        (agent-shell--initiate-new-session
         :shell-buffer (current-buffer)
         :on-session-init (lambda ()
                            (agent-shell--handle :shell-buffer (current-buffer)))))
      (should (eq agent-shell--last-launch 'previous-launch))
      (funcall success '((sessionId . "new-session")))
      (should (eq (map-elt agent-shell--last-launch :strategy) 'new))
      (should-not (map-elt agent-shell--last-launch :session-id))
      (should (eq (map-nested-elt agent-shell--last-launch '(:config :identifier))
                  'test))
      (should (map-elt agent-shell--state :init-finished))
      (setq agent-shell--last-launch 'later-launch)
      (agent-shell--handle :shell-buffer (current-buffer))
      (should (eq agent-shell--last-launch 'later-launch)))))

(ert-deftest agent-shell-launch-failed-new-keeps-history-test ()
  "A failed session request cannot replace launch history."
  (agent-shell-launch-tests--with-session
    (let ((failure nil))
      (cl-letf (((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (setq failure (plist-get args :on-failure))))
                ((symbol-function 'shell-maker-busy) (lambda () nil))
                ((symbol-function 'agent-shell--update-fragment) #'ignore))
        (agent-shell--initiate-new-session
         :shell-buffer (current-buffer) :on-session-init #'ignore)
        (funcall failure '((message . "Startup failed")) nil))
      (should (eq agent-shell--last-launch 'previous-launch))
      (should-not (map-elt agent-shell--state :init-finished)))))

(ert-deftest agent-shell-launch-remembers-selected-session-test ()
  "Remember the selected session rather than silently switching to latest."
  (agent-shell-launch-tests--with-session
    (cl-letf (((symbol-function 'agent-shell--list-sessions)
               (lambda (&rest args)
                 (funcall (plist-get args :on-success)
                          '(((sessionId . "newer")) ((sessionId . "selected"))))))
              ((symbol-function 'agent-shell--prompt-select-session)
               (lambda (sessions) (cadr sessions)))
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (should (equal (map-nested-elt (plist-get args :request)
                                                '(:params sessionId))
                                "selected"))
                 (funcall (plist-get args :on-success) nil))))
      (agent-shell--initiate-session-list-and-load
       :shell-buffer (current-buffer)
       :on-session-init (lambda ()
                          (agent-shell--handle :shell-buffer (current-buffer)))))
    (should (eq (map-elt agent-shell--last-launch :strategy) 'prompt))
    (should (equal (map-elt agent-shell--last-launch :session-id) "selected"))
    (should (equal (map-elt agent-shell--last-launch :cwd)
                   (directory-file-name (expand-file-name default-directory))))))

(ert-deftest agent-shell-launch-cancelled-session-keeps-history-test ()
  "Cancelling session selection leaves the previous successful launch intact."
  (agent-shell-launch-tests--with-session
    (cl-letf (((symbol-function 'agent-shell--list-sessions)
               (lambda (&rest args)
                 (funcall (plist-get args :on-success) nil)))
              ((symbol-function 'agent-shell--prompt-select-session)
               (lambda (_) (signal 'quit nil))))
      (agent-shell--initiate-session-list-and-load
       :shell-buffer (current-buffer)
       :on-session-init (lambda () (ert-fail "Cancelled session initialized"))))
    (should (eq agent-shell--last-launch 'previous-launch))))

(ert-deftest agent-shell-launch-preserves-session-policies-test ()
  "Keep latest/function policies after either a new or resumed session."
  (dolist (strategy (list 'latest (lambda (_context) 'latest)))
    (dolist (action '(new resume))
      (agent-shell-launch-tests--with-session
        (setq agent-shell-session-strategy strategy)
        (map-put! agent-shell--state :launch-action action)
        (map-put! (map-elt agent-shell--state :session) :id "ready")
        (agent-shell--handle :shell-buffer (current-buffer))
        (should (eq (map-elt agent-shell--last-launch :strategy) strategy))
        (should-not (map-elt agent-shell--last-launch :session-id))))))

(ert-deftest agent-shell-launch-explicit-resume-overrides-policy-test ()
  "An explicitly requested session takes precedence over a fixed policy."
  (agent-shell-launch-tests--with-session
    (setq agent-shell-session-strategy 'new)
    (map-put! agent-shell--state :resume-session-id "selected")
    (agent-shell--set-session-from-response :acp-session-id "selected")
    (agent-shell--handle :shell-buffer (current-buffer))
    (should (eq (map-elt agent-shell--last-launch :strategy) 'prompt))
    (should (equal (map-elt agent-shell--last-launch :session-id) "selected"))))

(ert-deftest agent-shell-launch-fork-keeps-history-test ()
  "Forking does not cause quick launch to repeat a fork or its parent."
  (agent-shell-launch-tests--with-session
    (map-put! agent-shell--state :fork-session-id "parent")
    (agent-shell--set-session-from-response :acp-session-id "forked")
    (agent-shell--handle :shell-buffer (current-buffer))
    (should (eq agent-shell--last-launch 'previous-launch))))

(ert-deftest agent-shell-launch-waits-for-defaults-test ()
  "Session creation alone is insufficient if default-model setup is pending."
  (agent-shell-launch-tests--with-session
    (let ((complete nil))
      (map-put! (map-elt agent-shell--state :agent-config)
                :default-model-id (lambda () "model"))
      (map-put! agent-shell--state :launch-action 'new)
      (map-put! (map-elt agent-shell--state :session) :id "ready")
      (cl-letf (((symbol-function 'agent-shell--set-default-model)
                 (lambda (&rest args)
                   (setq complete (plist-get args :on-model-changed)))))
        (agent-shell--handle :shell-buffer (current-buffer)))
      (should (eq agent-shell--last-launch 'previous-launch))
      (should-not (map-elt agent-shell--state :init-finished))
      (funcall complete)
      (should (eq (map-elt agent-shell--last-launch :strategy) 'new)))))

(ert-deftest agent-shell-launch-unavailable-session-keeps-history-test ()
  "A missing remembered session reports failure without replacing history."
  (agent-shell-launch-tests--with-session
    (let ((methods nil))
      (map-put! agent-shell--state :resume-session-id "missing")
      (map-put! agent-shell--state :supports-session-resume t)
      (cl-letf (((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (push (map-elt (plist-get args :request) :method) methods)
                   (funcall (plist-get args :on-failure)
                            '((message . "Session not found")) nil))))
        (agent-shell--initiate-session
         :shell-buffer (current-buffer)
         :on-session-init (lambda ()
                            (ert-fail "Failed session initialized"))))
      (should (equal methods '("session/resume")))
      (should (equal (map-elt agent-shell--state :failure)
                     "Couldn't resume session missing: Session not found"))
      (should-not (map-elt agent-shell--state :init-finished))
      (should (eq agent-shell--last-launch 'previous-launch)))))

(ert-deftest agent-shell-quick-start-retains-custom-config-test ()
  "Keep custom overrides even when the identifier matches a registered agent."
  (let* ((config '((:identifier . codex) (:buffer-name . "Custom Codex")))
         (agent-shell-agent-configs '(((:identifier . codex) (:buffer-name . "Codex"))))
         (agent-shell--last-launch (list (cons :config config) (cons :strategy 'new)))
         (args nil))
    (cl-letf (((symbol-function 'agent-shell--dwim)
               (lambda (&rest values) (setq args values))))
      (agent-shell-quick-start))
    (should (eq (plist-get args :config) config))))

(ert-deftest agent-shell-quick-start-repeats-new-with-context-test ()
  "Repeat a new session in either display mode, preserving context and config."
  (dolist (viewport '(nil t))
    (with-temp-buffer
      (let* ((agent-shell-prefer-viewport-interaction viewport)
             (config (agent-shell-make-agent-config :identifier 'test))
             (agent-shell-agent-configs (list config))
             (agent-shell-preferred-agent-config 'other)
             (agent-shell-session-strategy 'latest)
             (agent-shell--last-launch
              (list (cons :config config) (cons :strategy 'new)
                    (cons :cwd "/old/project")))
             (calls 0)
             (agent-shell-cwd-function (lambda () (setq calls (1+ calls)) "/tmp/"))
             (started nil)
             (displayed nil))
        (cl-letf (((symbol-function 'agent-shell-select-config)
                   (lambda (&rest _) (ert-fail "Unexpected agent picker")))
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest args)
                     (setq started args)
                     (current-buffer)))
                  ((symbol-function 'agent-shell--context)
                   (lambda (&rest _) "source context"))
                  ((symbol-function 'agent-shell--display-and-insert-context)
                   (lambda (buffer text) (setq displayed (list buffer text))))
                  ((symbol-function 'agent-shell--display-viewport-when-ready)
                   (lambda (&rest args)
                     (setq displayed (list (plist-get args :shell-buffer)
                                           (plist-get args :append))))))
          (agent-shell-quick-start))
        (should (eq (plist-get started :config) config))
        (should (eq (plist-get started :session-strategy) 'new))
        (should (plist-get started :new-session))
        (should-not (plist-get started :session-id))
        (should (equal (plist-get started :cwd) "/tmp/"))
        (should (= calls 1))
        (should (equal displayed (list (current-buffer) "source context")))))))

(ert-deftest agent-shell-quick-start-scopes-session-id-to-directory-test ()
  "Only resume a selected session in its own directory, ignoring trailing slash."
  (dolist (directory '("/original/" "/original" "/different/"))
    (let ((agent-shell--last-launch
           '((:config . ((:buffer-name . "Custom"))) (:strategy . prompt)
             (:session-id . "chosen") (:cwd . "/original")))
          (agent-shell-cwd-function (lambda () directory))
          (args nil))
      (cl-letf (((symbol-function 'agent-shell--dwim)
                 (lambda (&rest values) (setq args values))))
        (agent-shell-quick-start))
      (should (equal (plist-get args :cwd) directory))
      (should (eq (plist-get args :session-strategy) 'prompt))
      (should (equal (plist-get args :session-id)
                     (unless (equal directory "/different/") "chosen"))))))

(ert-deftest agent-shell-quick-start-first-use-defaults-test ()
  "Without history, use the configured agent and session strategy."
  (dolist (strategy '(new latest prompt))
    (let* ((agent-shell--last-launch nil)
           (agent-shell-session-strategy strategy)
           (config (agent-shell-make-agent-config :identifier 'test))
           (agent-shell-agent-configs (list config))
           (agent-shell-preferred-agent-config 'test)
           (args nil))
      (cl-letf (((symbol-function 'agent-shell--dwim)
                 (lambda (&rest values) (setq args values)))
                ((symbol-function 'agent-shell-select-config)
                 (lambda (&rest _) (ert-fail "Unexpected agent picker"))))
        (agent-shell-quick-start))
      (should (eq (plist-get args :config) config))
      (should (eq (plist-get args :session-strategy) strategy))
      (should-not (plist-get args :session-id))
      (should-not agent-shell--last-launch))))

(ert-deftest agent-shell-quick-start-first-use-preselect-test ()
  "A preselected agent still offers the picker on first use."
  (let* ((agent-shell--last-launch nil)
         (config (agent-shell-make-agent-config :identifier 'test))
         (agent-shell-agent-configs (list config))
         (agent-shell-preferred-agent-config '(preselect . test))
         (picked nil))
    (cl-letf (((symbol-function 'agent-shell--dwim) #'ignore)
              ((symbol-function 'agent-shell-select-config)
               (lambda (&rest _)
                 (setq picked t)
                 (should (equal agent-shell-preferred-agent-config '(preselect . test)))
                 config)))
      (agent-shell-quick-start))
    (should picked)))

(ert-deftest agent-shell-quick-start-prefix-chooses-again-test ()
  "A prefix bypasses history and fixed defaults without clearing success."
  (let ((agent-shell--last-launch 'previous-launch)
        (agent-shell-preferred-agent-config 'codex)
        (agent-shell-session-strategy 'new)
        (args nil))
    (cl-letf (((symbol-function 'agent-shell-select-config)
               (lambda (&rest _)
                 (should-not agent-shell-preferred-agent-config)
                 '((:buffer-name . "Different"))))
              ((symbol-function 'agent-shell--dwim)
               (lambda (&rest values) (setq args values))))
      (agent-shell-quick-start '(4)))
    (should (equal (plist-get args :config) '((:buffer-name . "Different"))))
    (should (eq (plist-get args :session-strategy) 'prompt))
    (should-not (plist-get args :session-id))
    (should (eq agent-shell--last-launch 'previous-launch))))

(ert-deftest agent-shell-quick-start-cancel-agent-keeps-history-test ()
  "Cancelling the agent picker preserves launch history."
  (let ((agent-shell--last-launch 'previous-launch))
    (cl-letf (((symbol-function 'agent-shell-select-config)
               (lambda (&rest _) (signal 'quit nil))))
      (should (eq (condition-case nil
                      (agent-shell-quick-start t)
                    (quit 'cancelled))
                  'cancelled)))
    (should (eq agent-shell--last-launch 'previous-launch))))

(ert-deftest agent-shell-quick-start-project-override-test ()
  "A switched project outranks the shell from which quick start was called."
  (with-temp-buffer
    (let ((project-current-directory-override "/target/")
          (agent-shell--last-launch
           '((:config . ((:buffer-name . "Custom"))) (:strategy . new)))
          (args nil))
      (setq-local agent-shell--state
                  (agent-shell--make-state :buffer (current-buffer)))
      (cl-letf (((symbol-function 'agent-shell--new-shell-cwd) (lambda () "/target/"))
                ((symbol-function 'agent-shell--dwim)
                 (lambda (&rest values) (setq args values))))
        (agent-shell-quick-start))
      (should (equal (plist-get args :cwd) "/target/")))))

(ert-deftest agent-shell-quick-start-missing-executable-keeps-history-test ()
  "A missing agent executable reports startup failure and preserves history."
  (let* ((config (agent-shell-make-agent-config
                  :buffer-name "Missing" :shell-prompt "Missing> "
                  :client-maker (lambda (_) '((:command . "missing-agent")))))
         (agent-shell--last-launch (list (cons :config config) (cons :strategy 'new)))
         (previous agent-shell--last-launch)
         (shell nil))
    (unwind-protect
        (cl-letf (((symbol-function 'shell-maker-start-v2)
                   (lambda (&rest _)
                     (setq shell (generate-new-buffer " *missing-agent*"))))
                  ((symbol-function 'hack-dir-local-variables-non-file-buffer) #'ignore)
                  ((symbol-function 'executable-find) (lambda (&rest _) nil)))
          (should-error (agent-shell-quick-start))
          (should-not (buffer-live-p shell))
          (should (eq agent-shell--last-launch previous)))
      (when (buffer-live-p shell) (kill-buffer shell)))))

(provide 'agent-shell-launch-tests)

;;; agent-shell-launch-tests.el ends here
