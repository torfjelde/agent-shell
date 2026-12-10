;;; agent-shell-launch.el --- Quick launch helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez

;; Author: Alvaro Ramirez https://xenodium.com
;; URL: https://github.com/xenodium/agent-shell

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Remember successful launches for `agent-shell-quick-start'.

;;; Code:

(require 'map)

(defvar agent-shell--state)
(defvar agent-shell-preferred-agent-config)
(defvar agent-shell-session-strategy)
(defvar project-current-directory-override)

(declare-function agent-shell--auto-preferred-config "agent-shell")
(declare-function agent-shell--dwim "agent-shell")
(declare-function agent-shell--new-shell-cwd "agent-shell-project")
(declare-function agent-shell-cwd "agent-shell-project")
(declare-function agent-shell-select-config "agent-shell")

(defvar agent-shell--last-launch nil
  "Last successfully initialized launch in this Emacs process.
An alist holding :config, :strategy, :session-id and :cwd.  A session
ID is only reused in the directory where it was selected.")

(defun agent-shell--remember-launch ()
  "Remember the current shell's successfully initialized launch.

A prompted new session records the `new' strategy; a prompted resume
records its session ID.  Preserve `latest' and function strategies.
Forks do not replace the previous launch."
  (when-let* ((config (map-elt agent-shell--state :agent-config))
              (session-id (map-nested-elt agent-shell--state '(:session :id)))
              (action (map-elt agent-shell--state :launch-action))
              ((memq action '(new resume)))
              ((not (map-elt agent-shell--state :fork-session-id))))
    (let ((strategy
           (cond ((and (not (map-elt agent-shell--state :resume-session-id))
                       (or (eq agent-shell-session-strategy 'latest)
                           (functionp agent-shell-session-strategy)))
                  agent-shell-session-strategy)
                 ((eq action 'new) 'new)
                 (t 'prompt))))
      (setq agent-shell--last-launch
            (list (cons :config config)
                  (cons :strategy strategy)
                  (cons :session-id (when (eq strategy 'prompt) session-id))
                  (cons :cwd (directory-file-name
                              (expand-file-name default-directory))))))))

(defun agent-shell--quick-start (choose)
  "Launch the previous agent and startup action, or prompt when CHOOSE.

For example, after selecting Codex and a new session, calling this
with nil starts a fresh Codex session in the current project.

History takes precedence over fixed defaults.  With no history, use
`agent-shell-preferred-agent-config' and `agent-shell-session-strategy'.
CHOOSE bypasses history and fixed defaults.  An explicitly selected
session is only resumed in its original directory; elsewhere prompt
for a session with the remembered agent."
  (let* ((launch (unless choose agent-shell--last-launch))
         (config (map-elt launch :config))
         (cwd (if project-current-directory-override
                  (agent-shell--new-shell-cwd)
                (agent-shell-cwd)))
         (agent-shell-preferred-agent-config
          (unless choose agent-shell-preferred-agent-config)))
    (agent-shell--dwim
     :new-shell t
     :config (or config
                 (agent-shell--auto-preferred-config)
                 (agent-shell-select-config :prompt "Start new agent: ")
                 (user-error "No agent config found"))
     :cwd cwd
     :session-strategy (cond (choose 'prompt)
                             (launch (map-elt launch :strategy))
                             (t agent-shell-session-strategy))
     :session-id (when (equal (map-elt launch :cwd)
                              (directory-file-name (expand-file-name cwd)))
                   (map-elt launch :session-id)))))

(provide 'agent-shell-launch)

;;; agent-shell-launch.el ends here
