;;; agent-shell-output.el --- Opt-in tool output experiments -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Independent, default-off output experiments.  See OUTPUT-EXPERIMENTS.org.
;; Internal descriptors never cross the ACP transport boundary.

;;; Code:

(require 'map)
(require 'seq)
(require 'subr-x)
(eval-when-compile (require 'cl-lib))

(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")
(declare-function agent-shell--text-change-unsafe-p "agent-shell")
(declare-function agent-shell--render-tool-call-update "agent-shell")
(declare-function agent-shell--tool-call-update-output-markdown "agent-shell")
(declare-function agent-shell-openai--subscribe-output-cleanup "agent-shell-openai")
(defvar agent-shell-openai--terminal-output-snapshots)

(defvar-local agent-shell-output-preview nil
  "Non-nil experiments with bounded head/tail tool previews.
The limit counts Emacs characters, including multibyte characters once.")
(defvar-local agent-shell-output-accumulate nil
  "Non-nil experiments with append-buffer Codex output accumulation.
Full display still materializes output unless another policy is selected.")
(defvar-local agent-shell-output-coalesce nil
  "Non-nil experiments with periodic tool body refreshes.
Ingestion, metadata, permission events and status labels remain immediate.")
(defvar-local agent-shell-output-binary nil
  "Non-nil experiments with NUL-based binary output summaries.
Inspect at most 4096 characters per incoming text segment.  A positive
classification persists until an authoritative replacement or turn end.")
(defvar-local agent-shell-output-deduplicate nil
  "Non-nil experiments with skipping unchanged tool bodies.
Authoritative snapshots require an equality comparison; deltas do not.")
(defvar-local agent-shell-output-fair nil
  "Non-nil experiments with round-robin deferred tool body refreshes.
This prototype schedules one tool per tick.  A single render is still
atomic: it does not guarantee a maximum event-loop stall.  See the measured
drop recommendation in OUTPUT-EXPERIMENTS.org before using it.")
(defvar-local agent-shell-output-store nil
  "Non-nil experiments with file-backed output descriptors.
Display a file link instead of embedding the output; transcripts retain
the full decoded text.  Files expire when the owning shell is killed.")
(defvar-local agent-shell-output-retention nil
  "Non-nil experiments with bounded in-memory output caches.
Evict oldest cached outputs to session files.  Rendered conversation text
is outside this cache budget.  File failures preserve text in memory and
report that the budget could not be enforced.")

(defvar agent-shell-output-preview-limit 8192
  "Maximum source characters in an experimental preview, split head/tail.")
(defvar agent-shell-output-refresh-interval 0.05
  "Seconds between coalesced tool refreshes; always clamped above zero.")
(defvar agent-shell-output-fair-interval 0.01
  "Seconds between experimental round-robin tool refreshes.")
(defvar agent-shell-output-tool-cache-limit 65536
  "Per-tool cache budget in characters, excluding bounded preview metadata.")
(defvar agent-shell-output-session-cache-limit 262144
  "Per-shell cache budget in characters, excluding rendered conversation.")
(defvar agent-shell-output-total-cache-limit 1048576
  "Aggregate experimental cache budget in characters across live shells.")
(defvar agent-shell-output-session-file-limit (* 128 1024 1024)
  "Per-shell artifact quota in decoded characters (at most four bytes each).
Existing linked files are never evicted to make room.  On quota exhaustion,
retain new output in memory and report the failure.")
(defvar agent-shell-output-total-file-limit (* 256 1024 1024)
  "Aggregate artifact quota in decoded characters across live shells.")

(defconst agent-shell-output--switches
  '(agent-shell-output-preview agent-shell-output-accumulate
                               agent-shell-output-coalesce agent-shell-output-binary
                               agent-shell-output-deduplicate agent-shell-output-fair
                               agent-shell-output-store agent-shell-output-retention)
  "Independent experimental policy variables.")
(defvar-local agent-shell-output--directory nil
  "Private local directory for this shell's temporary output files.")
(defvar-local agent-shell-output--objects nil
  "Descriptors owned by this shell, including earlier turns with live links.")
(defvar-local agent-shell-output--subscription nil
  "Lifecycle subscription for this shell's experiments.")
(defvar agent-shell-output--fair-queue nil
  "States awaiting round-robin service; each appears at most once.")
(defvar agent-shell-output--fair-timer nil
  "Timer for the round-robin prototype.")

;; Buffer-local ownership and aggregate accounting must be separate.
(defvar agent-shell-output--all-objects nil
  "All live descriptors, oldest first, for aggregate retention budgets.")

(defun agent-shell-output-settings ()
  "Return effective output experiment settings in the current shell.
Interactively display an alist, for example ((preview) (accumulate . t))."
  (interactive)
  (let ((settings (mapcar (lambda (variable)
                            (cons variable (and (symbol-value variable) t)))
                          agent-shell-output--switches)))
    (when (called-interactively-p 'interactive) (message "%S" settings))
    settings))

(defun agent-shell-output--enabled-p ()
  "Return non-nil when any output experiment is enabled here."
  (seq-some #'symbol-value agent-shell-output--switches))

(defun agent-shell-output--subscribe ()
  "Arrange lifecycle handling for experiments in the current shell."
  (unless agent-shell-output--subscription
    (setq agent-shell-output--subscription
          (agent-shell-subscribe-to
           :shell-buffer (current-buffer)
           :on-event
           (lambda (event)
             (let ((state (agent-shell--state)))
               (pcase (map-elt event :event)
                 ((or 'turn-complete 'input-submitted 'error)
                  (agent-shell-output--flush state)
                  (agent-shell-output--finalize state)
                  (when (eq (map-elt event :event) 'input-submitted)
                    (map-put! state :output-generation (1+ (map-elt state :output-generation)))))
                 ((or 'session-selected 'session-restored 'init-session 'clean-up)
                  (agent-shell-output--cancel state)
                  (agent-shell-output--finalize state)
                  (map-put! state :output-generation (1+ (map-elt state :output-generation)))))))))
    (add-hook 'kill-buffer-hook #'agent-shell-output--dispose nil t)))

(defun agent-shell-output--finalize (state)
  "Release STATE's turn caches while preserving session output access."
  (dolist (entry (map-elt state :output-tools))
    (agent-shell-output--spill (cdr entry) t))
  (map-put! state :output-tools nil))

(defun agent-shell-output--make (state id codex)
  "Create an output descriptor in STATE for tool ID and delta flag CODEX."
  (agent-shell-output--subscribe)
  (let ((object (list (cons :id id) (cons :owner (current-buffer))
                      (cons :codex codex) (cons :revision 0) (cons :size 0)
                      (cons :request-count (map-elt state :request-count))
                      (cons :session-id (map-nested-elt state '(:session :id)))
                      (cons :generation (map-elt state :output-generation))
                      (cons :retention (and agent-shell-output-retention t))
                      (cons :data "") (cons :buffer nil) (cons :file nil)
                      (cons :file-size 0) (cons :error nil) (cons :missing nil) (cons :binary nil)
                      (cons :head "") (cons :tail "") (cons :fenced nil)
                      (cons :preview-limit nil)
                      (cons :display-key nil))))
    (push object agent-shell-output--objects)
    (setq agent-shell-output--all-objects
          (append agent-shell-output--all-objects (list object)))
    (setf (map-elt (map-elt state :output-tools) id) object)
    object))

(defun agent-shell-output--cached-size (object)
  "Return OBJECT's in-memory source size, excluding preview metadata."
  (cond ((buffer-live-p (map-elt object :buffer))
         (with-current-buffer (map-elt object :buffer) (buffer-size)))
        ((stringp (map-elt object :data)) (length (map-elt object :data)))
        (t 0)))

(defun agent-shell-output--read (object)
  "Read OBJECT's complete decoded output on demand.
For example, appended segments \"hello\" and \" world\" yield \"hello world\"."
  (when (map-elt object :missing)
    (error "Full decoded output unavailable: backing file was removed"))
  (cond ((buffer-live-p (map-elt object :buffer))
         (with-current-buffer (map-elt object :buffer)
           (buffer-substring-no-properties (point-min) (point-max))))
        ((stringp (map-elt object :data)) (map-elt object :data))
        ((map-elt object :file)
         (with-temp-buffer
           (let ((coding-system-for-read 'utf-8-unix))
             (insert-file-contents (map-elt object :file)))
           (buffer-string)))
        (t (error "Tool output is no longer available"))))

(defun agent-shell-output--file-total (&optional owner)
  "Return reserved artifact characters, optionally restricted to OWNER."
  (seq-reduce (lambda (total object)
                (+ total (if (or (null owner) (eq owner (map-elt object :owner)))
                             (map-elt object :file-size) 0)))
              agent-shell-output--all-objects 0))

(defun agent-shell-output--write (object text append)
  "Write TEXT to OBJECT's artifact, optionally APPEND; report failures.
Return non-nil only when the file contains the complete current output."
  (condition-case err
      (let* ((old-size (map-elt object :file-size))
             (new-size (+ (if append old-size 0) (length text)))
             (growth (- new-size old-size)))
        (when (or (> (+ (agent-shell-output--file-total (current-buffer)) growth)
                     agent-shell-output-session-file-limit)
                  (> (+ (agent-shell-output--file-total) growth)
                     agent-shell-output-total-file-limit))
          (error "Output artifact quota exceeded; keeping output in memory"))
        (unless agent-shell-output--directory
          (let ((default-directory temporary-file-directory))
            (setq agent-shell-output--directory (make-temp-file "agent-shell-output-" t)))
          (set-file-modes agent-shell-output--directory #o700))
        (unless (map-elt object :file)
          (map-put! object :file
                    (make-temp-file (expand-file-name "tool-" agent-shell-output--directory)))
          (set-file-modes (map-elt object :file) #o600))
        (let ((coding-system-for-write 'utf-8-unix)
              (write-region-inhibit-fsync t))
          (write-region text nil (map-elt object :file) append 'silent))
        (map-put! object :file-size new-size)
        (map-put! object :error nil)
        t)
    (error
     (map-put! object :error (error-message-string err))
     nil)))

(defun agent-shell-output--spill (object &optional release)
  "Preserve OBJECT in a private file; RELEASE its memory cache on success."
  (when (and (not (map-elt object :missing)) (not (map-elt object :error))
             (or (and (map-elt object :file)
                      (= (map-elt object :file-size) (map-elt object :size)))
                 (agent-shell-output--write object (agent-shell-output--read object) nil)))
    (when release
      (when (buffer-live-p (map-elt object :buffer)) (kill-buffer (map-elt object :buffer)))
      (map-put! object :buffer nil)
      (map-put! object :data nil))
    t))

(defun agent-shell-output--enforce-retention (object)
  "Apply independent cache budgets after updating OBJECT."
  (when agent-shell-output-retention
    (when (> (agent-shell-output--cached-size object) agent-shell-output-tool-cache-limit)
      (agent-shell-output--spill object t))
    (let ((session-size (seq-reduce
                         (lambda (size item) (+ size (agent-shell-output--cached-size item)))
                         (seq-filter (lambda (item) (map-elt item :retention)) agent-shell-output--objects) 0))
          (total-size (seq-reduce
                       (lambda (size item) (+ size (agent-shell-output--cached-size item)))
                       (seq-filter (lambda (item) (map-elt item :retention)) agent-shell-output--all-objects) 0)))
      (dolist (item agent-shell-output--all-objects)
        (when (and (map-elt item :retention)
                   (or (> total-size agent-shell-output-total-cache-limit)
                       (and (eq (map-elt item :owner) (current-buffer))
                            (> session-size agent-shell-output-session-cache-limit)))
                   (buffer-live-p (map-elt item :owner)))
          (let ((size (agent-shell-output--cached-size item)))
            (when (with-current-buffer (map-elt item :owner)
                    (agent-shell-output--spill item t))
              (setq total-size (- total-size size))
              (when (eq (map-elt item :owner) (current-buffer))
                (setq session-size (- session-size size))))))))))

(defun agent-shell-output--binary-p (text)
  "Check at most 4096 TEXT characters for NUL, sampling both ends.
Unicode, ANSI escapes and occasional non-NUL controls do not classify."
  (or (string-search "\0" (substring text 0 (min 2048 (length text))))
      (and (> (length text) 2048)
           (string-search "\0" (substring text (max 2048 (- (length text) 2048)))))))

(defun agent-shell-output--ensure-preview (object)
  "Refresh OBJECT's bounded cache to match the current presentation limit."
  (when (and agent-shell-output-preview (not (map-elt object :missing))
             (not (equal (map-elt object :preview-limit) agent-shell-output-preview-limit)))
    (let* ((text (agent-shell-output--read object))
           (limit (max 2 agent-shell-output-preview-limit))
           (head-size (/ limit 2))
           (tail-size (- limit head-size)))
      (map-put! object :head (substring text 0 (min head-size (length text))))
      (map-put! object :tail (substring text (max 0 (- (length text) tail-size))))
      (map-put! object :preview-limit agent-shell-output-preview-limit))))

(defun agent-shell-output--ingest (object text replace)
  "Ingest TEXT into OBJECT; REPLACE means an authoritative snapshot.
Return OBJECT.  Only append-buffer mode avoids full legacy copies."
  (when replace
    (map-put! object :missing nil)
    (map-put! object :error nil))
  (when (and (not replace) (map-elt object :file)
             (not (file-readable-p (map-elt object :file)))
             (= (agent-shell-output--cached-size object) 0)
             (> (map-elt object :size) 0))
    (map-put! object :missing t)
    (map-put! object :error "Backing file was removed; preceding output unavailable")
    (map-put! object :file nil)
    (map-put! object :file-size 0)
    (map-put! object :data ""))
  (unless (and replace agent-shell-output-deduplicate
               (or (stringp (map-elt object :data)) (buffer-live-p (map-elt object :buffer))
                   (and (map-elt object :file) (file-readable-p (map-elt object :file))))
               (= (length text) (map-elt object :size))
               (equal text (agent-shell-output--read object)))
    (unless replace (agent-shell-output--ensure-preview object))
    (when replace (map-put! object :preview-limit agent-shell-output-preview-limit))
    (let* ((old-size (map-elt object :size))
           (file-only (and (map-elt object :file) (null (map-elt object :data))
                           (not (buffer-live-p (map-elt object :buffer)))))
           (new-size (+ (if replace 0 old-size) (length text)))
           (limit (max 2 agent-shell-output-preview-limit))
           (head-size (/ limit 2))
           (tail-size (- limit head-size)))
      (when replace (map-put! object :binary nil))
      (when (and agent-shell-output-binary (agent-shell-output--binary-p text))
        (map-put! object :binary t))
      (when agent-shell-output-preview
        (map-put! object :head
                  (if replace (substring text 0 (min head-size (length text)))
                    (concat (map-elt object :head)
                            (substring text 0 (min (max 0 (- head-size old-size)) (length text))))))
        (map-put! object :tail
                  (if (or replace (>= (length text) tail-size))
                      (substring text (max 0 (- (length text) tail-size)))
                    (let ((tail (concat (map-elt object :tail) text)))
                      (substring tail (max 0 (- (length tail) tail-size)))))))
      (let ((file-error (map-elt object :error)))
        (cond
         (file-only
          ;; Capture the old source before attempting an append that could fail.
          ;; Quota failure is known before writing, so a failed append leaves it.
          (unless (agent-shell-output--write object text (not replace))
            (map-put! object :data
                      (if replace text
                        (concat (substring (agent-shell-output--read object) 0 old-size) text)))))
         (agent-shell-output-accumulate
          (unless (buffer-live-p (map-elt object :buffer))
            (let ((buffer (generate-new-buffer " *agent-shell tool output*")))
              (with-current-buffer buffer
                (setq buffer-undo-list t)
                (insert (or (map-elt object :data) "")))
              (map-put! object :buffer buffer)
              (map-put! object :data nil)))
          (with-current-buffer (map-elt object :buffer)
            (when replace (erase-buffer))
            (goto-char (point-max))
            (insert text)))
         ((map-elt object :missing)
          (map-put! object :data (concat (map-elt object :data) text)))
         (t
          (map-put! object :data
                    (if replace text (concat (agent-shell-output--read object) text)))))
        (map-put! object :size new-size)
        (map-put! object :revision (1+ (map-elt object :revision)))
        (when (and (map-elt object :file) (not file-only))
          (if file-error
              (agent-shell-output--write object (agent-shell-output--read object) nil)
            (agent-shell-output--write object text (not replace)))))
      (when (or agent-shell-output-store (and agent-shell-output-binary (map-elt object :binary))
                (and agent-shell-output-preview (> new-size limit)))
        (agent-shell-output--spill object agent-shell-output-store))
      (agent-shell-output--enforce-retention object)))
  object)

(defun agent-shell-output--source-link (object)
  "Describe full decoded output access for OBJECT, including failures."
  (when (and (map-elt object :file) (not (file-readable-p (map-elt object :file))))
    (map-put! object :error "Backing output file is unavailable"))
  (cond
   ((map-elt object :missing)
    "Full decoded output unavailable: backing file was removed")
   ((and (not (map-elt object :error)) (agent-shell-output--spill object))
    (format "[Full decoded output; expires when shell closes](%s)" (map-elt object :file)))
   ((> (agent-shell-output--cached-size object) 0)
    (format "Full output retained in memory; file unavailable: %s. Use agent-shell-output-open."
            (or (map-elt object :error) "unknown storage failure")))
   (t (format "Full decoded output unavailable: %s" (map-elt object :error)))))

(defun agent-shell-output--display (object &optional full)
  "Return OBJECT's display text, or complete text when FULL is non-nil.
For example, a 100-character source with limit 20 shows 10 head and tail
characters plus an explicit 80-character omission notice and file link."
  (unless full (agent-shell-output--ensure-preview object))
  (let* ((size (map-elt object :size))
         (suppressed (and (not full)
                          (or agent-shell-output-store
                              (and agent-shell-output-binary (map-elt object :binary))
                              (and agent-shell-output-preview
                                   (> size (max 2 agent-shell-output-preview-limit))))))
         (text
          (cond
           ((and suppressed agent-shell-output-binary (map-elt object :binary))
            (format "Binary-like decoded tool output (%d characters).\n\n%s"
                    size (agent-shell-output--source-link object)))
           ((and suppressed agent-shell-output-store)
            (format "Tool output stored separately (%d characters).\n\n%s"
                    size (agent-shell-output--source-link object)))
           (suppressed
            (format "%s\n\n[%d characters omitted]\n\n%s\n\n%s"
                    (map-elt object :head)
                    (- size (length (map-elt object :head)) (length (map-elt object :tail)))
                    (map-elt object :tail) (agent-shell-output--source-link object)))
           (t (condition-case err (agent-shell-output--read object)
                (error (format "Full decoded output unavailable: %s" (error-message-string err))))))))
    (concat
     (if (and (map-elt object :fenced) (not suppressed) (not (string-empty-p text)))
         (format "```\n%s\n```" (string-trim-right text "\n+"))
       text)
     (when (and (not full) (not suppressed) (map-elt object :error))
       (format "\n\nOutput cache budget/storage failure: %s" (map-elt object :error))))))

(defun agent-shell-output-open ()
  "Inspect complete decoded tool output from this shell on demand.
Also works when preservation files failed but output remains in memory.
This explicitly materializes the selected output and may allocate heavily."
  (interactive)
  (let* ((choices (seq-map-indexed
                   (lambda (object index)
                     (cons (format "%s (%d characters; %d)" (map-elt object :id)
                                   (map-elt object :size) index) object))
                   agent-shell-output--objects))
         (object (cdr (assoc (completing-read "Tool output: " choices nil t) choices))))
    (unless object (user-error "No experimental tool output in this shell"))
    (let ((text (agent-shell-output--read object))
          (buffer (generate-new-buffer "*Tool output*")))
      (with-current-buffer buffer (insert text) (goto-char (point-min)) (special-mode))
      (pop-to-buffer buffer))))

(cl-defun agent-shell-output--adapt (&key state acp-notification codex)
  "Attach internal output descriptors to STATE's ACP-NOTIFICATION.
CODEX enables terminal delta accumulation and snapshot replacement.
Unmodified notifications pass through when all experiments are disabled.
Session restore recording uses the legacy adapter to keep replay immutable."
  (when-let* (((agent-shell-output--enabled-p))
              ((not (map-elt state :pending-restore)))
              ((equal (map-elt acp-notification 'method) "session/update"))
              (update (map-nested-elt acp-notification '(params update)))
              ((equal (map-elt update 'sessionUpdate) "tool_call_update"))
              (id (map-elt update 'toolCallId))
              ((stringp id))
              ((not (map-elt update :output))))
    (let* ((saved (map-nested-elt state (list :tool-calls id :output)))
           (candidate (or (map-elt (map-elt state :output-tools) id) saved))
           (object (and candidate
                        (equal (map-elt candidate :request-count) (map-elt state :request-count))
                        (equal (map-elt candidate :generation) (map-elt state :output-generation))
                        (equal (map-elt candidate :session-id) (map-nested-elt state '(:session :id)))
                        candidate))
           (delta (and codex (map-nested-elt update '(_meta terminal_output_delta data))))
           (present (or (map-elt update 'content)
                        (stringp (map-nested-elt update '(rawOutput formatted_output)))))
           (snapshot (when present (agent-shell--tool-call-update-output-markdown update)))
           (replace (and present (or (not (string-empty-p snapshot))
                                     (seq-some (lambda (item)
                                                 (stringp (map-nested-elt item '(content text))))
                                               (map-elt update 'content))
                                     (stringp (map-nested-elt update '(rawOutput formatted_output)))))))
      (when (or object (stringp delta) replace)
        (unless object (setq object (agent-shell-output--make state id codex)))
        (setf (map-elt (map-elt state :output-tools) id) object)
        (cond
         (replace
          (map-put! object :fenced nil)
          (agent-shell-output--ingest object snapshot t))
         ((stringp delta)
          (map-put! object :fenced t)
          (agent-shell-output--ingest object delta nil)))
        (setf (alist-get :output (alist-get 'update (alist-get 'params acp-notification))) object)
        ;; Keep diffs and resource metadata, but do not retain full text twice.
        (setf (alist-get 'content (alist-get 'update (alist-get 'params acp-notification)))
              (seq-remove (lambda (item) (equal (map-nested-elt item '(content type)) "text"))
                          (map-elt update 'content)))
        (setf (alist-get 'rawOutput (alist-get 'update (alist-get 'params acp-notification))) nil))))
  acp-notification)

(defun agent-shell-output--cancel (state)
  "Cancel pending experimental rendering in STATE."
  (when (timerp (map-elt state :output-timer)) (cancel-timer (map-elt state :output-timer)))
  (map-put! state :output-timer nil)
  (map-put! state :output-pending nil)
  (setq agent-shell-output--fair-queue (delq state agent-shell-output--fair-queue))
  (when (and (null agent-shell-output--fair-queue) agent-shell-output--fair-timer)
    (cancel-timer agent-shell-output--fair-timer)
    (setq agent-shell-output--fair-timer nil)))

(defun agent-shell-output--render (state notification)
  "Render NOTIFICATION's latest tool body in STATE."
  (when (and (buffer-live-p (map-elt state :buffer))
             (or (not (map-nested-elt notification '(params update :output)))
                 (and (equal (map-nested-elt notification '(params update :output :request-count))
                             (map-elt state :request-count))
                      (equal (map-nested-elt notification '(params update :output :generation))
                             (map-elt state :output-generation))
                      (equal (map-nested-elt notification '(params update :output :session-id))
                             (map-nested-elt state '(:session :id))))))
    (with-current-buffer (map-elt state :buffer)
      (condition-case err
          (agent-shell--render-tool-call-update :state state :acp-notification notification)
        (error (message "Tool output refresh failed for %s: %s"
                        (map-nested-elt notification '(params update toolCallId))
                        (error-message-string err)))))))

(defun agent-shell-output--flush (state)
  "Flush STATE's pending experimental tool bodies, respecting redisplay."
  (if (agent-shell--text-change-unsafe-p)
      (when (map-elt state :output-pending) (agent-shell-output--arm state))
    (let ((pending (map-elt state :output-pending)))
      (agent-shell-output--cancel state)
      (dolist (entry pending) (agent-shell-output--render state (cdr entry))))))

(defun agent-shell-output--fair-tick ()
  "Service one tool from one shell in the round-robin prototype."
  (setq agent-shell-output--fair-timer nil)
  (when-let* ((state (pop agent-shell-output--fair-queue)))
    (when (buffer-live-p (map-elt state :buffer))
      (with-current-buffer (map-elt state :buffer)
        (unless (agent-shell--text-change-unsafe-p)
          (when-let* ((entry (pop (alist-get :output-pending state))))
            (agent-shell-output--render state (cdr entry))))
        (when (map-elt state :output-pending)
          (setq agent-shell-output--fair-queue
                (append agent-shell-output--fair-queue (list state)))))))
  (when agent-shell-output--fair-queue
    (setq agent-shell-output--fair-timer
          (run-at-time (max 0.001 agent-shell-output-fair-interval) nil
                       #'agent-shell-output--fair-tick))))

(defun agent-shell-output--arm (state)
  "Schedule pending work for STATE without postponing an existing timer."
  (if agent-shell-output-fair
      (progn
        (unless (memq state agent-shell-output--fair-queue)
          (setq agent-shell-output--fair-queue (append agent-shell-output--fair-queue (list state))))
        (unless agent-shell-output--fair-timer
          (setq agent-shell-output--fair-timer
                (run-at-time (max 0.001 agent-shell-output-fair-interval) nil
                             #'agent-shell-output--fair-tick))))
    (unless (map-elt state :output-timer)
      (map-put! state :output-timer
                (run-at-time
                 (max 0.001 agent-shell-output-refresh-interval) nil
                 (lambda ()
                   (map-put! state :output-timer nil)
                   (when (buffer-live-p (map-elt state :buffer))
                     (with-current-buffer (map-elt state :buffer)
                       (agent-shell-output--flush state)))))))))

(defun agent-shell-output--dispatch (state notification)
  "Apply independent rendering experiments to STATE's NOTIFICATION."
  (let* ((update (map-nested-elt notification '(params update)))
         (object (map-elt update :output))
         (id (map-elt update 'toolCallId))
         (terminal (member (map-elt update 'status) '("completed" "failed")))
         (key (and object
                   (list (map-elt object :revision) (map-elt object :fenced) (agent-shell-output-settings)
                         agent-shell-output-preview-limit
                         (map-nested-elt state (list :tool-calls id :content))
                         (map-nested-elt state (list :tool-calls id :diffs))
                         (map-nested-elt state (list :tool-calls id :command))
                         (map-nested-elt state (list :tool-calls id :raw-input)))))
         (unchanged (and object agent-shell-output-deduplicate
                         (equal key (map-elt object :display-key)))))
    (cond
     ((or unchanged (and object (or agent-shell-output-coalesce agent-shell-output-fair)))
      (agent-shell--render-tool-call-update :state state :acp-notification notification
                                            :labels-only (if (and unchanged terminal) 'transcript t))
      (unless unchanged
        (setf (map-elt (map-elt state :output-pending) id) notification)
        (if terminal (agent-shell-output--flush state) (agent-shell-output--arm state))))
     (t (agent-shell--render-tool-call-update :state state :acp-notification notification)))
    (when object (map-put! object :display-key key))))

(defun agent-shell-output-refresh ()
  "Explicitly refresh live experimental tool bodies in the current shell.
Use after changing presentation settings; identical bodies are reconsidered."
  (interactive)
  (let ((state (agent-shell--state)))
    (agent-shell-output--flush state)
    (dolist (entry (map-elt state :output-tools))
      (map-put! (cdr entry) :display-key nil)
      (agent-shell-output--dispatch
       state `((params (update (toolCallId . ,(car entry)) (:output . ,(cdr entry)))))))))

(defun agent-shell-output-disable ()
  "Flush output, migrate live Codex sources and disable all experiments.
This can materialize large outputs once.  Existing file links remain valid
until the shell closes.  Prefer choosing switches before starting a shell."
  (interactive)
  (let ((state (agent-shell--state)))
    (agent-shell-output--flush state)
    (when (and (null agent-shell-openai--terminal-output-snapshots)
               (seq-some (lambda (entry) (map-elt (cdr entry) :codex))
                         (map-elt state :output-tools)))
      (agent-shell-openai--subscribe-output-cleanup))
    (dolist (entry (map-elt state :output-tools))
      (when (map-elt (cdr entry) :codex)
        (setf (map-elt agent-shell-openai--terminal-output-snapshots (car entry))
              (agent-shell-output--read (cdr entry)))))
    (dolist (variable agent-shell-output--switches) (set variable nil))
    (agent-shell-output--finalize state)))

(defun agent-shell-output--dispose ()
  "Release this shell's experimental timers, buffers and temporary files.
Only files owned by the private directory are deleted.  Links explicitly
advertise that they expire when the owning shell closes."
  (when agent-shell-output--subscription
    (agent-shell-unsubscribe :subscription agent-shell-output--subscription)
    (setq agent-shell-output--subscription nil))
  (agent-shell-output--cancel (agent-shell--state))
  (dolist (object agent-shell-output--objects)
    (when (buffer-live-p (map-elt object :buffer)) (kill-buffer (map-elt object :buffer)))
    (setq agent-shell-output--all-objects (delq object agent-shell-output--all-objects)))
  (setq agent-shell-output--objects nil)
  (when agent-shell-output--directory
    (when (file-directory-p agent-shell-output--directory)
      (delete-directory agent-shell-output--directory t))
    (setq agent-shell-output--directory nil)))

(provide 'agent-shell-output)
;;; agent-shell-output.el ends here
