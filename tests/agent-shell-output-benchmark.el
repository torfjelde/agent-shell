;;; agent-shell-output-benchmark.el --- Explicit output benchmarks -*- lexical-binding: t; -*-

;;; Commentary:
;; Load this file explicitly; it is deliberately outside make test's glob.
;; See OUTPUT-EXPERIMENTS.org for commands and measurement limitations.

;;; Code:

(require 'agent-shell)
(require 'benchmark)
(require 'cl-lib)

(defconst agent-shell-output-benchmark--switches
  '((preview . agent-shell-output-preview)
    (accumulate . agent-shell-output-accumulate)
    (coalesce . agent-shell-output-coalesce)
    (binary . agent-shell-output-binary)
    (deduplicate . agent-shell-output-deduplicate)
    (fair . agent-shell-output-fair)
    (store . agent-shell-output-store)
    (retention . agent-shell-output-retention))
  "Independent experimental switches used by the benchmark.")

(defun agent-shell-output-benchmark--heap (stats)
  "Return live heap bytes from garbage collection STATS."
  (seq-reduce (lambda (total row) (+ total (* (nth 1 row) (nth 2 row))))
              stats 0))

(defun agent-shell-output-benchmark--cpu ()
  "Return Emacs process CPU seconds, when supported by the host."
  (let ((attributes (process-attributes (emacs-pid))))
    (+ (float-time (alist-get 'utime attributes))
       (float-time (alist-get 'stime attributes)))))

(defun agent-shell-output-benchmark--distribution (samples)
  "Return latency percentiles from SAMPLES in milliseconds."
  (let ((ordered (sort (copy-sequence samples) #'<)))
    (mapcar (lambda (percentile)
              (cons percentile (* 1000 (or (nth (min (1- (length ordered))
                                                     (floor (* percentile (length ordered))))
                                                ordered)
                                           0))))
            '(0.5 0.95 0.99 1.0))))

(cl-defun agent-shell-output-benchmark-run (&key switches (count 128) (width 1024)
                                                 (workload 'multiline) (sessions 1)
                                                 render ingest-only)
  "Measure COUNT tool notifications of at most WIDTH characters.

SWITCHES is the list of enabled policies.
WORKLOAD is multiline, giant-line, binary, snapshots, status, or interleaved.
SESSIONS buffers receive round-robin updates.  INGEST-ONLY omits consumers
and final transcript creation to isolate accumulation.  RENDER enables real
fragment insertion and markdown rendering; otherwise only body preparation
is timed.
For example, :count 128 :width 1024 generates 128 Ki characters per tool.

Return an alist of settings, wall/CPU/GC time, allocation estimates, retained
heap, refresh counts, handler stalls and a periodic timer latency proxy.
No live agent, executable output, or user buffer is involved."
  (let ((bindings (mapcar (lambda (entry) (cons (cdr entry) (memq (car entry) switches)))
                          agent-shell-output-benchmark--switches))
        (chunk (if (eq workload 'multiline)
                   (mapconcat (lambda (_) (make-string 63 ?x))
                              (number-sequence 1 (max 1 (/ width 64))) "\n")
                 (make-string width ?x)))
        buffers stalls timer-lags timer expected
        (refreshes 0) (prepared-characters 0) (transcript-characters 0)
        (body-characters 0) (artifact-bytes 0) (source-buffer-characters 0)
        (cache-characters 0) (ingest-seconds 0) (consumer-seconds 0)
        (final-seconds 0) result)
    (when (eq workload 'binary)
      (aset chunk 0 0))
    (unwind-protect
        (cl-progv (mapcar #'car bindings) (mapcar #'cdr bindings)
          (dotimes (_ sessions)
            (let ((buffer (generate-new-buffer " *output benchmark*")))
              (push buffer buffers)
              (with-current-buffer buffer
                (setq major-mode 'agent-shell-mode)
                (setq-local agent-shell--state
                            (agent-shell--make-state
                             :buffer buffer :agent-config (agent-shell-openai-make-codex-config))))))
          (let* ((heap-before (agent-shell-output-benchmark--heap (garbage-collect)))
                 (allocation-before (memory-use-counts))
                 (gc-before gcs-done) (gc-time-before gc-elapsed)
                 (cpu-before (agent-shell-output-benchmark--cpu))
                 (started (float-time)))
            (setq expected (+ started 0.01)
                  timer (run-at-time
                         0.01 0.01
                         (lambda ()
                           (push (max 0 (- (float-time) expected)) timer-lags)
                           (setq expected (+ (float-time) 0.01)))))
            (cl-letf (((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
                      ((symbol-function 'agent-shell--delete-fragment) #'ignore)
                      ((symbol-function 'agent-shell--refresh-activity-group-header) #'ignore)
                      ((symbol-function 'agent-shell--sync-activity-group-fold) #'ignore)
                      ((symbol-function 'agent-shell--append-transcript)
                       (lambda (&rest args)
                         (setq transcript-characters
                               (+ transcript-characters (length (plist-get args :text))))))
                      ((symbol-function 'agent-shell--update-fragment)
                       (lambda (&rest args)
                         (when-let* ((body (plist-get args :body)))
                           (setq refreshes (1+ refreshes)
                                 prepared-characters (+ prepared-characters (length body)))
                           (when render
                             (let ((inhibit-read-only t))
                               (agent-shell-ui-update-fragment
                                (agent-shell-ui-make-fragment-model
                                 :namespace-id 0 :block-id (plist-get args :block-id)
                                 :body body) :expanded t :no-undo t)
                               (agent-shell-markdown-replace-markup)))))))
              (dotimes (index count)
                (with-current-buffer (nth (mod index sessions) buffers)
                  (let* ((tool (if (eq workload 'interleaved) (format "tool-%d" (mod index 3)) "tool"))
                         (update (cond
                                  ((and (eq workload 'status) (> index 0))
                                   '((status . "in_progress")))
                                  ((eq workload 'snapshots)
                                   `((rawOutput (formatted_output . ,(copy-sequence chunk)))))
                                  (t `((_meta (terminal_output_delta (data . ,chunk)))))))
                         (start (float-time))
                         (notification (agent-shell--adapt-notification
                                        :state agent-shell--state
                                        :acp-notification
                                        `((method . "session/update")
                                          (params (update (sessionUpdate . "tool_call_update")
                                                          (toolCallId . ,tool) ,@update)))))
                         (adapted (float-time)))
                    (setq ingest-seconds (+ ingest-seconds (- adapted start)))
                    (unless ingest-only
                      (agent-shell--on-notification :state agent-shell--state :acp-notification notification))
                    (setq consumer-seconds (+ consumer-seconds (- (float-time) adapted)))
                    (push (- (float-time) start) stalls)))
                (when (zerop (mod (1+ index) 32))
                  (accept-process-output nil 0.001)))
              (dolist (buffer buffers)
                (with-current-buffer buffer
                  (let ((final-start (float-time)))
                    (unless ingest-only
                      (dolist (tool (if (eq workload 'interleaved) '("tool-0" "tool-1" "tool-2") '("tool")))
                        (agent-shell--on-notification
                         :state agent-shell--state
                         :acp-notification
                         (agent-shell--adapt-notification
                          :state agent-shell--state
                          :acp-notification
                          `((method . "session/update")
                            (params (update (sessionUpdate . "tool_call_update")
                                            (toolCallId . ,tool) (status . "completed")))))))
                      (when (fboundp 'agent-shell-output--flush)
                        (agent-shell-output--flush agent-shell--state)))
                    (setq final-seconds (+ final-seconds (- (float-time) final-start))))
                  (setq body-characters (+ body-characters (buffer-size)))
                  (if (boundp 'agent-shell-output--objects)
                      (dolist (object agent-shell-output--objects)
                        (setq cache-characters (+ cache-characters (agent-shell-output--cached-size object)))
                        (when (buffer-live-p (map-elt object :buffer))
                          (setq source-buffer-characters
                                (+ source-buffer-characters
                                   (with-current-buffer (map-elt object :buffer) (buffer-size)))))))
                  (dolist (snapshot agent-shell-openai--terminal-output-snapshots)
                    (setq cache-characters (+ cache-characters (length (cdr snapshot)))))
                  (when (boundp 'agent-shell-output--directory)
                    (when (and agent-shell-output--directory
                               (file-directory-p agent-shell-output--directory))
                      (dolist (file (directory-files agent-shell-output--directory t "^[^.]"))
                        (setq artifact-bytes (+ artifact-bytes (file-attribute-size (file-attributes file)))))))))
              (accept-process-output nil 0.011)
              (cancel-timer timer)
              (setq timer nil)
              (let* ((elapsed (- (float-time) started))
                     (cpu (- (agent-shell-output-benchmark--cpu) cpu-before))
                     (gc-count (- gcs-done gc-before))
                     (gc-time (- gc-elapsed gc-time-before))
                     (allocations (seq-mapn #'- (memory-use-counts) allocation-before))
                     (heap-after (agent-shell-output-benchmark--heap (garbage-collect))))
                (setq result
                      `((:switches . ,switches) (:workload . ,workload)
                        (:count . ,count) (:width . ,width) (:sessions . ,sessions) (:render . ,render)
                        (:chunk-characters . ,(length chunk))
                        (:effective-settings . ,(agent-shell-output-settings))
                        (:emacs-version . ,emacs-version) (:system . ,system-configuration)
                        (:gc-threshold . ,gc-cons-threshold) (:gc-percentage . ,gc-cons-percentage)
                        (:preview-limit . ,agent-shell-output-preview-limit)
                        (:refresh-interval . ,agent-shell-output-refresh-interval)
                        (:fair-interval . ,agent-shell-output-fair-interval)
                        (:cache-limits . ,(list agent-shell-output-tool-cache-limit
                                                agent-shell-output-session-cache-limit agent-shell-output-total-cache-limit))
                        (:file-limits . ,(list agent-shell-output-session-file-limit agent-shell-output-total-file-limit))
                        (:ingest-only . ,ingest-only)
                        (:elapsed . ,elapsed) (:cpu . ,cpu) (:gc-count . ,gc-count) (:gc-seconds . ,gc-time)
                        (:ingest-seconds . ,ingest-seconds) (:consumer-seconds . ,consumer-seconds)
                        (:final-seconds . ,final-seconds)
                        (:allocation-counters . ,allocations)
                        (:allocated-bytes-estimate . ,(+ (* 16 (nth 0 allocations))
                                                         (* 8 (nth 1 allocations))
                                                         (* 8 (nth 2 allocations))
                                                         (* 48 (nth 3 allocations))
                                                         (nth 4 allocations)
                                                         (* 56 (nth 5 allocations))
                                                         (* 32 (nth 6 allocations))))
                        (:retained-heap-delta . ,(- heap-after heap-before))
                        (:rendered-buffer-characters . ,body-characters) (:artifact-bytes . ,artifact-bytes)
                        (:source-buffer-characters . ,source-buffer-characters) (:cache-characters . ,cache-characters)
                        (:body-refreshes . ,refreshes) (:prepared-characters . ,prepared-characters)
                        (:transcript-characters . ,transcript-characters)
                        (:handler-ms . ,(agent-shell-output-benchmark--distribution stalls))
                        (:timer-lag-ms . ,(agent-shell-output-benchmark--distribution timer-lags))))))))
      (when timer (cancel-timer timer))
      (let ((cleanup-start (float-time)))
        (dolist (buffer buffers)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (when (fboundp 'agent-shell-output--dispose)
                (agent-shell-output--dispose)))
            (kill-buffer buffer)))
        (when result (push (cons :cleanup-seconds (- (float-time) cleanup-start)) result))))
    result))

(defun agent-shell-output-benchmark-suite (file)
  "Write the explicit experiment matrix as Lisp results to FILE.
Include control, isolated policies, combinations and accumulation scaling.
Progress is printed after every case, making long runs observable."
  (interactive "FBenchmark results: ")
  (let ((configurations
         '(nil (preview) (accumulate) (coalesce) (binary) (deduplicate) (fair) (store) (retention)
               (preview accumulate coalesce) (preview binary) (store retention)
               (preview accumulate coalesce binary deduplicate fair store retention)))
        (cases '((:count 16 :width 128 :workload multiline)
                 (:count 64 :width 1024 :workload multiline)
                 (:count 256 :width 1024 :workload multiline)
                 (:count 256 :width 1024 :workload giant-line)
                 (:count 256 :width 1024 :workload binary)
                 (:count 64 :width 131072 :workload snapshots)
                 (:count 128 :width 131072 :workload status)
                 (:count 128 :width 1024 :workload interleaved)
                 (:count 128 :width 8192 :sessions 8 :workload multiline)
                 (:count 64 :width 1024 :workload multiline :render t))))
    (write-region "" nil file nil 'silent)
    (dolist (arguments cases)
      (dolist (switches configurations)
        (let ((result (apply #'agent-shell-output-benchmark-run :switches switches arguments)))
          (write-region (concat (prin1-to-string result) "\n") nil file t 'silent)
          (message "Measured %S %S: %.3fs" switches arguments (map-elt result :elapsed)))))
    (dolist (count '(256 1024 2048))
      (dolist (switches '(nil (accumulate)))
        (let ((result (agent-shell-output-benchmark-run :switches switches :count count :width 256 :ingest-only t)))
          (write-region (concat (prin1-to-string result) "\n") nil file t 'silent)
          (message "Accumulation %S %s: %.3fs" switches count (map-elt result :elapsed)))))
    (dolist (switches '(nil (fair) (preview) (preview accumulate coalesce)))
      (let ((result (agent-shell-output-benchmark-run :switches switches :count 1 :width (* 4 1024 1024)
                                                      :workload 'multiline :render t)))
        (write-region (concat (prin1-to-string result) "\n") nil file t 'silent)
        (message "Single large notification %S: %.3fs" switches (map-elt result :elapsed))))
    (let ((result (agent-shell-output-benchmark-run :count 0)))
      (write-region (concat (prin1-to-string result) "\n") nil file t 'silent))
    file))

(provide 'agent-shell-output-benchmark)
;;; agent-shell-output-benchmark.el ends here
