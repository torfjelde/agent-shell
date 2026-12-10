;;; agent-shell-output-tests.el --- Output experiment regression tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise policies independently through the real notification path.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell)

(defmacro agent-shell-output-tests--with-shell (switches &rest body)
  "Evaluate BODY in a temporary shell.
SWITCHES is the list of enabled policies."
  (declare (indent 1))
  `(with-temp-buffer
     (let ((agent-shell-output-preview nil) (agent-shell-output-accumulate nil)
           (agent-shell-output-coalesce nil) (agent-shell-output-binary nil)
           (agent-shell-output-deduplicate nil) (agent-shell-output-fair nil)
           (agent-shell-output-store nil) (agent-shell-output-retention nil))
       (dolist (variable ,switches) (set variable t))
       (setq major-mode 'agent-shell-mode)
       (setq-local agent-shell--state
                   (agent-shell--make-state :buffer (current-buffer)
                                            :agent-config (agent-shell-openai-make-codex-config)))
       (unwind-protect (progn ,@body) (agent-shell-output--dispose)))))

(defun agent-shell-output-tests--update (data &optional id dispatch)
  "Adapt a tool update with DATA and ID, optionally DISPATCH it."
  (let ((notification
         (agent-shell--adapt-notification
          :state agent-shell--state
          :acp-notification
          `((method . "session/update")
            (params (update (sessionUpdate . "tool_call_update")
                            (toolCallId . ,(or id "tool")) ,@data))))))
    (when dispatch
      (agent-shell--on-notification :state agent-shell--state :acp-notification notification))
    (map-nested-elt notification '(params update))))

(defun agent-shell-output-tests--delta (text &optional id dispatch)
  "Ingest TEXT into tool ID, optionally DISPATCH the notification."
  (agent-shell-output-tests--update `((_meta (terminal_output_delta (data . ,text)))) id dispatch))

(defmacro agent-shell-output-tests--with-render-capture (&rest body)
  "Capture fragment and transcript operations while evaluating BODY."
  (declare (indent 0))
  `(let (fragments transcripts)
     (cl-letf (((symbol-function 'agent-shell--update-fragment)
                (lambda (&rest args) (push args fragments)))
               ((symbol-function 'agent-shell--append-transcript)
                (lambda (&rest args) (push (plist-get args :text) transcripts)))
               ((symbol-function 'agent-shell--delete-fragment) #'ignore)
               ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
               ((symbol-function 'agent-shell--refresh-activity-group-header) #'ignore)
               ((symbol-function 'agent-shell--sync-activity-group-fold) #'ignore))
       ,@body)))

(ert-deftest agent-shell-output-independent-switches-test ()
  "Every policy is default-off and can ingest and finalize in isolation."
  (dolist (variable agent-shell-output--switches)
    (should-not (default-value variable)))
  (dolist (switches (append (mapcar #'list agent-shell-output--switches)
                            (list agent-shell-output--switches
                                  '(agent-shell-output-preview agent-shell-output-accumulate agent-shell-output-coalesce)
                                  '(agent-shell-output-preview agent-shell-output-binary)
                                  '(agent-shell-output-store agent-shell-output-retention))))
    (agent-shell-output-tests--with-shell switches
                                          (agent-shell-output-tests--with-render-capture
                                           (dolist (text '("héllo\n" "世界\n")) (agent-shell-output-tests--delta text nil t))
                                           (agent-shell-output-tests--update '((status . "completed")) nil t)
                                           (agent-shell-output--flush agent-shell--state)
                                           (should (= (length transcripts) 1))
                                           (should (string-search "héllo\n世界" (car transcripts)))
                                           (should (equal (agent-shell-output--read
                                                           (map-elt (map-elt agent-shell--state :output-tools) "tool")) "héllo\n世界\n"))
                                           (dolist (entry (agent-shell-output-settings))
                                             (should (eq (cdr entry) (and (memq (car entry) switches) t))))))))

(ert-deftest agent-shell-output-preview-budget-test ()
  "Bound work before trimming/splitting, including a giant Unicode line."
  (agent-shell-output-tests--with-shell '(agent-shell-output-preview)
                                        (let ((agent-shell-output-preview-limit 20))
                                          (agent-shell-output-tests--delta "0123456789")
                                          (let* ((update (agent-shell-output-tests--delta (make-string 100000 ?界)))
                                                 (object (map-elt update :output))
                                                 (display (agent-shell--tool-call-update-output-markdown update)))
                                            (should (string-prefix-p "0123456789" display))
                                            (should (string-search (make-string 10 ?界) display))
                                            (should (string-search "99990 characters omitted" display))
                                            (should (< (length display) 400))
                                            (should (= (map-elt object :size) 100010))
                                            (should (equal (agent-shell-output--read object)
                                                           (concat "0123456789" (make-string 100000 ?界))))
                                            (should (= (file-modes (map-elt object :file)) #o600))
                                            (should (= (file-modes agent-shell-output--directory) #o700))))))

(ert-deftest agent-shell-output-preview-threshold-and-final-snapshot-test ()
  "Cross the threshold, then honor replacement snapshots and empty output."
  (agent-shell-output-tests--with-shell '(agent-shell-output-preview)
                                        (let ((agent-shell-output-preview-limit 10))
                                          (should (equal (agent-shell--tool-call-update-output-markdown
                                                          (agent-shell-output-tests--delta "0123456789")) "```\n0123456789\n```"))
                                          (should (string-search "1 characters omitted"
                                                                 (agent-shell--tool-call-update-output-markdown
                                                                  (agent-shell-output-tests--delta "x"))))
                                          (should (equal (agent-shell--tool-call-update-output-markdown
                                                          (agent-shell-output-tests--update '((rawOutput (formatted_output . "final")))) ) "final"))
                                          (should (equal (agent-shell--tool-call-update-output-markdown
                                                          (agent-shell-output-tests--update '((rawOutput (formatted_output . ""))))) "")))))

(ert-deftest agent-shell-output-accumulator-order-and-replacement-test ()
  "Append buffers preserve interleaved streams, empty data and replacements."
  (agent-shell-output-tests--with-shell '(agent-shell-output-accumulate)
                                        (agent-shell-output-tests--delta "α" "one")
                                        (agent-shell-output-tests--delta "other" "two")
                                        (agent-shell-output-tests--delta "β" "one")
                                        (let ((object (map-elt (map-elt agent-shell--state :output-tools) "one")))
                                          (should (buffer-live-p (map-elt object :buffer)))
                                          (should-not (map-elt object :data))
                                          (should (equal (agent-shell-output--read object) "αβ"))
                                          (agent-shell-output-tests--update '((rawOutput (formatted_output . "snapshot"))) "one")
                                          (agent-shell-output-tests--delta "+" "one")
                                          (agent-shell-output-tests--update '((status . "completed")) "one")
                                          (agent-shell-output-tests--update '((_meta (terminal_exit (exit_code . 0)))) "one")
                                          (should (equal (agent-shell-output--read object) "snapshot+"))
                                          (should (equal (agent-shell-output--read
                                                          (map-elt (map-elt agent-shell--state :output-tools) "two")) "other")))))

(ert-deftest agent-shell-output-coalesce-before-preparation-test ()
  "A burst prepares no output until its scheduled or final refresh."
  (agent-shell-output-tests--with-shell '(agent-shell-output-coalesce)
                                        (agent-shell-output-tests--with-render-capture
                                         (dotimes (_ 20) (agent-shell-output-tests--delta "hello\n" nil t))
                                         (should-not (seq-some (lambda (args) (plist-get args :body)) fragments))
                                         (should (= (length (map-elt agent-shell--state :output-pending)) 1))
                                         (should (timerp (map-elt agent-shell--state :output-timer)))
                                         (let ((timer (map-elt agent-shell--state :output-timer)))
                                           (agent-shell-output-tests--update '((title . "new title") (status . "in_progress")) nil t)
                                           (should (eq timer (map-elt agent-shell--state :output-timer))))
                                         (agent-shell-output-tests--update '((status . "failed")) nil t)
                                         (should-not (map-elt agent-shell--state :output-pending))
                                         (should-not (map-elt agent-shell--state :output-timer))
                                         (should (= (seq-count (lambda (args) (plist-get args :body)) fragments) 1))
                                         (should (= (length transcripts) 1))
                                         (should (string-search "hello\nhello" (car transcripts))))))

(ert-deftest agent-shell-output-coalesce-periodic-and-redisplay-test ()
  "Refresh cadence makes progress and unsafe callbacks rearm with a delay."
  (agent-shell-output-tests--with-shell '(agent-shell-output-coalesce)
                                        (agent-shell-output-tests--with-render-capture
                                         (let ((agent-shell-output-refresh-interval 0.001))
                                           (agent-shell-output-tests--delta "first" nil t)
                                           (let ((inhibit-redisplay t)) (agent-shell-output--flush agent-shell--state))
                                           (should (map-elt agent-shell--state :output-pending))
                                           (accept-process-output nil 0.015)
                                           (should-not (map-elt agent-shell--state :output-pending))
                                           (agent-shell-output-tests--delta "second" nil t)
                                           (accept-process-output nil 0.015)
                                           (should (= (seq-count (lambda (args) (plist-get args :body)) fragments) 2))))))

(ert-deftest agent-shell-output-binary-classification-test ()
  "Sample NULs, preserve normal Unicode/logs, and reset on replacement."
  (agent-shell-output-tests--with-shell '(agent-shell-output-binary)
                                        (dolist (text '("" "世界" "\e[31mred\e[0m\n" "one\ttwo\rthree\b"))
                                          (should-not (agent-shell-output--binary-p text)))
                                        (agent-shell-output-tests--delta "text prefix")
                                        (let* ((update (agent-shell-output-tests--delta "\0binary"))
                                               (object (map-elt update :output)))
                                          (should (map-elt object :binary))
                                          (should (string-prefix-p "Binary-like decoded" (agent-shell--tool-call-update-output-markdown update)))
                                          (should (equal (agent-shell-output--read object) "text prefix\0binary"))
                                          (agent-shell-output-tests--delta "normal again")
                                          (should (map-elt object :binary))
                                          (agent-shell-output-tests--update '((rawOutput (formatted_output . "text"))))
                                          (should-not (map-elt object :binary))
                                          (agent-shell-output-tests--delta "\0" "second")
                                          (should-not (map-elt object :binary)))))

(ert-deftest agent-shell-output-binary-sampling-limit-test ()
  "Classification has a documented bounded sample and can miss the middle."
  (let ((text (make-string 10000 ?x)))
    (aset text 5000 0)
    (should-not (agent-shell-output--binary-p text))
    (aset text 9999 0)
    (should (agent-shell-output--binary-p text))))

(ert-deftest agent-shell-output-deduplicate-status-and-snapshots-test ()
  "Apply metadata immediately without reconstructing or rendering the body."
  (agent-shell-output-tests--with-shell '(agent-shell-output-deduplicate)
                                        (agent-shell-output-tests--with-render-capture
                                         (agent-shell-output-tests--update '((rawOutput (formatted_output . "snapshot"))) nil t)
                                         (dotimes (_ 5)
                                           (agent-shell-output-tests--update '((rawOutput (formatted_output . "snapshot"))) nil t))
                                         (cl-letf (((symbol-function 'agent-shell-output--read)
                                                    (lambda (_) (ert-fail "Metadata must not materialize output"))))
                                           (agent-shell-output-tests--update '((title . "new") (status . "in_progress")) nil t))
                                         (should (= (seq-count (lambda (args) (plist-get args :body)) fragments) 1))
                                         (should (equal (map-nested-elt agent-shell--state '(:tool-calls "tool" :title)) "new"))
                                         (agent-shell-output-tests--update '((status . "completed")) nil t)
                                         (should (= (length transcripts) 1))
                                         (should (string-search "snapshot" (car transcripts)))
                                         (agent-shell-output-tests--update '((content . [((type . "content") (content (type . "text") (text . "")))])) nil t)
                                         (should (= (seq-count (lambda (args) (plist-get args :body)) fragments) 2))
                                         (agent-shell-output-refresh)
                                         (should (= (seq-count (lambda (args) (plist-get args :body)) fragments) 3)))))

(ert-deftest agent-shell-output-file-store-and-lifetime-test ()
  "File storage has private permissions, full access and explicit lifetime."
  (let (directory file)
    (agent-shell-output-tests--with-shell '(agent-shell-output-store)
                                          (let* ((update (agent-shell-output-tests--delta "世界\0\n"))
                                                 (object (map-elt update :output)))
                                            (setq file (map-elt object :file) directory agent-shell-output--directory)
                                            (should-not (map-elt object :data))
                                            (should (string-search "expires when shell closes"
                                                                   (agent-shell--tool-call-update-output-markdown update)))
                                            (should (equal (agent-shell-output--read object) "世界\0\n"))
                                            (agent-shell-output-tests--delta "next")
                                            (should (equal (agent-shell-output--read object) "世界\0\nnext"))
                                            (agent-shell-output-tests--update '((rawOutput (formatted_output . "replace"))))
                                            (should (equal (agent-shell-output--read object) "replace"))
                                            (agent-shell--emit-event :event 'turn-complete)
                                            (should (file-exists-p file))))
    (should-not (file-exists-p file))
    (should-not (file-exists-p directory))))

(ert-deftest agent-shell-output-retention-budgets-and-late-updates-test ()
  "Bound source caches, preserving late output and authoritative changes."
  (agent-shell-output-tests--with-shell '(agent-shell-output-retention)
                                        (let ((agent-shell-output-tool-cache-limit 8)
                                              (agent-shell-output-session-cache-limit 10)
                                              (agent-shell-output-total-cache-limit 16))
                                          (agent-shell-output-tests--delta "123456" "one")
                                          (agent-shell-output-tests--delta "abcdef" "two")
                                          (let ((one (map-elt (map-elt agent-shell--state :output-tools) "one"))
                                                (two (map-elt (map-elt agent-shell--state :output-tools) "two")))
                                            (should (= (agent-shell-output--cached-size one) 0))
                                            (should (= (agent-shell-output--cached-size two) 6))
                                            (agent-shell-output-tests--update '((status . "completed")) "one")
                                            (agent-shell-output-tests--update '((_meta (terminal_exit (exit_code . 0)))) "one")
                                            (should (= (agent-shell-output--cached-size one) 0))
                                            (should (equal (agent-shell-output--read one) "123456"))
                                            (agent-shell-output-tests--delta "789" "one")
                                            (should (equal (agent-shell-output--read one) "123456789"))
                                            (should (= (agent-shell-output--cached-size one) 0))
                                            (agent-shell-output-tests--update '((rawOutput (formatted_output . "short"))) "one")
                                            (should (equal (agent-shell-output--read one) "short"))))))

(ert-deftest agent-shell-output-storage-failure-and-quota-test ()
  "Quota exhaustion preserves source, reports unavailable files, and recovers."
  (agent-shell-output-tests--with-shell '(agent-shell-output-store)
                                        (let ((agent-shell-output-session-file-limit 5))
                                          (let* ((update (agent-shell-output-tests--delta "12345"))
                                                 (object (map-elt update :output)))
                                            (agent-shell-output-tests--delta "67890")
                                            (should (equal (agent-shell-output--read object) "1234567890"))
                                            (should (map-elt object :error))
                                            (should (string-search "file unavailable" (agent-shell--tool-call-update-output-markdown update)))
                                            (let ((agent-shell-output-session-file-limit 20))
                                              (agent-shell-output-tests--delta "abc")
                                              (should-not (map-elt object :error))
                                              (should (equal (agent-shell-output--read object) "1234567890abc")))))))

(ert-deftest agent-shell-output-file-error-test ()
  "Unavailable storage never advertises a full-output link."
  (agent-shell-output-tests--with-shell '(agent-shell-output-preview)
                                        (let ((agent-shell-output-preview-limit 2))
                                          (cl-letf (((symbol-function 'make-temp-file)
                                                     (lambda (&rest _) (error "Storage unavailable"))))
                                            (let* ((update (agent-shell-output-tests--delta "abcdef"))
                                                   (object (map-elt update :output)))
                                              (should (equal (agent-shell-output--read object) "abcdef"))
                                              (should-not (map-elt object :file))
                                              (should (string-search "file unavailable: Storage unavailable"
                                                                     (agent-shell--tool-call-update-output-markdown update))))))))

(ert-deftest agent-shell-output-turn-session-and-disable-test ()
  "Turn/session cleanup isolates reused IDs; disabling preserves deltas."
  (agent-shell-output-tests--with-shell '(agent-shell-output-preview agent-shell-output-accumulate)
                                        (agent-shell-output-tests--with-render-capture
                                         (agent-shell-output-tests--delta "first" nil t)
                                         (agent-shell--emit-event :event 'turn-complete)
                                         (should-not (map-elt agent-shell--state :output-tools))
                                         (map-put! agent-shell--state :request-count 1)
                                         (let ((update (agent-shell-output-tests--delta "next")))
                                           (should (equal (agent-shell-output--read (map-elt update :output)) "next")))
                                         (agent-shell-output-disable)
                                         (should-not (agent-shell-output--enabled-p))
                                         (should (equal (agent-shell--tool-call-update-output-markdown
                                                         (agent-shell-output-tests--delta "+late")) "```\nnext+late\n```")))))

(ert-deftest agent-shell-output-cancellation-and-session-transition-test ()
  "Cancellation flushes final text; transitions and buffer death cancel work."
  (dolist (event '(turn-complete error session-selected session-restored init-session clean-up))
    (agent-shell-output-tests--with-shell '(agent-shell-output-coalesce)
                                          (agent-shell-output-tests--with-render-capture
                                           (agent-shell-output-tests--delta "pending" nil t)
                                           (agent-shell--emit-event :event event :data '((:stop-reason . "cancelled")))
                                           (should-not (map-elt agent-shell--state :output-pending))
                                           (should-not (map-elt agent-shell--state :output-timer))
                                           (should-not (map-elt agent-shell--state :output-tools))))))

(ert-deftest agent-shell-output-fair-round-robin-test ()
  "The scheduler services a quiet shell between work from a noisy shell."
  (let ((first (generate-new-buffer " *noisy output*"))
        (second (generate-new-buffer " *quiet output*")) seen)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-output--render)
                   (lambda (state notification)
                     (push (cons (map-elt state :buffer) notification) seen))))
          (dolist (buffer (list first second))
            (with-current-buffer buffer
              (setq major-mode 'agent-shell-mode)
              (setq-local agent-shell-output-fair t)
              (setq-local agent-shell--state (agent-shell--make-state :buffer buffer))
              (map-put! agent-shell--state :output-pending '(("one" . first) ("two" . second)))
              (agent-shell-output--arm agent-shell--state)))
          (cancel-timer agent-shell-output--fair-timer)
          (setq agent-shell-output--fair-timer nil)
          (dotimes (_ 2)
            (agent-shell-output--fair-tick)
            (when agent-shell-output--fair-timer
              (cancel-timer agent-shell-output--fair-timer)
              (setq agent-shell-output--fair-timer nil)))
          (should (equal (mapcar #'car (reverse seen)) (list first second))))
      (dolist (buffer (list first second))
        (with-current-buffer buffer (agent-shell-output--dispose))
        (kill-buffer buffer)))))

(ert-deftest agent-shell-output-restore-recording-is-legacy-test ()
  "Recorded restore notifications retain independent immutable snapshots."
  (agent-shell-output-tests--with-shell '(agent-shell-output-accumulate)
                                        (map-put! agent-shell--state :pending-restore (agent-shell--make-pending-restore))
                                        (let ((first (agent-shell-output-tests--delta "one")))
                                          (agent-shell-output-tests--delta "two")
                                          (should-not (map-elt first :output))
                                          (should (equal (agent-shell--tool-call-update-output-markdown first) "```\none\n```")))))

(ert-deftest agent-shell-output-preview-settings-change-test ()
  "Changing the preview budget explicitly invalidates its cached ranges."
  (agent-shell-output-tests--with-shell '(agent-shell-output-preview)
                                        (let* ((agent-shell-output-preview-limit 4)
                                               (update (agent-shell-output-tests--delta "0123456789abcdefghij")))
                                          (let ((agent-shell-output-preview-limit 10))
                                            (let ((display (agent-shell--tool-call-update-output-markdown update)))
                                              (should (string-prefix-p "01234" display))
                                              (should (string-search "fghij" display))
                                              (should (string-search "10 characters omitted" display)))))))

(ert-deftest agent-shell-output-missing-backing-storage-test ()
  "Removed files are reported without losing tool status or claiming access."
  (agent-shell-output-tests--with-shell '(agent-shell-output-store)
                                        (agent-shell-output-tests--with-render-capture
                                         (let* ((update (agent-shell-output-tests--delta "original" nil t))
                                                (object (map-elt update :output)))
                                           (delete-file (map-elt object :file))
                                           (agent-shell-output-tests--update '((status . "completed")) nil t)
                                           (should (string-search "unavailable" (plist-get (car fragments) :body)))
                                           (should (string-search "unavailable" (car transcripts)))
                                           (agent-shell-output-tests--delta "later" nil t)
                                           (should (map-elt object :missing))
                                           (should-error (agent-shell-output--read object))
                                           (agent-shell-output-tests--update '((rawOutput (formatted_output . "recovered"))) nil t)
                                           (should (equal (agent-shell-output--read object) "recovered"))))))

(ert-deftest agent-shell-output-late-metadata-after-turn-test ()
  "Finalized descriptors preserve output until a different turn reuses an ID."
  (agent-shell-output-tests--with-shell '(agent-shell-output-retention)
                                        (agent-shell-output-tests--with-render-capture
                                         (agent-shell-output-tests--delta "retained" nil t)
                                         (agent-shell--emit-event :event 'turn-complete)
                                         (agent-shell-output-tests--update '((title . "later") (status . "completed")) nil t)
                                         (should (string-search "retained" (plist-get (car fragments) :body)))
                                         (map-put! agent-shell--state :request-count 1)
                                         (map-put! agent-shell--state :output-tools nil)
                                         (let ((new (agent-shell-output-tests--delta "fresh")))
                                           (should (equal (agent-shell-output--read (map-elt new :output)) "fresh"))))))

(ert-deftest agent-shell-output-global-retention-and-isolation-test ()
  "Aggregate eviction affects participating shells and leaves others alone."
  (let ((buffers (list (generate-new-buffer " *output A*")
                       (generate-new-buffer " *output B*")
                       (generate-new-buffer " *output C*")))
        (agent-shell-output-total-cache-limit 10)
        (agent-shell-output-tool-cache-limit 100)
        (agent-shell-output-session-cache-limit 100)
        objects)
    (unwind-protect
        (progn
          (dolist (buffer buffers)
            (with-current-buffer buffer
              (setq major-mode 'agent-shell-mode)
              (setq-local agent-shell-output-retention (not (eq buffer (car buffers))))
              (setq-local agent-shell-output-accumulate (eq buffer (car buffers)))
              (setq-local agent-shell--state
                          (agent-shell--make-state :buffer buffer :agent-config (agent-shell-openai-make-codex-config)))
              (push (map-elt (agent-shell-output-tests--delta "123456") :output) objects)))
          (should (= (agent-shell-output--cached-size (nth 0 objects)) 6))
          (should (= (agent-shell-output--cached-size (nth 1 objects)) 0))
          (should (= (agent-shell-output--cached-size (nth 2 objects)) 6)))
      (dolist (buffer buffers)
        (with-current-buffer buffer (agent-shell-output--dispose))
        (kill-buffer buffer)))))

(ert-deftest agent-shell-output-accumulation-does-not-materialize-test ()
  "Keep full-source reads out of incremental ingestion."
  (agent-shell-output-tests--with-shell '(agent-shell-output-accumulate)
    (agent-shell-output-tests--delta "first")
    (cl-letf (((symbol-function 'agent-shell-output--read)
               (lambda (_) (ert-fail "Ingestion materialized accumulated output"))))
      (dotimes (_ 100) (agent-shell-output-tests--delta "more")))))

(ert-deftest agent-shell-output-preview-bounds-preparation-test ()
  "Apply the preview before the expensive line-truncation consumer."
  (agent-shell-output-tests--with-shell '(agent-shell-output-preview)
    (agent-shell-output-tests--with-render-capture
      (let ((agent-shell-output-preview-limit 20)
            (truncate (symbol-function 'agent-shell--truncate-tool-output-lines)))
        (cl-letf (((symbol-function 'agent-shell--truncate-tool-output-lines)
                   (lambda (text)
                     (should (< (length text) 500))
                     (funcall truncate text))))
          (agent-shell-output-tests--delta (make-string 100000 ?x) nil t))))))

(ert-deftest agent-shell-output-permission-is-immediate-test ()
  "Refresh pending permissions independently of delayed output bodies."
  (agent-shell-output-tests--with-shell '(agent-shell-output-coalesce)
    (agent-shell-output-tests--with-render-capture
      (agent-shell-output-tests--delta "pending" nil t)
      (agent-shell--save-tool-call agent-shell--state "tool" '((:permission-request-id . 42)))
      (cl-letf (((symbol-function 'agent-shell--make-tool-call-permission-text)
                 (lambda (&rest _) "Permission details")))
        (agent-shell-output-tests--update '((rawInput (command . "new command"))) nil t))
      (should (seq-some (lambda (args)
                         (and (equal (plist-get args :block-id) "permission-tool")
                              (equal (plist-get args :body) "Permission details"))) fragments))
      (should-not (seq-some (lambda (args)
                             (and (equal (plist-get args :block-id) "tool")
                                  (plist-get args :body))) fragments)))))

(ert-deftest agent-shell-output-real-fragment-rendering-test ()
  "Preserve real rendered bodies through label-only completion updates."
  (with-temp-buffer
    (comint-mode)
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell-output-deduplicate t)
    (setq-local agent-shell-output-coalesce t)
    (setq-local agent-shell--state
                (agent-shell--make-state :buffer (current-buffer)
                                         :agent-config (agent-shell-openai-make-codex-config)))
    (setq-local shell-maker--config (agent-shell--make-shell-maker-config :prompt "Test> "))
    (setq-local comint-last-output-start (copy-marker (point)))
    (insert (propertize "Test> " 'field 'prompt))
    (setq-local comint-last-prompt (cons (copy-marker 1) (copy-marker (point))))
    (let ((process (make-pipe-process :name "output experiments" :buffer (current-buffer)
                                      :noquery t :sentinel #'ignore))
          (agent-shell-tool-use-expand-by-default t)
          (agent-shell-activity-group-expand-by-default t)
          (agent-shell-persistent-prompt-enabled nil))
      (unwind-protect
          (cl-letf (((symbol-function 'shell-maker--process) (lambda () process))
                    ((symbol-function 'agent-shell--append-transcript) #'ignore))
            (agent-shell-output-tests--delta "rendered output\n" nil t)
            (agent-shell-output--flush agent-shell--state)
            (should (string-search "rendered output" (buffer-string)))
            (agent-shell-output-tests--update '((title . "Renamed") (status . "completed")) nil t)
            (should (string-search "rendered output" (buffer-string)))
            (should (string-search "Renamed" (buffer-string)))
            (should-not (map-elt agent-shell--state :output-pending)))
        (agent-shell-output--dispose)
        (delete-process process)))))

(ert-deftest agent-shell-output-session-generation-test ()
  "Selecting even the same session ID cannot reuse an old output source."
  (agent-shell-output-tests--with-shell '(agent-shell-output-accumulate)
    (agent-shell-output-tests--with-render-capture
      (agent-shell-output-tests--delta "old session" nil t)
      (agent-shell--emit-event :event 'session-selected)
      (let ((new (agent-shell-output-tests--delta "new session")))
        (should (equal (agent-shell-output--read (map-elt new :output)) "new session"))))))

(ert-deftest agent-shell-output-partial-write-failure-test ()
  "Recover the complete source after a partially written append fails."
  (agent-shell-output-tests--with-shell '(agent-shell-output-store)
    (let* ((object (map-elt (agent-shell-output-tests--delta "hello") :output))
           (writer (symbol-function 'write-region)))
      (cl-letf (((symbol-function 'write-region)
                 (lambda (text end filename append &rest arguments)
                   (if append
                       (progn
                         (apply writer (substring text 0 2) end filename append arguments)
                         (signal 'file-error '("Partial write failure")))
                     (apply writer text end filename append arguments)))))
        (agent-shell-output-tests--delta "world"))
      (should (equal (agent-shell-output--read object) "helloworld"))
      (should (map-elt object :error))
      (agent-shell-output-tests--delta "!")
      (should-not (map-elt object :error))
      (should (equal (agent-shell-output--read object) "helloworld!")))))

(provide 'agent-shell-output-tests)
;;; agent-shell-output-tests.el ends here
