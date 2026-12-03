;;; pimacs-agent.el --- Agent (RPC) support -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Anantha Kumaran.

;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; RPC client for communicating with the Pi coding agent process.

;;; Code:

(require 'cl-lib)
(require 'files-x)
(require 'json)
(require 'subr-x)
(require 'pimacs-utils)
(require 'pimacs-core)

(defvar pimacs--minimum-version "0.84.4"
  "The minimum supported Pi agent version.")

(defcustom pimacs-sync-request-timeout 2
  "The number of seconds to wait for a sync response."
  :type 'integer
  :group 'pimacs)

(defcustom pimacs-executable "pi"
  "Pi command executable name."
  :type 'string
  :group 'pimacs)

(defcustom pimacs-process-environment '()
  "List of extra environment variables to use when starting pimacs."
  :type '(repeat string)
  :group 'pimacs)

(defcustom pimacs-flags '()
  "List of additional flags to provide when starting pimacs."
  :type '(repeat string)
  :group 'pimacs)

(defcustom pimacs-log-rpc nil
  "When non-nil, log all RPC JSON to `pimacs-log-rpc-file'."
  :type 'boolean
  :group 'pimacs)

(defcustom pimacs-log-rpc-file (expand-file-name "pimacs.el.log" (temporary-file-directory))
  "File to write RPC JSON log entries to."
  :type 'file
  :group 'pimacs)

(defun pimacs--maybe-log-rpc (type json)
  (when pimacs-log-rpc
    (write-region (concat "{\"type\": \"" type "\", \"message\": " json "}\n") nil pimacs-log-rpc-file t 'inhibit-message)))

(defconst pimacs--metrics-period 5)
(defconst pimacs--metrics-file-limit (* 32 1024 1024))

;; Keep the original three phases first for the always-present heartbeat fields.
(eval-and-compile
  (defconst pimacs--metrics-phase-names
    [filter decode dispatch chat_mutation tool_update window_end view_visibility
     recenter pixel_measure vertical_motion ordinary_recenter renderer tool_large_prefix
     history_refresh history_idle history_autohide live_message_batch rpc_callback])
  (defconst pimacs--metrics-source-names
    [other live_event rpc_callback history_refresh history_idle])
  (defconst pimacs--metrics-source-phases
    '(chat_mutation renderer recenter pixel_measure)))

(cl-defstruct (pimacs--metrics (:constructor pimacs--make-metrics))
  file timer wall cpu gc-count gc-time (flush-ms 0.0)
  ;; Count, total/max microseconds, start/input of max, optional source buckets.
  (phases (vconcat
           (mapcar (lambda (name)
                     (vector 0 0 0 nil nil
                             (when (memq name pimacs--metrics-source-phases)
                               (vconcat (mapcar (lambda (_) (vector 0 0 0 nil nil nil))
                                                pimacs--metrics-source-names)))))
                   pimacs--metrics-phase-names)))
  (responses 0) (max-responses 0))

(defvar pimacs--metrics-state nil)
(defvar pimacs--metrics-in-filter nil)
(defvar pimacs--metrics-source 0)

(defmacro pimacs--with-metrics-source (source &rest body)
  "Attribute metrics in BODY to the fixed SOURCE category."
  (declare (indent 1))
  (let ((slot (or (cl-position source pimacs--metrics-source-names)
                  (error "Unknown metrics source: %S" source))))
    `(let ((pimacs--metrics-source ,slot))
       ,@body)))

(defsubst pimacs--metrics-record (bucket start elapsed input)
  (aset bucket 0 (1+ (aref bucket 0)))
  (aset bucket 1 (+ (aref bucket 1) elapsed))
  (when (or (not (aref bucket 3)) (> elapsed (aref bucket 2)))
    (aset bucket 2 elapsed)
    (aset bucket 3 start)
    (aset bucket 4 input)))

(defmacro pimacs--with-phase-metrics (phase &rest body)
  "Record inclusive wall time for PHASE when metrics are enabled.
PHASE can also be (NAME SIZE), where SIZE is measured in units specific
to NAME and saved with the slowest call.  SIZE must be side-effect free."
  (declare (indent 1))
  (let* ((state (make-symbol "state"))
         (start (make-symbol "start"))
         (input (make-symbol "input"))
         (bucket (make-symbol "bucket"))
         (elapsed (make-symbol "elapsed"))
         (name (if (consp phase) (car phase) phase))
         (size (and (consp phase) (cadr phase)))
         (slot (or (cl-position name pimacs--metrics-phase-names)
                   (error "Unknown metrics phase: %S" phase))))
    `(let ((,state pimacs--metrics-state))
       (if (not ,state)
           (progn ,@body)
         (let ((,start (car (time-convert nil 1000000))))
           (unwind-protect
               (progn ,@body)
             (let* ((,elapsed (max 0 (- (car (time-convert nil 1000000)) ,start)))
                    (,bucket (aref (pimacs--metrics-phases ,state) ,slot))
                    (,input ,size))
               (pimacs--metrics-record ,bucket ,start ,elapsed ,input)
               ,@(when (memq name pimacs--metrics-source-phases)
                   `((pimacs--metrics-record
                      (aref (aref ,bucket 5) pimacs--metrics-source)
                      ,start ,elapsed ,input))))))))))

(defun pimacs--metrics-phase-row (bucket)
  `((count . ,(aref bucket 0))
    (total_ms . ,(/ (aref bucket 1) 1000.0))
    (max_ms . ,(/ (aref bucket 2) 1000.0))
    ,@(when-let* ((start (aref bucket 3)))
        `((max_started_unix_s . ,(/ start 1000000.0))))
    ,@(when-let* ((size (aref bucket 4)))
        `((max_input . ,size)))
    ,@(when-let* ((sources (aref bucket 5)))
        `((by_source . ,(cl-loop for name across pimacs--metrics-source-names
                                 for sub across sources
                                 when (> (aref sub 0) 0)
                                 collect (cons name (pimacs--metrics-phase-row sub))))))))

(defun pimacs--metrics-reset-bucket (bucket)
  (aset bucket 0 0)
  (aset bucket 1 0)
  (aset bucket 2 0)
  (aset bucket 3 nil)
  (aset bucket 4 nil)
  (when-let* ((sources (aref bucket 5)))
    (mapc #'pimacs--metrics-reset-bucket sources)))

(defun pimacs--metrics-append (file line)
  ;; No file handlers, user write hooks, fsync, or visiting buffers.
  (let* ((file-name-handler-alist nil)
         (attrs (file-attributes file))
         (coding-system-for-write 'utf-8-unix)
         (write-region-annotate-functions nil)
         (write-region-post-annotation-function nil)
         (write-region-inhibit-fsync t)
         (buffer-file-format nil))
    (when (and attrs (not (and (null (file-attribute-type attrs))
                              (file-regular-p file)
                              (= (file-modes file) #o600))))
      (error "Metrics destination must be a regular, mode 0600 file"))
    (when (> (+ (if attrs (file-attribute-size attrs) 0) (string-bytes line))
             pimacs--metrics-file-limit)
      (error "Metrics file reached its size limit"))
    (with-file-modes #o600
      (write-region line nil file t 'silent))))

(defun pimacs--metrics-flush (state)
  (let* ((wall (float-time))
         (cpu (float-time (get-internal-run-time)))
         (gc-count gcs-done)
         (gc-time gc-elapsed)
         (phases (pimacs--metrics-phases state))
         (row `((version . 3) (pid . ,(emacs-pid)) (unix_s . ,wall)
                (interval_ms . ,(* 1000.0 (- wall (pimacs--metrics-wall state))))
                (emacs_cpu_ms . ,(* 1000.0 (- cpu (pimacs--metrics-cpu state))))
                (gc_count . ,(- gc-count (pimacs--metrics-gc-count state)))
                (gc_ms . ,(* 1000.0 (- gc-time (pimacs--metrics-gc-time state))))
                (previous_flush_ms . ,(pimacs--metrics-flush-ms state))
                ,@(cl-loop for phase across pimacs--metrics-phase-names
                           for bucket across phases
                           for i from 0
                           when (or (< i 3) (> (aref bucket 0) 0))
                           collect (cons phase (pimacs--metrics-phase-row bucket)))
                (responses . ,(pimacs--metrics-responses state))
                (max_responses_per_dispatch . ,(pimacs--metrics-max-responses state)))))
    (pimacs--metrics-append (pimacs--metrics-file state)
                            (concat (json-serialize row) "\n"))
    (mapc #'pimacs--metrics-reset-bucket phases)
    (setf (pimacs--metrics-responses state) 0
          (pimacs--metrics-max-responses state) 0
          (pimacs--metrics-wall state) wall
          (pimacs--metrics-cpu state) cpu
          (pimacs--metrics-gc-count state) gc-count
          (pimacs--metrics-gc-time state) gc-time
          (pimacs--metrics-flush-ms state) (* 1000.0 (- (float-time) wall)))))

(defun pimacs--metrics-tick (state)
  (when (and (eq state pimacs--metrics-state)
             ;; A listener can yield to timers within a process filter.
             (not pimacs--metrics-in-filter)
             ;; Do not write in bursts if Emacs tries to catch up after a stall.
             (not (< 0 (- (float-time) (pimacs--metrics-wall state))
                     (/ pimacs--metrics-period 2.0))))
    (condition-case err
        (pimacs--metrics-flush state)
      (error
       (cancel-timer (pimacs--metrics-timer state))
       (setq pimacs--metrics-state nil)
       (message "Pimacs UI metrics stopped: %s" (error-message-string err))))))

(defun pimacs--metrics-configure (value)
  (let ((file (and value (expand-file-name value))))
    (when (and file (file-remote-p file))
      (user-error "Pimacs UI metrics require a local file"))
    (unless (and pimacs--metrics-state
                 (equal file (pimacs--metrics-file pimacs--metrics-state))
                 ;; Restart an older recorder on reload, retaining its file.
                 (= (length (pimacs--metrics-phases pimacs--metrics-state))
                    (length pimacs--metrics-phase-names)))
      (when pimacs--metrics-state
        (cancel-timer (pimacs--metrics-timer pimacs--metrics-state)))
      (setq pimacs--metrics-state nil)
      (when file
        (setq pimacs--metrics-state
              (pimacs--make-metrics :file file :wall (float-time)
                                   :cpu (float-time (get-internal-run-time))
                                   :gc-count gcs-done :gc-time gc-elapsed))
        (setf (pimacs--metrics-timer pimacs--metrics-state)
              (run-at-time pimacs--metrics-period pimacs--metrics-period
                           #'pimacs--metrics-tick pimacs--metrics-state))))))

(defun pimacs--metrics-set-file (symbol value)
  (pimacs--metrics-configure value)
  (set-default symbol value))

(defcustom pimacs-ui-metrics-file nil
  "Local JSON Lines file for continuous, coarse UI diagnostics, or nil.
Use `setopt' or Customize to start or stop collection.  Use a separate
file per Emacs, preferably in an ignored private directory.  New files
are created with mode 0600; existing files must already have that mode.

Append one row about every five seconds, including idle intervals.  Rows
contain only timing and counts, not RPC payloads or chat content.  Phases
measure inclusive wall time and can overlap, including on reentry.  CPU
and GC counters describe all of Emacs, not just Pimacs.  A busy Emacs can
delay the write; unfinished work does not appear in phase totals yet.
Collection stops on write error or at 32 MiB without truncating history.
Disabling discards the partial interval; previously written rows remain."
  :type '(choice (const :tag "Off" nil) file)
  :initialize #'custom-initialize-default
  :set #'pimacs--metrics-set-file
  :group 'pimacs)

;; Honor saved settings on initial load, without duplicating timers on reload.
(pimacs--metrics-configure (default-value 'pimacs-ui-metrics-file))

(defun pimacs--response-success-p (response)
  (let ((success (pimacs--json-get response :success)))
    (and response success (not (pimacs--json-false-p success)))))

(defvar pimacs--agents (make-hash-table :test 'equal))
(defvar pimacs--response-callbacks (make-hash-table :test 'equal))

(cl-defstruct pimacs-response-callback
  process buffer function)

(defvar pimacs--event-listeners (make-hash-table :test 'equal))
(defvar pimacs--event-batch-listeners (make-hash-table :test 'equal))

(defconst pimacs--batchable-event-types '("message_update"))
(defconst pimacs--event-batch-size 10)

(defvar pimacs--request-counter 0)

(defun pimacs--current-agent ()
  (gethash pimacs--project-key pimacs--agents))

(defun pimacs--next-request-id ()
  (number-to-string (cl-incf pimacs--request-counter)))

;;; Agent

(defun pimacs--dispatch-response (process response)
  (let* ((request-id (plist-get response :id))
         (callback (gethash request-id pimacs--response-callbacks)))
    (when (and callback
               (eq process (pimacs-response-callback-process callback)))
      (let ((buffer (pimacs-response-callback-buffer callback))
            (fn (pimacs-response-callback-function callback)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (pimacs--with-metrics-source rpc_callback
              (pimacs--with-phase-metrics rpc_callback
                (funcall fn response))))))
      (remhash request-id pimacs--response-callbacks))))

(defun pimacs--dispatch-event-listener (listener event)
  (when (buffer-live-p (car listener))
    (with-current-buffer (car listener)
      (funcall (cdr listener) event))))

(defun pimacs--dispatch-event-listeners (listeners event)
  (dolist (listener (mapcar #'cdr listeners))
    (pimacs--dispatch-event-listener listener event)))

(defun pimacs--dispatch-event (event)
  (let ((key pimacs--project-key))
    (pimacs--dispatch-event-listeners
     (gethash (cons key t) pimacs--event-listeners) event)
    (pimacs--dispatch-event-listeners
     (gethash (cons key (plist-get event :type)) pimacs--event-listeners) event)))

(defun pimacs--dispatch-event-batch (events)
  (let* ((key pimacs--project-key)
         (type (plist-get (car events) :type))
         (listeners (gethash (cons key type) pimacs--event-batch-listeners)))
    (if listeners
        (progn
          (dolist (event events)
            (pimacs--dispatch-event-listeners
             (gethash (cons key t) pimacs--event-listeners) event))
          (pimacs--dispatch-event-listeners listeners events))
      (dolist (event events)
        (pimacs--dispatch-event event)))))

(defun pimacs--set-event-subscriber (table name id listener)
  (let* ((key (cons pimacs--project-key name))
         (subscribers (gethash key table))
         (entry (cons (current-buffer) listener)))
    (if (assoc id subscribers)
        (setf (alist-get id subscribers nil nil #'equal) entry)
      (setq subscribers (append subscribers (list (cons id entry)))))
    (puthash key subscribers table)))

(defun pimacs--remove-event-subscriber (table name id)
  (let* ((key (cons pimacs--project-key name))
         (subscribers (gethash key table)))
    (setf (alist-get id subscribers nil t #'equal) nil)
    (if subscribers
        (puthash key subscribers table)
      (remhash key table))))

(defun pimacs--set-event-listener (name id listener)
  (pimacs--set-event-subscriber pimacs--event-listeners name id listener))

(defun pimacs--remove-event-listener (name id)
  (pimacs--remove-event-subscriber pimacs--event-listeners name id))

(defun pimacs--set-event-batch-listener (name id listener)
  (pimacs--set-event-subscriber pimacs--event-batch-listeners name id listener))

(defun pimacs--remove-event-batch-listener (name id)
  (pimacs--remove-event-subscriber pimacs--event-batch-listeners name id))

(defun pimacs--batchable-event-p (event)
  (member (plist-get event :type) pimacs--batchable-event-types))

(defun pimacs--dispatch-responses (process responses)
  (let (batch)
    (dolist (response responses)
      (let ((batchable (pimacs--batchable-event-p response)))
        (if (and batchable
                 batch
                 (equal (plist-get response :type) (plist-get (car batch) :type))
                 (< (length batch) pimacs--event-batch-size))
            (push response batch)
          (when batch
            (pimacs--dispatch-event-batch (nreverse batch))
            (setq batch nil))
          (if batchable
              (push response batch)
            (pimacs--dispatch process response)))))
    (when batch
      (pimacs--dispatch-event-batch (nreverse batch)))))

(defun pimacs--dispatch (process response)
  (cl-case (intern (plist-get response :type))
    ((response) (pimacs--dispatch-response process response))
    (t (pimacs--dispatch-event response))))

(defun pimacs--send-command (type args &optional callback)
  (let ((agent (pimacs--current-agent)))
    (unless agent
      (error "Agent does not exist.  Run M-x pimacs-restart-chat to start it again"))

    (let* ((request-id (pimacs--next-request-id))
           (command (pimacs--plist-merge (list :id request-id :type type) args))
           (encoded-command (pimacs--json-encode command))
           (payload (concat encoded-command "\n")))
      (pimacs--maybe-log-rpc "input" encoded-command)
      (process-send-string agent payload)
      (when callback
        (puthash request-id
                 (make-pimacs-response-callback :process agent
                                                :buffer (current-buffer)
                                                :function callback)
                 pimacs--response-callbacks))
      request-id)))

(defun pimacs--send-command-sync (name args)
  (let* ((start-time (current-time))
         (response nil))
    (pimacs--send-command name args (lambda (resp) (setq response resp)))
    (while (not response)
      (accept-process-output nil 0.01)
      (when (> (pimacs--seconds-elapsed-since start-time) pimacs-sync-request-timeout)
        (error "Sync request timed out %s" name)))
    response))

(defun pimacs--net-sentinel (process message)
  (let ((project-name (process-get process 'project-name)))
    (message "(%s) pimacs exits: %s." project-name (string-trim message))
    (ignore-errors
      (kill-buffer (process-buffer process)))
    (pimacs--cleanup-agent process)))

(defun pimacs--net-filter (process data)
  (let ((pimacs--metrics-in-filter t))
    (pimacs--with-phase-metrics (filter (length data))
      (with-current-buffer (process-buffer process)
        (goto-char (point-max))
        (insert data))
      (when (string-search "\n" data)
        (pimacs--decode-response process)))))

(defun pimacs--enough-response-p ()
  (goto-char (point-min))
  (save-excursion
    (when (search-forward "{" nil t)
      (search-forward "\n" nil t))))

(defun pimacs--read-responses ()
  (let (responses)
    (while (pimacs--enough-response-p)
      (search-forward "{")
      (backward-char 1)
      (let ((raw-start (point)))
        (condition-case err
            (let ((response (pimacs--json-read-object)))
              (when pimacs-log-rpc
                (pimacs--maybe-log-rpc "output" (buffer-substring-no-properties raw-start (point))))
              (delete-region (point-min) (point))
              (when response
                (push response responses)))
          (json-parse-error
           (goto-char raw-start)
           (message "pimacs JSON parse error: %s\n  %s"
                    (error-message-string err)
                    (buffer-substring-no-properties
                     (line-beginning-position) (point-max)))
           (forward-line 1)
           (delete-region (point-min) (point))))))
    (nreverse responses)))

(defun pimacs--decode-response (process)
  (with-current-buffer (process-buffer process)
    (let* ((responses (pimacs--with-phase-metrics decode
                        (pimacs--read-responses)))
           (state pimacs--metrics-state)
           (count (and state (length responses))))
      (when state
        (cl-incf (pimacs--metrics-responses state) count)
        (setf (pimacs--metrics-max-responses state)
              (max (pimacs--metrics-max-responses state) count)))
      (ignore-error quit
        (pimacs--with-phase-metrics (dispatch count)
          (pimacs--with-metrics-source live_event
            (pimacs--dispatch-responses process responses)))))))

(defun pimacs--agent-version ()
  (pimacs--with-temp-buffer
    (with-connection-local-variables
      (let* ((process-arguments (append pimacs-flags '("--version")))
             (command-line (mapconcat #'shell-quote-argument (cons pimacs-executable process-arguments) " "))
             (stderr-file (make-temp-file "pimacs-version-stderr-")))
        (unwind-protect
            (let ((exit-code (apply #'process-file pimacs-executable nil
                                    (list (current-buffer) stderr-file) nil
                                    process-arguments)))
              (if (zerop exit-code)
                  (string-trim (buffer-string))
                (let ((output (buffer-string))
                      (stderr (pimacs--with-temp-buffer
                                (insert-file-contents stderr-file)
                                (buffer-string))))
                  (with-current-buffer (get-buffer-create "*pimacs-version-error*")
                    (let ((inhibit-read-only t))
                      (erase-buffer)
                      (insert (format "Failed to run `%s`.\n" command-line))
                      (insert (format "\nExit code: %d\n" exit-code))
                      (insert (format "\nOutput:\n%s" output))
                      (insert (format "\nStderr:\n%s" stderr)))
                    (special-mode)
                    (goto-char (point-min))
                    (pop-to-buffer (current-buffer)))
                  (error "Failed to run `%s' (exit code %d)" command-line exit-code))))
          (delete-file stderr-file))))))

(defun pimacs--agent-version-compatible-p (version)
  (condition-case nil
      (version-list-<= (version-to-list pimacs--minimum-version)
                       (version-to-list version))
    (error nil)))

(defun pimacs--check-agent-version (version)
  (unless (pimacs--agent-version-compatible-p version)
    (error "Pi agent version %s is older than minimum supported version %s"
           version pimacs--minimum-version)))

(defun pimacs--start-agent (key)
  (when (pimacs--current-agent)
    (error "Agent already exist"))

  (let ((default-directory (pimacs--project-root)))
    (with-connection-local-variables
      (let ((version (pimacs--agent-version)))
        (pimacs--check-agent-version version)
        (message "(%s) Starting pimacs version %s..." (pimacs--project-name) version)
        (let* ((process-environment (append pimacs-process-environment process-environment))
               (buf (generate-new-buffer (pimacs--agent-buffer-name)))
               (process-arguments (append pimacs-flags '("--mode" "rpc")))
               (process
                (make-process :name "pi"
                              :buffer buf
                              :command (cons pimacs-executable process-arguments)
                              ;; Use a pipe to communicate with the subprocess. This fixes a hang
                              ;; when a >1k message is sent on macOS.
                              :connection-type 'pipe
                              :coding 'utf-8-unix
                              :noquery t
                              :stderr (get-buffer-create "*pimacs-stderr*")
                              :file-handler t)))
          (set-process-coding-system process 'utf-8-unix 'utf-8-unix)
          (set-process-filter process #'pimacs--net-filter)
          (set-process-sentinel process #'pimacs--net-sentinel)
          (with-current-buffer (process-buffer process)
            (buffer-disable-undo)
            (setq-local pimacs--project-key key))
          (process-put process 'project-key key)
          (process-put process 'project-root default-directory)
          (process-put process 'project-name (pimacs--project-name))
          (puthash key process pimacs--agents)
          (message "(%s) pimacs agent started successfully." (pimacs--project-name)))))))

(defun pimacs--agent-add-cleanup (process fn)
  "Register FN as a cleanup callback for PROCESS.
Cleanup callbacks are run when the agent process exits."
  (push fn (process-get process 'pimacs--agent-cleanup-fns)))

(defun pimacs--agent-remove-cleanup (process fn)
  "Remove FN from the cleanup callbacks of PROCESS."
  (let ((cleanup-fns (process-get process 'pimacs--agent-cleanup-fns)))
    (process-put process 'pimacs--agent-cleanup-fns
                 (delq fn cleanup-fns))))

(defun pimacs--cleanup-agent (process)
  "Run cleanup callbacks registered on PROCESS and remove from agents table."
  (let ((project-key (process-get process 'project-key)))
    (pimacs--hash-remove-if
     (lambda (_ callback)
       (eq (pimacs-response-callback-process callback) process))
     pimacs--response-callbacks)
    (when (eq (gethash project-key pimacs--agents) process)
      (remhash project-key pimacs--agents))
    (dolist (fn (process-get process 'pimacs--agent-cleanup-fns))
      (ignore-errors (funcall fn)))
    (process-put process 'pimacs--agent-cleanup-fns nil)))

;;; Utility commands

(defun pimacs--kill-agent (&optional skip-cleanup-fn)
  "Kill the agent process.
When SKIP-CLEANUP-FN is non-nil, that cleanup callback is
removed before killing, so it won't run when the process exits."
  (when-let* ((agent (pimacs--current-agent)))
    (when skip-cleanup-fn
      (pimacs--agent-remove-cleanup agent skip-cleanup-fn))
    (delete-process agent)))

(provide 'pimacs-agent)

;;; pimacs-agent.el ends here
