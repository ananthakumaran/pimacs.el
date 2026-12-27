;;; pimacs-integration-tests --- This file contains automated integration tests for pimacs.el -*- lexical-binding: t; -*-

;;; Code:

;; Test setup:

(require 'cl-lib)
(require 'ert)
(require 'url-util)

;; development only packages, not declared as a package-dependency
(package-initialize)

(require 'undercover)
(undercover)

(require 'pimacs)

(defun pimacs-project-try-project (dir)
  (let ((root (locate-dominating-file dir ".project")))
    (when root
      (cons 'transient root))))

(add-hook 'project-find-functions #'pimacs-project-try-project)

(defconst pimacs-integration-directory
  (file-name-directory
   (or (and load-file-name
            (file-truename load-file-name))
       (and buffer-file-name
            (file-truename buffer-file-name)))))

(defconst pimacs-tape-directory (expand-file-name "fixture/tapes" pimacs-integration-directory))
(defconst pimacs-integration-remote-directory
  (when (getenv "PIMACS_INTEGRATION_TRAMP")
    (format "/ssh:pimacs@127.0.0.1#%s:/srv/pimacs-tramp/"
            (or (getenv "PIMACS_TRAMP_PORT") "2222"))))

(when pimacs-integration-remote-directory
  (load (expand-file-name "tramp/setup.el" pimacs-integration-directory) nil t))

(defconst pimacs-project-directory
  (expand-file-name "project" (or pimacs-integration-remote-directory
                                  pimacs-integration-directory)))
(defconst pimacs-project-agent-directory (expand-file-name "agent" pimacs-project-directory))

(defun pimacs-fixture-mode ()
  (or (getenv "FIXTURE_MODE") "replay"))

(defconst pimacs-silenced-integration-message-patterns
  '("^(.*) Starting pimacs version .+\.\.\.$"
    "^(.*) pimacs agent started successfully\.$"
    "^(.*) pimacs exits: killed\\(: [0-9]+\\)?\\.$"
    "^Couldn.?t find project root folder\\. Using .+ as project root\\.$"
    "^Copied last assistant message to clipboard\.$"))

(defmacro pimacs-with-silenced-integration-messages (&rest body)
  (declare (indent 0))
  `(let* ((message-fn (symbol-function 'message))
          (settings-file (expand-file-name "settings.json" pimacs-project-agent-directory))
          (original-settings (with-temp-buffer
                               (insert-file-contents settings-file)
                               (buffer-string))))
     (unwind-protect
         (cl-letf (((symbol-function 'message)
                    (lambda (format-string &rest args)
                      (let ((text (apply #'format-message format-string args)))
                        (unless (or (string-empty-p text)
                                    (cl-some (lambda (pattern)
                                               (string-match-p pattern text))
                                             pimacs-silenced-integration-message-patterns))
                          (apply message-fn format-string args))))))
           ,@body)
       ;; Restore settings file to original content
       (write-region original-settings nil settings-file nil 'silent))))

(defvar pimacs-integration-tools "read,bash,edit,write,grep,find,ls,cowsay")

(defmacro pimacs-with-integration-project (scenario &rest body)
  (declare (indent 1))
  `(pimacs-with-silenced-integration-messages
     (let* ((default-directory pimacs-project-directory)
            (enable-local-variables :all)
            (fixture-process-environment
             (list (concat "FIXTURE_SCENARIO=" ,scenario)
                   (concat "PI_CODING_AGENT_DIR=" (file-local-name pimacs-project-agent-directory))
                   (concat "FIXTURE_MODE=" (pimacs-fixture-mode))))
            (process-environment
             (append fixture-process-environment process-environment))
            (pimacs-flags
             (list "--tools" pimacs-integration-tools "--extension"
                   (file-local-name
                    (expand-file-name "fixture" (or pimacs-integration-remote-directory
                                                    pimacs-integration-directory))))))
       (let ((sessions-dir (expand-file-name "sessions" pimacs-project-agent-directory)))
         (when (file-exists-p sessions-dir)
           (delete-directory sessions-dir t)
           (make-directory sessions-dir)))
       (pimacs-chat)
       (sleep-for 2)
       ;; Always quit the chat, even when a check fails, so the agent
       ;; process (and its proxay child) is torn down and the next test
       ;; starts with a fresh proxy instead of reusing stale state.
       (unwind-protect
           (progn
             ,@body
             (when pimacs-integration-remote-directory
               (pimacs-integration-assert-remote-session))
             (pimacs-drain-process-output)
             (pimacs-integration-check-resume-candidates)
             (pimacs-render-pending-history)
             (pimacs--with-chat-buffer
               (pimacs--force-update-header-line)
               (pimacs-check-tape ,scenario ".txt"
                                  (buffer-substring (point-min) (point-max)))
               (pimacs-check-tape ,scenario "-copy.txt"
                                  (pimacs-copy-section-transcript))
               (pimacs-check-tape
                ,scenario "-header.txt"
                (replace-regexp-in-string
                 "%%" "%"
                 (pimacs--format-state-line pimacs-header-line-format)
                 t t))))
         (pimacs-quit-chat)))))

(defvar pimacs-settle-time (if (getenv "CI") 1 0.1))
(defvar pimacs-poll-interval (if (getenv "CI") 0.5 0.05))

(defun pimacs-drain-process-output (&optional timeout)
  (let* ((timeout (or timeout 120))
         (start (current-time))
         (buffer (pimacs--current-chat)))
    (sleep-for pimacs-settle-time)
    (when buffer
      (with-current-buffer buffer
        (while (and pimacs--agent-state
                    (< (time-to-seconds (time-subtract (current-time) start)) timeout))
          (accept-process-output nil pimacs-poll-interval))))
    (sleep-for pimacs-settle-time)))

(defun pimacs-render-pending-history ()
  (pimacs--with-chat-buffer
    (while pimacs--history-render-pending
      (pimacs--history-render-idle
       (current-buffer) pimacs--history-render-generation))))

(defun pimacs-integration-assert-remote-session ()
  (let* ((agent (pimacs--current-agent))
         (response (pimacs--send-command-sync "get_state" '()))
         (path (plist-get (plist-get response :data) :sessionFile)))
    (should (process-get agent 'remote-command))
    (should (equal (process-get agent 'project-root)
                   (file-name-as-directory pimacs-project-directory)))
    (should (pimacs--response-success-p response))
    (should (string-prefix-p
             (concat (file-local-name pimacs-project-agent-directory) "/sessions/") path))
    (let ((file (concat (file-remote-p pimacs-project-directory) path)))
      (when (file-exists-p file)
        (let ((record (pimacs-session-read-record file)))
          (should record)
          (should (equal (pimacs-session-record-cwd record)
                         pimacs-project-directory)))))))

(defun pimacs-integration-check-resume-candidates ()
  (let* ((directory (expand-file-name "sessions" pimacs-project-agent-directory))
         (records (pimacs-session-with-ancestors
                   (pimacs-session-recent-records
                    directory t pimacs-resume-max-sessions)))
         (candidates (pimacs-session--resume-candidates records)))
    (pimacs-check-tape
     (symbol-name (ert-test-name (ert-running-test))) "-resume-tree.txt"
     (mapconcat (lambda (candidate)
                  (substring-no-properties (car candidate)))
                candidates "\n"))))


(defmacro pimacs-with-editor-buffer (&rest body)
  (declare (indent 0))
  `(progn
     (pimacs-drain-process-output)
     (let ((buffer (get-buffer "*pimacs-edit*")))
       (when buffer
         (with-current-buffer buffer
           ,@body)))
     (pimacs-drain-process-output)))

(defun pimacs-normalize-buffer-text (text)
  (let* ((temporary-directory
          (let ((default-directory pimacs-project-directory))
            (temporary-file-directory)))
         (abbreviated-project-directory
          (abbreviate-file-name pimacs-project-directory))
         (abbreviated-temporary-file-directory
          (abbreviate-file-name temporary-directory))
         (session_dir (concat "--" (replace-regexp-in-string "/" "-"
                                                             (substring (file-local-name pimacs-project-directory) 1))
                              "--")))
    (->> text
         (replace-regexp-in-string
          (concat "^Session exported to: "
                  (regexp-quote (or (file-remote-p pimacs-project-directory) "")))
          "Session exported to: ")
         (replace-regexp-in-string (regexp-quote pimacs-project-directory) "PROJECT_DIR")
         (replace-regexp-in-string
          (regexp-quote abbreviated-project-directory) "PROJECT_DIR")
         (replace-regexp-in-string
          (regexp-quote (file-local-name pimacs-project-directory)) "PROJECT_DIR")
         (replace-regexp-in-string
          "/[^[:space:]`\"']*/integration/project" "PROJECT_DIR")
         (replace-regexp-in-string (regexp-quote session_dir) "SESSION_DIR")
         (replace-regexp-in-string
          (concat (regexp-quote (file-name-as-directory temporary-directory))
                  "pimacs-parent-[^/]+/")
          "PARENT_DIR/")
         (replace-regexp-in-string
          (concat
           (regexp-quote
            (file-name-as-directory abbreviated-temporary-file-directory))
           "pimacs-parent-[^/]+/")
          "PARENT_DIR/")
         (replace-regexp-in-string "\\b[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{12\\}" "UUID")
         (replace-regexp-in-string "\\b[0-9a-f]\\{8\\}\\b" "UUID")
         (replace-regexp-in-string "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}T[0-9]\\{2\\}-[0-9]\\{2\\}-[0-9]\\{2\\}-[0-9]\\{3\\}Z" "TIMESTAMP")
         (replace-regexp-in-string "\\(?:just now\\|[0-9]+ [[:alpha:]]+ ago\\)" "RELATIVE_TIME")
         (replace-regexp-in-string "^Wall time [0-9.]+ seconds$" "Wall time DURATION seconds")
         (replace-regexp-in-string "~?/[^[:space:]\"']*/pi-codemode-[0-9a-f]\\{16\\}\\.txt" "CODEMODE_OUTPUT")
         (replace-regexp-in-string "~?/[^[:space:]\"']*/pi-bash-[0-9a-f]\\{16\\}\\.log" "BASH_OUTPUT")
         (replace-regexp-in-string "[0-9]\\{2\\} [[:alpha:]]\\{3\\} [0-9]\\{4\\}, [0-9]\\{2\\}:[0-9]\\{2\\}" "DISPLAY_TIMESTAMP"))))

(defun pimacs--force-update-header-line ()
  (let ((state-response (pimacs--send-command-sync "get_state" '()))
        (stats-response (pimacs--send-command-sync "get_session_stats" '())))
    (when (and (pimacs--response-success-p state-response)
               (pimacs--response-success-p stats-response))
      (pimacs--set-header-line-state (plist-get state-response :data)
                                     (plist-get stats-response :data)))))

(defun pimacs-check-tape (scenario suffix text)
  (let* ((tape-file (expand-file-name (concat scenario suffix) pimacs-tape-directory))
         (current-text (pimacs-normalize-buffer-text text))
         (fixture-mode (pimacs-fixture-mode)))
    (when (and pimacs-integration-remote-directory (not (file-exists-p tape-file)))
      (ert-fail (format "Missing replay tape: %s" tape-file)))
    (if (or (not (file-exists-p tape-file))
            (string= fixture-mode "record"))
        (write-region current-text nil tape-file nil 'silent)
      (let ((expected (pimacs-normalize-buffer-text
                       (with-temp-buffer
                         (insert-file-contents tape-file)
                         (buffer-string)))))
        (unless (string= current-text expected)
          (let ((temp-file (make-temp-file "pimacs-tape-")))
            (unwind-protect
                (progn
                  (write-region current-text nil temp-file nil 'silent)
                  (with-temp-buffer
                    (call-process "diff" nil (current-buffer) nil "-u" tape-file temp-file)
                    (message "Tape mismatch for %s:\n%s" scenario (buffer-string))
                    (ert-fail (format "Tape mismatch for %s" scenario))))
              (delete-file temp-file))))))))

(defun pimacs-copy-section-transcript-label (section)
  (let* ((type (pimacs-section-type section))
         (info (pimacs-section-info section))
         (tool-name
          (pcase type
            ('tool-call
             (and info (pimacs-section-tool-call-info-tool-name info)))
            ('tool-result
             (and info (pimacs-section-tool-result-info-tool-name info))))))
    (if tool-name
        (format "%s (%s)" type tool-name)
      (symbol-name type))))

(defun pimacs-copy-section-transcript ()
  (save-excursion
    (let ((sections (cdr (pimacs-section--all-sections
                          pimacs-section--root-section)))
          (index 0)
          entries)
      (dolist (section sections)
        (cl-incf index)
        (goto-char (pimacs-section-beginning section))
        (let (copied)
          (cl-letf (((symbol-function 'kill-new)
                     (lambda (text &rest _)
                       (setq copied text)))
                    ((symbol-function 'message)
                     (lambda (&rest _))))
            (pimacs-copy-section))
          (push (format "== %d %s ==\n%s"
                        index
                        (pimacs-copy-section-transcript-label section)
                        (substring-no-properties copied))
                entries)))
      (if entries
          (concat (mapconcat #'identity (nreverse entries) "\n\n") "\n")
        ""))))

(defun pimacs-wait-until (predicate &optional timeout)
  (let ((timeout (or timeout 120))
        (start (current-time)))
    (while (and (not (funcall predicate))
                (< (time-to-seconds (time-subtract (current-time) start)) timeout))
      (accept-process-output nil pimacs-poll-interval))
    (should (funcall predicate))))

(defun pimacs-wait-for-search (buffer &optional timeout)
  (pimacs-wait-until
   (lambda ()
     (with-current-buffer buffer
       ;; Batch Emacs does not run this idle timer while waiting.
       (when (and pimacs-search--entry-queue
                  (timerp pimacs-search--drain-timer))
         (pimacs-search--drain-queue
          (current-buffer) pimacs-search--generation))
       (and (null pimacs-search--pipeline-process)
            (null pimacs-search--entry-queue))))
   (or timeout 10)))

(defun pimacs-search-test-activate-button (buffer &rest properties)
  (with-current-buffer buffer
    (let ((position
           (cl-loop for position from (point-min) below (point-max)
                    when (and (button-at position)
                              (cl-loop for (property value) on properties by #'cddr
                                       always (equal
                                               (button-get (button-at position)
                                                           property)
                                               value)))
                    return position)))
      (should position)
      (button-activate (button-at position)))))

(defun pimacs-search-test-exercise-controls (buffer)
  (pimacs-search-test-activate-button
   buffer 'pimacs-search-value 'regexp)
  (pimacs-search-test-activate-button
   buffer 'pimacs-search-value 'sensitive)
  (pimacs-search-test-activate-button
   buffer 'pimacs-search-value 'all)
  (pimacs-search-test-activate-button
   buffer 'pimacs-search-filter 'assistant)
  (cl-letf (((symbol-function 'read-number)
             (lambda (&rest _) 2)))
    (pimacs-search-test-activate-button
     buffer 'pimacs-search-focus 'context
     'pimacs-search-context-direction 'before))
  (pimacs-search-test-activate-button
   buffer 'action #'pimacs-search--clear-context)
  (cl-letf (((symbol-function 'read-directory-name)
             (lambda (_prompt directory &rest _) directory)))
    (pimacs-search-test-activate-button
     buffer 'pimacs-search-focus 'directory)))

(defun pimacs-search-session-and-wait
    (query &optional customizations tape-scenario action)
  (let* ((pimacs-session-directory
          (if (plist-member customizations :directory)
              (plist-get customizations :directory)
            (expand-file-name "sessions" pimacs-project-agent-directory)))
         (pimacs-search-default-scope
          (if (plist-member customizations :scope)
              (plist-get customizations :scope)
            pimacs-search-default-scope))
         (pimacs-search-default-search-type
          (if (plist-member customizations :search-type)
              (plist-get customizations :search-type)
            pimacs-search-default-search-type))
         (pimacs-search-default-case
          (if (plist-member customizations :case)
              (plist-get customizations :case)
            pimacs-search-default-case))
         (pimacs-search-default-context
          (if (plist-member customizations :context)
              (plist-get customizations :context)
            pimacs-search-default-context))
         (pimacs-search-default-filters
          (if (plist-member customizations :filters)
              (plist-get customizations :filters)
            pimacs-search-default-filters))
         (expect-results
          (if (plist-member customizations :expect-results)
              (plist-get customizations :expect-results)
            t)))
    (save-window-excursion
      (unwind-protect
          (progn
            (pimacs-search-sessions query)
            (let ((buffer (get-buffer pimacs-search--buffer-name)))
              (pimacs-wait-for-search buffer)
              (when action
                (funcall action buffer)
                (pimacs-wait-for-search buffer))
              (with-current-buffer buffer
                (when expect-results
                  (should (> pimacs-search--rendered-count 0)))
                (pimacs-check-tape
                 (or tape-scenario "session-search") ".txt"
                 (buffer-substring (point-min) (point-max))))))
        (when-let* ((buffer (get-buffer pimacs-search--buffer-name)))
          (unwind-protect
              (with-current-buffer buffer
                (pimacs-search--cancel-pipeline))
            (kill-buffer buffer)))))))


(defmacro pimacs-wait-for-agent-event (predicate &rest body)
  (declare (indent 1))
  `(let (matched-event)
     (unwind-protect
         (progn
           (pimacs--with-chat-buffer
             (pimacs--set-event-listener
              t 'pimacs-wait-for-agent-event
              (lambda (event)
                (when (and (null matched-event)
                           (funcall ,predicate event))
                  (setq matched-event event)))))
           ,@body
           (pimacs-wait-until (lambda () matched-event))
           matched-event)
       (pimacs--with-chat-buffer
         (pimacs--remove-event-listener t 'pimacs-wait-for-agent-event)))))

(defun pimacs-send-command-and-wait (command)
  (pimacs-send-prompt command)
  (pimacs-drain-process-output))

(defun pimacs-send-prompt-and-wait (prompt)
  (pimacs-wait-for-agent-event
      (lambda (event) (equal (plist-get event :type) "agent_settled"))
    (pimacs-send-prompt prompt))
  (pimacs-drain-process-output))

(defun pimacs-assert-prompt (buffer expected)
  (with-current-buffer buffer
    (should (equal (widget-value pimacs--prompt-widget) expected))))

(defmacro pimacs-with-minibuffer-input (input &rest body)
  (declare (indent 1))
  `(let ((executing-kbd-macro t)
         (completion-styles '(flex))
         (unread-command-events
          (append (listify-key-sequence ,input)
                  unread-command-events)))
     ,@body))

(defun pimacs-assert-visited-file (file visit)
  (let ((existing (get-file-buffer file))
        (xref--history (cons nil nil)))
    (unwind-protect
        (save-window-excursion
          (save-current-buffer
            (funcall visit)
            (should (equal buffer-file-name file))
            (should (file-exists-p buffer-file-name))
            (should (> (buffer-size) 0))))
      (unless existing
        (when-let* ((buffer (get-file-buffer file)))
          (kill-buffer buffer))))))

(defun pimacs-assert-search-resume (query)
  (let ((chats (mapcar #'cdr (pimacs--active-chat-candidates)))
        (process-environment (copy-sequence process-environment))
        search-buffer resumed-chat)
    (setenv "FIXTURE_MODE" "replay")
    (setenv "FIXTURE_SCENARIO" "resume-standalone-resumed")
    (save-window-excursion
      (unwind-protect
          (progn
            (pimacs-search-sessions query)
            (setq search-buffer (get-buffer pimacs-search--buffer-name))
            (pimacs-wait-for-search search-buffer)
            (with-current-buffer search-buffer
              (should (> pimacs-search--rendered-count 0))
              (let ((section (car (hash-table-values pimacs-search--session-sections))))
                (should section)
                (goto-char (pimacs-section-beginning section))
                (pimacs-search-resume-at-point-new-buffer)))
            (pimacs-wait-until
             (lambda ()
               (setq resumed-chat
                     (car (seq-difference
                           (mapcar #'cdr (pimacs--active-chat-candidates)) chats)))))
            (with-current-buffer resumed-chat
              (should (equal default-directory (file-name-as-directory pimacs-project-directory)))
              (when pimacs-integration-remote-directory
                (should (process-get (pimacs--current-agent) 'remote-command))))
            (pimacs-wait-until
             (lambda ()
               (with-current-buffer resumed-chat
                 (pimacs-render-pending-history)
                 (string-match-p (regexp-quote query) (buffer-string)))))
            (let* ((key (buffer-local-value 'pimacs--project-key resumed-chat))
                   (agent (gethash key pimacs--agents)))
              (should (process-live-p agent))
              (delete-process agent)
              (pimacs-wait-until
               (lambda ()
                 (and (not (buffer-live-p resumed-chat))
                      (not (gethash key pimacs--agents))))))
            (should (seq-every-p #'buffer-live-p chats)))
        (when (buffer-live-p resumed-chat)
          (with-current-buffer resumed-chat
            (pimacs-quit-chat)))
        (when (buffer-live-p search-buffer)
          (unwind-protect
              (with-current-buffer search-buffer (pimacs-search--cancel-pipeline))
            (kill-buffer search-buffer)))))))

(ert-deftest pimacs-file-links-preserve-project-host ()
  (let* ((default-directory pimacs-project-directory)
         (pimacs--project-root pimacs-project-directory)
         (file (expand-file-name "utils.py" pimacs-project-directory)))
    (with-temp-buffer
      (dolist (path (delete-dups (list "utils.py" (file-local-name file) file)))
        (let ((widget (pimacs--insert-file-link path pimacs-project-directory))
              (args (list :path path)))
          (should (equal (widget-value widget) file))
          (dolist (result (list (pimacs--visit-read-call args)
                                (pimacs--visit-write-result nil args)
                                (pimacs--visit-edit-call args)))
            (should (equal (plist-get result :file) file)))
          (pimacs-assert-visited-file file (lambda () (widget-apply widget :action)))))
      (dolist (path (delete-dups (list "utils.py" (file-local-name file) file
                                       (concat (file-local-name file) ":2"))))
        (erase-buffer)
        (insert path)
        (goto-char (point-min))
        (should (equal (pimacs--file-at-point) file)))
      (let ((default-directory (file-name-as-directory
                                (expand-file-name "agent" pimacs-project-directory))))
        (erase-buffer)
        (insert "../utils.py")
        (goto-char (point-min))
        (should (equal (pimacs--file-at-point) file)))
      (pimacs-assert-visited-file
       file (lambda () (pimacs--visit-file (list :file (file-local-name file))))))))

(ert-deftest pimacs-grep-navigation-preserves-project-host ()
  (let* ((default-directory pimacs-project-directory)
         (pimacs--project-root pimacs-project-directory)
         (file (expand-file-name "utils.py" pimacs-project-directory)))
    (with-temp-buffer
      (insert "utils.py:1: def greet(name):")
      (dolist (path (list "." (file-local-name pimacs-project-directory)
                          (file-local-name file)))
        (goto-char (point-min))
        (search-forward "def")
        (let ((result (pimacs--visit-grep-result nil (list :path path))))
          (should (equal (plist-get result :file) file))
          (should (= (plist-get result :line) 1))
          (pimacs-assert-visited-file file (lambda () (pimacs--visit-file result))))))))

(ert-deftest pimacs-listed-file-navigation-preserves-project-host ()
  (let* ((default-directory pimacs-project-directory)
         (pimacs--project-root pimacs-project-directory)
         (directory (expand-file-name "agent" pimacs-project-directory))
         (file (expand-file-name "settings.json" directory)))
    (with-temp-buffer
      (insert "settings.json")
      (dolist (tool '("find" "ls"))
        (let ((visitor (pimacs--alist-get-equal tool pimacs-visit-tool-result-functions)))
          (should (functionp visitor))
          (dolist (path (list "agent" (file-local-name directory)))
            (let ((result (funcall visitor nil (list :path path))))
              (should (equal (plist-get result :file) file))
              (pimacs-assert-visited-file file (lambda () (pimacs--visit-file result))))))))))

(ert-deftest pimacs-native-file-completions-preserve-project-host ()
  (let* ((default-directory pimacs-project-directory)
         (pimacs--project-root pimacs-project-directory)
         (native-root (file-local-name (file-name-as-directory pimacs-project-directory))))
    (should (member "utils.py" (pimacs--native-file-completions "u")))
    (should (member (concat native-root "utils.py")
                    (pimacs--native-file-completions (concat native-root "u"))))
    (let ((pimacs--project-file-cache nil))
      (should (member "utils.py" (pimacs--project-file-completions ""))))))

(ert-deftest pimacs-markdown-file-links-preserve-project-host ()
  (require 'pimacs-markdown)
  (let* ((default-directory pimacs-project-directory)
         (pimacs--project-root pimacs-project-directory)
         (file (expand-file-name "utils.py" pimacs-project-directory)))
    (dolist (url (list "utils.py" (file-local-name file)
                       (concat "file://" (file-local-name file))))
      (with-temp-buffer
        (insert (propertize "source" 'pimacs-markdown-link-url url))
        (pimacs--markdown-apply-url-widgets (point-min) (point-max) nil)
        (let ((widget (widget-at (point-min))))
          (should (eq (car widget) 'file-link))
          (should (equal (widget-value widget) file))
          (pimacs-assert-visited-file file (lambda () (widget-apply widget :action))))))
    (dolist (url '("https://example.com/source" "file://other-host/source"))
      (with-temp-buffer
        (insert (propertize "external" 'pimacs-markdown-link-url url))
        (pimacs--markdown-apply-url-widgets (point-min) (point-max) nil)
        (let ((widget (widget-at (point-min))))
          (should (eq (car widget) 'url-link))
          (should (equal (widget-value widget) url)))))))

(ert-deftest pimacs-full-output-links-preserve-project-host ()
  (require 'pimacs-markdown)
  (let* ((default-directory pimacs-project-directory)
         (pimacs--project-root pimacs-project-directory)
         (file (make-nearby-temp-file "pimacs path λ-" nil ".txt")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "full output\n"))
          (when pimacs-integration-remote-directory
            (should-not (file-exists-p (file-local-name file))))
          (with-temp-buffer
            (pimacs--insert-tool-output
             (concat "Full output saved to: " (file-local-name file)) (file-local-name file))
            (goto-char (point-min))
            (search-forward "Full output saved to: ")
            (let ((widget (widget-at (point))))
              (should (equal (widget-value widget) file))
              (pimacs-assert-visited-file file (lambda () (widget-apply widget :action)))))
          (with-temp-buffer
            (insert (propertize "output" 'pimacs-markdown-link-url
                                (url-encode-url (concat "file://" (file-local-name file)))))
            (pimacs--markdown-apply-url-widgets (point-min) (point-max) nil)
            (let ((widget (widget-at (point-min))))
              (should (equal (widget-value widget) file))
              (pimacs-assert-visited-file file (lambda () (widget-apply widget :action))))))
      (delete-file file))))

(ert-deftest pimacs-search-native-executable-checks-use-project-host ()
  (let* ((default-directory pimacs-project-directory)
         (file (make-nearby-temp-file "pimacs executable λ-"))
         (pimacs-search-rg-executable (file-local-name file))
         (pimacs-search-jq-executable (file-local-name file))
         (request (make-pimacs-search-request
                   :directory pimacs-project-directory :scope 'all :query "probe")))
    (unwind-protect
        (progn
          (set-file-modes file #o700)
          (when pimacs-integration-remote-directory
            (should-not (file-exists-p (file-local-name file))))
          (should-not (pimacs-search--startup-error request)))
      (delete-file file))))

(ert-deftest pimacs-session-directory-uses-project-host ()
  (let* ((default-directory pimacs-project-directory)
         (remote (or (file-remote-p pimacs-project-directory) ""))
         (sessions (expand-file-name "agent/sessions/" pimacs-project-directory))
         (home (with-temp-buffer
                 (should (= (process-file "sh" nil t nil "-c" "printf %s \"$HOME\"") 0))
                 (buffer-string))))
    (should (string-prefix-p
             sessions
             (pimacs-session-project-directory (file-local-name sessions)
                                               pimacs-project-directory)))
    (should (string-prefix-p
             (concat remote (file-name-as-directory home) ".pi/agent/sessions/")
             (pimacs-session-project-directory (default-value 'pimacs-session-directory)
                                               pimacs-project-directory)))))

(ert-deftest pimacs-doctor-uses-caller-host ()
  (let ((existing (get-buffer "*Pimacs Doctor*")))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (let ((default-directory pimacs-integration-directory)
                  (pimacs-executable "pimacs-integration-missing-pi"))
              (pimacs-doctor)))
          (with-temp-buffer
            (let ((default-directory pimacs-project-directory)
                  (pimacs-executable (if pimacs-integration-remote-directory
                                         "pimacs-integration-missing-client-pi"
                                       pimacs-executable)))
              (pimacs-doctor)
              (with-current-buffer "*Pimacs Doctor*"
                (should (equal default-directory (file-name-as-directory pimacs-project-directory)))
                (pimacs-doctor-refresh)
                (should (string-match-p "(minimum " (buffer-string)))
                (should-not (string-match-p "was not found\\|could not be determined" (buffer-string)))
                (when pimacs-integration-remote-directory
                  (should (string-match-p "/opt/pimacs-test/bin/pi" (buffer-string))))))))
      (unless existing
        (when-let* ((buffer (get-buffer "*Pimacs Doctor*")))
          (kill-buffer buffer))))))

(ert-deftest pimacs-custom-tool ()
  (pimacs-with-integration-project "custom-tool"
    (pimacs-send-prompt-and-wait "use the cowsay tool to say hello")
    (pimacs-search-session-and-wait
     "cowsay"
     '(:search-type words
                    :case ignore
                    :context nil
                    :filters (user assistant tool-call tool-result))
     "custom-tool-search")
    (pimacs-search-session-and-wait
     "hello"
     '(:search-type string
                    :case smart
                    :context nil
                    :filters (tool-result))
     "custom-tool-tool-result")))

(ert-deftest pimacs-codemode ()
  (let ((pimacs-integration-tools "codemode,bash")
        (pimacs-section-autohide-count 2)
        (pimacs-section-initial-hide-filter '(:include (tool-result "codemode"))))
    (pimacs-with-integration-project "pimacs-codemode"
      (pimacs-send-prompt-and-wait
       "Use codemode to run exactly this script once, then reply done: const result = await tools.bash({command: 'printf nested-ok'}); text(result.output);")
      (pimacs--with-chat-buffer
        (let ((result (pimacs-section--find-section
                       '(tool-call tool-result) pimacs-section--root-section))
              (child-result (pimacs-section--find-section
                             '(tool-call tool-call tool-result) pimacs-section--root-section)))
          (should (eq (pimacs-section-initial-visibility result) :autohide))
          (should (eq (pimacs-section-initial-visibility child-result) :autoshow))
          (should (eq (pimacs-section-visibility result) :autohide))
          (should (eq (pimacs-section-visibility child-result) :autoshow))
          (should-not (invisible-p (pimacs-section-beginning child-result))))))))

(ert-deftest pimacs-codemode-tools ()
  (let ((pimacs-integration-tools (concat pimacs-integration-tools ",codemode"))
        (pimacs-section-autohide-count 2)
        (pimacs-section-initial-hide-filter '(:include (tool-result "codemode")))
        (file (expand-file-name "codemode-test.py" pimacs-project-directory)))
    (unwind-protect
        (pimacs-with-integration-project "pimacs-codemode-tools"
          (pimacs-send-prompt-and-wait
           (concat "Use codemode to run exactly this script once. Do not retry or fix errors; reply done afterward.\n"
                   "await tools.write({path: 'codemode-test.py', content: 'alpha\\nbeta\\ngamma\\n'});\n"
                   "await tools.read({path: 'codemode-test.py', offset: 2, limit: 2});\n"
                   "await tools.edit({path: 'codemode-test.py', oldText: 'gamma', newText: 'delta'});\n"
                   "await tools.read({path: 'codemode-test.py'});\n"
                   "await tools.grep({pattern: 'delta', path: 'codemode-test.py'});\n"
                   "await tools.find({pattern: 'codemode-test.py', path: '.'});\n"
                   "await tools.ls({path: '.'});\n"
                   "await tools.cowsay({message: 'nested-cow'});\n"
                   "text('tools-done');"))
          (pimacs--with-chat-buffer
            (pimacs-check-tape "pimacs-codemode-tools" "-live.txt" (buffer-string))
            (pimacs-check-tape "pimacs-codemode-tools" "-live-copy.txt" (pimacs-copy-section-transcript)))
          ;; A fresh recording proxy would otherwise clear the original tape.
          (setenv "FIXTURE_SCENARIO" "pimacs-codemode-tools-restored")
          (pimacs-reload)
          (sleep-for 3)
          (pimacs-render-pending-history)
          (pimacs--with-chat-buffer
            (let ((result (pimacs-section--find-section
                           '(tool-call tool-result) pimacs-section--root-section))
                  (child (pimacs-section--find-section
                          '(tool-call tool-call) pimacs-section--root-section)))
              (should (eq (pimacs-section-initial-visibility result) :autohide))
              (should (eq (pimacs-section-initial-visibility child) :autoshow))
              (should (eq (pimacs-section-visibility result) :autohide))
              (should (eq (pimacs-section-visibility child) :autohide)))))
      (when (file-exists-p file)
        (delete-file file)))))

(ert-deftest pimacs-codemode-parallel ()
  (let ((pimacs-integration-tools "codemode,bash,read,cowsay"))
    (pimacs-with-integration-project "pimacs-codemode-parallel"
      (pimacs-send-prompt-and-wait
       (concat "Use codemode to run exactly this script once. Do not retry or fix errors; reply done afterward.\n"
               "const results = await Promise.allSettled([\n"
               "tools.bash({command: 'printf first; sleep 0.2; printf second'}),\n"
               "tools.read({path: 'README.md'}),\n"
               "tools.read({path: 'codemode-missing.txt'}),\n"
               "tools.bash({command: 'printf failed-command; exit 7'}),\n"
               "tools.cowsay({message: 'parallel-cow'})\n"
               "]);\ntext(results.map(r => r.status));")))))

(ert-deftest pimacs-codemode-script-error ()
  (let ((pimacs-integration-tools "codemode,read,cowsay"))
    (pimacs-with-integration-project "pimacs-codemode-script-error"
      (pimacs-send-prompt-and-wait
       (concat "Use codemode to run exactly this script once. Do not retry or fix errors; reply done afterward.\n"
               "text('before-failure');\n"
               "await tools.cowsay({message: 'before-failure'});\n"
               "await tools.read({path: 'codemode-missing.txt'});\n"
               "text('unreachable');"))
      (pimacs-send-prompt-and-wait
       "Use codemode to run exactly this script once, then reply done: text('recovered');"))))

(ert-deftest pimacs-codemode-omitted-arguments ()
  (let ((pimacs-integration-tools "codemode,write")
        (file (expand-file-name "codemode-large.txt" pimacs-project-directory)))
    (unwind-protect
        (pimacs-with-integration-project "pimacs-codemode-omitted-arguments"
          (pimacs-send-prompt-and-wait
           (concat "Use codemode to run exactly this script once. Do not retry or fix errors; reply done afterward.\n"
                   "await tools.write({path: 'codemode-large.txt', content: 'x'.repeat(9000)}); text('large-written');"))
          (setenv "FIXTURE_SCENARIO" "pimacs-codemode-omitted-arguments-restored")
          (pimacs-reload)
          (sleep-for 3))
      (when (file-exists-p file)
        (delete-file file)))))

(ert-deftest pimacs-codemode-invalid-calls ()
  (let ((pimacs-integration-tools "codemode,write,edit,read,bash"))
    (pimacs-with-integration-project "pimacs-codemode-invalid-calls"
      (pimacs-send-prompt-and-wait
       (concat "Use codemode to run exactly this script once. Do not retry or fix errors; reply done afterward.\n"
               "const results = await Promise.allSettled([\n"
               "tools.write({path: 'codemode-invalid.txt'}),\n"
               "tools.edit({path: 'README.md', oldText: 'codemode-not-found-marker', newText: 'never-written'}),\n"
               "tools.read({path: 'README.md', offset: 9999}),\n"
               "tools.bash({command: 'sleep 2', timeout: 0.05})\n"
               "]);\ntext(results.map(r => r.status));")))))

(ert-deftest pimacs-codemode-cancel-pending ()
  (let ((pimacs-integration-tools "codemode,bash,cowsay"))
    (pimacs-with-integration-project "pimacs-codemode-cancel-pending"
      (pimacs-send-prompt-and-wait
       (concat "Use codemode to run exactly this script once. Do not retry or fix errors; reply done afterward.\n"
               "const pending = tools.bash({command: 'sleep 10; printf unreachable'});\n"
               "await tools.cowsay({message: 'while-bash-runs'});\n"
               "throw new Error('stop-script');")))))

(ert-deftest pimacs-codemode-image-read ()
  (let ((pimacs-integration-tools "codemode,read"))
    (pimacs-with-integration-project "pimacs-codemode-image-read"
      (pimacs-send-prompt-and-wait
       (concat "Use codemode to run exactly this script once. Do not retry or fix errors; reply done afterward.\n"
               "await tools.read({path: 'green-triangle.png'}); text('image-read');")))))

(ert-deftest pimacs-codemode-output ()
  (let ((pimacs-integration-tools "codemode")
        (pimacs-section-initial-hide-filter '(:include (tool-result "codemode"))))
    (pimacs-with-integration-project "pimacs-codemode-output"
      (pimacs-send-prompt-and-wait
       "Use codemode to run exactly this script once, then reply done: console.log('console-output'); text('text-output'); return {answer: 42};")
      (pimacs-send-prompt-and-wait
       "Use codemode to run exactly this script once, then reply done: const value = 42;")
      (pimacs-send-prompt-and-wait
       "Use codemode to run exactly this invalid script once. Do not fix or retry it; reply done afterward: const = ;")
      (pimacs-send-prompt-and-wait
       (concat "Use codemode to run exactly this script once, then reply done:\n"
               "// @options: {\"max_output_tokens\": 16}\n"
               "text('word '.repeat(200));")))))

(ert-deftest pimacs-bash-truncation ()
  (let ((pimacs-integration-tools "bash"))
    (pimacs-with-integration-project "pimacs-bash-truncation"
      (pimacs-send-prompt-and-wait
       "Use bash to run exactly this command once, then reply done: for i in {1..2001}; do echo x; done"))))

(ert-deftest pimacs-image-prompt ()
  (pimacs-with-integration-project "image-prompt"
    (let ((image-file (expand-file-name "green-triangle.png" pimacs-project-directory))
          image-data)
      (setq image-data
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally image-file)
              (buffer-string)))
      (pimacs--with-chat-buffer
        (pimacs--dnd-handler
         (url-encode-url
          (concat "file://" (expand-file-name "project/green-triangle.png"
                                              pimacs-integration-directory))) nil)
        (should (= (length pimacs--attached-images) 1))
        (should (equal (plist-get (aref pimacs--attached-images 0) :data)
                       (base64-encode-string image-data t)))
        (setq pimacs--attached-images (vector))
        (pimacs--update-images-preview)
        (pimacs--yank-media-handler 'image/png image-data)
        (should (= (length pimacs--attached-images) 1))
        (let ((image (aref pimacs--attached-images 0)))
          (should (equal (plist-get image :mimeType) "image/png"))
          (should (equal (plist-get image :data)
                         (base64-encode-string image-data t)))))
      (pimacs-send-prompt-and-wait
       "Describe the attached image.")
      (pimacs--with-chat-buffer
        (should (seq-empty-p pimacs--attached-images))))))

(ert-deftest pimacs-image-read ()
  (let* ((image-file (expand-file-name "green-triangle.png" pimacs-project-directory))
         (image-data (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally image-file)
                       (buffer-string)))
         rendered-images)
    (cl-letf (((symbol-function 'display-images-p)
               (lambda () t))
              ((symbol-function 'create-image)
               (lambda (data image-type data-p &rest properties)
                 (list :data data :type image-type :data-p data-p
                       :properties properties)))
              ((symbol-function 'insert-image)
               (lambda (image &rest _)
                 (push image rendered-images))))
      (pimacs-with-integration-project "image-read"
        (pimacs-send-prompt-and-wait
         "Use the read tool to inspect green-triangle.png, then describe the image.")
        (should (= (length rendered-images) 1))
        (let ((image (car rendered-images)))
          (should (eq (plist-get image :type) 'png))
          (should (plist-get image :data-p))
          (pimacs-search-session-and-wait
           "green-triangle.png"
           '(:scope all
                    :search-type string
                    :case sensitive
                    :context (2 . 1)
                    :filters (user tool-call tool-result))
           "image-read-search")
          (should (equal (plist-get image :data) image-data)))))))

(ert-deftest pimacs-basics ()
  (pimacs-with-integration-project "basics"
    (pimacs-send-prompt-and-wait "list files")
    (pimacs-send-prompt-and-wait "grep for sample")
    (pimacs-send-prompt-and-wait "create a new filed name test.txt")
    (pimacs-send-prompt-and-wait "delete test.txt")
    (pimacs-send-prompt-and-wait "find files with json extension")
    (pimacs-send-prompt-and-wait "read utils.py file")
    (pimacs-send-prompt-and-wait "create test.txt with some text")
    (pimacs-send-prompt-and-wait "remove the 3rd line using edit tool")
    (pimacs-send-prompt-and-wait "delete text.txt")
    (let ((file (concat (or (file-remote-p pimacs-project-directory) "")
                        "/tmp/pimacs-session.html"))
          widget)
      (pimacs-send-command-and-wait (concat "/export " file))
      (pimacs--with-chat-buffer
        (pimacs-wait-until
         (lambda ()
           (save-excursion
             (goto-char (point-min))
             (when (search-forward "Session exported to: " nil t)
               (setq widget (widget-at (point)))))))
        (should (equal (widget-value widget) file))
        (pimacs-assert-visited-file file (lambda () (widget-apply widget :action)))))
    (pimacs-search-session-and-wait
     "utils.py"
     '(:scope current-project
              :search-type words
              :case ignore
              :context (0 . 2)
              :filters (user tool-call tool-result))
     "basics-search")
    (pimacs-search-session-and-wait
     "utils.py"
     '(:scope current-project
              :search-type string
              :case smart
              :context (1 . 1)
              :filters (user assistant))
     "basics-search-controls"
     #'pimacs-search-test-exercise-controls)))

(ert-deftest pimacs-slash ()
  (pimacs-with-integration-project "slash"
    (setq-local pimacs-header-line-format
                '("model=" :model
                  " tools=" (lambda (state)
                              (format "%s" (pimacs--plist-get state :sessionStats :toolCalls)))
                  :spacer
                  "provider=" :provider))
    (pimacs-send-command-and-wait "/new")
    (pimacs-send-command-and-wait "/name session1")
    (pimacs-send-command-and-wait "/session")
    (pimacs-send-prompt-and-wait "hello")
    (pimacs-send-command-and-wait "/copy")
    (pimacs-with-minibuffer-input "n"
      (pimacs-send-command-and-wait "/set-auto-compaction"))
    (pimacs-with-minibuffer-input "y"
      (pimacs-send-command-and-wait "/set-auto-compaction"))
    (pimacs-with-minibuffer-input "(fixture) gemma4:12b"
      (pimacs-send-command-and-wait "/model"))
    (pimacs-with-minibuffer-input "minimal (Very brief reasoning ~1k tokens)"
      (pimacs-send-command-and-wait "/set-thinking-level"))
    (pimacs-send-command-and-wait "/cycle-thinking-level")
    (pimacs-with-minibuffer-input "n"
      (pimacs-send-command-and-wait "/set-auto-retry"))
    (pimacs-with-minibuffer-input "y"
      (pimacs-send-command-and-wait "/set-auto-retry"))
    (pimacs-with-minibuffer-input "One at a time"
      (pimacs-send-command-and-wait "/set-steering-mode"))
    (pimacs-with-minibuffer-input "All"
      (pimacs-send-command-and-wait "/set-follow-up-mode"))))

(ert-deftest pimacs-session ()
  (pimacs-with-integration-project "session"
    (setq-local pimacs-header-line-format
                '("session=" :session_name
                  " messages=" :message_count "/" :pending_message_count
                  :spacer
                  "total=" :total_messages))
    (pimacs-send-command-and-wait "/new")
    (pimacs-send-command-and-wait "/name test-session")
    (pimacs-send-command-and-wait "/session")
    (pimacs-send-prompt-and-wait "say hello")
    (pimacs-send-command-and-wait "/session")
    (pimacs-search-session-and-wait "say hello")
    (pimacs-search-session-and-wait
     "term-that-does-not-exist"
     '(:search-type regexp
                    :case sensitive
                    :context nil
                    :filters (user assistant)
                    :expect-results nil)
     "session-no-results")
    (let (resumed)
      (let ((pimacs-search-resume-function
             (lambda (path cwd)
               (setq resumed (list path cwd)))))
        (pimacs-search-session-and-wait
         "say hello" nil "session-search"
         (lambda (buffer)
           (with-current-buffer buffer
             (goto-char (point-min))
             (search-forward "user> say hello")
             (pimacs-search-resume-at-point)))))
      (should (and resumed (file-exists-p (car resumed))
                   (equal (expand-file-name (cadr resumed))
                          (expand-file-name pimacs-project-directory)))))))

(ert-deftest pimacs-clone ()
  (pimacs-with-integration-project "clone"
    (setq-local pimacs-header-line-format
                '("tokens=" :input_tokens "/" :output_tokens
                  " cache=" :cache_read_tokens "/" :cache_write_tokens
                  " hit=" :cache_hit_percent
                  :spacer
                  "cost=" :cost))
    (pimacs-send-command-and-wait "/name clone-test")
    (pimacs-send-prompt-and-wait "say hello")
    (pimacs-send-prompt-and-wait "tell me a story, 100 words")
    (pimacs-send-command-and-wait "/compact")
    (pimacs-with-minibuffer-input "high (Deep reasoning ~16k tokens)"
      (pimacs-send-command-and-wait "/set-thinking-level"))
    (pimacs-send-command-and-wait "/clone")
    (pimacs-send-prompt-and-wait "cloned")
    (pimacs-search-session-and-wait
     "story"
     '(:scope current-project
              :search-type words
              :case ignore
              :context (1 . 1)
              :filters (thinking))
     "clone-thinking-search")))

(ert-deftest pimacs-fork ()
  (pimacs-with-integration-project "fork"
    (setq-local pimacs-header-line-format
                '("context=" :context_tokens "/" :context_window
                  :spacer
                  "tools=" :tool_calls "/" :tool_results))
    (pimacs--with-chat-buffer
      (setq-local pimacs-show-reasoning-drop-warnings t))
    (let ((notice "Anthropic dropped 1 thinking block: unsigned (details in session)"))
      (cl-flet ((notice-count ()
                  (pimacs--with-chat-buffer
                    (count-matches (regexp-quote notice) (point-min) (point-max)))))
        (pimacs-send-prompt-and-wait "hello")
        (should (= (notice-count) 1))
        (pimacs-send-prompt-and-wait "hello again")
        (should (= (notice-count) 1))
        (pimacs-with-minibuffer-input "hello again"
          (pimacs-send-command-and-wait "/fork"))
        (pimacs-wait-until
         (lambda ()
           (pimacs--with-chat-buffer
             (string-search "Forked to new session" (buffer-string)))))
        (should (zerop (notice-count)))
        (pimacs-send-prompt-and-wait "hello fork")
        (should (zerop (notice-count)))))))

(ert-deftest pimacs-resume ()
  (pimacs-with-integration-project "resume"
    (setq-local pimacs-header-line-format
                '("users=" :user_messages
                  " assistants=" :assistant_messages
                  :spacer
                  "total=" :total_messages))
    (pimacs-send-command-and-wait "/name sessionv1")
    (pimacs-send-prompt-and-wait "h1")
    (pimacs-send-prompt-and-wait "h2")
    (pimacs-send-command-and-wait "!ls -1 | LC_ALL=C sort")
    (pimacs-send-command-and-wait "/new")
    (pimacs-send-command-and-wait "/name sessionv2")
    (pimacs-with-minibuffer-input (kbd "sessionv1 TAB RET")
      (pimacs-send-command-and-wait "/resume"))
    (pimacs-send-prompt-and-wait "h3")
    (pimacs-search-session-and-wait
     "h1"
     '(:scope current-project
              :search-type regexp
              :case sensitive
              :context nil
              :filters (user))
     "resume-search")))

(ert-deftest pimacs-resume-standalone ()
  (pimacs-with-integration-project "resume-standalone"
    (let ((pimacs-session-directory
           (expand-file-name "sessions" pimacs-project-agent-directory)))
      (pimacs-send-command-and-wait "/name standalone-resume")
      (let (agent-started)
        (pimacs-wait-for-agent-event
            (lambda (event)
              (pcase (plist-get event :type)
                ("agent_start" (setq agent-started t) nil)
                ("agent_settled" agent-started)))
          (pimacs-send-prompt "h1"))
        (should agent-started))
      (pimacs-assert-search-resume "h1")
      (let* ((closed-chat (pimacs--current-chat))
             (project-key (buffer-local-value 'pimacs--project-key closed-chat)))
        (should (buffer-live-p closed-chat))
        (pimacs-quit-chat)
        (pimacs-wait-until (lambda () (not (buffer-live-p closed-chat))))
        (setenv "FIXTURE_SCENARIO" "resume-standalone-resumed")
        (pimacs-wait-until (lambda () (not (gethash project-key pimacs--agents))))
        (with-temp-buffer
          (let ((default-directory pimacs-project-directory))
            (should-not (pimacs--select-relevant-chat))
            (pimacs-with-minibuffer-input (kbd "standalone-resume TAB RET")
              (pimacs-resume))))
        (pimacs-wait-until #'pimacs--active-chat-candidates)
        (let ((resumed-chat (cdar (pimacs--active-chat-candidates))))
          (should (buffer-live-p resumed-chat))
          (pimacs-wait-until
           (lambda ()
             (with-current-buffer resumed-chat
               (while pimacs--history-render-pending
                 (pimacs--history-render-idle
                  (current-buffer) pimacs--history-render-generation))
               (string-match-p "h1" (buffer-string)))))
          (with-current-buffer resumed-chat
            (pimacs-send-prompt-and-wait "h2")
            (should (string-empty-p (widget-value pimacs--prompt-widget))))
          (set-buffer resumed-chat))))))

(ert-deftest pimacs-compact ()
  (let ((pimacs-show-compaction-cost-notices t))
    (pimacs-with-integration-project "compact"
      (setq-local pimacs-header-line-format
                  '("tokens=" :total_tokens " model=" :model))
      (pimacs-send-prompt-and-wait "hello")
      (pimacs-send-prompt-and-wait "tell me a story, 100 words")
      (pimacs-wait-for-agent-event
          (lambda (event) (equal (plist-get event :type) "compaction_end"))
        (pimacs-send-prompt "/compact"))
      (pimacs--with-chat-buffer
        (should (string-match-p "^Compaction: [0-9.kM]+ tokens billed$" (buffer-string))))
      (pimacs-send-prompt-and-wait "hello again")
      (pimacs-search-session-and-wait
       "story"
       '(:search-type string
                      :case sensitive
                      :context (0 . 2)
                      :filters (compact))
       "compact-compaction-search"))))

(ert-deftest pimacs-followup ()
  (pimacs-with-integration-project "followup"
    (setq-local pimacs-header-line-format
                '(:spacer
                  "agent=" :agent_state
                  " thinking=" :thinking_level))
    (pimacs-wait-for-agent-event
        (lambda (event) (equal (plist-get event :type) "agent_start"))
      (pimacs-send-prompt "hello"))
    (pimacs-wait-for-agent-event
        (lambda (event)
          (and (null (plist-get event :steering))
               (equal (plist-get event :followUp)
                      '("follow up 1" "follow up 2"))))
      (pimacs-send-prompt "follow up 1")
      (pimacs-send-prompt "follow up 2"))
    (pimacs-send-prompt "/fixture-release initial-response")
    (pimacs-drain-process-output)
    (pimacs-send-prompt-and-wait "hello again")))

;; Aborted turns can leave only a prompt-based token estimate, which varies
;; between the local checkout and the TRAMP fixture.
(defconst pimacs-abort-test-header-line-format
  '("window=" :context_window " (" :compaction_mode ")"
    :spacer "(" :provider ") " :model " • " :thinking_level))

(ert-deftest pimacs-abort-restores-queue ()
  (pimacs-with-integration-project "abort-queue"
    (setq-local pimacs-header-line-format pimacs-abort-test-header-line-format)
    (let (agent-started queue-confirmed queue-cleared agent-settled)
      (unwind-protect
          (progn
            (pimacs--with-chat-buffer
              (pimacs--set-event-listener
               t 'pimacs-integration-tests
               (lambda (event)
                 (pcase (plist-get event :type)
                   ("agent_start"
                    (setq agent-started t))
                   ("queue_update"
                    (let ((steering (plist-get event :steering))
                          (follow-up (plist-get event :followUp)))
                      (cond
                       ((and (equal steering '("steering message"))
                             (equal follow-up '("follow-up message")))
                        (setq queue-confirmed t))
                       ((and queue-confirmed (null steering) (null follow-up))
                        (setq queue-cleared t)))))
                   ("agent_settled"
                    (setq agent-settled t))))))
            (pimacs-send-prompt "start request")
            (pimacs-wait-until (lambda () agent-started))
            (pimacs-send-prompt "steering message" 'steer)
            (pimacs-send-prompt "follow-up message" 'followUp)
            (pimacs-wait-until (lambda () queue-confirmed))
            (pimacs--with-chat-buffer
              (widget-value-set pimacs--prompt-widget "existing prompt"))
            (condition-case nil
                (pimacs-abort)
              (quit nil))
            (pimacs-wait-until (lambda () (and queue-cleared agent-settled)))
            (pimacs--with-chat-buffer
              (pimacs-assert-prompt (current-buffer)
                                    "steering message\n\nfollow-up message\n\nexisting prompt")))
        (pimacs--with-chat-buffer
          (pimacs--remove-event-listener t 'pimacs-integration-tests))))))

(ert-deftest pimacs-abort-empty-queue-preserves-prompt ()
  (pimacs-with-integration-project "abort-empty-queue"
    (setq-local pimacs-header-line-format pimacs-abort-test-header-line-format)
    (pimacs-wait-for-agent-event
        (lambda (event) (equal (plist-get event :type) "agent_start"))
      (pimacs-send-prompt "start request"))
    (pimacs--with-chat-buffer
      (widget-value-set pimacs--prompt-widget "existing prompt"))
    (pimacs-wait-for-agent-event
        (lambda (event) (equal (plist-get event :type) "agent_settled"))
      (condition-case nil
          (pimacs-abort)
        (quit nil)))
    (pimacs--with-chat-buffer
      (pimacs-assert-prompt (current-buffer) "existing prompt"))))

(ert-deftest pimacs-abort-retry ()
  (pimacs-with-integration-project "abort-retry"
    (setq-local pimacs-header-line-format pimacs-abort-test-header-line-format)
    (pimacs-wait-for-agent-event
        (lambda (event) (equal (plist-get event :type) "auto_retry_start"))
      (pimacs-send-prompt "start retry"))
    (pimacs--with-chat-buffer
      (should pimacs--retry-in-progress))
    (pimacs-wait-for-agent-event
        (lambda (event) (equal (plist-get event :type) "agent_settled"))
      (condition-case nil
          (pimacs-abort)
        (quit nil)))
    (pimacs--with-chat-buffer
      (should-not pimacs--retry-in-progress))))

(ert-deftest pimacs-abort-bash ()
  (pimacs-with-integration-project "abort-bash"
    (pimacs-wait-for-agent-event
        (lambda (event) (equal (plist-get event :type) "bash_execution_update"))
      (pimacs-bash "printf 'started\\n'; sleep 120"))
    (pimacs--with-chat-buffer
      (should (eq pimacs--agent-state 'bash)))
    (condition-case nil
        (pimacs-abort)
      (quit nil))
    (pimacs-wait-until
     (lambda ()
       (pimacs--with-chat-buffer
         (null pimacs--agent-state))))))

(ert-deftest pimacs-queue-clear ()
  (pimacs-with-integration-project "queue-clear"
    (pimacs-wait-for-agent-event
        (lambda (event) (equal (plist-get event :type) "agent_start"))
      (pimacs-send-prompt "hello"))
    (pimacs-wait-for-agent-event
        (lambda (event)
          (and (equal (plist-get event :steering) '("steering message"))
               (equal (plist-get event :followUp) '("follow-up message"))))
      (pimacs-send-prompt "steering message" 'steer)
      (pimacs-send-prompt "follow-up message" 'followUp))
    (pimacs--with-chat-buffer
      (widget-value-set pimacs--prompt-widget "existing prompt"))
    (pimacs-wait-for-agent-event
        (lambda (event)
          (and (null (plist-get event :steering))
               (null (plist-get event :followUp))))
      (pimacs-clear-queue))
    (pimacs--with-chat-buffer
      (pimacs-assert-prompt (current-buffer) "existing prompt"))
    (pimacs-send-prompt "/fixture-release initial-response")
    (pimacs-drain-process-output)))

(ert-deftest pimacs-queue-edit ()
  (pimacs-with-integration-project "queue-edit"
    (pimacs-wait-for-agent-event
        (lambda (event) (equal (plist-get event :type) "agent_start"))
      (pimacs-send-prompt "hello"))
    (pimacs-wait-for-agent-event
        (lambda (event)
          (and (equal (plist-get event :steering) '("steering message"))
               (equal (plist-get event :followUp) '("follow-up message"))))
      (pimacs-send-prompt "steering message" 'steer)
      (pimacs-send-prompt "follow-up message" 'followUp))
    (pimacs--with-chat-buffer
      (widget-value-set pimacs--prompt-widget "existing prompt"))
    (pimacs-wait-for-agent-event
        (lambda (event)
          (and (null (plist-get event :steering))
               (null (plist-get event :followUp))))
      (pimacs-edit-queue))
    (pimacs--with-chat-buffer
      (pimacs-assert-prompt
       (current-buffer)
       "steering message\n\nfollow-up message\n\nexisting prompt"))
    (pimacs-send-prompt "/fixture-release initial-response")
    (pimacs-drain-process-output)))

(ert-deftest pimacs-queue-empty-warnings ()
  (pimacs-with-integration-project "queue-empty"
    (pimacs-clear-queue)
    (pimacs-wait-until
     (lambda ()
       (pimacs--with-chat-buffer
         (string-match-p "No queued messages to clear." (buffer-string)))))
    (pimacs-edit-queue)
    (pimacs-wait-until
     (lambda ()
       (pimacs--with-chat-buffer
         (string-match-p "No queued messages to restore." (buffer-string)))))))

(ert-deftest pimacs-steer ()
  (pimacs-with-integration-project "steer"
    (setq-local pimacs-header-line-format
                '("provider=" :provider
                  :spacer
                  "thinking=" :thinking_level))
    (pimacs-wait-for-agent-event
        (lambda (event) (equal (plist-get event :type) "agent_start"))
      (pimacs-send-prompt "hello"))
    (pimacs-wait-for-agent-event
        (lambda (event)
          (and (equal (plist-get event :steering) '("hello 1" "hello 2"))
               (null (plist-get event :followUp))))
      (pimacs-send-prompt-alternate "hello 1")
      (pimacs-send-prompt-alternate "hello 2"))
    (pimacs-send-prompt "/fixture-release initial-response")
    (pimacs-drain-process-output)
    (pimacs-send-prompt-and-wait "hello again")))

(ert-deftest pimacs-send-region ()
  (pimacs-with-integration-project "insert-region"
    (setq-local pimacs-header-line-format
                '("messages=" :message_count
                  :spacer
                  "pending=" :pending_message_count))
    (pimacs-send-prompt-and-wait "say hello")
    (with-temp-buffer
      (insert "hello again")
      (let ((start (point-min))
            (end (point-max)))
        (pimacs-send-region start end)))
    (pimacs-send-prompt-and-wait (widget-value pimacs--prompt-widget))))

(ert-deftest pimacs-send-selects-enclosing-chat ()
  (pimacs-with-silenced-integration-messages
    (let* ((default-directory pimacs-project-directory)
           (parent-root (file-name-as-directory (make-nearby-temp-file "pimacs-parent-space λ-" t)))
           (child-root (file-name-as-directory (expand-file-name "child" parent-root)))
           (child-file (expand-file-name "child-file.el" child-root))
           (parent-file (expand-file-name "parent-file.el" parent-root))
           (outside-file (make-nearby-temp-file "pimacs-outside-"))
           (default-directory parent-root)
           (pimacs-process-environment
            (list (concat "FIXTURE_SCENARIO=insert-region")
                  (concat "PI_CODING_AGENT_DIR=" (file-local-name pimacs-project-agent-directory))
                  (concat "FIXTURE_MODE=" (pimacs-fixture-mode))))
           (pimacs-flags
            (list "--tools" "read,bash,edit,write,grep,find,ls"
                  "--extension"
                  (file-local-name
                   (expand-file-name "fixture" (or pimacs-integration-remote-directory
                                                   pimacs-integration-directory)))))
           (pimacs-send-pop-to-chat nil)
           parent-chat child-chat child-source parent-source outside-source chats-list)
      (unwind-protect
          (progn
            (make-directory child-root)
            (with-temp-file child-file
              (insert "child region\n"))
            (with-temp-file parent-file
              (insert "parent region\n"))

            (pimacs-chat "parent" parent-root)
            (setq parent-chat (pimacs--current-chat))
            (pimacs-chat "child" child-root)
            (setq child-chat (pimacs--current-chat))
            (sleep-for 2)
            (with-current-buffer parent-chat
              (pimacs--force-update-header-line))
            (with-current-buffer child-chat
              (pimacs--force-update-header-line))

            (pimacs-list-chats)
            (setq chats-list (get-buffer "*Pimacs Chats*"))
            (with-current-buffer chats-list
              (should (eq major-mode 'pimacs-list-chats-mode))
              (pimacs-check-tape "send-selects-enclosing-chat-list" ".txt"
                                 (buffer-substring (point-min) (point-max)))
              (pimacs-check-tape
               "send-selects-enclosing-chat-list" "-header.txt"
               (string-trim
                (substring-no-properties
                 (if (stringp header-line-format)
                     header-line-format
                   (nth 2 header-line-format))))))

            (setq child-source (find-file-noselect child-file))
            (with-current-buffer child-source
              (setq-local pimacs--project-key nil)
              (pimacs-with-minibuffer-input (kbd "child RET")
                (pimacs-send-filename))
              (should (eq pimacs--project-key
                          (buffer-local-value 'pimacs--project-key child-chat)))
              (goto-char (point-min))
              (pimacs-send-region (point-min) (line-end-position)))
            (pimacs-assert-prompt child-chat
                                  "@child-file.el\n@child-file.el#L1-1\nchild region")
            (pimacs-assert-prompt parent-chat "")

            (setq parent-source (find-file-noselect parent-file))
            (with-current-buffer parent-source
              (setq-local pimacs--project-key nil)
              (pimacs-send-filename)
              (should (eq pimacs--project-key
                          (buffer-local-value 'pimacs--project-key parent-chat))))
            (pimacs-assert-prompt parent-chat "@parent-file.el")

            (setq outside-source (find-file-noselect outside-file))
            (with-current-buffer outside-source
              (setq-local pimacs--project-key nil)
              (let ((err (should-error (pimacs-send-filename))))
                (should (string-match-p "Chat doesn.?t exist, start a new chat using M-x pimacs-chat"
                                        (error-message-string err))))))
        (dolist (source (list child-source parent-source outside-source))
          (when (buffer-live-p source)
            (kill-buffer source)))
        (when (buffer-live-p chats-list)
          (kill-buffer chats-list))
        (dolist (chat (list child-chat parent-chat))
          (when (buffer-live-p chat)
            (with-current-buffer chat
              (ignore-errors (pimacs-quit-chat)))))
        (when (file-exists-p outside-file)
          (delete-file outside-file))
        (when (file-exists-p parent-root)
          (delete-directory parent-root t))))))

(ert-deftest pimacs-reload ()
  (pimacs-with-integration-project "reload"
    (setq-local pimacs-header-line-format
                '("ctx=" :context_usage
                  :spacer
                  "compaction=" :compaction_mode))
    (pimacs-send-prompt-and-wait "hello")
    (let (chat-buffer)
      (pimacs--with-chat-buffer
        (setq chat-buffer (current-buffer)))
      (pimacs-send-prompt "/rpc-editor")
      (pimacs-drain-process-output)
      (should (get-buffer "*pimacs-edit*"))
      (with-current-buffer chat-buffer
        (pimacs-send-prompt "/reload"))
      (sleep-for 3)
      (should-not (get-buffer "*pimacs-edit*")))
    (pimacs-send-prompt-and-wait "hello")))

(ert-deftest pimacs-reload-preserves-directory-local-variables ()
  (pimacs-with-integration-project "reload-dir-locals"
    (pimacs-send-command-and-wait "!!echo $PIMACS_DIRECTORY_LOCAL")
    (pimacs-send-prompt-and-wait "hello")
    (pimacs--with-chat-buffer
      (pimacs-reload))
    (sleep-for 3)
    (pimacs-send-command-and-wait "!!echo $PIMACS_DIRECTORY_LOCAL")
    (pimacs-send-prompt-and-wait "hello")))

(ert-deftest pimacs-cache-notices ()
  (should-not (default-value 'pimacs-show-cache-warming-notices))
  (let ((pimacs-show-cache-miss-warnings t)
        (pimacs-show-cache-warming-notices t)
        (warm "Cache warmed (fixture): $0.003"))
    (pimacs-with-integration-project "cache-notices"
      (cl-labels ((notices ()
                    (pimacs--with-chat-buffer
                      (save-excursion
                        (goto-char (point-min))
                        (cl-loop while (re-search-forward "^Cache \\(?:warmed\\|miss\\).*$" nil t)
                                 collect (match-string-no-properties 0)))))
                  (refresh ()
                    (let (refreshed)
                      (pimacs-refresh-session (lambda () (setq refreshed t)))
                      (pimacs-wait-until (lambda () refreshed))
                      (pimacs-render-pending-history))))
        (pimacs-wait-for-agent-event
            (lambda (event)
              (and (equal (plist-get event :type) "entry_appended")
                   (equal (pimacs--plist-get event :entry :kind) "cache_warm")
                   (equal (pimacs--plist-get event :entry :usage :cost :total) 0.002)))
          (pimacs-send-prompt "/fixture-cache-warm"))
        (should (equal (notices) (list warm)))
        (pimacs--with-chat-buffer
          (pimacs--force-update-header-line))
        (pimacs-send-prompt-and-wait "Reply with exactly 'cache-ok'. Do not use any tools.")
        (let* ((live (notices))
               (miss (cadr live)))
          (should (equal live (list warm miss)))
          (should (string-match-p "\\`Cache miss.*tokens re-billed (~\\$" miss))
          (refresh)
          (should (equal (notices) live))
          (let ((pimacs-show-cache-warming-notices nil))
            (refresh)
            (should (equal (notices) (list miss))))
          (refresh)
          (should (equal (notices) live)))))))

(ert-deftest pimacs-appended-custom-messages ()
  (pimacs-with-integration-project "appended-custom-messages"
    (cl-labels ((custom-messages ()
                  (pimacs--with-chat-buffer
                    (save-excursion
                      (goto-char (point-min))
                      (cl-loop while (re-search-forward "^fixture> \\(.*\\)$" nil t)
                               collect (match-string-no-properties 1))))))
      (pimacs-wait-for-agent-event
          (lambda (event)
            (and (equal (plist-get event :type) "message_end")
                 (equal (pimacs--plist-get event :message :customType) "fixture")))
        (pimacs-send-prompt "/fixture-custom-message"))
      (should (equal (custom-messages) '("Regular custom message.")))
      (pimacs-send-prompt-and-wait "Reply with exactly 'custom-ok'. Do not use any tools.")
      (let ((expected '("Regular custom message." "Visible appended custom message."))
            refreshed)
        (should (equal (custom-messages) expected))
        (pimacs-refresh-session (lambda () (setq refreshed t)))
        (pimacs-wait-until (lambda () refreshed))
        (pimacs-render-pending-history)
        (should (equal (custom-messages) expected))))))

(ert-deftest pimacs-hook-compaction ()
  (should-not (default-value 'pimacs-show-compaction-cost-notices))
  (pimacs-with-integration-project "hook-compaction"
    (pimacs--with-chat-buffer
      (setq-local pimacs-show-compaction-cost-notices t))
    (cl-labels ((check-transcript ()
                  (pimacs--with-chat-buffer
                    (let* ((children (pimacs-section-children pimacs-section--root-section))
                           (types (mapcar #'pimacs-section-type children)))
                      (should (memq 'assistant types))
                      (should (equal (seq-filter (lambda (type) (memq type '(user compact custom))) types)
                                     '(user compact custom)))
                      (should (string-search "Compaction summary from the turn hook." (buffer-string)))
                      (should (= (count-matches (regexp-quote "Compaction: 4.2k tokens billed (~$0.08)")
                                                (point-min) (point-max))
                                 1))
                      (should (string-search "Message appended after compaction." (buffer-string)))))))
      (pimacs-send-prompt-and-wait "Reply with exactly 'compact-ok'. Do not use any tools.")
      (check-transcript)
      (let (refreshed)
        (pimacs-refresh-session (lambda () (setq refreshed t)))
        (pimacs-wait-until (lambda () refreshed))
        (pimacs-render-pending-history))
      (check-transcript))))

(ert-deftest pimacs-branch-summary ()
  (pimacs-with-integration-project "branch-summary"
    (pimacs--with-chat-buffer
      (setq-local pimacs-show-compaction-cost-notices t))
    (let ((shared "Reply with exactly 'shared'. Do not use any tools.")
          (abandoned "Reply with exactly 'abandoned'. Do not use any tools."))
      (pimacs-send-prompt-and-wait shared)
      (pimacs-send-prompt-and-wait abandoned)
      (pimacs-wait-for-agent-event
          (lambda (event)
            (and (equal (plist-get event :type) "extension_ui_request")
                 (equal (plist-get event :message) "Branch summary ready.")))
        (pimacs-send-prompt "/fixture-summarize-branch"))
      (let (resumed)
        (pimacs--with-chat-buffer
          (let* ((response (pimacs--send-command-sync "get_state" '()))
                 (session-file (pimacs--plist-get response :data :sessionFile)))
            (should session-file)
            (pimacs--switch-session session-file "Resumed session" (lambda () (setq resumed t)))))
        (pimacs-wait-until (lambda () resumed)))
      (pimacs-render-pending-history)
      (pimacs--with-chat-buffer
        (let* ((summary (pimacs-section--find-section '(branch-summary) pimacs-section--root-section))
               (text (buffer-string)))
          (should summary)
          (should-not (equal (string-trim (buffer-substring-no-properties
                                           (pimacs-section-beginning summary)
                                           (pimacs-section-end summary)))
                             "branch>"))
          (should (string-match-p "^Branch summary: [0-9.kM]+ tokens billed$" text))
          (should (string-match-p (concat "^user> " (regexp-quote shared)) text))
          (should-not (string-match-p (concat "^user> " (regexp-quote abandoned)) text)))))))

(ert-deftest pimacs-extension-ui ()
  (pimacs-with-integration-project "extension-ui"
    (setq-local pimacs-header-line-format
                '("cost=" :cost
                  :spacer
                  "model=" (:model face font-lock-function-name-face)))
    (pimacs-send-command-and-wait "/rpc-notify")

    (pimacs-with-minibuffer-input "test value"
      (pimacs-send-command-and-wait "/rpc-input"))

    (pimacs-with-minibuffer-input "y"
      (pimacs-send-command-and-wait "/rpc-confirm"))

    (pimacs-with-minibuffer-input "n"
      (pimacs-send-command-and-wait "/rpc-confirm"))

    (pimacs-with-minibuffer-input (kbd "C-g")
      (pimacs-send-command-and-wait "/rpc-confirm"))

    (pimacs-with-minibuffer-input "Option B"
      (pimacs-send-command-and-wait "/rpc-select"))

    (pimacs-with-minibuffer-input (kbd "C-g")
      (pimacs-send-command-and-wait "/rpc-select"))

    (pimacs-send-command-and-wait "/rpc-set-editor-text")

    (pimacs-send-prompt-and-wait (widget-value pimacs--prompt-widget))

    (pimacs-send-prompt "/rpc-editor")
    (pimacs-with-editor-buffer
      (goto-char (point-max))
      (insert "\nnew line")
      (pimacs-edit-finish))

    (pimacs-send-prompt "/rpc-editor")
    (pimacs-with-editor-buffer
      (pimacs-edit-cancel))

    (pimacs-send-command-and-wait "/rpc-set-widget")

    (pimacs-send-command-and-wait "/rpc-set-status")

    (pimacs-send-command-and-wait "/rpc-set-title")))

(ert-deftest pimacs-bash-ansi-colors ()
  (pimacs-with-integration-project "bash-ansi-colors"
    (pimacs-send-command-and-wait
     "!printf '\\033[31mred\\033[0m\\n'")
    (pimacs-send-command-and-wait
     "!!printf '\\033[31mred\\033[0m\\n'")
    (pimacs-send-prompt-and-wait
     "Run exactly this bash command: printf '\\033[31mred\\033[0m\\n'")
    (pimacs-search-session-and-wait
     "red"
     '(:search-type string
                    :case sensitive
                    :context (1 . 0)
                    :filters (user bash))
     "bash-ansi-colors-search")))
;;; pimacs-tests.el ends here
