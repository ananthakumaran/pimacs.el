;;; pimacs-cursor-gui-tests.el --- Focused native cursor regressions -*- lexical-binding: t; -*-

;; Run with scripts/test-cursor-gui, not batch. Generated data only: no agents,
;; credentials, captured history, visibility mocks or production-function advice.

(require 'ert)
(when-let* ((source (getenv "PIMACS_CURSOR_GUI_SOURCE")))
  (load source nil t))
(require 'pimacs)

(defvar pimacs-cursor-gui--stage 'setup)
(defvar pimacs-cursor-gui--stages nil)

(defun pimacs-cursor-gui--state (window)
  "Read cached state without refreshing layout during an update burst."
  (list :point (point) :window-point (window-point window)
        :offset (- (window-point window) (widget-field-start pimacs--prompt-widget))
        :detached pimacs--prompt-detached :start (window-start window)
        :cached-end (window-end window) :max (point-max)))

(defun pimacs-cursor-gui--paint ()
  (setq pimacs-cursor-gui--stage 'paint)
  (redisplay t))

(defun pimacs-cursor-gui--row (window)
  (when-let* ((position (posn-at-point (window-point window) window)))
    (cdr (or (posn-actual-col-row position) (posn-col-row position t)))))

(defun pimacs-cursor-gui--fixture (name draft footer function)
  "Run FUNCTION in a real window containing ordinary chat widgets/sections."
  (should (display-graphic-p))
  (should-not noninteractive)
  (save-window-excursion
    (let ((buffer (generate-new-buffer "*pimacs-cursor-gui*"))
          (window (selected-window))
          (pimacs-cursor-gui--stage 'setup))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (setq-local truncate-lines nil header-line-format nil)
            (pimacs-section--create-root-section)
            (pimacs-section--create-section 'info pimacs-section--root-section
              (dotimes (i 200) (insert (format "History %03d: generated reading text.\n" i))))
            (let* ((call (pimacs-section--create-section 'tool-call pimacs-section--root-section
                           (insert "bash: generated cursor-test output\n")))
                   (result (pimacs-section--create-section 'tool-result call
                             (insert "initial output\n"))))
              (setq pimacs--tool-calls (make-hash-table :test 'equal))
              (puthash "cursor-test" (make-pimacs-tool-call
                                      :call-section call :result-section result
                                      :tool-name "bash" :prev-text "initial output\n")
                       pimacs--tool-calls))
            (setq pimacs--prompt-before-widget (widget-create 'pimacs-item "\n")
                  pimacs--prompt-widget-lines (make-hash-table :test 'equal)
                  pimacs--attached-images-widget
                  (widget-create 'pimacs-item pimacs--empty-widget-text)
                  pimacs--prompt-history (make-ring 10)
                  pimacs--prompt-widget
                  (widget-create 'editable-field :format "%[user>%] %v"
                                 :value-face 'pimacs-prompt-face :value draft)
                  pimacs--prompt-after-widget
                  (widget-create 'pimacs-item (or footer pimacs--empty-widget-text))
                  pimacs--status-widget (widget-create 'pimacs-item pimacs--empty-widget-text))
            (widget-setup)
            (funcall function window))
        (push (cons name pimacs-cursor-gui--stage) pimacs-cursor-gui--stages)
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defun pimacs-cursor-gui--deliver (function)
  "Deliver an asynchronous callback and wait for completion, not a guessed delay."
  (setq pimacs-cursor-gui--stage 'update)
  (let (done failure timer)
    (unwind-protect
        (progn
          (setq timer (run-at-time 0 nil
                                  (lambda ()
                                    (unwind-protect
                                        (condition-case err (funcall function)
                                          (error (setq failure err)))
                                      (setq done t)))))
          (let ((deadline (+ (float-time) 10)))
            (while (and (not done) (< (float-time) deadline)) (sit-for 0.01)))
          (unless done (error "Cursor GUI callback did not finish"))
          (when failure (signal (car failure) (cdr failure))))
      (when timer (cancel-timer timer)))))

(defun pimacs-cursor-gui--editor-problem (window draft offset painted &optional row)
  (cond ((not (equal (widget-value pimacs--prompt-widget) draft)) :draft-changed)
        ((/= (- (window-point window) (widget-field-start pimacs--prompt-widget)) offset)
         :editing-offset-changed)
        (pimacs--prompt-detached :prompt-detached)
        ((and painted (not (pos-visible-in-window-p (window-point window) window t)))
         :caret-invisible)
        ((and painted row (not (equal row (pimacs-cursor-gui--row window))))
         (list :wrong-screen-row :expected row :actual (pimacs-cursor-gui--row window)))))

(defun pimacs-cursor-gui--reader-problem (window position start)
  (cond ((/= (window-point window) position) :reading-point-moved)
        ((/= (window-start window) start) :reading-view-scrolled)))

(defun pimacs-cursor-gui--finish (problem &optional control)
  (setq pimacs-cursor-gui--stage (if control 'control 'regression))
  (ert-info ((format "First cursor violation: %S; final painted state: %S"
                     problem (when problem
                               (list :state (pimacs-cursor-gui--state (selected-window))
                                     :row (pimacs-cursor-gui--row (selected-window))))))
    (should-not problem)))

(defun pimacs-cursor-gui--stream (window checker &optional control)
  "Append ordinary cumulative output; retain the first violation through repaint."
  (let* ((buffer (current-buffer))
         (entry (gethash "cursor-test" pimacs--tool-calls))
         (result (pimacs-tool-call-result-section entry))
         (text (pimacs-tool-call-prev-text entry))
         first-problem)
    (dotimes (burst 2)
      (pimacs-cursor-gui--deliver
       (lambda ()
         (with-current-buffer buffer
           (dotimes (update 4)
             (setq text (concat text (apply #'concat (make-list 12 "Generated streaming output.\n"))))
             (pimacs--handle-tool-execution-update
              (list :type "tool_execution_update" :toolName "bash" :toolCallId "cursor-test" :partialResult
                    (list :content (list (list :type "text" :text text)))))
             (when-let* ((problem (funcall checker nil)))
               (unless first-problem
                 (setq first-problem (list :phase :after-update :burst burst :update update
                                           :problem problem :state (pimacs-cursor-gui--state window)))))))))
      (pimacs-cursor-gui--paint)
      (when-let* ((problem (funcall checker t)))
        (unless first-problem
          (setq first-problem (list :phase :paint :burst burst :problem problem
                                    :state (pimacs-cursor-gui--state window)))))
      ;; Prove that the production handler really appended the requested output.
      (should (equal text (buffer-substring-no-properties
                          (pimacs-section-beginning result)
                          (- (pimacs-section-end result) (length (pimacs-section-padding result)))))))
    (pimacs-cursor-gui--finish first-problem control)))

(ert-deftest pimacs-cursor-gui-visible-caret-and-reading-control ()
  (pimacs-cursor-gui--fixture
   'pimacs-cursor-gui-visible-caret-and-reading-control "editing draft"
   (mapconcat #'identity (make-list 60 "footer words") " ")
   (lambda (window)
     ;; User reads unchanged history first. Updates must not follow or scroll it.
     (goto-char (point-min))
     (search-forward "History 100:")
     (recenter)
     (pimacs-cursor-gui--paint)
     (let ((position (point)) (start (window-start window)))
       (should (< (window-end window t) (widget-field-start pimacs--prompt-widget)))
       (pimacs-cursor-gui--stream
        window (lambda (_painted) (pimacs-cursor-gui--reader-problem window position start)) t))
     ;; User returns to editing. No point/viewport repairs occur during replay.
     (setq pimacs-cursor-gui--stage 'setup)
     (goto-char (+ (widget-field-start pimacs--prompt-widget) 3))
     (recenter -2)
     (redisplay t)
     (should (pos-visible-in-window-p (point) window t))
     (should (< (window-end window t) (point-max)))
     (should-not (pos-visible-in-window-p (point-max) window t))
     (pimacs-cursor-gui--stream
      window (lambda (painted)
               (pimacs-cursor-gui--editor-problem window "editing draft" 3 painted))))))

(ert-deftest pimacs-cursor-gui-acknowledgement-keeps-reader ()
  (dolist (context '(input history))
    (pimacs-cursor-gui--fixture
     'pimacs-cursor-gui-acknowledgement-keeps-reader "sent draft" nil
     (lambda (window)
       (if (eq context 'input)
           (progn (goto-char (+ (widget-field-start pimacs--prompt-widget) 3)) (recenter -2))
         (goto-char (point-min)) (search-forward "History 100:") (recenter))
       (redisplay t)
       (should (pos-visible-in-window-p (point) window t))
       (when (eq context 'history)
         (should (< (window-end window t) (widget-field-start pimacs--prompt-widget))))
       (let ((buffer (current-buffer)) (position (point)) (start (window-start window))
             (pimacs--response-callbacks (make-hash-table :test 'equal)) first-problem)
         (puthash "cursor-ack"
                  (make-pimacs-response-callback
                   :process nil :buffer buffer
                   :function (pimacs--on-response-success-callback response
                               (pimacs--clear-prompt "sent draft" t)))
                  pimacs--response-callbacks)
         (pimacs-cursor-gui--deliver
          (lambda ()
            (pimacs--dispatch-responses nil '((:type "response" :id "cursor-ack" :success t)))
            (with-current-buffer buffer
              (when-let* ((problem (if (eq context 'history)
                                      (pimacs-cursor-gui--reader-problem window position start)
                                    (pimacs-cursor-gui--editor-problem window "" 0 nil))))
                (setq first-problem (list :phase :after-ack :context context :problem problem
                                          :state (pimacs-cursor-gui--state window)))))))
         (pimacs-cursor-gui--paint)
         (when-let* ((problem (if (eq context 'history)
                                 (pimacs-cursor-gui--reader-problem window position start)
                               (pimacs-cursor-gui--editor-problem window "" 0 t))))
           (unless first-problem
             (setq first-problem (list :phase :paint :context context :problem problem
                                       :state (pimacs-cursor-gui--state window)))))
         (should-not (gethash "cursor-ack" pimacs--response-callbacks))
         (should (equal "" (widget-value pimacs--prompt-widget)))
         (should (equal "sent draft" (ring-ref pimacs--prompt-history 0)))
         (pimacs-cursor-gui--finish first-problem (eq context 'input)))))))

(defun pimacs-cursor-gui--draft-recenter (name end)
  (let ((draft (mapconcat #'identity
                          (make-list (if end 8 (+ 5 (window-body-height))) "draft line") "\n")))
    (pimacs-cursor-gui--fixture
     name draft nil
     (lambda (window)
       ;; Keep the end case within the valid recenter range; only the start
       ;; case deliberately exercises a draft taller than the window.
       (if end
           (should (< (+ 1 (cl-count ?\n draft)) (window-body-height window)))
         (should (> (cl-count ?\n draft) (window-body-height window))))
       (goto-char (if end (widget-field-text-end pimacs--prompt-widget)
                    (+ (widget-field-start pimacs--prompt-widget) 3)))
       ;; Establish the user's initial view with built-in recenter, not the
       ;; production function under test. Both versions start at the same row.
       (recenter (if end -2 0))
       (redisplay t)
       (should (pos-visible-in-window-p (point) window t))
       (let ((row (pimacs-cursor-gui--row window)) (offset (if end (length draft) 3)))
         (if end (should (>= row (- (window-body-height window) 3))) (should (<= row 1)))
         (pimacs-cursor-gui--stream
          window (lambda (painted)
                   (pimacs-cursor-gui--editor-problem window draft offset painted row))
          (not end)))))))

(ert-deftest pimacs-cursor-gui-multiline-draft-end ()
  (pimacs-cursor-gui--draft-recenter 'pimacs-cursor-gui-multiline-draft-end t))

(ert-deftest pimacs-cursor-gui-tall-draft-start ()
  (pimacs-cursor-gui--draft-recenter 'pimacs-cursor-gui-tall-draft-start nil))

(defun pimacs-widget-repro--position (window)
  (when-let* ((position (posn-at-point (window-point window) window)))
    (posn-x-y position)))

(defun pimacs-widget-repro--check (window painted)
  (or (pimacs-cursor-gui--editor-problem window "" 0 painted)
      (when painted
        (let ((position (pimacs-widget-repro--position window)))
          (unless (and position (>= (cdr position) (* 0.75 (window-body-height window t))))
            (list :input-not-bottom-aligned :position position))))))

(defun pimacs-widget-repro--grow ()
  (pimacs--handle-set-widget
   '(:widgetKey "generated-progress" :widgetPlacement "aboveEditor"
     :widgetLines ("Step one" "Step two" "Step three" "Step four"))))

(defun pimacs-widget-repro--run (name output)
  (pimacs-cursor-gui--fixture
   name "" nil
   (lambda (window)
     ;; A reader control first: adding widgets below the reader must not scroll.
     (goto-char (point-min))
     (search-forward "History 100:")
     (recenter)
     (redisplay t)
     (let ((position (point)) (start (window-start window)) (buffer (current-buffer)))
       (pimacs-cursor-gui--deliver
        (lambda () (with-current-buffer buffer (pimacs-widget-repro--grow))))
       (redisplay t)
       (should-not (pimacs-cursor-gui--reader-problem window position start)))
     ;; Reset widget during setup, then establish the user's editing view.
     (pimacs--handle-set-widget '(:widgetKey "generated-progress" :widgetLines nil))
     (setq pimacs-cursor-gui--stage 'setup)
     (goto-char (widget-field-start pimacs--prompt-widget))
     (recenter -2)
     (redisplay t)
     (should-not (pimacs-widget-repro--check window t))
     (let ((buffer (current-buffer))
           (before (pimacs-widget-repro--position window)) first-problem)
       (pimacs-cursor-gui--deliver
        (lambda ()
          (with-current-buffer buffer
            (pimacs-widget-repro--grow)
            ;; Same callback, without a paint: models a widget event followed by
            ;; a normal tool event in one decoded batch. No caret movement.
            (when output
              (pimacs--handle-tool-execution-update
               '(:toolCallId "cursor-test" :partialResult
                 (:content ((:type "text" :text "initial output\nordinary delta\n"))))))
            (when-let* ((problem (pimacs-widget-repro--check window nil)))
              (setq first-problem (list :phase :after-callback :problem problem
                                        :state (pimacs-cursor-gui--state window)))))))
       (redisplay t)
       (let ((paint-problem (pimacs-widget-repro--check window t)))
         (pimacs-cursor-gui--log
          "WIDGET-REPRO output=%S before=%S after=%S first=%S paint=%S state=%S"
          output before (pimacs-widget-repro--position window) first-problem paint-problem
          (pimacs-cursor-gui--state window))
         (pimacs-cursor-gui--finish (or first-problem paint-problem)))))))

(ert-deftest pimacs-cursor-gui-widget-growth-keeps-input-bottom ()
  (pimacs-widget-repro--run 'pimacs-cursor-gui-widget-growth-keeps-input-bottom nil))

(ert-deftest pimacs-cursor-gui-widget-then-output-keeps-caret ()
  (pimacs-widget-repro--run 'pimacs-cursor-gui-widget-then-output-keeps-caret t))

(defun pimacs-cursor-gui--log (format-string &rest args)
  (princ (concat (apply #'format format-string args) "\n") 'external-debugging-output))

(defun pimacs-cursor-gui--message (text)
  (when text (pimacs-cursor-gui--log "%s" text))
  t)

(defun pimacs-cursor-gui--run ()
  (condition-case err
      (progn
        (unless (and (display-graphic-p) (not noninteractive)) (error "A native GUI is required"))
        (unless (and (equal (getenv "HOME") (getenv "PIMACS_CURSOR_GUI_HOME"))
                     (file-in-directory-p user-emacs-directory (getenv "HOME"))
                     (null user-init-file) (not (bound-and-true-p early-init-file)))
          (error "Run with scripts/test-cursor-gui for an isolated HOME/init"))
        (unless (equal (file-truename (symbol-file 'pimacs--recenter-chat 'defun))
                       (file-truename (getenv "PIMACS_CURSOR_GUI_SOURCE")))
          (error "Wrong production source loaded"))
        (delete-other-windows)
        (set-frame-size (selected-frame) 80
                        (string-to-number (or (getenv "PIMACS_CURSOR_GUI_HEIGHT") "35")))
        (sit-for 0.2)
        (pimacs-cursor-gui--log "%s\nwindow-system=%s font=%S frame=%S source=%s blob=%s"
                                (emacs-version) window-system (frame-parameter nil 'font)
                                (list (frame-width) (frame-height))
                                (symbol-file 'pimacs--recenter-chat 'defun)
                                (getenv "PIMACS_CURSOR_GUI_BLOB"))
        (let* ((selector (or (getenv "PIMACS_CURSOR_GUI_MATCH") "^pimacs-cursor-gui-"))
               (tests (ert-select-tests selector t))
               (expected (string-to-number (or (getenv "PIMACS_CURSOR_GUI_COUNT") "6")))
               (set-message-function #'pimacs-cursor-gui--message))
          (unless (= (length tests) expected) (error "Selected %s tests, expected %s" (length tests) expected))
          (let ((stats (ert-run-tests-batch selector)))
            (dolist (test tests)
              (pimacs-cursor-gui--log
               "CURSOR-GUI-RESULT %s %s %s" (ert-test-name test)
               (if (ert-test-passed-p (ert-test-most-recent-result test)) "PASS" "FAIL")
               (or (cdr (assq (ert-test-name test) pimacs-cursor-gui--stages)) 'setup)))
            (kill-emacs (if (zerop (ert-stats-completed-unexpected stats)) 0 1)))))
    (error (pimacs-cursor-gui--log "GUI HARNESS ERROR: %S" err) (kill-emacs 2))))

(when (equal (getenv "PIMACS_CURSOR_GUI_RUN") "1")
  (setq inhibit-startup-screen t initial-scratch-message nil
        enable-local-variables nil enable-local-eval nil
        pimacs-executable (expand-file-name "no-agent-in-gui-tests" user-emacs-directory)
        frame-title-format "Pimacs focused cursor tests")
  (add-hook 'emacs-startup-hook
            (lambda () (run-at-time 0.2 nil #'pimacs-cursor-gui--run))))

(provide 'pimacs-cursor-gui-tests)
;;; pimacs-cursor-gui-tests.el ends here
