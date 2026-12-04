;;; pimacs-long-line-gui-tests.el --- Native long-line caret regressions -*- lexical-binding: t; -*-
;; Run scripts/test-long-line-gui in fresh isolated processes only.
;; Real Markdown, widgets, folding and handlers. No images, face scaling,
;; visibility mocks, agents, source advice or cursor repairs during replay.
(require 'pimacs-cursor-gui-tests)

(defun pimacs-long-line-gui--y (window)
  (when-let* ((position (posn-at-point (window-point window) window)))
    (cdr (posn-x-y position))))

(defun pimacs-long-line-gui--setup (window offset)
  (should (treesit-language-available-p 'markdown))
  (should (treesit-language-available-p 'markdown-inline))
  (let ((history (car (pimacs-section-children pimacs-section--root-section)))
        (state (pimacs--render-markdown :create)))
    (unwind-protect
        (let ((inhibit-read-only t))
          (pimacs-section--replace-section history
            (pimacs--insert-rendered-content
             (pimacs--render-markdown
              :final state
              (mapconcat (lambda (i) (format "%d. H<sub>2</sub>O + CO<sub>2</sub>\n" i))
                         (number-sequence 1 200) "")))))
      (pimacs--render-markdown :destroy state))
    (should (text-property-not-all (pimacs-section-beginning history)
                                   (pimacs-section-end history) 'display nil))
    ;; Enough history must remain visible for a valid bottom-alignment check.
    (pimacs-section--set-visibility history :show)
    (goto-char (+ (widget-field-start pimacs--prompt-widget) offset))
    (pimacs--recenter-chat)
    (redisplay t)
    (should-not (long-line-optimizations-p))
    ;; Folding this line enables the flag naturally; it is not assigned or mocked.
    (pimacs-section--with-insertion-before pimacs-section--root-section history
      (pimacs--widget-save-excursion
        (let ((section (pimacs-section--create-section 'info pimacs-section--root-section
                         ;; Redisplay rescans after more than eight text changes.
                         (dotimes (_ 10)
                           (insert (make-string (+ 10 (/ long-line-threshold 10)) ?x)))
                         (insert "\n"))))
          (pimacs-section--set-visibility section :hide))))
    (redisplay t)
    (should (long-line-optimizations-p))
    (should (pos-visible-in-window-p (window-point window) window t))
    history))

(defun pimacs-long-line-gui--finish-paint ()
  (redisplay t)
  (let ((deadline (+ (float-time) 2)))
    (while (and (bound-and-true-p pimacs--prompt-paint-request) (< (float-time) deadline))
      (sit-for 0.01)))
  (should-not (bound-and-true-p pimacs--prompt-paint-request))
  (redisplay t))

(defun pimacs-long-line-gui--burst (window draft offset)
  (let ((buffer (current-buffer)) (before-y (pimacs-long-line-gui--y window)) first)
    (pimacs-cursor-gui--deliver
     (lambda ()
       (with-current-buffer buffer
         (let ((first-output (concat "initial output\n"
                                     (apply #'concat (make-list 80 "delta one\n")))))
           ;; No repaint between these updates: the second sees old geometry.
           (dolist (text (list first-output (concat first-output "delta two\n")))
             (pimacs--handle-tool-execution-update
              (list :toolCallId "cursor-test" :partialResult
                    (list :content (list (list :type "text" :text text)))))
             (when-let* ((problem (pimacs-cursor-gui--editor-problem window draft offset nil)))
               (unless first
                 (setq first (list :phase :update :problem problem
                                   :state (pimacs-cursor-gui--state window))))))))))
    (pimacs-long-line-gui--finish-paint)
    (let* ((after-y (pimacs-long-line-gui--y window))
           ;; Redisplay may choose a different row. The editing offset and
           ;; actual visibility, not bottom alignment, are the contract.
           (problem (or first (pimacs-cursor-gui--editor-problem window draft offset t))))
      (pimacs-cursor-gui--log "LONG-LINE-GUI row=%s before=%S after=%S problem=%S state=%S"
                              (pimacs--recenter-row window) before-y after-y problem
                              (pimacs-cursor-gui--state window))
      problem)))

(ert-deftest pimacs-long-line-gui-empty-prompt-stays-attached ()
  (pimacs-cursor-gui--fixture
   'pimacs-long-line-gui-empty-prompt-stays-attached "" nil
   (lambda (window)
     (let ((scroll-margin 0))
       (pimacs-long-line-gui--setup window 0)
       ;; Simulate a view that has already landed at the prompt, with no
       ;; transcript above it. Following must bring output back into view.
       (set-window-start window (line-beginning-position) t)
       (redisplay t)
       (should (< (pimacs-long-line-gui--y window) (frame-char-height)))
       (pimacs-cursor-gui--finish (pimacs-long-line-gui--burst window "" 0))
       (should (> (pimacs-long-line-gui--y window)
                  (/ (window-body-height window t) 2)))))))

(ert-deftest pimacs-long-line-gui-draft-caret-positions ()
  (dolist (context '(start middle end boundary tall))
    (pimacs-cursor-gui--fixture
     'pimacs-long-line-gui-draft-caret-positions "" nil
     (lambda (window)
       (let* ((short "first\nsecond\nthird")
              (draft (pcase context
                       ;; H lines give H-1 newlines plus one reserved row.
                       ('boundary (mapconcat #'identity
                                             (make-list (window-body-height window) "draft line") "\n"))
                       ('tall (mapconcat #'identity
                                         (make-list (+ 6 (window-body-height window)) "draft line") "\n"))
                       (_ short)))
              (offset (pcase context ('middle 7) ('end (length draft)) (_ 0))))
         (widget-value-set pimacs--prompt-widget draft)
         (pimacs-long-line-gui--setup window offset)
         (should (pimacs-long-line-gui--y window))
         (pimacs-cursor-gui--finish
          (pimacs-long-line-gui--burst window draft offset) t))))))

(ert-deftest pimacs-long-line-gui-history-reader-keeps-view ()
  (pimacs-cursor-gui--fixture
   'pimacs-long-line-gui-history-reader-keeps-view "" nil
   (lambda (window)
     (let ((history (pimacs-long-line-gui--setup window 0)))
       ;; User navigation during setup only. No point/view repair in replay.
       (goto-char (pimacs-section-beginning history))
       (forward-line 100)
       (recenter)
       (redisplay t)
       (let ((position (point)) (start (window-start window)) (buffer (current-buffer)))
         (should-not (pimacs--point-in-prompt-p))
         (pimacs-cursor-gui--deliver
          (lambda ()
            (with-current-buffer buffer
              (pimacs--handle-tool-execution-update
               '(:toolCallId "cursor-test" :partialResult
                             (:content ((:type "text" :text "initial output\nreader delta\n"))))))))
         (redisplay t)
         (pimacs-cursor-gui--finish
          (pimacs-cursor-gui--reader-problem window position start) t))))))

(ert-deftest pimacs-long-line-gui-cold-result-realigns-after-paint ()
  (dolist (draft '("" "first draft line\nsecond draft line\nthird draft line"))
    (pimacs-cursor-gui--fixture
     'pimacs-long-line-gui-cold-result-realigns-after-paint draft nil
     (lambda (window)
       (let ((scroll-margin 0)
             (offset (if (string-empty-p draft) 0 3))
             (buffer (current-buffer))
             (bottom (- (window-body-height window t) (* 7 (frame-char-height)))))
         (goto-char (+ (widget-field-start pimacs--prompt-widget) offset))
         (recenter -5)
         (redisplay t)
         (should-not (long-line-optimizations-p))
         (pimacs-cursor-gui--deliver
          (lambda ()
            (with-current-buffer buffer
              (pimacs--handle-tool-execution-update
               (list :toolCallId "cursor-test" :partialResult
                     (list :content (list (list :type "text" :text
                                                (concat "initial output\n" (make-string (* 512 1024) ?x) "\n")))))))))
         (pimacs-long-line-gui--finish-paint)
         (should-not (pimacs-cursor-gui--editor-problem window draft offset t))
         (should (>= (pimacs-long-line-gui--y window) bottom))
         (let ((last-command-event ?z))
           (self-insert-command 1))
         (redisplay t)
         (should-not (pimacs-cursor-gui--editor-problem
                      window (concat (substring draft 0 offset) "z" (substring draft offset)) (1+ offset) t))
         (should (>= (pimacs-long-line-gui--y window) bottom))
         (pimacs-cursor-gui--finish nil))))))

(provide 'pimacs-long-line-gui-tests)
