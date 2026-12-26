;;; pimacs-cache-tests --- Tests for pimacs-cache.el -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'ert)

;; development only packages, not declared as a package-dependency
(package-initialize)

(require 'undercover)
(undercover)

(require 'pimacs-cache)
(require 'pimacs)

(defun pimacs-cache-tests--setup-chat-widgets ()
  (setq pimacs--prompt-widget
        (widget-create 'editable-field :format "%[user>%] %v" :value ""))
  (setq pimacs--prompt-after-widget
        (widget-create 'pimacs-item :face 'pimacs-widget-face pimacs--empty-widget-text))
  (setq pimacs--status-widget
        (widget-create 'pimacs-item :face 'pimacs-status-face pimacs--empty-widget-text))
  (setq pimacs--prompt-widget-lines (make-hash-table :test 'equal))
  (setq pimacs--status-texts (make-hash-table :test 'equal))
  (widget-setup))

(cl-defun pimacs-cache-tests--message (&key (model "model") served (timestamp 0)
                                            (input 0) (read 0) (write 0) cost
                                            (text "Reply") (stop "stop"))
  (list :role "assistant" :provider "test" :model model :responseModel served
        :timestamp timestamp :stopReason stop :content (list (list :type "text" :text text))
        :usage (list :input input :cacheRead read :cacheWrite write :cost cost)))

(ert-deftest pimacs-cache-miss-warns-after-each-qualifying-assistant-message ()
  (with-temp-buffer
    (pimacs-section--create-root-section)
    (pimacs-cache-tests--setup-chat-widgets)
    (setq pimacs--content-sections (make-hash-table :test 'eql)
          pimacs--header-line-state '(:model (:provider "test" :id "model" :cost (:cacheRead 1))))
    (let ((pimacs-show-cache-miss-warnings t))
      (dolist (msg (list (pimacs-cache-tests--message :read 24000 :text "Hit")
                         (pimacs-cache-tests--message :input 24000 :timestamp 480000
                                                      :cost '(:input 0.144) :text "First miss")
                         (pimacs-cache-tests--message :input 24000 :timestamp 490000
                                                      :stop "aborted" :text "Aborted")
                         (pimacs-cache-tests--message :input 24000 :timestamp 500000
                                                      :text "Second miss")))
        (pimacs--handle-message-end (list :message msg)))
      (should (equal (mapcar #'pimacs-section-type
                             (pimacs-section-children pimacs-section--root-section))
                     '(assistant assistant notify assistant assistant notify)))
      (should (string-match-p (regexp-quote "Cache miss after 8m idle: 24k tokens re-billed (~$0.12)")
                              (buffer-string)))
      (should (string-match-p "Cache miss: 24k tokens re-billed" (buffer-string))))))

(ert-deftest pimacs-cache-miss-uses-native-cost-threshold-and-model-label ()
  (with-temp-buffer
    (pimacs-section--create-root-section)
    (pimacs-cache-tests--setup-chat-widgets)
    (let ((pimacs-show-cache-miss-warnings t))
      (should-not (pimacs--cache-track-message (pimacs-cache-tests--message :input 30000)))
      (should-not (pimacs--cache-track-message (pimacs-cache-tests--message :input 30000)))
      (should-not (pimacs--cache-track-message
                   (pimacs-cache-tests--message :model "alias" :served "model" :read 30000)))
      (should (equal (pimacs--cache-track-message
                      (pimacs-cache-tests--message :read 28750 :write 1250
                                                   :cost '(:cacheWrite 0.125 :cacheRead 0)))
                     "Cache miss: 1.3k tokens re-billed (~$0.13)"))
      (should (equal (pimacs--cache-track-message
                      (pimacs-cache-tests--message :model "different" :input 30000 :timestamp 480000))
                     "Cache miss after model switch: 30k tokens re-billed"))
      (pimacs--handle-compaction-end '(:result (:summary "Summary" :tokensBefore 30000)))
      (should-not (pimacs--cache-track-message (pimacs-cache-tests--message :write 30000)))
      (let ((pimacs-show-cache-miss-warnings nil))
        (should-not (pimacs--cache-track-message (pimacs-cache-tests--message :input 30000)))))))

(ert-deftest pimacs-cache-miss-skips-cost-when-state-model-does-not-match ()
  (with-temp-buffer
    (let ((pimacs-show-cache-miss-warnings t)
          (state '(:model (:provider "test" :id "different" :cost (:cacheRead 1))))
          (cost-only (pimacs-cache-tests--message :input 15000 :cost '(:input 0.165))))
      (should-not (pimacs--cache-track-message (pimacs-cache-tests--message :read 24000) state))
      (should (equal (pimacs--cache-track-message
                      (pimacs-cache-tests--message :input 24000 :cost '(:input 0.144)) state)
                     "Cache miss: 24k tokens re-billed"))
      (should-not (pimacs--cache-track-message cost-only state))
      (setq state '(:model (:provider "test" :id "model" :cost (:cacheRead 1))))
      (should (equal (pimacs--cache-track-message cost-only state)
                     "Cache miss: 15k tokens re-billed (~$0.15)")))))

(ert-deftest pimacs-cache-miss-replays-without-rewinding-live-state ()
  (with-temp-buffer
    (pimacs-section--create-root-section)
    (pimacs-cache-tests--setup-chat-widgets)
    (setq pimacs--content-sections (make-hash-table :test 'eql)
          pimacs--tool-calls (make-hash-table :test 'equal))
    (let* ((pimacs-show-cache-miss-warnings t)
           (pimacs-section-autohide-count nil)
           (warm '(:type "usage" :kind "cache_warm" :provider "test" :model "model"
                         :timestamp "1970-01-01T00:00:00Z" :usage (:cacheWrite 24000)))
           (miss (list :type "message" :message
                       (pimacs-cache-tests--message :input 24000 :timestamp 480000)))
           (hit (list :type "message" :message
                      (pimacs-cache-tests--message :read 30000 :timestamp 600000)))
           (entries (append (list warm miss)
                            (make-list (1- pimacs--history-chunk-size)
                                       '(:type "message" :message (:role "user" :content "Prompt")))
                            (list hit))))
      (cl-letf (((symbol-function 'pimacs--history-schedule-idle-render) #'ignore))
        (pimacs--widget-save-excursion
          (pimacs--render-session-history entries (1- (length entries))))
        (should-not (string-match-p "Cache miss" (buffer-string)))
        (pimacs--history-render-idle (current-buffer) pimacs--history-render-generation)
        (should (string-match-p "Cache miss after 8m idle: 24k tokens re-billed" (buffer-string)))
        (pimacs--handle-message-end
         (list :message (pimacs-cache-tests--message :input 30000 :timestamp 610000)))
        (should (string-match-p "Cache miss: 30k tokens re-billed" (buffer-string)))))))

(defun pimacs-cache-tests--warm (cost)
  (list :type "usage" :kind "cache_warm" :provider "test" :model "model"
        :timestamp "1970-01-01T00:00:00Z"
        :usage (list :cacheRead 24000 :cost (list :total cost))))

(ert-deftest pimacs-cache-warming-notices-merge-across-lazy-history-chunks ()
  (with-temp-buffer
    (pimacs-section--create-root-section)
    (pimacs-cache-tests--setup-chat-widgets)
    (let* ((pimacs-show-cache-warming-notices t)
           (pimacs-section-autohide-count nil)
           (user '(:type "message" :message (:role "user" :content "Prompt")))
           (entries (append (make-list (1- pimacs--history-chunk-size) user)
                            (list (pimacs-cache-tests--warm 0.001)
                                  (pimacs-cache-tests--warm 0.002)
                                  user
                                  (pimacs-cache-tests--warm 0.004)))))
      (cl-letf (((symbol-function 'pimacs--history-schedule-idle-render) #'ignore))
        (pimacs--widget-save-excursion
          (pimacs--render-session-history entries))
        (pimacs--handle-entry-appended (list :entry (pimacs-cache-tests--warm 0.001)))
        (should (string-match-p (regexp-quote "Cache warmed: $0.002") (buffer-string)))
        (pimacs--history-render-idle (current-buffer) pimacs--history-render-generation)
        (let ((text (buffer-string)))
          (should-not (string-match-p (regexp-quote "Cache warmed: $0.002") text))
          (should (string-match-p (regexp-quote "Cache warmed: $0.003") text))
          (should (string-match-p (regexp-quote "Cache warmed: $0.005") text)))))))

(provide 'pimacs-cache-tests)
;;; pimacs-cache-tests.el ends here
