;;; pimacs-search-tests --- Tests for historical session search -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'pimacs-search)

(ert-deftest pimacs-search-default-request-uses-session-directory ()
  (let ((pimacs-session-directory "/tmp/sessions/")
        (pimacs-search-default-scope 'current-project))
    (cl-letf (((symbol-function 'pimacs--project-root)
               (lambda () "/tmp/project/")))
      (let ((request (pimacs-search--default-request)))
        (should (equal (pimacs-search-request-directory request)
                       "/tmp/sessions/"))
        (should (equal (pimacs-search--request-directory request)
                       "/tmp/sessions/--tmp-project--"))))))

(ert-deftest pimacs-search-status-update-preserves-reading-point ()
  (with-temp-buffer
    (pimacs-section--create-root-section)
    (setq pimacs-search--status-section
          (pimacs-section--create-section 'info pimacs-section--root-section
            (insert "Searching...")))
    (goto-char (+ (pimacs-section-beginning pimacs-search--status-section) 5))
    (pimacs-search--set-status "Search complete")
    (should (= (point) (+ (pimacs-section-beginning pimacs-search--status-section) 5)))))

(ert-deftest pimacs-search-preview-clips-long-lines ()
  (with-temp-buffer
    (pimacs-search-mode)
    (let ((pimacs-max-line-length 5)
          (inhibit-read-only t)
          (context (make-pimacs-search-render-context :regexp "hit")))
      (pimacs-search--insert-text-preview ["a hit past the limit" "short"] '((0 . 1)) context)
      (should (equal (buffer-string) "a hit…\nshort"))
      (should (eq (get-text-property 3 'face) 'pimacs-grep-match-face))
      (goto-char (+ (point-min) 5))
      (should (eq (key-binding (kbd "RET")) #'push-button)))))

(ert-deftest pimacs-search-resume-new-buffer-passes-new-buffer-option ()
  (with-temp-buffer
    (setq pimacs-search--session-metadata (make-hash-table :test 'equal))
    (puthash "/tmp/session.jsonl" '(:cwd "/tmp/project/")
             pimacs-search--session-metadata)
    (let* (arguments
           (pimacs-search-resume-function
            (lambda (&rest args) (setq arguments args))))
      (cl-letf (((symbol-function 'pimacs-search--resume-info-at-point)
                 (lambda () (make-pimacs-search-result-info :path "/tmp/session.jsonl"))))
        (pimacs-search-resume-at-point-new-buffer)
        (should (equal arguments '("/tmp/session.jsonl" "/tmp/project/" t)))))))

;;; pimacs-search-tests.el ends here
