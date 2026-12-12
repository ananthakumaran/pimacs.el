;;; pimacs-ui.el --- Shared Pimacs UI primitives -*- lexical-binding: t; -*-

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

;; Shared presentation primitives for Pimacs UI buffers.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'pimacs-section)
(require 'pcre2el)

(defcustom pimacs-max-line-length 2000
  "Maximum number of characters to preview on each Pimacs output line.
Longer lines end in an ellipsis button that opens the full line.
The limit applies to newline-delimited lines, regardless of window width.
Set to nil to disable clipping.  Existing previews are not redrawn."
  :type '(choice (const :tag "Unlimited" nil)
                 (restricted-sexp :tag "Characters" :match-alternatives (natnump)))
  :group 'pimacs)

(define-derived-mode pimacs-full-line-mode special-mode "Pimacs Full Line"
  "View a clipped Pimacs output line with soft wrapping."
  (buffer-disable-undo)
  (setq-local truncate-lines nil
              truncate-partial-width-windows nil
              word-wrap t))

(defun pimacs-ui--open-full-line (button)
  (let* ((start (button-start button))
         (prefix (save-excursion
                   (goto-char start)
                   (buffer-substring-no-properties (line-beginning-position) start)))
         (overflow (button-get button 'pimacs-ui--line-overflow))
         (pieces (cons prefix (reverse (cdr overflow))))
         (buffer (get-buffer-create "*Pimacs Full Line*")))
    (with-current-buffer buffer
      (pimacs-full-line-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (piece pieces)
          (insert piece))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun pimacs-ui--overflow-before-point ()
  (and (> (point) (point-min))
       (get-text-property (1- (point)) 'pimacs-ui--line-overflow)))

(defun pimacs-ui--set-line-overflow (overflow)
  (with-silent-modifications
    (put-text-property (1- (point)) (point) 'pimacs-ui--line-overflow overflow)))

(defun pimacs-ui--remaining-line-length ()
  (when pimacs-max-line-length
    (max 0 (- pimacs-max-line-length (- (point) (line-beginning-position))))))

(defun pimacs-ui--insert-output (text)
  (let* ((limit pimacs-max-line-length)
         (overflow (pimacs-ui--overflow-before-point))
         (available (pimacs-ui--remaining-line-length))
         (length (length text)))
    (if (or (zerop length)
            (and (not overflow) (or (not limit) (<= length available))))
        (insert text)
      (let ((start 0)
            (pending 0))
        (while (< start length)
          (let* ((newline (string-search "\n" text start))
                 (end (or newline length))
                 (cut (cond (overflow start)
                            (limit (min end (+ start available)))
                            (t end))))
            (when (< cut end)
              (when (< pending cut)
                (insert (substring text pending cut)))
              ;; Keep newest chunks first so extending a clipped line is O(1)
              ;; apart from scanning and copying the newly arrived text.
              (let ((tail (cons (+ (- end cut) (or (car overflow) 0))
                                (cons (substring-no-properties text cut end)
                                      (cdr overflow)))))
                (if overflow
                    (pimacs-ui--set-line-overflow tail)
                  (insert-text-button "…" 'action #'pimacs-ui--open-full-line
                                      'follow-link t
                                      'help-echo "RET or mouse-1: show full line"
                                      'rear-nonsticky t
                                      'pimacs-ui--line-overflow tail)))
              (setq pending end))
            (setq start (if newline (1+ newline) length)
                  available limit
                  overflow nil)))
        (when (< pending length)
          (insert (substring text pending)))))))

(defun pimacs-ui--delete-output-suffix (count)
  (while (> count 0)
    (if-let* ((overflow (pimacs-ui--overflow-before-point)))
        (if (>= count (car overflow))
            (progn
              (cl-decf count (car overflow))
              (delete-region (1- (point)) (point)))
          (let ((chunks (cdr overflow))
                (remaining count))
            (while (>= remaining (length (car chunks)))
              (cl-decf remaining (length (pop chunks))))
            (when (> remaining 0)
              (setq chunks (cons (substring (car chunks) 0
                                            (- (length (car chunks)) remaining))
                                 (cdr chunks))))
            (pimacs-ui--set-line-overflow (cons (- (car overflow) count) chunks))
            (setq count 0)))
      (let* ((end (point))
             (floor (max (point-min) (- end count)))
             (start (or (previous-single-property-change
                         end 'pimacs-ui--line-overflow nil floor)
                        floor)))
        (delete-region start end)
        (cl-decf count (- end start))))))

(defun pimacs--insert-error (text)
  (pimacs-ui--insert-output (propertize text 'face 'pimacs-error-face)))

(defface pimacs-chat-role-face
  '((t :inherit font-lock-builtin-face))
  "Face used for generic chat role labels."
  :group 'pimacs)

(defface pimacs-chat-user-role-face
  '((t :inherit font-lock-keyword-face))
  "Face used for user chat message role labels."
  :group 'pimacs)

(defface pimacs-chat-assistant-role-face
  '((t :inherit font-lock-constant-face))
  "Face used for assistant chat message role labels."
  :group 'pimacs)

(defface pimacs-tool-name-face
  '((t :inherit font-lock-function-name-face))
  "Face used for tool names in tool execution events."
  :group 'pimacs)

(defface pimacs-grep-match-face
  '((t :inherit match))
  "Face used to highlight matching text in grep tool results."
  :group 'pimacs)

(defun pimacs-ui--role-face (role)
  (pcase role
    ("user" 'pimacs-chat-user-role-face)
    ("assistant" 'pimacs-chat-assistant-role-face)
    (_ 'pimacs-chat-role-face)))

(defun pimacs-ui--insert-role-prefix (role)
  (pimacs-section--insert-chrome (format "%s> " role)
                                 (pimacs-ui--role-face role)))

(defun pimacs-ui--insert-tool-name (tool-name)
  (pimacs-section--insert-chrome (format "%s " tool-name)
                                 'pimacs-tool-name-face))


(defun pimacs--grep-pattern-regexp (pattern literal)
  (if literal
      (regexp-quote pattern)
    (condition-case nil
        (rxt-pcre-to-elisp pattern)
      (error nil))))

(defun pimacs--fontify-grep-matches (begin end regexp ignore-case)
  (when regexp
    (save-excursion
      (let ((case-fold-search (if ignore-case t nil))
            (searching t))
        (save-restriction
          (narrow-to-region begin end)
          (goto-char (point-min))
          (while (and searching (re-search-forward regexp nil t))
            (if (= (match-beginning 0) (match-end 0))
                (if (< (point) (point-max))
                    (forward-char 1)
                  (setq searching nil))
              (add-text-properties (match-beginning 0) (match-end 0)
                                   '(face pimacs-grep-match-face)))))))))

(provide 'pimacs-ui)

;;; pimacs-ui.el ends here
