;;; pimacs-utils.el --- Utilities -*- lexical-binding: t; -*-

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

;; Utility helpers shared by pimacs.el.

;;; Code:

(require 'subr-x)
(require 'parse-time)
(require 'time-date)
(require 'widget)
(require 'ffap)
(require 'diff-mode)
(require 'xref)

(defun pimacs--json-read-object ()
  (json-parse-buffer :object-type 'plist :null-object 'json-null :false-object 'json-false :array-type 'list))

(defun pimacs--json-parse-string (string)
  (json-parse-string string :object-type 'plist :null-object 'json-null :false-object 'json-false :array-type 'list))

(defun pimacs--json-null-p (value)
  (eq value 'json-null))

(defun pimacs--json-nullish-p (value)
  (or (null value) (pimacs--json-null-p value)))

(defun pimacs--json-false-p (value)
  (eq value 'json-false))

(defun pimacs--json-get (object key)
  (let ((value (plist-get object key)))
    (unless (pimacs--json-null-p value)
      value)))

(defun pimacs--message-role (message)
  (or (pimacs--json-get message :role) "unknown"))

(defun pimacs--remote-paths (object directory &rest key-paths)
  (when-let* ((remote (file-remote-p directory)))
    (dolist (key-path key-paths)
      (let ((keys (if (listp key-path) key-path (list key-path)))
            (parent object))
        (while (and (cdr keys) (listp parent))
          (setq parent (pimacs--json-get parent (car keys))
                keys (cdr keys)))
        (when (and keys (null (cdr keys)) (listp parent))
          (let* ((key (car keys))
                 (path (pimacs--json-get parent key)))
            (when (and (stringp path)
                       (not (file-remote-p path))
                       (file-name-absolute-p path))
              (setf (plist-get parent key) (concat remote path))))))))
  object)

(defun pimacs--expand-file-name (path directory)
  (expand-file-name
   (plist-get (pimacs--remote-paths (list :path path) directory :path) :path)
   directory))

(defun pimacs--executable-find (executable)
  (if (file-name-directory executable)
      (let ((path (pimacs--expand-file-name executable default-directory)))
        (and (file-executable-p path) (file-local-name path)))
    (executable-find executable t)))

(defun pimacs--json-encode (obj)
  "Encode OBJ into a JSON string.  JSON arrays must be represented with vectors."
  (json-serialize obj :null-object 'json-null :false-object 'json-false))

(defun pimacs--format-number-short (n)
  "Format number N into a short human-readable string with K/M/B suffixes."
  (cond
   ((not (numberp n)) "?")
   ((>= n 1000000000)
    (format "%.1fB" (/ n 1000000000.0)))
   ((>= n 1000000)
    (format "%.1fM" (/ n 1000000.0)))
   ((>= n 1000)
    (format "%.1fk" (/ n 1000.0)))
   (t
    (number-to-string n))))

;; JavaScript's toFixed rounds exact midpoints up, not to even.
(defun pimacs--format-js-fixed (number decimals)
  (let ((scaled (* number (expt 2 (1+ decimals)))))
    (when (and (= scaled (floor scaled)) (cl-oddp (floor scaled)))
      (setq number (+ number (expt 10.0 (- (1+ decimals)))))))
  (format (format "%%.%df" decimals) number))

(defun pimacs--format-token-count (count)
  (cond
   ((< count 1000) (number-to-string count))
   ((< count 10000) (concat (pimacs--format-js-fixed (/ count 1000.0) 1) "k"))
   ((< count 1000000) (format "%dk" (/ (+ count 500) 1000)))
   ((< count 10000000) (concat (pimacs--format-js-fixed (/ count 1000000.0) 1) "M"))
   (t (format "%dM" (/ (+ count 500000) 1000000)))))

(defun pimacs--format-number-fixed (number decimal-places)
  (string-trim-right
   (string-trim-right
    (format (format "%%.%df" decimal-places) number)
    "0+")
   "[.]"))


(defun pimacs--short-uuid (uuid)
  (when (stringp uuid)
    (substring uuid -8)))

;; Compare property runs in C without taking a snapshot of BUFFER.
(defun pimacs--buffer-string-common-prefix-length (buffer start end string)
  (with-temp-buffer
    (insert string)
    (let ((comparison-buffer (current-buffer)))
      (with-current-buffer buffer
        (let ((buffer-position start)
              (string-position 0)
              (string-end (length string))
              (case-fold-search nil))
          (catch 'mismatch
            (while (and (< buffer-position end) (< string-position string-end))
              (unless (equal (text-properties-at buffer-position buffer)
                             (text-properties-at string-position string))
                (throw 'mismatch string-position))
              (let* ((buffer-run-end (next-property-change buffer-position buffer end))
                     (string-run-end (next-property-change string-position string string-end))
                     (run-length (min (- buffer-run-end buffer-position)
                                      (- string-run-end string-position)))
                     (comparison
                      (compare-buffer-substrings
                       buffer buffer-position (+ buffer-position run-length)
                       comparison-buffer (1+ string-position) (+ string-position run-length 1))))
                (unless (zerop comparison)
                  (throw 'mismatch (+ string-position (1- (abs comparison)))))
                (cl-incf buffer-position run-length)
                (cl-incf string-position run-length)))
            string-position))))))

(defun pimacs--replace-buffer-contents (source-buffer &optional max-secs max-costs)
  "Replace the accessible current buffer contents from SOURCE-BUFFER.
Preserve markers where possible, using `replace-region-contents'.
MAX-SECS and MAX-COSTS bound the diff computation.  Return non-nil
when replacement preserved existing text, or nil on timeout."
  (replace-region-contents
   (point-min) (point-max)
   ;; Emacs 29/30 require a callback; Emacs 31 accepts the buffer directly.
   (if (>= emacs-major-version 31)
       source-buffer
     (lambda () source-buffer))
   max-secs max-costs))

(defun pimacs--make-temp-buffer (&optional name)
  "Create a temporary buffer named NAME with undo disabled."
  (let ((buffer (generate-new-buffer (or name " *pimacs-temp*"))))
    (with-current-buffer buffer
      (buffer-disable-undo))
    buffer))

(defmacro pimacs--with-temp-buffer (&rest body)
  "Evaluate BODY in a temporary buffer with undo disabled."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (buffer-disable-undo)
     ,@body))

(defvar pimacs--without-undo-before-active nil)
(defvar pimacs--apply-undo-entry-warning-issued nil)

(defun pimacs--discard-and-shift-undo-list (undo-list boundary shift)
  "Discard apply entries and adjust UNDO-LIST after an unrecorded edit.

BOUNDARY and SHIFT describe the change in positions after the edit."
  (let ((head undo-list)
        previous
        (current undo-list)
        (deltas (and (/= shift 0) (list (cons boundary (- shift)))))
        (count 0))
    (while (consp current)
      (if (eq (car-safe (car current)) 'apply)
          (progn
            (if previous
                (setcdr previous (cdr current))
              (setq head (cdr current)))
            (setq count (1+ count)))
        (when deltas
          (setcar current (undo-adjust-elt (car current) deltas)))
        (setq previous current))
      (setq current (cdr current)))
    (when (and (> count 0) (not pimacs--apply-undo-entry-warning-issued))
      (setq pimacs--apply-undo-entry-warning-issued t)
      (display-warning
       'pimacs
       "Pimacs discarded unsupported apply undo entries while updating output."
       :warning))
    head))

(defmacro pimacs--without-undo-before (input-start &rest body)
  "Run BODY without undo, preserving input undo after INPUT-START.

BODY must not modify the input field; retained undo entries must belong to it."
  (declare (indent 1) (debug (form body)))
  (let ((input-position (make-symbol "input-position"))
        (anchor (make-symbol "anchor"))
        (shift (make-symbol "shift")))
    `(if pimacs--without-undo-before-active
         (progn ,@body)
       (let ((,input-position ,input-start))
         (if (null ,input-position)
             ;; Without a prompt widget, there is no prompt undo to adjust.
             (let ((buffer-undo-list t))
               ,@body)
           (let ((,anchor (copy-marker ,input-position t))
                 (pimacs--without-undo-before-active t))
             (undo-boundary)
             (unwind-protect
                 (let ((buffer-undo-list t))
                   ,@body)
               (let ((,shift (- (marker-position ,anchor) ,input-position)))
                 (setq buffer-undo-list
                       (pimacs--discard-and-shift-undo-list
                        buffer-undo-list ,input-position ,shift)))
               (set-marker ,anchor nil))))))))

(defmacro pimacs--def-permanent-buffer-local (name &optional init-value)
  "Declare NAME as buffer local variable with optional INIT-VALUE."
  `(progn
     (defvar ,name ,init-value)
     (make-variable-buffer-local ',name)
     (put ',name 'permanent-local t)))

(defun pimacs--join (x &optional join-char)
  (let ((join-char (or join-char "\n")))
    (cond
     ((stringp x) x)
     ((proper-list-p x) (mapconcat (lambda (item) (pimacs--join item join-char)) x join-char))
     ((consp x) (pimacs--join (cdr x) join-char))
     (t ""))))

(defun pimacs--visit-file (result &optional other-window)
  (let ((file (plist-get result :file))
        (line (plist-get result :line))
        (column (plist-get result :column))
        (find-file-func (if other-window #'find-file-other-window #'find-file)))
    (when file
      (xref-push-marker-stack)
      (funcall find-file-func (pimacs--expand-file-name file default-directory))
      (when line
        (goto-char (point-min))
        (forward-line (1- line)))
      (when column
        (forward-char (min column (- (line-end-position) (point))))))))

(defun pimacs--visit-file-at-point (other-window)
  (when-let* ((file (pimacs--file-at-point)))
    (pimacs--visit-file (list :file file) other-window)))

(defun pimacs--file-link-action (widget &optional event)
  (pimacs--visit-file
   (list :file (widget-value widget))
   (and event
        (memq 'meta (event-modifiers event)))))

(defun pimacs--insert-file-link (path root &optional suffix)
  (let* ((root (file-name-as-directory (expand-file-name root)))
         (path (pimacs--expand-file-name path root))
         (relative-path (file-relative-name path root))
         (display-path (if (string-prefix-p "../" relative-path)
                           path
                         relative-path)))
    (widget-create 'file-link
                   :button-prefix ""
                   :button-suffix (or suffix "")
                   :action #'pimacs--file-link-action
                   :tag (abbreviate-file-name display-path)
                   :value path)))

(defun pimacs--keyword-name (keyword)
  "Return the name of KEYWORD as a string without the leading colon."
  (substring (symbol-name keyword) 1))


(defun pimacs--seconds-elapsed-since (time)
  (time-to-seconds (time-subtract (current-time) time)))

(defun pimacs--timestamp-time (timestamp)
  (if (stringp timestamp)
      (condition-case nil
          (parse-iso8601-time-string timestamp)
        (error nil))
    timestamp))

(defun pimacs--parse-section-timestamp (timestamp)
  (cond
   ((numberp timestamp) (seconds-to-time (/ timestamp 1000.0)))
   ((stringp timestamp) (pimacs--timestamp-time timestamp))))

(defun pimacs--format-timestamp (timestamp)
  (when-let* ((time (pimacs--timestamp-time timestamp)))
    (condition-case nil
        (format-time-string "%d %b %Y, %R" time)
      (error nil))))

(defun pimacs--format-relative-time (timestamp)
  (when-let* ((time (pimacs--timestamp-time timestamp)))
    (condition-case nil
        (let ((seconds (max 0 (floor (pimacs--seconds-elapsed-since time)))))
          (if (< seconds 60)
              "just now"
            (concat
             (cond
              ((< seconds 3600) (format-seconds "%M" seconds))
              ((< seconds 86400) (format-seconds "%H" seconds))
              (t (format-seconds "%D" seconds)))
             " ago")))
      (error nil))))

(defun pimacs--format-duration (seconds &optional precision)
  (when (and (numberp seconds) (>= seconds 0))
    (if (< seconds 60)
        (format (format "%%.%dfs" (or precision 2)) seconds)
      (format-seconds "%x%dd %hh %mm %z%ss" (floor seconds)))))

(defun pimacs--hash-remove-if (pred table)
  "Remove entries from TABLE for which PRED return non-nil.

PRED is called with KEY VALUE."
  (maphash
   (lambda (k v)
     (when (funcall pred k v)
       (remhash k table)))
   table))

(defun pimacs--file-at-point ()
  (let* ((ffap-url-regexp nil)
         (ffap-alist (if (and (file-remote-p default-directory)
                              (file-name-absolute-p (ffap-string-at-point)))
                         (remove '("" . ffap-in-project) ffap-alist)
                       ffap-alist)))
    (when-let* ((file (ffap-file-at-point)))
      (setq file (pimacs--expand-file-name file default-directory))
      (when (file-exists-p file)
        file))))

(defun pimacs--plist-merge (&rest plists)
  (let (result)
    (dolist (plist plists result)
      (while plist
        (setq result (plist-put result (car plist) (cadr plist))
              plist (cddr plist))))))

(defun pimacs--alist-get-equal (key alist)
  "Return the value for KEY in ALIST, comparing keys with `equal'."
  (alist-get key alist nil nil #'equal))

(defun pimacs--sort-entries-by-key (entries)
  (sort entries (lambda (a b) (string< (car a) (car b)))))

(defun pimacs--completing-read (prompt collection &optional annotation-function)
  (completing-read prompt
                   (lambda (string pred action)
                     (if (eq action 'metadata)
                         (append '(metadata (display-sort-function . identity))
                                 (when annotation-function
                                   `((annotation-function . ,annotation-function))))
                       (complete-with-action action collection string pred)))
                   nil t))

(defun pimacs--read-option (options current prompt)
  (let* ((items (mapcar (lambda (opt)
                          (cons (cdr opt) (car opt)))
                        options))
         (current-keyword (when current
                            (intern (concat ":" current))))
         (default-display (when current-keyword
                            (cdr (assoc current-keyword options))))
         (selected-display (completing-read
                            (format "%s (current: %s): " prompt (or current "?"))
                            (lambda (string pred action)
                              (if (eq action 'metadata)
                                  '(metadata (display-sort-function . identity))
                                (complete-with-action action items string pred)))
                            nil t nil nil default-display)))
    (when selected-display
      (let ((selected-keyword (pimacs--alist-get-equal selected-display items)))
        (cons (pimacs--keyword-name selected-keyword)
              (cdr (assoc selected-keyword options)))))))

(defun pimacs--get-line-contents (buffer line)
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (forward-line (1- line))
        (buffer-substring-no-properties
         (point)
         (line-end-position))))))


(defun pimacs--render-markdown-default (operation &optional _state text)
  (pcase operation
    (:create nil)
    (:stream (list (list :append text)))
    (:final (list (list :append text)))
    (:destroy nil)))


(defun pimacs--render-content (filename content &optional mode)
  (pimacs--with-temp-buffer
    (when filename
      ;; Use a fake temp filename preserving extension only.
      (setq-local
       buffer-file-name
       (expand-file-name
        (concat "pimacs-fontify"
                (when-let* ((ext (file-name-extension filename t)))
                  ext))
        temporary-file-directory)))

    (insert content)

    (let ((inhibit-message t)
          (message-log-max nil))
      (ignore-errors
        (delay-mode-hooks
          (let ((enable-local-variables nil)
                (enable-local-eval nil))
            (if mode
                (funcall mode)
              (set-auto-mode))
            (font-lock-ensure)))))

    ;; Prevent save prompts
    (set-buffer-modified-p nil)

    ;; Preserve text properties
    (buffer-string)))

(defun pimacs--section-header (text)
  "Extract a short header from TEXT for use as section info."
  (when-let* ((header (car (split-string text "\n" t))))
    (truncate-string-to-width (string-trim header) 80 nil nil t)))

(defun pimacs--diff-overlay-to-text-properties ()
  (dolist (ov (overlays-in (point-min) (point-max)))
    (when (eq (overlay-get ov 'diff-mode) 'fine)
      (put-text-property
       (overlay-start ov)
       (overlay-end ov)
       'face
       (overlay-get ov 'face)))))

(defun pimacs--render-diff (diff)
  (pimacs--with-temp-buffer
    (insert diff)
    (ignore-errors
      (delay-mode-hooks
        (diff-mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (while (not (eobp))
          (diff-hunk-next)
          (diff-refine-hunk))
        (pimacs--diff-overlay-to-text-properties)))
    (goto-char (point-min))
    (when (re-search-forward "^--- .*\n\\+\\+\\+ .*\n" nil t)
      (delete-region (match-beginning 0) (match-end 0)))
    (set-buffer-modified-p nil)
    (buffer-string)))

(defun pimacs--diff-hunk-location ()
  (let ((target (line-beginning-position))
        (column (max 0 (- (point) (line-beginning-position) 1)))
        (hunk-regexp "^@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)\\(?:,[0-9]+\\)? @@"))
    (save-excursion
      (beginning-of-line)
      (unless (looking-at hunk-regexp)
        (re-search-backward hunk-regexp nil t))
      (when (looking-at hunk-regexp)
        (let ((line (string-to-number (match-string 2))))
          (forward-line)
          (while (< (point) target)
            (unless (looking-at "^-")
              (setq line (1+ line)))
            (forward-line))
          (list :line line :column column))))))

(defun pimacs--plist-get (list &rest args)
  (cl-reduce
   (lambda (object key)
     (when object
       (pimacs--json-get object key)))
   args
   :initial-value list))

(provide 'pimacs-utils)
;;; pimacs-utils.el ends here
