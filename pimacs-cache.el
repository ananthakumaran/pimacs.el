;;; pimacs-cache.el --- Prompt cache notices -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Anantha Kumaran.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Detect prompt cache misses and render cache warming notices from Pi usage data.

;;; Code:

(require 'cl-lib)
(require 'pimacs-core)
(require 'pimacs-section)
(require 'pimacs-ui)
(require 'pimacs-utils)

(defcustom pimacs-show-cache-miss-warnings t
  "Whether to show a chat warning after a significant prompt cache miss.
Like Pi's TUI, warn when at least 20,000 prompt tokens were re-billed
or the estimated extra cost is at least $0.10."
  :type 'boolean
  :group 'pimacs)

(defcustom pimacs-show-cache-warming-notices nil
  "Whether to show the cost of cache warming requests in chat.
Consecutive cache warms with the same note are shown as a single total."
  :type 'boolean
  :group 'pimacs)

(cl-defstruct pimacs-cache-warm-notice
  cost note)

(pimacs--def-permanent-buffer-local pimacs--cache-previous-request nil)

(cl-defstruct pimacs-cache-request
  prompt-tokens model timestamp reported-cache)

(defun pimacs--cache-reset ()
  (setq pimacs--cache-previous-request nil))

(defun pimacs--cache-prompt-tokens (usage)
  (+ (or (pimacs--json-get usage :input) 0)
     (or (pimacs--json-get usage :cacheRead) 0)
     (or (pimacs--json-get usage :cacheWrite) 0)))

(defun pimacs--cache-timestamp-ms (record)
  (let ((timestamp (pimacs--json-get record :timestamp)))
    (if (numberp timestamp)
        (round timestamp)
      (when-let* ((time (pimacs--parse-section-timestamp timestamp)))
        (round (* 1000 (float-time time)))))))

;; JavaScript's toFixed rounds exact midpoints up, not to even.
(defun pimacs--cache-format-fixed (number decimals)
  (let ((scaled (* number (expt 2 (1+ decimals)))))
    (when (and (= scaled (floor scaled)) (cl-oddp (floor scaled)))
      (setq number (+ number (expt 10.0 (- (1+ decimals)))))))
  (format (format "%%.%df" decimals) number))

(defun pimacs--cache-format-warm-notice (notice)
  (let* ((note (pimacs-cache-warm-notice-note notice))
         (cost (pimacs--cache-format-fixed (pimacs-cache-warm-notice-cost notice) 6)))
    (format "Cache warmed%s: $%s"
            (if (and note (not (equal note ""))) (format " (%s)" note) "")
            (replace-regexp-in-string "\\(\\.[0-9]\\{3\\}[0-9]*?\\)0+\\'" "\\1" cost))))

(defun pimacs--insert-cache-warming-text (notice)
  (pimacs-ui--insert-output
   (propertize (pimacs--cache-format-warm-notice notice) 'face 'pimacs-notify-info-face)))

(defun pimacs--merge-cache-warming-notice (notice)
  (let* ((position (pimacs-section--insertion-position pimacs-section--root-section))
         (previous (when (> position (point-min))
                     (get-text-property (1- position) 'pimacs-section)))
         (info (and previous (pimacs-section-info previous))))
    (when (and (pimacs-cache-warm-notice-p info)
               (equal (pimacs-cache-warm-notice-note info) (pimacs-cache-warm-notice-note notice)))
      (cl-incf (pimacs-cache-warm-notice-cost info) (pimacs-cache-warm-notice-cost notice))
      (pimacs-section--replace-section-body previous
        (pimacs--insert-cache-warming-text info)))))

(defun pimacs--cache-warming-notice-for-entry (entry)
  (when (and pimacs-show-cache-warming-notices
             (equal (plist-get entry :type) "usage")
             (equal (plist-get entry :kind) "cache_warm"))
    (let ((cost (pimacs--plist-get entry :usage :cost :total)))
      (when (numberp cost)
        (make-pimacs-cache-warm-notice :cost cost :note (pimacs--json-get entry :note))))))

(defun pimacs--cache-insert-warming-notice (notice)
  (unless (pimacs--merge-cache-warming-notice notice)
    (pimacs-section--create-section 'notify pimacs-section--root-section
      :info notice
      (pimacs--insert-cache-warming-text notice))))

(defun pimacs--cache-merge-warming-boundary (boundary)
  (when (and pimacs-show-cache-warming-notices boundary)
    (let ((notice (pimacs-section-info boundary)))
      (when (and (pimacs-cache-warm-notice-p notice)
                 (pimacs--merge-cache-warming-notice notice))
        (pimacs-section--delete-section boundary)))))

(defun pimacs--cache-format-tokens (count)
  (cond
   ((< count 1000) (number-to-string count))
   ((< count 10000) (concat (pimacs--cache-format-fixed (/ count 1000.0) 1) "k"))
   ((< count 1000000) (format "%dk" (/ (+ count 500) 1000)))
   ((< count 10000000) (concat (pimacs--cache-format-fixed (/ count 1000000.0) 1) "M"))
   (t (format "%dM" (/ (+ count 500000) 1000000)))))

(defun pimacs--cache-read-rate (message cost reads state)
  (if (> reads 0)
      (let ((read-cost (pimacs--json-get cost :cacheRead)))
        (when (numberp read-cost)
          (/ (float read-cost) reads)))
    (let* ((model (pimacs--json-get state :model))
           (rate (pimacs--plist-get model :cost :cacheRead)))
      (when (and (numberp rate)
                 (equal (plist-get model :provider) (plist-get message :provider))
                 (equal (plist-get model :id) (plist-get message :model)))
        (/ rate 1000000.0)))))

(defun pimacs--cache-miss-warning (previous request message state)
  (let* ((usage (plist-get message :usage))
         (reads (or (pimacs--json-get usage :cacheRead) 0))
         (prompt (pimacs-cache-request-prompt-tokens request))
         (missed (- (min (pimacs-cache-request-prompt-tokens previous) prompt) reads)))
    (when (> missed 1024)
      (let* ((cost (pimacs--json-get usage :cost))
             (paid-cost (+ (or (pimacs--json-get cost :input) 0)
                           (or (pimacs--json-get cost :cacheWrite) 0)))
             (read-rate (pimacs--cache-read-rate message cost reads state))
             (extra (when (and cost read-rate)
                      (* missed (max 0 (- (/ (float paid-cost) (- prompt reads)) read-rate))))))
        (when (or (>= missed 20000) (and extra (>= extra 0.10)))
          (let* ((now (pimacs-cache-request-timestamp request))
                 (then (pimacs-cache-request-timestamp previous))
                 (idle-ms (if (and now then) (- now then) 0))
                 (label (cond
                         ((not (equal (pimacs-cache-request-model previous)
                                      (pimacs-cache-request-model request)))
                          "Cache miss after model switch")
                         ((>= idle-ms 300000)
                          (format "Cache miss after %dm idle" (/ (+ idle-ms 30000) 60000)))
                         (t "Cache miss"))))
            (concat (format "%s: %s tokens re-billed" label (pimacs--cache-format-tokens missed))
                    (when (and extra (>= extra 0.01))
                      (format " (~$%s)" (pimacs--cache-format-fixed extra 2))))))))))

(defun pimacs--cache-track-message (message &optional state)
  (let* ((usage (pimacs--json-get message :usage))
         (prompt (pimacs--cache-prompt-tokens usage)))
    (when (> prompt 0)
      (let* ((previous pimacs--cache-previous-request)
             (reported (or (and previous (pimacs-cache-request-reported-cache previous))
                           (> (+ (or (pimacs--json-get usage :cacheRead) 0)
                                 (or (pimacs--json-get usage :cacheWrite) 0))
                              0)))
             (request (make-pimacs-cache-request
                       :prompt-tokens prompt
                       :model (cons (plist-get message :provider)
                                    (or (pimacs--json-get message :responseModel)
                                        (plist-get message :model)))
                       :timestamp (pimacs--cache-timestamp-ms message)
                       :reported-cache reported)))
        (setq pimacs--cache-previous-request request)
        (when (and pimacs-show-cache-miss-warnings previous reported
                   (not (member (plist-get message :stopReason) '("error" "aborted"))))
          (pimacs--cache-miss-warning previous request message state))))))

(defun pimacs--cache-track-entry (entry &optional state)
  (pcase (plist-get entry :type)
    ((or "compaction" "branch_summary")
     (pimacs--cache-reset))
    ("usage"
     (when (equal (plist-get entry :kind) "cache_warm")
       (let ((prompt (pimacs--cache-prompt-tokens (pimacs--json-get entry :usage))))
         (when (> prompt 0)
           (setq pimacs--cache-previous-request
                 (make-pimacs-cache-request
                  :prompt-tokens prompt
                  :model (cons (plist-get entry :provider) (plist-get entry :model))
                  :timestamp (pimacs--cache-timestamp-ms entry)
                  :reported-cache t)))))
     nil)
    ("message"
     (let ((message (plist-get entry :message)))
       (when (equal (pimacs--message-role message) "assistant")
         (pimacs--cache-track-message message state))))))

(defun pimacs--cache-replay-entries (entries omitted state)
  (let ((warnings (make-hash-table :test 'eq)))
    (pimacs--cache-reset)
    (cl-loop for entry in entries
             for index from (- omitted)
             for warning = (pimacs--cache-track-entry entry state)
             when (and (>= index 0) warning)
             do (puthash entry warning warnings))
    warnings))

(provide 'pimacs-cache)
;;; pimacs-cache.el ends here
