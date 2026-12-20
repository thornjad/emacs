;;; aero-flyspell-lazy.el --- Keep flyspell from blocking edits -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2026 Jade Michael Thornton
;; Copyright (c) 2012-2015 Roland Walker
;;
;;; Commentary:
;;
;; Flyspell checks words as you type and as point moves, which can stall
;; editing. This swaps those per-command checks for idle timers: recent edits are
;; checked after `aero-flyspell-lazy-idle' seconds of idle time and the visible
;; window after `aero-flyspell-lazy-window-idle'. Rewritten from flyspell-lazy
;; (https://github.com/rolandwalker/flyspell-lazy), keeping the idle timers and
;; the quick recheck after fixing a misspelling.
;;
;; Add `aero-flyspell-lazy-setup' to `flyspell-mode-hook'. Flyspell is turned off
;; in special buffers, whose names start with a space or an asterisk.
;;
;; This file derives from flyspell-lazy and keeps its license:
;;
;; Simplified BSD License
;;
;; Redistribution and use in source and binary forms, with or
;; without modification, are permitted provided that the following
;; conditions are met:
;;
;;   1. Redistributions of source code must retain the above
;;      copyright notice, this list of conditions and the following
;;      disclaimer.
;;
;;   2. Redistributions in binary form must reproduce the above
;;      copyright notice, this list of conditions and the following
;;      disclaimer in the documentation and/or other materials
;;      provided with the distribution.
;;
;; This software is provided by Roland Walker "AS IS" and any express
;; or implied warranties, including, but not limited to, the implied
;; warranties of merchantability and fitness for a particular
;; purpose are disclaimed.  In no event shall Roland Walker or
;; contributors be liable for any direct, indirect, incidental,
;; special, exemplary, or consequential damages (including, but not
;; limited to, procurement of substitute goods or services; loss of
;; use, data, or profits; or business interruption) however caused
;; and on any theory of liability, whether in contract, strict
;; liability, or tort (including negligence or otherwise) arising in
;; any way out of the use of this software, even if advised of the
;; possibility of such damage.
;;
;; The views and conclusions contained in the software and
;; documentation are those of the authors and should not be
;; interpreted as representing official policies, either expressed
;; or implied, of Roland Walker.
;;
;;; Code:

(require 'seq)

(declare-function flyspell-post-command-hook "flyspell")
(declare-function flyspell-pre-command-hook "flyspell")
(declare-function flyspell-auto-correct-previous-hook "flyspell")
(declare-function flyspell-region "flyspell")
(defvar flyspell-changes)
(defvar flyspell-large-region)
(defvar flyspell-issue-message-flag)
(defvar flyspell-mode)

(defgroup aero-flyspell-lazy nil
  "Keep flyspell from blocking edits."
  :group 'flyspell)

(defcustom aero-flyspell-lazy-idle 3
  "Seconds of idle time before checking recent edits."
  :type 'number)

(defcustom aero-flyspell-lazy-window-idle 30
  "Seconds of idle time before checking the whole visible window."
  :type 'number)

(defcustom aero-flyspell-lazy-min-word-length 3
  "Edits are ignored until they touch a word at least this long."
  :type 'integer)

(defvar aero-flyspell-lazy--timer nil
  "Idle timer that checks recent edits.")

(defvar aero-flyspell-lazy--window-timer nil
  "Idle timer that checks the visible window.")

(defconst aero-flyspell-lazy--delimiters '(?\n ?\r ?\f ?\t ?\s ?, ?: ?\; ?! ?. ?? ?\" ?\( ?\) ?/)
  "Characters that end a word.")

(defun aero-flyspell-lazy--hurry (seconds)
  "Check recent edits after SECONDS of idle time instead of the usual delay."
  (when (timerp aero-flyspell-lazy--timer)
    (timer-set-idle-time aero-flyspell-lazy--timer seconds t)))

(defun aero-flyspell-lazy--after-change (&rest _)
  "Recheck quickly when finishing a word near a flagged misspelling."
  (when (and (characterp last-command-event)
             (memq last-command-event aero-flyspell-lazy--delimiters)
             (seq-some (lambda (ov) (overlay-get ov 'flyspell-overlay))
                       (overlays-in (max (point-min) (- (point) 50)) (point))))
    (aero-flyspell-lazy--hurry 0.3)))

(defun aero-flyspell-lazy--spans ()
  "Return the spans to check: pending edits and point, merged and widened to words."
  (let (spans merged)
    (dolist (change (cons (cons (point) (point)) flyspell-changes))
      (when (and (car change) (cdr change))
        (push (cons (max (point-min) (min (car change) (cdr change)))
                    (min (point-max) (max (car change) (cdr change))))
              spans)))
    (dolist (span (sort spans (lambda (a b) (< (car a) (car b)))))
      (if (and merged (<= (car span) (+ (cdar merged) 40)))
          (setcdr (car merged) (max (cdar merged) (cdr span)))
        (push (cons (car span) (cdr span)) merged)))
    (let ((word (format "[[:alpha:]]\\{%d,\\}" aero-flyspell-lazy-min-word-length))
          result)
      (dolist (span (nreverse merged))
        (let ((beg (save-excursion (goto-char (car span))
                                   (skip-chars-backward "^ \t\n" (max (point-min) (- (car span) 40)))
                                   (point)))
              (end (save-excursion (goto-char (cdr span))
                                   (skip-chars-forward "^ \t\n" (min (point-max) (+ (cdr span) 40)))
                                   (point))))
          (when (string-match-p word (buffer-substring-no-properties beg end))
            (push (cons beg end) result))))
      (nreverse result))))

(defun aero-flyspell-lazy--region (beg end)
  "Run flyspell over BEG to END quietly, giving up after a second."
  (let ((flyspell-issue-message-flag nil))
    (with-timeout (1 (message "Spellcheck interrupted"))
      (flyspell-region beg end))))

(defun aero-flyspell-lazy--check-pending ()
  "Check the edits flyspell recorded since the last check."
  (when (timerp aero-flyspell-lazy--timer)
    (timer-set-idle-time aero-flyspell-lazy--timer aero-flyspell-lazy-idle t))
  (when (and flyspell-mode flyspell-changes (not (input-pending-p)))
    (with-local-quit
      (let ((spans (aero-flyspell-lazy--spans)))
        (setq flyspell-changes nil)
        (while (and spans (not (input-pending-p)))
          (let ((span (pop spans)))
            (aero-flyspell-lazy--region (car span) (cdr span))))
        (setq flyspell-changes spans)))))

(defun aero-flyspell-lazy--check-window ()
  "Check the visible part of the selected window."
  (when (and flyspell-mode (not (input-pending-p)))
    (with-local-quit
      (save-excursion
        (let ((beg (progn (goto-char (window-start))
                          (skip-chars-backward "^ \t\n" (max (point-min) (- (point) 50)))
                          (point)))
              (end (progn (goto-char (min (point-max) (+ (window-end) (window-width))))
                          (skip-chars-forward "^ \t\n" (min (point-max) (+ (point) 50)))
                          (point))))
          (aero-flyspell-lazy--region beg end))))))

;;;###autoload
(defun aero-flyspell-lazy-setup ()
  "Swap flyspell's per-command checks for idle timers in this buffer.
Meant for `flyspell-mode-hook'."
  (cond
   ((not flyspell-mode)
    (remove-hook 'after-change-functions #'aero-flyspell-lazy--after-change t))
   ((string-match-p "\\`[ *]" (buffer-name))
    (flyspell-mode -1))
   (t
    (setq-local flyspell-large-region 1)
    (remove-hook 'post-command-hook #'flyspell-post-command-hook t)
    (remove-hook 'pre-command-hook #'flyspell-pre-command-hook t)
    (remove-hook 'pre-command-hook #'flyspell-auto-correct-previous-hook t)
    (add-hook 'after-change-functions #'aero-flyspell-lazy--after-change nil t)
    (unless (memq aero-flyspell-lazy--timer timer-idle-list)
      (setq aero-flyspell-lazy--timer
            (run-with-idle-timer aero-flyspell-lazy-idle t #'aero-flyspell-lazy--check-pending)))
    (unless (memq aero-flyspell-lazy--window-timer timer-idle-list)
      (setq aero-flyspell-lazy--window-timer
            (run-with-idle-timer aero-flyspell-lazy-window-idle t #'aero-flyspell-lazy--check-window))))))

(provide 'aero-flyspell-lazy)

;;; aero-flyspell-lazy.el ends here
