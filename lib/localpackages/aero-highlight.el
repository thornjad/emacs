;;; aero-highlight.el --- Highlight the symbol at point and matches of the selection -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2026 Jade Michael Thornton
;; Copyright (c) 2014-2017 Felix Geller
;; Copyright (C) 2023 Isaac Ballone
;;
;;; Commentary:
;;
;; Two highlights in one global mode:
;;
;; - after a short idle delay, other occurrences of the symbol at point in
;;   programming buffers. Rewritten from highlight-thing
;;   (https://github.com/fgeller/highlight-thing).
;; - other occurrences of the active region's text in every visible window,
;;   with a minimum length. Rewritten from selection-highlight-mode
;;   (https://github.com/balloneij/selection-highlight-mode).
;;
;; Both draw with plain overlays, so hi-lock is not involved. Large buffers only
;; highlight the lines around point. While a region is active only the
;; selection highlight is shown.
;;
;; This file is free software: you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.
;;
;; This file is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
;; more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this file. If not, see <https://www.gnu.org/licenses/>.
;;
;;; Code:

(require 'thingatpt)

(defgroup aero-highlight nil
  "Highlight occurrences of the symbol at point and of the selection."
  :group 'convenience)

(defcustom aero-highlight-delay 0.5
  "Seconds of idle time before highlighting the symbol at point."
  :type 'number)

(defcustom aero-highlight-large-buffer 5000
  "Buffers larger than this many characters only highlight near point."
  :type 'integer)

(defcustom aero-highlight-context-lines 70
  "Lines above and below point searched in a large buffer."
  :type 'integer)

(defcustom aero-highlight-selection-min-length 3
  "Shortest selection, in characters, whose matches are highlighted."
  :type 'natnum)

(defface aero-highlight-thing
  '((t :inherit hi-yellow))
  "Face for other occurrences of the symbol at point.")

(defface aero-highlight-selection
  '((t :inherit region))
  "Face for other occurrences of the selected text.")

(defvar aero-highlight--timer nil
  "Idle timer that highlights the symbol at point.")

(defvar aero-highlight--thing-overlays nil
  "Overlays currently highlighting the symbol at point.")

(defvar aero-highlight--selection-key nil
  "Buffer, start and text of the selection last highlighted.")

(defvar aero-highlight--selection nil
  "Text of the selection whose matches are highlighted, or nil.")

(declare-function evil-visual-state-p "evil-states")

(defun aero-highlight--overlay (beg end face &optional window)
  "Return an overlay from BEG to END showing FACE, restricted to WINDOW."
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'face face)
    (overlay-put ov 'evaporate t)
    (when window (overlay-put ov 'window window))
    ov))

;;;; Symbol at point

(defun aero-highlight--clear-thing ()
  "Remove the symbol-at-point highlights."
  (mapc #'delete-overlay aero-highlight--thing-overlays)
  (setq aero-highlight--thing-overlays nil))

(defun aero-highlight--thing ()
  "Highlight other occurrences of the symbol at point."
  (aero-highlight--clear-thing)
  (when (and (derived-mode-p 'prog-mode) (not (minibufferp)) (not (use-region-p)))
    (when-let* ((name (thing-at-point 'symbol t))
                ((not (string-empty-p name))))
      (let* ((regexp (concat "\\_<" (regexp-quote name) "\\_>"))
             (large (> (buffer-size) aero-highlight-large-buffer))
             (beg (if large
                      (save-excursion (forward-line (- aero-highlight-context-lines)) (point))
                    (point-min)))
             (end (if large
                      (save-excursion (forward-line aero-highlight-context-lines) (point))
                    (point-max))))
        (save-excursion
          (goto-char beg)
          (while (re-search-forward regexp end t)
            (push (aero-highlight--overlay (match-beginning 0) (match-end 0) 'aero-highlight-thing)
                  aero-highlight--thing-overlays)))))))

;;;; Selection

(defun aero-highlight--selection-text ()
  "Return the active selection if it is long enough to highlight."
  (when (region-active-p)
    (let* ((beg (region-beginning))
           (end (min (point-max)
                     (+ (region-end) (if (and (fboundp 'evil-visual-state-p) (evil-visual-state-p)) 1 0)))))
      (when (>= (- end beg) aero-highlight-selection-min-length)
        (buffer-substring-no-properties beg end)))))

(defun aero-highlight--clear-window (window)
  "Remove the selection highlights shown in WINDOW."
  (mapc #'delete-overlay (window-parameter window 'aero-highlight))
  (set-window-parameter window 'aero-highlight nil))

(defun aero-highlight--highlight-window (window text origin)
  "Highlight matches of TEXT in the visible part of WINDOW.
ORIGIN is the buffer holding the selection, whose own copy of TEXT is skipped."
  (aero-highlight--clear-window window)
  (with-current-buffer (window-buffer window)
    (let ((case-fold-search nil)
          (skip (and (eq (current-buffer) origin) (region-active-p) (region-beginning)))
          (end (window-end window t))
          overlays)
      (save-excursion
        (goto-char (window-start window))
        (while (search-forward text end t)
          (unless (eql (match-beginning 0) skip)
            (push (aero-highlight--overlay (match-beginning 0) (match-end 0)
                                           'aero-highlight-selection window)
                  overlays))))
      (set-window-parameter window 'aero-highlight overlays))))

(defun aero-highlight--clear-selection ()
  "Remove the selection highlights from every window."
  (dolist (window (window-list-1 nil 'nomini t))
    (aero-highlight--clear-window window))
  (setq aero-highlight--selection nil
        aero-highlight--selection-key nil))

(defun aero-highlight--post-command ()
  "Highlight, or stop highlighting, matches of the selection."
  (let* ((text (aero-highlight--selection-text))
         (key (and text (list (current-buffer) (region-beginning) text))))
    (unless (equal key aero-highlight--selection-key)
      (aero-highlight--clear-selection)
      (when text
        (setq aero-highlight--selection text
              aero-highlight--selection-key key)
        (dolist (window (window-list-1 nil 'nomini t))
          (aero-highlight--highlight-window window text (current-buffer)))))))

(defun aero-highlight--scroll (window _start)
  "Refresh the selection highlights of WINDOW after it scrolls."
  (when aero-highlight--selection
    (aero-highlight--highlight-window window aero-highlight--selection (current-buffer))))

;;;###autoload
(define-minor-mode aero-highlight-mode
  "Highlight the symbol at point and matches of the selection, in all buffers."
  :global t
  (cond
   (aero-highlight-mode
    (unless (timerp aero-highlight--timer)
      (setq aero-highlight--timer
            (run-with-idle-timer aero-highlight-delay t #'aero-highlight--thing)))
    (add-hook 'post-command-hook #'aero-highlight--post-command)
    (add-hook 'window-scroll-functions #'aero-highlight--scroll))
   (t
    (when (timerp aero-highlight--timer) (cancel-timer aero-highlight--timer))
    (setq aero-highlight--timer nil)
    (remove-hook 'post-command-hook #'aero-highlight--post-command)
    (remove-hook 'window-scroll-functions #'aero-highlight--scroll)
    (aero-highlight--clear-thing)
    (aero-highlight--clear-selection))))

(provide 'aero-highlight)

;;; aero-highlight.el ends here
