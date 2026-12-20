;;; aero-org-priorities.el --- Show Org priorities as custom strings -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2026 Jade Michael Thornton
;; Copyright (C) 2018 Harry Bournis
;;
;;; Commentary:
;;
;; Display each priority cookie such as [#A] as a string from
;; `aero-org-priorities-list', in Org buffers and in the agenda. Only the display
;; changes, never the file. Rewritten from org-fancy-priorities
;; (https://github.com/harrybournis/org-fancy-priorities), keeping the one
;; string per priority list.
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

(require 'org)

(defcustom aero-org-priorities-list '("!!↑↑" "!↑" "!↓" "↑" "·" "↓" "_")
  "Strings shown for priorities, highest first.
Priorities past the end of the list show as themselves."
  :type '(repeat string)
  :group 'org-appearance)

(defconst aero-org-priorities--regexp "\\[#\\([A-Z0-9]\\)\\]"
  "Match a priority cookie, with the priority character in group 1.")

(defun aero-org-priorities--string (priority)
  "Return the string to show for the PRIORITY character string."
  (let ((index (- (string-to-char priority) org-highest-priority)))
    (or (and (>= index 0) (nth index aero-org-priorities-list))
        (format "[#%s]" priority))))

(defconst aero-org-priorities--keywords
  `((,aero-org-priorities--regexp
     (0 (progn (put-text-property (match-beginning 0) (match-end 0) 'display
                                  (aero-org-priorities--string (match-string 1)))
               nil))))
  "Font-lock keywords that replace priority cookies.")

(defun aero-org-priorities--agenda ()
  "Replace the priority cookies in the agenda buffer."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward aero-org-priorities--regexp nil t)
      (let ((ov (make-overlay (match-beginning 0) (match-end 0))))
        (overlay-put ov 'display (aero-org-priorities--string (match-string 1)))
        (overlay-put ov 'evaporate t)))))

(define-minor-mode aero-org-priorities-mode
  "Show Org priorities as the strings in `aero-org-priorities-list'."
  :lighter nil
  (cond
   (aero-org-priorities-mode
    (add-hook 'org-agenda-finalize-hook #'aero-org-priorities--agenda)
    (font-lock-add-keywords nil aero-org-priorities--keywords))
   (t
    (remove-hook 'org-agenda-finalize-hook #'aero-org-priorities--agenda)
    (font-lock-remove-keywords nil aero-org-priorities--keywords)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward aero-org-priorities--regexp nil t)
        (remove-text-properties (match-beginning 0) (match-end 0) '(display nil))))))
  (font-lock-flush))

(provide 'aero-org-priorities)

;;; aero-org-priorities.el ends here
