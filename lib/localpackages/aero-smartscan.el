;;; aero-smartscan.el --- Jump between occurrences of the word at point -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2026 Jade Michael Thornton
;; Copyright (C) 2011-2016 Mickey Petersen
;;
;;; Commentary:
;;
;; Jump to the next or previous occurrence of the word at point with M-n and
;; M-p, skipping strings and comments when starting in code. Rewritten from
;; smart-scan (https://github.com/mickeynp/smart-scan), keeping only the
;; jumping: no symbol replace, extended syntax or selector option.
;;
;; Underscores count as word characters (and hyphens in Lisp modes), so a whole
;; identifier is one word whether or not `subword-mode' is on.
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

(defmacro aero-smartscan--with-syntax (&rest body)
  "Run BODY with underscore (and Lisp hyphen) as word constituents."
  (declare (indent 0))
  `(with-syntax-table (make-syntax-table (syntax-table))
     (modify-syntax-entry ?_ "w")
     (when (derived-mode-p 'lisp-data-mode 'scheme-mode 'clojure-mode)
       (modify-syntax-entry ?- "w"))
     ,@body))

(defun aero-smartscan--bounds ()
  "Return the bounds of the word at point, or nil."
  (aero-smartscan--with-syntax
    (save-excursion
      (let ((beg (progn (skip-syntax-backward "w") (point)))
            (end (progn (skip-syntax-forward "w") (point))))
        (when (< beg end) (cons beg end))))))

(defun aero-smartscan--go (direction)
  "Jump to the next occurrence of the word at point in DIRECTION.
DIRECTION is `forward' or `backward'."
  (let* ((bounds (or (aero-smartscan--bounds) (user-error "No word at point")))
         (name (buffer-substring-no-properties (car bounds) (cdr bounds)))
         (regexp (concat "\\<" (regexp-quote name) "\\>"))
         (origin (point))
         (in-code (not (nth 8 (syntax-ppss))))
         (search (if (eq direction 'forward) #'re-search-forward #'re-search-backward)))
    (unless (memq last-command '(aero-smartscan-forward aero-smartscan-backward))
      (push-mark nil t))
    (goto-char (if (eq direction 'forward) (cdr bounds) (car bounds)))
    (aero-smartscan--with-syntax
      (unless (catch 'found
                (while (funcall search regexp nil t)
                  (unless (and in-code (nth 8 (syntax-ppss)))
                    (throw 'found t))))
        (goto-char origin)
        (message "No other \"%s\"" name)))))

(defun aero-smartscan-forward ()
  "Jump to the next occurrence of the word at point."
  (interactive)
  (aero-smartscan--go 'forward))

(defun aero-smartscan-backward ()
  "Jump to the previous occurrence of the word at point."
  (interactive)
  (aero-smartscan--go 'backward))

(define-minor-mode aero-smartscan-mode
  "Jump between occurrences of the word at point with M-n and M-p."
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "M-n") #'aero-smartscan-forward)
            (define-key map (kbd "M-p") #'aero-smartscan-backward)
            map))

(provide 'aero-smartscan)

;;; aero-smartscan.el ends here
