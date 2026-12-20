;;; aero-winum.el --- Select windows by number -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2026 Jade Michael Thornton
;; Copyright (c) 2006-2015 Nikolaj Schumacher
;; Copyright (c) 2016 Thomas Chauvot de Beauchêne
;;
;;; Commentary:
;;
;; Number the windows of the selected frame in their natural order (upper left
;; first) and select one by number. Rewritten from winum
;; (https://github.com/deb0ch/winum), itself an extension of Nikolaj
;; Schumacher's window-numbering.el, keeping only what I use: selection by
;; number in the selected frame. No mode-line number, minibuffer numbering or
;; cross-frame scope.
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

(require 'seq)

(defcustom aero-winum-ignored-buffers '(" *which-key*")
  "Names of buffers whose windows are not numbered."
  :type '(repeat string)
  :group 'convenience)

(defun aero-winum-windows ()
  "Return the numbered windows of the selected frame, in order."
  (seq-remove (lambda (win) (member (buffer-name (window-buffer win)) aero-winum-ignored-buffers))
              (window-list nil 'nomini (frame-first-window))))

(defun aero-winum-select (n)
  "Select window number N of the selected frame, counting from 1."
  (interactive "nWindow number: ")
  (if-let* ((win (nth (1- n) (aero-winum-windows))))
      (select-window win)
    (user-error "No window numbered %d" n)))

(dotimes (i 9)
  (let ((n (1+ i)))
    (defalias (intern (format "aero-winum-select-%d" n))
      (lambda () (interactive) (aero-winum-select n))
      (format "Select window number %d of the selected frame." n))))

(provide 'aero-winum)

;;; aero-winum.el ends here
