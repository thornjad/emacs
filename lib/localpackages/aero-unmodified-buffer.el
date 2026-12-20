;;; aero-unmodified-buffer.el --- Mark buffers unmodified when they match their file -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2026 Jade Michael Thornton
;; Copyright (C) 2020 Arthur Colombini Gusmao
;;
;;; Commentary:
;;
;; Visit a file, change something, then undo the change: the buffer still thinks
;; it is modified. This mode compares the buffer to its file shortly after each
;; change and clears the modified flag when they are identical. Rewritten from
;; unmodified-buffer (https://github.com/arthurcgusmao/unmodified-buffer). It
;; reads the file into a temporary buffer rather than shelling out to diff, so it
;; works with any coding system and needs no external program.
;;
;; Remote files and files over `aero-unmodified-buffer-size-limit' are skipped.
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

(defcustom aero-unmodified-buffer-size-limit 50000
  "Largest file, in bytes, that is compared to its buffer."
  :type 'integer
  :group 'convenience)

(defcustom aero-unmodified-buffer-delay 0.5
  "Seconds to wait after a change before comparing the buffer to its file."
  :type 'number
  :group 'convenience)

(defvar-local aero-unmodified-buffer--timer nil
  "Pending comparison timer for the current buffer.")

(defun aero-unmodified-buffer--same-as-file-p ()
  "Return non-nil if the current buffer's contents equal its file on disk."
  (let ((buffer (current-buffer))
        (file buffer-file-name)
        (coding buffer-file-coding-system)
        (scratch (generate-new-buffer " *aero-unmodified*" t)))
    (unwind-protect
        (progn
          (with-current-buffer scratch
            (let ((coding-system-for-read coding))
              (insert-file-contents file)))
          (save-restriction
            (widen)
            (zerop (compare-buffer-substrings
                    buffer (point-min) (point-max)
                    scratch (with-current-buffer scratch (point-min))
                    (with-current-buffer scratch (point-max))))))
      (kill-buffer scratch))))

(defun aero-unmodified-buffer--check (buffer)
  "Clear the modified flag of BUFFER if it matches its file."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq aero-unmodified-buffer--timer nil)
      (when-let* (((buffer-modified-p))
                  (file buffer-file-name)
                  ((not (file-remote-p file)))
                  (size (file-attribute-size (file-attributes file)))
                  ((<= size aero-unmodified-buffer-size-limit))
                  ((aero-unmodified-buffer--same-as-file-p)))
        (set-buffer-modified-p nil)))))

(defun aero-unmodified-buffer--cancel ()
  "Cancel the pending comparison in the current buffer."
  (when (timerp aero-unmodified-buffer--timer)
    (cancel-timer aero-unmodified-buffer--timer)
    (setq aero-unmodified-buffer--timer nil)))

(defun aero-unmodified-buffer--schedule (&rest _)
  "Schedule a comparison of the current buffer to its file."
  (aero-unmodified-buffer--cancel)
  (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
    (setq aero-unmodified-buffer--timer
          (run-at-time aero-unmodified-buffer-delay nil
                       #'aero-unmodified-buffer--check (current-buffer)))))

(define-minor-mode aero-unmodified-buffer-mode
  "Mark the buffer unmodified when it matches the file it visits."
  :lighter nil
  (if aero-unmodified-buffer-mode
      (progn
        (add-hook 'after-change-functions #'aero-unmodified-buffer--schedule nil t)
        (add-hook 'after-save-hook #'aero-unmodified-buffer--cancel nil t))
    (aero-unmodified-buffer--cancel)
    (remove-hook 'after-change-functions #'aero-unmodified-buffer--schedule t)
    (remove-hook 'after-save-hook #'aero-unmodified-buffer--cancel t)))

(provide 'aero-unmodified-buffer)

;;; aero-unmodified-buffer.el ends here
