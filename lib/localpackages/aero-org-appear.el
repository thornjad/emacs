;;; aero-org-appear.el --- Reveal Org emphasis markers while point is on them -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2026 Jade Michael Thornton
;; org-fragtog Copyright (C) 2020 Benjamin Levy - MIT/X11 License
;; org-appear Copyright (C) 2021 Alice Istleyeva - MIT License
;;
;;; Commentary:
;;
;; With `org-hide-emphasis-markers' on, show the markers of a bold, italic,
;; underline, strike-through, verbatim or code element while point is inside it,
;; and hide them again when point leaves. Rewritten from org-appear
;; (https://github.com/awth13/org-appear), keeping only emphasis markers:
;; no links, entities, sub/superscripts, keywords, LaTeX, delay or manual
;; triggers.
;;
;; Portions of this file derive from org-appear and org-fragtog, which are
;; used under the MIT license:
;;
;; org-fragtog Copyright (C) 2020 Benjamin Levy - MIT/X11 License
;; org-appear Copyright (C) 2021 Alice Istleyeva - MIT License
;;
;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.
;;
;;; Code:

(require 'org)
(require 'org-element)

(defconst aero-org-appear--types
  '(bold italic underline strike-through verbatim code)
  "Org element types whose markers are revealed.")

(defvar-local aero-org-appear--prev nil
  "Start of the element whose markers are currently revealed.")

(defun aero-org-appear--bounds ()
  "Return (BEG . END) of the emphasis element at point, or nil."
  (let ((elem (org-element-context)))
    (when (memq (org-element-type elem) aero-org-appear--types)
      (cons (org-element-property :begin elem)
            (- (org-element-property :end elem) (org-element-property :post-blank elem))))))

(defun aero-org-appear--show (bounds)
  "Make the markers at the ends of BOUNDS visible."
  (let ((beg (car bounds)) (end (cdr bounds)))
    (font-lock-ensure beg end)
    (with-silent-modifications
      (remove-text-properties beg (1+ beg) '(invisible nil org-link nil))
      (remove-text-properties (1- end) end '(invisible nil org-link nil)))))

(defun aero-org-appear--hide (beg)
  "Hide the markers of the emphasis element starting at BEG."
  (save-excursion
    (goto-char beg)
    (when-let* ((bounds (aero-org-appear--bounds)))
      (let ((beg (car bounds)) (end (cdr bounds)))
        (with-silent-modifications
          (put-text-property beg (1+ beg) 'invisible 'org-link)
          (put-text-property (1- end) end 'invisible 'org-link))
        (font-lock-flush beg end)
        (font-lock-ensure beg end)))))

(defun aero-org-appear--post-command ()
  "Reveal the markers of the element point entered, hide those of the one it left."
  (let ((bounds (when-let* ((b (aero-org-appear--bounds))
                            ((<= (point) (cdr b))))
                  b)))
    (unless (equal (car bounds) aero-org-appear--prev)
      (when aero-org-appear--prev (aero-org-appear--hide aero-org-appear--prev))
      (when bounds (aero-org-appear--show bounds)))
    (setq aero-org-appear--prev (car bounds))))

(defun aero-org-appear--pre-command ()
  "Hide revealed markers before commands that fill by column width."
  (when (and aero-org-appear--prev (memq this-command '(org-fill-paragraph org-ctrl-c-ctrl-c)))
    (aero-org-appear--hide aero-org-appear--prev)
    (setq aero-org-appear--prev nil)))

(define-minor-mode aero-org-appear-mode
  "Reveal Org emphasis markers while point is on them."
  :lighter nil
  (cond
   (aero-org-appear-mode
    (setq aero-org-appear--prev nil)
    (add-hook 'post-command-hook #'aero-org-appear--post-command nil t)
    (add-hook 'pre-command-hook #'aero-org-appear--pre-command nil t))
   (t
    (when aero-org-appear--prev (aero-org-appear--hide aero-org-appear--prev))
    (setq aero-org-appear--prev nil)
    (remove-hook 'post-command-hook #'aero-org-appear--post-command t)
    (remove-hook 'pre-command-hook #'aero-org-appear--pre-command t))))

(provide 'aero-org-appear)

;;; aero-org-appear.el ends here
