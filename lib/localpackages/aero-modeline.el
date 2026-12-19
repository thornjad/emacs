;;; aero-modeline.el --- Thornjad's minimal mode-line -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2016-2026 Jade Michael Thornton
;;
;;; Commentary:
;;
;; My custom modeline. Originally based on Doom's modeline, but the code
;; diverged many years ago.
;;
;; The git branch segment queries git directly and caches the result per
;; buffer, refreshing only on save and window focus. The VC settings that make
;; this cheap (`vc-handled-backends' and the removed refresh hooks) live in
;; config.el, since `project.el' depends on them too.
;;
;;; Code:

(declare-function aero/claude--project-name "aero-claude")
(declare-function aero/claude--pinned-p "aero-claude")

(defgroup aero/modeline nil
  "A minimal mode-line with useful information."
  :group 'mode-line)

(defvar aero/modeline--bar-active nil)
(defvar aero/modeline-bar--inactive nil)

(defvar aero/modeline-height 30)
(defvar aero/modeline-bar-width 5)

(defvar aero/modeline--default-mode-line mode-line-format
  "Store the default mode-line format so it's not lost.")

(defvar-local aero/modeline-hide--old-format nil
  "Storage for the old `mode-line-format', so it can be restored when
  `aero/modeline-hide-mode' is disabled.")

;; Ensure major-mode or theme changes can't overwrite this
(put 'aero/modeline-hide--old-format 'permanent-local t)

(defface aero/modeline-status-grayed-out '((t (:inherit (font-lock-doc-face) :slant italic)))
  "Face used for neutral or inactive status indicators in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-status-info '((t (:inherit (font-lock-keyword-face) :slant italic)))
  "Face used for generic status indicators in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-status-success '((t (:inherit (success) :slant italic)))
  "Face used for success status indicators in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-status-warning '((t (:inherit (warning) :slant italic)))
  "Face for warning status indicators in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-status-error '((t (:inherit (error) :slant italic)))
  "Face for error stauts indicators in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-unimportant '((t (:inherit (font-lock-doc-face))))
  "Face used for less important mode-line elements."
  :group 'aero/modeline)

(defface aero/modeline-modified '((t (:inherit (error))))
  "Face used for the \\='modified\\=' indicator symbol in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-not-modified '((t (:inherit (success))))
  "Face used for the \\='not modified\\=' indicator symbol in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-read-only '((t (:inherit (warning))))
  "Face used for the \\='buffer read-only\\=' indicator symbol in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-pinned '((t (:inherit (warning))))
  "Face used for the pinned star on a pinned Claude session in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-remote '((t (:inherit (font-lock-keyword-face :weight bold))))
  "Face used for the \\='remote\\=' indicator symbol in the mode-line."
  :group 'aero/modeline)

(defface aero/modeline-evil-normal '((t (:inherit (font-lock-keyword-face))))
  "Face used for Normal Evil state message."
  :group 'aero/modeline)
(defface aero/modeline-evil-insert '((t (:inherit (font-lock-keyword-face))))
  "Face used for Insert Evil state message."
  :group 'aero/modeline)
(defface aero/modeline-evil-visual '((t (:inherit (font-lock-keyword-face))))
  "Face used for Visual Evil state message."
  :group 'aero/modeline)
(defface aero/modeline-evil-operator '((t (:inherit (font-lock-keyword-face))))
  "Face used for Visual Evil state message."
  :group 'aero/modeline)
(defface aero/modeline-evil-motion '((t (:inherit (font-lock-keyword-face))))
  "Face used for Visual Evil state message."
  :group 'aero/modeline)
(defface aero/modeline-evil-replace '((t (:inherit (font-lock-keyword-face))))
  "Face used for Replace Evil state message."
  :group 'aero/modeline)
(defface aero/modeline-evil-emacs '((t (:inherit (font-lock-keyword-face))))
  "Face used for Emacs Evil state message."
  :group 'aero/modeline)

(defface aero/modeline-major-mode-active '((t (:inherit mode-line-buffer-id)))
  "Face used for major mode."
  :group 'aero/modeline)

(defface aero/modeline-git-branch '((t (:slant italic :bold t)))
  "Used for Git branch name."
  :group 'aero/modeline)

(defface aero/modeline-bar '((t (:background unspecified)))
  "Style of the bar on the modeline."
  :group 'aero/modeline)
(defface aero/modeline-bar-inactive '((t (:background unspecified)))
  "Style of the bar on the inactive modeline."
  :group 'aero/modeline)

;; TODO could this be memoized?
(defun aero-info-line-format (left right)
  "Return a string of `window-width' length containing LEFT and RIGHT, aligned
  respectively."
  (let ((reserve (length right)))
    (concat left " " (propertize
                      " " 'display
                      `((space :align-to
                          (- (+ right right-fringe right-margin)
                             ,(+ reserve (if (display-graphic-p) 1 2))))))
            right)))

(defvar aero/modeline--active-window nil)
(defun aero/modeline--get-active-window (&optional frame)
  "Get the current window, but exclude child windows."
  (if (and (fboundp 'frame-parent) (frame-parent frame))
      (frame-selected-window (frame-parent frame))
    (frame-selected-window frame)))
(defun aero/modeline--set-selected-window (&rest _)
  "Set `aero/modeline--active-window' to the correct window."
  (let ((win (aero/modeline--get-active-window)))
    (setq aero/modeline--active-window
          (if (minibuffer-window-active-p win)
              (minibuffer-selected-window)
            win))))
(add-hook 'pre-redisplay-functions #'aero/modeline--set-selected-window)
(defun aero/modeline--active-p ()
  "Return whether mode-line is active."
  (and aero/modeline--active-window
       (eq (aero/modeline--get-active-window) aero/modeline--active-window)))

  ;;; Segments
(defun aero/modeline--evil-pill (letter face)
  "Render LETTER as an SVG pill image using colors from FACE.
Includes left padding to match the gap on the right side of the modeline."
  (let* ((bg (face-background face nil t))
         (fg (face-foreground face nil t))
         (height aero/modeline-height)
         (pill-width 20)
         (pad 5)
         (total-width (+ pad pill-width))
         (svg (format "<svg xmlns='http://www.w3.org/2000/svg' width='%d' height='%d'>
  <rect x='%d' width='%d' height='%d' rx='3' fill='%s'/>
  <text x='%d' y='%d' fill='%s' font-family='monospace' font-size='%d' font-weight='bold' text-anchor='middle' dominant-baseline='central'>%s</text>
</svg>" total-width height pad pill-width height bg (+ pad (/ pill-width 2)) (/ height 2) fg (- height 16) letter)))
    (propertize " " 'display
                (create-image svg 'svg t :ascent 'center))))

(defun aero/modeline-segment-evil-state ()
  "Display current evil state as an SVG pill. Requires function `evil-mode'."
  (when (require 'evil nil 'noerror)
    (declare-function evil-state-property "evil")
    (defvar evil-state)
    (let ((state (evil-state-property evil-state :tag t)))
      (cond
       ((functionp state) (aero/modeline--evil-pill "V" 'aero/modeline-evil-visual))
       ((string= state " <N> ") (aero/modeline--evil-pill "N" 'aero/modeline-evil-normal))
       ((string= state " <I> ") (aero/modeline--evil-pill "I" 'aero/modeline-evil-insert))
       ((string= state " <R> ") (aero/modeline--evil-pill "R" 'aero/modeline-evil-replace))
       ((string= state " <O> ") (aero/modeline--evil-pill "O" 'aero/modeline-evil-operator))
       ((string= state " <M> ") (aero/modeline--evil-pill "M" 'aero/modeline-evil-motion))
       ((string= state " <E> ") (aero/modeline--evil-pill "E" 'aero/modeline-evil-emacs))
       (t state)))))

(defun aero/modeline-segment-modified ()
  "Displays a color-coded buffer modification indicator in the mode-line."
  (cond
   ((and buffer-read-only (buffer-file-name))  ;; read-only
    (propertize "■" 'face `(:inherit aero/modeline-read-only :height 0.6)))
   ((string-match-p "\\*.*\\*" (buffer-name))  ;; special buffer
    (propertize "▼" 'face `(:inherit aero/modeline-read-only :height 0.6)))
   ((buffer-modified-p)  ;; modified
    (propertize "●" 'face `(:inherit aero/modeline-modified :height 0.65)))
   (t  ;; not modified
    (propertize "✔" 'face `(:inherit aero/modeline-not-modified :height 0.6)))))

(defvar-local aero/modeline--git-branch nil
  "Cached git branch name for the current buffer.")

(defun aero/modeline--update-git-branch ()
  "Update the cached git branch for the current buffer."
  (setq aero/modeline--git-branch
        (when buffer-file-name
          (let ((default-directory (file-name-directory buffer-file-name)))
            (ignore-errors
              (string-trim
               (shell-command-to-string
                "git rev-parse --abbrev-ref HEAD 2>/dev/null")))))))

(add-hook 'find-file-hook #'aero/modeline--update-git-branch)
(add-hook 'after-save-hook #'aero/modeline--update-git-branch)
(add-hook 'focus-in-hook
          (lambda ()
            (when buffer-file-name
              (aero/modeline--update-git-branch))))

(defun aero/modeline-segment-git-state ()
  "Displays the current branch from Git using a cached lookup."
  (when (and aero/modeline--git-branch
             (not (string-empty-p aero/modeline--git-branch)))
    (concat
     (propertize
      (let ((max 12))
        (if (> (length aero/modeline--git-branch) max)
            (concat (substring aero/modeline--git-branch 0 (- max 3)) "…")
          aero/modeline--git-branch))
      'mouse-face 'mode-line-highlight
      'face 'aero/modeline-git-branch)
     " ")))

(defun aero/modeline-segment-remote ()
  "Displays a symbol if buffer is remote"
  (when-let* ((filename (buffer-file-name))
              (host (file-remote-p filename 'host)))
    (concat " @" (propertize host 'face 'aero/modeline-remote) " ")))

;; For org-roam buffers, the modeline displays the node title rather than the
;; filename. Since the modeline redraws on every keystroke and cursor movement,
;; querying the org-roam SQLite database on each redisplay is prohibitively
;; expensive. Instead, the display name is computed once when the buffer is
;; opened and refreshed on save, which is the only time a title would
;; realistically change.

(defvar-local aero/modeline--buffer-display-name nil
  "Cached display name for the current buffer's modeline segment.")

(defun aero/modeline--update-buffer-display-name ()
  "Update the cached display name, querying org-roam for node titles."
  (setq aero/modeline--buffer-display-name
        (if (and (derived-mode-p 'org-mode)
                 (buffer-file-name)
                 (fboundp 'org-roam-file-p)
                 (org-roam-file-p))
            (or (ignore-errors
                  (caar (org-roam-db-query
                         [:select [title]
                          :from nodes
                          :where (= file $s1)]
                         (buffer-file-name))))
                (buffer-name))
          (buffer-name))))

(add-hook 'find-file-hook #'aero/modeline--update-buffer-display-name)
(add-hook 'after-save-hook #'aero/modeline--update-buffer-display-name)

(defun aero/modeline-segment-buffer-name ()
  "Displays the name and size of the current buffer in the mode-line.
For org-roam nodes, displays the node title instead of the filename.
Truncates long names to ensure other modeline segments remain visible."
  (let* ((name (if (and (bound-and-true-p aero/claude--id)
                        (bound-and-true-p aero/claude--title))
                   (format "[%s] %s" (aero/claude--project-name aero/claude--root)
                           aero/claude--title)
                 (or aero/modeline--buffer-display-name (buffer-name))))
         ;; reserve space for other segments
         (reserved-space 70)
         (available-width (- (window-width) reserved-space))
         (max-name-length (max 50 available-width))
         (truncated-name (if (> (length name) max-name-length)
                             (concat (substring name 0 (- max-name-length 3)) "...")
                           name)))
    (concat
     (propertize truncated-name 'face 'mode-line-buffer-id)
     " ")))

(defun aero/modeline-segment-size-and-position ()
  "Displays the current cursor position in the mode-line."
  (concat "(%I) %l:%C %o%%"
          (when (use-region-p)
            (concat
             "  (" (number-to-string (count-lines (point) (mark)))
             ":" (number-to-string (abs (- (point) (mark))))
             ")"))
          "  "))

(defun aero/modeline-segment-pinned ()
  "Displays a star when the current buffer is a pinned Claude session."
  (when (and (bound-and-true-p aero/claude--id)
             (aero/claude--pinned-p aero/claude--id))
    (concat (propertize "★" 'face 'aero/modeline-pinned) " ")))

(defun aero/modeline-segment-process ()
  "Displays the current value of `mode-line-process' in the mode-line."
  (when mode-line-process
    (list mode-line-process "  ")))

(declare-function flymake--mode-line-counter "flymake")
(defun aero/modeline-segment-flymake ()
  "Displays information about current flymake status."
  (when (bound-and-true-p flymake-mode)
    (list (flymake--mode-line-counter :error) " ")))

(defun aero/modeline-segment-lsp ()
  "Displays information about LSP status."
  (cond
   ((bound-and-true-p lsp-mode)
    (list (propertize ""
                      'help-echo
                      (string-join
                       (mapcar (lambda (w)
                                 (format "[%s]\n" (lsp--workspace-print w)))
                               (lsp-workspaces))))
          "  "))

   ((and (fboundp 'eglot-managed-p) (eglot-managed-p))
    (list "" "  "))))

(defun aero/modeline-segment-major-mode ()
  "Displays the current major mode in the mode-line."
  (format " %s " (format-mode-line mode-name)))

(defun aero/modeline-create-bar-image (face width height)
  "Create the bar image.
  Use FACE1 for the bar, FACE2 for the background.
  WIDTH and HEIGHT are the image size in pixels."
  (when (and (display-graphic-p)
             (image-type-available-p 'pbm))
    (propertize
     " " 'display
     (let ((color (or (face-background face nil t) "None")))
       (ignore-errors
         (create-image
          (concat (format "P1\n%i %i\n" width height)
                  (make-string (* width height) ?1)
                  "\n")
          'pbm t :foreground color :ascent 'center))))))

(defun aero/modeline-segment-bar ()
  "The bar, also determines modeline height (in GUI)."
  (let ((width aero/modeline-bar-width)
        (height aero/modeline-height))
    (if (aero/modeline--active-p)
        (aero/modeline-create-bar-image 'aero/modeline-bar width height)
      (aero/modeline-create-bar-image 'aero/modeline-bar-inactive width height))))

;; Activation function

  ;;;###autoload
(define-minor-mode aero/modeline-mode
  "Toggle aero/modeline on or off."
  :group 'aero/modeline
  :global t
  :lighter nil
  (progn
    ;; Set the new mode-line-format
    (setq-default mode-line-format
                  '((:eval
                     (aero-info-line-format
                      ;; Left
                      (format-mode-line
                       '((:eval (aero/modeline-segment-evil-state))
                         " " (:eval (aero/modeline-segment-modified)) " "
                         (:eval (aero/modeline-segment-buffer-name))
                         (:eval (aero/modeline-segment-size-and-position))))

                      ;; Right
                      (format-mode-line
                       '((:eval (aero/modeline-segment-pinned))
                         (:eval (aero/modeline-segment-process))
                         (:eval (aero/modeline-segment-lsp))
                         (:eval (aero/modeline-segment-flymake))
                         (:eval (aero/modeline-segment-git-state))
                         (:eval (aero/modeline-segment-remote))
                         (:eval (aero/modeline-segment-major-mode))
                         (:eval (aero/modeline-segment-bar))))))))))

(define-globalized-minor-mode aero/modeline-global-mode aero/modeline-mode
  (lambda () (aero/modeline-mode 1)))

(define-minor-mode aero/modeline-hide-mode
  "Minor mode to hide the mode-line in the current buffer."
  :init-value nil
  :global nil
  (if aero/modeline-hide-mode
      (progn
        (add-hook 'after-change-major-mode-hook #'aero/modeline-hide-mode nil t)
        (unless aero/modeline-hide--old-format
          (setq aero/modeline-hide--old-format mode-line-format))
        (setq mode-line-format nil))
    (remove-hook 'after-change-major-mode-hook #'aero/modeline-hide-mode t)
    (setq mode-line-format aero/modeline-hide--old-format
          aero/modeline-hide--old-format nil))
  (when (called-interactively-p 'any)
    (redraw-display)))

;; And now we actually turn it on everywhere. Except we hide it in eshell for a
;; more sleek interface.

(aero/modeline-global-mode +1)

(provide 'aero-modeline)

;;; aero-modeline.el ends here
