;;; aero-claude.el --- Launch Claude Code in ghostel -*- lexical-binding: t; -*-

;; minimal wrapper that launches claude code in a ghostel buffer.
;;
;; this used to run in vterm, which needed a sync-block renderer, a
;; split-and-close resize trick and body-dimension fixes. ghostel (libghostty)
;; handles DEC synchronized output and window sizing itself, and its redraw
;; does not recenter the window onto the cursor, so none of that is needed.
;;
;; reference: https://github.com/manzaltu/claude-code-ide.el
;; last upstream commit examined: 3e742ae (2026-11-20) "Add claude-code-ide-attach-to-tab"
;; upstream ghostel-specific bits not ported (revisit if display glitches appear):
;; - skipping height-only resizes (claude-code-ide-prevent-reflow-glitch, 3a4daca)
;; - window-preserve-size on the side window (8e64f9e), only relevant to side windows
;;
;; keybinding and evil integration for ghostel buffers (C-<escape>, ESC
;; handling, nobreak-space) lives in config.el's Ghostel section.

;;; Code:

(require 'ghostel)
(declare-function project-root "project")
(declare-function evil-local-set-key "evil-core")

(defun aero/claude--buffer-p (buf)
  "Return non-nil if BUF is a claude-code buffer we manage."
  (string-match-p "\\*claude-code\\[" (buffer-name buf)))

;;; Buffer configuration

(defun aero/claude--configure-buffer ()
  "Apply buffer-local tuning for Claude Code."
  (setq-local cursor-in-non-selected-windows nil)
  (hl-line-mode -1)
  (make-local-variable 'global-hl-line-mode)
  (setq global-hl-line-mode nil)
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (set-process-query-on-exit-flag proc t)))

;;; Navigation

(defun aero/claude-jump-to-prompt ()
  "Jump to the end of the buffer and recenter so the last line is visible."
  (interactive)
  (goto-char (point-max))
  (recenter -1))

;;; Clipboard image paste

(defun aero/claude-paste-image ()
  "Save clipboard image to a temp file and insert its path into the terminal.
Uses pngpaste on macOS to extract the image from the system clipboard."
  (interactive)
  (let ((tmpfile (make-temp-file "claude-img-" nil ".png")))
    (if (not (zerop (call-process "pngpaste" nil nil nil tmpfile)))
        (progn
          (delete-file tmpfile)
          (message "No image in clipboard"))
      (ghostel-send-string tmpfile)
      (message "Pasted image: %s" tmpfile))))

;;; Entry point

;;;###autoload
(defun aero/claude ()
  "Launch Claude Code in a ghostel buffer for the current project."
  (interactive)
  (let* ((proj (project-current))
         (root (if proj
                   (project-root proj)
                 default-directory))
         (project-name (file-name-nondirectory (directory-file-name root)))
         (default-directory root)
         ;; inline renderer keeps the transcript in the terminal buffer, so evil
         ;; can scroll and search it; fullscreen (alt screen) leaves only the
         ;; visible rows. Overrides user settings for Emacs sessions only.
         (ghostel-shell '("env" "CLAUDE_CODE_DISABLE_BACKGROUND_TASKS=1" "claude"
                          "--settings" "{\"tui\":\"default\"}"))
         (ghostel-buffer-name (format "*claude-code[%s]*" project-name)))
    ;; a non-numeric prefix always creates a fresh buffer, so every call starts
    ;; a new session
    (ghostel '(4))
    (aero/claude--configure-buffer)
    (local-set-key (kbd "C-S-v") #'aero/claude-paste-image)
    (evil-local-set-key 'normal (kbd "G") #'aero/claude-jump-to-prompt)
    (current-buffer)))

(provide 'aero-claude)

;;; aero-claude.el ends here
