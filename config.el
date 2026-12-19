;;; config.el --- Thornjad's Emacs Configuration -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2016-2026 Jade Michael Thornton
;;
;; Permission to use, copy, modify, and/or distribute this software for any
;; purpose with or without fee is hereby granted, provided that the above
;; copyright notice and this permission notice appear in all copies.
;;
;; The software is provided "as is" and the author disclaims all warranties with
;; regard to this software including all implied warranties of merchantability
;; and fitness. In no event shall the author be liable for any special, direct,
;; indirect, or consequential damages or any damages whatsoever resulting from
;; loss of use, data or profits, whether in an action of contract, negligence or
;; other tortious action, arising out of or in connection with the use or
;; performance of this software.
;;
;;; Commentary:
;;
;; Here lives Thornjad's Emacs configuration. There are many like it, but this
;; one is mine. Blending all the best shit I can find, making a conscious
;; effort for speed, robustness and above all, skillfulness.
;;
;;; Code:


;;; Introduction

;; Here lives my own configuration for GNU Emacs, blending all the best shit I
;; can find, making a conscious effort for speed, robustness and above all,
;; skillfulness. There are many like it, but this one is mine.

;; "Configuring Emacs is more of a lifestyle choice than a task that one
;; completes." — Stephen Ramsey

;; This is most definitely not a general distribution Emacs configuration
;; system. It undergoes constant evolution; bindings, settings and packages
;; change with no warning and little to no documentation. This project is open
;; source as a reference or source of ideas. Use at your own risk. Keep in mine
;; that I, the author, am an engineering manager in the age of AI, and the
;; code-related parts of this config are undergoing a slow decline. Most of my
;; effort is put into the parts I really use for my job: org-mode, magit, and
;; AI.

;; To get started with Emacs, I highly recommend the distribution responsible
;; for hooking me in: Spacemacs (https://spacemacs.org).

;; "An infinite number of monkeys typing into GNU Emacs would never make a good
;; program." — Linus Torvalds

;; When I first started using Emacs, I took full advantage of Spacemacs, so the
;; architecture of that project has shaped the way I think about editing. As
;; such, the majority of the config revolves around a single leader key, `SPC`.
;; For example, `SPC SPC` is the same as `M-x`, `SPC f w` (for file write) saves
;; the buffer to disk.

;; For everything else, this config makes extensive use of Evil
;; (https://github.com/emacs-evil/evil), providing the user with
;; modifier-key-free modal editing, though the majority of Emacs bindings remain
;; available. Emacs keybindings belong in the dark ages where they originated.
;; They might work for RMS, but I can only hold `CTRL` for so long.

;; My config uses my aero-theme (https://github.com/thornjad/aero-theme), which
;; pulls loose inspiration from the Tao themes
;; (https://github.com/11111000000/tao-theme-emacs) and colors inspired by
;; northern Minnesota in Autumn. The theme package also contains `aero-dark`,
;; which incorporates further inspiration from my own ClearNight Retro
;; (https://github.com/ClearNight/clearnight-retro-syntax) theme for Atom
;; (https://atom.io) (may it rest in peace).

;; Within this config, you'll also find a custom improved mode line which works
;; with any theme (though it looks great with `aero-light` and `aero-dark`).
;; Rather than getting cluttered with info from every mode under the sun, the
;; Aero mode line displays the current editing mode, file status (changed,
;; saved, locked), filename, file size, line number at point, progression
;; through the file (percentage), the remote hostname (if using TRAMP) and the
;; current major mode.

;; If you found this useful, buy me a coffee!
;; (https://buymeacoffee.com/jademichaelthornton)

;;;; Installation

;; Clone this repo into your `~/.config/emacs` and run `make init`. The make
;; command will install dependencies needed for LSP servers, using any tools
;; already available on the system (e.g. it will not error if `opam` isn't
;; installed), as well as some small dependencies. It will also set up and
;; update some submodules.

;; Third-party packages are Borg drones: git submodules that `make init` checks
;; out and builds. Startup should then take a few seconds. If you encounter any
;; errors at this stage, try restarting Emacs and/or opening a bug.

;;;;; Emacs installation using included build scripts

;; My configuration includes some convenient scripting to install Emacs on Linux
;; and Mac, with both a stable and cutting-edge version supported for Mac.

;;;;;; Installing Emacs on Linux

;; The `make linux` target will call `linux.zsh`, which installs requirements,
;; configures, builds and installs the latest version of Emacs.

;;;;;; Installing Emacs on MacOS

;; `make macos` builds Emacs from source and installs it to /Applications. The
;; source comes from the GitHub mirror of the Emacs repository, so gnu.org is
;; not needed, and each release is pinned to a reviewed commit in
;; `bin/build/macos/versions`. The result is a self-contained, ad hoc signed
;; Emacs.app with native compilation, XWidgets and D-Bus. The icon and the
;; patches live in `bin/build/macos`, and `bin/build/macos.zsh` does the work,
;; one step per `make emacs-macos-*` target.

;; - `make emacs-macos-build`: Everything except the install. The app is staged
;;   in `~/lib/emacs/stage` and nothing outside `~/lib/emacs` is touched.
;; - `make emacs-macos-install`: Copy the staged app to /Applications, move the
;;   old one to `~/lib/emacs/backup`, and write `emacs` and `emacsclient`
;;   wrappers to `~/.local/bin`. Refuses to run while Emacs is running.
;; - `make emacs-macos-clean`: Delete the build tree. Run it before rebuilding
;;   after a `brew upgrade` of a library Emacs links against (gcc, libgccjit,
;;   tree-sitter, gnutls) breaks the app with "Library not loaded". A plain
;;   rerun finds the build tree current and skips the compile.
;; - `EMACS_REF` picks a release tag, `EMACS_SRC` builds from a local Emacs
;;   source tree, and `EMACS_PATCHES` picks the patches ("none" for no patches).

;; The older route through Homebrew's emacs-plus remains as `make macos-brew`.
;; Its pieces carry a `brew` infix, such as `build-emacs-brew-macos` and
;; `build-emacs-brew-cask`.

;;;; Local configuration

;; Your environment may require specific configuration, such as secret keys,
;; environment variables, or work-specific functions, which should not appear in
;; a git repository. My config features the ability to read an `init.local.el`
;; when it exists in the same directory as the `init.el`. This local file may
;; contain arbitrary Elisp, which is executed after everything else.

;;;; Credits and acknowledgements

;; Like the Borg, my config amalgamates macros, functions, bindings and packages
;; modified from or inspired by a plethora of developers. Special thanks to
;; these fantastic people, with links to the invaluable resource they provide:

;; - Sacha Chua (https://github.com/sachac/.emacs.d) - Karl Fogel
;; (https://svn.red-bean.com/repos/kfogel/trunk/.emacs) - Wilfred Hughes
;; (https://github.com/Wilfred/.emacs.d) - John Wiegley
;; (https://github.com/jwiegley/dot-emacs) - Steve Purcell
;; (https://github.com/purcell/emacs.d) - Samuel Barreto
;; (https://github.com/sam217pa/emacs-config)


;;; Directory constants

;; These define some locations that we can reference later

(defconst aero-lib-dir (expand-file-name "lib/" user-emacs-directory))
(defconst aero-etc-dir (expand-file-name "etc/" user-emacs-directory))
(defconst aero-snippets-dir (expand-file-name "snippets/" user-emacs-directory))
(defconst aero-cache-dir (expand-file-name "cache/" aero-etc-dir))
(defconst pcache-directory (expand-file-name "pcache/" aero-cache-dir))
(unless (file-exists-p aero-cache-dir) (make-directory aero-cache-dir))

;; We also need to set up locations for org-roam and thornlog. Thornlog is a
;; custom daily logging and note-taking system, using org-roam. Check out the
;; Thornlog section for more.

(defconst aero/documents-path (expand-file-name "~/Documents/"))
(defconst aero/thornlog-path (expand-file-name "thornlog/" aero/documents-path))
(defconst aero/roam-path (expand-file-name "roam/" aero/thornlog-path))
(defconst aero/thornlog-archive-file (expand-file-name "archive/archive.org" aero/thornlog-path))
(defconst aero/thornlog-elfeed-directory (expand-file-name "elfeed/" aero/documents-path)
  "The directory where elfeed will store its database and other files.")
(defconst aero/thornlog-elfeed-org-file (expand-file-name "rss_feeds.org" aero/roam-path))


;;; Builtin requires

(require 'cl-lib)
(require 'subr-x)


;;; Disable custom system

;; I strongly prefer setting up customization with this very config file, so
;; make sure nothing happens if I accidentally customize a variable. This will
;; write customizations to a file that is never loaded, effectively disabling
;; them.

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))


;;; Define Library functions

;;;; Advice

;; Also kill excess whitespace when joining lines.
(defun aero/kill-line-autoreindent ()
  "Kill excess whitespace when joining lines.
If the next line is joined to the current line, kill the extra indent
whitespace in front of the next line."
  (when (and (eolp) (not (bolp)))
    (save-excursion
      (forward-char 1)
      (just-one-space 1))))
(advice-add 'kill-line :before #'aero/kill-line-autoreindent)

;; When getting symbol documentation in Elisp, also append its docstring.
(defun aero/advice-elisp-get-fnsym-args-string (fn sym &rest args)
  "If SYM is a function, append its docstring."
  (concat
   (apply fn sym args)
   (let ((doc (and (fboundp sym) (documentation sym 'raw))))
     (and doc
          (stringp doc)
          (not (string= "" doc))
          (concat "\n\n" (propertize doc 'face 'italic))))))
(advice-add 'elisp-get-fnsym-args-string :around #'aero/advice-elisp-get-fnsym-args-string)

;; When indenting a new line inside a comment, add at least one space at the
;; start.
(define-advice comment-indent-new-line (:after (&optional _soft) at-least-one-space)
  "Ensure that at least one space is added after the comment-start."
  (let ((start (regexp-quote comment-start)))
    (when (and (nth 4 (syntax-ppss))
               (looking-back start (+ (point) (length start)))
               (not (looking-back " "  (+ (point) 1))))
      (insert " "))))

;; Don't kill the main scratch buffer, only bury it.
(defun aero/kill-buffer-around-advice (orig-fun &rest args)
  "Don't kill my scratch!"
  (let ((buffer-to-kill (car args)))
    (if (equal buffer-to-kill "*scratch*")
        (bury-buffer)
      (apply orig-fun args))))
(advice-add 'kill-buffer :around #'aero/kill-buffer-around-advice)

;;;; Utilities

(defun aero/keyboard-quit-context ()
  "Quit current context.

  This function is a combination of `keyboard-quit' and `keyboard-escape-quit'
  with some parts omitted and some custom behavior added."
  ;; Adapted from https://with-emacs.com/posts/tips/quit-current-context/
  (interactive)
  (cond
   ((region-active-p)
    ;; Avoid adding the region to the window selection.
    (setq saved-region-selection nil)
    (let (select-active-regions)
      (deactivate-mark)))

   ((eq last-command 'mode-exited)
    nil)

   (current-prefix-arg
    nil)

   (defining-kbd-macro
     (message
      (substitute-command-keys
       "Quit is ignored during macro definition, use \\[kmacro-end-macro] if you want to stop macro definition"))
     (cancel-kbd-macro-events))

   ((active-minibuffer-window)
    (when (get-buffer-window "*Completions*")
      ;; hide completions first so point stays in active window when
      ;; outside the minibuffer
      (minibuffer-hide-completions))
    (abort-recursive-edit))

   (t
    (keyboard-quit))))

(defun aero/comment-dwim ()
  "Comment region if active, else comment line.

This avoids the excess region commenting of `comment-line' while also
avoiding the weird single-line behavior of `comment-dwim'."
  (interactive)
  (save-excursion
    (if (use-region-p)
        (call-interactively #'comment-or-uncomment-region)
      (call-interactively #'comment-line))))

(defmacro aero/voidvar! (&rest body)
  "Appease the compiler by pretending to use variables in BODY.

  Similar to C++'s void var construct."
  `(and ,@body))

;;;; System and logging

(defun system-is-mac () (string= system-type 'darwin))
(defun system-is-linux () (string= system-type 'gnu/linux))
(defun system-is-mswindows () (string= system-type 'windows-nt))
(defun window-system-is-mac () (memq (window-system) '(mac ns)))
(defun in-nix-shell-p () (string-equal (getenv "IN_NIX_SHELL") "1"))

(defun aero/has-modules-p ()
  "Return true when Emacs has been compiled with modules support."
  (and (functionp 'module-load) (bound-and-true-p module-file-suffix)))

(defun treesitterp ()
  "Evaluate whether Emacs has treesitter support."
  (and (functionp 'treesit-available-p) (treesit-available-p)))

;;;;; Change font size (zoom in and out)

;; Especially useful when screen sharing, Google Meet in particular really makes
;; things blurry.

;; Based on
;; https://sachachua.com/blog/2006/09/emacs-changing-the-font-size-on-the-fly/
(defun aero/increase-font-size ()
  (interactive)
  (set-face-attribute 'default nil :height (ceiling (* 1.10 (face-attribute 'default :height)))))
(defun aero/decrease-font-size ()
  (interactive)
  (set-face-attribute 'default nil :height (floor (* 0.9 (face-attribute 'default :height)))))
(global-set-key (kbd "C-+") 'aero/increase-font-size)
(global-set-key (kbd "C--") 'aero/decrease-font-size)

;; Also allow `C-=`, just to be less annoying since that's just + without shift
(global-set-key (kbd "C-=") 'aero/increase-font-size)

;;;; Buffers, windows, frames, tabs

;; A collection of helpers for managing windows and buffers
(defun aero/switch-to-minibuffer-window ()
  "switch to minibuffer window (if active)"
  (interactive)
  (when (active-minibuffer-window)
    (select-window (active-minibuffer-window))))

(defun switch-to-messages-buffer ()
  (interactive)
  (switch-to-buffer "*Messages*"))

(defun switch-to-scratch-buffer ()
  (interactive)
  (switch-to-buffer "*scratch*"))

(defun switch-to-new-scratch-buffer ()
  (interactive)
  (switch-to-buffer (generate-new-buffer "*scratch*")))

(defun aero/bury-buffer-kill-window (&optional window)
  "Bury the current buffer and kill its window, or use WINDOW."
  (interactive)
  (let* ((buf (window-buffer window))
         (win (get-buffer-window buf)))
    (bury-buffer buf)
    (delete-window win)))

(defun aero/alternate-buffer (&optional window)
  "Switch back and forth between current and last buffer in the current window."
  (interactive)
  (cl-destructuring-bind
      (buf start pos)
      (or (cl-find-if (lambda (b) (and (buffer-live-p b) (not (eq b (window-buffer window)))))
                      (window-prev-buffers)
                      :key #'car)
          (list (other-buffer) nil nil))
    (if (not buf)
        (message "Last buffer not found")
      (set-window-buffer-start-and-point window buf start pos))))

(defun aero/alternate-window ()
  "Switch back and forth between current and last window in the current frame."
  (interactive)
  (let ( ;; switch to first window previously shown in this frame
        (prev-window (get-mru-window nil t t)))
    ;; Check window was not found successfully
    (unless prev-window
      (user-error "Last window not found."))
    (select-window prev-window)))

(defun aero/tail-compilation-buffer ()
  "Reset tailing the compilation buffer."
  (interactive)
  (let* ((buf-name (aero/get-compilation-buffer-name))
         (window (get-buffer-window buf-name))
         (pos (with-current-buffer buf-name (point-max))))
    (set-window-point window pos)))

(defun aero/project-compile-popup ()
  "Run `project-compile' and pop up the compilation buffer."
  (interactive)
  (aero/toggle-compilation-buffer)
  (call-interactively #'project-compile)
  (aero/tail-compilation-buffer))

(defun aero/get-compilation-buffer-name ()
  "Return the compilation buffer name for the current project."
  (if (project-current nil)
      (project-prefixed-buffer-name "compilation")
    "*compilation*"))

(defun aero/toggle-compilation-buffer ()
  "Pop-up the compilation buffer."
  (interactive)
  (aero/toggle-popup-buffer (aero/get-compilation-buffer-name))
  (aero/tail-compilation-buffer))

(defun aero/toggle-popup-buffer (buf)
  "Pop-up BUF in a buffer below."
  (let ((win (get-buffer-window buf 0)))
    (if win
        ;; found, so close it
        (aero/bury-buffer-kill-window win)
      ;; else we need to pop it up
      (progn
        (display-buffer buf
                        '((display-buffer-below-selected)
                          (reusable-frames . nil) ;; only search this frame
                          (window-height . 20)))
        (set-window-dedicated-p (get-buffer-window buf) t)))))

(defun aero/incr-compilation-buffer ()
  "Renames existing compilation buffer so you can create more."
  (interactive)
  (let ((cbuf (get-buffer "*compilation*"))
        (more-cbufs t)
        (n 1)
        (new-cbuf-name ""))
    (when cbuf
      (while more-cbufs
        (setq new-cbuf-name (format "*compilation%d*" n))
        (setq n (1+ n))
        (setq more-cbufs (get-buffer new-cbuf-name)))
      (with-current-buffer cbuf
        (rename-buffer new-cbuf-name)))))

(defun aero/eshell-new ()
  "Open a new Eshell window."
  (interactive)
  (eshell t))

(defun aero/project-eshell-new ()
  "Open a new project Eshell."
  (interactive)
  (let ((current-prefix-arg t))
    (project-eshell)))

(defmacro aero/async-shell-command-with-path (command &optional buffer error-buffer)
  "Run COMMAND asynchronously like `async-shell-command' but with PATH loaded."
  `(let ((shell-command-switch "-ic"))
     (async-shell-command ,command ,buffer ,error-buffer)))

;;;; Files

;;;;; Reopen file at buffer
;; It's occasionally useful to "restart" the current buffer. To my current
;; knowledge this isn't a builtin functionality, so I have my own function.
(defun aero/reopen-file-at-buffer ()
  "Re-open the file at buffer, replacing buffer.

  After reopening, cursor will attempt to return to the point it was previously
  on. This may cause a jump if the file has changed significantly. Finally, the
  buffer will be recentered to the line at point."
  (interactive)
  (let ((initial-line (line-beginning-position))
        (initial-point (point))
        (initial-total-lines (count-lines (point-min) (point-max))))
    (find-alternate-file (buffer-file-name))
    (if (= initial-total-lines (count-lines (point-min) (point-max)))
        ;; If total lines have not changed, we can reasonably guess that the
        ;; content has not changed significantly (if at all), so we can jump
        ;; right back to the initial point.
        (goto-char initial-point)
      ;; If total lines /have/ changed, we can reasonably guess that the initial
      ;; point is contextually not where we were before. The best thing we can
      ;; do now is return to the same line number, and hope it's close. Getting
      ;; closer than this would require text parsing, which is more complex than
      ;; we need for a simple file replacement.
      (goto-char initial-line))
    ;; Finally, recenter the line. We may not have been centered before, but this is more often than
    ;; not what we want.
    (recenter)))

;;;;; Other file helpers

(defun aero/insert-org-date ()
  "Insert current date."
  (interactive)
  (insert (format-time-string "[%Y-%m-%d]")))
(defun aero/insert-timestamp ()
  "Insert current timestamp."
  (interactive)
  (insert (format-time-string "%Y-%m-%dT%H:%M:%S")))
(defun aero/insert-org-timestamp ()
  (interactive)
  (insert (format-time-string "[%Y-%m-%dT%H:%M:%S]")))

(defun aero/insert-unix-time-seconds ()
  "Insert current Unix timestamp."
  (interactive)
  (insert (format-time-string "%s")))

(defun aero/insert-org-date-at-heading ()
  "Choose a date and add it to the end of the closest heading above point.
Inserts date with day of the week.  If the heading has tags, insert
date before the tags.  If no heading is found above, insert at point
instead."
  (interactive)
  (let* ((date (org-read-date nil t nil "Choose date: "))
         (date-string (format-time-string "<%Y-%m-%d %a>" date))
         (current-pos (point)))
    (save-excursion
      (if (re-search-backward "^\\*+ " nil t)
          (progn
            ;; Found a heading, go to end of line
            (end-of-line)
            ;; Check if there are tags at the end
            (if (looking-back "\\s-+:[[:alnum:]_@#%:]+:\\s-*" (line-beginning-position))
                ;; Insert before tags
                (progn
                  (re-search-backward "\\s-+:" (line-beginning-position) t)
                  (insert " " date-string))
              ;; No tags, insert at end of line
              (insert " " date-string)))
        ;; No heading found, insert at original point
        (goto-char current-pos)
        (insert date-string)))))
(defun aero/insert-unix-time-milliseconds ()
  "Insert current Unix timestamp."
  (interactive)
  (insert (number-to-string (truncate (* 1000 (float-time))))))

(defun aero/filename-relative-to-project ()
  "Return the path of the current buffer relative to the project root."
  (file-relative-name (buffer-file-name) (project-root (project-current))))

(defun aero/copy-file-relative-to-project ()
  "Copy the path of current buffer relative to the project."
  (interactive)
  (kill-new (aero/filename-relative-to-project)))

(defun aero/copy-file-absolute ()
  "Copy the absolute path of the current buffer's file."
  (interactive)
  (kill-new (buffer-file-name)))

(defun aero/delete-this-file ()
  "Delete the current file, and kill the buffer."
  (interactive)
  (or (buffer-file-name) (error "No file is currently being edited"))
  (when (yes-or-no-p (format "Really delete '%s'?" (file-name-nondirectory buffer-file-name)))
    (delete-file (buffer-file-name))
    (kill-current-buffer)))

(defun aero/rename-this-file-and-buffer (new-name)
  "Renames both current buffer and file it's visiting to NEW-NAME."
  (interactive "sNew name: ")
  (let ((name (buffer-name))
        (filename (buffer-file-name)))
    (unless filename
      (error "Buffer '%s' is not visiting a file!" name))
    (if (get-buffer new-name)
        (message "A buffer named '%s' already exists!" new-name)
      (progn
        (rename-file filename new-name 1)
        (rename-buffer new-name)
        (set-visited-file-name new-name)
        (set-buffer-modified-p nil)))))

(defun aero/fill-to-80 ()
  "`fill-paragraph' to 80 columns, regardless of the default."
  (interactive)
  (let ((fill-column 80))
    (fill-paragraph)))

(defun aero/dos2unix ()
  "Converts the current buffer to UNIX file format."
  (interactive)
  (set-buffer-file-coding-system 'undecided-unix nil))
(defun aero/unix2dos ()
  "Converts the current buffer to DOS file format."
  (interactive)
  (set-buffer-file-coding-system 'undecided-dos nil))

(declare-function tramp-cleanup-all-connections "tramp.el")
(defun aero/tramp-buffer-p (buffer)
  (let ((name (buffer-name buffer)))
    (string-match "^\\*tramp" name)))
(defun aero/kill-tramp ()
  "Kill all Tramp connections. Useful for stale connections.
      This function does NOT remove remote buffers, only their connections."
  (interactive)
  (when (require 'tramp nil t)
    (declare-function password-reset "password-cache.el")
    (password-reset)
    (cancel-function-timers 'tramp-timeout-session)
    (declare-function tramp-list-tramp-buffers "tramp.el")
    (dolist (name (tramp-list-tramp-buffers))
      (when (processp (get-buffer-process name))
        (delete-process name)))))

(defun aero/kill-tags ()
  "Kill the currently-loaded TAGS file."
  (interactive)
  (when (get-buffer "TAGS")
    (kill-buffer "TAGS")))

(defun aero/open-emacs-problems ()
  "Open Emacs PROBLEMS file from GitHub mirror."
  (interactive)
  (eww "https://github.com/emacs-mirror/emacs/blob/master/etc/PROBLEMS"))

(defun aero/xdg-open (arg)
  "Pass the specified ARG to \"xdg-open\".

      This can be used to open Nautilus/Finder, the default browser, etc. See \"man
      xdg-open\" for more."
  (interactive (list (read-string "Open: ")))
  (let ((proc
         (cond
          ((system-is-linux)
           "xdg-open")
          ((system-is-mac)
           "open")
          (t
           (user-error "No system process to use on this OS")))))
    (call-process proc nil 0 nil arg)))

(defun aero/browse-url-open (url &optional _ignored)
  "Pass the specified URL to `aero/xdg-open'.

      Ignored arg is due to the way `funcall-interactively' calls stuff."
  (interactive
   (let ((link (and (derived-mode-p 'org-mode)
                    (org-element-context))))
     (if (and link (eq (car link) 'link))
         (list (org-element-property :raw-link link))
       (browse-url-interactive-arg "URL: "))))
  (aero/xdg-open url))

;;;; Et cetera

;; written by github user rompy
(defun aero/smarter-backward-kill-word ()
  "Deletes the previous word, respecting:
  1. If the cursor is at the beginning of line, delete the '\n'.
  2. If there is only whitespace, delete only to beginning of line.
  3. If there is whitespace, delete whitespace and check 4-5.
  4. If there are other characters instead of words, delete one only char.
  5. If it's a word at point, delete it."
  (interactive)
  (if (bolp)
      (delete-char -1)
    (if (string-match-p
         "^[[:space:]]+$" (buffer-substring-no-properties (line-beginning-position) (point)))
        (delete-horizontal-space)
      (when (thing-at-point 'whitespace)
        (delete-horizontal-space))
      (if (thing-at-point 'word)
          (let ((start (car (bounds-of-thing-at-point 'word)))
                (end (point)))
            (if (> end start)
                (delete-region start end)
              (delete-char -1)))
        (delete-char -1)))))

(defun untabify-buffer ()
  (interactive)
  (untabify (point-min) (point-max)))
(defun tabify-buffer ()
  (interactive)
  (tabify (point-min) (point-max)))
(defun indent-buffer ()
  (interactive)
  (indent-region (point-min) (point-max)))

(defun alter-number-at-point (offset)
  (save-excursion
    (skip-chars-backward "0-9")
    (or (looking-at "[0-9]+") (message "No number at point"))
    (replace-match (number-to-string (+ offset (string-to-number (match-string 0)))))))
(defun increment-number-at-point ()
  (interactive)
  (alter-number-at-point 1))
(defun decrement-number-at-point ()
  (interactive)
  (alter-number-at-point -1))

(defun human-date (human-string &optional epoch)
  "Convert HUMAN-STRING to a date string or if EPOCH, seconds.
  Requires the utility date to be installed."
  (with-temp-buffer
    (let ((dateProc
           (if (system-is-mac)
               "gdate"
             "date")))
      (if epoch
          (call-process dateProc nil t nil "-d" human-string "+%s")
        (call-process dateProc nil t nil "-d" human-string)))
    (replace-regexp-in-string "\n\\'" "" (buffer-string))))

(defun day-of-week ()
  "Return the current day of the week."
  (format-time-string "%A"))

(defun day-after (day-name)
  "Return the name of the day following the day given by \\='day-name\\='."
  (format-time-string "%A" (time-add (date-to-time (concat day-name " 00:00")) (* 24 60 60))))

(defun aero/frame-recenter (&optional frame)
  "Center FRAME on the screen.

  FRAME can specify a frame name, a terminal name, or a frame.
  If FRAME is omitted or nil, use currently selected frame."
  (interactive)
  (unless (eq 'maximised (frame-parameter nil 'fullscreen))
    (let* ((frame (or (and (boundp 'frame) frame) (selected-frame)))
           (frame-w (frame-pixel-width frame))
           (frame-h (frame-pixel-height frame))
           (display (frame-parameter frame 'display))
           (monitor-w (display-pixel-width display))
           (monitor-h (display-pixel-height display))
           ;; NS doesn't report menu bar as outside monitor
           (monitor-h
            (if (eq window-system 'ns)
                (- monitor-h 22)
              monitor-h))
           (center (list (/ (- monitor-w frame-w) 2) (/ (- monitor-h frame-h) 2))))
      (apply 'set-frame-position (flatten-list (list frame center))))))

(defun aero/unix-timestamp-to-human (timestamp)
  "Convert a UNIX TIMESTAMP to a human-readable string."
  (interactive (list (read-string "Timestamp: " (thing-at-point 'word))))
  ;; convert from milliseconds if it looks like milliseconds
  (let ((timestamp (if (>= (string-to-number timestamp) 10000000000)
                       (/ (string-to-number timestamp) 1000)
                     (string-to-number timestamp))))
    (message (format-time-string "%Y-%m-%d %H:%M:%S" (seconds-to-time timestamp)))))

(defun aero/toggle-angular-component-file ()
  "Toggle between an Angular component's Typescript and HTML files."
  (interactive)
  (let ((current-file buffer-file-name))
    (when current-file
      (let* ((file-ext (file-name-extension current-file))
             (base-name (file-name-sans-extension current-file))
             (toggle-ext (cond ((string-equal file-ext "html") "ts")
                               ((string-equal file-ext "ts") "html")
                               (t nil)))
             (prefered-filename
              (concat base-name
                      (when (string-equal toggle-ext "ts")
                        ".component")
                      "." toggle-ext)))
        (if (and prefered-filename (file-exists-p prefered-filename))
            (find-file prefered-filename)
          (let ((alternative-filename (concat base-name "." toggle-ext)))
            (if (and toggle-ext (file-exists-p alternative-filename))
                (find-file alternative-filename)
              (message "No corresponding file found for %s" current-file))))))))

(defun aero/org-convert-region-from-markdown (beg end)
  (interactive "r")
  (shell-command-on-region beg end "pandoc -t org" nil t))

(defun aero/open-emacs-config ()
  "Open the main Emacs configuration file."
  (interactive)
  (find-file (expand-file-name "config.el" user-emacs-directory)))

(defun aero/eslint-fix-file ()
  "Run eslint --fix on the current buffer's file."
  (interactive)

  (when (buffer-modified-p)
    (if (y-or-n-p (format "Save file %s? " buffer-file-name))
        (save-buffer)
      (user-error "ESLint refusing to run on a modified buffer")))

  (message "Running ESLint fix...")

  (let* ((default-directory (project-root (project-current)))
         (error-buffer (get-buffer-create "*ESLint Fix Errors*"))
         (exit-code (call-process "npx" nil error-buffer nil
                                  "eslint" "--fix" buffer-file-name)))
    (if (zerop exit-code)
        (progn
          (message "ESLint fix complete")
          (revert-buffer t t t))
      (message "ESLint fix failed with error code %d" exit-code)
      (pop-to-buffer error-buffer))))

(defun aero/prettier-fix-file ()
  "Run prettier --write on the current buffer's file."
  (interactive)
  (when (buffer-modified-p)
    (if (y-or-n-p (format "Save file %s? " buffer-file-name))
        (save-buffer)
      (user-error "Prettier refusing to run on a modified buffer")))
  (message "Running Prettier fix...")
  (let* ((default-directory (project-root (project-current)))
         (error-buffer (get-buffer-create "*Prettier Fix Errors*"))
         (exit-code (call-process "npx" nil error-buffer nil
                                  "prettier" "--write" buffer-file-name)))
    (if (zerop exit-code)
        (progn
          (message "Prettier fix complete")
          (revert-buffer t t t))
      (message "Prettier fix failed with error code %d" exit-code)
      (pop-to-buffer error-buffer))))

(defun aero/make-home ()
  "Run make in home directory.

I use this to run a manual sync on a handful of git repositories,
including this config."
  (interactive)
  (let ((default-directory (expand-file-name "~/")))
    (compile "make")))

(defun aero/docker-restart ()
  "Run \\='make docker-restart\\=' in the home directory.

Runs the \\='docker-restart\\=' target from the same Makefile as
`aero/make-home'."
  (interactive)
  (let ((default-directory (expand-file-name "~/")))
    (compile "make docker-restart")))

(defun aero/tickets ()
  "Run \\='make tickets\\=' in the thornlog directory."
  (interactive)
  (let ((default-directory aero/thornlog-path))
    (compile "make tickets")))


;;; Packaging setup

;;;; GnuTLS

;; Evaluate `gnutls` and disallow TLS connections
(with-eval-after-load 'gnutls
  (eval-when-compile (require 'gnutls))
  (setq gnutls-verify-error t)) ; Do not allow insecure TLS connections.

;;;; Borg

;; Borg is the package manager. It manages each package as a git submodule (a
;; "drone") under `lib/drones/`, which means every package is pinned to an
;; explicit commit, updates show up as reviewable submodule-pointer diffs in git
;; history, and there is no network access or remote code evaluation at init
;; time. This directly addresses the largest security gap this configuration
;; used to have, which was unvetted package updates.

;; Borg derives `borg-drones-directory` from its own location, which would
;; default to `lib/` and sweep in the non-drone submodules `lib/aero-theme`
;; and `lib/borg` itself. We instead keep drones in a
;; dedicated `lib/drones/` subdirectory, via the `borg.drones-directory` git
;; variable rather than an Elisp `setq`, and set it here, before `require`,
;; so `borg-drones-directory`'s `defconst` derives the right value the first
;; time it runs. A `setq` after the fact would only affect this interactive
;; session: `borg-build` clones and compiles a drone in a freshly spawned
;; `emacs -Q --batch` subprocess, which never loads this file and re-derives
;; `borg-drones-directory` from scratch, so only a value visible to `git
;; config` itself, not Elisp session state, is seen there too. Setting it here
;; on every startup keeps this file the single source of truth despite
;; `.git/config` itself not syncing across machines. Borg's other derived
;; locations are computed from the repository root, not the drones directory,
;; so they remain correct under this override.
(let ((default-directory user-emacs-directory))
  (call-process "git" nil nil nil "config" "borg.drones-directory" "lib/drones"))

;; Borg is itself vendored as a submodule at `lib/borg`, so it is added to the
;; load path and required directly rather than bootstrapped from the network.
;; Its only load-time dependencies are built-in Emacs libraries.
(add-to-list 'load-path (expand-file-name "lib/borg" user-emacs-directory))
(require 'borg)

;; These helpers support the `:borg` recipe in the `package!` macro and the
;; startup self-heal below. `aero/borg-drone-names` deliberately uses
;; `borg-do-drones`, which filters submodules by the drones-directory path
;; prefix; the bare `borg-drones` function strips a fixed prefix length from
;; every submodule without filtering and would mangle the non-drone submodules.
;; `aero/borg-drone-present-p` reports whether a drone's source is actually
;; checked out on this machine, and `aero/borg-drone-autoloads-p` whether its
;; autoloads have been generated. `aero/borg-warn-unassimilated` surfaces a
;; non-fatal warning when a declared drone has not been fetched, rather than
;; failing init.
(defun aero/borg-drone-names ()
  "Return the prefix-filtered list of assimilated drone names.
Uses `borg-do-drones', not the bare `borg-drones', which would mangle
submodules outside `borg-drones-directory'."
  (let (names)
    (borg-do-drones (drone) (push drone names))
    (nreverse names)))

(defun aero/borg--skip-dotdirs (subdir)
  "Recursion predicate for `directory-files-recursively': skip dotdirs.
Excludes `.git' and similar from the search, since a drone's Lisp files are
never there."
  (not (string-prefix-p "." (file-name-nondirectory (directory-file-name subdir)))))

(defun aero/borg-drone-present-p (name)
  "Return non-nil if drone NAME is checked out with source present.
Searches recursively: not every drone keeps its Lisp files at its worktree
root, some nest them under a subdirectory like `core/'."
  (let ((dir (borg-worktree name)))
    (and (file-directory-p dir)
         (directory-files-recursively dir "\\.el\\'" nil #'aero/borg--skip-dotdirs))))

(defun aero/borg-drone-registered-p (name)
  "Return non-nil if drone NAME is already a registered git submodule.
Checks `.gitmodules' via `borg-get', independent of whether the worktree
has actually been checked out. This distinguishes a drone that is
registered but not yet initialized -- e.g. one added by a `git pull' that
brought a new `.gitmodules' entry and gitlink without also running
`git submodule update --init' -- from a drone that has never been
declared as a submodule at all. `aero/borg-drone-present-p' alone cannot
tell these apart, since both look like an empty or missing worktree
directory."
  (borg-get name 'path))

(defun aero/borg-drone-autoloads-p (name)
  "Return non-nil if drone NAME already has a generated autoloads file.
Searches recursively for `NAME-autoloads.el', since not every drone's
autoloads land at its worktree root."
  (let ((dir (borg-worktree name)))
    (and (file-directory-p dir)
         (directory-files-recursively
          dir (concat "\\`" (regexp-quote name) "-autoloads\\.el\\'")
          nil #'aero/borg--skip-dotdirs))))

(defun aero/borg-warn-unassimilated (name)
  "Warn that drone NAME is declared but not checked out on this machine."
  (display-warning
   'borg
   (format "Drone `%s' is declared but not checked out. Run `make sync' to fetch it."
           name)
   :warning))

;; Borg owns autoloads and, through `make borg-build`, byte compilation. The
;; self-heal below generates autoloads for any present drone that lacks them,
;; which is dependency-free and therefore safe regardless of load order. It
;; deliberately does not byte-compile at startup: `make borg-build` does that
;; with every drone already on the load path, and Emacs's JIT makes the
;; resulting `.elc` files native on first load. A drone that has not been built
;; yet simply loads from source. This also means a machine that has pulled new
;; drone source heals itself on the next startup, with no network access.
;; Finally `borg-initialize` activates every present, non-disabled drone by
;; adding it to the load path and loading its autoloads.
(borg-do-drones (drone)
  (when (and (aero/borg-drone-present-p drone)
             (not (aero/borg-drone-autoloads-p drone)))
    (borg-update-autoloads drone)))
(borg-initialize)

;; Borg assumes every submodule is a drone living directly under
;; `borg-drones-directory`. The no-argument form of `borg-drones` relies on that
;; assumption: it strips a fixed prefix length from every submodule path without
;; filtering, so in this configuration, where `lib/borg` and `lib/aero-theme`
;; are submodules outside `lib/drones/`, it returns garbage
;; and even errors on paths shorter than the prefix. Only one Borg function
;; depends on this no-argument form, `borg-remove`; everything else uses the
;; prefix-filtered `borg-drones 'raw`. This advice reroutes the no-argument call
;; through that same filtered path, which is what it should have returned, so
;; `borg-remove` and any future caller work correctly without us having to
;; flatten the submodule layout.
(define-advice borg-drones (:around (orig &optional include-variables) aero/prefix-safe)
  "Make the no-argument `borg-drones' filter submodules by the drones-directory prefix."
  (if include-variables
      (funcall orig include-variables)
    (mapcar #'car (funcall orig 'raw))))

;;;;; Assimilation helpers

;; Adding a package to Borg is a deliberate, committed act, never something that
;; happens at load time. These helpers make that act ergonomic while keeping it
;; secure. The guiding idea is clone-before-build: source is placed on disk and
;; can be inspected before any of its code is allowed to run, which is also
;; where a future diff-audit step would slot in.

;; `aero/borg-package-requires` reads a drone's dependencies from the
;; `Package-Requires` header in its source, scanning every non-generated Emacs
;; Lisp file because the declaring file is not always named after the drone.
;; `aero/borg-dep-status` classifies each dependency as Emacs itself, an
;; existing drone, otherwise available (built-in), or missing. We read dependencies from local source
;; rather than an external database, so `epkg` is not needed and is deliberately
;; not used.
(defun aero/borg-package-requires (name)
  "Return the merged Package-Requires of drone NAME as a list of (DEP VERSION).
Scans every non-generated Emacs Lisp file in the drone, since the file that
declares the requirements is not always named after the drone."
  (require 'lisp-mnt)
  (let ((dir (borg-worktree name))
        (reqs '()))
    (when (file-directory-p dir)
      (dolist (file (directory-files dir t "\\`[^.].*\\.el\\'"))
        (unless (string-match-p "\\(?:-autoloads\\|-pkg\\|-tests?\\)\\.el\\'" file)
          (with-temp-buffer
            (insert-file-contents file)
            (dolist (req (ignore-errors (lm-package-requires)))
              (unless (assq (car req) reqs)
                (push req reqs)))))))
    (nreverse reqs)))

(defun aero/borg-dep-status (dep)
  "Classify dependency DEP (a symbol): `emacs', `drone', `present', or `missing'."
  (cond
   ((eq dep 'emacs) 'emacs)
   ((member (symbol-name dep) (aero/borg-drone-names)) 'drone)
   ((locate-library (symbol-name dep)) 'present)
   (t 'missing)))

(defun aero/borg--insert-deps (name &optional added)
  "Insert NAME's dependency lines at point.
Names in ADDED are flagged as assimilated during the current run."
  (let ((reqs (aero/borg-package-requires name)))
    (if (null reqs)
        (insert "  (no dependencies declared)\n")
      (dolist (req reqs)
        (let* ((dep (car req))
               (ver (cadr req))
               (dn (symbol-name dep))
               (status (aero/borg-dep-status dep)))
          (insert (format "  %-22s %-9s %s\n"
                          dep (or ver "")
                          (cond ((eq status 'emacs) "Emacs itself")
                                ((member dn added) "drone (added this run)")
                                ((eq status 'drone) "assimilated drone")
                                ((eq status 'present) "available (built-in)")
                                (t "MISSING -- needs assimilation")))))))))

(defun aero/borg-describe-deps (name)
  "Display drone NAME's dependency tree with each dependency's status."
  (interactive (list (completing-read "Drone: " (aero/borg-drone-names) nil t)))
  (with-current-buffer (get-buffer-create (format "*borg-deps: %s*" name))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "Dependencies for drone `%s'\n\n" name))
      (aero/borg--insert-deps name)
      (goto-char (point-min))
      (special-mode))
    (display-buffer (current-buffer))))

;; `borg-build` run interactively returns as soon as its compilation process
;; starts; the drone is only activated (put on `load-path', autoloads loaded)
;; from that process's sentinel once the build finishes. Anything that needs
;; the drone loadable right after, like the `use-package' call in `package!',
;; would race the sentinel and fail with "Cannot load". This helper blocks
;; until the build exits, then activates explicitly (idempotent) so the
;; drone is always loadable on return.
(defun aero/borg-build-and-activate (name)
  "Build drone NAME, wait for the build to finish, then activate it."
  (borg-build name)
  (when-let* ((proc (get-buffer-process "*Borg Build*")))
    (while (process-live-p proc)
      (accept-process-output proc 0.2)))
  (borg-activate name))

;; `aero/borg-activate-package` closes the gap between "drone is built" and
;; "package is actually loaded". The `:borg` branch of `package!` takes its
;; warn-only path the first time it is evaluated, before the drone exists on
;; disk, so the `use-package` call inside it never ran. Once the drone is
;; built, re-evaluating that same top-level form is what actually activates
;; it; this finds the form for NAME in config.el and evals it, so callers
;; do not have to go back and do that step by hand.
(defun aero/borg-activate-package (name)
  "Re-evaluate NAME's `package!' form in config.el to activate it.
Locates the top-level `(package! NAME :borg ...)' form and evals it in
place, since the first evaluation (before the drone was assimilated) took
the not-checked-out warning branch instead of loading the package."
  (with-current-buffer (find-file-noselect (expand-file-name "config.el" user-emacs-directory))
    (save-excursion
      (goto-char (point-min))
      (if (re-search-forward (format "^(package! %s\\_>" (regexp-quote name)) nil t)
          (let ((beg (match-beginning 0)))
            (goto-char beg)
            (forward-sexp)
            (eval-region beg (point))
            (message "Activated `%s'." name))
        (message "No `package!' form for `%s' found in config.el; add one and eval it." name)))))

;; `aero/melpa-lookup-recipe` resolves a bare package name to a git URL by
;; fetching a single recipe file from MELPA's raw GitHub content, rather than
;; depending on a local recipe-repository checkout. It is the mechanism that
;; lets the `:borg` recipe below do MELPA lookups for a name with no target
;; given.
;; MELPA's recipe repository is consulted only for the git host/repo it
;; names; it is never treated as a source of code to run.
(defconst aero/melpa-recipe-url-format
  "https://raw.githubusercontent.com/melpa/melpa/master/recipes/%s"
  "Format string for a single MELPA recipe file's raw URL, given a package name.")

(defun aero/melpa-lookup-recipe (name)
  "Look up NAME in MELPA's recipe repository and return a git URL, or nil.
Fetches only the single `recipes/NAME' file over HTTP.  Returns nil if NAME
has no MELPA recipe, or its recipe does not use a Git-based fetcher."
  (ignore-errors
    (let ((buf (url-retrieve-synchronously
                (format aero/melpa-recipe-url-format name) t t 10)))
      (when buf
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-min))
              (when (looking-at-p "HTTP/[0-9.]+ 200")
                (re-search-forward "\r?\n\r?\n")
                (let* ((plist (cdr (read (current-buffer))))
                       (fetcher (plist-get plist :fetcher)))
                  (pcase fetcher
                    ('git (plist-get plist :url))
                    ('github (format "https://github.com/%s.git" (plist-get plist :repo)))
                    ('gitlab (format "https://gitlab.com/%s.git" (plist-get plist :repo)))
                    ('codeberg (format "https://codeberg.org/%s.git" (plist-get plist :repo)))
                    ('sourcehut (format "https://git.sr.ht/%s" (plist-get plist :repo)))))))
          (kill-buffer buf))))))

;; `aero/borg-resolve-target` is the DWIM step: it takes whatever was written
;; after `:borg' (or, if nothing was written, the package's own name) and
;; decides what kind of thing it is. A scheme prefix or `git@host:' form is
;; already a git URL and passes through unchanged; a three-segment slug whose
;; first segment looks like a domain (`gitlab.com/owner/repo') gets `https://'
;; prepended; a bare two-segment `owner/repo' slug is assumed to be GitHub;
;; anything else is treated as a package name and looked up on MELPA.
;; Every borg-built drone generates its own `NAME-autoloads.el' (and
;; sometimes other build byproducts, e.g. a compiled `.info' manual) that
;; upstream never tracks. Without `ignore = untracked', the outer repo's `git status'
;; reports the submodule as "modified" for content that was never meant to
;; be committed. `evil-org-mode' and `lib/borg' already carry this setting;
;; every drone assimilated through the functions below gets it too, so this
;; stops being a one-off fix per drone.
(defun aero/borg-ignore-untracked (name)
  "Set `submodule.NAME.ignore' to \"untracked\" in .gitmodules."
  (let ((default-directory borg-top-level-directory))
    (borg--call-git name "config" "-f" ".gitmodules"
                    (format "submodule.%s.ignore" name) "untracked")))

(defun aero/borg-resolve-target (name target)
  "Resolve TARGET, or NAME if TARGET is nil, to a git URL.
Returns nil if TARGET cannot be resolved to a usable git URL."
  (let* ((s (or target name))
         (segments (split-string s "/" t)))
    (cond
     ((string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*://" s) s)
     ((string-match-p "\\`[^/@]+@[^/:]+:" s) s)
     ((and (= (length segments) 3) (string-match-p "\\." (nth 0 segments)))
      (concat "https://" s))
     ((= (length segments) 2)
      (format "https://github.com/%s.git" s))
     (t (aero/melpa-lookup-recipe s)))))

;;;;; Drone build policy

;; Borg reads two kinds of per-drone build policy from `.gitmodules`:
;; `load-path` (which directories of the drone go on `load-path` and get
;; compiled) and `no-byte-compile` (files to skip). `.gitmodules` is committed,
;; so a fresh machine builds from it, but it is easy to forget and invisible to
;; anyone reading this file. So the policy is declared on the `package!` form
;; instead,
;;
;;     (package! vertico :borg "minad/vertico"
;;       :borg-load-path ("." "extensions"))
;;
;; and the helpers below write it through to `.gitmodules`. `:borg-load-path`
;; lists directories relative to the drone. `:borg-compile` is an allowlist of
;; files to compile: every other `.el` file in the drone's load-path directories
;; is written to `no-byte-compile`. Without it Borg compiles every `.el` file in
;; those directories except tests and `-pkg.el` files. A drone that declares
;; neither keyword keeps Borg's defaults and its `.gitmodules` entries are left
;; alone. `aero/borg-sync-policy` rewrites `.gitmodules` to match, and Emacs
;; warns after startup when the two disagree.
(defvar aero/borg-policy nil
  "Alist of (NAME . PLIST) declared by `package!' :borg forms.
PLIST may hold :load-path, a list of directories, and :compile, a list of
files.  Both are relative to the drone's worktree.")

(defun aero/borg-declare-policy (name policy)
  "Record POLICY, a plist, as the declared build policy of drone NAME."
  (when policy
    (setf (alist-get name aero/borg-policy nil nil #'equal) policy)))

(defun aero/borg--parse-args (args)
  "Split ARGS, the forms after `:borg' in a `package!' form, into three parts.
Return (TARGET POLICY BODY).  TARGET is the optional fetch target written
directly after `:borg', POLICY is a plist built from `:borg-load-path' and
`:borg-compile', and BODY is everything else, for `use-package'."
  (let (target policy body)
    (cond ((eq (car args) t) (pop args))
          ((and args (not (keywordp (car args)))) (setq target (pop args))))
    (while args
      (let ((a (pop args)))
        (cond ((eq a :borg-load-path) (setq policy (plist-put policy :load-path (pop args))))
              ((eq a :borg-compile) (setq policy (plist-put policy :compile (pop args))))
              (t (push a body)))))
    (list target policy (nreverse body))))

(defun aero/borg--policy-dirs (name)
  "Return the load-path directories of drone NAME relative to its worktree."
  (or (plist-get (cdr (assoc name aero/borg-policy)) :load-path)
      (mapcar (lambda (d) (file-relative-name d (borg-worktree name)))
              (borg-load-path name))))

(defun aero/borg--policy-wanted (name)
  "Return the `.gitmodules' values that NAME's declared policy requires.
The result is an alist of (VARIABLE . VALUES).  The allowlist can only be
turned into `no-byte-compile' entries once the drone is checked out."
  (let* ((policy (cdr (assoc name aero/borg-policy)))
         (paths (plist-get policy :load-path))
         (allow (plist-get policy :compile))
         (topdir (borg-worktree name))
         wanted)
    (when paths (push (cons 'load-path paths) wanted))
    (when (and allow (file-directory-p topdir))
      (let (skip)
        (dolist (dir (aero/borg--policy-dirs name))
          (let ((abs (expand-file-name dir topdir)))
            (when (file-directory-p abs)
              (dolist (file (directory-files abs t "\\.el\\'"))
                (let ((rel (file-relative-name file topdir)))
                  (unless (or (member rel allow)
                              (string-match-p "\\(?:-autoloads\\|-pkg\\|-tests?\\)\\.el\\'" rel))
                    (push rel skip)))))))
        (push (cons 'no-byte-compile (sort skip #'string<)) wanted)))
    (nreverse wanted)))

(defun aero/borg--git-config (&rest args)
  "Run `git config -f .gitmodules ARGS' at the top level, return the exit code."
  (let ((default-directory borg-top-level-directory))
    (apply #'call-process "git" nil nil nil "config" "-f" ".gitmodules" args)))

(defun aero/borg-apply-policy (name)
  "Write drone NAME's declared policy into `.gitmodules'.
Return non-nil if anything changed.  Only variables the policy declares are
touched."
  (let (changed)
    (dolist (pair (aero/borg--policy-wanted name))
      (let ((var (symbol-name (car pair)))
            (key (format "submodule.%s.%s" name (car pair))))
        (unless (equal (cdr pair) (borg-get-all name var))
          (aero/borg--git-config "--unset-all" key)
          (dolist (v (cdr pair))
            (aero/borg--git-config "--add" key v))
          (setq changed t))))
    changed))

(defun aero/borg-sync-policy ()
  "Make `.gitmodules' match the policy declared in config.el.
Commit `.gitmodules' afterwards: a fresh machine builds from it."
  (interactive)
  (let (done)
    (dolist (entry aero/borg-policy)
      (when (and (aero/borg-drone-registered-p (car entry))
                 (aero/borg-apply-policy (car entry)))
        (push (car entry) done)))
    (message "Borg policy: updated %s" (if done (string-join (nreverse done) ", ") "nothing"))))

(defun aero/borg-policy-drift ()
  "Return the drones whose declared policy differs from `.gitmodules'."
  (let (drift)
    (borg-do-drones (d)
      (when (and (assoc d aero/borg-policy)
                 (seq-some (lambda (pair) (not (equal (cdr pair) (borg-get-all d (car pair)))))
                           (aero/borg--policy-wanted d)))
        (push d drift)))
    (nreverse drift)))

(defun aero/borg-warn-policy-drift ()
  "Warn when a drone's declared policy and `.gitmodules' disagree."
  (when-let* ((drift (aero/borg-policy-drift)))
    (display-warning
     'borg
     (format "Declared policy differs from .gitmodules for: %s.  Run `M-x aero/borg-sync-policy' and commit .gitmodules."
             (string-join drift ", "))
     :warning)))

(unless noninteractive
  (add-hook 'after-init-hook #'aero/borg-warn-policy-drift))

;; `aero/borg-init-drone` handles the other way a drone can be missing from
;; disk: already a registered submodule (a `.gitmodules' entry and gitlink
;; committed, most often by a `git pull' that brought in a new drone) but
;; never checked out on this machine. That pointer was already reviewed and
;; approved at the commit that added it, so there is nothing left to confirm;
;; this just runs the git equivalent of `git submodule update --init' to
;; materialize it, then builds and activates it the same way
;; `aero/borg-ensure-assimilated' does after a fresh assimilation.
(defun aero/borg-init-drone (name)
  "Check out already-registered but not-yet-initialized drone NAME.
NAME must already be a registered submodule (see
`aero/borg-drone-registered-p'). Runs `git submodule update --init' for
NAME's path, then builds and activates it via `aero/borg-build-and-activate'.
Returns non-nil if the drone ended up present."
  (let ((default-directory borg-top-level-directory))
    (borg--call-git name "submodule" "update" "--init" "--"
                    (file-relative-name (borg-worktree name) borg-top-level-directory)))
  (when (aero/borg-drone-present-p name)
    (aero/borg-build-and-activate name)
    t))

;; `aero/borg-ensure-assimilated` is what the `:borg' recipe in `package!'
;; calls when a drone is declared, not yet present, AND not already a
;; registered submodule (see `aero/borg-drone-registered-p'; the registered
;; case goes to `aero/borg-init-drone' instead, with no prompt). It resolves
;; the target to a URL, asks for one confirmation, and if approved
;; assimilates and builds in place so the `use-package' call right after it
;; in the same expansion runs immediately, with no separate re-eval step
;; needed. It only acts when Emacs is interactive: a fresh machine's batch
;; `make init' load must not block on `y-or-n-p' or start fetching over the
;; network on its own, so it silently no-ops in batch and leaves the caller
;; to fall back to `aero/borg-warn-unassimilated', same as before this
;; existed. When the answer is "no", it messages the resolved name and URL
;; so a session that evaluates many `package!' forms at once can scan
;; `*Messages*' afterward for exactly what still needs attention.
(defun aero/borg-ensure-assimilated (name &optional target)
  "Assimilate and build drone NAME, resolving TARGET (or NAME) to a git URL.
No-op when Emacs is not interactive.  Prompts for confirmation before
fetching or building anything.  Returns non-nil if the drone was built."
  (unless noninteractive
    (let ((url (aero/borg-resolve-target name target)))
      (cond
       ((not url)
        (message "borg: could not resolve a git URL for `%s' from `%s'; assimilate manually with `aero/borg-assimilate'."
                 name (or target name))
        nil)
       ((y-or-n-p (format "Assimilate and build `%s' from %s? " name url))
        (borg-assimilate name url t)
        (aero/borg-ignore-untracked name)
        (aero/borg-apply-policy name)
        (aero/borg-build-and-activate name)
        t)
       (t
        (message "borg: skipped `%s' (%s) -- not assimilated.  Re-eval the `package!' form to retry."
                 name url)
        nil)))))

;; `aero/borg-assimilate` ties this together. It registers the target and each
;; missing dependency as a submodule and places their source on disk without
;; building or activating them, so none of their code runs. It then shows a
;; report and only builds and activates after explicit confirmation, leaving a
;; window to inspect the cloned source. It uses `borg-assimilate` with its
;; `partially` argument for the no-build registration step, and `borg-build` for
;; the deferred build. Activation re-evaluates each added drone's `package!`
;; form via `aero/borg-activate-package`, so this single call is enough to go
;; from a declared-but-absent drone to a fully loaded package.
(defun aero/borg-assimilate (name url)
  "Assimilate drone NAME from URL together with its missing dependencies.
Register NAME and each missing dependency as a submodule and place their
source on disk WITHOUT building or activating them, so none of their code
runs.  Show a report, then build and activate only after confirmation,
leaving a window to inspect the cloned source first.  Dependencies are read
from each package's Package-Requires header; URLs are entered at the prompt."
  (interactive (list (read-string "Package name: ")
                     (read-string "Git URL: ")))
  (let ((added '())
        (queue (list (cons name url))))
    (while queue
      (pcase-let ((`(,n . ,u) (pop queue)))
        (unless (aero/borg-drone-present-p n)
          (borg-assimilate n u t)
          (aero/borg-ignore-untracked n)
          (aero/borg-apply-policy n)
          (push n added))
        (dolist (req (aero/borg-package-requires n))
          (let ((dep (symbol-name (car req))))
            (when (and (eq (aero/borg-dep-status (car req)) 'missing)
                       (not (assoc dep queue))
                       (not (member dep added)))
              (if (y-or-n-p (format "`%s' needs missing dependency `%s'.  Assimilate it too? "
                                    n dep))
                  (push (cons dep (read-string (format "Git URL for %s: " dep))) queue)
                (message "Skipping `%s'; the build may fail until it is assimilated." dep)))))))
    (with-current-buffer (get-buffer-create (format "*borg-assimilate: %s*" name))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Assimilation report for `%s'\n\n" name))
        (insert "Added this run (source on disk, NOT yet built):\n")
        (if added
            (dolist (a (reverse added))
              (insert (format "  + %-22s %s\n" a (borg-worktree a))))
          (insert "  (none -- already present)\n"))
        (insert (format "\nDependency tree for `%s':\n" name))
        (aero/borg--insert-deps name added)
        (insert "\nNothing has run yet. Inspect the source above before continuing.\n")
        (goto-char (point-min))
        (special-mode))
      (display-buffer (current-buffer)))
    (if (yes-or-no-p "Source is on disk; nothing has run. Build and activate now? ")
        (dolist (a (reverse added))
          (aero/borg-build-and-activate a)
          (aero/borg-activate-package a))
      (message "Left %d package(s) unbuilt for inspection. Use borg-build, or borg-remove to undo."
               (length added)))))

;;;;; Bulk assimilation (temporary)

;; TEMPORARY: exists only for the straight-to-Borg migration, remove it when
;; the migration ends. `aero/borg-bulk-assimilate` replaces one prompt per drone
;; with two prompts in total. It reads every `(package! NAME :borg ...)` form
;; from this file, keeps the drones that are not on disk yet (or only those
;; named), and shows each drone's URL before asking once whether to clone them.
;; Cloning runs none of their code. It then shows the commit each clone landed
;; on, so the code can be inspected, and asks once more before building and
;; activating anything.
(defun aero/borg--config-drone-forms ()
  "Return (NAME TARGET POLICY) for each `(package! NAME :borg ...)' in config.el."
  (let (out)
    (with-temp-buffer
      (insert-file-contents (expand-file-name "config.el" user-emacs-directory))
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*(package! \\([^ \n]+\\)[ \t\n]+:borg\\_>" nil t)
        (goto-char (match-beginning 0))
        (let ((form (read (current-buffer))))
          (pcase-let ((`(,target ,policy ,_) (aero/borg--parse-args (nthcdr 3 form))))
            (push (list (symbol-name (nth 1 form)) target policy) out)))))
    (nreverse out)))

(defun aero/borg-bulk-assimilate (&optional names)
  "TEMPORARY.  Clone, then build, every missing drone declared in config.el.
With NAMES, a list of drone names, only handle those.  Ask once before
cloning and once before building."
  (interactive)
  (let* ((todo (seq-remove
                (lambda (f)
                  (or (aero/borg-drone-present-p (car f))
                      (aero/borg-drone-registered-p (car f))
                      (and names (not (member (car f) names)))))
                (aero/borg--config-drone-forms)))
         (plan (mapcar (lambda (f)
                         (list (car f) (aero/borg-resolve-target (car f) (nth 1 f)) (nth 2 f)))
                       todo))
         (unresolved (seq-remove #'cadr plan))
         added failed)
    (when unresolved
      (user-error "No git URL for: %s" (string-join (mapcar #'car unresolved) ", ")))
    (unless plan
      (user-error "Nothing to assimilate"))
    (with-current-buffer (get-buffer-create "*borg-bulk*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Drones to clone (%d).  Cloning runs none of their code.\n\n" (length plan)))
        (dolist (p plan) (insert (format "  %-28s %s\n" (car p) (cadr p))))
        (goto-char (point-min))
        (special-mode))
      (display-buffer (current-buffer)))
    (when (yes-or-no-p (format "Clone these %d drones? " (length plan)))
      (pcase-dolist (`(,name ,url ,policy) plan)
        (condition-case err
            (progn
              (aero/borg-declare-policy name policy)
              (borg-assimilate name url t)
              (aero/borg-ignore-untracked name)
              (aero/borg-apply-policy name)
              (push name added))
          (error (push (cons name (error-message-string err)) failed))))
      (setq added (nreverse added))
      (with-current-buffer (get-buffer-create "*borg-bulk*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "Cloned %d, nothing built or run yet.\n\n" (length added)))
          (dolist (n added)
            (insert (format "  %-28s %s\n" n
                            (let ((default-directory (borg-worktree n)))
                              (string-trim (shell-command-to-string
                                            "git log -1 --format='%h %cs %s'"))))))
          (when failed
            (insert "\nFailed:\n")
            (dolist (f failed) (insert (format "  %-28s %s\n" (car f) (cdr f)))))
          (goto-char (point-min))
          (special-mode)))
      (when (and added (yes-or-no-p (format "Build and activate these %d drones? " (length added))))
        (dolist (n added)
          (aero/borg-build-and-activate n)
          (aero/borg-activate-package n)))
      (list :added added :failed failed))))

;;;; Use-package

(require 'use-package)

;; If we're byte-compiling something, only expand minimally

(eval-when-compile
  (defvar use-package-expand-minimally)
  (defvar use-package-compute-statistics)
  (defvar use-package-minimum-reported-time)
  (defvar use-package-verbose)
  (defvar package-native-compile))
(setq use-package-expand-minimally byte-compile-current-file
      use-package-compute-statistics nil ; t then `use-package-report' to find packages not used
      package-native-compile t ; compile when installing (not sure if this works)
      use-package-minimum-reported-time 0.1)

;; If we're using `--debug-init`, make package loading verbose.
(setq use-package-verbose init-file-debug)

;;;; Compatibility shims

;; Functions that may be missing from the current Emacs build but required by
;; packages tracking the bleeding edge of Emacs development.

;; Added in Emacs 31.1+; vertico and others use it before it landed in all builds.
(unless (fboundp 'set-local)
  (defun set-local (variable value)
    "Set VARIABLE's buffer-local value to VALUE."
    (set (make-local-variable variable) value)))

;;;; Custom package macro

;; The rest of the config uses this custom `package!` macro to abstract away
;; some internals that have changed in the past and may change again (such as
;; the package manager).
(defmacro package! (package recipe &rest body)
  "Configure PACKAGE with `use-package', getting it according to RECIPE.

Example:

    (package! vertico :borg \"minad/vertico\"
      :borg-load-path (\".\" \"extensions\")
      :commands (vertico-mode))

  If the RECIPE is :builtin, :local or :subpackage, nothing is fetched and only BODY is passed to
  `use-package'.  :builtin is for packages within Emacs, :local for user packages which exist locally
  and may require a :load-path for `use-package' to load properly, and :subpackage for a package that
  lives inside another package's drone.  :localpackage is like :local but adds lib/localpackages to
  the load path.

  If the RECIPE is :borg, the package is a Borg drone (a git submodule under lib/drones/). Borg has
  already set up its load path and autoloads during init. If the drone is not checked out on this
  machine, one of two things happens. If it is already a registered submodule (a `.gitmodules' entry
  and gitlink exist, most often because a `git pull' brought in a new drone without also running
  `git submodule update --init'), it is silently checked out, built, and activated: that commit was
  already the point of review, so no further confirmation is asked. Otherwise it is a genuinely new,
  undeclared drone, and if Emacs is interactive, a target is resolved and, on confirmation, the drone
  is assimilated and built before BODY is passed to `use-package'. The target is an optional value
  written directly after :borg, and is not a keyword: a git URL, an `owner/repo' slug, a
  host-qualified slug (`gitlab.com/owner/repo'), or a bare package name to look up on MELPA. If
  :borg is bare, or given as `:borg t', the package's own name is used as that lookup key. If
  resolution fails, the answer is declined, or Emacs is not interactive, a warning is issued rather
  than failing.

  A :borg form also accepts two build-policy keywords, removed from BODY before `use-package' sees
  them: :borg-load-path, a list of directories of the drone to put on `load-path' and compile, and
  :borg-compile, an allowlist of files to compile.  See \"Drone build policy\" above.

  If the BODY contains the keyword :disabled, the package is completely ignored, with an expansion
  indicating the package has been disabled.

  Usage of this macro allows simplified refactoring when changing packaging systems, as Aero is wont
  to do every few years."
  (declare (indent defun)) ; indent like use-package

  (cond
   ((memq :disabled body)
    (format "%s :disabled by Aero package!" package))

   ((memq recipe '(:builtin :local :subpackage))
    `(use-package ,package ,@body))

   ((equal recipe :localpackage)
    `(use-package ,package :load-path "lib/localpackages" ,@body))

   ;; Borg drone: configure an already-assimilated submodule, assimilating it first if needed. Borg
   ;; has set up the load path and autoloads during init, so only BODY is handed to `use-package'.
   ;; An optional non-keyword value directly after :borg is the fetch target (URL, slug, or bare
   ;; name to look up on MELPA); bare :borg or `:borg t' uses the package's own name as that lookup
   ;; key. When the drone is missing, `aero/borg-drone-registered-p' picks the right path: already
   ;; registered (e.g. a submodule a `git pull' just added) silently self-heals via
   ;; `aero/borg-init-drone', no prompt; genuinely new goes through `aero/borg-ensure-assimilated',
   ;; which only takes action when Emacs is interactive. This is always safe to eval: already-present
   ;; drones skip straight to `use-package', and batch loads (fresh machine, `make init') fall
   ;; straight to the warning below.
   ((equal recipe :borg)
    (pcase-let ((`(,target ,policy ,body) (aero/borg--parse-args body)))
      `(progn
         (aero/borg-declare-policy ,(symbol-name package) ',policy)
         (unless (aero/borg-drone-present-p ,(symbol-name package))
           (if (aero/borg-drone-registered-p ,(symbol-name package))
               (aero/borg-init-drone ,(symbol-name package))
             (aero/borg-ensure-assimilated ,(symbol-name package) ,target)))
         (if (aero/borg-drone-present-p ,(symbol-name package))
             (use-package ,package ,@body)
           (aero/borg-warn-unassimilated ,(symbol-name package))))))

   (t (error "package!: unknown recipe %S for %s" recipe package))))


;;; Core setup (prelude)

;; I use "prelude" here as a nod to earlier iterations of this configuration,
;; where the core setup lived in a prelude file, meaning it was required to
;; setup important functionality. The name is only tangentially related to the
;; Prelude configuration distribution, the two usages are cognate.

;;;; Treesitter initialization

;; To ensure we can use this easily later, require treesitter as long as it's
;; available and wanted. See Treesitter (*Treesitter) section for the full
;; config.

(and (and (treesitterp)
          (functionp 'module-load)
          (bound-and-true-p module-file-suffix))
     (require 'treesit nil t))

;;;; Library requirements

(package! dash :borg "magnars/dash.el")
(package! async :borg "jwiegley/emacs-async" :commands (async-save)) ; required by org-download

;; Borg does not install dependencies, so each library another package requires
;; is a drone of its own. They are deferred: Borg puts them on the load path
;; and the packages that need them `require` them.

(package! annalist :borg "noctuid/annalist.el" :defer t)
(package! cond-let :borg "tarsius/cond-let" :defer t)
(package! elisp-refs :borg "Wilfred/elisp-refs" :defer t)
(package! emacsql :borg "magit/emacsql" :defer t)
(package! f :borg "rejeep/f.el" :defer t)
(package! frame-local :borg "sebastiencs/frame-local" :defer t)
(package! fringe-helper :borg "nschum/fringe-helper.el" :defer t)
(package! goto-chg :borg "emacs-evil/goto-chg" :defer t)
(package! hcl-mode :borg "hcl-emacs/hcl-mode" :defer t)
(package! ht :borg "Wilfred/ht.el" :defer t)
(package! llama :borg "tarsius/llama" :defer t)
(package! posframe :borg "tumashu/posframe" :defer t)
(package! queue :borg "emacs-straight/queue" :defer t)
(package! s :borg "magnars/s.el" :defer t)
(package! ts :borg "alphapapa/ts.el" :defer t)
(package! with-editor :borg "magit/with-editor" :defer t)

;; JSONRPC is used by Eglot, Dape, Copilot and others. It is builtin, but we
;; want to stop logging everything as a performance optimization.

(package! jsonrpc :builtin
  :config
  ;; Don't waste time logging events
  (fset #'jsonrpc--log-event #'ignore))

;;;; PATH from shell

;; We only really need this in MacOS, grabbing environment variables from the
;; default shell

(package! exec-path-from-shell :borg "purcell/exec-path-from-shell"
  :when (or (memq window-system '(mac ns x)) (daemonp))
  :config
  (dolist (var '("PATH" "SSH_AUTH_SOCK" "SSH_AGENT_PID" "GPG_AGENT_INFO"
                 "LANG" "LC_CTYPE" "NIX_SSL_CERT_FILE" "NIX_PATH"
                 "MANPATH" "INFOPATH" "HOMEBREW_PREFIX"
                 "HOMEBREW_CELLAR" "HOMEBREW_REPOSITORY"))
    (add-to-list 'exec-path-from-shell-variables var))
  (exec-path-from-shell-initialize))


;;; Foundational functionality

;;;; Keybindings

;;;;; Which-key

;; Gives us a variety of menus for keybindings, and integrates nicely with
;; General

(package! which-key :builtin
  :defines which-key-mode
  :config
  (which-key-mode)
  (setq which-key-special-keys '("SPC" "TAB" "RET" "ESC" "DEL")))

;;;;; General

;; The vast majority of keybindings are set up with General. A lot of this could
;; be done almost as easily with regular keybinding, but General gives us an
;; easier time setting up a leader key and better which-key integration.

;; Most bindings will fall under the `SPC` leader key, so we generate a macro
;; called `aero-leader-def` to make it easier for other packages to add their
;; own bindings under this leader. For mode-specific keybindings, we use `SPC ,`
;; as the leader, and a corresponding `aero-mode-leader-def` to suit.

;; From there, we set up all the main keybindings.

(package! general :borg "noctuid/general.el"
  :functions (general-define-key aero-leader-def aero-mode-leader-def)
  :init
  (setq-default general-override-states
                '(insert hybrid normal visual motion operator replace))

  (general-create-definer aero-leader-def
    :states '(normal visual emacs motion)
    :keymaps 'override
    :prefix "SPC"
    :non-normal-prefix "C-SPC")

  (general-create-definer aero-mode-leader-def
    :states '(normal visual emacs motion)
    :keymaps 'override
    :prefix "SPC ,")

  :config
  (general-define-key
   :states '(normal visual motion)
   :keymaps 'override
   :prefix "SPC"
   :non-normal-prefix "C-SPC"
   "" nil)

  (general-def
    (kbd "C-h") 'delete-backward-char
    (kbd "C-w") 'aero/smarter-backward-kill-word
    (kbd "M-TAB") 'aero/alternate-buffer
    (kbd "C-RET") 'aero/browse-url-open)

  ;; Ensure keyboard quit does what we want
  (global-set-key [remap keyboard-quit] #'aero/keyboard-quit-context)

  (general-define-key
   :states '(normal visual motion)
   :keymaps 'override
   :prefix "SPC"
   "fW" 'evil-write-all
   "w/" '(evil-window-vsplit :wk "split vertical")
   "w-" '(evil-window-split :wk "split horizontal")
   "cm" 'evil-make)

  (general-define-key
   :states '(normal insert motion)
   :keymaps 'override
   :prefix ","
   "" nil)

  (general-define-key
   :states '(normal insert motion)
   :keymaps 'override
   :prefix "SPC"
   :non-normal-prefix "C-SPC"
   "" nil

   ;; independent keys
   "SPC" 'execute-extended-command
   "TAB" '(aero/alternate-buffer :wk "alternate buffer")
   (kbd "ESC") 'keyboard-quit
   (kbd "C-g") 'keyboard-quit
   (kbd "<pause>") 'keyboard-quit
   "'" 'eshell
   "\"" '(aero/eshell-new :wk "eshell-new")
   ":" 'eval-expression
   ";" 'aero/comment-dwim
   "!" 'shell-command
   "=" 'quick-calc

   "," '(:ignore t :wk "mode") ; reserved for mode-specific

   "e" '(:ignore t :wk "errors")
   "ed" 'toggle-debug-on-error
   "eq" 'toggle-debug-on-quit

   "T TAB" 'tab-recent
   "T" '(:ignore t :wk "tab")
   "Tn" 'tab-next
   "Tp" 'tab-previous
   "Tk" 'tab-close
   "T," 'tab-rename
   "Tc" '(tab-new :wk "create tab")
   "Tb" 'switch-to-buffer-other-tab
   "Tf" 'find-file-other-tab
   "Ts" '(tab-duplicate :wk "tab duplicate split")
   "Tu" 'tab-undo

   "U" 'universal-argument

   "a" '(:ignore t :wk "applications")
   "ai" '(:ignore t :wk "AI functions")

   "b" '(:ignore t :wk "buffers")
   "bs" 'switch-to-scratch-buffer
   "bS" 'switch-to-new-scratch-buffer
   "bd" 'kill-current-buffer
   "bi" 'indent-buffer
   "bl" 'ibuffer
   "bm" 'switch-to-messages-buffer
   "bn" 'next-buffer
   "bp" 'previous-buffer
   "br" '(revert-buffer-quick :wk "buffer revert")
   "bR" '(aero/reopen-file-at-buffer :wk "buffer replace")
   "bw" '(whitespace-mode :wk "whitespace")
   "bW" '(delete-trailing-whitespace :wk "whitespace trim")
   "bx" 'kill-buffer-and-window

   "n" '(:ignore t :wk "narrow")
   "nn" 'narrow-to-region
   "np" 'narrow-to-page
   "nw" 'widen
   "nd" 'narrow-to-defun

   "c" '(:ignore t :wk "compile")
   "ct" 'aero/tail-compilation-buffer
   "ci" '(ielm :wk "ielm repl")
   "cc" 'compile
   "ce" '(:ignore t :wk "elisp")
   "ceb" 'eval-buffer
   "ced" 'eval-defun
   "cer" 'eval-region
   "ck" 'kill-compilation
   "cr" 'recompile

   "f" '(:ignore t :wk "files")
   "ff" 'find-file
   "fc" 'aero/copy-file-relative-to-project
   "fC" 'aero/copy-file-absolute
   "fi" '(aero/thornlog-copy-roam-id :wk "copy roam id")
   "fD" '(aero/delete-this-file :wk "delete this file")
   "fR" '(aero/rename-this-file-and-buffer :wk "rename this file")
   "fo" '(:ignore t :wk "open special files")
   "fot" '(:ignore t :wk "thornlog")
   "fott" '(aero/thornlog-todo :wk "thornlog todo")
   "fotl" '(aero/thornlog-daylog :wk "thornlog day log")
   "fote" 'aero/open-emacs-config
   "fw" '(save-buffer :wk "write buffer")
   "fh" '(aero/toggle-angular-component-file :wk "toggle angular component file")

   "F" '(:ignore t :wk "frame")
   "Fc" 'make-frame
   "Ff" 'find-file-other-frame
   "Fx" 'delete-frame

   "g" '(:ignore t :wk "git")
   "gf" '(:ignore t :wk "files")

   "h" '(:ignore t :wk "help/manual")
   "hI" 'info-apropos
   "hM" 'woman
   "hd" '(:ignore t :wk "describe")
   "hdF" 'describe-face
   "hdb" 'describe-bindings
   "hdM" 'describe-mode
   "hdK" 'describe-keymap
   "hdC" 'describe-char
   "hdp" 'describe-package
   "hdi" '(emacs-index-search :wk "search emacs manual")
   "hdl" '(find-library :wk "describe library")
   "hi" 'info
   "hm" 'man
   "hw" '(:ignore t :wk "which-key")
   "hwm" '(which-key-show-major-mode :wk "major mode map")

   "j" '(:ignore t :wk "jump")
   "l" '(:ignore t :wk "lsp")

   "m" '(:ignore t :wk "mode")
   "m" '(tmm-menubar :wk "Context menu")

   "o" '(:ignore t :wk "org / outline")
   "oh" '(outline-hide-body :wk "hide all")
   "oS" '(outline-show-all :wk "show all")

   "p" '(:ignore t :wk "project")
   "pr" '(xref-find-definitions :wk "find ref")
   "ps" '(:ignore t :wk "spelling")

   "r" '(:ignore t :wk "xref")
   "rf" 'xref-find-definitions
   "rF" 'xref-find-definitions-other-window
   "rp" 'xref-go-back
   "rn" 'xref-go-forward
   "ra" 'xref-find-apropos
   "rr" 'xref-find-references

   "q" '(:ignore t :wk "quoted insert")
   "qq" 'quoted-insert
   "qu" 'insert-char

   "s" '(:ignore t :wk "sexp")

   "t" '(:ignore t :wk "tabs/text")
   "td" 'dictionary-lookup-definition
   "tD" 'downcase-dwim
   "tU" 'upcase-dwim
   "tf" 'fill-paragraph
   "tF" 'aero/fill-to-80
   "tn" '(:ignore t :wk "number")
   "tnd" 'decrement-number-at-point
   "tni" 'increment-number-at-point
   "ts" 'sort-lines

   "u" 'undo-tree-visualize

   "w" '(:ignore t :wk "window/web")
   "w=" 'balance-windows
   "wB" '(aero/switch-to-minibuffer-window :wk "switch to minibuffer")
   "ws" '(eww-search-words :which-key "web search")
   "ww" 'eww
   "wW" '(aero/eww-wikipedia :wk "wikipedia search")
   "wp" 'browse-url-at-point
   "wc" 'aero/toggle-compilation-buffer
   "wd" 'delete-window
   "wi" 'minimize-window
   "wh" 'windmove-left
   "wl" 'windmove-right
   "wj" 'windmove-down
   "wk" 'windmove-up
   "wf" 'other-frame
   "w TAB" 'other-frame
   "wm" 'maximize-window
   "wo" 'aero/browse-url-open
   "w{" 'shrink-window
   "w}" 'enlarge-window

   "z" 'repeat))

;;;; Evil

;; "Emacs is a great operating system, lacking only a decent editor." — ancient
;; Vi proverb

;; I'm going to say it, Vi has a better navigation scheme than default Emacs.
;; Even with a thumb-cluster keyboard, I don't want to hold Ctrl basically at
;; all. Evil provides the best of Vi with the power of Emacs, but it needs some
;; heavy configuration to work well.

;; The "wants" setup /must/ be in `:init` because Evil needs these set prior to
;; setting up everything else.

;; Note that `evil-want-keybinding` is set to `nil` because `evil-collection`
;; will handle that for us.

;; To change the `undo-system` without restarting Emacs, run
;; `(evil-set-undo-system)`.

;; In visual mode, use `<` and `>` to indent/unindent the line(s)

(package! evil :borg "emacs-evil/evil"
  :init
  (setq evil-want-keybinding nil
        evil-undo-system 'undo-tree
        evil-want-fine-undo t
        evil-want-C-i-jump nil
        evil-want-C-u-scroll t
        evil-search-module 'isearch)

  :config
  ;; Free up some non-useful bindings for other uses.
  (define-key evil-motion-state-map " " nil)
  (define-key evil-motion-state-map (kbd "RET") nil)
  (define-key evil-motion-state-map (kbd "C-o") nil)

  ;; Set up default states. It's Normal for almost everything, but Evil doesn't handle Dired very
  ;; well, so we fall back on Emacs mode for that.
  (setq evil-default-state 'normal)
  (evil-set-initial-state 'dired-mode 'emacs)
  (evil-set-initial-state 'message-mode 'motion)

  ;; Make movement keys work visually, just like other kinds of movement, by remapping.
  (define-key evil-normal-state-map (kbd "<remap> <evil-next-line>")
    'evil-next-visual-line)
  (define-key evil-normal-state-map (kbd "<remap> <evil-previous-line>")
    'evil-previous-visual-line)
  (define-key evil-motion-state-map (kbd "<remap> <evil-next-line>")
    'evil-next-visual-line)
  (define-key evil-motion-state-map (kbd "<remap> <evil-previous-line>")
    'evil-previous-visual-line)

  (setq-default evil-cross-lines nil)
  (define-key evil-visual-state-map (kbd "u") 'undo)

  ;; Use C-f to switch frames, have to override a scrolling function
  (evil-define-key nil global-map (kbd "C-f") #'other-frame)
  (evil-define-key '(normal visual motion) global-map (kbd "C-f") #'other-frame)
  (evil-define-key '(normal visual motion) magit-mode-map (kbd "C-f") #'other-frame)

  ;; Define =vig= and =vag= to look for all paren types
  (defun aero/evil-paren-range (count beg end type inclusive)
    "Get minimum range of paren text object.
      COUNT, BEG, END, TYPE is used.  If INCLUSIVE is t, the text object is inclusive."
    (let* ((parens '("()" "[]" "{}" "<>"))
           range
           found-range)
      (dolist (p parens)
        (condition-case nil
            (setq range (evil-select-paren (aref p 0) (aref p 1) beg end type count inclusive))
          (error nil))
        (when range
          (cond
           (found-range
            (when (< (- (nth 1 range) (nth 0 range))
                     (- (nth 1 found-range) (nth 0 found-range)))
              (setf (nth 0 found-range) (nth 0 range))
              (setf (nth 1 found-range) (nth 1 range))))
           (t
            (setq found-range range)))))
      found-range))
  (evil-define-text-object aero/evil-a-paren (count &optional beg end type)
    "Select a paren."
    :extend-selection t
    (aero/evil-paren-range count beg end type t))
  (evil-define-text-object aero/evil-inner-paren (count &optional beg end type)
    "Select 'inner' paren."
    :extend-selection nil
    (aero/evil-paren-range count beg end type nil))
  (define-key evil-inner-text-objects-map "g" #'aero/evil-inner-paren)
  (define-key evil-outer-text-objects-map "g" #'aero/evil-a-paren)

  (defun aero/evil-shift-right ()
    (interactive)
    (evil-shift-right evil-visual-beginning evil-visual-end)
    (evil-normal-state)
    (evil-visual-restore))
  (defun aero/evil-shift-left ()
    (interactive)
    (evil-shift-left evil-visual-beginning evil-visual-end)
    (evil-normal-state)
    (evil-visual-restore))
  (evil-define-key 'visual global-map (kbd ">") 'aero/evil-shift-right)
  (evil-define-key 'visual global-map (kbd "<") 'aero/evil-shift-left)

  ;; Make =:q= kill the buffer instead of Emacs itself
  (evil-ex-define-cmd "q" 'kill-current-buffer)

  ;; AFAIK there's no "backward" equivalent to "e", so we set it to backward word
  (evil-define-key '(normal visual motion) global-map
    (kbd "C-e") #'evil-backward-word-end)
  (evil-define-key '(normal visual motion) global-map
    (kbd "C-M-e") #'evil-backward-WORD-end)

  ;; Useful for pasting into the minibuffer, since Evil doesn't properly function there
  (evil-define-key '(insert) global-map (kbd "C-y") #'evil-paste-after)
  (evil-define-key '(insert) global-map (kbd "C-S-y") #'evil-paste-before)

  (evil-mode +1))

;;;;; Evil collection

;; Provides Evil defaults for many modes which Evil proper overlooks

(package! evil-collection :borg "emacs-evil/evil-collection"
  :defer 1
  :after evil
  :config (evil-collection-init))

;;;;; Evil-matchit

;; Allows % to jump matching tags

(package! evil-matchit :borg "redguardtoo/evil-matchit"
  :defer 5
  :after evil
  :defines global-evil-matchit-mode
  :config (global-evil-matchit-mode 1))

;;;; Treesitter

;; Tree-sitter provides faster and more accurate syntax highlighting and
;; structural navigation in code files. As a manager who primarily works in
;; org-mode, tree-sitter's benefits are marginal, but opening code files happens
;; just often enough to keep it around.

;; We do not use `treesit-auto` because `global-treesit-auto-mode` hooks into
;; every file open to check grammar readiness across all modes in
;; `auto-mode-alist`, which is a known performance problem on macOS. Instead, we
;; use a simple `major-mode-remap-alist` to redirect only the languages we
;; actually use to their tree-sitter variants. This is a zero-cost alist lookup
;; with no per-file overhead.

(when (treesitterp)
  (setq major-mode-remap-alist
        '((python-mode . python-ts-mode)
          (typescript-mode . typescript-ts-mode)
          (js-mode . js-ts-mode))))

;;;; Completion and navigation

;;;;; Vertico

;; Provides a completion system similar to Ivy, but it's faster and more
;; lightweight. Also make sure selections can wrap around the top and bottom of
;; the menu.

(package! vertico :borg "minad/vertico" :borg-load-path ("." "extensions")
  :init (vertico-mode)
  :custom
  (vertico-cycle t)

  :config
  (defun aero/vertico-directory-up-maybe ()
    "Go up a directory if completing a file name, otherwise delete char."
    (interactive)
    (if (and (eq (char-before) ?/)
             (minibufferp)
             minibuffer-completing-file-name)
        (vertico-directory-up)
      (delete-char -1)))
  (define-key vertico-map (kbd "DEL") #'aero/vertico-directory-up-maybe))

;;;;; Vertico-prescient

;; Provides MRU (most-recently-used) sorting for all vertico completions,
;; including `M-x`. Replaces amx for command history sorting. Shares the
;; prescient persistence store with company-prescient.

(package! vertico-prescient :subpackage
  :after (vertico)
  :config (vertico-prescient-mode +1))

;;;;; Marginalia

;; This provides a more informative completion system, showing more information
;; about the candidates.

(package! marginalia :borg "minad/marginalia" :init (marginalia-mode))

;;;;; Orderless

;; This provides a more flexible completion system where we can use spaces to
;; separate search terms, inputting them in any order.

(package! orderless :borg "oantolin/orderless"
  :custom
  (completion-styles '(substring orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion))))
  (read-file-name-completion-ignore-case t)
  (read-buffer-completion-ignore-case t)
  (completion-ignore-case t))

;;;;; Consult

;; Super useful package, providing a variety of wrappers that provide a powerful
;; and consistent completing-read interface. I also hook it into Xref for more
;; seamless integration.

;; Buffer previews are disabled for commands that browse files or buffers since
;; loading unopened files is slow. Search commands like `consult-line` and
;; `consult-ripgrep` keep automatic previews since the whole point is viewing
;; the match in context.
(defun consult-outline-top ()
  (interactive)
  (funcall #'consult-outline 1))

(package! consult :borg "minad/consult"
  :after (general evil orderless)
  :commands (consult-line
             consult-buffer
             consult-outline
             consult-imenu
             consult-flymake
             consult-theme
             consult-ripgrep)
  :custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  (consult-preview-key 'any)
  (consult-ripgrep-args (append consult-ripgrep-args (list "--glob" "!.xlf")))

  ;; Always ignore xlf files
  (consult-ripgrep-args "rg --null --line-buffered --color=never --max-columns=1000 --path-separator /   --smart-case --no-heading --with-filename --line-number --search-zip --glob \"!*.xlf\"")

  :init
  (aero-leader-def
    "/" 'consult-line
    "bb" 'consult-buffer
    "jo" 'consult-outline
    "jO" 'consult-outline-top
    "ji" 'consult-imenu
    "je" 'consult-flymake
    "ja" 'consult-org-agenda
    "jh" 'consult-org-heading
    "p/" 'consult-ripgrep
    "Et" 'consult-theme
    "j'" 'consult-mark)

  :config
  (consult-customize
   consult-buffer consult-outline consult-imenu consult-theme
   consult-mark consult-org-agenda consult-org-heading
   :preview-key nil)

  (add-hook 'eshell-mode-hook (lambda () (setq outline-regexp eshell-prompt-regexp)))

  (defun consult--orderless-regexp-compiler (input type &rest _config)
    (setq input (cdr (orderless-compile input)))
    (cons
     (mapcar (lambda (r) (consult--convert-regexp r type)) input)
     (lambda (str) (orderless--highlight input t str))))
  (defun consult--with-orderless (&rest args)
    "Use Orderless to compile the regexp for consult-ripgrep."
    (minibuffer-with-setup-hook
        (lambda ()
          (setq-local consult--regexp-compiler #'consult--orderless-regexp-compiler))
      (apply args)))
  (advice-add #'consult-ripgrep :around #'consult--with-orderless)

  ;; Allow =n= and =N= to continue the search after =consult-line= exits. Note that this only
  ;; supports the first search term when using orderless syntax.
  (defun aero/consult-line-isearch-history (&rest _)
    "Add latest `consult-line' search pattern to the isearch history."
    (when (and (bound-and-true-p evil-mode)
               (eq evil-search-module 'isearch)
               consult--line-history)
      (let* ((pattern (car consult--line-history))
             (pattern (car (split-string pattern)))
             (regexp (if (string-prefix-p "\\_" pattern)
                         (substring pattern 2)
                       pattern)))
        (add-to-history 'regexp-search-ring regexp)
        (setq evil-ex-search-direction 'forward))))
  (advice-add #'consult-line :after #'aero/consult-line-isearch-history)

  (defun crm-indicator (args)
    "Add prompt indicator to `completing-read-multiple'.
    We display [CRM<separator>], e.g., [CRM,] if the separator is a comma."
    (cons (format "[CRM%s] %s"
                  (replace-regexp-in-string
                   "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
                   crm-separator)
                  (car args))
          (cdr args)))
  (advice-add #'completing-read-multiple :filter-args #'crm-indicator))

;;;;; Yasnippet

;; Yasnippet provides a powerful templating system for inserting boilerplate
;; code.

(package! yasnippet :borg "joaotavora/yasnippet"
  :defer 1
  :custom
  (yas-installed-snippets-dir aero-snippets-dir)
  :config
  (yas-global-mode 1))

;;;;;; Consult-yasnippet

;; Plug yasnipet into consult for a better interface to snippets

(package! consult-yasnippet :borg "mohkale/consult-yasnippet"
  :after (consult yasnippet)
  :config
  (aero-leader-def
    "y" 'consult-yasnippet))

;;;;; Recentf (builtin)

;; Recentf provides a list of recently opened files, and is honestly one of the
;; main ways I open buffers.

;; Doesn't seem like indent activates properly for me without an intervention
;; into the save list. Here we move it to a known cache file and set up an
;; auto-save every 5 minutes.

(package! recentf :builtin
  :defer 1
  :defines (recentf-mode)

  :preface
  (defun aero/recentf-save-list-quiet ()
    "Wrapper for `recentf-save-list' with no message."
    (let ((inhibit-message t))
      (recentf-save-list)))

  :custom
  (recentf-save-file (expand-file-name ".recentf" user-emacs-directory))
  (recentf-max-saved-items 500)

  :config
  (recentf-mode 1)
  (run-at-time 60 (* 5 60) #'aero/recentf-save-list-quiet))

;;;;; Avy

;; Utility for visual navgation

(package! avy :borg "abo-abo/avy"
  :after (general)
  :init
  (general-define-key
   :states '(normal visual)
   :prefix "SPC"
   "jl" '(avy-goto-line :wk "jump to line")
   "jc" '(avy-goto-char :wk "jump to char")
   "jj" '(avy-goto-char :wk "jump to char")
   "jw" '(avy-goto-word-1 :wk "jump to word")))

;;;;;; Ace-link

;; Jump to links in eww with Avy

(package! ace-link :borg "abo-abo/ace-link"
  :after (avy eww)
  :functions (ace-link-setup-default)
  :config (ace-link-setup-default))

;;;;; Smartscan

;; Gives us the `M-n` and `M-p` symbol-following ability

(package! smartscan :borg "mickeynp/smart-scan"
  :hook ((prog-mode org-mode) . smartscan-mode)
  :config
  (advice-add 'smartscan-symbol-go-forward :around #'aero/advice-disable-subword)
  (advice-add 'smartscan-symbol-go-backward :around #'aero/advice-disable-subword))

;; Advice to disabled subword-mode used during scanning
(defun aero/advice-disable-subword (orig-fun &rest args)
  "Disable `subword-mode' around the given function."
  (let ((original-mode subword-mode))
    (subword-mode -1)
    (apply orig-fun args)
    (subword-mode original-mode)))

;;;;; Undo-tree

;; Provides a visual representation of the undo history.

;; By default, auto-saves to the local directory, but that's annoying, so we
;; move it to the cache directory. Also enable timestamps and diffs in the
;; visualizer.

;; `undo-in-region` is disabled entirely because it's buggy enough that it will
;; drop your undo history in some situations without warning.

(package! undo-tree :borg "emacs-straight/undo-tree"
  :defer 2
  :custom
  (undo-tree-auto-save-history nil)
  (undo-tree-history-directory-alist
   `((".*" . ,(expand-file-name "undo-tree/" aero-cache-dir))))
  (undo-tree-visualizer-timestamps t)
  (undo-tree-visualizer-diff t)
  (undo-tree-enable-undo-in-region nil)

  :config
  (global-undo-tree-mode +1)
  (add-hook 'evil-local-mode-hook 'turn-on-undo-tree-mode))

;;;;; Winner

;; Provides a way to undo/redo window configurations.

(package! winner :builtin
  :defer 2
  :after (general)
  :defines winner-boring-buffers
  :config
  ;; list of buffers that winner-undo won't restore
  (setq winner-boring-buffers
        '("*Completions*"
          "*Compile-Log*"
          "*inferior-lisp*"
          "*Fuzzy Completions*"
          "*Apropos*"
          "*Help*"
          "*cvs*"
          "*Buffer List*"
          "*Ibuffer*"
          "*esh command on file*"))
  (winner-mode 1)
  (aero-leader-def
    "wu" 'winner-undo
    "wU" 'winner-redo))

;;;; Tab Bar

;; Tab bar mode provides workspace-like tabs in Emacs. Use Command-1 through
;; Command-9 to quickly switch between tabs.

;; Tab Bar mode is not enabled by default since we don't always want it. Call
;; `tab-bar-mode` when you want to start using tabs.

;; The `s-1` through `s-9` bindings jump to a tab by position, and `s-t` opens a
;; new tab, mirroring the macOS Command-T convention and the `SPC T c` leader
;; binding.

(setq tab-bar-tab-hints t)
(setq tab-bar-separator "  ")

(defun aero/tab-bar-tab-name-function ()
  "Tab name function that shows org-roam node titles instead of buffer names.
Truncates long names to keep tab bar manageable."
  (let* ((buf (window-buffer (minibuffer-selected-window)))
         (name (with-current-buffer buf
                 (if (and (derived-mode-p 'org-mode)
                          (buffer-file-name)
                          (org-roam-file-p))
                     (or (ignore-errors
                           (caar (org-roam-db-query
                                  [:select [title]
                                   :from nodes
                                   :where (= file $s1)]
                                  (buffer-file-name))))
                         (buffer-name))
                   (buffer-name))))
         (max-length 60))
    (if (> (length name) max-length)
        (concat (substring name 0 (- max-length 3)) "...")
      name)))

(setq tab-bar-tab-name-function #'aero/tab-bar-tab-name-function)

(global-set-key (kbd "s-t") #'tab-new)
(global-set-key (kbd "s-1") (lambda () (interactive) (tab-bar-select-tab 1)))
(global-set-key (kbd "s-2") (lambda () (interactive) (tab-bar-select-tab 2)))
(global-set-key (kbd "s-3") (lambda () (interactive) (tab-bar-select-tab 3)))
(global-set-key (kbd "s-4") (lambda () (interactive) (tab-bar-select-tab 4)))
(global-set-key (kbd "s-5") (lambda () (interactive) (tab-bar-select-tab 5)))
(global-set-key (kbd "s-6") (lambda () (interactive) (tab-bar-select-tab 6)))
(global-set-key (kbd "s-7") (lambda () (interactive) (tab-bar-select-tab 7)))
(global-set-key (kbd "s-8") (lambda () (interactive) (tab-bar-select-tab 8)))
(global-set-key (kbd "s-9") (lambda () (interactive) (tab-bar-select-tab 9)))

;;;; Winum

;; Jump to windows by number. 1 is the upper-left-most

(package! winum :borg "deb0ch/emacs-winum"
  :defer 5
  :after (general which-key)
  :init
  (winum-mode)
  :config
  (aero-leader-def
    "1" '(winum-select-window-1 :wk "window-1")
    "2" '(winum-select-window-2 :wk "window-2")
    "3" '(winum-select-window-3 :wk "window-3")
    "4" '(winum-select-window-4 :wk "window-4")
    "5" '(winum-select-window-5 :wk "window-5")
    "6" '(winum-select-window-6 :wk "window-6")
    "7" '(winum-select-window-7 :wk "window-7")
    "8" '(winum-select-window-8 :wk "window-8")
    "9" '(winum-select-window-9 :wk "window-9")))

;;;; Company completions

;; I can't believe this isn't built-in. Company provides a completion system
;; that's more powerful than the default.

(package! company :borg "company-mode/company-mode"
  :after (evil)
  :hook ((prog-mode . company-mode)
         (company-mode-hook . evil-normalize-keymaps))
  :init
  (setq company-idle-delay 0.2
        company-selection-wrap-around t
        company-minimum-prefix-length 2
        company-dabbrev-downcase nil
        company-tooltip-limit 15
        company-tooltip-margin 2
        company-require-match nil
        company-show-numbers t
        company-tooltip-align-annotations t
        company-dabbrev-other-buffers t ; only look in open buffers with same major mode
        company-global-modes '(not
                               erc-mode message-mode help-mode gud-mode vterm-mode))
  :config
  ;; Wait until it's defined, then disable preview after point
  (setq company-frontends (delq 'company-preview-if-just-one-frontend company-frontends)))

;;;;; Company-prescient

;; Moves commonly-used completions to the top, and provides a better sorting
;; algorithm.

;; prescient, company-prescient and vertico-prescient all live in this one drone
(package! prescient :borg "radian-software/prescient.el" :defer t
  ;; the ivy, corfu and selectrum backends need packages we do not have
  :borg-compile ("prescient.el" "company-prescient.el" "vertico-prescient.el"))
(package! company-prescient :subpackage
  :after (company)
  :hook (company-mode . company-prescient-mode)
  :custom (prescient-save-file (expand-file-name "prescient-save.el" aero-cache-dir))
  :config (prescient-persist-mode +1))

;;;;; Company-box

;; Provides a better popup interface for company

(package! company-box :borg "sebastiencs/company-box"
  :hook (company-mode . company-box-mode))

;;;; Tramp

;; Tramp provides a way to edit files on remote servers. This was a way of life
;; in a previous job, but I haven't touched it in several years. I'm keeping it
;; around just in case, frozen in time. The `:defer t` ensures it's not loaded
;; until it's needed.

(package! tramp :builtin
  :defer t
  :functions tramp-cleanup-all-connection
  :custom
  (tramp-auto-save-directory
   (expand-file-name "tramp/autosave" aero-cache-dir))
  (tramp-persistency-file-name
   (expand-file-name "tramp/persistency" aero-cache-dir))
  (tramp-use-ssh-controlmaster-options nil)  ; use system settings instead
  (tramp-default-method "rsync")
  (tramp-terminal-type "tramp"))

;;;; Dired

;; This is a file manager in Emacs, but I really struggle to use it

(package! dired :builtin
  :hook ((dired-mode . hl-line-mode)
         (dired-mode . dired-async-mode))
  :bind (:map dired-mode-map
         ("M-n" . #'dired-next-dirline)
         ("M-p" . #'dired-prev-dirline)
         ("TAB" . #'dired-next-subdir)))

;;;; System-specific setup

;; Mac needs some extra hand-holding to connect the kill-ring to the system
;; clipboard. Linux just needs the functionality enabled.

(when (system-is-mac)
  (defvar aero/pbcopier-program (executable-find "pbcopy")
    "Name of Pbcopy program tool.")
  (defvar aero/pbcopier-last-selected-text-clipboard nil
    "The value of the CLIPBOARD X selection from pbcopy.")
  (defvar aero/pbcopier-last-selected-text-primary nil
    "The value of the PRIMARY X selection from pbcopy.")

  (defun aero/pbcopier-set-selection (type data)
    "TYPE is a symbol: primary, secondary and clipboard.
  See `x-set-selection'."
    (when aero/pbcopier-program
      (let* ((process-connection-type nil)
             (proc (start-process "pbcopy" nil "pbcopy"
                                  "-selection" (symbol-name type))))
        (process-send-string proc data)
        (process-send-eof proc))))

  (defun aero/pbcopier-select-text (text)
    "See `x-select-text'."
    (aero/pbcopier-set-selection 'primary text)
    (setq aero/pbcopier-last-selected-text-primary text)
    (aero/pbcopier-set-selection 'clipboard text)
    (setq aero/pbcopier-last-selected-text-clipboard text))

  (defun aero/pbcopier-selection-value ()
    "See `x-cut-buffer-or-selection-value'."
    (when aero/pbcopier-program
      (let (clip-text primary-text)
        (let ((tramp-mode nil)
              (default-directory "~"))
          (setq clip-text (shell-command-to-string "pbpaste")))
        (setq clip-text
              (cond ;; check clipboard selection
               ((or (not clip-text) (string= clip-text ""))
                (setq aero/pbcopier-last-selected-text-primary nil))
               ((eq      clip-text aero/pbcopier-last-selected-text-clipboard) nil)
               ((string= clip-text aero/pbcopier-last-selected-text-clipboard)
                ;; Record the newer string,
                ;; so subsequent calls can use the `eq' test.
                (setq aero/pbcopier-last-selected-text-clipboard clip-text)
                nil)
               (t (setq aero/pbcopier-last-selected-text-clipboard clip-text))))
        (let ((tramp-mode nil)
              (default-directory "~"))
          (setq primary-text (shell-command-to-string "pbpaste")))
        (setq primary-text
              (cond ;; check primary selection
               ((or (not primary-text) (string= primary-text ""))
                (setq aero/pbcopier-last-selected-text-primary nil))
               ((eq      primary-text aero/pbcopier-last-selected-text-primary) nil)
               ((string= primary-text aero/pbcopier-last-selected-text-primary)
                ;; Record the newer string,
                ;; so subsequent calls can use the `eq' test.
                (setq aero/pbcopier-last-selected-text-primary primary-text)
                nil)
               (t (setq aero/pbcopier-last-selected-text-primary primary-text))))
        (or clip-text primary-text))))

  (declare-function aero/pbcopier-select-text "aero-pbcopier.el")
  (declare-function aero/pbcopier-selection-value "aero-pbcopier.el")
  (setq interprogram-cut-function #'aero/pbcopier-select-text)
  (setq interprogram-paste-function #'aero/pbcopier-selection-value)

  (setq-default ns-use-native-fullscreen nil)
  (if (executable-find "gls")
      (progn
        (setq insert-directory-program "gls")
        (setq dired-listing-switches "-lFaGh1v --group-directories-first"))
    (setq dired-listing-switches "-ahlF")))

;; Linux only needs some functionality enabled.

(defvar x-gtk-use-system-tooltips)

(when (system-is-linux)
  (when (executable-find "wl-copy")
    (setq interprogram-cut-function
          (lambda (text)
            (let ((process-connection-type nil))
              (let ((proc (start-process "wl-copy" nil "wl-copy")))
                (process-send-string proc text)
                (process-send-eof proc))))
          interprogram-paste-function
          (lambda ()
            (let ((text (shell-command-to-string "wl-paste --no-newline 2>/dev/null")))
              (unless (string= text "") text)))))
  (setq select-enable-clipboard t
        x-gtk-use-system-tooltips t
        dired-listing-switches "-lFaGh1v --group-directories-first"))

;;;; Editor setup

;;;;; Editorconfig

;; Provides a global minor mode that respects `.editorconfig` files.

(package! editorconfig :builtin
  :defer 1
  :config (editorconfig-mode))

;;;;; Unmodified-buffer

;; Detects when the buffer matches what's on disk and marks it unmodified. If,
;; for example, you visit a file, change something, then undo the change, this
;; package ensures the buffer doesn't think its still modified.

(package! unmodified-buffer :borg "arthurcgusmao/unmodified-buffer"
  :defer 1
  :hook ((prog-mode text-mode) . unmodified-buffer-mode))

;;;;; So-long mode

;; Performance enhancement for files with extremely long lines or exceptionally
;; many lines. Use `so-long-revert` in a buffer to get back to what it would
;; have otherwise loaded as.

(package! so-long :builtin
  :defer 1
  :config (global-so-long-mode +1))

;;;;; Savehist

;; Saves the minibuffer history.

(package! savehist :builtin
  :init (savehist-mode)
  :custom (savehist-file (expand-file-name "history" aero-cache-dir)))

;;;;; Helpful

;; A better version of the built-in help buffers. This ought to be included in
;; Emacs.

(package! helpful :borg "Wilfred/helpful"
  :commands (helpful-function
             helpful-variable
             helpful-macro
             helpful-key
             helpful-callable)
  :after (evil general)
  :init
  (general-define-key
   :states '(normal visual motion)
   :keymaps 'override
   :prefix "SPC"
   "hdf" 'helpful-function
   "hda" 'helpful-symbol
   "hdv" 'helpful-variable
   "hdm" 'helpful-macro
   "hdk" 'helpful-key
   "hdc" 'helpful-callable)

  :config
  (evil-define-key 'normal helpful-mode-map
    "q" 'kill-current-buffer
    "?" 'describe-mode))


;;; UI

;;;; Frame containment

;; Never let `display-buffer` pop up new frames automatically. Explicit frame
;; commands (`other-frame`, `find-file-other-frame`, etc.) are unaffected.

(setq pop-up-frames nil)

;;;; Side-window management

;; This macro makes it easier to configure side windows

(defmacro aero/configure-side-window (&rest args)
  (let ((regex (plist-get args :regex))
        (side (plist-get args :side))
        (height (plist-get args :height)))
    `(add-to-list 'display-buffer-alist
                  '(,regex
                    (display-buffer-reuse-window display-buffer-in-side-window)
                    (side . ,side)
                    (window-height . ,height)
                    (window-parameters . ((no-other-window . nil)))))))

;; Open Eshell in the current window instead of a bottom side window

(add-to-list 'display-buffer-alist
             '("e?shell\\*\\(?:<[[:digit:]]+>\\)?\\'"
               (display-buffer-reuse-window display-buffer-same-window)))

;; Same for vterm

(aero/configure-side-window
 :regex "\\*vterminal.*"
 :side bottom
 :height 23)

;; Flymake goes in the bottom

(aero/configure-side-window
 :regex "\\*Flymake diagnostics for.*"
 :side bottom
 :height 20)

;;;; Aero modeline

;; My custom modeline. Originally based on Doom's modeline, but the code
;; diverged many years ago.

;; VC stays registered for Git so `project.el` can list files with `git
;; ls-files`, faster and `.gitignore`-aware than its plain directory-walk
;; fallback. Disabled instead is the per-buffer refresh VC normally runs on
;; every file open to populate `vc-mode`, a `git status` subprocess that's
;; expensive on macOS. The git branch segment below queries git directly and
;; caches the result per buffer, refreshing only on save and window focus.

(setq vc-handled-backends '(Git))
(remove-hook 'find-file-hook #'vc-refresh-state)
(remove-hook 'after-revert-hook #'vc-after-revert)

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
                       '((:eval (aero/modeline-segment-process))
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
(add-hook 'eshell-mode-hook 'aero/modeline-hide-mode)

;;;; Theme (Aero theme)

;; My custom theme, stored as a submodule. Also sets the font.

;; Sets the font-height to 140 only for Mac, it seems to scale normally by
;; default in Linux.

(package! aero-theme :local :load-path "lib/aero-theme"
  :init
  (when (system-is-mac)
    (setq aero-theme-font-height 140))
  :config
  (setq aero-theme-font (if (find-font (font-spec :name "Nordwand Mono"))
                            "Nordwand Mono"
                          "JetBrains Mono"))
  (load-theme 'aero t)
  ;; Nordwand Mono lacks ↑ ↓, and the system fallback is taller than the font,
  ;; stretching agenda rows that show priority arrows. Must run after
  ;; `load-theme': the theme's font creates the frame's own fontset, which a
  ;; call made beforehand never reaches.
  (when (equal aero-theme-font "Nordwand Mono")
    (set-fontset-font nil '(?↑ . ?↓) (font-spec :family "JetBrains Mono") nil 'prepend)))

(defun aero/reload-current-theme ()
  "Force-reload the current custom theme from disk.
Clears the theme from the registry so Emacs re-reads the file
instead of using cached settings."
  (interactive)
  (let* ((theme (car custom-enabled-themes))
         (theme-file (locate-file (concat (symbol-name theme) "-theme.el")
                                  custom-theme-load-path
                                  '("" ".el"))))
    (when theme
      (disable-theme theme)
      (put theme 'theme-settings nil)
      (put theme 'theme-feature nil)
      (setq custom-known-themes (delq theme custom-known-themes))
      (when theme-file
        (load-file theme-file))
      (load-theme theme t))))

;;;; Default frame setup

;; Set up the default frame in an agreeable fashion. The width is based on a
;; buffer that's 106 columns wide, in two columns. The rest has been tweaked
;; over the years to look extra nice on startup.

(setq default-frame-alist
      (append (list
               ;; '(width  . 212) '(height . 62)
               '(tool-bar-lines . 0)
               '(menu-bar-lines . 0)
               '(internal-border-width . 8)
               '(left-fringe . 8) '(right-fringe . 8)
               '(vertical-scroll-bars . nil)
               '(ns-transparent-titlebar . t))))
;; (split-window-horizontally)
(if (fboundp 'fringe-mode) (fringe-mode '8))
(set-frame-parameter (selected-frame) 'internal-border-width 8)
(when (fboundp 'pixel-scroll-precision-mode)
  (pixel-scroll-precision-mode +1))

(setq window-divider-default-right-width 1
      window-divider-default-bottom-width 1
      window-divider-default-places 'right-only
      window-divider-mode t)

;; Set up 1-column window margins on each side for visual breathing room. These
;; are buffer-local defaults rather than a hook calling `set-window-margins',
;; so Emacs applies them when the buffer is displayed, before any terminal
;; (ghostel, vterm) is sized to the window. A hook that set the margins
;; afterwards left the terminal 2 columns wider than the visible text area,
;; since nothing resizes a terminal when only the margins change.

(setq-default left-margin-width 1
              right-margin-width 1)

;; Make sure new frames use window-divider

(add-hook 'before-make-frame-hook 'window-divider-mode)

;;;; Active frame tab-bar highlight

;; When multiple frames are open and tab-bar-mode is active, the focused frame
;; gets a lavender-purple tab bar to make it immediately obvious which frame has
;; focus. Inactive frames keep the default grey tab bar. The cursor line also
;; pulses briefly on the newly focused frame. The effect only activates with two
;; or more visible frames.
(defun aero/--highlight-tab-bar (frame)
  "Apply accent tab bar to FRAME."
  (set-face-attribute 'tab-bar frame
                      :inherit nil
                      :background "#d2cfd2"
                      :foreground "#655370")
  (set-face-attribute 'tab-bar-tab frame
                      :inherit nil
                      :background "#c0b8c5"
                      :foreground "#3a3730"
                      :overline "#8b7f96"
                      :weight 'bold)
  (set-face-attribute 'tab-bar-tab-inactive frame
                      :inherit nil
                      :background "#d2cfd2"
                      :foreground "#655370"
                      :weight 'normal
                      :slant 'italic))

(defun aero/--unhighlight-tab-bar (frame)
  "Restore muted tab bar on FRAME with consistent sizing."
  (set-face-attribute 'tab-bar frame
                      :inherit nil
                      :background "#ece9e0"
                      :foreground "#a094a2"
                      :overline 'unspecified
                      :weight 'normal)
  (set-face-attribute 'tab-bar-tab frame
                      :inherit nil
                      :background "#ece9e0"
                      :foreground "#655370"
                      :overline "#ece9e0"
                      :weight 'normal)
  (set-face-attribute 'tab-bar-tab-inactive frame
                      :inherit nil
                      :background "#ece9e0"
                      :foreground "#a094a2"
                      :weight 'normal
                      :slant 'italic))

(defvar aero/--last-focused-frame nil
  "Track the previously focused frame to detect frame switches.")

(defun aero/--update-tab-bar-highlight ()
  "Highlight tab bar on active frame when multiple frames exist.
Skips update entirely when Emacs has no OS focus."
  (let* ((frames (seq-filter #'frame-visible-p (frame-list)))
         (focused (seq-filter #'frame-focus-state frames)))
    (when (and focused
               (bound-and-true-p tab-bar-mode)
               (> (length frames) 1))
      (let* ((active (if (memq (selected-frame) focused)
                         (selected-frame)
                       (car focused)))
             (switched (not (eq active aero/--last-focused-frame))))
        (setq aero/--last-focused-frame active)
        (dolist (f frames)
          (if (eq f active)
              (aero/--highlight-tab-bar f)
            (aero/--unhighlight-tab-bar f)))
        (when switched
          (with-selected-frame active
            (pulse-momentary-highlight-one-line (point))))))))

(add-function :after after-focus-change-function
  #'aero/--update-tab-bar-highlight)

;;;; General UI

;; Better fringe symbols

(when (and (require 'disp-table nil 'noerror) standard-display-table)
  (set-display-table-slot standard-display-table 'truncation ?…)
  (set-display-table-slot standard-display-table 'wrap ?↩)
  (set-display-table-slot standard-display-table 'selective-display
                          (string-to-vector " …")))

;; Stop cursor blinking, highlight matching parens, smooth scrolling, and
;; highlight the current line.

(blink-cursor-mode 0)
(show-paren-mode 1)
(pixel-scroll-mode 1)
(global-hl-line-mode +1)
(setq global-hl-line-buffers
      '(not (or (lambda (b) (buffer-local-value 'cursor-face-highlight-mode b))
                (lambda (b) (string-match-p "\\` " (buffer-name b)))
                (lambda (b) (eq (buffer-local-value 'major-mode b) 'vterm-mode))
                minibufferp)))

(defun aero/suggest-other-faces (func &rest args)
  "When hl-line-mode is active, suggest a face calculated without it.
     Credit: Sacha Chua"
  (if global-hl-line-mode
      (progn
        (global-hl-line-mode -1)
        (prog1 (apply func args)
          (global-hl-line-mode 1)))
    (apply func args)))
(advice-add #'face-at-point :around #'aero/suggest-other-faces)

;; Simple rainbow mode to highlight hex colors in code. Runs on all prog-mode
;; and conf-mode buffers.
(defun aero/rainbow-mode ()
  "Display colors represented as hex values."
  (interactive)
  (remove-overlays (point-min) (point-max))
  (let ((hex-color-regex "#[0-9a-fA-F]\\{3,6\\}"))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward hex-color-regex nil t)
        (let* ((color (match-string 0))
               (overlay (make-overlay (match-beginning 0) (match-end 0))))
          (if (string-greaterp color "#888888")
              (overlay-put overlay 'face `(:background ,color :foreground "black"))
            (overlay-put overlay 'face `(:background ,color :foreground "white"))))))))
(defun aero/rainbow-mode-disable ()
  "Remove all hex color overlays in the current buffer."
  (interactive)
  (remove-overlays (point-min) (point-max)))
(add-hook 'prog-mode-hook #'aero/rainbow-mode)
(add-hook 'conf-space-mode-hook #'aero/rainbow-mode)

;; disable show-paren-mode in org-mode to avoid false "unmatched expression" errors
(add-hook 'org-mode-hook (lambda () (show-paren-mode -1)))

;; Makes links in comments clickable

(global-goto-address-mode +1)

;; Pulse the current line when changing windows. There's whole packages that do
;; this functionality and more, but I only care about switching windows, so
;; there's no need to pull in a whole package.
(defun pulse-line (&rest _)
  "Briefly pulse a highlight of the line at point.
  This function, when bound to certain commands like scrolling, acts as a native
  alternative to the beacon package."
  (pulse-momentary-highlight-one-line (point)))
(dolist (fn '(other-window
              windmove-up
              windmove-down
              windmove-left
              windmove-right
              aero/alternate-buffer
              aero/alternate-window))
  (advice-add fn :after #'pulse-line))

;;;; Formfeeder

;; Displays formfeed characters, which are often used by convention in Elisp

(package! formfeeder :borg "thornjad/formfeeder"
  :defer 2
  :defines (formfeeder-line-width)
  :config
  (setq formfeeder-line-width (- fill-column 1))
  (declare-function global-formfeeder-mode "formfeeder.el")
  (global-formfeeder-mode 1))

;;;; Highlight-thing

;; Highlight the current thing at point, kind of like what lsp-ui does for some
;; languages, but in all buffers and modes.

;; We set `highlight-thing-limit-to-region-in-large-buffers` so that in large
;; buffers, only look at nearby lines

(package! highlight-thing :borg "fgeller/highlight-thing.el"
  :hook (prog-mode . highlight-thing-mode)
  :commands (highlight-thing-mode)
  :custom
  (highlight-thing-delay-seconds 0.5)
  (highlight-thing-narrow-region-lines 70)
  (highlight-thing-large-buffer-limit 5000)
  (highlight-thing-limit-to-region-in-large-buffers-p t))

;;;; Selection highlight

;; Shows all matching selections from region. Very useful for comparing and
;; editing multiple instances of the same thing.

(package! selection-highlight-mode
  :borg "balloneij/selection-highlight-mode"
  :hook (prog-mode . selection-highlight-mode)
  :custom (selection-highlight-mode-min-length 3))

;;;; Todo-light

;; Highlight todo and similar words

(package! todo-light :borg "thornjad/todo-light"
  :defer 2
  :config (global-todo-light-mode +1))


;;; Breadcrumbs in the headerline

;; Shows breadcrumbs in the headerline for many modes, showing the "trail" that
;; the current point sits in, such as the hierarchy of headers in org-mode or
;; the class and method in object-oriented languages.

;; For prog-mode and other non-org modes, breadcrumbs use imenu to build a full
;; buffer index. Because this index is expensive to rebuild (it scans every
;; heading/definition in the file), it refreshes on a 1-second idle timer. This
;; is fine for code where structural changes are infrequent.

;; For org-mode, breadcrumbs bypass imenu entirely and walk the outline tree
;; upward from point using `org-up-heading-safe`. This is O(heading-depth)
;; rather than O(total-headings), typically visiting only 3-6 nodes, and
;; leverages org-element's internal cache. This makes it cheap enough to run on
;; every redisplay via `:eval` with no idle timer, so the header line updates
;; instantly as you move between headings.

;; Breadcrumbs are disabled for gptel since it uses its own system.

(cl-defun aero-breadcrumb--bisect (a x &key (from 0) (to (length a)) key from-end)
  "Compute index to insert X in sequence A, keeping it sorted.
    If X already in A, the resulting index is the leftmost such
    index, unless FROM-END is t.  KEY is as usual in other CL land."
  (cl-macrolet ((search (from-end key)
                        `(cl-loop while (< from to)
                                  for mid = (/ (+ from to) 2)
                                  for p1 = (elt a mid)
                                  for p2 = ,(if key `(funcall key p1) `p1)
                                  if (,(if from-end '< '<=) x p2)
                                  do (setq to mid) else do (setq from (1+ mid))
                                  finally return from)))
    (if from-end (if key (search t key) (search t nil))
      (if key (search nil key) (search nil nil)))))

(defun aero-breadcrumb--ipath-rich (index-alist pos)
  "Compute ipath for rich `imenu--index-alist' structures.
    These structures have a `aero-breadcrumb-region' property on every
    node."
  (cl-labels
      ((search (nodes &optional ipath)
               (cl-loop
                for n in nodes
                for reg = (get-text-property 0 'aero-breadcrumb-region (car n))
                when (<= (car reg) pos (cdr reg))
                return (search (cdr n) (cons
                                        (propertize (car n)
                                                    'aero-breadcrumb-siblings nodes
                                                    'aero-breadcrumb-parent (car ipath))
                                        ipath))
                finally (cl-return ipath))))
    (nreverse (search index-alist))))

(defvar-local aero-breadcrumb--ipath-plain-cache nil
  "A cache for `aero-breadcrumb--ipath-plain'.")

(defun aero-breadcrumb--ipath-plain (index-alist pos)
  "Compute ipath for plain `imenu--index-alist' structures.
    These structures don't have a `aero-breadcrumb-region' property on."
  (cl-labels ((dfs (n &optional ipath siblings)
                   (setq ipath (cons (car n) ipath))
                   (if (consp (cdr n))
                       (mapc (lambda (n2) (dfs n2 ipath (cdr n))) (cdr n))
                     (put-text-property 0 1 'aero-breadcrumb-siblings (cdr siblings) (car ipath))
                     (setq aero-breadcrumb--ipath-plain-cache
                           (vconcat aero-breadcrumb--ipath-plain-cache
                                    `[,(cons
                                        (cl-etypecase (cdr n)
                                          (number (cdr n))
                                          (marker (+ (cdr n) 0))
                                          (overlay (overlay-start (cdr n))))
                                        ipath)])))))
    (unless aero-breadcrumb--ipath-plain-cache
      (mapc (lambda (i) (dfs i nil index-alist)) index-alist)
      (setq aero-breadcrumb--ipath-plain-cache (cl-sort aero-breadcrumb--ipath-plain-cache #'< :key #'car)))
    (unless (< pos (car (aref aero-breadcrumb--ipath-plain-cache 0)))
      (let ((res (aero-breadcrumb--bisect aero-breadcrumb--ipath-plain-cache pos :key #'car :from-end t)))
        (unless (zerop res) (reverse (cdr (elt aero-breadcrumb--ipath-plain-cache (1- res)))))))))

(defun aero-breadcrumb-ipath (index-alist pos)
  "Get aero-breadcrumb for position POS given INDEX-ALIST."
  (if (get-text-property 0 'aero-breadcrumb-region (caar index-alist))
      (aero-breadcrumb--ipath-rich index-alist pos)
    (aero-breadcrumb--ipath-plain index-alist pos)))

(defvar aero-breadcrumb-idle-time 1
  "Control idle time before requesting new aero-breadcrumbs.")

(defvar-local aero-breadcrumb--idle-timer nil
  "Timer used by `aero-breadcrumb--ipath-alist'.")

(defvar-local aero-breadcrumb--last-update-tick 0
  "Last time `aero-breadcrumb--ipath-alist' asked for an update.")

(defun aero-breadcrumb--ipath-alist ()
  "Return `imenu--index-alist', maybe arrange for its update."
  (let ((nochangep (= (buffer-chars-modified-tick) aero-breadcrumb--last-update-tick))
        (buf (current-buffer)))
    (unless nochangep
      (setq aero-breadcrumb--last-update-tick (buffer-chars-modified-tick))
      (when aero-breadcrumb--idle-timer (cancel-timer aero-breadcrumb--idle-timer))
      (setq aero-breadcrumb--idle-timer
            (run-with-idle-timer
             aero-breadcrumb-idle-time nil
             (lambda ()
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (setq aero-breadcrumb--last-update-tick (buffer-chars-modified-tick))
                   (let ((non-essential t)
                         (imenu-auto-rescan t))
                     (ignore-errors
                       (imenu--make-index-alist t))
                     (setq aero-breadcrumb--ipath-plain-cache nil)
                     (when (get-buffer-window buf t)
                       (force-mode-line-update t)))))))))
    imenu--index-alist))

(defun aero-breadcrumb--length (len)
  "Interpret LEN using `window-width' and return a number."
  (cond ((floatp len) (* (window-width) len))
        (t len)))

(defun aero-breadcrumb--format-ipath-node (p more)
  (propertize p 'face (if more
                          '(:inherit shadow)
                        '(:inherit (font-lock-function-name-face shadow)))
              'aero-breadcrumb-dont-shorten (null more)))

(defun aero-breadcrumb--org-outline-path ()
  "Return the heading hierarchy at point using org's outline tree.
Walks up from point via `org-up-heading-safe', which is O(depth) and
leverages the org-element cache, making it fast enough for every redisplay."
  (when (ignore-errors (org-back-to-heading t))
    (let ((path (list (org-get-heading t t t t))))
      (save-excursion
        (while (org-up-heading-safe)
          (push (org-get-heading t t t t) path)))
      path)))

(defun aero-breadcrumb-crumbs ()
  "Describe point inside the Imenu tree of current file.
In org-mode, bypasses imenu entirely and walks the outline tree directly
for instant updates with no idle timer dependency."
  (let ((sep (propertize " > " 'face '(:inherit shadow))))
    (if (derived-mode-p 'org-mode)
        (save-excursion
          (when-let* ((path (aero-breadcrumb--org-outline-path)))
            (aero-breadcrumb--summarize
             (cl-loop
              for (p . more) on path
              collect (aero-breadcrumb--format-ipath-node p more))
             (aero-breadcrumb--length 0.98)
             sep)))
      (when-let* ((alist (aero-breadcrumb--ipath-alist)))
        (when (cl-some #'identity alist)
          (aero-breadcrumb--summarize
           (cl-loop
            for (p . more) on (aero-breadcrumb-ipath alist (point))
            collect (aero-breadcrumb--format-ipath-node p more))
           (aero-breadcrumb--length 0.98)
           sep))))))

(defun aero-breadcrumb--summarize (crumbs cutoff separator)
  "Return a string that summarizes CRUMBS, a list of strings.
    \"Summarization\" consists of truncating some CRUMBS to 1
    character.  Rightmost members of CRUMBS are summarized last.
    Members with a `aero-breadcrumb-dont-shorten' are never truncated.
    Aim for a return string that is at most CUTOFF characters long.
    Join the crumbs with SEPARATOR."
  (let ((rcrumbs
         (cl-loop
          for available = (- cutoff used)
          for (c . more) on (reverse crumbs)
          for seplen = (if more (length separator) 0)
          for shorten-p = (unless (get-text-property 0 'aero-breadcrumb-dont-shorten c)
                            (> (+ (length c) seplen) available))
          for toadd = (if shorten-p (substring c 0 1) c)
          sum (+ (length toadd) seplen) into used
          collect toadd)))
    (string-join (reverse rcrumbs) separator)))

(defun aero-breadcrumb--header-line ()
  "Helper for `aero-breadcrumb-headerline-mode'."
  (let ((x (cl-remove-if #'seq-empty-p (mapcar #'funcall '(aero-breadcrumb-crumbs)))))
    (mapconcat #'identity x (propertize " : " 'face '(:inherit shadow)))))

(define-minor-mode aero-breadcrumb-local-mode
  "Header lines with aero-breadcrumbs."
  :init-value nil
  (if aero-breadcrumb-local-mode (add-to-list 'header-line-format '(:eval (aero-breadcrumb--header-line)))
    (setq header-line-format (delete '(:eval (aero-breadcrumb--header-line)) header-line-format))))

;; Now we set up the hooks, but also disable for gptel (which uses markdown-mode
;; in this config).

(add-hook 'prog-mode-hook #'aero-breadcrumb-local-mode)
(add-hook 'markdown-mode-hook #'aero-breadcrumb-local-mode)
(add-hook 'gfm-mode-hook #'aero-breadcrumb-local-mode)
(add-hook 'org-mode-hook #'aero-breadcrumb-local-mode)

(with-eval-after-load 'gptel
  (add-hook 'gptel-mode-hook (lambda () (aero-breadcrumb-local-mode -1))))


;;; Project management

;; Nearly all my code is organized within projects, and navigated using this
;; built-in package.

;; Note that we can't use `:hook` for the `project-find-functions` because
;; `project-find-functions` doesn't end in "-hook", and we can't use this in
;; `:init` because it won't be defined yet.

(package! project :builtin
  :after (general)

  :preface
  (defun aero/project-root-override (dir)
    "Find DIR's project root by searching for a '.project.el' file.

  If this file exists, it marks the project root. For convenient compatibility with Projectile,
  '.projectile' is also considered a project root marker.

  https://jmthornton.net/blog/p/emacs-project-override"
    (let ((root (or (locate-dominating-file dir ".project.el")
                    (locate-dominating-file dir ".projectile")))
          (backend (ignore-errors (vc-responsible-backend dir))))
      (when root (if (version<= emacs-version "28")
                     (cons 'vc root)
                   (list 'vc backend root)))))

  (defun aero/project-switch-magit ()
    "Call magit-status on the project being switched to."
    (interactive)
    (magit-status project-current-directory-override))

  (defun aero/project-switch-claude ()
    "Launch Claude Code in the project being switched to."
    (interactive)
    (let ((default-directory project-current-directory-override))
      (aero/claude)))

  :custom
  ;; Globally ignored stuff
  (project-vc-ignores '("node_modules/" "target/" "dist/" ".nx/cache/" ".claude/worktrees/"))
  (project-vc-extra-root-markers '(".project.el" ".projectile" ".git"))
  (project-compilation-buffer-name-function #'project-prefixed-buffer-name)

  :config
  (add-hook 'project-find-functions #'aero/project-root-override)
  (setq project-switch-commands '((project-find-file "Find file" "f")
                                  (aero/project-switch-magit "Magit status" "g")
                                  (project-eshell "Eshell" "e")
                                  (aero/project-switch-claude "Claude Code" "c")
                                  (project-find-dir "Find directory" "d")
                                  (project-find-regexp "Find regexp" "r")
                                  (project-any-command "Any command" "a")))

  (aero-leader-def
    "pf" 'project-find-file
    "pp" 'project-switch-project
    "p:" 'project-shell-command
    "p&" 'project-async-shell-command
    "p'" 'project-eshell
    "p\"" 'aero/project-eshell-new
    "p`" 'project-shell
    "p%" 'project-query-replace-regexp
    "cp" 'project-compile))


;;; Magit

;; One of the truly great packages in Emacs

(package! magit :borg "magit/magit"
  :after (general)
  :commands (magit-blame
             magit-commit
             magit-diff-unstaged
             magit-init
             magit-stage-file
             magit-status
             magit-unstage-file
             magit-blame-mode)
  :init
  (aero-leader-def
    "gs" 'magit-status
    "gb" 'magit-blame
    ;; these live in :config, so load magit before calling them
    "gp" '((lambda () (interactive)
             (require 'magit)
             (call-interactively #'aero/pull-pr))
           :which-key "pull PR")
    "gd" '((lambda () (interactive)
             (require 'magit)
             (call-interactively #'aero/diff-against-main))
           :which-key "diff vs main/master")
    "gl" '(:ignore t :which-key "log")
    "glb" 'magit-log-buffer-file
    "gld" 'magit-log-trace-definition
    "gll" 'magit-log-head
    "gfS" 'magit-stage-file
    "gfU" 'magit-unstage-file
    "gm" '(:ignore t :which-key "smerge")
    "gmm" 'smerge-start-session
    "gmu" 'smerge-keep-upper
    "gml" 'smerge-keep-lower
    "gmn" 'smerge-next
    "gmp" 'smerge-prev
    "gma" 'smerge-keep-all
    "gmE" 'smerge-ediff)

  :custom
  (magit-display-buffer-function #'aero/magit-display-buffer)
  (magit-buffer-name-format "%x%M%v: %t%x")
  (magit-list-refs-sortby "-creatordate")
  (magit-diff-paint-whitespace-lines 'both)
  (magit-diff-refine-hunk 'all)
  (magit-diff-refine-ignore-whitespace t)
  (git-commit-style-convention-checks '(non-empty-second-line overlong-summary-line))
  (git-commit-summary-max-length 50)
  (git-commit-fill-column 72)
  (magit-commit-show-diff nil)

  :config
  ;; Use Homebrew git instead of Apple's /usr/bin/git for better performance on macOS
  (when (system-is-mac)
    (setq magit-git-executable "/opt/homebrew/bin/git"))

  (add-hook 'with-editor-mode-hook #'evil-insert-state)

  ;; Like `magit-display-buffer-same-window-except-diff-v1' but also keeps the
  ;; process log in the current window instead of forcing it into another window
  ;; or frame.
  (defun aero/magit-display-buffer (buffer)
    (display-buffer buffer '(display-buffer-same-window)))

  (defun aero/truncate-lines-off () (toggle-truncate-lines -1))
  (add-hook 'magit-status-mode-hook #'aero/truncate-lines-off)

  ;; magit's status buffer defaults to `--ignore-submodules=none', which
  ;; overrides the `ignore = untracked' that .gitmodules sets for every drone, so
  ;; the build output (.elc, autoloads) in each drone shows up as dirty. Only
  ;; hide untracked content: modified files and moved pins still show.
  (put 'magit-status-mode 'magit-diff-default-arguments
       '("--no-ext-diff" "--ignore-submodules=untracked"))

  (defun aero/magit-diff-default-branch (&optional args)
    "Show diff of default branch to working tree."
    (interactive (list (magit-diff-arguments)))
    (magit-diff-working-tree
     (replace-regexp-in-string "refs/remotes/origin/" ""
                               (magit-git-string "symbolic-ref" "refs/remotes/origin/HEAD"))
     args))

  (defun aero/magit--color-buffer (proc &rest args)
    (interactive)
    (with-current-buffer (process-buffer proc)
      (read-only-mode -1)
      (ansi-color-apply-on-region (point-min) (point-max))
      (read-only-mode 1)))
  (advice-add 'magit-process-filter :after #'aero/magit--color-buffer)

  (defun aero/--pr-repo-dir ()
    "Return the repo directory PR commands should act on.
Use the current repo, unless it is Thornlog or there is none, in which case
prompt for a repo name that must exist under ~/src."
    (let ((top (magit-toplevel)))
      (if (and top (not (string-match-p "/thornlog/" top)))
          top
        (let* ((name (string-trim (read-string "Repository in ~/src: ")))
               (dir (expand-file-name name "~/src")))
          (when (string-empty-p name)
            (user-error "No repository given"))
          (unless (file-exists-p (expand-file-name ".git" dir))
            (user-error "~/src/%s is not a git repository" name))
          (file-name-as-directory dir)))))

  (defun aero/--pr-read-args ()
    "Read (PR DIR) for the PR commands."
    (let* ((dir (aero/--pr-repo-dir))
           (pr (string-trim (read-string "Enter PR number: "))))
      (list pr dir)))

  (defun aero/fetch-pr (pr &optional dir)
    "Fetch GH(E) pull request PR into the branch `pr/PR' in DIR and open Magit.
Same as the `git pr' alias, minus the checkout. Return the branch name."
    (interactive (aero/--pr-read-args))
    (unless (string-match-p "\\`[0-9]+\\'" pr)
      (user-error "Invalid PR number: %s" pr))
    (let* ((dir (or dir (aero/--pr-repo-dir)))
           (default-directory dir)
           (branch (format "pr/%s" pr)))
      (unless (zerop (magit-call-git "fetch" "-fu" "origin"
                                     (format "refs/pull/%s/head:%s" pr branch)))
        (magit-refresh)
        (user-error "Fetching PR %s failed, see the magit process buffer" pr))
      (when (called-interactively-p 'any)
        (magit-status dir)
        (message "Fetched PR %s into %s" pr branch))
      branch))

  (defun aero/pull-pr (pr &optional dir)
    "Fetch pull request PR into `pr/PR' in DIR, check it out, and open Magit."
    (interactive (aero/--pr-read-args))
    (let* ((dir (or dir (aero/--pr-repo-dir)))
           (default-directory dir)
           (branch (aero/fetch-pr pr dir)))
      (unless (zerop (magit-call-git "checkout" branch))
        (magit-status dir)
        (user-error "Checking out %s failed, see the magit process buffer" branch))
      (magit-status dir)
      (message "Checked out PR %s as %s" pr branch)))

  (defun aero/diff-against-main ()
    "Diff HEAD against its merge-base with origin's main or master branch.
Three-dot range, so the result matches GitHub's \"Files changed\" tab."
    (interactive)
    (let ((base (seq-find (lambda (b) (magit-rev-verify (concat "origin/" b)))
                          '("main" "master"))))
      (unless base
        (user-error "Neither origin/main nor origin/master exists"))
      (magit-diff-range (format "origin/%s...HEAD" base))))

  (with-eval-after-load 'magit-diff
    (transient-append-suffix 'magit-diff "r"
      '("m" "Merge-base vs main/master" aero/diff-against-main))))

;;;; Git master

;; This is an Emacs version of a git alias I use a lot, and running it here is a
;; lot faster than starting up Magit on MacOS. Magit is just as fast as this
;; command on Linux, but it's still convenient.
(defun aero/project-git-sync-master ()
  "In the current project root, switch to master, pull, and update.
Show status and update submodules."
  (interactive)
  (let ((default-directory (project-root (project-current))))
    (async-shell-command
     "git switch master && git pull && git submodule update && git status -sb"
     "*project-git-sync-master*")))

;;;; git-gutter

;; Provides a visual indicator of changes in the gutter. I use it to quickly see
;; what's changed in a file. The backends is set to git by default, and only
;; loads the others if they actually exist on the system, which they never do.

;; On focus return, only the current buffer is updated rather than all visible
;; windows. This avoids spawning multiple git subprocesses on every Cmd-Tab.
;; Other buffers update via git-gutter's own internal hooks when they become
;; active.

(package! git-gutter :borg "emacsorphanage/git-gutter"
  :hook ((prog-mode text-mode conf-mode) . git-gutter-mode)
  :custom
  (git-gutter:visual-line t)
  (git-gutter:disabled-modes '(so-long-mode
                               image-mode asm-mode
                               doc-view-mode
                               fundamental-mode image-mode pdf-view-mode
                               org-agenda-mode))
  (git-gutter:update-interval 2)
  (git-gutter:handled-backends
   (cons 'git (cl-remove-if-not #'executable-find (list 'hg 'svn 'bzr)
                                :key #'symbol-name)))

  :config
  (add-hook 'focus-in-hook #'git-gutter))

;;;;; git-gutter-fringe

;; Redefine the fringe bitmap definer to a no-op in GUI, if it's not already
;; bound, otherwise git-gutter-fringe will error. I've never tracked down the
;; real cause, but this makes things work smoothly.

(when (display-graphic-p)
  (unless (fboundp 'define-fringe-bitmap)
    (defun define-fringe-bitmap (bitmap &rest _)
      "This is a no-op placeholder function."
      ;; Return the symbol, just like the normal function does.
      bitmap))

  ;; The actual package, which moves the git-gutter functionality to the buffer
  ;; fringe where it doesn't push text around.

  ;; The fringe bitmaps are a thin bar, expecting the theme to give them suitable
  ;; coloring. The functionality is disabled in Tramp because it hogs the
  ;; connection bandwidth.

  (package! git-gutter-fringe :borg "emacsorphanage/git-gutter-fringe" :after (git-gutter)
    :custom
    (fringes-outside-margins t)

    :config
    (define-fringe-bitmap 'git-gutter-fr:added [224]
      nil nil '(center repeated))
    (define-fringe-bitmap 'git-gutter-fr:modified [224]
      nil nil '(center repeated))
    (define-fringe-bitmap 'git-gutter-fr:deleted
      [0 0 0 0 0 0 0 0 0 0 0 0 0 128 192 224 240 248]
      nil nil 'bottom)

    (defun git-gutter-find-file-hook ()
      (git-gutter-mode
       (if (file-remote-p (buffer-file-name))
           0
         1)))
    (add-hook 'find-file-hook #'git-gutter-find-file-hook)))

;;;; Ediff

;; A decent way to compare diffs. I've set it up to split horizontally and use a
;; plain window setup.

(package! ediff :builtin
  :commands (ediff ediff3)
  :custom
  (ediff-split-window-function #'split-window-horizontally )
  (ediff-window-setup-function #'ediff-setup-windows-plain))

;;;; Git-link

;; Super simple way to get a link to a file or line in a file on GitHub

(package! git-link :borg "sshaw/git-link"
  :after (general)
  :commands (git-link git-link-commit git-link-homepage)
  :init (aero-leader-def "gL" 'git-link))


;;; Org mode and org agenda

;; Org is an incredibly powerful tool in Emacs, and I make the most use of it
;; for task management and note-taking.

;;;; Org helper functions

;; Before the actual package config, let's define some useful functions.
(defun aero/org-collapse-entry-if-done ()
  "Collapse the current entry if it is marked as DONE."
  (when (member org-state '("DONE"))
    (outline-hide-subtree)))

(defun aero/org-expand-entry-if-todo ()
  "Expand the current entry if it is marked as TODO."
  (when (member org-state '("TODO"))
    (outline-show-subtree)))

(defun aero/org-save-current-buffer-if-modified ()
  "Save only the current buffer, if modified.
A todo-state change only dirties the current buffer, so there's no need to
save every open org buffer (`org-save-all-org-buffers' does that)."
  (when (buffer-modified-p)
    (save-buffer)))

(defun aero/org-insert-modified-timestamp-now ()
  "Insert a modified property with the current time."
  (interactive)
  (org-set-property "modified" (format-time-string "[%Y-%m-%d %a %H:%M]")))

(defun aero/org-capture-created-timestamp ()
  "Return formatted timestamp for org-capture CREATED property."
  (format-time-string "[%Y-%m-%d %a %H:%M]"))

;; Reordering is based on
;; https://ag91.github.io/blog/2022/03/12/org-agenda-keep-the-buffer-order-untouched-after-saving-all-modified-org-buffers/
(defun aero/reorder-buffer-list (new-list)
  (while new-list
    (bury-buffer (car new-list))
    (setq new-list (cdr new-list))))

(defun aero/keep-buffer-list-unaltered (orig-fun &rest args)
  (let ((buffers (buffer-list))
        (result (apply orig-fun args)))
    (aero/reorder-buffer-list buffers)
    result))

(defun org-schedule-and-refile ()
  "Schedule the current entry and refile it."
  (interactive)
  (org-schedule t)
  (org-refile))

(defun org-deadline-and-refile ()
  "Deadline the current entry and refile it."
  (interactive)
  (org-deadline t)
  (org-refile))

(defun aero/org-agenda-format-date (date)
  "Format a DATE string for display in the daily/weekly agenda.
  This function makes sure that dates are aligned for easy reading."
  (require 'cal-iso)
  (let* ((dayname (calendar-day-name date))
         (day (cadr date))
         (month (car date))
         (monthname (calendar-month-name month))

         ;; divisor must be float so (/) doesn't do integer division
         (quarter (round (/ (1+ month) 3.0)))

         (year (nth 2 date))
         (iso-week (org-days-to-iso-week
                    (calendar-absolute-from-gregorian date)))
         (day-of-week (calendar-day-of-week date))
         (weekstring (if (= day-of-week 1)
                         (format " W%02d" iso-week)
                       "")))
    (format "%-10s %2d %s %4d%s   (Q%s)"
            dayname day monthname year weekstring quarter)))

(defun aero/org-deindent-on-return (&rest _)
  "De-indent current line if only whitespace before point when pressing ENTER.

This behavior is IDIOTIC and I cannot suffer to live with this
automatic indentation any longer."
  (when (and (derived-mode-p 'org-mode)
             (save-excursion
               (move-beginning-of-line 1)
               (looking-at-p "[ \t]*$")))
    (delete-horizontal-space)))

;;;;; Org formatting helpers

;; Call on region or line at point to apply formatting markers
(defun aero/org-apply-format (prefix suffix)
  "Apply the specified PREFIX and SUFFIX to the active region or current line.
  If there is an active region, wrap it directly. If there is no active region,
  apply to the current line, ignoring leading whitespace."
  (interactive "sPrefix: \nsSuffix: ")
  (let* ((use-region (region-active-p))
         (beg (if use-region
                  (region-beginning)
                (save-excursion
                  (beginning-of-line)
                  (skip-chars-forward " \t") ; ignore leading whitespace
                  (point))))
         (end (if use-region
                  (region-end)
                (line-end-position)))
         (text (buffer-substring-no-properties beg end)))
    (delete-region beg end)
    (insert (concat prefix text suffix))))

(defun aero/org-apply-bold ()
  "Wrap region or line in Org *bold* markers."
  (interactive)
  (aero/org-apply-format "*" "*"))

(defun aero/org-apply-italic ()
  "Wrap region or line in Org /italic/ markers."
  (interactive)
  (aero/org-apply-format "/" "/"))

(defun aero/org-apply-strike-through ()
  "Wrap region or line in Org +strike-through+ markers."
  (interactive)
  (aero/org-apply-format "+" "+"))

(defun aero/org-apply-verbatim ()
  "Wrap region or line in Org =verbatim= markers."
  (interactive)
  (aero/org-apply-format "=" "="))

(defun aero/org-apply-code ()
  "Wrap region or line in Org ~code~ markers."
  (interactive)
  (aero/org-apply-format "~" "~"))

;;;;; Org link helpers

;; Fetch a page title from the web and wrap a URL at point into a proper org
;; link.
(defun aero/decode-html-entities (str)
  "Decode HTML entities in STR, including named and numeric forms."
  (let ((named '(("&amp;" . "&") ("&lt;" . "<") ("&gt;" . ">")
                 ("&quot;" . "\"") ("&apos;" . "'") ("&nbsp;" . " "))))
    (dolist (pair named)
      (setq str (replace-regexp-in-string (car pair) (cdr pair) str t t)))
    ;; decimal numeric entities: &#N;
    (setq str (replace-regexp-in-string
               "&#\\([0-9]+\\);"
               (lambda (m) (char-to-string (string-to-number (match-string 1 m))))
               str t))
    ;; hex numeric entities: &#xN;
    (setq str (replace-regexp-in-string
               "&#x\\([0-9a-fA-F]+\\);"
               (lambda (m) (char-to-string (string-to-number (match-string 1 m) 16)))
               str t))
    str))

(defun aero/fetch-url-title (url)
  "Synchronously fetch and return the HTML page title for URL."
  (unless (string-match-p "\\`https?://" url)
    (user-error "Cannot fetch title for non-HTTP URL: %s" url))
  (let ((buf (url-retrieve-synchronously url t t 15)))
    (when buf
      (unwind-protect
          (with-current-buffer buf
            (set-buffer-multibyte t)
            (goto-char (point-min))
            (when (re-search-forward "\r?\n\r?\n" nil t)
              (let* ((case-fold-search t)
                     (html (buffer-substring-no-properties (point) (point-max))))
                (when (string-match "<title[^>]*>\\([^<]+\\)</title>" html)
                  (aero/decode-html-entities
                   (string-trim
                    (replace-regexp-in-string
                     "[ \t\r\n]+" " " (match-string 1 html))))))))
        (kill-buffer buf)))))

(defun aero/org-url-to-titled-link ()
  "Replace URL at point with an org link [[URL][page title]].
  Works on both plain URLs and existing org-mode links."
  (interactive)
  (let* ((context (org-element-context))
         (is-link (and context (eq (car context) 'link)))
         (url (if is-link
                  (org-element-property :raw-link context)
                (thing-at-point 'url t)))
         (bounds (if is-link
                     (cons (org-element-property :begin context)
                           (org-element-property :end context))
                   (bounds-of-thing-at-point 'url))))
    (unless url
      (user-error "No URL at point"))
    (unless bounds
      (user-error "Cannot determine bounds of URL at point"))
    (message "Fetching title for %s..." url)
    (let ((title (aero/fetch-url-title url)))
      (unless title
        (user-error "Could not fetch title for %s" url))
      (delete-region (car bounds) (cdr bounds))
      (insert (format "[[%s][%s]]" url title)))))

;;;; Org HTML export

;; For printing notes (exam sheets and the like). A file picks its own output
;; path with an `#+export_file_name:' keyword, relative to the file. Otherwise
;; the HTML lands in `aero/org-export-directory'.

(defvar aero/org-export-directory (expand-file-name "exports/" aero/thornlog-path)
  "Fallback directory for `aero/org-export-html-open' output.
An `#+export_file_name:' keyword in the org file takes precedence.")

(defun aero/org-export-strip-id-links (text backend _info)
  "Reduce `id:' links in exported TEXT to their description, they are dead in print."
  (if (eq backend 'html)
      (replace-regexp-in-string "<a href=\"[^\"]*#ID-[^\"]*\">\\([^<]*\\)</a>" "\\1" text)
    text))

(defun aero/org-export-html-open ()
  "Export the current org buffer to HTML and open it in the default browser.
Drops `id:' links, which go nowhere in print."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not an org buffer"))
  (require 'ox-html)
  (let* ((named (save-excursion
                  (save-restriction
                    (widen)
                    (goto-char (point-min))
                    (re-search-forward "^#\\+export_file_name:" nil t))))
         (file (if named
                   (expand-file-name (org-export-output-file-name ".html"))
                 (expand-file-name
                  (concat (file-name-base buffer-file-name) ".html")
                  aero/org-export-directory))))
    (make-directory (file-name-directory file) t)
    (let ((org-export-filter-link-functions
           (cons #'aero/org-export-strip-id-links org-export-filter-link-functions)))
      (org-export-to-file 'html file))
    (aero/xdg-open file)
    (message "Exported %s" file)))

;;;; Org-element cache guard

;; The cache can desync from its buffer (out-of-band writes by Syncthing,
;; routines and the MCP layer). Org then calls `display-warning' from inside its
;; parse loop, thousands of times. Each warning inserts into *Warnings*, which
;; triggers font-lock and a GC over an ever-growing text-property tree, in C,
;; where C-g cannot interrupt it (seen Jun, Jul and Nov 2026, the last on stable
;; Emacs 31.1). Two guards, so a desync degrades to a slow uncached parse
;; instead of a frozen Emacs.
;;
;; First, thornlog's .dir-locals.el turns the cache off, but dir-locals only
;; apply after the major mode body has run, and `org-mode' itself calls
;; `org-element-at-point' (startup visibility) before that. So the first parse
;; of every freshly visited thornlog file ran with the cache on. Bind it off
;; for the whole `org-mode' call instead.

(defun aero/org-mode-no-cache-in-thornlog (orig &rest args)
  "Call ORIG with the default `org-element-use-cache' off for thornlog files.
Sets the default rather than let-binding, because the dir-local value gets
applied inside this call and Emacs warns when a let-bound variable turns
buffer-local."
  (if (and buffer-file-name
           (string-prefix-p aero/thornlog-path (expand-file-name buffer-file-name)))
      (let ((old (default-value 'org-element-use-cache)))
        (unwind-protect
            (progn (setq-default org-element-use-cache nil)
                   (apply orig args))
          (setq-default org-element-use-cache old)))
    (apply orig args)))

(advice-add 'org-mode :around #'aero/org-mode-no-cache-in-thornlog)

;; Second, a tripwire that applies everywhere (the cache stays on outside
;; thornlog, for source-block checks). The first cache warning in a buffer
;; drops the warning, disables the cache in that buffer and resets it. Later
;; parses are uncached, so no warning can repeat.

(defun aero/org-element-cache-warning-guard (orig type message &rest args)
  "Turn org-element cache warnings into a one-shot cache disable.
ORIG, TYPE, MESSAGE and ARGS are those of `display-warning'."
  (if (and (consp type) (eq (car type) 'org-element)
           (eq (cadr type) 'org-element-cache))
      (progn
        (when org-element-use-cache
          (message "org-element cache desynced in %s, disabled for this buffer (%.200s)"
                   (buffer-name) message))
        (setq-local org-element-use-cache nil)
        (ignore-errors (org-element-cache-reset)))
    (apply orig type message args)))

(advice-add 'display-warning :around #'aero/org-element-cache-warning-guard)

;;;; Org package

;; Now for the actual package configuration. This is a long one, so I've made a
;; lot of comments within the code block rather than putting everything up here.

(package! org :builtin
  :preface

  :custom
  ;; don't persist the element cache to disk; prevents stale cache from
  ;; surviving across sessions (the in-session race condition is handled
  ;; by aero/org-suspend-indent-before-revert below)
  (org-element-cache-persistent nil)

  ;; keep the element cache on by default. it used to be disabled
  ;; globally here because thornlog's agenda/roam files get rewritten
  ;; out-of-band (Syncthing, org-roam, automated routines), and on this
  ;; Emacs build that desync pegged a core in unbreakable C-level GC
  ;; instead of reparsing (seen twice: Jun 2026, Jul 2026). But that
  ;; out-of-band rewrite risk only applies to the thornlog directory, not
  ;; this file, and disabling the cache globally made org-babel-tangle on
  ;; this config pathologically slow (every source-block context check
  ;; became a full uncached parse). The disable now lives in
  ;; ~/Documents/thornlog/.dir-locals.el, scoped to where the actual risk
  ;; is.
  (org-element-use-cache t)

  (org-hide-leading-stars t)
  (org-pretty-entities t)
  (org-use-sub-superscripts '{}) ; only treat _{x}/^{x} as sub/superscript, not bare a_b
  (org-indent-mode-turns-on-hiding-stars nil) ; why would this even exist??
  (org-fontify-quote-and-verse-blocks t)
  (org-insert-heading-respect-content t) ; insert headings after current subtree
  (org-fold-catch-invisible-edits 'smart) ; don't accidentally remove hidden text
  (org-startup-with-inline-images t) ; default to showing images on startup
  (org-startup-indented t)
  (org-log-done 'time) ; log time when item is marked done
  (org-log-into-drawer t) ; put logs in LOGBOOK
  (org-refile-use-outline-path t) ; show path to outline level during refile
  (org-fontify-done-headline t) ; let theme strike out done items
  (org-return-follows-link t) ; follow links with RET

  ;; always put blank before new headings, but be smart about list items
  (org-blank-before-new-entry '((heading . t) (plain-list-item . auto)))

  ;; re-scale images to 400px if no with attribute is set (see
  ;; https://lists.gnu.org/archive/html/emacs-orgmode/2012-08/msg01402.html)
  (org-image-actual-width '(400))

  (org-capture-templates
   `(("t" "Deadline/Scheduled Task" entry
      (file ,(expand-file-name "todo.org" aero/roam-path))
      "* TODO [#E] %?\nSCHEDULED: %t\n:PROPERTIES:\n:CREATED: %(aero/org-capture-created-timestamp)\n:END:\n\n"
      :empty-lines 1)
     ("p" "Ticket (PR)" entry
      (file ,(expand-file-name "todo.org" aero/roam-path))
      "* TICKET [#E] %?\nSCHEDULED: %t\n:PROPERTIES:\n:CREATED: %(aero/org-capture-created-timestamp)\n:END:\n"
      :empty-lines 1)
     ("r" "Review (PR or tech design)" entry
      (file ,(expand-file-name "todo.org" aero/roam-path))
      "* REVIEW [#B] %? :review:\nSCHEDULED: %t DEADLINE: %t\n:PROPERTIES:\n:CREATED: %(aero/org-capture-created-timestamp)\n:END:\nLink: "
      :empty-lines 1)
     ("s" "School inbox item" entry
      (file+headline
       ,(expand-file-name "school_todo.org" aero/roam-path)
       "Tasks")
      "* TODO [#B] %?\nSCHEDULED: %t\n:PROPERTIES:\n:CREATED: %(aero/org-capture-created-timestamp)\n:END:\n\n"
      :empty-lines 1)
     ("w" "Web capture (org-protocol)" entry
      (file ,(expand-file-name "todo.org" aero/roam-path))
      "* TODO [#E] Read: [[%:link][%:description]] :firefox_capture:reading:\nSCHEDULED: %t\n:PROPERTIES:\n:CREATED: %(aero/org-capture-created-timestamp)\n:END:\n%?"
      :empty-lines 1)))

  (org-todo-keywords
   '((sequence "TODO(t)" "WAITING(w!)" "INPROGRESS(p!)" "BLOCKED(b!)" "BACKLOG(l!)" "|" "DONE(d!)" "REMOVED(k)")
     (sequence "TICKET(T)" "PR(P)" "|" "DONE(d!)" "CLOSED(x)")
     (sequence "REVIEW(r)" "WAITING(w!)" "BLOCKED(b!)" "|" "DONE(d!)" "CLOSED(x)")))

  (org-use-fast-todo-selection 'expert) ; don't fuck up the window layout
  (org-default-notes-file (expand-file-name "notes_inbox.org" aero/roam-path))
  (org-priority-faces '((?A . error) ; emergency
                        (?B . warning) ; urgent, important
                        (?C . warning) ; urgent, not important
                        (?D . success) ; important, not urgent
                        (?E . success) ; neutral default
                        (?F . org-priority) ; not urgent, not important
                        (?G . org-priority) ; backburner
                        ))
  (org-priority-highest ?A)
  (org-priority-lowest ?G) ; default is C, tasks default to E in org-capture
  (org-reverse-note-order nil) ; put notes at the end of the entry, instead of the top
  (org-archive-location (concat aero/thornlog-archive-file "::* From %s"))

  ;; When editing a source block in its own mode, don't mess with windows at all
  (org-src-window-setup 'current-window)

  ;; don't consider empty lines between entries to be part of the entry
  (org-cycle-separator-lines -2)

  (org-link-frame-setup '((vm . vm-visit-folder-other-frame)
                          (vm-imap . vm-visit-imap-folder-other-frame)
                          (gnus . org-gnus-no-new-news)
                          (file . find-file)
                          (wl . wl-other-frame)))

  ;; Add in some custom structure templates. The default has a few good ones.
  ;; You can insert these either through the menu with =SPC , i i= in Org files,
  ;; or you can type <KEY then TAB.
  (org-structure-template-alist
   '(("a" . "export ascii")
     ("c" . "citation")
     ("C" . "comment")
     ("e" . "example")
     ("E" . "export")
     ("h" . "export html")
     ("q" . "quote")
     ("s" . "src")
     ("v" . "verse")
     ("l" . "src emacs-lisp :lexical t")))

  ;; Agenda
  (org-agenda-span 1) ; days to show at a time
  (org-agenda-start-day nil) ; day to start at
  (org-agenda-start-on-weekday nil) ; start week on current day
  (org-agenda-format-date #'aero/org-agenda-format-date)
  (org-agenda-prefix-format '((agenda . " %i %?-12t% s")
                              (todo . " %i %-12:c")
                              (tags . " %i %-12:c")
                              (search . " %i %-12:c")))

  ;; all agenda files
  ;; school_todo.org is optional: a missing agenda file makes org prompt
  (org-agenda-files (seq-filter #'file-exists-p
                                `(,(expand-file-name "todo.org" aero/roam-path)
                                  ,(expand-file-name "school_todo.org" aero/roam-path)
                                  ,(expand-file-name "log.org" aero/roam-path)
                                  ,(expand-file-name "ritual.org" aero/roam-path)
                                  ,(expand-file-name "holidays.org" aero/roam-path)
                                  ,(expand-file-name "notes_inbox.org" aero/roam-path))))

  ;; holidays I don't want to display
  (holiday-bahai-holidays nil)
  (holiday-hebrew-holidays nil)
  (holiday-islamic-holidays nil)
  (holiday-christian-holidays nil)
  (holiday-oriental-holidays nil)

  ;; local holidays
  (holiday-local-holidays '((holiday-fixed 3 14 "Pi Day")
                            (holiday-fixed 10 23 "Mole Day")
                            (holiday-fixed 11 23 "Fibonacci Day")
                            (holiday-fixed 12 23 "Festivus")
                            (holiday-fixed 9 19 "Talk Like a Pirate Day")
                            (holiday-fixed 10 9 "Leif Erikson Day")
                            (holiday-fixed 5 4 "Star Wars Day")
                            (holiday-fixed 6 28 "Tau Day")

                            (holiday-fixed 2 27 "Hangover (first day)")
                            (holiday-fixed 2 28 "Hangover (second day)")
                            (holiday-fixed 2 29 "Hangover (third day)")
                            (holiday-fixed 3 1 "Hangover (fourth day)")
                            (holiday-fixed 3 2 "Hangover (fifth day)")
                            (holiday-fixed 3 3 "Hangover (sixth day)")
                            (holiday-fixed 3 4 "Hangover (seventh day)")
                            (holiday-fixed 3 5 "Hangover (eighth day)")
                            (holiday-fixed 3 6 "The Day of the Dude")))

  (org-agenda-log-mode-items nil) ; don't show closed nor clocked items
  (org-agenda-tags-column -70) ; shift tags over
  (org-agenda-sticky nil) ; don't bury on close buffer
  (org-agenda-use-tag-inheritance t)
  (org-agenda-show-log t)
  (org-agenda-skip-deadline-if-done t)
  (org-agenda-skip-deadline-prewarning-if-scheduled 'pre-scheduled)
  (org-agenda-skip-scheduled-if-done t)
  (org-agenda-skip-scheduled-if-deadline-is-shown t) ; don't duplicate deadline & scheduled
  (org-agenda-skip-timestamp-if-done t)
  (org-agenda-skip-timestamp-if-deadline-is-shown t)
  (org-agenda-show-outline-path nil) ; waste of cpu time
  (org-agenda-window-setup 'current-window) ; stop agenda opening a new window
  (org-agenda-skip-unavailable-files t)
  (org-agenda-show-future-repeats nil) ; don't show repeating tasks on future agenda dates
  (org-agenda-custom-commands
   `(("n" "Agenda and all TODOs" ((agenda "") (alltodo "")))
     ("s" "School items" agenda ""
      ((org-agenda-files '(,(expand-file-name "school_todo.org" aero/roam-path)))))
     ("o" "Agenda without school" agenda ""
      ((org-super-agenda-groups
        (cons '(:discard (:tag ("school" "class")))
              (progn (require 'org-super-agenda) org-super-agenda-groups)))))
     ("e" "Experimentation tag" tags "experimentation")))

  :init
  (aero-leader-def
    "oa" '(aero/org-agenda-list :wk "agenda")
    "oc" '(aero/org-class-agenda-list :wk "class agenda")
    "oA" '(org-agenda :wk "agenda menu")
    "os" 'org-schedule
    "od" 'org-deadline
    "oj" 'org-clock-goto
    "ot" 'aero/org-set-tags
    "or" '(aero/org-refresh-tag-alist :wk "refresh tag alist")
    "ol" 'org-store-link
    "oT" '(org-tags-view :wk "list tags")
    "vo" 'org-capture)

  :config
  (aero-mode-leader-def
    :keymaps 'org-mode-map
    "t" 'org-todo
    "f" 'org-forward-heading-same-level
    "F" 'org-backward-heading-same-level
    "w" 'org-open-at-point
    "p" 'org-priority
    "r" 'org-refile
    "s" 'org-set-property
    "e" 'org-edit-src-code
    "i" '(:ignore t :wk "insert")
    "il" 'org-insert-link
    "it" 'org-time-stamp
    "ii" 'org-insert-structure-template
    "id" '(org-insert-drawer :wk "drawer")
    "im" 'insert-meeting-task
    "U" 'aero/org-url-to-titled-link
    "A" 'aero/org-archive-cleanup
    "c" '(:ignore t :wk "clock / cell")
    "cc" '(org-babel-execute-src-block :wk "exec cell")
    "cs" 'org-babel-demarcate-block)

  (aero-mode-leader-def
    :keymaps 'org-src-mode-map
    "q" 'org-edit-src-exit
    "w" 'org-edit-src-save
    "X" 'org-edit-src-abort)

  ;; keep org-save-all from messing up buffer list
  (advice-add 'org-save-all-org-buffers :around #'aero/keep-buffer-list-unaltered)

  ;; org tries to take this binding back, so wrest control back once more
  (define-key org-mode-map (kbd "M-h") #'windmove-left)

  ;; Collapse entries when they are marked as done, and expand when reopened
  (add-hook 'org-after-todo-state-change-hook
            #'aero/org-collapse-entry-if-done)
  (add-hook 'org-after-todo-state-change-hook #'aero/org-expand-entry-if-todo)

  ;; save the file after every todo state change; depth 90 runs it after the
  ;; collapse/expand hooks so their edits land in the save
  (defvar aero/org-saving nil
    "Non-nil while `aero/org-save-after-todo-change' is saving.
Save hooks (e.g. `aero/org-roam-insert-modified-property') call the advised
commands themselves, which would otherwise recurse into another save.")
  (defun aero/org-save-after-todo-change (&rest _)
    "Save the current buffer after a todo, priority, tag or similar change."
    (when (and buffer-file-name (buffer-modified-p) (not aero/org-saving))
      (let ((aero/org-saving t))
        (save-buffer))))
  (add-hook 'org-after-todo-state-change-hook
            #'aero/org-save-after-todo-change 90)

  ;; the todo hook fires before a log note is stored, so the note edit dirties
  ;; the buffer after that save; save again once the note lands
  (defun aero/org-save-after-log-note (fn &rest args)
    "Call FN with ARGS, then save the buffer the log note was written to."
    (let ((buf (and (markerp org-log-note-marker)
                    (marker-buffer org-log-note-marker))))
      (prog1 (apply fn args)
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (aero/org-save-after-todo-change))))))
  (advice-add 'org-store-log-note :around #'aero/org-save-after-log-note)

  ;; same for the other metadata commands
  (dolist (cmd '(org-priority org-set-tags-command aero/org-set-tags
                 org-schedule org-deadline org-set-property))
    (advice-add cmd :after #'aero/org-save-after-todo-change))

  ;; Get rid of the idiotic indentation after pressing enter
  (advice-add 'org-return :after #'aero/org-deindent-on-return)
  (with-eval-after-load 'evil
    (advice-add 'evil-org-open-below :after #'aero/org-deindent-on-return))

  ;; When inside an org src-block (like right here), turn off fancy quotes and use normal pairing so that typing " inserts "" as expected.
  (add-hook 'org-src-mode-hook
            (lambda ()
              (electric-quote-local-mode -1)
              (electric-pair-local-mode +1)
              (define-key org-src-mode-map (kbd "C-c C-c") #'org-edit-src-exit)))

  ;; Also save after state change
  (add-hook 'org-after-todo-state-change-hook
            #'aero/org-save-current-buffer-if-modified)

  ;; don't auto-pair dollar signs; org treats $ as LaTeX math delimiters but
  ;; we don't use LaTeX and just want to type dollar signs normally
  (add-hook 'org-mode-hook
            (lambda ()
              (setq-local electric-pair-inhibit-predicate
                          (lambda (c)
                            (if (char-equal c ?$) t
                              (electric-pair-default-inhibit c))))))

  ;; start with all levels collapsed
  (add-hook 'org-mode-hook #'org-hide-block-all)

  ;; Apply heading-line decorations (:overline always, :strike-through on DONE
  ;; when the theme defines it) as a font-lock keyword spanning the entire
  ;; heading line with append priority. The theme's :overline lives on
  ;; org-level-N faces and gets wiped out wherever an override face (org-todo,
  ;; org-modern-tag, org-modern-priority, org-headline-done, etc.) covers the
  ;; heading text. Layering the decoration via font-lock with append means it
  ;; survives every override that doesn't also specify those attributes — the
  ;; same fix applied once for the whole line instead of per-region. Scoped
  ;; to org-mode buffers; org-agenda is unaffected.
  (defun aero/org-heading-line-face ()
    "Compute heading-line face spec at the current match.
Reads :overline from the matching org-level-N face and
:strike-through from org-headline-done when the heading is DONE.
Both attributes come from the active theme."
    (save-excursion
      (beginning-of-line)
      (when (looking-at "\\(\\*+\\) +\\(\\S-+\\)?")
        (let* ((level (min (length (match-string 1)) 8))
               (keyword (match-string 2))
               (overline (face-attribute (intern (format "org-level-%d" level))
                                         :overline nil 'default))
               (strike (and keyword
                            (member keyword (bound-and-true-p org-done-keywords))
                            (face-attribute 'org-headline-done
                                            :strike-through nil 'default)))
               (spec (append
                      (when (and overline (not (eq overline 'unspecified)))
                        (list :overline overline))
                      (when (and strike (not (eq strike 'unspecified)))
                        (list :strike-through strike)))))
          (when spec
            `(face ,spec))))))

  (add-hook 'org-mode-hook
            (lambda ()
              (font-lock-add-keywords
               nil
               '(("^\\*+ +.*$"
                  (0 (aero/org-heading-line-face) append t)))
               'append)))

  ;; Save org files when using clock
  (add-hook 'org-clock-in-hook #'org-save-all-org-buffers)
  (add-hook 'org-clock-out-hook #'org-save-all-org-buffers)

  ;; Force org-capture to not open new windows
  (defun aero/org-capture-place-template-dont-delete-windows (oldfun &rest args)
    (cl-letf (((symbol-function 'delete-other-windows) 'ignore))
      (apply oldfun args)))
  (with-eval-after-load "org-capture"
    (advice-add 'org-capture-place-template
                :around #'aero/org-capture-place-template-dont-delete-windows))

  ;; set up stuff for clock persistence
  (org-clock-persistence-insinuate)

  ;; prevent org-indent from firing during auto-revert; when revert-buffer
  ;; erases and re-inserts file contents, org-indent-refresh-maybe runs via
  ;; after-change-functions on the partially-populated buffer, org-element
  ;; tries to parse a half-written timestamp and throws an error, aborting
  ;; the revert mid-stream and leaving the buffer corrupted but marked as
  ;; modified (Syncthing + auto-revert + org-indent = race condition)
  (defvar-local aero/--org-indent-was-active nil)

  (defun aero/org-suspend-indent-before-revert ()
    "Disable org-indent-mode before revert to prevent mid-revert parse errors."
    (when (and (derived-mode-p 'org-mode)
               (bound-and-true-p org-indent-mode))
      (setq aero/--org-indent-was-active t)
      (org-indent-mode -1)))

  (defun aero/org-restore-indent-after-revert ()
    "Re-enable org-indent-mode after revert completes."
    (when (and (derived-mode-p 'org-mode)
               aero/--org-indent-was-active)
      (setq aero/--org-indent-was-active nil)
      (org-indent-mode 1)))

  (add-hook 'before-revert-hook #'aero/org-suspend-indent-before-revert)
  (add-hook 'after-revert-hook #'aero/org-restore-indent-after-revert)

  ;; auto-revert todo.org silently when the MCP server or any external process writes it;
  ;; auto-revert-mode only reloads when the buffer has no local modifications, so the
  ;; "do you want to reload?" prompt disappears without risk of clobbering edits in flight
  (defun aero/auto-revert-todo ()
    (when (and buffer-file-name
               (string-suffix-p "todo.org" buffer-file-name))
      (auto-revert-mode 1)))
  (add-hook 'org-mode-hook #'aero/auto-revert-todo))

;; Autosave any modified `org-agenda-files' buffer after 5 minutes idle. The
;; collision this guards against (a Claude/thornlog routine writing todo.org
;; while it has local edits pending) only happens once or twice a day, so
;; this just needs to shrink that window, not chase zero latency;
;; `aero/auto-revert-todo' above still owns the silent reload once the
;; buffer is clean again.
(defun aero/idle-autosave-agenda-files ()
  "Save any modified `org-agenda-files' buffer; silently revert any
unmodified one that has gone stale relative to disk (e.g. an external
process rewrote it), so a later interactive supersession prompt never
gets the chance to fire. Never touches a buffer with unsaved edits --
reverting is only for buffers with nothing local to lose. Calls
`org-agenda-files' as a function, not the raw variable, since Work Log
day-notes are added dynamically via advice and would otherwise be
skipped here entirely."
  (dolist (file (org-agenda-files))
    (when-let* ((buf (find-buffer-visiting file)))
      (with-current-buffer buf
        (if (buffer-modified-p)
            (save-buffer)
          (aero/revert-if-unmodified-and-stale file))))))

(run-with-idle-timer 300 t #'aero/idle-autosave-agenda-files)

;;;; Org-protocol

;; Handles capture requests coming in via the `org-protocol://` URL scheme. A
;; Firefox bookmarklet and a small macOS app forward the current page's link and
;; title to Emacs, which pre-fills an org-capture buffer (the "w" template
;; above) without needing to restart Emacs.

(package! org-protocol :builtin
  :config
  (setopt org-protocol-default-template-key "w"))

;;;; Org-appear

;; Show formatting markers when point is near

(package! org-appear :borg "awth13/org-appear"
  :custom (org-hide-emphasis-markers t)
  :hook (org-mode . org-appear-mode))

;;;; Org-modern

;; Some trivial UI improvements for org files. Uses the "replace" set of stars
;; for headings.

(package! org-modern :borg "minad/org-modern"
  :hook ((org-mode . org-modern-mode)
         (org-agenda-finalize-hook . org-modern-agenda))
  :custom
  (org-modern-star 'replace)

  ;; disable table styling in TUI mode where Unicode box chars render poorly
  (org-modern-table (when (display-graphic-p) t))
  (org-modern-table-vertical (when (display-graphic-p) 1))
  (org-modern-table-horizontal (when (display-graphic-p) 0.1)))

;;;; Evil-org-mode

;; Use evil in org, particularly in org-agenda. Also unblocks using aero-leader
;; chords. See https://github.com/Somelauw/evil-org-mode for a list of available
;; commands. Some of the most useful are listed here:

;; | Key | Command                     |
;; |-----+-----------------------------|
;; | j   | next line                   |
;; | k   | prev line                   |
;; | TAB | go to entry in other window |
;; | RET | go to entry in this window  |
;; | J   | priority up                 |
;; | K   | priority down               |
;; | gr  | refresh                     |
;; | H   | adjust deadline earlier     |
;; | L   | adjust deadline later       |
;; | p   | date prompt (gr) to apply   |
;; | t   | set todo status             |
;; | u   | undo                        |
;; | ct  | set tags                    |
;; | ce  | set effort                  |
;; | C   | enter capture               |
;; | gh  | show holidays               |
;; | gm  | show moon calendar          |
;; | gs  | show sunrise/sunset         |
;; | gt  | show tags                   |

;; This is the first package migrated to Borg (see the Borg section above). Its
;; source is the drone at `lib/drones/evil-org-mode`, vendored from
;; https://github.com/Somelauw/evil-org-mode and pinned at commit `b1f3097`. The
;; `:borg` recipe configures the already-assimilated drone; to update it,
;; advance the submodule pointer and review the diff.

(package! evil-org-mode :borg
  :after (evil org)
  :preface
  (defun aero/evil-org-agenda-mode ()
    "Shim in org-agenda evil mode."
    (require 'evil-org-agenda)
    (evil-org-agenda-set-keys))

  :hook ((org-mode . evil-org-mode)
         (org-agenda-mode . aero/evil-org-agenda-mode)))

;;;; Org-fancy-priorities

;; Custom display of org priorities

(package! org-fancy-priorities :borg "harrybournis/org-fancy-priorities"
  :after (org)
  :hook (org-mode . org-fancy-priorities-mode)
  :custom

  ;; Based on the Eisenhower matrix. "!" means urgent, arrows represent importance. "_" is a
  ;; "backburner" lowest priority. #A is an emergency priority, likely overriding other tasks.
  (org-fancy-priorities-list '("!!↑↑" "!↑" "!↓" "↑" "·" "↓" "_")))

;;;; Org-super-agenda

;; The workhorse of my task management. This package allows me to group tasks in
;; the agenda in a way that makes sense to me.

(package! org-super-agenda :borg "alphapapa/org-super-agenda"
  :preface
  (defun aero/org-super-agenda-without-keymap ()
    "Stops super-agenda from overriding evil-org bindings."
    (org-super-agenda-mode)
    (setq org-super-agenda-header-map nil))

  (defvar aero/org-super-agenda-timer nil)

  (defun aero/org-super-agenda-refresh ()
    "If *Org Agenda* is visible, select its window and do a proper org-agenda-redo."
    (when-let* ((win (get-buffer-window "*Org Agenda*")))
      (with-selected-window win
        (org-agenda-redo))))

  (defun aero/org-super-agenda-start-timer ()
    "Start an idle timer to refresh the super agenda after 60 seconds of inactivity."
    (interactive)
    (unless aero/org-super-agenda-timer
      (setq aero/org-super-agenda-timer
            (run-with-idle-timer 60 t #'aero/org-super-agenda-refresh))))

  (defun aero/org-super-agenda-stop-timer ()
    (interactive)
    (when aero/org-super-agenda-timer
      (cancel-timer aero/org-super-agenda-timer)
      (setq aero/org-super-agenda-timer nil)))

  (defun aero/no-visual-line-in-agenda ()
    "Keep the agenda buffer from soft-wrapping.

`global-visual-line-mode' re-enables itself on every major-mode
setup via `after-change-major-mode-hook', which fires again each
time `org-agenda-redo' rebuilds the buffer. Wrapped lines break
`org-agenda-redo's line-based scroll restoration (it diffs logical
buffer lines but recenters in screen lines), so the agenda window
creeps every refresh. Hooking here, appended so it runs after the
global mode's own hook, keeps wrapping off for good."
    (when (derived-mode-p 'org-agenda-mode)
      (visual-line-mode -1)))
  (add-hook 'after-change-major-mode-hook #'aero/no-visual-line-in-agenda t)

  :hook ((org-agenda-after-show . recenter)
         (org-agenda-mode . aero/org-super-agenda-start-timer)
         (org-agenda-mode . aero/org-super-agenda-without-keymap))

  :custom
  (org-super-agenda-groups
   '((:name "Daily Routine - In Progress" :and (:todo "STARTED" :tag "ritual" :not (:time-grid t)))
     (:name "Daily Routine" :and (:tag "ritual" :not (:time-grid t)))
     (:name "Holidays" :tag "holiday" :category ("Holiday" "Anniversaries"))
     (:name "Outstanding meetings" :and (:scheduled past :tag "meeting"))
     (:time-grid t)
     (:name "Reviews to do" :and (:tag "review"
                                  :todo "REVIEW"
                                  :not (:todo ("WAITING" "BLOCKED" "BACKLOG"))))
     (:name "Support" :tag "support")
     (:name "Waiting/blocked" :todo ("WAITING" "BLOCKED"))
     (:name "Past due" :and (:deadline past :not (:todo ("WAITING" "BLOCKED"))))
     (:name "In Progress" :todo "INPROGRESS")
     (:name "Due today" :and (:deadline today :not (:todo ("WAITING" "BLOCKED"))))
     (:name "PRs" :todo "PR")
     (:name "Tickets" :todo ("TICKET") :tag "ticket")
     (:name "Class" :tag "school" :tag "class")
     (:name "Prioritized" :not (:todo ("WAITING" "BLOCKED" "BACKLOG")
                                :tag "holiday"
                                :category ("Holiday" "Anniversaries")))
     (:name "Backlog" :todo "BACKLOG")))

  ;; add space between dates by adding space after the final group
  (org-super-agenda-final-group-separator "\n")

  ;; Force the agenda to not override evil keys on the header
  ;; https://github.com/alphapapa/org-super-agenda/issues/239
  (org-super-agenda-header-map nil)

  :config
  ;; Stop the timer if the agenda buffer is killed
  (add-hook 'kill-buffer-hook
            (lambda ()
              (when (string= (buffer-name) "*Org Agenda*")
                (aero/org-super-agenda-stop-timer)))))

;;;; Org-download

;; Allow drag-and-drop of images from browser, finder, etc.

(package! org-download :borg "abo-abo/org-download"
  :after (org general)
  :commands (org-download-clipboard org-download-yank org-download-screenshot)
  :custom (org-download-method 'directory)
  :init
  (aero-mode-leader-def
    :keymaps 'org-mode-map
    "ic" '(org-download-clipboard :wk "insert image from clipboard")))

;;;; Functions for the org agenda

(defun aero/org-agenda-list ()
  "`org-agenda', skipping command menu to list, hiding school and class items.
Those live in the class agenda (`aero/org-class-agenda-list')."
  (interactive)
  (org-agenda nil "o"))

(defun aero/org-class-agenda-list ()
  "`org-agenda', skipping command menu to list."
  (interactive)
  (org-agenda nil "s"))

(defun aero/org-agenda-todo ()
  "`org-agenda', skipping command menu to todos."
  (interactive)
  (org-agenda nil "t"))

(defun aero/org-agenda-new ()
  "Create a new task at the current agenda item."
  (interactive)
  (org-agenda-switch-to)
  (org-capture 0))

(defun insert-todays-timestamp-at-entry-end ()
  "Insert today's timestamp at the end of the current org entry."
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (end-of-line)
    (insert " ")
    (org-insert-time-stamp (current-time) nil)))

(defvar aero/agenda-transient-buffers '("*Calendar*" " *Agenda Commands*")
  "Buffers opened as side-effects of agenda operations that should be
dismissed along with the agenda itself.")

(defun aero/local-quit-agenda ()
  "Quit agenda buffer in current frame only, without affecting other frames.
Dismisses transient side-effect buffers (calendar, etc.) and switches to
a live non-transient previous buffer."
  (interactive)
  (let* ((agenda-buf (current-buffer))
         (current-window (selected-window))
         (transient-p (lambda (buf)
                        (cl-some (lambda (name) (string= (buffer-name buf) name))
                                 aero/agenda-transient-buffers)))
         (prev-buf (cl-find-if
                    (lambda (entry)
                      (let ((buf (car entry)))
                        (and (not (eq buf agenda-buf))
                             (buffer-live-p buf)
                             (not (funcall transient-p buf)))))
                    (window-prev-buffers)))
         (target (or (and prev-buf (car prev-buf))
                     (let ((other (other-buffer agenda-buf t)))
                       (and (buffer-live-p other)
                            (not (funcall transient-p other))
                            other))
                     (get-buffer-create "*scratch*"))))
    (dolist (name aero/agenda-transient-buffers)
      (when-let* ((buf (get-buffer name)))
        (kill-buffer buf)))
    (switch-to-buffer target)
    (set-window-prev-buffers current-window
                             (cl-remove agenda-buf (window-prev-buffers current-window) :key #'car))
    (bury-buffer agenda-buf)))
(with-eval-after-load 'org-agenda
  (define-key org-agenda-mode-map "q" #'aero/local-quit-agenda))

;; org-agenda appends view state ("Day Ddl Grid Habit": span, deadlines,
;; time grid, habits) to the mode name. It is noise in the modeline.
(with-eval-after-load 'org-agenda
  (advice-add 'org-agenda-set-mode-name :override
              (lambda () (setq mode-name "Org-Agenda"))))

;;;;; Auto-save after org-agenda changes

;; Automatically save files after making changes through org-agenda to prevent
;; data loss.
(defun aero/org-agenda-save-modified-buffers (&rest _)
  "Save all modified org buffers after agenda operations."
  (org-save-all-org-buffers))

(with-eval-after-load 'org-agenda
  (advice-add 'org-agenda-todo :after #'aero/org-agenda-save-modified-buffers)
  (advice-add 'org-agenda-schedule :after #'aero/org-agenda-save-modified-buffers)
  (advice-add 'org-agenda-deadline :after #'aero/org-agenda-save-modified-buffers)
  (advice-add 'org-agenda-priority :after #'aero/org-agenda-save-modified-buffers)
  (advice-add 'org-agenda-set-tags :after #'aero/org-agenda-save-modified-buffers)
  (advice-add 'org-agenda-refile :after #'aero/org-agenda-save-modified-buffers))

;;;;; Work Log day-notes in the agenda

;; Work Log day notes are split one file per day, so no fixed filename belongs in
;; `org-agenda-files'. Today's file doesn't exist until the day-note command creates it. Instead of
;; scanning every note in `aero/roam-path', list that one directory and keep the N most recent Work
;; Log filenames. Advising `org-agenda-files' itself, rather than the static list, covers every
;; agenda entry point.

(defconst aero/work-log-file-regexp
  "\\`[0-9]\\{14\\}-work_log_[a-z]+_\\([a-z]+\\)_\\([0-9]\\{2\\}\\)_\\([0-9]\\{4\\}\\)\\.org\\'"
  "Work Log day-note filename pattern in `aero/roam-path', capturing
month name, day, and year (e.g. \"work_log_monday_september_14_2026.org\"
captures \"september\" \"14\" \"2026\").")

(defconst aero/month-name-to-number
  '(("january" . 1) ("february" . 2) ("march" . 3) ("april" . 4)
    ("may" . 5) ("june" . 6) ("july" . 7) ("august" . 8)
    ("september" . 9) ("october" . 10) ("november" . 11) ("december" . 12))
  "Month name, as spelled in Work Log filenames, to month number.")

(defun aero/work-log-file-date (file)
  "Encoded date FILE (a Work Log day-note) is for, parsed from its name."
  (let ((name (file-name-nondirectory file)))
    (string-match aero/work-log-file-regexp name)
    (encode-time 0 0 0
                 (string-to-number (match-string 2 name))
                 (cdr (assoc (match-string 1 name) aero/month-name-to-number))
                 (string-to-number (match-string 3 name)))))

(defun aero/recent-work-log-files (&optional n)
  "Return the N (default 3) most recent Work Log day-notes, newest first."
  (let* ((files (directory-files aero/roam-path t aero/work-log-file-regexp))
         (dated (mapcar (lambda (f) (cons f (aero/work-log-file-date f))) files))
         (sorted (sort dated (lambda (a b) (time-less-p (cdr b) (cdr a))))))
    (seq-take (mapcar #'car sorted) (or n 3))))

(defun aero/org-agenda-files-add-work-log (files)
  "Append the most recent Work Log day-notes to FILES."
  (append files (aero/recent-work-log-files)))

(with-eval-after-load 'org-agenda
  (advice-add 'org-agenda-files :filter-return #'aero/org-agenda-files-add-work-log))

;;;; Org-roam

;; A fantastic note-taking system, used for building a second brain.

(package! org-roam :borg "org-roam/org-roam" :borg-load-path ("." "extensions")
  :after (general org)
  :functions (org-roam-node-find
              org-roam-capture
              org-roam-node-insert
              org-roam-alias-add
              org-roam-refile)

  :custom
  (org-roam-directory (expand-file-name "roam" aero/thornlog-path))
  (org-roam-database-connector 'sqlite-builtin)
  (org-roam-db-update-on-save t)
  (org-roam-db-gc-threshold most-positive-fixnum)
  (org-roam-mode-sections
   (list #'org-roam-backlinks-section
         #'org-roam-reflinks-section
         #'org-roam-unlinked-references-section))

  (org-id-locations-file (expand-file-name ".org-id-locations" aero-cache-dir))

  (org-roam-capture-templates
   '(("d" "default" plain "%?"
      :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org" "#+title: ${title}\n")
      :immediate-finish t
      :unnarrowed t)))

  (org-roam-node-display-template
   (concat "${aero-title} " (propertize "${tags}" 'face 'org-tag)))

  (org-roam-graph-executable "fdp")
  (org-roam-graph-link-hidden-types '("https" "http" "cite"))

  :init
  ;; todo keywords are sometimes file-defined and the Roam DB doesn't store
  ;; them, so we cache them as needed.
  (defvar aero/org-done-cache (make-hash-table :test 'equal)
    "Map of file to its done keywords.")

  (defun aero/org-seq-done-keywords (words)
    "Return the done keywords in a todo sequence WORDS: after \"|\", else the last."
    (let* ((kws (seq-remove
                 #'string-empty-p
                 (mapcar (lambda (w) (replace-regexp-in-string "(.*)\\'" "" w))
                         words)))
           (bar (member "|" kws)))
      (if bar (cdr bar) (last kws))))

  (defun aero/org-done-keywords (file)
    "Return done keywords from FILE's #+TODO header, else `org-todo-keywords'."
    (or (gethash file aero/org-done-cache)
        (puthash file
                 (mapcan #'aero/org-seq-done-keywords
                         (or (with-temp-buffer
                               (insert-file-contents file nil 0 2048)
                               (let (acc)
                                 (while (re-search-forward "^#\\+\\(?:seq_\\|typ_\\)?todo:\\(.*\\)$" nil t)
                                   (push (split-string (match-string 1)) acc))
                                 acc))
                             (mapcar #'cdr org-todo-keywords)))
                 aero/org-done-cache)))

  ;; named org-roam-node-* rather than aero/ because the display template
  ;; resolves ${aero-title} by calling `org-roam-node-aero-title'.
  (defun org-roam-node-aero-title (node)
    "Return NODE's title, prefixed with its colored todo keyword if it has one.
Italicized when NODE is a subheading rather than a whole file."
    (let ((title (org-roam-node-title node))
          (todo (org-roam-node-todo node)))
      (when (> (org-roam-node-level node) 0)
        (setq title (propertize title 'face 'italic)))
      (if todo
          (let ((face
                 (or (cdr (assoc todo org-todo-keyword-faces))
                     (if (member
                          todo
                          (aero/org-done-keywords (org-roam-node-file node)))
                         'org-done
                       'org-todo))))
            (concat (propertize todo 'face face) " " title))
        title)))

  (defun aero/org-roam-node-insert-dwim ()
    "Insert a roam node link. If region is active, wrap it; otherwise insert after point."
    (interactive)
    (unless (use-region-p)
      (goto-char (min (1+ (point)) (line-end-position))))
    (org-roam-node-insert))

  (aero-leader-def
    "vf" 'org-roam-node-find
    "vF" 'org-roam-capture
    "vi" '(aero/org-roam-node-insert-dwim :wk "insert roam node")
    "vc" '(org-id-get-create :wk "create org ID for node")
    "va" 'org-roam-alias-add
    "vr" 'org-roam-refile
    "vS" '(aero/org-roam-db-sync-incremental :wk "incremental sync")
    "vs" '(aero/org-roam-db-sync-full :wk "full sync")
    "vV" '(aero/org-roam-db-vacuum :wk "vacuum database"))

  :config
  (org-roam-db-autosync-mode))

;;;;; Database performance optimizations

;; With 670+ nodes synced across multiple computers via Syncthing, database
;; performance is critical. The default SQLite configuration is not optimized
;; for this workload, leading to 2-4 minute full sync times.

;; The key optimizations are Write-Ahead Logging (WAL) mode, a larger page cache
;; (~40MB instead of the default ~8MB), ~synchronous NORMAL~ instead of ~FULL~,
;; and temporary tables in memory. WAL mode is persistent once applied (stored
;; in the database header), so it survives process restarts. The per-connection
;; settings (cache, synchronous, temp_store) must be reapplied on each new
;; connection.

;; The correct hook is ~org-roam-db :after~, not ~org-roam-db--init :after~. The
;; ~--init~ function only fires when the database file is first created, never
;; on subsequent sessions. Since ~org-roam-db-sync~ closes and reopens the
;; connection on every call, pragmas must be reapplied on each reconnect. The
;; connection-tracking variable ensures the four PRAGMA calls fire only when the
;; connection pointer changes — cheap (one hash lookup + ~eq~ check) on every
;; query, but the actual work only runs on reconnect.

;; Missing indexes on the ~links~ table are also created here. org-roam's schema
;; only defines indexes for aliases, refs, and tags; ~dest~ and ~source~ on
;; ~links~ have no indexes despite being the join columns for backlinks and
;; reflinks queries. ~CREATE INDEX IF NOT EXISTS~ is idempotent after first
;; application.

(defvar aero/org-roam-db--last-connection nil
  "last known org-roam connection object, used to detect reconnects.")

(defun aero/org-roam-db-apply-pragmas ()
  "apply performance pragmas when a new db connection is detected."
  (let ((conn (ignore-errors (org-roam-db--get-connection))))
    (when (and conn
               (emacsql-live-p conn)
               (not (eq conn aero/org-roam-db--last-connection)))
      (setq aero/org-roam-db--last-connection conn)
      (emacsql conn [:pragma (= journal_mode WAL)])
      (emacsql conn [:pragma (= cache_size 10000)])
      (emacsql conn [:pragma (= synchronous NORMAL)])
      (emacsql conn [:pragma (= temp_store MEMORY)])
      (emacsql conn "CREATE INDEX IF NOT EXISTS links_dest ON links(dest)")
      (emacsql conn "CREATE INDEX IF NOT EXISTS links_source ON links(source)"))))

(advice-add 'org-roam-db :after #'aero/org-roam-db-apply-pragmas)

;;;;; Automatic incremental syncing

;; When Syncthing adds a new node file from another computer, the org-roam
;; database doesn't know about it until a sync occurs.
;; ~org-roam-db-autosync-mode~ (already enabled) handles files that are opened
;; or saved in the current session via ~after-save-hook~, but it does not pick
;; up files written directly to disk by an external process like Syncthing.

;; An idle timer handles Syncthing catch-up. The interval is 5 minutes: frequent
;; enough to pick up synced files promptly, but not so frequent that it hashes
;; all 670+ files during short idle gaps. Even "incremental" sync reads every
;; file to compare content hashes before deciding what to reparse, so firing
;; every 30 seconds was unnecessary background I/O.

(defvar aero/org-roam-idle-sync-timer nil
  "timer for automatic incremental org-roam sync during idle time.")

(defun aero/org-roam-incremental-sync ()
  "fast incremental sync - only processes files changed since last sync."
  (when (and org-roam-directory
             (file-exists-p org-roam-directory))
    (let ((start-time (current-time)))
      (org-roam-db-sync)
      (let ((elapsed (float-time (time-since start-time))))
        (when (> elapsed 1.0)
          (message "org-roam incremental sync: %.2fs" elapsed))))))

(setq aero/org-roam-idle-sync-timer
      (run-with-idle-timer 300 t #'aero/org-roam-incremental-sync))

;;;;; Task IDs

;; Give task files a real org ID. Titles aren't unique.

(defvar aero/todo-org-id-files
  (list (expand-file-name "todo.org" aero/roam-path)
        (expand-file-name "school_todo.org" aero/roam-path))
  "Files that get automatic task IDs; see `aero/todo-org-ensure-task-ids'.")

(defun aero/todo-org-ensure-task-ids ()
  "Assign an org ID to every TODO-state heading in the current buffer,
when it's one of `aero/todo-org-id-files', before save."
  (when (and buffer-file-name
             (member (file-truename buffer-file-name)
                     (mapcar #'file-truename aero/todo-org-id-files)))
    (org-map-entries
     (lambda () (when (org-get-todo-state) (org-id-get-create))))))

(add-hook 'before-save-hook #'aero/todo-org-ensure-task-ids)

(defun aero/todo-org-idle-id-sweep ()
  "Backfill missing org IDs on TODO headings in `aero/todo-org-id-files',
for tasks written directly to disk instead of through this Emacs.

Skips a file if it doesn't exist, or if its buffer has unsaved edits, to
avoid reverting over them."
  (dolist (path aero/todo-org-id-files)
    (when (file-exists-p path)
      (let ((buf (or (find-buffer-visiting path)
                     (find-file-noselect path))))
        (with-current-buffer buf
          (unless (buffer-modified-p)
            (revert-buffer t t t)
            (aero/todo-org-ensure-task-ids)
            (when (buffer-modified-p) (save-buffer))))))))

(defvar aero/todo-org-idle-id-sweep-timer
  (run-with-idle-timer 300 t #'aero/todo-org-idle-id-sweep)
  "Timer for `aero/todo-org-idle-id-sweep', held so it can be cancelled
rather than accumulating a duplicate on reload.")

;;;;; Manual sync commands

;; Sometimes explicit control over database syncing is needed. These commands
;; provide manual control with clear feedback about what's happening and how
;; long it takes.
(defun aero/org-roam-db-sync-incremental ()
  "fast incremental sync - only new/changed files."
  (interactive)
  (message "running incremental sync...")
  (let ((start (current-time)))
    (org-roam-db-sync)
    (message "incremental sync complete in %.2fs" (float-time (time-since start)))))

(defun aero/org-roam-db-sync-full ()
  "full sync - scans all files. use only when database is corrupted."
  (interactive)
  (when (yes-or-no-p "full sync scans all 400+ files and takes 2-4 minutes. continue? ")
    (message "running FULL sync (this will take a while)...")
    (let ((start (current-time)))
      (org-roam-db-sync 'force)
      (message "full sync complete in %.2fs" (float-time (time-since start))))))

(defun aero/org-roam-db-vacuum ()
  "optimize database with vacuum and analyze."
  (interactive)
  (let ((conn (org-roam-db)))
    (message "optimizing org-roam database...")
    (emacsql conn [:vacuum])
    (emacsql conn [:analyze])
    (message "database optimized!")))

;;;;;; Automatic database maintenance

;; SQLite databases require periodic maintenance through the VACUUM command.
;; Over time, as nodes are added, modified, and deleted, the database file
;; becomes fragmented and accumulates unused space. VACUUM rebuilds the entire
;; database file, reclaiming this space and reorganizing data for optimal query
;; performance. The ANALYZE command updates query optimizer statistics, ensuring
;; SQLite chooses efficient query plans.

;; For a multi-computer setup with Syncthing, regular maintenance is especially
;; important because constant syncing creates churn in the database. However,
;; VACUUM is an expensive operation that locks the database during execution, so
;; it should run infrequently and during idle time to avoid interrupting
;; workflow.

;; This implementation uses a time-based approach: vacuum runs automatically
;; once per week maximum. The system tracks the last vacuum timestamp in a
;; persistent state file. On Emacs startup, it checks if a vacuum is needed. For
;; long-running Emacs sessions (which may run for months between restarts), a
;; daily timer checks at 3am whether it's been more than 7 days since the last
;; vacuum. If maintenance is needed, it schedules the vacuum operation to run
;; during the next 5-minute idle period, ensuring it never blocks active work.

(defvar aero/org-roam-vacuum-state-file
  (expand-file-name "org-roam-vacuum-state" aero-cache-dir)
  "file to track last vacuum timestamp.")

(defvar aero/org-roam-vacuum-interval (* 7 24 60 60)
  "interval between automatic vacuums in seconds (default: 7 days).")

(defvar aero/org-roam-vacuum-check-timer nil
  "timer for periodic vacuum checks in long-running Emacs sessions.")

(defun aero/org-roam-vacuum-needed-p ()
  "check if database vacuum is needed based on last vacuum time."
  (if (file-exists-p aero/org-roam-vacuum-state-file)
      (with-temp-buffer
        (insert-file-contents aero/org-roam-vacuum-state-file)
        (let* ((last-vacuum (string-to-number (buffer-string)))
               (time-since (- (float-time) last-vacuum)))
          (> time-since aero/org-roam-vacuum-interval)))
    t))

(defun aero/org-roam-db-vacuum-auto ()
  "automatically vacuum database and record timestamp."
  (let ((conn (org-roam-db)))
    (message "auto-vacuuming org-roam database...")
    (emacsql conn [:vacuum])
    (emacsql conn [:analyze])
    (with-temp-file aero/org-roam-vacuum-state-file
      (insert (format "%.0f" (float-time))))
    (message "org-roam database auto-vacuum complete")))

(defun aero/org-roam-maybe-schedule-vacuum ()
  "schedule automatic vacuum if needed, runs during idle time."
  (when (aero/org-roam-vacuum-needed-p)
    (message "org-roam vacuum scheduled for next 5-minute idle period")
    (run-with-idle-timer 300 nil #'aero/org-roam-db-vacuum-auto)))

;; check on startup
(add-hook 'emacs-startup-hook #'aero/org-roam-maybe-schedule-vacuum)

;; check daily for long-running Emacs sessions
;; runs at 3am daily or 24 hours after Emacs startup, whichever comes first
(setq aero/org-roam-vacuum-check-timer
      (run-at-time "3:00am" (* 24 60 60) #'aero/org-roam-maybe-schedule-vacuum))

;;;;; Thornlog

;; This is a personal logging and note taking system, based on org-roam. It's
;; evolved drastically over the years, from a bespoke system to a more generic
;; org-roam setup. The functions here are for managing the thornlog system.

(when (file-exists-p (expand-file-name "lisp/thornlog.el" aero/thornlog-path))
  (load (expand-file-name "lisp/thornlog.el" aero/thornlog-path)))

(defun aero/thornlog-daylog ()
  "Open today's Work Log day-note, creating it first if it doesn't
exist yet."
  (interactive)
  (let* ((title (thornlog--day-note-title))
         (node (or (org-roam-node-from-title-or-alias title)
                   (thornlog--find-or-create-day-note))))
    (org-roam-node-visit node)))

(defun aero/thornlog-todo ()
  "Personal todo list."
  (interactive)
  (org-roam-node-visit (org-roam-node-from-title-or-alias "Main Todo: Triaged Tasks and Inbox")))

(defun aero/pull-thornlog ()
  "Pulls the latest changes from Thornlog."
  (interactive)
  (let ((default-directory aero/thornlog-path))
    (shell-command "git pull origin main")
    (message "Pulled latest changes from Thornlog")))

(defun insert-meeting-task ()
  (interactive)
  (let* ((meeting-name (read-string "Meeting Name: "))
         (meeting-time (read-string "Meeting Time (optional): "))
         (today (format-time-string "%Y-%m-%d"))
         (scheduled-string (if (not (string= meeting-time ""))
                               (format "<%s %s>" today meeting-time)
                             (format "<%s>" today)))
         (task-string (format "** MEETING %s  :meeting:\nSCHEDULED: %s"
                              meeting-name scheduled-string)))
    (goto-char (point-max))
    (re-search-backward "^\\*+ Meetings" nil t)
    (org-end-of-subtree)
    (insert "\n\n" task-string)))

(defun insert-new-day ()
  (interactive)
  (unless (string= (file-name-nondirectory (buffer-file-name)) "log.org")
    (user-error "Not in log.org file"))
  (let ((today-heading (format "* %s" (format-time-string "%A, %B %d"))))
    (goto-char (point-min))
    (if (search-forward today-heading nil t)
        ;; Entry for today already exists, jump to its "Since last update" section
        (progn
          (re-search-forward "^\\*\\*\\* Since last update" nil t)
          (forward-line 1))
      ;; No entry for today, create one with a blank line above the heading
      (goto-char (point-max))
      (skip-chars-backward " \t\n")
      (delete-region (point) (point-max))
      (insert "\n\n")
      (yas-expand-snippet (yas-lookup-snippet "new-day")))))

(defun aero/org-add-file-tag ()
  "Prompt for a tag with completion from all org-roam tags.
Add it to the file tags, placing it after the #+title: line if it exists."
  (interactive)
  (let* ((case-fold-search t)
         (all-tags-query "SELECT DISTINCT tag FROM tags")
         (all-tags-result (org-roam-db-query all-tags-query))
         (all-tags (mapcar #'car all-tags-result))
         (tag (completing-read "Tag: " all-tags)))
    (save-excursion
      (goto-char (point-min))
      (if (re-search-forward "^#\\+filetags: \\(.*\\)$" nil t)
          (let ((existing-tags (match-string-no-properties 1)))
            (beginning-of-line)
            (delete-region (point) (line-end-position))
            (insert (format "#+filetags: %s%s:" existing-tags tag)))
        ;; No existing tags, search for title line to place new tags after
        (goto-char (point-min))
        (if (re-search-forward "^#\\+title:.*$" nil t)
            (progn
              (end-of-line)
              (insert (format "\n#+filetags: :%s:" tag)))
          (goto-char (point-min))
          (insert (format "#+filetags: :%s:\n" tag)))))))

(defun aero/org-set-tags ()
  "Set tag on current entry or file."
  (interactive)
  (if (org-before-first-heading-p)
      (aero/org-add-file-tag)
    (org-set-tags-command)))

(defun aero/org-refresh-tag-alist ()
  "Rebuild `org-tag-persistent-alist' from every tag used across org-roam.

`org-set-tags-command' only falls back to `org-get-buffer-tags' (which
scans the buffer via the org-element cache) when `org-current-tag-alist'
is nil. Thornlog disables that cache buffer-locally via its
`.dir-locals.el' (out-of-band Syncthing rewrites there were pegging a
core in GC), so heading-level tag-setting on thornlog files errored
with \"Cache must be active\". Populating `org-tag-persistent-alist'
from the org-roam database instead means `org-current-tag-alist' is
never nil, so `org-get-buffer-tags' is never reached there, and as a
side effect `org-set-tags-command' offers fast one-key tag selection
from the known tag list instead of requiring typed entry."
  (interactive)
  (setq org-tag-persistent-alist
        (mapcar (lambda (row) (list (car row)))
                (org-roam-db-query "SELECT DISTINCT tag FROM tags")))
  (when (called-interactively-p 'interactive)
    (message "org-tag-persistent-alist refreshed: %d tags"
             (length org-tag-persistent-alist))))

;; populate once on startup; `SPC o r' reruns it manually once new tags
;; have been added elsewhere in the session
(add-hook 'emacs-startup-hook #'aero/org-refresh-tag-alist)

;;;;; Updated (modified) and created timestamps in Org-roam

;; This section appears as a blog post at
;; https://jmthornton.net/blog/p/org-roam-created-modified-dates

;; It's useful to know when an org-roam node was created and when it's updated,
;; so I automatically add a ~:created:~ property when visiting a node if it
;; doesn't already exist, and a ~:modified:~ property when saving a node. This
;; way, I can see when a note was created and when it was last modified. Note
;; that the ~:created:~ property parses the timestamp from the filename and
;; relies on Org-roam's default naming scheme. If you use a different naming
;; scheme, you'll need to modify the ~org-roam-extract-timestamp-from-filepath~
;; function to match your scheme.

;; For each of these, we ignore non-org files so that we don't try to add org
;; properties to a markdown file.

;;;;;; Automated creation date

(defun aero/org-roam-timestamp-excluded-file-p ()
  "Return t if current file should be excluded from automatic timestamp updates."
  (when (buffer-file-name)
    (let ((filename (file-name-nondirectory (buffer-file-name))))
      (or (string= filename "ritual.org")
          (string= filename "todo.org")))))

(defun aero/org-roam-insert-created-property ()
  "Insert a :created: property for new Org-roam node if not present."
  (interactive)
  (when (and (org-roam-file-p)
             (string-suffix-p ".org" (buffer-name))
             (not (aero/org-roam-timestamp-excluded-file-p)))
    (unless (org-entry-get (point-min) "created" t)
      (let ((creation-time (aero/org-roam-extract-timestamp-from-filepath
                            (buffer-file-name))))
        (when creation-time
          (save-excursion
            (goto-char (point-min))
            (org-set-property "created" creation-time)))))))

;;;;;; Keeping modification dates current

(defun aero/org-roam-extract-timestamp-from-filepath (filepath)
  "Extract timestamp from the Org-roam FILEPATH.
Assumes it follows the default naming scheme."
  (let ((filename (file-name-nondirectory filepath)))
    (when (string-match "\\([0-9]\\{8\\}\\)\\([0-9]\\{4\\}\\)" filename)
      (let ((year (substring filename (match-beginning 1) (+ (match-beginning 1) 4)))
            (month (substring filename (+ (match-beginning 1) 4) (+ (match-beginning 1) 6)))
            (day (substring filename (+ (match-beginning 1) 6) (+ (match-beginning 1) 8)))
            (hour (substring filename (match-beginning 2) (+ (match-beginning 2) 2)))
            (minute (substring filename (+ (match-beginning 2) 2) (+ (match-beginning 2) 4))))
        (let ((time-struct (date-to-time (format "%s-%s-%sT%s:%s" year month day hour minute))))
          (format-time-string "[%Y-%m-%d %a %H:%M]" time-struct))))))

(defun aero/org-roam-insert-modified-property ()
  "Update the :modified: property for an Org-roam node upon saving."
  (when (and (org-roam-file-p)
             (string-suffix-p ".org" (buffer-name))
             (not (aero/org-roam-timestamp-excluded-file-p)))
    (save-excursion
      (goto-char (point-min))  ; Ensure property is applied to the whole file
      (org-set-property "modified" (format-time-string "[%Y-%m-%d %a %H:%M]")))))

;;;;;; Hooking it up

(add-hook 'before-save-hook #'aero/org-roam-insert-created-property)
(add-hook 'before-save-hook #'aero/org-roam-insert-modified-property)


;;; Applications

;;;; Verb (HTTP requests from Org-mode)

;; Make HTTP requests using org-mode, so I can save my queries in roam

(package! verb :borg "federicotdn/verb"
  :commands (verb-send-request-on-point-other-window-stay)
  :after (org general)
  :init
  (aero-mode-leader-def
    :keymaps 'org-mode-map
    "RET" 'verb-send-request-on-point-other-window-stay))


;;; Prog modes

;;;; Auto-mode settings

;; Set up some auto-mode settings for various file types. Files without
;; extensions are assumed to be text files.

;; For some reason, makefile-mode doesn't always activate for Makefiles, so we
;; add it here.

(add-to-list 'auto-mode-alist '("/[^./]*\\'" . text-mode))
(add-to-list 'auto-mode-alist '("\\(README\\|readme\\)\\'" . text-mode))
(add-to-list 'auto-mode-alist '("/\\.dir-locals\\.el\\'" . emacs-lisp-mode))
(add-to-list 'auto-mode-alist '("/Cask\\'" . emacs-lisp-mode))
(add-to-list 'auto-mode-alist '("Makefile" . makefile-mode))

;;;; C Language

(package! cc-mode :builtin
  :mode (("\\.c\\'" . c-mode)
         ("\\.h\\'" . c-mode)
         ("\\.cpp\\'" . cpp-mode)
         ("\\.hpp\\'" . cpp-mode))
  :preface
  (defun aero/c-mode-common-hook ()
    "Hook to run in all C modes"
    (set (make-local-variable 'parens-require-spaces) nil))
  :hook (c-mode-common . aero/c-mode-common-hook))

;;;; Sh-script

(package! sh-script :builtin :defer t
  :mode ("\\.\\(sh\\|bash\\|zsh\\|zsh-theme\\)\\'" . sh-mode)
  :config
  (defun indent-paragraph ()
    (interactive)
    (save-excursion
      (mark-paragraph) (indent-region (region-beginning) (region-end)))))

;;;; Markdown

;; We make an alteration to `markdown-mode-syntax-table` to teach it that quotes
;; mean strings, regardless of what the mode's developer believes. We also
;; ensure that checkboxes are not expanded by smartparens.

(package! markdown-mode :borg "jrblevin/markdown-mode"
  :after (general smartparens)
  :mode (("\\.md\\'" . gfm-mode)
         ("\\.markdown\\'" . gfm-mode)
         ("\\.mdc\\'" . gfm-mode)
         ("github\\.com.*\\.txt\\'" . gfm-mode))
  :hook (markdown-mode . flyspell-mode)

  :custom
  (markdown-mode-syntax-table (make-syntax-table text-mode-syntax-table))
  (markdown-header-scaling t)
  (markdown-display-remote-images t)
  (markdown-header-scaling-values '(1.3 1.2 1.1 1.0 1.0 1.0))
  (markdown-enable-wiki-links t)
  (markdown-italic-underscore t)
  (markdown-make-gfm-checkboxes-buttons t)
  (markdown-gfm-additional-languages '("sh"))
  (markdown-fontify-code-blocks-natively t)

  :config
  (sp-local-pair 'gfm-mode "- [ " "]"))

;;;;; Markdown-toc

(package! markdown-toc :borg "ardumont/markdown-toc"
  :commands (markdown-toc-generate-toc markdown-toc-refresh-toc))

;;;; Yaml

(package! yaml-mode :borg "yoshiki/yaml-mode"
  :mode "\\.ya?ml\\'")

;;;; Web mode (HTML, CSS, JS)

;; If we have tree-sitter, prefer tsx-ts-mode (which will also load eglot)

(package! web-mode :borg "fxbois/web-mode"
  :mode "\\.\\(jsp\\|tpl\\|php\\|xml\\|html?\\|erb\\|svg\\|mjs\\|jsx\\|s?css\\)\\'"
  :custom (web-mode-enable-engine-detection t)
  :config
  (unless (treesitterp) (add-to-list 'auto-mode-alist '("\\.tsx\\'" . web-mode))))

;;;;; Astro mode

;; We define a custom mode for Astro files, which is really just web mode. This
;; allows us to set up Eglot to run the Astro LS on these files

(define-derived-mode astro-mode web-mode "astro")
(add-to-list 'auto-mode-alist '("\\.astro\\'" . astro-mode))

;; web-mode already ships a built-in "astro" engine, matched by filename, that
;; knows the "---" frontmatter fence is a distinct block. It never flips on
;; front-matter-block handling for that engine though (the code to do so is
;; present in web-mode.el's web-mode-guess-engine-and-content-type but
;; commented out), so without this the markup indenter loses track of nesting
;; right after the frontmatter and flattens indentation for the rest of the
;; file.
(add-hook 'astro-mode-hook (lambda () (setq-local web-mode-enable-front-matter-block t)))

;;;;; Emmet

;; Provides emmet expansion in web-mode

(package! emmet-mode :borg "smihica/emmet-mode"
  :hook ((web-mode html-mode css-mode scss-mode js-mode) . emmet-mode)
  :init (setq emmet-self-closing-tag-style " /")
  :config
  (eval-when-compile (defvar emmet-expand-jsx-className?))
  (add-hook 'js-mode-hook (lambda () (setq emmet-expand-jsx-className? t))))

;;;; Clojure

(package! clojure-mode :borg "clojure-emacs/clojure-mode" :mode "\\.\\(cljs?\\|cljs.*\\|edn\\|boot\\)\\'")

;;;; Emacs Lisp

;;;;; Package-lint

;; Linting for Emacs packages

(package! package-lint :borg "purcell/package-lint"
  :commands (package-lint-current-buffer))

;;;;; El2md

;; Convert elisp files to markdown Readme files

(package! el2md :borg "gitlab.com/thornjad/el2md"
  :after (general)
  :commands (el2md-write-readme
             el2md-view-buffer
             el2md-write-file)
  :init
  (aero-mode-leader-def
    :keymaps 'emacs-lisp-mode-map
    "m" '(:ignore t :wk "el2md")
    "mr" 'el2md-write-readme
    "mv" 'el2md-view-buffer
    "mw" 'el2md-write-file))

;;;;; Lisp indentation

;; The default `lisp-indent-function` aligns plist continuation lines to the
;; first /argument/ rather than the first /element/. This means a plist like:

;; (:weight regular :underline nil
;;          :height 0.8)

;; ...gets aligned to `regular` (the value after `:weight`) instead of to
;; `:weight` itself. This is especially visible in face definitions inside
;; `deftheme` or `custom-set-faces` blocks.

;; This replacement, originally sourced from a widely-circulated fix for this
;; known Emacs indentation quirk, corrects the behavior so that keyword-headed
;; lists and other non-function-call lists indent to the opening parenthesis.

;; Without this, `indent-buffer` will consistently misalign face attribute
;; plists in the theme files.
(defun lisp-indent-function (indent-point state)
  "This function is the normal value of the variable `lisp-indent-function'.
  The function `calculate-lisp-indent' calls this to determine if the arguments of
  a Lisp function call should be indented specially. INDENT-POINT is the position
  at which the line being indented begins. Point is located at the point to indent
  under (for default indentation); STATE is the `parse-partial-sexp' state for
  that position. If the current line is in a call to a Lisp function that has a
  non-nil property `lisp-indent-function' (or the deprecated `lisp-indent-hook'),
  it specifies how to indent. The property value can be:

  - `defun', meaning indent `defun'-style \(this is also the case if there is no
    property and the function has a name that begins with \"def\", and three or
    more arguments);

  - an integer N, meaning indent the first N arguments specially (like ordinary
    function arguments), and then indent any further arguments like a body;

  - a function to call that returns the indentation (or nil).
    `lisp-indent-function' calls this function with the same two arguments that it
    itself received.

  This function returns either the indentation to use, or nil if the Lisp function
  does not specify a special indentation."
  (let ((normal-indent (current-column))
        (orig-point (point)))
    (goto-char (1+ (elt state 1)))
    (defvar calculate-lisp-indent-last-sexp)
    (parse-partial-sexp (point) calculate-lisp-indent-last-sexp 0 t)
    (cond
     ;; car of form doesn't seem to be a symbol, or is a keyword
     ((and (elt state 2)
           (or (not (looking-at "\\sw\\|\\s_"))
               (looking-at ":")))
      (if (not (> (save-excursion (forward-line 1) (point))
                  calculate-lisp-indent-last-sexp))
          (progn (goto-char calculate-lisp-indent-last-sexp)
                 (beginning-of-line)
                 (parse-partial-sexp (point)
                                     calculate-lisp-indent-last-sexp 0 t)))
      ;; Indent under the list or under the first sexp on the same line as
      ;; calculate-lisp-indent-last-sexp. Note that first thing on that line
      ;; has to be complete sexp since we are inside the innermost containing
      ;; sexp.
      (backward-prefix-chars)
      (current-column))
     ((and (save-excursion
             (goto-char indent-point)
             (skip-syntax-forward " ")
             (not (looking-at ":")))
           (save-excursion
             (goto-char orig-point)
             (looking-at ":")))
      (save-excursion
        (goto-char (+ 2 (elt state 1)))
        (current-column)))
     (t
      (let ((function (buffer-substring (point)
                                        (progn (forward-sexp 1) (point))))
            method)
        (setq method (or (function-get (intern-soft function)
                                       'lisp-indent-function)
                         (get (intern-soft function) 'lisp-indent-hook)))
        (cond ((or (eq method 'defun)
                   (and (null method)
                        (> (length function) 3)
                        (string-match "\\`def" function)))
               (lisp-indent-defform state indent-point))
              ((integerp method)
               (lisp-indent-specform method state
                                     indent-point normal-indent))
              (method
               (funcall method indent-point state))))))))

(add-hook 'emacs-lisp-mode-hook (lambda () (setq-local indent-tabs-mode nil)))
(add-hook 'common-lisp-mode-hook (lambda () (setq-local indent-tabs-mode nil)))
(add-hook 'lisp-mode-hook (lambda () (setq-local indent-tabs-mode nil)))

;;;; Python

(package! python :builtin
  :after (general)
  :mode ("\\.py\\'" . python-mode)
  :custom
  (python-indent-guess-indent-offset t)
  (python-indent-guess-indent-offset-verbose nil)
  :init
  (setq-default python-shell-interpreter "python3")
  (setq-default python-indent-offset 4))

;;;;; Flymake-mypy

;; Some type checking via Flymake. Must be added after eglot so eglot doesn't
;; clobber it.

(package! flymake-mypy :borg "com4/flymake-mypy"
  :after (eglot flymake)
  :init
  (add-hook 'eglot-managed-mode-hook
            (lambda ()
              (when (derived-mode-p 'python-base-mode)
                (flymake-mypy-enable)))))

;;;;; Flymake-ruff

;; Some type checking via Flymake. Must be added after eglot so eglot doesn't
;; clobber it.

(package! flymake-ruff :borg "erickgnavar/flymake-ruff"
  :after (eglot flymake)
  :functions (flymake-ruff-load)
  :init
  (with-eval-after-load 'eglot
    (add-hook 'eglot-managed-mode-hook
              (lambda ()
                (when (derived-mode-p 'python-base-mode)
                  (setq python-flymake-command '("ruff" "--quiet" "--stdin-filename=stdin" "-"))
                  (flymake-ruff-load))))))

;;;; TOML

;; Built in, using the tree-sitter toml grammar
(add-to-list 'auto-mode-alist '("\\(\\.toml\\|Cargo\\.lock\\)\\'" . toml-ts-mode))

;;;; Docker

;; Compose files are plain YAML, so use the built-in tree-sitter mode
(add-to-list 'auto-mode-alist '("docker-compose.*\\.ya?ml\\'" . yaml-ts-mode))
(package! dockerfile-mode :borg "spotify/dockerfile-mode" :mode "Dockerfile[a-zA-Z.-]*\\'")

;;;; AppleScript

(package! applescript-mode :borg "emacsorphanage/applescript-mode" :mode "\\.applescript\\'")

;;;; Terraform

(package! terraform-mode :borg "hcl-emacs/terraform-mode" :mode "\\.tf\\'")

;;;; GraphQL

;; graphql-mode requires `request`
(package! request :borg)
(package! graphql-mode :borg "davazp/graphql-mode" :mode "\\.graphql\\'")

;;;; CSV

(package! csv-mode :borg "emacs-straight/csv-mode" :mode "\\.csv\\'")

;;;; Orson (WIP)

(add-hook
 'orson-mode-hook
 (lambda ()
   (setq-local indent-tabs-mode nil)
   (prettify-symbols-mode nil)))


;;; Parentheses

;;;; Smartparens

;; Provides a better way of handling parentheses.

;; My `aero/smart-closing-parenthesis` is based on a similar function in
;; Spacemacs.

;; We also set up a bunch of paren pairs that aren't default for some reason.

;; Toward the end we set up parens with post-handlers to add an extra newline
;; and indent when hitting RET inside them.

(package! smartparens :borg "Fuco1/smartparens"
  :after (general) :defer 5
  :functions (show-smartparens-global-mode
              sp-kill-sexp sp-local-pair
              sp-local-pairs sp-pair
              sp-up-sexp)
  :after (evil general)
  :hook ((after-init . smartparens-global-mode))

  :init
  (setq sp-show-pair-from-inside t)
  (smartparens-global-mode +1)

  :config
  (defun aero/smart-closing-parenthesis ()
    "Insert a closing pair delimiter or move point past existing delimiter.

  If the expression at point is already balanced and there is a closing delimiter
  for that expression on the current line, move point forward past the closing
  delimiter. If the expression is balanced but there is no closing delimiter on
  the current line, insert a literal ')' character. If the expression is not
  balanced, insert a closing delimiter for the current expression. This command
  uses Smartparens navigation commands and therefore recognizes pair delimiters
  that have been defined using `sp-pair' or `sp-local-pair'.

  If smartparens-mode is not active, simply insert a literal ')' character."
    (interactive)
    (if (bound-and-true-p smartparens-mode)
        (let* ((sp-navigate-close-if-unbalanced t)
               (current-pos (point))
               (current-line (line-number-at-pos current-pos))
               next-pos next-line)
          (aero/voidvar! sp-navigate-close-if-unbalanced)
          (save-excursion
            (let ((buffer-undo-list)
                  (modified (buffer-modified-p)))
              (unwind-protect
                  (progn
                    (sp-up-sexp)
                    (setq next-pos (point)
                          next-line (line-number-at-pos)))
                (primitive-undo (length buffer-undo-list)
                                buffer-undo-list)
                (set-buffer-modified-p modified))))
          (cond
           ((and (= current-line next-line)
                 (not (= current-pos next-pos)))
            (sp-up-sexp))
           (t
            (insert-char ?\)))))
      (insert-char ?\))))

  (require 'smartparens-config)
  (show-smartparens-global-mode t)

  (defun aero/copy-sexp-as-kill (&optional arg)
    "Copy the sexp to the kill ring without killing."
    (interactive)
    (funcall #'sp-kill-sexp arg t))

  (defun aero/sp-wrap-double-quote () (interactive) (sp-wrap-with-pair "\""))
  (defun aero/sp-wrap-single-quote () (interactive) (sp-wrap-with-pair "'"))
  (defun aero/sp-wrap-backtick () (interactive) (sp-wrap-with-pair "`"))
  (defun aero/sp-wrap-angle () (interactive) (sp-wrap-with-pair "<"))
  (defun aero/sp-wrap-equals () (interactive) (sp-wrap-with-pair "="))

  (general-define-key
   :states '(normal visual motion)
   :keymaps 'override
   :prefix "SPC"
   "s^" '(sp-beginning-of-sexp :which-key "beginning of sexp")
   "s$" '(sp-end-of-sexp :which-key "end of sexp")
   "sh" '(sp-backward-sexp :which-key "back")
   "sl" '(sp-forward-sexp :which-key "forward")
   "sw" '(:ignore t :which-key "wrap")
   "sw(" 'sp-wrap-round
   "sw{" 'sp-wrap-curly
   "sw[" 'sp-wrap-square
   "sw<" 'aero/sp-wrap-angle
   "sw\"" '(aero/sp-wrap-double-quote :wk "wrap double quote")
   "sw'" '(aero/sp-wrap-single-quote :wk "wrap single quote")
   "sw`" '(aero/sp-wrap-backtick :wk "wrap backtick")
   "sw=" '(aero/sp-wrap-equals :wk "wrap equals")
   "swr" 'sp-rewrap-sexp
   "su" '(sp-unwrap-sexp :which-key "unwrap")
   "sk" '(sp-kill-sexp :which-key "kill")
   "sK" '(aero/copy-sexp-as-kill :wk "copy as kill"))

  (sp-local-pair 'web-mode "<?" "?>")
  (sp-local-pair 'web-mode "{" "}")
  (sp-local-pair 'web-mode "{ " " }")
  (sp-local-pair 'web-mode "{%" "%}")
  (sp-local-pair 'web-mode "{% " " %}")
  (sp-local-pair 'web-mode "{{ " " }}")
  (sp-local-pair 'web-mode "`" "`")
  (sp-local-pair 'org-mode "=" "=")
  (sp-local-pair 'org-mode "/" "/" :trigger-wrap "/" )
  (sp-local-pair 'markdown-mode "```" "```" :post-handlers '(:add ("||\n[i]" "RET")))

  (sp-pair "{" "}" :post-handlers '(:add ("||\n[i]" "RET")))
  (sp-pair "[" "]" :post-handlers '(:add ("||\n[i]" "RET")))
  (sp-pair "(" ")" :post-handlers '(:add ("||\n[i]" "RET")))

  (define-key evil-insert-state-map ")" 'aero/smart-closing-parenthesis))


;;; Flymake & Flyspell

;;;; Flymake

;; Diagnostics, errors, warnings, etc. This is a faster version of Flycheck.

;; For fringe indicators, left is the default, but since git-gutter also uses
;; left we need to make sure it still makes the same choice. If they conflict,
;; one of them wins and it works out fine.

(package! flymake :builtin
  :after (general)
  :custom
  (flymake-fringe-indicator-position 'left-fringe)
  (flymake-wrap-around t)
  (flymake-no-changes-timeout 0.6)

  :config
  (aero-leader-def
    "en" 'flymake-goto-next-error
    "ep" 'flymake-goto-prev-error
    "eb" 'flymake-show-buffer-diagnostics))

;;;; Flyspell

;; Spell checking, using a custom dictionary. Skips code blocks in org-mode.

(package! flyspell :builtin
  :after (general)
  :hook ((prog-mode . flyspell-prog-mode)
         (text-mode . flyspell-mode))
  :config
  (defvar aero-etc-dir)
  (setq
   flyspell-issue-message-flag nil
   ispell-personal-dictionary (expand-file-name "ispell/personal_dictionary.aws" aero/thornlog-path)
   flyspell-sort-corrections nil)

  (add-to-list 'ispell-skip-region-alist '("#\\+BEGIN_SRC" . "#\\+END_SRC"))
  (add-to-list 'ispell-skip-region-alist '("#\\+BEGIN_EXAMPLE" . "#\\+END_EXAMPLE"))

  ;; a body word matching the last word of a headline above it isn't a
  ;; duplicate, since the duplicate check skips newlines. Duplicates within a
  ;; headline or within body text are still flagged.
  (define-advice flyspell-word-search-backward
      (:around (fn word bound &optional ignore-case) aero/skip-org-heading-dup)
    (let ((p (funcall fn word bound ignore-case)))
      (unless (and p (derived-mode-p 'org-mode)
                   (not (org-at-heading-p))
                   (save-excursion (goto-char p) (org-at-heading-p)))
        p)))

  (aero-leader-def
    "psP" 'flyspell-prog-mode
    "psN" 'flyspell-goto-next-error
    "psw" 'flyspell-word
    "psb" 'flyspell-buffer
    "psr" 'flyspell-region))

;;;;; Flyspell-lazy

;; Lazy flyspell mode, which only checks words when they're idle. The
;; idle timer is the real value here; it replaces flyspell's
;; post-command-hook so typing stays responsive.

(package! flyspell-lazy :borg "rolandwalker/flyspell-lazy"
  :hook ((flyspell-mode . flyspell-lazy-mode)))

;;;;; Flyspell-correct

;; A better interface for correcting spelling

(package! flyspell-correct :borg "d12frosted/flyspell-correct"
  ;; the avy-menu, helm, ivy and popup frontends need packages we do not have
  :borg-compile ("flyspell-correct.el" "flyspell-correct-ido.el")
  :after (general flyspell)
  :config
  (aero-leader-def
    "psc" 'flyspell-correct-wrapper
    "psC" 'flyspell-correct-at-point
    "psp" 'flyspell-correct-previous
    "psn" 'flyspell-correct-next))


;;; Formatting (Apheleia)

;; It's hard to remember what this package is called, which is a marker of a bad
;; name. However, it's good code, handling auto-formatting on save.

(package! apheleia :borg "radian-software/apheleia"
  :defer 2
  :after general

  :config
  ;; Ensure black skips changing strings
  (setf (alist-get 'black apheleia-formatters)
        '("black" "--skip-string-normalization" "--line-length" "120"
          (when (apheleia-formatters-extension-p "pyi") "--pyi")
          "-"))

  (dolist (cmd `((elm-format . (npx "elm-format" "--yes" "--stdin"))
                 (cljfmt . ("lein" "cljfmt" "fix" filepath))
                 ;; plain `prettier' can't infer a parser for `.astro' files
                 ;; (needs prettier-plugin-astro passed explicitly); the
                 ;; default apheleia-mode-alist maps bare web-mode to plain
                 ;; prettier, which fails outright on these
                 (prettier-astro
                  . ("apheleia-npx" "prettier" "--stdin-filepath" filepath
                     "--plugin=prettier-plugin-astro" "--parser=astro"
                     (apheleia-formatters-js-indent "--use-tabs" "--tab-width")))))
    (add-to-list 'apheleia-formatters cmd))
  (add-to-list 'apheleia-mode-alist '(clojure-mode . cljfmt))
  (add-to-list 'apheleia-mode-alist '(astro-mode . prettier-astro))

  (apheleia-global-mode +1)

  (aero-leader-def "bI" 'apheleia-format-buffer))


;;; Whitespace and indentation

;; WS-Butler removes trailing whitespace, but only in modes where it's not
;; important. This is a good default, but we need to exempt some modes where
;; whitespace is important.

(package! ws-butler :borg "lewang/ws-butler"
  :defer 1
  :functions (ws-butler-global-mode)
  :config (ws-butler-global-mode)
  :custom
  (ws-butler-global-exempt-modes '(special-mode comint-mode term-mode eshell-mode)))


;;; EWW: the Emacs Web Wowser

;; A basic builtin browser. Very lightweight. Uses shr, which is a simple HTML
;; renderer.

;; First some helper functions for shr that make it render block-level elements
;; as paragraphs, set the buffer title, and set up some interactive functions.

(defmacro shr-display-block (tag)
  "Register TAG a paragraph (in CSS parlance \"display:block;\").

  See https://developer.mozilla.org/en-US/docs/Glossary/Block-level_content"
  (let ((fname
         (intern (format "shr-tag-%s" tag)))
        (docstring
         (format "Render \"%s\" tag as paragraph." tag)))
    `(defun ,fname (dom)
       ,docstring
       (shr-ensure-paragraph)
       (shr-generic dom)
       (shr-ensure-paragraph))))

(defun aero/set-eww-buffer-title ()
  "Rename eww mode buffer so the title of the page is displayed, making
       fake-tabbed-browsing easier"
  (let ((title (plist-get eww-data :title)))
    (when (eq major-mode 'eww-mode)
      (if title
          (rename-buffer (concat "eww - " title) t)
        (rename-buffer "eww" t)))))

;; Reformats pages in EWW to the TermWeb layout (skip link first, trimmed
;; header) for sites with an adapter, e.g. Wikipedia and EmacsWiki.
(package! termweb :borg "https://git.andros.dev/andros/termweb.el"
  :after eww
  :config
  (termweb-eww-enable))

(defun aero/wiki-news () (interactive)
       (eww-browse-url "https://en.wikipedia.org/wiki/Portal:Current_events"))

(defun aero/eww-wikipedia (query)
  "Search Wikipedia for QUERY in EWW.
Defaults to the active region, else the word at point."
  (interactive
   (let ((default (if (use-region-p)
                      (buffer-substring-no-properties (region-beginning) (region-end))
                    (thing-at-point 'word t))))
     (list (read-string (format-prompt "Search Wikipedia" default) nil nil default))))
  (eww (format "https://en.wikipedia.org/w/index.php?search=%s"
               (url-hexify-string query))))

(defun aero/xwidgets-search-ddg (&optional term)
  (interactive "sSearch DuckDuckGo: ")
  (xwidget-webkit-browse-url (format "https://duckduckgo.com/?q=%s" (or term "")) t))

;; `browse-url-browser-function' below defaults almost everything to eww (see
;; the eww :custom block). xwidget-webkit link navigation that falls through
;; to `browse-url' (new-window/target=_blank handoffs) inherits that global
;; default too, which sends the link to eww instead of staying in the widget
;; — from the buffer this looks like "every click opens in eww." Overriding
;; the variable locally in xwidget-webkit buffers keeps navigation in the
;; widget without touching the global eww-first default used everywhere else.
(defun aero/xwidget-webkit-browse-url-locally ()
  "Keep link navigation inside the current xwidget webkit buffer."
  (setq-local browse-url-browser-function #'xwidget-webkit-browse-url))

(add-hook 'xwidget-webkit-mode-hook #'aero/xwidget-webkit-browse-url-locally)

(defun aero/ace-link-eww-new-buffer ()
  "Call `ace-link-eww' but open in a new buffer.

This simply calls `ace-link-eww' with a fake double prefix, which is
equivalent to the list containing 16."
  (interactive)
  (ace-link-eww '(16)))

(defun aero/eww-imenu-headings ()
  "Build an imenu index by scanning shr heading faces in the current buffer."
  (let (index)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((face (get-text-property (point) 'face))
               (faces (if (listp face) face (list face))))
          (when (cl-some (lambda (f)
                           (memq f '(shr-h1 shr-h2 shr-h3
                                            shr-h4 shr-h5 shr-h6)))
                         faces)
            (let ((text (string-trim
                         (buffer-substring-no-properties
                          (point) (line-end-position)))))
              (unless (string-empty-p text)
                (push (cons text (point)) index)))))
        (forward-line 1)))
    (nreverse index)))

(defun aero/eww-setup-heading-nav ()
  "Wire up imenu heading navigation for eww buffers."
  (setq-local imenu-create-index-function #'aero/eww-imenu-headings))

(defun aero/eww-disable-scroll-margin ()
  "Disable scroll-margin in eww buffers."
  (setq-local scroll-margin 0))

;; `consult-outline` relies on `outline-regexp`, which eww buffers never
;; configure — so `SPC j o` finds nothing useful there. The shr renderer does,
;; however, apply faces like `shr-h1` through `shr-h6` to the text it produces
;; for HTML headings. We exploit that by providing a custom
;; `imenu-create-index-function` that walks the buffer line by line and collects
;; any line whose text properties include a heading face.

;; `eww-mode-map` binds `SPC` to `scroll-up-command` by default, which makes
;; `SPC` a non-prefix key in the evil normal state overlay and blocks any longer
;; `SPC`-prefixed sequence from being defined there. We clear that binding
;; explicitly (`nil` in the evil keymap), which lets the general.el leader take
;; over `SPC` as a prefix normally. `SPC j o` can then be bound to
;; `consult-imenu` for eww just like any other mode-specific leader binding —
;; this must happen in :config, after the SPC clear, not in :init, or the leader
;; bind races ahead of the fix and fails with "Key sequence SPC j o starts with
;; non-prefix key SPC".

;; Then the actual EWW config. We open almost everything from Emacs into EWW,
;; except a few sites that are so JS-heavy that they don't work at all.

(package! eww :builtin
  :after (general evil ace-link)
  :commands (eww eww-browse-url eww-search-words browse-url-at-point)
  :hook ((eww-mode . visual-line-mode)
         (eww-mode . aero/eww-setup-heading-nav)
         (eww-mode . aero/eww-disable-scroll-margin)
         (eww-after-render . aero/set-eww-buffer-title))

  :custom
  (browse-url-browser-function
   '((".*google.*maps.*" . browse-url-generic)
     ("\\(docs\\|drive\\|sheets\\|slides\\|forms\\|meet\\)\\.google\\.com" . browse-url-generic)
     ("console\\.cloud\\.google\\.com" . browse-url-generic)
     (".*atlassian.com" . browse-url-generic)
     (".*atlassian.net" . browse-url-generic)
     ("github.com" . browse-url-generic)
     ("gitlab.com" . browse-url-generic)
     ("melpa.org" . browse-url-generic)
     ("zoom.us" . browse-url-generic)
     ("t.co" . browse-url-generic)
     ("youtube.com" . browse-url-generic)
     (".*reddit.com" . browse-url-generic)
     (".*slack\\.com" . browse-url-generic)
     (".*figma\\.com" . browse-url-generic)
     (".*launchdarkly\\.com" . browse-url-generic)
     (".*pagerduty\\.com" . browse-url-generic)
     (".*sentry\\.io" . browse-url-generic)
     (".*linkedin\\.com" . browse-url-generic)
     (".*slack-redir\\.net" . browse-url-generic)
     ("\\`slack:" . browse-url-generic)
     ("." . eww-browse-url)))

  ;; MacOS needs its hand held to find the binary. Prefer Firefox Developer
  ;; Edition when present, falling back to mainline Firefox on machines that
  ;; only have that installed.
  (browse-url-generic-program
   (cond
    ((and (system-is-mac)
          (file-exists-p "/Applications/Firefox Developer Edition.app/Contents/MacOS/firefox"))
     "/Applications/Firefox Developer Edition.app/Contents/MacOS/firefox")
    ((system-is-mac) "/Applications/Firefox.app/Contents/MacOS/firefox")
    (t "firefox")))

  (eww-search-prefix "https://lite.duckduckgo.com/lite?q=")
  (shr-max-width 90)
  (shr-indentation 2)
  (url-privacy-level 'high) ; don't send email nor last location

  :init
  (aero-leader-def "wbn" '(aero/wiki-news :wk "wikipedia news"))

  :config
  (evil-define-key 'normal eww-mode-map
    (kbd "SPC") nil
    "SPC SPC" 'execute-extended-command
    "?" 'describe-mode
    "^" 'eww-up-url
    "u" 'eww-up-url
    "U" 'eww-top-url
    (kbd "<backspace>") 'eww-back-url
    "H" 'eww-back-url
    "L" 'eww-forward-url
    "&" 'eww-browse-with-external-browser
    "D" 'eww-download
    "o" 'eww
    "O" 'eww-open-in-new-buffer
    "f" 'ace-link-eww
    "F" 'aero/ace-link-eww-new-buffer
    "m" 'eww-add-bookmark
    "R" 'eww-readable
    "r" 'eww-reload
    "gr" 'eww-reload
    "J" 'eww-buffer-show-next
    "K" 'eww-buffer-show-previous
    "T" 'eww-open-in-new-buffer
    "W" 'eww-copy-page-url
    "q" 'kill-current-buffer
    "Q" 'quit-window
    "go" 'eww
    "gf" 'eww-view-source
    "gc" 'url-cookie-list
    "gh" 'eww-list-histories
    "gb" 'eww-list-buffers
    "gt" 'eww-list-buffers)
  (aero-leader-def :keymaps 'eww-mode-map "jo" 'consult-imenu)

  ;; viewing history
  (evil-set-initial-state 'eww-history-mode 'normal)
  (evil-define-key 'normal eww-history-mode-map
    (kbd "RET") 'eww-history-browse
    "q" 'quit-window)

  ;; viewing buffers
  (evil-set-initial-state 'eww-buffers-mode 'normal)
  (evil-define-key 'normal eww-buffers-mode-map
    "D" 'eww-buffer-kill
    (kbd "RET") 'eww-buffer-select
    "q" 'quit-window)

  ;; Handle display block elements
  (shr-display-block "article")
  (shr-display-block "aside")
  (shr-display-block "footer")
  (shr-display-block "header")
  (shr-display-block "nav")
  (shr-display-block "section")

  ;; bookmarks
  (evil-set-initial-state 'eww-bookmark-mode 'normal)
  (evil-define-key 'normal eww-bookmark-mode-map
    "D" 'eww-bookmark-kill
    "P" 'eww-bookmark-yank
    (kbd "RET") 'eww-bookmark-browse
    "q" 'quit-window))

;;;; Shrface

;; Adds some org-like features to EWW

(package! shrface :borg "chenyanming/shrface"
  :defer t
  :after (eww)
  :hook (eww-after-render . shrface-mode)
  :custom (shrface-href-versatile t)
  :config
  (shrface-basic)
  (shrface-trial)
  (shrface-default-keybindings))


;;; Elfeed

;; Simple RSS reader

;; `url-queue-timeout` controls how long an image fetch can sit in the async
;; queue before being silently dropped. The default of 5 seconds is too short
;; when an entry has several images and other fetches are already in flight —
;; later images get evicted before they even start. 30 seconds gives enough
;; headroom without letting truly broken requests linger indefinitely.
(defun aero/elfeed-show-disable-scroll-margin ()
  "Disable scroll-margin in elfeed entry buffers."
  (setq-local scroll-margin 0))

(package! elfeed :borg "skeeto/elfeed"
  :commands (elfeed elfeed-db-compact)
  :after (general evil)
  :hook (elfeed-show-mode . aero/elfeed-show-disable-scroll-margin)
  :custom
  (elfeed-search-title-max-width 120)
  (elfeed-db-directory aero/thornlog-elfeed-directory)
  (elfeed-search-filter "+unread")
  (elfeed-sort-order 'ascending)
  (url-queue-timeout 30)
  :config
  (evil-set-initial-state 'elfeed-search-mode 'normal)
  (evil-set-initial-state 'elfeed-show-mode 'normal))

;;;; Elfeed-org

;; Allows managing feeds in an org file
(defun aero-elfeed-org ()
  "Set `elfeed-feeds' from the org file."
  (interactive)
  (require 'org-element)
  (setq elfeed-feeds
        (with-temp-buffer
          (insert-file-contents aero/thornlog-elfeed-org-file)
          (org-mode)
          (let (links)
            (org-element-map (org-element-parse-buffer) 'link
              (lambda (element)
                (let ((raw-link (org-element-property :raw-link element))
                      tags)

                  ;; Traverse up the tree to collect tags from parent headlines
                  (while (setq element (org-element-property :parent element))
                    (when (eq (org-element-type element) 'headline)
                      (let ((headline-tags (org-element-property :tags element)))
                        (when headline-tags
                          (setq tags (append tags (mapcar 'intern headline-tags)))))))
                  (when-let* ((feed-title (org-entry-get element "feed_title")))
                    (setf (elfeed-meta (elfeed-db-get-feed raw-link) :title) feed-title))
                  (push (if tags (cons raw-link tags) raw-link) links))))
            links)))
  (elfeed-log 'info "aero-elfeed-org loaded %i feeds" (length elfeed-feeds)))

;; Run once when elfeed loads up
(with-eval-after-load 'elfeed
  (aero-elfeed-org))


;;; AI

;; I've moved most AI functions out of Emacs proper, as I can't keep up with the
;; incredible advances of products like Cursor and Claude Code. I keep copilot
;; around for occasional use, since GitHub gives it to me for free.

;;;; Claude Code

;; This is a custom local package (`aero-claude`) for running Claude Code inside
;; Emacs via ghostel. I wrote this from scratch after trying several third-party
;; packages on GitHub (e.g. `claude-code-ide.el`) and finding them either too
;; heavy, unreliable, or poorly suited to my workflow. It started on vterm,
;; which needed a synchronized-output renderer, a split-and-close resize trick
;; and a clipboard image workaround; ghostel handles the first two natively,
;; leaving only the image paste, jump-to-prompt and buffer tuning. On top of that
;; it manages sessions: each one launches with a known session id, Claude titles
;; its own sessions through a small MCP tool that calls back into Emacs, and a
;; consult picker lists pinned, live and resumable sessions.

;; Key bindings for Claude Code:

;; | Key          | Action                                                                  |
;; |--------------+-------------------------------------------------------------------------|
;; | `SPC a c`    | Launch a new Claude Code session for the current project                |
;; | `SPC a t`    | Launch a new Claude Code session in thornlog from any directory         |
;; | `SPC a a`    | Pick a session (pinned, live, history); narrow `p`, `f`, `l`, `h`       |
;; | `SPC a p`    | Pin or unpin this session                                               |
;; | `SPC a f`    | Fork this session into a new buffer                                     |
;; | `SPC a q`    | Quote-reply: paste the selected region into the prompt as a blockquote  |
;; | `SPC a o`    | Open an artifact made in this session in the browser                    |
;; | `SPC a k`    | Sleep this session (kill buffer, stay resumable from the picker)        |
;; | `SPC a K`    | Sleep every idle session (skips visible, working, or typed-in prompts)  |
;; | `SPC a l`    | Session list buffer: Pinned/Live/History, RET open, C-RET other window  |
;; | `C-c p/f/a`  | In the picker: toggle pin, fork, open artifact of the candidate         |
;; | `C-S-v`      | Paste clipboard image (saves to temp file via `pngpaste`, inserts path) |
;; | `C-<escape>` | Send literal escape to the terminal (useful for dismissing prompts)     |
;; | `S-<return>` | Insert a literal newline without submitting (sent by ghostel)           |

(package! aero-claude :localpackage
  :commands (aero/claude aero/claude-thornlog aero/claude-sessions aero/claude-toggle-pin
             aero/claude-fork aero/claude-quote-reply aero/claude-artifacts
             aero/claude-sleep aero/claude-sleep-idle aero/claude-list)
  :init
  (aero-leader-def
    "ac" 'aero/claude
    "at" 'aero/claude-thornlog
    "aa" 'aero/claude-sessions
    "al" 'aero/claude-list
    "ap" 'aero/claude-toggle-pin
    "af" 'aero/claude-fork
    "aq" 'aero/claude-quote-reply
    "ao" 'aero/claude-artifacts
    "ak" 'aero/claude-sleep
    "aK" 'aero/claude-sleep-idle))


;;; Shell / Terminal

;;;; Xterm-color

;; Colorize shell output

(package! xterm-color :borg "atomontage/xterm-color"
  :commands (xterm-color-filter)
  :init
  (setq compilation-environment '("TERM=xterm-256color"))
  (defun aero/advice-compilation-filter (f proc string)
    (funcall f proc (xterm-color-filter string)))
  (advice-add 'compilation-filter :around #'aero/advice-compilation-filter))

;;;; vterm

;; Note: vterm requires libvterm-dev, which may not be installed. See
;; https://github.com/akermu/emacs-libvterm for full install instructions. Also
;; requires shell-side configuration.

(when (bound-and-true-p module-file-suffix)  ; Requires Emacs modules
  (package! vterm :borg "akermu/emacs-libvterm" :defer t
    :after (general)
    :custom
    (vterm-max-scrollback 5000)
    (vterm-kill-buffer-on-exit t)
    (vterm-term-environment-variable "xterm-256color") ; Better TUI compatibility

    :init
    ;; HACK vterm clumsily forces vterm-module.so to compile when the package is loaded. This is
    ;; necessary to prevent compilation when use-package is evaluated during byte- or
    ;; native-compilation of _this_ file.
    (when noninteractive
      (advice-add #'vterm-module-compile :override #'ignore)
      (provide 'vterm-module))

    (aero-leader-def
      "S'" 'vterm)

    :config
    ;; disable smartparens in vterm and let vterm handle ) natively
    (add-hook 'vterm-mode-hook
              (lambda ()
                (setq-local evil-insert-state-cursor 'bar)
                (smartparens-mode -1)
                (evil-local-set-key 'insert ")" #'vterm--self-insert)
                (evil-insert-state)))

    ;; bind Shift-Enter to insert literal newline (Ctrl-J)
    (define-key vterm-mode-map (kbd "<S-return>")
      (lambda ()
        (interactive)
        (vterm-send-key "j" nil nil t)))))

;;;;; multi-vterm

;; Makes it easier to run multiple vterm instances at once, especially
;; per-project

(package! multi-vterm :borg "suonlight/multi-vterm" :defer t
  :after (vterm general)
  :init
  (aero-leader-def
    "`" 'multi-vterm-dedicated-toggle
    "p`" 'multi-vterm-project)

  :config
  (aero-mode-leader-def 'vterm-mode-map
    "c" 'multi-vterm
    "n" 'multi-vterm-next
    "p" 'multi-vterm-prev))

;;;;; Ghostel

;; Terminal backend for `aero-claude'. Prefer it over vterm, whose redraw
;; recentering breaks scrolling during output.

;; Mirrors `aero-claude''s `C-<escape>' -> `vterm-send-escape' convenience.
;; By default ghostel's own terminal-key encoder claims every modified key
;; including `C-<escape>', sending it on as an encoded Ctrl+Escape sequence
;; (Kitty keyboard protocol) rather than a bare ESC byte -- most programs
;; that aren't Kitty-protocol-aware don't recognize that as Escape, which is
;; why it landed inconsistently. Listing it in `ghostel-keymap-exceptions'
;; stops the encoder from claiming it in semi-char mode (the default input
;; mode), so this binding in `ghostel-mode-map' -- the base map shared by
;; every input mode -- is reached instead and sends a literal ESC.  Char
;; mode intentionally ignores the exceptions list (it captures everything
;; for full TUI passthrough), so this only smooths out the common case.
(defun aero/ghostel-send-escape ()
  "Send a literal escape to the terminal in the current ghostel buffer."
  (interactive)
  (ghostel-send-key "escape"))

;; `C-x' is in `ghostel-keymap-exceptions' so Emacs prefix commands keep
;; working, which also means `C-x C-e' (`eval-last-sexp', which I never use in
;; a terminal buffer) never reached Claude Code. `C-x C-e' is the readline-
;; standard "edit command in $EDITOR" chord, so forward it to the terminal.
;; `C-g' is the opposite: Claude Code also opens $EDITOR on it, and I kept
;; hitting it by reflex from Emacs, so it is excepted below and stays
;; `keyboard-quit' (and unbound in ~/.claude/keybindings.json, Chat context).
(defun aero/ghostel-send-edit-in-editor ()
  "Send the readline `C-x C-e' edit-in-editor chord to the terminal."
  (interactive)
  (ghostel-send-key "x" "ctrl")
  (ghostel-send-key "e" "ctrl"))

;; aero-theme underlines `nobreak-space' to flag stray U+00A0 in prose; CLI
;; status lines (Claude Code's included) pad heavily with it, turning that
;; into noise here, so ghostel buffers opt out.
(defun aero/ghostel-disable-nobreak-highlight ()
  "Do not visually flag non-breaking spaces in ghostel buffers."
  (setq-local nobreak-char-display nil))

;; The hourglass ghostel shows for a working program clashes with the theme, so
;; the working label is a half-filled circle whose filled half flips every half
;; second, a spinner without spinner.el. Done is a filled circle in the success
;; face. The other states keep ghostel's emoji.
(defvar aero/ghostel-spin-timer nil
  "Timer flipping the working glyph in ghostel mode lines.")

(defun aero/ghostel-spin-working ()
  "Flip the half-filled circle in every ghostel buffer that shows one."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and (derived-mode-p 'ghostel-mode)
                 ghostel--mode-line-status
                 (string-match "[◐◑]" ghostel--mode-line-status))
        (let* ((text ghostel--mode-line-status)
               (pos (match-beginning 0))
               (glyph (if (eq (aref text pos) ?◐) "◑" "◐")))
          (setq ghostel--mode-line-status
                (concat (substring text 0 pos)
                        (apply #'propertize glyph (text-properties-at pos text))
                        (substring text (1+ pos))))
          (ghostel--mode-line-refresh))))))

;; Claude Code reports a status record per background shell and subagent on top
;; the root one, so the stock mode line showed a spinner and a count while only
;; a child ran. Show the root record (the main process) alone.
(defun aero/ghostel-status-mode-line (id old new)
  "Run `ghostel-status-mode-line' on the root program status record only."
  (let ((ghostel-program-status
         (and-let* ((root (assoc "" ghostel-program-status)))
           (list root))))
    (ghostel-status-mode-line id old new)))

;; Ghostel titles a status notification with the program's name, so every
;; Claude session says "claude-code: done". A Claude buffer is titled with its
;; own buffer name instead, which carries the project and session title.
(defun aero/ghostel-notify (title body)
  "Notify TITLE and BODY, titling Claude session buffers by buffer name."
  (ghostel-default-notify
   (if (bound-and-true-p aero/claude--id)
       (string-trim (buffer-name) "\\*" "\\*")
     title)
   body))

(package! ghostel :borg "dakra/ghostel" :defer t
  :commands (ghostel)
  :custom
  (ghostel-keymap-exceptions '("C-c" "C-x" "C-u" "C-h" "C-f" "M-x" "M-:" "C-\\" "C-<escape>" "C-g"))
  (ghostel-notification-functions '(aero/ghostel-notify))
  (ghostel-program-status-functions
   '(aero/ghostel-status-mode-line ghostel-status-notify))
  (ghostel-status-mode-line-labels
   '((working . "◐%c") (progress . "%p%%%c") (blocked . "✋%c")
     (permission . "🔒%c") (question . "❓%c") (auth . "🔑%c")
     (done . "●%c") (error . "❌%c")))
  :hook (ghostel-mode . aero/ghostel-disable-nobreak-highlight)
  :config
  (unless (timerp aero/ghostel-spin-timer)
    (setq aero/ghostel-spin-timer
          (run-with-timer 0.5 0.5 #'aero/ghostel-spin-working)))
  (define-key ghostel-mode-map (kbd "C-<escape>") #'aero/ghostel-send-escape)
  (define-key ghostel-mode-map (kbd "C-x C-e") #'aero/ghostel-send-edit-in-editor))

;; These are built-in to Ghostel but need separate config
(package! ghostel-eshell :subpackage
  :after (ghostel)
  :hook (eshell-load . ghostel-eshell-visual-command-mode))
(package! evil-ghostel :subpackage
  :load-path "lib/drones/ghostel/extensions/evil-ghostel"
  :after (ghostel evil)
  :hook (ghostel-mode . evil-ghostel-mode)
  ;; Default 'auto forwards bare ESC to the terminal in alt-screen programs
  ;; (Claude Code's CLI runs alt-screen); always run evil's own binding
  ;; instead, leaving C-<escape> as the sole literal-ESC path.
  :custom
  (evil-ghostel-escape 'evil)
  :config
  ;; evil-ghostel forwards insert-state C-f to the terminal; leave it to the
  ;; global binding (other-frame) instead.
  (evil-define-key* 'insert evil-ghostel-mode-map (kbd "C-f") nil))

;;;;; Cursor Agent wrapper

;; Cursor Agent (and other TUI apps) sometimes don't get proper terminal
;; dimensions on startup in vterm. This wrapper launches Cursor Agent and
;; triggers a redraw to ensure proper display.
(defun aero/cursor-agent--poll-for-startup (buffer-name retry-count)
  "Poll BUFFER-NAME for \\='Cursor Agent\\=' text and redraw when found.
  RETRY-COUNT is the number of attempts remaining (default 10 = ~5 seconds)."
  (when (buffer-live-p (get-buffer buffer-name))
    (with-current-buffer buffer-name
      (let ((content (buffer-substring-no-properties (point-min) (point-max))))
        (if (string-match-p "Cursor Agent" content)
            (progn
              ;; Force actual window resize by creating a temporary split below
              (when (get-buffer-window buffer-name)
                (let ((original-window (get-buffer-window buffer-name)))
                  (with-selected-window original-window
                    (let ((temp-window (split-window-below -5)))
                      ;; Wait briefly then close the split to restore size
                      (run-with-timer 0.15 nil
                                      (lambda ()
                                        (when (window-live-p temp-window)
                                          (delete-window temp-window))))))))
              (message "Cursor Agent started, display refreshed"))
          ;; Not found yet, retry
          (when (> retry-count 0)
            (run-with-timer 0.3 nil
                            #'aero/cursor-agent--poll-for-startup
                            buffer-name
                            (1- retry-count))))))))

(defun aero/cursor-agent ()
  "Launch Cursor Agent in a project-specific vterm buffer.
    If a cursor-agent vterm for this project already exists, switch to it.
    Otherwise, create a new one and start cursor-agent.
    Cursor Agent needs a window size signal after startup to render properly."
  (interactive)
  (require 'vterm)  ; Load vterm before using vterm-buffer-name
  (let* ((project-root (or (when (project-current)
                             (project-root (project-current)))
                           default-directory))
         (project-name (file-name-nondirectory (directory-file-name project-root)))
         (buffer-name (format "*vterm-cursor-agent-%s*" project-name))
         (existing-buffer (get-buffer buffer-name))
         (default-directory project-root))

    (if existing-buffer
        ;; Buffer exists, just switch to it
        (progn
          (switch-to-buffer existing-buffer)
          (message "Switched to existing cursor-agent for %s" project-name))

      ;; Buffer doesn't exist, create new vterm and start cursor-agent
      (let ((vterm-buffer-name buffer-name))
        (vterm)
        (message "Starting new cursor-agent for %s" project-name)
        ;; Wait a moment for vterm to initialize
        (run-with-timer 0.3 nil
                        (lambda ()
                          (when (buffer-live-p (get-buffer buffer-name))
                            (with-current-buffer buffer-name
                              ;; Send cursor-agent command
                              (vterm-send-string "agent\n")
                              ;; Start polling for "Cursor Agent" startup text
                              (run-with-timer 0.5 nil
                                              #'aero/cursor-agent--poll-for-startup
                                              buffer-name
                                              10)))))))))

;;;; Eshell

;; Realistically this is my main shell. It does try to override some important
;; bindings by default, so we undo that.

(package! eshell :builtin
  :after (general evil)
  :commands eshell
  :defines (evil-move-cursor-back
            eshell-save-history-on-exit
            eshell-history-size
            eshell-glob-case-insensitive
            eshell-ls-initial-args
            eshell-cmpl-dir-ignore
            eshell-visual-commands
            eshell-visual-subcommands)
  :functions (eshell-previous-input
              eshell-next-input)
  :config
  (with-eval-after-load 'esh-mode
    (define-key eshell-mode-map (kbd "M-h") #'windmove-left)
    (define-key eshell-mode-map (kbd "M-l") #'windmove-right)
    (define-key eshell-mode-map (kbd "M-p") #'eshell-previous-input)
    (define-key eshell-mode-map (kbd "M-n") #'eshell-next-input)
    (define-key eshell-mode-map (kbd "M-r") #'consult-history))

  (setq
   eshell-save-history-on-exit t
   eshell-buffer-maximum-lines 12000
   eshell-glob-case-insensitive t
   eshell-aliases-file (expand-file-name "eshell-alias" aero-etc-dir)
   eshell-history-size 350
   eshell-ls-initial-args "-lah"
   eshell-cmpl-dir-ignore "\\`\\(\\.\\.?\\|CVS\\|\\.svn\\|\\.git\\)/\\'"
   eshell-visual-commands '("vi" "screen" "top" "less" "more" "lynx"
                            "ncftp" "pine" "tin" "trn" "elm" "vim"
                            "nmtui" "alsamixer" "htop" "el" "elinks"
                            "ssh" "nethack" "dtop" "dstat" "docker-compose")
   eshell-visual-subcommands '(("git" "log" "diff" "show"))
   eshell-cmpl-cycle-completions nil ; tab cycles the completion list
   eshell-buffer-maximum-lines 12000 ; auto truncate after 12k lines
   eshell-history-size 500 ; history size
   eshell-buffer-shorthand t ; buffer shorthand -> echo foo > #'buffer
   eshell-plain-echo-behavior t ; treat 'echo' like shell echo
   eshell-banner-message '(format "%s %s\n"
                                  (propertize (format " %s " (string-trim (buffer-name)))
                                              'face 'mode-line-highlight)
                                  (propertize (current-time-string)
                                              'face 'font-lock-keyword-face))
   eshell-scroll-to-bottom-on-input 'all
   eshell-kill-processes-on-exit t
   eshell-hist-ignoredups t
   eshell-error-if-no-glob t  ; mimics zsh behavior
   completion-ignore-case t)

  ;; Enable autopairing in eshell
  (add-hook 'eshell-mode-hook #'smartparens-mode)

  ;; Try to load in PATH
  (let ((default-directory (expand-file-name "~")))
    (setq eshell-path-env (getenv "PATH")))

  ;; doesn't handle less too well
  ;; (setenv "PAGER" "cat")
  (setenv "PAGER" "bat")
  (setenv "TERM" "xterm-256color")

  ;; Remove hscroll-margin in shells, otherwise you get jumpiness when the
  ;; cursor comes close to the left/right edges of the window.
  (add-hook 'eshell-mode-hook
            (lambda () (setq-local hscroll-margin 0
                                   evil-move-cursor-back nil)))

  ;; Use tab to cycle completions
  (add-hook 'eshell-mode-hook (lambda () (setq-local pcomplete-cycle-completions nil)))

  (defalias 'eshell/emacs 'find-file)

  (defun eshell/e (pattern)
    (if (stringp pattern)
        (find-file pattern)
      (mapc #'find-file (mapcar #'expand-file-name pattern))))

  (defun eshell/rmdanglingdockers ()
    (let ((dangling-images (shell-command-to-string "docker images -f \"dangling=true\" -q")))
      (if (string-empty-p dangling-images)
          (message "No dangling images found.")
        (eshell-command (concat "docker rmi " dangling-images)))))

  (defun eshell/dockerkillorphans ()
    (let ((orphan-volumes (shell-command-to-string "docker volume ls -qf dangling=true")))
      (if (string-empty-p orphan-volumes)
          (message "No orphan volumes found.")
        (eshell-command (concat "docker volume rm " orphan-volumes)))))

  (defun eshell/dockercleanup ()
    (eshell/dockerkillorphans)
    (eshell/rmdanglingdockers))

  ;; So the history vars are defined
  (require 'em-hist)
  (when (boundp 'eshell-save-history-on-exit)
    ;; Don't ask, just save
    (setq eshell-save-history-on-exit t))

  (with-eval-after-load 'esh-opt
    (require 'em-cmpl)
    (require 'em-prompt)
    (require 'em-term)))

;;;;; RET always submits

;; As of its May 2026 release, evil-collection made RET's behavior in eshell
;; conditional on evil state (governed by `evil-collection-repl-submit-state'):
;; by default RET only submits in Normal state, while Insert state RET inserts
;; a literal newline. That's a change from how eshell behaved for years, where
;; RET submitted regardless of state, and it doesn't match how I actually use a
;; shell. Rather than flipping the global `evil-collection-repl-submit-state'
;; variable, which would also affect other REPL modes like ielm and cider,
;; this overrides eshell specifically back to unconditional submit-on-RET. The
;; override has to live on `eshell-first-time-mode-hook', appended so it runs
;; after evil-collection's own setup on that same hook, since
;; `eshell-mode-map' is rebuilt fresh the first time `eshell-mode' runs and any
;; earlier binding gets discarded.

;; The GUI delivers Return as `<return>', which outranks `RET', so both must be
;; bound. Shift-Return inserts a literal newline.

(defun aero/eshell-ret-always-submits ()
  (dolist (key (list (kbd "RET") (kbd "<return>")))
    (evil-collection-define-key 'insert 'eshell-mode-map key 'eshell-send-input)
    (evil-collection-define-key 'normal 'eshell-mode-map key 'eshell-send-input))
  (evil-collection-define-key 'insert 'eshell-mode-map (kbd "S-<return>") 'newline))
(add-hook 'eshell-first-time-mode-hook #'aero/eshell-ret-always-submits t)

;;;;; Eshell-syntax-highlighting

;; Syntax highlighting in eshell

(package! eshell-syntax-highlighting :borg "akreisher/eshell-syntax-highlighting"
  :after eshell-mode
  :hook (eshell-mode . eshell-syntax-highlighting-mode))


;;; Yarn-lock derived mode

;; Rather than loading in a whole package, creating a derived mode for Yarn
;; Locks is so simple that I just do it here.

(defvar yarn-lock-mode-syntax-table
  (let ((syntable (make-syntax-table)))
    (modify-syntax-entry ?# "<" syntable)
    (modify-syntax-entry ?\n ">" syntable)
    (modify-syntax-entry ?\" "\"" syntable)
    syntable))

(defvar yarn-lock-mode-package-re "\\(^\\|,\\s-\\)\\([a-zA-Z-_0-9]+\\)@")
(defvar yarn-lock-mode-dependencies-re "\\s-\\{4,\\}\\([a-zA-Z-_0-9]+\\)\\s-")
(defvar yarn-lock-mode-attributes-re
  (regexp-opt '("version" "resolved" "dependencies" "integrity")))
(defvar yarn-lock-mode-font-lock-defaults
  `((,yarn-lock-mode-attributes-re . '((t :inherit font-lock-builtin-face)))
    (,yarn-lock-mode-package-re . (2 '((t :inherit bold)) t)) ;; Direct deps
    (,yarn-lock-mode-dependencies-re . (1 '((t :inherit bold)) t)) ;; Dep of another dep (nested)
    ))
(define-derived-mode yarn-lock-mode text-mode "Yarn Lock"
  "Simple mode for yarn.lock."
  :syntax-table yarn-lock-mode-syntax-table
  (setq font-lock-defaults '(yarn-lock-mode-font-lock-defaults)
        buffer-read-only t))


;;; Fun stuff

;;;; Lichess

(package! lichess :borg "tmythicator/lichess.el"
  :commands (lichess lichess-tv lichess-game-watch)
  :custom
  (lichess-ai-default-level 3))

;;;; 2048

(package! 2048-game :borg "emacsmirror/2048-game"
  :commands (2048-game))


;;; General variable configuration

;; This is loaded toward the end so that it overrides other packages. This
;; solves some occasional issues where a mode overrides indenting, for example.

(setq-default
 ;; general
 ring-bell-function 'ignore ; supprime cette putain de cloche.
 use-dialog-box nil ; use minibuffer to ask questions instead
 use-short-answers t ; y-or-n instead of yes-or-no
 sentence-end-double-space nil ; the world will not go to shit today
 default-fill-column 100 ; i am mortal, not Arthur Whitney
 fill-column 100
 help-window-select t ; focus help window when opened
 help-clean-buttons t ; remove quotes from buttons (why isn't this the default)
 eldoc-echo-area-use-multiline-p nil ; single-line eldoc only
 kill-ring-max 5000 ; truncate kill ring after 5000 entries
 mark-ring-max 5000 ; truncate mark ring after 5000 entries
 kill-do-not-save-duplicates t ; don't add duplicate strings to kill-ring
 apropos-do-all t ; apropos is apropos
 global-display-line-numbers-mode nil ; fuck line numbers
 gnutls-min-prime-bits 4096 ; 256 est absurde
 confirm-kill-emacs 'yes-or-no-p ; too easy to kill when looking for alt file
 switch-to-buffer-preserve-window-point t ; try to preserve point position in closed buffers
 next-error-message-highlight t
 line-move-visual t ; move lines by display, not reality
 make-pointer-invisible t ; le curseur est une chienne
 auto-revert-interval 10 ; wait just a little longer (default is 5)
 pop-up-windows nil ; never auto-create a new window for pop-ups
 pop-up-frames nil ; never auto-create a new frame for pop-ups
 window-sides-slots '(0 1 1 1) ; side-window slots (left top right bottom)
 shared-game-score-directory (expand-file-name "game-scores/" aero-etc-dir)
 idle-update-delay 0.5 ; default is 0.5
 bidi-display-reordering 'left-to-right ; no need to check both directions
 bidi-paragraph-direction 'left-to-right ; no need to check
 bidi-inhibit-bpa t ; don't look for bidi paren balancing
 create-lockfiles nil ; tries to solve a non-existent problem and causes trouble doing it
 jit-lock-defer-time 0 ; wait to fontify until input ends, but no longer
 ns-use-srgb-colorspace nil ;; REVIEW what is this?
 show-paren-context-when-offscreen t ; for some langs, show context in echo area
 mail-user-agent nil ; disable email click opening mail message; error instead
 context-menu-mode t ; enable context menu when clicked, should be default
 isearch-forward t ; ensures evil repeats searches in the correct direction
 debugger-stack-frame-as-list t ; more readable Elisp stack traces
 enable-recursive-minibuffers t ; allow minibuffer commands in the minibuffer

 ;; Do not allow the cursor in the minibuffer prompt
 minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt)

 ;; Emacs should just have code that automatically sets this threshold according to some function
 ;; involving a constant, the current date, and Moore's Law.
 large-file-warning-threshold 500000000

 ;; Defaults:
 ;; '("gnutls-cli --insecure -p %p %h"
 ;;   "gnutls-cli --insecure -p %p %h --protocols ssl3"
 ;;   "openssl s_client -connect %h:%p -no_ssl2 -ign_eof")
 tls-program '("gnutls-cli -p %p %h"
               "openssl s_client -connect %h:%p -no_ssl2 -no_ssl3 -ign_eof")

 ;; Scrolling
 ;; Emacs spends too much effort recentering the screen if you scroll the
 ;; cursor more than N lines past window edges (where N is the settings of
 ;; `scroll-conservatively'). This is especially slow in larger files
 ;; during large-scale scrolling commands. If kept over 100, the window is
 ;; never automatically re-centered.
 scroll-conservatively 101
 scroll-margin 3 ; keep 3 lines at top and bottom of buffer when scrolling
 scroll-preserve-screen-position t ; see variable documentation; this is the modern expectation
 mouse-wheel-scroll-amount '(3 ((shift) . 1)) ; make scroll wheel scroll more at a time
 pixel-resolution-fine-flag 1 ; use pixel scrolling
 hscroll-margin 5 ; like scroll-margin but horizontal
 hscroll-step 1 ; on horizontal scroll, scroll by one column at a time
 ;; Reduce cursor lag by a tiny bit by not auto-adjusting `window-vscroll'
 ;; for tall lines. Thanks to Sacha Chua for the time saved!
 auto-window-vscroll nil
 mouse-wheel-progressive-speed nil ; don't accelerate TODO may not want this?
 comint-scroll-to-bottom-on-input t ; insert at bottom
 comint-scroll-to-bottom-on-output nil ; don't scroll on output by default
 comint-input-ignoredups t ; ignore duplicate inputs in history
 comint-prompt-read-only nil ; breaks shell-command sometimes

 compilation-scroll-output t ; scroll with compilation output
 compilation-max-output-line-length nil ; don't collapse long lines in compilation

 eww-search-prefix "https://lite.duckduckgo.com/lite?q=" ; eww search DuckDuckGo
 dictionary-server "dict.org" ; skip trying to search localhost

 ;; simple frame title; I find the default distracting
 frame-title-format '("Emacs — "
                      (:eval (if (buffer-file-name)
                                 (abbreviate-file-name (buffer-file-name))
                               "%b"))
                      (:eval (when (and (buffer-modified-p) (not buffer-read-only))
                               " •")))
 ns-use-proxy-icon nil ; remove icon from frame title in NS

 initial-scratch-message (concat ";; Welcome to GNU Emacs v" emacs-version
                                 "." (number-to-string emacs-build-number)
                                 "\n;;\n"
                                 ";; Go placidly amid the noise and haste,\n"
                                 ";; and remember what peace there may be in silence.\n"
                                 ";;\n"
                                 ";; Booted in " (emacs-init-time "%.3f seconds")
                                 (format " with %d garbage collections" gcs-done)
                                 (format "
;; Initialized %d drones" (length (aero/borg-drone-names)))
                                 "\n\n")

 use-package-verbose nil ; ignore verbose output from use-package

 ;; Save backups to system temp (somewhere in /var on MacOS)
 backup-directory-alist `((".*" . ,temporary-file-directory))
 auto-save-file-name-transforms `((".*" ,temporary-file-directory t))
 backup-by-copying t ; don't clobber symlinks, our file is what we want
 kept-new-versions 6 ; how many backups to keep
 kept-old-versions 2 ; keep first two versions forever
 delete-old-versions t ; delete backups older than `kept-new-versions' except `kept-old-versions'
 version-control t ; use version numbers in backup files

 git-commit-fill-column 72 ; best length in my opinion
 auto-save-file-name-transforms '((".*" "~/.config/emacs/auto-save-list/" t))
 save-interprogram-paste-before-kill t ; see variable documentation
 diff-switches "-u" ; unified diff by default

 ;; files
 confirm-nonexistent-file-or-buffer nil ; don't ask to create a buffer
 require-final-newline t ; add newline to end of files if there isn't one
 load-prefer-newer t ; load the newer of equivalent el, elc, eln
 completion-ignore-case t ; ignorer la capitalisation
 read-file-name-completion-ignore-case t ; ignorer la capitalisation des fichiers
 delete-auto-save-files t ; auto-delete auto-save auto-files automatically
 vc-follow-symlinks t ; don't ask to follow symlinks

 world-clock-list '(("America/New_York" "Home")
                    ("America/Los_Angeles" "San Francisco")
                    ("Europe/Warsaw" "Poland")
                    ("Europe/Amsterdam" "Netherlands")
                    ("Europe/London" "London")
                    ("America/Chicago" "Texas")
                    ("America/Denver" "Utah")
                    ("America/Denver" "Colorado")
                    ("Pacific/Auckland" "New Zealand")
                    ("Australia/Sydney" "Sydney"))

 world-clock-time-format "%R %Z (%z) %a %d %b "

 ;; xref
 ;; Use separate xref history for each window, allowing independent code navigation
 xref-history-storage #'xref-window-local-history

 ;; indentation
 indent-tabs-mode nil
 tab-width 2
 c-basic-offset 2
 cperl-indent-level 2
 css-indent-offset 2
 evil-shift-width 2
 js-indent-level 2
 js-switch-indent-offset 2
 js-syntactic-mode-name nil ; just use normal mode name
 typescript-indent-level 2
 python-indent-offset 4 ; 2 would be too much of a hassle
 rust-indent-offset 4
 sgml-basic-offset 2
 sh-basic-offset 2
 tcl-indent-level 2
 tcl-tab-always-indent t
 lua-indent-level 2
 groovy-indent-offset 2
 web-mode-attr-indent-offset 2
 web-mode-code-indent-offset 2
 web-mode-css-indent-offset 2
 web-mode-markup-indent-offset 2
 tab-stop-list (number-sequence 2 200 2))

;; In Emacs 31, `display-buffer-pop-up-frame' no longer checks `pop-up-frames'
;; internally -- it unconditionally creates a frame. Override it to always
;; return nil so that automatic frame creation is completely disabled while
;; manual frame creation via `make-frame' or `other-frame' still works.
(advice-add 'display-buffer-pop-up-frame :override
            (lambda (_buffer _alist) nil))

;; Ensure language is setup, it's kind of crazy that this is necessary after all
;; these years.

(setenv "LANG" "en_US.UTF-8")
(setenv "LC_ALL" "en_US.UTF-8")

;; Underscores delineate words.

(modify-syntax-entry ?_ "w")

;; Ensure case statements indent properly.

(with-eval-after-load 'prog-mode
  (c-set-offset 'case-label '++))

;; Show trailing whitespace in prog modes

(add-hook 'prog-mode-hook (lambda () (setq show-trailing-whitespace t)))

;; Enable narrow to region without asking

(put 'narrow-to-region 'disabled nil)

;; Prevent savehist from hogging the CPU

(setq history-length 100)
(put 'minibuffer-history 'history-length 50)
(put 'evil-ex-history 'history-length 50)
(put 'kill-ring 'history-length 25)

;; Start the Emacs server automatically so that emacsclient can always connect.

(server-start)

;; Try to get emacsclient to open frames with focus. Doesn't always work,
;; especially in GNOME.

(add-hook 'server-switch-hook (lambda () (select-frame-set-input-focus (selected-frame))))

;; Enable the mouse in TTY, just for scrolling really.

(unless (display-graphic-p)
  (xterm-mouse-mode 1)
  (global-set-key (kbd "<mouse-4>") 'scroll-down-line)
  (global-set-key (kbd "<mouse-5>") 'scroll-up-line))

;; Disable idiotic Super keybindings. These are defined in `ns-win.el`. In my
;; view, Super should be the domain of the OS and nothing in Emacs should ever
;; be bound to it.

(global-unset-key (kbd "s-:"))
(global-unset-key (kbd "s-C"))
(global-unset-key (kbd "s-D"))
(global-unset-key (kbd "s-E"))
(global-unset-key (kbd "s-F"))
(global-unset-key (kbd "s-d"))
(global-unset-key (kbd "s-e"))
(global-unset-key (kbd "s-f"))
(global-unset-key (kbd "s-g"))
(global-unset-key (kbd "s-j"))
(global-unset-key (kbd "s-k"))
(global-unset-key (kbd "s-l"))
(global-unset-key (kbd "s-m"))
(global-unset-key (kbd "s-n"))
(global-unset-key (kbd "s-o"))
(global-unset-key (kbd "s-q"))
(global-unset-key (kbd "s-u"))
(global-unset-key (kbd "s-w"))

;; Typing gets rid of the active region.

(delete-selection-mode t)

;; Try to save point position between sessions. Doesn't work consistently, but
;; it's not a huge deal.

(setq save-place-file (expand-file-name "saveplace" aero-etc-dir))
(save-place-mode 1)

;; After restoring position, recenter so the cursor doesn't land at the bottom
;; of the window.

(advice-add 'save-place-find-file-hook :after
            (lambda (&rest _)
              (when buffer-file-name (ignore-errors (recenter)))))

;; Ensure buffer names are unique when filenames match. The forward option will
;; expand each duplicate buffer name to include their parent directories as far
;; as necessary to make them unique. Does not apply to renamed buffers.

(require 'uniquify)
(setq uniquify-buffer-name-style 'forward)

;; Basic startup message override.
(defun display-startup-echo-area-message ()
  "Override ridiculous built-in crap."
  (message "Aero est prêt"))

;; If we leave a buffer, set its mark as inactive. Helps prevent accidentally
;; following a mark to another file.

(transient-mark-mode 1)

;; Word navigation within camelCase

(global-subword-mode 1)

;; Don't allow the cursor in the minibuffer

(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

;; Prevent `find-file-at-point` from pinging hostnames to validate them, which
;; can cause multi-second freezes on VPN or slow networks.

(setq ffap-machine-p-known 'reject)

;; Make files executable if the first line has a shebang

(add-hook 'after-save-hook 'executable-make-buffer-file-executable-if-script-p)

;; Always always always wrap lines

(global-visual-line-mode +1)

;; Log warnings but don't pop them up.

(setq warning-minimum-level :error)


;;; Buffer cleanup

;; Emacs accumulates buffers over long sessions. The built-in `midnight` package
;; runs a cleanup function on a timer, killing buffers that haven't been visited
;; in a while. The "special" delay applies to ephemeral output buffers matched
;; by `clean-buffer-list-kill-regexps` (help, compilation, man pages, etc.) and
;; uses seconds rather than days. General file and tool buffers are killed after
;; four days of inactivity.

;; The timer fires at 5pm rather than actual midnight, since the machine is
;; usually sleeping then.

(require 'midnight)
(setq clean-buffer-list-delay-general 4
      clean-buffer-list-delay-special 3600
      midnight-delay (* 17 60 60))
(midnight-mode t)


;;; Idle garbage collection

;; Do garbage collection when I'm not actively doing anything for twenty
;; seconds.

(run-with-idle-timer 20 t 'garbage-collect)


;;; Load local file

;; Load a local init file if it exists. This is a great place to put secrets and
;; keys, or machine-specific functions such as helpers that rely on proprietary
;; code structure or information.

(load (expand-file-name "init.local" user-emacs-directory) t t)


;;; config.el ends here
