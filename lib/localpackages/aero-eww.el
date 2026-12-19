;;; aero-eww.el --- EWW, the Emacs Web Wowser, and shr tweaks -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2016-2026 Jade Michael Thornton
;;
;;; Commentary:
;;
;; A basic builtin browser. Very lightweight. Uses shr, which is a simple HTML
;; renderer.
;;
;; Loaded from config.el once `package!' and the general.el leader definers
;; (`aero-leader-def') exist; the `package!' forms below depend on both.
;;
;;; Code:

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

(provide 'aero-eww)

;;; aero-eww.el ends here
