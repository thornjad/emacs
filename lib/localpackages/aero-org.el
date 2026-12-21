;;; aero-org.el --- Org, org-agenda, org-roam and Thornlog -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2016-2026 Jade Michael Thornton
;;
;;; Commentary:
;;
;; Org is an incredibly powerful tool in Emacs, and I make the most use of it
;; for task management and note-taking. This file holds all of it: org itself,
;; its extensions, the agenda, org-roam, and the Thornlog layer on top (my
;; personal logging and note-taking system), plus Verb for HTTP requests from
;; org-mode.
;;
;; Org, the agenda and roam call into each other (day-notes in the agenda,
;; org hooks for roam timestamps), so they stay together in one file.
;;
;; Loaded from config.el after `package!' and the general.el leader definers
;; (`aero-leader-def', `aero-mode-leader-def') exist; the `package!' forms
;; below depend on both. Thornlog's own Lisp lives in the thornlog repository
;; and is loaded from `aero/thornlog-path' in the Thornlog section.
;;
;;; Code:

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
  (org-startup-with-link-previews t) ; show images on startup (org 9.8 name; the old inline-images alias loses :custom values)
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

(package! aero-org-appear :localpackage
  :custom (org-hide-emphasis-markers t)
  :hook (org-mode . aero-org-appear-mode))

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

;;;; Org-priorities

;; Custom display of org priorities

(package! aero-org-priorities :localpackage
  :after (org)
  :hook (org-mode . aero-org-priorities-mode)
  :custom

  ;; Based on the Eisenhower matrix. "!" means urgent, arrows represent importance. "_" is a
  ;; "backburner" lowest priority. #A is an emergency priority, likely overriding other tasks.
  (aero-org-priorities-list '("!!↑↑" "!↑" "!↓" "↑" "·" "↓" "_")))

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

;; When an org-roam update raises `org-roam-db-version', its upgrade path
;; (`org-roam-db--upgrade-maybe') runs a forced `org-roam-db-sync' inside an
;; emacsql transaction. The forced sync closes and deletes the database, so the
;; transaction's ROLLBACK hits a closed handle and startup dies with
;; `(emacsql-error sqlitep nil)'. The database only holds data derived from the
;; org files, so before org-roam opens it, delete a stale one and let org-roam
;; build a fresh database instead. A newer database is left alone so org-roam's
;; own "newer version" error still fires.

(defun aero/org-roam-db-discard-stale ()
  "Delete the org-roam database when its schema is older than org-roam's.
Return non-nil if it was deleted."
  (when (and (boundp 'org-roam-db-location)
             (boundp 'org-roam-db-version)
             (file-exists-p org-roam-db-location))
    (let* ((db (sqlite-open org-roam-db-location))
           (version (unwind-protect
                        (caar (sqlite-select db "PRAGMA user_version"))
                      (sqlite-close db))))
      (when (and (integerp version) (< version org-roam-db-version))
        (when (fboundp 'org-roam-db--close-all)
          (org-roam-db--close-all))
        (dolist (suffix '("" "-wal" "-shm" "-journal"))
          (delete-file (concat org-roam-db-location suffix)))
        (message "org-roam db schema %d < %d: deleted, rebuilding"
                 version org-roam-db-version)
        t))))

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
  (aero/org-roam-db-discard-stale)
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

;;;; Verb (HTTP requests from Org-mode)

;; Make HTTP requests using org-mode, so I can save my queries in roam

(package! verb :borg "federicotdn/verb"
  :commands (verb-send-request-on-point-other-window-stay)
  :after (org general)
  :init
  (aero-mode-leader-def
    :keymaps 'org-mode-map
    "RET" 'verb-send-request-on-point-other-window-stay))

(provide 'aero-org)

;;; aero-org.el ends here
