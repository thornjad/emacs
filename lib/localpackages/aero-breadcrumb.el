;;; aero-breadcrumb.el --- Breadcrumbs in the headerline -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2025-2026 Jade Michael Thornton
;;
;;; Commentary:
;;
;; Shows breadcrumbs in the headerline for many modes, showing the "trail" that
;; the current point sits in, such as the hierarchy of headers in org-mode or
;; the class and method in object-oriented languages.
;;
;; For prog-mode and other non-org modes, breadcrumbs use imenu to build a full
;; buffer index. Because this index is expensive to rebuild (it scans every
;; heading/definition in the file), it refreshes on a 1-second idle timer. This
;; is fine for code where structural changes are infrequent.
;;
;; For org-mode, breadcrumbs bypass imenu entirely and walk the outline tree
;; upward from point using `org-up-heading-safe`. This is O(heading-depth)
;; rather than O(total-headings), typically visiting only 3-6 nodes, and
;; leverages org-element's internal cache. This makes it cheap enough to run on
;; every redisplay via `:eval` with no idle timer, so the header line updates
;; instantly as you move between headings.
;;
;; Breadcrumbs are disabled for gptel since it uses its own system.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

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

(provide 'aero-breadcrumb)

;;; aero-breadcrumb.el ends here
