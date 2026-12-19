;;; aero-package.el --- Package management for Thornjad's Emacs -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2016-2026 Jade Michael Thornton
;;
;;; Commentary:
;;
;; Package management: Borg setup, the helpers that assimilate, build and
;; activate drones, the drone build policy, and the `package!' macro the rest of
;; the configuration uses to declare packages.
;;
;; This file lives at the top level, beside init.el and config.el, because the
;; configuration cannot evaluate a single `package!' form without it. config.el
;; loads it by explicit path, before any `package!' form.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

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

;; `package!` forms live in config.el and in the local packages split out of it
;; (`lib/localpackages/`), so anything that looks a form up by name has to search
;; all of those files.
(defun aero/package-source-files ()
  "Return the files that may hold top-level `package!' forms."
  (cons (expand-file-name "config.el" user-emacs-directory)
        (directory-files aero-localpackages-dir t "\\`aero-.*\\.el\\'")))

;; `aero/borg-activate-package` closes the gap between "drone is built" and
;; "package is actually loaded". The `:borg` branch of `package!` takes its
;; warn-only path the first time it is evaluated, before the drone exists on
;; disk, so the `use-package` call inside it never ran. Once the drone is
;; built, re-evaluating that same top-level form is what actually activates
;; it; this finds the form for NAME in the package source files and evals it, so
;; callers do not have to go back and do that step by hand.
(defun aero/borg-activate-package (name)
  "Re-evaluate NAME's `package!' form to activate it.
Locates the top-level `(package! NAME :borg ...)' form in config.el or a local
package and evals it in place, since the first evaluation (before the drone was
assimilated) took the not-checked-out warning branch instead of loading the
package."
  (let ((re (format "^(package! %s\\_>" (regexp-quote name)))
        found)
    (dolist (file (aero/package-source-files))
      (unless found
        (with-current-buffer (find-file-noselect file)
          (save-excursion
            (goto-char (point-min))
            (when (re-search-forward re nil t)
              (let ((beg (match-beginning 0)))
                (goto-char beg)
                (forward-sexp)
                (eval-region beg (point))
                (setq found t)))))))
    (message (if found
                 "Activated `%s'."
               "No `package!' form for `%s' found in config.el or lib/localpackages; add one and eval it.")
             name)))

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
  "Return (NAME TARGET POLICY) for each `(package! NAME :borg ...)' in config.el.
Local packages under lib/localpackages are searched too."
  (let (out)
    (dolist (file (aero/package-source-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*(package! \\([^ \n]+\\)[ \t\n]+:borg\\_>" nil t)
          (goto-char (match-beginning 0))
          (let ((form (read (current-buffer))))
            (pcase-let ((`(,target ,policy ,_) (aero/borg--parse-args (nthcdr 3 form))))
              (push (list (symbol-name (nth 1 form)) target policy) out))))))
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

(provide 'aero-package)

;;; aero-package.el ends here
