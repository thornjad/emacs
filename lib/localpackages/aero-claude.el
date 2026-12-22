;;; aero-claude.el --- Launch and manage Claude Code in ghostel -*- lexical-binding: t; -*-

;; launches claude code in ghostel buffers and manages the sessions:
;;
;; Copyright (c) 2025-2026 Jade Michael Thornton
;;
;; - every session gets a uuid chosen here (`--session-id'), so a buffer is tied
;;   to its transcript in ~/.claude/projects/ from the start.
;; - every session gets a title without relying on the model. sources rank
;;   (`aero/claude--title-ranks'): /rename or an MCP call (latest wins), then
;;   claude's own ai-title, then a provisional one cut from the first prompt by a
;;   UserPromptSubmit hook. a lower source never replaces a higher one, and the
;;   15 s tick adopts whatever the transcript holds.
;; - claude can also rename itself through a tiny MCP tool
;;   (`aero-claude-mcp.py'), which calls `aero/claude-set-title' over
;;   emacsclient. launching with --mcp-config and --append-system-prompt-file
;;   keeps this scoped to sessions started from Emacs; nothing global changes.
;; - `aero/claude-sessions' is a consult picker over live buffers, pinned
;;   sessions and resumable history, with narrowing keys p, l and h.
;; - `aero/claude-quote-reply' pastes the selected text as a blockquote.
;; - `aero/claude-fork' forks a session (--resume ID --fork-session).
;; - /clear starts a new session id inside the same process; a SessionStart hook
;;   (see "Rebinding after /clear") repoints the buffer at it.
;; - sessions sleep (buffer killed, transcript kept, resumable from the picker)
;;   after `aero/claude-sleep-idle-seconds' untouched, or oldest first while
;;   more than `aero/claude-live-cap' are live. never a session that is visible,
;;   working or has typed text in its prompt. `aero/claude-sleep' and
;;   `aero/claude-sleep-idle' do it by hand. the picker shows
;;   live, working and finished-out-of-sight sessions.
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

(require 'cl-lib)
(require 'subr-x)
(require 'ghostel)
(require 'magit-section)
(declare-function project-root "project")
(declare-function evil-local-set-key "evil-core")
(declare-function evil-insert-state "evil-states")
(declare-function consult--read "consult")
(defvar aero-cache-dir)
(defvar consult--narrow)

(defconst aero/claude--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory holding this package and its helper script.")

(defconst aero/claude--projects-dir (expand-file-name "~/.claude/projects/")
  "Where Claude Code keeps one jsonl transcript per session.")

(defconst aero/claude--history-limit 300
  "Most history sessions (newest first) the picker reads.")

(defconst aero/claude--naming-prompt
  "This session runs inside Emacs. After your first reply, call the \
mcp__aero__set_session_title tool once with a title of 3 to 6 words naming \
the task: lowercase except proper nouns, no trailing punctuation. If the first \
message gives no task yet, wait until the topic is clear. Call it again later \
only when the session's task has clearly changed."
  "Appended to the system prompt of sessions that have no title yet.")

(defconst aero/claude--fork-naming-prompt
  "This session is a fork of an earlier one and runs inside Emacs. After your \
first reply in this fork, call the mcp__aero__set_session_title tool once with \
a title of 3 to 6 words naming what this fork is about, which may differ from \
the original conversation: lowercase except proper nouns, no trailing \
punctuation. Call it again later only when the fork's task has clearly \
changed."
  "Appended to the system prompt of a forked session, which gets its own title.")

(defvar-local aero/claude--id nil "Session id (uuid) of this Claude buffer.")
(defvar-local aero/claude--root nil "Directory this Claude session runs in.")
(defvar-local aero/claude--title nil "Title of this Claude session, or nil.")
(defvar-local aero/claude--title-rank 0
  "Rank of the source of `aero/claude--title'; see `aero/claude--title-ranks'.")
(defvar-local aero/claude--launch-id nil
  "Session id this buffer's `claude' process was launched with.
Fixed for the life of the process: it is `CLAUDE_EMACS_ID' in the
process environment, which the MCP helper and the rebind hook report back.
`aero/claude--id' starts equal to it but moves when /clear starts a new
session; see `aero/claude-rebind'.")
(defvar-local aero/claude--named-at-launch nil
  "Non-nil if the session was launched with the naming prompt.")
(defvar-local aero/claude--file nil "Cached transcript file of this Claude buffer.")
(defvar-local aero/claude--started nil "Float time this Claude buffer was started.")
(defvar-local aero/claude--custom-seen nil
  "Last /rename title read from this session's transcript, or nil.")
(defvar-local aero/claude--was-busy nil "Whether the last tick saw this session working.")
(defvar-local aero/claude--finished-at nil
  "Float time the last tick saw this session finish a turn out of sight.")

(defvar aero/claude-sleep-idle-seconds (* 3 60 60)
  "Seconds a live session must sit untouched before it is put to sleep.")

(defvar aero/claude-live-cap 25
  "Most live sessions kept before the least recently used idle ones sleep.")

(defun aero/claude--buffer-p (buf)
  "Return non-nil if BUF is a Claude Code session buffer we manage."
  (and (buffer-live-p buf) (buffer-local-value 'aero/claude--id buf) t))

(defun aero/claude--buffers ()
  "Return the live Claude session buffers."
  (cl-remove-if-not #'aero/claude--buffer-p (buffer-list)))

(defun aero/claude--buffer-for (id)
  "Return the live buffer whose session id or launch id is ID, or nil.
The launch id matters after /clear: the process still reports the id it
was launched with, while the buffer's session id has moved on."
  (cl-find-if (lambda (b)
                (or (equal id (buffer-local-value 'aero/claude--id b))
                    (equal id (buffer-local-value 'aero/claude--launch-id b))))
              (aero/claude--buffers)))

;;; Persistent state: pins and titles

(defvar aero/claude--state nil
  "Plist (:pins IDS :titles ((ID . TITLE) ...)), loaded lazily.")

(defun aero/claude--state-file ()
  "Return the file holding pins and titles."
  (expand-file-name "claude-sessions.eld" aero-cache-dir))

(defun aero/claude--state ()
  "Return the state plist, loading it from disk the first time."
  (or aero/claude--state
      (setq aero/claude--state
            (let ((file (aero/claude--state-file)))
              (or (and (file-readable-p file)
                       (ignore-errors
                         (with-temp-buffer
                           (insert-file-contents file)
                           (read (current-buffer)))))
                  (list :pins nil :titles nil))))))

(defun aero/claude--state-save ()
  "Write the state plist to disk."
  (with-temp-file (aero/claude--state-file)
    (let ((print-length nil) (print-level nil))
      (prin1 (aero/claude--state) (current-buffer)))))

(defun aero/claude--pinned-p (id)
  "Return non-nil if session ID is pinned."
  (member id (plist-get (aero/claude--state) :pins)))

(defun aero/claude--toggle-pin (id)
  "Toggle the pin on session ID and return the new pinned state."
  (let* ((state (aero/claude--state))
         (pins (plist-get state :pins))
         (pinned (not (member id pins))))
    (plist-put state :pins (if pinned (cons id pins) (delete id pins)))
    (aero/claude--state-save)
    (force-mode-line-update t)
    pinned))

;;;; Desktop pin import

;; One-way import of the Claude Code Desktop pins. Pins can't be pushed back to
;; Desktop, so Desktop wins where the two disagree: every session Desktop has
;; pinned is pinned here at each sync, undoing an Emacs unpin. `:imported' holds
;; the Desktop pin set as of the last sync so a Desktop unpin can be told apart
;; from a pin made only in Emacs: the former is removed, the latter is never
;; touched.

(defconst aero/claude--desktop-dir
  (expand-file-name "~/Library/Application Support/Claude/")
  "Where Claude Code Desktop keeps its config and session records.")

(defcustom aero/claude-desktop-sync-interval 300
  "Idle seconds between Desktop pin imports."
  :type 'integer
  :group 'aero)

(defvar aero/claude--desktop-sync-timer nil
  "Idle timer running `aero/claude-sync-desktop-pins'.")

(defun aero/claude--desktop-pins ()
  "Return (CLI-ID . TITLE) for Desktop's starred, unarchived sessions, or `error'.
Reads the ids in `pinnedOrder' and checks `isStarred' and `isArchived' on each
session record, since `pinnedOrder' keeps stale entries. Returns `error' when
the config is missing or unreadable so a failed read never reads as no pins."
  (let ((config (expand-file-name "claude_desktop_config.json"
                                  aero/claude--desktop-dir)))
    (condition-case nil
        (let* ((json (with-temp-buffer
                       (insert-file-contents config)
                       (goto-char (point-min))
                       (json-parse-buffer :object-type 'alist)))
               (order (alist-get
                       'pinnedOrder
                       (alist-get 'dframe-local-slice
                                  (alist-get 'epitaxyPrefs
                                             (alist-get 'preferences json)))
                       'missing))
               ids)
          (when (eq order 'missing) (signal 'error nil))
          (dolist (entry (append order nil))
            (let* ((sid (replace-regexp-in-string "\\`[^:]*:" "" entry))
                   (file (car (file-expand-wildcards
                               (expand-file-name
                                (format "claude-code-sessions/*/*/%s.json" sid)
                                aero/claude--desktop-dir))))
                   (rec (and file
                             (with-temp-buffer
                               (insert-file-contents file)
                               (json-parse-buffer :object-type 'alist
                                                  :false-object nil
                                                  :null-object nil)))))
              (when (and rec
                         (eq (alist-get 'isStarred rec) t)
                         (not (eq (alist-get 'isArchived rec) t))
                         (alist-get 'cliSessionId rec))
                (push (cons (alist-get 'cliSessionId rec) (alist-get 'title rec))
                      ids))))
          (nreverse ids))
      (error 'error))))

(defun aero/claude--merge-desktop-pins (pins imported desktop)
  "Return (NEW-PINS . NEW-IMPORTED) after syncing Desktop pins.
PINS are the current Emacs pins, IMPORTED the Desktop set at the last sync and
DESKTOP the Desktop set now. All of DESKTOP ends up pinned; Emacs-only pins
survive."
  (let ((dropped (cl-set-difference imported desktop :test #'equal)))
    (cons (cl-union (cl-set-difference pins dropped :test #'equal) desktop
                    :test #'equal)
          (copy-sequence desktop))))

;;;###autoload
(defun aero/claude-sync-desktop-pins ()
  "Import Claude Code Desktop pins into the Emacs pins, one way."
  (interactive)
  (let ((pairs (aero/claude--desktop-pins)))
    (unless (eq pairs 'error)
      (let* ((desktop (mapcar #'car pairs))
             (state (aero/claude--state))
             (merged (aero/claude--merge-desktop-pins
                      (plist-get state :pins) (plist-get state :imported)
                      desktop))
             (titles (plist-get state :titles))
             (new-titles (cl-remove-if (lambda (p) (or (null (cdr p)) (assoc (car p) titles)))
                                       pairs)))
        (unless (and (null new-titles)
                     (null (cl-set-exclusive-or (car merged) (plist-get state :pins)
                                                :test #'equal))
                     (null (cl-set-exclusive-or (cdr merged) (plist-get state :imported)
                                                :test #'equal)))
          (setq aero/claude--state
                (plist-put (plist-put (plist-put state :pins (car merged))
                                      :imported (cdr merged))
                           :titles (append titles new-titles)))
          (aero/claude--state-save)
          (force-mode-line-update t))))))

(unless aero/claude--desktop-sync-timer
  (setq aero/claude--desktop-sync-timer
        (run-with-idle-timer aero/claude-desktop-sync-interval t
                             #'aero/claude-sync-desktop-pins)))

(defun aero/claude--forked-p (id)
  "Return non-nil if session ID is a fork."
  (member id (plist-get (aero/claude--state) :forks)))

(defun aero/claude--mark-fork (id)
  "Tag session ID as a fork."
  (let ((state (aero/claude--state)))
    (unless (member id (plist-get state :forks))
      (plist-put state :forks (cons id (plist-get state :forks)))
      (aero/claude--state-save))))

(defun aero/claude--stored-title (id)
  "Return the title stored for session ID, or nil."
  (cdr (assoc id (plist-get (aero/claude--state) :titles))))

(defconst aero/claude--title-ranks
  '((explicit . 3) (auto . 2) (prompt . 1))
  "Rank of each title source; a lower source never replaces a higher one.
`explicit' is a /rename, a Desktop rename or an MCP call, where the latest
wins. `auto' is the ai-title Claude Code writes itself. `prompt' is the
provisional title cut from the first prompt.")

(defun aero/claude--stored-rank (id)
  "Return the source rank stored for session ID; legacy entries rank explicit."
  (or (cdr (assoc id (plist-get (aero/claude--state) :ranks)))
      (alist-get 'explicit aero/claude--title-ranks)))

(defun aero/claude--store-title (id title &optional rank)
  "Store TITLE for session ID, with the source RANK (default explicit)."
  (let ((state (aero/claude--state))
        (rank (or rank (alist-get 'explicit aero/claude--title-ranks))))
    (plist-put state :titles
               (cons (cons id title)
                     (assoc-delete-all id (plist-get state :titles) #'equal)))
    (plist-put state :ranks
               (cons (cons id rank)
                     (assoc-delete-all id (plist-get state :ranks) #'equal)))
    (aero/claude--state-save)))

;;; Buffer naming and titles

(defun aero/claude--project-name (root)
  "Return a short project name for ROOT."
  (file-name-nondirectory (directory-file-name root)))

(defun aero/claude--buffer-name (root title &optional id)
  "Return the buffer name for a session in ROOT with TITLE (may be nil).
Untitled sessions get a placeholder carrying the start of ID, so no two
buffers compete for one name and ghostel and `rename-buffer' never stack
`<N>' suffixes."
  (let ((project (aero/claude--project-name root)))
    (cond (title (format "*claude[%s]: %s*" project title))
          (id (format "*claude[%s]: new %s*" project (substring id 0 (min 4 (length id)))))
          (t (format "*claude[%s]*" project)))))

(defun aero/claude--apply-title (title source)
  "Give the current Claude buffer TITLE from SOURCE, if SOURCE ranks high enough.
SOURCE is a key of `aero/claude--title-ranks'. A source ranking below the
current title's never replaces it. Return non-nil if the title changed."
  (let ((rank (alist-get source aero/claude--title-ranks)))
    (when (and title (not (string-empty-p title))
               (>= rank aero/claude--title-rank)
               (not (equal title aero/claude--title)))
      (setq aero/claude--title title
            aero/claude--title-rank rank)
      (aero/claude--store-title aero/claude--id title rank)
      (rename-buffer (aero/claude--buffer-name aero/claude--root title) t)
      t)))

;;;###autoload
(defun aero/claude-set-title (id title)
  "Title the session of ID as TITLE. Called by the MCP helper through emacsclient.
ID is the launch id from `CLAUDE_EMACS_ID', so after /clear the title is
stored under the buffer's current session id, not the stale launch id."
  (if-let* ((buf (aero/claude--buffer-for id)))
      (with-current-buffer buf (aero/claude--apply-title title 'explicit))
    (aero/claude--store-title id title))
  (aero/claude-list-nudge)
  title)

;;;###autoload
(defun aero/claude-prompt-title (launch-id prompt)
  "Give the untitled session launched as LAUNCH-ID a title cut from PROMPT.
Called by the UserPromptSubmit hook so a session has a name from its first
prompt on; the ai-title or an MCP call replaces it later. Slash commands are
not names."
  (when-let* ((buf (aero/claude--buffer-for launch-id))
              (text (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " prompt))))
    (with-current-buffer buf
      (when (and (null aero/claude--title)
                 (not (string-empty-p text))
                 (not (string-prefix-p "/" text)))
        (aero/claude--apply-title (aero/claude--truncate text 50) 'prompt)
        (aero/claude-list-nudge)))
    nil))

;;; Rebinding after /clear

;; /clear ends the session and starts a new one with a new id and a new
;; transcript, inside the same `claude' process. nothing in the buffer changes,
;; so without help the buffer stays tied to the pre-clear transcript: the
;; picker would resume the wrong conversation, the busy check would read a
;; frozen file (and the idle sleeper could kill a working session), and the
;; title would be stale.
;;
;; the fix is a SessionStart hook, scoped to Emacs sessions through the
;; --settings flag in `aero/claude--command' and matching only source "clear".
;; claude runs `aero-claude-mcp.py rebind', which reads the new session_id from
;; the hook's stdin and calls `aero/claude-rebind' over emacsclient. the helper
;; knows the buffer through CLAUDE_EMACS_ID, which hooks inherit. verified
;; 2026-12-14: an inline --settings SessionStart hook fires on /clear with
;; source "clear" and the new session_id.
;;
;; pins are keyed by session id and stay on the old session: to the user /clear
;; means starting a fresh session, and the old one remains pinned and resumable
;; from the picker in a new buffer.

;;;###autoload
(defun aero/claude-rebind (launch-id new-id)
  "Point the buffer launched as LAUNCH-ID at session NEW-ID after /clear.
Resets everything derived from the old session: transcript, title, busy and
finished-turn tracking. A pin belongs to the session, not the buffer, so it
stays on the old session and the new one starts unpinned. Return the naming
prompt as a string when the session was launched without one, so the hook
can give it to Claude as context, else nil."
  (when-let* ((buf (aero/claude--buffer-for launch-id)))
    (with-current-buffer buf
      (unless (equal new-id aero/claude--id)
        (setq aero/claude--id new-id
              aero/claude--file nil
              aero/claude--title nil
              aero/claude--title-rank 0
              aero/claude--custom-seen nil
              aero/claude--was-busy nil
              aero/claude--finished-at nil
              aero/claude--started (float-time))
        (rename-buffer (aero/claude--buffer-name aero/claude--root nil aero/claude--launch-id) t)
        (run-with-idle-timer 0 nil #'aero/claude-list-nudge))
      (unless aero/claude--named-at-launch
        aero/claude--naming-prompt))))

;;; Launching

(defun aero/claude--uuid ()
  "Return a random version 4 uuid string."
  (format "%04x%04x-%04x-4%03x-%04x-%04x%04x%04x"
          (random 65536) (random 65536) (random 65536) (random 4096)
          (logior #x8000 (logand (random 65536) #x3fff))
          (random 65536) (random 65536) (random 65536)))

(defun aero/claude--support-files (fork)
  "Write the MCP config and naming prompt; return (MCP-CONFIG . PROMPT-FILE).
FORK non-nil selects the prompt for a forked session."
  (let ((mcp (expand-file-name "claude-mcp.json" aero-cache-dir))
        (prompt (expand-file-name (if fork "claude-fork-naming-prompt.txt"
                                    "claude-naming-prompt.txt")
                                  aero-cache-dir)))
    (with-temp-file mcp
      (insert (json-serialize
               `(:mcpServers
                 (:aero (:command "python3"
                         :args ,(vector (expand-file-name "aero-claude-mcp.py"
                                                          aero/claude--dir))
                         :alwaysLoad t
                         :env (:CLAUDE_EMACS_ID "${CLAUDE_EMACS_ID}"))))))
      (insert "\n"))
    (with-temp-file prompt
      (insert (if fork aero/claude--fork-naming-prompt aero/claude--naming-prompt)
              "\n"))
    (cons mcp prompt)))

(defun aero/claude--settings-json ()
  "Return the --settings JSON applied to Emacs sessions only."
  (json-serialize
   (let ((script (shell-quote-argument
                  (expand-file-name "aero-claude-mcp.py" aero/claude--dir))))
     `(:tui "default"
       :hooks (:SessionStart
               [(:matcher "clear"
                 :hooks [(:type "command" :command ,(format "python3 %s rebind" script))])]
               :UserPromptSubmit
               [(:hooks [(:type "command"
                          :command ,(format "python3 %s prompt" script))])])))))

(defun aero/claude--command (id resume fork name-p)
  "Return the argv for session ID.
RESUME is a session id to resume, FORK non-nil to fork it into ID, and
NAME-P non-nil to ask Claude to title the session."
  (let ((files (aero/claude--support-files fork)))
    (append (list "env" (concat "CLAUDE_EMACS_ID=" id)
                  "claude")
            (cond (fork (list "--resume" resume "--fork-session" "--session-id" id))
                  (resume (list "--resume" resume))
                  (t (list "--session-id" id)))
            ;; inline renderer keeps the transcript in the terminal buffer, so
            ;; evil can scroll and search it; fullscreen (alt screen) leaves only
            ;; the visible rows. Overrides user settings for Emacs sessions only.
            ;; the SessionStart hook rebinds the buffer when /clear starts a
            ;; new session; see "Rebinding after /clear".
            (list "--settings" (aero/claude--settings-json)
                  "--mcp-config" (car files)
                  "--allowedTools" "mcp__aero__set_session_title")
            (when name-p
              (append (list "--append-system-prompt-file" (cdr files))
                      ;; a resumed conversation replays the system prompt
                      ;; recorded at its first request, which lacks the
                      ;; naming prompt, unless the snapshot is turned off
                      (when resume (list "--system-prompt-snapshot" "off")))))))

(defun aero/claude--configure-buffer ()
  "Apply buffer-local tuning for Claude Code."
  (setq mode-name "Claude")
  (setq-local cursor-in-non-selected-windows nil)
  (hl-line-mode -1)
  (make-local-variable 'global-hl-line-mode)
  (setq global-hl-line-mode nil)
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (set-process-query-on-exit-flag proc t)))

(cl-defun aero/claude--start (&key root resume fork title)
  "Start a Claude Code session in a new ghostel buffer and return it.
ROOT is the directory to run in. RESUME is a session id to resume, FORK
non-nil to fork it into a new session instead of continuing it. TITLE is
the known title; without one Claude is asked to name the session."
  (let* ((root (file-name-as-directory (expand-file-name root)))
         (id (if (and resume (not fork)) resume (aero/claude--uuid)))
         (default-directory root)
         (ghostel-shell (aero/claude--command id resume fork (or fork (null title))))
         ;; a non-numeric prefix always creates a fresh buffer
         (ghostel-buffer-name (aero/claude--buffer-name root title id)))
    (when title (aero/claude--store-title id title (aero/claude--stored-rank id)))
    (when fork (aero/claude--mark-fork id))
    (ghostel '(4))
    (setq aero/claude--id id
          aero/claude--launch-id id
          aero/claude--named-at-launch (or fork (null title))
          aero/claude--root root
          aero/claude--title title
          aero/claude--title-rank (if title (aero/claude--stored-rank id) 0)
          aero/claude--started (float-time))
    (aero/claude--configure-buffer)
    (aero/claude--ensure-timer)
    (local-set-key (kbd "C-S-v") #'aero/claude-paste-image)
    (evil-local-set-key 'normal (kbd "G") #'aero/claude-jump-to-prompt)
    (run-with-idle-timer 0 nil #'aero/claude-list-nudge)
    (current-buffer)))

(defun aero/claude--default-root ()
  "Return the project root, or `default-directory' outside a project.
Falls back to the thornlog directory when the result is the home
directory or the filesystem root, as in a scratch buffer."
  (let ((root (if-let* ((proj (project-current)))
                  (project-root proj)
                default-directory)))
    (if (member (file-truename root)
                (list "/" (file-truename "~/")))
        (expand-file-name "~/Documents/thornlog/")
      root)))

;;;###autoload
(defun aero/claude ()
  "Launch a new Claude Code session in a ghostel buffer for the current project."
  (interactive)
  (aero/claude--start :root (aero/claude--default-root)))

;;;###autoload
(defun aero/claude-thornlog ()
  "Launch a new Claude Code session in thornlog, whatever the current directory."
  (interactive)
  (aero/claude--start :root (expand-file-name "~/Documents/thornlog/")))

;;; Navigation and clipboard

(defun aero/claude-jump-to-prompt ()
  "Jump to the end of the buffer and recenter so the last line is visible."
  (interactive)
  (goto-char (point-max))
  (recenter -1))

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

;;; Hard-wrapped URLs

;; the TUI wraps long text itself: it ends the row and starts the next one
;; indented by the two-column gutter. ghostel sees two ordinary rows, not a soft
;; wrap, so a long URL is split into two links and a copy carries the indent.
;; a URL row counts as wrapped when the URL starts the row (after only a
;; prompt or bullet marker) and runs to the right edge. a word-wrapped row can
;; also end near the edge, but then the URL would not start the row.

(defvar ghostel--term-cols)
(declare-function ghostel--linkify "ghostel-links")

(defconst aero/claude--blank "[:blank:]\u00a0"
  "Character-class body for the blanks the TUI emits, NBSP included.")

(defconst aero/claude--url-row-prefix-re
  (format "\\`[❯●⏺•*>·%s-]*\\'" aero/claude--blank)
  "Matches what may precede a URL that starts its row.")

(defun aero/claude--row-full-p (width &optional strict)
  "Non-nil when WIDTH columns of text reach the right edge of the terminal.
With STRICT, WIDTH must exceed the widest text a row holds, so a
word of that width could not have stayed on the row."
  (and ghostel--term-cols
       (if strict
           (> width (1- ghostel--term-cols))
         (>= width (- ghostel--term-cols 2)))))

(defun aero/claude--link-hard-wraps (bounds)
  "Make URLs hard-wrapped across rows one link, near BOUNDS.
Runs after `ghostel--detect-urls', which returns BOUNDS, and returns them."
  (when (and bounds ghostel--term-cols (aero/claude--buffer-p (current-buffer)))
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t)
          (blank-eol (format "[%s]*$" aero/claude--blank))
          (cont-re (format "[%s]\\{1,2\\}\\([^%s\n]+\\)"
                           aero/claude--blank aero/claude--blank)))
      (save-excursion
        (goto-char (car bounds))
        (forward-line -4)
        (while (re-search-forward
                (format "https?://[^%s\n]+" aero/claude--blank)
                (save-excursion (goto-char (cdr bounds)) (forward-line 4) (point))
                t)
          (let ((frags (list (cons (match-beginning 0) (match-end 0))))
                (uri (match-string-no-properties 0))
                (go (and (string-match-p
                          aero/claude--url-row-prefix-re
                          (buffer-substring-no-properties
                           (line-beginning-position) (match-beginning 0)))
                         t)))
            (while (and go (looking-at blank-eol)
                        (aero/claude--row-full-p
                         (string-width (buffer-substring-no-properties
                                        (line-beginning-position) (point)))))
              (forward-line 1)
              (if (looking-at cont-re)
                  (progn (push (cons (match-beginning 1) (match-end 1)) frags)
                         (setq uri (concat uri (match-string-no-properties 1)))
                         (goto-char (match-end 1)))
                (setq go nil)))
            (when (cdr frags)
              (when (string-match "[.,;:!?)>'\"]+\\'" uri)
                (let ((cut (min (- (length uri) (match-beginning 0))
                                (1- (- (cdar frags) (caar frags))))))
                  (setq uri (substring uri 0 (- (length uri) cut)))
                  (setf (cdar frags) (- (cdar frags) cut))))
              (ghostel--linkify (nreverse frags) uri uri))))))
    bounds))

(advice-add 'ghostel--detect-urls :filter-return #'aero/claude--link-hard-wraps)

(defun aero/claude--unwrap-copy (text)
  "Return TEXT, copied from a Claude buffer, without the TUI's hard wrapping.
Strips the gutter indent and joins a row to the indented row after it when
the break was forced: the next word could not have fit on the row. A URL
broken mid-word is joined without a space, other words with one."
  (let ((gutter (format "\\`[%s]\\{1,2\\}" aero/claude--blank))
        (trail (format "[%s]+" aero/claude--blank))
        (url-row (format "\\`[❯●⏺•*>·-]?[%s]*https?://[^%s]*\\'"
                         aero/claude--blank aero/claude--blank))
        (word (format "\\`[^%s]+" aero/claude--blank))
        out prev-w)
    (dolist (line (split-string text "\n"))
      (let* ((indented (string-match gutter line))
             (body (if indented (substring line (match-end 0)) line))
             (prev (car out))
             (next-w (and (string-match word body) (string-width (match-string 0 body)))))
        (if (and indented prev next-w prev-w
                 (not (string-empty-p prev))
                 (aero/claude--row-full-p (+ prev-w 1 next-w) 1))
            (setcar out (concat (string-trim-right prev trail)
                                (unless (and (string-match-p url-row (string-trim-right prev trail))
                                             (aero/claude--row-full-p prev-w))
                                  " ")
                                body))
          (push body out))
        (setq prev-w (string-width (string-trim-right line trail)))))
    (string-join (nreverse out) "\n")))

(defun aero/claude--clean-copy-advice (args)
  "Filter-args advice: unwrap ARGS' text when copying from a Claude buffer."
  (if (aero/claude--buffer-p (current-buffer))
      (list (aero/claude--unwrap-copy (car args)))
    args))

(advice-add 'ghostel--clean-copy-text :filter-args #'aero/claude--clean-copy-advice)

;;; Quote reply

(defconst aero/claude--blank-re "[ \t\n ]+"
  "Whitespace in terminal text, which the TUI pads with non-breaking spaces.")

(defun aero/claude--clean-quote (text)
  "Return TEXT from a Claude buffer with the TUI decoration removed.
Strips the leading bullet, trailing whitespace, the common indent and
surrounding blank lines."
  (let* ((lines (mapcar (lambda (l)
                          (string-trim-right
                           (replace-regexp-in-string "\\`[⏺●][  ]" "  " l)
                           aero/claude--blank-re))
                        (split-string text "\n")))
         (indent (or (cl-loop for l in lines
                              unless (string-empty-p l)
                              minimize (- (length l)
                                          (length (string-trim-left l aero/claude--blank-re))))
                     0))
         (lines (mapcar (lambda (l) (if (string-empty-p l) l (substring l indent)))
                        lines)))
    (string-trim (string-join lines "\n") "\n+" "\n+")))

(defconst aero/claude--prompt-prefix-re "\\`\\(?:❯\\| \\{0,2\\}\\)"
  "Matches the TUI's decoration at the start of a prompt-box line.
The first line starts with the prompt marker, later lines with indent.")

(defun aero/claude--prompt-line-text (line)
  "Return LINE, a prompt-box row, without the TUI decoration."
  (string-trim (replace-regexp-in-string aero/claude--prompt-prefix-re "" line)
               aero/claude--blank-re aero/claude--blank-re))

(defun aero/claude--quote-newlines ()
  "Return how many newlines to send before a quote at the terminal cursor.
The quote's `>' must start a line, with a blank line above it unless it
is the first line of the prompt."
  (if-let* ((pos (ghostel-cursor-point)))
      (save-excursion
        (goto-char pos)
        (let ((line (buffer-substring-no-properties (line-beginning-position) pos)))
          (cond ((not (string-empty-p (aero/claude--prompt-line-text line))) 2)
                ((string-prefix-p "❯" line) 0)
                (t (forward-line -1)
                   (if (string-empty-p
                        (aero/claude--prompt-line-text
                         (buffer-substring-no-properties (line-beginning-position)
                                                         (line-end-position))))
                       0
                     1)))))
    0))

(defun aero/claude--send-newlines (n)
  "Insert N newlines into the prompt without submitting it."
  (dotimes (_ n)
    (ghostel-send-key "return" "shift")))

;;;###autoload
(defun aero/claude-quote-reply (beg end)
  "Paste the region BEG to END into the prompt as a blockquote.
The quote starts its own line with a blank line above (unless it opens
the prompt) and below. Leaves point in the prompt, ready to type."
  (interactive "r")
  (unless (aero/claude--buffer-p (current-buffer))
    (user-error "Not in a Claude buffer"))
  (let ((quote (aero/claude--clean-quote (buffer-substring-no-properties beg end)))
        (newlines (aero/claude--quote-newlines)))
    (when (string-empty-p quote)
      (user-error "Nothing to quote"))
    (deactivate-mark)
    (when (fboundp 'evil-insert-state) (evil-insert-state))
    ;; newlines go in as shift-return keystrokes rather than as part of the
    ;; paste, since the TUI folds a paste of 4 or more lines into a placeholder
    (aero/claude--send-newlines newlines)
    (ghostel-paste-string
     (mapconcat (lambda (l) (if (string-empty-p l) ">" (concat "> " l)))
                (split-string quote "\n") "\n"))
    (aero/claude--send-newlines 2)))

;;; Session discovery

(defvar aero/claude--meta-cache (make-hash-table :test 'equal)
  "Map from jsonl file to (MTIME . (ROOT . PROMPT)).")

(defun aero/claude--content-text (content)
  "Return the text of a message CONTENT (a string or a vector of parts)."
  (cond ((stringp content) content)
        ((vectorp content)
         (cl-loop for part across content
                  when (equal (alist-get 'type part) "text")
                  return (alist-get 'text part)))))

(defconst aero/claude--injected-prefixes
  '("<system-reminder" "<command-" "<local-command" "<scheduled-task" "<task-notification")
  "Tag prefixes marking a human-origin message as injected, not typed by me.
Sessions whose only such messages match are left out of the picker, which
keeps scheduled-task runs out. A paste (`<pasted_content') is not listed
because it is a real prompt.")

(defun aero/claude--read-first-prompt (file)
  "Return (ROOT . PROMPT) for the first human message in FILE, or nil."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file nil 0 262144))
    (goto-char (point-min))
    (let (result)
      (while (and (not result) (not (eobp)))
        (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
          (when (and (string-prefix-p "{" line)
                     (string-suffix-p "}" line)
                     (string-search "\"type\":\"user\"" line))
            (when-let* ((rec (ignore-errors (json-parse-string line :object-type 'alist)))
                        ((equal (alist-get 'type rec) "user"))
                        ((equal (alist-get 'kind (alist-get 'origin rec)) "human"))
                        (text (aero/claude--content-text
                               (alist-get 'content (alist-get 'message rec))))
                        ((not (cl-some (lambda (p) (string-prefix-p p (string-trim text)))
                                       aero/claude--injected-prefixes))))
              (setq result (cons (alist-get 'cwd rec)
                                 (string-trim (replace-regexp-in-string "[ \t\n]+" " " text)))))))
        (forward-line 1))
      result)))

(defun aero/claude--file-meta (file)
  "Return (MTIME ROOT PROMPT) for jsonl FILE, using a per-mtime cache, or nil."
  (let* ((mtime (float-time (file-attribute-modification-time (file-attributes file))))
         (hit (gethash file aero/claude--meta-cache)))
    (if (and hit (= (car hit) mtime))
        (when (cdr hit) (cons mtime (cdr hit)))
      (let ((info (aero/claude--read-first-prompt file)))
        (puthash file (cons mtime info) aero/claude--meta-cache)
        (when info (cons mtime info))))))

(defvar aero/claude--title-cache (make-hash-table :test 'equal)
  "Per transcript file: (MTIME SIZE . TITLES), TITLES a list of (ID KIND TITLE).
KIND is `custom' or `auto'. Lets a scan skip files unchanged since the last.")

(defconst aero/claude--title-regexp
  "\"(?:customTitle|aiTitle)\":\"(?:[^\"\\\\]|\\\\.)*\",\"sessionId\":\"[0-9a-f-]{36}\""
  "Pattern matching a title record, for ripgrep.")

(defun aero/claude--file-stamp (file)
  "Return (MTIME . SIZE) of FILE, or nil."
  (when-let* ((attrs (file-attributes file)))
    (cons (float-time (file-attribute-modification-time attrs))
          (file-attribute-size attrs))))

(defun aero/claude--scan-titles (files)
  "Scan FILES with ripgrep and store their title records in the cache.
Does nothing for an empty FILES: rg with no paths searches the whole cwd."
  (when files
   (let ((per-file (make-hash-table :test 'equal)))
    (dolist (f files) (puthash f nil per-file))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8)
            (default-directory aero/claude--projects-dir))
        (apply #'call-process "rg" nil t nil "--no-line-number" "-o" "--with-filename"
               aero/claude--title-regexp "--" files))
      (goto-char (point-min))
      (while (re-search-forward
              "^\\(.+?\\):\\(\"\\(?:customTitle\\|aiTitle\\)\":.*\\)$" nil t)
        (let ((file (match-string 1)) (json (match-string 2)))
          (when-let* ((rec (ignore-errors
                             (json-parse-string (concat "{" json "}") :object-type 'alist)))
                      (id (alist-get 'sessionId rec)))
            (push (if-let* ((title (alist-get 'customTitle rec)))
                      (list id 'custom title)
                    (list id 'auto (alist-get 'aiTitle rec)))
                  (gethash file per-file))))))
    (maphash (lambda (file titles)
               (when-let* ((stamp (aero/claude--file-stamp file)))
                 (puthash file (cons (car stamp) (cons (cdr stamp) (nreverse titles)))
                          aero/claude--title-cache)))
             per-file))))

(defun aero/claude--transcript-title-tables (files)
  "Return (CUSTOM . AUTO), hashes from session id to a title in transcript FILES.
CUSTOM holds the latest custom-title (set by /rename or the desktop app), AUTO
the latest ai-title that Claude Code writes on its own. Only files changed
since the last call are scanned."
  (aero/claude--scan-titles
   (cl-remove-if (lambda (f)
                   (let ((hit (gethash f aero/claude--title-cache))
                         (stamp (aero/claude--file-stamp f)))
                     (or (null stamp)
                         (and hit (= (car hit) (car stamp)) (= (cadr hit) (cdr stamp))))))
                 files))
  (let ((custom (make-hash-table :test 'equal))
        (auto (make-hash-table :test 'equal)))
    (dolist (f files)
      (dolist (rec (cddr (gethash f aero/claude--title-cache)))
        (pcase-let ((`(,id ,kind ,title) rec))
          (puthash id title (if (eq kind 'custom) custom auto)))))
    (cons custom auto)))

(defun aero/claude--transcript-titles (files)
  "Return a hash from session id to a title found in transcript FILES.
A custom-title wins over an ai-title; see `aero/claude--transcript-title-tables'."
  (pcase-let ((`(,custom . ,auto) (aero/claude--transcript-title-tables files)))
    (maphash (lambda (id title) (unless (gethash id custom) (puthash id title custom)))
             auto)
    custom))

(defun aero/claude--title-files (history)
  "Return the transcripts to read titles from: HISTORY plus live and pinned ones.
Only ids missing from HISTORY cost a directory glob."
  (let ((files (copy-sequence history))
        (known (make-hash-table :test 'equal)))
    (dolist (f history) (puthash (file-name-base f) t known))
    (dolist (id (append (mapcar (lambda (b) (buffer-local-value 'aero/claude--id b))
                                (aero/claude--buffers))
                        (plist-get (aero/claude--state) :pins)))
      (unless (gethash id known)
        (puthash id t known)
        (when-let* ((f (aero/claude--jsonl id)))
          (push f files))))
    files))

;;; Busy detection

(defconst aero/claude--busy-window 900
  "Seconds of transcript silence after which a session counts as idle.")

(defun aero/claude--record-state (rec)
  "Return `busy' or `idle' for the user or assistant transcript record REC."
  (let ((msg (alist-get 'message rec)))
    (if (equal (alist-get 'type rec) "assistant")
        (if (member (alist-get 'stop_reason msg)
                    '("end_turn" "stop_sequence" "max_tokens" "refusal"))
            'idle
          'busy)
      (let ((text (aero/claude--content-text (alist-get 'content msg))))
        (if (and text (string-prefix-p "[Request interrupted" text)) 'idle 'busy)))))

(defun aero/claude--busy-p (file)
  "Return non-nil if transcript FILE shows a turn still in progress.
Reads the last main-chain user or assistant record. A transcript that
has been silent for `aero/claude--busy-window' seconds counts as idle."
  (when-let* ((attrs (file-attributes file))
              ((< (- (float-time) (float-time (file-attribute-modification-time attrs)))
                  aero/claude--busy-window)))
    (with-temp-buffer
      (let ((size (file-attribute-size attrs))
            (coding-system-for-read 'utf-8))
        (insert-file-contents file nil (max 0 (- size 262144)) size))
      (goto-char (point-max))
      (let (state)
        (while (and (null state) (not (bobp)))
          (forward-line -1)
          (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
            (when (or (string-search "\"type\":\"assistant\"" line)
                      (string-search "\"type\":\"user\"" line))
              (when-let* ((rec (ignore-errors (json-parse-string line :object-type 'alist)))
                          ((member (alist-get 'type rec) '("user" "assistant")))
                          ((not (eq (alist-get 'isSidechain rec) t))))
                (setq state (aero/claude--record-state rec))))))
        (eq state 'busy)))))

(defun aero/claude--jsonl (id)
  "Return the transcript file for session ID, or nil."
  (car (file-expand-wildcards
        (expand-file-name (concat "*/" id ".jsonl") aero/claude--projects-dir))))

(defun aero/claude--history-files ()
  "Return transcript files, newest first, up to the history limit."
  (let* ((files (file-expand-wildcards
                 (expand-file-name "*/*.jsonl" aero/claude--projects-dir)))
         (stamped (mapcar (lambda (f)
                            (cons (float-time (file-attribute-modification-time
                                               (file-attributes f)))
                                  f))
                          files)))
    (mapcar #'cdr
            (seq-take (sort stamped (lambda (a b) (> (car a) (car b))))
                      aero/claude--history-limit))))

(defun aero/claude--truncate (s n)
  "Return S cut to N characters with an ellipsis."
  (if (> (length s) n) (concat (substring s 0 (1- n)) "…") s))

(defun aero/claude--pinned-fallback-meta (file)
  "Return (MTIME ROOT . PROMPT) for pinned transcript FILE with no typed prompt.
The first-prompt scan misses sessions that open with a screenshot or a slash
command, so take the cwd from the first record that has one."
  (let ((root (with-temp-buffer
                (let ((coding-system-for-read 'utf-8))
                  (insert-file-contents file nil 0 65536))
                (goto-char (point-min))
                (and (re-search-forward "\"cwd\":\"\\([^\"]+\\)\"" nil t)
                     (match-string 1)))))
    (cons (float-time (file-attribute-modification-time (file-attributes file)))
          (cons root "untitled"))))

(defvar aero/claude--reply-cache (make-hash-table :test 'equal)
  "Map from jsonl file to (STAMP . TIME) of its last assistant record.
STAMP is (MTIME . SIZE), so an unchanged file is never re-read.")

(defun aero/claude--last-reply-time (file)
  "Return the time of the last Claude reply in jsonl FILE, or nil.
Reads from the end in growing chunks, up to 4 MiB, for the last assistant
record and its timestamp."
  (let ((size (file-attribute-size (file-attributes file)))
        (chunk 65536)
        result done)
    (while (not done)
      (let ((beg (max 0 (- size chunk))))
        (with-temp-buffer
          (let ((coding-system-for-read 'utf-8))
            (insert-file-contents file nil beg size))
          (goto-char (point-max))
          (when (re-search-backward "\"type\":\"assistant\"" nil t)
            (let ((eol (line-end-position)))
              (goto-char (line-beginning-position))
              (when (re-search-forward
                     "\"timestamp\":\"\\([^\"]+\\)\"" eol t)
                (setq result (ignore-errors
                               (float-time (date-to-time (match-string 1))))))))
          (setq done (or result (= beg 0) (>= chunk (* 4 1024 1024))))
          (setq chunk (* chunk 4)))))
    result))

(defun aero/claude--reply-time (file)
  "Return when Claude last replied in FILE, falling back to its mtime.
The file's own mtime moves on resume and on bookkeeping records, so it
misreports activity."
  (let* ((attrs (file-attributes file))
         (mtime (float-time (file-attribute-modification-time attrs)))
         (stamp (cons mtime (file-attribute-size attrs)))
         (hit (gethash file aero/claude--reply-cache)))
    (if (and hit (equal (car hit) stamp))
        (or (cdr hit) mtime)
      (let ((time (aero/claude--last-reply-time file)))
        (puthash file (cons stamp time) aero/claude--reply-cache)
        (or time mtime)))))

(defun aero/claude--session-from-file (file customs)
  "Return a session plist for transcript FILE, or nil. CUSTOMS maps id to title."
  (when-let* ((id (file-name-base file))
              (meta (or (aero/claude--file-meta file)
                        (and (aero/claude--pinned-p id)
                             (aero/claude--pinned-fallback-meta file)))))
    (list :id id
          :busy (aero/claude--busy-p file)
          :mtime (aero/claude--reply-time file)
          :root (or (cadr meta) default-directory)
          :title (or (aero/claude--stored-title id)
                     (gethash id customs)
                     (aero/claude--truncate (cddr meta) 70)))))

(defun aero/claude--sessions ()
  "Return all known sessions, ordered pinned, live, then history.
Each is a plist with :id :title :root :mtime :pinned and :buffer."
  (aero/claude--ensure-timer)
  (let* ((hist-files (aero/claude--history-files))
         (customs (aero/claude--transcript-titles (aero/claude--title-files hist-files)))
         (seen (make-hash-table :test 'equal))
         live history)
    (dolist (buf (aero/claude--buffers))
      (with-local-quit
        (let* ((id (buffer-local-value 'aero/claude--id buf))
               (file (aero/claude--jsonl id))
               (title (or (buffer-local-value 'aero/claude--title buf)
                          (aero/claude--stored-title id)
                          (gethash id customs))))
          (puthash id t seen)
          (push (list :id id :buffer buf
                      :unseen (aero/claude--unseen-p buf)
                      :busy (and file (aero/claude--busy-p file))
                      :title (or title "new session")
                      :root (buffer-local-value 'aero/claude--root buf)
                      :mtime (if file
                                 (aero/claude--reply-time file)
                               (float-time)))
                live))))
    (dolist (file hist-files)
      (let ((id (file-name-base file)))
        (unless (gethash id seen)
          (puthash id t seen)
          (when-let* ((sess (aero/claude--session-from-file file customs)))
            (push sess history)))))
    ;; pinned sessions older than the history window
    (dolist (id (plist-get (aero/claude--state) :pins))
      (unless (gethash id seen)
        (when-let* ((file (aero/claude--jsonl id))
                    (sess (aero/claude--session-from-file file customs)))
          (push sess history))))
    (let* ((all (append live history))
           (by-time (lambda (a b) (> (plist-get a :mtime) (plist-get b :mtime))))
           (pinned (sort (cl-remove-if-not
                          (lambda (s) (aero/claude--pinned-p (plist-get s :id))) all)
                         by-time))
           (rest (cl-remove-if (lambda (s) (aero/claude--pinned-p (plist-get s :id))) all)))
      (dolist (s all)
        (plist-put s :pinned (and (aero/claude--pinned-p (plist-get s :id)) t))
        (plist-put s :forked (and (aero/claude--forked-p (plist-get s :id)) t)))
      (append pinned
              (sort (cl-remove-if-not (lambda (s) (plist-get s :buffer)) rest) by-time)
              (sort (cl-remove-if (lambda (s) (plist-get s :buffer)) rest) by-time)))))

;;; Artifacts

(defun aero/claude--artifact-urls (id)
  "Return the claude.ai artifact URLs mentioned in session ID, newest first."
  (when-let* ((file (aero/claude--jsonl id)))
    (with-temp-buffer
      (call-process "rg" nil t nil "--no-filename" "--no-line-number" "-o"
                    "https://claude\\.ai/artifact/[A-Za-z0-9_./-]*[A-Za-z0-9_]" file)
      (nreverse (delete-dups (split-string (buffer-string) "\n" t))))))

(defun aero/claude--open-artifacts (id)
  "Open an artifact of session ID in the browser, asking when there are several."
  (let ((urls (aero/claude--artifact-urls id)))
    (pcase (length urls)
      (0 (user-error "No artifacts in this session"))
      (1 (browse-url (car urls)))
      (_ (browse-url (completing-read "Artifact: " urls nil t))))))

;;;###autoload
(defun aero/claude-artifacts ()
  "Open an artifact made in this Claude buffer's session in the browser."
  (interactive)
  (unless (aero/claude--buffer-p (current-buffer))
    (user-error "Not in a Claude buffer"))
  (aero/claude--open-artifacts aero/claude--id))

;;; Fork and pin

(defun aero/claude--fork (sess)
  "Fork session plist SESS into a new buffer."
  (aero/claude--start :root (plist-get sess :root)
                      :resume (plist-get sess :id)
                      :fork t
                      :title (format "%s (fork)" (plist-get sess :title))))

;;;###autoload
(defun aero/claude-fork ()
  "Fork this Claude buffer's session into a new buffer."
  (interactive)
  (unless (aero/claude--buffer-p (current-buffer))
    (user-error "Not in a Claude buffer"))
  (aero/claude--fork (list :id aero/claude--id
                           :root aero/claude--root
                           :title (or aero/claude--title "untitled"))))

;;;###autoload
(defun aero/claude-toggle-pin ()
  "Pin or unpin this Claude buffer's session."
  (interactive)
  (unless (aero/claude--buffer-p (current-buffer))
    (user-error "Not in a Claude buffer"))
  (message "%s %s" (if (aero/claude--toggle-pin aero/claude--id) "Pinned" "Unpinned")
           (or aero/claude--title (buffer-name))))

;;; Sleep

;; a sleeping session is just a killed buffer: its transcript persists, so the
;; picker lists it under History and picking it resumes it. a session is only
;; ever put to sleep automatically when it is out of every window, not working
;; and has an empty prompt, so nothing visible or unsent is lost.

(defvar aero/claude--timer nil "Timer running `aero/claude--tick'.")

(defun aero/claude--buffer-file (buf)
  "Return the transcript file of BUF, caching it once the file exists."
  (or (buffer-local-value 'aero/claude--file buf)
      (with-current-buffer buf
        (setq aero/claude--file (aero/claude--jsonl aero/claude--id)))))

(defun aero/claude--buffer-busy-p (buf)
  "Return non-nil if the session in BUF is mid-turn."
  (when-let* ((file (aero/claude--buffer-file buf)))
    (aero/claude--busy-p file)))

(defun aero/claude--last-active (buf)
  "Return the float time BUF was last touched.
The latest of its transcript write, its last display in a window and its start."
  (let* ((file (aero/claude--buffer-file buf))
         (attrs (and file (file-attributes file))))
    (max (if attrs (float-time (file-attribute-modification-time attrs)) 0)
         (if-let* ((shown (buffer-local-value 'buffer-display-time buf)))
             (float-time shown)
           0)
         (or (buffer-local-value 'aero/claude--started buf) 0))))

(defun aero/claude--unseen-p (buf)
  "Return non-nil if BUF finished a turn since it was last displayed."
  (when-let* ((done (buffer-local-value 'aero/claude--finished-at buf)))
    (let ((shown (buffer-local-value 'buffer-display-time buf)))
      (or (null shown) (< (float-time shown) done)))))

(defun aero/claude--prompt-empty-p (buf)
  "Return non-nil if the prompt box of BUF holds no typed text.
Looks at the text before the terminal cursor, so placeholder suggestions
after the cursor do not count. A cursor outside the prompt box counts as
not empty."
  (with-current-buffer buf
    (when-let* ((pos (ghostel-cursor-point)))
      (save-excursion
        (goto-char pos)
        (let ((line (buffer-substring-no-properties (line-beginning-position) pos)))
          (and (string-prefix-p "❯" line)
               (string-empty-p (aero/claude--prompt-line-text line))))))))

(defun aero/claude--sleepable-p (buf)
  "Return non-nil if BUF may be put to sleep automatically."
  (and (buffer-live-p buf)
       (not (get-buffer-window buf t))
       (not (aero/claude--buffer-busy-p buf))
       (aero/claude--prompt-empty-p buf)))

(defun aero/claude--sleep (buf)
  "Kill BUF without asking, leaving its session resumable."
  (let ((kill-buffer-query-functions nil))
    (kill-buffer buf))
  (run-with-idle-timer 0 nil #'aero/claude-list-nudge))

(defun aero/claude--sleep-pass ()
  "Sleep stale sessions, then the least recently used while over the cap."
  (let ((now (float-time)))
    (dolist (buf (aero/claude--buffers))
      (when (and (> (- now (aero/claude--last-active buf)) aero/claude-sleep-idle-seconds)
                 (aero/claude--sleepable-p buf))
        (aero/claude--sleep buf))))
  (let* ((bufs (aero/claude--buffers))
         (over (- (length bufs) aero/claude-live-cap)))
    (when (> over 0)
      (dolist (buf (sort (copy-sequence bufs)
                         (lambda (a b) (< (aero/claude--last-active a)
                                          (aero/claude--last-active b)))))
        (when (and (> over 0) (aero/claude--sleepable-p buf))
          (aero/claude--sleep buf)
          (cl-decf over))))))

(defun aero/claude--track-turns ()
  "Record which sessions just finished a turn while out of sight."
  (dolist (buf (aero/claude--buffers))
    (let ((busy (aero/claude--buffer-busy-p buf)))
      (with-current-buffer buf
        (when (and aero/claude--was-busy (not busy)
                   (not (get-buffer-window buf t)))
          (setq aero/claude--finished-at (float-time)))
        (setq aero/claude--was-busy busy)))))

(defun aero/claude--adopt-titles ()
  "Apply stored or transcript titles to live buffers, so none stays unnamed.
A /rename writes a custom title to the transcript without telling Emacs, so
every buffer's transcript is checked. A custom title that differs from the
last one seen wins, so an MCP title set afterwards still holds until the next
/rename. Otherwise an untitled buffer takes its stored title, then the ai-title
Claude Code writes itself, which also refreshes a title that came from an
ai-title or the first prompt but never replaces an explicit one. One buffer
failing never stops the rest."
  (pcase-let ((`(,customs . ,autos)
               (aero/claude--transcript-title-tables
                (delq nil (mapcar (lambda (b)
                                    (aero/claude--jsonl
                                     (buffer-local-value 'aero/claude--id b)))
                                  (aero/claude--buffers))))))
    (dolist (buf (aero/claude--buffers))
      (condition-case err
          (with-current-buffer buf
            (let* ((custom (gethash aero/claude--id customs))
                   (renamed (and custom (not (equal custom aero/claude--custom-seen)))))
              ;; a buffer titled before ranks existed has none yet
              (when (and aero/claude--title (zerop aero/claude--title-rank))
                (setq aero/claude--title-rank (aero/claude--stored-rank aero/claude--id)))
              (setq aero/claude--custom-seen custom)
              (cond (renamed (aero/claude--apply-title custom 'explicit))
                    ((and (null aero/claude--title)
                          (aero/claude--stored-title aero/claude--id))
                     (let ((rank (aero/claude--stored-rank aero/claude--id)))
                       (setq aero/claude--title (aero/claude--stored-title aero/claude--id)
                             aero/claude--title-rank rank)
                       (rename-buffer (aero/claude--buffer-name
                                       aero/claude--root aero/claude--title)
                                      t)))
                    (t (aero/claude--apply-title
                        (gethash aero/claude--id autos) 'auto)))))
        (error (message "aero-claude title for %s: %S" (buffer-name buf) err))))))

(defun aero/claude--tick ()
  "Track turns and sleep sessions that qualify.
A quit (C-g) during a run is swallowed: left to escape, it would leave the
repeating timer marked triggered and never rescheduled."
  (condition-case nil
      (with-demoted-errors "aero-claude tick: %S"
        (aero/claude--adopt-titles)
        (aero/claude--track-turns)
        (aero/claude--sleep-pass))
    (quit nil)))

(defun aero/claude--timer-stuck-p ()
  "Return non-nil if the tick timer was triggered long ago and never rescheduled."
  (and (timerp aero/claude--timer)
       (timer--triggered aero/claude--timer)
       (> (- (float-time) (float-time (timer--time aero/claude--timer))) 60)))

(defun aero/claude--ensure-timer ()
  "Start the periodic tick if not running, and replace one that got stuck."
  (when (aero/claude--timer-stuck-p)
    (cancel-timer aero/claude--timer)
    (setq aero/claude--timer nil))
  (unless (timerp aero/claude--timer)
    (setq aero/claude--timer (run-with-timer 15 15 #'aero/claude--tick))))

;;;###autoload
(defun aero/claude-sleep ()
  "Put this Claude session to sleep: kill its buffer, keep it resumable."
  (interactive)
  (unless (aero/claude--buffer-p (current-buffer))
    (user-error "Not in a Claude buffer"))
  (let ((title (or aero/claude--title (buffer-name))))
    (aero/claude--sleep (current-buffer))
    (message "Slept %s" title)))

;;;###autoload
(defun aero/claude-sleep-idle ()
  "Put every idle session to sleep, whatever its age.
Skips sessions that are visible, working or have text typed in the prompt."
  (interactive)
  (let ((slept 0) (kept 0))
    (dolist (buf (aero/claude--buffers))
      (if (aero/claude--sleepable-p buf)
          (progn (aero/claude--sleep buf) (cl-incf slept))
        (cl-incf kept)))
    (message "Slept %d Claude session%s, kept %d" slept (if (= slept 1) "" "s") kept)))

;;; Session picker

(defvar aero/claude--picker-action nil
  "Action requested from inside the picker: pin, fork or artifacts.")
(defvar aero/claude--picker-input nil "Minibuffer input when an action was requested.")
(defvar aero/claude--picker-narrow nil "Narrowing key when an action was requested.")

(defun aero/claude--picker-request (action)
  "Exit the picker, asking it to perform ACTION on the current candidate."
  (setq aero/claude--picker-action action
        aero/claude--picker-input (minibuffer-contents)
        aero/claude--picker-narrow consult--narrow)
  (exit-minibuffer))

(defun aero/claude-picker-pin ()
  "Toggle the pin on the candidate under point."
  (interactive)
  (aero/claude--picker-request 'pin))

(defun aero/claude-picker-fork ()
  "Fork the candidate under point."
  (interactive)
  (aero/claude--picker-request 'fork))

(defun aero/claude-picker-artifacts ()
  "Open an artifact of the candidate under point in the browser."
  (interactive)
  (aero/claude--picker-request 'artifacts))

(defvar aero/claude-picker-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c p") #'aero/claude-picker-pin)
    (define-key map (kbd "C-c f") #'aero/claude-picker-fork)
    (define-key map (kbd "C-c a") #'aero/claude-picker-artifacts)
    map)
  "Extra keys in the Claude session picker.")

(defun aero/claude--candidate (sess)
  "Return the completion candidate string for session plist SESS."
  (propertize
   (concat (plist-get sess :title)
           (propertize (concat " " (substring (plist-get sess :id) 0 8)) 'invisible t))
   'aero-claude-sess sess))

(defun aero/claude--age (time)
  "Return a short age string for TIME, a float timestamp."
  (let ((s (- (float-time) time)))
    (cond ((< s 3600) (format "%dm" (max 1 (floor s 60))))
          ((< s 86400) (format "%dh" (floor s 3600)))
          (t (format "%dd" (floor s 86400))))))

(defun aero/claude--annotate (cand)
  "Return the annotation for candidate CAND."
  ;; only glyphs the default font covers: fallback fonts have taller line boxes
  (let* ((s (get-text-property 0 'aero-claude-sess cand))
         (str (format "  %s  %s%s%s%s%s"
                      (aero/claude--project-name (plist-get s :root))
                      (aero/claude--age (plist-get s :mtime))
                      (if (plist-get s :forked) "  fork" "")
                      (if (plist-get s :buffer) "  •" "")
                      (if (plist-get s :busy)
                          (concat "  " (propertize "working" 'face 'warning))
                        "")
                      (if (plist-get s :unseen)
                          (concat "  " (propertize "done" 'face 'success))
                        ""))))
    (add-face-text-property 0 (length str) 'completions-annotations t str)
    str))

(defun aero/claude--group (cand transform)
  "Return the group title of CAND, or CAND itself when TRANSFORM is non-nil."
  (if transform
      cand
    (let ((s (get-text-property 0 'aero-claude-sess cand)))
      (cond ((plist-get s :pinned) "Pinned")
            ((plist-get s :buffer) "Live")
            (t "History")))))

(defun aero/claude--narrow-p (cand)
  "Return non-nil if CAND passes the current narrowing key."
  (let ((s (get-text-property 0 'aero-claude-sess cand)))
    (pcase consult--narrow
      (?p (plist-get s :pinned))
      (?f (plist-get s :forked))
      (?l (plist-get s :buffer))
      (?h (not (plist-get s :buffer)))
      (_ t))))

(defun aero/claude--other-window ()
  "Return a window other than the selected one, splitting when none exists."
  (let ((cur (selected-window)))
    (or (cl-find-if (lambda (w) (and (not (eq w cur))
                                     (not (window-dedicated-p w))
                                     (not (window-minibuffer-p w))))
                    (window-list))
        (split-window-right))))

(defun aero/claude--open (sess &optional other-window)
  "Switch to the live buffer of SESS, or resume it in a new buffer.
With OTHER-WINDOW non-nil, show it in another window."
  (when other-window
    (select-window (aero/claude--other-window)))
  (if-let* ((buf (plist-get sess :buffer)))
      (switch-to-buffer buf)
    (aero/claude--start :root (plist-get sess :root)
                        :resume (plist-get sess :id)
                        :title (let ((title (plist-get sess :title)))
                                 (and (not (equal title "new session")) title)))))

;;;###autoload
(defun aero/claude-sessions (&optional initial narrow)
  "Pick a Claude session: pinned first, then live, then resumable history.
Narrow with p (pinned), f (forks), l (live) or h (history). Inside the picker,
C-c p toggles the pin, C-c f forks and C-c a opens an artifact in the
browser. INITIAL and NARROW restore input and narrowing after an action."
  (interactive)
  (require 'consult)
  (let* ((cands (mapcar #'aero/claude--candidate (aero/claude--sessions)))
         (aero/claude--picker-action nil)
         (cand (consult--read
                cands
                :prompt "Claude session: "
                :category 'aero-claude-session
                :require-match t
                :sort nil
                :initial initial
                :initial-narrow narrow
                :annotate #'aero/claude--annotate
                :group #'aero/claude--group
                :keymap aero/claude-picker-map
                :narrow (list :predicate #'aero/claude--narrow-p
                              :keys '((?p . "Pinned") (?f . "Forks")
                                      (?l . "Live") (?h . "History")))
                :lookup (lambda (sel cands &rest _)
                          (and sel (cl-find sel cands :test #'string=)))))
         (sess (get-text-property 0 'aero-claude-sess cand)))
    (pcase aero/claude--picker-action
      ('pin (aero/claude--toggle-pin (plist-get sess :id))
            (aero/claude-sessions aero/claude--picker-input aero/claude--picker-narrow))
      ('fork (aero/claude--fork sess))
      ('artifacts (aero/claude--open-artifacts (plist-get sess :id)))
      (_ (aero/claude--open sess)))))

;;; Session list buffer

(defconst aero/claude-list-buffer-name "*Claude sessions*"
  "Name of the session list buffer.")

(defcustom aero/claude-list-idle-seconds 300
  "Idle seconds between background refreshes of a visible session list."
  :type 'integer
  :group 'aero)

(defconst aero/claude-list--name-width 52
  "Width of the title column in the session list.")

(defvar aero/claude-list--timer nil "Idle timer refreshing the session list.")

(defvar-local aero/claude-list--sessions nil
  "Hash table mapping session id to its plist, for the rows now shown.")
(defvar-local aero/claude-list--hash nil
  "Hash of the last rendered session data, to skip identical redraws.")
(defvar-local aero/claude-list--was-visible nil
  "Whether the list was visible at the last visibility check.")

(defvar aero/claude-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map magit-section-mode-map)
    (define-key map (kbd "RET") #'aero/claude-list-open)
    (define-key map (kbd "C-<return>") #'aero/claude-list-open-other-window)
    (define-key map (kbd "P") #'aero/claude-list-pin)
    (define-key map (kbd "f") #'aero/claude-list-fork)
    (define-key map (kbd "a") #'aero/claude-list-artifacts)
    (define-key map (kbd "K") #'aero/claude-list-sleep)
    (define-key map (kbd "g") #'revert-buffer)
    map)
  "Keymap for `aero/claude-list-mode'.")

(define-derived-mode aero/claude-list-mode magit-section-mode "Claude"
  "Major mode listing Claude Code sessions, grouped Pinned, Live and History.
\\{aero/claude-list-mode-map}"
  :group 'aero
  (setq-local revert-buffer-function #'aero/claude-list--revert
              truncate-lines t
              header-line-format
              " RET open   C-RET other window   P pin   f fork   a artifacts   K sleep   gr refresh")
  (add-hook 'window-buffer-change-functions #'aero/claude-list--on-visible)
  (add-hook 'window-selection-change-functions #'aero/claude-list--on-visible))

(with-eval-after-load 'evil
  (declare-function evil-set-initial-state "evil-core")
  (declare-function evil-define-key* "evil-core")
  (evil-set-initial-state 'aero/claude-list-mode 'normal)
  (evil-define-key* 'normal aero/claude-list-mode-map
    (kbd "RET") #'aero/claude-list-open
    (kbd "C-<return>") #'aero/claude-list-open-other-window
    "P" #'aero/claude-list-pin
    "f" #'aero/claude-list-fork
    "a" #'aero/claude-list-artifacts
    "K" #'aero/claude-list-sleep
    "gr" #'revert-buffer))

(defun aero/claude-list--row (sess)
  "Return the display line for session plist SESS."
  (let* ((buf (plist-get sess :buffer))
         (title (truncate-string-to-width
                 (or (plist-get sess :title) "") aero/claude-list--name-width nil nil "…"))
         (line (format "%s %s  %-18s %4s"
                       (if buf "•" " ")
                       (string-pad title aero/claude-list--name-width)
                       (truncate-string-to-width
                        (aero/claude--project-name (plist-get sess :root)) 18 nil nil "…")
                       (aero/claude--age (plist-get sess :mtime)))))
    (concat line
            (if (plist-get sess :forked) "  fork" "")
            (if (plist-get sess :busy) (concat "  " (propertize "working" 'face 'warning)) "")
            (if (plist-get sess :unseen) (concat "  " (propertize "done" 'face 'success)) ""))))

(defun aero/claude-list--insert-group (type label sessions)
  "Insert a group section TYPE titled LABEL holding SESSIONS."
  (when sessions
    (magit-insert-section (claude-group type)
      (magit-insert-heading (format "%s (%d)" label (length sessions)))
      (dolist (sess sessions)
        (let ((id (plist-get sess :id)))
          (puthash id sess aero/claude-list--sessions)
          (magit-insert-section (claude-session id)
            (insert (aero/claude-list--row sess) "\n"))))
      (insert "\n"))))

(defun aero/claude-list--render (sessions)
  "Erase the buffer and draw SESSIONS."
  (let* ((inhibit-read-only t)
         (live (cl-count-if (lambda (s) (plist-get s :buffer)) sessions))
         (working (cl-count-if (lambda (s) (plist-get s :busy)) sessions))
         (done (cl-count-if (lambda (s) (plist-get s :unseen)) sessions))
         (pinned (cl-remove-if-not (lambda (s) (plist-get s :pinned)) sessions))
         (rest (cl-remove-if (lambda (s) (plist-get s :pinned)) sessions))
         (attached (cl-remove-if-not (lambda (s) (plist-get s :buffer)) rest))
         (history (cl-remove-if (lambda (s) (plist-get s :buffer)) rest)))
    (erase-buffer)
    (setq aero/claude-list--sessions (make-hash-table :test 'equal))
    (magit-insert-section (claude-root)
      (magit-insert-heading
        (format "Claude sessions: %d attached of %d%s%s" live aero/claude-live-cap
                (if (> working 0) (format ", %d working" working) "")
                (if (> done 0) (format ", %d done" done) "")))
      (aero/claude-list--insert-group 'pinned "Pinned" pinned)
      (aero/claude-list--insert-group 'live "Live" attached)
      (aero/claude-list--insert-group 'history "History" history))))

(defun aero/claude-list--digest (sessions)
  "Return a value that changes when what SESSIONS would draw changes."
  (sxhash-equal
   (mapcar (lambda (s)
             (list (plist-get s :id) (plist-get s :title) (plist-get s :pinned)
                   (plist-get s :forked) (plist-get s :busy) (plist-get s :unseen)
                   (and (plist-get s :buffer) (buffer-name (plist-get s :buffer)))
                   (aero/claude--age (plist-get s :mtime))))
           sessions)))

(defun aero/claude-list--save-positions ()
  "Return per-window point and scroll state for a later restore.
Each entry is (WINDOW IDENT REL ABOVE LINE COL): the section identity and
position in it, screen lines above point, and the plain line and column as
a fallback. A buffer shown nowhere gets one entry with a nil window."
  (mapcar
   (lambda (win)
     (save-excursion
       (goto-char (if win (window-point win) (point)))
       (let ((sec (magit-current-section)))
         (list win
               (and sec (magit-section-ident sec))
               (and sec (magit-section-get-relative-position sec))
               (if win (count-screen-lines (window-start win) (window-point win) nil win) 0)
               (line-number-at-pos)
               (current-column)))))
   (or (get-buffer-window-list (current-buffer) nil t)
       (list nil))))

(defun aero/claude-list--position-of (ident rel)
  "Return the buffer position for section IDENT plus REL line and column."
  (when-let* ((sec (and ident (magit-get-section ident))))
    (save-excursion
      (goto-char (oref sec start))
      (when rel
        (ignore-errors (forward-line (car rel)) (forward-char (cadr rel))))
      (point))))

(defun aero/claude-list--line-position (line col)
  "Return the position of LINE and COL, clamped to the buffer."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (move-to-column col)
    (point)))

(defun aero/claude-list--restore-positions (saved)
  "Put point and scroll back from SAVED, as returned by the save function.
A section that still exists keeps point on itself. One that is gone, such
as a session that moved group or left the list, keeps its line number."
  (dolist (entry saved)
    (pcase-let* ((`(,win ,ident ,rel ,above ,line ,col) entry)
                 (target (or (aero/claude-list--position-of ident rel)
                             (aero/claude-list--line-position line col))))
      (if (and win (window-live-p win))
          (progn (set-window-point win target)
                 (set-window-start win (save-excursion
                                         (goto-char target)
                                         (forward-line (- above))
                                         (point))
                                   t))
        (goto-char target)))))

(defun aero/claude-list-refresh (&optional force)
  "Redraw the session list when sessions changed, or always with FORCE.
Never selects a window, and keeps point and scroll by section identity."
  (when-let* ((buf (get-buffer aero/claude-list-buffer-name)))
    (with-current-buffer buf
      (let* ((sessions (aero/claude--sessions))
             (digest (aero/claude-list--digest sessions)))
        (when (or force (not (equal digest aero/claude-list--hash)))
          (let ((saved (aero/claude-list--save-positions)))
            (aero/claude-list--render sessions)
            (setq aero/claude-list--hash digest)
            (aero/claude-list--restore-positions saved)
            (set-buffer-modified-p nil)))))))

(defun aero/claude-list--revert (&rest _)
  "Refresh the list from `revert-buffer'."
  (aero/claude-sync-desktop-pins)
  (aero/claude-list-refresh t))

(defun aero/claude-list-nudge ()
  "Refresh the session list right now if it is visible."
  (when (aero/claude-list--visible-p)
    (with-demoted-errors "aero-claude list: %S"
      (aero/claude-list-refresh))))

(defun aero/claude-list--visible-p ()
  "Return non-nil if the session list buffer is shown in some window."
  (and (get-buffer aero/claude-list-buffer-name)
       (get-buffer-window aero/claude-list-buffer-name t)))

(defun aero/claude-list--on-visible (&rest _)
  "Refresh the list when it has just become visible."
  (when-let* ((buf (get-buffer aero/claude-list-buffer-name)))
    (let ((visible (and (get-buffer-window buf t) t)))
      (with-current-buffer buf
        (let ((was aero/claude-list--was-visible))
          (setq aero/claude-list--was-visible visible)
          (when (and visible (not was))
            (run-with-idle-timer 0 nil #'aero/claude-list-refresh)))))))

(defun aero/claude-list--idle-refresh ()
  "Refresh a visible session list from the idle timer."
  (when (aero/claude-list--visible-p)
    (with-demoted-errors "aero-claude list: %S"
      (aero/claude-list-refresh))))

(defun aero/claude-list--ensure-timer ()
  "Start the idle refresh timer if not already running."
  (unless (timerp aero/claude-list--timer)
    (setq aero/claude-list--timer
          (run-with-idle-timer aero/claude-list-idle-seconds t
                               #'aero/claude-list--idle-refresh))))

(defun aero/claude-list--session ()
  "Return the session plist at point, or signal a `user-error'."
  (let ((sec (magit-current-section)))
    (or (and sec (eq (oref sec type) 'claude-session)
             (gethash (oref sec value) aero/claude-list--sessions))
        (user-error "No session at point"))))

(defun aero/claude-list-open ()
  "Open the session at point in the current window."
  (interactive)
  (aero/claude--open (aero/claude-list--session)))

(defun aero/claude-list-open-other-window ()
  "Open the session at point in another window."
  (interactive)
  (aero/claude--open (aero/claude-list--session) t))

(defun aero/claude-list-pin ()
  "Toggle the pin on the session at point."
  (interactive)
  (let ((sess (aero/claude-list--session)))
    (message "%s %s" (if (aero/claude--toggle-pin (plist-get sess :id)) "Pinned" "Unpinned")
             (plist-get sess :title))
    (aero/claude-list-refresh t)))

(defun aero/claude-list-fork ()
  "Fork the session at point into a new buffer."
  (interactive)
  (let ((sess (aero/claude-list--session)))
    (aero/claude--fork sess)))

(defun aero/claude-list-artifacts ()
  "Open an artifact of the session at point in the browser."
  (interactive)
  (aero/claude--open-artifacts (plist-get (aero/claude-list--session) :id)))

(defun aero/claude-list--sleep-targets ()
  "Return the sessions to sleep: those in the region or group, else at point."
  (let ((secs (or (magit-region-sections 'claude-session t)
                  (when-let* ((sec (magit-current-section)))
                    (if (eq (oref sec type) 'claude-group)
                        (oref sec children)
                      (list sec))))))
    (delq nil
          (mapcar (lambda (sec)
                    (and (eq (oref sec type) 'claude-session)
                         (gethash (oref sec value) aero/claude-list--sessions)))
                  secs))))

(defun aero/claude-list-sleep ()
  "Kill the Emacs buffer of the session at point, keeping it resumable.
Acts on every session in the region or on the group at point. A working
session, or one with text typed in its prompt, asks first when it is the
single target and is skipped in a bulk action."
  (interactive)
  (let* ((targets (aero/claude-list--sleep-targets))
         (bulk (> (length targets) 1))
         (slept 0) (kept 0))
    (unless targets (user-error "No session at point"))
    (dolist (sess targets)
      (let ((buf (plist-get sess :buffer)))
        (cond ((not (buffer-live-p buf))
               (unless bulk (user-error "%s has no Emacs buffer" (plist-get sess :title))))
              ((or (aero/claude--sleepable-p buf)
                   (and (not bulk)
                        (y-or-n-p (format "%s is busy, visible or has typed text. Kill buffer? "
                                          (plist-get sess :title)))))
               (aero/claude--sleep buf)
               (cl-incf slept))
              (t (cl-incf kept)))))
    (aero/claude-list-refresh t)
    (message "Slept %d session%s%s" slept (if (= slept 1) "" "s")
             (if (> kept 0) (format ", kept %d" kept) ""))))

;;;###autoload
(defun aero/claude-list ()
  "Show the Claude session list in the current window."
  (interactive)
  (let ((buf (get-buffer-create aero/claude-list-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'aero/claude-list-mode)
        (aero/claude-list-mode))
      ;; marked visible first so the visibility hook does not refresh a second time
      (setq aero/claude-list--was-visible t))
    (switch-to-buffer buf)
    (aero/claude-list--ensure-timer)
    (aero/claude-list-refresh t)))

(provide 'aero-claude)

;;; aero-claude.el ends here
