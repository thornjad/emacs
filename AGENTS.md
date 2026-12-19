# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Architecture

This is an Emacs configuration with one main file and a few extracted modules:

- **Main configuration**: `config.el` - Plain Emacs Lisp, organized into sections with `;;;`-style outline headings (navigate with `outline-minor-mode`/imenu, not org headlines)
- **Bootstrap**: `init.el` - Minimal bootstrap that loads `config.el` directly
- **Package management**: `aero-package.el` (top level, beside `init.el`) holds Borg setup, the assimilation helpers, the drone build policy and the `package!` macro. `config.el` loads it by explicit path before the first `package!` form. Every package is a git submodule (a drone) under `lib/drones/`
- **Local packages**: `lib/localpackages/` holds self-contained chunks split out of `config.el`: `aero-claude` (Claude Code in ghostel), `aero-modeline`, `aero-breadcrumb`, `aero-eww` (EWW and shrface) and `aero-org` (org, agenda, org-roam, Thornlog, Verb). `lib/localpackages` is on `load-path`, so `config.el` pulls them in with `(require 'aero-x)` at the position the section used to occupy, or with `(package! aero-x :localpackage ...)`
- **Theme**: Custom `aero-theme` located in `lib/aero-theme/`
- **Modular structure**: Configuration is organized in sections within `config.el`; a section moves into a local package only when it is a unit with a clear boundary. A moved section leaves a heading, a one-line pointer and the `require`

Local package files carry their own header (`;;; aero-x.el --- ... -*- lexical-binding: t; -*-`, copyright line, `Commentary`, `Code`) and end with `provide`. `aero-eww` and `aero-org` contain `package!` forms and use `aero-leader-def`, so they only work when loaded from `config.el` after those exist. Anything that looks up a `package!` form by name (`aero/borg-activate-package`, `aero/borg-bulk-assimilate`) searches `config.el` plus `lib/localpackages/aero-*.el` through `aero/package-source-files`.

`config.el` was converted from a literate org-mode config (`config.org`, now removed) in July 2026 to cut memory overhead and the org-babel tangle step from the load path. All settings, functions, and package configurations live directly in `config.el`, with prose explanation as comments above each section.

## Formatting Conventions in config.el

- **Headings**: `;;;`-style outline comments, semicolon count = org heading level + 2 (level 1 → `;;;`, level 2 → `;;;;`, etc.). Every heading, at every level, gets exactly one blank line before and one blank line after it.
- **Top-level headings** (`;;;` exactly) additionally get a formfeed page-break (`^L`, a literal 0x0C byte — not the two characters `\f`) directly above them, itself preceded by the blank line: `blank line`, `^L`, `heading`. Deeper headings (`;;;;`+) get just the blank line, no formfeed.
- **Exception**: the standard Elisp file-header block at the top of the file (the `;;; config.el ... -*- lexical-binding: t; -*-` line, `;;; Commentary:`, `;;; Code:`) does *not* get a blank line after it — it follows the conventional package.el header style, where a bare `;;` comment line separates content instead. The second line of the file is always a bare `;;`, then real header content.
- **Prose comments**: top-level (column 0) `;; ` paragraph comments are hard-wrapped at 80 columns. Org tables (`;; | ... |`) and unbreakable single tokens (bare URLs) are left un-wrapped even if they exceed 80 columns.
- **No org syntax in comments**: this file is no longer org-mode, so `[[url][text]]` links become `text (url)`, and `=verbatim=` markup becomes `` `backtick` `` code spans.
- **Doc comments directly above a `(defun ...)`** have no blank line between the comment and the defun it documents.
- **Indented comments inside a form** (nested code comments, not column-0 prose) are left untouched — they're part of code, not prose, and don't get wrapped or otherwise reformatted.

## Common Development Commands

### Initial Setup
- `make init` - Full initialization: installs dependencies, sets up submodules, and fixes nongnu-elpa if corrupted
- `make nongnu-elpa` - Fix corrupted nongnu-elpa repository (common issue)
- `make submodule` - Initialize and update git submodules

### Package Management
- `make borg-build` - Rebuild (byte-compile) every drone

### Development Dependencies
- `make install-deps` - Install LSP servers and development tools (includes Python, Rust components)
- `make install-npm` - Install Node.js-based language servers (TypeScript, Angular, Elm, etc.)
- `make graphviz` - Install graphviz (required for org-roam graph visualization)

### Emacs Installation (if needed)
- `make macos` - Full MacOS installation, building Emacs from source (GitHub mirror, no gnu.org, no Homebrew emacs-plus) via `bin/build/macos.zsh`; releases are pinned in `bin/build/macos/versions`
- `make emacs-macos-build` - Build and stage the app in `~/lib/emacs/stage` without touching `/Applications`; `make emacs-macos-install` promotes it (refuses while Emacs runs); `make emacs-macos-clean` wipes the build tree (needed after a `brew upgrade` of gcc, libgccjit, tree-sitter or gnutls breaks the app)
- `make macos-brew` - The old Homebrew emacs-plus route; its targets are `build-emacs-brew-macos`, `build-emacs-brew-cask`, etc.
- `make linux` - Full Linux installation with Emacs build

## Key Configuration Patterns

### Evil Mode Setup
The configuration heavily uses Evil mode for Vim-like editing with extensive custom bindings centered around `SPC` as the leader key. Common patterns:
- `SPC SPC` - Execute command (M-x equivalent)
- `SPC f` - File operations (save, open, etc.)
- `SPC b` - Buffer operations
- `SPC p` - Project operations
- `SPC g` - Git operations via Magit

### Package Configuration Structure
Most packages follow this pattern in `config.el` (and in `lib/localpackages/aero-*.el`):
```elisp
(package! package-name :auto ; or repo name
  :config
  ;; configuration here
  )
```

**Package Source**: every package is a Borg drone. When adding a new package, use `(package! name :borg "owner/repo")` (bare `:borg` does a MELPA-recipe lookup for the fetch target). Built-in packages use `:builtin`, local ones `:local`, and a package that lives inside another drone `:subpackage`.

### Borg (Drone) Packages
Borg is a submodule-based package manager. Drones live under `lib/drones/`, tracked in `.gitmodules` at exact pinned commits, which doubles as the review/audit trail. `borg-drones-directory` is set via `git config borg.drones-directory` (`aero-package.el` sets this itself at startup, before `require`), not an Elisp `setq`, since `borg-build` runs the actual clone/compile step in a freshly spawned `emacs -Q --batch` subprocess that never loads `config.el` or `aero-package.el` and only sees git-config-level state, not session-level Elisp variables.

The `:borg` recipe in `package!` takes an optional non-keyword target directly after `:borg`: a git URL, an `owner/repo` GitHub slug, a host-qualified slug (`gitlab.com/owner/repo`), or a bare package name to look up on MELPA (`aero/melpa-lookup-recipe`, a direct HTTP fetch of a single MELPA recipe file). Bare `:borg` or `:borg t` uses the package's own name as that lookup key. If the drone is not already checked out, evaluating the form (interactively only, never in batch) resolves the target, asks one `y-or-n-p` confirmation, then assimilates and builds before continuing into `use-package` in the same expansion. Declining, or a resolution failure, prints a message to `*Messages*` naming what still needs manual attention (see `aero/borg-assimilate` for the standalone multi-package/dependency-chasing path).

**Build policy** is declared on the `package!` form, so the forms themselves (in `config.el` and `lib/localpackages`) are the source of truth, and written through to `.gitmodules` (which a fresh machine builds from). Two optional keywords, removed from the body before `use-package` sees it: `:borg-load-path` (directories of the drone, relative to it, to put on `load-path` and compile, e.g. `("." "extensions")`) and `:borg-compile` (an allowlist of files to compile; every other `.el` file in those directories goes into `no-byte-compile`). Without them Borg's defaults apply: `elisp/`, then `lisp/`, then the repo root, compiling every `.el` there except tests and `-pkg.el`. After adding or changing either keyword, run `aero/borg-sync-policy` and commit `.gitmodules`; Emacs warns after startup if the two disagree. Assimilation applies the policy before the first build, so a new drone is built correctly.

`make borg-build` byte-compiles every drone (all drones are on the load path first, so build order does not matter). `make init` runs it. Emacs's JIT makes the resulting `.elc` files native on first load, so compile-angel is not needed (it is being removed).

`aero/borg-bulk-assimilate` is a temporary helper for the straight-to-Borg migration: it clones every declared-but-missing drone behind one prompt, shows the commit each landed on, then builds behind a second. It is removed when the migration ends.

### Updating Drones
- Never `git pull` inside a drone. With `pull.rebase` on, a pull from the detached pin rebases upstream commits into new local-only hashes. Pinning one breaks fresh clones with "not our ref".
- Update with `git fetch` then `git checkout <remote commit>` in the drone, then `git add lib/drones/<name>` in the superproject.
- `.githooks/check-drone-pins` (run by the pre-commit hook after `make borg-config`) rejects a staged pin that no remote branch contains. `make borg-config` also sets `pull.ff only` in every drone.

### Custom Functions and Macros
Many helper functions are defined inline within the configuration, typically prefixed with `aero/`. Key examples:
- `aero/keyboard-quit-context` - Enhanced quit behavior
- `aero/` prefixed utilities throughout the config

### Local Configuration Support
The system supports `init.local.el` for machine-specific configuration that shouldn't be committed. This file is loaded last and can contain secrets, work-specific functions, or environment variables.

### Garbage Collection Optimization
The configuration implements controversial but potentially beneficial GC tuning:
- High thresholds during startup and minibuffer use
- Lower thresholds during normal operation
- Configured via `aero/gc-cons` variable

## Important Files to Understand

- `config.el` - The main configuration file (plain Emacs Lisp, `;;;`-style outline headings)
  - Early sections: core setup, directory constants, package management bootstrap
  - Contains all package configurations, custom functions, and keybindings
  - Loaded directly by `init.el`, no tangle/build step
- `init.el` - Bootstrap file that loads `config.el` with GC optimization
- `early-init.el` - Early initialization (GUI tweaks, UTF-8 setup, package system disable)
- `lib/aero-theme/` - Custom theme implementation (aero-light and aero-dark)
- `Makefile` - All build, installation, and maintenance commands
- `init.local.el` - Optional machine-specific configuration (not tracked in git)

## Configuration Philosophy

This is a highly personal configuration optimized for:
- **Speed**: Borg drones compiled ahead of time, native compilation, GC tuning
- **Modal editing**: Evil mode with extensive customization, SPC-based leader key system
- **Development workflows**: Comprehensive LSP setup with eglot, multiple language support
- **Aesthetic consistency**: Custom aero-theme and modeline implementation
- **One main file**: Nearly everything is documented and organized in config.el, with outline headings for navigation; self-contained chunks live in `lib/localpackages/`
- **Thornlog integration**: Custom daily logging and note-taking system using org-roam

The configuration is not designed as a distribution but as a personal system that evolves constantly.

## Development Workflow Integration

### Supported Languages and Tools
- **JavaScript/TypeScript**: Full LSP support with typescript-language-server
- **Python**: python-lsp-server with mypy, black, ruff integration
- **Rust**: Built-in rust-analyzer support via rustup
- **Clojure**: CIDER with clojure-lsp integration
- **Elm**: elm-language-server support
- **Angular**: Specialized @angular/language-server support
- **Go, Java, C/C++**: Various LSP integrations available

### Key Development Features
- **Eglot**: Built-in LSP client
- **Magit**: Full Git integration with evil-mode bindings
- **Project management**: Built-in project.el with custom enhancements
- **Company mode**: Auto-completion with company-box UI
- **Apheleia**: Automatic code formatting on save
- **Tree-sitter**: Syntax highlighting for supported languages

## Code Organization and Development Patterns

### Function Naming Convention
All custom functions follow the `aero/` prefix convention. Common patterns:
- **Interactive functions**: Use `(interactive)` for user-callable commands
- **Shell commands**: Use `shell-command` for synchronous, `async-shell-command` for non-blocking
- **Directory context**: Use `(let ((default-directory path)) ...)` to run commands in specific directories

### Configuration Structure in `config.el`
- **"Directory constants"** section: Path definitions and environment setup
- **"Keybindings" → "General"** section: Key bindings defined using general.el with Evil mode leader keys
- **"Org mode and org agenda"** section: Personal workflow functions and org-mode customizations
- **"Org-roam" → "Thornlog"** subsection: Personal logging and task management functions

### Common Code Execution Patterns
```elisp
;; Synchronous shell command
(shell-command "command")

;; Async with output buffer
(async-shell-command "command" "*Buffer Name*")

;; Directory-specific execution
(let ((default-directory target-directory))
  (shell-command "command"))

;; Interactive function template
(defun aero/function-name ()
  "Description of what this function does."
  (interactive)
  ;; function body
  )
```

### Key Binding Organization
- Uses `general.el` for key binding management
- Leader key is `SPC` (space)
- Organized hierarchically: `SPC f` (files), `SPC b` (buffers), `SPC p` (projects)
- Custom functions typically bound under logical prefixes

### Search Tips for Development
When looking for similar functionality:
1. Search for `defun aero/` to find custom function definitions (in `config.el`, `aero-package.el` and `lib/localpackages/`)
2. Search for specific command patterns like `shell-command` or `async-shell-command`
3. Key bindings are defined in the **"Keybindings" → "General"** section
4. Constants and paths are defined in the **"Directory constants"** section
5. Package configurations follow the `(package! name ...)` pattern throughout the file

## Configuration Testing and Debugging

### Common Issues and Solutions
- **Startup errors**: Run `make borg-build` to rebuild every drone, or `make init` to also fetch missing ones
- **Package conflicts**: Check `*Messages*` buffer for conflicts, and `aero/borg-describe-deps` for a drone's dependencies
- **LSP issues**: Verify language servers are installed via `make install-deps` or `make install-npm`
- **Theme issues**: Custom themes are in `lib/aero-theme/` and loaded via directory constant

### Configuration Reloading Guidelines
- **NEVER reload the entire configuration** without explicit user instruction (`load`-ing all of `config.el` re-runs every `package!` block and is slow and disruptive)
- **For config.el changes**: Attempt to reload just the changed form via Emacs's own tools:
  ```elisp
  (with-current-buffer (find-file-noselect (expand-file-name "config.el" user-emacs-directory))
    (goto-char (point-min))
    (when (re-search-forward "defun aero/some-function" nil t)
      (eval-defun nil)))
  ```
  For a non-`defun` top-level form (e.g. a `package!` block or `setq`), use `eval-last-sexp` after point is past the closing paren, or select the region and use `eval-region`.
- **If reload fails**: Stop and ask the user to evaluate the specific section, providing:
  - Exact line number or section name to navigate to
  - Clear instructions like "Go to line 3940 (Claude Code MCP Interface section) and evaluate the form with C-M-x"
  - Which specific function or feature needs to be available

### Validation Commands
- NEVER restart Emacs without the user's consent
- Check for byte-compilation warnings in `*Compile-Log*` buffer
