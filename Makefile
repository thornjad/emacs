# -*- indent-tabs-mode: t; -*-

# override to use something like, say, a local version of remacs
EMACS ?= emacs
EMACS_BUILD_DIR ?= ~/lib/emacs/

# default macOS install: build Emacs from source (see emacs-macos below)
macos: sync emacs-macos init
	@echo "Installed"

# the Homebrew emacs-plus route, kept as an alternative
macos-brew: sync upgrade-emacs-brew-macos init
	@echo "Installed"

linux: sync build-emacs-linux install-linux init
	@echo "Installed"

# Homebrew emacs-plus targets: required, emacs-plus handles the actual Emacs dependencies
macos-reqs-brew:
	brew update
	brew install coreutils git-delta tree-sitter
	brew tap d12frosted/emacs-plus
	brew trust --tap d12frosted/emacs-plus

build-emacs-brew-cask-stable: macos-reqs-brew
	brew install --cask emacs

build-emacs-brew-cask: macos-reqs-brew
	brew install --cask emacs-nightly

# Install Emacs.app to /Applications (use cp instead of ln because /Applications has sunlnk flag set by SIP/MDM on my work machine)
install-emacs-brew-macos:
	rm -rf /Applications/Emacs.app || true
	cp -r /opt/homebrew/opt/emacs-plus@31/Emacs.app /Applications/

build-emacs-brew-macos: macos-reqs-brew
	brew install emacs-plus@31 --with-xwidgets --with-dbus
	$(MAKE) install-emacs-brew-macos

# for when libgccjit breaks every few months
build-emacs-brew-macos-minimal: macos-reqs-brew
	brew install emacs-plus@31
	$(MAKE) install-emacs-brew-macos

remove-emacs-brew-macos:
	brew uninstall emacs-plus@31 || true
	brew uninstall emacs-plus@30 || true

upgrade-emacs-brew-macos: remove-emacs-brew-macos build-emacs-brew-macos

clean-emacs-macos:
	rm -rf /Applications/Emacs.app

# Build Emacs.app from source (GitHub mirror, no Homebrew emacs-plus). See bin/build/macos.zsh for
# the steps and variables: EMACS_REF, EMACS_SRC (local source tree), EMACS_PATCHES, EMACS_BUILD_DIR.
# emacs-macos-build never touches /Applications; it stages the app in $(EMACS_BUILD_DIR)/stage.
export EMACS_BUILD_DIR EMACS_REF EMACS_SRC EMACS_PATCHES EMACS_JOBS
MACOS_BUILD = ./bin/build/macos.zsh

.PHONY: emacs-macos emacs-macos-build emacs-macos-resolve emacs-macos-deps emacs-macos-fetch \
	emacs-macos-patch emacs-macos-configure emacs-macos-compile emacs-macos-bundle \
	emacs-macos-install emacs-macos-clean
emacs-macos:
	$(MACOS_BUILD) all
emacs-macos-build:
	$(MACOS_BUILD) build
emacs-macos-resolve:
	$(MACOS_BUILD) resolve
emacs-macos-deps:
	$(MACOS_BUILD) deps
emacs-macos-fetch:
	$(MACOS_BUILD) fetch
emacs-macos-patch:
	$(MACOS_BUILD) patch
emacs-macos-configure:
	$(MACOS_BUILD) configure
emacs-macos-compile:
	$(MACOS_BUILD) compile
emacs-macos-bundle:
	$(MACOS_BUILD) bundle
emacs-macos-install:
	$(MACOS_BUILD) install
# wipe the build tree so the next emacs-macos recompiles from scratch. Needed after upgrading brew
# libraries Emacs links against (gcc, libgccjit, tree-sitter, gnutls), which breaks the installed
# app with "Library not loaded"; a plain rerun would find the build tree current and do nothing
emacs-macos-clean:
	$(MACOS_BUILD) clean

build-emacs-linux:
	./bin/build/linux.zsh

install-linux:
	mkdir -p ~/.local/share/applications/
	cp ./bin/aero-emacs.desktop ~/.local/share/applications/

submodule:
	git submodule update --init --recursive

# pull the superproject and bring all submodules into sync, including newly added drones
sync:
	git pull --recurse-submodules
	git submodule update --init --recursive

.PHONY: borg
borg: sync borg-config borg-autoloads

# repo-local git config for a comfortable submodule/drone workflow
borg-config:
	git config submodule.recurse true
	git config diff.submodule log
	git config status.submoduleSummary true
	git config borg.drones-directory lib/drones
	git config core.hooksPath .githooks
	# a pull inside a drone rebases upstream commits into hashes the remote never had
	git submodule foreach --quiet 'git config pull.rebase false && git config pull.ff only'

# (re)generate autoloads for all Borg drones. This step is dependency-free and never compiles
borg-autoloads:
	$(EMACS) --batch -L lib/borg -l borg \
		--eval "(setq borg-drones-directory (expand-file-name \"lib/drones\"))" \
		--eval "(borg-do-drones (d) (borg-update-autoloads d))"

# byte-compile every drone. All drones are on the load path first, so each compiles against its
# dependencies whatever the build order. Emacs then makes the .elc files native on first load
.PHONY: borg-build
borg-build:
	$(EMACS) --batch -Q -L lib/borg -l borg \
		--eval "(setq borg-drones-directory (expand-file-name \"lib/drones\"))" \
		--eval "(borg-initialize)" \
		--eval "(borg-do-drones (d) (borg-build d))"

# rebuild the org-roam cache db when org-roam's schema version changed (see the script header). Runs
# batch -Q with native compilation off, so it never loads config.el or triggers async compiles
.PHONY: org-roam-db-upgrade
org-roam-db-upgrade:
	$(EMACS) --batch -Q -l bin/org-roam-db-upgrade.el

init: install-deps submodule borg borg-build org-roam-db-upgrade

# Continues even on failures. This lets us only install what the system can install, but can
# swallow up errors
install-aspell:
	brew install aspell

install-deps: graphviz install-npm install-aspell
	brew install node ripgrep
	if [ "$$(uname)" = "Darwin" ]; then brew install pngpaste; fi
	if [ "$$(uname)" = "Linux" ]; then sudo apt install -y wl-clipboard; fi
	gem install bundler prettier_print syntax_tree syntax_tree-haml syntax_tree-rbs && npm i -g prettier @prettier/plugin-ruby || true

	pip install python-lsp-server pyls-mypy mypy ruff black "ptvsd>=4.2" || true

	brew install cmake

install-npm:
	npm i -g bash-language-server @types/node || true
	npm i -g @angular/language-service@next typescript @angular/language-server typescript-language-server eslint @elm-tooling/elm-language-server @astrojs/language-server || true
	npm i -g emmet-ls vscode-json-languageserver || true

# Required for org-roam graphing
graphviz:
	brew install graphviz
