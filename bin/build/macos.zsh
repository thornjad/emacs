#!/usr/bin/env zsh

#################################
# Build script for Emacs on macOS, from source, without Homebrew's emacs-plus
#
# Usage: macos.zsh <step>...
#   resolve    print the release tag and commit this build would use
#   deps       brew install build and runtime libraries
#   fetch      fetch the source (GitHub mirror, or EMACS_SRC) and verify the pin
#   patch      copy the source to the build dir and apply the patches
#   configure  autogen, site-init.el, ./configure
#   compile    gmake, gmake install into nextstep/Emacs.app
#   bundle     icon, Info.plist, signing; result is $STAGE/Emacs.app
#   clean      delete the build tree and its state so the next build starts from
#              scratch (keeps the fetched source and the staged app)
#   install    promote the staged app to /Applications (the only step that
#              touches the system; see install_step)
#   build      deps fetch patch configure compile bundle
#   all        build install
#
# Environment:
#   EMACS_BUILD_DIR  work area (default ~/lib/emacs)
#   EMACS_REF        release tag (default: highest stable tag on the mirror)
#   EMACS_SRC        build from this local Emacs source tree instead of the mirror
#   EMACS_PATCHES    space separated patch names, or "none"
#                    (default: fix-ns-scroll-crash fix-ns-x-colors)
#   EMACS_JOBS       parallel jobs (default: hw.ncpu)
#
# Emacs source comes from the GitHub mirror only, never gnu.org.
#################################

set -e
set -o pipefail

SCRIPT_DIR=${0:A:h}
MACOS_DIR=$SCRIPT_DIR/macos
BUILD_DIR=${EMACS_BUILD_DIR:-$HOME/lib/emacs}
BUILD_DIR=${BUILD_DIR/#\~/$HOME}
MIRROR_URL=https://github.com/emacs-mirror/emacs.git
PATCHES=${EMACS_PATCHES:-"fix-ns-scroll-crash fix-ns-x-colors"}
[[ $PATCHES == none ]] && PATCHES=
JOBS=${EMACS_JOBS:-$(sysctl -n hw.ncpu)}
STAGE=$BUILD_DIR/stage
BP=$(brew --prefix)

log() { print -r -- "AERO --- $*"; }
die() { print -r -u2 -- "AERO --- ERROR: $*"; exit 1; }

# state shared between steps lives in files so each step can run alone
STATE=$BUILD_DIR/state
mkdir -p "$BUILD_DIR" "$STATE"

##### release resolution and pin

# highest stable tag on the mirror: emacs-31.1 yes; -rc1, .90 pretests no
latest_stable_tag() {
  git ls-remote --tags --refs "$MIRROR_URL" 'refs/tags/emacs-*' \
    | sed 's|.*refs/tags/||' \
    | grep -E '^emacs-[0-9]+\.[0-9]+(\.[0-9]+)?$' \
    | grep -v -E '^emacs-[0-9]+\.[0-9]+\.(9[0-9])$' \
    | sort -V | tail -1
}

# commit a tag points at (peeled), straight from the remote
remote_tag_commit() {
  local out
  out=$(git ls-remote --tags "$MIRROR_URL" "refs/tags/$1" "refs/tags/$1^{}")
  # annotated tags list the peeled ^{} commit second; lightweight list one line
  print -r -- "$out" | awk 'END { print $1 }'
}

pinned_commit() {
  awk -v t="$1" '$1 !~ /^#/ && $1 == t { print $2 }' "$MACOS_DIR/versions"
}

resolve_ref() {
  if [[ -n $EMACS_SRC ]]; then
    REF=local-${${EMACS_SRC:A}:t}
    return
  fi
  REF=${EMACS_REF:-$(latest_stable_tag)}
  [[ -n $REF ]] || die "could not list tags from $MIRROR_URL (network?)"
}

unpinned_message() {
  local ref=$1 sha=$2
  cat >&2 <<EOF

AERO --- ERROR: $ref is not pinned.

  What this means: bin/build/macos.zsh only builds Emacs releases listed in
  bin/build/macos/versions, each pinned to the exact commit it was reviewed
  at. That way a moved or re-tagged release cannot be built unnoticed. The
  tag $ref on the GitHub mirror (commit ${sha:-unknown}) is not in the
  file. (With no EMACS_REF, the build picks the latest stable tag, so a new
  Emacs release lands here first.)

  To accept this release:
    1. Check it is the official release (NEWS in the tree, or the Emacs
       announcement) and that its patches still apply: the build checks the
       patches next.
    2. Add this line to bin/build/macos/versions:
         $ref ${sha:-<commit>}
    3. Rerun the build.

  To build the release you already have instead:
    make emacs-macos EMACS_REF=emacs-31.1
  (use any tag listed in bin/build/macos/versions)

EOF
}

pin_mismatch_message() {
  local ref=$1 want=$2 got=$3
  cat >&2 <<EOF

AERO --- ERROR: $ref resolved to a different commit than its pin.

  pinned:   $want
  fetched:  $got

  What this means: the tag on the GitHub mirror now points somewhere other
  than where bin/build/macos/versions says it did. Emacs does not move
  release tags, so treat this as suspicious: do not build. Check the mirror
  against another copy of the repository first. If you are sure the new
  commit is right, update the line in bin/build/macos/versions.

EOF
}

##### steps

resolve_step() {
  resolve_ref
  if [[ -n $EMACS_SRC ]]; then
    print -r -- "$REF (local source $EMACS_SRC, no pin check)"
    return
  fi
  local sha pin
  sha=$(remote_tag_commit "$REF")
  pin=$(pinned_commit "$REF")
  print -r -- "$REF remote=$sha pin=${pin:-none}"
}

deps_step() {
  log "Installing build and runtime libraries from Homebrew"
  # no tap: emacs-plus is not needed to build locally. Never upgrade what is
  # installed: the Emacs that is running links these libraries from the Cellar,
  # and an upgrade removes the old versions out from under it.
  local f missing=()
  for f in make autoconf gnu-sed gnu-tar grep coreutils pkgconf texinfo xz m4 \
    sqlite gmp jpeg libpng libtiff giflib zlib gnutls librsvg little-cms2 tree-sitter webp libgccjit gcc dbus; do
    brew list --versions "$f" >/dev/null 2>&1 || missing+=$f
  done
  if (( $#missing )); then
    HOMEBREW_NO_INSTALL_UPGRADE=1 HOMEBREW_NO_AUTO_UPDATE=1 brew install $missing
  else
    log "All libraries already installed"
  fi
}

fetch_step() {
  resolve_ref
  mkdir -p "$BUILD_DIR/src"
  if [[ -n $EMACS_SRC ]]; then
    [[ -f $EMACS_SRC/configure.ac ]] || die "EMACS_SRC=$EMACS_SRC is not an Emacs source tree"
    print -r -- "${EMACS_SRC:A}" > "$STATE/src-dir"
    print -r -- "$REF" > "$STATE/ref"
    log "Using local source ${EMACS_SRC:A} (no pin check)"
    return
  fi

  local pin remote src=$BUILD_DIR/src/$REF
  pin=$(pinned_commit "$REF")
  remote=$(remote_tag_commit "$REF")
  [[ -n $remote ]] || die "tag $REF not found on $MIRROR_URL"
  [[ -n $pin ]] || { unpinned_message "$REF" "$remote"; exit 1; }
  if [[ $remote != $pin ]]; then
    pin_mismatch_message "$REF" "$pin" "$remote"
    exit 1
  fi

  if [[ -d $src/.git && $(git -C "$src" rev-parse HEAD 2>/dev/null) == $pin ]]; then
    log "Source for $REF already fetched"
  else
    log "Fetching $REF from the GitHub mirror (shallow)"
    rm -rf "$src"
    mkdir -p "$src"
    git -C "$src" init -q
    git -C "$src" fetch -q --depth 1 "$MIRROR_URL" tag "$REF"
    git -C "$src" checkout -q FETCH_HEAD
  fi
  [[ $(git -C "$src" rev-parse HEAD) == $pin ]] || die "fetched commit does not match pin for $REF"
  log "$REF verified at $pin"
  print -r -- "$src" > "$STATE/src-dir"
  print -r -- "$REF" > "$STATE/ref"
}

load_state() {
  [[ -f $STATE/src-dir ]] || die "no fetched source: run the fetch step first"
  SRC=$(<"$STATE/src-dir")
  REF=$(<"$STATE/ref")
  WORK=$BUILD_DIR/build/$REF
}

patch_stamp() {
  local p
  print -r -- "$REF $(git -C "$SRC" rev-parse HEAD 2>/dev/null) $PATCHES"
  for p in ${=PATCHES}; do shasum -a 256 "$MACOS_DIR/patches/$p.patch"; done
}

patch_step() {
  load_state
  local want have
  want=$(patch_stamp | shasum -a 256 | cut -d' ' -f1)
  have=$(cat "$WORK/.aero-stamp" 2>/dev/null || true)
  # a local source tree can change under us, so always refresh it
  if [[ -n $EMACS_SRC || $want != $have ]]; then
    log "Copying source to $WORK"
    rm -rf "$WORK"
    mkdir -p "$WORK"
    rsync -a --exclude=.git "$SRC/" "$WORK/"
    local p f
    for p in ${=PATCHES}; do
      f=$MACOS_DIR/patches/$p.patch
      [[ -f $f ]] || die "no such patch: $p (looked for $f)"
      if patch -d "$WORK" -p1 -N -t --dry-run -i "$f" >/dev/null 2>&1; then
        log "Applying patch $p"
        patch -d "$WORK" -p1 -N -t -i "$f" >/dev/null
      elif patch -d "$WORK" -p1 -R -t --dry-run -i "$f" >/dev/null 2>&1; then
        log "Skipping patch $p: already applied (probably merged upstream); consider removing it"
      else
        die "patch $p does not apply cleanly to $REF"
      fi
    done
    print -r -- "$want" > "$WORK/.aero-stamp"
  else
    log "Build tree for $REF is current (same source, patches and script)"
  fi
}

# environment brew's superenv would have provided: GNU tools first, brew libs
# findable, gcc/libgccjit paths for native compilation
setup_env() {
  local gnubin=() d
  for d in make gnu-sed gnu-tar grep coreutils; do
    [[ -d $BP/opt/$d/libexec/gnubin ]] && gnubin+=$BP/opt/$d/libexec/gnubin
  done
  export PATH="${(j.:.)gnubin}:$BP/bin:$BP/sbin:/usr/bin:/bin:/usr/sbin:/sbin"

  local gcc_exe gcc_major gcc_lib emutls
  gcc_exe=$(ls $BP/opt/gcc/bin/gcc-[0-9]* 2>/dev/null | sort -V | tail -1)
  [[ -x $gcc_exe ]] || die "gcc not found under $BP/opt/gcc (run the deps step)"
  gcc_major=${gcc_exe##*-}
  gcc_lib=$BP/lib/gcc/$gcc_major
  emutls=$("$gcc_exe" -print-file-name=libemutls_w.a 2>/dev/null || true)
  [[ $emutls == /* && -f $emutls ]] && emutls=${emutls:h:A} || emutls=

  export SDKROOT=$(xcrun --show-sdk-path)
  export PKG_CONFIG_PATH="$BP/opt/sqlite/lib/pkgconfig:$BP/lib/pkgconfig:$BP/share/pkgconfig"
  export LIBRARY_PATH="${emutls:+$emutls:}$BP/lib/gcc/current:$BP/opt/libgccjit/lib/gcc/current:$BP/lib"
  export CPPFLAGS="-I$BP/include"
  export LDFLAGS="-L$BP/lib -L$BP/opt/sqlite/lib -L$gcc_lib -Wl,-rpath,$gcc_lib"
  GCC_INCLUDE=$BP/opt/gcc/include
  LIBGCCJIT_INCLUDE=$BP/opt/libgccjit/include
  SQLITE_INCLUDE=$BP/opt/sqlite/include
}

write_site_init() {
  # loaded while dumping, so native-comp driver options work even with -Q
  cat > "$WORK/lisp/site-init.el" <<EOF
;;; site-init.el --- preloaded native-comp settings -*- lexical-binding: t; no-byte-compile: t -*-

;; Generated by bin/build/macos.zsh (adapted from emacs-plus). Pass gcc library
;; dirs to the libgccjit driver so it can link .eln files (ld needs
;; libemutls_w.a and friends). LIBRARY_PATH from the app's LSEnvironment covers
;; GUI launches only. Driver options reach only libgccjit, so unlike setenv
;; they do not leak into child processes. Paths are resolved when comp.el
;; loads, so they survive gcc version bumps without a rebuild.
(with-eval-after-load 'comp
  (when (native-comp-available-p)
    (let* ((gcc (car (last (sort (file-expand-wildcards
                                  "$BP/opt/gcc/bin/gcc-[0-9]*")
                                 #'string-version-lessp))))
           (emutls (when gcc
                     (with-temp-buffer
                       (when (eql 0 (ignore-errors
                                      (call-process
                                       gcc nil t nil
                                       "-print-file-name=libemutls_w.a")))
                         (string-trim (buffer-string)))))))
      (dolist (dir (list (when (and emutls (string-match-p "/" emutls))
                           (directory-file-name
                            (expand-file-name (file-name-directory emutls))))
                         "$BP/lib/gcc/current"
                         "$BP/opt/libgccjit/lib/gcc/current"
                         "$BP/lib"))
        (when dir
          (add-to-list 'native-comp-driver-options (concat "-L" dir) t))))))

;;; site-init.el ends here
EOF
}

configure_step() {
  load_state
  [[ -d $WORK ]] || die "no build tree: run the patch step first"
  setup_env
  cd "$WORK"
  if [[ -f Makefile && -f .aero-configured && $(<.aero-configured) == $(<.aero-stamp) ]]; then
    log "Already configured"
    return
  fi
  log "Running autogen.sh"
  ./autogen.sh
  write_site_init
  log "Configuring"
  ./configure \
    --disable-dependency-tracking \
    --disable-silent-rules \
    --prefix="$WORK/nextstep-prefix" \
    --with-ns \
    --with-native-compilation=aot \
    --with-xml2 --with-gnutls --with-modules --with-rsvg --with-webp \
    --with-dbus --with-xwidgets \
    --without-imagemagick \
    "CFLAGS=-O2 -DFD_SETSIZE=10000 -DDARWIN_UNLIMITED_SELECT -I$SQLITE_INCLUDE -I$GCC_INCLUDE -I$LIBGCCJIT_INCLUDE"
  cp .aero-stamp .aero-configured
}

compile_step() {
  load_state
  setup_env
  cd "$WORK"
  [[ -f Makefile ]] || die "not configured: run the configure step first"

  # build number: Emacs picks 1 + the highest src/emacs-<version>.N it finds when it
  # dumps, so a fresh tree always says "build 1". Keep a per-version count of
  # builds outside the wiped state, and plant an empty marker file so the dump
  # lands on the next number. Only a fresh tree dumps, so only then does it count.
  local ver count=0 next=0 fresh=0
  ver=$(sed -nE 's/^AC_INIT\(\[GNU Emacs\], \[([^]]+)\].*/\1/p' configure.ac | head -1)
  [[ -n $ver ]] || die "could not read the Emacs version from configure.ac"
  local counter=$BUILD_DIR/build-numbers/$ver
  if ! ls src/emacs-$ver.<-> >/dev/null 2>&1; then
    fresh=1
    [[ -f $counter ]] && count=$(<"$counter")
    next=$(( count + 1 ))
    (( next > 1 )) && : > "src/emacs-$ver.$(( next - 1 ))"
    log "Emacs $ver build number will be $next"
  fi

  log "Compiling with $JOBS jobs (native compilation makes this slow)"
  gmake -j"$JOBS"
  log "Installing into nextstep/Emacs.app"
  gmake install
  [[ -d nextstep/Emacs.app ]] || die "nextstep/Emacs.app missing after gmake install"
  if (( fresh )); then
    mkdir -p "${counter:h}"
    print -r -- "$next" > "$counter"
  fi
}

plist_set() {
  # add the key, or set it when the bundle already declares it
  local plist=$1 key=$2 type=$3 value=$4
  /usr/libexec/PlistBuddy -c "Add :$key $type $value" "$plist" >/dev/null 2>&1 \
    || /usr/libexec/PlistBuddy -c "Set :$key $value" "$plist"
}

bundle_step() {
  load_state
  setup_env
  local app=$WORK/nextstep/Emacs.app
  [[ -d $app ]] || die "no built app: run the compile step first"

  log "Staging $STAGE/Emacs.app"
  rm -rf "$STAGE/Emacs.app"
  mkdir -p "$STAGE"
  ditto "$app" "$STAGE/Emacs.app"
  local staged=$STAGE/Emacs.app plist=$STAGE/Emacs.app/Contents/Info.plist

  # icon: legacy .icns plus the macOS 26 asset catalog
  local icon_name
  icon_name=$(/usr/bin/plutil -extract tahoe_icon_name raw -o - "$MACOS_DIR/icon/metadata.json" 2>/dev/null || echo Emacs)
  log "Applying liquid-glass icon (CFBundleIconName=$icon_name)"
  rm -f "$staged/Contents/Resources/Emacs.icns" "$staged/Contents/Resources/Assets.car"
  cp "$MACOS_DIR/icon/icon.icns" "$staged/Contents/Resources/Emacs.icns"
  cp "$MACOS_DIR/icon/Assets.car" "$staged/Contents/Resources/Assets.car"
  plist_set "$plist" CFBundleIconName string "$icon_name"

  # privacy usage descriptions: without them a subprocess touching these
  # frameworks is killed with SIGABRT (adapted from emacs-plus PlistExtras)
  log "Writing Info.plist extras"
  local -A desc=(
    NSBluetoothAlwaysUsageDescription "An application in Emacs requires permission to use Bluetooth."
    NSCalendarsUsageDescription "An application in Emacs requires permission to access your calendars."
    NSCalendarsFullAccessUsageDescription "An application in Emacs requires full access to your calendars."
    NSCalendarsWriteOnlyAccessUsageDescription "An application in Emacs requires permission to add events to your calendars."
    NSCameraUsageDescription "An application in Emacs requires permission to use the camera."
    NSContactsUsageDescription "An application in Emacs requires permission to access your contacts."
    NSLocalNetworkUsageDescription "An application in Emacs requires permission to access the local network."
    NSLocationUsageDescription "An application in Emacs requires permission to access your location."
    NSLocationWhenInUseUsageDescription "An application in Emacs requires permission to access your location."
    NSMicrophoneUsageDescription "An application in Emacs requires permission to use the microphone."
    NSPhotoLibraryUsageDescription "An application in Emacs requires permission to access your photo library."
    NSPhotoLibraryAddUsageDescription "An application in Emacs requires permission to add photos to your photo library."
    NSRemindersUsageDescription "An application in Emacs requires permission to access your reminders."
    NSRemindersFullAccessUsageDescription "An application in Emacs requires full access to your reminders."
    NSSpeechRecognitionUsageDescription "Emacs requires permission to handle any speech recognition."
  )
  local k
  for k in ${(k)desc}; do plist_set "$plist" "$k" string "$desc[$k]"; done
  # stop macOS 26 spawning an "AutoFill (Emacs)" helper that scans for one-time codes
  plist_set "$plist" NSAutoFillRequiresTextContentTypeForOneTimeCodeOnMac bool true

  # GUI launches have no shell environment; the libgccjit linker needs this.
  # PATH is deliberately not injected: exec-path-from-shell in config.el sets it.
  /usr/libexec/PlistBuddy -c "Add :LSEnvironment dict" "$plist" >/dev/null 2>&1 || true
  plist_set "$plist" LSEnvironment:LIBRARY_PATH string "$LIBRARY_PATH"

  # make.install gives .el.gz and .elc near-identical times, in an order that varies
  # per build. With load-prefer-newer (early-init.el), a .el.gz that wins gets loaded
  # as source, and jka-compr.el.gz then tries to load itself. Touching every compiled
  # file last makes bytecode always newer. File times are not part of the signature.
  log "Making compiled files newer than their sources"
  find "$staged/Contents/Resources/lisp" "$staged/Contents/Resources/site-lisp" -name '*.elc' -exec touch {} + 2>/dev/null || true
  find "$staged/Contents/Frameworks/native-lisp" -name '*.eln' -exec touch {} +

  touch "$staged"
  # signing must come last: Info.plist and Resources are sealed by it
  log "Signing (ad hoc)"
  /usr/bin/codesign --force --deep --sign - "$staged"
  /usr/bin/codesign --verify --deep --strict "$staged" || die "signature check failed"
  log "Staged app ready: $staged"
}

clean_step() {
  log "Removing $BUILD_DIR/build and $STATE"
  rm -rf "$BUILD_DIR/build" "$STATE"
  log "Clean. The next build recompiles Emacs from scratch (about 15 minutes)."
}

install_step() {
  [[ -d $STAGE/Emacs.app ]] || die "nothing staged: run the build steps first"
  if pgrep -x Emacs >/dev/null; then
    die "Emacs is running. Quit it (all frames and daemons) before installing; replacing a running app can crash it."
  fi
  local dest=/Applications/Emacs.app backup=$BUILD_DIR/backup
  if [[ -e $dest ]]; then
    mkdir -p "$backup"
    local b=$backup/Emacs-$(date +%Y%m%d-%H%M%S).app
    log "Moving current $dest to $b"
    mv "$dest" "$b"
  fi
  log "Copying staged app to $dest"
  # a copy rather than a symlink: /Applications has the schg flag on managed machines.
  # ditto, not cp -R: it keeps file times. With load-prefer-newer, a .el.gz that is
  # newer than its .elc gets loaded as source, and jka-compr.el.gz then loads itself.
  ditto "$STAGE/Emacs.app" "$dest"

  # the bundle has no emacs/emacsclient on PATH; brew used to provide them
  local bin=$HOME/.local/bin
  mkdir -p "$bin"
  log "Writing emacs and emacsclient wrappers in $bin"
  cat > "$bin/emacs" <<'EOF'
#!/bin/bash
# generated by bin/build/macos.zsh; runs the installed Emacs.app binary
exec /Applications/Emacs.app/Contents/MacOS/Emacs "$@"
EOF
  cat > "$bin/emacsclient" <<'EOF'
#!/bin/bash
# generated by bin/build/macos.zsh
exec /Applications/Emacs.app/Contents/MacOS/bin/emacsclient "$@"
EOF
  chmod +x "$bin/emacs" "$bin/emacsclient"
  log "Installed"
}

(( $# )) || die "usage: macos.zsh <resolve|deps|fetch|patch|configure|compile|bundle|install|clean|build|all>"

# expand the composite steps, then run each in order
steps=()
for step in "$@"; do
  case $step in
    build) steps+=(deps fetch patch configure compile bundle) ;;
    all)   steps+=(deps fetch patch configure compile bundle install) ;;
    resolve|deps|fetch|patch|configure|compile|bundle|install|clean) steps+=$step ;;
    *) die "unknown step: $step" ;;
  esac
done
for step in $steps; do ${step}_step; done
