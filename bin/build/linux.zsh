#!/usr/bin/env zsh

#################################
# Build script for Emacs on Linux
#
# This downloads the latest development version of Emacs into a temp directory, then builds it. The
# temp directory will be removed when the script exits.
#################################

echo "AERO --- Sudo is required for apt usage"
sudo -v

# Keep alive existing `sudo` time stamp until the script has finished.
while true; do sudo -n true; sleep 60; kill -0 "$$" || exit; done 2>/dev/null &

echo "AERO --- Creating temporary work directory"
WORK_DIR=`mktemp -d`
if [[ ! "$WORK_DIR" || ! -d "$WORK_DIR" ]]; then
  echo "AERO --- Could not create temporary work directory"
  exit 1
fi

sudo chown -R "$USER" "$WORK_DIR"

echo "AERO --- Temporary work dir: ${WORK_DIR}"

function cleanup() {
  rm -rf "$WORK_DIR" || { echo "AERO --- Failed to remove temporary work directory, but this is okay, continuing..." }
}

# on exit signal, clean up
trap cleanup EXIT

### main

echo "AERO --- Installing requirements"

echo "AERO --- Getting Emacs source"
git clone https://git.savannah.gnu.org/git/emacs.git "$WORK_DIR" || { echo "AERO --- Failed to clone repository"; exit 1; }
cd "$WORK_DIR"

sudo apt update || { echo "AERO --- Failed to update apt"; exit 1; }

GCC_VERSION=$(gcc -dumpversion | cut -d. -f1)
MULTIARCH=$(gcc -print-multiarch)

libs=(
  autoconf
  build-essential
  git
  gnutls-bin
  libgccjit0
  libgccjit-${GCC_VERSION}-dev
  libgif-dev
  libglib2.0-dev
  libgnutls30
  libgtk-3-dev
  libgtk-4-dev
  libjansson-dev
  libjpeg-dev
  libncurses-dev
  libpng-dev
  libsqlite3-dev
  libtiff5-dev
  libtree-sitter-dev
  libwayland-dev
  libx11-dev
  libxkbcommon-dev
  libxml2-dev
  libxpm-dev
  texinfo
  wayland-protocols
)
sudo apt install -y ${libs[@]}

if [[ $? -ne 0 ]]; then
  print "Error: Apt install failed, check the output above for details"
  exit 1
fi

echo "AERO --- Done with requirements"

echo "AERO --- Configuring Emacs build in directory:"
pwd

# Configure our installation
#
# See https://git.savannah.gnu.org/cgit/emacs.git/tree/plain/INSTALL for latest info
#
# PKG_CONFIG_PATH must be set otherwise configure will fail to find some libraries.
#
# --with-native-compilation: enables ahead-of-time native compilation [this is SLOW up front]
# --with-json: enables native JSON support
# --with-threads: enables support for threads for elisp libraries
# --with-compress-install: compresses installation files to save space
# --with-modules: enables dynamic modules
# --with-tree-sitter: enables tree-sitter support
# --with-gnutls=ifavailable: enables gnutls support if they're already available
# --with-pgtk: builds GTK on the native Wayland backend instead of X11/XWayland
#   (fixes frame-resize ghosting under a Wayland compositor, see thornlog
#   b8771609-f7fb-4f78-bf4c-d8277027cda9)
# --without-mailutils: disables mailutils support which we don't use
# --without-pop: disables pop support, which is insecure and unused
# CFLAGS: enables CPU optimizations, using native architecture

export PKG_CONFIG_PATH=/usr/lib/${MULTIARCH}/pkgconfig:/usr/share/pkgconfig
./autogen.sh && ./configure --with-native-compilation=aot --with-json --with-threads --with-compress-install --with-modules --with-tree-sitter --with-gnutls=ifavailable --with-pgtk --without-mailutils --without-pop CFLAGS="-O3 -mtune=native -march=native -fomit-frame-pointer"

if [[ $? -ne 0 ]]; then
  print "Error: Configure failed, check the output above for details"
  exit 1
fi

# Verify that configure worked, sometimes it doesn't
if [[ ! -e "${WORK_DIR}/Makefile" ]]; then
  echo "Error: Configure script failed to create Makefile in ${WORK_DIR}. Contents of the directory:"
  exit 1
fi

echo "AERO --- Building Emacs"
make -j12 || { echo "AERO --- Failed to build Emacs"; exit 1; }
echo "AERO --- Installing Emacs"
sudo make install || { echo "AERO --- Failed to install Emacs"; exit 1; }

# Earlier builds lacked --with-pgtk, so a GDK_BACKEND=x11 override was
# forced via a systemd user drop-in to paper over XWayland resize ghosting.
# Now that pgtk gives a native Wayland backend, drop that override so GTK
# autodetects Wayland instead of being pinned to X11.
if [[ -f "$HOME/.config/systemd/user/emacs.service.d/override.conf" ]]; then
  echo "AERO --- Removing stale GDK_BACKEND=x11 override (pgtk build no longer needs it)"
  rm -f "$HOME/.config/systemd/user/emacs.service.d/override.conf"
  systemctl --user daemon-reload 2>/dev/null
fi

# `sudo make install` above reinstalls the upstream emacs.desktop and
# emacsclient.desktop fresh every build, which duplicates the custom
# aero-emacs.desktop entry (`make install-linux` copies) in app search under
# the same "Emacs" name. Hide the stock ones so only the custom launcher shows
# up; emacsclient.desktop ("Emacs (Client)") isn't a separate real option
# here since aero-emacs.desktop already handles client/daemon startup.
echo "AERO --- Hiding stock emacs*.desktop entries from app search (duplicates of aero-emacs.desktop)"
for f in /usr/local/share/applications/emacs.desktop /usr/local/share/applications/emacsclient.desktop; do
  if [[ -f "$f" ]] && ! grep -q '^NoDisplay=' "$f"; then
    echo "NoDisplay=true" | sudo tee -a "$f" > /dev/null
  fi
done

echo "AERO --- Cleaning up"
cleanup
echo "AERO --- Done"
