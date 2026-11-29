#!/usr/bin/env bash
# Build the Emacs commit that rary needs into a private prefix.
# The script does not touch an Emacs that is already installed.
#
# Usage: scripts/install-emacs-canvas.sh [--prefix DIR] [--commit HASH]
#                                        [--jobs N] [--deps] [--print-config]
set -euo pipefail

# Emacs master with the canvas image type.  Master after commit
# c9f0656d47 (2026-11-21) shows a black canvas on Cairo builds (bug
# report sent to bug-gnu-emacs).  This commit draws correctly.
EMACS_COMMIT=0f36c102a857239f4d04364b64d48f800215bbbe
# Savannah refuses a fetch of one commit by its hash (HTTP 500), the
# GitHub mirror accepts it.
EMACS_REPO=https://github.com/emacs-mirror/emacs.git
# pgtk draws with Cairo.  No native compilation: it needs a libgccjit
# that matches the C compiler and doubles the build time, and the hot
# code of rary is in the Rust module.
CONFIGURE_OPTIONS=(--with-pgtk --with-modules --with-native-compilation=no
  --without-tree-sitter --with-xwidgets=no --with-libsystemd=no --with-gpm=no)
# Debian and Ubuntu packages for this build.
PACKAGES=(build-essential autoconf automake texinfo pkg-config git ca-certificates
  libgtk-3-dev libgnutls28-dev libxml2-dev libjpeg-dev libpng-dev libgif-dev
  libtiff-dev libwebp-dev librsvg2-dev libharfbuzz-dev libsqlite3-dev libgmp-dev
  libncurses-dev libdbus-1-dev)

prefix="$HOME/.local/opt/emacs-canvas"
commit=$EMACS_COMMIT
jobs=$(nproc 2>/dev/null || echo 2)
deps=no

die() { echo "install-emacs-canvas: $*" >&2; exit 1; }
say() { echo "install-emacs-canvas: $*" >&2; }  # stdout is only the binary path.

while [ $# -gt 0 ]; do
  case $1 in
    --prefix) prefix=$2; shift 2 ;;
    --commit) commit=$2; shift 2 ;;
    --jobs) jobs=$2; shift 2 ;;
    --deps) deps=yes; shift ;;
    --print-config) echo "$commit ${CONFIGURE_OPTIONS[*]}"; exit 0 ;;
    -h|--help) sed -n '2,6p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
    *) die "unknown option: $1" ;;
  esac
done
case $prefix in /*) ;; *) prefix="$PWD/$prefix" ;; esac

# Install the missing Debian packages with --deps, else name them and stop.
apt_need() {
  command -v dpkg-query >/dev/null || return 0  # Not Debian: configure reports.
  local missing=() p
  for p in "$@"; do
    dpkg-query -W -f='${db:Status-Status}' "$p" 2>/dev/null | grep -qx installed \
      || missing+=("$p")
  done
  [ ${#missing[@]} -eq 0 ] && return 0
  local sudo=; [ "$(id -u)" -eq 0 ] || sudo=sudo
  if [ $deps = yes ]; then
    say "install ${missing[*]}"
    $sudo apt-get update
    $sudo env DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends "${missing[@]}"
  else
    die "missing packages.  Run:
  $sudo apt-get install ${missing[*]}
or run this script again with --deps."
  fi
}

# With --deps, install the packages first: a cached prefix needs their
# shared libraries too.
[ $deps = no ] || apt_need "${PACKAGES[@]}"

emacs="$prefix/bin/emacs"
if [ -x "$emacs" ] && [ "$("$emacs" -Q --batch --eval '(princ emacs-repository-version)' 2>/dev/null)" = "$commit" ]; then
  say "$prefix already holds Emacs $commit"
  echo "$emacs"
  exit 0
fi

apt_need "${PACKAGES[@]}"

src="${XDG_CACHE_HOME:-$HOME/.cache}/rary/emacs-$commit"
mkdir -p "$src"
cd "$src"
if [ "$(git rev-parse HEAD 2>/dev/null)" != "$commit" ]; then
  say "fetch Emacs $commit from $EMACS_REPO (one commit, about 100 MB)"
  git init -q .
  git fetch --depth 1 "$EMACS_REPO" "$commit"
  git -c advice.detachedHead=false checkout -q FETCH_HEAD
fi

say "configure in $src"
[ -x configure ] || ./autogen.sh >/dev/null
./configure -q --prefix="$prefix" "${CONFIGURE_OPTIONS[@]}"

say "build with $jobs jobs"
make -s -j"$jobs"
make -s install

# The build is in the prefix now.  A new run fetches the source again.
cd /
rm -rf "$src"

"$emacs" -Q --batch --eval '(unless (image-type-available-p (quote canvas)) (kill-emacs 1))' \
  || die "$emacs has no canvas image type"
say "installed Emacs $commit in $prefix"
echo "$emacs"
