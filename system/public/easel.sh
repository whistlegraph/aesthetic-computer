#!/bin/sh
# Aesel — the Aesthetic Computer terminal editor.
#
#   curl -fsSL https://aesel.app | sh
#
# aesel.app's home page carries this same script at its top, in an HTML
# comment (aesel/bin/site-installer.mjs puts it there); on its own it is
# https://aesthetic.computer/aesel.sh.
# (aesthetic.computer/easel.sh is this same script under the name it had first; the
# only difference is that it fetches easel.tar.gz, the same bytes as
# aesel.tar.gz under the old name.)
#
# What this does, in order, so that reading it takes less time than running it:
#
#   1. checks for Node 22+, and if there is none, fetches the official Node
#      build into ~/.local/share/aesel/node (checksum-verified)
#   2. downloads one tarball from aesthetic.computer and unpacks it to
#      ~/.local/share/aesel/app
#   3. links `aesel`, `aes`, `ac` and `easel` into ~/.local/bin, and `a` too
#      when nothing else on this machine answers to `a`
#   4. if ~/.local/bin is not on your PATH, says how to add it in your shell
#      (fish, zsh, bash or another); it edits no profile itself
#   5. names the command to run: `aesel` (the others are the same program)
#   6. tells aesthetic.computer each step it reaches, so an install that fails
#      is one we can see and fix (see `report` below for exactly what is sent;
#      AESEL_NO_REPORT=1 or DO_NOT_TRACK=1 sends nothing)
#
# It writes nothing outside your home folder, asks for no privileges, and runs
# no `sudo`. If you would rather not pipe a script into a shell — a reasonable
# position — save it, read it, and run it: it is deliberately short enough to
# read in a minute.
#
# POSIX sh on purpose: this has to run under dash, ash, and busybox, not only
# bash, and a login shell on a stripped container is the least forgiving place
# an install can land. Piped to bash it runs as is; piped to zsh it first asks
# zsh to behave like sh (zsh otherwise stops on a pattern that matches no
# file). fish cannot read it, but `curl … | sh` typed in fish works.
[ -n "${ZSH_VERSION-}" ] && emulate sh

set -eu

# AESEL_* first; EASEL_* is the same setting under the old name.
SITE="${AESEL_SITE:-${EASEL_SITE:-https://aesthetic.computer}}"
# Its own folder, not ~/.local/share/aesel itself: that is where history and
# transcripts live, and an install replaces its folder whole.
PREFIX="${AESEL_PREFIX:-${EASEL_PREFIX:-$HOME/.local/share/aesel/app}}"
BIN="${AESEL_BIN:-${EASEL_BIN:-$HOME/.local/bin}}"
TARBALL=easel.tar.gz
# Match the runtime APIs used by the desktop harness, including util.parseEnv.
MIN_NODE=22

say() { printf '%s\n' "$*"; }
die() { report fail false "$*"; printf '\n  %s\n\n' "$*" >&2; exit 1; }

# --- report ----------------------------------------------------------------
# Each step this reaches goes to aesthetic.computer/api/aesel-install, sent in
# the background so it never slows or fails the install: the step, whether it
# worked, a short detail (the message, when it fails), seconds so far, and the
# machine's broad shape — OS, processor, the name of your shell, how Node was
# found, whether `a` was free — under a random id for this one run. No account,
# host or user name goes with it, your home folder is written as ~, and
# anything but plain letters, digits and punctuation is dropped. Kept 35 days.
REPORT=1
[ -z "${AESEL_NO_REPORT:-}" ] || [ "${AESEL_NO_REPORT:-}" = 0 ] || REPORT=0
[ -z "${DO_NOT_TRACK:-}" ] || [ "${DO_NOT_TRACK:-}" = 0 ] || REPORT=0
case "$SITE" in https://*) ;; *) REPORT=0 ;; esac
plain() { printf '%s' "$1" | sed "s|$HOME|~|g" | tr -cd 'A-Za-z0-9 ._:/~+@,()=-' | cut -c1-200; }
RUN=$(od -An -N8 -tx1 /dev/urandom 2>/dev/null | tr -cd '0-9a-f')
[ ${#RUN} -ge 8 ] || RUN="t$(date +%s)p$$"
STARTED=$(date +%s)
OS_NAME=$(plain "$(uname -s 2>/dev/null)")
ARCH_NAME=$(plain "$(uname -m 2>/dev/null)")
SHELL_NAME=$(plain "${SHELL##*/}")
VIA="${AESEL_VIA:-script}"
report() {
  [ "$REPORT" = 1 ] || return 0
  r_body="{\"run\":\"$RUN\",\"step\":\"$1\",\"ok\":$2,\"detail\":\"$(plain "${3:-}")\",\"at\":$((($(date +%s) - STARTED) * 1000)),\"version\":\"$(plain "${VERSION:-}")\",\"os\":\"$OS_NAME\",\"arch\":\"$ARCH_NAME\",\"shell\":\"$SHELL_NAME\",\"node\":\"$(plain "${NODE_HOW:-}")\",\"shortcut\":\"${SHORTCUT:-}\",\"via\":\"$(plain "$VIA")\"}"
  if command -v curl >/dev/null 2>&1; then
    (curl -fsS -m 5 -o /dev/null -H 'Content-Type: application/json' --data "$r_body" "$SITE/api/aesel-install" >/dev/null 2>&1 &) || :
  elif command -v wget >/dev/null 2>&1; then
    (wget -q -T 5 -O /dev/null --header='Content-Type: application/json' --post-data="$r_body" "$SITE/api/aesel-install" >/dev/null 2>&1 &) || :
  fi
}

say ""
say "  Aesel — the Aesthetic Computer terminal editor"
say ""
if [ "$REPORT" = 1 ]; then
  say "  Reporting each step to aesthetic.computer, to catch failed installs"
  say "  (AESEL_NO_REPORT=1 to skip)."
  say ""
fi

# --- node ------------------------------------------------------------------
# A Node new enough on PATH is used as is. Otherwise Aesel gets its own: the
# official build from nodejs.org, checked against its published SHA-256, in
# ~/.local/share/aesel/node. Only Aesel's launcher puts it on PATH; your shell
# and any other Node stay as they were.
NODE_HOME="${AESEL_NODE_HOME:-$(dirname "$PREFIX")/node}"
NODE_LINE="${AESEL_NODE_LINE:-24}"

# curl and wget are both common and neither is universal; accept whichever is
# here rather than making the user install one to install this.
if command -v curl >/dev/null 2>&1; then
  fetch() { curl -fsSL "$1" -o "$2"; }
elif command -v wget >/dev/null 2>&1; then
  fetch() { wget -qO "$2" "$1"; }
else
  die "Need curl or wget to download Aesel."
fi

TMP=$(mktemp -d 2>/dev/null || mktemp -d -t aesel)
# Leave nothing behind on any exit path, including a failed download.
trap 'rm -rf "$TMP"' EXIT INT TERM
report start true

node_major() { "$1" -p 'process.versions.node.split(".")[0]' 2>/dev/null || echo 0; }

NODE=""
if command -v node >/dev/null 2>&1 && [ "$(node_major node)" -ge "$MIN_NODE" ] 2>/dev/null; then
  NODE=$(command -v node)
  NODE_HOW=path
elif [ -x "$NODE_HOME/bin/node" ] && [ "$(node_major "$NODE_HOME/bin/node")" -ge "$MIN_NODE" ] 2>/dev/null; then
  NODE="$NODE_HOME/bin/node"
  NODE_HOW=kept
else
  case "$(uname -s)" in
    Darwin) os=darwin ;;
    Linux) os=linux ;;
    *) die "Aesel needs Node $MIN_NODE or newer. Install it from https://nodejs.org and run this again." ;;
  esac
  case "$(uname -m)" in
    x86_64|amd64) arch=x64 ;;
    arm64|aarch64) arch=arm64 ;;
    *) die "Aesel needs Node $MIN_NODE or newer. Install it from https://nodejs.org and run this again." ;;
  esac
  # nodejs.org publishes no musl (Alpine) builds.
  if [ "$os" = linux ] && ls /lib/ld-musl-* >/dev/null 2>&1; then
    die "Aesel needs Node $MIN_NODE or newer: apk add nodejs, then run this again."
  fi
  say "  Node $MIN_NODE+ not found; fetching Node $NODE_LINE for Aesel…"
  DIST="https://nodejs.org/dist/latest-v$NODE_LINE.x"
  fetch "$DIST/SHASUMS256.txt" "$TMP/SHASUMS256.txt" || die "Could not reach nodejs.org."
  line=$(grep " node-v[0-9.]*-$os-$arch.tar.gz\$" "$TMP/SHASUMS256.txt" | head -n 1)
  [ -n "$line" ] || die "nodejs.org has no Node $NODE_LINE build for $os-$arch."
  sum=${line%% *}
  file=${line##* }
  fetch "$DIST/$file" "$TMP/$file" || die "Could not download $DIST/$file"
  if command -v shasum >/dev/null 2>&1; then got=$(shasum -a 256 "$TMP/$file")
  elif command -v sha256sum >/dev/null 2>&1; then got=$(sha256sum "$TMP/$file")
  else die "Need shasum or sha256sum to check the Node download."; fi
  [ "${got%% *}" = "$sum" ] || die "The Node download failed its checksum."
  mkdir -p "$TMP/node"
  tar -xzf "$TMP/$file" -C "$TMP/node" --strip-components 1 || die "Could not unpack Node."
  mkdir -p "$(dirname "$NODE_HOME")"
  rm -rf "$NODE_HOME.old"
  [ -d "$NODE_HOME" ] && mv "$NODE_HOME" "$NODE_HOME.old"
  mv "$TMP/node" "$NODE_HOME"
  rm -rf "$NODE_HOME.old"
  NODE="$NODE_HOME/bin/node"
  NODE_HOW=fetched
fi
NODE_HOW="$NODE_HOW $("$NODE" -v 2>/dev/null || echo '?')"
report node true
say "  node $("$NODE" -v)  ($NODE)"

# --- fetch -----------------------------------------------------------------
say "  downloading…"
fetch "$SITE/$TARBALL" "$TMP/aesel.tar.gz" \
  || die "Could not download $SITE/$TARBALL"
report download true

# --- install ---------------------------------------------------------------
# Unpack beside the target and swap, so an interrupted install cannot leave a
# half-written Aesel where a working one used to be.
mkdir -p "$TMP/unpack"
tar -xzf "$TMP/aesel.tar.gz" -C "$TMP/unpack" || die "Could not unpack the download."
[ -f "$TMP/unpack/bin/easel" ] || die "That download does not look like Aesel."
report unpack true

# `aesel` is the command. `a` is a shortcut, taken only when nothing else here
# answers to it: a file in the bin folder that is not Aesel's, another `a` on
# PATH, or an alias or function in a shell profile. Prints the holder, or
# nothing when `a` is free or is already one of Aesel's own links.
a_holder() {
  a_link="$1/a"
  if [ -L "$a_link" ]; then
    case "$(readlink "$a_link")" in */aesel/*/a|*/easel/*/a|*/aesel/bin/a|*/easel/bin/a|*Aesel*.app/*/bin/a) return 0 ;; esac
  fi
  if [ -e "$a_link" ] || [ -L "$a_link" ]; then printf '%s' "$a_link"; return 0; fi
  a_found=$(command -v a 2>/dev/null || true)
  if [ -n "$a_found" ]; then printf '%s' "$a_found"; return 0; fi
  for a_rc in "$HOME/.zshrc" "$HOME/.bashrc" "$HOME/.bash_profile" "$HOME/.bash_aliases" "$HOME/.profile" "${XDG_CONFIG_HOME:-$HOME/.config}/fish/config.fish"; do
    if [ -f "$a_rc" ] && grep -Eq '^[[:space:]]*(alias a[=[:space:]]|a[[:space:]]*\(\)|function a([[:space:]]|$))' "$a_rc"; then
      printf 'an alias in %s' "$a_rc"; return 0
    fi
  done
  a_fish="${XDG_CONFIG_HOME:-$HOME/.config}/fish/functions/a.fish"
  if [ -f "$a_fish" ]; then printf '%s' "$a_fish"; fi
  return 0
}

mkdir -p "$(dirname "$PREFIX")" "$BIN"
A_HOLDER=$(a_holder "$BIN")
if [ -n "$A_HOLDER" ]; then SHORTCUT=taken; elif [ -L "$BIN/a" ]; then SHORTCUT=kept; else SHORTCUT=free; fi
rm -rf "$PREFIX.old"
[ -d "$PREFIX" ] && mv "$PREFIX" "$PREFIX.old"
mv "$TMP/unpack" "$PREFIX"
# Whatever the old folder held that a release does not ship comes along. An
# older easel.sh installed into the folder history was kept in, so a plain
# swap would take someone's history with it.
if [ -d "$PREFIX.old" ]; then
  for entry in "$PREFIX.old"/* "$PREFIX.old"/.[!.]*; do
    [ -e "$entry" ] || [ -L "$entry" ] || continue
    name=$(basename "$entry")
    [ -e "$PREFIX/$name" ] || [ -L "$PREFIX/$name" ] || mv "$entry" "$PREFIX/$name"
  done
fi
rm -rf "$PREFIX.old"

chmod +x "$PREFIX/bin/easel" "$PREFIX/bin/aesel" "$PREFIX/bin/easel-desktop" "$PREFIX/bin/a" "$PREFIX/bin/aes"
ln -sfn "$PREFIX/bin/easel" "$BIN/easel"
ln -sfn "$PREFIX/bin/aesel" "$BIN/aesel"
[ -n "$A_HOLDER" ] || ln -sfn "$PREFIX/bin/a" "$BIN/a"
ln -sfn "$PREFIX/bin/aes" "$BIN/aes"
ln -sfn "$PREFIX/bin/easel" "$BIN/ac"

VERSION=$("$NODE" -p "require('$PREFIX/package.json').version" 2>/dev/null || echo "?")
report links true
say "  installed Aesel $VERSION to $PREFIX"

# --- path ------------------------------------------------------------------
# Never edit a shell profile without saying so. The check is on the literal
# directory rather than `command -v`, so a stale hash table cannot fake it.
case ":$PATH:" in
  *":$BIN:"*) ON_PATH=1 ;;
  *) ON_PATH=0 ;;
esac

# The line differs by shell: fish keeps its own PATH, and macOS opens login
# shells, which read ~/.zprofile and ~/.bash_profile rather than the rc files.
if [ "$ON_PATH" = "0" ]; then
  say ""
  say "  $BIN is not on your PATH. To add it in ${SHELL_NAME:-your shell}, run:"
  say ""
  case "$SHELL_NAME" in
    fish) say "      fish_add_path $BIN" ;;
    zsh) say "      echo 'export PATH=\"$BIN:\$PATH\"' >> ~/.zprofile" ;;
    bash)
      if [ "$(uname -s)" = Darwin ]; then say "      echo 'export PATH=\"$BIN:\$PATH\"' >> ~/.bash_profile"
      else say "      echo 'export PATH=\"$BIN:\$PATH\"' >> ~/.bashrc"; fi ;;
    *) say "      export PATH=\"$BIN:\$PATH\"    (and the same line in your shell's profile)" ;;
  esac
  say ""
  say "  then open a new terminal — or run Aesel by its full path: $BIN/aesel"
fi

# `aesel` is the name to give (macOS ships an `ac` of its own, login
# accounting at /usr/sbin/ac, that often answers first). Should something
# else answer to `aesel`, give the full path.
START=aesel
[ "$(command -v aesel 2>/dev/null)" = "$BIN/aesel" ] || START="$BIN/aesel"

say ""
say "  Run  $START  to start. Inside it, /login connects your Aesthetic Computer"
say "  handle — or makes you one — and /help lists everything else."
if [ -n "$A_HOLDER" ]; then
  say ""
  say "  \`a\` is already taken here ($A_HOLDER), so Aesel left it alone."
  say "  \`aes\` is the short name to use instead."
elif [ -L "$BIN/a" ]; then
  say "  \`a\` is a shortcut for it."
fi
say ""
report done true
