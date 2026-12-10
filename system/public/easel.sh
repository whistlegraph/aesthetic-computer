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
#   4. if ~/.local/bin is not on your PATH, adds it for the shell you ran this
#      from and says where: fish_add_path in fish, otherwise one marked line in
#      ~/.zshrc, ~/.bashrc (~/.bash_profile on a Mac) or ~/.profile.
#      AESEL_NO_MODIFY_PATH=1 leaves your shell alone and prints the line.
#   5. on a terminal, says each step in plain words and offers to open Aesel
#      then and there; ? there shows the details (versions, folders, seconds)
#   6. tells aesthetic.computer each step it reaches, so an install that fails
#      is one we can see and fix (see `report` below for exactly what is sent;
#      AESEL_NO_REPORT=1 or DO_NOT_TRACK=1 sends nothing)
#   7. on a terminal, says two short lines aloud, in a female voice where the
#      system has one (see `speak` below); AESEL_QUIET=1 keeps it silent
#
# It writes nothing outside your home folder, asks for no privileges, and runs
# no `sudo`. If you would rather not pipe a script into a shell — a reasonable
# position — save it, read it, and run it: it is deliberately short enough to
# read in a few minutes.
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

# --- look ------------------------------------------------------------------
# On a terminal: colour, the donkey at his easel, and each step drawn while it
# runs, then ticked. In a log or a pipe: the same steps as plain lines.
# NO_COLOR keeps the layout and drops the colour.
LIVE=0
[ -t 1 ] && [ "${TERM:-dumb}" != dumb ] && LIVE=1
case "${LC_ALL:-${LC_CTYPE:-${LANG:-}}}" in
  *[Uu][Tt][Ff]-8*|*[Uu][Tt][Ff]8*) OK='✓' NO='✗' WAIT='○' DOT='·'
    H='─' V='│' TL='┌' TJ='┬' TR='┐' ML='├' MJ='┴' MX='┼' MR='┤' BL='└' BR='┘' ;;
  *) OK='+' NO='x' WAIT='-' DOT='-'
    H='-' V='|' TL='+' TJ='+' TR='+' ML='+' MJ='+' MX='+' MR='+' BL='+' BR='+' ;;
esac
ESC=$(printf '\033')
OFF='' BOLD='' DIM='' GREEN='' RED='' PURPLE='' PINK='' YELLOW='' ORANGE='' KEYCAP=''
if [ "$LIVE" = 1 ] && [ -z "${NO_COLOR:-}" ]; then
  OFF="$ESC[0m" BOLD="$ESC[1m" DIM="$ESC[2m"
  # aesel.app's purple and pink, at a middle lightness that reads on dark and
  # light terminals alike, and the TUI's orange for the dot in Aesthetic.Computer.
  case "${COLORTERM:-}" in
    truecolor|24bit)
      PURPLE="$ESC[38;2;160;118;190m" PINK="$ESC[38;2;216;92;158m" GREEN="$ESC[38;2;96;170;96m"
      RED="$ESC[38;2;214;84;84m" YELLOW="$ESC[38;2;232;182;40m" ORANGE="$ESC[38;2;255;135;40m"
      KEYCAP="$ESC[1m$ESC[48;2;216;92;158m$ESC[38;2;34;27;43m" ;;
    *)
      PURPLE="$ESC[38;5;140m" PINK="$ESC[38;5;169m" GREEN="$ESC[38;5;71m"
      RED="$ESC[38;5;167m" YELLOW="$ESC[38;5;178m" ORANGE="$ESC[38;5;208m"
      KEYCAP="$ESC[1m$ESC[48;5;169m$ESC[38;5;16m" ;;
  esac
fi

say() { printf '%s\n' "$*"; }
# A key to press, as a keycap: dark on the pink, padded. Plain without colour.
cap() { if [ -n "$KEYCAP" ]; then printf '%s %s %s' "$KEYCAP" "$1" "$OFF"; else printf '%s' "$1"; fi; }

# --- voice -----------------------------------------------------------------
# On a terminal the installer says when it starts and when Aesel is ready, in
# a female voice: Samantha on a Mac; on Linux speech-dispatcher's female voice,
# else espeak-ng's or espeak's. It speaks in the background, so the install
# never waits on it, and stays silent with no terminal, in CI, with
# AESEL_QUIET=1, or when the system has no speech. (/usr/bin/say by its path:
# the say above is this script's own printing.)
VOICE=""
if [ "$LIVE" = 1 ] && [ -z "${CI:-}" ] && { [ -z "${AESEL_QUIET:-}" ] || [ "$AESEL_QUIET" = 0 ]; }; then
  if [ "$(uname -s)" = Darwin ] && [ -x /usr/bin/say ]; then
    if /usr/bin/say -v '?' 2>/dev/null | grep -q '^Samantha '; then VOICE=samantha; else VOICE=mac; fi
  elif command -v spd-say >/dev/null 2>&1; then VOICE=spd
  elif command -v espeak-ng >/dev/null 2>&1; then VOICE=espeak-ng
  elif command -v espeak >/dev/null 2>&1; then VOICE=espeak
  fi
fi
speak() {
  case "$VOICE" in
    samantha) (/usr/bin/say -v Samantha "$1" >/dev/null 2>&1 &) ;;
    mac) (/usr/bin/say "$1" >/dev/null 2>&1 &) ;;
    spd) (spd-say -t female1 "$1" >/dev/null 2>&1 &) ;;
    espeak-ng) (espeak-ng -v en-us+f3 "$1" >/dev/null 2>&1 &) ;;
    espeak) (espeak -v en+f3 "$1" >/dev/null 2>&1 &) ;;
  esac
}
# ~ for the home folder: shorter, and it is how people write it.
tilde() { case "$1" in "$HOME"|"$HOME"/*) printf '~%s' "${1#"$HOME"}" ;; *) printf '%s' "$1" ;; esac; }
# Milliseconds, for the times shown. GNU date has %N; a Mac asks perl.
now_ms() {
  n=$(date +%s%N 2>/dev/null) || n=""
  case "$n" in
    ''|*N*) perl -MTime::HiRes=time -e 'printf "%d\n", time*1000' 2>/dev/null || echo $(( $(date +%s) * 1000 )) ;;
    *) echo $(( n / 1000000 )) ;;
  esac
}
STARTED_MS=$(now_ms)

STEP="" SAID=""
# step LABEL SAID — a step under way. On a terminal SAID, what it is doing in
# plain words, is drawn and then replaced (a second call for the same step
# redraws the line); LABEL names the step in the table and in a log.
step() {
  STEP="$1" SAID="$2"
  opentable
  [ "$LIVE" = 1 ] && printf '\r%s[2K  %s%s %s…%s' "$ESC" "$DIM" "$WAIT" "$2" "$OFF"
  return 0
}
# On a terminal each finished step is ticked in plain words, as for someone at
# their first terminal; the numbers wait behind ? at the end (STATS). There,
# and in a log or a pipe, the finished steps make a table: step, what it gave,
# where, and seconds. The seconds are cut from one clock in tenths (each row is
# the running total shown so far, minus the rows above it), so the rows add up
# to the total under them. Where is left out on a terminal narrower than the
# table. Behind ? the table is ruled, its columns lined up between lines (BOX);
# in a log or a pipe it stays plain rows. WW is the where column's width.
WIDE=1 SHOWN=0 BOX=0 TABLE=0 WW=34 LATER="" STATS=""
[ "$LIVE" = 1 ] && BOX=1
rep() { i=0; while [ "$i" -lt "$2" ]; do printf '%s' "$1"; i=$((i + 1)); done; }
# rule LEFT JOIN LAST RIGHT — a line across the table: JOIN between the first
# columns (a plain line where the total's row runs them together), LAST before
# the seconds.
rule() {
  printf '  %s%s' "$DIM" "$1"; rep "$H" 13; printf '%s' "$2"; rep "$H" 17
  if [ "$WIDE" = 1 ]; then printf '%s' "$2"; rep "$H" $((WW + 2)); fi
  printf '%s' "$3"; rep "$H" 9; printf '%s%s\n' "$4" "$OFF"
}
# The table's top line, once, before its first row.
opentable() {
  [ "$BOX" = 1 ] && [ "$TABLE" = 0 ] || return 0
  STATS="$(rule "$TL" "$TJ" "$TJ" "$TR")
"; TABLE=1
}
# A line that belongs under the table: said there on a terminal, here in a log.
note() { if [ "$BOX" = 1 ]; then LATER="$LATER$1
"; else say "$1"; fi; }
# A line everyone needs: said now on a terminal too, not only behind ?.
tell() { [ "$BOX" = 1 ] && say "$1"; note "$1"; }
# What a finished step did, in plain words.
did() {
  case "$1" in
    node) case "$NODE_HOW" in fetched*) printf 'Downloaded Node, which Aesel runs on' ;; *) printf 'Found Node, which Aesel runs on' ;; esac ;;
    aesel) printf 'Downloaded Aesel' ;;
    commands) printf 'Added the %saesel%s command' "$PINK" "$OFF" ;;
    path) printf 'Told your terminal where to find it' ;;
    *) printf '%s' "$1" ;;
  esac
}
tenths() { printf '%d.%d' $(( $1 / 10 )) $(( $1 % 10 )); }
clip() { printf '%s' "$2" | awk -v n="$1" '{ print (length($0) > n ? "..." substr($0, length($0) - n + 4) : $0) }'; }
# ok LABEL VALUE [WHERE] — the step done, ticked, with its time.
ok() {
  lap=$(( ($(now_ms) - STARTED_MS + 50) / 100 - SHOWN ))
  [ "$lap" -ge 0 ] || lap=0
  SHOWN=$(( SHOWN + lap ))
  [ "$LIVE" = 1 ] && printf '\r%s[2K' "$ESC"
  if [ "$BOX" = 1 ]; then
    opentable
    STATS="$STATS$(
      printf '  %s%s%s %s%s%s %-9s %s%s%s %-15s %s%s%s ' "$DIM" "$V" "$OFF" "$GREEN" "$OK" "$OFF" "$1" "$DIM" "$V" "$OFF" "$(clip 15 "$2")" "$DIM" "$V" "$OFF"
      [ "$WIDE" = 1 ] && printf "%s%-${WW}s %s%s " "$DIM" "$(clip "$WW" "${3:-}")" "$V" "$OFF"
      printf '%5s s %s%s%s' "$(tenths "$lap")" "$DIM" "$V" "$OFF")
"
    printf '  %s%s%s %s\n' "$GREEN" "$OK" "$OFF" "$(did "$1")"
  else
    printf '  %s%s%s %-9s %-15s ' "$GREEN" "$OK" "$OFF" "$1" "$(clip 15 "$2")"
    [ "$WIDE" = 1 ] && printf '%s%-34s%s ' "$DIM" "$(clip 34 "${3:-}")" "$OFF"
    printf '%5s s\n' "$(tenths "$lap")"
  fi
  STEP="" SAID=""
}
# The total, under the seconds column.
total() {
  if [ "$BOX" = 1 ]; then
    span=30; [ "$WIDE" = 1 ] && span=$((span + WW + 3))
    STATS="$STATS$(rule "$ML" "$MJ" "$MX" "$MR")
$(printf "  %s%s%${span}s %s%s %s%5s s%s %s%s%s" "$DIM" "$V" total "$V" "$OFF" "$BOLD" "$(tenths "$SHOWN")" "$OFF" "$DIM" "$V" "$OFF")
$(rule "$BL" "$H" "$MJ" "$BR")
$LATER"; TABLE=2
  elif [ "$WIDE" = 1 ]; then printf '  %s%62s%s %s%5s s%s\n' "$DIM" total "$OFF" "$BOLD" "$(tenths "$SHOWN")" "$OFF"
  else printf '  %s%27s%s %s%5s s%s\n' "$DIM" total "$OFF" "$BOLD" "$(tenths "$SHOWN")" "$OFF"; fi
}
die() {
  report fail false "$*"
  speak "The install stopped. The reason is on screen."
  # On a terminal, in the words the step was drawn in.
  if [ "$LIVE" = 1 ]; then
    printf '\r%s[2K  %s%s%s %s stopped here:\n    %s\n\n' "$ESC" "$RED" "$NO" "$OFF" "${SAID:-The install}" "$*" >&2
    exit 1
  fi
  printf '  %s%s%s %-9s %s\n\n' "$RED" "$NO" "$OFF" "${STEP:-install}" "$*" >&2
  exit 1
}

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

# --- hello -----------------------------------------------------------------
# The donkey is the letterhead at the top of every Aesel thread: mascot.mjs's
# TILE, 2x2 pixels to a quadrant character, with the same cell rule as
# render.mjs (the eye is a black glyph on fur; a solid cell sets its own
# background so no seam shows). updates.test.mjs checks the two still match.
# The title sits beside him when there is room and under him when there is not.
TITLE="${BOLD}${PURPLE}Ae5el${OFF}${PINK}tui${OFF}${DIM} terminal user interface${OFF}"
LEDE="Make and host MIMEs easily, for free${PINK}*${OFF}!"
ASTERISK="aesel.app/#allowance"
if [ "$LIVE" = 1 ]; then
  COLS=$(stty size 2>/dev/null </dev/tty | cut -d' ' -f2) || COLS=""
  case "$COLS" in ''|*[!0-9]*) COLS=80 ;; esac
  [ "$COLS" -ge 74 ] || WIDE=0
  # Ruled, the table is 48 columns and the where column; it narrows to fit.
  if [ "$BOX" = 1 ]; then WW=$((COLS - 50)); [ "$WW" -le 34 ] || WW=34; [ "$WW" -ge 16 ] && WIDE=1 || WIDE=0; fi
  F='' K='' E='' BF='' BK='' BE='' BD='' O=''
  if [ -n "$OFF" ]; then
    BD="$ESC[49m" O="$OFF"
    case "${COLORTERM:-}" in
      truecolor|24bit) F="$ESC[38;2;120;112;165m" K="$ESC[38;2;200;30;100m" E="$ESC[38;2;0;0;0m"
        BF="$ESC[48;2;120;112;165m" BK="$ESC[48;2;200;30;100m" BE="$ESC[48;2;0;0;0m" ;;
      *) F="$ESC[38;5;97m" K="$ESC[38;5;161m" E="$ESC[38;5;16m"
        BF="$ESC[48;5;97m" BK="$ESC[48;5;161m" BE="$ESC[48;5;16m" ;;
    esac
  fi
  T0="${BD}       ${F}▌▌  ${BF}${K}▛▀▀▀▜${BD} ${O}"
  T1="${BD}       ${BF}${E}▗${F}██${BD} ${BF}${K}▌${F}███${BK}${F}▌${BD} ${O}"
  T2="${BD} ${F}▐${BF}██████${BD}▌  ${BF}${K}▙${BK}${F}▀▀▀▘${BD} ${O}"
  T3="${BD} ${F}▘${BF}██████${BD}▌  ${K}▗▘ ▝▖ ${O}"
  T4="${BD}  ${F}▘▘   ▘▘  ${K}▝   ▘ ${O}"
  # Beside him: the title, the slogan and its fine print.
  FOOT="" R1="" R2="" R3="" R4=""
  [ -z "$ASTERISK" ] || FOOT="${DIM}* $ASTERISK${OFF}"
  [ "$COLS" -lt 70 ] || R1="$TITLE" R2="$LEDE" R3="$FOOT"
  say ""
  printf '  %s\n' "$T0"
  printf '  %s  %s\n' "$T1" "$R1" "$T2" "$R2" "$T3" "$R3" "$T4" "$R4"
  if [ "$COLS" -lt 70 ]; then
    say ""; say "  $TITLE"; say "  $LEDE"
    [ -z "$FOOT" ] || say "  $FOOT"
  fi
  # Then what is about to happen, in plain words, for someone at their first
  # terminal, and what it tells Aesthetic.Computer, with the way to say no.
  say ""
  say "  Hi! This puts Aesel on your computer. It usually takes a few"
  say "  seconds, and it never asks for your password."
  if [ "$REPORT" = 1 ]; then
    say "  ${DIM}It tells Aesthetic${OFF}${ORANGE}.${OFF}${DIM}Computer how the install goes, so a broken${OFF}"
    say "  ${DIM}one can be fixed. AESEL_NO_REPORT=1 turns that off.${OFF}"
  fi
  say ""
else
  say ""
  say "  Aesel — the Aesthetic.Computer terminal editor"
  [ "$REPORT" = 1 ] && say "  (reports its steps to Aesthetic.Computer to catch failed installs; AESEL_NO_REPORT=1 skips)"
  say ""
fi
speak "Installing Aesel."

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
  GETTER=curl
  fetch() { curl -fsSL "$1" -o "$2"; }
elif command -v wget >/dev/null 2>&1; then
  GETTER=wget
  fetch() { wget -qO "$2" "$1"; }
else
  die "Need curl or wget to download Aesel."
fi

TMP=$(mktemp -d 2>/dev/null || mktemp -d -t aesel)
# Leave nothing behind on any exit path, including a failed download, and the
# terminal as it was (TTY_WAS holds its settings while the last question
# reads a single key).
TTY_WAS=""
trap 'rm -rf "$TMP"; [ -z "$TTY_WAS" ] || stty "$TTY_WAS" </dev/tty 2>/dev/null' EXIT INT TERM
report start true

step node "Checking for Node, which Aesel runs on"
# One run of node per candidate: its version answers both questions.
node_ok() {
  NODE_V=$("$1" -v 2>/dev/null) || return 1
  n_major=${NODE_V#v}; n_major=${n_major%%.*}
  [ "$n_major" -ge "$MIN_NODE" ] 2>/dev/null
}
NODE="" NODE_V="" NODE_NOTE=""
if command -v node >/dev/null 2>&1 && node_ok node; then
  NODE=$(command -v node)
  NODE_HOW=path
  NODE_NOTE="found, $(tilde "$NODE")"
elif [ -x "$NODE_HOME/bin/node" ] && node_ok "$NODE_HOME/bin/node"; then
  NODE="$NODE_HOME/bin/node"
  NODE_HOW=kept
  NODE_NOTE="kept, $(tilde "$NODE_HOME")"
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
  [ "$LIVE" = 1 ] && printf '\r%s[2K' "$ESC"
  step node "Downloading Node, which Aesel runs on"
  DIST="https://nodejs.org/dist/latest-v$NODE_LINE.x"
  fetch "$DIST/SHASUMS256.txt" "$TMP/SHASUMS256.txt" || die "Could not reach nodejs.org."
  line=$(grep " node-v[0-9.]*-$os-$arch.tar.gz\$" "$TMP/SHASUMS256.txt" | head -n 1)
  [ -n "$line" ] || die "nodejs.org has no Node $NODE_LINE build for $os-$arch."
  sum=${line%% *}
  file=${line##* }
  # sha256sum first: macOS has one in /sbin too, and its shasum, a Perl
  # script, is slow enough to hold up the whole stream.
  if command -v sha256sum >/dev/null 2>&1; then sha256() { sha256sum; }
  elif command -v shasum >/dev/null 2>&1; then sha256() { shasum -a 256; }
  else die "Need shasum or sha256sum to check the Node download."; fi
  if [ "$GETTER" = curl ]; then stream() { curl -fsSL "$1"; }; else stream() { wget -qO- "$1"; }; fi
  # Downloaded, checksummed and unpacked at once: the bytes go through tee to
  # the checksum and to tar together, so the step takes as long as the slowest
  # of the three, not all three in a row (on a Mac, about 2 s rather than 2.9). It is unpacked into the scratch folder only, nothing in it runs
  # before the checksum matches, and a mismatch throws it away. Only what Aesel
  # runs is unpacked: node, and npm beside it for `!npm …` in a session; the C
  # headers (64 MB) and the manuals stay packed.
  mkdir -p "$TMP/node"
  mkfifo "$TMP/node.fifo"
  sha256 <"$TMP/node.fifo" >"$TMP/node.sha" &
  sha_pid=$!
  base=${file%.tar.gz}
  stream "$DIST/$file" | tee "$TMP/node.fifo" \
    | tar -xzf - -C "$TMP/node" --strip-components 1 "$base/bin" "$base/lib" "$base/LICENSE" \
    || die "Could not download and unpack $DIST/$file"
  wait "$sha_pid" || die "Could not check the Node download."
  got=$(cat "$TMP/node.sha")
  [ "${got%% *}" = "$sum" ] || die "The Node download failed its checksum."
  mkdir -p "$(dirname "$NODE_HOME")"
  rm -rf "$NODE_HOME.old"
  [ -d "$NODE_HOME" ] && mv "$NODE_HOME" "$NODE_HOME.old"
  mv "$TMP/node" "$NODE_HOME"
  rm -rf "$NODE_HOME.old"
  NODE="$NODE_HOME/bin/node"
  # The version is in the file's name. Asking node itself would wait while
  # macOS checks a program it has never seen run (about 1.5 s); that first run
  # happens in the background instead, while the rest installs.
  NODE_V=${file#node-}; NODE_V=${NODE_V%%-*}
  ("$NODE" -v >/dev/null 2>&1 &) || :
  NODE_HOW=fetched
  NODE_NOTE="fetched, $(tilde "$NODE_HOME")"
fi
NODE_HOW="$NODE_HOW $NODE_V"
report node true
ok node "$NODE_V" "$NODE_NOTE"

# --- fetch -----------------------------------------------------------------
step aesel "Downloading Aesel"
fetch "$SITE/$TARBALL" "$TMP/aesel.tar.gz" || die "Could not download $SITE/$TARBALL"
SIZE=$(wc -c <"$TMP/aesel.tar.gz" | awk '{ printf "%.1f MB", $1 / 1048576 }')
report download true

# --- install ---------------------------------------------------------------
# Unpack beside the target and swap, so an interrupted install cannot leave a
# half-written Aesel where a working one used to be.
step aesel "Unpacking Aesel"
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
VERSION=$(sed -n 's/.*"version"[[:space:]]*:[[:space:]]*"\([^"]*\)".*/\1/p' "$PREFIX/package.json" 2>/dev/null | head -n 1)
[ -n "$VERSION" ] || VERSION="?"
ok aesel "$VERSION" "$SIZE, $(tilde "$PREFIX")"

step commands "Adding the aesel command"
chmod +x "$PREFIX/bin/easel" "$PREFIX/bin/aesel" "$PREFIX/bin/easel-desktop" "$PREFIX/bin/a" "$PREFIX/bin/aes"
ln -sfn "$PREFIX/bin/easel" "$BIN/easel"
ln -sfn "$PREFIX/bin/aesel" "$BIN/aesel"
[ -n "$A_HOLDER" ] || ln -sfn "$PREFIX/bin/a" "$BIN/a"
ln -sfn "$PREFIX/bin/aes" "$BIN/aes"
ln -sfn "$PREFIX/bin/easel" "$BIN/ac"
report links true
if [ -n "$A_HOLDER" ]; then
  ok commands "aesel aes" "$(tilde "$BIN")"
  note "                ${DIM}\`a\` is taken here ($(tilde "$A_HOLDER")), so Aesel left it alone${OFF}"
else
  ok commands "aesel aes a" "$(tilde "$BIN")"
fi

# --- path ------------------------------------------------------------------
# The check is on the literal directory rather than `command -v`, so a stale
# hash table cannot fake it. The shell that gets the line is the one this was
# typed into (the parent of this sh), falling back to the login shell.
case ":$PATH:" in
  *":$BIN:"*) ON_PATH=1 ;;
  *) ON_PATH=0 ;;
esac
HOST=$(ps -o comm= -p "$PPID" 2>/dev/null || true)
HOST=${HOST##*/}; HOST=${HOST#-}
case "$HOST" in fish|zsh|bash|sh|dash|ksh|mksh|ash) ;; *) HOST=$SHELL_NAME ;; esac
# fish keeps PATH in a universal variable, which every open fish picks up at
# its next prompt; other shells read the line when a new terminal opens.
NOW=0 LEFT=0
if [ "$ON_PATH" = 0 ]; then
  if [ "$BIN" = "$HOME/.local/bin" ]; then PATH_LINE='export PATH="$HOME/.local/bin:$PATH"'
  else PATH_LINE="export PATH=\"$BIN:\$PATH\""; fi
  case "$HOST" in
    zsh) RC="${ZDOTDIR:-$HOME}/.zshrc" ;;
    bash) if [ "$(uname -s)" = Darwin ]; then RC="$HOME/.bash_profile"; else RC="$HOME/.bashrc"; fi ;;
    *) RC="$HOME/.profile" ;;
  esac
  step path "Telling your terminal where to find it"
  if [ -n "${AESEL_NO_MODIFY_PATH:-}" ] && [ "$AESEL_NO_MODIFY_PATH" != 0 ]; then
    [ "$LIVE" = 1 ] && printf '\r%s[2K' "$ESC"
    LEFT=1
    if [ "$HOST" = fish ]; then PATH_LINE="fish_add_path $(tilde "$BIN")"; fi
    tell "  ${YELLOW}!${OFF} path      $(tilde "$BIN") is not on your PATH; add it with:"
    tell "                $PATH_LINE"
  elif [ "$HOST" = fish ] && command -v fish >/dev/null 2>&1 && fish -c 'fish_add_path -- $argv[1]' "$BIN" >/dev/null 2>&1; then
    NOW=1
    ok path "fish" "fish_add_path, every terminal now"
  else
    if ! grep -qsF "$PATH_LINE" "$RC"; then
      printf '\n# Aesel (aesel.app)\n%s\n' "$PATH_LINE" >>"$RC"
    fi
    ok path "$(tilde "$RC")" "new terminals find aesel"
  fi
fi

# `aesel` is the name to give (macOS ships an `ac` of its own, login
# accounting at /usr/sbin/ac, that often answers first). Should something
# else answer to `aesel`, give the full path.
START=aesel
if [ "$NOW" = 0 ] && [ "$(command -v aesel 2>/dev/null)" != "$BIN/aesel" ]; then START=$(tilde "$BIN/aesel"); fi
report done true
total
say ""
# Stats for nerds: the table the steps made, what was left alone, and the
# machine as the report describes it.
nerds() {
  say "  ${BOLD}Stats for nerds${OFF}"
  printf '%s' "$STATS"
  r_said="nothing reported (AESEL_NO_REPORT)"
  [ "$REPORT" = 0 ] || r_said="reported as run $RUN"
  say "  ${DIM}$OS_NAME $ARCH_NAME $DOT $HOST $DOT $r_said${OFF}"
  say ""
}
# One key, straight from the terminal: Enter opens Aesel, ? shows the stats,
# anything else finishes. The terminal's settings come back right after (and
# from the trap, should the script be stopped while it waits).
key() {
  TTY_WAS=$(stty -g </dev/tty 2>/dev/null) || TTY_WAS=""
  if [ -n "$TTY_WAS" ] && stty -icanon -echo min 1 time 0 </dev/tty 2>/dev/null; then
    KEY=$(dd bs=1 count=1 2>/dev/null </dev/tty) || KEY=q
    # The rest of a key that sends several bytes (an arrow) goes too, rather
    # than turning up at the shell's prompt.
    stty min 0 time 1 </dev/tty 2>/dev/null && dd bs=64 count=1 >/dev/null 2>&1 </dev/tty || :
    stty "$TTY_WAS" </dev/tty 2>/dev/null || :
    TTY_WAS=""
  else
    TTY_WAS=""
    read -r KEY </dev/tty || KEY=q
  fi
}
# On a terminal, the next step is one key away; with no terminal to ask (a
# crawler, a container build) it just ends.
if [ "$LIVE" = 1 ] && [ -z "${CI:-}" ] && (exec </dev/tty) 2>/dev/null; then
  ask() {
    printf '  %sReady!%s Press %s to open Aesel, or %s to finish here.\n' "$BOLD" "$OFF" "$(cap Enter)" "$(cap q)"
    printf '  %sCurious how that went?%s %s %sshows the stats for nerds.%s ' "$DIM" "$OFF" "$(cap '?')" "$DIM" "$OFF"
  }
  ask
  speak "Aesel is ready. Press Enter to open it."
  KEY=q
  key
  while [ "$KEY" = '?' ]; do
    printf '\n\n'; nerds; ask; key
  done
  printf '\n'
  if [ -z "$KEY" ]; then
    # The donkey was just drawn above, so Aesel's door skips its own.
    AESEL_GREETED=1 "$BIN/aesel" </dev/tty || :
  fi
  say ""
  if [ "$START" = aesel ]; then say "  Any time you want Aesel again, type ${PINK}aesel${OFF} and press Enter."
  elif [ "$LEFT" = 1 ]; then say "  To open Aesel again, type ${PINK}$START${OFF} and press Enter."
  else
    say "  To open Aesel again, open a new terminal window, type ${PINK}aesel${OFF}"
    say "  and press Enter. ${DIM}(In this window it is $START.)${OFF}"
  fi
else
  [ "$BOX" = 1 ] && nerds
  say "  Ready. Type ${PINK}$START${OFF} to start. Inside it, /login connects your"
  say "  Aesthetic${ORANGE}.${OFF}Computer @handle (or makes you one) and /help lists everything else."
fi
say ""
