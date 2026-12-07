#!/bin/sh
set -eu
umask 077
cd "$(dirname "$0")/../.."
state="$HOME/.local/state/aesthetic-computer/at-space"
mkdir -p "$state"
if [ ! -s "$state/catalog-session.json" ]; then exit 0; fi
# A manual backfill and the five-minute job share the same snapshot-to-write lock.
lock="$state/artwork.pid"
if ! /usr/bin/shlock -p "$$" -f "$lock"; then exit 0; fi
snapshot=""
trap 'rm -f "$lock" "$snapshot"' EXIT
trap 'exit 1' HUP INT TERM
snapshot=$(mktemp "$state/artwork.XXXXXXXX")
ssh -o BatchMode=yes -o ConnectTimeout=10 -i aesthetic-computer-vault/home/.ssh/id_rsa root@lith.aesthetic.computer \
  'cd /opt/ac/system && node --env-file=.env --input-type=module' < at/space/export-public.mjs > "$snapshot"
node at/space/sync.mjs "$snapshot" --apply
