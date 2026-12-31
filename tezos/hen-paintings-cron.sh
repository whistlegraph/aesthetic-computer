#!/bin/bash
# Jasellite runs one pinned copy, independent of the podcast's git updates.
set -eu
umask 077
export PATH="/usr/local/bin:/usr/bin:/bin"
state="$HOME/.local/share/ac/hen-paintings"
cd "$state"
exec 9>"$state/poll.lock"
flock -n 9 || exit 0
exec >>"$state/poll.log" 2>&1
date -u '+%FT%TZ poll'
test -s tezos/out/hen-paintings/.watermark || { echo 'Missing watermark. Poll stopped.'; exit 1; }
set -a
. "$HOME/.config/ac/tezos-daily.env"
set +a
export HEN_PAINTING_LIST=1
exec node tezos/hen-paintings.mjs poll --handle jeffrey --price 5 --editions 1
