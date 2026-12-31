#!/bin/bash
# Install and pair this account and one trusted SSH destination.
set -euo pipefail
peer=${1:?usage: pair-drop.sh ssh-alias}
[[ $peer =~ ^[a-zA-Z0-9_.@-]+$ && $peer != -* ]] || exit 2
cd "$(dirname "$0")"
remote() {
  ssh -oBatchMode=yes -oStrictHostKeyChecking=yes -oConnectTimeout=6 "$peer" "$@"
}
remote 'set -e; mkdir -p ~/.local/bin; f=$(mktemp ~/.local/bin/ac-drop.XXXXXX); cat > "$f"; chmod 700 "$f"; mv "$f" ~/.local/bin/ac-drop' < ac-drop
mkdir -p ~/.local/bin
install -m 700 ac-drop ~/.local/bin/ac-drop
here=$(~/.local/bin/ac-drop --identity)
there=$(remote '~/.local/bin/ac-drop --identity')
remote '~/.local/bin/ac-drop --allow' <<< "$here"
~/.local/bin/ac-drop --allow <<< "$there"
remote '~/.local/bin/ac-drop --target' <<< "$here"
~/.local/bin/ac-drop --target <<< "$there"
~/.local/bin/ac-drop --list
