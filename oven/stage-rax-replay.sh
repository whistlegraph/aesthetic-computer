#!/bin/bash
# Materialize the browser's /rax/ module aliases for the Node render worker.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
dest=${1:?renderer directory required}
mkdir -p "$dest/engine"
cp "$root/rax/"{chunky-font,reel-format,demo-camera,scene-canvas,project,planet,skin}.mjs "$dest/"
cp "$root/xbox/live/scene3d.mjs" "$dest/engine/"
