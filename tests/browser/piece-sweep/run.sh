#!/bin/bash
# usage: run.sh "<pieces,comma>" [profiles]
cd "$(dirname "$0")" || exit 1
IMG=mcr.microsoft.com/playwright:v1.65.2-noble
docker image inspect $IMG >/dev/null 2>&1 || docker pull -q $IMG | tail -1
docker run --rm --ipc=host -v "$PWD":/work:Z -w /work -e PIECES="$1" -e PROFILES="$2" -e WAIT="${WAIT:-30000}" $IMG bash -lc '
  [ -d node_modules/playwright ] || { npm init -y >/dev/null 2>&1; npm i --silent playwright@1.65.2 pngjs 2>&1 | tail -2; }
  node sweep.mjs'
