#!/bin/bash
# Materialize the browser's /rax/ module aliases for the Node render workers (stage-rax-replay.mjs).
set -eu
node "$(cd "$(dirname "$0")" && pwd)/stage-rax-replay.mjs" "${1:?renderer directory required}"
