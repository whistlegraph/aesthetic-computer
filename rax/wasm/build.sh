#!/bin/sh
set -eu
cd "$(dirname "$0")"
"${CLANG:-clang}" --target=wasm32 -O2 -ffreestanding -nostdlib \
  -Wl,--no-entry -Wl,--export=project -Wl,--export=__heap_base -Wl,--export-memory \
  -Wl,--strip-all -o project.wasm project.c
"${CLANG:-clang}" --target=wasm32 -O3 -ffp-contract=off -ffreestanding -nostdlib \
  -Wl,--no-entry -Wl,--export=strokes -Wl,--export=__heap_base -Wl,--export-memory \
  -Wl,--strip-all -o strokes.wasm strokes.c
chmod 644 project.wasm strokes.wasm
