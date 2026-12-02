#!/bin/sh
# Build the browser's copy of the live WORLD singer with WASI SDK 34.
set -eu
cd "$(dirname "$0")/.."
: "${WASI_SDK_PATH:?set WASI_SDK_PATH to your WASI SDK directory}"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
"$WASI_SDK_PATH/bin/clang" -O2 -flto -Iworld -c singer.c -o "$work/singer.o"
# Native CLI profiles read environment overrides. Browser profiles use defaults.
printf '%s\n' 'char *__wrap_getenv(const char *name) { return 0; }' > "$work/environment.c"
"$WASI_SDK_PATH/bin/clang" -O2 -flto -c "$work/environment.c" -o "$work/environment.o"
"$WASI_SDK_PATH/bin/clang++" -O2 -flto -fno-exceptions -Iworld -mexec-model=reactor \
  world/*.cpp "$work"/*.o -Wl,--wrap=getenv -Wl,--strip-all -Wl,-z,stack-size=1048576 \
  -Wl,--export=malloc,--export=free,--export=singer_create,--export=singer_destroy \
  -Wl,--export=singer_analyze_chunk,--export=singer_total_frames,--export=singer_render_glyph \
  -Wl,--max-memory=134217728 -o ../system/public/aesthetic.computer/lib/aesthetivox.wasm
