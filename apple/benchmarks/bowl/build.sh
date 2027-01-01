#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
export PATH="$PATH:/opt/homebrew/bin:/usr/local/bin:$HOME/.local/share/fnm/aliases/default/bin"
out="$TARGET_BUILD_DIR/$UNLOCALIZED_RESOURCES_FOLDER_PATH/Bowl"
if [[ "${AC_MAC_STORE_FLAG:-}" == AC_STORE || ( "${AC_RUNTIME_LAB:-0}" != 1 && "${AC_REQUIRE_BOWL_BENCH:-0}" != 1 ) ]]; then
  /bin/rm -f "$out/bench.mjs" "$out/bowl-worker.mjs" "$out/index.html"
  exit 0
fi
node="${NODE_BINARY:-node}"
if ! "$node" -e "require.resolve('esbuild',{paths:['.', '../../../system']})" >/dev/null 2>&1; then
  echo "warning: To include the local Rax scene, install Node and run npm ci --prefix apple/benchmarks/bowl"
  if [[ "${AC_REQUIRE_BOWL_BENCH:-0}" == 1 ]]; then exit 1; fi
  # A build without the toolchain must not ship an old measurement scene.
  /bin/rm -f "$out/bench.mjs" "$out/bowl-worker.mjs" "$out/index.html"
  exit 0
fi
"$node" build.mjs "$out"
