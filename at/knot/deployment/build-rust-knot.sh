#!/bin/bash
set -euxo pipefail
export DEBIAN_FRONTEND=noninteractive
apt-get update -qq
apt-get install -y -qq --no-install-recommends ca-certificates curl git build-essential clang lld cmake perl pkg-config xz-utils >/dev/null
curl -sSf https://sh.rustup.rs | sh -s -- -y --profile minimal --default-toolchain 1.99.0 >/dev/null
. /root/.cargo/env
git clone -q https://tangled.org/@tangled.org/core /src
cd /src
git checkout -q 5cf4340ee26eaf3e772cc13770497e5b7b2f5248
git describe --tags --exact-match
git rev-parse HEAD
export CARGO_PROFILE_RELEASE_LTO=off CARGO_PROFILE_RELEASE_CODEGEN_UNITS=16
cargo build --locked --release --package knot-server
cp target/release/knot-server /out/knot-server
sha256sum /out/knot-server | tee /out/knot-server.sha256
ldd /out/knot-server
echo BUILD-OK
