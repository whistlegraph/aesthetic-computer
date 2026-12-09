#!/usr/bin/env bash
# package.sh — build NCCd for Linux, test it, and pack it as an RPM.
# Run it on Fedora (the RPM is built against the system's GTK and WebKit).
#
#   1. Raise `version` in Cargo.toml (and add a <release> to the metainfo).
#   2. ./package.sh          → dist/nccd-<version>-1.<dist>.<arch>.rpm + dist/latest.json
#   3. ./release.sh          publish (from a computer with the AC Spaces keys)
set -euo pipefail
cd "$(dirname "$0")"
export CARGO_TERM_COLOR=never

VERSION="$(grep -m1 '^version' Cargo.toml | cut -d'"' -f2)"
grep -q "release version=\"$VERSION\"" data/computer.aesthetic.nccd.metainfo.xml \
    || { echo "✗ the metainfo has no <release> for $VERSION" >&2; exit 1; }

cargo test --release --locked
(cd ../engine && cargo test --release --locked)
cargo build --release --locked

STAGE="$(mktemp -d)"; TOP="$(mktemp -d)"
trap 'rm -rf "$STAGE" "$TOP"' EXIT
cp target/release/nccd "$STAGE/"
cp data/computer.aesthetic.nccd.{desktop,png,metainfo.xml} "$STAGE/"
desktop-file-validate "$STAGE/computer.aesthetic.nccd.desktop"
appstream-util validate-relax --nonet "$STAGE/computer.aesthetic.nccd.metainfo.xml"

rpmbuild -bb nccd.spec --define "_topdir $TOP" --define "rpm_version $VERSION" --define "stage $STAGE" >/dev/null
RPM="$(find "$TOP/RPMS" -name "nccd-$VERSION-*.rpm" | head -1)"
mkdir -p dist
rm -f dist/nccd-*.rpm
cp "$RPM" dist/
NAME="$(basename "$RPM")"
SHA="$(sha256sum "dist/$NAME" | cut -d' ' -f1)"
BYTES="$(stat -c %s "dist/$NAME")"
cat > dist/latest.json <<JSON
{
  "version": "$VERSION",
  "rpm": "https://assets.aesthetic.computer/nccd/linux/$NAME",
  "sha256": "$SHA",
  "bytes": $BYTES
}
JSON
echo "✓ dist/$NAME  $BYTES bytes  sha256 $SHA"
