#!/usr/bin/env bash
# release.sh — publish the RPM that package.sh built.
#
#   ./release.sh [dir] [--dry-run]     dir: where the RPM and latest.json are (dist/)
#
# The package goes up before the manifest that names it; the other order would
# point every running copy at a file that is not there yet. Running copies
# read the manifest within half an hour, check the download's size and sha256,
# and ask the person to install it (pkexec dnf install). The Mac app's
# manifest (nccd/latest.json) is not touched.
set -euo pipefail
cd "$(dirname "$0")"

DIR="${1:-dist}"
VERSION="$(grep -m1 '^version' Cargo.toml | cut -d'"' -f2)"
RPM="$(ls "$DIR"/nccd-"$VERSION"-*.rpm 2>/dev/null | head -1 || true)"
BUCKET="s3://assets-aesthetic-computer/nccd/linux"
ENDPOINT="https://sfo3.digitaloceanspaces.com"
PUBLIC="https://assets.aesthetic.computer/nccd/linux"

[[ -n "$RPM" && -f "$DIR/latest.json" ]] || { echo "✗ no nccd-$VERSION RPM and latest.json in $DIR: run package.sh first" >&2; exit 1; }
grep -q "\"version\": \"$VERSION\"" "$DIR/latest.json" || { echo "✗ $DIR/latest.json is for another version" >&2; exit 1; }
SHA="$(shasum -a 256 "$RPM" | cut -d' ' -f1)"
grep -q "$SHA" "$DIR/latest.json" || { echo "✗ $DIR/latest.json does not name this package's sha256" >&2; exit 1; }
grep -q "$PUBLIC/$(basename "$RPM")" "$DIR/latest.json" || { echo "✗ $DIR/latest.json names another address" >&2; exit 1; }

if [[ "${2:-}" == "--dry-run" ]]; then
    echo "would upload to $BUCKET:"; ls -l "$RPM" "$DIR/latest.json"; cat "$DIR/latest.json"; exit 0
fi

aws s3 cp "$RPM" "$BUCKET/" --endpoint-url "$ENDPOINT" --acl public-read --content-type application/x-rpm
aws s3 cp "$DIR/latest.json" "$BUCKET/latest.json" --endpoint-url "$ENDPOINT" --acl public-read \
    --cache-control "public, max-age=300" --content-type application/json

echo "✓ NCCd for Linux $VERSION is published"
echo "  $PUBLIC/latest.json"
