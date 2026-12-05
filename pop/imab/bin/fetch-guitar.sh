#!/usr/bin/env bash
# fetch-guitar.sh — the power-chord guitar for hitbaker --reveal: Meta Steel Guitar
# (github.com/facebookincubator/Meta-open-sound, CC0 1.0), 375 WAVs = every string chromatic
# × three velocity layers, 24-bit/48 kHz. ~660 MB, so it lives in the cache,
# not the repo.
set -euo pipefail
DEST="${HOME}/.cache/ac/samples/meta-steel-guitar"
if [ "$(find "$DEST" -name 'INSGuitarSteel_*.wav' 2>/dev/null | wc -l | tr -d ' ')" = "375" ]; then echo "✓ $DEST"; exit 0; fi
mkdir -p "$DEST" && cd "$DEST"
gh release download meta-steel-guitar-v1.0.0 --repo facebookincubator/Meta-open-sound --pattern "meta-open-sound-meta-steel-guitar-wav.zip" --clobber
unzip -q -o meta-open-sound-meta-steel-guitar-wav.zip && rm meta-open-sound-meta-steel-guitar-wav.zip
echo "✓ $(find . -name 'INSGuitarSteel_*.wav' | wc -l | tr -d ' ') samples → $DEST"
