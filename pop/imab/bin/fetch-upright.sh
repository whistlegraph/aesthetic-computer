#!/usr/bin/env bash
# fetch-upright.sh — the upright piano for hitbaker --reveal: Meta Piano
# (github.com/facebookincubator/Meta-open-sound, CC0 1.0), 352 WAVs = every key
# A0–C8 × four velocity layers, 24-bit/48 kHz. ~750 MB, so it lives in the cache,
# not the repo.
set -euo pipefail
DEST="${HOME}/.cache/ac/samples/meta-piano"
if [ "$(find "$DEST" -name 'INSPiano_*.wav' 2>/dev/null | wc -l | tr -d ' ')" = "352" ]; then echo "✓ $DEST"; exit 0; fi
mkdir -p "$DEST" && cd "$DEST"
gh release download meta-piano-v1.0.0 --repo facebookincubator/Meta-open-sound --pattern "*wav.zip" --clobber
unzip -q -o meta-open-sound-meta-piano-wav.zip && rm meta-open-sound-meta-piano-wav.zip
echo "✓ $(find . -name 'INSPiano_*.wav' | wc -l | tr -d ' ') samples → $DEST"
