#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
rm -rf Resources/Session/aesel/desktop
mkdir -p Resources/Session/aesel
for tree in phone src context; do
  rsync -a --delete "../../aesel/$tree/" "Resources/Session/aesel/$tree/"
done
# Use the shared renderer's sanitized rich-text renderer on iPhone as well.
mkdir -p Resources/Session/aesel/shared/vendor
rsync -a --delete ../../aesel/shared/vendor/rich/ Resources/Session/aesel/shared/vendor/rich/
cp ../../aesel/shared/{transcript,reply-details,notebook-donkey}.js Resources/Session/aesel/shared/
cp ../../aesel/shared/rich.css Resources/Session/aesel/shared/
# The shared renderer's pencil companion sheet, drawn natively by AeselDonkey.
mkdir -p Resources/Session/aesel/shared/assets
cp ../../aesel/shared/assets/donkey-pencil-run-v2.png Resources/Session/aesel/shared/assets/
cp ../../aesel/shared/assets/donkey-pencil-thinking-v1.png Resources/Session/aesel/shared/assets/
