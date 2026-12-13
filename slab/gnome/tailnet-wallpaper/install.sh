#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
app="$HOME/.local/share/slab-tailnet"
units="$HOME/.config/systemd/user"
install -d -m 700 "$app"
mkdir -p "$units"
install -m 755 wallpaper.py "$app/wallpaper.py"
cat > "$units/slab-tailnet.service" <<'UNIT'
[Unit]
Description=Refresh the tailnet wallpaper
PartOf=graphical-session.target
After=graphical-session.target

[Service]
Type=oneshot
ExecStart=%h/.local/share/slab-tailnet/wallpaper.py
UNIT
cat > "$units/slab-tailnet.timer" <<'UNIT'
[Unit]
Description=Check desktop tailnet status every 30 seconds
PartOf=graphical-session.target

[Timer]
OnActiveSec=2s
OnUnitInactiveSec=30s
AccuracySec=1s

[Install]
WantedBy=graphical-session.target
UNIT
systemctl --user daemon-reload
"$app/wallpaper.py" --activate
systemctl --user enable --now slab-tailnet.timer
