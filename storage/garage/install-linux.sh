#!/usr/bin/env bash
# Install or update a Garage node on Linux. Runs as root on the node.
#   install-linux.sh <garage.toml> <version> <root>
# Idempotent: a second run replaces the binary and config and restarts.
set -euo pipefail

CONFIG="$1"
VERSION="$2"
ROOT="$3"
ARCH="$(uname -m)"
BIN=/usr/local/bin/garage

# A node on its own volume (a DigitalOcean block volume) must never fall back
# to the root disk: refuse when the volume is not mounted where nodes.json says.
if [ "${GARAGE_REQUIRE_MOUNT:-}" = 1 ] && ! mountpoint -q "$ROOT"; then
  echo "$ROOT is not a mounted volume; attach and mount it first" >&2
  exit 1
fi

# Binary: the static musl build from the Garage release site.
current="$("$BIN" --version 2>/dev/null | awk '{print $2}' || true)"
if [ "$current" != "v$VERSION" ]; then
  url="https://garagehq.deuxfleurs.fr/_releases/v$VERSION/$ARCH-unknown-linux-musl/garage"
  tmp="$(mktemp)"
  curl -fsSL --retry 3 -o "$tmp" "$url"
  chmod 755 "$tmp"
  "$tmp" --version | grep -q "v$VERSION" || { echo "downloaded binary is not v$VERSION" >&2; exit 1; }
  echo "sha256 $(sha256sum "$tmp" | cut -d' ' -f1)  garage v$VERSION $ARCH"
  mv "$tmp" "$BIN"
  restorecon "$BIN" 2>/dev/null || true
fi

# Storage: on btrfs, its own subvolume, so it can be snapshotted, measured
# (btrfs qgroup) or sent elsewhere apart from the rest of the disk.
if [ ! -d "$ROOT" ]; then
  if [ "$(stat -f -c %T "$(dirname "$ROOT")")" = "btrfs" ]; then
    btrfs subvolume create "$ROOT"
  else
    mkdir -p "$ROOT"
  fi
fi
mkdir -p "$ROOT/meta" "$ROOT/data"
# LMDB rewrites pages in place; copy-on-write fragments it badly. +C only
# takes on an empty directory, so set it before the first start.
if [ "$(stat -f -c %T "$ROOT")" = "btrfs" ] && [ -z "$(ls -A "$ROOT/meta")" ]; then
  chattr +C "$ROOT/meta"
fi

id garage >/dev/null 2>&1 || useradd --system --home-dir "$ROOT" --shell /sbin/nologin garage
chown -R garage:garage "$ROOT"

install -m 0640 -o root -g garage "$CONFIG" /etc/garage.toml

cat >/etc/systemd/system/garage.service <<UNIT
[Unit]
Description=Garage S3 object store (storage/garage)
After=network-online.target tailscaled.service
Wants=network-online.target
RequiresMountsFor=$ROOT

[Service]
User=garage
Group=garage
Environment=RUST_LOG=garage=info
ExecStart=$BIN -c /etc/garage.toml server
Restart=always
RestartSec=5
LimitNOFILE=65536
NoNewPrivileges=true
PrivateTmp=true
ProtectSystem=strict
ProtectHome=true
ReadWritePaths=$ROOT

[Install]
WantedBy=multi-user.target
UNIT

# The Garage ports must be reachable over the tailnet. firewalld is only
# reported on, never changed: Fedora Workstation's default zone already
# allows 1025-65535, and moving tailscale0 into a zone of its own would close
# whatever else the machine serves there. ufw (the droplets) gets a rule on
# tailscale0 alone, so nothing opens to the public interface.
if command -v firewall-cmd >/dev/null && firewall-cmd --state >/dev/null 2>&1; then
  zone="$(firewall-cmd --get-zone-of-interface=tailscale0 2>/dev/null || firewall-cmd --get-default-zone)"
  echo "firewalld: tailscale0 is in zone $zone ($(firewall-cmd --zone="$zone" --list-ports | tr '\n' ' '))"
elif command -v ufw >/dev/null && ufw status | grep -q "Status: active"; then
  ufw allow in on tailscale0 to any port 3900:3903 proto tcp >/dev/null
  echo "ufw: 3900-3903/tcp allowed on tailscale0"
fi

systemctl daemon-reload
systemctl enable garage >/dev/null 2>&1
systemctl restart garage
sleep 2
systemctl is-active garage
"$BIN" -c /etc/garage.toml node id 2>/dev/null | head -1
