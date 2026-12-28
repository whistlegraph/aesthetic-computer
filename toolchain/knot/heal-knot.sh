#!/bin/bash
# heal-knot.sh — check knot.aesthetic.computer and restart it only if it is sick.
#
# The knot is the Rust `knot-server` under `knot.service` since 2026-12-02
# (see at/knot/README.md). This script used to tune and restart the Go
# `knotserver.service`; never start that unit again — it serves an older copy
# of the repository.
#
# Root on the box is `ssh aesthetic-pds` (port 2200; port 22 is the knot's own
# git SSH). Run from a Mac:  bash toolchain/knot/heal-knot.sh
#   --restart   restart even when the health probe answers
set -euo pipefail
FORCE="${1:-}"
ssh -o BatchMode=yes -o ConnectTimeout=15 aesthetic-pds "FORCE='$FORCE' bash -s" <<'REMOTE'
set -euo pipefail
probe() { curl -s -m 8 -o /dev/null -w "%{http_code}" http://127.0.0.1:5555/xrpc/_health || true; }
code=$(probe)
echo "== knot health: ${code:-000} $(curl -s -m 5 http://127.0.0.1:5555/xrpc/_health || true)"
systemctl show knot.service -p ActiveState -p NRestarts -p ActiveEnterTimestamp | tr '\n' ' '; echo
systemctl status knot.service --no-pager | grep -E "Memory:" || true
echo "memory.events: $(tr '\n' ' ' < /sys/fs/cgroup/system.slice/knot.service/memory.events)"
if systemctl is-active --quiet knotserver.service; then
  echo "!! the retired Go knotserver.service is running; stopping it"
  systemctl disable --now knotserver.service knot-watchdog.timer || true
fi
if [ "$code" != 200 ] || [ "$FORCE" = "--restart" ]; then
  echo "== restarting knot.service"
  journalctl -u knot.service -n 15 --no-pager -o cat | cut -c1-220 || true
  systemctl restart knot.service
  for i in $(seq 1 30); do sleep 2; [ "$(probe)" = 200 ] && break; done
  echo "== after restart: $(probe)"
fi
REMOTE
echo "== from here"
curl -s -m 15 https://knot.aesthetic.computer/xrpc/org.tangled.knot.describeKnot | cut -c1-90; echo
timeout 30 git ls-remote git@knot.aesthetic.computer:aesthetic.computer/core refs/heads/main 2>&1 | tail -1
