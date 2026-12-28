#!/bin/bash
# knot-server v1.20.1 -> v1.21.0. Backs up /var/lib/knot, swaps the binary, rolls back if health fails.
set -euo pipefail
umask 077
stage=/root/ac-knot-upgrade-20261228
cd "$stage"
new=/usr/local/bin/knot-server.v1.21.0
prev=/usr/local/bin/knot-server.v1.20.1.prev
sha256sum -c knot-server.new.sha256
cmp "$stage/knot-server.new" "$new"
refs() { for h in $(find /var/lib/knot/repos -maxdepth 4 -name HEAD -not -path "*/.tmp*" | sort); do d=${h%/HEAD}; echo "# $d"; runuser -u git -- git --git-dir="$d" for-each-ref --format="%(objectname) %(refname)" | sort; done; }
health() { curl -s -m 5 -o /dev/null -w "%{http_code}" http://127.0.0.1:5555/xrpc/_health || true; }
echo "== preflight $(date -u +%FT%TZ)"
curl -s -m 8 http://127.0.0.1:5555/xrpc/_health > health.before; cat health.before; echo
curl -s -m 8 http://127.0.0.1:5555/xrpc/org.tangled.knot.describeKnot > describe.before
sha256sum /usr/local/bin/knot-server | tee knot-server.before.sha256
[ -e "$prev" ] || cp -a /usr/local/bin/knot-server "$prev"
cp -a /etc/systemd/system/knot.service /etc/systemd/system/knot.service.d "$stage/" 2>/dev/null || true
install -m 600 /etc/knot/knot.env "$stage/knot.env"
echo "== live pre-copy"
mkdir -p "$stage/data"
rsync -a --delete /var/lib/knot/ "$stage/data/"
echo "== stop $(date -u +%FT%TZ)"
systemctl stop knot.service
refs > refs.before
rsync -a --delete /var/lib/knot/ "$stage/data/"
du -sh "$stage/data" | tee backup.size
touch backup-ready
echo "== swap"
install -m 0755 "$new" /usr/local/bin/knot-server
systemctl start knot.service
echo "== started $(date -u +%FT%TZ)"
ok=0
for i in $(seq 1 90); do
  sleep 2
  state=$(systemctl is-active knot.service || true)
  n=$(systemctl show knot.service -p NRestarts --value)
  code=$(health)
  if [ "$code" = 200 ]; then ok=1; break; fi
  if [ "$state" = failed ] || [ "$n" -ge 2 ]; then break; fi
done
if [ "$ok" != 1 ]; then
  echo "== UNHEALTHY (state=$state restarts=$n code=$code): rolling back"
  journalctl -u knot.service -n 60 --no-pager > failed-start.journal || true
  systemctl stop knot.service || true
  install -m 0755 "$prev" /usr/local/bin/knot-server
  rsync -a --delete "$stage/data/" /var/lib/knot/
  systemctl start knot.service
  sleep 5; echo "rolled back, health=$(health)"; touch rolled-back; exit 1
fi
echo "== healthy after start $(date -u +%FT%TZ)"
curl -s -m 8 http://127.0.0.1:5555/xrpc/_health | tee health.after; echo
curl -s -m 8 http://127.0.0.1:5555/xrpc/org.tangled.knot.describeKnot | tee describe.after; echo
sleep 3
refs > refs.after
if cmp -s refs.before refs.after; then echo "refs identical ($(grep -vc "^#" refs.after) refs)"; else echo "REFS DIFFER"; diff refs.before refs.after | head -20; fi
touch upgrade-healthy
echo DONE
