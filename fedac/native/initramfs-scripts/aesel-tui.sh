#!/bin/bash
# Aesel's terminal interface on AC OS, run in a PTY by the aesel-tui piece.
#
# The image carries Bun (/bin/bun) and the Aesel release it was built beside
# (/lib/aesel/aesel.tar.gz). Aesel updates itself in place, so its directory
# lives on the drive, where a newer one survives a restart; the root
# filesystem is memory, so what Aesel must keep (the sign-in, its settings,
# its sessions) is packed onto the drive too and unpacked at start.
A=/mnt/aesel
mkdir -p $A/work 2>/dev/null && [ -w $A ] || { A=/tmp/aesel; mkdir -p $A/work; }
export HOME=/root PATH=$A/bin:$PATH AESEL_JS_RUNTIME=bun COLORTERM=truecolor AESEL_THEME=own
KEEP=".ac-token .config/aesel .local/share/aesel"
mkdir -p /root/.config/aesel /root/.local/share/aesel

if [ ! -e /tmp/aesel-home-restored ]; then
    [ -s $A/home.tar ] && tar xf $A/home.tar -C /root 2>/dev/null
    chmod 600 /root/.ac-token 2>/dev/null
    : > /tmp/aesel-home-restored
fi
save() {
    [ $A = /mnt/aesel ] && cd /root || return
    [ -s $A/home.tar ] && [ -z "$(find $KEEP -newer $A/home.tar 2>/dev/null | head -n 1)" ] && return
    tar cf $A/home.tar.new $KEEP 2>/dev/null && mv $A/home.tar.new $A/home.tar && sync
}
( while sleep 60; do save; done ) &
saver=$!

# The piece starts before Wi-Fi does: give the network a moment, so Aesel
# does not open offline.
i=0
while [ $i -lt 25 ] && ! ip route 2>/dev/null | grep -q '^default'; do sleep 1; i=$((i + 1)); done

# No release on the drive yet: unpack the image's, or fetch the current one.
R=$A/release
if [ ! -s $R/install.json ]; then
    rm -rf $R.new && mkdir -p $R.new
    if [ -s /lib/aesel/aesel.tar.gz ]; then
        tar xzf /lib/aesel/aesel.tar.gz -C $R.new
    else
        echo "Fetching Aesel..."
        curl -fsSL https://aesthetic.computer/aesel.tar.gz | tar xz -C $R.new
    fi
    [ -s $R.new/install.json ] && rm -rf $R && mv $R.new $R
fi
if [ ! -s $R/bin/aesel ] || ! command -v bun >/dev/null; then
    echo "Aesel is not on this drive and could not be fetched. Connect to Wi-Fi, then open aesel-tui again."
    sleep 30
    kill $saver 2>/dev/null
    exit 1
fi

cd $A/work
bash $R/bin/aesel "$@" 2>>/tmp/aesel-tui.err
code=$?
kill $saver 2>/dev/null
save
exit $code
