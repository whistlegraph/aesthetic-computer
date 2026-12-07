#!/usr/bin/env python3
"""Reconnect a Bluetooth gamepad to the FF1 when no gamepad is connected.

When no pad is connected, this script scans in short bursts. A known pad that
is visible is reconnected. A pad in pairing mode is paired, trusted and
connected. A saved Bluetooth bond survives failed reconnect attempts.
"""
import os
from pathlib import Path
import re
import struct
import subprocess
import time

NAMES = re.compile(os.environ.get("RAX_FF1_PAD_NAMES", r"8bitdo|\bxbox\b"), re.I)
SCAN_SECONDS = int(os.environ.get("RAX_FF1_PAD_SCAN", "6"))
IDLE_TIMEOUT = 180
POLL_SECONDS = 1
JS_EVENT = struct.Struct("=IhBB")
PARKED = Path(os.environ.get("XDG_RUNTIME_DIR", f"/run/user/{os.getuid()}")) / "ff1-pad-idle"



def ctl(*args, timeout=15):
    try:
        return subprocess.run(["bluetoothctl", *args], capture_output=True, text=True,
                              timeout=timeout).stdout
    except subprocess.TimeoutExpired:
        return ""


def session(lines, seconds):
    """Run commands in one interactive bluetoothctl so its agent can answer pairing."""
    script = "agent NoInputNoOutput\ndefault-agent\n" + "".join(f"{l}\n" for l in lines)
    proc = subprocess.Popen(["bluetoothctl"], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                            stderr=subprocess.STDOUT, text=True)
    proc.stdin.write(script)
    proc.stdin.flush()
    time.sleep(seconds)
    proc.stdin.write("quit\n")
    proc.stdin.flush()
    try:
        return proc.communicate(timeout=5)[0]
    except subprocess.TimeoutExpired:
        proc.kill()
        return ""


def devices(kind=""):
    out = ctl("devices", *([kind] if kind else []))
    return re.findall(r"^Device ([0-9A-F:]{17}) (.*)$", out, re.M)


def info(mac):
    return ctl("info", mac, timeout=5)


def is_pad(mac, name):
    return bool(NAMES.search(name)) or "Icon: input-gaming" in info(mac)


class PadInput:
    def __init__(self, path):
        self.fd = os.open(path, os.O_RDONLY | os.O_NONBLOCK)
        self.last_active = time.monotonic()
        self.axes = {}
        self.held = set()

    def idle(self, now):
        # Linux js events carry the initial position, including triggers resting at -32767.
        while True:
            try:
                data = os.read(self.fd, JS_EVENT.size * 64)
            except BlockingIOError:
                break
            if not data:
                raise OSError("gamepad disconnected")
            for _, value, kind, number in JS_EVENT.iter_unpack(data):
                initial = bool(kind & 0x80)
                kind &= 0x7f
                key = (kind, number)
                if kind == 2:
                    neutral = self.axes.setdefault(number, value if initial and abs(value)>28000 else 0)
                    pressed = abs(value-neutral) > 4200
                elif kind == 1:
                    pressed = bool(value)
                else:
                    continue
                if pressed or (key in self.held and not initial):
                    self.last_active = now
                if pressed:
                    self.held.add(key)
                else:
                    self.held.discard(key)
        if self.held:
            self.last_active = now
        return now - self.last_active >= IDLE_TIMEOUT


def monitor(connected, readers):
    now = time.monotonic()
    for mac in list(readers):
        if mac not in connected:
            os.close(readers.pop(mac).fd)
    for js in Path("/sys/class/input").glob("js*"):
        mac = None
        try:
            device = js / "device"
            if (device / "id/bustype").read_text().strip() != "0005":
                continue
            mac = (device / "uniq").read_text().strip().upper()
            if mac not in connected or not NAMES.search(connected[mac]):
                continue
            if mac not in readers:
                readers[mac] = PadInput("/dev/input/" + js.name)
            if readers[mac].idle(now):
                log(f"disconnecting idle controller {connected[mac]}")
                park(mac)
                ctl("disconnect", mac)
                # Start a fresh timeout if the disconnect was refused.
                os.close(readers.pop(mac).fd)
        except OSError:
            # An unreadable or disappearing controller supplies no evidence of idleness.
            if mac in readers:
                os.close(readers.pop(mac).fd)


def park(mac):
    PARKED.mkdir(mode=0o700, exist_ok=True)
    (PARKED / mac).touch()


def log(msg):
    print(msg, flush=True)


def link(mac, name):
    details = info(mac)
    if "Paired: yes" in details:
        if "Trusted: yes" not in details:
            ctl("trust", mac, timeout=5)
        log(f"connecting {name} {mac}")
        # A waking Xbox pad can advertise before its HID connection is ready.
        # Let the next scan retry with the same keys.
        result = ctl("connect", mac, timeout=12)
        return "Connection successful" in result or "Connected: yes" in info(mac)
    log(f"pairing {name} {mac}")
    out = session(["pairable on", f"pair {mac}", f"trust {mac}", f"connect {mac}"], 14)
    ok = "Connection successful" in out or "Connected: yes" in info(mac)
    log(f"{'linked' if ok else 'failed'} {name}")
    return ok


def main():
    ctl("power", "on", timeout=5)
    log(f"watching for pads matching /{NAMES.pattern}/")
    readers = {}
    missed = {}
    had_pad = False
    while True:
        connected = {mac:name for mac,name in devices("Connected") if is_pad(mac,name)}
        if connected and not had_pad:
            subprocess.run(["systemctl", "--user", "--no-block", "start", "rax-game.service"],
                           check=False)
        had_pad = bool(connected)
        monitor(connected, readers)
        if connected:
            time.sleep(POLL_SECONDS)
            continue
        scan = subprocess.Popen(["bluetoothctl", "--timeout", str(SCAN_SECONDS), "scan", "on"],
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        seen = {}
        for _ in range(SCAN_SECONDS):
            time.sleep(1)
            for mac, name in devices():
                if NAMES.search(name) and "RSSI:" in info(mac):
                    seen[mac] = name
        scan.wait()
        # Leave an idle pad alone while it is still advertising. Two quiet scans
        # distinguish powering down from a single missed advertisement.
        for marker in PARKED.glob("*"):
            mac = marker.name
            missed[mac] = 0 if mac in seen else missed.get(mac, 0) + 1
            if missed[mac] >= 2:
                marker.unlink(missing_ok=True)
                missed.pop(mac, None)
        for mac, name in seen.items():
            if not (PARKED / mac).exists():
                link(mac, name)
                break
        time.sleep(1)


if __name__ == "__main__":
    main()
