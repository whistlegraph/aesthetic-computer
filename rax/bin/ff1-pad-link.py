#!/usr/bin/env python3
"""Reconnect a Bluetooth gamepad to the FF1 when no gamepad is connected.

When no pad is connected, this script scans in short bursts. A known pad that
is visible is reconnected. A pad in pairing mode is paired, trusted and
connected. This also re-pairs a pad that was bonded to another host.
"""
import os
import re
import subprocess
import time

NAMES = re.compile(os.environ.get("RAX_FF1_PAD_NAMES", r"8bitdo|\bxbox\b"), re.I)
SCAN_SECONDS = int(os.environ.get("RAX_FF1_PAD_SCAN", "6"))
IDLE_SECONDS = 5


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


def pad_connected():
    return any(is_pad(mac, name) for mac, name in devices("Connected"))


def log(msg):
    print(msg, flush=True)


def link(mac, name):
    details = info(mac)
    if "Paired: yes" in details:
        log(f"connecting {name} {mac}")
        if "Connection successful" in ctl("connect", mac, timeout=12):
            return True
        # The pad is advertising but refused the old bond: it is in pairing mode.
        log(f"bond refused, re-pairing {name}")
        ctl("remove", mac, timeout=5)
        time.sleep(1)
        ctl("--timeout", str(SCAN_SECONDS), "scan", "on", timeout=SCAN_SECONDS + 3)
    log(f"pairing {name} {mac}")
    out = session(["pairable on", f"pair {mac}", f"trust {mac}", f"connect {mac}"], 14)
    ok = "Connection successful" in out or "Connected: yes" in info(mac)
    log(f"{'linked' if ok else 'failed'} {name}")
    return ok


def main():
    ctl("power", "on", timeout=5)
    log(f"watching for pads matching /{NAMES.pattern}/")
    while True:
        if pad_connected():
            time.sleep(IDLE_SECONDS)
            continue
        scan = subprocess.Popen(["bluetoothctl", "--timeout", str(SCAN_SECONDS), "scan", "on"],
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        found = None
        for _ in range(SCAN_SECONDS):
            time.sleep(1)
            # RSSI is present only for devices seen during the current scan.
            found = next(((mac, name) for mac, name in devices()
                          if NAMES.search(name) and "RSSI:" in info(mac)), None)
            if found:
                break
        scan.wait()
        if found:
            link(*found)
        time.sleep(1)


if __name__ == "__main__":
    main()
