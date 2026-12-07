#!/usr/bin/env python3
"""Expose the FF1 output level to its Rax iframe and handle BlackShark volume keys."""
import array
import fcntl
import hashlib
import json
import math
import os
import queue
from pathlib import Path
from urllib.request import HTTPRedirectHandler, Request, build_opener
import re
import select
import struct
import subprocess
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

PORT = 18789
ORIGINS = {"https://rax.ac", os.environ.get("RAX_FF1_DEV_ORIGIN", "")} - {""}
EVENT = struct.Struct("@llHHi")
VOLUME_KEY = {113: "mute", 114: "down", 115: "up"}


class NoMicRedirect(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        return None


mic_verifier = build_opener(NoMicRedirect())


def pulse(*args):
    return subprocess.check_output(["pactl", *args], text=True, timeout=2,
                                   env={**os.environ, "LC_ALL": "C"}).strip()


def level(sink):
    levels = re.findall(r"(\d+)%", pulse("get-sink-volume", sink))
    return max(map(int, levels))


def output_level():
    sink = pulse("get-default-sink")
    return json.dumps({"percent": level(sink), "muted": pulse("get-sink-mute", sink) == "Mute: yes"}).encode()


def media_key(action):
    sink = pulse("get-default-sink")
    if "blackshark" not in sink.lower():
        return
    if action == "mute":
        pulse("set-sink-mute", sink, "toggle")
    else:
        percent = level(sink) + (2 if action == "up" else -2)
        pulse("set-sink-volume", sink, f"{min(100, max(0, percent))}%")


def watch_wheel():
    while True:
        try:
            for name in Path("/sys/class/input").glob("event*/device/name"):
                if name.read_text().strip() != "Razer Inc BlackShark V3 Pro Xbox Consumer Control":
                    continue
                with open("/dev/input/" + name.parents[1].name, "rb", buffering=0) as device:
                    while True:
                        select.select([device], [], [])
                        data = device.read(EVENT.size)
                        if len(data) != EVENT.size:
                            break
                        _, _, kind, code, value = EVENT.unpack(data)
                        if kind == 1 and code in VOLUME_KEY and (value == 1 or (value == 2 and code != 113)):
                            media_key(VOLUME_KEY[code])
        except (OSError, ValueError, subprocess.SubprocessError):
            pass
        time.sleep(2)


# Device generation IDs last only until the controller disconnects.
pad_levels = {}

def xbox_inputs():
    for js in Path("/sys/class/input").glob("js*"):
        device = (js / "device").resolve()
        if "xbox" in (device / "name").read_text().lower():
            yield device

def watch_pad_levels():
    global pad_levels
    while True:
        try:
            devices = list(xbox_inputs())
            fresh = {}
            if devices:
                bus = ["busctl", "--timeout=2", "--json=short", "call", "org.bluez"]
                raw = subprocess.check_output(bus + ["/", "org.freedesktop.DBus.ObjectManager", "GetManagedObjects"])
                objects = json.loads(raw)["data"][0]
                for device in devices:
                    mac = (device / "uniq").read_text().strip().upper().replace(":", "_")
                    root = "/org/bluez/hci0/dev_" + mac
                    level = objects.get(root, {}).get("org.bluez.Battery1", {}).get("Percentage", {}).get("data")
                    if level is None:
                        for path, obj in objects.items():
                            ch = obj.get("org.bluez.GattCharacteristic1", {})
                            if path.startswith(root + "/") and ch.get("UUID", {}).get("data", "").startswith("00002a19-"):
                                raw = subprocess.check_output(bus + [path, "org.bluez.GattCharacteristic1", "ReadValue", "a{sv}", "0"])
                                level = json.loads(raw)["data"][0][0]
                                break
                    if isinstance(level, int) and 0 <= level <= 100:
                        fresh[device.name] = level
            pad_levels = fresh
        except (OSError, ValueError, IndexError, KeyError, subprocess.SubprocessError):
            pad_levels = {}
        time.sleep(10)

# A name for the physical pad that outlives a reconnect and a reboot, for the
# page to keep a colour by (pad-colour.mjs). Its Bluetooth address never leaves
# this file: the name is eight hex digits of a hash of it, salted with this
# machine's id so that it cannot be searched back to an address. None when the
# device has no address (a wired pad says an empty `uniq`).
def pad_name(device):
    try:
        uniq = (device / "uniq").read_text().strip().lower()
    except OSError:
        return None
    if not uniq:
        return None
    try:
        salt = Path("/etc/machine-id").read_text().strip()
    except OSError:
        salt = ""
    return hashlib.sha256((salt + "|" + uniq).encode()).hexdigest()[:8]

def pad_status():
    rows = []
    for device in xbox_inputs():
        event = next(device.glob("event*"), None)
        if not event:
            continue
        try:
            with open("/dev/input/" + event.name, "rb", buffering=0) as fd:
                bits = bytearray(96)
                fcntl.ioctl(fd, 0x80604518, bits)  # EVIOCGKEY(96)
            codes = (304, 305, 307, 308, 310, 311, 314, 315)
            mask = sum(((bits[key // 8] >> (key % 8)) & 1) << i for i, key in enumerate(codes))
            row = {"key": device.name, "mask": mask, "level": pad_levels.get(device.name)}
            name = pad_name(device)
            if name:
                row["id"] = name
            rows.append(row)
        except OSError:
            continue
    return rows


class Handler(BaseHTTPRequestHandler):
    def allowed(self):
        return (self.path in ("/volume", "/volume/events", "/mic/events", "/pads") and
                self.headers.get("Host") == f"127.0.0.1:{PORT}" and
                self.headers.get("Origin") in ORIGINS)

    def cors(self):
        self.send_header("Access-Control-Allow-Origin", self.headers["Origin"])
        self.send_header("Vary", "Origin")
        self.send_header("Cache-Control", "no-store")

    def do_OPTIONS(self):
        if not self.allowed():
            return self.send_error(403)
        self.send_response(204)
        self.cors()
        self.send_header("Access-Control-Allow-Methods", "GET")
        self.send_header("Access-Control-Allow-Headers", "Authorization")
        self.send_header("Access-Control-Allow-Private-Network", "true")
        self.end_headers()

    def do_GET(self):
        if not self.allowed():
            return self.send_error(403)
        if self.path == "/mic/events":
            self.stream_microphone()
            return
        if self.path == "/volume/events":
            self.stream_levels()
            return
        try:
            body = json.dumps(pad_status()).encode() if self.path == "/pads" else output_level()
        except (OSError, ValueError, subprocess.SubprocessError):
            return self.send_error(503)
        self.send_response(200)
        self.cors()
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def stream_levels(self):
        self.send_response(200)
        self.cors()
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        with subprocess.Popen(["pactl", "subscribe"], stdout=subprocess.PIPE,
                              env={**os.environ, "LC_ALL": "C"}) as events:
            try:
                previous = None
                dirty = True
                while True:
                    if dirty:
                        current = output_level()
                        if previous != current:
                            self.wfile.write(b"data: " + current + b"\n\n")
                            previous = current
                    ready, _, _ = select.select([events.stdout], [], [], 8)
                    if ready:
                        data = os.read(events.stdout.fileno(), 65536)
                        if not data:
                            break
                        dirty = b"on sink #" in data or b"on server" in data
                    else:
                        self.wfile.write(b": alive\n\n")
                        dirty = True
            except (OSError, ValueError, subprocess.SubprocessError):
                pass
            finally:
                events.terminate()

    def microphone_allowed(self):
        authorization = self.headers.get("Authorization", "")
        if not re.fullmatch(r"Bearer [a-f0-9-]{36}", authorization):
            return False
        # The origin was checked against the installation's allowlist in do_GET.
        request = Request(self.headers["Origin"] + "/microphone-access",
                          headers={"Authorization": authorization})
        try:
            with mic_verifier.open(request, timeout=2) as response:
                return response.status == 204
        except (OSError, ValueError):
            return False

    def stream_microphone(self):
        if os.environ.get("RAX_FF1_HEADSET_MIC") != "1":
            return self.send_error(404)
        if not self.microphone_allowed():
            return self.send_error(403)
        try:
            sources = (line.split() for line in pulse("list", "short", "sources").splitlines())
            source = next((s[1] for s in sources if len(s) > 1 and s[1].startswith("alsa_input.usb-")
                           and "blackshark" in s[1].lower()), None)
            if not source:
                return self.send_error(503)
            capture = subprocess.Popen(
                ["parec", "--device=" + source, "--raw", "--format=s16le", "--channels=1",
                 "--rate=16000", "--latency-msec=40", "--client-name=Rax mic meter",
                 "--stream-name=BlackShark amplitude"],
                stdout=subprocess.PIPE)
        except (OSError, subprocess.SubprocessError):
            return self.send_error(503)
        captions = None
        if os.environ.get("RAX_FF1_CAPTIONS") == "1":
            from ff1_caption import Captions
            captions = Captions()
        next_auth = time.monotonic() + 4
        last_level = None
        last_sent = 0
        ceiling = -30.0
        try:
            self.send_response(200)
            self.cors()
            self.send_header("Content-Type", "text/event-stream")
            self.end_headers()
            with capture.stdout:
                while samples := capture.stdout.read(1280):
                    if time.monotonic() >= next_auth:
                        if not self.microphone_allowed():
                            break
                        next_auth = time.monotonic() + 4
                    pcm = array.array("h", samples)
                    rms = math.sqrt(sum(x * x for x in pcm) / len(pcm)) / 32768
                    db = 20 * math.log10(max(0.000001, rms))
                    # Allow quiet speech to reach the top and leave room for louder voices.
                    ceiling = max(-32, min(-12, max(db, ceiling - 0.04)))
                    level = min(8, max(0, math.ceil(8 * (db + 62) / (ceiling + 62))))
                    now = time.monotonic()
                    if level != last_level or now - last_sent > 1:
                        self.wfile.write(f"data: {level}\n\n".encode())
                        last_level, last_sent = level, now
                    if captions:
                        captions.feed(samples, db)
                        while True:
                            try:
                                result = captions.results.get_nowait()
                            except queue.Empty:
                                break
                            self.wfile.write(b"event: caption\ndata: " + json.dumps(result).encode() + b"\n\n")
        except (OSError, ValueError):
            pass
        finally:
            if captions:
                captions.closed.set()
            capture.terminate()
            capture.wait()

    def log_message(self, *args):
        pass


if __name__ == "__main__":
    threading.Thread(target=watch_pad_levels, daemon=True).start()
    threading.Thread(target=watch_wheel, daemon=True).start()
    ThreadingHTTPServer(("127.0.0.1", PORT), Handler).serve_forever()
