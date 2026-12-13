#!/usr/bin/python3
"""Render the local Tailscale view as a GNOME desktop background."""
import argparse
import fcntl
import hashlib
import json
import math
import re
import socket
import subprocess
import tempfile
from pathlib import Path

import cairo
import gi

gi.require_version("Pango", "1.0")
gi.require_version("PangoCairo", "1.0")
from gi.repository import Gio, GLib, Pango, PangoCairo
from PIL import Image, ImageDraw

DIRECTORY = Path.home() / ".local/share/slab-tailnet"
KEYS = ("picture-uri", "picture-uri-dark")
BACKGROUND = "#191626"
TEXT = "#f1ebff"
MUTED = "#aaa1ba"
SELF = "#d8b3ff"


def name(node, fallback):
    label = (node.get("DNSName") or "").split(".")[0] or node.get("HostName")
    if label and label != "device-of-shared-to-user":
        return label
    addresses = node.get("TailscaleIPs") or []
    return addresses[0] if addresses else fallback


def snapshot():
    host = socket.gethostname().split(".")[0]
    try:
        result = subprocess.run(["tailscale", "status", "--json"], capture_output=True,
                                timeout=8, check=False)
        status = json.loads(result.stdout)
    except (OSError, ValueError, subprocess.TimeoutExpired):
        status = {}
    self_node = status.get("Self") or {}
    state = status.get("BackendState") or "Unavailable"
    peers = []
    if state == "Running" and self_node.get("Online"):
        peers = [(name(peer, "unnamed"), bool(peer.get("Online")))
                 for peer in (status.get("Peer") or {}).values()]
        peers.sort(key=lambda peer: (not peer[1], peer[0].casefold(), peer[0]))
        summary = f"{sum(online for _, online in peers)} / {len(peers)} online"
    else:
        summary = "Offline" if state == "Running" else state
    tailnet = status.get("CurrentTailnet") or {}
    tailnet_name = tailnet.get("Name") or tailnet.get("MagicDNSSuffix") or status.get("MagicDNSSuffix")
    return name(self_node, host), summary, tailnet_name, local_network(), peers


def local_network():
    try:
        gi.require_version("NM", "1.0")
        from gi.repository import NM
        client = NM.Client.new(None)
        active = client.get_primary_connection()
        if active:
            for device in active.get_devices():
                if isinstance(device, NM.DeviceWifi):
                    ap = device.get_active_access_point()
                    if ap and ap.get_ssid():
                        return "Wi-Fi", NM.utils_ssid_to_utf8(ap.get_ssid().get_data())
                if isinstance(device, NM.DeviceEthernet):
                    return "Ethernet", active.get_id()
    except (ValueError, ImportError, GLib.Error):
        pass
    return None


def terminal_font():
    schemas = Gio.SettingsSchemaSource.get_default()
    if schemas.lookup("org.gnome.Terminal.ProfilesList", True):
        profiles = Gio.Settings.new("org.gnome.Terminal.ProfilesList")
        profile_id = profiles.get_string("default")
        path = f"/org/gnome/terminal/legacy/profiles:/:{profile_id}/"
        profile = Gio.Settings.new_with_path("org.gnome.Terminal.Legacy.Profile", path)
        if not profile.get_boolean("use-system-font"):
            return profile.get_string("font")
    return Gio.Settings.new("org.gnome.desktop.interface").get_string("monospace-font-name")


def text_mask(text, font, width):
    ctx = cairo.Context(cairo.ImageSurface(cairo.FORMAT_A8, 1, 1))
    layout = PangoCairo.create_layout(ctx)
    layout.set_font_description(font)
    layout.set_single_paragraph_mode(True)
    layout.set_text(text, -1)
    layout.set_width(width * Pango.SCALE)
    layout.set_ellipsize(Pango.EllipsizeMode.END)
    ink, logical = layout.get_pixel_extents()
    left = min(0, ink.x)
    right = max(logical.width, ink.x + ink.width)
    surface = cairo.ImageSurface(cairo.FORMAT_A8, max(1, right - left), logical.height)
    ctx = cairo.Context(surface)
    ctx.move_to(-left, 0)
    PangoCairo.show_layout(ctx, layout)
    surface.flush()
    return Image.frombytes("L", (surface.get_width(), surface.get_height()),
                           bytes(surface.get_data()), "raw", "L", surface.get_stride())


def render(host, summary, tailnet, network, peers, font_name):
    image = Image.new("RGB", (2560, 1440), BACKGROUND)
    font = Pango.FontDescription.from_string(font_name)
    lines = [(f"{host} · {summary}", SELF)]
    if tailnet:
        lines.append((f"Tailnet · {tailnet}", TEXT))
    if network:
        kind, network_name = network
        lines.append((f"{kind} · {network_name}", MUTED))

    # Leave room above the first line for the GNOME panel.
    x, y = 24, 48
    for line, color in lines:
        mask = text_mask(line, font, image.width - 2 * x)
        image.paste(color, (x, y), mask)
        y += mask.height + 2

    if peers:
        draw = ImageDraw.Draw(image)
        y += 8
        labels = [(text_mask(peer, font, 360), online) for peer, online in peers]
        max_width = max(mask.width for mask, _ in labels) + 32
        max_columns = max(1, (image.width - 2 * x) // max_width)
        columns = min(max_columns, math.ceil(len(peers) / 12))
        rows = math.ceil(len(peers) / columns)
        line_height = max(mask.height for mask, _ in labels) + 2
        for start in range(0, len(labels), rows):
            column = labels[start:start + rows]
            for index, (mask, online) in enumerate(column):
                top = y + index * line_height
                mid = top + mask.height // 2
                color = "#a2e7cc" if online else MUTED
                draw.ellipse((x, mid-2, x+4, mid+2), outline=color, fill=color if online else None)
                image.paste(TEXT if online else MUTED, (x+10, top), mask)
            x += max(mask.width for mask, _ in column) + 32
    return image


def is_our_frame(uri):
    prefix = DIRECTORY.as_uri() + "/"
    return uri.startswith(prefix) and re.fullmatch(r"tailnet-[0-9a-f]{20}\.png", uri[len(prefix):]) is not None


def update(activate):
    settings = Gio.Settings.new("org.gnome.desktop.background")
    current = {key: settings.get_string(key) for key in KEYS}
    keys = [key for key in KEYS if activate or is_our_frame(current[key])]
    if not keys:
        return
    backup = DIRECTORY / "previous.json"
    if activate:
        previous = json.loads(backup.read_text()) if backup.exists() else {}
        previous.update({k: v for k, v in current.items() if not is_our_frame(v)})
        write_json(backup, previous)

    view = (*snapshot(), terminal_font())
    digest = hashlib.sha256(Path(__file__).read_bytes() + json.dumps(view).encode()).hexdigest()
    frame = DIRECTORY / f"tailnet-{digest[:20]}.png"
    if not frame.exists():
        with tempfile.TemporaryDirectory(dir=DIRECTORY) as staging:
            tmp = Path(staging) / "frame.png"
            render(*view).save(tmp)
            tmp.replace(frame)
    settings.delay()
    for key in keys:
        if current[key] != frame.as_uri():
            settings.set_string(key, frame.as_uri())
    settings.apply()
    Gio.Settings.sync()
    active = {frame.as_uri()} | {current[key] for key in KEYS if key not in keys}
    for old in DIRECTORY.glob("tailnet-*.png"):
        if old.as_uri() not in active:
            old.unlink()


def write_json(path, data):
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(data))
    tmp.replace(path)


def restore():
    backup = DIRECTORY / "previous.json"
    if backup.exists():
        settings = Gio.Settings.new("org.gnome.desktop.background")
        for key, uri in json.loads(backup.read_text()).items():
            if is_our_frame(settings.get_string(key)):
                settings.set_string(key, uri)
        Gio.Settings.sync()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    actions = parser.add_mutually_exclusive_group()
    actions.add_argument("--activate", action="store_true")
    actions.add_argument("--restore", action="store_true")
    args = parser.parse_args()
    DIRECTORY.mkdir(parents=True, exist_ok=True, mode=0o700)
    with (DIRECTORY / "lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        if args.restore:
            restore()
        else:
            update(args.activate)
