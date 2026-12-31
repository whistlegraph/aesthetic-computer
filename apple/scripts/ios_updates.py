#!/usr/bin/env python3
"""Compare paired physical iPhones and iPads with Apple's public OS releases.

Run with python3 apple/scripts/ios_updates.py on a Mac with Xcode. Only the
public catalog is fetched. Device matching happens locally. Exit 0 means
every paired device was live and matched a current public OS build, 1 means
an update or verification is needed, and 2 means inventory was unavailable.
This does not establish whether a specific vulnerability is fixed.
"""
import json
import re
import subprocess
import sys
import urllib.request
from datetime import datetime, timedelta, timezone


CURRENT = "matches latest public OS build"


def devicectl(*args):
    # Capture diagnostics too. Xcode can include names and device IDs in errors.
    try:
        result = subprocess.run(
            ["xcrun", "devicectl", *args, "--timeout", "12", "--quiet", "--json-output", "-"],
            capture_output=True, timeout=18, check=True,
        )
        payload = json.loads(result.stdout)["result"]
        return payload if isinstance(payload, dict) else {}
    except (OSError, subprocess.SubprocessError, ValueError, TypeError, KeyError):
        return {}


def fields(device):
    # Xcode 27 moves the hardware, connection and software fields into properties.
    props = device.get("properties") or {}
    hw = props.get("hardware") or device.get("hardwareProperties") or {}
    conn = props.get("connection") or device.get("connectionProperties") or {}
    software = props.get("software") or device.get("deviceProperties") or {}
    version = software.get("osVersionNumber")
    if isinstance(version, dict):
        version = version.get("stringValue")
    versions = software.get("osBuildVersions") or {}
    build = (versions.get("buildVersion") or {}).get("name") or software.get("osBuildUpdate")
    seen = conn.get("lastConnectionDate")
    if isinstance(seen, (int, float)):
        try:
            seen = (datetime(2001, 1, 1, tzinfo=timezone.utc) + timedelta(seconds=seen)).isoformat()
        except (OverflowError, ValueError):
            seen = None
    return hw, conn, version, build, seen


def version_key(text):
    if isinstance(text, str) and re.fullmatch(r"[0-9]{1,3}(?:\.[0-9]{1,3}){1,2}", text):
        return tuple(map(int, text.split("."))) + (0,) * (2 - text.count("."))


def compare(product, version, build, releases, today):
    supported = [
        item for item in releases
        if isinstance(item, dict) and product and isinstance(item.get("SupportedDevices"), list)
        and product in item["SupportedDevices"]
        and isinstance(item.get("PostingDate") or "", str)
        and isinstance(item.get("ExpirationDate") or "", str)
        and (item.get("PostingDate") or "") <= today < (item.get("ExpirationDate") or "9999-12-31")
        and version_key(item.get("ProductVersion")) and item.get("Build")
    ]
    if not supported or not version_key(version) or not build:
        return "OS comparison unavailable"
    latest = max(supported, key=lambda item: version_key(item["ProductVersion"]))["ProductVersion"]
    if version_key(version) < version_key(latest):
        return f"update available to {latest}"
    if any(version_key(version) == version_key(item["ProductVersion"]) and build == item["Build"]
           for item in supported):
        return CURRENT
    return f"build unverified against public {latest}"


def report(devices, releases, today):
    statuses = []
    for device in devices:
        try:
            hw, conn, version, build, seen = fields(device)
            if not isinstance(hw, dict) or not isinstance(conn, dict):
                raise TypeError
        except (AttributeError, TypeError):
            print("Unreadable Xcode device record.", file=sys.stderr)
            return 2
        if (hw.get("platform") not in ("iOS", "iPadOS") or hw.get("reality", "physical") != "physical"
                or conn.get("pairingState") != "paired"):
            continue
        live = False
        identifier = device.get("identifier")
        if isinstance(identifier, str) and identifier and conn.get("state", conn.get("tunnelState")) != "unavailable":
            # The details command can succeed with cached data when the phone is offline.
            detail = devicectl("device", "info", "details", "--device", identifier)
            if detail.get("identifier") == identifier:
                try:
                    hardware, link, current, current_build, last = fields(detail)
                    if hardware.get("productType") and hardware["productType"] != hw.get("productType"):
                        link = {}
                except (AttributeError, TypeError):
                    link = {}
                if isinstance(link, dict) and link.get("state", link.get("tunnelState")) == "connected":
                    live = True
                    version, build, seen = current, current_build, last
        source = "live" if live else f"cached, last seen {str(seen)[:10] if seen else 'unknown'}"
        status = compare(hw.get("productType"), version, build, releases, today)
        model = hw.get("marketingName") or hw.get("productType") or "Unknown model"
        print(f"{model}  {version or '?'} ({build or '?'})  {source}  {status}")
        statuses.append(live and status == CURRENT)
    if not statuses:
        print("No paired iPhone or iPad found in Xcode.", file=sys.stderr)
        return 2
    return 0 if all(statuses) else 1


def main():
    devices = devicectl("list", "devices").get("devices")
    if not isinstance(devices, list):
        print("Could not read Xcode device inventory.", file=sys.stderr)
        return 2
    try:
        with urllib.request.urlopen("https://gdmf.apple.com/v2/pmv", timeout=12) as response:
            releases = json.load(response)["PublicAssetSets"]["iOS"]
        if not isinstance(releases, list):
            raise ValueError
    except (OSError, KeyError, TypeError, ValueError):
        print("Apple's public OS catalog is unavailable.", file=sys.stderr)
        releases = []
    print("OS versions only. A current build does not confirm a hotd0g fix.")
    return report(devices, releases, datetime.now(timezone.utc).date().isoformat())


if __name__ == "__main__":
    sys.exit(main())
