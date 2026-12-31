#!/usr/bin/env python3
"""Choose a remote Mac and run a browser or Swift job with explicit inputs."""
import argparse
import base64
from concurrent.futures import ThreadPoolExecutor
import hashlib
import json
import os
from pathlib import Path
import shlex
import socket
import struct
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
HOSTS = {"poorslice": "poorslice", "chicken": "chicken-ts", "panda": "panda-ts"}
PREFERENCE = {"browser": ("poorslice", "panda", "chicken"),
              "swift": ("poorslice", "chicken", "panda")}
PREFERENCE["keeps"] = PREFERENCE["browser"]
KEEPS = ["system/tests/keeps-collection.browser.mjs", "system/public/aesthetic.computer/lib/keeps/collection.mjs",
         "system/public/aesthetic.computer/lib/keeps/token-record.mjs", "system/public/aesthetic.computer/lib/keeps/token-record.css",
         *["system/public/kidlisp.com/" + name + ".html" for name in ("buy", "keeps", "keeps-tech", "index")]]
PACKAGES = {"slab/macos-audio": [], "slab/packages/ACWaveform": [],
            "slab/menubar-swift": ["slab/packages/ACWaveform"]}
PRODUCTS = {"slab/macos-audio": "ac-audio-room", "slab/menubar-swift": "slab-menubar-swift"}


def remote(host, kind, payload=None):
    worker = (HERE / "machine-worker.py").read_text()
    command = shlex.join(["python3", "-c", worker, host, kind, "probe" if payload is None else "run"])
    return subprocess.run(["ssh", "-T", "-oBatchMode=yes", "-oConnectTimeout=3", "-oConnectionAttempts=1",
                           "-oServerAliveInterval=10", "-oServerAliveCountMax=2", HOSTS[host], command],
                          input=payload or b"", stdout=subprocess.PIPE, stderr=subprocess.PIPE if payload is None else None,
                          timeout=13 if payload is None else 950)


def probe(host, kind):
    try:
        p = remote(host, kind)
        if p.returncode:
            return dict(host=host, reasons=["unreachable" if p.returncode == 255 else "probe failed"])
        info = json.loads(p.stdout)
        if info["host"] != host:
            raise ValueError
        return info
    except (subprocess.TimeoutExpired, ValueError, OSError, KeyError):
        return dict(host=host, reasons=["no valid response"])


def rank(reports, kind):
    order = PREFERENCE[kind]
    for m in reports:
        m["score"] = None
        if m["reasons"]:
            continue
        # A busy first choice can lose to a quiet machine. Cap free disk's
        # contribution so that larger drives do not dominate CPU headroom.
        m["score"] = round(100 - 12 * order.index(m["host"]) - 35 * m["load"] / m["cores"]
                           + .2 * m["memory"] + .05 * min(100, m["disk"]), 1)
    return sorted(reports, key=lambda m: (m["score"] is None, -(m["score"] or 0), order.index(m["host"])))


def choose(kind, pin=None):
    local = socket.gethostname().lower().split(".")[0]
    names = [n for n in PREFERENCE[kind] if n != local and (not pin or n == pin)]
    with ThreadPoolExecutor(max_workers=3) as pool:
        reports = rank(list(pool.map(lambda name: probe(name, kind), names)), kind)
    selected = next((m["host"] for m in reports if m["score"] is not None), None)
    return selected, reports


def inputs(kind, args):
    if kind == "browser":
        if args.html.suffix.lower() not in (".html", ".htm") or not all(1 <= n <= 8192 for n in (args.width,args.height)):
            raise ValueError("expected trusted HTML and dimensions between 1 and 8192")
        return {"page.html": args.html}
    if kind == "keeps":
        paths = [ROOT / f for f in KEEPS]
    else:
        paths = []
        for package in [args.package, *PACKAGES[args.package]]:
            folder = ROOT / package
            paths.append(folder / "Package.swift")
            for part in ["Sources", "Tests"]:
                paths.extend((folder / part).rglob("*.swift"))
    if any(p.resolve() != p or not p.is_file() for p in paths):
        raise ValueError("missing input or symbolic link")
    return {str(p.relative_to(ROOT)): p for p in paths}


def receive(raw, output, kind, args):
    digest, _, data = raw.partition(b"\n")
    if not data or hashlib.sha256(data).hexdigest().encode() != digest:
        raise ValueError("artifact hash mismatch")
    if kind == "browser" and (not data.startswith(b"\x89PNG\r\n\x1a\n") or
                              data[16:24] != struct.pack(">II", args.width, args.height) or
                              data[-8:] != b"IEND\xaeB\x60\x82"):
        raise ValueError("invalid screenshot")
    with tempfile.NamedTemporaryFile(dir=output.parent) as tmp:
        tmp.write(data)
        tmp.flush()
        if kind == "swift":
            os.fchmod(tmp.fileno(), 0o700)
        os.link(tmp.name, output)
    print(output)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    jobs = parser.add_subparsers(dest="job", required=True)
    for name in ["choose", "browser", "keeps", "swift"]:
        p = jobs.add_parser(name)
        p.add_argument("--host", choices=HOSTS)
        if name == "choose":
            p.add_argument("kind", choices=PREFERENCE)
            p.add_argument("--json", action="store_true")
        if name == "browser":
            p.add_argument("html", type=Path)
            p.add_argument("out", type=Path)
            p.add_argument("--width", type=int, default=1440)
            p.add_argument("--height", type=int, default=900)
        if name == "swift":
            p.add_argument("package", choices=PACKAGES)
            p.add_argument("-c", "--configuration", choices=["debug","release"], default="debug")
            p.add_argument("--product", choices=PRODUCTS.values())
            p.add_argument("--out", type=Path)
    args = parser.parse_args()
    kind = getattr(args, "kind", args.job)
    out = getattr(args, "out", None)
    if out and (out.exists() or not out.parent.is_dir()):
        parser.error("choose a new output path in an existing directory")
    if args.job == "swift" and bool(out) != bool(args.product):
        parser.error("use --product and --out together")
    if args.job == "swift" and args.product and PRODUCTS.get(args.package) != args.product:
        parser.error("product does not belong to this package")
    chosen, reports = choose(kind, args.host)
    if getattr(args,"json",False):
        print(json.dumps(dict(selected=chosen, reports=reports)))
        return 0 if chosen else 75
    for m in reports:
        status = ", ".join(m["reasons"]) or f"score {m['score']}"
        stats = f" · load {m['load']}/{m['cores']} · memory available {m['memory']}% · {m['disk']} GiB free" if "load" in m else ""
        print(f"{m['host']}  {status}{stats}", file=sys.stderr)
    if not chosen:
        print("No eligible remote Mac. Deferred.", file=sys.stderr)
        return 75
    if args.job == "choose":
        print(chosen)
        return 0
    print(f"Running {kind} on {chosen}", file=sys.stderr)
    files = inputs(kind,args)
    payload = dict(kind=kind, inputs={name: base64.b64encode(p.read_bytes()).decode() for name,p in files.items()})
    if kind == "browser":
        payload.update(size=f"{args.width},{args.height}")
    if kind == "swift":
        payload.update(package=args.package, configuration=args.configuration, product=args.product)
    result = remote(chosen,kind,json.dumps(payload).encode())
    if result.returncode:
        return result.returncode
    if out:
        receive(result.stdout,out,kind,args)
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (ValueError, OSError, subprocess.TimeoutExpired) as e:
        sys.exit("ac-machine: " + ("remote timeout" if isinstance(e, subprocess.TimeoutExpired) else str(e)))
