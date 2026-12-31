"""Run a single typed job inside a private working directory on a fleet Mac."""
import base64
import fcntl
import hashlib
import json
import os
from pathlib import Path
import shutil
import socket
import subprocess
import sys
import tempfile

HOME = Path.home()
ROOT = HOME / "aesthetic-computer"
BASE = HOME / ".local/share/ac-browser-render"
PLAY = BASE / "playwright-1.60.0"
SHELL = (BASE / "chrome-headless-shell").resolve()
STATE = HOME / ".local/share/ac-machine"
GUARD = HOME / ".local/bin/ac-performance-guard"
if not GUARD.is_file():
    GUARD = ROOT / "toolchain/macos/performance-guard.sh"


def headroom(cores, load, memory, disk):
    if disk < 20:
        yield "less than 20 GiB free"
    if memory < 15:
        yield "memory below 15%"
    if cores <= 0 or load > cores * 1.5:
        yield "high load"


def check(host, kind):
    reasons = []
    if socket.gethostname().split(".")[0].lower() != host:
        reasons.append("host mismatch")
    if kind in ("browser", "keeps") and not os.access(SHELL, os.X_OK):
        reasons.append("missing headless shell")
    if kind == "keeps":
        package = PLAY / "node_modules/playwright/package.json"
        if not shutil.which("node") or not package.is_file() or json.loads(package.read_text())["version"] != "1.60.0":
            reasons.append("needs Playwright 1.60.0 and Node")
    if kind == "swift" and shutil.which("swift") != str(HOME / ".local/bin/swift"):
        reasons.append("missing Swift guard")
    if not GUARD.is_file():
        reasons.append("missing admission guard")
    else:
        gate = subprocess.run(["/bin/bash", str(GUARD), "--admit", "fleet " + kind, str(HOME)],
                              capture_output=True, timeout=10)
        if gate.returncode:
            reasons.append("guard deferred" if gate.returncode == 75 else "guard unavailable")
    raw = subprocess.check_output(["sysctl", "-n", "hw.logicalcpu", "kern.memorystatus_level"], text=True)
    cores, memory = map(int, raw.split())
    load = os.getloadavg()[0]
    disk = shutil.disk_usage(HOME).free / 2**30
    reasons.extend(headroom(cores, load, memory, disk))
    return dict(host=host, cores=cores, load=round(load, 2), memory=memory,
                disk=round(disk, 1), reasons=reasons)


def run(cmd, cwd, timeout):
    result = subprocess.run(cmd, cwd=cwd, stdin=subprocess.DEVNULL, stdout=sys.stderr, timeout=timeout)
    if result.returncode:
        sys.exit(result.returncode if result.returncode > 0 else 1)


def job(spec):
    kind = spec["kind"]
    with tempfile.TemporaryDirectory(prefix="job-", dir=PLAY if kind == "keeps" else STATE) as temp:
        root = Path(temp)
        for name, value in spec["inputs"].items():
            path = root / name
            if Path(name).is_absolute() or ".." in Path(name).parts:
                raise ValueError("invalid path")
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(base64.b64decode(value, validate=True))
        if kind == "keeps":
            os.environ["AC_HEADLESS_SHELL"] = str(SHELL)
            run(["node", "system/tests/keeps-collection.browser.mjs"], root, 200)
            return
        if kind == "browser":
            output = root / "shot.png"
            run([str(SHELL), "--headless", "--no-first-run", "--disable-background-networking",
                 "--user-data-dir=" + str(root / "profile"), "--window-size=" + spec["size"],
                 "--virtual-time-budget=2000", "--screenshot=" + str(output), (root / "page.html").as_uri()], root, 45)
        elif kind == "swift":
            package = root / spec["package"]
            if not package.resolve().is_relative_to(root):
                raise ValueError("invalid package")
            args = ["swift", "build", "-c", spec["configuration"]]
            if spec["product"]:
                args += ["--product", spec["product"]]
            run(args, package, 900)
            if not spec["product"]:
                return
            output = (package / ".build" / spec["configuration"] / spec["product"]).resolve()
            if not output.is_relative_to(package / ".build") or not os.access(output, os.X_OK):
                raise ValueError("expected executable product")
        else:
            raise ValueError("unknown job")
        data = output.read_bytes()
        sys.stdout.buffer.write(hashlib.sha256(data).hexdigest().encode() + b"\n" + data)


def main():
    os.environ["PATH"] = f"{HOME}/.local/bin:/opt/homebrew/bin:" + os.environ["PATH"]
    os.environ.pop("AC_PERFORMANCE_ALLOW_PRESSURE", None)
    os.umask(0o077)
    host, kind, action = sys.argv[1:]
    info = check(host, kind)
    STATE.mkdir(parents=True, exist_ok=True)
    with (STATE / "worker.lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            info["reasons"].append("busy")
        if action == "probe":
            print(json.dumps(info))
            return
        if info["reasons"]:
            print(", ".join(info["reasons"]), file=sys.stderr)
            sys.exit(75)
        spec = json.load(sys.stdin)
        if spec["kind"] != kind:
            raise ValueError("job mismatch")
        job(spec)


if __name__ == "__main__":
    main()
