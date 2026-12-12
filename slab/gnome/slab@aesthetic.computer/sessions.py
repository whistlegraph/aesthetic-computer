"""Publish live Fedora sessions to the Prox ledger and tint their own PTYs."""
import datetime
import fcntl
import json
import os
from pathlib import Path
import re
import select
import socket
import stat
import sys
import tempfile
import time

STATE = Path(os.getenv("SLAB_HOME", Path.home() / ".local/share/slab")) / "state"
LEDGER = Path(os.getenv("XDG_CONFIG_HOME", Path.home() / ".config")) / "slab/ledger/local.json"
HOST = socket.gethostname().split(".")[0]
# The dark -aesthetic profiles in slab/bin/slab-aesthetic-profiles.swift.
COLORS = dict(blank="463264", working="563a7a", rendering="563a7a", awaiting="7a2b52",
              complete="33285a", interrupted="33285a", stale="2a2038")
MASK = (1 << 64) - 1


def seed(text):
    value = 0xcbf29ce484222325
    for byte in text.strip().lower().encode():
        value = ((value ^ byte) * 0x100000001b3) & MASK
    return value or 0x9e3779b97f4a7c15


def rock_name(session):
    # SigilRenderer.name(forSessionId:), shared with Aesel's proxEggName.
    state = seed(session) ^ 0x5e5a11ed000bb1e5

    def draw(n):
        nonlocal state
        state = (state + 0x9e3779b97f4a7c15) & MASK
        z = ((state ^ (state >> 30)) * 0xbf58476d1ce4e5b9) & MASK
        z = ((z ^ (z >> 27)) * 0x94d049bb133111eb) & MASK
        return (z ^ (z >> 31)) % n

    name = ""
    for i in range(3 + draw(4)):
        letters = "aeiou" if i % 2 else "bdfgklmnprstvz"
        name += letters[draw(len(letters))]
    return name


def live_markers():
    result = []
    for path in sorted((STATE / "active-prompts").glob("*")):
        if path.name.endswith(".tmp") or path.is_symlink():
            continue
        try:
            marker = json.loads(path.read_bytes())
            pid = int(marker["agent_pid"])
            proc = Path("/proc") / str(pid)
            if pid <= 1 or proc.stat().st_uid != os.getuid() or marker["session_id"] != path.name:
                continue
            # Compare start time to marker mtime to reject recycled PIDs.
            boot = time.time() - time.clock_gettime(time.CLOCK_BOOTTIME)
            fields = (proc / "stat").read_text().rsplit(")", 1)[1].split()
            marker["mtime"] = path.stat().st_mtime
            if fields[0] == "Z" or boot + int(fields[19]) / os.sysconf("SC_CLK_TCK") > marker["mtime"] + 1:
                continue
            marker["terminal_device"] = int(fields[4])
            marker["foreground"] = fields[2] == fields[5]
            result.append(marker)
        except (OSError, ValueError, KeyError, TypeError, IndexError):
            continue
    return result


def entry(marker):
    sid = marker["session_id"]
    private = marker.get("private", False)
    subject = "private" if private else str(marker.get("summary") or marker.get("subject") or "")
    name = rock_name(sid)
    try:
        updated = datetime.datetime.fromisoformat(marker["updated"].replace("Z", "+00:00")).timestamp() * 1000
    except (KeyError, ValueError, AttributeError):
        updated = marker["mtime"] * 1000
    return dict(id=sid, host=HOST, name=name, kind="session", agentType=marker.get("agent_type", "claude"),
                subject=subject, status=marker.get("state", "working"), updated=updated,
                seed=f"{seed(sid + chr(1) + subject):016x}", cwd="" if private else marker.get("cwd", ""))


def publish(entries):
    LEDGER.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(mode="w", dir=LEDGER.parent, delete=False) as f:
        json.dump(dict(host=HOST, ip="", updatedAt=time.time() * 1000, entries=entries), f)
    os.replace(f.name, LEDGER)


def terminal(marker):
    tty = str(marker.get("tty", "")).removeprefix("/dev/")
    if not re.fullmatch(r"pts/[0-9]+", tty):
        return None
    path = "/dev/" + tty
    try:
        device = os.stat(path)
        if (device.st_uid == os.getuid() and stat.S_ISCHR(device.st_mode) and marker["foreground"]
                and marker["terminal_device"] == device.st_rdev):
            return path
    except (OSError, ValueError):
        pass
    return None


def tint(active, markers):
    wanted = {}
    for marker in markers:
        path = terminal(marker)
        if path:
            wanted[path] = COLORS.get(marker.get("state"), COLORS["blank"])
    for path in active.keys() - wanted.keys():
        fd, _ = active.pop(path)
        try:
            os.write(fd, b"\x1b]111\x07")
        except OSError:
            pass
        os.close(fd)
    for path, color in wanted.items():
        if path in active and active[path][1] == color:
            continue
        try:
            if path not in active:
                fd = os.open(path, os.O_WRONLY | os.O_NOCTTY | os.O_NONBLOCK | os.O_NOFOLLOW)
                active[path] = fd, None
            fd, _ = active[path]
            os.write(fd, f"\x1b]11;#{color}\x07".encode())
            active[path] = fd, color
        except OSError:
            if path in active:
                os.close(active.pop(path)[0])


def ancestors(pid):
    # The shell binds a session to a terminal that has one window per process (foot) by PID.
    result = []
    try:
        while pid > 1 and len(result) < 12:
            pid = int((Path("/proc") / str(pid) / "stat").read_text().rsplit(")", 1)[1].split()[1])
            result.append(pid)
    except (OSError, ValueError, IndexError):
        pass
    return result


def probe(probing, markers, names):
    """GNOME Terminal is one process for every window, so show each new session's
    name in its window title for a moment (title stack push, set, pop). The shell
    reads the title and learns which window holds the session."""
    now = time.monotonic()
    for marker in markers:
        sid = marker["session_id"]
        path = terminal(marker)
        started = probing.get(sid)
        if not path or started == 0 or (started and now - started < 2):
            continue
        try:
            fd = os.open(path, os.O_WRONLY | os.O_NOCTTY | os.O_NONBLOCK | os.O_NOFOLLOW)
            try:
                os.write(fd, b"\x1b[23;2t" if started else f"\x1b[22;2t\x1b]2;{token(names[sid])}\x07".encode())
            finally:
                os.close(fd)
        except OSError:
            pass
        probing[sid] = 0 if started else now
    for sid in probing.keys() - {m["session_id"] for m in markers}:
        del probing[sid]


def token(name):
    return f"◍ {name} · slab"


def run():
    active = {}
    probing = {}
    previous = None
    try:
        while True:
            markers = live_markers()
            entries = [entry(m) for m in markers]
            # Disambiguate sessions that hash to the same pronounceable name.
            seen = set()
            for row in entries:
                base = row["name"]
                while row["name"] in seen:
                    row["name"] = base + "-" + row["id"][:4] if row["name"] == base else row["name"] + "x"
                seen.add(row["name"])
            tint(active, markers)
            probe(probing, markers, {e["id"]: e["name"] for e in entries})
            if entries != previous:
                publish(entries)
                previous = entries
                pids = {m["session_id"]: ancestors(int(m["agent_pid"])) for m in markers}
                print(json.dumps([dict(id=e["id"], name=e["name"], host=HOST, status=e["status"], agentType=e["agentType"],
                                       seed=e["seed"], token=token(e["name"]), pids=pids[e["id"]]) for e in entries]), flush=True)
            # Parent closes its stdin pipe on disable or if the shell exits.
            if select.select([sys.stdin], [], [], 1)[0] and not sys.stdin.buffer.read(1):
                break
    finally:
        tint(active, [])
        publish([])


if __name__ == "__main__":
    LEDGER.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    with (LEDGER.parent / ".gnome.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        run()
