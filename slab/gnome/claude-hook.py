#!/usr/bin/env python3
"""Claude Code hook for Fedora: keep this session's Slab marker current.

Usage: claude-hook.py prompt|working|awaiting|complete|end   (hook JSON on stdin)
"""
import datetime
import json
import os
from pathlib import Path
import re
import sys

ACTIVE = Path(os.getenv("SLAB_HOME", Path.home() / ".local/share/slab")) / "state/active-prompts"


def agent_pid():
    # The hook runs under a shell under claude: walk up to the claude process.
    pid = os.getppid()
    for _ in range(8):
        try:
            if "claude" in Path(f"/proc/{pid}/comm").read_text():
                return pid
            pid = int(Path(f"/proc/{pid}/stat").read_text().rsplit(")", 1)[1].split()[1])
        except (OSError, ValueError, IndexError):
            break
        if pid <= 1:
            break
    return 0


def main():
    event = sys.argv[1]
    data = json.load(sys.stdin)
    sid = str(data.get("session_id", ""))
    if not re.fullmatch(r"[\w-]{1,80}", sid):
        return
    path = ACTIVE / sid
    if event == "end":
        path.unlink(missing_ok=True)
        return
    try:
        marker = json.loads(path.read_bytes())
    except (OSError, ValueError):
        marker = {}
    if event == "awaiting":
        # Only a question for the user counts; the idle reminder does not.
        kind = str(data.get("notification_type", "")) + " " + str(data.get("message", ""))
        if not re.search(r"permission|elicitation|approv", kind, re.I):
            return
    if event == "prompt":
        prompt = " ".join(str(data.get("prompt", "")).split())
        words = prompt.split(" ")
        summary = " ".join(words[:7])
        if len(summary) > 48:
            summary = summary[:45] + "…"
        elif len(words) > 7:
            summary += "…"
        marker.update(subject=prompt[:140], summary=summary)
        event = "working"
    elif not marker or marker.get("state") == event:
        if marker:
            return
    pid = marker.get("agent_pid") or agent_pid()
    if not pid:
        return
    try:
        tty = os.readlink(f"/proc/{pid}/fd/0").removeprefix("/dev/")
    except OSError:
        tty = ""
    marker.update(session_id=sid, agent_pid=pid, agent_type="claude", tty=tty, state=event,
                  cwd=data.get("cwd", marker.get("cwd", "")),
                  updated=datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"))
    ACTIVE.mkdir(mode=0o700, parents=True, exist_ok=True)
    tmp = path.with_name(sid + ".tmp")
    tmp.write_text(json.dumps(marker))
    os.replace(tmp, path)


if __name__ == "__main__":
    try:
        main()
    except Exception:  # a hook must never get in the agent's way
        pass
