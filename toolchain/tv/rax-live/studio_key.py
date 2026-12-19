"""Provision a Whistlegraph Twitch destination over SSH without opening Chrome."""
import getpass
import json
import re
import subprocess
import sys

SERVER = "rtmps://ingest.global-contribute.live-video.net:443/app"
SAVE = """cd ~/.config/rax-live && umask 077 &&
flock -n . sh -c 'set -C; cat > twitch-whistlegraph-rax.json'"""


def provision(key, run=subprocess.run):
    if not re.fullmatch(r"live_[0-9]{1,14}_[a-zA-Z0-9_-]{10,180}", key):
        raise ValueError("Invalid key format")
    run(["ssh", "-T", "-oBatchMode=yes", "jasellite", SAVE],
        input=json.dumps([SERVER, key]).encode(), check=True, timeout=12,
        stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)


if __name__ == "__main__":
    if not sys.stdin.isatty() or len(sys.argv) != 1:
        sys.exit("Use an interactive terminal. Never pass a stream key as an argument.")
    try:
        provision(getpass.getpass("Whistlegraph Twitch key (hidden): "))
    except (ValueError, OSError, subprocess.SubprocessError, EOFError):
        sys.exit("Check key format, relay access or an existing destination.")
    print("Saved on Jasellite. No stream started.")
