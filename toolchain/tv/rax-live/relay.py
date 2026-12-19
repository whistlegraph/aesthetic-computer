"""Keep the full ingest URL out of process arguments and service logs."""
import getpass
import fcntl
from contextlib import contextmanager
import json
import os
from pathlib import Path
import sys
from urllib.parse import urlsplit
import av

av.logging.set_level(av.logging.PANIC)
config = Path.home() / ".config/rax-live/tiktok.json"


def destination(server, key):
    parsed = urlsplit(server)
    if (parsed.scheme not in ("rtmp", "rtmps") or not parsed.hostname
            or parsed.username or parsed.password or parsed.query or parsed.fragment
            or not key or any(c.isspace() for c in server + key)):
        raise ValueError()
    return server.rstrip("/") + "/" + key.lstrip("/")


def setup():
    if not sys.stdin.isatty():
        sys.exit("Use ssh -t to enter LIVE Center details privately.")
    server = getpass.getpass("TikTok server URL (hidden): ").strip()
    key = getpass.getpass("Stream key (hidden): ").strip()
    destination(server, key)
    config.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    temp = config.with_suffix(".new")
    with temp.open("x") as out:
        json.dump([server, key], out)
    temp.replace(config)
    print("Saved privately. No broadcast started.")


def relay(url, confirm=False):
    # The camera sends H.264 and AAC headers up front. A full frame-rate
    # probe can queue 1.5 seconds of stale pictures in a live player. Bound
    # only the demuxer's probe and keep every buffered packet for remuxing.
    probe = {"fpsprobesize":"2", "analyzeduration":"80000"}
    with av.open(sys.stdin.buffer, format="flv", buffer_size=4096, container_options=probe) as source, \
            av.open(url, mode="w", format="flv", timeout=(10, 10),
                    options={"flush_packets":"1"}) as output:
        if confirm and (not source.streams.video or not source.streams.audio):
            raise ValueError("Missing camera stream")
        streams = {s.index: output.add_stream_from_template(s) for s in source.streams}
        for packet in source.demux():
            if packet.dts is not None:
                packet.stream = streams[packet.stream.index]
                output.mux(packet)
                if confirm and packet.stream.type == "video":
                    print("rax video", flush=True)
                    confirm = False


def read_target(path):
    if not path.is_file() or path.is_symlink() or path.stat().st_mode & 0o077:
        sys.exit("Destination missing or not private.")
    return destination(*json.loads(path.read_text()))


def youtube_target(filename):
    # Only use dedicated inputs. Default keys may auto-start unrelated shows.
    url = read_target(config.with_name(filename))
    endpoint = urlsplit(url)
    if (endpoint.scheme != "rtmps" or endpoint.hostname not in
            ("a.rtmps.youtube.com", "b.rtmps.youtube.com")):
        sys.exit("Expected YouTube's secure ingest server.")
    return url


@contextmanager
def exclusive_relay():
    # Check and start can race on different machines. The relay host decides.
    folder = os.open(config.parent, os.O_RDONLY | os.O_DIRECTORY)
    try:
        try:
            fcntl.flock(folder, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            sys.exit("A relay is already sending this camera.")
        yield
    finally:
        os.close(folder)


def main(mode, extra=None):
    os.umask(0o077)
    if extra is not None and (extra not in ("whistlegraph", "confirm") or mode not in ("check", "live")):
        sys.exit("Unknown destination.")
    if mode == "setup":
        setup()
    elif mode == "test":
        relay("rtmp://127.0.0.1:19435/live/private-test")
    elif mode in ("live", "check"):
        if not config.exists():
            sys.exit("No TikTok destination. Run ~/rax-live/setup first.")
        url = read_target(config)
        if extra == "confirm":
            if mode == "check":
                print("Rax relay with video confirmation")
                return
            with exclusive_relay():
                relay(url, confirm=True)
        elif extra:
            from simulcast import fanout
            targets = {"TikTok": url, "Whistlegraph": youtube_target("youtube-whistlegraph-rax.json")}
            if mode == "check":
                print("Whistlegraph simulcast configured")
                return
            with exclusive_relay():
                outputs = fanout(sys.stdin.buffer, targets)
            if not all(out.sent for out in outputs):
                sys.exit("One or more destinations did not receive packets.")
        elif mode == "live":
            with exclusive_relay():
                relay(url)
    else:
        sys.exit("Unknown mode.")


if __name__ == "__main__":
    try:
        main(*sys.argv[1:])
    except Exception:
        sys.exit("Check LIVE Center details and connection. Private URL suppressed.")
