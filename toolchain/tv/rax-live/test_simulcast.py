"""Use the five-second Rax camera preview. No accounts or external destinations."""
import hashlib
import io
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
import sys
import tempfile
from time import sleep
from unittest.mock import patch

import av
import relay
from simulcast import fanout, Output, MAX_PACKETS


def check_routing():
    with tempfile.TemporaryDirectory() as root:
        primary = Path(root) / "tiktok.json"
        primary.write_text('["rtmps://example.invalid/live", "test-only"]')
        primary.chmod(0o600)
        legacy = Path(root) / "youtube-rax.json"
        legacy.write_text('["rtmps://a.rtmps.youtube.com/live2", "unused"]')
        legacy.chmod(0o600)
        secondary = Path(root) / "youtube-whistlegraph-rax.json"
        with patch.object(relay, "config", primary), patch.object(relay, "relay") as single, \
                patch("simulcast.fanout") as dual:
            relay.main("live")
            single.assert_called_once()
            dual.assert_not_called()
            for case in ("missing", "wrong server", "insecure permissions"):
                if case == "wrong server":
                    secondary.write_text(primary.read_text())
                    secondary.chmod(0o600)
                if case == "insecure permissions":
                    secondary.write_text('["rtmps://a.rtmps.youtube.com/live2", "test-only"]')
                    secondary.chmod(0o644)
                try:
                    relay.main("check", "whistlegraph")
                except SystemExit:
                    continue
                raise AssertionError(case)
            secondary.chmod(0o600)
            relay.main("check", "whistlegraph")
            with relay.exclusive_relay():
                for extra in (None, "whistlegraph"):
                    try:
                        relay.main("live", extra)
                    except SystemExit as error:
                        assert "already" in str(error)
                    else:
                        raise AssertionError("duplicate relay")
            dual.assert_not_called()
            relay.main("live", "whistlegraph")
            assert set(dual.call_args.args[1]) == {"TikTok", "Whistlegraph"}
            assert dual.call_args.args[1]["Whistlegraph"].endswith("/test-only")
            for mode in ("youtube", "youtube-both"):
                try:
                    relay.main("live", mode)
                except SystemExit:
                    continue
                raise AssertionError(mode)
            dual.assert_called_once()
            single.assert_called_once()
            print("Only Whistlegraph routes, even with a legacy key present")


def fingerprint(path):
    result = []
    with av.open(str(path)) as source:
        for packet in source.demux():
            if packet.dts is not None:
                result.append((packet.stream.type, packet.dts, packet.pts,
                               hashlib.sha256(bytes(packet)).digest()))
    return sorted(result)


class CameraFeed(io.BufferedReader):
    # The actual input arrives at 6 Mbps. A full-speed disk read can overflow
    # even a healthy writer's deliberate 3 MiB backlog on a busy test machine.
    def read(self, size=-1):
        block = super().read(size)
        sleep(len(block) / 15_000_000)
        return block

    def seekable(self):
        return False


def check(preview):
    reference = fingerprint(preview)
    assert {p[0] for p in reference} == {"video", "audio"}
    with tempfile.TemporaryDirectory() as root:
        a, b, c = (str(Path(root) / f"{i}.flv") for i in range(3))
        class Receipt(io.StringIO):
            def write(self, text):
                if text == "rax video":
                    self.probed = feed.tell()
                return super().write(text)

        receipt = Receipt()
        with CameraFeed(io.FileIO(preview,"rb")) as feed, patch.object(sys,"stdin",io.TextIOWrapper(feed)), redirect_stdout(receipt):
            relay.relay(a, confirm=True)
        assert receipt.getvalue() == "rax video\n" and fingerprint(a) == reference
        # The known camera format should need only a few frames. The default
        # probe buffered over 1 MiB and permanently delayed live playback.
        assert receipt.probed < 512 * 1024, receipt.probed
        print("Coordinator received one video confirmation after", receipt.probed, "bytes")
        with CameraFeed(io.FileIO(preview, "rb")) as feed:
            writers = fanout(feed, {"first": a, "second": b, "third": c})
        assert all(w.sent == len(reference) and not w.failures for w in writers)
        assert fingerprint(a) == fingerprint(b) == fingerprint(c) == reference
        print("Three copies match", len(reference), "audio/video packets and timestamps")

        errors = io.StringIO()
        with CameraFeed(io.FileIO(preview, "rb")) as feed, redirect_stderr(errors):
            healthy, broken = fanout(feed, {"first": a, "second": b + "/fake-key"})
        assert not healthy.failures and broken.failures and not broken.sent
        assert "fake-key" not in errors.getvalue()
        assert fingerprint(a) == reference
        print("Failed output isolated, diagnostic redacted")

    with av.open(preview) as source:
        packets = iter(source.demux())
        audio = next(packets)
        key = next(p for p in packets if p.stream.type == "video" and p.is_keyframe)
        delta = next(p for p in packets if p.stream.type == "video" and not p.is_keyframe)
        slow = Output("slow", None, [])
        for _ in range(MAX_PACKETS + 1):
            slow.offer(delta)
        slow.offer(audio)
        assert slow.overflows and slow.wait_key and not slow.pending
        slow.offer(key)
        assert slow.take() is key and slow.size == 0
        print("Blocked output discards stale frames until a video keyframe")


if __name__ == "__main__":
    check_routing()
    check(sys.argv[1])
