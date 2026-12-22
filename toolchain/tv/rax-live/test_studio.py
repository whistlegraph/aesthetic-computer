"""Exercise the studio relay with a camera preview and local files only."""
import io
import json
from pathlib import Path
import sys
import tempfile
from fractions import Fraction
from types import SimpleNamespace

from studio import live_targets, send, targets, tracks
from simulcast import Output
from unittest import TestCase
from unittest.mock import patch
from studio_key import provision, SERVER
from test_simulcast import CameraFeed, fingerprint


def check_tracks():
    class Streams(list):
        @property
        def video(self):
            return [s for s in self if s.type == "video"]

        @property
        def audio(self):
            return [s for s in self if s.type == "audio"]

    def video(w, h, b=False):
        return SimpleNamespace(type="video", width=w, height=h, time_base=Fraction(1, 1000),
                               codec_context=SimpleNamespace(name="h264", has_b_frames=b))

    def sound(hz=48000):
        return SimpleNamespace(type="audio", rate=hz, channels=2, time_base=Fraction(1, 1000),
                               codec_context=SimpleNamespace(name="aac"))

    def route(*streams):
        return tracks(SimpleNamespace(streams=Streams(streams)), True)

    wide, tall, audio = video(1280, 720), video(720, 1280), sound()
    for order in ((wide, audio, tall), (tall, wide, audio)):
        result = route(*order)
        assert result["youtube"] == result["twitch"] == (wide, audio)
        assert result["tiktok"] == (tall, audio)
    for invalid in ((wide, audio), (wide, tall), (wide, tall, audio, sound()),
                    (wide, wide, audio), (wide, video(720, 1280, True), audio),
                    (wide, tall, sound(44100)), (video(640, 360), tall, audio)):
        with TestCase().assertRaises(ValueError):
            route(*invalid)
    out = Output("tiktok", None, (tall, audio))
    out.last_audio = 10
    assert out.last_media == 0
    out.last_video = 8
    assert out.last_media == 8
    out.last_video = 12
    assert out.last_media == 10
    print("Dual track routing, format guards and stale camera detection passed")


def check_saved():
    with tempfile.TemporaryDirectory() as root:
        show = Path(root)
        (show / "youtube.once").touch()
        key = show / "youtube.json"
        with patch("studio.youtube_target", side_effect=AssertionError("Fell back to saved input")):
            with TestCase().assertRaises(SystemExit):
                targets(show)
            key.write_text(json.dumps(["rtmps://a.rtmps.youtube.com/live2", "one-time-only"]))
            key.chmod(0o600)
            assert targets(show)["youtube"].endswith("/live2/one-time-only")
            key.chmod(0o644)
            with TestCase().assertRaises(SystemExit):
                targets(show)
            key.chmod(0o600)
            for server in ["rtmp://a.rtmps.youtube.com/live2", "rtmps://a.rtmps.youtube.com.example/live2"]:
                key.write_text(json.dumps([server, "one-time-only"]))
                with TestCase().assertRaises(ValueError):
                    targets(show)
    with tempfile.TemporaryDirectory() as root:
        folder = Path(root)
        primary = folder / "tiktok.json"
        twitch = folder / "twitch-whistlegraph-rax.json"
        (folder / "saved-inputs").touch()
        primary.write_text(json.dumps(["rtmps://example.invalid/app", "stream-test"]))
        primary.chmod(0o600)
        def fake(argv, **opts):
            assert key not in str(argv)
            twitch.write_bytes(opts["input"])
            twitch.chmod(0o600)
        with patch("studio.config",primary), patch("studio.youtube_target",return_value="test"):
            assert set(targets(folder)) == {"youtube","tiktok"}
            with TestCase().assertRaisesRegex(SystemExit, "All three"):
                live_targets(folder, targets(folder))
            key="live_"+"123_"+"fake"*6
            provision(key,fake)
            assert live_targets(folder, targets(folder))["twitch"] == SERVER + "/" + key
            (folder / "stop").touch()
            with TestCase().assertRaisesRegex(SystemExit, "show is over"):
                live_targets(folder, targets(folder))
            (folder / "stop").unlink()
            twitch.chmod(0o644)
            try:
                targets(folder)
            except SystemExit:
                pass
            else:
                raise AssertionError("Rejected insecure file")
            # A show that leaves YouTube out never reads its input.
            (folder / "no-youtube").touch()
            twitch.chmod(0o600)
            with patch("studio.youtube_target", side_effect=AssertionError("YouTube input read")):
                assert list(targets(folder)) == ["twitch", "tiktok"]
                assert set(live_targets(folder, targets(folder))) == {"twitch", "tiktok"}
            with TestCase().assertRaisesRegex(SystemExit, "Both"):
                live_targets(folder, {"tiktok": "test"})
            with TestCase().assertRaisesRegex(SystemExit, "Both"):
                live_targets(folder, {"youtube": "test", "twitch": "test", "tiktok": "test"})
            (folder / "no-youtube").unlink()
            (folder / "saved-inputs").unlink()
            assert set(targets(folder)) == {"youtube"}
    print("Saved targets stay private and opt-in")


def check(preview):
    reference = fingerprint(preview)
    assert {p[0] for p in reference} == {"video", "audio"}
    everyone = ("youtube", "twitch", "tiktok")
    for wanted, allowed in ((everyone, ()), (everyone, ("tiktok",)), (everyone, ("tiktok", "twitch")),
                            (everyone[1:], ("tiktok",)), (everyone[1:], ("tiktok", "twitch"))):
        with tempfile.TemporaryDirectory() as root:
            directory = Path(root)
            destinations = {key: str(directory / (key + ".flv")) for key in wanted}
            for name in allowed:
                (directory / (name + ".go")).touch()
            with CameraFeed(io.FileIO(preview, "rb")) as feed:
                outputs = send(feed, directory, destinations)
            assert set(outputs) == {*(set(wanted) & {"youtube"}), *allowed}
            health = json.loads((directory / "health").read_text())
            for name, filename in destinations.items():
                if name not in outputs:
                    assert name not in health and not Path(filename).exists()
                    continue
                assert not health[name]["failures"] and not health[name]["overflows"]
                assert health[name]["video"] + health[name]["audio"] == len(reference)
                assert fingerprint(filename) == reference
            print(sorted(outputs), "match all", len(reference), "packets including timestamps")


if __name__ == "__main__":
    check_tracks()
    check_saved()
    check(sys.argv[1])
