"""Private relay checks. Every writer is redirected to a temporary file."""
from contextlib import redirect_stderr, redirect_stdout
import io
import json
import os
from pathlib import Path
import subprocess
import tempfile
import time
from unittest import TestCase, main
from unittest.mock import patch

import av

import studio
from test_simulcast import CameraFeed, fingerprint

SERVER = "rtmps://live-upload.instagram.com:443/rtmp/"
DUMMY = "123456.test?signature=test-only"


class InstagramRelay(TestCase):
    def test_handoff(self):
        with tempfile.TemporaryDirectory() as root:
            path = Path(root) / "instagram.go"
            for server, key, mode in [(SERVER, DUMMY, 0o644), (SERVER, "../bad/key", 0o600),
                                      ("rtmps://another.invalid/rtmp/", DUMMY, 0o600),
                                      ("rtmps://edgetee-upload-test.xx.fbcdn.net.invalid:443/rtmp/", DUMMY, 0o600),
                                      (SERVER + "extra/", DUMMY, 0o600)]:
                path.write_text(json.dumps([server, key]))
                path.chmod(mode)
                with self.assertRaises((ValueError, SystemExit)):
                    studio.instagram_target(path.parent)
                self.assertFalse(path.exists())
            path.write_text(json.dumps([SERVER, DUMMY]))
            path.chmod(0o600)
            self.assertEqual(studio.instagram_target(path.parent), SERVER + DUMMY)
            edge = "rtmps://edgetee-upload-west-1.xx.fbcdn.net:443/rtmp/"
            path.write_text(json.dumps([edge, DUMMY]))
            path.chmod(0o600)
            self.assertEqual(studio.instagram_target(path.parent), edge + DUMMY)
            self.assertFalse(path.exists())

    def test_marker_expires(self):
        with tempfile.TemporaryDirectory() as root:
            directory = Path(root)
            self.assertFalse(studio.publicly_live(directory, "instagram"))
            path = directory / "instagram.public"
            path.touch()
            self.assertTrue(studio.publicly_live(directory, "instagram"))
            os.utime(path, (time.time()-60, time.time()-60))
            self.assertFalse(studio.publicly_live(directory, "instagram"))

    def test_direct_portrait(self):
        with tempfile.TemporaryDirectory() as root:
            directory = Path(root)
            movie = directory / "dual.mkv"
            subprocess.run(["ffmpeg", "-nostdin", "-hide_banner", "-loglevel", "error",
                            "-f", "lavfi", "-i", "color=blue:s=1280x720:r=30",
                            "-f", "lavfi", "-i", "testsrc2=s=720x1280:r=30",
                            "-f", "lavfi", "-i", "sine=frequency=430:sample_rate=48000",
                            "-t", "2.4", "-map", "0:v", "-map", "1:v", "-map", "2:a",
                            "-c:v", "libx264", "-preset", "ultrafast", "-threads", "2",
                            "-g", "30", "-bf", "0", "-c:a", "aac", "-ac", "2", str(movie)],
                           check=True, timeout=30)
            outputs = {name: str(directory / (name + ".flv")) for name in ("youtube", "twitch", "tiktok")}
            for name in ("tiktok.go", "twitch.go", "instagram.public"):
                (directory / name).touch()
            path = directory / "instagram.go"
            target = directory / "instagram.flv"
            def local_writer(name, destination, streams):
                if name == "instagram":
                    self.assertEqual(destination, SERVER + DUMMY)
                    destination = str(target)
                self.assertTrue(destination.startswith(root + "/"))
                return writer(name, destination, streams)

            # Capture Output before patching so a regression can never open
            # an external URL in this test.
            writer = studio.Output
            def run():
                stdout, stderr = io.StringIO(), io.StringIO()
                with patch("studio.Output", side_effect=local_writer), redirect_stdout(stdout), \
                        redirect_stderr(stderr), CameraFeed(io.FileIO(movie, "rb")) as feed:
                    result = studio.send(feed, directory, outputs, dual=True)
                self.assertNotIn(DUMMY, stdout.getvalue() + stderr.getvalue() +
                                 (directory / "health").read_text())
                return result

            path.write_text(json.dumps([SERVER, DUMMY]))
            path.chmod(0o600)
            self.assertEqual(set(run()), set(outputs))  # No opt-in.
            self.assertTrue(path.exists())
            (directory / "instagram.enabled").touch()
            path.chmod(0o644)
            self.assertEqual(set(run()), set(outputs))  # Insecure handoff.
            self.assertFalse(path.exists())
            path.write_text(json.dumps([SERVER, DUMMY]))
            path.chmod(0o600)
            result = run()
            self.assertEqual(set(result), set(outputs) | {"instagram"})
            self.assertTrue(all(not o.failures and not o.overflows for o in result.values()))
            self.assertFalse(path.exists())
            with av.open(str(target)) as stream:
                video = stream.streams.video[0]
                self.assertEqual((video.width, video.height), (720, 1280))
                self.assertEqual(stream.streams.audio[0].channels, 2)
                self.assertTrue(next(stream.demux(video)).is_keyframe)
            # An attached writer starts at an IDR. Its packets are the exact
            # same compressed camera bytes, with a common timestamp offset.
            self.assertEqual(fingerprint(outputs["youtube"]), fingerprint(outputs["twitch"]))
            for kind in ("video", "audio"):
                def track(filename):
                    return [p for p in fingerprint(filename) if p[0] == kind]
                original, added = track(outputs["tiktok"]), track(target)
                self.assertTrue(added)
                self.assertEqual([p[3] for p in original[-len(added):]], [p[3] for p in added])
                offsets = {a[1]-b[1] for a,b in zip(original[-len(added):], added)}
                self.assertEqual(len(offsets), 1)
                if kind == "video":
                    video_offset = offsets
                else:
                    self.assertEqual(video_offset, offsets)


if __name__ == "__main__":
    main()
