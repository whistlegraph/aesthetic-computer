"""Check the actual spectator and three private FLV files on the VPS."""
from array import array
from contextlib import redirect_stdout
import hashlib
import io
from pathlib import Path
import sys
from tempfile import TemporaryDirectory

import av
from studio import send


def packets(path):
    with av.open(str(path)) as stream:
        return [(p.stream.type, p.pts, p.dts, hashlib.sha256(bytes(p)).digest())
                for p in stream.demux() if p.dts is not None]


def rehearse(root):
    # No target lookup, saved credentials, RTMP sockets or public markers.
    names = ("youtube", "twitch", "tiktok")
    files = {name: str(root / (name + ".flv")) for name in names}
    for name in names[1:]:
        (root / (name + ".go")).touch()
    with redirect_stdout(io.StringIO()):
        outputs = send(sys.stdin.buffer, root, files, dual=True)
    if set(outputs) != set(names) or any(o.overflows or o.failures for o in outputs.values()):
        raise RuntimeError("Failed private output")
    wide, twitch, portrait = (packets(files[name]) for name in names)
    if wide != twitch:
        raise RuntimeError("Widescreen destinations disagree")
    for kind in ("audio", "video"):
        end = 4 if kind == "audio" else 3
        left = [p[1:end] for p in wide if p[0] == kind]
        right = [p[1:end] for p in portrait if p[0] == kind]
        if left != right:
            at = next((i for i,(a,b) in enumerate(zip(left,right)) if a != b), min(len(left),len(right)))
            raise RuntimeError(f"{kind} mismatch at {at} of {len(left)} vs {len(right)}. "
                               f"Times {[p[:2] for p in left[at:at+2]]} vs {[p[:2] for p in right[at:at+2]]}")

    verify(files["youtube"], (1280, 720))
    verify(files["tiktok"], (720, 1280))
    print("Private VPS check passed. YouTube and Twitch 1280x720. TikTok 720x1280. "
          f"180 frames per camera at 30 fps. Stereo AAC. {len(wide)} synchronized packets per output.")


def verify(path, size):
    with av.open(path) as content:
        v, a = content.streams.video[0], content.streams.audio[0]
        if (len(content.streams) != 2 or (v.width, v.height) != size or
                (v.codec_context.name, a.codec_context.name, a.rate, a.channels) != ("h264", "aac", 48000, 2)):
            raise RuntimeError("Incorrect encoding")
        frames, samples, peak, pictures = 0, 0, 0, set()
        for frame in content.decode():
            if isinstance(frame, av.VideoFrame):
                if not frames:
                    origin = frame.time
                if abs(frame.time - origin - frames / 30) > .002:
                    raise RuntimeError("Uneven frame timing")
                frames += 1
                if frames % 15 == 1:
                    pictures.add(hashlib.sha256(bytes(frame.planes[0])).digest())
            else:
                samples += frame.samples
                floats = array("f", bytes(frame.planes[0])[:4 * frame.samples])
                peak = max(peak, max(map(abs, floats)))
        if frames != 180 or len(pictures) < 5 or samples < 285000 or not .001 < peak < 1.0:
            raise RuntimeError("Expected six seconds of moving video and clear sound")


if __name__ == "__main__":
    with TemporaryDirectory(dir=".") as folder:
        rehearse(Path(folder))
