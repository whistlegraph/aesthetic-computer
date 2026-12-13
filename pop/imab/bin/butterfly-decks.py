"""Print four eight-bar AC tapes from the Butterfly drawing score and Notepat take.

The lead uses Jeffrey's recorded Whistlegraph performance and pop/bin/autotune.py.
Run with Pillow, NumPy, soundfile, pyworld and FFmpeg with the rubberband filter.
"""
import argparse
from array import array
from bisect import bisect_right
from io import BytesIO
import json
import math
from pathlib import Path
import random
import subprocess
import sys
import tempfile
import wave
import zipfile

from PIL import Image, ImageChops, ImageColor, ImageDraw, ImageOps

RATE = 48000
STEP = RATE // 8  # sixteenth at 120 BPM
BARS = 8
STEPS = BARS * 16
FPS = 24
WIDTH, HEIGHT = 192, 64
ONSETS = [0, 6, 10, 13, 18, 32, 37, 43, 47, 51, 64, 70, 74, 80, 89, 94, 98, 106, 111, 115]
FREQ = {"C4": 261.626, "D4": 293.665, "E4": 329.628, "F4": 349.228, "G4": 391.995, "C5": 523.251}
TAU = math.tau
PALETTES = {
    "wing": ("#fff0ca", "#25182c", "#dc2066"),
    "pin": ("#1a1837", "#a8e4c5", "#f8995c"),
    "root": ("#16292b", "#76d9a2", "#eacf7b"),
    "heel": ("#402f63", "#f1bb51", "#ff7d95"),
}


def events(part, syllables):
    if part == "wing":
        return [
            (step, FREQ[syl["note"]], min(9, following - step) * .115)
            for step, syl, following in zip(ONSETS, syllables, ONSETS[1:] + [STEPS], strict=True)
        ]
    score = []
    for bar, root in enumerate([65.406, 55, 43.654, 49, 55, 43.654, 49, 65.406]):
        if part == "root":
            for step, multiple, span in [(0, 1, .54), (7 + bar % 2, 1.5, .23), (12, 2 if bar % 2 else 1, .31)]:
                score.append((16 * bar + step, root * multiple, span))
        elif part == "pin":
            for step in ([3, 6, 10, 14, 15] if bar % 2 else [2, 6, 11, 14]):
                score.append((16 * bar + step, 710 + (step * 53) % 420, .085))
        else:
            for step in ([0, 7, 10, 14] if bar in (3, 7) else [0, 6 + bar % 2, 10]):
                score.append((16 * bar + step, 51 + bar % 3, .23))
    return score


def jeffrey_vocal(take, pop, syllables):
    # The archived pen performance. Entries are in the original recording's
    # timebase, before stretching. Keep "but" and "ter" on distinct attacks.
    attacks = [.12, 1.14, 1.94, 3.13, 3.81, 5.13, 6.36, 7.60, 8.23, 8.73,
               10.16, 11.19, 12.59, 13.72, 14.92, 15.53, 16.20, 17.39, 18.01, 18.63]
    ends = attacks[1:] + [20.34]
    with tempfile.TemporaryDirectory() as scratch:
        work = Path(scratch)
        source = work / "performance.wav"
        subprocess.run(["ffmpeg", "-v", "error", "-i", str(take), "-vn", "-ac", "1", "-ar", "24000",
                        "-af", "highpass=f=85,lowpass=f=10000", str(source)], check=True)
        targets = []
        for start, end, syl in zip(attacks, ends, syllables, strict=True):
            targets.append(dict(label=syl["label"], note=syl["note"], t=start, dur=end-start))
        target_file = work / "notes.json"
        target_file.write_text(json.dumps(targets))
        tuned = work / "lead.wav"
        subprocess.run([sys.executable, str(pop / "bin/autotune.py"), str(source), str(tuned),
                        "--targets", str(target_file), "--preserve", ".66", "--glide-ms", "15"], check=True)
        lead = array("f", [0]) * (STEP * STEPS)
        for step, following, start, end in zip(ONSETS, ONSETS[1:] + [STEPS], attacks, ends, strict=True):
            # Allow the consonant to finish before the next attack. Leave room
            # for the label's answers after the held ends of the four phrases.
            length = min((following-step) / 8 - .018, (end-start) * 1.08, 1.08)
            tempo = (end-start) / length
            filters = (f"atrim=start={start}:end={end},asetpts=PTS-STARTPTS,"
                       f"rubberband=tempo={tempo:.7f}:formant=preserved,"
                       f"aresample={RATE},apad,atrim=duration={length:.6f},"
                       f"afade=t=in:d=0.005,afade=t=out:st={length-.022:.6f}:d=0.022")
            data = subprocess.check_output(["ffmpeg", "-v", "error", "-i", str(tuned), "-af", filters,
                                            "-ac", "1", "-ar", str(RATE), "-f", "f32le", "-"])
            clip = array("f", data)
            # Keep the consonants intelligible without flattening the long vowels.
            rms = math.sqrt(sum(v*v for v in clip) / len(clip))
            if rms < .0005:
                raise ValueError(f"Missing vocal at step {step}")
            gain = min(.215 / rms, .77 / max(abs(v) for v in clip), 4)
            for i, value in enumerate(clip):
                lead[step * STEP + i] = value * gain
        return lead


def soundtrack(part, score, drop, lead=None):
    pcm = array("f", [0]) * (STEP * STEPS)
    rng = random.Random(404)
    for k, (step, hz, duration) in enumerate(score):
        length = int(duration * RATE)
        for i in range(length):
            t = i / RATE
            attack = min(1, i / (RATE * .007))
            release = min(1, (length - i) / (RATE * .019))
            if part == "wing":
                angle = TAU * hz * t + .26 * math.sin(TAU * 5.5 * t) - .8 * (1 - math.exp(-28 * t))
                tone = (.42 * math.sin(angle) + .07 * math.sin(2 * angle) +
                        .026 * rng.uniform(-1, 1) * math.exp(-20 * t)) * math.exp(-1.8 * t)
            elif part == "root":
                angle = TAU * hz * t
                tone = (.66 * math.sin(angle) + .14 * math.sin(2 * angle)) * math.exp(-3.4 * t)
            elif part == "pin":
                tone = (.30 * math.sin(TAU * hz * t) + .27 * rng.uniform(-1, 1)) * math.exp(-47 * t)
            else:
                tone = .89 * math.sin(TAU * (hz * t + 2.1 * (1 - math.exp(-39 * t)))) * math.exp(-16 * t)
            pos = step * STEP + i
            value = tone * attack * release
            pcm[pos] += value
            if part == "wing":  # alternate a dry phrase and a dotted echo
                pcm[(pos + STEP * 3) % len(pcm)] += value * (.19 if k % 5 == 4 else .07)
    if part == "wing":
        with wave.open(str(drop), "rb") as source:
            assert (source.getframerate(), source.getnchannels(), source.getsampwidth()) == (RATE, 1, 2)
            voice = array("h", source.readframes(source.getnframes()))
        for step, gain in [(21, .62), (56, .43), (117, .54)]:
            for i, sample in enumerate(voice):
                pcm[step * STEP + i] += gain * sample / 32768
    if lead is not None:
        for i, sample in enumerate(lead):
            pcm[i] = .43 * pcm[i] + sample
    out = BytesIO()
    with wave.open(out, "wb") as w:
        w.setparams((1, 2, RATE, 0, "NONE", ""))
        w.writeframes(array("h", (round(max(-1, min(1, v)) * 32767) for v in pcm)).tobytes())
    return out.getvalue()


def drawing_frames(movie):
    # The paper film develops each cell in six exposures and holds it for three.
    # Isolate the registered drawing on the paper above its handwritten lyric.
    size = (112, 140)
    decoded = subprocess.check_output([
        "ffmpeg", "-v", "error", "-i", str(movie), "-frames:v", "180",
        "-vf", "crop=356:456:180:280,scale=112:140", "-pix_fmt", "rgb24",
        "-f", "rawvideo", "-"
    ])
    frame_bytes = size[0] * size[1] * 3
    if len(decoded) != 180 * frame_bytes:
        raise ValueError("Expected nine exposures for each of the twenty drawing cells")
    frames = []
    for offset in range(0, len(decoded), frame_bytes):
        rgb = Image.frombytes("RGB", size, decoded[offset:offset + frame_bytes])
        r, g, _ = rgb.split()
        ink = ImageOps.invert(g).point(lambda v: min(255, max(0, (v - 63) * 2)))
        wet = ImageChops.subtract(r, g).point(lambda v: min(255, max(0, (v - 24) * 3)))
        frames.append((ink, wet))
    return frames


def waveform(draw, pcm, sample, bg, ink, accent):
    # A half-second crosses the strip. Min/max retains even a one-sample attack.
    per_pixel = RATE // (WIDTH * 2)
    center = WIDTH // 2
    middle = HEIGHT - 8
    shadow = tuple(round(a * .76 + b * .24) for a, b in zip(ImageColor.getrgb(bg), ImageColor.getrgb(ink)))
    trace = []
    for x in range(WIDTH):
        start = (sample + (x - center) * per_pixel) % len(pcm)
        stop = start + per_pixel
        span = pcm[start:stop]
        if stop > len(pcm):
            span.extend(pcm[:stop - len(pcm)])
        high = middle - round(max(span) * 8 / 32768)
        low = middle - round(min(span) * 8 / 32768)
        draw.line((x, high, x, low), fill=shadow)
        # Magnify 32 ms around the same needle so individual cycles stay legible.
        value = pcm[(sample + (x - center) * 8) % len(pcm)] / 32768
        trace.append((x, middle - round(math.copysign(abs(value) ** .65, value) * 7)))
    draw.line(trace, fill=ink)
    draw.point((center, middle - 6), fill=accent)
    draw.point((center, middle + 6), fill=accent)


def picture(part, cell, step, pulse, pcm, sample):
    bg, ink, accent = PALETTES[part]
    image = Image.new("RGB", (WIDTH, HEIGHT), bg)
    phase = .5 + .5 * math.sin(TAU * step / 32)
    def stamp(x, y, w, h, mirror=False):
        masks = [ImageOps.mirror(m) for m in cell] if mirror else cell
        for mask, color in zip(masks, (ink, accent)):
            image.paste(color, (round(x), round(y), round(x)+w, round(y)+h),
                        mask.resize((w, h), Image.Resampling.BILINEAR))
    if part == "wing":
        stamp(69 + 14 * math.sin(TAU * step / 64), -1, 61, 65)
        for x in [22, 149]:
            stamp(x, 26 + 7 * phase, 21, 24, x < 50)
    elif part == "pin":
        for i in range(7):
            stamp(i * 28 - 5, 15 + (i % 3 - 1) * (4 + 11 * pulse), 25, 33, bool(i % 2))
    elif part == "root":
        for i in range(3):
            stamp(16 + i * 58, 1 + 7 * math.sin(TAU * step / 32 + i), 42 + round(7 * pulse), 61, bool(i % 2))
    else:
        size = round(65 + 29 * pulse)
        for x, flip in [(62, True), (131, False)]:
            stamp(x - size / 2, 33 - size / 2, size, size, flip)
    # Leave a separate strip so the ink cannot obscure the trace.
    image = image.resize((WIDTH, HEIGHT - 16), Image.Resampling.LANCZOS)
    image = ImageOps.expand(image, border=(0, 0, 0, 16), fill=bg)
    waveform(ImageDraw.Draw(image), pcm, sample, bg, ink, accent)
    buf = BytesIO()
    image.save(buf, format="PNG")
    return buf.getvalue()


def main():
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument("out", type=Path)
    args.add_argument("--pop", type=Path, default=Path(__file__).resolve().parents[2])
    args.add_argument("--take", default="https://assets.aesthetic.computer/whistlegraph/index/posts/7427025009693986079.mp4",
                      help="Jeffrey's archived Butterfly performance, as a local file or URL")
    args.add_argument("--part", choices=list(PALETTES), help="print one tape")
    opts = args.parse_args()
    opts.out.mkdir(parents=True, exist_ok=True)
    syllables = json.loads((opts.pop / "imab/melody.json").read_text())["sylls"]
    frames = drawing_frames(opts.pop / "imab/canvas/imab-canvas-paper.mp4")
    for part in ([opts.part] if opts.part else PALETTES):
        score = events(part, syllables)
        lead = jeffrey_vocal(opts.take, opts.pop, syllables) if part == "wing" else None
        audio = soundtrack(part, score, opts.pop / "teknull/samples/prutti-aesthetic-dot-computer.wav", lead)
        with wave.open(BytesIO(audio), "rb") as recording:
            pcm = array("h", recording.readframes(recording.getnframes()))
        attacks = [row[0] for row in score]
        timing = []
        with zipfile.ZipFile(opts.out / (part + ".zip"), "w", compression=zipfile.ZIP_DEFLATED) as tape:
            for frame in range(len(pcm) * FPS // RATE):
                sample = frame * RATE // FPS
                step = sample / STEP
                syllable = bisect_right(ONSETS, step) - 1
                end = ONSETS[syllable + 1] if syllable + 1 < len(ONSETS) else STEPS
                exposure = min(8, int(9 * (step - ONSETS[syllable]) / (end - ONSETS[syllable])))
                cell = frames[syllable * 9 + exposure]
                age = step - attacks[max(0, bisect_right(attacks, step)-1)]
                pulse = math.exp(-max(0, age) * 1.75)
                name = f"frame-{frame:05d}.png"
                tape.writestr(name, picture(part, cell, step, pulse, pcm, sample))
                timing.append(dict(frame=frame, filename=name, timestamp=frame * 1000 / FPS, duration=1000 / FPS))
            tape.writestr("soundtrack.wav", audio)
            tape.writestr("timing.json", json.dumps(timing))
            tape.writestr("metadata.json", json.dumps(dict(duration=16000, frameCount=len(timing),
                          audioSampleRate=RATE, width=WIDTH, height=HEIGHT, title="Butterfly / " + part)))
        print(part, flush=True)


if __name__ == "__main__":
    main()
