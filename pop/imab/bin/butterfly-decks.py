"""Print four eight-bar AC tapes from the Butterfly drawing score and Notepat take."""
import argparse
from array import array
from bisect import bisect_right
from io import BytesIO
import json
import math
from pathlib import Path
import random
import wave
import zipfile

from PIL import Image, ImageChops, ImageOps

RATE = 48000
STEP = RATE // 8  # sixteenth at 120 BPM
BARS = 8
STEPS = BARS * 16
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


def soundtrack(part, score, drop):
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
    out = BytesIO()
    with wave.open(out, "wb") as w:
        w.setparams((1, 2, RATE, 0, "NONE", ""))
        w.writeframes(array("h", (round(max(-1, min(1, v)) * 32767) for v in pcm)).tobytes())
    return out.getvalue()


def score_cells(sheet):
    cells = []
    for i in range(20):
        w, h = sheet.width // 10, sheet.height // 2
        x, y = i % 10 * w, i // 10 * h
        rgb = sheet.crop((x + 7, y + 8, x + w - 7, y + int(h * .71)))
        r, g, b = rgb.split()
        ink = ImageOps.invert(g).point(lambda v: min(255, max(0, (v - 72) * 2)))
        wet = ImageChops.subtract(r, g).point(lambda v: min(255, max(0, (v - 30) * 3)))
        cells.append((ink, wet))
    return cells


def picture(part, cell, step, pulse):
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
    buf = BytesIO()
    image.save(buf, format="PNG")
    return buf.getvalue()


def main():
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument("out", type=Path)
    args.add_argument("--pop", type=Path, default=Path(__file__).resolve().parents[2])
    opts = args.parse_args()
    opts.out.mkdir(parents=True, exist_ok=True)
    syllables = json.loads((opts.pop / "imab/melody.json").read_text())["sylls"]
    cells = score_cells(Image.open(opts.pop / "imab/canvas/imab-canvas-paper-cells.jpg").convert("RGB"))
    for part in PALETTES:
        score = events(part, syllables)
        audio = soundtrack(part, score, opts.pop / "teknull/samples/prutti-aesthetic-dot-computer.wav")
        attacks = [row[0] for row in score]
        timing = []
        with zipfile.ZipFile(opts.out / (part + ".zip"), "w", compression=zipfile.ZIP_DEFLATED) as tape:
            for frame in range(STEPS * 2):
                step = frame / 2
                age = step - attacks[max(0, bisect_right(attacks, step)-1)]
                pulse = math.exp(-max(0, age) * 1.75)
                name = f"frame-{frame:05d}.png"
                tape.writestr(name, picture(part, cells[bisect_right(ONSETS, step)-1], step, pulse))
                timing.append(dict(frame=frame, filename=name, timestamp=frame * 62.5, duration=62.5))
            tape.writestr("soundtrack.wav", audio)
            tape.writestr("timing.json", json.dumps(timing))
            tape.writestr("metadata.json", json.dumps(dict(duration=16000, frameCount=len(timing),
                          audioSampleRate=RATE, width=WIDTH, height=HEIGHT, title="Butterfly / " + part)))
        print(part, flush=True)


if __name__ == "__main__":
    main()
