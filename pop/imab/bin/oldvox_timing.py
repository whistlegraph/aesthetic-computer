"""Put the complete current take on the archived Oldvox lead's syllable clock."""
import json
import sys
from pathlib import Path

import numpy as np
import soundfile as sf

source, fitted, archive, work, duration = sys.argv[1:6]
paired = "--paired" in sys.argv[6:]
work = Path(work)
duration = float(duration)
take = json.loads(Path(fitted).read_text())
reference = json.loads(Path(archive).read_text())
old = reference["syllables"]
paired_syllables = set()
if paired:
    beat_ms = 60000 / reference["bpm"]
    # Each pair shares the same 7:1 hold/release ratio at its own pace.
    for first, bar, spacing in [(0, 0, 2), (5, 2, 2), (7, 3, 0.5)]:
        for j in (0, 1):
            index = first + j
            start = (4 * bar + spacing * j) * beat_ms
            old[index].update(fromMs=start, toMs=start + spacing * 7 / 8 * beat_ms)
            paired_syllables.add(index)
        if spacing == 2:
            old[first + 2]["fromMs"] = (4 * bar + 4) * beat_ms
if [s["label"] for s in take] != [s["label"] for s in old]:
    raise ValueError("Oldvox and the current take have different syllable labels")

audio, rate = sf.read(source)
if "--word-comp" in sys.argv[6:]:
    from word_comp import comp
    audio, take = comp(audio, rate, take, old, work, reference)
audio = audio.copy()
anchors = []
chunks = []
offset = 0
cursor = 0
guide = []
for i, (syllable, original) in enumerate(zip(take, old)):
    src = round(syllable["t"] * rate)
    dst = original["fromMs"] / 1000
    guide.append((dst, syllable["note"]))
    if i:
        anchors.append((src + offset, round(dst * rate)))

    stop = round((syllable["t"] + syllable["dur"]) * rate)
    end = original["toMs"] / 1000
    if i == len(take) - 1:
        # Oldvox releases a few milliseconds into the next eight-bar pass.
        # Give the present take its complete ending and a short quiet tail.
        anchors.append((stop + offset, round(min(end, duration - 0.085) * rate)))
        continue
    next_source = round(take[i+1]["t"] * rate)
    gap = old[i+1]["fromMs"] / 1000 - end
    if gap <= 0 or (gap < 0.06 and i not in paired_syllables):
        continue
    if next_source - stop > 0.06 * rate:
        anchors.append((stop + offset, round(end * rate)))
    elif gap > 0.15 or i in paired_syllables:
        # Where the newer take joined two syllables, insert the Oldvox rest
        # at their boundary. Keep all the recorded samples on both sides.
        edge = next_source
        ramp = round(0.004 * rate)
        audio[edge-ramp:edge] *= np.linspace(1, 0, ramp)
        audio[edge:edge+ramp] *= np.linspace(0, 1, ramp)
        pad = round(gap * rate)
        chunks.extend([audio[cursor:edge], np.zeros(pad)])
        anchors.append((edge + offset, round(end * rate)))
        offset += pad
        cursor = edge
chunks.append(audio[cursor:])
if any(a[0] >= b[0] or a[1] >= b[1] for a,b in zip(anchors, anchors[1:])):
    raise ValueError("Oldvox time anchors must increase")
sf.write(work / "take-with-rests.wav", np.concatenate(chunks), rate, subtype="FLOAT")
np.savetxt(work / "phrase-timing.map", anchors, fmt="%d")
(work / "melody.json").write_text(json.dumps(guide))
