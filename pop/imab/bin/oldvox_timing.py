"""Put the complete current take on the archived Oldvox lead's syllable clock."""
import json
import sys
from pathlib import Path

import numpy as np
import soundfile as sf

source, fitted, archive, work, duration = sys.argv[1:6]
paired = "--paired" in sys.argv[6:]
# --lead-in: keep the take's pickup ("it's") ahead of the clock, so the first syllable
# ("i'm") lands on 0 + lead-in — the pass is placed lead-in early and "i'm" hits the
# downbeat (@jeffrey 2026-12-04: "the melody should start when the drop starts and the
# vocals align to there"; unanchored, the stretch landed "i'm" ~250 ms late)
lead_in = 0.0
work = Path(work)
duration = float(duration)
take = json.loads(Path(fitted).read_text())
if "--lead-in" in sys.argv[6:]:
    # the first voiced sound, not the labelled boundary: "i'm" scoops up from 0.07 s to
    # C3 at 0.19 s, and it's the start of the scoop the ear hears as the downbeat
    lead_in = float(sys.argv[sys.argv.index("--lead-in") + 1])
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
        else:
            # the quick pair ("for you") sings legato: "for" runs into "you" and "you"
            # holds to the next word — a rest padded between them cut "you" off
            # (@jeffrey 2026-12-04: "the 'for you' has cut off parts … ensure the word is
            # fully sung and not trimmed; if needed they can blend")
            old[first]["toMs"] = old[first + 1]["fromMs"]
            old[first + 1]["toMs"] = old[first + 2]["fromMs"]
if [s["label"] for s in take] != [s["label"] for s in old]:
    raise ValueError("Oldvox and the current take have different syllable labels")

audio, rate = sf.read(source)
if "--word-comp" in sys.argv[6:]:
    from word_comp import comp
    audio, take = comp(audio, rate, take, old, work, reference)
audio = audio.copy()
# CONSONANTS the stretch would smear, kept at their recorded length and lifted
# (@jeffrey 2026-12-04: "costume — can we make sure the 'cos' part is pronounced
# well"; the /k/ is a 30 ms burst at ~-25 dB after a long closure, and stretched
# 1.7x it blurred into the vowel). label → (burst, vowel start: s after the syllable's
# own boundary, gain) — relative, because the word comp can move the syllable
# "fly" and "flap": the /fl/ heard (@jeffrey 2026-12-04: "the 'fl' in 'fly' should be more
# heard, pronounced the 'l', lippy tongue l sound") — the f's hiss and the l's tongue kept
# at length and lifted
CONSONANTS = {"cos": (0.012, 0.072, 2.5), "fly": (0.004, 0.11, 2.0), "flap": (0.004, 0.10, 1.8)}
for syl in take:
    if syl["label"] not in CONSONANTS:
        continue
    b0, v0, g = CONSONANTS[syl["label"]]
    a, z = round((syl["t"] + b0) * rate), round((syl["t"] + v0) * rate)
    ramp = round(0.003 * rate)
    env = np.ones(z - a) * g
    env[:ramp] = np.linspace(1, g, ramp); env[-ramp:] = np.linspace(g, 1, ramp)
    audio[a:z] = (audio[a:z].T * env).T
anchors = []
chunks = []
offset = 0
cursor = 0
guide = []
def vowel_onset(t, dur):
    """First 10 ms frame inside the syllable at 35 % of its peak level: the beat
    the ear hears. A paired syllable lands its vowel, not its boundary, on the grid
    (@jeffrey 2026-12-04: "ping" sounded late; its C5 vowel came ~270 ms after the
    soft "p" that held the beat)."""
    mono = audio if audio.ndim == 1 else audio.mean(axis=1)
    a, b = round(t * rate), round((t + dur) * rate)
    hop = round(0.01 * rate)
    seg = mono[a:b]
    if len(seg) < 4 * hop:
        return a
    frames = np.sqrt([np.mean(seg[j:j + hop] ** 2) for j in range(0, len(seg) - hop, hop)])
    loud = np.nonzero(frames >= 0.35 * frames.max())[0]
    lag = int(loud[0]) * hop if len(loud) else 0
    return a + lag if lag > 0.06 * rate else a

for i, (syllable, original) in enumerate(zip(take, old)):
    src = round(syllable["t"] * rate)
    if i in paired_syllables:
        moved = vowel_onset(syllable["t"], syllable["dur"])
        if moved != src:
            print(f"paired {syllable['label']}: vowel on the beat, {(moved - src) / rate * 1000:.0f} ms after its boundary")
        src = moved
    dst = original["fromMs"] / 1000 + lead_in
    guide.append((dst, syllable["note"]))
    if i == 0 and lead_in:
        anchors.append((round(lead_in * rate), round(lead_in * rate)))   # the scoop's start, on the beat
    elif i:
        anchors.append((src + offset, round(dst * rate)))
        if syllable["label"] in CONSONANTS:
            b0, v0, _ = CONSONANTS[syllable["label"]]
            anchors.append((src + round(b0 * rate) + offset, round((dst + b0) * rate)))
            anchors.append((src + round(v0 * rate) + offset, round((dst + v0) * rate)))

    stop = round((syllable["t"] + syllable["dur"]) * rate)
    end = original["toMs"] / 1000 + lead_in
    if i == len(take) - 1:
        # Oldvox releases a few milliseconds into the next eight-bar pass.
        # Give the present take its complete ending and a short quiet tail.
        anchors.append((stop + offset, round(min(end, duration - 0.085) * rate)))
        continue
    next_source = round(take[i+1]["t"] * rate)
    gap = old[i+1]["fromMs"] / 1000 + lead_in - end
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
