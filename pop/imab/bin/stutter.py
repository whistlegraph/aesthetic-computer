"""Cut one word out of a pass and stretch only its vowel, once per length.

    stutter.py <out-prefix> <t0> <t1> <vowel-from> <vowel-to> <dur,dur,…> <wav> [wav…]

Times are seconds in the source. The consonants either side of the vowel keep
their natural length; the vowel takes whatever is left of each duration, so
"butter" can be squeezed to a beat or drawn out to "buttttter" (@jeffrey
2026-12-04). Writes <out-prefix>-<source#>-<length#>.wav, 48 kHz mono float.
"""
import subprocess
import sys
import tempfile
from pathlib import Path

import soundfile as sf

prefix, t0, t1, v0, v1, durs, *sources = sys.argv[1:]
t0, t1, v0, v1 = map(float, (t0, t1, v0, v1))
durs = [float(d) for d in durs.split(",")]
head, tail = v0 - t0, t1 - v1
for si, source in enumerate(sources):
    audio, rate = sf.read(source)
    word = audio[round(t0 * rate):round(t1 * rate)]
    with tempfile.TemporaryDirectory() as tmp:
        cut = Path(tmp) / "word.wav"
        sf.write(cut, word, rate, subtype="FLOAT")
        for di, dur in enumerate(durs):
            vowel = dur - head - tail
            if vowel <= 0.03:
                raise ValueError(f"{dur:.3f} s leaves no room for the vowel")
            anchors = [(round(head * rate), round(head * rate)),
                       (round((v1 - t0) * rate), round((head + vowel) * rate))]
            timemap = Path(tmp) / f"map{di}.txt"
            timemap.write_text("".join(f"{a} {b}\n" for a, b in anchors))
            out = f"{prefix}-{si}-{di}.wav"
            subprocess.run(["rubberband", "-q", "-3", "-D", f"{dur:.6f}", "-M", str(timemap), str(cut), out],
                           check=True, stdout=subprocess.DEVNULL)
