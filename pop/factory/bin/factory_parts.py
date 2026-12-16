"""Recover playable edits and phase-aligned estimates from Charlie's stereo bounce."""
import hashlib
import json
import os
from pathlib import Path

import numpy as np
import soundfile as sf
from scipy import ndimage, signal

SR = 48000
BAR = 240/115
CACHE = Path.home() / ".cache/ac/whistlegraph/m2w2"
SOURCE = Path(os.getenv("M2W2", CACHE / "First Round/115bpm d maj.wav"))
PARTS = Path(os.getenv("M2W2_PARTS", CACHE / "Factory 115"))
SHA = "88536822737ea6733469c595d41bf657aadac5739aefe4e78d4cd14f3a357e2d"
# All bar numbers are zero-based. Keep the studio clock, including during rests.
LOOPS = {"high": 0, "organ": 8, "bells": 24, "pluck": 32, "full": 40, "drums": 76}
# Several drum hits lie completely exposed. A 2 ms head includes the attack.
HITS = {"kick": (76.75, .422), "snare": (76.5, .40),
        "snap": (24.5, .27), "hat": (26.625, .184)}


def frame(bar):
    return round(SR*BAR*bar)


def original():
    if hashlib.sha256(SOURCE.read_bytes()).hexdigest() != SHA:
        raise ValueError("Need the 24-bit First Round bounce. Recheck offset for other editions.")
    y, sr = sf.read(SOURCE)
    if sr != SR or y.shape != (frame(92), 2):
        raise ValueError("Expected the 192 s stereo bounce at 48 kHz")
    return y


def chop(y, bar, bars):
    a = frame(bar)
    return y[a:a+frame(bars)]


def drums(y):
    """Match each hit at sample resolution, estimating gain against its own attack."""
    rest = y.mean(1)
    for name, (bar, duration) in HITS.items():
        start = frame(bar)-96
        h = y[start:start+round(SR*duration)].mean(1)
        h[:64] *= np.linspace(0, 1, 64)
        h[-480:] *= np.linspace(1, 0, 480)
        write("hits", name, h)
        out = np.zeros(len(y))
        count = 0
        for n in range(24*16, 88*16, 2):
            if name in ("snare", "snap") and n % 16 != 8:
                continue
            pos = frame(n/16)-96
            # Strongest attack match within +/- 5 ms of its written position.
            t = h[:3840]
            window = rest[pos-240:pos+len(t)+240]
            match = signal.correlate(window, t, mode="valid", method="fft") / (t @ t)
            loc = int(np.argmax(match))
            gain = match[loc]
            if gain < (.38 if name == "hat" else .73):
                continue
            i = pos+loc-240
            hit = min(gain, 1.06)*h
            rest[i:i+len(h)] -= hit
            out[i:i+len(h)] += hit
            count += 1
        print(name, count, "hits", flush=True)
        yield name, out


def upper(music):
    """Use the solo top line's time and frequency footprint to split the organ duet."""
    out = np.zeros_like(music)
    out[:frame(8)] = music[:frame(8)]
    opts = dict(fs=SR, nperseg=3072, noverlap=2688)
    def spectrum(x):
        return signal.stft(x.T, **opts)[2]
    # A high note is stereo and wanders from side to side. Use a common
    # soft mask for both channels to keep that motion.
    def amp(s):
        return ndimage.gaussian_filter(np.linalg.norm(s, axis=0), (.72, 1.35))
    ref = amp(spectrum(chop(music, 0, 4)))
    for bar in (*range(8, 24, 4), *range(40, 56, 4)):
        a, z = frame(bar), frame(bar+4)
        s = spectrum(music[a:z])
        mask = (ref / (.001 + amp(s)*.70)).clip(0, 1)
        mask *= ref / (ref+.00036)
        cut = signal.istft(s*mask, **opts)[1].T[:z-a]
        cut[:200] *= np.linspace(0, 1, 200)[:, None]
        cut[-200:] *= np.linspace(1, 0, 200)[:, None]
        out[a:z] = cut
    return out


def write(group, name, x):
    folder = PARTS / group
    folder.mkdir(exist_ok=True, parents=True)
    if np.max(abs(x)) >= 1:
        raise ValueError(f"clip in {name}")
    sf.write(folder/(name+".flac"), x, SR, subtype="PCM_24")


def lesson_pack(y):
    """Eight bars, four stereo WAVs. Unity sum equals the exposed groove."""
    folder = PARTS/"lesson-115"
    folder.mkdir(exist_ok=True, parents=True)
    check = chop(y,24,8).copy()
    for src,dest in (("keys-and-room","bells"),("kick","kick"),("snap","snap"),("hat","hat")):
        x, sr = sf.read(PARTS/"estimates"/(src+".flac"),start=frame(24),
                        frames=frame(8),always_2d=True)
        if x.shape[1] == 1:
            x = x.repeat(2,axis=1)
        path = folder/(dest+".wav")
        sf.write(path,x,sr,subtype="PCM_24")
        check -= sf.read(path)[0]
    assert np.max(abs(check))==0


def main():
    y = original()
    for name, bar in LOOPS.items():
        write("loops", name, chop(y, bar, 8))
    # Quantize before subtracting. Preserve every input sample in the sum.
    residual = y.copy()
    for name, hits in drums(y):
        hits = np.rint(hits*2**23)/2**23
        write("estimates", name, hits)
        residual -= hits[:, None]
    top = np.rint(upper(residual)*2**23)/2**23
    write("estimates", "high", top)
    write("estimates", "keys-and-room", residual-top)
    check = y.copy()
    for name in (*HITS, "high", "keys-and-room"):
        x, sr = sf.read(PARTS/"estimates"/(name+".flac"), always_2d=True)
        assert sr == SR and len(x) == len(y)
        check -= x
    err = float(np.max(abs(check)))
    assert err == 0, err
    lesson_pack(y)
    info = dict(source=SOURCE.name, sha256=SHA, bpm=115, rate=SR, frames=len(y),
                loops_8_bars_zero_based=LOOPS, hit_positions_and_seconds=HITS,
                sum_max_error=err, estimates=[*HITS, "high", "keys-and-room"])
    (PARTS/"edits.json").write_text(json.dumps(info, indent=2)+"\n")
    print("Sample null", err, flush=True)


if __name__ == "__main__":
    main()
