"""acoustics.py — WORLD analysis shared by assign.py and avox6-sing.py (the same masks as avox5/align-takes.py)."""
import numpy as np, soundfile as sf, warnings
warnings.filterwarnings("ignore")
import pyworld as pw
P = 5.0; hop = P / 1000
def analyse(path):
    x, fs = sf.read(path); x = x.mean(1) if x.ndim > 1 else x; x = x.astype(np.float64)
    f0, t = pw.harvest(x, fs, frame_period=P, f0_floor=60, f0_ceil=500); f0 = pw.stonemask(x, f0, t, fs)
    sp = pw.cheaptrick(x, f0, t, fs); ap = pw.d4c(x, f0, t, fs)
    fr = np.linspace(0, fs / 2, sp.shape[1]); band = (fr > 250) & (fr < 3000)
    ev = 10 * np.log10((sp[:, band] * (1 - ap[:, band])).sum(1) + 1e-12)          # harmonic energy where vowels live
    e = 10 * np.log10(sp.sum(1) + 1e-12)
    return x, fs, f0, ev, e
def runs(mask):
    out, i = [], 0
    while i < len(mask):
        j = i
        while j < len(mask) and mask[j] == mask[i]: j += 1
        out.append((bool(mask[i]), i, j)); i = j
    return out
def sonorant_mask(f0, ev, e):
    act = e > e.max() - 45
    son = (((f0 > 0) & (ev > ev.max() - 30)) | (ev > ev.max() - 12)) & act       # voiced but no vowel-band harmonics: a stop's closure
    for v, i, j in runs(son):
        if not v and 0 < i and j < len(son) and j - i < 6: son[i:j] = True
    for v, i, j in runs(son):
        if v and j - i < 4: son[i:j] = False
    return son, act
def cuts(f0, ev, e):
    """where the sound itself parts: a consonant or breath between sonorant stretches, a pause, a dip in the vowel band"""
    son, act = sonorant_mask(f0, ev, e)
    sons = [(i, j) for v, i, j in runs(son) if v]
    cand = []
    for (i0, j0), (i1, j1) in zip(sons, sons[1:]):
        gap = (i1 - j0) * hop
        if gap > 0.2: cand.append({"t": min(j0 + 12, i1) * hop, "start": max(j0, i1 - 28) * hop, "end": i1 * hop, "kind": "pause"})
        else: cand.append({"t": j0 * hop, "start": j0 * hop, "end": i1 * hop, "kind": "consonant"})
    es = np.convolve(ev, np.hanning(9) / np.hanning(9).sum(), mode="same")
    for i0, j0 in sons:
        for k in range(i0 + 6, j0 - 6):
            if es[k] <= es[k - 1] and es[k] < es[k + 1]:
                depth = min(es[max(i0, k - 30):k].max(), es[k + 1:min(j0, k + 31)].max()) - es[k]
                if depth >= 1.5: cand.append({"t": k * hop, "start": k * hop, "kind": "dip", "depth": float(depth)})
    cand.sort(key=lambda c: c["t"])
    return son, cand
