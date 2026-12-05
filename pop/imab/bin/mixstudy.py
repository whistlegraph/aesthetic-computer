#!/usr/bin/env python3
"""mixstudy.py — what can be heard, and what agrees, in the hitbaker premaster.

Reads one stem per bus (the C engine's HB_SOLO prints: each is exactly what that
bus adds to the premaster, at the gains the full mix gave it) and asks three things:

  LEGIBILITY  per bar, the lead against everything else in four bands, the ad-libs
              against everything else, and which buses do the covering
  TUNING      per bus, the notes it actually sounds: cents off equal temperament,
              and how much of its pitched energy sits in the key
  TIME        per bus, where its onsets fall against the sixteenth grid

Stems are in engine time (after the release edit, before the lift and the RPM
ride), so the key is still C major / A minor and the grid is still exact.

  HB_SOLO=<bus> HB_SOLO_OUT=<dir>/<bus>.f32 pop/imab/c/hitbaker <score>   (per bus)
  pop/.venv/bin/python pop/imab/bin/mixstudy.py <dir> [--json out.json]
"""
import sys, os, json, glob
import numpy as np
from scipy.signal import stft, find_peaks

SR = 48000
BEAT = 60 / 124
BAR = 4 * BEAT
EDIT = [(100, 104), (0, 32), (72, 98)]            # the release edit, composed bars
COMPOSED = [b for a, z in EDIT for b in range(a, z)]
SCALE = {0, 2, 4, 5, 7, 9, 11}                     # C major / A minor
NAMES = ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"]

GROUPS = {
    "lead": ["vox", "halo"],
    "choir": ["choir", "harm1", "harm2", "harm3", "harm4", "harm5", "room0", "room1",
              "harmCathL", "harmCathR", "humL", "humC", "humR"],
    "adlibs": ["adL", "adR", "adStamp", "adHey", "scrC", "scrL", "scrR", "scrO", "voxFly"],
    "drums": ["kick", "back", "hat", "open", "shakl", "shakr", "brush", "crash", "rock",
              "click", "gun", "stamp", "clank"],
    "bass": ["sub", "bass", "acid"],
    "keys": ["keys", "keysverb", "stab", "stabecho", "toy", "sine", "osc"],
    "tuned": ["xylo", "glock", "bell", "ding", "rail", "ndL", "ndR", "harp", "horn"],
    "guitars": ["guitL", "guitR", "gtrL", "gtrR"],
    "fx": ["wash", "wash2", "mach", "egg", "glitchL", "glitchR", "bubL", "bubR", "fishL",
           "fishR", "heal", "spokes", "fan", "cards", "mat", "air"],
}
BANDS = [("body 150-500", 150, 500), ("vowel 500-2k", 500, 2000),
         ("consonant 2-5k", 2000, 5000), ("air 5-12k", 5000, 12000)]


def final_time(ob):
    """seconds in the finished record for an engine-time bar (the RPM ride shortens it)."""
    idx = {c: i for i, c in enumerate(COMPOSED)}
    barN = BAR * SR
    i16, i24, iBrake, iEnd = idx[16] * barN, idx[24] * barN, (idx[31] + 0.75) * barN, (idx[31] + 1) * barN
    j72, j76 = idx[72] * barN, idx[76] * barN

    def rate(p):
        if j72 <= p < j76: return 1 + 0.025 * ((p - j72) / (j76 - j72)) ** 1.5
        if p < i16: return 1
        if p < i24: return 1 + 0.03 * (0.5 - 0.5 * np.cos(np.pi * (p - i16) / (i24 - i16)))
        if p < iBrake: return 1.03
        if p < iEnd: return 1 + 0.03 * (1 - (p - iBrake) / (iEnd - iBrake))
        return 1
    target, p, t, step = ob * barN, 0.0, 0.0, 480
    while p < target:
        p += rate(p) * step; t += step
    return t / SR


class Stems(dict):
    """bus → path; a stem is read (and folded to mono) only when asked for."""
    def __getitem__(self, b):
        y = np.fromfile(dict.__getitem__(self, b), dtype=np.float32).reshape(-1, 2)
        return y.mean(axis=1)
    def items(self): return ((b, self[b]) for b in self.keys())
    def values(self): return (self[b] for b in self.keys())


def load(d):
    return Stems({os.path.basename(f)[:-4]: f for f in sorted(glob.glob(os.path.join(d, "*.f32")))})


def db(x): return 10 * np.log10(np.maximum(x, 1e-20))
def mmss(s): return f"{int(s // 60)}:{s % 60:04.1f}"


def band_power(y, n=2048, hop=512):
    f, t, Z = stft(y, SR, nperseg=n, noverlap=n - hop, padded=False, boundary=None)
    P = np.abs(Z) ** 2
    return t, np.stack([P[(f >= lo) & (f < hi)].sum(axis=0) for _, lo, hi in BANDS])


def legibility(stems):
    known = {b for bs in GROUPS.values() for b in bs}
    stray = [b for b in stems if b not in known]
    if stray: print("  (ungrouped buses, counted as fx: " + " ".join(stray) + ")")
    N = os.path.getsize(dict.__getitem__(stems, next(iter(stems)))) // 8
    bp, gp, full, gy = {}, {}, np.zeros(N, np.float32), {}
    for g, bs in GROUPS.items():
        acc = np.zeros(N, np.float32)
        for b in bs + (stray if g == "fx" else []):
            if b not in stems: continue
            y = stems[b]; bp[b] = band_power(y)[1]; acc = acc + y
        gp[g] = band_power(acc)[1]; full = full + acc
        if g in ("lead", "adlibs"): gy[g] = acc
    t, lead = band_power(gy["lead"])
    ad = gp["adlibs"]
    _, restL = band_power(full - gy["lead"])
    _, restA = band_power(full - gy["adlibs"])
    del gy
    bar = np.floor(t / BAR).astype(int)
    nb = min(len(COMPOSED), bar.max() + 1)
    wide = lambda P: P[1] + P[2]                       # 500 Hz - 5 kHz: where words live
    thr = lambda P: np.percentile(wide(P)[wide(P) > 0], 95) / 1000 if (wide(P) > 0).any() else 1
    lon, aon = wide(lead) > thr(lead), wide(ad) > thr(ad)
    rows = []
    for ob in range(nb):
        m = bar == ob
        r = {"ob": ob, "bar": COMPOSED[ob], "at": final_time(ob), "lead": None, "ad": None}
        ml, ma = m & lon, m & aon
        if ml.sum() > 8:
            r["lead"] = [float(db(lead[k, ml].mean()) - db(restL[k, ml].mean())) for k in range(4)]
            # who covers the words: each group / bus in 500-5k while he sings, against the lead
            lw = wide(lead)[ml].mean()
            r["cover"] = sorted(((float(db(wide(P)[ml].mean()) - db(lw)), g) for g, P in gp.items() if g != "lead"), reverse=True)[:4]
            r["coverBus"] = sorted(((float(db(wide(P)[ml].mean()) - db(lw)), b) for b, P in bp.items() if b not in GROUPS["lead"]), reverse=True)[:5]
            r["leadShare"] = float(ml.sum() / m.sum())
        if ma.sum() > 8:
            r["ad"] = [float(db(ad[k, ma].mean()) - db(restA[k, ma].mean())) for k in range(4)]
            aw = wide(ad)[ma].mean()
            r["adCover"] = sorted(((float(db(wide(P)[ma].mean()) - db(aw)), g) for g, P in gp.items() if g != "adlibs"), reverse=True)[:3]
            r["adShare"] = float(ma.sum() / m.sum())
        # how many buses are sounding at once (within 30 dB of the loudest in the bar)
        lv = {b: wide(P)[m].mean() for b, P in bp.items()}
        top = max(lv.values())
        r["busy"] = int(sum(v > top / 1000 for v in lv.values()))
        rows.append(r)
    return rows


def tuning(y):
    """the notes a stem sounds: spectral peaks, energy-weighted, folded to pitch classes."""
    n, hop = 16384, 4096
    f, t, Z = stft(y, SR, nperseg=n, noverlap=n - hop, padded=False, boundary=None, window="hann")
    M = np.abs(Z)
    if M.size == 0 or M.max() < 1e-6: return None
    lo, hi = np.searchsorted(f, 35), np.searchsorted(f, 5000)
    frames = np.where(M[lo:hi].max(axis=0) > M.max() * 0.03)[0]
    pcE, cents, wts, peaks = np.zeros(12), [], [], {}
    for j in frames:
        col = M[lo:hi, j]
        pk, _ = find_peaks(col, height=col.max() * 0.12, distance=3)
        for k in pk[np.argsort(col[pk])[::-1][:8]]:
            a, b, c = np.log(col[k - 1] + 1e-12), np.log(col[k] + 1e-12), np.log(col[k + 1] + 1e-12) if 0 < k < len(col) - 1 else (0, 0, 0)
            off = 0.5 * (a - c) / (a - 2 * b + c) if (a - 2 * b + c) != 0 else 0
            hz = (lo + k + off) * SR / n
            midi = 69 + 12 * np.log2(hz / 440)
            near = int(round(midi)); w = col[k] ** 2
            pcE[near % 12] += w; cents.append(100 * (midi - near)); wts.append(w)
            peaks[near] = peaks.get(near, 0) + w
    if not wts: return None
    cents, wts = np.array(cents), np.array(wts)
    order = np.argsort(cents); cw = np.cumsum(wts[order]) / wts.sum()
    med = float(cents[order][np.searchsorted(cw, 0.5)])
    spread = float(np.sqrt((wts * (cents - med) ** 2).sum() / wts.sum()))
    inkey = float(sum(pcE[p] for p in SCALE) / pcE.sum())
    top = sorted(peaks.items(), key=lambda kv: -kv[1])[:4]
    tot = sum(peaks.values())
    # peakiness: how much of the stem is tone at all (peaks against the whole spectrum)
    tonal = float((M[lo:hi, frames].max(axis=0) ** 2).sum() / (M[lo:hi, frames] ** 2).sum())
    return {"cents": med, "spread": spread, "inKey": inkey, "tonal": tonal,
            "notes": [(f"{NAMES[m % 12]}{m // 12 - 1}", round(100 * e / tot)) for m, e in top]}


_LAG = None
def _lag():
    """where the flux peak sits against a true attack: measured once on a click train."""
    global _LAG
    if _LAG is None:
        _LAG = 0.0   # (set first: timing() below must not recurse)
        y = np.zeros(SR * 8, np.float32); six = BEAT / 4
        rng = np.random.default_rng(1)
        for k in range(8, 56):
            a = int(round(k * six * SR)); n = 2400
            y[a:a + n] += (rng.standard_normal(n) * np.exp(-np.arange(n) / 500)).astype(np.float32)
        _LAG = timing(y)["mean"] / 1000
    return _LAG


def timing(y):
    """onsets against the sixteenth grid (engine time: the grid is exact)."""
    n, hop = 1024, 128
    f, t, Z = stft(y, SR, nperseg=n, noverlap=n - hop, padded=False, boundary=None)
    M = np.log1p(200 * np.abs(Z))
    flux = np.maximum(0, np.diff(M, axis=1)).sum(axis=0)
    if flux.max() <= 0: return None
    pk, pr = find_peaks(flux, height=flux.max() * 0.18, distance=int(0.07 * SR / hop))
    if len(pk) < 6: return None
    # the STFT frame is centred half a window in; flux peaks at the frame the attack enters
    ot = t[pk + 1] - (n / 2) / SR - _lag()
    six = BEAT / 4
    dev = (ot / six - np.round(ot / six)) * six * 1000          # ms from the nearest sixteenth
    slot = np.round(ot / six).astype(int) % 16
    on8 = float(np.mean(slot % 2 == 0)); on4 = float(np.mean(slot % 4 == 0))
    return {"n": int(len(pk)), "mean": float(np.mean(dev)), "sd": float(np.std(dev)),
            "off": float(np.mean(np.abs(dev) > 30)), "on8": on8, "on4": on4}


def main():
    d = sys.argv[1]
    stems = load(d)
    print(f"{len(stems)} stems · {os.path.getsize(dict.__getitem__(stems, next(iter(stems)))) / 8 / SR:.1f} s engine time\n")
    rows = legibility(stems)
    print("LEGIBILITY — lead (and ad-libs) against everything else, dB, while they sound")
    print("  at     bar  busy | lead: body vowel cons  air  | adlibs: vowel cons | covering the lead's 500-5k (dB re lead)")
    for r in rows:
        L = " ".join(f"{v:5.1f}" for v in r["lead"]) if r["lead"] else "    -     -     -     -"
        A = f"{r['ad'][1]:5.1f} {r['ad'][2]:5.1f}" if r["ad"] else "    -     -"
        C = " ".join(f"{b}{v:+.0f}" for v, b in r.get("coverBus", []))
        print(f"  {mmss(r['at'])} {r['bar']:4d} {r['busy']:4d} | {L} | {A} | {C}")
    print("\nTUNING — the notes each bus sounds (peaks 35 Hz-5 kHz); cents from equal temperament; share in C major")
    print("  bus          cents  ±spread  inKey  tonal  strongest notes (% of peak energy)")
    tun, tim = {}, {}
    for b, y in stems.items():
        u = tuning(y)
        if u:
            tun[b] = u
            print(f"  {b:11s} {u['cents']:+6.1f}  {u['spread']:6.1f}  {100 * u['inKey']:4.0f}%  {100 * u['tonal']:4.0f}%  " + " ".join(f"{n}:{p}" for n, p in u["notes"]))
    print("\nTIME — onsets against the sixteenth grid (ms; + is late)")
    print("  bus           n   mean    sd  >30ms  on8th  onBeat")
    for b, y in stems.items():
        u = timing(y)
        if u:
            tim[b] = u
            print(f"  {b:11s} {u['n']:4d} {u['mean']:+6.1f} {u['sd']:5.1f}  {100 * u['off']:4.0f}%  {100 * u['on8']:4.0f}%  {100 * u['on4']:4.0f}%")
    if "--json" in sys.argv:
        json.dump({"legibility": rows, "tuning": tun, "timing": tim}, open(sys.argv[sys.argv.index("--json") + 1], "w"), indent=1)


if __name__ == "__main__":
    main()
