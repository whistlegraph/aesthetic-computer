"""whistlegraph-sing.py — aesthetivox a spoken take onto a whistlegraph voice: each syllable's vowel held
for its syllable and sung on its gestures' notes (a turn of 30° or more in a mark is a new gesture, so a
bend glides to its note as the pen turns); consonants keep their own length; formants kept (WORLD).
    node pop/bin/whistlegraph-plan.mjs score.whistlegraph > plan.json
    whistlegraph-sing.py take.wav take.json plan.json out.wav [--transpose -12]"""
import argparse, json, numpy as np, soundfile as sf, pyworld as pw
from scipy.signal import fftconvolve, butter, sosfilt
p = argparse.ArgumentParser(); p.add_argument("take"); p.add_argument("align"); p.add_argument("plan"); p.add_argument("out")
p.add_argument("--transpose", type=int, default=-12)
a = p.parse_args()
x, fs = sf.read(a.take); x = x.mean(1) if x.ndim > 1 else x; x = x.astype(np.float64)
aligned = json.load(open(a.align)); take = aligned["syllables"]; plan = json.load(open(a.plan))
al = aligned["alignment"]; said = "".join(al["characters"]).lower(); cs, ce = al["character_start_times_seconds"], al["character_end_times_seconds"]
spans, pos = [], max(0, said.find("]") + 1)
for syl in take:                                                   # the vowels and soft consonants of each syllable, by letter
    at = said.find(syl["text"], pos); end = at + len(syl["text"]) - 1; pos = end + 1
    soft = [q for q in range(at, end + 1) if said[q] in "aeiouymnrlw"]
    lo, hi = (cs[soft[0]], ce[soft[-1]]) if soft else (syl["from"], syl["to"])
    if end + 1 < len(said) and said[end + 1] in " ,.": hi = min(ce[end + 1], hi + 0.08)   # the vowel rings on into the pause
    spans.append((lo, hi))
sung = plan["syllables"]
assert len(sung) == len(take), f"score has {len(sung)} syllables, take has {len(take)}"
P = 5.0; hop = P / 1000
f0, t = pw.harvest(x, fs, frame_period=P, f0_floor=60, f0_ceil=500); f0 = pw.stonemask(x, f0, t, fs)
sp = pw.cheaptrick(x, f0, t, fs); ap = pw.d4c(x, f0, t, fs); n = len(f0)
energy = 10 * np.log10(sp.sum(1) + 1e-12); floor = energy.max() - 45
def hz(midi): return 440 * 2 ** ((midi - 69) / 12)
def runs(mask):
    out, i = [], 0
    while i < len(mask):
        j = i
        while j < len(mask) and mask[j] == mask[i]: j += 1
        out.append((bool(mask[i]), i, j)); i = j
    return out
total = int((max(s["to"] for s in sung) + 1.6) * fs)
dry, halo = np.zeros(total), np.zeros(total); placed = []
for k, (src, dst) in enumerate(zip(take, sung)):
    a0 = int(max(0, src["from"] - 0.03) / hop)
    nxt = take[k + 1]["from"] if k + 1 < len(take) else src["to"] + 0.4
    a1 = min(n, int(min(nxt - 0.005, src["to"] + 0.3) / hop))
    while a1 > a0 + 4 and energy[a1 - 1] < floor: a1 -= 1          # trim the silence after it
    lo_s, hi_s = spans[k]; idx = np.arange(a0, a1) * hop
    voiced = (f0[a0:a1] > 0) | ((idx >= lo_s) & (idx <= hi_s) & (energy[a0:a1] > floor + 6))
    for v, i, j in runs(voiced):                                    # close holes under 30 ms
        if not v and 0 < i and j < len(voiced) and j - i < 6: voiced[i:j] = True
    if voiced.any():                                                # a sung syllable holds one vowel from onset to coda: no breath gaps inside it
        on = np.flatnonzero(voiced); voiced[on[0]:on[-1] + 1] = True
    rs = runs(voiced); V = sum(j - i for v, i, j in rs if v)
    U = sum(min(j - i, 12) for n_, (v, i, j) in enumerate(rs) if not v and n_ > 0)   # the onset sits before the syllable's start; the coda (60 ms at most) follows the vowel
    want = (dst["to"] - dst["from"]) / hop
    r = max(0.6, (want - U) / max(V, 1))
    bends = [(g["from"], hz(g["note"] + a.transpose)) for g in dst["gestures"] if g["note"] is not None]
    target = bends[0][1] if bends else None; note = dst["gestures"][0]["note"] if dst["gestures"] else None
    def pitch(tau):                                                 # the gesture sung at score time tau, gliding 70 ms into each bend
        f, prev, at_ = bends[0][1], bends[0][1], bends[0][0]
        for start, hzz in bends:
            if tau >= start: prev, f, at_ = f, hzz, start
        if bends and tau - at_ < 0.07 and prev != f: return np.exp(np.log(prev) + (np.log(f) - np.log(prev)) * (tau - at_) / 0.07)
        return f
    F, S, A, Vm = [], [], [], []
    for v, i, j in rs:
        if not v:
            for q in range(i, min(j, i + (28 if i == 0 else 12))): F.append(0.0); S.append(sp[a0 + q]); A.append(ap[a0 + q]); Vm.append(False)
        else:
            m = max(1, round((j - i) * r))
            for q in range(m):
                s = a0 + i + min(j - i - 1, q / r)
                lo = int(s); w = s - lo; hi = min(lo + 1, a0 + j - 1)
                S.append(np.exp((1 - w) * np.log(sp[lo] + 1e-16) + w * np.log(sp[hi] + 1e-16))); A.append((1 - w) * ap[lo] + w * ap[hi])
                age = q * hop; vib = 1 + (2 ** (14 / 1200) - 1) * np.sin(2 * np.pi * 5.4 * age) * min(1, max(0, (age - 0.25) / 0.3))
                F.append(None if target else f0[lo] * vib); Vm.append(True)
    first = next((q for q, v in enumerate(Vm) if v), 0)
    if target:                                                      # vowel frames on the score's clock: the vowel lands on the syllable's start
        F = [pitch(dst["from"] + (q - first) * hop) * (1 + (2 ** (14 / 1200) - 1) * np.sin(2 * np.pi * 5.4 * (q - first) * hop) * min(1, max(0, ((q - first) * hop - 0.25) / 0.3))) if v else 0.0 for q, v in enumerate(Vm)]
    F, S, A = np.array(F, dtype=float), np.array(S), np.array(A)
    vm = np.array(Vm)
    if vm.any():                                                    # a sung vowel holds its level: within 3 dB of its peak, fading only in its last 50 ms
        e = S.sum(1); held = np.flatnonzero(vm); peak = e[held].max()
        want_e = np.maximum(e, 0.5 * peak); tail = min(10, len(held)); want_e[held[-tail:]] = np.minimum(want_e[held[-tail:]], 0.5 * peak * np.linspace(1, 0.15, tail))
        gain = np.where(vm, want_e / np.maximum(e, 1e-16), 1.0); gain = np.convolve(gain, np.ones(5) / 5, mode="same")
        S = S * np.where(vm, gain, 1.0)[:, None]
    S = np.ascontiguousarray(S)
    band = np.linspace(0, fs / 2, A.shape[1]); ceiling = np.clip(0.04 + 0.6 * (band / 6000) ** 1.5, 0, 1)
    A[np.array(Vm)] = np.minimum(A[np.array(Vm)], ceiling)       # a whispered vowel sung: harmonic below, air above
    A = np.ascontiguousarray(A)
    y = pw.synthesize(F, S, A, fs, P)
    H = np.where(np.array(Vm), F * 2, 0.0); Sh = S * np.array(Vm)[:, None] + 1e-16
    yh = pw.synthesize(H, np.ascontiguousarray(Sh), A, fs, P)
    if vm.any():                                                    # every syllable sung at one level, as a singer would
        held_s = np.repeat(vm, int(round(hop * fs)))[:len(y)]
        level = np.sqrt(np.mean(y[held_s] ** 2)) if held_s.any() else 0
        if level > 0: y = y * (0.1 / level); yh = yh * (0.1 / level)
    at = int(dst["from"] * fs) - int(first * hop * fs)             # the vowel lands on the syllable's start
    fade = np.ones(len(y)); f = min(len(y) // 4, int(0.012 * fs)); fade[:f] = np.linspace(0, 1, f); fade[-f:] = np.linspace(1, 0, f)
    lo, hi = max(0, at), min(total, at + len(y))
    dry[lo:hi] += (y * fade)[lo - at:hi - at]; halo[lo:hi] += (yh[:len(y)] * fade)[lo - at:hi - at]
    placed.append({"text": dst["text"], "vowel": round(dst["from"], 3), "end": round((at + len(y)) / fs, 3), "note": note, "hz": round(target or 0, 1), "bends": [round(h, 1) for _, h in bends[1:]], "stretch": round(r, 2)})
halo = sosfilt(butter(4, 2600, "low", fs=fs, output="sos"), halo)
rng = np.random.default_rng(7); L = int(1.4 * fs); ir = rng.standard_normal(L) * np.exp(-np.arange(L) / (0.32 * fs))
ir = sosfilt(butter(2, 5000, "low", fs=fs, output="sos"), ir); ir /= np.abs(ir).sum() ** 0.5 * 6
mix = dry + 10 ** (-15 / 20) * halo; wet = fftconvolve(mix, ir)[:total]
out = mix + 10 ** (-11 / 20) * wet / (np.abs(wet).max() + 1e-9) * np.abs(mix).max()
out *= 10 ** (-1.5 / 20) / (np.abs(out).max() + 1e-9)
sf.write(a.out, out, fs)
json.dump(placed, open(a.out + ".json", "w"), indent=1)
import librosa
cents_all = []                                                      # outside-in: the pitch heard in each gesture, after its glide, tracked over the whole song
fp, vf, _ = librosa.pyin(out, fmin=60, fmax=500, sr=fs, frame_length=1024, hop_length=240)
level = librosa.feature.rms(y=out, frame_length=1024, hop_length=240)[0][:len(vf)]
vf = vf & (level > 0.1 * level.max())                               # within 20 dB of the loudest moment: not the reverb of an earlier note
ft = np.arange(len(fp)) * 240 / fs
for k, s in enumerate(placed):
    found = []
    for g in sung[k]["gestures"]:
        if g["note"] is None: continue
        win = (ft >= g["from"] + 0.075) & (ft < g["to"] - 0.01)
        if win.sum() < 6: found.append(None); continue
        if not np.any(vf & win): found.append("unvoiced"); continue
        c = 1200 * np.log2(np.nanmedian(fp[vf & win]) / hz(g["note"] + a.transpose)); found.append(round(float(c))); cents_all.append(abs(c))
    s["cents"] = found
    print(f'{s["text"]:>5}  vowel at {s["vowel"]:.2f} s  ' + " → ".join(f"{h:.0f} Hz" for h in [s["hz"]] + s["bends"]) + f'   heard (¢): {found}  stretch ×{s["stretch"]}')
if cents_all: print(f"median {np.median(cents_all):.0f} ¢ off, worst {max(cents_all):.0f} ¢, over {len(cents_all)} gestures long enough to measure")
json.dump(placed, open(a.out + ".json", "w"), indent=1)
