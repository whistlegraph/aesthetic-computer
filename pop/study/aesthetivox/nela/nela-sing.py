"""avox5-sing.py — whistlegraph-sing.py adapted for the Pretty Girl Rock chorus lines (11-06 takes, no letter timings).
    .venv/bin/python avox5/avox5-sing.py LINE [--transpose -12] [--reverb]     (run from pop/study/out/pretty-girl-rock)
Reads avox5/takes/LINE.json (pieces in take seconds, found by align-takes.py) and avox5/plans/LINE.json (pieces in line
seconds, gestures = topline notes); writes avox5/sung/LINE.wav (dry voice + octave halo, line seconds) and LINE.wav.json.
Changes from pop/bin/whistlegraph-sing.py, all marked "avox5:":
  - a piece's vowel span comes from the take's sound (harmonic vowel-band energy or WORLD f0), not from letter timings;
  - a piece may hold more than one spoken syllable when the take runs them together, so it is NOT filled as one vowel
    from onset to coda: only holes under 30 ms close; an inner consonant keeps its own length (up to 150 ms);
  - a pause in the take is never inside a piece (align-takes.py cuts there);
  - each piece's vowel ends where the next piece's onset consonant begins, so the words tile edge to edge
    instead of the next consonant sounding over the held vowel;
  - reverb is off unless --reverb (the stem stays dry; the mix adds it); the pitch check reports voiced % too."""
import argparse, json, os, warnings, numpy as np, soundfile as sf
warnings.filterwarnings("ignore")
import pyworld as pw
from scipy.signal import fftconvolve, butter, sosfilt
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.dirname(HERE)
p = argparse.ArgumentParser(); p.add_argument("line"); p.add_argument("--transpose", type=int, default=-12); p.add_argument("--reverb", action="store_true")
a = p.parse_args()
takej = json.load(open(os.path.join(HERE, "takes", f"{a.line}.json"))); plan = json.load(open(os.path.join(HERE, "plans", f"{a.line}.json")))
x, fs = sf.read(os.path.join(ROOT, takej["source"])); x = x.mean(1) if x.ndim > 1 else x; x = x.astype(np.float64)
take = takej["syllables"]; sung = plan["syllables"]
assert len(sung) == len(take), f"plan has {len(sung)} pieces, take has {len(take)}"
P = 5.0; hop = P / 1000; LEGATO = 0.06
f0, t = pw.harvest(x, fs, frame_period=P, f0_floor=60, f0_ceil=500); f0 = pw.stonemask(x, f0, t, fs)
sp = pw.cheaptrick(x, f0, t, fs); ap = pw.d4c(x, f0, t, fs); n = len(f0)
energy = 10 * np.log10(sp.sum(1) + 1e-12); floor = energy.max() - 45
fr = np.linspace(0, fs / 2, sp.shape[1]); vband = (fr > 250) & (fr < 3000)
ev = 10 * np.log10((sp[:, vband] * (1 - ap[:, vband])).sum(1) + 1e-12)          # avox5: the vowel band, harmonic part
def hz(midi): return 440 * 2 ** ((midi - 69) / 12)
def runs(mask):
    out, i = [], 0
    while i < len(mask):
        j = i
        while j < len(mask) and mask[j] == mask[i]: j += 1
        out.append((bool(mask[i]), i, j)); i = j
    return out
sonorant = ((f0 > 0) | (ev > ev.max() - 12)) & (energy > floor)                     # avox5: what a vowel or soft consonant sounds like
def piece_runs(k):
    src = take[k]
    a0 = int(max(0, src["from"]) / hop); a1 = min(n, int(src["to"] / hop))
    while a1 > a0 + 4 and energy[a1 - 1] < floor: a1 -= 1                            # trim the silence after it
    voiced = sonorant[a0:a1].copy()
    if src.get("onset_to"):                                                         # nela: a voiceless onset stays a consonant up to its first vowel letter,
        m = max(0, min(len(voiced), int(src["onset_to"] / hop) - a0))                # but at most 60 ms past where steady voicing starts
        steady = next((i for i in range(len(voiced) - 3) if all(f0[a0 + i:a0 + i + 4] > 0) and energy[a0 + i] > floor), None)   # (the letter times can run late)
        if steady is not None: m = min(m, steady + 12)
        voiced[:m] = False
    for v, i, j in runs(voiced):                                                    # close holes under 30 ms
        if not v and 0 < i and j < len(voiced) and j - i < 6: voiced[i:j] = True
    for v, i, j in runs(voiced):                                                    # and drop voiced specks under 20 ms
        if v and j - i < 4: voiced[i:j] = False
    return a0, a1, voiced
lead = []                                                                            # avox5: each piece's onset consonant (kept, at most 140 ms)
for k in range(len(take)):
    a0, a1, voiced = piece_runs(k); rs = runs(voiced)
    lead.append(min(rs[0][2] - rs[0][1], 28) * hop if rs and not rs[0][0] else 0.0)
for k in range(1, len(take)):                                                        # avox5: an onset consonant takes at most 40% of the note before it,
    if abs(sung[k]["from"] - sung[k - 1]["to"]) < 0.02:                              # so the last note of a melisma is still sung
        g = sung[k - 1]["gestures"][-1]; lead[k] = min(lead[k], max(0.08, 0.6 * (g["to"] - g["from"])))   # nela: was 40%, 40 ms; the k of "club" was cut
total = int((max(s["to"] for s in sung) + 1.6) * fs)
dry, halo = np.zeros(total), np.zeros(total); placed = []
for k, (src, dst) in enumerate(zip(take, sung)):
    a0, a1, voiced = piece_runs(k)
    rs = runs(voiced); V = sum(j - i for v, i, j in rs if v)
    def kept(n_, i, j):                                                              # onset 140 ms, inner consonant 150 ms, coda 60 ms at most
        if n_ == 0: return min(j - i, int(round(lead[k] / hop)))
        return min(j - i, 12 if n_ == len(rs) - 1 else 30)
    U = sum(kept(n_, i, j) for n_, (v, i, j) in enumerate(rs) if not v and n_ > 0)
    nxt = lead[k + 1] if k + 1 < len(sung) and abs(sung[k + 1]["from"] - dst["to"]) < 0.02 else 0.0
    want = (dst["to"] - dst["from"] - nxt) / hop                                       # avox5: the vowel gives way to the next onset consonant
    r = max(0.6, (want - U) / max(V, 1))
    bends = [(g["from"], hz(g["note"] + a.transpose)) for g in dst["gestures"] if g["note"] is not None]
    target = bends[0][1] if bends else None; note = dst["gestures"][0]["note"] if dst["gestures"] else None
    pg = sung[k - 1]["gestures"][-1] if k > 0 and sung[k - 1]["gestures"] else None   # nela: the note sung just before, if this syllable follows straight on
    entry = hz(pg["note"] + a.transpose) if (pg and pg["note"] is not None and bends and abs(dst["from"] - sung[k - 1]["to"]) < 0.03) else None
    if entry and abs(1200 * np.log2(entry / bends[0][1])) < 20: entry = None
    g0 = dst["gestures"][0]; glide = min(LEGATO, 0.3 * (g0["to"] - g0["from"]))   # nela: at most 30% of a short note
    def pitch(tau):                                                                  # the gesture sung at score time tau, gliding 70 ms into each bend
        f, prev, at_ = bends[0][1], bends[0][1], bends[0][0]
        for start, hzz in bends:
            if tau >= start: prev, f, at_ = f, hzz, start
        if entry and at_ == bends[0][0] and tau - at_ < glide:                         # nela: slide in from the note before, legato
            return np.exp(np.log(entry) + (np.log(f) - np.log(entry)) * max(0.0, tau - at_) / LEGATO)
        bg = min(0.07, 0.3 * next((g_['to'] - g_['from'] for g_ in dst['gestures'] if abs(g_['from'] - at_) < 1e-6), 0.233))   # nela: a bend's glide takes at most 30% of its note
        if bends and tau - at_ < bg and prev != f: return np.exp(np.log(prev) + (np.log(f) - np.log(prev)) * (tau - at_) / bg)
        return f
    F, S, A, Vm = [], [], [], []
    for n_, (v, i, j) in enumerate(rs):
        if not v:
            qs = range(j - kept(n_, i, j), j) if n_ == 0 else range(i, i + kept(n_, i, j))   # avox5: an onset keeps its end, next to the vowel
            for q in qs: F.append(0.0); S.append(sp[a0 + q]); A.append(ap[a0 + q]); Vm.append(False)
        else:
            m = max(1, round((j - i) * r))
            for q in range(m):
                s = a0 + i + min(j - i - 1, q / r)
                lo = int(s); w = s - lo; hi = min(lo + 1, a0 + j - 1)
                S.append(np.exp((1 - w) * np.log(sp[lo] + 1e-16) + w * np.log(sp[hi] + 1e-16))); A.append((1 - w) * ap[lo] + w * ap[hi])
                F.append(None); Vm.append(True)
    first = next((q for q, v in enumerate(Vm) if v), 0)
    F = [pitch(dst["from"] + (q - first) * hop) * (1 + (2 ** (14 / 1200) - 1) * np.sin(2 * np.pi * 5.4 * (q - first) * hop) * min(1, max(0, ((q - first) * hop - 0.25) / 0.3))) if v else 0.0 for q, v in enumerate(Vm)]
    F, S, A = np.array(F, dtype=float), np.array(S), np.array(A)
    vm = np.array(Vm)
    if vm.any():                                                                     # a sung vowel holds its level: within 3 dB of its peak, fading only in its last 50 ms
        e = S.sum(1); held = np.flatnonzero(vm); peak = e[held].max()
        want_e = np.maximum(e, 0.5 * peak); tail = min(10, len(held)); want_e[held[-tail:]] = np.minimum(want_e[held[-tail:]], 0.5 * peak * np.linspace(1, 0.15, tail))
        gain = np.where(vm, want_e / np.maximum(e, 1e-16), 1.0); gain = np.convolve(gain, np.ones(5) / 5, mode="same")
        S = S * np.where(vm, gain, 1.0)[:, None]
    S = np.ascontiguousarray(S)
    band = np.linspace(0, fs / 2, A.shape[1]); ceiling = np.clip(0.04 + 0.6 * (band / 6000) ** 1.5, 0, 1)
    A[vm] = np.minimum(A[vm], ceiling)                                               # a whispered vowel sung: harmonic below, air above
    A = np.ascontiguousarray(A)
    y = pw.synthesize(F, S, A, fs, P)
    H = np.where(vm, F * 2, 0.0); Sh = S * vm[:, None] + 1e-16
    yh = pw.synthesize(H, np.ascontiguousarray(Sh), A, fs, P)
    if vm.any():                                                                     # every piece sung at one level, as a singer would
        held_s = vm[np.minimum((np.arange(len(y)) / (hop * fs)).astype(int), len(vm) - 1)]   # avox5: 5 ms is 220.5 samples at 44.1 kHz
        level = np.sqrt(np.mean(y[held_s] ** 2)) if held_s.any() else 0
        if level > 0: y = y * (0.1 / level); yh = yh * (0.1 / level)
        fr_ = hop * fs; nfr = len(vm); gq = np.ones(nfr)                          # avox5: a consonant never sounds louder than the held vowel
        for q in np.flatnonzero(~vm):                                                # (a weak vowel's make-up gain had lifted one onset to +17 dB)
            seg = y[int(q * fr_):int((q + 1) * fr_)]
            if len(seg): gq[q] = min(1.0, 0.1 / (np.sqrt(np.mean(seg ** 2)) + 1e-12))
        gq = np.convolve(gq, np.ones(5) / 5, mode="same")
        y = y * np.interp(np.arange(len(y)) / fr_, np.arange(nfr) + 0.5, gq)
    at = int(dst["from"] * fs) - int(first * hop * fs)                              # the vowel lands on the piece's start
    fade = np.ones(len(y)); f = min(len(y) // 4, int(0.012 * fs)); fade[:f] = np.linspace(0, 1, f); fade[-f:] = np.linspace(1, 0, f)
    lo, hi = max(0, at), min(total, at + len(y))
    dry[lo:hi] += (y * fade)[lo - at:hi - at]; halo[lo:hi] += (yh[:len(y)] * fade)[lo - at:hi - at]
    placed.append({"text": dst["text"], "vowel": round(dst["from"], 3), "start": round(at / fs, 3), "end": round((at + len(y)) / fs, 3), "note": note,
                   "hz": round(target or 0, 1), "bends": [round(h, 1) for _, h in bends[1:]], "stretch": round(r, 2), "onset_ms": round(first * P), "vowel_end": round(dst["to"] - nxt, 4)})
halo = sosfilt(butter(4, 2600, "low", fs=fs, output="sos"), halo)
mix = dry + 10 ** (-15 / 20) * halo
if a.reverb:
    rng = np.random.default_rng(7); Lr = int(1.4 * fs); ir = rng.standard_normal(Lr) * np.exp(-np.arange(Lr) / (0.32 * fs))
    ir = sosfilt(butter(2, 5000, "low", fs=fs, output="sos"), ir); ir /= np.abs(ir).sum() ** 0.5 * 6
    wet = fftconvolve(mix, ir)[:total]; mix = mix + 10 ** (-11 / 20) * wet / (np.abs(wet).max() + 1e-9) * np.abs(mix).max()
out = mix                                                                            # avox5: no peak normalising, so every line keeps the same level (each piece held at RMS 0.1)
os.makedirs(os.path.join(HERE, "sung"), exist_ok=True)
path = os.path.join(HERE, "sung", f"{a.line}.wav"); sf.write(path, out, fs, subtype="FLOAT")
import librosa
cents_all = []; vfr_all = []                                                         # outside-in: the pitch heard in each gesture, after its glide
fp, vf, _ = librosa.pyin(out, fmin=60, fmax=500, sr=fs, frame_length=1024, hop_length=240)
level = librosa.feature.rms(y=out, frame_length=1024, hop_length=240)[0][:len(vf)]
loud = level > 0.1 * level.max()
ft = np.arange(len(fp)) * 240 / fs
for k, s in enumerate(placed):
    found = []
    for g in sung[k]["gestures"]:
        if g["note"] is None: continue
        win = (ft >= g["from"] + 0.075) & (ft < min(g["to"], s["vowel_end"]) - 0.01)   # avox5: up to where the next onset consonant begins
        if win.sum() < 6: found.append(None); continue
        vfr_all.append(np.mean(vf[win]))
        if not np.any(vf & loud & win): found.append("unvoiced"); continue
        c = 1200 * np.log2(np.nanmedian(fp[vf & loud & win]) / hz(g["note"] + a.transpose)); found.append(round(float(c))); cents_all.append(abs(c))
    s["cents"] = found
    print(f'{s["text"]:>7}  vowel at {s["vowel"]:.2f} s  ' + " → ".join(f"{h:.0f} Hz" for h in [s["hz"]] + s["bends"]) + f'   heard (¢): {found}  stretch ×{s["stretch"]}')
summary = {"line": a.line, "median_cents": round(float(np.median(cents_all)), 1) if cents_all else None, "worst_cents": round(float(max(cents_all)), 1) if cents_all else None,
           "measured": len(cents_all), "voiced_pct": round(100 * float(np.mean(vfr_all)), 1) if vfr_all else None}
print(f'{a.line}: median {summary["median_cents"]} ¢, worst {summary["worst_cents"]} ¢ over {summary["measured"]} gestures; voiced {summary["voiced_pct"]}% of gesture time')
json.dump({"summary": summary, "pieces": placed}, open(path + ".json", "w"), indent=1)
