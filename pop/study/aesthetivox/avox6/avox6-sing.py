"""avox6-sing.py — avox5-sing.py with one syllable a piece, from the take's own letters (avox6/assign.py).
    .venv/bin/python avox6/avox6-sing.py CH1 [--transpose -12] [--reverb]     (run from pop/study/out/pretty-girl-rock)
Reads avox6/takes/<LINE>.json and avox6/plans/<LINE>.json; writes avox6/sung/<LINE>.wav (+ .wav.json: placement, pitch check).
Each syllable is cut into: onset consonant (voiceless part, then voiced part: m n l r w v z j y th), vowel, coda (a nasal or
l, then the voiceless rest). Consonants keep their length (onset 140 + 120 ms, nasal coda 80 ms, coda 60 ms at most); the
vowel alone stretches. The vowel lands on the syllable's first note; the consonants before it sit at the end of the note
before. The vowel starts where the voice band (250-3000 Hz), out of the onset's dip, comes within 6 dB of its level over
the next 150 ms (what onsets.py measures on the result); before that is voiced onset. A nasal or l coda ends the vowel
where that energy falls 4 dB below the vowel's (the letters' own time if the sound shows no edge within 60 ms of it).
Kept from avox5: the 44.1 kHz frame map, onset keeps its last frames, the vowel gives way to the next onset (which takes
at most 40% of the note before it), the consonant limiter, the check window ending at the vowel's end, float output."""
import argparse, json, os, numpy as np, soundfile as sf, warnings
warnings.filterwarnings("ignore")
import pyworld as pw
from scipy.signal import fftconvolve, butter, sosfilt
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.dirname(HERE)
p = argparse.ArgumentParser(); p.add_argument("line"); p.add_argument("--transpose", type=int, default=-12); p.add_argument("--reverb", action="store_true")
a = p.parse_args()
takej = json.load(open(os.path.join(HERE, "takes", f"{a.line}.json"))); plan = json.load(open(os.path.join(HERE, "plans", f"{a.line}.json")))
x, fs = sf.read(os.path.join(ROOT, takej["source"])); x = x.mean(1) if x.ndim > 1 else x; x = x.astype(np.float64)
take = takej["syllables"]; sung = plan["syllables"]
assert len(sung) == len(take), f"plan has {len(sung)} syllables, take has {len(take)}"
al = takej["alignment"]; said = "".join(al["characters"]).lower(); cs = al["character_start_times_seconds"]; ce = al["character_end_times_seconds"]
P = 5.0; hop = P / 1000
f0, t = pw.harvest(x, fs, frame_period=P, f0_floor=60, f0_ceil=500); f0 = pw.stonemask(x, f0, t, fs)
sp = pw.cheaptrick(x, f0, t, fs); ap = pw.d4c(x, f0, t, fs); n = len(f0)
energy = 10 * np.log10(sp.sum(1) + 1e-12); floor = energy.max() - 45
fr = np.linspace(0, fs / 2, sp.shape[1]); vband = (fr > 250) & (fr < 3000)
ev = 10 * np.log10((sp[:, vband] * (1 - ap[:, vband])).sum(1) + 1e-12)
evs = np.convolve(ev, np.hanning(5) / np.hanning(5).sum(), mode="same")
f23 = 10 * np.log10(sp[:, vband].sum(1) + 1e-12)                                      # the voice band, all of it (what onsets.py hears)
f23 = np.convolve(f23, np.hanning(5) / np.hanning(5).sum(), mode="same")
def hz(midi): return 440 * 2 ** ((midi - 69) / 12)
def runs(mask):
    out, i = [], 0
    while i < len(mask):
        j = i
        while j < len(mask) and mask[j] == mask[i]: j += 1
        out.append((bool(mask[i]), i, j)); i = j
    return out
vowelish = sp[:, vband].sum(1) > sp[:, fr > 4000].sum(1)                            # more voice band than hiss: not an s or an f
sonorant = (((f0 > 0) & (ev > ev.max() - 30)) | (ev > ev.max() - 12)) & (energy > floor)   # voiced but no vowel-band harmonics: a stop's closure
VOICED_CONS = set("mnlrwvzj")
def letters(k):
    """onset letters, coda letters, and the take times where the first vowel letter starts and the last one ends"""
    c0, c1 = take[k]["chars"]; vs = [q for q in range(c0, c1) if said[q] in "aeiou" or (said[q] == "y" and q > c0)]
    if not vs: return "", "", None, None
    if len(vs) > 1 and said[vs[-1]] == "e" and vs[-1] == c1 - 1 and vs[-2] < vs[-1] - 1: vs = vs[:-1]   # a silent final e is not the vowel
    onset = said[c0:vs[0]].replace("'", ""); coda = said[vs[-1] + 1:c1].replace("'", "")
    return onset, coda, cs[vs[0]], ce[vs[-1]]
def segment(k):
    """the syllable's frames in the take: (a0, kinds) with kinds per frame u_on, v_on, vowel, v_coda, u_coda"""
    src = take[k]; a0 = int(max(0, src["from"]) / hop); a1 = min(n, int(src["to"] / hop))
    while a1 > a0 + 4 and energy[a1 - 1] < floor: a1 -= 1
    son = sonorant[a0:a1].copy()
    onset_, coda_, lv0_, lv1_ = letters(k)
    if lv0_ is not None:                                                            # a whispered vowel is still the vowel: its letters, where there is sound
        tt = (a0 + np.arange(len(son))) * hop; son |= (tt >= lv0_) & (tt <= lv1_) & (energy[a0:a1] > floor + 6) & vowelish[a0:a1]
    for v, i, j in runs(son):                                                       # close holes under 30 ms, drop specks under 20 ms
        if not v and 0 < i and j < len(son) and j - i < 6: son[i:j] = True
    for v, i, j in runs(son):
        if v and j - i < 4: son[i:j] = False
    rs = [(i, j) for v, i, j in runs(son) if v]
    while len(rs) > 1 and rs[-1][1] - rs[-1][0] < 12 and rs[-1][0] - rs[-2][1] > 24: rs.pop()          # a release blip after a pause is not the vowel
    while len(rs) > 1 and rs[0][1] - rs[0][0] < 12 and rs[1][0] - rs[0][1] > 24: rs.pop(0)             # nor is a breath before it
    kinds = np.array(["u_on"] * len(son), dtype=object)
    if not rs: kinds[:] = "vowel"; return a0, kinds, {}
    v0, v1 = rs[0][0], rs[-1][1]                                                    # one voice from onset to coda: no gaps inside a syllable
    kinds[v1:] = "u_coda"; kinds[v0:v1] = "vowel"
    onset, coda, lv0, lv1 = letters(k); info = {"onset": onset, "coda": coda}
    hi = evs[a0 + v0:a0 + v1].max() if v1 > v0 else 0
    if onset and v1 - v0 > 12:                                                      # the vowel starts where the vowel band, out of the onset's
        lo_, lim = max(0, v0 - 30), min(v1 - 6, v0 + 24)                            # dip, comes within 6 dB of its level over
        d = lo_ + int(np.argmin(f23[a0 + lo_:a0 + min(lim, v0 + 16) + 1])); c = d  # the next 150 ms (onsets.py measures the same way)
        while c < lim and f23[a0 + c] < f23[a0 + c:a0 + c + 30].max() - 6: c += 1
        c = max(c, v0)
        if c > v0: kinds[v0:c] = "v_on"; info["found_voiced_onset_ms"] = (c - v0) * P
    if coda and coda[0] in "mnl" and coda[:2] not in ("lk", "lm") and v1 - v0 > 12:          # the l of lk and lm is silent
        vstart = next((q for q in range(v0, v1) if kinds[q] == "vowel"), v0)
        lim = max(vstart + 6, v1 - 16); c = next((q for q in range(v1 - 1, lim, -1) if evs[a0 + q] >= hi - 4), None)
        lq = int(round(lv1 / hop)) - a0 if lv1 is not None else None
        if c is None or (lq is not None and abs(c - lq) > 12): c = lq
        if c is not None:
            c = int(np.clip(c + 1, lim, v1)); kinds[c:v1] = "v_coda"; info["found_voiced_coda_ms"] = (v1 - c) * P
    return a0, kinds, info
FIX = os.path.join(HERE, "work", "onset-fix.json")                                  # what onsets.py heard last time: where the vowel came
fix = json.load(open(FIX)).get(a.line, {}) if os.path.exists(FIX) else {}            # early or late, moved across the onset/vowel edge
prev_r = {p_["syllable"]: p_["stretch"] for p_ in json.load(open(os.path.join(HERE, "sung", f"{a.line}.wav.json")))["pieces"]} if fix else {}
segs = [segment(k) for k in range(len(take))]
for k, ms in fix.items():
    k = int(k); a0, kinds, info = segs[k]; vq = np.flatnonzero(kinds == "vowel")
    if not len(vq): continue
    if ms > 0: m_ = min(int(round(ms / (P * prev_r.get(k, 1.0)))), len(vq) - 6, 24 - int((kinds == "v_on").sum())); kinds[vq[0]:vq[0] + max(0, m_)] = "v_on"
    else:
        on_ = np.flatnonzero(kinds == "v_on"); m_ = min(int(round(-ms / P)), len(on_))
        if m_: kinds[on_[len(on_) - m_:]] = "vowel"
    info["onset_fix_ms"] = ms
ON = {"u_on": 28, "v_on": 24}
def onset_frames(kinds):
    u = int((kinds == "u_on").sum()); v = int((kinds == "v_on").sum()); return min(u, ON["u_on"]), min(v, ON["v_on"])
lead = [sum(onset_frames(k_)) * hop for _, k_, _ in segs]
for k in range(1, len(take)):                                                       # an onset takes at most 40% of the note before it
    if abs(sung[k]["from"] - sung[k - 1]["to"]) < 0.02:
        g = sung[k - 1]["gestures"][-1]; lead[k] = min(lead[k], max(0.04, 0.4 * (g["to"] - g["from"])))
total = int((max(s["to"] for s in sung) + 1.6) * fs)
dry, halo = np.zeros(total), np.zeros(total); placed = []
for k, (src, dst) in enumerate(zip(take, sung)):
    a0, kinds, info = segs[k]
    idx_u = [q for q in range(len(kinds)) if kinds[q] == "u_on"]; idx_v = [q for q in range(len(kinds)) if kinds[q] == "v_on"]
    keep = int(round(lead[k] / hop)); u_, v_ = onset_frames(kinds)
    v_keep = min(v_, keep); u_keep = min(u_, keep - v_keep)                         # a capped onset loses its front first
    on_q = idx_u[len(idx_u) - u_keep:] if u_keep else []; on_q += idx_v[len(idx_v) - v_keep:] if v_keep else []
    vow = [q for q in range(len(kinds)) if kinds[q] == "vowel"]
    vc = [q for q in range(len(kinds)) if kinds[q] == "v_coda"][:16]; uc = [q for q in range(len(kinds)) if kinds[q] == "u_coda"][:12]
    V = max(1, len(vow)); U = len(vc) + len(uc)
    nxt = lead[k + 1] if k + 1 < len(sung) and abs(sung[k + 1]["from"] - dst["to"]) < 0.02 else 0.0
    want = (dst["to"] - dst["from"] - nxt) / hop                                     # the vowel gives way to the next onset
    r = max(0.6, (want - U) / V)
    bends = [(g["from"], hz(g["note"] + a.transpose)) for g in dst["gestures"] if g["note"] is not None]
    target = bends[0][1]; note = dst["gestures"][0]["note"]
    def pitch(tau):                                                                  # the gesture sung at score time tau, gliding 70 ms into each bend
        f, prev, at_ = bends[0][1], bends[0][1], bends[0][0]
        for start, hzz in bends:
            if tau >= start: prev, f, at_ = f, hzz, start
        if tau - at_ < 0.07 and prev != f: return np.exp(np.log(prev) + (np.log(f) - np.log(prev)) * (tau - at_) / 0.07)
        return f
    K, S, A = [], [], []
    for q in on_q: K.append(kinds[q]); S.append(sp[a0 + q]); A.append(ap[a0 + q])
    if vow:
        i0, j0 = vow[0], vow[-1] + 1; m = max(1, round(len(vow) * r))
        for q in range(m):
            s_ = a0 + i0 + min(j0 - i0 - 1, q / r); lo = int(s_); w = s_ - lo; hi = min(lo + 1, a0 + j0 - 1)
            S.append(np.exp((1 - w) * np.log(sp[lo] + 1e-16) + w * np.log(sp[hi] + 1e-16))); A.append((1 - w) * ap[lo] + w * ap[hi]); K.append("vowel")
    for q in vc + uc: K.append(kinds[q]); S.append(sp[a0 + q]); A.append(ap[a0 + q])
    K = np.array(K, dtype=object); vm = K == "vowel"; voiced = vm | (K == "v_on") | (K == "v_coda")
    first = int(np.flatnonzero(vm)[0]) if vm.any() else len(on_q)
    age = lambda q: (q - first) * hop
    F = np.array([0.0 if not voiced[q] else pitch(dst["from"] + age(q)) * (1 + ((2 ** (14 / 1200) - 1) * np.sin(2 * np.pi * 5.4 * age(q)) * min(1, max(0, (age(q) - 0.25) / 0.3)) if vm[q] else 0.0))
                  for q in range(len(K))])
    S, A = np.array(S), np.array(A)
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
    fr_ = hop * fs; nfr = len(K)
    if vm.any():                                                                     # every syllable sung at one level
        held_s = vm[np.minimum((np.arange(len(y)) / fr_).astype(int), nfr - 1)]
        level = np.sqrt(np.mean(y[held_s] ** 2)) if held_s.any() else 0
        if level > 0: y = y * (0.1 / level); yh = yh * (0.1 / level)
        gq = np.ones(nfr)                                                            # a consonant never sounds louder than the held vowel
        for q in np.flatnonzero(~vm):
            seg = y[int(q * fr_):int((q + 1) * fr_)]
            if len(seg): gq[q] = min(1.0, 0.1 / (np.sqrt(np.mean(seg ** 2)) + 1e-12))
        gq = np.convolve(gq, np.ones(5) / 5, mode="same")
        y = y * np.interp(np.arange(len(y)) / fr_, np.arange(nfr) + 0.5, gq)
    at = int(dst["from"] * fs) - int(first * fr_)                                    # the vowel lands on the syllable's first note
    fade = np.ones(len(y)); f = min(len(y) // 4, int(0.012 * fs)); fade[:f] = np.linspace(0, 1, f); fade[-f:] = np.linspace(1, 0, f)
    lo, hi = max(0, at), min(total, at + len(y))
    dry[lo:hi] += (y * fade)[lo - at:hi - at]; halo[lo:hi] += (yh[:len(y)] * fade)[lo - at:hi - at]
    placed.append({"syllable": k, "text": dst["text"], "notes": dst.get("notes"), "vowel": round(dst["from"], 3), "start": round(at / fs, 3), "end": round((at + len(y)) / fs, 3),
                   "note": note, "hz": round(target, 1), "bends": [round(h, 1) for _, h in bends[1:]], "stretch": round(r, 2), "onset_ms": round(first * P),
                   "voiced_onset_ms": int((K[:first] == "v_on").sum() * P), "coda_ms": int(U * P), "vowel_end": round(dst["to"] - nxt, 4),
                   "take_from": src["from"], "take_vowel": round((a0 + vow[0]) * hop, 3) if vow else None, **{k_: v_ for k_, v_ in info.items() if k_ not in ("onset", "coda")}})
halo = sosfilt(butter(4, 2600, "low", fs=fs, output="sos"), halo)
mix = dry + 10 ** (-15 / 20) * halo
if a.reverb:
    rng = np.random.default_rng(7); Lr = int(1.4 * fs); ir = rng.standard_normal(Lr) * np.exp(-np.arange(Lr) / (0.32 * fs))
    ir = sosfilt(butter(2, 5000, "low", fs=fs, output="sos"), ir); ir /= np.abs(ir).sum() ** 0.5 * 6
    wet = fftconvolve(mix, ir)[:total]; mix = mix + 10 ** (-11 / 20) * wet / (np.abs(wet).max() + 1e-9) * np.abs(mix).max()
out = mix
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
        win = (ft >= g["from"] + 0.075) & (ft < min(g["to"], s["vowel_end"]) - 0.01)
        if win.sum() < 6: found.append(None); continue
        vfr_all.append(np.mean(vf[win]))
        if not np.any(vf & loud & win): found.append("unvoiced"); continue
        c = 1200 * np.log2(np.nanmedian(fp[vf & loud & win]) / hz(g["note"] + a.transpose)); found.append(round(float(c))); cents_all.append(abs(c))
    s["cents"] = found
    print(f'{k}: notes {s["notes"]}  vowel at {s["vowel"]:.2f} s  heard (¢): {found}  stretch ×{s["stretch"]}  onset {s["onset_ms"]} ms (voiced {s["voiced_onset_ms"]})  coda {s["coda_ms"]} ms')
summary = {"line": a.line, "median_cents": round(float(np.median(cents_all)), 1) if cents_all else None, "worst_cents": round(float(max(cents_all)), 1) if cents_all else None,
           "measured": len(cents_all), "voiced_pct": round(100 * float(np.mean(vfr_all)), 1) if vfr_all else None}
print(f'{a.line}: median {summary["median_cents"]} ¢, worst {summary["worst_cents"]} ¢ over {summary["measured"]} gestures; voiced {summary["voiced_pct"]}% of gesture time')
json.dump({"summary": summary, "pieces": placed}, open(path + ".json", "w"), indent=1)
