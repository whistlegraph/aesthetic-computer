#!/usr/bin/env python3
"""
sing.py — tombomb's sung line: a spoken take (bin/takes.mjs) stretched onto the hook, the aesthetivox way.

aesthetina's singer (pop/aesthetina/bin/voice.py sing_phrase) gives a syllable one note. Here a syllable
may carry several ("ear-er-rth" over C Bb Ab), so its law is kept and its pitch line is not: consonants
stay at spoken speed, the vowel takes whatever time is left and holds where the mouth is stillest, the
take's own pitch is replaced by the notes (each slid into), the recording's consonants are laid back over
the resynthesis, and a dark copy an octave up sits over the vowels. The silence the voice left at each
comma is taken out, so a word's last consonant closes its bar.

Each phrase is sung, then listened to: the pitch found in the result against the notes asked for.

  pop/.venv/bin/python pop/tombomb/bin/sing.py <jobs.json>
  jobs.json: {"cache": dir, "sr": 48000, "jobs": [{"key", "cadence", "starts": [s per syllable],
              "notes": [[[s after the syllable starts, midi], ...] per syllable], "end_hold": s, "halo"?: 0.16}]}
Writes <cache>/<key>.f32 (mono float32 at sr) and <cache>/<key>.json (pre: seconds before the first note;
cents: median distance from the notes; voiced: share of the held notes that has a pitch).
"""
import importlib.util, json, sys, warnings
warnings.filterwarnings("ignore")
from pathlib import Path
import numpy as np
import pyworld as pw
from scipy.signal import resample_poly

HERE = Path(__file__).resolve().parent
J = json.load(open(sys.argv[1]))
CACHE, SR = Path(J["cache"]), J["sr"]
sys.argv = ["voice.py", "--arr=radio"]   # aesthetina's singer, as a library (it reads --arr at import)
spec = importlib.util.spec_from_file_location("avoice", HERE.parents[1] / "aesthetina/bin/voice.py")
V = importlib.util.module_from_spec(spec); spec.loader.exec_module(V)
FP, PFS, FR = V.FP, V.PFS, V.FR


def prepare(slug):
    """Vowel onsets, and which frames are silence. A syllable that opens on a stop (quake, dum, do) often
    has a few voiced frames before its vowel, the voice bar of the closure: the note would begin there and
    the vowel come late. The vowel is taken to begin after the opening consonant (wattajetta's fix)."""
    A = V.phrase_analysis("jeffrey", slug)
    if "on" in A: return A
    v, n = A["v"], A["n"]; on = []
    for a, b in A["syl"]:
        b = min(b, n - 1); first = None; k = a
        while k <= b:
            if not v[k]:
                e = k
                while e <= b and not v[e]: e += 1
                after = 0
                while e + after <= b and v[e + after]: after += 1
                if (k - a) <= 0.55 * (b - a + 1) and (e - k) * FP >= 15 and after * FP >= 40: first = e
                k = e
            else: k += 1
        if first is None: first = next((f for f in range(a, b + 1) if v[f]), a)
        on.append(min(first, b))
    hop = int(PFS * FP / 1000); x = A["x"]
    e = np.array([np.sqrt(np.mean(x[i * hop:(i + 1) * hop] ** 2) + 1e-12) for i in range(n)])
    A["on"] = on; A["quiet"] = (~v) & (e < e.max() * 10 ** (-42 / 20))
    # how loud the mouth is, frame by frame (the envelope's own power, over 25 ms)
    A["loud"] = np.convolve(np.pad(A["sp"].sum(axis=1), 2, mode="edge"), np.ones(5) / 5, "valid")
    return A


def sing(job):
    # a job may name any take in the phrase library (imab's hitbaker sings its line through here)
    slug = job.get("slug") or f"tombomb-{job.get('lyric', 'quake')}-{job['cadence']}"; A = prepare(slug)
    count = len(job["starts"])                      # the take may say more than is sung: only the first words are used
    first = job.get("first", 0)                      # … or, from "first", the next `count` of them
    v, n, on, quiet = A["v"], A["n"], A["on"][first:first + count], A["quiet"]
    rng = np.random.default_rng(len(job["key"]))
    last_end = min(n, A["syl"][first + count - 1][1] + 6)
    pos, f0 = [], []
    # "vowels": no words. Each syllable gives only the middle of its vowel (past the glide in, short of the
    # dying and the close), held for the whole of its notes; no consonant is sung or laid back.
    vow = bool(job.get("vowels"))
    pre = [] if vow else [f for f in range(max(0, A["syl"][first][0] - 2), on[0]) if not quiet[f]]
    pos += pre; f0 += [0.0] * len(pre)
    slots = [job["starts"][i + 1] - job["starts"][i] for i in range(len(on) - 1)] + [job["end_hold"]]
    prev = job["notes"][0][0][1] - 0.4
    quake = job.get("quake")
    for i, L in enumerate(slots):
        a, b = on[i], (on[i + 1] if i + 1 < len(on) else last_end)
        # the frames of this syllable: its vowel, its closing consonant, the next one's opening. Silence
        # goes, but for 30 ms of it before a consonant (the closure of a stop is part of the stop).
        frames, run = [], 0
        for f in range(a, max(a + 1, b)):
            run = run + 1 if quiet[f] else 0
            if run <= 6: frames.append(f)
        if vow:
            vf = [f for f in range(a, max(a + 1, b)) if v[f]] or frames
            frames = vf[int(0.3 * len(vf)):max(int(0.3 * len(vf)) + 2, int(0.8 * len(vf)))]
        # A word's close is spoken, not sung, and takes the time it took: the voice dying away after the
        # vowel, then its consonants and the next word's opening. Under a long word that was the whole
        # of its last note ("earth" ends in 0.25 s of dying and 0.4 s of breath and th; the chorale's
        # third note is 0.6 s). The close gets two fifths of that note and 0.22 s at most: the quietest
        # of it goes first, so the th and the next word's opening stay.
        fr = np.array(frames); vo = v[fr]; T = max(2, FR(L)); loud = A["loud"][fr]
        if not vow and len(job["notes"][i]) > 1 and vo.any():
            top = int(np.argmax(np.where(vo, loud, 0))); room = FR(min(0.22, 0.4 * (L - job["notes"][i][-1][0])))
            close = np.where((~vo) | ((np.arange(len(fr)) > top) & (loud < loud[top] * 10 ** -1.2)))[0]
            if len(close) > room >= 4:
                keep = np.ones(len(fr), bool); keep[close[np.argsort(loud[close], kind="stable")[:len(close) - room]]] = False
                fr = fr[keep]; frames = list(fr); vo = v[fr]
        U = int((~vo).sum()); Vn = int(vo.sum())
        if Vn == 0 or (T - U) / Vn < 0.35: seg = np.linspace(fr[0], fr[-1], T)
        else:
            d = np.ones(len(fr)); r = (T - U) / Vn
            # the hold goes where the mouth is stillest and the voice is strongest. Spoken, a vowel dies
            # away by 20 dB; held evenly over two bars, the notes after the first were sung into that
            # dying (12 to 24 dB under the first), and were hardly there.
            if r >= 1: w = A["loud"][fr[vo]] / A["loud"][fr[vo]].max() / (1 + A["flux"][fr[vo]] ** 2 * 3); d[vo] = 1 + (T - U - Vn) * w / w.sum()
            else: d[vo] = r
            seg = np.interp(np.arange(T) + 0.5, np.r_[0, np.cumsum(d)], np.r_[fr, fr[-1] + 1].astype(float)).clip(fr[0], fr[-1])
        notes = [(off, m + rng.normal(0, 0.03)) for off, m in job["notes"][i]]
        vf = [f for f in frames if v[f]]; ctr = float(np.median(A["st"][vf])) if vf else 0.0
        for q, src in enumerate(seg):
            tq = q * FP / 1000
            k = max(j for j, (off, _) in enumerate(notes) if off <= tq + 1e-9)
            frm = prev if k == 0 else notes[k - 1][1]; m = notes[k][1]
            glide = job.get("glide", 0.06) + 0.012 * abs(m - frm); u = min(1, (tq - notes[k][0]) / glide); mm = frm + (m - frm) * (u * u * (3 - 2 * u))
            mm += job.get("nat", 0.12) * float(np.clip(A["st"][min(int(src), n - 1)] - ctr, -2.5, 2.5))
            # the quake: on its word the voice shakes, a little and then a lot, at the rate it is given
            # (the track's sixteenths), up and down by as much as `depth` semitones by the end of the word
            if quake and i == quake["on"]: mm += quake["depth"] * (tq / L) ** 1.6 * np.sin(2 * np.pi * quake["rate"] * tq)
            held = tq - notes[k][0]; mm += job.get("vib", 0.06) * min(1, max(0, (held - 0.25) / 0.25)) * np.sin(2 * np.pi * 5.2 * tq)
            pos.append(src); f0.append(440 * 2 ** ((mm - 69) / 12) if vow or v[min(int(round(src)), n - 1)] else 0.0)
        prev = notes[-1][1]
    pos = np.clip(np.array(pos, float), 0, n - 1.001); f0 = np.array(f0)
    lo = np.floor(pos).astype(int); hi = np.minimum(lo + 1, n - 1); w = (pos - lo)[:, None]
    sp = np.exp(np.log(A["sp"][lo] + 1e-16) * (1 - w) + np.log(A["sp"][hi] + 1e-16) * w); ap = A["ap"][lo] * (1 - w) + A["ap"][hi] * w
    ls = np.log(sp + 1e-16); sm = ls.copy(); sm[1:-1] = (ls[:-2] + ls[1:-1] + ls[2:]) / 3
    # "ap" (default 1) scales the breath in the voiced frames: under 1 the held vowels are clearer (imab's
    # hitbaker sings at 0.55; at 1 its long vowels read as wheezing)
    ap = np.where((f0 > 0)[:, None], ap * job.get("ap", 1.0), ap)
    sp = np.ascontiguousarray(np.maximum(np.exp(np.where((f0 > 0)[:, None], sm, ls)), 1e-12)); ap = np.ascontiguousarray(np.clip(ap, 0, 1))
    y = pw.synthesize(f0, sp, ap, PFS, FP)
    halo = job.get("halo", 0.16)
    if halo:
        sph = np.where((f0 > 0)[:, None], sp, sp * 1e-4)
        y = y + halo * pw.synthesize(f0 * 2, np.ascontiguousarray(sph), np.ascontiguousarray(np.clip(ap + 0.15, 0, 1)), PFS, FP)[:len(y)]
    # the consonants themselves, from the recording, wherever the source runs at spoken speed
    hop = int(PFS * FP / 1000); xr = A["x"]; q = 0; P = len(pos)
    while q < P:
        if f0[q] == 0 and not v[int(pos[q])]:
            e = q
            while e + 1 < P and f0[e + 1] == 0 and abs(pos[e + 1] - pos[e] - 1) < 0.02: e += 1
            if e - q >= 3:
                o0, s0, L = q * hop, int(round(pos[q] * hop)), (e - q + 1) * hop
                L = min(L, len(y) - o0, len(xr) - s0)
                if L > 2 * hop:
                    w = np.ones(L); w[:hop] = np.linspace(0, 1, hop); w[-hop:] = np.linspace(1, 0, hop)
                    y[o0:o0 + L] = y[o0:o0 + L] * (1 - w) + 0.8 * xr[s0:s0 + L] * w
            q = e + 1
        else: q += 1
    if quake:
        # and it is shaken in loudness with it: each shake a dip, deeper as the word goes on
        a = int((len(pre) * FP / 1000 + job["starts"][quake["on"]]) * PFS); Lq = slots[quake["on"]]; b = min(len(y), a + int(Lq * PFS)); t = np.arange(b - a) / PFS
        y[a:b] *= 1 - quake.get("dip", 0.55) * (t / Lq) ** 1.3 * (0.5 - 0.5 * np.cos(2 * np.pi * quake["rate"] * t))
    if vow:
        # with no consonant to start it, each vowel swells in, and the last one dies away
        t = np.arange(len(y)) / PFS
        for k, s0 in enumerate(job["starts"]): y *= 1 - (1.0 if k == 0 else 0.5) * np.exp(-np.maximum(0, t - s0) / 0.05) * (t >= s0 - 0.03)
        fade = min(len(y), int(0.3 * PFS)); y[-fade:] *= np.linspace(1, 0, fade) ** 1.5
    tail = int(0.08 * PFS); y[-tail:] *= np.linspace(1, 0, tail)
    assert np.isfinite(y).all(), slug
    return len(pre) * FP / 1000, y / (np.abs(y).max() + 1e-9)


def angel(y):
    """After the singing (wattajetta's "angel"): nothing under 120 Hz, a shelf of air from 7 kHz, and the
    whistle: the sung pitch followed two octaves up by a soft sine with a little breath round it, as loud
    as the voice is at that moment and 20 dB under it."""
    from scipy.signal import butter, sosfilt
    x = sosfilt(butter(2, 120, "highpass", fs=PFS, output="sos"), y.astype(np.float64))
    x = x + 0.8 * sosfilt(butter(1, 7000, "highpass", fs=PFS, output="sos"), x)
    f0, t = pw.harvest(resample_poly(x, 160, 441), 16000, f0_floor=80, f0_ceil=700, frame_period=5.0)
    v = f0 > 0
    if v.sum() > 10:
        f0i = np.interp(np.arange(len(f0)), np.where(v)[0], f0[v])
        f0i = np.convolve(np.pad(f0i, 8, mode="edge"), np.hanning(17) / np.hanning(17).sum(), "valid")
        n = len(x); tt = np.arange(n) / PFS
        fx = np.interp(tt, t, f0i) * 4 * (1 + 0.004 * np.sin(2 * np.pi * 5.3 * tt))
        amp = np.interp(tt, t, np.convolve(v.astype(float), np.ones(15) / 15, "same"))
        env = np.sqrt(np.convolve(x ** 2, np.ones(2205) / 2205, "same")); ph = 2 * np.pi * np.cumsum(fx) / PFS
        breath = sosfilt(butter(2, [900, 3200], "bandpass", fs=PFS, output="sos"), np.random.default_rng(3).standard_normal(n)) * 0.25
        x = x + 10 ** (-20 / 20) * np.sqrt(2) * env * amp * (np.sin(ph) + breath)
    return x / (np.abs(x).max() + 1e-9)


def listen(y, pre, job):
    """The pitch in what was sung against the notes asked for: each note from the end of its slide to its end."""
    x = np.ascontiguousarray(y, dtype=np.float64)
    f0, t = pw.harvest(resample_poly(x, 160, 441), 16000, f0_floor=60, f0_ceil=900, frame_period=5.0)
    ends = job["starts"][1:] + [job["starts"][-1] + job["end_hold"]]; cents, voiced, total = [], 0, 0
    for s0, e0, notes in zip(job["starts"], ends, job["notes"]):
        for k, (off, m) in enumerate(notes):
            a = pre + s0 + off + max(0.09, job.get("glide", 0.06) + 0.05); b = pre + (s0 + notes[k + 1][0] if k + 1 < len(notes) else e0) - 0.06
            if b - a < 0.04: continue
            f = f0[(t >= a) & (t < b)]; total += len(f); f = f[f > 0]; voiced += len(f)
            if len(f): cents.append(abs(float(np.median(1200 * np.log2(f / (440 * 2 ** ((m - 69) / 12)))))))
    return (float(np.median(cents)) if cents else None, float(np.percentile(cents, 90)) if cents else None, voiced / max(1, total))


CACHE.mkdir(parents=True, exist_ok=True)
for job in J["jobs"]:
    pre, y = sing(job)
    if job.get("quake"): job = {**job, "starts": job["starts"][:job["quake"]["on"]], "notes": job["notes"][:job["quake"]["on"]], "end_hold": job["starts"][job["quake"]["on"]] - job["starts"][job["quake"]["on"] - 1]}   # only the steady word is measured
    med, p90, voiced = listen(y, pre, job)   # the plain singing is what is measured: the whistle would be heard as a pitch too
    if job.get("angel"): y = angel(y)
    out = resample_poly(y, 160, 147).astype(np.float32) if SR == 48000 else y.astype(np.float32)
    out.tofile(CACHE / f"{job['key']}.f32")
    json.dump({"pre": pre, "cents": med, "centsP90": p90, "voiced": round(voiced, 3), "cadence": job["cadence"]}, open(CACHE / f"{job['key']}.json", "w"))
    print(f"{job['key']} {job['cadence']:8s} {len(out) / SR:5.2f} s · " + (f"{med:.0f} cents median, {p90:.0f} at the 90th · {voiced:.0%} voiced" if med is not None else "not measured"), flush=True)
