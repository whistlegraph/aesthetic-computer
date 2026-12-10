"""assemble.py — the sung chorus lines on the study bed's timeline, the outside-in check over the whole stem, the mix.
    .venv/bin/python avox6/assemble.py [--clock topline|grid]   (run from pop/study/out/pretty-girl-rock, after avox6-sing.py; the lines are one syllable a piece)
Writes avox6/pgr-avox6-vocal.wav (dry voice + octave halo, no reverb), pgr-avox6-mix.mp3 (study bed with its melody
voice notched out under the singing, the vocal on top with a mild reverb), pgr-avox6-chorus.mp3 (the first chorus)
and check.json (pitch heard in every gesture of every placed line).
The bed's melody voice drifts late against the bed's own chords (0 s in chorus 1, +0.3 s in chorus 2, +0.5 to +0.65 s in
chorus 3; the chords hold the 80.75 BPM grid). --clock topline (the default) sings each line where the topline has it, as
jeffrey asked; --clock grid keeps every line where chorus 1 puts it against the bar and writes the *-grid files."""
import json, os, subprocess, warnings, numpy as np, soundfile as sf
warnings.filterwarnings("ignore")
import librosa
from scipy.signal import fftconvolve, butter, sosfilt
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.dirname(HERE)
import argparse
ap_ = argparse.ArgumentParser(); ap_.add_argument("--clock", choices=["topline", "grid"], default="topline"); CLOCK = ap_.parse_args().clock
SUF = "" if CLOCK == "topline" else "-grid"
L = json.load(open(os.path.join(HERE, "lines.json"))); BEAT = L["beat"]; PRE = 1.5
TRANSPOSE = -12
work = os.path.join(HERE, "work"); os.makedirs(work, exist_ok=True)
bed_wav = os.path.join(work, "pgr-study-44k.wav")
if not os.path.exists(bed_wav): subprocess.run(["ffmpeg", "-v", "error", "-y", "-i", os.path.join(ROOT, "pgr-study.mp3"), bed_wav], check=True)
bed, fs = sf.read(bed_wav); N = len(bed)
voc = np.zeros(N); placed = []
renders = {}
for name in L["lines"]:
    y, sr = sf.read(os.path.join(HERE, "sung", f"{name}.wav")); assert sr == fs
    plan = json.load(open(os.path.join(HERE, "plans", f"{name}.json"))); sj = json.load(open(os.path.join(HERE, "sung", f"{name}.wav.json")))["pieces"]
    for syl, pc in zip(plan["syllables"], sj): syl["vowel_end"] = pc["vowel_end"]
    renders[name] = (y, plan)
notes = json.load(open(os.path.join(HERE, "topline-notes.json")))["notes"]
on_ = np.array([n["s0"] for n in notes]); pc_ = np.array([n["midi"] % 12 for n in notes])
def best_shift(o):                                                                   # where the topline sings this occurrence of the line
    best = (-1, 0.0)
    for d in np.arange(-0.9, 0.9, 0.01):
        sc = 0.0
        for n in L["lines"][o["line"]]["notes"]:
            t = o["downbeat"] + n["beat"] * BEAT + d; k = np.flatnonzero((np.abs(on_ - t) < 0.12) & (pc_ == n["midi"] % 12))
            if len(k): sc += 1 - np.abs(on_[k] - t).min() / 0.12
        best = max(best, (sc, d))
    return best
fits = [(o["downbeat"], *best_shift(o)) for o in L["occurrences"]]
Xs = np.array([[t, 1] for t, sc, d in fits]); ws = np.array([sc for t, sc, d in fits]); ds = np.array([d for t, sc, d in fits])
slope, icpt = np.linalg.lstsq(Xs * ws[:, None], ds * ws, rcond=None)[0]                # the drift is linear: one clock-rate error
print(f"topline vs bar grid: {slope * 1000:.2f} ms per second, {icpt + slope * 70:+.3f} s at 70 s; fit residuals " + " ".join(f"{(d - (slope * t + icpt)) * 1000:+.0f}" for t, sc, d in fits))
occs = L["occurrences"]; t0s = []
for o in occs:
    shift = slope * o["downbeat"] + icpt if CLOCK == "topline" else 0.0; t0s.append((o["downbeat"] - PRE * BEAT + shift, shift))
firsts = {k: json.load(open(os.path.join(HERE, "sung", f"{k}.wav.json")))["pieces"][0]["start"] for k in renders}
for i, o in enumerate(occs):
    y, plan = renders[o["line"]]; t0, shift = t0s[i]; y = y.copy(); cut = None
    if i + 1 < len(occs):                                                            # a line's last syllable gives way to the next line's first sound
        nxt = t0s[i + 1][0] + firsts[occs[i + 1]["line"]] - t0
        if nxt * fs < len(y):
            q = int(nxt * fs); f = int(0.03 * fs); y[max(0, q - f):q] *= np.linspace(1, 0, q - max(0, q - f)); y[q:] = 0; cut = nxt
    at = int(round(t0 * fs)); hi = min(N, at + len(y)); voc[at:hi] += y[:hi - at]
    placed.append({"line": o["line"], "bar": o["bar"], "t0": t0, "shift": shift, "plan": plan, "cut": cut})
sf.write(os.path.join(HERE, f"pgr-avox6-vocal{SUF}.wav"), voc * 10 ** (-1 / 20) / np.abs(voc).max(), fs, subtype="PCM_24")

# outside-in over the whole stem
def hz(m): return 440 * 2 ** ((m - 69) / 12)
fp, vf, _ = librosa.pyin(voc, fmin=60, fmax=500, sr=fs, frame_length=1024, hop_length=240)
lev = librosa.feature.rms(y=voc, frame_length=1024, hop_length=240)[0][:len(vf)]; loud = lev > 0.1 * lev.max()
ft = np.arange(len(fp)) * 240 / fs
check = {}; occ = []
for p in placed:
    cents, vfr, bad = [], [], []
    for s in p["plan"]["syllables"]:
        for g in s["gestures"]:
            a, b = p["t0"] + g["from"] + 0.075, p["t0"] + min(g["to"], s["vowel_end"], p["cut"] or 1e9) - 0.01
            win = (ft >= a) & (ft < b)
            if win.sum() < 6: continue
            vfr.append(float(np.mean(vf[win])))
            sel = vf & loud & win
            if not sel.any(): bad.append(round(a, 2)); continue
            c = 1200 * np.log2(np.nanmedian(fp[sel]) / hz(g["note"] + TRANSPOSE)); cents.append(abs(float(c)))
    occ.append({"line": p["line"], "bar": p["bar"], "at": round(p["t0"] + PRE * BEAT, 2), "shift_s": round(p["shift"], 3), "median_cents": round(float(np.median(cents)), 1), "worst_cents": round(float(max(cents)), 1),
                "measured": len(cents), "unvoiced_gestures": bad, "voiced_pct": round(100 * float(np.mean(vfr)), 1)})
    c = check.setdefault(p["line"], {"cents": [], "voiced": [], "unvoiced": 0}); c["cents"] += cents; c["voiced"] += vfr; c["unvoiced"] += len(bad)
summary = {k: {"median_cents": round(float(np.median(v["cents"])), 1), "worst_cents": round(float(max(v["cents"])), 1), "gestures": len(v["cents"]),
               "unvoiced_gestures": v["unvoiced"], "voiced_pct": round(100 * float(np.mean(v["voiced"])), 1)} for k, v in check.items()}
allc = [c for v in check.values() for c in v["cents"]]
summary["ALL"] = {"median_cents": round(float(np.median(allc)), 1), "worst_cents": round(float(max(allc)), 1), "gestures": len(allc),
                  "over_50": int(sum(c > 50 for c in allc)), "over_25": int(sum(c > 25 for c in allc))}
for p in placed: p["t0_json"] = round(p["t0"], 4)
json.dump({"clock": CLOCK, "placed": [{"line": p["line"], "bar": p["bar"], "t0": p["t0_json"], "cut_at": p["cut"]} for p in placed], "drift_s_per_s": round(float(slope), 6), "drift_at_0": round(float(icpt), 4), "summary": summary, "occurrences": occ}, open(os.path.join(HERE, f"check{SUF}.json"), "w"), indent=1)
for k, v in summary.items(): print(k, v)

# the bed's melody voice doubles the vocal: notch its harmonics (1..8 x Keri's note) wherever a line is sung
sung = [(p["t0"] + min(s["from"] for s in p["plan"]["syllables"]) - 0.3, p["t0"] + max(s["to"] for s in p["plan"]["syllables"]) + 0.3) for p in placed]
span = [(a - (0.3 if CLOCK == "topline" else 0.0), b + (0.0 if CLOCK == "topline" else 0.7)) for a, b in sung]   # on the grid clock the bed's melody runs late
nfft, hopn = 4096, 512
freqs = np.fft.rfftfreq(nfft, 1 / fs)
duck = []
for ch in range(bed.shape[1]):
    Z = librosa.stft(bed[:, ch], n_fft=nfft, hop_length=hopn)
    tt = np.arange(Z.shape[1]) * hopn / fs
    G = np.ones(Z.shape)
    for n in notes:
        if not any(a < n["s0"] < b for a, b in span): continue
        cols = (tt >= n["s0"] - 0.08) & (tt <= n["s1"] + 0.12)        # the clock map is good to about 45 ms; the synth rings on
        f0 = hz(n["midi"] + n["cents"] / 100)
        for k in range(1, 9):
            f = k * f0; band = np.abs(freqs - f) <= max(0.03 * f, 1.5 * fs / nfft)
            G[np.ix_(band, cols)] = np.minimum(G[np.ix_(band, cols)], 10 ** (-30 / 20))
    G = np.apply_along_axis(lambda r: np.convolve(r, np.ones(3) / 3, mode="same"), 1, G)
    duck.append(librosa.istft(Z * G, hop_length=hopn, length=N))
duck = np.stack(duck, 1); sf.write(os.path.join(work, f"bed-notched{SUF}.wav"), duck, fs, subtype="PCM_24")
def rms(x): return float(np.sqrt(np.mean(x ** 2)) + 1e-12)
mask = np.zeros(N, bool)
for a, b in sung: mask[int(a * fs):int(b * fs)] = True
print("bed under the singing: %.1f dB after the notch (before %.1f dB)" % (20 * np.log10(rms(duck[mask])), 20 * np.log10(rms(bed[mask]))))

# the mix: vocal clearly on top, mild reverb
rng = np.random.default_rng(7); Lr = int(1.6 * fs); ir = rng.standard_normal(Lr) * np.exp(-np.arange(Lr) / (0.35 * fs))
ir = sosfilt(butter(2, 5000, "low", fs=fs, output="sos"), ir); ir = sosfilt(butter(2, 250, "high", fs=fs, output="sos"), ir); ir /= np.sqrt(np.sum(ir ** 2))
pre = int(0.03 * fs); wet = fftconvolve(voc, ir)[:N]; wet = np.concatenate([np.zeros(pre), wet[:-pre]])
v = voc + 10 ** (-12 / 20) * wet * rms(voc[mask]) / rms(wet[mask])
v_st = np.stack([v, v], 1)
g = 10 ** (4 / 20) * rms(duck[mask]) / rms(v[mask])                                  # the voice 4 dB over the bed where it sings
mix = duck + g * v_st
mix *= 10 ** (-1 / 20) / np.abs(mix).max()
print("vocal over bed: %.1f dB" % (20 * np.log10(rms(g * v[mask]) / rms(duck[mask]))))
sf.write(os.path.join(work, f"mix{SUF}.wav"), mix, fs, subtype="PCM_24")
subprocess.run(["ffmpeg", "-v", "error", "-y", "-i", os.path.join(work, f"mix{SUF}.wav"), "-c:a", "libmp3lame", "-b:a", "256k", os.path.join(HERE, f"pgr-avox6-mix{SUF}.mp3")], check=True)
c0 = L["occurrences"][0]["downbeat"] - 3 * BEAT - 4.0; c1 = L["occurrences"][7]["downbeat"] + 4 * BEAT + 2.5       # chorus 1 with 4 s before and the chant's first beats after
subprocess.run(["ffmpeg", "-v", "error", "-y", "-ss", f"{c0:.3f}", "-t", f"{c1 - c0:.3f}", "-i", os.path.join(work, f"mix{SUF}.wav"), "-af", f"afade=t=in:d=0.6,afade=t=out:st={c1 - c0 - 1.5:.3f}:d=1.5",
                "-c:a", "libmp3lame", "-b:a", "256k", os.path.join(HERE, f"pgr-avox6-chorus{SUF}.mp3")], check=True)
print(f"chorus clip {c0:.2f}–{c1:.2f} s ({c1 - c0:.1f} s)")
