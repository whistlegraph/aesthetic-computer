"""onsets.py — outside-in: does each syllable's vowel start within 40 ms of its note onset?
    .venv/bin/python avox6/onsets.py      (run from pop/study/out/pretty-girl-rock, after avox6-sing.py and assemble.py)
Measured on the rendered audio only: per line on sung/<LINE>.wav, and per placed line in the vocal stem (both clocks).
Vowel start: the voice band (250-3000 Hz) falls into a dip before the note (a consonant or silence) and rises out of
it; the vowel starts at the first voiced frame after the dip that is within 6 dB of the loudest of the 150 ms that
follow it. Where the band has no dip of 6 dB (two
vowels or a vowel and a soft consonant run together), the vowel starts where the pitch crosses halfway from the note
before to this one. A repeated pitch with no dip cannot be measured. Writes onsets.json."""
import json, os, warnings, numpy as np, soundfile as sf
warnings.filterwarnings("ignore")
import librosa
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.dirname(HERE)
L = json.load(open(os.path.join(HERE, "lines.json"))); TRANSPOSE = -12
H = 220
def features(y, fs):
    S = np.abs(librosa.stft(y, n_fft=1024, hop_length=H)) ** 2; fr = librosa.fft_frequencies(sr=fs, n_fft=1024)
    E = 10 * np.log10(S[(fr > 250) & (fr < 3000)].sum(0) + 1e-12); E = np.convolve(E, np.ones(3) / 3, mode="same")
    f0, vf, _ = librosa.pyin(y, fmin=60, fmax=500, sr=fs, frame_length=1024, hop_length=H)
    return E, np.where(vf, f0, np.nan), np.arange(len(E)) * H / fs
def vowel_start(E, f0, ft, t, prev_note, note, after=-1e9):
    i = lambda x: int(np.clip(np.searchsorted(ft, x), 0, len(ft) - 1))
    a, b = i(max(t - 0.15, after + 0.03)), i(t + 0.05); d = a + int(np.argmin(E[a:b + 1]))      # the dip comes after the syllable before has begun
    n150 = i(ft[d] + 0.15) - d + 1; pk = E[d:d + n150].max()
    if pk - E[d] >= 6:
        q = d
        while q < len(E) - 1 and (E[q] < E[q:q + n150].max() - 6 or not np.isfinite(f0[q])): q += 1
        return float(ft[q]), "dip"
    if prev_note is None or prev_note == note: return None, "repeated pitch, no dip"
    mid = (prev_note + note) / 2 + TRANSPOSE
    m = 69 + 12 * np.log2(f0 / 440)
    for q in range(i(t - 0.12), i(t + 0.15)):
        if np.isfinite(m[q]) and (m[q] - mid) * np.sign(note - prev_note) > 0: return float(ft[q]), "pitch"
    return None, "no crossing"
def check(y, fs, t0, plan):
    E, f0, ft = features(y, fs); rows = []; prev = None
    for k, s in enumerate(plan["syllables"]):
        note = s["gestures"][0]["note"]; t = t0 + s["from"]
        if k and abs(plan["syllables"][k - 1]["to"] - s["from"]) > 0.02: prev = None   # after a rest the vowel comes out of silence
        v, how = vowel_start(E, f0, ft, t, prev, note, t0 + plan["syllables"][k - 1]["from"] if k else -1e9)
        rows.append({"syllable": k, "note_onset": round(s["from"], 3), "vowel_start": None if v is None else round(v - t0, 3),
                     "off_ms": None if v is None else round((v - t) * 1000), "by": how})
        prev = s["gestures"][-1]["note"]
    return rows
def summary(rows):
    off = [abs(r["off_ms"]) for r in rows if r["off_ms"] is not None]
    return {"measured": len(off), "of": len(rows), "within_40ms": int(sum(o <= 40 for o in off)), "median_abs_ms": round(float(np.median(off)), 1) if off else None,
            "worst_ms": max(off) if off else None}
out = {"lines": {}, "stem": {}}
for name in L["lines"]:
    y, fs = sf.read(os.path.join(HERE, "sung", f"{name}.wav")); plan = json.load(open(os.path.join(HERE, "plans", f"{name}.json")))
    rows = check(y, fs, 0.0, plan); out["lines"][name] = {"summary": summary(rows), "syllables": rows}
    print(name, summary(rows), " ".join(f'{r["syllable"]}:{r["off_ms"]:+d}{r["by"][0]}' if r["off_ms"] is not None else f'{r["syllable"]}:—' for r in rows))
for suf in ("", "-grid"):
    voc, fs = sf.read(os.path.join(HERE, f"pgr-avox6-vocal{suf}.wav")); c = json.load(open(os.path.join(HERE, f"check{suf}.json")))
    allr = []
    for p in c["placed"]:
        plan = json.load(open(os.path.join(HERE, "plans", f'{p["line"]}.json'))); a, b = int((p["t0"] - 0.3) * fs), int((p["t0"] + 4.0) * fs)
        rows = check(voc[max(0, a):b], fs, p["t0"] - max(0, a) / fs, plan); allr += [dict(r, line=p["line"], bar=p["bar"]) for r in rows]
    out["stem"][suf or "topline"] = {"summary": summary(allr), "outside_40ms": [r for r in allr if r["off_ms"] is not None and abs(r["off_ms"]) > 40]}
    print("stem", suf or "topline", summary(allr))
json.dump(out, open(os.path.join(HERE, "onsets.json"), "w"), indent=1)
import sys
if "--fix" in sys.argv:                                                              # hand the singer what it missed by more than 20 ms (a dip it can trust)
    F = os.path.join(HERE, "work", "onset-fix.json"); fx = json.load(open(F)) if os.path.exists(F) else {}
    for name, v in out["lines"].items():
        for r in v["syllables"]:
            if r["off_ms"] is not None and r["by"] == "dip" and abs(r["off_ms"]) > 20:
                fx.setdefault(name, {})[str(r["syllable"])] = fx.get(name, {}).get(str(r["syllable"]), 0) + r["off_ms"]
    json.dump(fx, open(F, "w"), indent=1); print("onset fixes", fx)
