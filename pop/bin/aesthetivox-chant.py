"""aesthetivox-chant.py — sing a spoken take without re-timing its syllables, for a line that must stay understood
(an alert, a caption): a mild even slow-down, the voice lifted a few semitones with its formants (a lighter singer),
the pitch replaced by one note per syllable (WORLD), a whistle doubling the tune two octaves up, and a short room. The full aesthetivox (whistlegraph-sing.py) holds each vowel
for its note and lands within a cent, but on three short lines Whisper heard other words (2026-12-19).
    pop/bin/whistlegraph-take.mjs take "a guest entered rax" a guest en tered rax
    aesthetivox-chant.py take.mp3 take.json E3,A3,C#4,B3,E4 out.wav [--slow 1.25] [--lift 3] [--whistle -13]
--lift 0 keeps jeffrey's own formants; --whistle off leaves the whistle out.
Prints each syllable's pitch against its note, heard from outside (pyin)."""
import argparse, json, os, subprocess, sys, tempfile, numpy as np, soundfile as sf
from scipy.signal import fftconvolve, butter, sosfilt
p = argparse.ArgumentParser(); p.add_argument("take"); p.add_argument("align"); p.add_argument("notes"); p.add_argument("out")
p.add_argument("--slow", type=float, default=1.25); p.add_argument("--lift", type=float, default=3.0); p.add_argument("--whistle", default="-13")
a = p.parse_args(); notes = a.notes.split(","); here = os.path.dirname(os.path.abspath(__file__))
syl = json.load(open(a.align))["syllables"]
assert len(syl) == len(notes), f"{len(syl)} syllables, {len(notes)} notes"
with tempfile.TemporaryDirectory() as tmp:
    wav, slow = f"{tmp}/take.wav", f"{tmp}/slow.wav"
    subprocess.run(["ffmpeg", "-y", "-loglevel", "error", "-i", a.take, "-ar", "48000", "-ac", "1", wav], check=True)
    # Without --formant the lift carries the formants up with the pitch: the lighter voice. WORLD then sets the notes.
    subprocess.run(["rubberband", "-q", "--time", str(a.slow), "--pitch", str(a.lift), "-c", "5", wav, slow], check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    starts = ",".join(f"{max(0, s['from'] * a.slow - 0.02):.3f}" for s in syl)
    def snap(out, ns):
        subprocess.run([sys.executable, "-W", "ignore", f"{here}/pitchsnap_world.py", slow, out, "--notes", ",".join(ns), "--note-starts", starts,
                        "--retain", "1.0", "--f0-floor", "85", "--xfade-ms", "60", "--vibrato-hz", "5.4", "--vibrato-cents", "14",
                        "--vibrato-onset-ms", "220"], check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    snap(f"{tmp}/dry.wav", notes)
    dry, fs = sf.read(f"{tmp}/dry.wav")
import librosa
n = len(dry); mix = dry.copy()
if a.whistle != "off":
    # A whistle on the same tune two octaves up: a sine that glides 70 ms into each note, a little breath around it,
    # and the voice's own loudness for its envelope, so it breathes where the singer does.
    t = np.arange(n) / fs; hz = np.array([librosa.note_to_hz(x) * 4 for x in notes]); at = [max(0, s["from"] * a.slow - 0.02) for s in syl]
    f = np.full(n, hz[0])
    for k in range(1, len(hz)):
        f = np.where(t >= at[k], hz[k], f)
        g = (t >= at[k]) & (t < at[k] + 0.07); f[g] = np.exp(np.log(hz[k - 1]) + (np.log(hz[k]) - np.log(hz[k - 1])) * (t[g] - at[k]) / 0.07)
    f *= 2 ** (12 / 1200 * np.sin(2 * np.pi * 5.6 * t))
    tone = np.sin(2 * np.pi * np.cumsum(f) / fs)
    breath = sosfilt(butter(2, [700, 2600], "band", fs=fs, output="sos"), np.random.default_rng(3).standard_normal(n)) * 0.12
    w = int(0.06 * fs); env = np.sqrt(np.convolve(dry ** 2, np.ones(w) / w, mode="same")); env = np.minimum(1, env / (0.5 * env.max() + 1e-9))
    env = np.convolve(env, np.ones(w) / w, mode="same")
    mix = dry + 10 ** (float(a.whistle) / 20) * (tone + breath) * env * np.abs(dry).max()
mix = np.concatenate([mix, np.zeros(int(0.9 * fs))])
rng = np.random.default_rng(7); L = int(1.0 * fs); ir = rng.standard_normal(L) * np.exp(-np.arange(L) / (0.22 * fs))
ir = sosfilt(butter(2, 5000, "low", fs=fs, output="sos"), ir)
wet = fftconvolve(mix, ir)[:len(mix)]
out = mix + 10 ** (-16 / 20) * wet / (np.abs(wet).max() + 1e-9) * np.abs(mix).max()
out *= 10 ** (-1.5 / 20) / (np.abs(out).max() + 1e-9)
sf.write(a.out, out, fs)
fp, vf, _ = librosa.pyin(dry, fmin=60, fmax=500, sr=fs, frame_length=2048, hop_length=480)
t = np.arange(len(fp)) * 480 / fs; rows = []
for k, (s, note) in enumerate(zip(syl, notes)):
    lo = s["from"] * a.slow + 0.05; hi = (syl[k + 1]["from"] * a.slow - 0.03) if k + 1 < len(syl) else s["to"] * a.slow
    m = (t >= lo) & (t <= hi) & vf & ~np.isnan(fp)
    rows.append(f"{s['text']}→{note} " + (f"{1200 * np.log2(np.median(fp[m]) / librosa.note_to_hz(note)):+.0f}¢" if m.sum() >= 3 else "short"))
print(" ".join(rows), f"| {len(out) / fs:.2f}s")
