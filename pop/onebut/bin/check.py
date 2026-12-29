#!/usr/bin/env python3
"""check.py — measure the onebut tune loops against what the runtime needs.

    pop/.venv/bin/python pop/onebut/bin/check.py [--png DIR] [set ...]

For each lib/onebut/tune-<set>.mp3: loudness, true peak and LRA; length and
alignment with the master WAV; that 32.0-33.5 s only decays; a seam test
(the file mixed with itself 32 s later, as the runtime plays it); and the
voice's pocket at 2.5-4 kHz against the bands either side of it. Exits 1 if
a loop misses the spec. `--png DIR` also writes a spectrogram per loop.
"""
import json, re, subprocess, sys
from pathlib import Path
import numpy as np
import soundfile as sf

HERE = Path(__file__).resolve().parent
OUT = HERE.parent / "out"
LIB = HERE.parents[2] / "system/public/aesthetic.computer/lib/onebut"
SR, LOOP, LEN, BAR = 44100, 32.0, 33.5, 2.0
db = lambda x: 20 * np.log10(np.maximum(x, 1e-12))


def ffmpeg(*args):
    return subprocess.run(["ffmpeg", "-hide_banner", "-nostats", *args], capture_output=True, text=True).stderr


def ebur(path):
    s = ffmpeg("-i", str(path), "-af", "ebur128=peak=true", "-f", "null", "-")
    s = s[s.rindex("Summary:"):]
    num = lambda pat: float(re.search(pat, s).group(1))
    return num(r"I:\s+(-?[\d.]+) LUFS"), num(r"LRA:\s+(-?[\d.]+) LU"), num(r"Peak:\s+(-?[\d.]+) dBFS")


def rms_db(x, a, b):
    return db(np.sqrt(np.mean(x[int(a * SR):int(b * SR)] ** 2)))


def band_db(x, lo, hi):
    """Mean power density in a band, dB, from a Welch spectrum of the loop."""
    n, hop, win = 8192, 4096, np.hanning(8192)
    acc = np.zeros(n // 2 + 1)
    for i in range(0, len(x) - n, hop):
        acc += np.abs(np.fft.rfft(x[i:i + n] * win)) ** 2
    f = np.fft.rfftfreq(n, 1 / SR)
    return 10 * np.log10(acc[(f >= lo) & (f < hi)].mean() + 1e-30)


def check(name, png):
    mp3, wav = LIB / f"tune-{name}.mp3", OUT / f"{name}.wav"
    dec = OUT / f"{name}-decoded.wav"
    ffmpeg("-y", "-i", str(mp3), "-c:a", "pcm_f32le", str(dec))
    x, sr = sf.read(dec)
    m = x.mean(axis=1)
    lufs, lra, peak = ebur(mp3)
    r = {"set": name, "lufs": lufs, "truePeak": peak, "lra": lra, "sampleRate": sr, "channels": x.shape[1],
         "samples": len(x), "seconds": round(len(x) / sr, 4)}
    probe = ffmpeg("-i", str(mp3))
    r["bitrate"] = re.search(r"bitrate: (\d+) kb/s", probe).group(1) + "k"

    # Where the decoded MP3 sits against the master it was made from.
    w = sf.read(wav)[0].mean(axis=1)
    k = 1 << 16
    lags = np.arange(-2000, 2001)
    xc = [np.dot(m[4000 + l:4000 + l + k], w[4000:4000 + k]) for l in lags]
    r["lagSamples"] = int(lags[int(np.argmax(xc))])

    # The tail: 100 ms windows every 50 ms from the loop's end, which must only fall.
    wins = [rms_db(m, LOOP + i * 0.05, LOOP + i * 0.05 + 0.1) for i in range(28)]
    r["tailDb"] = [round(float(rms_db(m, a, a + 0.25)), 1) for a in (31.75, 32.0, 32.25, 32.5, 32.75, 33.0, 33.25)]
    r["tailMaxRiseDb"] = round(float(max(b - a for a, b in zip(wins, wins[1:]))), 2)
    hi = np.diff(m, prepend=0)  # A crude high-pass: an onset shows as a jump in it.
    fine = np.array([rms_db(hi, LOOP + i * 0.01, LOOP + (i + 1) * 0.01) for i in range(150)])
    r["tailOnsetDb"] = round(float(max(fine[i] - fine[max(0, i - 5):i].min() for i in range(1, 150))), 2)

    # The seam, as the runtime makes it: a second copy starts at 32.000 s.
    y = x.copy()
    y[int(LOOP * SR):] += x[:len(x) - int(LOOP * SR)]
    jump = np.abs(np.diff(y, axis=0)).max(axis=1)
    at = lambda t: float(jump[int((t - 0.05) * SR):int((t + 0.05) * SR)].max())
    lines = [at(b * BAR) for b in range(1, 16)]
    r["seamJump"] = round(at(LOOP), 4)
    r["headJump"] = round(float(np.abs(np.diff(x[:int(0.05 * SR)], axis=0)).max()), 4)  # The same onset, with no tail under it.
    r["barLineJumpMedian"] = round(float(np.median(lines)), 4)
    r["barLineJumpMax"] = round(float(max(lines)), 4)
    r["fileJumpP999"] = round(float(np.percentile(jump, 99.9)), 4)
    r["firstSample"] = round(float(np.abs(sf.read(wav, frames=1)[0]).max()), 6)  # Of the master: an MP3 cannot hold an exact zero.
    looped = ffmpeg("-i", str(mp3), "-filter_complex", f"asplit[a][b];[b]adelay={int(LOOP * SR)}S:all=1[d];[a][d]amix=inputs=2:normalize=0,ebur128=peak=true", "-f", "null", "-")
    r["loopedTruePeak"] = float(re.search(r"Peak:\s+(-?[\d.]+) dBFS", looped[looped.rindex("Summary:"):]).group(1))

    # The pocket: 2.5-4 kHz against 1.6-2.5 kHz and 4-6.3 kHz, and what the
    # master's EQ took out of it (master against the pre-EQ mix).
    body = m[:int(LOOP * SR)]
    lo, mid, up = band_db(body, 1600, 2500), band_db(body, 2500, 4000), band_db(body, 4000, 6300)
    r["pocketDb"] = {"1.6-2.5k": round(lo, 1), "2.5-4k": round(mid, 1), "4-6.3k": round(up, 1),
                     "belowNeighbours": round(mid - (lo + up) / 2, 1)}
    pre = sf.read(OUT / f"{name}-mix.wav")[0].mean(axis=1)[:int(LOOP * SR)]
    post = w[:int(LOOP * SR)]
    cut = lambda a, b: band_db(post, a, b) - band_db(pre, a, b)
    r["eqCutDb"] = round(cut(2500, 4000) - (cut(500, 1000) + cut(8000, 12000)) / 2, 2)
    edges = [20, 120, 500, 2000, 6000, 20000]
    tot = sum(10 ** (band_db(body, a, b) / 10) * (b - a) for a, b in zip(edges, edges[1:]))
    r["bandShareDb"] = {f"{a}-{b}": round(10 * np.log10(10 ** (band_db(body, a, b) / 10) * (b - a) / tot), 1)
                        for a, b in zip(edges, edges[1:])}
    r["sectionDb"] = {"A": round(float(rms_db(m, 0, 16)), 1), "B": round(float(rms_db(m, 16, 32)), 1)}

    ok = {
        "loudness": abs(lufs + 17) <= 0.5, "truePeak": peak <= -3.0 and r["loopedTruePeak"] <= -3.0, "length": len(x) == round(LEN * SR),
        "stereo44k": sr == SR and x.shape[1] == 2, "aligned": r["lagSamples"] == 0,
        "tailFalls": r["tailMaxRiseDb"] <= 1.0 and r["tailOnsetDb"] <= 6.0 and r["tailDb"][-1] < r["tailDb"][1] - 20,
        "seam": r["seamJump"] <= r["headJump"] * 1.25, "startsAtZero": r["firstSample"] < 0.001,
        "pocket": r["eqCutDb"] <= -2.0,
    }
    r["ok"] = {k: bool(v) for k, v in ok.items()}
    if png:
        Path(png).mkdir(parents=True, exist_ok=True)
        ffmpeg("-y", "-i", str(mp3), "-lavfi", "showspectrumpic=s=1600x800:legend=1:fscale=log:scale=log:drange=90", f"{png}/{name}.png")
    return r


args = sys.argv[1:]
png = args.pop(args.index("--png") + 1) if "--png" in args else None
names = [a for a in args if a != "--png"] or ["meadow", "sea", "space", "spooky"]
res = [check(n, png) for n in names]
print(json.dumps(res, indent=1))
spread = max(r["lufs"] for r in res) - min(r["lufs"] for r in res)
good = all(all(r["ok"].values()) for r in res) and spread <= 1.0
print(f"loudness spread {spread:.1f} LU — {'all loops meet the spec' if good else 'SPEC MISSED'}")
sys.exit(0 if good else 1)
