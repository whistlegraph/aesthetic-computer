"""Take the half-heard "tax" scream out of the old audio before the orchestra splice (song 1:04.4-1:05.7,
where cues 99-103 straddle the 1:05.6 join and leave a whisper and its echo): that stretch of the release
mix is split (htdemucs) and its voice part subtracted, faded in and out over 40 ms. The orchestra side
loses the same cues in its score (SCREAM_OUT in release-arrange.py). Edits
out/pocket-single/wada-jetter-release-mix.wav in place; run before leadin.py.

  scream-out.py [--from 64.40] [--to 65.70]
"""
import argparse, subprocess, tempfile
from pathlib import Path
import numpy as np, soundfile as sf
from scipy.signal import resample_poly
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('--from', dest='lo', type=float, default=64.40); p.add_argument('--to', type=float, default=65.70)
a = p.parse_args()
lane = Path(__file__).resolve().parents[2]; mixp = lane / 'out/pocket-single/wada-jetter-release-mix.wav'
DEMUCS = Path.home() / '.local/pipx/venvs/demucs/bin/python'
x, sr = sf.read(mixp, dtype='float64'); A, B = round((a.lo - 2) * sr), round((a.to + 2) * sr)
win = x[A:B]
with tempfile.TemporaryDirectory() as d:
    d = Path(d); resample_poly(win, 147, 160, axis=0).astype(np.float32).tofile(d / 'w.f32')
    subprocess.run(['env', 'AC_PERFORMANCE_ALLOW_PRESSURE=1', DEMUCS, Path(__file__).with_name('open-stems.py'), d / 'w.f32', d], check=True)
    v = resample_poly(np.fromfile(d / 'vocals.f32', np.float32).reshape(-1, 2).astype(np.float64), 160, 147, axis=0)[:len(win)]
t = (a.lo - 2) + np.arange(len(v)) / sr
w = np.clip((t - a.lo) / .04, 0, 1) * np.clip((a.to - t) / .04, 0, 1)
x[A:A + len(v)] -= v * w[:, None]
sf.write(mixp, x, sr, subtype='PCM_24')
db = lambda y: 10 * np.log10(np.mean(y ** 2) + 1e-20)
i, j = round(2 * sr), round((2 + a.to - a.lo) * sr)
print(f'scream-out: voice taken out of {a.lo:g}-{a.to:g}s ({db(v[i:j]):.1f} dB of voice removed)')
