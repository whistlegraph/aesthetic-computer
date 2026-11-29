"""More rushing air behind the whispered lines, and a swell that carries the second whisper into
the big deep voice (0:25.7), so the two are joined.

  · every `air` pad from --from to --to is --air-db louder;
  · cabin air (Menu Band's) under both whispers, low and pitched around the chord's tones
    (F#2, B2, D#3), swelling to just before the deep voice (--land).

  air-rush.py <liner.score.txt> [--from 16.9] [--to 25.4] [--air-db 2] [--land 25.40] [--swell .5]
"""
import argparse
from pathlib import Path
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--from', dest='lo', type=float, default=16.9)
p.add_argument('--to', type=float, default=25.4); p.add_argument('--air-db', type=float, default=2)
p.add_argument('--land', type=float, default=25.40)
p.add_argument('--swell', type=float, default=.5, help='the riser\'s level (1.1 was too much)')
a = p.parse_args()
rows = [r.split() for r in a.score.read_text().splitlines()]
n = 0
for r in rows:
    if r[:1] == ['air'] and a.lo <= float(r[1]) < a.to:
        r[4] = repr(float(r[4]) * 10 ** (a.air_db / 20)); n += 1
# cabin air (Menu Band's ⇧Space voice, MenuBandAirVoice.swift): white noise through narrow band-passes
# (Q 38) at each pitch and (Q 30, x.35) its octave, over a brown floor and a little pink hiss, the
# whistles breathing; here low, wandering between the chord's tones, swelling into the deep voice.
import numpy as np
from scipy.signal import butter, sosfilt, lfilter
sr = 48000; T0 = 17.1; L = a.land - T0 + .6; n = int(L * sr); t = np.arange(n) / sr
rng = np.random.default_rng(17)
def bp(x, f, q):                                   # RBJ band-pass (unity peak), per 2048-sample block
    y = np.zeros_like(x); zi = np.zeros(2)
    for i in range(0, len(x), 2048):
        w = 2 * np.pi * f[min(i, len(f) - 1)] / sr; al = np.sin(w) / (2 * q); a0 = 1 + al
        b_ = np.array([al, 0, -al]) / a0; a_ = np.array([1, -2 * np.cos(w) / a0, (1 - al) / a0])
        y[i:i + 2048], zi = lfilter(b_, a_, x[i:i + 2048], zi=zi)
    return y
tones = [92.4986, 123.4708, 155.5635]                # F#2 B2 D#3
wander = lambda k: np.cumsum(rng.standard_normal(n) * .00004) + .02 * np.sin(2 * np.pi * (.07 + .03 * k) * t + k)
air = []
for ch in range(2):
    x = np.zeros(n)
    for k, f in enumerate(tones):
        drift = f * 2 ** (wander(k + 3 * ch) + .5 * np.sin(2 * np.pi * t / L) * (k - 1) / 12)   # pitched around
        breathe = 30 + 300 * np.clip(.5 + .5 * np.sin(2 * np.pi * (.11 + .04 * k) * t + ch), 0, 1)
        x += bp(rng.standard_normal(n), drift, 38) * breathe / 330 + .35 * bp(rng.standard_normal(n), 2 * drift, 30) * breathe / 330
    brown = lfilter([1], [1, -.995], rng.standard_normal(n)); brown = sosfilt(butter(1, 400, fs=sr, output='sos'), brown)
    pink = sosfilt(butter(3, [800, 6000], btype='band', fs=sr, output='sos'), rng.standard_normal(n))
    x = x / np.abs(x).max() + 3.2 * brown / np.abs(brown).max() * .25 + .5 * pink / np.abs(pink).max() * .1
    air.append(x)
swell = np.clip(t / 2.5, 0, 1) ** 2 * (.45 + .55 * np.clip((t - (L - 4.5)) / 4, 0, 1)) * np.clip((L - t) / .35, 0, 1)
air = np.array(air) * swell; air /= np.abs(air).max()
dest = a.score.parent / 'cabin-air.f32'; air.astype('<f4').reshape(-1).tofile(dest)
rows = [r for r in rows if not (r[:1] in (['smp'], ['bell']) and r[1:2] == ['992'])]
at = next(i for i, r in enumerate(rows) if r[:1] == ['frames']) + 1
rows[at:at] = [['smp', '992', str(dest)]]
rows.append(['bell', '992', repr(T0), repr(L), repr(a.swell * .35), '0', '0.2'])
a.score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
print(f'air-rush: air pads {a.air_db:+g} dB, cabin air from {T0}s into {a.land:g}s (level {a.swell:g})')
