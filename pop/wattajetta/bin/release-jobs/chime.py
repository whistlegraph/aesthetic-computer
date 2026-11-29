"""Open the record in a room: one low "boooop" outside the radio, at 0:00, that glides up into the
radio's register and colour and is gone by 0:16.

The radio (the `open mix` keys) is something playing in a space; this tone is the space. A low E3
(the intro's key) with a little of its octave and twelfth, 40 ms in, held, then a long fall, with a
room baked in (a 1.8 s tail of decaying, darkened, decorrelated noise convolved onto it). Written as
a planar-stereo float sample beside the score and played with an `outside` event, which the C engine
adds after the radio and before the tape.

  chime.py <liner.score.txt> [--note 40] [--to 57] [--at 0] [--gain .3]
"""
import argparse
from pathlib import Path
import numpy as np
from scipy.signal import fftconvolve, butter, sosfilt
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--note', type=float, default=40)
p.add_argument('--to', type=float, default=57, help='where the glide lands (A3: the intro\'s middle)')
p.add_argument('--at', type=float, default=0)
p.add_argument('--shift', type=float, default=0, help='hold the low tone this much longer first (a lead-in before the song)'); p.add_argument('--gain', type=float, default=.3)
a = p.parse_args()
sr = 48000; S = a.shift; L = 16.2 + S; t = np.arange(int(L * sr)) / sr
ss = lambda u: np.clip(u, 0, 1) ** 3 * (np.clip(u, 0, 1) * (6 * np.clip(u, 0, 1) - 15) + 10)
f0, f1 = 440 * 2 ** ((a.note - 69) / 12), 440 * 2 ** ((a.to - 69) / 12)
f = f0 * (f1 / f0) ** ss((t - 2.5 - S) / 5.5)                  # held, then up into the radio's register by 0:08
radio = ss((t - 2.5 - S) / 7.5)                                # and its colour: thinner, brighter overtones
ph = 2 * np.pi * np.cumsum(f) / sr
tone = (1 - .65 * radio) * np.sin(ph) + (.25 + .35 * radio) * np.sin(2 * ph) + (.07 + .3 * radio) * np.sin(3 * ph) \
    + .2 * radio * np.sin(4 * ph) + .12 * radio * np.sin(5 * ph)
env = np.minimum(1, t / .04) * (1 - ss((t - 12 - S) / 4))     # dissipates 0:12 -> 0:16
dry = tone * env
rng = np.random.default_rng(52); n = int(1.8 * sr); ti = np.arange(n) / sr
lp = butter(2, 2500, fs=sr, output='sos')
room = [sosfilt(lp, rng.standard_normal(n)) * np.exp(-ti / .45) for _ in range(2)]
wet = [np.pad(fftconvolve(dry, ir), (0, 1))[:len(t) + n] for ir in room]
out = np.stack([np.r_[dry, np.zeros(n)] + .02 * w for w in wet])
out *= np.minimum(1, (out.shape[1] / sr - np.arange(out.shape[1]) / sr) / .4)
out /= np.abs(out).max()
dest = a.score.parent / f'room-boop-{int(a.note)}.f32'
out.astype(np.float32).reshape(-1).tofile(dest)          # planar: left then right
rows = [r.split() for r in a.score.read_text().splitlines()]
rows = [r for r in rows if not (r[:1] in (['smp'], ['outside']) and r[1] == '990')]
at = next(i for i, r in enumerate(rows) if r[:1] == ['frames']) + 1
rows[at:at] = [['smp', '990', str(dest)]]
rows.append(['outside', '990', repr(a.at), repr(out.shape[1] / sr), repr(a.gain), '0'])
a.score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
print(f'chime: room tone at {a.at:g}s, midi {a.note:g} → {a.to:g}, gone by 0:16, outside the radio')
