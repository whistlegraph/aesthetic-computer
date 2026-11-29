"""Bars 1-4 of the intro, staccato: held pads become eighth-note pluck stabs, the bass
loses its soft attack and plays short eighths, the bells are cut short.

Edits a liner.score.txt in place (score time, before the --accel warp). Voices and drums
are left alone; bar 5 comes back legato.

  staccato-intro.py <liner.score.txt> [--until 8.5714] [--pluck-gain 0.3] [--pluck-decay 0.06]
                    [--bass-len 0.1] [--bell-len 0.22] [--bowl-len 1.2]
"""
import argparse
from pathlib import Path

p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path)
p.add_argument('--until', type=float, default=4 * 4 * 60 / 112)   # four bars at 112 bpm
p.add_argument('--pluck-gain', type=float, default=0.3)
p.add_argument('--pluck-decay', type=float, default=0.06)
p.add_argument('--bass-len', type=float, default=0.1)
p.add_argument('--bell-len', type=float, default=0.22)
p.add_argument('--bowl-len', type=float, default=1.2)
a = p.parse_args()

eighth = 60 / 112 / 2
rows = [r.split() for r in a.score.read_text().splitlines()]
smp = {r[1]: r[2] for r in rows if r[:1] == ['smp']}
out = []
for r in rows:
    k = r[0] if r else ''
    if k == 'pad' and float(r[1]) < a.until:
        t, dur, midi, g, pan = (float(x) for x in r[1:6])
        start = round(t / eighth) * eighth           # stabs on the grid; the strum offset goes
        s = start
        while s < min(t + dur, a.until) - 1e-9:
            out.append(['pluck', repr(s + (t - start)), r[3], repr(g / 0.0877 * a.pluck_gain), r[5], repr(a.pluck_decay)])
            s += eighth
        continue
    if k == 'bass' and float(r[1]) < a.until:
        t, dur = float(r[1]), float(r[2])
        s = t
        while s < min(t + dur, a.until) - 1e-9:
            out.append(['bass', repr(s), repr(a.bass_len), r[3], r[4], '0'])
            s += eighth
        continue
    if k == 'bell' and float(r[2]) < a.until and int(r[1]) < 990:   # 990+: samples added on purpose (chime, trumpet)
        long_one = 'bowl' in smp.get(r[1], '')
        r = r[:3] + [repr(min(float(r[3]), a.bowl_len if long_one else a.bell_len))] + r[4:]
    out.append(r)
a.score.write_text('\n'.join(' '.join(r) for r in out) + '\n')
print('staccato intro:', sum(1 for r in out if r[:1] == ['pluck'] and float(r[1]) < a.until), 'stabs,',
      sum(1 for r in out if r[:1] == ['bass'] and float(r[1]) < a.until), 'bass eighths')
