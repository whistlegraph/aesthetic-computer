"""A light dance pulse in the early bars: a ticky click on every beat from 0:00 to --until (the first roll):
a short high tick and a soft low one, no kick, so it keeps time without filling the low end the drop needs.

  four-floor.py <liner.score.txt> [--until 17.95] [--gain .3]
"""
import argparse
from pathlib import Path
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--until', type=float, default=17.95); p.add_argument('--gain', type=float, default=.3)
a = p.parse_args(); beat = 60 / 112
rows = [r.split() for r in a.score.read_text().splitlines()]
n, t = 0, 0.0
while t < a.until - 1e-6:
    acc = 1.0 if round(t / beat) % 2 == 0 else .8
    rows.append(['tick', repr(t), '2600', repr(a.gain * acc), '0.1'])
    rows.append(['tick', repr(t + .002), '160', repr(a.gain * .6 * acc), '0']); n += 1
    t += beat
a.score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
print(f'four-floor: {n} ticky clicks, every beat to {a.until:g}s')
