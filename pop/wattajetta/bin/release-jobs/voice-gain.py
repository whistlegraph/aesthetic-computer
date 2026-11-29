"""Bring the voice in under the closed intro: each sung event starting before --until is
turned down, --db at 0:00 easing linearly (in dB) to 0 at --until.

  voice-gain.py <liner.score.txt> [--db -5] [--until 25.4] [--wet 0] [--fade-in 0]
"""
import argparse
from pathlib import Path
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--db', type=float, default=-5); p.add_argument('--until', type=float, default=25.4)
p.add_argument('--wet', type=float, default=0, help='this much more room send on the same lines')
p.add_argument('--fade-in', type=float, default=0, help='the first line (the one at 0:00) fades in over this many seconds')
a = p.parse_args()
rows = [r.split() for r in a.score.read_text().splitlines()]
n = 0
for r in rows:
    if r[:1] == ['sung'] and float(r[2]) < a.until:
        r[4] = repr(float(r[4]) * 10 ** (a.db * (1 - float(r[2]) / a.until) / 20)); n += 1
        if a.wet and len(r) > 7: r[7] = repr(min(1, max(0, float(r[7]) + a.wet)))
for r in rows:
    if a.fade_in and r[:1] == ['sung'] and float(r[2]) == 0 and r[1] == '48':
        r[6] = repr(a.fade_in)          # sung's attack: a linear rise from silence
a.score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
print(f'voice-gain: {n} sung events, {a.db:+g} dB at 0:00 → 0 at {a.until:g}s')
