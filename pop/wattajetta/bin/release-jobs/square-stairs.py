"""Synth squares and triangles in the arpeggio staircase before the drop (1:19-1:22 in the song)
and the marimba bops after it (1:22-1:26).

The staircase is the 24-note pluck run that climbs E4 -> G#6 (gains .50, .52 ... .96): every other
step becomes a square wave (the pluck goes), and the steps between keep their pluck with a triangle
under it. The bops after it (the plucks in the next --bops seconds of score time): every third becomes
a square, the rest get a light triangle. Same pitch, pan and timing; the C engine's `square` and
`tri` voices.

  square-stairs.py <score> [--gain 1] [--bops 4.6]
"""
import argparse
from pathlib import Path
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--gain', type=float, default=1); p.add_argument('--bops', type=float, default=4.6)
a = p.parse_args()
rows = [r.split() for r in a.score.read_text().splitlines() if r.strip()]
garp = float(next(r[2] for r in rows if r[:2] == ['cfg', 'gain.arp']))
plucks = sorted((float(r[1]), i) for i, r in enumerate(rows) if r[0] == 'pluck')
start = next(k for k, (t, i) in enumerate(plucks) if rows[i][2] == '64' and abs(float(rows[i][3]) - .5) < 1e-6)
run = [i for _, i in plucks[start:start + 24]]
assert abs(float(rows[run[-1]][3]) - .96) < 1e-6, 'the staircase is not where it was'
end = float(rows[run[-1]][1])
bops = [i for t, i in plucks[start + 24:] if end < t <= end + a.bops]
drop, add, sq, tr = set(), [], 0, 0
lvl = lambda r: float(r[3]) * garp * a.gain                     # the pluck's own level
for k, i in enumerate(run):
    r = rows[i]
    if k % 2 == 0: add.append(['square', r[1], '0.1', r[2], repr(lvl(r) * .3), r[4]]); drop.add(i); sq += 1
    else: add.append(['tri', r[1], '0.16', r[2], repr(lvl(r) * .7), r[4]]); tr += 1
for k, i in enumerate(bops):
    r = rows[i]
    if k % 3 == 0: add.append(['square', r[1], '0.09', r[2], repr(lvl(r) * .33), r[4]]); drop.add(i); sq += 1
    else: add.append(['tri', r[1], '0.14', r[2], repr(lvl(r) * .45), r[4]]); tr += 1
rows = [r for i, r in enumerate(rows) if i not in drop] + add
a.score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
print(f'square-stairs: {sq} plucks became squares, {tr} triangles added (staircase 24, bops {len(bops)})')
