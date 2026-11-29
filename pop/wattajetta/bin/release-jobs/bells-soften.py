"""Softer, fewer bells in the intro: before --until every glass bell is played on the
stone handbell of the same note (warmer, less searing), and between --thin-from and
--thin-to every other bell is left out.

  bells-soften.py <liner.score.txt> [--until 25.4] [--thin-from 8.57] [--thin-to 18.2]
"""
import argparse
from pathlib import Path
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path)
p.add_argument('--until', type=float, default=25.4)
p.add_argument('--thin-from', type=float, default=8.57)
p.add_argument('--thin-to', type=float, default=18.2)
a = p.parse_args()
rows = [r.split() for r in a.score.read_text().splitlines()]
smp = {r[1]: r[2] for r in rows if r[:1] == ['smp']}
stone, add = {}, []
for i, path in smp.items():
    if '-glass-glass-' in path:
        alt = Path(path).parents[0].parent.parent / '.cutie-bell-cache' / Path(path).name.replace('-glass-glass-', '-stone-handbell-')
        if alt.exists():
            stone[i] = str(900 + int(i)); add.append(['smp', stone[i], str(alt)])
out, n, swapped, dropped = [], 0, 0, 0
for r in rows:
    if r[:1] == ['bell'] and float(r[2]) < a.until:
        if a.thin_from <= float(r[2]) < a.thin_to:
            n += 1
            if n % 2 == 0: dropped += 1; continue
        if r[1] in stone: r = [r[0], stone[r[1]]] + r[2:]; swapped += 1
    out.append(r)
at = next(i for i, r in enumerate(out) if r[:1] == ['frames']) + 1
out[at:at] = add
a.score.write_text('\n'.join(' '.join(r) for r in out) + '\n')
print(f'bells-soften: {swapped} glass → stone handbell, {dropped} left out')
