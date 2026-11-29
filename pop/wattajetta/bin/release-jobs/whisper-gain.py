"""The whispered lines (cues 55 and 56, 0:17-0:25) deeper in the mix: --db quieter in the score,
on top of release-whisper.py's own -3 dB.

  whisper-gain.py <liner.score.txt> [--db -4] [--cues 55 56]
"""
import argparse
from pathlib import Path
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--db', type=float, default=-4); p.add_argument('--cues', nargs='+', default=['55', '56'])
a = p.parse_args()
rows = [r.split() for r in a.score.read_text().splitlines()]
n = 0
for r in rows:
    if r[:1] == ['sung'] and r[1] in a.cues:
        r[4] = repr(float(r[4]) * 10 ** (a.db / 20)); n += 1
a.score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
print(f'whisper-gain: cues {" ".join(a.cues)} {a.db:+g} dB ({n} events)')
