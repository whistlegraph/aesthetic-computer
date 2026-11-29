"""Scale every `bell` event's amplitude in a score by a number of dB (voices untouched).

  bells-gain.py <liner.score.txt> <dB>
"""
import sys
from pathlib import Path
score, db = Path(sys.argv[1]), float(sys.argv[2])
rows = [r.split() for r in score.read_text().splitlines()]
n = 0
for r in rows:
    if r[:1] == ['bell']:
        r[4] = repr(float(r[4]) * 10 ** (db / 20)); n += 1
score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
print(f'bells-gain: {n} bells {db:+g} dB')
