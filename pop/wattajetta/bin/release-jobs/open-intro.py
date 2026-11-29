"""The intro starts closed and opens part by part into the drop.

One table of `open` keyframes, in release seconds (0:00-0:35 of the release is rock15
time to within a few ms), used two ways:
  - written into a score as `open <bus> <t> <closed>` lines for c/wattajetta-cutie.c
    (covers the release up to the 0:25.5 splice: subtle-intro, rock15, whisper);
  - read by open-tail.py for 0:25.5-0:35.3, which is old audio with no score.

The voice and bells open first, then the pads and synths, then the drums; bass and
kick stay shut until the held "noooothing" (0:32.95 -> 0:35.3, across the drop at
0:33.93) and open with it. 0:18 and 0:26 are the two rolls.

  open-intro.py <liner.score.txt>            add (or replace) the keyframes
  open-intro.py <liner.score.txt> --remove   take them out again
"""
import sys
from pathlib import Path

ROLL1, ROLL2, NO, THING = 18.2, 26.25, 32.95, 35.3
KEYS = {
    'bells': [(0, 0)],          # the voice rides this bus: left open so the words come through the radio
    'music': [(0, 1), (ROLL1, .8), (ROLL2, .5), (NO, .3), (THING, 0)],
    'rev':   [(0, 1), (ROLL1, .8), (ROLL2, .5), (NO, .3), (THING, 0)],
    'drums': [(0, 1), (ROLL1, .9), (ROLL2, .65), (NO, .4), (THING, 0)],
    'bass':  [(0, 1), (ROLL2, .9), (NO, .7), (THING, 0)],
    'kick':  [(0, .9), (ROLL2, .8), (NO, .6), (THING, 0)],
    # the whole record through the radio, voice and all
    'mix':   [(0, .7), (ROLL1, .6), (ROLL2, .45), (NO, .3), (THING, 0)],
}

if __name__ == '__main__':
    score = Path(sys.argv[1])
    rows = [r for r in score.read_text().splitlines() if not r.startswith('open ')]
    if '--remove' not in sys.argv:
        at = next(i for i, r in enumerate(rows) if r.startswith('frames ')) + 1
        rows[at:at] = [f'open {bus} {t} {c}' for bus, keys in KEYS.items() for t, c in keys]
    score.write_text('\n'.join(rows) + '\n')
    print('open-intro:', 'removed' if '--remove' in sys.argv else f'{sum(len(k) for k in KEYS.values())} keyframes', '→', score.name)
