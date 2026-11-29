"""A drummer at the rock kit: louder, and played like gundrumbasic's ending
(pop/gundrum/bin/gundrum-and-bass-2.mjs, "the drummer", @jeffrey 2026-11-23).

Every `sung` hit on a rock-* sample in the score:
  · level: --db louder overall;
  · velocity: hats strong on the beat (~25 % softer off it), kick leans on 1 and 3, snare on 2 and 4,
    every hit ±12 %, and a swell over each four bars (±10 %);
  · time: kick 2 ms ahead, snare 5 ms behind, hats ±6 ms, cymbals 8 ms late, toms rush their fills,
    and a slow drift of ±6 ms bar to bar;
  · mistakes, seeded: about 1 snare in 18 flammed, 1 hat in 30 caught twice.
Score time is the unwarped 112 bpm grid.

  kit-player.py <score> [--db 4] [--seed 2025] [--outside]
"""
import argparse, math
from pathlib import Path
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--db', type=float, default=4); p.add_argument('--seed', type=int, default=2025)
p.add_argument('--fib', type=float, default=0, help='pitch the kit around: every hit up to ±2 semitones, and in three bars near the end (one, a gap, two, then a natural last bar) the hits step through the Fibonacci numbers (mod 12, up and down) - alien, not a person')
p.add_argument('--drop', type=float, default=0, help='the kit drops out for its last DROP bars')
p.add_argument('--outside', action='store_true', help='play the kit on the outside path: past the radio and the ducking, straight into the record')
a = p.parse_args()

z = a.seed
def r():
    global z
    z = (z * 1664525 + 1013904223) % 2 ** 32
    return z / 2 ** 32
g = lambda: (r() + r() + r() - 1.5) * 1.15
drift, d = [], 0.0
for _ in range(400): d = .7 * d + .3 * 6 * (2 * r() - 1) * 1.6; drift.append(d)

beat_s = 60 / 112; step_s = beat_s / 4; bar_s = 4 * beat_s
rows = [l.split() for l in a.score.read_text().splitlines() if l.strip()]
smp = {x[1]: Path(x[2]).stem for x in rows if x[0] == 'smp'}
gain = 10 ** (a.db / 20)
add, n = [], 0
for x in rows:
    if x[0] != 'sung' or not smp.get(x[1], '').startswith('rock-'): continue
    name, t = smp[x[1]], float(x[2])
    step = round(t / step_s); in_beat = step % 4; beat = (step // 4) % 4; bar = step // 16
    breath = 1 + .1 * math.sin(2 * math.pi * (step / 64) - math.pi / 2)
    v = breath * (1 + .12 * g()); late = drift[bar % 400]
    if name.startswith('rock-hat'):
        v *= 1.05 if in_beat == 0 else .78 if in_beat == 2 else .7; late += 6 * g()
        if r() < 1 / 30: add.append(x[:2] + [repr(t + (late + 28 + 10 * r()) / 1000), x[3], repr(float(x[4]) * gain * v * .5)] + x[5:])
    elif name.startswith('rock-kick'): v *= 1.06 if beat in (0, 2) else .9; late += -2 + 3 * g()
    elif name.startswith('rock-snare'):
        v *= 1.06 if beat in (1, 3) else .92; late += 5 + 4 * g()
        if r() < 1 / 18: add.append(x[:2] + [repr(t + (late - 20 - 10 * r()) / 1000), x[3], repr(float(x[4]) * gain * v * .33)] + x[5:])
    elif name.startswith('rock-tom'): j = (step % 16) - 8; late += -1.5 * j + 3 * g(); v *= 1 + .02 * j
    elif name.startswith(('rock-crash', 'rock-ride')): late += 8 + 4 * g() + (15 if name.startswith('rock-crash') and r() < .25 else 0)
    x[2] = repr(max(0, t + late / 1000)); x[4] = repr(float(x[4]) * gain * max(.05, min(1.25, v))); n += 1
rows += add
if a.drop:   # out for the last bars: the power synths take them
    kt = [float(x[2]) for x in rows if x[0] == 'sung' and smp.get(x[1], '').startswith('rock-')]
    cut = max(kt) - a.drop * bar_s + 1e-6; before = len(rows)
    rows = [x for x in rows if not (x[0] == 'sung' and smp.get(x[1], '').startswith('rock-') and float(x[2]) > cut)]
    print(f'kit-player: last {a.drop:g} bars dropped ({before - len(rows)} hits)')
if a.fib:
    import numpy as np
    from scipy.signal import resample_poly
    hits = sorted(((float(x[2]), x) for x in rows if x[0] == 'sung' and smp.get(x[1], '').startswith('rock-')), key=lambda h: h[0])
    FIB_BARS = {5, 2, 1}          # dips in for a bar, out, in for two, and the last bar lands natural
    end = hits[-1][0]; fibs = [1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377, 610, 987]
    paths = {x[1]: x[2] for x in rows if x[0] == 'smp'}; made = {}; ids = iter(range(800, 900)); k = 0; shifted = 0
    newsmp = []
    for t, x in hits:
        back = int((end - t) // bar_s)                              # bars from the end: 0 is the last
        if back in FIB_BARS:
            semis = (fibs[k % len(fibs)] % 12) * (1 if k % 2 else -1); k += 1
        else:
            semis = int(round(1.4 * g()))                          # pitched around a little, ±2
            semis = max(-2, min(2, semis))
        if not semis: continue
        key = (x[1], semis)
        if key not in made:
            src = np.fromfile(paths[x[1]], '<f4').astype(np.float64)
            ratio = 2 ** (semis / 12); up, down = 1000, round(1000 * ratio)   # faster = higher
            dest = a.score.parent / f'{smp[x[1]]}{semis:+d}.f32'
            resample_poly(src, up, down).astype('<f4').tofile(dest)
            sid = str(next(ids)); made[key] = sid; newsmp.append(['smp', sid, str(dest)]); smp[sid] = smp[x[1]]
        x[1] = made[key]; shifted += 1
    rows[1:1] = newsmp
    print(f'kit-player: {shifted} hits pitched, {k} of them on the Fibonacci numbers (bars {sorted(FIB_BARS, reverse=True)} from the end)')
if a.outside:  # sung: bells bus × gain.bells (1.7), ducked; outside: straight in
    gb = float(next((x[2] for x in rows if x[:2] == ['cfg', 'gain.bells']), 1))
    for x in rows:
        if x[0] == 'sung' and smp.get(x[1], '').startswith('rock-'):
            x[:] = ['outside', x[1], x[2], repr(float(x[3]) + .12), repr(float(x[4]) * gb), x[5], '1']   # mono kit samples
a.score.write_text('\n'.join(' '.join(x) for x in rows) + '\n')
print(f'kit-player: {n} hits {a.db:+g} dB, humanized, {len(add)} flams/doubles')
