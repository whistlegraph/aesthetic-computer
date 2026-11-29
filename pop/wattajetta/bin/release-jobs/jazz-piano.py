"""Grand piano jazz comping on the AC grand (Menu Band's ` 1, AC OS's `piano`: the Salamander Grand
Piano anchors in fedac/native/samples/piano, CC0, played the way MenuBandACPianoVoice.swift and
audio.c play them - nearest anchor every three semitones, linear-interpolated step, a damper on
release).

  --where intro    the first four bars of a rock15-based score (0:00-0:08.6): E9sus then Amaj9,
                   rootless voicings, a Charleston on the song's straight grid (on 1, on the and of 2): the downbeats inside the radio,
                   the and-of-2 stabs outside it, clean in the room;
  Both get a right hand that doodles: sixteenth-note lines on the straight grid between the chords.
  --where outro    the last bars of the orchestra score: Em9, Cmaj9, E9sus comped, a little blues
                   pickup (G G# B), and a rolled E6/9 to finish.
Notes are written as samples beside the score and played with `sung` events (ids 600-799).

  jazz-piano.py <score> --where intro|outro [--gain .04] [--seed 7]
"""
import argparse
from pathlib import Path
import numpy as np
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--where', choices=['intro', 'outro'], required=True)
p.add_argument('--gain', type=float, default=.1); p.add_argument('--room', action='store_true', help='the intro\'s and-of-2 stabs outside the radio (tried 11-25, not kept)'); p.add_argument('--room-doodles', action='store_true', help='every fourth doodle note outside the radio (the opening)'); p.add_argument('--seed', type=int, default=7)
a = p.parse_args(); sr = 48000; rng = np.random.default_rng(a.seed)
BANK = Path(__file__).resolve().parents[4] / 'fedac/native/samples/piano'
beat = 60 / 112; bar = 4 * beat

def grand(midi, dur):
    anchor = min(96, max(21, 21 + 3 * round((midi - 21) / 3)))
    raw = np.fromfile(BANK / f'{anchor}.raw', '<f4').astype(np.float64)
    rate = 2 ** ((midi - anchor) / 12)
    n = min(int((len(raw) - 2) / rate), int((dur + .6) * sr))
    x = np.arange(n) * rate; j = x.astype(int); y = raw[j] * (1 - (x - j)) + raw[j + 1] * (x - j)
    t = np.arange(n) / sr
    y *= np.where(t < dur, 1, np.exp(-(t - dur) / .18))                 # the damper
    k = min(n, int(.03 * sr)); y[-k:] *= np.linspace(1, 0, k)
    return y / (np.abs(y).max() + 1e-9)

rows = [r.split() for r in a.score.read_text().splitlines() if r.strip()]
rows = [r for r in rows if not (r[:1] in (['smp'], ['sung']) and r[1:2] and r[1].isdigit() and 600 <= int(r[1]) <= 799)]
made, ids, ev = {}, iter(range(600, 800)), []
def note(t, midi, dur, vel, pan=0., outside=False):
    key = (midi, round(dur, 2))
    if key not in made:
        sid = next(ids); dest = a.score.parent / f'jazz-grand-{midi}-{int(dur * 1000)}.f32'
        grand(midi, dur).astype('<f4').tofile(dest); made[key] = (str(sid), dest)
    sid = made[key][0]
    tt, gg = repr(max(0, t)), a.gain * vel * (1 + .1 * rng.standard_normal())
    if outside:   # past the radio, in the room: the outside bus (mono sample), at the bells bus's level (gain.bells 1.7)
        ev.append(['outside', sid, tt, repr(dur + .12), repr(gg * 1.7), repr(pan), '1'])
    else:
        ev.append(['sung', sid, tt, repr(dur), repr(gg), repr(pan), '0.004', '0.15', '0.05'])
def comp(t0, voicing, bars=1, push=False, room=False):
    for b in range(bars):
        t = t0 + b * bar
        for m in voicing: note(t, m, .9 * beat, 1.0, (m - 64) / 30)                         # on 1
        for m in voicing: note(t + beat * 1.5, m, .5 * beat, .8, (m - 64) / 30, room)   # the and of 2, straight like the song
    if push:
        for m in voicing: note(t0 + bars * bar - beat / 2, m, .4 * beat, .7, (m - 64) / 30)   # the and of 4

def doodle(t0, notes, vel=.6, step=None):
    """A right-hand line on the straight sixteenth grid: one note per sixteenth (None rests),
    accents on the beat, each note held to the next."""
    step = step or beat / 4
    for k, m in enumerate(notes):
        if m is None: continue
        acc = 1.15 if k % 4 == 0 else .9 if k % 2 == 0 else .8
        note(t0 + k * step, m, step * 1.1, vel * acc, (m - 66) / 24, a.where == 'intro' and a.room_doodles and k % 4 == 1)

if a.where == 'intro':
    comp(0, [50, 54, 57, 59], 2, room=a.room)            # E9sus: D3 F#3 A3 B3 - the and-of-2 stabs outside the radio
    comp(2 * bar, [61, 64, 68, 71], 2, room=a.room)      # Amaj9: C#4 E4 G#4 B4
    # the doodles, after each chord's and-of-2 (beats 3-4): E mixolydian up and back with a chromatic
    # passing note, then an Amaj9 arpeggio that turns at the top
    doodle(2 * beat, [71, 73, 74, 76, 78, 76, 75, 74])                           # B C# D E F# E D# D
    doodle(bar + 2 * beat, [76, 74, 73, 71, 69, 71, 72, 73])                     # E D C# B A B C C#
    doodle(2 * bar + 2 * beat, [73, 76, 80, 83, 85, 83, 80, 78])                 # C# E G# B C# B G# F#
    doodle(3 * bar + 2 * beat, [76, 75, 73, 71, 68, 69, 70, 71])                 # E D# C# B G# A A# B
else:
    frames = int(next(r[1] for r in rows if r[:1] == ['frames'])) / sr
    pads = sorted(float(r[1]) for r in rows if r[:1] == ['pad'])
    end = pads[-1]                                                     # the last chord (E major)
    t = end - 6 * bar
    comp(t, [55, 59, 62, 66], 2, push=True)          # Em9: G3 B3 D4 F#4
    comp(t + 2 * bar, [52, 55, 59, 62], 2)           # Cmaj9: E3 G3 B3 D4
    comp(t + 4 * bar, [54, 57, 59, 64], 1)           # E9sus: F#3 A3 B3 E4
    # the doodles: E minor blues (with the b5, A#) over Em9, landing on chord tones as it moves
    doodle(t + 2 * beat, [76, 79, 81, 82, 83, None, 81, 79])                         # E G A A# B - A G
    doodle(t + bar, [78, 76, 74, 71, 74, 76, 79, 81, 83, 86, 83, 79, 78, 76, None, 74])
    doodle(t + 2 * bar + 2 * beat, [79, 83, 86, 88, 86, 83, 81, 79])                # Cmaj9: G B D E D B A G
    doodle(t + 3 * bar, [76, 79, 83, 84, 83, 79, 76, 74, 72, 71, None, 72, 74, 76, 79, 83])
    doodle(t + 4 * bar + 2 * beat, [78, 81, 83, 85, 83, 81, 78, 76])                # E9sus: F# A B C# B A F# E
    for k, m in enumerate([79, 80, 83]):             # the blues pickup: G5 G#5 B5, straight sixteenths
        note(t + 5 * bar + beat * (3.25 + k / 4), m, beat / 4, .7, .3)
    for k, m in enumerate([56, 61, 66, 71, 76]):     # E6/9, rolled: G#3 C#4 F#4 B4 E5
        note(end + .045 * k, m, 3.2, 1.0 if k < 4 else .8, (m - 64) / 30)
at = next(i for i, r in enumerate(rows) if r[:1] == ['frames']) + 1
rows[at:at] = [['smp', s, str(d)] for s, d in made.values()]
rows += ev
a.score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
print(f'jazz-piano: {a.where}, {len(ev)} notes on {len(made)} grand samples')
