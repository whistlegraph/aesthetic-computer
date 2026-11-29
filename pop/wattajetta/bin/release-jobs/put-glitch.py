"""Chop and screw the first two "put"s (cues 49 at 0:04, 50 at 0:08): each line's first syllable is
chopped into stutters, and a screwed copy of the "put" (slowed, lowered) sings under the word. The chops
come from a high-passed copy of the syllable (no low thump), 32nd notes at 112 bpm, quiet to loud.
Behind cue 50, a deep lyrical tenor line (freesound 388055, Hockinfinger, CC0), an octave down with
its formants kept. Score events only; the C engine renders it. Sample ids: chops 997/996, screws
989/988, tenor 994.

  put-glitch.py <liner.score.txt> [--cues 49 50] [--trumpet-cue 50] [--repeats 4] [--len .0] [--screw .82] [--sax .3] [--sax-pitch -12] [--sax-len 6]
"""
import argparse, subprocess
from pathlib import Path
import numpy as np
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--cues', nargs='+', default=['49', '50']); p.add_argument('--trumpet-cue', default='50'); p.add_argument('--repeats', type=int, default=4)
p.add_argument('--len', type=float, default=0.0, help='hold of each stutter (sung adds 0.12 s with a 0.1 s fade)')
p.add_argument('--sax', type=float, default=.3)
p.add_argument('--sax-pitch', type=float, default=-12)
p.add_argument('--sax-len', type=float, default=6)
p.add_argument('--screw', type=float, default=.82, help='speed of the screwed "puuut" (lower is slower and deeper)')
a = p.parse_args()
lane = Path(__file__).resolve().parents[2]
rows = [r.split() for r in a.score.read_text().splitlines()]
from scipy.signal import resample_poly
step = 60 / 112 / 8
smp = {r[1]: r[2] for r in rows if r[:1] == ['smp']}
rows = [r for r in rows if not (r[:1] in (['smp'], ['sung'], ['bell']) and r[1:2] and r[1] in ('994', '988', '989', '996', '997'))]
extra = []
for n, cue in enumerate(a.cues):
    line = next(r for r in rows if r[:2] == ['sung', cue])
    t0 = float(line[2])
    # chopped: the line's first syllable struck --repeats times, quiet to loud, into the word
    from scipy.signal import butter, sosfilt
    hp = butter(4, 180, btype='high', fs=48000, output='sos')
    syl = sosfilt(hp, np.fromfile(smp[cue], '<f4')[:round(.16 * 48000)].astype(np.float64))
    syl *= np.minimum(1, (len(syl) - np.arange(len(syl))) / (.03 * 48000))
    cid = str(997 - n); cdest = a.score.parent / f'put-chop-{cue}.f32'
    syl.astype('<f4').tofile(cdest); extra.append(['smp', cid, str(cdest)])
    for k in range(a.repeats, 0, -1):
        rows.append(['sung', cid, repr(t0 - k * step), repr(a.len), repr(float(line[4]) * (.45 + .55 * (1 - k / a.repeats))), repr(-.5 if k % 2 else .5), '0.002', line[7], '0'])
    # screwed: the "put" (first 0.32 s of the take) slowed and lowered, a long "puuut" under the word
    take = np.fromfile(smp[cue], '<f4')[:round(.32 * 48000)]
    up, down = 100, round(100 * a.screw)
    slow = sosfilt(hp, resample_poly(take.astype(np.float64), up, down))
    slow *= np.minimum(1, (len(slow) - np.arange(len(slow))) / (.06 * 48000))
    sid = str(989 - n); dest = a.score.parent / f'put-screwed-{cue}.f32'
    slow.astype('<f4').tofile(dest); extra.append(['smp', sid, str(dest)])
    rows.append(['sung', sid, repr(t0), repr(len(slow) / 48000 - .12), repr(float(line[4]) * .7), '0', '0.005', line[7], '0.1'])
t0 = float(next(r for r in rows if r[:2] == ['sung', a.trumpet_cue])[2])
# the horn: a lyrical tenor line behind the line (freesound 388055, Hockinfinger, CC0 - its opening run,
# B4 G4 A4 E4 G4 F#4 E4 G4 C#4 D4: D major, the intro's A mixolydian), an octave down with the
# formants kept (rubberband), so it is deep and still a person playing
import tempfile
with tempfile.TemporaryDirectory() as d:
    d = Path(d)
    subprocess.run(['ffmpeg', '-v', 'error', '-i', lane / 'assets/sax/388055.mp3', '-t', str(a.sax_len), '-ac', '2', '-ar', '48000', d / 'in.wav'], check=True)
    subprocess.run(['rubberband-r3', '-q', '-p', str(a.sax_pitch), '-F', d / 'in.wav', d / 'out.wav'], check=True)
    pcm = np.frombuffer(subprocess.check_output(['ffmpeg', '-v', 'error', '-i', d / 'out.wav', '-f', 'f32le', '-']), '<f4').reshape(-1, 2).astype(np.float64)
tt = np.arange(len(pcm)) / 48000
pcm *= (np.minimum(1, tt / .25) * np.minimum(1, (tt[-1] - tt) / .8))[:, None]
pcm = pcm / np.abs(pcm).max()
dest = a.score.parent / 'sax-line.f32'
np.concatenate([pcm[:, 0], pcm[:, 1]]).astype('<f4').tofile(dest)
at = next(i for i, r in enumerate(rows) if r[:1] == ['frames']) + 1
rows[at:at] = [['smp', '994', str(dest)]] + extra
rows.append(['bell', '994', repr(t0 - .25), repr(len(pcm) / 48000), repr(a.sax), '0.15', '0.35'])   # behind the line, a little to the right, in the room
a.score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
print(f'put-glitch: cues {" ".join(a.cues)} chopped ({a.repeats} stutters) and screwed ({a.screw:g}x), tenor line behind {a.trumpet_cue}')
