"""The whispered lines (cues 55 and 56, 0:17-0:25) as a small choir instead of one sharp whisper.

Each take is darkened (a gentle low-pass at --dark Hz and the sibilance band 5-9 kHz taken down
6 dB: the "nails on a chalkboard" edge) and written beside the score; the line then sings on that
take, and three more voices of it join, a few cents apart (+8, -8, -15), 12-33 ms behind, spread
left, right and centre, each --voices under the lead. Score events only; the C engine renders it.
Sample ids 970-979.

  whisper-choir.py <liner.score.txt> [--cues 55 56] [--dark 4200] [--voices .45]
"""
import argparse
from pathlib import Path
import numpy as np
from scipy.signal import butter, sosfilt, resample_poly
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('score', type=Path); p.add_argument('--cues', nargs='+', default=['55', '56'])
p.add_argument('--dark', type=float, default=4200); p.add_argument('--fade-out', nargs=2, type=float, default=[23.9, 25.25], help='the last line fades out between these score times, before the 0:25.3 splice'); p.add_argument('--voices', type=float, default=.45)
a = p.parse_args(); sr = 48000
rows = [r.split() for r in a.score.read_text().splitlines()]
smp = {r[1]: r[2] for r in rows if r[:1] == ['smp']}
rows = [r for r in rows if not (r[:1] in (['smp'], ['sung']) and r[1:2] and r[1].startswith('97') and len(r[1]) == 3)]
lp = butter(2, a.dark, fs=sr, output='sos')
band = butter(2, [5000, 9000], btype='band', fs=sr, output='sos')
extra, add, sid = [], [], 970
for cue in a.cues:
    x = np.fromfile(smp[cue], '<f4').astype(np.float64)
    y = sosfilt(lp, x); y = y - (1 - 10 ** (-6 / 20)) * sosfilt(band, y)
    y *= np.sqrt(np.mean(x ** 2) / max(np.mean(y ** 2), 1e-20))          # same body as before
    t_ev = min(float(r[2]) for r in rows if r[:2] == ['sung', cue])    # where the line starts
    k0, k1 = (round((v - t_ev) * sr) for v in a.fade_out)
    if 0 < k0 < len(y):                                                  # it reaches the splice: let it dissolve first
        u = np.clip((np.arange(len(y)) - k0) / max(1, k1 - k0), 0, 1); y *= 1 - u * u * (3 - 2 * u)
    dest = a.score.parent / f'whisper-dark-{cue}.f32'; y.astype('<f4').tofile(dest)
    for r in rows:
        if r[:2] == ['smp', cue]: r[2] = str(dest)          # the cue keeps its id (release-whisper.py finds it by id)
    voices = []
    for cents in (8, -8, -15):
        k = 2 ** (cents / 1200); up, down = 1000, round(1000 * k)
        v = resample_poly(y, up, down)[:len(y)]; vid = str(sid); sid += 1
        vd = a.score.parent / f'whisper-voice-{cue}{"+" if cents > 0 else ""}{cents}.f32'
        v.astype('<f4').tofile(vd); extra.append(['smp', vid, str(vd)]); voices.append(vid)
    for r in rows:
        if r[:2] == ['sung', cue]:
            for vid, lag, pan in zip(voices, (.012, .021, .033), (-.7, .7, 0)):
                add.append(['sung', vid, repr(float(r[2]) + lag), r[3], repr(float(r[4]) * a.voices * 10 ** (-3 / 20)), repr(pan), *r[6:]])   # release-whisper.py's -3 dB, which looks for 55/56 only
at = next(i for i, r in enumerate(rows) if r[:1] == ['frames']) + 1
rows[at:at] = extra; rows += add
a.score.write_text('\n'.join(' '.join(r) for r in rows) + '\n')
rows = [r for r in rows]
print(f'whisper-choir: cues {" ".join(a.cues)} (the last fading out {a.fade_out[0]:g}-{a.fade_out[1]:g}s) darkened ({a.dark:g} Hz, sibilance -6 dB), {len(add)} choir voices')
