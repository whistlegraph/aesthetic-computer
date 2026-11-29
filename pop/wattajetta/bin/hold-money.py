"""Hold 'on' across the second pair of bars in the post-drop money line.

From the track directory:
  ../.venv/bin/python bin/hold-money.py out/color-liner/rock15 out/color-liner/guns14 out/pocket-single/wada-jetter-rock.wav out/color-liner/new-money

The guns cut has the shorter loud2 performance at mix gain. Keep its attacks.
The steady open vowel is at 4.04–4.51 s. By 4.80 s the mouth has closed on N.
"""
import argparse
from pathlib import Path
import sys
import subprocess
import tempfile

import numpy as np
import soundfile as sf
from scipy.signal import butter, sosfilt

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('base', type=Path)
parser.add_argument('short_take', type=Path)
parser.add_argument('original', type=Path, help='Rock listening master, including its intro volume ride')
parser.add_argument('out', type=Path)
args = parser.parse_args()

rows = [line.split() for line in (args.base / 'liner.score.txt').read_text().splitlines()]
sr = int(next(r[1] for r in rows if r[:1] == ['sr']))
[event] = [r for r in rows if r[:2] == ['sung', '82']]
[following] = [r for r in rows if r[:2] == ['sung', '175']]
[sample] = [r for r in rows if r[:2] == ['smp', '82']]
voice = np.fromfile(args.short_take / '82-fit.f32', dtype='<f4')
if sr != 48000 or len(voice) != round(5.765 * sr):
    raise ValueError('Expected the 5.765 s loud2 take from guns14')

# Start the vowel on the downbeat, allowing the earlier take its 10 ms pickup.
beat = 60 / float(next(r[2] for r in rows if r[:2] == ['cfg', 'bpm']))
start = round(float(event[2]) / beat) * beat - 0.010
duration = float(following[2]) - start - 0.24  # time to breathe before "break"
# Preserve the body verbatim; the stretcher gets a little run-in before the join.
run_in = 3.55
with tempfile.TemporaryDirectory() as tmp:
    tmp = Path(tmp)
    sf.write(tmp / 'source.wav', voice[round(run_in * sr):], sr, subtype='FLOAT')
    anchors = [(run_in, run_in), (4.04, 4.04), (4.51, duration - 0.83),
               (4.80, duration - 0.54), (5.765, duration)]
    (tmp / 'map').write_text(''.join(
        f'{round((src-run_in)*sr)} {round((dst-run_in)*sr)}\n' for src, dst in anchors))
    subprocess.run(['rubberband-r3', '-q', '--timemap', str(tmp / 'map'), '-D',
                    str(duration - run_in), str(tmp / 'source.wav'), str(tmp / 'held.wav')], check=True)
    held, _ = sf.read(tmp / 'held.wav', dtype='float32')

# Match phase in the unwarped run-in, then crossfade over a few pitch periods.
left, right = round(0.17 * sr), round(0.21 * sr)
original = voice[round(run_in * sr):]
margin = round(0.012 * sr)
offset = np.correlate(held[left-margin:right+margin], original[left:right], 'valid').argmax() - margin
blend = np.linspace(0, 1, right-left, dtype=np.float32)
seam = original[left:right] * (1-blend) + held[left+offset:right+offset] * blend
result = np.concatenate([voice[:round(run_in*sr)+left], seam, held[right+offset:]])
out = args.out.resolve()
out.mkdir(parents=True, exist_ok=False)
sample[2] = str(out / '82-money.f32')
result.astype('<f4').tofile(sample[2])
event[2:4] = [str(start), str(len(result) / sr)]
(out / 'liner.score.txt').write_text('\n'.join(' '.join(r) for r in rows) + '\n')

# Print the backing without cue 82. Warping the complete mix smears the word attacks.
here = Path(__file__).resolve().parent
frames = int(next(r[1] for r in rows if r[:1] == ['frames']))
bar = beat * 4
count = int(np.ceil(frames / sr / bar)) + 1
bars = np.arange(count + 1)
u = np.clip((bars[:-1] - 8) / (count - 24), 0, 1)
edges = np.r_[0., np.cumsum(240 / (60 / beat + (124 - 60 / beat) * u*u*(3 - 2*u)))]
warp = lambda t: np.interp(t, bars * bar, edges)
with tempfile.TemporaryDirectory(dir=out) as work:
    work = Path(work)
    (work / 'bed.score').write_text('\n'.join(' '.join(r) for r in rows if r is not event) + '\n')
    subprocess.run(['node', here.parent / 'c/run-cutie.mjs', work / 'bed.score',
                    '--raw', work / 'bed.f32'], check=True)
    bed = np.memmap(work / 'bed.f32', mode='r', dtype='<f4').reshape(-1, 2)
    sf.write(work / 'bed.wav', bed, sr, subtype='FLOAT')
    np.savetxt(work / 'tempo.map', np.rint(np.c_[bars * bar, edges] * sr), fmt='%d')
    subprocess.run(['rubberband-r3', '-q', '--timemap', work / 'tempo.map', '-D',
                    f'{warp(frames/sr):.4f}', work / 'bed.wav', work / 'backing.wav'], check=True)

    sung_at = warp(start)
    sung_for = warp(start + len(result)/sr) - sung_at
    headroom = 0.55 / np.max(np.abs(result))
    sf.write(work / 'lead.wav', result * headroom, sr, subtype='FLOAT')
    subprocess.run(['rubberband-r3', '-q', '-D', str(sung_for), work / 'lead.wav', work / 'sung.wav'], check=True)
    lead, _ = sf.read(work / 'sung.wav')
    lead /= headroom
    age = np.interp(sung_at + np.arange(len(lead))/sr, edges, bars * bar) - start
    # Bring "put the" forward, then ease back through the sustained vowel.
    gain = np.interp(age, [0,.45,.98,1.2,3.7,3.94,4.45,5.5,7.7,8.31],
                    [1.40,1.72,1.72,1.36,1.40,1.20,.87,.73,.72,.70])
    lead = sosfilt(butter(2, 82, 'highpass', fs=sr, output='sos'), lead)
    presence = sosfilt(butter(2, [1650,4800], 'bandpass', fs=sr, output='sos'), lead)
    lead = .63 * np.tanh((lead + .30 * presence) * gain / .74)
    stereo = np.column_stack([lead, lead])
    for channel, delay in enumerate([.027, .039]):
        n = round(delay * sr)
        stereo[n:, channel] += .055 * lead[:-n]

    # Width is unity across the punch. Allow seven seconds for compressor preroll.
    mix, _ = sf.read(work / 'backing.wav', start=80*sr, stop=102*sr)
    mix *= 10 ** (-2/20)  # peak normalization on the vocal-muted print raises the band by 2 dB
    offset = round((sung_at - 80) * sr)
    mix[offset:offset+len(lead)] += stereo
    sf.write(work / 'mix.wav', mix, sr, subtype='FLOAT')
    graph = subprocess.check_output(['node', '--input-type=module', '-e',
        "import {masterGraph} from './cutie-master.mjs'; console.log(masterGraph(48000,null))"],
        cwd=here, text=True).strip()
    master = work / 'punch.wav'
    filters = ['-filter_complex', graph, '-map', '[out]', '-ar', str(sr), '-c:a', 'pcm_s24le']
    job = subprocess.run(['ffmpeg', '-v', 'error', '-i', work / 'mix.wav', *filters, master])
    if job.returncode == 75:
        subprocess.run(['ac-render', '--input', f'music={work / "mix.wav"}', '--output', master,
                        '--duration', '22', '--', '-i', '@input:music', *filters, '@output'], check=True)
    else:
        job.check_returncode()

    revision, rate = sf.read(args.original, dtype='int32')
    punch, _ = sf.read(master, dtype='int32')
    if rate != sr or revision.shape[1] != 2:
        raise ValueError('Expected the 48 kHz stereo rock master')
    revision[80*sr:80*sr+len(punch)] = punch
    sf.write(work / 'revision.wav', revision, sr, subtype='PCM_24')
    subprocess.run([sys.executable, here / 'punch-weirdest.py', out / 'liner.score.txt', args.original,
                    work / 'revision.wav', out / 'wada-jetter-held-money.wav', '--stems', 'money'], check=True)
