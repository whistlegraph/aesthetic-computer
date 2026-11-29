"""Two bars before the song: the room, and the radio tuning in, with no voice yet.

With --whaaat, a long "whaaaat" (the song's first word, held and slid up) runs from 0:00.25 into
the real "What" (tried 11-25, not liked). From the top: the low room tone (chime.py, outside the radio) and the opening Esus chord (E3 A3 B3 D4, the
song's own first pads) swelling in through a closed radio. The last bar: that chord as staccato stabs on
the eighths, fading in, so the song's staccato first bars carry straight on. Rendered in C at
rock15's own tape drive and gain (its render.mp3.f32.raw.scale: `cfg premaster.pre` / `premaster.g`),
mastered with the intro's chain (cutie-master's masterGraph), and laid in front of the release mix:
the mix starts --bars later, the lead-in's tails run on under it. Edits
out/pocket-single/wada-jetter-release-mix.wav in place.

  leadin.py [--bars 2] [--whaaat]
"""
import argparse, json, subprocess, sys, tempfile
from pathlib import Path
import numpy as np, soundfile as sf
p = argparse.ArgumentParser(description=__doc__); p.add_argument('--bars', type=float, default=2)
p.add_argument('--whaaat', action='store_true', help='a machined "whaaat" into the first word')
p.add_argument('--whaaat-len', type=float, default=1.6)
p.add_argument('--song-fade', type=float, default=.3, help='seconds the song takes to rise from silence where it meets the lead-in'); a = p.parse_args()
lane = Path(__file__).resolve().parents[2]; jobs = Path(__file__).resolve().parent; sr = 48000
bar = 240 / 112; L = a.bars * bar; eighth = bar / 8
r15 = lane / 'out/color-liner/rock15'
rows = [l.split() for l in (r15 / 'liner.score.txt').read_text().splitlines() if l.strip()]
_, pre, g = (float(v) for v in (r15 / 'render.mp3.f32.raw.scale').read_text().split())
head = [r for r in rows if r[0] in ('sr', 'material', 'cfg')]
spec = __import__('importlib.util').util.spec_from_file_location('oi', jobs / 'open-intro.py')
oi = __import__('importlib.util').util.module_from_spec(spec); spec.loader.exec_module(oi)
opens = [['open', bus, '0', repr(keys[0][1])] for bus, keys in oi.KEYS.items()]
chord = [(52, -.48), (57, -.16), (59, .16), (62, .48)]
ev = [['pad', repr(.03 * i), repr(L - .2), str(m), '0.08775', repr(pan), '0.9'] for i, (m, pan) in enumerate(chord)]
for k in range(8):                                            # bar 2: the stabs, fading in
    t = L - bar + k * eighth
    ev += [['pluck', repr(t), str(m), repr(.3 * (.25 + .75 * k / 7)), repr(pan), '0.06'] for m, pan in chord]
def whaaat(dest, length):
    """The song's first "What" (cue 48's take, its "wh" and vowel, 0-0.70 s) held for `length` seconds
    with WORLD: the vowel stretched about 7x, sliding up a fourth into E3 (the pads' register) over
    1.2 s, a slow even vibrato coming in, the spectrum smoothed and less breathy so it sits like one
    of the synths, plus an octave halo; it fades in over 1.5 s and out under the real "What"."""
    import pyworld as pw
    smp48 = next(r[2] for r in rows if r[:2] == ['smp', '48'])
    x = np.fromfile(smp48, '<f4').astype(np.float64)[:round(.70 * sr)]
    fp = 5.0
    f0, t = pw.harvest(x, sr, f0_floor=60, f0_ceil=600, frame_period=fp)
    sp = pw.cheaptrick(x, f0, t, sr); ap = pw.d4c(x, f0, t, sr)
    n = int(length * 1000 / fp); onset = int(80 / fp)
    src = np.r_[np.arange(onset), np.linspace(onset, len(f0) - 1, n - onset)]      # "wh" as spoken, the vowel stretched
    i0 = np.floor(src).astype(int); i1 = np.minimum(i0 + 1, len(f0) - 1); w = (src - i0)[:, None]
    SP = np.exp(np.log(sp[i0] + 1e-12) * (1 - w) + np.log(sp[i1] + 1e-12) * w)
    k = np.ones(9) / 9; SP = np.exp(np.apply_along_axis(lambda r: np.convolve(np.log(r), k, 'same'), 1, SP))   # smoother: synth-like
    AP = np.clip((ap[i0] * (1 - w) + ap[i1] * w) * .55, 0, .95)                                # less breath
    tt = np.arange(n) * fp / 1000
    note = 52
    # machined: the slide snaps up in semitone steps (B2 C3 C#3 D3 D#3 E3) over 0.3 s, then dead flat
    step = np.minimum(5, np.floor(tt / .06))
    F0 = 440 * 2 ** ((note - 5 + step - 69) / 12)
    AP = np.full_like(AP, .02)                                            # no breath: a buzzing machine
    y = pw.synthesize(F0, SP, AP, sr, fp) + .3 * pw.synthesize(F0 * 2, SP, AP, sr, fp)
    e = np.arange(len(y)) / sr
    y *= np.clip(e / .08, 0, 1) * np.clip((length - e) / .15, 0, 1)
    (y / np.abs(y).max()).astype('<f4').tofile(dest)

with tempfile.TemporaryDirectory(dir=r15) as d:
    d = Path(d); score = d / 'leadin.score.txt'
    total = L + 17
    score.write_text('\n'.join(' '.join(r) for r in [head[0], ['frames', str(int(total * sr))]] + head[1:]
                     + [['cfg', 'premaster.pre', repr(pre)], ['cfg', 'premaster.g', repr(g)]] + opens + ev) + '\n')
    subprocess.run([sys.executable, jobs / 'chime.py', score, '--shift', repr(L)], check=True)
    rs = score.read_text().splitlines()
    at = next(i for i, r in enumerate(rs) if r.startswith('frames ')) + 1
    if a.whaaat:
        whaaat(d / 'whaaat.f32', a.whaaat_len)
        rs[at:at] = [f'smp 985 {d / "whaaat.f32"}']
        v48 = next(r for r in rows if r[:2] == ['sung', '48'])
        rs.append(f'sung 985 {L - a.whaaat_len:.4f} {a.whaaat_len - .12:.4f} {float(v48[4]) * .6:.4f} 0 0.005 0.2 0.15')
    score.write_text('\n'.join(rs) + '\n')
    subprocess.run(['node', lane / 'c/run-cutie.mjs', score, '--raw', d / 'lead.f32'], check=True)
    raw = np.fromfile(d / 'lead.f32', '<f4').reshape(-1, 2)
    sf.write(d / 'lead.wav', raw, sr, subtype='FLOAT')
    graph = subprocess.check_output(['node', '--input-type=module', '-e', "import {masterGraph} from './cutie-master.mjs'; console.log(masterGraph(48000,null,undefined,[[0,1],[42.7,1]]))"], cwd=lane / 'bin', text=True).strip()
    subprocess.run(['ffmpeg', '-v', 'error', '-i', d / 'lead.wav', '-filter_complex', graph, '-map', '[out]', '-ar', str(sr), '-c:a', 'pcm_f32le', d / 'master.wav'], check=True)
    lead, _ = sf.read(d / 'master.wav', dtype='float64')
mixp = lane / 'out/pocket-single/wada-jetter-release-mix.wav'
song, _ = sf.read(mixp, dtype='float64')
fi = round(a.song_fade * sr); u = np.linspace(0, 1, fi)
song[:fi] *= (u ** 3 * (u * (6 * u - 15) + 10))[:, None]   # the song rises from silence under the lead-in: nothing starts on an edge
n = round(L * sr); out = np.zeros((n + len(song), 2)); out[n:] = song; out[:len(lead)] += lead
peak = np.abs(out[:n + 12 * sr]).max()
sf.write(mixp, out, sr, subtype='PCM_24')
print(f'leadin: {a.bars:g} bars ({L:.3f} s) in front, lead-in peak {20 * np.log10(peak):.1f} dBFS, song now {len(out) / sr:.2f} s')
