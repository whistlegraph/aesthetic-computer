"""Render the rock kit as its own stem, to be added after the orchestra master (release-finish.py), so
the master's glue compressor and limiter hold the synths and the drums land on top.

release-arrange.py (KIT_STEM=1) wrote the kit's rows to kit.rows and rendered the orchestra without them.
Here the kit is rendered alone at the orchestra render's overall scale (orchestrated.f32.scale, via
`cfg premaster.scale`), warped by the same long-tempo.map, and cut at the same 108 s.

  kit-stem.py
"""
import json, subprocess
from pathlib import Path
import numpy as np, soundfile as sf
lane = Path(__file__).resolve().parents[2]; out = lane / 'out/color-liner/release-mix'; sr = 48000
rows = [l.split() for l in (out / 'orchestrated.score').read_text().splitlines() if l.strip()]
head = [r for r in rows if r[0] in ('sr', 'frames', 'cfg', 'smp')]
scale = float((out / 'orchestrated.f32.scale').read_text().split()[0])
kit = [l.split() for l in (out / 'kit.rows').read_text().splitlines() if l.strip()]
score = out / 'kit.score'
score.write_text('\n'.join(' '.join(r) for r in head + [['material', 'none', '1'], ['cfg', 'premaster.scale', repr(scale)]] + kit) + '\n')
subprocess.run(['node', lane / 'c/run-cutie.mjs', score, '--raw', out / 'kit.f32'], check=True)
raw = np.fromfile(out / 'kit.f32', '<f4').reshape(-1, 2)
sf.write(out / 'kit-dry.wav', raw, sr, subtype='FLOAT')
dur = len(raw) / sr
tm = np.loadtxt(out / 'long-tempo.map') / sr
subprocess.run(['rubberband-r3', '-q', '--timemap', out / 'long-tempo.map', '-D', f'{np.interp(dur, tm[:, 0], tm[:, 1]):.4f}', out / 'kit-dry.wav', out / 'kit-warp.wav'], check=True)
chunk, fs = sf.read(out / 'kit-warp.wav', start=108 * sr, dtype='float32')
sf.write(out / 'kit-raw.wav', chunk, fs, subtype='FLOAT')
# a drum bus at the level it will be heard (release-finish adds 12 dB + punch): glue that keeps the
# stick (8 ms attack, 4:1), then a soft clip, so the room-miked hits (22 dB crest) sit under the
# mix's ceiling instead of being shaved off there
bus = 'volume=15dB,acompressor=threshold=-22dB:ratio=4:attack=8:release=90:knee=4:makeup=2,asoftclip=type=tanh:threshold=0.5,volume=-15dB'
subprocess.run(['ffmpeg', '-v', 'error', '-y', '-i', out / 'kit-raw.wav', '-af', bus, '-c:a', 'pcm_f32le', out / 'kit-input.wav'], check=True)
(out / 'kit-raw.wav').unlink()
for f in ('kit.f32', 'kit-dry.wav', 'kit-warp.wav'): (out / f).unlink(missing_ok=True)
print(f'kit-stem: {len(kit)} hits at scale {scale:.4g}, {len(chunk) / sr:.1f} s from the 108 s cut')
