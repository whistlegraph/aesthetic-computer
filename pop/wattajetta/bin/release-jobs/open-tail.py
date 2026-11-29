"""Open 0:25.5-0:35.3 of the release mix, part by part, with the same C as the score.

That stretch is the 11-20 master (audio with no score behind it), so it is split into
drums / bass / other / vocals, each part goes through `ac-material --open` with its
bus's keys from open-intro.py, and the leftover the split missed rides with "music".
Parts plus leftover add back to the input exactly, so where every key is 0 (after
0:35.3) the audio is unchanged. Edits out/pocket-single/wada-jetter-release-mix.wav in place.

  open-tail.py
"""
import subprocess, sys, tempfile, importlib.util
from pathlib import Path
import numpy as np, soundfile as sf
from scipy.signal import resample_poly

lane = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location('oi', Path(__file__).with_name('open-intro.py'))
oi = importlib.util.module_from_spec(spec); spec.loader.exec_module(oi)
TOOL = lane.parent / 'lib/c/ac-material'
DEMUCS = Path.home() / '.local/pipx/venvs/demucs/bin/python'
mix = lane / 'out/pocket-single/wada-jetter-release-mix.wav'

PRE, FROM, TO, END, FADE = 22.0, 25.40, 25.46, 36.5, 0.06   # lead-in, seam, end
STEMS = {'vocals': 'bells', 'other': 'music', 'drums': 'drums', 'bass': 'bass', 'rest': 'music'}

x, sr = sf.read(mix, dtype='float64')
a, b = round(PRE * sr), round(END * sr)
win = x[a:b]
with tempfile.TemporaryDirectory() as d:
    d = Path(d)
    resample_poly(win, 147, 160, axis=0).astype(np.float32).tofile(d / 'win.f32')
    subprocess.run(['env', 'AC_PERFORMANCE_ALLOW_PRESSURE=1', DEMUCS, Path(__file__).with_name('open-stems.py'), d / 'win.f32', d], check=True)
    parts = {}
    for s in ('vocals', 'other', 'drums', 'bass'):
        y = np.fromfile(d / f'{s}.f32', np.float32).reshape(-1, 2).astype(np.float64)
        y = resample_poly(y, 160, 147, axis=0)[:len(win)]
        parts[s] = np.pad(y, ((0, len(win) - len(y)), (0, 0)))
    parts['rest'] = win - sum(parts.values())
    out = np.zeros_like(win)
    for s, bus in STEMS.items():
        (d / 'keys.txt').write_text('\n'.join(f'{t} {c}' for t, c in oi.KEYS[bus]) + '\n')
        parts[s].astype(np.float32).tofile(d / 'in.f32')
        subprocess.run([TOOL, d / 'in.f32', d / 'out.f32', '--sr', str(sr), '--open', d / 'keys.txt', '--t0', str(PRE)], check=True)
        out += np.fromfile(d / 'out.f32', np.float32).reshape(-1, 2)
    # then the whole stretch through the radio, as the engine does to its summed mix
    (d / 'keys.txt').write_text('\n'.join(f'{t} {c}' for t, c in oi.KEYS['mix']) + '\n')
    out.astype(np.float32).tofile(d / 'in.f32')
    subprocess.run([TOOL, d / 'in.f32', d / 'out.f32', '--sr', str(sr), '--open', d / 'keys.txt', '--t0', str(PRE)], check=True)
    out = np.fromfile(d / 'out.f32', np.float32).reshape(-1, 2).astype(np.float64)
# the release was already limited: hold the opened stretch under the peak it had
from scipy.ndimage import minimum_filter1d
ceiling = np.abs(win).max()
need = np.minimum(1, ceiling / np.maximum(np.abs(out).max(1), 1e-12))
need = minimum_filter1d(need, round(.004 * sr))                 # 4 ms ahead and behind
rel = np.exp(-1 / (.06 * sr)); g = np.empty_like(need); cur = 1.0
for k in range(len(need)):
    cur = need[k] if need[k] < cur else rel * cur + (1 - rel) * need[k]
    g[k] = cur
out *= g[:, None]
# seam in at 0:25.40-0:25.46 (where the C-opened whisper piece ends), out over the last 60 ms
t = PRE + np.arange(len(win)) / sr
w = np.clip((t - FROM) / (TO - FROM), 0, 1) * np.clip((END - t) / FADE, 0, 1)
w = (0.5 - 0.5 * np.cos(np.pi * w))[:, None]
x[a:b] = win * (1 - w) + out * w
import os
if os.environ.get('CARRY_AIR'):
    # the texture before the splice (whispers, their choir, the cabin air) carried across it: the last
    # 0.5 s before 0:25.3 feeds a long dark tail (2.5 s of decaying, darkened, two-eared noise), level-
    # matched to that half second, that rings on into the singing
    from scipy.signal import fftconvolve, butter as bt, sosfilt as sf_
    j0, j1 = round(24.8 * sr), round(25.3 * sr)
    src = x[j0:j1] * np.hanning(j1 - j0)[:, None]
    n_ = round(2.5 * sr); ti = np.arange(n_) / sr; rng_ = np.random.default_rng(25)
    ir = [sf_(bt(2, 2800, fs=sr, output='sos'), rng_.standard_normal(n_)) * np.exp(-ti / .7) for _ in range(2)]
    wet = np.stack([fftconvolve(src[:, ch], ir[ch]) for ch in range(2)], 1)
    wet *= np.sqrt(np.mean(x[j0:j1] ** 2) / max(np.mean(wet[:round(.5 * sr)] ** 2), 1e-20)) * 10 ** (float(os.environ['CARRY_AIR']) / 20)
    seg = slice(j0, j0 + len(wet)); x[seg] += wet[:len(x[seg])]
    print(f'open-tail: texture carried across the splice ({float(os.environ["CARRY_AIR"]):+g} dB, 2.5 s tail)')
if os.environ.get('CONNECT_CRASH'):
    # a big cymbal across the splice into the deep voice: the rock kit's room crash (DRSKit, CC BY 4.0),
    # screwed (0.72x), reversed and swelling for a second into 0:25.46, its attack chopped on the three
    # sixteenths before, then struck there and left to ring; outside the
    # radio, held under the stretch's own peak so it can't lift the song's
    from scipy.signal import resample_poly as rp
    from scipy.ndimage import minimum_filter1d
    c = np.fromfile(lane / 'out/color-liner/rock15/rock-crash-01-room.f32', '<f4').astype(np.float64)
    c = rp(c, 100, 55)                                   # screwed deep: 0.55x, ~10 semitones down
    from scipy.signal import butter as bt, sosfilt as sf_
    c = sf_(bt(2, 3500, fs=sr, output='sos'), c)        # and darker
    c = c / np.abs(c).max(); hit = round(25.46 * sr); sw = round(1.0 * sr)
    rev = c[:sw][::-1] * np.linspace(0, 1, sw) ** 2
    tail = c[:round(4.5 * sr)] * np.minimum(1, (round(4.5 * sr) - np.arange(min(len(c), round(4.5 * sr)))) / (.8 * sr))
    seg = x[hit - sw:hit + len(tail)].copy(); ceil = np.abs(seg).max()
    lvl = 10 ** (float(os.environ.get('CONNECT_CRASH', '-6')) / 20) * ceil
    cym = np.zeros(len(seg)); cym[:sw] += rev * .5; cym[sw:sw + len(tail)] += tail
    six = round(60 / 112 / 4 * sr); chop = c[:round(.11 * sr)] * np.linspace(1, 0, round(.11 * sr)) ** .5
    for k, v in zip((3, 2, 1), (.35, .55, .8)):         # chopped: the attack struck on the three sixteenths before
        cym[sw - k * six:sw - k * six + len(chop)] += chop * v
    st = np.stack([cym * .9, np.r_[np.zeros(9), cym[:-9]] * .9], 1) * lvl          # a little width
    # side-chained to the voice: the split's vocal part ducks the cymbal up to 12 dB (10 ms in, 200 ms out)
    vo = np.abs(parts['vocals']).max(1); o0 = (hit - sw) - a
    vseg = np.zeros(len(seg)); m_ = min(len(seg), len(vo) - o0); vseg[:m_] = vo[o0:o0 + m_]
    at_, re_ = np.exp(-1 / (.01 * sr)), np.exp(-1 / (.2 * sr)); env = np.empty(len(vseg)); e_ = 0.0
    for k in range(len(vseg)):
        v_ = vseg[k]; e_ = at_ * e_ + (1 - at_) * v_ if v_ > e_ else re_ * e_ + (1 - re_) * v_; env[k] = e_
    env = env / max(env.max(), 1e-12)
    st *= (10 ** (-12 * env / 20))[:, None]
    y = seg + st
    need = np.minimum(1, ceil / np.maximum(np.abs(y).max(1), 1e-12)); need = minimum_filter1d(need, round(.003 * sr))
    rel = np.exp(-1 / (.08 * sr)); cur = 1.0; g = np.empty_like(need)
    for k in range(len(need)): cur = need[k] if need[k] < cur else rel * cur + (1 - rel) * need[k]; g[k] = cur
    x[hit - sw:hit + len(tail)] = y * g[:, None]
    print(f'open-tail: big crash, chopped and screwed deep, ducked under the voice, at 25.46 s with a 1 s reversed swell into it ({float(os.environ.get("CONNECT_CRASH", "-6")):+g} dB of the stretch peak)')
sf.write(mix, x, sr, subtype='PCM_24')
db = lambda v: 10 * np.log10(np.mean(v ** 2) + 1e-20)
i, j = round((FROM - PRE) * sr), round((35.3 - PRE) * sr)
print(f'open-tail: 0:25.4-0:35.3 {db(out[i:j]) - db(win[i:j]):+.1f} dB, after 0:35.3 diff {db(out[j:] - win[j:]):.0f} dB')
