"""mix-chorus.py — the NELA lines (sung/*.wav) over Pretty Girl Rock's chorus 1 in ../pgr-study.mp3.
Keri's melody synth is notched out under every sung note; unvoiced bursts are held to the vowels' level;
reverb; voice 4 dB over the bed; 28 s clip from 57.3 s. Writes pgr-nela-chorus.wav and pgr-nela-vocal.wav."""
import json, os, numpy as np, soundfile as sf, librosa
from scipy.signal import fftconvolve, butter, sosfilt
os.chdir(os.path.dirname(os.path.abspath(__file__)))
fs = 48000; l = json.load(open('../avox5/lines.json')); beat = l['beat']; L = 0.4
occ = [(o['line'], o['downbeat']) for o in l['occurrences'][:8]]
bed, _ = librosa.load('../pgr-study.mp3', sr=fs, mono=False)
voc = np.zeros(bed.shape[1]); notes_at = []; offs = []
for name, d in occ:
    plan = json.load(open(f'plans/{name}.json')); off = d + plan['first_beat'] * beat - L; offs.append((name, off, plan))
    y, sr = sf.read(f'sung/{name}.wav'); y = y.mean(1) if y.ndim > 1 else y
    if sr != fs: y = librosa.resample(y, orig_sr=sr, target_sr=fs)
    at = int(off * fs); voc[at:at + len(y)] += y[:len(voc) - at]
    for n in l['lines'][name]['notes']: notes_at.append((d + n['beat'] * beat, d + n['to'] * beat, n['midi']))
n_fft, hop = 4096, 512; fr = np.fft.rfftfreq(n_fft, 1 / fs)
for ch in range(bed.shape[0]):
    Z = librosa.stft(bed[ch], n_fft=n_fft, hop_length=hop); tt = librosa.frames_to_time(np.arange(Z.shape[1]), sr=fs, hop_length=hop, n_fft=n_fft)
    g = np.ones(Z.shape)
    for a, b, m in notes_at:
        f0 = 440 * 2 ** ((m - 69) / 12); cols = (tt >= a - 0.04) & (tt <= b + 0.04)
        for h in range(1, 9): g[np.ix_(np.abs(1200 * np.log2(np.maximum(fr, 1) / (h * f0))) < 45, cols)] = 10 ** (-30 / 20)
    bed[ch] = librosa.istft(Z * g, hop_length=hop, length=bed.shape[1])
fp, vf, _ = librosa.pyin(voc, fmin=60, fmax=400, sr=fs, frame_length=2048, hop_length=480)
rms = librosa.feature.rms(y=voc, frame_length=960, hop_length=480)[0][:len(vf)]
vowel = np.median(rms[vf & (rms > 0.05 * rms.max())]); gain = np.ones(len(rms)); lim = vowel * 10 ** (3 / 20); loud = (~vf) & (rms > lim)
gain[loud] = lim / rms[loud]; gain = np.convolve(gain, np.ones(5) / 5, mode='same')
voc = voc * np.interp(np.arange(len(voc)) / 480, np.arange(len(gain)), gain)
fp, vf, _ = librosa.pyin(voc, fmin=60, fmax=400, sr=fs, frame_length=2048, hop_length=480); ft = np.arange(len(fp)) * 480 / fs
cents, unv = [], []
for name, off, plan in offs:
    for s in plan['syllables']:
        for g in s['gestures']:
            w = (ft >= off + g['from'] + 0.04) & (ft < off + g['to'] - 0.02)
            if w.sum() < 3: continue
            v = w & vf
            if v.sum() < 2: unv.append(f"{name}:{s['text']}"); continue
            cents.append(abs(1200 * np.log2(np.nanmedian(fp[v]) / (440 * 2 ** ((g['note'] - 12 - 69) / 12)))))
c = np.array(cents); print(f'limiter: {loud.sum()} frames down; placed vocal: {len(c)} notes, median {np.median(c):.1f} c, worst {c.max():.0f} c, over 25 c: {(c>25).sum()}; unvoiced: {unv}')
t = np.arange(int(1.3 * fs)) / fs; ir = np.random.default_rng(7).standard_normal(len(t)) * np.exp(-t / 0.35); ir = sosfilt(butter(2, 5000, fs=fs, output='sos'), ir); ir /= np.sqrt(np.sum(ir ** 2))
wet = fftconvolve(voc, ir)[:len(voc)] * 10 ** (-13 / 20)
c0, c1 = int(57.3 * fs), int(85.3 * fs); active = np.abs(voc[c0:c1]) > 0.02 * np.abs(voc[c0:c1]).max()
k = np.sqrt(np.mean(bed[:, c0:c1] ** 2)) * 10 ** (4 / 20) / np.sqrt(np.mean(voc[c0:c1][active] ** 2))
mix = bed[:, c0:c1] + k * (voc + wet)[c0:c1][None, :]
fade = np.ones(c1 - c0); fi, fo = int(0.5 * fs), int(1.5 * fs); fade[:fi] = np.linspace(0, 1, fi); fade[-fo:] = np.linspace(1, 0, fo) ** 2
mix = mix * fade; mix *= 10 ** (-1 / 20) / np.abs(mix).max()
sf.write('pgr-nela-chorus.wav', mix.T, fs); sf.write('pgr-nela-vocal.wav', k * voc[c0:c1] / np.abs(k * voc[c0:c1]).max() * 0.89, fs)
