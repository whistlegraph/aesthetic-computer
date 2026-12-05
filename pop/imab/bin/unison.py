"""Double the pitched part of one performance while keeping one set of consonants."""
import sys

import numpy as np
import pyworld
import soundfile as sf
from scipy.signal import butter, resample_poly, sosfiltfilt

source, output = sys.argv[1:3]
lead, rate = sf.read(source)
if rate != 48000 or lead.ndim != 1:
    raise ValueError("expected the 48 kHz mono Whistlegraph lead")

# Analyze at 24 kHz. The original stays full-band at the center.
sr = rate // 2
x = resample_poly(lead, 1, 2)
f0, t = pyworld.harvest(x, sr, f0_floor=65, f0_ceil=600, frame_period=5)
f0 = pyworld.stonemask(x, f0, t, sr)
envelope = pyworld.cheaptrick(x, f0, t, sr)
noise = pyworld.d4c(x, f0, t, sr)
bins = np.arange(envelope.shape[1])
gain = np.interp(np.arange(len(x)) / sr, t, (f0 > 0).astype(float))

# --closure-gate: stops are heard through their silent closure. Near each stop
# in the word comp (but, -ter-fly, -ping, guys, it's|just, just|a, cos-, -tume,
# put, put|on), find the burst within 150 ms and silence the doubles and the
# carrier from 70 ms before it to 20 ms after, so only the lead articulates.
gate = np.ones(len(t))
if "--closure-gate" in sys.argv:
    stops = [1.935, 2.725, 4.83, 6.505, 8.705, 9.68, 10.555, 11.37, 12.105, 12.575]
    hop = round(0.005 * sr)
    high = sosfiltfilt(butter(4, 2500, "hp", fs=sr, output="sos"), x)
    frames = len(x) // hop
    level = 20 * np.log10(np.sqrt(np.mean(high[:frames * hop].reshape(frames, hop) ** 2, axis=1)) + 1e-9)
    floor = 10 ** (-20 / 20)
    for guess in stops:
        lo, hi = int((guess - 0.15) / 0.005), int((guess + 0.15) / 0.005)
        k = np.arange(max(lo, 2), min(hi, frames - 1))
        burst = (k[np.argmax(level[k + 1] - level[k - 2])]) * 0.005
        print(f"closure gate: stop near {guess:.3f} s, burst {burst:.3f} s")
        # 5 ms ramps either side of the gated span.
        down = np.clip((t - (burst - 0.075)) / 0.005, 0, 1) * np.clip(((burst + 0.025) - t) / 0.005, 0, 1)
        gate = np.minimum(gate, 1 - (1 - floor) * down)
    gain *= np.interp(np.arange(len(x)) / sr, t, gate)
mix = np.zeros_like(x)
for cents, formant, speed in [(-6, 0.94, 0.74), (5, 1.06, 0.91)]:
    shifted = np.array([np.interp(bins / formant, bins, frame) for frame in envelope])
    pitch = f0 * 2 ** ((cents + 2 * np.sin(t * 2 * np.pi * speed)) / 1200)
    # Mute the doubles wherever the source is unvoiced.
    voice = pyworld.synthesize(pitch, shifted, noise, sr, frame_period=5)[:len(x)]
    mix += voice * gain

# --harmonies N: the choir that grows (@jeffrey 2026-12-04, "each iteration we
# add another voice, harmonizing, of the butterfly loop"). Voice k keeps his own
# pitch curve, moved by a diatonic interval against the written melody in C major,
# with its own formant, vibrato and a few ms of lag so it reads as another singer.
# Written beside the output as <stem>-harm<k>.wav, voiced frames only.
if "--harmonies" in sys.argv and "--follow-melody" in sys.argv:
    import json, re
    count = int(sys.argv[sys.argv.index("--harmonies") + 1])
    guide = json.loads(open(sys.argv[sys.argv.index("--follow-melody") + 1]).read())
    names = {"C": 0, "D": 2, "E": 4, "F": 5, "G": 7, "A": 9, "B": 11}
    def midi(name):
        m = re.match(r"([A-G])(#|b)?(-?\d+)", name)
        return 12 * (int(m.group(3)) + 1) + names[m.group(1)] + {"#": 1, "b": -1, None: 0}[m.group(2)]
    scale = [0, 2, 4, 5, 7, 9, 11]
    def diatonic(m, steps):
        octave, pc = divmod(m, 12)
        degree = min(range(7), key=lambda d: abs(scale[d] - pc))
        d = degree + steps
        return 12 * (octave + d // 7) + scale[d % 7] + (pc - scale[degree])
    # (diatonic steps, formant, vibrato speed, lag s, detune cents, level)
    voices = [(2, 1.04, 0.83, 0.011, 4, 0.8),     # a 3rd above
              (4, 1.07, 0.67, 0.017, -3, 0.62),   # a 5th above
              (-7, 0.90, 0.58, 0.007, 2, 0.75),   # an octave below
              (7, 1.13, 0.97, 0.021, -4, 0.48),   # an octave above
              (9, 1.16, 0.76, 0.014, 3, 0.42)]    # a 10th above
    starts = np.array([g[0] for g in guide])
    notes = np.array([midi(g[1]) for g in guide])
    at = np.clip(np.searchsorted(starts, t, side="right") - 1, 0, len(notes) - 1)
    melody = notes[at]
    stem = output[:-4] if output.endswith(".wav") else output
    for k, (steps, formant, speed, lag, detune, level) in enumerate(voices[:count], 1):
        target = np.array([diatonic(int(m), steps) for m in notes])[at]
        shift = (target - melody).astype(float)
        # glide 30 ms between syllables instead of stepping
        width = 6
        shift = np.convolve(np.pad(shift, width, mode="edge"), np.ones(2 * width + 1) / (2 * width + 1), "valid")
        shaped = np.array([np.interp(bins / formant, bins, frame) for frame in envelope])
        pitch = f0 * 2 ** ((100 * shift + detune + 7 * np.sin(t * 2 * np.pi * speed + k)) / 1200)
        voice = pyworld.synthesize(pitch, shaped, noise, sr, frame_period=5)[:len(x)] * gain
        voice = np.concatenate([np.zeros(round(lag * sr)), voice])[:len(x)]
        voice = sosfiltfilt(butter(2, [110, 6500], "bandpass", fs=sr, output="sos"), voice)
        out = level * resample_poly(voice, 2, 1)[:len(lead)]
        sf.write(f"{stem}-harm{k}.wav", out, rate, subtype="FLOAT")
        print(f"harmony {k}: {steps:+d} diatonic steps, formant ×{formant}")

soft = "--soft-overtones" in sys.argv
shadow_gain = 0.12 if soft else 0.44
unison = lead + shadow_gain * resample_poly(mix, 2, 1)[:len(lead)]
melody_file = sys.argv[sys.argv.index("--follow-melody") + 1] if "--follow-melody" in sys.argv else None
if melody_file:
    # A shelf on the voice only. Keep more articulation on unvoiced consonants.
    body = sosfiltfilt(butter(2, 5200, fs=rate, output="sos"), unison)
    voiced = np.interp(np.arange(len(unison)) / rate, t, (f0 > 0).astype(float))
    # --consonant-air: unvoiced frames keep the full top end (the /f/, /s/, bursts).
    unvoiced_top = 1.0 if "--consonant-air" in sys.argv else 0.65
    unison = body + (unvoiced_top - (unvoiced_top - 0.42) * voiced) * (unison - body)
sf.write(output, unison, rate, subtype="FLOAT")

if len(sys.argv) > 3:
    from tone import write_carrier
    path, period, passes, tail, pickup = sys.argv[3:8]
    write_carrier(path, float(period), int(passes), float(tail), float(pickup), rate, t, f0, envelope, sr, soft=soft,
                  melody_file=melody_file, key_audio=unison, gate=gate,
                  starts=[float(v) for v in sys.argv[sys.argv.index("--starts") + 1].split(",")] if "--starts" in sys.argv else None)
