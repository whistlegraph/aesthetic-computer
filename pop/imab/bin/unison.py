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
mix = np.zeros_like(x)
for cents, formant, speed in [(-6, 0.94, 0.74), (5, 1.06, 0.91)]:
    shifted = np.array([np.interp(bins / formant, bins, frame) for frame in envelope])
    pitch = f0 * 2 ** ((cents + 2 * np.sin(t * 2 * np.pi * speed)) / 1200)
    # Mute the doubles wherever the source is unvoiced.
    voice = pyworld.synthesize(pitch, shifted, noise, sr, frame_period=5)[:len(x)]
    mix += voice * gain

soft = "--soft-overtones" in sys.argv
shadow_gain = 0.12 if soft else 0.44
unison = lead + shadow_gain * resample_poly(mix, 2, 1)[:len(lead)]
melody_file = sys.argv[sys.argv.index("--follow-melody") + 1] if "--follow-melody" in sys.argv else None
if melody_file:
    # A shelf on the voice only. Keep more articulation on unvoiced consonants.
    body = sosfiltfilt(butter(2, 5200, fs=rate, output="sos"), unison)
    voiced = np.interp(np.arange(len(unison)) / rate, t, (f0 > 0).astype(float))
    unison = body + (0.65 - 0.23 * voiced) * (unison - body)
sf.write(output, unison, rate, subtype="FLOAT")

if len(sys.argv) > 3:
    from tone import write_carrier
    path, period, passes, tail, pickup = sys.argv[3:8]
    write_carrier(path, float(period), int(passes), float(tail), float(pickup), rate, t, f0, envelope, sr, soft=soft,
                  melody_file=melody_file, key_audio=unison)
