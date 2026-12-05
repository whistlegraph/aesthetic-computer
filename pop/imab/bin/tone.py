"""A continuous carrier shaped by the singer's vowels."""
import json
from pathlib import Path
import numpy as np
import soundfile as sf
from scipy.ndimage import gaussian_filter1d


def vocal_control(melody_file, audio, rate, t, f0):
    guide = json.loads(Path(melody_file).read_text())
    starts = [at for at, _ in guide]
    scale = {"C": 0, "D": 2, "E": 4, "F": 5, "G": 7, "A": 9, "B": 11}
    midi = np.array([12 * (int(note[1:]) + 1) + scale[note[0]] for _, note in guide])
    target = midi[np.maximum(0, np.searchsorted(starts, t, side="right") - 1)].astype(float)
    voiced = f0 > 0
    # The written note holds through consonants. Follow the singer's small
    # deviations on vowels without copying octave errors from the detector.
    sung = 69 + 12 * np.log2(f0[voiced] / 440)
    target[voiced] += np.clip(sung - target[voiced], -0.15, 0.15)
    hz = 440 * 2 ** ((gaussian_filter1d(target, 4) - 69) / 12)

    # Pre-fader RMS sidechain. Listen to the entire word, including its consonants.
    power = np.r_[0.0, np.cumsum(audio ** 2)]
    center = np.rint(t * rate).astype(int)
    a = np.clip(center - round(0.010 * rate), 0, len(audio))
    b = np.clip(center + round(0.010 * rate), 0, len(audio))
    rms = np.sqrt((power[b] - power[a]) / np.maximum(1, b - a))
    level = 20 * np.log10(np.maximum(rms, 1e-8) / np.quantile(rms, 0.9))
    reduction = 6.5 * np.clip((level + 26) / 24, 0, 1)
    dt = t[1] - t[0]
    attack, release = np.exp(-dt / np.array([0.012, 0.14]))
    running = 0
    for i, value in enumerate(reduction):
        coefficient = attack if value > running else release
        running = value + coefficient * (running - value)
        reduction[i] = running
    return hz, 10 ** (-reduction / 20)


def write_carrier(path, period, passes, tail, pickup, rate, t, f0, envelope, analysis_rate, *, soft=False,
                  melody_file=None, key_audio=None, gate=None, starts=None):
    # C3's fourth harmonic becomes 528 Hz in the retuned master. Every
    # harmonic keeps its phase as it moves between the hum and the vowels.
    root = 440 * 2 ** (-21 / 12)
    harmonics = np.arange(1, 8 if soft else 22)
    freqs = np.linspace(0, analysis_rate / 2, envelope.shape[1])
    pitch = np.full(len(t), root)
    if melody_file:
        pitch, duck = vocal_control(melody_file, key_audio, rate, t, f0)
    shape = np.sqrt([np.interp(hz * harmonics, freqs, frame) for hz, frame in zip(pitch, envelope)])
    if soft:
        # Round off the carrier only. The singer supplies the upper formants.
        shape *= [0.48, 0.76, 0.45, 1.0, 0.20, 0.05, 0.015]
    shape /= np.maximum(np.linalg.norm(shape, axis=1, keepdims=True), 1e-12)
    neutral = np.zeros(len(harmonics))
    neutral[:4] = [0.38, 0.24, 0.05, 0.91]
    # Slow the timbre movement just enough for the hum to flow across plosives.
    # Consonants and breaths remain in the untouched, full-band lead.
    voiced = gaussian_filter1d((f0 > 0).astype(float), 9)[:, None]
    voiced *= np.minimum(np.clip(t / 0.09, 0, 1), np.clip((t[-1] - t) / 0.09, 0, 1))[:, None]
    blend = gaussian_filter1d(shape * voiced, 5, axis=0) + neutral * (1 - voiced)
    if soft:
        # Keep a little round C in the vowels as well as the breaths.
        blend = 0.68 * blend + 0.32 * neutral
    blend /= np.maximum(np.linalg.norm(blend, axis=1, keepdims=True), 1e-12)
    # Passes run back to back unless starts says where each one begins. Between
    # separated passes the hum fades out after one and back in under the next.
    gapped = starts is not None
    starts = np.asarray(starts if gapped else [k * period for k in range(passes)], float)
    end = starts[-1] + period + tail
    phase_offset = 0.0
    with sf.SoundFile(path, "w", rate, 1, subtype="FLOAT") as out:
        for start in range(0, round(end * rate), rate):
            times = np.arange(start, min(start + rate, round(end * rate))) / rate
            k = np.searchsorted(starts, times, side="right") - 1
            since = times - starts[np.maximum(k, 0)]
            local = np.where((k >= 0) & (since < period), since - pickup, period)
            if melody_file:
                hz = np.interp(local, t, pitch, left=root, right=root)
                cycles = phase_offset + np.r_[0.0, np.cumsum(hz[:-1])] / rate
                phase_offset = (cycles[-1] + hz[-1] / rate) % 1.0
            else:
                cycles = root * times
            wave = np.zeros(len(times))
            for col, harmonic in enumerate(harmonics):
                level = np.interp(local, t, blend[:, col], left=neutral[col], right=neutral[col])
                wave += level * np.sin(2 * np.pi * harmonic * cycles)
            fade = np.minimum(np.clip(times / 0.12, 0, 1), np.clip((end - times) / 1.45, 0, 1))
            if gapped:
                presence = np.zeros(len(times))
                for k0, s0 in enumerate(starts):
                    close = end if k0 == len(starts) - 1 else s0 + period + 1.0
                    presence = np.maximum(presence, np.clip((times - (s0 - 0.25)) / 0.25, 0, 1)
                                          * np.clip((close - times) / 1.0, 0, 1))
                fade *= presence
            if melody_file:
                wave *= np.interp(local, t, duck, left=1, right=1)
            if gate is not None:
                wave *= np.interp(local, t, gate, left=1, right=1)
            out.write((0.125 if soft else 0.145) * fade * wave)
