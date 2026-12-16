"""Prepare Factory v4 from the original Whistlegraph posts, on the v3 beat grid."""
import hashlib
import json
import subprocess

import numpy as np
import pyworld as pw
import soundfile as sf
from scipy import ndimage, signal

from factory_score import BEAT, CHART, D, LANE, OUT

SR = 48000
ARCHIVE = OUT / "archive"
BANK = OUT / "voices"
# The source clock includes the count-in. Do not use v3's truncated chant-full.
TAKES = {
    "trio": ("6925546179275099397", "1c62467cff808ae75feaa0a9476c9706aef6cf120a273fd4bb3e1a3d79e78859"),
    "second": ("6925870424140057862", "8b47fe4dba884fbd8a675050c9806c4d38f90ad4ac374a6eee492af1ee672aed"),
    "lecture": ("7019362782122380550", "5ce831de5dbaa6aeaea2184c13179a16cf797f9f78fb19a5bacce8487766157b"),
    "chirp": ("7030651123325308165", "f7a1b777e887f6125b97e55e6ab5942ba02701f3648659796ca518d959d3ee6e"),
    "band": ("7069640281490033962", "790cbecfeeab059a416eb81fbcaacad03022f04809698dde9aaae509937ff318"),
    "lesson": ("7079083421674343722", "f1c82a94e18641b048234f3396af2c1967ba0f2d8fa615456ea3f4876993316e"),
    "nib": ("7427774349865700639", "bb22ede0b6b631c44c7594f34b2df24bd9660e991704aae3e58f29f85299fbaf"),
    "high": ("7637680702124805407", "1d1a984f2eb85fbf4c0a52951bb0369209c7221497623809dc0bd585c9ba5f64"),
}

# A control point is an instant in the original recording, never the end of
# a slice. Warp a whole performance continuously across the attacks. The
# gaps carry breath, including the /s/ before "spinning". The lead-in
# (120 ms) lets the /f/ anticipate the downbeat, which belongs to the vowel.
PRE = .12
MARKS = ["fac", "to", "ry", "cook", "ie", "cut", "ter", "personalities",
         "we", "must", "break", "free", "from", "the", "states", "that",
         "we're", "in", "spin", "ning", "away", "i", "hear", "a", "bird"]
BEATS = [-.2, 0, .5, 1, 1.5, 2, 2.5, 3, 3.5, 7.67, 8, 9, 10.5, 11.5,
         12.5, 13.5, 14, 15, 15.5, 16, 17.7, 19.58, 20, 21, 22, 24, 26,
         27.5, 29, 31.7, 32]
# Pin voiced attacks independently of transcript tokens. The group slurs
# "ties-we" without pausing. Give the /z/ its own time before "we".
PINS = {
    "trio":   [2.730, 2.86, 3.22, 3.54, 4.14, 4.42, 4.81, 5.08, 5.39, 7.12,
               7.27, 7.87, 8.55, 9.16, 9.85, 10.24, 10.57, 11.14, 11.47, 11.84,
               12.36, 12.96, 13.19, 13.86, 14.29, 15.31, 16.06, 17.27, 17.83, 19.04, 19.14],
    "second": [2.85, 3.00, 3.36, 3.70, 4.34, 4.62, 4.91, 5.15, 5.48, 7.10,
               7.26, 7.78, 8.41, 9.05, 9.61, 9.96, 10.25, 10.81, 11.11, 11.48,
               11.93, 12.33, 12.70, 13.24, 13.63, 14.67, 15.44, 16.52, 16.98, 18.14, 18.23],
    "nib":    [.34, .49, .89, 1.25, 2.05, 2.54, 2.82, 3.23, 3.65, 5.71,
               5.89, 6.45, 7.47, 8.28, 9.14, 9.51, 9.84, 10.52, 10.88, 11.25,
               11.70, 12.33, 12.67, 13.22, 13.67, 14.98, 15.66, 16.97, 17.43, 18.25, 18.40],
    "high":   [.88, 1.20, 2.10, 2.61, 3.45, 3.89, 4.25, 4.76, 5.25, 7.82,
               8.01, 8.85, 9.74, 10.70, 11.72, 12.10, 12.55, 13.41, 13.88, 14.31,
               15.72, 15.78, 16.02, 16.72, 17.14, 18.51, 19.55, 20.73, 21.31, 22.42, 22.60],
}
# The falsetto gets three bars of its own, not the two bars of the group.
LIFT = [(-.2, .88), (0, 1.2), (1.5, 2.1), (2.5, 2.61), (4, 3.45),
        (4.75, 3.89), (5.5, 4.25), (6.25, 4.76), (7, 5.25), (11.65, 7.865)]
CUTS = {
    "here": ("lesson", .048, 1.005),
    "score": ("lecture", 18.19, 25.67),
    "birds": ("lesson", 22.035, 30.10),
    "chirp": ("chirp", 15.23, 16.07),
    "tweet": ("band", 18.026, 19.25),
    "tap": ("lesson", 24.135, 24.236),
}


def fetch():
    index = json.loads((LANE.parents[1] / "system/public/whistlegraph.org/posts.json").read_text())
    posts = {p["id"]: p for p in index["posts"] if "fact" in p.get("works", [])}
    ARCHIVE.mkdir(exist_ok=True, parents=True)
    paths = {}
    for name, (pid, checksum) in TAKES.items():
        src = posts[pid]["src"]
        if src != f"https://assets.aesthetic.computer/whistlegraph/index/posts/{pid}.mp4":
            raise ValueError(f"unexpected archive link for {pid}")
        video = ARCHIVE / f"{pid}.mp4"
        data = video.read_bytes() if video.exists() else subprocess.check_output(
            ["curl", "-fsSL", "--retry", "2", "--max-time", "90", src])
        if hashlib.sha256(data).hexdigest() != checksum:
            raise ValueError(f"post changed, check timing before using {pid}")
        if not video.exists():
            video.write_bytes(data)
        wav = video.with_suffix(".wav")
        subprocess.run(["ffmpeg", "-v", "error", "-y", "-i", str(video), "-vn",
                        "-ar", str(SR), "-ac", "1", "-c:a", "pcm_s16le", str(wav)], check=True)
        paths[name] = wav
    return paths


def filt(y, freq, kind="highpass", order=2):
    return signal.sosfilt(signal.butter(order, freq, btype=kind, fs=SR, output="sos"), y, axis=0)


def fade(y, attack=.005, release=.02):
    y = y.copy()
    for end, secs in ((y, attack), (y[::-1], release)):
        n = min(len(y), round(SR * secs))
        if n:
            ramp = np.sin(np.linspace(0, np.pi/2, n)) ** 2
            end[:n] *= ramp.reshape((n,) + (1,) * (end.ndim - 1))
    return y


def warp(y, pairs):
    """WSOLA. Find a matching waveform near each position on the pin map."""
    beats, instants = np.array(pairs).T
    if not (np.all(np.diff(beats) > 0) and np.all(np.diff(instants) > 0)
            and instants[0] >= 0 and instants[-1] <= len(y) / SR):
        raise ValueError("pins out of order or outside recording")
    clock = (beats - beats[0]) * BEAT
    n = round(clock[-1] * SR)
    hop, reach = 960, 600
    win = np.sin(np.arange(hop) * np.pi / (2 * hop)) ** 2
    out = np.zeros(n + 2 * hop)
    src = np.pad(y, (reach, 2 * hop + reach))
    for i in range(0, n, hop):
        p = round(np.interp(i / SR, clock, instants) * SR)
        group = src[p:p + 2 * reach + 2 * hop]
        old = out[i:i + hop]
        offset = reach
        if i and np.dot(old, old) > 1e-7:
            # Compare at 12 kHz, but use and keep 48 kHz samples.
            x = group[:2 * reach + hop:4]
            den = np.cumsum(np.r_[0, x*x])
            norm = np.sqrt(den[hop//4:] - den[:-hop//4] + 1e-10)
            match = np.correlate(x, old[::4], "valid") / (norm * np.linalg.norm(old[::4]) + 1e-10)
            offset = 4 * np.argmax(match - .13 * np.linspace(-1, 1, len(match))**2)
        chunk = group[offset:offset + 2 * hop]
        old += win * (chunk[:hop] - old)
        out[i + hop:i + 2 * hop] = chunk[hop:]
    return fade(out[:n], .008, .045)


def level(y):
    # A little parallel compression. Follow the syllables, leave the air down.
    e = np.sqrt(ndimage.uniform_filter1d(y*y, round(.06*SR)).clip(0))
    strength = np.percentile(e, 85)
    if strength < 1e-6:
        raise ValueError("silent source")
    y = y / strength
    lift = np.clip((e / strength + .02)**(-.48), .52, 1.95)
    return np.tanh(.36 * y * lift)


def field(x):
    """Keep the two small descending whistles above the phone hiss."""
    f, _, z = signal.stft(x, SR, nperseg=1024, noverlap=896)
    room = np.median(np.abs(z), axis=1, keepdims=True)
    mask = np.clip((np.abs(z)/(room + 1e-7) - 1.8)/3.3, .043, 1)
    mask[(f < 2050) | (f > 4750)] = 0
    _, call = signal.istft(z * ndimage.gaussian_filter(mask, (1, 2)), SR,
                           nperseg=1024, noverlap=896)
    return fade(call[:len(x)]/np.max(abs(call)), .115, .16)


def sing(x, name):
    """Aesthetivox parallel to the intact articulation. Doubles get vowels only."""
    x = level(filt(x, 70))
    rate = SR // 2
    y = signal.resample_poly(x, 1, 2)
    f, t = pw.dio(y, rate, f0_floor=75, f0_ceil=700, frame_period=5.)
    f = pw.stonemask(y, f, t, rate)
    env, noise = pw.cheaptrick(y, f, t, rate), pw.d4c(y, f, t, rate)
    voiced = f > 0
    if not np.any(voiced):
        raise ValueError(f"no voice in {name}")
    raw = np.interp(t, t[voiced], 12 * np.log2(f[voiced] / D))
    smooth = ndimage.median_filter(raw, 9)
    scale = np.array([octave * 12 + pc for octave in range(-2, 4) for pc in [0,2,3,5,7,8,10]])
    step = np.argmin(abs(smooth[:, None] - scale), axis=1)
    delta = ndimage.gaussian_filter1d(scale[step] - smooth, 5)
    pitch = f * 2**(.84 * delta / 12)
    gate = ndimage.gaussian_filter1d(voiced.astype(float), 2)
    mix = np.interp(np.arange(len(x))/SR, t, gate)

    def synth(p):
        z = pw.synthesize(p, env, noise, rate, frame_period=5.)
        z = signal.resample_poly(z, 2, 1)[:len(x)]
        return z * min(2, np.std(x)/max(1e-6, np.std(z)))

    body = synth(pitch)
    # Keep a single set of attacks, and the group's real unison beating.
    wet = .32 if name in ("trio", "second") else .57
    lead = x + wet * mix * (body - x)
    lead += .20 * filt(lead, 2700)
    write(name, fade(lead, .005, .04))
    if name in ("trio", "nib"):
        # Sing the nearest diatonic third above the local note. Smooth
        # interval changes without quantizing the pitch at every frame.
        shift = ndimage.gaussian_filter1d((scale[step+2] - scale[step]).astype(float), 6)
        third = synth(pitch * 2**(shift/12))
        write(name + "-third", fade(filt(third * mix**2, [160, 5300], "bandpass")))


def write(name, x):
    if not np.isfinite(x).all() or np.max(abs(x)) < 1e-5:
        raise ValueError(name)
    sf.write(BANK / (name + ".wav"), x, SR, subtype="FLOAT")


def prepare():
    BANK.mkdir(parents=True, exist_ok=True)
    paths = fetch()
    if MARKS != [n["t"] for n in CHART["notes"]] or [n["beat"] for n in CHART["notes"]] != [
            b for b in BEATS if b not in (-.2, 7.67, 17.7, 19.58, 31.7, 32)]:
        raise ValueError("v3 chart changed, review source pins")
    for name, pins in PINS.items():
        if len(pins) != len(BEATS):
            raise ValueError(name)
        src = sf.read(paths[name])[0]
        sing(warp(src, list(zip(BEATS, pins))), name)
        if name == "high":
            sing(warp(src, LIFT), "lift")
    # Keep the count's /and/ and leave all of /fac/ for the lead.
    count = [(-.3, .04), (0, .22), (1, .95), (2, 1.57), (3, 2.21), (3.74, 2.70)]
    write("count", level(filt(warp(sf.read(paths["trio"])[0], count), 100)))
    for name, (take, a, b) in CUTS.items():
        x = sf.read(paths[take], start=round(a*SR), stop=round(b*SR))[0]
        if name == "chirp":
            write(name, field(x))
            continue
        elif name == "tweet":
            # The last piano chord holds a G2 under the singer's imitation.
            x = filt(x, 200, order=4)
            for partial in (392, 686, 984, 1082):
                x = signal.filtfilt(*signal.iirnotch(partial, 17, SR), x)
            write(name, fade(level(x), .024, .23))
            continue
        elif name == "tap":
            x = filt(x, 1500)
        else:
            x = filt(x, 95)
        write(name, fade(level(x), .008, .055))
    receipt = dict(posts={key: "https://whistlegraph.org/post/"+val[0] for key,val in TAKES.items()},
                   beats=BEATS, pins=PINS, lift=LIFT, count=count, cuts=CUTS)
    (BANK / "sources.json").write_text(json.dumps(receipt, indent=2) + "\n")


if __name__ == "__main__":
    prepare()
