"""Factory v5. Sing the May performances against three beats of the 115 loop."""
import hashlib
import json
import subprocess
from functools import lru_cache

import numpy as np
import pyworld as pw
import soundfile as sf
from scipy import ndimage, signal

from factory_parts import BAR, SR
from factory_score import LANE, BEAT as OLD_BEAT
from factory_voices import ARCHIVE, TAKES, fade, filt, level, warp

BEAT = BAR/3
PRE = .215
OUT = LANE/"out/v5"
VOC = OUT/"singers"
SOURCES = {
    "may": ("7645446044792261919", "3743d978fe9e87f473a8456b0ba40e2c76d731fad5f51b983bc4cba20b3f483a"),
    "high": TAKES["high"],
    "nib": TAKES["nib"],
}
WORDS = ("fac toe ree cook ie cut ter per so na li ty "
         "we must break free from the states that we're in "
         "spin ning a way I hear a bird").split()
# Vowel entries in seconds on the film clock. The second pin is the
# end of the stretchable part. Preserve the speed of the following closure.
PINS = {
    "may": [
        (1.36,1.55),(1.765,2.015),(2.17,2.87),(3.11,3.28),(3.54,3.80),
        (3.985,4.21),(4.34,4.59),(4.785,5.31),(5.46,5.64),(5.79,6.02),
        (6.12,6.38),(6.535,7.20),
        (7.38,7.91),(8.065,8.43),(9.035,9.32),(9.91,10.51),
        (10.75,11.045),(11.18,11.33),(11.635,11.87),(12.46,12.62),
        (12.755,13.08),(13.245,13.84),
        (14.865,15.42),(15.62,15.885),(16.015,16.25),(16.49,16.90),
        (17.22,17.92),(18.125,18.86),(19.31,19.60),(19.85,20.70)],
    "high": [
        (1.225,1.96),(2.125,2.46),(2.61,3.32),(3.485,3.755),(3.87,4.14),
        (4.27,4.635),(4.77,5.16),(5.29,5.80),(5.98,6.16),(6.27,6.51),
        (6.64,6.965),(7.105,7.81),
        (8.025,8.66),(8.825,9.51),(9.755,10.49),(10.71,11.525),
        (11.70,12.005),(12.115,12.33),(12.57,13.115),(13.42,13.69),
        (13.85,14.19),(14.305,15.69),
        (16.065,16.585),(16.735,17.02),(17.165,17.48),(17.69,18.10),
        (18.555,19.285),(19.555,20.53),(20.72,21.015),(21.34,22.37)],
    "nib": [
        (.485,.70),(.91,1.10),(1.255,1.79),(2.08,2.22),(2.555,2.68),
        (2.795,3.08),(3.225,3.49),(3.65,4.09),(4.25,4.40),(4.565,4.85),
        (4.93,5.17),(5.285,5.69),
        (5.89,6.32),(6.45,6.98),(7.475,7.92),(8.29,8.69),
        (9.145,9.425),(9.515,9.625),(9.835,10.09),(10.54,10.775),
        (10.855,11.146),(11.265,11.615),
        (12.695,13.12),(13.255,13.558),(13.69,13.97),(14.12,14.68),
        (14.98,15.565),(15.66,16.53),(17.,17.29),(17.445,18.205)],
}
# A long word, two pairs of short notes, then five syllables across the bar.
RHYTHM = np.array([0,1,2, 4.25,4.875,5.5,6, 6.75,7.5,8.125,8.75,9.375,
                   12,13,14.375,15.25,16.75,17.375,18,19.5,20.125,21,
                   24,25,25.75,26.5, 28.5,30,31.875,33])
# Additional notes are sung on the same vowel, with a short portamento.
LINES = {
    "lead": ("may", [
        54,57,62, 59,57,54,57, 59,57,62,61,59,
        57,57,59,62,59,57,55,57,55,54, 62,59,57,59,57,55,57,54],
        [(3.10,64),(3.51,62),(10.50,57),(15.92,64),(22.31,52),(27.56,57),(34.50,50)]),
    "descant": ("high", [
        69,69,66, 67,66,62,62, 66,64,66,64,62,
        66,69,67,71,67,66,64,66,64,62, 66,66,64,62,62,64,64,62],
        [(2.82,69),(3.56,67),(10.50,61),(16.23,69),(22.47,61),(30.85,66),(34.48,66)]),
    "alto": ("may", [
        62,61,57, 55,54,50,54, 54,52,57,57,55,
        54,54,55,59,55,54,52,54,52,50, 59,54,52,55,54,52,49,50],
        [(3.0,59),(10.48,52),(16.58,57),(22.37,49),(27.58,54),(34.44,57)]),
    "low": ("nib", [
        50,52,54, 50,50,47,50, 47,50,54,52,50,
        50,49,50,55,50,50,47,50,47,45, 47,50,49,47,47,47,45,50],
        [(2.97,55),(10.55,49),(16.14,54),(22.3,45),(30.77,49),(34.64,50)]),
    "rise": ("high", [
        66,69,74, 71,69,66,69, 71,69,74,73,71,
        69,66,69,74,71,69,67,69,67,66, 74,71,69,71,69,67,69,66],
        [(3.11,76),(3.54,74),(10.52,69),(16.05,76),(22.28,64),(27.58,69),(34.45,62)]),
}


def film(name):
    pid, digest = SOURCES[name]
    video = ARCHIVE/(pid+".mp4")
    if not video.exists():
        index = LANE.parents[1]/"system/public/whistlegraph.org/posts.json"
        post, = [p for p in json.loads(index.read_text())["posts"]
                 if p["id"] == pid and "fact" in p.get("works", [])]
        url = f"https://assets.aesthetic.computer/whistlegraph/index/posts/{pid}.mp4"
        assert post["src"] == url
        data = subprocess.check_output(["curl","-fsSL","--retry","2","--max-time","90",url])
        assert hashlib.sha256(data).hexdigest() == digest
        ARCHIVE.mkdir(exist_ok=True, parents=True)
        video.write_bytes(data)
    if hashlib.sha256(video.read_bytes()).hexdigest() != digest:
        raise ValueError(f"Check the film clock for {pid}")
    path = VOC/(pid+".wav")
    subprocess.run(["ffmpeg","-v","error","-y","-i",str(video),"-vn","-ar",str(SR),
                    "-ac","1","-c:a","pcm_s16le",str(path)], check=True)
    return sf.read(path)[0]


def mapping(name, coda=False):
    pins = PINS[name]
    assert len(WORDS) == len(pins) == len(RHYTHM)
    pairs = [[0, pins[0][0]-PRE]]
    for i, (a, b) in enumerate(pins):
        t = PRE + RHYTHM[i]*BEAT
        if coda and i==2:
            # Hold the bright centre of /i/ through the cadence, then let
            # the original end of the vowel fall into the room.
            pairs.extend([[t,a],[t+.24,a+.16],[t+2.34,b-.145],[t+2.69,b]])
            break
        if i < len(pins)-1:
            # Move the breath with the onset, especially the /sp/ before "spin".
            spacing = (RHYTHM[i+1]-RHYTHM[i])*BEAT
            gap = min(spacing*.51, pins[i+1][0]-b)
            length = spacing - gap
        else:
            length = BEAT*2.58
        pairs.extend([[t,a], [t+length,b]])
    if not coda:
        pairs.append([pairs[-1][0]+.20, pairs[-1][1]+.20])
    times, src = np.array(pairs).T
    assert np.all(np.diff(times)>0) and np.all(np.diff(src)>0)
    return times, src


RATE = SR // 2


def interp_frames(s, i, mix):
    return np.ascontiguousarray(s[i] + mix[:, None]*(s[i+1]-s[i]))


@lru_cache(1)
def describe(name, coda):
    x = filt(film(name), 73)
    times, src = mapping(name,coda)
    x = .6*level(x)
    # Preserve breath and stops from the actual performance at full resolution.
    natural = warp(x, list(zip(times/OLD_BEAT, src)))
    half = signal.resample_poly(x, 1, 2)
    f,t = pw.dio(half, RATE, f0_floor=72, f0_ceil=780, frame_period=5.)
    f = pw.stonemask(half, f, t, RATE)
    f[f<91] = 0
    if name=="may":
        f[(t>1.561)&(t<1.75)] = 0
    spec = pw.cheaptrick(half, f, t, RATE)
    noise = pw.d4c(half, f, t, RATE)
    clock = np.arange(int(np.ceil(times[-1]*200))+1)*.005
    phase = np.interp(clock,times,src)*200
    i = np.minimum(phase.astype(int), len(t)-2)
    spectral = interp_frames(spec, i, phase-i)
    airy = interp_frames(noise, i, phase-i)
    voiced = ndimage.binary_closing(f>0, np.ones(7))
    tone = np.interp(phase,np.arange(len(t)),voiced.astype(float)) > .5
    # Carry the singer's small pitch bends through the new, wider intervals.
    midi = np.interp(t,t[f>0],69+12*np.log2(f[f>0]/440))
    shape = ndimage.gaussian_filter1d(midi,3) - ndimage.gaussian_filter1d(midi,18)
    return natural, spectral, airy, clock, tone, np.interp(phase,np.arange(len(t)),shape.clip(-1,1))


def line(part, coda=False):
    name, notes, turns = LINES[part]
    idx = list(LINES).index(part)
    assert len(notes) == len(RHYTHM)
    natural, spectrum, noise, t, voiced, shape = describe(name,coda)
    events = sorted([*zip(RHYTHM, notes), *turns])
    if coda:
        events = [e for e in events if e[0]<4]
        events += {"lead":[(4.53,59),(5.07,57)],"alto":[(4.49,55),(5.15,54)],
                   "rise":[(4.51,71),(5.13,69)],
                   "descant":[(4.59,66),(5.15,62)]}[part]
    onset, pitches = np.array(events).T
    t0 = (t-PRE)/BEAT
    position = np.searchsorted(onset, t0, side="right")-1
    position = position.clip(0)
    contour = pitches[position]
    # Keep the consonants single. Let vowels in the upper voices arrive later.
    m = ndimage.gaussian_filter1d(contour.astype(float), (4.9,7,5.7,6.2,6.8)[idx])
    age = np.maximum(0, (t0-onset[position])*BEAT)
    m += (.17,.15,.14,.19,.14)[idx]*shape
    m += (0,.036,-.031,.018,-.045)[idx]
    vibrato = .109*np.sin(2*np.pi*t*(5.24+.127*idx) + .6*np.sin(t*4.13)+idx)
    m += vibrato*np.clip((age-.11)*3,0,1)
    m -= .21*np.exp(-age*23)
    pitch = 440 * 2**((m-69)/12)
    pitch[~voiced] = 0
    z = pw.synthesize(pitch, spectrum, noise, RATE, frame_period=5.)
    z = signal.resample_poly(z, 2, 1)[:len(natural)]
    gate = ndimage.gaussian_filter1d(voiced.astype(float), 2.3)
    mix = np.interp(np.arange(len(z))/SR,t,gate)
    z *= np.std(natural*mix) / max(np.std(z*mix),1e-8)
    if part in ("lead", "rise"):
        # The close mic catches a low pop just after /k/. Keep the burst
        # of air at the top of the consonant, lose its bass and room tone.
        consonant = .92*filt(natural, 220)
        if part == "lead":
            clock = np.arange(len(z))/SR
            consonant *= np.interp(clock, [.63,.685,.843,.878], [1,.39,.39,1])
        v = z*mix + consonant*(1-mix)
        v += .17*filt(v,3400)
        # Keep the /i/ recognizable when the first harmonic rises away
        # from the formant. Bring out the bright upper vowel only.
        edge = signal.sosfiltfilt(signal.butter(2,[1950,3850],btype="bandpass",
                                               fs=SR,output="sos"),v)
        hold = 5.9 if coda else 3.94
        weight = np.interp((np.arange(len(v))/SR-PRE)/BEAT, [1.92,2.24,hold,hold+.18],
                           [0,1,1,0])
        v += edge*weight*(.65 if part=="lead" else .31)
    else:
        v = filt(z * mix**2, [130, 6700], "bandpass")
    v = fade(level(v), .016, .065)
    if not np.isfinite(v).all():
        raise ValueError(part)
    if coda:
        v = fade(v,.004,.54)
    sf.write(VOC/(part+("-end" if coda else "")+".wav"),v,SR,subtype="FLOAT")
    print(part, len(v)/SR, "s", flush=True)


if __name__ == "__main__":
    VOC.mkdir(exist_ok=True, parents=True)
    for part in sorted(LINES, key=lambda k: LINES[k][0]):
        line(part)
    for part in ("lead","alto","descant","rise"):
        line(part,True)
    (VOC/"notes.json").write_text(json.dumps(dict(bpm=60/BEAT, words=WORDS, beats=RHYTHM.tolist(),
                                                   voices=LINES), indent=2)+"\n")
