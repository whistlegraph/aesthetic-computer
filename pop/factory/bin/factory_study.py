"""Compare Butterfly's release edit with Factory, using the records and the scores."""
import csv
import hashlib
import json
import re
import subprocess

import numpy as np
import soundfile as sf
from scipy import signal

from factory_drawing import draw
from factory_pop import (BAR, BARS, BEAT, LENGTH, OUT, PASSES, SR, STEM,
                         changes, db, ffmpeg, frame, peak, sample)
from factory_score import LANE
from factory_voices import ARCHIVE, BANK, PINS, TAKES, fade

POP = LANE.parent
BUTTERFLY = POP / "study/out/butterfly-cosplayer-pop-v47/release.flac"
PUBLIC = "https://assets.aesthetic.computer/pop/butterfly-cosplayer-pop.flac"
CHECKSUM = "e164bfac5af3054558e5b394a7960956bfe43a6c99cc7aa8e241f972fe8ed4b0"
FACTORY = OUT.parent / (STEM + ".wav")
CHECKS = OUT / "checks"


def reference():
    """Avoid accidentally studying a deck version or a later remaster."""
    if not BUTTERFLY.exists():
        BUTTERFLY.parent.mkdir(parents=True, exist_ok=True)
        data = subprocess.check_output(["curl", "-fsSL", "--retry", "2", PUBLIC])
    else:
        data = BUTTERFLY.read_bytes()
    if hashlib.sha256(data).hexdigest() != CHECKSUM:
        raise ValueError("Check the Butterfly release identity")
    if not BUTTERFLY.exists():
        BUTTERFLY.write_bytes(data)


def edits():
    """Read the --reveal branches without starting a production bake."""
    source = (POP / "imab/bin/hitbaker.mjs").read_text()
    def array(name):
        expr = rf"const {name} = REVEAL \? (\[\[.*?\]\])\s*:"
        m = re.search(expr, source, flags=re.S)
        if not m:
            raise ValueError(f"Review the {name} edit in hitbaker")
        return json.loads(re.sub(r"//[^\n]*", "", m[1]))

    intervals = array("RELEASE_BARS")
    score = [n for a, b in intervals for n in range(a, b)]
    layers = re.search(r"const HCOUNT = \{([^}]+)\}", source)[1]
    layers = {int(a): int(b) for a, b in re.findall(r"(\d+):\s*(\d+)", layers)}
    loops = [n for n, _ in array("LOOP_PASSES")]
    kept = [n for n in loops if n in score]
    entrances = [score.index(n) for n in kept]
    if len(score) != 62 or entrances != [12, 28, 40, 48]:
        raise ValueError("Butterfly edit changed")
    if any(score[i:i+8] != list(range(n,n+8)) for n, i in zip(kept, entrances)):
        raise ValueError("partial Butterfly loop")
    return dict(edit=intervals, bars=len(score), entrances=entrances,
                written=loops, kept=kept, harmonyBuses=[layers[n] for n in kept])


def passes(path, starts, bar):
    rate = sf.info(path).samplerate
    rows = []
    for n in starts:
        a = round(n*bar*rate)
        x = sf.read(path, start=a, frames=round(8*bar*rate))[0]
        mid, side = x.mean(axis=1), (x[:,0]-x[:,1])/2
        rms = lambda y: round(float(10*np.log10(np.mean(y*y))), 2)
        rows.append(dict(bar=n, seconds=round(n*bar, 2), RMS=rms(x), mid=rms(mid),
                         side=rms(side), LR=round(float(np.corrcoef(x.T)[0,1]), 3)))
    return rows


def match(raw, cut):
    n = np.argmax(signal.correlate(raw, cut, mode="valid", method="fft"))
    r = np.corrcoef(raw[n:n+len(cut)], cut)[0,1]
    if r < .999:
        raise ValueError("Unexpected source for the archived edit")
    return dict(sample=int(n), seconds=n/SR, correlation=float(r))


def listen(name, audio, title):
    wav = CHECKS / (name + ".wav")
    sf.write(wav, audio, SR, subtype="PCM_24")
    ffmpeg("-i", wav, "-metadata", "artist=Whistlegraph Dot Org", "-metadata",
           f"title={title}", "-b:a", "256k", "-c:a", "libmp3lame", OUT / (name+".mp3"))


def pens():
    """One reading of the drawing with all three players audible throughout."""
    cycle = np.zeros((frame(32), 2))
    for _, x in draw(sample(BANK / "trio.wav"), changes()[4:12]):
        cycle[:len(x)] += x
    listen("pens", peak(cycle)*.76, "Factory · three pens")


def pickup():
    """The actual v1/v3 WAVs are optional, since earlier media lives outside Git."""
    files = [LANE / "samples/count-in.wav", LANE / "samples/chant-full.wav",
             LANE / "vox3/f-whole-poem.wav"]
    if not all(p.exists() for p in files):
        print("No local v3 bank. Skipping the historical WAV comparison.")
        return
    raw = sf.read(ARCHIVE / (TAKES["trio"][0]+".wav"))[0]
    count, old, v3 = [sf.read(p)[0] for p in files]
    where = match(raw, old)
    where["count"] = match(raw, count)
    where["count"]["end"] = where["count"]["seconds"] + len(count)/SR
    where["newStart"] = PINS["trio"][0]
    if abs(where["seconds"]-3.178) > .002 or where["newStart"] >= 2.86:
        raise ValueError("Review the first syllable")
    v4 = sf.read(BANK / "trio.wav")[0]
    reel = np.zeros(25*SR)
    for k, y in enumerate([raw, count, old, v3, v4]):
        x = y[:round(4.65*SR)]
        gain = min(.81/np.max(abs(x)), .14/np.std(x))
        reel[5*k*SR:5*k*SR+len(x)] = gain * fade(x, .003, .055)
    listen("pickup", reel, "Factory · first syllable")
    return where


def comparison(gains):
    """A and B alternate at ten-second marks. Use one static gain per record."""
    starts = [(22.8, 9.36), (38.35, 28.75), (81, 69.45), (92.0, 86.16)]
    reel = np.zeros((80*SR, 2), dtype="float32")
    for i, pair in enumerate(starts):
        for j, path in enumerate([BUTTERFLY, FACTORY]):
            rate = sf.info(path).samplerate
            a = round(pair[j]*rate)
            x = sf.read(path, start=a, frames=round(rate*9.46))[0]
            if rate != SR:
                x = signal.resample_poly(x, 160, 147, axis=0)
            at = (i*20 + j*10)*SR
            reel[at:at+len(x)] = fade(x, .012, .11) * db(gains[j])
    if abs(reel).max() >= 1:
        raise ValueError("comparison clipping")
    listen("compare", reel, "Butterfly / Factory · four pairs at −14 LUFS")
    return dict(sourceSeconds=starts, gainDB=gains)


def segue(gains):
    """Let the two records share their clock for 9.6 s without stretching."""
    bar = 240/125
    n = round(4*BAR*SR)
    if n != round(5*bar*SR):
        raise ValueError("recheck the five-bar overlap")
    a = sf.read(BUTTERFLY, start=round(52*bar*44100))[0]
    b = sf.read(FACTORY, frames=3*n)[0]
    x = np.zeros((4*n, 2))
    # Last ten bars. Under the last five, bring in the pens and the taps
    # alone. Leave the closing dialogue, then go straight to "factory".
    tail = signal.resample_poly(a, 160, 147, axis=0)
    x[:len(tail)] += fade(tail, .055, .25)*db(gains[0])
    for name in ("drums", "pens"):
        y = sf.read(OUT/"stems"/(name+".wav"), frames=n)[0]
        x[n:2*n] += fade(y, .06, .09)*.83
    pre = round(.12*SR)
    x[2*n-pre:] += fade(b[n-pre:], .003, .125)*db(gains[1])
    if abs(x).max() >= 1:
        raise ValueError("segue clipping")
    listen("segue", x, "Butterfly into Factory · 5 to 4")

    # Check two short windows of the records against the scores.
    # The spacing of the frequency bins is 0.25 Hz.
    def peaks(path, start, duration, notes):
        r = sf.info(path).samplerate
        y = sf.read(path, start=round(start*r), frames=round(duration*r))[0]
        f, p = signal.periodogram(y.mean(axis=1), r, window="hann", nfft=4*r)
        return [float(f[np.argmax(p*(abs(f-key)<4))]) for key in notes]
    return dict(overlap=n/SR,
                lastBarHz=peaks(BUTTERFLY, 61*bar, bar, [148, 372, 444, 593]),
                firstChantBarHz=peaks(FACTORY, 4*BAR, BAR, [149, 298]))


def audit():
    paths = [BUTTERFLY, FACTORY, FACTORY.with_suffix(".mp3"), OUT / "decode-test.m4a"]
    log = subprocess.check_output(
        ["node", str(POP / "bin/master-audit.mjs"), *map(str, paths)], text=True)
    (CHECKS / "levels.tsv").write_text(log)
    print(log, end="")
    rows = list(csv.DictReader(log.splitlines(), delimiter="\t"))
    def check(row, key, lo, hi):
        if not lo <= float(row[key]) <= hi:
            raise ValueError(f"{row['file']} failed {key}: {row[key]}")
    for key, lo, hi in [("LUFS-I",-11,-9), ("dBTP",-4,-2), ("LRA",4,8),
                        ("PLR",8,11), ("mono_loss",-1.5,0), ("phone_loss",-5,0)]:
        check(rows[1], key, lo, hi)
    for row in rows[2:]:
        check(row, "dBTP", -5, 0)
    return [round(-14-float(row["LUFS-I"]), 2) for row in rows[:2]]


def check_score():
    info = sf.info(FACTORY)
    if (info.samplerate, info.frames, info.channels, info.subtype) != (SR, LENGTH, 2, "PCM_24"):
        raise ValueError("unexpected master format")
    score = json.loads((OUT / "score.json").read_text())
    if len(score["bars"]) != BARS or score["passes"] != PASSES:
        raise ValueError("stale score")
    chords = [b["chord"] for b in score["bars"]]
    if len({tuple(chords[n:n+8]) for n in PASSES}) != 1:
        raise ValueError("harmony drift")
    with sf.SoundFile(OUT/"band.flac") as band, sf.SoundFile(OUT/"voices.flac") as voices:
        if any((f.frames, f.samplerate, f.subtype) != (LENGTH, SR, "PCM_24")
               for f in (band, voices)):
            raise ValueError("stems out of sync")
        for mix in sf.blocks(OUT/"premaster.wav", blocksize=SR):
            delta = mix - 2*(band.read(len(mix)) + voices.read(len(mix)))
            if not np.isfinite(delta).all() or np.max(abs(delta)) > 5e-7:
                raise ValueError("stems do not reconstruct the premaster")
    for key in PINS:
        if sf.info(BANK / (key+".wav")).frames != round(32.2*BEAT*SR):
            raise ValueError(f"{key} does not fit")
    for name, (pid, checksum) in TAKES.items():
        if hashlib.sha256((ARCHIVE/(pid+".mp4")).read_bytes()).hexdigest() != checksum:
            raise ValueError(f"changed post: {name}")


def study():
    CHECKS.mkdir(exist_ok=True, parents=True)
    reference()
    check_score()
    edit = edits()
    receipt = dict(v47=edit, butterfly=passes(BUTTERFLY, edit["entrances"], 240/125),
                   factory=passes(FACTORY, PASSES, BAR), pickup=pickup())
    gains = audit()
    pens()
    receipt["compare"] = comparison(gains)
    receipt["segue"] = segue(gains)
    (OUT / "analysis.json").write_text(json.dumps(receipt, indent=2) + "\n")
    print("pickup", receipt["pickup"])


if __name__ == "__main__":
    study()
