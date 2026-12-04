"""Comp registered Whistlegraph performances and export the corresponding original word samples."""
import csv
import json
import re
from pathlib import Path

import numpy as np
import soundfile as sf

BASE = "7427025009693986079"
CLASSIC = "7311159624588070175"
# In-context phrase comparisons resolved these four cuts. In particular,
# the classic "flapping" carries its initial fricative through the octave.
PREFERRED_TAKE = {"i'm": BASE, "flapping": CLASSIC, "just": BASE, "put": CLASSIC}
LANE = Path(__file__).resolve().parents[1]
OUT = LANE / "out"
ARCHIVE = LANE.parents[1] / "toolchain/whistlegraph/downloads"
CACHE = Path.home() / ".cache/ac/imab/sep/htdemucs"


def load(path):
    return json.loads(path.read_text())


def original_words(take):
    return load(ARCHIVE / f"whistlegraph-{take}.syllnote.json")["words"]


def matching(words, text, occurrence):
    found = [w for w in words if re.sub("[^a-z']", "", w["text"].lower()) == text]
    return found[occurrence] if occurrence < len(found) else None


def loudness(x):
    return np.sqrt(np.mean(x ** 2) + 1e-12)


def comp(audio, rate, fitted, old, work, reference):
    bank = work / "Jeffrey word samples"
    bank.mkdir(exist_ok=True)
    lead = reference["take"]
    donors = {}
    for take in [lead] + [s["take"] for s in load(LANE / "vocal-sets.json")["sets"]]:
        stem = OUT / ("imab-aesthetivox.wav" if take == lead else f"imab-set-{take}.wav")
        y, sr = sf.read(stem)
        if sr != rate or y.ndim != 1:
            raise ValueError(f"unexpected format for {stem}")
        notes = load(Path(str(stem) + ".notecheck.json"))["rows"]
        words = reference["words"] if take == lead else load(OUT / f"imab-set-{take}-words.json")
        donors[take] = (y, notes, words, original_words(take))

    samples, rows, manifest = [], [], []
    cursor = length = 0
    previous = None
    def export(take, text, occurrence):
        raw = matching(donors[take][3], text, occurrence)
        if raw is None:
            raise ValueError(f"missing original {text} in {take}")
        name = f"{len(manifest)+1:02d} {text}.wav"
        with sf.SoundFile(CACHE / f"whistlegraph-{take}" / "vocals.wav") as stem:
            begin = round(stem.samplerate * raw["fromMs"] / 1000)
            end = round(stem.samplerate * raw["toMs"] / 1000)
            stem.seek(begin)
            word = stem.read(end - begin, always_2d=True).mean(axis=1)
            if len(word) == 0 or loudness(word) < 1e-5:
                raise ValueError(f"empty original {text} in {take}")
            sf.write(bank / name, word, stem.samplerate, subtype="PCM_24")
        manifest.append([name, take, raw["fromMs"], raw["toMs"], f"https://whistlegraph.org/post/{take}"])

    for wi, w in enumerate(reference["words"]):
        text = w["text"]
        occurrence = sum(z["text"] == text for z in reference["words"][:wi])
        idx = [i for i,s in enumerate(old) if s["wi"] == wi]
        base = [fitted[i] for i in idx]
        labels = [s["label"] for s in base]
        pitches = [s["note"] for s in base]
        wanted = np.array([(old[i]["toMs"] - old[i]["fromMs"]) / 1000 for i in idx])
        lo = 0 if wi == 0 else round(rate * base[0]["t"])
        hi = round(rate * (base[-1]["t"] + base[-1]["dur"]))
        if idx[-1] + 1 < len(fitted):
            hi = min(hi, round(rate * fitted[idx[-1]+1]["t"]))
        options = []
        for take, (y, notes, words, originals) in donors.items():
            if text in PREFERRED_TAKE and PREFERRED_TAKE[text] != take:
                continue
            word = matching(words, text, occurrence)
            if word is None or word.get("valid") is False or matching(originals, text, occurrence) is None:
                continue
            for j in range(len(notes)-len(idx)+1):
                n = notes[j:j+len(idx)]
                if [v["label"] for v in n] != labels or [v["note"] for v in n] != pitches:
                    continue
                if take != lead and abs(n[0]["t"] - word["fromMs"]/1000) > .08:
                    continue
                if not all(v["hit"] for v in n):
                    continue
                a = round(rate * n[0]["t"])
                b = round(rate * (n[-1]["t"] + n[-1]["dur"]))
                if take == BASE:
                    a, b = lo, hi
                clip = y[a:b]
                if len(clip) < .06 * rate or loudness(clip) < .003:
                    continue
                env = np.sqrt(np.mean(clip[:len(clip)//240*240].reshape(-1,240)**2, axis=1))
                # Prefer an intact, pitched word that already fits its destination.
                # Penalize large internal stretches and largely empty windows.
                mismatch = np.abs(np.log(np.array([v["dur"] for v in n]) / wanted))
                cost = mismatch.mean() + .35*mismatch.max() + .45*np.mean(env < env.max()*.06)
                if take == previous:
                    cost -= .06
                options.append((cost,take,n,a,b))
        if not options:
            options.append((0,BASE,base,lo,hi))
        _,take,notes,a,b = min(options,key=lambda z:z[0])
        clip = donors[take][0][a:b].copy()
        gap = audio[cursor:lo].copy()
        # The unscored "it's" lives in the original performance between guys and just.
        if text == "just":
            export(BASE,"it's",0)
        if take != BASE:
            clip *= np.clip(loudness(audio[lo:hi])/loudness(clip), .65, 1.55)
        ramp = min(round(.003 * rate),len(clip)//2)
        clip[:ramp] *= np.linspace(0,1,ramp)
        clip[-ramp:] *= np.linspace(1,0,ramp)
        if len(gap) > 2*ramp:
            gap[:ramp] *= np.linspace(0,1,ramp)
            gap[-ramp:] *= np.linspace(1,0,ramp)
        samples.extend((gap,clip))
        length += len(gap)
        for n in notes:
            rows.append(dict(label=n["label"], note=n["note"], t=(length-a)/rate+n["t"], dur=n["dur"]))
        length += len(clip)
        cursor = hi
        previous = take
        export(take,text,occurrence)
    samples.append(audio[cursor:])
    with (bank / "sources.csv").open("w") as out:
        writer = csv.writer(out)
        writer.writerow(["word sample","performance","original start ms","original end ms","archive"])
        writer.writerows(manifest)
    print("Jeffrey word selections:", [(r[0],r[1]) for r in manifest], flush=True)
    return np.concatenate(samples), rows
