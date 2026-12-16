"""Check the 115 lesson edit, the seven Factory buses and the sung hook."""
import csv
import json
import subprocess
from pathlib import Path

import numpy as np
import pyworld as pw
from scipy import signal
import soundfile as sf

from factory_angel import (BAR, BARS, BEAT, DURATION, LESSON, OUT, PASSES, PRE,
                           SR, START, STEM, VOC, original)
from factory_choir import LINES, RHYTHM
from factory_voices import ARCHIVE, TAKES

DIR = OUT/"checks"
BUSES = ("lead", "harmony", "piano", "bass", "drums", "m2w2", "air")
MASTER = OUT.parent / (STEM+".wav")


def lesson_offset():
    x = sf.read(ARCHIVE/(TAKES["lesson"][0]+".wav"))[0]
    track = original().mean(1)
    offsets = []
    for t in (1,5,9,13,17,21,24,26):
        a = t*SR
        clip = x[a:a+4*SR]
        start = a+LESSON-SR//2
        region = track[start:start+len(clip)+SR]
        corr = signal.correlate(region,clip,mode="valid",method="fft")
        offsets.append(int(np.argmax(abs(corr)))+start-a)
    if sum(abs(n-LESSON)<=3 for n in offsets)<6:
        raise ValueError(f"Recheck lesson timing {offsets}")
    return offsets


def exports():
    ref = sf.info(MASTER)
    assert (ref.samplerate,ref.frames,ref.channels,ref.subtype)==(SR,DURATION,2,"PCM_24")
    assert abs(3*BEAT-4*(60/115)) < 1e-9
    err = sf.read(OUT/"premaster.wav")[0]
    for name in BUSES:
        path = OUT/"stems"/(name+".flac")
        y, rate = sf.read(path)
        assert rate==SR and y.shape==(DURATION,2) and sf.info(path).subtype=="PCM_24"
        assert 0 < np.max(abs(y)) < 1
        err -= y
    peak = np.max(abs(err))
    assert peak < 1e-6
    return float(peak)


def hook_pitch(name):
    x, sr = sf.read(VOC/(name+".wav"),frames=SR*3)
    y = signal.resample_poly(x,1,2)
    f, t = pw.dio(y,sr//2,f0_floor=85,f0_ceil=850,frame_period=5.)
    f = pw.stonemask(y,f,t,sr//2)
    beats = (t-PRE)/BEAT
    pitches = []
    for b, note in zip([0,1,2],LINES[name][1]):
        tests = f[(beats>b+.17)&(beats<b+.62)&(f>0)]
        if not len(tests):
            raise ValueError((name,b))
        m = float(69+12*np.log2(np.median(tests)/440))
        if abs(m-note)>.46:
            raise ValueError((name,b,m,note))
        pitches.append(round(m,3))
    return pitches


def words_and_bars():
    bars = []
    for bar in range(BARS):
        a = START+bar*BAR
        bars.append({"n":bar+1,"t":a,"beats":[a+i*BEAT for i in range(4)]})
    # Provide a lyricline window for the entire first reading and its reprises.
    texts = "Factory cookie cutter personality we must break free from the states that we're in spinning away I hear a bird".split()
    first = [0,3,5,7,12,13,14,15,16,17,18,19,20,21,22,24,26,27,28,29]
    pre = [.15,.09,.08,.06,.06,.04,.09,.11,.08,.03,.15,.06,.05,.04,.205,.04,.01,.06,.02,.055]
    events = []
    for bar in PASSES:
        times = [START+bar*BAR+RHYTHM[i]*BEAT-offset for i,offset in zip(first,pre)]
        for word,a,z in zip(texts,times,times[1:]+[START+(bar+11.94)*BAR]):
            events.append(dict(text=word,fromMs=round(a*1000),toMs=round(z*1000)))
    (DIR/"bars.json").write_text(json.dumps(dict(bars=bars),indent=2)+"\n")
    (DIR/"readings.json").write_text(json.dumps(events,indent=2)+"\n")


def main():
    DIR.mkdir(exist_ok=True)
    proof = dict(premaster_max_error=exports(), lesson_lags=lesson_offset(),
                 hook_midi={name:hook_pitch(name) for name in ("lead","rise","descant")})
    words_and_bars()
    audit = Path(__file__).resolve().parents[2]/"bin/master-audit.mjs"
    data = subprocess.check_output(["node", str(audit), str(MASTER),
                                    str(MASTER.with_suffix(".mp3")), str(OUT/"decode-test.m4a")],
                                   text=True)
    (OUT/"audit.txt").write_text(data)
    rows = list(csv.DictReader(data.splitlines(),delimiter="\t"))
    if len(rows)!=3 or any(float(r["dBTP"]) > -2 or float(r["mono_loss"]) < -1.5
                           or float(r["phone_loss"]) < -5 for r in rows):
        raise ValueError(data)
    (OUT/"proof.json").write_text(json.dumps(proof,indent=2)+"\n")
    print(proof,flush=True)
    print(data)


if __name__=="__main__":
    main()
