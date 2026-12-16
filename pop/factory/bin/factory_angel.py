"""Factory v5. The singers count three and Music 2 Whistlegraph 2 counts four."""
import argparse
from functools import lru_cache
import json
import math
import os
from pathlib import Path

import numpy as np
from scipy import ndimage, signal
import soundfile as sf

from factory_choir import BAR, BEAT, LINES, OUT, PRE, VOC
from factory_harmony import KEYS, progression
from factory_parts import PARTS, SR, chop, frame, original
from factory_pop import db, ffmpeg, measure
from factory_voices import ARCHIVE, BANK, TAKES, fade, filt, level

PIANO = Path(os.environ.get("META_PIANO", Path.home()/".cache/ac/samples/meta-piano"))
START = .35
BARS = 56
DURATION = round((START+BARS*BAR)*SR)
PASSES = (0,16,36)
TITLE = "factory cookie cutter personality"
STEM = "factory-pop-v5"
LESSON = 1495577  # Lesson frame zero in the 48 kHz First Round bounce
BIRD = 22.035 + LESSON/SR - BAR*24


def read(path):
    y, sr = sf.read(path, dtype="float32")
    if sr != SR:
        raise ValueError(path)
    return y


def strength(x, target):
    return x * (target/max(np.std(x),1e-7))


def roll(x, dt):
    i = round(dt*SR)
    y = np.zeros_like(x)
    y[i:] = x[:-i]
    return y


@lru_cache(80)
def piano(m, vel):
    name = "C Cs D Ds E F Fs G Gs A As B".split()[m%12]+str(m//12-1)
    x = read(PIANO / f"INSPiano_Vel0{vel}_{name}_01.wav")[:4*SR]
    rms = np.std(x[:SR])
    return x * (.033 / rms)


@lru_cache(None)
def bass(m, dur):
    t = np.arange(round(dur*BEAT*SR))/SR
    p = 2*np.pi*440*2**((m-69)/12)*t + .33*(1-np.exp(-52*t))
    y = (np.sin(p) + .45*np.sin(2*p+.1) + .22*np.sin(3*p)
         + .16*np.sin(4*p)*np.exp(-t) + .13*np.sin(5*p)*np.exp(-5*t))
    y = np.tanh(.9*y) * (.59+.41*np.exp(-2.4*t))
    return fade(y,.023,.134)


def room(x, rt, wet, seed, predelay):
    """A filtered diffuse tail with discrete early wall reflections."""
    rng = np.random.default_rng(seed)
    t = np.arange(round(rt*SR))/SR
    y = np.zeros_like(x)
    mono = x.mean(axis=1)
    for i in range(2):
        ir = rng.normal(size=len(t))*np.exp(-6.908*t/rt)
        ir = filt(ir,[235,6800],"bandpass")
        ir *= np.clip(t/.043,0,1)
        ir /= np.linalg.norm(ir)
        for delay,g in zip([.003,.011,.026,.039],[.35,-.21,.19,.15]):
            ir[round((delay+rng.uniform(0,.006))*SR)] += g
        src = .61*x[:,i]+.39*mono
        tail = signal.oaconvolve(src,ir.astype("float32"))[:len(x)]
        y[:,i] = roll(tail,predelay)
    return strength(filt(y,[185,6700],"bandpass"),np.std(x)*wet).astype("float32")


def lesson(master):
    """Remove the correlated recording from the lesson before restoring it in stereo."""
    take = read(ARCHIVE/(TAKES["lesson"][0]+".wav")).astype(float)
    backing = master[LESSON:LESSON+len(take)].mean(axis=1)
    # Fit a short, regularized response to the teaching clip rather than
    # trying to gate out its clicks where they pass through the words.
    i,k = round(22.035*SR), round(30.1*SR)
    ref = backing[i:k]
    y = take[i:k]
    n = 96
    c = signal.correlate(ref,ref,method="fft")[len(ref)-1:len(ref)+n-1]
    cross = signal.correlate(y,ref,method="fft")[len(ref)-1-n//2:len(ref)-1+n//2]
    gram = c[np.abs(np.subtract.outer(np.arange(n),np.arange(n)))]
    kernel = np.linalg.solve(gram + np.eye(n)*.055*c[0], cross)
    clean = y - signal.fftconvolve(ref,kernel)[n//2:n//2+len(y)]
    print("lesson backing correlation",*(round(float(np.corrcoef(z,ref)[0,1]),3)
                                           for z in (y,clean)),flush=True)
    return fade(level(filt(clean,95)),.010,.037)


class Arrangement:
    def __init__(self):
        verse = progression()
        bridge = ["D9","Gmaj9","Em9","A11"]
        self.chart = verse+bridge+verse+bridge*2+verse+verse[:4]+["D6","G/D","D9","D9"]
        assert len(self.chart)==BARS
        self.parts = {name: np.zeros((DURATION,2),dtype="float32")
                      for name in ("lead","harmony","piano","bass","drums","m2w2","air")}
        self.mic = {name:read(VOC/(name+".wav"))
                    for name in (*LINES,"lead-end","alto-end","descant-end","rise-end")}
        self.hits = {p.stem:read(p) for p in (PARTS/"hits").glob("*.flac")}
        self.rng = np.random.default_rng(511)
        self.cues = []

    def add(self, part, bar, x, vol, pan=0, offset=0):
        i = round((START+bar*BAR+offset)*SR)
        k = min(DURATION, i+len(x))
        if i<0 or k<=i:
            raise ValueError((part,bar,i,k))
        if x.ndim==1:
            x = x[:,None]
        p = .25*np.pi*(1+pan)
        lr = np.sqrt(2)*np.array([np.cos(p),np.sin(p)])*vol
        self.parts[part][i:k] += x[:k-i]*lr

    def vocal(self, name, bar, volume, pan=0, a=0, b=36, lag=0, lead=False, lift=None):
        x = self.mic[name]
        i = round(a*BEAT*SR)
        k = round(b*BEAT*SR)
        y = x[i:k]
        if lift:
            beats, gain = np.array(lift).T
            y = y*np.interp(((np.arange(len(y))+i)/SR-PRE)/BEAT,beats,gain)
        y = fade(y, .012 if lead else .074, .066 if lead else .155)
        self.add("lead" if lead else "harmony",bar,y,volume,pan,lag+i/SR-PRE)
        self.cues.append(dict(singer=name,bar=bar,start=a,end=b,volume=volume,lag=lag,pan=pan))

    def choir(self):
        # Each performance opens up at a different point in the sentence.
        self.vocal("lead",0,.361,lead=True,
                   lift=[(0,1),(6.73,1),(8,.9),(11,.9),(12,1),(15,1.06),
                         (17.6,1.20),(22,1.23),(23.6,1),(35,1)])
        self.vocal("descant",0,.109,.42,lag=.021,
                   lift=[(0,.18),(1.73,.32),(2.42,1),(3.96,.82),(4.4,.13),
                         (8.6,.28),(9.74,.78),(11.53,.82),(12,.17),(14.87,.28),
                         (15.55,.95),(17.88,.17),(22,.42),(24,.92),(27,.76),(34,.62)])
        self.vocal("alto",0,.111,-.36,lag=.038,
                   lift=[(0,.25),(.8,.50),(2,.94),(3.8,.78),(4.36,.23),(8.82,.21),
                         (9.54,.79),(12,.24),(14.5,.21),(15.3,.95),(19,.59),(23,.37),(34,1)])
        self.vocal("low",0,.088,-.04,lag=.014,a=11.9,b=23.9)
        self.vocal("rise",0,.053,-.48,lag=.061,a=1.94,b=4.18)
        self.vocal("rise",12,.205,.13,lag=.022,b=4.19,lead=True)
        self.vocal("lead",12,.191,-.22,b=4.18)
        # Invert the two soloists. The falsetto steps out from underneath
        # the close singer, then hands the low line back on "a bird".
        self.vocal("lead",16,.157,-.23,lag=.023,
                   lift=[(0,1),(2.7,.97),(4.4,.60),(11,.62),(12,1),
                         (19,.86),(23,1.05),(24,.80),(27.25,.78),(28.39,1.54),(35,1.65)])
        self.vocal("rise",16,.266,.04,lead=True,
                   lift=[(0,.91),(3.61,.98),(5,1),(9,1),(11.94,1.04),
                         (18,1.16),(23,1),(26,.89),(28.1,.45),(35,.64)])
        self.vocal("low",16,.100,.32,lag=.029)
        self.vocal("descant",16,.073,.38,lag=.047,a=5.92)
        self.vocal("alto",16,.069,-.56,lag=.010,a=12)
        self.vocal("lead",36,.353,lead=True,
                   lift=[(0,1),(10,.98),(13,1.09),(18,1.24),(22,1.18),(24,1),(35,1)])
        self.vocal("descant",36,.123,.39,lag=.028)
        self.vocal("alto",36,.113,-.47,lag=.041)
        self.vocal("low",36,.077,.15,lag=.015)
        self.vocal("rise",36,.137,-.14,lag=.007,
                   lift=[(0,.74),(2.8,1.04),(7,.69),(15,1),(19,.71),
                         (23.66,.70),(24.1,1.21),(29,1.24),(35,.87)])
        self.vocal("lead",48,.311,b=11.98,lead=True)
        self.vocal("low",48,.113,.19,b=11.90,lag=.023)
        self.vocal("descant",48,.098,.39,b=11.92,lag=.016)
        self.vocal("rise",48,.095,-.25,b=11.93,lag=.04)
        self.vocal("lead-end",52,.258,b=6,lead=True)
        self.vocal("descant-end",52,.131,.36,b=6,lag=.013)
        self.vocal("alto-end",52,.111,-.26,b=6,lag=.022)
        self.vocal("rise-end",52,.072,-.41,b=6,lag=.049,
                   lift=[(0,.1),(1.94,.13),(2.7,.98),(4.87,1),(5.65,.34)])

    def keys(self):
        def piano_note(b, at, midi, dur, amp, vel=2, pan=0):
            key = piano(midi,vel)[:round(dur*BEAT*SR)]
            y = fade(key, .001, min(.47,dur*BEAT*.42))
            delay = at*BEAT+self.rng.uniform(-.011,.011)-.005
            self.add("piano",b,y,amp*self.rng.uniform(.90,1.03),pan,delay)

        for b, chord in enumerate(self.chart):
            if b in (29,30,31,32,33,55):
                continue
            root, *hand = KEYS[chord]
            soft = b<4 or b>=48 or 24<=b<28
            quiet = b in (12,13,14,15,28,34,35)
            peak = 36<=b<44
            gain = .87 if quiet else 1.16 if peak else 1.03
            if b==54:
                gain = .74
            amp = .094 if quiet else (.079 if soft else .141)
            if b not in (0,1,26,27,28,48,49,50,51,52,53,54):
                self.add("bass",b,bass(root,2.92 if b%4 in (1,3) else 2.27),amp)
                if not soft and not quiet and b%4 in (0,2):
                    self.add("bass",b+.75,bass(root+7,.67),amp*.69)
            # Keep the hand moving between the big three vocal pulses.
            piano_note(b,0,root+(12 if root<35 or soft else 0),3.8,.83*gain,2,-.1)
            piano_note(b,.025,hand[0],3.41,.58*gain,1,-.19)
            piano_note(b,.055,hand[1],2.48,.76*gain,2,-.13)
            if b not in (14,15,28,34):
                piano_note(b,.093,hand[3],2.43,.64*gain,1,.23)
            if b in (28,54):
                continue
            if b%4 in (0,3):
                piano_note(b,.72,hand[2],2,.64*gain,1,.12)
                piano_note(b,1.49,hand[4],1.99,.58*gain,2,.31)
                if b not in (0,11,27,47,53):
                    piano_note(b,2.52,hand[3],1.6,.48*gain,1,.15)
            else:
                piano_note(b,1.03,hand[4],1.74,.51*gain,2,.29)
                piano_note(b,1.73,hand[2],1.87,.73*gain,1,.10)
                piano_note(b,2.23,hand[1],1.74,.58*gain,2,-.09)
            if peak or 16<=b<24:
                piano_note(b,2.72,hand[(b+1)%3]+12,1.62,.44,2,.34)
        # A high piano replies to the title word. Last time it resolves by itself.
        for b in (3,7,11,15,19,23,27,35,39,43,47,51,53):
            phrase = (76,74,69) if b%8==3 else (71,69,64)
            for i,midi in enumerate(phrase):
                piano_note(b,1.63+i*.454,midi,1.655,.61-i*.073,1,(-.20,.16,.31)[i])

    def charlie(self):
        src = original()
        top = read(PARTS/"estimates/high.flac")
        keys = read(PARTS/"estimates/keys-and-room.flac")
        def motif(track, bar, offset, n, volume, low=5400, delay=0):
            x = filt(chop(track,offset,n), [105,low],"bandpass")
            self.add("m2w2",bar,fade(x,.001,.039),volume,offset=delay)
        # Leave physical space for the first word. The high 115 line comes
        # back, exposed, in bar 13. Bars 29-36 play the original lesson groove.
        motif(top,4,0,4,.58)
        motif(keys,8,24,4,.65,4100)
        motif(src,12,8,4,1.16,7000)
        motif(keys,16,24,8,.88)
        motif(top,20,0,4,.67)
        motif(src,24,0,4,.87,3900)
        self.add("m2w2",28,fade(chop(src,24,8),.0004,.044),.93)
        self.add("lead",28,lesson(src),.425,offset=BIRD)
        self.add("lead",34,read(BANK/"tweet.wav"),.27,-.12,.21)
        self.add("air",35,read(BANK/"chirp.wav"),.25,.25,.041)
        motif(src,36,8,8,.77)
        motif(keys,40,24,4,.49,4120)
        motif(keys,44,24,4,.86)
        motif(top,48,0,4,.83)
        self.add("air",54,read(BANK/"chirp.wav"),.30,.11,.11)
        self.add("air",54,read(BANK/"chirp.wav"),.11,-.42,.11+BEAT*.75)

    def kit(self):
        def hit(b, tick, name, amp, pan=0):
            self.add("drums", b+tick/4, self.hits[name], amp, pan, -.002)
        for b in range(4,48):
            if 24<=b<36 or b==11 or b==15:
                continue
            light = b<16 or 44<=b<48
            amp = .41 if light else (.63 if b<36 else .685)
            hit(b,0,"kick",amp)
            if b%2==0:
                hit(b,3,"kick",amp*.75)
            elif not light and b%4!=3:
                hit(b,.5,"kick",amp*.57)
                hit(b,1,"kick",amp*.83)
            hit(b,2,"snap",amp*.61,.09)
            if not light:
                hit(b,2,"snare",amp*.48,-.07)
                for j in range(8):
                    a = [.065,.118,.071,.137,.025,.121,.07,.116][j]
                    if b%4==3 and j>4:
                        break
                    hit(b,j*.5,"hat",a*self.rng.uniform(.73,1.1),.26*(-1)**j)
            elif b%2==0:
                for j in (1,3,5,7):
                    hit(b,j*.5,"hat",.081,.26)

    def finish(self):
        p = self.parts
        p["lead"] = filt(p["lead"],91).astype("float32")
        p["harmony"] = filt(p["harmony"],[155,8200],"bandpass").astype("float32")
        p["piano"] = filt(p["piano"],[72,8700],"bandpass").astype("float32")
        p["m2w2"] = filt(p["m2w2"],27).astype("float32")
        for k in ("lead","harmony"):
            x = p[k]
            # Smooth the extra level of sustained vowels rather than ducking breaths.
            e = ndimage.uniform_filter1d(np.mean(x*x,axis=1),round(.13*SR))
            x *= np.minimum(1.17, (.083/(.006+np.sqrt(e.clip(0))))**.47)[:,None]
        # Let the two /k/ closures through the piano and the bell answer.
        for bar in (*PASSES,48):
            a = round((START+bar*BAR)*SR)
            z = a + round(12*BEAT*SR)
            t = np.arange(z-a)/(SR*BEAT)
            gate = np.interp(t,[3.71,4.08,6.22,6.91,9.77,11.63],[0,1,1,.66,.38,0])[:,None]
            for lane, amount in (("harmony",-.26),("m2w2",-.36),("piano",-.12)):
                p[lane][a:z] *= 1+amount*gate
            head = p["lead"][a:z]
            bright = signal.sosfiltfilt(signal.butter(2,[2050,6950],btype="bandpass",
                                                      fs=SR,output="sos"),head,axis=0)
            head += (.32*bright+.092*head)*gate
        # Put reflections on their own return so the tracks can be remixed dry.
        early = roll(p["lead"][:,::-1],.75*BEAT)*.079
        early += roll(p["harmony"][:,::-1],1.5*BEAT)*.117
        p["air"] += filt(early,[295,4100],"bandpass")
        p["air"] += room(p["lead"]+p["harmony"]*1.46,3.48,.39,115,.053)
        p["air"] += room(p["piano"]+.43*p["m2w2"],2.61,.34,218,.019)
        p["air"] += room(p["air"],3.8,.28,204,.04)
        # Each pass grows towards "free". Pull back to the single pencil
        # immediately before the lesson and let the last chord trail off.
        marks = [0,3.7,4.4,7,11,12,15.6,16,20,23,24,26.5,27.92,28,34,35.8,
                 36,40,43.6,46.2,47.8,48.2,51,52,54.5]
        levels = [-4.75,-4.4,-2.75,-1.8,-1.4,-.65,-.85,-.3,.15,0,-2.1,-5.05,-5.2,
                  -.7,-.6,-.4,.7,1.05,.55,.25,0,-1.8,-3.9,-5.15,-6.1]
        dynamics = db(np.interp((np.arange(DURATION)/SR-START)/BAR,marks,levels))[:,None]
        for key,x in p.items():
            x *= dynamics
            p[key] = fade(x,.046,1.33)
            print(key, "rms / peak", round(float(np.std(p[key])),4),
                  round(float(np.max(abs(p[key]))),4), flush=True)
        premaster = sum(p.values())
        if not np.isfinite(premaster).all():
            raise ValueError("nonfinite samples")
        sf.write(OUT/"premaster.wav",premaster,SR,subtype="FLOAT")
        info = dict(song=TITLE, bar_seconds=BAR, downbeat=START, bpm=60/BEAT,
                    backing_bpm=115, lesson_frame_offset=LESSON, chart=self.chart, vocals=self.cues)
        (OUT/"score.json").write_text(json.dumps(info,indent=2)+"\n")
        stem_dir = OUT/"stems"
        stem_dir.mkdir(exist_ok=True)
        for key,x in p.items():
            if np.max(abs(x)) >= 1:
                raise ValueError(f"over in {key}")
            sf.write(stem_dir/(key+".flac"),x,SR,subtype="PCM_24")
        print("Premaster",len(premaster)/SR,flush=True)

    def render(self):
        self.choir()
        self.keys()
        self.charlie()
        self.kit()
        self.finish()


def write_lyrics():
    cues = []
    hook = "Factory cookie cutter personality"
    for b in PASSES:
        t = START+b*BAR
        cues.extend([(t-.153,hook),
                     (t+12*BEAT-.099,"We must break free from the states that we're in"),
                     (t+24*BEAT-.204,"Spinning away"),(t+28.5*BEAT-.056,"I hear a bird")])
    cues.extend([(START+12*BAR-.14,"Factory"),(START+13.5*BAR,""),
                 (START+28*BAR,""),(START+28*BAR+BIRD,"I hear a bird, a bird, a bird, a bird"),
                 (START+28*BAR+BIRD+8.08,""),(START+34*BAR+.21,"Tweet, tweet"),
                 (START+35*BAR,""),(START+48*BAR-.14,hook),
                 (START+52*BAR-.14,"Factory"),(START+54*BAR,"")])
    data = [f"[ti:{TITLE}]", "[ar:Whistlegraph Dot Org]"]
    for t, text in sorted(cues):
        minute, tick = divmod(round(t*100),6000)
        data.append(f"[{minute:02d}:{tick/100:05.2f}]{text}")
    (OUT.parent/(STEM+".lrc")).write_text("\n".join(data)+"\n")


def master(target):
    mix = OUT/"premaster.wav"
    path = OUT.parent/(STEM+".wav")
    gain = target - measure(mix)["I"] + .50
    chain = [f"volume={gain:.3f}dB","aresample=192000","asoftclip=type=tanh:threshold=0.95",
             f"alimiter=limit={db(-3.38):.7f}:attack=5:release=85:level=disabled:latency=1",
             "aresample=48000",f"atrim=end_sample={DURATION}"]
    tags = ["-metadata",f"title={TITLE} (v5)","-metadata","artist=Whistlegraph Dot Org"]
    ffmpeg("-i",mix,"-af",",".join(chain),"-c:a","pcm_s24le",*tags,path)
    if sf.info(path).frames != DURATION:
        raise ValueError("trim mismatch")
    ffmpeg("-i",path,"-c:a","libmp3lame","-b:a","320k",*tags,path.with_suffix(".mp3"))
    ffmpeg("-i",path,"-c:a","aac","-b:a","256k",OUT/"decode-test.m4a")
    report = {"chain":chain,"master":measure(path)}
    (OUT/"master.json").write_text(json.dumps(report,indent=2)+"\n")
    write_lyrics()


if __name__=="__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("--remaster",action="store_true")
    cli.add_argument("--target",type=float,default=-11.85)
    opt = cli.parse_args()
    if not opt.remaster:
        Arrangement().render()
    master(opt.target)
