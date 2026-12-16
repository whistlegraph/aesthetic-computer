"""Factory v6. Chamber score over Charlie's Music 2 Whistlegraph 2 multitracks."""
import argparse
from functools import lru_cache
import hashlib
import json
import math
import os
from pathlib import Path

import numpy as np
import soundfile as sf
from scipy import signal, ndimage

from factory_angel import read, room, roll
from factory_instruments import LIB
from factory_phrasing import PRE, SINGERS
from factory_pop import db, ffmpeg, measure
from factory_reprise import (CHORDS, CHECKS, END, GRID, MELODY, OFFS, OUT, SETTINGS,
                             TITLE, TRIO, WORDS, election)
from factory_voices import ARCHIVE, SR, TAKES, fade, field, filt

ALBUM = Path(os.environ.get("FACTORY_MUSIC",Path.home()/".cache/ac/whistlegraph/m2w2"))
FIRST = .40
STEM = "factory-pop-v6"
BARS = 36
Q = 60/82
N = round((FIRST+4*Q*BARS)*SR)
PASSES = (0,10,24)
SOURCE = {
    "main synth":"be9c1c6fd39384007eb647980bf02f40689066a381316fe12c520a7a0fcc8cb0",
    "countersynth":"d70e7e78fd7ad451a557019578613dd0d6cabf25df4ef58483604b4c31f6e0d3",
    "effect synth":"2e5920b21770e908bf168306b5c6f9dd4500da6b7852366fc753ded280e77655",
    "neeeegwwww":"e940086a0051475c5a339fa2413d10c61b787b5d99136ab83e34dbadeef9496a",
    "woooooo":"0b5214a6ff87beeba6825e30d1d045749d4e189f4f5b4f637be562254ff34176",
    "mini piano student butterfly":"153b0f25864c0afda58b16278b60d290af7025e55b5fbe94e12210f37d4995bb",
    "synth pluc":"f4d0989866ca3a39466a764064c01bf140655c5d8f15b65512dc0edc556837c8",
}
PAN = {"violin":-.40,"viola":.13,"cello":.33,"pizz":.25,"harp":-.25,
       "flute":.24,"clarinet":-.12,"glock":.49}
SECTIONS = {"violin":"strings","viola":"strings","cello":"strings","pizz":"pizzicato",
            "flute":"winds","clarinet":"winds","harp":"harp","glock":"harp"}
SHORT = ("harp","glock","pizz")


@lru_cache(1)
def patches():
    return json.loads((LIB/"roots.json").read_text())


@lru_cache(64)
def key(inst,midi,rr):
    # Trim the quiet head to a known cue. Compensate for the time the
    # bow or breath takes to arrive, preserving the noise of the attack.
    rows = patches()[inst]
    choices = sorted(rows,key=lambda row:abs(row["midi"]-midi))
    row = choices[(rr%2) if inst=="pizz" else 0]
    y,r = sf.read(LIB/row["file"],always_2d=True,frames=5*48000,dtype="float32")
    if y.shape[1]==1:
        y = y.repeat(2,axis=1)
    ratio = 440*2**((midi-69)/12)/row["hz"]
    factor = round(r*ratio*320/SR)
    x = signal.resample_poly(y,320,factor,axis=0)
    x = filt(x,42 if midi<48 else 74)
    if inst=="pizz":
        x = signal.sosfilt(signal.iirfilter(2,[89,96],btype="bandstop",fs=SR,output="sos"),x,axis=0)
    block = 240
    rms = np.mean(x[:len(x)//block*block].reshape(-1,block*2)**2,1)**.5
    ref = np.max(rms[:150])
    start = np.argmax(rms>.023*ref)
    cue = np.argmax(rms>.42*ref)
    start = max(start-2,cue-(6 if inst in SHORT else 24),0)
    x = x[block*start:]
    offset = min(.10,max(0,(cue-start)*block/SR))
    if inst in SHORT:
        scale = min(.84/np.max(abs(x)),.112/np.std(x[:10000]))
    else:
        scale = min(.84/np.max(abs(x)),.105/np.std(x[:33000]))
    return (x*scale).astype("float32"),offset


@lru_cache(9)
def record(name):
    folder = "Second Round/170 cmin" if name in ("mini piano student butterfly","synth pluc") else \
             "Unpacked/Dmin 164bpm no drums synth ballad"
    path, = list((ALBUM/folder).rglob(name+".wav"))
    if hashlib.sha256(path.read_bytes()).hexdigest()!=SOURCE[name]:
        raise ValueError(f"Check the source edit of {name}")
    return read(path)


def accents(y,target):
    return y*min(target/max(1e-7,np.std(y)),.79/np.max(abs(y)))


class Score:
    def __init__(self,session="16",bars=BARS):
        self.section = session
        self.q = 60/SETTINGS[session][1]
        self.length = round((FIRST+4*self.q*bars)*SR)
        self.changes = election() if session=="16" else SETTINGS[session][2].split()
        self.data = {name:np.zeros((self.length,2),dtype="float32")
                     for name in ("voices","harmony","strings","pizzicato","winds",
                                  "harp","m2w2","bass","melody","hall","vocal-hall")}
        self.rng = np.random.default_rng(164)
        self.notes = []
        self.credits = []

    def place(self, name, beat, x, gain, pan=0, lag=0):
        s = round((FIRST+self.q*beat+lag)*SR)
        z = min(self.length,s+len(x))
        if s<0 or s>=z:
            raise ValueError((name,beat,s,z))
        a = (1+pan)*math.pi/4
        if x.ndim==1:
            x = x[:,None]
        self.data[name][s:z] += x[:z-s]*np.array([np.cos(a),np.sin(a)])*(math.sqrt(2)*gain)

    def play(self, name, beat, midi, dur, gain, pan=None, feature=False):
        x, off = key(name,int(midi),len(self.notes)%2)
        short = name in SHORT
        end = dur*self.q+(.09 if short else .156)+off
        y = x[:round(end*SR)]
        release = min(len(y)/SR*.45,.62 if short else .254)
        y = fade(y,.001 if short else .021,release)
        if not short:
            # Shape the line rather than holding one static level to key-up.
            y *= np.interp(np.arange(len(y))/len(y),[0,.14,.58,.93,1],
                           [.78,.91,1.045,.89,.77])[:,None]
        offset = -off+self.rng.uniform(-.012,.012)
        volume = gain*self.rng.uniform(.945,1.035)
        self.place("melody" if feature else SECTIONS[name],beat,y,volume,
                   PAN[name] if pan is None else pan,offset)
        self.notes.append(dict(beat=float(beat),midi=int(midi),dur=float(dur),instrument=name,
                               gain=round(volume,4),offset=round(offset,5),feature=feature))

    def sing(self, name, at, vol, pan=0, start=0., stop=28.43, lag=0, dynamics=None, lead=False):
        x = read(SINGERS/(name+".wav"))
        lo = round(start*self.q*SR)
        z = round((stop*self.q+PRE)*SR)
        x = fade(x[lo:z],.018,.068)
        if dynamics:
            b, g = np.array(dynamics).T
            x *= np.interp(((np.arange(len(x))+lo)/SR-PRE)/self.q,b,g)
        self.place("voices" if lead else "harmony",at,x,vol,pan,lo/SR-PRE+lag)
        self.credits.append(dict(singer=name,origin=at,first=start,last=stop,lag=lag,lead=lead))

    def theme(self, at, soloist, first, last, scale, octave=12, lag=0):
        for i in range(first,last):
            span = OFFS[i]-GRID[i]
            long = span>.61
            if soloist in SHORT:
                span = min(2.04,span+(.69 if long else .41))
            else:
                span += .018 if long else .046
            weight = 1 if i in (0,2,3,5,7,10,12,14,15,18,21,22,25,27,29) else .76
            self.play(soloist,at+GRID[i]+lag,int(MELODY[i])+octave,span,scale*weight,feature=True)

    def quote(self, name, at, begin, dur, amp, pan=0, low=7900, edges=(.021,.122)):
        # Source clock in half-time beats. All track 16 excerpts play at
        # their recorded speed, including the little slide into each note.
        n = round(dur*self.q*SR)
        i = round(begin*self.q*SR)
        x = record(name)[i:i+n]
        if len(x)!=n:
            raise ValueError((name,at,begin,dur))
        y = filt(x,[67,low],"bandpass")
        self.place("m2w2",at,fade(y,*edges),amp,pan)
        self.credits.append(dict(stem=name,beat=at,fromFrame=i,frames=n,level=amp))

    def miniature(self):
        # Session 09's first three piano stabs are C, Ab and Bb. Transpose
        # each +2 semitones independently, leaving its dampers audible.
        full = record("mini piano student butterfly")
        for i,h in enumerate(self.changes):
            j,k = {"D":(0,1.48),"B":(1.50,3.992),"C":(4,5.48),"G":(1.50,3.992)}[h[0]]
            x = full[round(self.q*j*SR):round(self.q*k*SR)]
            y = signal.resample_poly(x,340,321,axis=0) if h[0]=="G" else signal.resample_poly(x,303,340,axis=0)
            y = fade(y[:round(self.q*2*SR)],.001,.14)
            self.place("m2w2",2*i,accents(y,.060),.90)
        self.sing("trio09",0,.383,lead=True)
        self.theme(0,"clarinet",0,12,.32)
        self.theme(0,"pizz",12,22,.36)
        self.theme(0,"flute",22,30,.31,24)
        for i,keyname in enumerate(self.changes):
            root,b,c,d,e = CHORDS[keyname]
            self.play("harp",i*2+.48,d,1.1,.16)
            self.play("harp",i*2+1.465,e,1,.16)
            self.play("cello",i*2,root+12,1.91,.21)
            if i%2:
                self.play("violin",i*2,e,1.97,.21)
        self.theme(28,"clarinet",0,3,.36)
        self.theme(29.1,"harp",0,3,.30,24)
        reply = record("synth pluc")[round(32*self.q*SR):round(36.5*self.q*SR)]
        reply = signal.resample_poly(reply,303,340,axis=0)
        self.place("m2w2",28,fade(accents(reply,.031),.002,.359),1,-.13)

    def singers(self):
        # The only time remapping on the group is the beat map. The solo
        # borrows the group's octave above. The closing reading joins them.
        self.sing("trio",0,.383,lead=True)
        self.sing("upper",0,.071,.38,lag=.026,
                  dynamics=[(0,.03),(1.12,.24),(1.65,.82),(2.43,.10),(5.8,.085),
                            (6.21,1),(7.9,.11),(9.92,.11),(11.47,.91),(12.29,.15),
                            (17.8,.05),(19,.55),(22,.1),(24.5,.16),(26,.78)])
        self.sing("solo",40,.398,lead=True)
        self.sing("inside",40,.097,-.30,lag=.026,
                  dynamics=[(0,.14),(2.35,.66),(3.5,.38),(6.2,.84),(8,.3),
                            (12,.96),(18,.27),(21,1),(26,.57)])
        self.sing("high",40,.083,.35,lag=.016,start=7.95,
                  dynamics=[(8,.4),(10.9,.89),(12.43,.62),(17,.23),(22,1),(27,.93)])
        self.sing("upper",40,.081,.41,lag=.043,start=17.9)
        self.sing("trio",96,.385,lead=True)
        self.sing("solo",96,.116,-.19,lag=.022,
                  dynamics=[(0,.62),(1.72,.95),(2.38,.45),(6.6,.7),(7.34,.16),
                            (8,.82),(12.9,.8),(17.87,.4),(18.1,1.06),(27,1)])
        self.sing("inside",96,.074,-.43,lag=.04)
        self.sing("upper",96,.110,.29,lag=.017,
                  dynamics=[(0,.6),(1.14,.93),(2.47,.34),(6,1.14),(8,.54),
                            (11,.98),(17.77,.32),(22,1.06),(28,1.05)])
        # Give the bird to the one singer after the group leaves.
        self.sing("solo",128-GRID[26],.289,start=21.695,lead=True)
        self.sing("upper",128-GRID[26],.068,-.31,start=22.73,lag=.029)

    def foundation(self, at, m, dur, amp):
        t = np.arange(round(dur*self.q*SR))/SR
        p = 2*np.pi*440*2**((m-69)/12)*t+.13*(1-np.exp(-47*t))
        x = np.sin(p)+.37*np.sin(2*p)+.14*np.sin(3*p)+.093*np.sin(5*p)*np.exp(-1.6*t)
        y = np.tanh(x*1.34)*(.54+.46*np.exp(-1.89*t))
        self.place("bass",at,fade(y,.048,.175),amp)

    def harmony(self, at, changes, texture):
        """Score by half-bar. Sustain by changing bows, let the harp cross the gap."""
        amount = [1,.94,1.03,1.14,.78][texture]
        for i,name in enumerate(changes):
            b = at+i*2
            root,a,k,c,d = CHORDS[name]
            pickup = b+.012
            weight = amount * (.87 if i%2 else 1)
            # The inhale and the first "I" have their own space.
            if i in (8,11) and texture in (0,1,3):
                weight *= .47
            if i==8 and texture!=2:
                continue
            if texture==4:
                weight *= max(.44,1-i*.081)
            if i%2==0 or texture in (2,3):
                self.play("cello",pickup,root+12,1.88,.343*weight)
            else:
                self.play("cello",pickup,a,1.78,.252*weight)
            if (i>0 or texture!=0) and texture!=4:
                self.foundation(b,root,1.98,weight*(.093 if texture in (1,3) else .078))
            if texture==3 or (texture!=1 and i%2==0):
                self.play("viola",b+.055,k,1.88,.224*weight)
            if texture in (2,3) or i%2==1:
                # An answering high line, clear of the changing voice.
                self.play("violin",b+.071,d,1.94,.242*weight)
            if texture!=0 or i>0:
                self.play("harp",b+.019,root+12,2.28,.278*weight)
            if i%4 in (0,3):
                self.play("harp",b+.52,c,1.63,.194*weight)
                self.play("harp",b+1.01,d,1.87,.174*weight)
                if texture in (1,3):
                    self.play("harp",b+1.51,k+12,1.36,.14*weight)
            else:
                self.play("harp",b+.735,k,1.52,.176*weight)
                self.play("harp",b+1.425,c,1.36,.214*weight)
            if texture in (1,2,3):
                self.play("pizz",b,root+12,1.03,.355*weight)
                if i%2 and i not in (7,11):
                    self.play("pizz",b+.995,a,1,.261*weight)
                    self.play("pizz",b+1.502,k,.673,.18*weight)

    def melody(self):
        # Every sung syllable is on an instrument. The wind players exchange
        # the line at breaths. Last time the bows and winds play in octaves.
        for b,names,volumes in [
            (0,("clarinet","pizz","flute","clarinet"),(.365,.355,.288,.316)),
            (40,("harp","clarinet","viola","flute"),(.379,.347,.357,.263)),
            (96,("violin","viola","flute","cello"),(.413,.422,.316,.404))]:
            for (i,j),inst,amp in zip([(0,12),(12,22),(22,26),(26,30)],names,volumes):
                self.theme(b,inst,i,j,amp,24 if inst=="flute" else 12)
        self.theme(0,"harp",0,3,.326,24)
        self.theme(0,"flute",10,12,.14,24)
        self.theme(0,"viola",12,22,.255,12,lag=.045)
        self.theme(0,"violin",14,16,.179,24,lag=.103)
        self.theme(40,"violin",7,12,.239,12)
        self.theme(96,"clarinet",0,12,.278,12)
        self.theme(96,"harp",12,22,.292,24)
        self.theme(96,"violin",22,30,.312,24)
        self.theme(128-GRID[26],"clarinet",26,30,.355)
        # An instrumental reading. The next player catches the same three
        # notes one beat later, while the first finishes "cookie cutter".
        self.theme(72,"viola",0,12,.60)
        self.theme(72,"clarinet",0,12,.338)
        self.theme(73.11,"flute",0,3,.337,24)
        self.theme(72,"cello",12,22,.506)
        self.theme(72,"flute",12,22,.408,24)
        self.theme(72,"violin",22,28,.462,24)
        self.theme(72,"harp",22,28,.354,12)
        self.theme(72,"clarinet",26,28,.311,12)
        self.theme(135.6,"harp",0,3,.32,24)
        self.theme(136.43,"flute",0,3,.249,24)
        for at,m in [(2.22,86),(6.15,91),(32,82),(39.03,86),(51.16,86),
                     (72,86),(77.99,91),(90,88),(97.13,86),(110.48,81),(133.16,82)]:
            self.play("glock",at,m,1.39,.078 if at<32 else .101,-.25)

    def ballad(self):
        # Keep Charlie's four-note bass descent intact on the introductions.
        # Lift out the synth on the singer's change of key and on the breath.
        for at, gain in [(0,.193),(96,.242)]:
            self.quote("main synth",at,0,7.99,gain,low=7200)
            self.quote("main synth",at+8,8,5.94,gain*.85)
            self.quote("main synth",at+20,0,7.994,gain*.95)
        # The ribbon is an answer to the long Bb of "bird".
        self.quote("countersynth",25.78,16,4.0,.171,.18)
        self.quote("main synth",28,4,4,.18)
        self.quote("main synth",32,16,8,.289)
        self.quote("countersynth",32,16,8,.387,.06)
        self.quote("effect synth",32,32,1.79,.54,.33,10500,(.002,.042))
        self.quote("neeeegwwww",36,36,3.9,.472,-.25)
        self.quote("main synth",40,0,4,.126)
        self.quote("main synth",48,0,6,.148)
        self.quote("woooooo",68,40,3.88,.199,.19,4100,(.27,.75))
        self.quote("countersynth",65.73,16,4.09,.203,.16)
        self.quote("effect synth",68,32,1.73,.66,.25)
        self.quote("main synth",68,0,10,.185)
        self.quote("main synth",80,0,6,.206)
        self.quote("countersynth",88,16,8,.367,-.02)
        self.quote("main synth",88,16,8,.28)
        self.quote("countersynth",96,16,8,.186,-.24)
        self.quote("countersynth",121.75,16,6.175,.301,.15)
        self.quote("main synth",124,0,7.942,.243)
        self.quote("effect synth",134.81,32,1.72,.541,.31,10000,(.002,.24))
        self.quote("main synth",136,0,1.99,.19,low=4200,edges=(.122,.44))

    def coda(self):
        post = read(ARCHIVE/(TAKES["chirp"][0]+".wav"))
        call = field(post[round(15.23*SR):round(16.07*SR)])
        self.place("winds",135.50,call,.201,-.30)
        self.place("winds",139.85,call,.134,.39)
        self.play("cello",136,46,4.65,.31)
        self.play("viola",136.15,62,3.86,.183)
        self.play("violin",137.60,65,2.17,.154)
        for i,m in enumerate([46,53,62,65,72,77]):
            self.play("harp",136.98+i*.166,m,4.21,.243-i*.023)

    def full(self):
        self.singers()
        for i, bar in enumerate(PASSES):
            self.harmony(bar*4,self.changes[:14],(0,1,3)[i])
        self.harmony(32,["Bbmaj9","Dm/A","Gm9","Gsus2"],2)
        self.harmony(68,["Bbmaj9","Dm/A"],2)
        self.harmony(72,self.changes[:8]+["Bbmaj9","Dm/A","Gm9","Gsus2"],2)
        self.harmony(124,["Bbmaj9","Dm/A","F/A","Dm/A","Bbmaj9","Gm9"],4)
        self.melody()
        self.ballad()
        self.coda()

    def mix(self):
        p = self.data
        p["voices"] = filt(p["voices"],89).astype("float32")
        p["harmony"] = filt(p["harmony"],[140,7900],"bandpass").astype("float32")
        for k in ("voices","harmony"):
            x = p[k]
            env = np.sqrt(ndimage.uniform_filter1d(np.mean(x*x,1),round(.14*SR)).clip(0))
            x *= np.minimum(1.14,(.094/(.006+env))**.377)[:,None]
        p["voices"] += .123*filt(p["voices"],3100)
        p["harmony"] *= 1.18
        p["m2w2"] = filt(p["m2w2"],82).astype("float32")
        p["melody"] *= 1.065
        # Retain the positions of the players without losing the centre
        # of the wider section recordings on a single loudspeaker.
        for part in ("melody","strings","m2w2"):
            x = p[part]
            side = .5*(x[:,0]-x[:,1])
            x[:,0] -= .17*side
            x[:,1] += .17*side
        if self.section=="16":
            # Dampen the finger tap immediately after the trio's final /d/.
            for b in (0,96):
                i = round((FIRST+(b+27.71)*self.q)*SR)
                j = round((FIRST+(b+28.31)*self.q)*SR)
                p["voices"][i:j] = fade(p["voices"][i:j],0,(j-i)/SR)
        # Keep two independent returns for a clean instrumental export.
        voices = p["voices"]+1.41*p["harmony"]
        p["vocal-hall"] += room(voices,3.35,.351,316,.057)
        p["vocal-hall"] += filt(roll(voices[:,::-1],.75*self.q),[290,4850],"bandpass")*.060
        orchestral = p["strings"]*.88+p["harp"]+p["melody"]*1.1+p["pizzicato"]+p["winds"]
        p["hall"] += room(orchestral+.52*p["m2w2"],2.94,.337,164,.021)
        p["hall"] += room(p["m2w2"]+p["winds"],3.43,.236,96,.042)
        if self.section=="16":
            marks = [0,3,5,7.05,8,9.73,10,13.8,14.65,16.8,17.42,18.7,21.8,23.86,
                     24,27.8,28.7,31.04,31.97,32.27,33.7,34.44,35.6]
            dB = [-2.2,-.45,.014,-1.1,-.17,.35,-1.25,-.96,-1.75,-1.64,-2.3,-.88,
                  .14,.92,1.2,1.49,.82,1.07,.12,-2.18,-3.45,-4.5,-7.41]
            dynamics = db(np.interp((np.arange(self.length)/SR-FIRST)/(4*self.q),marks,dB))
            for y in p.values():
                y *= dynamics[:,None]
        for k,x in p.items():
            p[k] = fade(x,.043,1.33 if self.section=="16" else .49)
            if not np.isfinite(p[k]).all() or np.max(abs(p[k]))>=1:
                raise ValueError(f"Check levels in {k}")
        return sum(p.values())

    def render(self):
        if self.section=="09":
            self.miniature()
            sf.write(OUT/"mini-piano.wav",self.mix(),SR,subtype="FLOAT")
            return
        self.full()
        premix = self.mix()
        sf.write(OUT/"premaster.wav",premix,SR,subtype="FLOAT")
        stem = OUT/"stems"
        stem.mkdir(exist_ok=True)
        instrumental = np.zeros_like(premix)
        for key,x in self.data.items():
            print(key,"rms / peak",round(float(np.std(x)),4),round(float(np.max(abs(x))),4),flush=True)
            sf.write(stem/(key+".flac"),x,SR,subtype="PCM_24")
            if key not in ("voices","harmony","vocal-hall"):
                instrumental += x
        # Let the changing soloist step up where the voice was.
        gains = np.array([0,6.9,7.2,9.85,10,17,18,23.74,24,31.64,32,34,35.9])
        lead = np.array([1.02,1,.28,.20,.77,.92,.08,.02,.65,.93,.97,.68,.48])
        instrumental += self.data["melody"]*np.interp(
            (np.arange(self.length)/SR-FIRST)/(4*self.q),gains,lead)[:,None]
        sf.write(OUT/"instrumental.wav",instrumental,SR,subtype="FLOAT")
        score = dict(title=TITLE, bpm=60/self.q, meter="4/4", backing_bpm=164,
                     downbeat=FIRST, bars=BARS, source="6925546179275099397",
                     words=WORDS, original_seconds=TRIO.tolist(), beats=GRID.tolist(),
                     midi=MELODY.tolist(),changes=self.changes,passes=PASSES,
                     recordings=self.credits,parts=self.notes)
        (OUT/"score.json").write_text(json.dumps(score,indent=2)+"\n")


def lyrics():
    cues = []
    for bar in PASSES:
        t = FIRST+4*bar*Q
        ending = "personality" if bar==10 else "personalities"
        cues.extend([(t-.129,"Factory cookie cutter "+ending),
                     (t+GRID[12]*Q-.062,"We must break free from the states that we're in"),
                     (t+GRID[22]*Q-.23,"Spinning away"),(t+GRID[26]*Q-.057,"I hear a bird"),
                     (t+END*Q+.09,"")])
    cues.extend([(FIRST+128*Q-.057,"I hear a bird"),(FIRST+134.52*Q,"")])
    lines = [f"[ti:{TITLE}]","[ar:Whistlegraph Dot Org]"]
    for t,line in sorted(cues):
        m,cs = divmod(round(t*100),6000)
        lines.append(f"[{m:02d}:{cs/100:05.2f}]{line}")
    (OUT.parent/(STEM+".lrc")).write_text("\n".join(lines)+"\n")


def master(src, dest, title, target, ceiling=-3.04, wav=True):
    x = measure(src)
    gain = target-x["I"]+.64
    length = sf.info(src).frames
    chain = [f"volume={gain:.3f}dB","aresample=192000","asoftclip=type=tanh:threshold=0.95",
             f"alimiter=limit={db(ceiling):.7f}:attack=5:release=85:level=disabled:latency=1",
             "aresample=48000",f"atrim=end_sample={length}"]
    tags = ["-metadata","title="+title,"-metadata","artist=Whistlegraph Dot Org"]
    path = dest.with_suffix(".wav") if wav else CHECKS/(dest.name+".wav")
    ffmpeg("-i",src,"-af",",".join(chain),"-c:a","pcm_s24le",*tags,path)
    assert sf.info(path).frames==length
    ffmpeg("-i",path,"-c:a","libmp3lame","-b:a","320k",*tags,dest.with_suffix(".mp3"))
    return dict(track=title,chain=chain,premix=x,master=measure(path))


def bake():
    wav = OUT.parent/STEM
    info = [master(OUT/"premaster.wav",wav,TITLE+" (v6)",-11.77),
            master(OUT/"instrumental.wav",OUT/"orchestra",TITLE+" (orchestra)",-13.45),
            master(OUT/"mini-piano.wav",OUT/"miniature",TITLE+" (mini piano)",-13.45,wav=False)]
    ffmpeg("-i",wav.with_suffix(".wav"),"-c:a","aac","-b:a","256k",CHECKS/"decode-test.m4a")
    (OUT/"levels.json").write_text(json.dumps(info,indent=2)+"\n")
    lyrics()


if __name__=="__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("--master-only",action="store_true")
    args = cli.parse_args()
    if not args.master_only:
        Score("09",8).render()
        Score().render()
    bake()
