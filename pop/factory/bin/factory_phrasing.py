"""One intact group take and two independently sung lines for the ballad."""
from functools import lru_cache
import numpy as np
import pyworld as pw
import soundfile as sf
from scipy import ndimage, signal

from factory_choir import SOURCES, PINS, film, interp_frames, VOC
from factory_reprise import SOURCE, GRID, END, TRIO, MELODY, OUT
from factory_score import BEAT as OLD
from factory_voices import ARCHIVE, SR, fade, filt, level, warp

PRE = .195
SINGERS = OUT/"singers"
# Thirds follow the recorded turns. The upper voice stays still where
# the line underneath moves and comes down to meet it on "bird".
DESCANT = [65,64,65,65,64,62,64,67,67,67,70,69,65,65,65,69,67,67,67,65,64,60,
           67,65,64,65,65,65,62,62]
INNER = [58,57,58,57,55,53,55,58,58,58,62,62,58,53,57,57,55,55,55,53,52,50,
         60,55,55,58,53,57,50,55]


def trio(q):
    raw = sf.read(ARCHIVE/(SOURCE+".wav"))[0]
    # Pin the group as a single sound. No oscillator or note correction.
    x = np.r_[TRIO[:22],12.36,12.96,TRIO[22:],19.04,19.14]
    beat = np.r_[GRID[:22],16.68,17.63,GRID[22:],END,END+.136]
    pairs = [(0,2.73)]+list(zip((beat*q+PRE)/OLD,x))
    y = warp(raw,pairs)
    y = level(filt(y,76))
    y = .89*y+.135*filt(y,2650)
    return fade(y,.008,.044)


def vocal_map(name,q):
    pins = PINS[name]
    pairs = [(0,pins[0][0]-PRE)]
    for i,(a,b) in enumerate(pins):
        t = PRE+GRID[i]*q
        if i==len(pins)-1:
            hold = (END-GRID[i])*q
        else:
            d = (GRID[i+1]-GRID[i])*q
            hold = d-min(.51*d,pins[i+1][0]-b)
        pairs.extend(((t,a),(t+hold,b)))
    pairs.append((pairs[-1][0]+.17, pairs[-1][1]+.175))
    t,src = np.array(pairs).T
    assert np.all(np.diff(src)>0) and np.all(np.diff(t)>0)
    return t,src


@lru_cache(1)
def colors(name,q):
    wav = VOC/(SOURCES[name][0]+".wav")
    x = sf.read(wav)[0] if wav.exists() else film(name)
    x = .65*level(filt(x,73))
    times, src = vocal_map(name,q)
    dry = warp(x,list(zip(times/OLD,src)))
    y = signal.resample_poly(x,1,2)
    f,t = pw.dio(y,SR//2,f0_floor=74,f0_ceil=780,frame_period=5.)
    f = pw.stonemask(y,f,t,SR//2)
    f[f<92] = 0
    if name=="may":
        f[(t>1.56)&(t<1.75)] = 0
    env = pw.cheaptrick(y,f,t,SR//2)
    noise = pw.d4c(y,f,t,SR//2)
    clock = np.arange(0,times[-1]+.005,.005)
    at = np.interp(clock,times,src)*200
    idx = np.minimum(at.astype(int),len(f)-2)
    spectral = interp_frames(env,idx,at-idx)
    airy = interp_frames(noise,idx,at-idx)
    voiced = ndimage.binary_closing(f>0,np.ones(7))
    v = np.interp(at,np.arange(len(t)),voiced.astype(float))>.5
    midi = np.interp(t,t[f>0],69+12*np.log2(f[f>0]/440))
    shape = ndimage.gaussian_filter1d(midi,3)-ndimage.gaussian_filter1d(midi,17)
    shape = np.interp(at,np.arange(len(t)),shape.clip(-1,1))
    return dry,clock,spectral,airy,v,shape


def sing(name,notes,q,phase,lead=False):
    x,t,spec,noise,v,shape = colors(name,q)
    beat = (t-PRE)/q
    where = np.maximum(0,np.searchsorted(GRID,beat,"right")-1)
    m = np.asarray(notes,dtype=float)[where]
    # Slight scoop on "hear" from the trio, along with the falsetto's
    # breath and the close singer's own small vowel inflections.
    m -= .71*np.exp(-((beat-22.81)/.136)**2)
    m = ndimage.gaussian_filter1d(m,4.9+phase*.42)
    age = (beat-GRID[where]).clip(0)*q
    m += .19*shape-.154*np.exp(-21*age)+phase*.016
    m += .107*np.sin((5.30+phase*.1)*2*np.pi*t+.72*np.sin(2.8*t)+phase)*((age-.145)*3.85).clip(0,1)
    f0 = 440*2**((m-69)/12)
    f0[~v] = 0
    z = pw.synthesize(f0,spec,noise,SR//2,frame_period=5.)
    z = signal.resample_poly(z,2,1)[:len(x)]
    seconds = np.arange(len(x))/SR
    gate = np.interp(seconds,t,ndimage.gaussian_filter1d(v.astype(float),2.15))
    z *= np.std(x*gate)/np.std(z*gate)
    if lead:
        attack = filt(x,215)
        if name=="may":
            a = PRE+q*GRID[1]
            attack *= np.interp(seconds,a+np.array([-.23,-.19,-.058,-.034]),[1,.45,.45,1])
        out = gate*z+attack*(1-gate)
        out += .15*filt(out,3050)
    else:
        out = filt(z*gate**2,[145,6200],"bandpass")
    return fade(level(out),.018,.078)


def main():
    VOC.mkdir(exist_ok=True,parents=True)
    SINGERS.mkdir(exist_ok=True,parents=True)
    q = 60/82
    def save(name,y):
        assert np.isfinite(y).all() and np.std(y)>.05
        sf.write(SINGERS/(name+".wav"),y,SR,subtype="FLOAT")
        print(name,len(y)/SR,flush=True)
    save("trio",trio(q))
    save("trio09",trio(60/85))
    save("solo",sing("may",MELODY+12,q,0,True))
    save("inside",sing("may",INNER,q,-1.5))
    save("upper",sing("high",DESCANT,q,1.6))
    save("high",sing("high",MELODY+12,q,.93))


if __name__=="__main__":
    main()
