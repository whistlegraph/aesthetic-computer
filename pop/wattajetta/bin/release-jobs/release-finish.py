from pathlib import Path
import os
import json
import numpy as np, soundfile as sf, pyloudnorm
from scipy.signal import resample_poly,butter,sosfilt
out=Path(__file__).resolve().parent
singles=out.parents[1]/'pocket-single'
base=singles/'wada-jetter-subtle-intro.wav'
dest=singles/'wada-jetter-release-mix.wav'
x,sr=sf.read(base,dtype='int32')
assert sr==48000
result=x.copy()
wh,fs=sf.read(out/'whisper-master.wav',dtype='int32')
assert fs==sr and len(wh)>=12.9*sr
orch,fs=sf.read(out/'orchestra-master.wav',dtype='int32')
assert fs==sr
import os
if os.environ.get('KIT_STEM'):  # the kit, rendered alone, lands after the orchestra master
    from scipy.ndimage import minimum_filter1d
    kit,_=sf.read(out/'kit-input.wav',dtype='float64')
    g=10**((12+float(os.environ.get('KIT_PUNCH','0')))/20)          # cutie-master's static gain (12 dB) + punch
    o=orch.astype(float)/2**31; ceil=np.abs(o).max(); m=min(len(o),len(kit))
    # the synths make room: each hit ducks the orchestra by up to KIT_DUCK dB, back over 120 ms
    from scipy.signal import lfilter
    lvl=np.abs(kit[:m]*g).max(1); a1=np.exp(-1/(.001*sr)); r1=np.exp(-1/(.12*sr))
    env=np.empty(m); cur=0.0
    for k in range(m):
        v=lvl[k]; cur=a1*cur+(1-a1)*v if v>cur else r1*cur+(1-r1)*v; env[k]=cur
    env/=max(env.max(),1e-12)
    # KIT_TAIL_DB: over the kit's last 4 s it eases down this much and stops ducking, so the synths' rush comes through
    tail_db=float(os.environ.get('KIT_TAIL_DB','0')); ramp=np.ones(m)
    if tail_db:
        hits=np.nonzero(np.abs(kit[:m]).max(1)>1e-4)[0]; e1=hits[-1]; e0=max(0,e1-round(4*sr))
        u=np.clip((np.arange(m)-e0)/max(1,e1-e0),0,1); u=u*u*(3-2*u); ramp=1-(1-10**(tail_db/20))*u
        env=env*(1-u)
    o[:m]*=10**(-float(os.environ.get('KIT_DUCK','4'))*env/20)[:,None]
    o[:m]+=kit[:m]*g*ramp[:,None]
    need=np.minimum(1,ceil/np.maximum(np.abs(o).max(1),1e-12))
    need=minimum_filter1d(need,round(.003*sr)); rel=np.exp(-1/(.08*sr)); cur=1.0
    gg=np.empty_like(need)
    for k in range(len(need)):
        cur=need[k] if need[k]<cur else rel*cur+(1-rel)*need[k]; gg[k]=cur
    orch=np.rint(o*gg[:,None]*2**31).clip(-2**31,2**31-1).astype('int32')
    print('kit stem in after the orchestra master: +%.1f dB punch, ceiling held %.1f%% of the time'%(float(os.environ.get('KIT_PUNCH','0')),100*np.mean(gg<.999)),flush=True)
shift=sf.info(singles/'wada-jetter-weirdest-liner.wav').frames-len(x)
n=round(.075*sr)
fade=(.5-.5*np.cos(np.linspace(0,np.pi,n)))[:,None]
def seam(lo,hi,source,offset):
    def distance(i):
        a=x[i:i+n].astype(float)/2**31
        b=source[i+offset:i+offset+n].astype(float)/2**31
        return np.mean((a-b)**2)/(np.mean(a*a+b*b)+1e-12)
    return min(range(round(lo*sr),round(hi*sr),96),key=distance)
left=seam(16.72,17.025,wh,-14*sr);right=seam(25.25,25.44,wh,-14*sr)
result[left:left+n]=x[left:left+n]*(1-fade)+wh[left-14*sr:left-14*sr+n]*fade
result[left+n:right]=wh[left-14*sr+n:right-14*sr]
result[right:right+n]=wh[right-14*sr:right-14*sr+n]*(1-fade)+x[right:right+n]*fade
offset=shift-108*sr
lo_,hi_=(float(v) for v in os.environ.get('ORCH_JOIN','65.63 66.06').split())  # SCREAM_OUT moves the join before the old audio's 'tax' scream
start=seam(lo_,hi_,orch,offset)
result[start:start+n]=x[start:start+n]*(1-fade)+orch[start+offset:start+offset+n]*fade
count=min(len(result)-start-n,len(orch)-(start+n+offset))
result[start+n:start+n+count]=orch[start+n+offset:start+n+offset+count]
assert len(result)-start-n-count<16
assert np.array_equal(x[:left],result[:left]) and np.array_equal(x[right+n:start],result[right+n:start])
# Measure true peak in blocks, including FIR context either side of each block.
def peak(x):
    maxima=[]
    for a in range(0,len(x),sr):
        b=min(len(x),a+sr);lo=max(0,a-80);hi=min(len(x),b+80)
        z=resample_poly(x[lo:hi].astype(float)/2**31,4,1,axis=0)
        maxima.append(np.max(np.abs(z[(a-lo)*4:(b-lo)*4])))
    return 20*np.log10(max(maxima))
if os.environ.get('PEAK_LIMIT'):  # catch the few peaks over the ceiling where they are, not the whole song
    from scipy.ndimage import minimum_filter1d, maximum_filter1d
    y=result.astype(float)/2**31; ceil=10**(-2.15/20)
    for _ in range(3):                                  # sample peaks with an inter-sample margin, then re-check
        z=resample_poly(y,4,1,axis=0); pk=maximum_filter1d(np.abs(z).max(1),9)[::4][:len(y)]
        need=np.minimum(1,ceil*.97/np.maximum(pk,1e-12))
        if need.min()>=1: break
        need=minimum_filter1d(need,round(.003*sr)); rel=np.exp(-1/(.08*sr)); cur=1.0; gl=np.empty_like(need)
        for k in range(len(need)):
            cur=need[k] if need[k]<cur else rel*cur+(1-rel)*need[k]; gl[k]=cur
        y=y*gl[:,None]
    result=np.rint(y*2**31).clip(-2**31,2**31-1).astype('int32')
tp=peak(result); trim=min(0,-2.15-tp)
if trim:result=np.rint(result*10**(trim/20)).astype('int32')
with sf.SoundFile(dest,'x',samplerate=sr,channels=2,subtype='PCM_24') as f:f.write(result)
z,_=sf.read(dest,dtype='float32'); assert np.isfinite(z).all()
meter=pyloudnorm.Meter(sr)
loudness=meter.integrated_loudness(z)
rms=np.mean(z[:len(z)//sr*sr].reshape(-1,sr*2)**2,axis=1)
k=np.argmax(np.convolve(rms,np.ones(8),'valid'))
sec=z[k*sr:(k+8)*sr]; mono=np.mean(sec,axis=1); phone=sosfilt(butter(2,[180,8000],fs=sr,btype='bandpass',output='sos'),mono)
db=lambda a:10*np.log10(np.mean(a*a))
stats=dict(duration=len(z)/sr,lufs=float(loudness),lra=float(meter.loudness_range(z)),true_peak=tp+trim,static_trim=trim,mono_loss=float(db(mono)-db(sec)),phone_loss=float(db(phone)-db(sec)),whisper_start=left/sr,whisper_end=(right+n)/sr,piano_join=start/sr)
(out/'release-check.json').write_text(json.dumps(stats,indent=2))
print(stats,flush=True)
for name,lo,hi in [('refrains',85.5,93.55),('tag',120.25,125.6)]:
    y=resample_poly(z[round(lo*sr):round(hi*sr)].mean(1),1,3)
    sf.write(out/(name+'-check.wav'),np.pad(y,(4000,4000)),16000)
