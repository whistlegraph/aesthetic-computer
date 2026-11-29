# Put the Strong opening back: the rock15 master up to the first shared sung take
# (sample 57, rock15 bar 12 = weirdest-liner bar 33), then the weirdest-blackest-superstar
# cut from there on. Trims ~44 s of slow intro. 60 ms seam chosen by correlation.
# Recovered verbatim from codex session 01a20aab (2026-11-23 23:50:01 UTC). Run from pop/wattajetta.
from pathlib import Path
import numpy as np
import soundfile as sf
from scipy.signal import correlate
p=Path('out/pocket-single')
original=p/'wada-jetter-weirdest-blackest-superstar.wav'
opening=Path('out/color-liner/rock15/render-master.wav')
target=p/'wada-jetter-strong-intro-weirdest-blackest.wav'
def bar_time(score,b):
 rs=[r.split() for r in Path(score).read_text().splitlines() if r.strip()]
 sr=int(next(r[1] for r in rs if r[0]=='sr'))
 length=int(next(r[1] for r in rs if r[0]=='frames'))/sr
 bpm=float(next(r[2] for r in rs if r[:2]==['cfg','bpm']))
 bar=240/bpm; n=int(np.ceil(length/bar))+1; u=np.clip((np.arange(b)-8)/max(1,n-24),0,1)
 return np.sum(240/(bpm+(124-bpm)*u*u*(3-2*u)))
left,rate=sf.read(opening,dtype='int32')
right,sr=sf.read(original,dtype='int32')
assert rate==sr==48000 and left.shape[1]==right.shape[1]==2
# Both scores land the exact same sung take, sample 57, at these downbeats.
anchor=bar_time('out/color-liner/rock15/liner.score.txt',12)
other=bar_time('out/weirdest-liner/takes/liner.score.txt',33)
delta=round((other-anchor)*sr)
window=round(.060*sr); slack=round(.008*sr)
best=None
for t in np.arange(anchor-.43,anchor-.10,.005):
 i=round(t*sr); j=i+delta
 a=left[i:i+window].astype(float)/(2**31)
 area=right[j-slack:j+window+slack].astype(float)/(2**31)
 corr=sum(correlate(area[:,k],a[:,k],'valid',method='fft') for k in range(2))
 eng=np.r_[0.,np.cumsum(np.sum(area**2,axis=1))]
 denom=np.sum(a*a)+eng[window:]-eng[:-window]
 score=2*corr/np.maximum(denom,1e-15); pos=np.argmax(score)
 if best is None or score[pos]>best[0]:best=(score[pos],i,j+pos-slack)
quality,i,j=best
import os
if os.environ.get('STRONG_SEAM'):  # pin the seam where the release has it
 i,j=(int(v) for v in os.environ['STRONG_SEAM'].split())
weight=(.5-.5*np.cos(np.linspace(0,np.pi,window)))[:,None]
seam=left[i:i+window]*(1-weight)+right[j:j+window]*weight
with sf.SoundFile(target,'x',samplerate=sr,channels=2,subtype='PCM_24') as f:
 f.write(left[:i]);f.write(seam.astype('int32'));f.write(right[j+window:])
test,_=sf.read(target,dtype='int32')
assert np.array_equal(test[:i],left[:i]) and np.array_equal(test[i+window:],right[j+window:])
print('seam',i/sr,j/sr,'similarity',quality,'removed',(j-i)/sr,'length',len(test)/sr)
