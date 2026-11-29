# Keep the 11-20 weirdest-liner master and swap in only the last "weirdest" -> "blackest"
# (cue 89) from the blackest-ending print, with 35 ms equal-power seams found by
# waveform match. Recovered verbatim from codex session 01a20aab (2026-11-23 23:41:59 UTC).
# Run from pop/wattajetta.
from pathlib import Path
import numpy as np,soundfile as sf,json
from scipy.signal import resample_poly
d=Path('out/pocket-single')
src=d/'wada-jetter-weirdest-liner.wav'
rev=d/'wada-jetter-weirdest-then-blackest.wav'
dst=d/'wada-jetter-weirdest-blackest-superstar.wav'
old,sr=sf.read(src,dtype='int32'); alt,sra=sf.read(rev,dtype='int32')
assert old.shape==alt.shape and sr==sra==48000
takes=Path('out/weirdest-liner/takes')
job=next(j for j in json.loads((takes/'liner-jobs.json').read_text())['jobs'] if j['key']=='89-lip-weirdest')
pre=json.loads((takes/'89-lip-weirdest.json').read_text())['pre']
rows=[r.split() for r in (takes/'liner.score.txt').read_text().splitlines() if r.strip()]
event=float(next(r[2] for r in rows if r[:2]==['sung','89']))
bar=240/float(next(r[2] for r in rows if r[:2]==['cfg','bpm']))
dur=int(next(r[1] for r in rows if r[0]=='frames'))/sr
n=int(np.ceil(dur/bar))+1
u=np.clip((np.arange(n)-8)/(n-24),0,1)
edges=np.r_[0,np.cumsum(240/(240/bar+(124-240/bar)*u*u*(3-2*u)))]
begin,end=np.interp(event+pre+np.array([job['starts'][2]-.14,job['starts'][4]-.05]),np.arange(n+1)*bar,edges)
fade=round(.035*sr)
def seam(lo,hi):
 def difference(i):
  a=old[i:i+fade].astype(float)/2**31; b=alt[i:i+fade].astype(float)/2**31
  return np.sum((a-b)**2)/(np.sum(a*a+b*b)+1e-12)
 return min(range(round(lo*sr),round(hi*sr),round(.002*sr)),key=difference)
a=seam(begin-.14,begin-.046); b=seam(end+.045,end+.135)
x=old.copy(); w=(.5-.5*np.cos(np.linspace(0,np.pi,fade)))[:,None]
x[a:a+fade]=old[a:a+fade]*(1-w)+alt[a:a+fade]*w
x[a+fade:b]=alt[a+fade:b]
x[b:b+fade]=alt[b:b+fade]*(1-w)+old[b:b+fade]*w
with sf.SoundFile(dst,'x',samplerate=sr,channels=2,subtype='PCM_24') as f:f.write(x)
check,rate=sf.read(dst,dtype='int32')
assert rate==sr and np.array_equal(check[:a],old[:a]) and np.array_equal(check[b+fade:],old[b+fade:]) and np.array_equal(check[a+fade:b],alt[a+fade:b])
print('actual edit',a/sr,(b+fade)/sr,'seconds', (b+fade-a)/sr,'duration',len(check)/rate)
