from pathlib import Path
import subprocess,sys
import numpy as np,soundfile as sf
from scipy.signal import resample_poly
out=Path(__file__).resolve().parent; lane=out.parents[2]
original=lane/'out/pocket-single/wada-jetter-weirdest-liner.wav'
final=lane/'out/pocket-single/wada-jetter-weirdest-then-blackest.wav'
subprocess.run([sys.executable,lane/'bin/punch-weirdest.py',out/'liner.score.txt',original,out/'render-master.wav',final,'--stems','blackest'],check=True)
x,sr=sf.read(final,dtype='int32');base,rate=sf.read(original,dtype='int32')
assert sr==rate==48000 and x.shape==base.shape
diff=np.any(x!=base,axis=1); edges=np.where(diff[1:]!=diff[:-1])[0]+1
assert not np.any(diff[:round(132*sr)]) and not np.any(diff[round(172*sr):])
print('First and last changed sample (s)',np.where(diff)[0][[0,-1]]/sr,'length',len(x)/sr,'peak dBFS',20*np.log10(np.max(np.abs(x.astype(float)))/2**31))
for name,a,b in [('verse',129.85,138.05),('outro',164.80,170.20)]:
 clip=x[round(a*sr):round(b*sr)].mean(1)/2**31
 sf.write(out/(name+'-mix-check.wav'),np.pad(resample_poly(clip,1,3),(4000,4000)),16000)
