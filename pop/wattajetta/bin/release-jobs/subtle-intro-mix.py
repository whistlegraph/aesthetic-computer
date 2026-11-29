from pathlib import Path
import json, subprocess, tempfile, sys
import numpy as np, soundfile as sf
from scipy.signal import resample_poly
out=Path(__file__).resolve().parent
lane=out.parents[2]
base=lane/'out/pocket-single/wada-jetter-strong-intro-weirdest-blackest.wav'
dest=base.with_name('wada-jetter-subtle-intro.wav')
reference=out.parent/'rock15'
rows=[r.split() for r in (reference/'liner.score.txt').read_text().splitlines()]
for r in rows:
    if r[:2] in (['sung','48'],['sung','49']):
        r[4]=str(float(r[4])*10**(-3.5/20))
score=out/'liner.score.txt'
score.write_text('\n'.join(' '.join(r) for r in rows)+'\n')
import os
if os.environ.get('STACCATO_INTRO'):
    subprocess.run([sys.executable,out.parents[2]/'bin/release-jobs/staccato-intro.py',score,*os.environ['STACCATO_INTRO'].split()],check=True)
sr=48000
saved=out/'intro-master.wav'
if saved.exists():
    intro,_=sf.read(saved,dtype='int32')
else:
    with tempfile.TemporaryDirectory(dir=out) as d:
        d=Path(d)
        subprocess.run(['node',lane/'c/run-cutie.mjs',score,'--raw',d/'mix.f32'],check=True)
        raw=np.memmap(d/'mix.f32',dtype='<f4',mode='r').reshape(-1,2)
        sf.write(d/'dry.wav',raw,sr,subtype='FLOAT')
        tempo=out.parent/'held-money'
        meta=json.loads((tempo/'master.json').read_text())
        subprocess.run(['rubberband-r3','-q','--timemap',tempo/'tempo.map','-D',f"{meta['duration']:.4f}",d/'dry.wav',d/'warped.wav'],check=True)
        x,fs=sf.read(d/'warped.wav',frames=12*sr)
        sf.write(d/'intro.wav',x,fs,subtype='FLOAT')
        graph=subprocess.check_output(['node','--input-type=module','-e',"import {masterGraph} from './cutie-master.mjs'; console.log(masterGraph(48000,null,undefined,[[0,1],[42.7,1]]))"],cwd=lane/'bin',text=True).strip()
        args=['-filter_complex',graph,'-map','[out]','-ar',str(sr),'-c:a','pcm_s24le']
        r=subprocess.run(['ffmpeg','-v','error','-i',d/'intro.wav',*args,d/'master.wav'])
        if r.returncode==75:
            subprocess.run(['ac-render','--input',f'music={d/"intro.wav"}','--output',d/'master.wav','--duration','12','--','-i','@input:music',*args,'@output'],check=True)
        else:r.check_returncode()
        intro,_=sf.read(d/'master.wav',dtype='int32')
original,fs=sf.read(base,dtype='int32')
assert fs==sr
result=original.copy()
n=round(.080*sr)
def mismatch(i):
    a=original[i:i+n].astype(float)
    b=intro[i:i+n].astype(float)
    return np.mean((a-b)**2)/(np.mean(a*a+b*b)+1)
cut=min(range(round(8.68*sr),round(9.4*sr),96),key=mismatch)
w=(.5-.5*np.cos(np.linspace(0,np.pi,n)))[:,None]
result[:cut]=intro[:cut]
result[cut:cut+n]=intro[cut:cut+n]*(1-w)+original[cut:cut+n]*w

# A smooth section ride with a stereo-linked soft knee for its highest peaks.
# Oversample only the section being processed, with surrounding audio for filter padding.
a,b=34*sr,54*sr
x=original[a-sr:b+sr].astype(float)/2**31
up=resample_poly(x,4,1,axis=0)
t=(a-sr)/sr+np.arange(len(up))/(4*sr)
def step(y):
    y=np.clip(y,0,1)
    return y*y*(3-2*y)
ride=step((t-34)/3)*step((54-t)/2.5)
p=np.max(np.abs(up),axis=1)
# Give up to +2 dB to the body and keep the existing transient ceiling.
room=1-step((p-.39)/(.775-.39))
gain=10**((2.0*ride*room)/20)
delta=resample_poly(up*(gain[:,None]-1),1,4,axis=0)[sr:-sr]
result[a:b]=original[a:b]+np.rint(delta*2**31).astype(np.int64)
with sf.SoundFile(dest,'x',samplerate=sr,channels=2,subtype='PCM_24') as f:f.write(result)
verified,fs=sf.read(dest,dtype='int32')
assert np.array_equal(verified[cut+n:a],original[cut+n:a]) and np.array_equal(verified[b:],original[b:])
def db(x):
    return 10*np.log10(np.mean((x.astype(float)/2**31)**2))
def tp(x):
    return 20*np.log10(np.max(np.abs(resample_poly(x.astype(float)/2**31,4,1,axis=0))))
print('Intro seam', (cut+n)/sr, 'body at 0:40',db(verified[38*sr:44*sr])-db(original[38*sr:44*sr]),'dB','section true peak',tp(verified[a:b]),'dBTP', flush=True)
