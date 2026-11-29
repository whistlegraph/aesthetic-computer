from pathlib import Path
import json, subprocess
import numpy as np, soundfile as sf
from scipy.signal import resample_poly
out=Path(__file__).resolve().parent; lane=out.parents[2]; sr=48000
takes=lane/'out/weirdest-liner/takes'
def rows_at(p):return [l.split() for l in p.read_text().splitlines() if l.strip()]
base=rows_at(takes/'liner.score.txt')
rock=rows_at(out.parent/'rock15/liner.score.txt')
samples={r[1]:r for r in base if r[0]=='smp'}
donors={r[1]:Path(r[2]) for r in rock if r[0]=='smp'}
jobs=json.loads((takes/'liner-jobs.json').read_text())['jobs']
for cue in ['83','84']:
    j=next(j for j in jobs if j['key']==cue+'-lip-weirdest')
    path=Path(samples[cue][2]); old=np.fromfile(path,'<f4')
    newpath=out/(cue+'-nice-donor.f32'); new=np.fromfile(newpath,'<f4')
    pre=lambda p:json.loads(p.with_suffix('.json').read_text())['pre']
    donor=np.interp(np.arange(len(old))+round((pre(newpath)-pre(path))*sr),np.arange(len(new)),new)
    lo=round((pre(path)+j['starts'][2]-.11)*sr)
    hi=round((pre(path)+j['starts'][4]-.055)*sr)
    width=round(.024*sr)
    ramp=np.sin(np.linspace(0,np.pi/2,width))**2
    blend=np.r_[ramp,np.ones(hi-lo-2*width),ramp[::-1]]
    gain=np.sqrt(np.mean(old[lo:hi]**2)/np.mean(donor[lo:hi]**2))
    old[lo:hi]=old[lo:hi]*(1-blend)+donor[lo:hi]*gain*blend
    stem=out/(cue+'-nicest.f32');old.astype('<f4').tofile(stem); samples[cue][2]=str(stem)
    if cue=='84':sf.write(out/'nicest-check.wav',np.pad(resample_poly(old,1,3)*(.80/max(abs(old))),(4000,4000)),16000)
samples['89'][2]=str(lane/'out/weirdest-liner/blackest-ending/89-blackest.f32')
bar=240/112
# The long score has 21 extra bars. The chosen outro sings superstar four bars earlier.
offset=21*bar
tag=float(next(r[2] for r in base if r[:2]==['sung','156']))
donor_tag=float(next(r[2] for r in rock if r[:2]==['sung','156']))
ids={}
count={'piano':0,'kit':0}
for r in rock:
    if r[0]!='sung':continue
    path=donors[r[1]];time=float(r[2])
    if path.stem.startswith('grand-'):
        ending=time>=donor_tag-.04
        if not ending and time+offset>=tag-.03:continue
        t=time+(tag-donor_tag if ending else offset)
        scale=.75 if ending else .72;count['piano']+=1
    elif path.stem.startswith('rock-'):
        t=time+tag-donor_tag;scale=.74;count['kit']+=1
    else:continue
    if path not in ids:
        ids[path]=str(500+len(ids));base.append(['smp',ids[path],str(path)])
    base.append(['sung',ids[path],str(t),r[3],str(float(r[4])*scale),*r[5:]])
for r in base:
    if r[0] in ('kick','snare') and tag-8*bar-.02<=float(r[1])<tag-.02:
        r[2]=str(float(r[2])*.82)
score=out/'orchestrated.score'
score.write_text('\n'.join(' '.join(r) for r in base)+'\n')
import os,sys
if os.environ.get('KIT_DB'):  # a drummer at the rock kit (kit-player.py)
    subprocess.run([sys.executable,lane/'bin/release-jobs/kit-player.py',score,'--db',os.environ['KIT_DB'],*(['--outside'] if os.environ.get('KIT_OUTSIDE') else []),*(['--fib',os.environ['KIT_FIB']] if os.environ.get('KIT_FIB') else []),*(['--drop',os.environ['KIT_DROP']] if os.environ.get('KIT_DROP') else [])],check=True)
if os.environ.get('SCREAM_OUT'):  # the half-heard "tax" scream (cues 99-103) and its echo, out
    rs=[l.split() for l in score.read_text().splitlines() if l.strip()]
    sm={r[1]:r[2] for r in rs if r[0]=='smp'}
    score.write_text('\n'.join(' '.join(r) for r in rs if not (r[0]=='sung' and 'scream-tax' in sm.get(r[1],'')))+'\n')
if os.environ.get('JAZZ_PIANO'):  # grand piano jazz in the last bars
    subprocess.run([sys.executable,lane/'bin/release-jobs/jazz-piano.py',score,'--where','outro','--gain','.12'],check=True)
if os.environ.get('SQUARE_STAIRS'):  # sharp squares on the staircase before the drop
    subprocess.run([sys.executable,lane/'bin/release-jobs/square-stairs.py',score],check=True)
if os.environ.get('KIT_STEM'):  # the kit leaves this render; kit-stem.py renders it alone
    rs=[l.split() for l in score.read_text().splitlines() if l.strip()]
    sm={r[1]:r[2] for r in rs if r[0]=='smp'}
    is_kit=lambda r:r[0] in ('sung','outside') and Path(sm.get(r[1],'')).stem.startswith('rock-')
    (out/'kit.rows').write_text('\n'.join(' '.join(r) for r in rs if is_kit(r))+'\n')
    score.write_text('\n'.join(' '.join(r) for r in rs if not is_kit(r))+'\n')
print(count,flush=True)
subprocess.run(['node',lane/'c/run-cutie.mjs',score,'--raw',out/'orchestrated.f32'],check=True)
raw=np.memmap(out/'orchestrated.f32',dtype='<f4',mode='r').reshape(-1,2)
sf.write(out/'orchestrated-dry.wav',raw,sr,subtype='FLOAT')
dur=len(raw)/sr; n=int(np.ceil(dur/bar))+1
bars=np.arange(n+1);u=np.clip((bars[:-1]-8)/(n-24),0,1)
edges=np.r_[0,np.cumsum(240/(112+12*u*u*(3-2*u)))]
warp=lambda t:np.interp(t,bars*bar,edges)
np.savetxt(out/'long-tempo.map',np.rint(np.c_[bars*bar,edges]*sr),fmt='%d')
subprocess.run(['rubberband-r3','-q','--timemap',out/'long-tempo.map','-D',f'{warp(dur):.4f}',out/'orchestrated-dry.wav',out/'orchestrated-warp.wav'],check=True)
# Keep 2 s of compressor preroll ahead of the first added piano.
cut=108
chunk,fs=sf.read(out/'orchestrated-warp.wav',start=cut*sr,dtype='float32')
sf.write(out/'orchestra-input.wav',chunk,fs,subtype='FLOAT')
width=[[float(warp(t))-cut,w] for t,w in json.loads((takes/'wattajetta-cutie.width.json').read_text())]
(out/'master-curve.json').write_text(json.dumps({'width':width,'fade':[float(warp(dur))-cut-3,3]}))
