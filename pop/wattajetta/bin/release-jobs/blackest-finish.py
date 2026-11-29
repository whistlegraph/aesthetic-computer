from pathlib import Path
import json, sys, subprocess, shutil
import numpy as np
import soundfile as sf
from scipy.signal import resample_poly

out=Path(__file__).resolve().parent
lane=out.parents[2]
takes=out.parent/'takes'
spec=json.loads((takes/'liner-jobs.json').read_text())
jobs=[]
for old in spec['jobs']:
    cue=old['key'].split('-')[0]
    if cue in ('83','84','89'):
        jobs.append(dict(old,line='lip-black',key=cue+'-black-take'))
# Eight syllables, two bars, then "on" lands on the last E chord.
beat=60/112
jobs.append(dict(key='156-black-take',line='lip-black',pin=['warm'],mode='close',
                 starts=[beat*b for b in (0,.75,2,3,4,5,6.5,8)],
                 midis=[52,54,59,56,54,52,54,52],end_hold=beat*2.75))
jobfile=out/'black-jobs.json'
jobfile.write_text(json.dumps(dict(cache=str(out),sr=48000,lines={'lip-black':'put the black-est lip lin-er on'},
                                  jobs=jobs,pin={'lip-black':['warm','cheeky']}),indent=1))
subprocess.run([sys.executable,lane/'bin/sing-lines.py',jobfile],check=True)
rows=[l.split() for l in (takes/'liner.score.txt').read_text().splitlines() if l.strip()]
samples={r[1]:r for r in rows if r[0]=='smp'}
events={r[1]:r for r in rows if r[0]=='sung'}
sr=48000
for job in jobs:
    cue=job['key'].split('-')[0]
    f=out/job['key']
    new=np.fromfile(f.with_suffix('.f32'),'<f4')
    pre=json.loads(f.with_suffix('.json').read_text())['pre']
    oldpath=Path(samples[cue][2]); orig=np.fromfile(oldpath,'<f4')
    if cue!='156':
        oldpre=json.loads(oldpath.with_suffix('.json').read_text())['pre']
        offset=round((pre-oldpre)*sr)
        indexes=np.arange(len(orig))
        donor=np.interp(indexes+offset,np.arange(len(new)),new,left=0,right=0)
        # The same lead sings either side of the adjective. Cross during the preceding
        # "the" and the closure for "lip", allowing the full BL attack through.
        a=round((oldpre+job['starts'][2]-.14)*sr)
        b=round((oldpre+job['starts'][4]-.05)*sr)
        n=round(.024*sr)
        gain=np.sqrt(np.mean(orig[a:b]**2)/np.mean(donor[a:b]**2))
        w=np.sin(np.linspace(0,np.pi/2,n))**2
        env=np.r_[w,np.ones(b-a-2*n),w[::-1]]
        orig[a:b]=orig[a:b]*(1-env)+donor[a:b]*env*gain
        result=orig
    else:
        # Set the new outro's body from the verse lead, and let its own send carry the last word.
        ref=np.fromfile(takes/'84-lip-weirdest.f32','<f4')
        result=new*np.sqrt(np.mean(ref**2)/np.mean(new**2))
        events[cue][2]=str(float(events[cue][2])-pre)
        events[cue][3:]=[str(len(result)/sr),'1.18','-0.06','0','0.23','0.12']
        rows.remove(events['157'])
    dest=out/(cue+'-blackest.f32'); result.astype('<f4').tofile(dest); samples[cue][2]=str(dest)
    if cue in ('84','89','156'):
        audio=resample_poly(result,1,3)
        sf.write(out/(cue+'-check.wav'),np.pad(audio/(np.max(np.abs(audio))+.01)*.85,(4000,4000)),16000)
score=out/'liner.score.txt';score.write_text('\n'.join(' '.join(r) for r in rows)+'\n')
shutil.copyfile(takes/'wattajetta-cutie.width.json',out/'wattajetta-cutie.width.json')
