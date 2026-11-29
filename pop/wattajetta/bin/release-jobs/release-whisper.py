from pathlib import Path
import subprocess,json
import numpy as np,soundfile as sf
out=Path(__file__).resolve().parent; lane=out.parents[2]
rows=[r.split() for r in (out.parent/'subtle-intro/liner.score.txt').read_text().splitlines() if r.strip()]
for r in rows:
    if r[:2] in (['sung','55'],['sung','56']):
        r[4]=str(float(r[4])*10**(-3/20))
score=out/'whisper.score';score.write_text('\n'.join(' '.join(r) for r in rows)+'\n')
subprocess.run(['node',lane/'c/run-cutie.mjs',score,'--raw',out/'whisper-mix.f32'],check=True)
raw=np.memmap(out/'whisper-mix.f32',dtype='<f4',mode='r').reshape(-1,2)
sf.write(out/'dry.wav',raw,48000,subtype='FLOAT')
meta=json.loads((out.parent/'held-money/master.json').read_text())
subprocess.run(['rubberband-r3','-q','--timemap',out.parent/'held-money/tempo.map','-D',f"{meta['duration']:.4f}",out/'dry.wav',out/'warped.wav'],check=True)
x,sr=sf.read(out/'warped.wav',start=14*48000,stop=27*48000)
sf.write(out/'whisper-input.wav',x,sr,subtype='FLOAT')
