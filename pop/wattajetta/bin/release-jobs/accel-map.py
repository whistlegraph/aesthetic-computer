# Write out/color-liner/held-money/{tempo.map,master.json}: the 112 -> 124 BPM accel
# time map for the rock15 score (the same curve run-cutie --accel 124 and
# bin/hold-money.py use) and its warped duration + width curve. subtle-intro/mix.py
# and release-mix/whisper.py warp their --raw renders through it.
# Run from pop/wattajetta.
from pathlib import Path
import json
import numpy as np
base=Path('out/color-liner/rock15')
dest=Path('out/color-liner/held-money'); dest.mkdir(parents=True,exist_ok=True)
rows=[l.split() for l in (base/'liner.score.txt').read_text().splitlines() if l.strip()]
sr=int(next(r[1] for r in rows if r[0]=='sr'))
frames=int(next(r[1] for r in rows if r[0]=='frames'))
bpm=float(next(r[2] for r in rows if r[:2]==['cfg','bpm']))
bar=240/bpm; count=int(np.ceil(frames/sr/bar))+1; bars=np.arange(count+1)
u=np.clip((bars[:-1]-8)/(count-24),0,1)
edges=np.r_[0.,np.cumsum(240/(bpm+(124-bpm)*u*u*(3-2*u)))]
warp=lambda t: float(np.interp(t,bars*bar,edges))
np.savetxt(dest/'tempo.map',np.rint(np.c_[bars*bar,edges]*sr),fmt='%d')
width=json.loads((base/'wattajetta-cutie.width.json').read_text())
(dest/'master.json').write_text(json.dumps({'duration':warp(frames/sr),'width':[[warp(t),w] for t,w in width]}))
print('accel map',count,'bars, duration',warp(frames/sr))
