# Sing "put the nic-est mon-ey on" donors for cues 83/84 on the weirdest-liner melody
# (the adjective's 6th note dropped), pinned to the "warm" inflection. Writes
# out/color-liner/release-mix/donors.json and runs sing-lines.py on it; sing-lines
# skips keys already cached (<key>.f32 + <key>.json), so with the restored takes this
# re-uses them. Recovered from codex session 01a20aab (2026-11-23 23:58:15 UTC; the
# deferred-ffmpeg PATH wrapper it looked for is dropped). Run from pop/wattajetta.
from pathlib import Path
import json,subprocess,sys
out=Path('out/color-liner/release-mix').resolve()
out.mkdir(parents=True,exist_ok=True)
t=Path('out/weirdest-liner/takes')
jobs=[]
for src in json.loads((t/'liner-jobs.json').read_text())['jobs']:
 cue=src['key'].split('-')[0]
 if cue not in ('83','84'):continue
 j=dict(src,key=cue+'-nice-donor',line='money',pin=['warm'])
 for k in ['starts','midis']:j[k]=src[k][:5]+src[k][6:]
 jobs.append(j)
p=out/'donors.json';p.write_text(json.dumps(dict(sr=48000,cache=str(out),jobs=jobs,lines={'money':'put the nic-est mon-ey on'},pin={'money':['warm']}),indent=2))
subprocess.run([sys.executable,'bin/sing-lines.py',p],check=True)
