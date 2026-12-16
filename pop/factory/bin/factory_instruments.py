"""Chamber instruments for Factory. Fetch only the articulations in this score."""
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import hashlib
import json
import re
import subprocess
from urllib.parse import quote

import numpy as np
import soundfile as sf
from scipy import signal

# VS Chamber Orchestra Community Edition, recorded by Sam Gossner and
# Simon Dalzell. Sample cutting by Elan Hickler / Soundemote. CC0.
REV = "440300901dfe9275fd84e0b7763af1f8443ae62e"
LIB = Path.home()/".cache/ac/samples/vsco2-ce"/REV
REPO = "sgossner/VSCO-2-CE"
INSTRUMENTS = {
    "cello": ("Strings/Cello Section/susvib",r"_v1_1"),
    "viola": ("Strings/Viola Section/susvib",r"_v1_1"),
    "violin": ("Strings/Violin Section/susVib",r"_v1"),
    "pizz": ("Strings/Cello Section/pizzT",r"_v1_RR[12]"),
    "harp": ("Strings/Harp",r"_mf"),
    "flute": ("Woodwinds/Flute/susvib",r"_v1_1"),
    "clarinet": ("Woodwinds/Clarinet/susLong",r"_v1_rr1_sum"),
    "glock": ("Percussion/Glock",r"_medium_"),
}


def fetch():
    LIB.mkdir(parents=True,exist_ok=True)
    tree = LIB/"tree.json"
    if not tree.exists():
        data = subprocess.check_output(["curl","-fsSL","--retry","3","--max-time","60",
            f"https://api.github.com/repos/{REPO}/git/trees/{REV}?recursive=1"])
        if json.loads(data)["sha"]!=REV:
            raise ValueError("Check the sample revision")
        tree.write_bytes(data)
    index = json.loads(tree.read_text())
    assert index["sha"]==REV and not index["truncated"]
    targets = [x for x in index["tree"] if x["path"] in ("LICENSE","README.md") or
               (x["path"].endswith(".wav") and any(x["path"].startswith(prefix+"/") and
               re.search(pat,x["path"],re.I) for prefix,pat in INSTRUMENTS.values()))]
    def obtain(row):
        p = LIB/row["path"]
        p.parent.mkdir(exist_ok=True,parents=True)
        data = p.read_bytes() if p.exists() else subprocess.check_output(
            ["curl","-fsSL","--retry","3","--max-time","90",
             f"https://raw.githubusercontent.com/{REPO}/{REV}/"+quote(row["path"])])
        digest = hashlib.sha1(f"blob {len(data)}\0".encode()+data).hexdigest()
        if digest!=row["sha"]:
            raise ValueError(row["path"])
        if not p.exists():
            p.write_bytes(data)

    with ThreadPoolExecutor(max_workers=5) as pool:
        for i,_ in enumerate(pool.map(obtain,targets),1):
            if i%20==0 or i==len(targets):
                print("checked",i,"of",len(targets),flush=True)


def roots():
    # The harp calls middle C C4, the other sections call it C3.
    # Some low strings have almost no fundamental. Use the label to
    # select the octave, and the recorded overtones to check tuning.
    bank = {}
    for family,(folder,which) in INSTRUMENTS.items():
        samples = []
        for path in sorted((LIB/folder).glob("*.wav")):
            if not re.search(which,path.name,re.I):
                continue
            m = re.search(r"_([A-G]#?)(\d)(?:_|\.wav)",path.name)
            if not m:
                raise ValueError(path.name)
            pc = "C C# D D# E F F# G G# A A# B".split().index(m[1])
            y,r = sf.read(path,always_2d=True,frames=84000)
            x = y.mean(1)
            spec = abs(np.fft.rfft(x[:r] * signal.windows.tukey(min(r,len(x)),.2),r*2))
            pitch = pc+12*(int(m[2])+(1 if family=="harp" else 2))
            center = 440*2**((pitch-69)/12)
            candidates = []
            for h in range(1,5):
                j,k = round(center*h*1.96),round(center*h*2.04)+1
                loc = j+np.argmax(spec[j:k])
                candidates.append((spec[loc]/h, loc/(2*h)))
            hz = max(candidates)[1]
            if family=="pizz" or max(candidates)[0]<.09*np.max(spec):
                hz = center
            samples.append(dict(file=str(path.relative_to(LIB)),midi=pitch,
                                label=m[0][1:].split("_")[0].split(".")[0],hz=hz))
        if not samples:
            raise ValueError(family)
        bank[family] = samples
        print(family, " ".join(f"{s['label']}={s['midi']}" for s in samples),flush=True)
    return bank


if __name__=="__main__":
    fetch()
    (LIB/"roots.json").write_text(json.dumps(roots(),indent=2)+"\n")
