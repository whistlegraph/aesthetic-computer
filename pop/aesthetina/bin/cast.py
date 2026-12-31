#!/usr/bin/env python3
"""cast.py — which mood of each line reads back best on the line's own notes?

For an arrangement whose json carries "lines" ({l: line, s: steps, n: notes, h: hold}), every take of each
line (vault phrases/<line>-<mood>.json) is sung on its first placement and read back by whisper.cpp. The
best mood per line is printed and, with --write, saved as the json's "cast" (voices/<arr>.py reads it).
"heard" in the json maps a line to the plain words a listener should hear when the lyric sheet spells
them for the voice ("oosss"); lines of coined words with no entry there are left to the first mood.

usage: pop/.venv/bin/python pop/aesthetina/bin/cast.py --arr=ousss [--write] [--moods=gentle,plain,warm]
"""
import difflib, json, os, re, subprocess, sys, tempfile
from pathlib import Path
import soundfile as sf
sys.path.insert(0, str(Path(__file__).resolve().parent))
import voice as V

MODEL = os.environ.get("WHISPER_MODEL", str(Path.home() / "Models/ggml-large-v3-turbo-q5_0.bin"))
MOODS = next((a[8:] for a in sys.argv if a.startswith("--moods=")), "gentle,plain,warm").split(",")
ARRJ = V.HERE.parent / "arrangements" / f"{V.ARR}.json"
HEARD = V.META.get("heard", {}); LANG = V.META.get("lang", {})
PH = V.LIB.parents[1] / "jeffrey-phonemes" / "phrases"
TMP = Path(tempfile.mkdtemp(prefix="cast-"))
norm = lambda s: re.sub(r"[^a-zà-ÿ ]", "", s.lower().replace("-", " ")).split()
best = {}
for s in V.META["lines"]:
    line = s["l"]
    if line in best or line not in HEARD: continue
    want = norm(HEARD[line]); rows = []
    for mood in MOODS:
        if not (PH / f"{line}-{mood}.json").exists(): continue
        rel = [(st - s["s"][0]) * V.S16 for st in s["s"]]
        _, y = V.sing_phrase("jeffrey", f"{line}-{mood}", rel, s["n"], s["h"] * V.S16, nat=V.META.get("nat", 0.55))
        f = TMP / f"{line}-{mood}.wav"; sf.write(f, y * 0.5, V.PFS)
        f16 = f.with_suffix(".16k.wav")
        subprocess.run(["/opt/homebrew/bin/ffmpeg", "-loglevel", "error", "-y", "-i", str(f), "-ar", "16000", "-ac", "1", str(f16)], check=True)
        got = subprocess.run(["whisper-cli", "-m", MODEL, "-l", LANG.get(line, "en"), "-np", "-nt", "-f", str(f16)], capture_output=True, text=True).stdout.strip().replace("\n", " ")
        r = difflib.SequenceMatcher(None, " ".join(want), " ".join(norm(got))).ratio()  # by letters: near misses count
        rows.append((r, mood, got))
    rows.sort(reverse=True); best[line] = rows[0][1]
    print(f"{line:<11}" + " · ".join(f"{m} {r:.2f} “{g}”" for r, m, g in rows), flush=True)
if "--write" in sys.argv:
    meta = json.load(open(ARRJ)); meta["cast"] = best
    txt = open(ARRJ).read(); cut = txt.index(',\n "lines"')
    head = json.loads(txt[:cut] + "}"); head["cast"] = best
    open(ARRJ, "w").write(json.dumps(head, indent=1, ensure_ascii=False)[:-2] + txt[cut:])
    print("cast written to", ARRJ)
