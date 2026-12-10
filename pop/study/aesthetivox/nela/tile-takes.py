"""tile-takes.py — syllable spans for the three NELA takes that tile edge to edge.
ElevenLabs' letter times run first letter to last letter of each word and drop the gaps between words, where real sound
sits (the l of "lights"). Each gap is cut where Whisper puts the word boundary when that falls inside the gap, else at
the quietest 5 ms frame in it; syllables inside a word meet where the next one starts. Writes takes/<LINE>.json."""
import json, numpy as np, soundfile as sf, pyworld as pw
WORDS = {1: [["do", "nate"], ["knee", "lah"], ["com", "pu", "ter"], ["club"]],
         2: [["all"], ["lights"], ["turn"], ["on"], ["when"], ["plots"], ["o", "pen"]],
         3: [["bye"], ["week"], ["lee"], ["tues", "days"], ["un", "til"], ["ten"]]}
LINES = {"HOOK": 1, "CH1": 2, "CH5": 2, "CH2": 3, "CH6": 3}
tiled = {}
for k, words in WORDS.items():
    take = json.load(open(f"line{k}-take.json")); syl = take["syllables"]
    x, fs = sf.read(f"line{k}-take.wav"); dur = len(x) / fs
    f0, t = pw.dio(x.astype(float), fs, frame_period=5); e = 10 * np.log10(pw.cheaptrick(x.astype(float), f0, t, fs).sum(1) + 1e-12)
    wb = [s["offsets"]["from"] / 1000 for s in json.load(open(f"whisper/line{k}.json"))["transcription"] if s["text"].strip()]
    spans, i = [], 0
    for w in words: spans.append(syl[i:i + len(w)]); i += len(w)
    cuts = []
    for a, b in zip(spans, spans[1:]):
        g0, g1 = a[-1]["to"], b[0]["from"]
        inside = [x_ for x_ in wb if g0 <= x_ <= g1]
        if inside: cuts.append((inside[0], "whisper"))
        elif g1 - g0 >= 0.01:
            q0, q1 = int(g0 / 0.005), max(int(g0 / 0.005) + 1, int(g1 / 0.005)); cuts.append(((q0 + int(np.argmin(e[q0:q1]))) * 0.005, "quietest"))
        else: cuts.append((g0, "touching"))
    out = []
    for n, w in enumerate(spans):
        start = max(0.0, w[0]["from"] - 0.03) if n == 0 else cuts[n - 1][0]
        end = min(dur, w[-1]["to"]) if n == len(spans) - 1 else cuts[n][0]
        for j, s in enumerate(w):
            out.append({"text": s["text"], "from": round(start if j == 0 else s["from"], 3), "to": round(end if j == len(w) - 1 else w[j + 1]["from"], 3)})
    al = take["alignment"]; chars = [c.lower() for c in al["characters"]]; said = "".join(chars); pos = max(0, said.find("]") + 1)
    for o in out:                                                     # the letters of each syllable, found in order as the take script did
        at = said.find(o["text"], pos); pos = at + len(o["text"])
        if o["text"][0] in "ckptsfhqx":
            soft = next((at + i for i, ch in enumerate(o["text"]) if ch in "aeiouylrmnw"), None)
            if soft is not None: o["onset_to"] = round(al["character_start_times_seconds"][soft], 3)
    tiled[k] = out
    print(f"line {k}: " + " · ".join(f"{s['text']} {s['from']:.2f}-{s['to']:.2f}" for s in out) + "   cuts: " + ", ".join(f"{c:.2f} {how}" for c, how in cuts))
for name, k in LINES.items():
    keep = [s for s in tiled[k] if not (k == 3 and s["text"] == "un")]
    json.dump({"source": f"nela-tag/line{k}-take.wav", "voice": "jeffrey-pvc (12-09 take; ElevenLabs letters, gaps cut by Whisper)", "syllables": keep}, open(f"takes/{name}.json", "w"), indent=1)
