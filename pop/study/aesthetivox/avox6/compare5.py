"""compare5.py — where avox5 put each syllable, against avox6.
    .venv/bin/python avox6/compare5.py      (run from pop/study/out/pretty-girl-rock, after assign.py and avox6-sing.py)
avox5 sang acoustic pieces, not syllables. This finds each syllable's vowel in the take avox5 used (letters from the same
transcription, edges on the sound as in assign.py), follows it through avox5's piece map (where each piece's first voiced
frame landed, its vowel stretch, its consonants kept 1:1 with avox5's caps) to the line second avox5 sang it at, and names
the note sounding there. avox6 sings syllable i's vowel on the first note assign.py gave it. Writes compare5.json."""
import json, os, warnings, numpy as np, importlib.util
warnings.filterwarnings("ignore")
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.dirname(HERE); A5 = os.path.join(ROOT, "avox5")
spec = importlib.util.spec_from_file_location("asg", os.path.join(HERE, "assign.py")); asg = importlib.util.module_from_spec(spec); spec.loader.exec_module(asg)
ac = asg.ac; hop = ac.hop; L = asg.L; BEAT = asg.BEAT; PRE = asg.PRE
NAMES = "C C# D D# E F F# G G# A A# B".split()
def nm(m): return f"{NAMES[m % 12]}{m // 12 - 1}"
out = {}
for name in ("CH1", "CH2", "HOOK", "CH5", "CH6"):
    t5 = json.load(open(os.path.join(A5, "takes", f"{name}.json"))); s5 = json.load(open(os.path.join(A5, "sung", f"{name}.wav.json")))["pieces"]
    v5 = int(t5["source"].split("-v")[-1][0])
    r = json.load(open(os.path.join(HERE, "syl", f"{name}-v{v5}.json")))
    x, fs, f0, ev, e = ac.analyse(os.path.join(ROOT, t5["source"])); son, cand = ac.cuts(f0, ev, e)
    syl = [dict(s) for s in r["syllables"]]; asg.match_cuts(syl, cand, son)
    for s in syl: s["vowel"] = asg.vowel_start(s, son)
    son5 = ((f0 > 0) | (ev > ev.max() - 12)) & (e > e.max() - 45)                     # avox5's own sonorant mask
    def map5(t):
        q = int(round(t / hop))
        for src, pc in zip(t5["syllables"], s5):
            a0 = int(max(0, src["from"]) / hop); a1 = int(src["to"] / hop)
            if not (a0 <= q < a1): continue
            v = son5[a0:a1].copy()
            for vv, i, j in ac.runs(v):
                if not vv and 0 < i and j < len(v) and j - i < 6: v[i:j] = True
            for vv, i, j in ac.runs(v):
                if vv and j - i < 4: v[i:j] = False
            rs = ac.runs(v); fv = next((n_ for n_, (vv, i, j) in enumerate(rs) if vv), None)
            if fv is None: return None
            first = a0 + rs[fv][1]
            if q < first: return pc["vowel"] - (first - q) * hop
            tt = pc["vowel"]
            for n_, (vv, i, j) in enumerate(rs[fv:], start=fv):
                i, j = a0 + i, a0 + j; m = min(j, q + 1) - i if q < j else j - i
                tt += (m * pc["stretch"] if vv else min(m, 12 if n_ == len(rs) - 1 else 30)) * hop
                if q < j: return tt
            return tt
        return None
    tn = L["lines"][name]["notes"]; on = [(n["beat"] + PRE) * BEAT for n in tn]
    def note_at(t):
        k = int(np.searchsorted(on, t + 1e-6) - 1); return max(0, k)
    plan6 = json.load(open(os.path.join(HERE, "plans", f"{name}.json")))["syllables"]
    rows = []
    for i, (s, p6) in enumerate(zip(syl, plan6)):
        t5_ = map5(s["vowel"]); t6 = p6["from"]; n6 = p6["notes"][0]
        if t5_ is None: rows.append({"syllable": i, "avox5": None, "avox6": round(t6, 3), "note6": n6, "moved": "not sung in avox5"}); continue
        n5 = note_at(t5_); d = round((t6 - t5_) * 1000)
        rows.append({"syllable": i, "avox5": round(t5_, 3), "avox6": round(t6, 3), "shift_ms": d, "note5": n5, "note6": n6,
                     "moved": n5 != n6 or abs(d) > 40})
    out[name] = {"avox5_take": f"v{v5}", "syllables": rows}
    print(name, f"(avox5 used v{v5})")
    for r_ in rows:
        if r_["avox5"] is None: print(f"   {r_['syllable']}: not sung in avox5 → note {r_['note6']} ({nm(tn[r_['note6']]['midi'])})"); continue
        flag = "MOVED" if r_["moved"] else "     "
        print(f"   {flag} {r_['syllable']}: avox5 {r_['avox5']:.2f} s on note {r_['note5']} ({nm(tn[r_['note5']]['midi'])}) → avox6 {r_['avox6']:.2f} s on note {r_['note6']} ({nm(tn[r_['note6']]['midi'])}), {r_['shift_ms']:+d} ms")
json.dump(out, open(os.path.join(HERE, "compare5.json"), "w"), indent=1)
