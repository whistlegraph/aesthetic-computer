"""assign.py — which topline notes each letter-timed syllable sings, and which take of each line to use.
    .venv/bin/python avox6/assign.py      (run from pop/study/out/pretty-girl-rock, after stt.mjs and syllables.py)
1. Syllable edges from the letters are good to about 20-40 ms (the transcriber's clock steps 20 ms). Each edge between
   two syllables is moved to the sound's own cut when one is near: the start of a consonant within 60 ms before or
   40 ms after, otherwise the deepest dip in the vowel band within 50 ms.
2. Notes go to syllables in order, each syllable starting on a note. With more notes than syllables, a note that starts
   no syllable is a melisma on the syllable before it: cheap for a short note a step or two from its neighbour, dear for
   a long note, a leap, or a repeated pitch (Keri re-struck it for a reason). The syllable's place in the spoken line
   and the evenness of the vowel stretch settle the rest. With more syllables than notes, a repeated pitch was merged by
   pyin and is split at the later syllable (not needed in these lines, so not built: it stops with a message).
3. All four variants say the same words (see NOTES.md). The variant chosen per line is the one that whispered the
   fewest seconds of sung vowel (each vowel's unvoiced share times how long it is sung), plus a quarter of the per-note fit cost.
Writes avox6/takes/<LINE>.json (syllables with letters and take seconds, plus the letter alignment) and
avox6/plans/<LINE>.json (syllables with line seconds and gestures). Line seconds: 0 = 1.5 beats before the downbeat."""
import json, os, sys, warnings, numpy as np
warnings.filterwarnings("ignore")
import importlib.util
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.dirname(HERE)
spec = importlib.util.spec_from_file_location("ac", os.path.join(HERE, "acoustics.py")); ac = importlib.util.module_from_spec(spec); spec.loader.exec_module(ac)
L = json.load(open(os.path.join(HERE, "lines.json"))); BEAT = L["beat"]; PRE = 1.5; hop = ac.hop

def parts(text):
    """a syllable's onset and coda letters (no vowel letters: a digit token, both unknown)"""
    t = text.lower().replace("'", ""); vs = [i for i, c in enumerate(t) if c in "aeiou" or (c == "y" and i > 0)]
    return (t[:vs[0]], t[vs[-1] + 1:]) if vs else ("?", "?")

def gap_owner(g0, g1, coda_prev, on_next):
    """where a voiceless gap between two syllables parts: the coda before keeps at most 60 ms of it when a voiceless onset
    follows (the singer keeps no more anyway), all of it before a voiced onset, all but a 50 ms closure before b d g j"""
    if not on_next: return g1
    if not coda_prev: return g0
    if on_next[:2] in ("sh", "ch") or (on_next[0] in "ptkfcqs" and on_next[:2] != "th"): return g0 + min(0.06, 0.4 * (g1 - g0))
    if on_next[0] in "bdgj": return max(g0, g1 - 0.05)
    return g1

def match_cuts(syl, cand, son=None):
    """move each letter edge between syllables onto one of the sound's own cuts, in order (letters say how many
    syllables and roughly where; the sound says exactly where). An edge with no cut within 120 ms keeps its letter time."""
    S = len(syl); B = [s["from"] for s in syl[1:]]; C = len(cand); INF = 1e9
    def c_cost(k, c):
        d = abs(cand[c]["start"] - B[k])
        if d > 0.12: return INF
        return d / 0.05 + (0.6 if cand[c]["kind"] == "dip" else 0.0)
    # D[k][c]: edges 0..k placed, edge k on cut c (c = C means "kept its letter time")
    D = np.full((S - 1, C + 1), INF); bk = {}
    for k in range(S - 1):
        for c in range(C + 1):
            here = 2.4 if c == C else c_cost(k, c)
            if here >= INF: continue
            if k == 0: D[k, c] = here; bk[(k, c)] = None; continue
            for p in range(C + 1):
                if D[k - 1, p] >= INF: continue
                if c < C and p < C and p >= c: continue                     # cuts in order, never shared
                tp = cand[p]["start"] if p < C else B[k - 1]; tc = cand[c]["start"] if c < C else B[k]
                if tc <= tp + 0.04: continue
                if D[k - 1, p] + here < D[k, c]: D[k, c] = D[k - 1, p] + here; bk[(k, c)] = p
    c = int(np.argmin(D[S - 2])); path = [c]
    for k in range(S - 2, 0, -1): c = bk[(k, c)]; path.append(c)
    path = path[::-1]; moved = []
    for k, c in enumerate(path):
        if c == C: moved.append(None); continue
        cut = cand[c]; on_next, coda_prev = parts(syl[k + 1]["text"])[0], parts(syl[k]["text"])[1]
        if cut["kind"] == "consonant":                                   # the letters say whose the consonant gap is: a vowel-initial syllable
            b = gap_owner(cut["start"], cut["end"], coda_prev, on_next)  # leaves it to the coda before, an open syllable gives it to the onset after
            syl[k + 1]["from"] = round(b, 3); syl[k]["to"] = round(b, 3)
        elif cut["kind"] == "pause":
            syl[k + 1]["from"] = round(cut["end"] if not on_next else cut["start"], 3); syl[k]["to"] = round(cut["t"], 3)
        else:
            syl[k + 1]["from"] = round(cut["start"], 3); syl[k]["to"] = round(min(syl[k]["to"], cut["t"]), 3)
        if syl[k]["to"] <= syl[k]["from"] + 0.04: syl[k]["to"] = round(syl[k + 1]["from"], 3)
        moved.append(round((syl[k + 1]["from"] - B[k]) * 1000))
    for k, s in enumerate(syl):                                          # a syllable runs to the end of its own sound
        if son is not None and (k == S - 1 or s["to"] < s["from"] + 0.06):
            q = int(s["from"] / hop)
            while q < len(son) and not son[q] and q < int(s["from"] / hop) + 30: q += 1
            while q < len(son) and son[q]: q += 1
            end = q * hop + (0.06 if k == S - 1 else 0.0)
            s["to"] = round(max(s["to"], min(end, syl[k + 1]["from"]) if k + 1 < S else end), 3)
        if s["to"] < s["from"] + 0.06: s["to"] = round(s["from"] + 0.06, 3)
    return moved

def vowel_start(s, son):
    """where the syllable's vowel (or its first sonorant) begins in the take: after its onset consonant"""
    a, b = int(round(s["from"] / hop)), int(round(s["to"] / hop)); on = np.flatnonzero(son[a:b])
    return round((a + on[0]) * hop, 3) if len(on) else s["from"]

def topline_gaps(name):
    """silence before each template note in the topline itself (median over chorus-1 passes): a gap of 70 ms or more is
    a voiceless consonant in Keri's line, so that note starts a syllable"""
    T = json.load(open(os.path.join(HERE, "topline-notes.json"))); notes = T["notes"]; D0 = T["first_downbeat"]
    tpl = L["lines"][name]["notes"]; rows = []
    for bar in L["lines"][name]["from_bars"]:
        r = []
        for n in tpl:
            t = D0 + bar * 4 * BEAT + n["beat"] * BEAT; k = int(np.argmin([abs(x["s0"] - t) for x in notes]))
            r.append(notes[k] if abs(notes[k]["s0"] - t) < 0.12 and notes[k]["midi"] == n["midi"] else None)
        rows.append([None if k == 0 or r[k] is None or r[k - 1] is None else r[k]["t0"] - r[k - 1]["t1"] for k in range(len(tpl))])
    return [float(np.median([x[k] for x in rows if x[k] is not None])) if any(x[k] is not None for x in rows) else 0.0 for k in range(len(tpl))]

W_T, W_R = 8.0, 1.5                                                     # weights: where the syllable sits in the spoken line, how evenly vowels stretch

def assign(takes, notes, end, gaps):
    """one note grouping for the line, scored over every variant at once (they say the same words)"""
    S, M = len(takes[0]), len(notes)
    if S > M: raise SystemExit("more syllables than notes: split a repeated pitch by hand")
    on = [n["s"] for n in notes] + [end]; rel_s = [(o - on[0]) / (on[-1] - on[0]) for o in on]
    per = []
    for syl in takes:
        t0, t1 = syl[0]["vowel"], syl[-1]["to"]
        spoken = [max(0.06, s["to"] - s["vowel"]) for s in syl]
        per.append(([(s["vowel"] - t0) / (t1 - t0) for s in syl], spoken, (on[-1] - on[0]) / sum(spoken)))
    def mel(k):                                                          # note k sung as a melisma on the syllable before it
        step = abs(notes[k]["midi"] - notes[k - 1]["midi"]); d = on[k + 1] - on[k]
        c = 2.0 if step == 0 else 0.3 if step <= 2 else 0.6 if step <= 4 else 2.0        # a slur by step or third is cheap; a re-struck pitch or a leap is not
        return c + (2.5 if gaps[k] >= 0.07 else 1.0 if gaps[k] >= 0.035 else 0.0)
    def voiceless(i):                                                     # how sure the letters are of a voiceless edge before syllable i
        if i == 0: return 0.0
        on_, prev = takes[0][i]["text"].lower(), takes[0][i - 1]["text"].lower().rstrip("'").rstrip("e") or "e"
        on_ = on_.lstrip("'")
        a = 1.0 if (on_[:2] in ("sh", "ch") or (on_[:1] in "ptkfcq" and on_[:2] != "th")) else 0.6 if on_[:1] == "s" else 0.4 if on_[:1] == "h" else 0.0
        if on_[:1] in "td" and on_[1:2] in "aeiouy" and not takes[0][i]["word_first"] and prev[-1:] in "aeiouy": a = 0.2   # a flapped t between vowels in a word is voiced
        b = 1.0 if prev[-1:] in "tkpf" else 0.4 if prev[-1:] == "s" else 0.0
        if prev.replace("'", "").endswith("nt"): b = 0.4                     # the t of a -n't before a consonant is held in the throat, not released
        return max(a, b)
    def edge(i, j):                                                      # Keri's line is silent before a note where a voiceless consonant sits
        x = voiceless(i)
        return 1.2 * x if gaps[j] < 0.03 else (0.4 if (x == 0 and gaps[j] >= 0.07) else 0.0)
    def unit(i, j, j2, v):
        rel_t, spoken, R = per[v]; r = (on[j2] - on[j]) / spoken[i]
        return W_T * (rel_t[i] - rel_s[j]) ** 2 + W_R * np.log(r / R) ** 2
    INF = 1e9; C = np.full((S + 1, M + 1), INF); back = {}; C[0, 0] = 0
    for i in range(S):
        for j in range(M):
            if C[i, j] >= INF: continue
            m_ = 0.0
            for j2 in range(j + 1, M + 1):
                if j2 > j + 1: m_ += mel(j2 - 1)
                if (i + 1 == S) != (j2 == M): continue
                c = C[i, j] + np.mean([unit(i, j, j2, v) for v in range(len(takes))]) + m_ + edge(i, j)
                if c < C[i + 1, j2]: C[i + 1, j2] = c; back[(i + 1, j2)] = j
    groups, j2 = [], M
    for i in range(S, 0, -1):
        j = back[(i, j2)]; groups.append(list(range(j, j2))); j2 = j
    groups = groups[::-1]
    fit = [float(sum(unit(i, g[0], g[-1] + 1, v) for i, g in enumerate(groups))) for v in range(len(takes))]
    def breakdown(gs):                                                   # timing, melisma and consonant-edge costs of any grouping
        return {"timing": round(float(np.mean([sum(unit(i, g[0], g[-1] + 1, v) for i, g in enumerate(gs)) for v in range(len(takes))])), 2),
                "melisma": round(float(sum(mel(k) for g in gs for k in g[1:])), 2), "edges": round(float(sum(edge(i, g[0]) for i, g in enumerate(gs))), 2)}
    assign.breakdown = breakdown
    return float(C[S, M]), groups, fit

OVERRIDE = {    # line: (groups, reason) — where the cost cannot choose
    "CH1": ([[0], [1, 2, 3], [4, 5], [6, 7], [8], [9], [10], [11]],
            "the cost ties (4.02 against 4.01 for syllables 3-6 on F#4 | G4 | A4 | F#4-A4). The tie goes to the reading that "
            "makes the 0.12 s G4 (note 7) a passing note at the end of syllable 3 rather than a syllable of its own, and "
            "sings syllables 4-7 on A4 F#4 A4 F#4, the figure CH5 sings in the same place."),
}

def mel_reason(notes, g):
    out = []
    for k in g[1:]:
        step = notes[k]["midi"] - notes[k - 1]["midi"]; d = notes[k]["dur"]
        out.append(f"note {k} ({'+' if step > 0 else ''}{step} st, {d * 1000:.0f} ms)")
    return ", ".join(out)

if __name__ == "__main__":
    os.makedirs(os.path.join(HERE, "takes"), exist_ok=True); os.makedirs(os.path.join(HERE, "plans"), exist_ok=True)
    report = {}
    for name in (sys.argv[1:] or ["CH1", "CH2", "HOOK", "CH5", "CH6"]):
        tn = L["lines"][name]["notes"]
        notes = [{"s": (n["beat"] + PRE) * BEAT, "midi": n["midi"]} for n in tn]; end = (tn[-1]["to"] + PRE) * BEAT
        for k, n in enumerate(notes): n["dur"] = (notes[k + 1]["s"] if k + 1 < len(notes) else end) - n["s"]
        gaps = topline_gaps(name); takes_ = []; info = []
        for v in range(4):
            r = json.load(open(os.path.join(HERE, "syl", f"{name}-v{v}.json")))
            x, fs, f0, ev, e = ac.analyse(os.path.join(ROOT, "sim", "takes", f"{name}-v{v}.mp3"))
            son, cand = ac.cuts(f0, ev, e); act = e > e.max() - 45
            syl = [dict(s) for s in r["syllables"]]; moved = match_cuts(syl, cand, son)
            whisper = 0
            for s in syl:
                s["vowel"] = vowel_start(s, son)
                f = son[int(s["vowel"] / hop):max(int(s["vowel"] / hop) + 1, int(s["to"] / hop))]
                s["sonorant"] = round(float(f.mean()), 2); whisper += s["sonorant"] < 0.4
            takes_.append(syl); info.append((v, r, moved, whisper, float((f0[act] > 0).mean())))
        cost, groups, fit = assign(takes_, notes, end, gaps)
        dp_groups = groups
        if name in OVERRIDE:                                             # a reading the cost can't see, with its reason (NOTES.md)
            groups = OVERRIDE[name][0]; assert sum(len(g) for g in groups) == len(notes) and len(groups) == len(takes_[0])
            print("   override " + "  ".join(f"{i}→{g[0]}" + (f"-{g[-1]}" if len(g) > 1 else "") for i, g in enumerate(groups)) + " — " + OVERRIDE[name][1])
        print(f"{name}: {len(takes_[0])} syllables / {len(notes)} notes; topline gaps (ms) " + " ".join(f"{g * 1000:.0f}" for g in gaps))
        print("   assignment " + "  ".join(f"{i}→{g[0]}" + (f"-{g[-1]}" if len(g) > 1 else "") for i, g in enumerate(groups)))
        for (v, r, moved, whisper, voiced), f in zip(info, fit):
            print(f"   v{v}: whispered vowels {whisper}, voiced {voiced:.0%}, fit {f / len(notes):.2f}, edges moved to the sound (ms) {moved}")
        on_ = [n["s"] for n in notes] + [end]; held_for = [on_[g[-1] + 1] - on_[g[0]] for g in groups]
        deficit = [round(sum(max(0.0, 1 - s["sonorant"]) * d for s, d in zip(takes_[v], held_for)), 2) for v in range(4)]   # seconds of sung vowel each take whispered
        print("   whisper deficit per variant", deficit)
        cands = sorted([(deficit[v], f, v, takes_[v], groups, r, moved, voiced) for (v, r, moved, w, voiced), f in zip(info, fit)], key=lambda c: c[0] + 0.25 * c[1] / len(notes))
        whisper, cpn, v, syl, groups, r, moved, voiced = cands[0]
        print(f"  → {name}: v{v}")
        take = {"source": f"sim/takes/{name}-v{v}.mp3", "variant": v, "voice": "jeffrey-pvc (11-06 take; letters from ElevenLabs scribe_v1)",
                "syllables": [{"text": s["text"], "from": s["from"], "to": s["to"], "vowel": round(s["vowel"], 3), "sonorant": s["sonorant"], "chars": s["chars"]} for s in syl],
                "alignment": r["alignment"], "edges_moved_ms": moved}
        plan = {"line": name, "clock": "line seconds; 0 = 1.5 beats before the line's downbeat", "beat": BEAT, "lead_beats": PRE,
                "syllables": [{"text": s["text"], "from": round(notes[g[0]]["s"], 4), "to": round(notes[g[-1] + 1]["s"] if g[-1] + 1 < len(notes) else end, 4),
                               "notes": g, "gestures": [{"kind": "start" if k == g[0] else "bend", "from": round(notes[k]["s"], 4),
                                                        "to": round(notes[k + 1]["s"] if k + 1 < len(notes) else end, 4), "note": notes[k]["midi"]} for k in g]}
                              for s, g in zip(syl, groups)]}
        json.dump(take, open(os.path.join(HERE, "takes", f"{name}.json"), "w"), indent=1)
        json.dump(plan, open(os.path.join(HERE, "plans", f"{name}.json"), "w"), indent=1)
        report[name] = {"variant": v, "assignment": {str(i): g for i, g in enumerate(groups)},
                        "cost_assignment": {str(i): g for i, g in enumerate(dp_groups)}, "override": OVERRIDE.get(name, [None, None])[1],
                        "melismas": {str(i): mel_reason(notes, g) for i, g in enumerate(groups) if len(g) > 1},
                        "topline_gaps_ms": [round(g * 1000) for g in gaps],
                        "ranking": [{"variant": c[2], "whisper_deficit": c[0], "fit": round(c[1] / len(notes), 3), "voiced": round(c[7], 3)} for c in cands]}
    json.dump(report, open(os.path.join(HERE, "assignments.json"), "w"), indent=1)
