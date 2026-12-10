"""syllables.py — each take's sung syllables from its speech-to-text letters (avox6/stt/*.json).
    python3 avox6/syllables.py      (run from pop/study/out/pretty-girl-rock); writes avox6/syl/<LINE>-v<k>.json
One vowel group a syllable; consonants between two vowel groups are the onset of the second; a word's last
consonants are the coda of its last syllable. English spelling needs a few rules: a final silent e (and -es/-ed
after most consonants) is no syllable, a y before a vowel is a consonant, "le" after a consonant at the end is one.
A y after a vowel closes that vowel (ay, ey, oy). A digit token (the transcriber writes some numbers as digits) is sung as one piece over its whole span.
Each syllable keeps its letters (`text`), its letter span in the word, and its start/end from the character timings."""
import json, os, re, glob
HERE = os.path.dirname(os.path.abspath(__file__))
V = set("aeiouy")
NUM_SYL = {"0": 2, "1": 1, "2": 1, "3": 1, "4": 1, "5": 1, "6": 1, "7": 2, "8": 1, "9": 1, "10": 1, "11": 3, "12": 1}

def groups(w):
    """vowel groups of a lowercase word as (start, end) letter indexes"""
    out, i = [], 0
    while i < len(w):
        c = w[i]; isv = c in V and not (c == "y" and (i == 0 or (i + 1 < len(w) and w[i + 1] in "aeiou")))
        if isv:
            j = i + 1
            while j < len(w) and w[j] in "aeiou": j += 1
            if c != "y" and j < len(w) and w[j] == "y" and not (j + 1 < len(w) and w[j + 1] in "aeiou"): j += 1   # ay, ey, oy: one vowel
            out.append((i, j)); i = j
        else: i += 1
    if len(out) > 1:                                                 # silent endings
        s, e = out[-1]; tail = w[s:]
        if tail in ("e", "es", "ed") and not (tail == "ed" and w[s - 1:s] in ("t", "d")) and not (tail == "es" and w[s - 1:s] in ("s", "x", "z", "h", "c", "g")):
            if not (tail == "e" and w[s - 2:s] in ("bl", "cl", "dl", "fl", "gl", "kl", "pl", "tl", "zl")): out = out[:-1]
    return out

def syllables(word):
    """[(letter_from, letter_to)] for one word, onset consonants to the following vowel, coda to the last"""
    w = word.lower()
    if re.fullmatch(r"[0-9]+\.?", w):
        return [(0, len(w))] if NUM_SYL.get(w.strip("."), 1) == 1 else None
    letters = [i for i, c in enumerate(w) if c.isalpha() or c == "'"]
    if not letters: return []
    g = groups(re.sub(r"[^a-z']", "", w)) if w == re.sub(r"[^a-z']", "", w) else None
    if g is None:                                                    # punctuation inside the token: map back through the letters
        clean = "".join(w[i] for i in letters); gg = groups(clean); g = [(letters[a], letters[b - 1] + 1) for a, b in gg]
    if not g: return [(letters[0], letters[-1] + 1)]
    out = []
    for k, (a, b) in enumerate(g):
        start = letters[0] if k == 0 else g[k - 1][1]                 # the consonants after the previous vowel group are this one's onset
        end = g[k + 1][0] if k + 1 < len(g) else letters[-1] + 1
        if k + 1 < len(g): end = g[k][1]
        out.append((start, end))
    for k in range(1, len(out)): out[k] = (out[k - 1][1], out[k][1])
    out[-1] = (out[-1][0], letters[-1] + 1)
    return out

def build(path):
    j = json.load(open(path)); chars, cs, ce = [], [], []; syl = []
    words = [w for w in j["words"] if w["type"] in ("word", "spacing")]
    for w in words:
        if w["type"] == "spacing" or not w.get("characters"):
            chars.append(" "); cs.append(w["start"]); ce.append(w["end"]); continue
        base = len(chars)
        for c in w["characters"]: chars.append(c["text"]); cs.append(c["start"]); ce.append(c["end"])
        sp = syllables(w["text"])
        if sp is None: raise SystemExit(f"{path}: a number of more than one syllable, spell it out by hand")
        for a, b in sp:
            syl.append({"text": "".join(chars[base + a:base + b]).lower(), "word": len([s for s in syl if s.get("first")]) if False else None,
                        "from": round(cs[base + a], 3), "to": round(ce[base + b - 1], 3), "chars": [base + a, base + b]})
    wi = -1; ends = set()
    k = 0
    for w in words:                                                  # word index for each syllable
        if w["type"] != "word" or not w.get("characters"): continue
        wi += 1; n = len(syllables(w["text"]) or [])
        for q in range(n): syl[k + q]["word"] = wi; syl[k + q]["word_first"] = q == 0
        k += n
    return {"source": os.path.basename(path).replace(".json", ".mp3"), "syllables": syl,
            "alignment": {"characters": chars, "character_start_times_seconds": cs, "character_end_times_seconds": ce}}

if __name__ == "__main__":
    os.makedirs(os.path.join(HERE, "syl"), exist_ok=True)
    L = json.load(open(os.path.join(HERE, "lines.json")))
    for p in sorted(glob.glob(os.path.join(HERE, "stt", "*.json"))):
        r = build(p); name = os.path.basename(p)[:-5]; line = name.split("-")[0]
        json.dump(r, open(os.path.join(HERE, "syl", f"{name}.json"), "w"), indent=1)
        n = len(L["lines"][line]["notes"]); short = [s for s in r["syllables"] if s["to"] - s["from"] < 0.06]
        print(f"{name}: {len(r['syllables'])} syllables for {n} notes; syllables under 60 ms: {len(short)}")
