# voices/bricker.py — "not a bricker": the vocal score; see arrangements/bricker.mjs
# boot 0–8 · verse 8–16 · verse II 16–24 · gap 24–26 · drop 26–42 · bells 42–50 · build 50–52 · drop II 52–64 · outro 64–68
#
# Four lines (../lyrics.bricker.json), each a whole spoken take stretched onto its notes. The notes are
# in arrangements/bricker.json ("tune"). Every section sings the same words in half the time: a line in
# two bars, a line a bar, the chant in two bars, the chant in one. The lead is one voice, alone.
# The screams are whole takes, laid in by bin/render.mjs (meta "shots").

T = META["tune"]
FOUR = ["ace", "fad", "big", "tea"]
PLAN = [(8, ["tea", "taw", "tea", "daw"], 2), (16, ["tea", "taw", "tea", "daw"] * 2, 1), (24, ["rib"], 2),
        (26, FOUR * 4, 1), (42, ["tea", "taw", "tea", "daw"], 2), (50, ["rib"], 2), (52, FOUR * 3, 1)]


def chord_at(bar):
    for start, words, per in PLAN:
        i = (bar - start) // per
        if bar >= start and i < len(words): return words[i]
    return "ace" if bar < 8 else "tea"


HEARD = json.load(open(OUT / "recog-takes.json"))
MOODS = ("plain", "excited", "deadpan", "curious", "shout", "sad", "tired", "whisper")


def cast(line, want=()):
    """the first of the wanted moods that reads back whole; failing that, the best take."""
    score = {c: HEARD.get(f"jeffrey/{line}-{c}", {}).get("recall", 0) for c in MOODS}
    clean = [c for c in MOODS if score[c] >= 1] or [max(MOODS, key=lambda c: score[c])]
    return next((c for c in want if c in clean), clean[0])


def line(bar, key, name, want=(), gain=1.3, hold=None):
    """one line of the tune `key` from a bar; the last syllable is held `hold` sixteenths."""
    notes = T[key][name]; starts = [at(bar, st) for st, _ in notes]; mood = cast(name, want)
    print(f"  bar {bar:2d} {key:<6}{name:<9}{mood}")
    phrase_ev(starts, "jeffrey", f"{name}-{mood}", [m for _, m in notes], (hold or 3) * S16, gain, "lyric", 0.0)


# ── boot: two lines inside the music box ──
line(4, "slow", "pill", ("tired", "sad", "plain"), 0.9, 8)
line(6, "slow", "bricker", ("curious", "plain"), 0.9, 8)

# ── verse 8–16: a line every two bars ──
for j, (name, want) in enumerate([("pill", ("plain", "deadpan")), ("bricker", ("deadpan", "plain")), ("butter", ("curious", "plain")), ("quicker", ("curious", "excited"))]):
    line(8 + 2 * j, "slow", name, want, hold=8)

# ── verse II 16–24: a line every bar, twice ──
for rep, wants in enumerate([(("excited", "plain"), ("plain", "deadpan"), ("excited", "plain"), ("curious", "excited")),
                             (("plain", "excited"), ("excited", "plain"), ("plain", "excited"), ("shout", "excited"))]):
    for j, name in enumerate(["pill", "bricker", "butter", "quicker"]):
        line(16 + 4 * rep + j, "bar", name, wants[j], hold=5)

# ── drop 26–42: the whole chant in two bars; A minor asks, A major answers and adds the last word ──
for j, bar in enumerate(range(26, 42, 4)):
    for name, want in [("pill", ("excited", "plain")), ("bricker", ("plain", "excited")), ("butter", ("excited", "plain"))]:
        line(bar, "Q", name, want)
    for name, want in [("pill", ("shout", "excited")), ("bricker", ("excited", "shout")), ("butter", ("excited", "plain")), ("quicker", ("shout", "excited"))]:
        line(bar + 2, "A", name, want, hold=2)

# ── bells 42–50: slow again, and tired ──
for j, (name, want) in enumerate([("pill", ("sad", "tired")), ("bricker", ("tired", "sad")), ("butter", ("sad", "tired")), ("quicker", ("tired", "sad"))]):
    line(42 + 2 * j, "slow", name, want, 1.5, 8)

# ── drop II 52–64: the chant in one bar; the next bar is the scream (render.mjs) with the last word sung under it ──
for bar in range(52, 62, 2):
    key = "fastQ" if chord_at(bar) == "ace" else "fastA"
    for name, want in [("pill", ("excited", "shout")), ("bricker", ("excited", "plain")), ("butter", ("excited", "plain"))]:
        line(bar, key, name, want, hold=1.5)
    hi = chord_at(bar + 1) == "tea"
    phrase_ev([at(bar + 1, 0), at(bar + 1, 4)], "jeffrey", f"quicker-{cast('quicker', ('shout', 'excited'))}", [64, 69] if hi else [62, 65], 6 * S16, 1.2, "lyric", 0.0)
for name, want in [("pill", ("shout", "excited")), ("bricker", ("shout", "excited")), ("butter", ("shout", "excited"))]:
    line(62, "fastA", name, want, hold=1.5)

# ── outro: the last word, slowly ──
phrase_ev([at(65, 0), at(65, 8)], "jeffrey", f"quicker-{cast('quicker', ('tired', 'sad', 'plain'))}", [61, 57], BEAT * 3, 1.0, "lyric", 0.0)


def arp_block(bar, nbars, word, vowel, gain=0.5, pan=0.0):
    tn = tones(word, 57, 76); cyc = tn + tn[-2:0:-1]
    path = tuple((j * S16, cyc[j % len(cyc)]) for j in range(nbars * 16))
    ev(at(bar), vowel, path[0][1], nbars * BAR, None, gain, "choir", path=path, toot=False, halo=0.15, vib=0.0,
       rel=0.3, pan=pan, decay=S16 * 1.6, floor=0.12)


# ── the choir: stretched vowels walking each chord, far under the lead ──
for j, bar in enumerate(range(8, 16, 2)): choir_block(bar, 2, chord_at(bar), "oo", 2, 0.6)
for bar in range(16, 24): choir_block(bar, 1, chord_at(bar), "ah", 1, 0.65)
accent(at(23, 12), "yee", "shout", 0.8, -0.2, "toot"); accent(at(23, 14), "haw", "shout", 0.9, 0.2, "toot")
for j, bar in enumerate(range(26, 42)):
    w = chord_at(bar)
    choir_block(bar, 1, w, "ah", 1, 0.8)
    if j % 2 == 0: arp_block(bar, 1, w, "ah", 0.45, [-0.7, 0.7][(j // 2) % 2])
    chord_word(bar, w, BAR * 0.97)
for j, bar in enumerate(range(42, 50, 2)): choir_block(bar, 2, chord_at(bar), "oo", 2, 1.0)
for j, bar in enumerate(range(52, 63)):
    w = chord_at(bar)
    choir_block(bar, 1, w, "ee", 1, 0.75)
    if j % 2 == 0: arp_block(bar, 1, w, "ee", 0.4, [-0.7, 0.7][(j // 2) % 2])
    chord_word(bar, w, BAR * 0.97)
choir_block(64, 4, "tea", "oo", 2, 0.6)
