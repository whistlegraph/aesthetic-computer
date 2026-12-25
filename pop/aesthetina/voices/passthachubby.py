# voices/passthachubby.py — the song cut (65 bars, 2:02): the lines, their tunes and their steps are in
# arrangements/passthachubby.json, typed on notepat's keys, so the voice and the ocarina read one score.
# The lead is one voice. The harmony is the same take sung a third above and a sixth below, quiet, one a side.
# Prutti (Pruttivox clone): @jeffrey reports his OK for this song, 2026-12-24.
SCALE = [m for m in range(36, 96) if m % 12 in (9, 11, 1, 2, 4, 6, 8)]  # A major
third = lambda m, n: tuple((q, third(x, n)) for q, x in m) if isinstance(m, tuple) else SCALE[SCALE.index(m) + n]
SONG = META["lines"]
for k, s in enumerate(SONG):
    b, who, slug = s["bar"], s["who"], f"{s['line']}-{s['take']}"
    starts = [at(b, st) for st in s["steps"]]; midis = [KEY[c] - 12 for c in s["keys"]]
    t0 = s["steps"][-1]; midis[-1] = tuple((at(b, t0 + 2 * i) - at(b, t0), KEY[c] - 12) for i, c in enumerate(s["run"]))
    end = at(b, 28)
    if k + 1 < len(SONG): end = min(end, at(SONG[k + 1]["bar"], SONG[k + 1]["steps"][0]) - 0.1)
    hold = end - starts[-1]
    g = 1.3 if who == "jeffrey" else 2.0 * 10 ** (-META["pruttiDown"] / 20)
    phrase_ev(starts, who, slug, midis, hold, g, "lyric", -0.08 if who == "jeffrey" else 0.12)
    if s["harm"]:
        h = s["harm"] * g * 0.7
        phrase_ev([t + 0.014 for t in starts], who, slug, [third(m, 2 if max(KEY[c] for c in s["keys"]) < 81 else -2) for m in midis], hold, h, "lyric", 0.7)
        phrase_ev([t + 0.022 for t in starts], who, slug, [third(m, -5) for m in midis], hold, h * 0.8, "lyric", -0.7)
phrase_ev([at(61, 0), at(61, 4), at(61, 8), at(61, 12)], "jeffrey", "laklok-plain", [57, 57, 61, 64], BEAT * 1.5, 1.3, "lyric", 0.0)

# the choir under it: soft in the verse, open in the choruses, alone with the piano in the middle
def choir_run(a, b, vowel, slow, gain):
    bar = a
    while bar < b:
        n = 1
        while bar + n < b and META["chords"][bar + n] == META["chords"][bar]: n += 1
        choir_block(bar, n, META["chords"][bar], vowel, slow, gain); bar += n
choir_run(9, 15, "oo", 2, 0.5); choir_run(17, 33, "ah", 2, 0.6); choir_run(33, 41, "oo", 2, 0.8)
choir_run(45, 61, "ah", 2, 0.7); choir_run(61, 65, "oo", 2, 0.6)
for bar in (16, 44): accent(at(bar, 12), "yee", "shout", 0.6, -0.3, "toot"); accent(at(bar, 14), "haw", "shout", 0.7, 0.3, "toot")
