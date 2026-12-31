# voices/ousss.py — "ousss" (119 bars at 84, 5:40): an ambient song on a text Pruttipal sent 2026-12-28 for an
# r8Dio programme about AI. The words are Koo Jeong A's titles and coinages (Ousss, OUSSSMOS, Odorama Cities,
# Dr. Vogt, Maisons Flottantes); "oosss" is how the lyric sheet spells Ousss for the voice (Korean 우스).
# The lines, their notes and steps are in arrangements/ousss.json; this file casts the takes and sings the
# letters: every "A" is the vowel ah on the note A, and OooOoO is long and short oh.
PH = LIB.parents[1] / "jeffrey-phonemes" / "phrases"
SCALE = [m for m in range(33, 96) if m % 12 in (9, 11, 1, 3, 4, 6, 8)]  # A lydian
third = lambda m, n: SCALE[SCALE.index(m) + n]
CAST = META.get("cast", {})  # line → mood, where the first choice did not read back


def cast(line, want=None):
    for c in [CAST.get(line), want, "gentle", "plain", "warm"]:
        if c and (PH / f"{line}-{c}.json").exists(): return c
    raise SystemExit(f"no take of {line}: run bin/phrases.mjs")


for s in META["lines"]:
    b, slug = s["b"], f"{s['l']}-{cast(s['l'], s.get('m'))}"
    starts = [at(b, st) for st in s["s"]]; hold = s["h"] * S16; g = s.get("g", 1.3); pan = s.get("pan", 0.0)
    phrase_ev(starts, "jeffrey", slug, s["n"], hold, g, "lyric", pan)
    if s.get("harm"):  # a third above, quiet and to one side; a sixth below on the other
        phrase_ev([t + 0.015 for t in starts], "jeffrey", slug, [third(m, 2) for m in s["n"]], hold, g * s["harm"], "lyric", 0.6)
        phrase_ev([t + 0.024 for t in starts], "jeffrey", slug, [third(m, -5) for m in s["n"]], hold, g * s["harm"] * 0.8, "lyric", -0.6)


def A(t, m, hold, g=0.7, pan=0.0, cents=0):
    ev(t, "ah", m, hold, None, g, "choir", toot=False, halo=0.15, vib=0.07, rel=0.9, pan=pan, cents=cents)


def eight_as(bar):  # A A A A A A A A, then A: eight entries across three octaves, and all of them at once
    for i, m in enumerate([57, 57, 69, 57, 45, 69, 57, 45]):
        A(at(bar + i // 2, i % 2 * 8), m, BAR * 1.4, 0.6, [-0.5, 0.5, 0.2, -0.2][i % 4], [0, 6, -5, 4][i % 4])
    for m, pan, c in [(45, 0.0, 0), (57, -0.4, 5), (57, 0.4, -5), (69, 0.0, 3)]: A(at(bar + 4), m, BAR * 1.8, 0.6, pan, c)


eight_as(4); eight_as(104)
for i, (bar, s16, m) in enumerate([(95, 0, 57), (95, 8, 69), (96, 0, 57), (96, 8, 45)]): A(at(bar, s16), m, BAR * 1.2, 0.6, [-0.4, 0.4][i % 2])
for m, pan in [(45, 0.0), (57, -0.4), (69, 0.4)]: A(at(97), m, BAR * 0.9, 0.6, pan)
for bar in (73, 75):  # OooOoO: the capitals long and high, the small ones short and on A
    for st, big in [(0, 1), (4, 0), (6, 0), (8, 1), (12, 0), (14, 1)]:
        ev(at(bar, st), "oh", 64 if big else 57, S16 * (3.4 if big else 1.5), None, 0.8, "dry", toot=False, halo=0.1, vib=0.05, rel=0.3)


def choir_run(a, b, vowel, slow, gain):
    bar = a
    while bar < b:
        n = 1
        while bar + n < b and META["chords"][bar + n] == META["chords"][bar]: n += 1
        choir_block(bar, n, META["chords"][bar], vowel, slow, gain); bar += n


choir_run(15, 30, "oo", 2, 0.35); choir_run(43, 51, "ah", 2, 0.5); choir_run(63, 73, "ah", 2, 0.55)
choir_run(84, 88, "oh", 2, 0.4); choir_run(109, 116, "oo", 4, 0.4)
