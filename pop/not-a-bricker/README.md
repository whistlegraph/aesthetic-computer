# not a bricker

    pill for a licker
    not a bricker
    butter thicker
    quicker!

@jeffrey's lyric, 2026-11-21. The last line is the form: each section says the
same words in half the time of the one before. A line in two bars, a line a bar,
the whole chant in two bars, the whole chant in one. 68 bars, 2:00, 136 bpm,
A minor asking and A major answering. Aesthetic Dot Computer.

Status: first draft, 2026-11-21. No tune was elected from the neutral beds in
`out/composition-beds/`; the draft's tune was written straight to the words.

## Sine invention (2026-11-23)

A second setting in D minor, 40 bars of 3/4 at 96 BPM. The voice introduces
the five-note subject, a lower sine answers it, and the middle compresses
each line into a bar. The bass moves through A minor and F major before the
last “quicker” resolves to D major.

Run `pop/.venv/bin/python pop/not-a-bricker/bin/sine-invention.py --soft`
from the repository root for the softer Aesthetivox performance. Omit
`--soft` for the first performance. Both WAVs go to `out/sine-invention/`.

## where it lives

The track is an arrangement on the aesthetina engine, as the `hirad` cut is:

| file | what |
|---|---|
| `../aesthetina/lyrics.bricker.json` | the four lines, syllables marked |
| `../aesthetina/arrangements/bricker.json` | tempo, mix, the sung notes (`tune`), the scream placements (`shots`) |
| `../aesthetina/arrangements/bricker.mjs` | the band: form, chords, drums, guitars, piano, bells |
| `../aesthetina/voices/bricker.py` | the vocal score: which line, which mood, where |
| `bin/screams.mjs` | "QUICKER!" screamed whole (jeffrey-pvc, the frothyscreama chaos delivery) → `out/screams/` |

The lead is jeffrey-pvc: whole spoken takes in eight moods, stretched onto the
notes through WORLD; whisper.cpp reads each take back and only takes heard whole
are cast. The rising scream and the war cry are from the frothyscreama chaos
bank. The screams are laid in as they are.

## render

```
node pop/not-a-bricker/bin/screams.mjs                              # billable, kept
node pop/aesthetina/bin/phrases.mjs --only=jeffrey/pill-plain,…     # billable, kept
pop/.venv/bin/python pop/aesthetina/bin/recog.py takes
pop/.venv/bin/python pop/aesthetina/bin/voice.py --arr=bricker
node pop/aesthetina/bin/render.mjs --arr=bricker
node pop/aesthetina/bin/master.mjs --arr=bricker
pop/.venv/bin/python pop/aesthetina/bin/recog.py --arr=bricker
```

Output: `../aesthetina/out/aesthetina-bricker-master.{flac,mp3}`.
