# aesthetivox lines (12-09)

These scripts sing ElevenLabs takes of @jeffrey's voice onto a melody, one syllable to a note or a run of notes. The route is the aesthetivox: WORLD resynthesis, a held vowel per syllable, consonants kept at their own length, pitch replaced by the score, an octave halo.

They are snapshots. Each folder runs from its work folder under `out/pretty-girl-rock/`, which git ignores: the takes, the transcripts, the melody notes and the audio stay there. To run one, copy it back into that work folder first.

## nela/ — NELA Computer Club on the Pretty Girl Rock chorus

The work folder is `out/pretty-girl-rock/nela-tag/`. jeffrey's lines are sung to Keri Hilson's chorus melody, syllable for syllable:

| Chorus bars | Line |
|---|---|
| 1 and 5 | all lights turn on when plots open |
| 2 and 6 | bye week lee Tuesdays 'til ten |
| 3, 4, 7, 8 | donate nelaaaa computerrrr club |

- `tile-takes.py` cuts each take into syllables. Each piece runs from its first letter to the next word's first letter, so no sound between words is dropped. A gap between words is cut where Whisper hears the word change when that falls inside the gap; otherwise at its quietest frame.
- `nela-sing.py` sings one chorus line. It takes the avox5 singer with these changes:
  - a syllable that opens on c, k, p, t, s, f or h stays consonant up to its first vowel letter, but never more than 60 ms past where steady voicing starts;
  - an onset may take up to 60% of the note before it, and at least 80 ms;
  - a syllable that follows straight on slides 60 ms in from the note before;
  - a glide takes at most 30% of its note.
- `mix-chorus.py` puts the lines over chorus 1 of the study bed:
  - Keri's melody synth is notched out under every sung note;
  - unvoiced bursts are held to 3 dB over the sung vowels;
  - reverb, and the voice 4 dB over the bed;
  - writes `pgr-nela-chorus.mp3`.

How it stood on 12-09: Whisper heard every word, and the placed vocal measured 0.6 ¢ median over 86 notes.

A lyric rewrite of a cover is not covered by DistroKid's cover licence; releasing it would need the publishers' permission.

## avox6/ — Pretty Girl Rock on jeffrey's 11-06 takes

The work folder is `out/pretty-girl-rock/avox6/`. Read `avox6/NOTES.md` first.

The 11-06 takes had no letter timings. avox6 gets them from ElevenLabs speech-to-text (`stt.mjs`) and gives each syllable its notes from the topline (`assign.py`). This fixed avox5's placement, where chorus line 5 was up to 0.8 s late. Pitch is 0.6 ¢ median, and every vowel starts within 32 ms of its note.

Whisper, per bar of chorus 1, counting the words it hears:

| Bar | avox5 | avox6 |
|---|---|---|
| 1 | 7 of 8 | 3 of 8 |
| 6 | 7 of 8 | 5 of 8 |
| all others | about the same | about the same |

## Next

1. Put the nela singer's changes into `avox6-sing.py`: tiled gaps, voiceless onsets, legato and the consonant limiter. Then check with Whisper bar by bar.
2. Fold the fixes into `pop/bin/whistlegraph-sing.py`. It crashes on 44.1 kHz takes, keeps the wrong end of a capped onset, and loses short syllables at chorus speed.
3. The post-chorus chants are still unsung; they need their words from jeffrey. The verses are his to rap.
