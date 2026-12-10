# Pretty Girl Rock — avox6 (2026-12-09)

avox5 again, with one change at the root: each sung piece is now one syllable, cut where the take's own letters say. avox5 cut pieces by sound alone. Its pieces did not line up with syllables, and it dropped three syllables completely.

Bed, notch, mix, the two clocks and the verse gaps are the same as in avox5 (see `../avox5/NOTES.md`). The verses (11.2–58.8 s and 107.1–130.1 s) and the post-choruses are left empty.

## Files

- `pgr-avox6-mix.mp3`: the full song on the topline clock. **Listen to this one first.**
- `pgr-avox6-chorus.mp3`: chorus 1, 53.3–85.8 s. A/B it against `../avox5/pgr-avox5-chorus.mp3`.
- `pgr-avox6-vocal.wav`: the dry stem with its octave halo.
- `*-grid.*`: the same files on the grid clock.
- `stt/`, `syl/`: the transcripts and the syllables of all 20 takes. These hold the words, so keep them local (the folder is gitignored).
- `takes/`, `plans/`: the take and the plan for each line, one entry for each syllable.
- `assignments.json`: which notes each syllable sings, and why.
- `check.json`, `onsets.json`, `compare5.json`: the pitch check, the onset check, and the comparison with avox5.
- Scripts, in order: `stt.mjs`, `syllables.py`, `assign.py`, `avox6-sing.py LINE`, `assemble.py [--clock grid]`, `onsets.py [--fix]`, `compare5.py`. `acoustics.py` holds the analysis that the scripts share.

## Syllables

- ElevenLabs scribe_v1 transcribed the 20 old takes (5 lines × 4 variants, 50.6 s of audio), with a time for each character. No TTS was used.
- In each line, all 4 variants have the same words. No take was dropped. Every word has logprob ≥ −0.09.
- A syllable is one vowel group, with the consonants before it as its onset. A silent final e is skipped, and so is the l in -lk and -lm. A y after a vowel belongs to that vowel.
- The sound decides where each edge between syllables falls. A gap of voiceless sound between two syllables goes to the coda before it if the next syllable starts with a vowel, and to the onset after it if the syllable before ends with a vowel. When both sides have consonants, the coda keeps at most 60 ms of the gap.
- In the singer, the onset consonant (voiceless, then voiced) is placed before the note. The vowel starts on the note and is the only part that stretches. A nasal or l at the end of a syllable keeps its length.
- A whispered vowel is still sung, where its letters fall and the sound is not hiss.

## Notes per syllable

Every line has more notes than syllables (CH1 12/8, CH2 10/8, HOOK 11/8, CH5 11/8, CH6 9/8), so there is no split. An extra note is a melisma on the syllable before it. The cost sums three parts:

- where the syllable falls in the spoken line;
- how evenly the vowels stretch;
- what the melisma costs: a step or a third is cheap, a repeated pitch or a leap is not.

Two kinds of evidence count against a syllable edge in the wrong place:

- Keri's topline is silent where a voiceless consonant falls. A gap of 70 ms or more makes a note the start of a syllable.
- The letters give the expected edges: voiceless onsets, voiceless codas, a flapped t, a held -n't.

The cost is scored over all 4 variants together. CH2 wins clearly (6.76 against 9.03 for the next reading). CH1 and HOOK are close; see below.

| Line | Take | Assignment (syllable → notes) |
|---|---|---|
| CH1 | v0 | 0→0, 1→1-3, 2→4-5, 3→6-7, 4→8, 5→9, 6→10, 7→11 |
| CH2 | v0 | 0→0-1, 1→2, 2→3, 3→4, 4→5, 5→6-7, 6→8, 7→9 |
| HOOK | v0 | 0→0, 1→1, 2→2, 3→3-4, 4→5-6, 5→7, 6→8, 7→9-10 |
| CH5 | v2 | 0→0, 1→1-2, 2→3, 3→4-5, 4→6, 5→7, 6→8, 7→9-10 |
| CH6 | v0 | one note each, 7→7-8 |

Every melisma is a step (±1–2 semitones) or a third (±3–4), with no topline gap inside it.

The least certain readings:

- **CH1.** The cost ties (4.02 against 4.01). The tie goes to the reading where the 0.12 s G4 (note 7) is a passing note at the end of syllable 3. That reading sings syllables 4–7 on A4 F#4 A4 F#4, as CH5 does in the same place.
- **HOOK.** It wins by only 0.12 (5.01 against 5.13). The runner-up sings syllables 0–4 on G4-A4 | A4 | E4-F#4 | E4 | F#4.

A Keri vocal stem would settle both readings. The 11-06 stems are gone.

The take chosen for each line is the one that whispered the fewest seconds of sung vowel.

## Checks (outside-in)

- **Pitch:** 332 gestures. The median is 0.6 ¢ and the worst is 19.4 ¢ (20.6 ¢ on the grid clock). No gesture is over 25 ¢.
- **Onset:** the vowel starts at the first voiced frame after the dip where the voice band (250–3000 Hz) comes within 6 dB of the loudest point in the next 150 ms. The singer cuts onset from vowel with the same rule.
  - Within 40 ms: 40 of 40 syllables per line (median 2–13.5 ms, worst 32 ms), and 256 of 256 in the stem on both clocks (median 4 ms, worst 31 ms).
  - The first pass missed 5 syllables by 47–72 ms (CH1 6, CH2 3, CH6 1, HOOK 0, HOOK 2). One corrective pass moved their onset/vowel edge by the amount the check heard (`work/onset-fix.json`).
- The bed under the singing is −30.8 dB after the notch. The voice is 4.0 dB over the bed. The mix measures −21.8 LUFS and peaks at −1 dBFS.

## Against avox5

See `compare5.json`. It follows each syllable through avox5's piece map.

- avox5 never sang CH1 7, CH5 2 or CH6 7.
- avox5 put CH5 4–7 0.3–0.8 s late, and CH5 1 and 3 one note late.
- It put CH1 1, CH1 5, CH2 6, CH2 7, CH6 1, CH6 5 and CH6 6 on a different note.
- HOOK was mostly right already; only HOOK 1 (−168 ms) and HOOK 3 (−54 ms) moved.
