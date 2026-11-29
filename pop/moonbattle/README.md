# moonbattle

Battle themes for Artur's island-crisis that turn with the moon. Five themes,
each with its own tune, key, metre, lead and drums, so no two fights sound
alike. Four belong to a phase of the moon; the fifth, the eclipse, is for the
rare fight.

```bash
node pop/moonbattle/bin/moonbattle.mjs         # all five → out/
node pop/moonbattle/bin/moonbattle.mjs full    # one theme
MOONBATTLE_BUSES=1 node pop/moonbattle/bin/moonbattle.mjs   # print each bus level
```

| Theme | Moon | Key | Metre | BPM | Lead | Under it |
|---|---|---|---|---|---|---|
| new | 0 | E Phrygian | 4/4 | 100 | bronze handbells, far apart | a slow wobble bass, rim and toms |
| waxing | .25 | A Dorian | 4/4 | 150 | a rock riff on a buzzing plucked string | rave stabs off the beat, a pushing kick |
| full | .5 | F Aeolian | 4/4, half time | 138 | a slow wide supersaw with glass over it | long bass notes, one snare a bar |
| waning | .75 | C Dorian | 5/4 | 126 | glass bells, falling | a pumping bass, a falling arpeggio |
| eclipse | — | D double harmonic | 7/8 | 168 | supersaw, a church bell on the tonic | 2+2+3 |

Each theme is 32 bars, A A B A, 40 to 77 seconds, at −15 LUFS so the game's
sounds sit on top.

The first batch (2026-11-28) played one tune four ways. Artur heard three of
them as one track at three speeds and pointed at the battle themes of Shin
Megami Tensei III: Nocturne, where every kind of fight has its own riff and
band. The second batch followed that. He liked three and heard a circus in the
full moon, which was a gallop in 12/8 with a triplet arpeggio. The third batch
rewrites the full moon and puts air under every theme: surf, a breathing drone
on the tonic and a longer hall. In new, full and waning the first eight bars
have no kick or snare.

## Looping

Every file loops without a seam. Whatever rings past the last bar (echo, hall,
bells) is folded back onto the first, and the master is a fixed gain into a
soft clip, which has no memory. Loop the WAV or the Ogg from sample 0 to the
end. MP3 adds silence at both ends: decode it and loop by `loopSamples`.

`out/moonbattle.json` lists, per theme, `moon` (0 new, .5 full), `bpm`,
`meter`, `loopSamples`, `loopSeconds`, the measured loudness, and every note of
the tune with its bar and step, for anything the game wants to move in time.

A game picks the theme whose `moon` is nearest the world's phase. The themes
differ in key and metre, so change between fights, not inside one.

## Made from

The supersaw, sinepower and wobble voices (`dance/synths/`), the zitar and
hoover (`hippyhayzard/synths/`), the modelled bell
(`lib/bell.mjs`, struck once per kind and played by speed), Euclidean rhythms
(`lib/necklace.mjs`) and the first-species solver (`lib/counterpoint.mjs`), which
is there for a second voice above a tune (no theme asks for one now). Drums are synthesized in the script. No
samples.
