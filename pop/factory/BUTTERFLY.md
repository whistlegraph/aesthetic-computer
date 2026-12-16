# From butterfly cosplayer pop! to factory cookie cutter personality

At [1:26.4 in Factory](out/factory-pop-v4.mp3#t=86.4) one person sings
“factory cookie cutter personality.” At 1:31.2 three people come in on
**we**. The sentence goes from October 2024 back to February 2021 in the
space between two words.

The [2024 pen](https://whistlegraph.org/post/7427774349865700639) draws one
figure. In [February 2021](https://whistlegraph.org/post/6925546179275099397)
three pens draw around one red dot. Both films can play the same score.
That's the premise of this cut.

## Listen across the records

[Four pairs at matched playback level](out/v4/compare.mp3) · Butterfly first,
Factory second. Each master gets one fixed adjustment to −14 LUFS, −4.3 and
−3.1 dB respectively. Times in this table belong to the comparison.

| Butterfly | Factory | What to listen for |
| --- | --- | --- |
| 0:00 | 0:10 | The first complete statement begins. Butterfly folds the singer into the piano. Factory leaves the group out front. |
| 0:20 | 0:30 | Fia asks for a restart. In Factory the lecturer promises a piece that can be performed “the same way every time.” A different voice immediately tests that promise. |
| 0:40 | 0:50 | The band tears apart underneath “I put on.” The press catches on “break” and lets go on “free.” Both leads keep singing. |
| 1:00 | 1:10 | Butterfly goes up a whole step and rebuilds its band in stages. Factory changes who is singing mid-sentence. |

[Five bars into four](out/v4/segue.mp3) is a separate 38.4-second edit.
Butterfly's last ten bars and one Factory reading each take 19.2 seconds.
At 0:09.6 the pen sounds and taps enter under “I really gotta learn that one.”
Five bars at 125 BPM and four at 100 end together at 0:19.2. Both recordings
keep their original speeds. The D in Butterfly's final chord and the D under
Factory's first line are close enough to share the downbeat. Their measured
peaks are 148.25 and 148.50 Hz in those two bars.

## Which Butterfly

The [submission record](../imab/release/distrokid/UPLOAD.md) identifies the
[released FLAC](https://assets.aesthetic.computer/pop/butterfly-cosplayer-pop.flac)
as v47, CD treatment, Whistlegraph Dot Org, submitted December 7, 2026.
The command was `IMAB_NAME=imab-words-0 node pop/imab/bin/hitbaker.mjs --reveal --words 0`.

| Revision | What changed |
| --- | --- |
| Sep 5 · `0d5438c646` `77092ad01b` `5cb4ba0d0d` | Scored the band, assigned durations and pitches to words, then checked sung pitches against their targets. |
| Dec 1 · `81779bb9aa` | Separated composition in JavaScript from the C mixer and the release edit. |
| Dec 3 · `8fb298ccb5` `5891545de7` | Chose individual performed words and preserved the closures between them. |
| Dec 4 · `04bb3765f4` `ab157ce176` | Cut the long arrangement into the four readings and the conversation heard in the radio version. |
| Dec 5–7 · `81fd7cadfb` `0adbb5c2f5` `648b35c41a` `bb703c5be4` | v31 added a general vocal lift. v47 dialed it back to zero, staged the last entrance and kept the local repairs. The submission used that print. |

### How six readings became four

[Hitbaker](../imab/bin/hitbaker.mjs#L133) schedules the poem at bars
8, 24, 32, 56, 76 and 84. The release puts the four bars written at the end
first. It plays **[100,104) → [0,32) → [72,98)**. The [C edit](../imab/c/hitbaker.c#L514)
keeps the incoming downbeats intact. The cut drops the passes at 32 and 56.
Counting from bar zero gives 62 bars, 119.04 seconds, plus 1.06 seconds of tail.

The session runs at 124 BPM. [Retuning C5 to 528 Hz](../imab/bin/hitbaker.mjs#L5237)
takes it to about 125.13. The [last timing pass](../imab/bin/hitbaker.mjs#L5263)
locks it to 125. A 126 BPM audio estimate misses this distinction.

| Release bars | Time | Action |
| --- | --- | --- |
| 0–11 | 0:00.00 | The piano and tutorial build a machine. |
| 12–19 | 0:23.04 | First reading. The last word, “room,” breaks into smaller and lower fragments. |
| 20–27 | 0:38.40 | Fia and Pruttivox talk over the breakbeat. |
| 28–35 | 0:53.76 | Second reading. Two harmony parts join. |
| 36–39 | 1:09.12 | Four bars on G hold the floor for “two more times.” |
| 40–47 | 1:16.80 | Five harmony parts. Under “I put on” at 1:28.32 the [mixer separates the singer from the effect](../imab/bin/hitbaker.mjs#L4855). |
| 48–55 | 1:32.16 | The [whole mix rises two semitones](../imab/bin/hitbaker.mjs#L5011). Hats, full kit and left guitar, right guitar, then bells and textures [return at beats 6, 8, 10 and 12](../imab/bin/hitbaker.mjs#L292). |
| 56–61 | 1:47.52 | The piano turns into a toy. The room and the voices outlast the band. |

All four readings use [C C F F C C C C](../imab/bin/hitbaker.mjs#L392) on
the page. Pitch rides color the transitions. The final lift makes the last
reading sound in D. The [harmony counts](../imab/bin/hitbaker.mjs#L4101)
are 0, 2, 5, 5. The increase in size between the last two passes comes from
placement. [Six archive performances and the lead](../imab/bin/hitbaker.mjs#L4261)
supply four vocal parts each. The engine distributes those 28 sources over
128 simulated choir positions. Each rear row arrives later, darker and softer.

[Word selection](../imab/bin/word_comp.py#L10) can switch films inside a line.
[One take](https://whistlegraph.org/post/7427025009693986079) supplies
“I'm” and “just,” [another](https://whistlegraph.org/post/7311159624588070175)
“flapping” and “put.” [Timing](../imab/bin/oldvox_timing.py#L75) can put the
vowel on a beat while its consonant starts early. [Weeplace](../imab/bin/weeplace.mjs)
then moves competing strikes away from the piano and thins crowded bars.
[`--words 0`](../imab/bin/hitbaker.mjs#L4915) disables the extra gain,
consonant boost and accompaniment dip applied across all passes. The
specific word edits and the isolated lead on “put” remain.

## The lost syllable

[Hear it at five-second intervals](out/v4/pickup.mp3).

| Time | Signal |
| --- | --- |
| 0:00 | February 4 original |
| 0:05 | Old count-in, ending in “fac” |
| 0:10 | Old `chant-full.wav`, starting at “tory” |
| 0:15 | v3's processed `f-whole-poem.wav` |
| 0:20 | v4's restored group entrance |

The [v3 chart](vox3/.chart.json) named its first event `fac`. Matching
the actual slice back to the original puts its start at sample **152,544**
at 48 kHz, or **3.178 s** (correlation 0.999993). The count-in extends to
3.191 s. The 34-event audit checked the inside of the slice. It couldn't
see a syllable left on the count-in.

[Factory v4](bin/factory_voices.py) cuts the count at 2.700 s and takes
the chant from 2.730 s. The vowel at 2.860 s lands on beat one with 120 ms
for the consonant. The other three performances have their own source
times. Each runs continuously between its marks, keeping the particular
breath before “spinning.” The high take gets three bars for the title.

## What the drawing plays

The July 24 [archive index](../../system/public/whistlegraph.org/posts.json)
links 75 posts to [Butterfly](https://whistlegraph.org/imab) and 21 to
[Factory](https://whistlegraph.org/fact). They include lessons, variations
and partial performances. “Personality” is already audible in
[July 2021](https://whistlegraph.org/post/6983855980622662917). Both versions
of the lyric circulated early.

Eight posts sound in this draft. Times below belong to the [two-minute mix](out/factory-pop-v4.mp3).

| Source film | Use |
| --- | --- |
| [Feb 4, 2021](https://whistlegraph.org/post/6925546179275099397) | Count at 0:07.2, group at 0:09.6, three moving pens, group return at 1:31.2. |
| [Feb 5, 2021](https://whistlegraph.org/post/6925870424140057862) | Second group performance, credited in the post with @cksuperstore and @poempainter. Takes the lead at 1:07.2. |
| [Oct 15, 2021](https://whistlegraph.org/post/7019362782122380550) | The explanation of a score, from 18.19–25.67 in the film, at 0:29.1. |
| [Nov 15, 2021](https://whistlegraph.org/post/7030651123325308165) | Quiet whistles just after “bird,” filtered out of the hiss, at 1:58.3. |
| [Feb 28, 2022](https://whistlegraph.org/post/7069640281490033962) | Piano and drums accompanied an earlier band version. Its sung “tweet tweet” returns at 1:56.3. |
| [Mar 25, 2022](https://whistlegraph.org/post/7079083421674343722) | The red-marker lesson gives the opening line, the press click and the repeated “a bird” at 1:46.2. |
| [Oct 20, 2024](https://whistlegraph.org/post/7427774349865700639) | Solo fountain pen at 0:38.4 and 1:26.4. |
| [May 9, 2026](https://whistlegraph.org/post/7637680702124805407) | Falsetto at 0:57.6 and upper doubles on the last pass. |

[Hear the three pens alone](out/v4/pens.mp3) over one eight-bar cycle.
[28 hand readings](bin/factory_drawing.py) locate the three tips relative
to the red dot. Horizontal distance places each instrument in stereo.
Height picks a chord tone, and travel between readings accents the note.
The first ten partials of the group's “I” give the three stops their sound.
On the last pass the blue, green and violet lines come in at beats 8, 10
and 12. The band leaves “I hear” exposed at 1:40.8. The three pens finish
their birds at different times.

The score keeps Factory's 100 BPM, D3 at 148.73 Hz and 25-event grid.
[Three pens](out/v4/beds/02-Three-pens.mp3) won the [three-bed audition](out/v4/beds/composition-beds-audition.mp3).
Its bass changes under the held D, opening space for the plural to become
a solo. Every reading keeps **Dm7 · B♭maj7 · F/A · C9 · Gm9 · C6/9 · Dm9 · B♭maj7**.

### Checks

Left/right correlation over each complete eight-bar reading gives one
measure of stereo spread. Lower values mean the channels differ more.
Butterfly's last reading opens widest. Factory's third does, leaving a
single centered voice to begin the fourth.

| Record | 1 | 2 | 3 | 4 |
| --- | ---: | ---: | ---: | ---: |
| Butterfly FLAC | .837 | .663 | .669 | .481 |
| Factory WAV | .933 | .942 | .723 | .753 |

| Print | Seconds | LUFS-I | LRA | dBTP | Mono loss | Phone loss |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Butterfly v47 FLAC | 120.1 | −9.7 | 6.9 | −2.1 | 0.8 | 4.7 |
| Factory v3 rebuild | 159.6 | −14.1 | 7.2 | 0.0 | 0.1 | 5.6 |
| Factory v4 WAV | 120.0 | −10.9 | 6.9 | −2.2 | 0.7 | 3.3 |

[Master audit](../bin/master-audit.mjs) measures the last two columns in dB
over the loudest eight seconds, with the phone test folded to mono and
filtered to 180 Hz–8 kHz. Decoded v4 MP3 and AAC peak at −2.1 and −1.5 dBTP.
[Analysis](out/v4/analysis.json) · [Levels](out/v4/checks/levels.tsv) ·
[Rebuild](README.md#render-v4)
