# gundrum

A four-voice fugue in D minor at 120 BPM, 1:15, in which every sound is a gun
cut short and played as a drum.

## Kit

| Voice | Sample | Played |
|---|---|---|
| soprano | `pistol-9mm-dry-fire-01` (Walther PPQ, dry fire) | D4–Bb5, −7…+13 st, left |
| alto | `pistol-9mm-shot-01` (Walther PPQ, 3 shots) | G3–D5, −12…+7 st, right |
| tenor | `ak47-shot-01` (4 shots) | A2–D4, −12…+5 st, half left |
| bass | `shotgun-pump-shot-01` (Benelli Nova, 2 shots) | C2–Bb3, −16…+6 st, centre |
| pulse | `pistol-heavy-shot-03` (1911 .45), low-passed at 900 Hz | every beat, D (A under the pedals), centre |
| offbeat | `rifle-dry-fire-01` | the off eighths |
| backbeat | `smg-9mm-shot-01` | two and four, from bar 7 |
| ornaments | magazines, slide and pump racks, bolt locks, casings, one SMG burst, a .30-06 tail on the last chord | phrase ends |

Each sample is cut 2 ms before the first sample over 12 % of its peak, resampled
for pitch (pitch and length move together), held 45–300 ms and faded, after
`gun` in [`../wattajetta/bin/last-minute.py`](../wattajetta/bin/last-minute.py).
The multi-shot WAVs are cut into takes that play in rotation.

## Form

The subject is two bars: a tresillo leaping tonic to dominant, a run of
sixteenths, eighths back down.

```
x..x..x.x.x.x.xx xxxxx.x.x.x.x...
D  A  F E G F ED EFGABb A G E F
```

| Bars | What happens |
|---|---|
| 1–2 | Pulse; magazines in, slide racked |
| 3–10 | Exposition: alto subject (D4), soprano tonal answer (A4) over the alto's countersubject, tenor subject (D3), bass answer (A2) |
| 11–14 | Episode: the head in sequence, down a step a bar, soprano answering alto at the half bar, over a bass falling in fifths D G C F Bb E A D |
| 15–16 | Subject in F in the alto, countersubject now below it in the tenor |
| 17–18 | Subject inverted in the bass, countersubject inverted in the soprano |
| 19–22 | Mensuration canon 4 : 2 : 1 — bass in augmentation, alto as written (subject, then answer), soprano in diminution four times; tenor adds the inversion from bar 21 |
| 23–26 | Break, no pulse: alto plays the subject in retrograde alone, then against the tenor playing it forwards; roll, pump rack and burst into 27 |
| 27–30 | Stretto at three beats, at the fifth: bass and tenor, then alto and soprano |
| 31–34 | Stretto in two pairs, each answered in inversion at the octave after four beats |
| 35–37 | All four on the subject's first bar in octaves, the run, a dominant, a last chord with a major third |

## Where the rules come from

- [`papers/composition-platter/bach/digest/05-fugue.md`](../../papers/composition-platter/bach/digest/05-fugue.md)
  and [`06-contrivance.md`](../../papers/composition-platter/bach/digest/06-contrivance.md)
  define the terms and end in `tools` blocks that were not yet built.
  `tonalAnswer`, `transform`, `strettoDistances` and `invertibleAt` in
  `bin/gundrum.mjs` are those tools, for this one subject.
- [`pop/lib/counterpoint.mjs`](../lib/counterpoint.mjs) supplies the consonance
  test for every check, and writes the countersubject's pitches:
  `generateFirstSpecies` over the answer's eight beats, verified by
  `checkFirstSpecies`.
- [`pop/lib/necklace.mjs`](../lib/necklace.mjs), after
  [rhythm-platter digest 06](../../papers/rhythm-platter/digest/06-complements-canons.md):
  the countersubject's rhythm is the complement of the subject's, thinned so no
  two sixteenths touch. `interlocks` confirms the two never strike together.
- Digest 02 (the bass leaps down a fifth or up a fourth) sets the episode's
  bass; digest 03 (139 of 177 minor chorales end major) sets the last chord.
- The tonal-answer rule and the choice of inversion axis are standard practice;
  the digest states only that tonic and dominant swap.

Checks run on the pitch each line sounds on the quarter-note beats. The stretto
search found one clean rectus delay (three beats, at the fifth) and one clean
mirrored one (four beats, at the octave); the piece uses those. Voices that are
not partners in a stretto pair are not all consonant with each other, and the
run prints every pair's score.

## Run

```bash
node pop/gundrum/bin/gundrum.mjs
```

Writes to `out/` (gitignored): `gundrum.wav` (24-bit, 48 kHz, stereo),
`gundrum.mp3` (320 k), `gundrum-timeline.png`, and `gundrum.json` (every event,
the checks, per-voice levels, attack timing, loudness). Needs `ffmpeg`, and
`pop/.venv` for the timeline. `GUNDRUM_DRIVE=1.4` sets the level into the
limiter (default 1.9).

Nothing is played. The run measures instead: the WAV is −12.9 LUFS integrated
at −1.1 dBTP (the mp3 is cut 0.5 dB lower to stay under −1 dBTP), and all 431
detected attacks are within 2 ms of the grid.

## gundrum and bass

A second, separate piece on the same subject: a drum-and-bass suite at 172 BPM
in five movements, 2:18. The drums are guns; the bass is a synthesized sub (a
sine with a little second and third harmonic and a quiet reese an octave up)
that carries a contrapuntal line of its own.

```bash
node pop/gundrum/bin/gundrum-and-bass.mjs
```

Writes `out/gundrum-and-bass.wav`, `.mp3`, `.json` and `-timeline.png`.
`gundrum.mjs` and its outputs are untouched; the subject, answer and
countersubject are restated in the new script.

| Movement | Bars | Device | Cross-rhythm |
|---|---|---|---|
| I · Invention | 18 of 4/4 | Two parts, pistol and sub: imitation at the octave, countersubject above then below, inversion, two sequences, stretto at three beats | The subject's 3+3+2 head against the two-step; hats on E(5,16) and E(7,16) |
| II · Courante | 8 of 6/4 | A first-species pair in voice exchange after four bars, running eighths above | 3 against 2 in every bar; the drums regroup 6/4 as 3/2 in bars 4 and 8 |
| III · Canon per prolationem | 16 of 4/4 | The subject's seventeen pitches as an even row at 1, 3, 4 and 5 notes to the bar | 3 against 4 against 5 |
| IV · Passacaglia | 30 of 4/4 | A five-bar ground D C Bb G A, six variations: theme, half notes, tresillo and its holes, divisions, the ground in the tenor, all together | A click every third sixteenth over the five-bar ground; it comes round every 240 steps |
| V · Stretto | 20 of 4/4 | Stretto over the subject augmented in the sub, again with inversion, the head in close imitation, then subject, answer and crab; major close | Augmentation 2 : 1; hats on E(11,16), ghosts on E(7,16) |

The kit changes: the soprano is a `.30-06` rifle (`sniper-shot-01`) pitched
up, so it has a body; the dry fires become the hats; the snare is the 12 gauge
high-passed, with the 9 mm SMG for ghost notes and rolls. Pitched voices range
over two to three octaves, kick and snare are retuned hit by hit, ghost notes
take their pitch from the subject, and rolls sweep in pitch and loudness. Each
bus is set to a level measured where it plays, so no voice sits under the rest.

Added from the repo: `bjorklund`, `metricWeights` and `syncopationLhl` from
`pop/lib/necklace.mjs` (rhythm-platter digests 02 and 04) place and weight the
hats and ghosts and score the kick patterns; `generateFirstSpecies` writes the
courante's pair and both counters over the passacaglia ground. The forms
themselves (invention, courante with hemiola, prolation canon, passacaglia on a
falling ground, divisions) are standard practice; the Bach digests name only
canon, augmentation, inversion, stretto and invertible counterpoint.

Measured: the WAV is -9.4 LUFS integrated at -1.1 dBTP; the mp3 is cut 1 dB
lower to stay under -1 dBTP. The limiter averages 0.6 dB of reduction and never
exceeds 3.6 dB.

## gundrum and bass 2

The same score with four layers added, rendered beside version 1 for A/B.

```bash
node pop/gundrum/bin/gundrum-and-bass-2.mjs
```

Writes `out/gundrum-and-bass-2.wav`, `.mp3`, `.json` and `-timeline.png`.
`gundrum-and-bass.mjs` is untouched; version 2 is a copy, because its mix and
master differ throughout, not just in added parts. The render takes about
four minutes.

- **High sines.** One pure sine per line, notes that touch glide 25 ms into
  each other, a little vibrato after 0.25 s. Each line is moved by octaves to
  sit near A5, three to four octaves over the sub (A4–Bb6 overall). It follows
  the countersubject in I, plays the courante's counter in half bars in II,
  adds the row at two notes to the bar in III (bars 9–16), carries the far
  counter in passacaglia variations 5 and 6, and doubles the subject and
  countersubject over V's last drop. Soft sine triads (A4–D6) hold over the
  ground from variation 3, the dominant made major, climb through V's build
  and hold D major at the end.
- **Microtiming**, after rhythm-platter digest 07: the score stays the grid; a
  separate table moves each hit inside its beat bin. Kick, snare, the ghost
  doubled on the snare, sub, bells and booms are not moved. Ghosts sit 7 ±2.5 ms
  late, hats 3 ±1.5 ms, the pitched guns ±2.5 ms. In I (56 %) and V (55 %) the
  off-sixteenths swing: +10.5 and +8.7 ms on hats and ghosts, half that on the
  guns' lines. Velocity swells over each four-bar phrase (two bars in the
  courante) and wanders slowly per voice, within ±1.9 dB. A take is picked at
  random, never the same one twice running.
- **FEM bells** from `pop/bell`, cached in `out/.bell-cache/`: a bronze church
  bell at D2 (A1 on V's dominant build) as the gong on every movement downbeat
  and every drop; bronze handbells doubling the subject's head at cadences and
  drops, folded into D4–D5; glass F#4, A4 and D5 on the last chord.
- **Space.** Each gun bus has an azimuth and a distance. Distance lowers the
  direct sound (−3.3 dB per tripling), cuts its top, brings six early
  reflections closer behind it and shortens the pre-delay into the room. The
  .30-06 is far left (4.5 m), the pistol close right, the AK half left; the
  three dry fires stand right, left and half right; kick and sub stay mono
  and dry. Six explosions (grenade-explosion-01 and -02, the distant-shot-01
  tail, a 90→30 Hz sub drop) land 8–20 m off or cross the field over 2.6–3 s,
  into a 5.5 s hall, and duck about 11 dB under each kick.

Bells, sines, booms and the hall join after the drive, so nothing but the guns
and the sub reaches the soft knee. Drive is 1.8 (`GUNDRUM_DRIVE`) and the make-
up gain is trimmed toward −10 LUFS (`GUNDRUM_LUFS`). Measured: −10.1 LUFS
integrated at −1.4 dBTP; 6.5 % of samples in the knee against version 1's 14.1 %.
The limiter works harder than in version 1 (1.1 dB mean, 7.4 dB maximum).

## gunrunmicro

A separate piece, 2:56, that shares only the render engine with the suites
above: no fugue, no drum and bass, and no sample they use. A club track at
124 BPM in 12/8: a gun kit and a bag of chips on a bell-pattern groove (after
the Afro-Cuban 12/8 family) with a kick on every beat, under sweet chords.

```bash
node pop/wattajetta/bin/fetch-guns.mjs && node pop/gundrum/bin/fetch-snacks.mjs   # once per machine
node pop/gundrum/bin/robot-cries.mjs       # once per machine: ElevenLabs, needs the vault key
node pop/gundrum/bin/gunrunmicro.mjs
```

Writes `out/gunrunmicro.wav`, `.mp3` and `.json` (and `-timeline.png` when
`pop/.venv` has matplotlib). The render takes about four minutes.

| Part | Sound | Plays |
|---|---|---|
| bell | two brass singing bowls from `pop/bell`, E3 and A3, and a deep bowl on each chord's root | seven strokes in twelve steps (2 2 1 2 2 2 1), never changing |
| low drum | `sniper-50cal-shot-01` (Barrett) over a synthesized thump, 135 → 46 Hz | the beat, mostly: written by hand (see the verse below) |
| slap | `m4-shot-01`, high-passed | two and four, and what the verse adds |
| crunch | thirteen things bitten in turn (chips, apple, carrot, celery, popcorn, a bone), each through the next of sixteen chains of twelve treatments: a closing mouth, stutter, bit-crush, a comb tuned to a note, swell, reverse, shuffled grains, pitch dive and rise, ring modulation, an octave down, smear, gate; one in four echoes twice across the beat | with every slap, on two and four alone in the intro, and in pairs at phrase ends |
| robot cries | ElevenLabs (`bin/robot-cries.mjs`): twelve generated cries and four crunches said back by a voice, retuned hit by hit; and a local cry, a stepped pulse voice the crunch's loudness drives through a changing vowel | every recorded crunch: half are 60 ms of bite and an ElevenLabs cry, half go through the local cry and one more treatment |
| bite | synthesized, no recording: 40–80 cracks through three vowel resonances as the jaw closes, with a comb tuned to a pentatonic note | every third crunch |
| shaker | pistol slide drop, Desert Eagle slide release, magazine detach | the step before each beat, loud; the beat, light |
| middle drum | `pistol-heavy-shot-02` (Desert Eagle) | open tones on the chord's root, third and low fifth: a different line every bar |
| touches, rolls | `pistol-9mm-shot-02` (Glock) | the steps between, written by hand |
| lead drum | `smg-micro-burst-01` (PPSh): pitched up it lets more of the burst through, so high notes flutter | answers the call, talks across the beat, runs scales |
| bass | synthesized sub, ducked under the kick | mostly the step before each beat, a line a bar by hand: root, fifth, octave, third, and the next chord's root a step early |
| keys | electric piano, synthesized: a sine pushed by a sine at its own pitch, hard at the attack and relaxing, a tine partial, two detuned copies swaying left and right, chorus | a line a bar by hand; a stroke on the last step plays the next chord |
| chords, chime, drone | sines; aluminium handbell from `pop/bell` | the four-note chord each bar, pumping with the kick; the chime's notes a line a bar by hand |
| call | high sine | E G A G · D G B G over C and G; the lead drum answers over Am and F |
| drinks | cans, a cork, pours, ice, gulps, slurps | a can cracked on each drop, a pour under each build, the cork on the downbeat, ice and a gulp in each bar of the breaks, a straw at the end |

| Section | From | Bars | Chords | What happens |
|---|---|---|---|---|
| i · intro | 0:00 | 8 | C G Am F | Kick, bell, shaker and chip bites; then middle drum, slap, bass, soft keys |
| ii · groove | 0:15 | 16 | C G Am F | The full groove; call and answer from the second time; the lead drum talking from the third |
| iii · break | 0:46 | 8 | F Em Dm C | Drums and bass line out; a line in the sine; a pour, a slap roll and a rush back in |
| iv · lift | 1:01 | 16 | F G C C · F G Am G | The drop; a long rising line; the keys on every beat and off-beat |
| v · turn | 1:32 | 16 | Am Dm G C · F Dm G G | Off-beat stabs on the keys; the lead drum every other bar |
| vi · hush | 2:03 | 4 | F Em Dm C | The floor out once more |
| vii · gunrun | 2:11 | 16 | C G Am F | Everything; the last bar turns to G with every drum and a chip on the bell's rhythm; a last C chord, fizz and a straw |

The drums are written by hand, a bar at a time, as verse (`VERSE` in the
script). The bell is the metre and never changes. A bar is a line of twelve
syllables in four feet of three, four lines make a stanza, and a stanza is one
time round the chords. No line is repeated as a loop: each of the 71 drum bars
is its own row of four box strings (low, slap, middle, touch). The low drum is
the giant, who walks; the slap is the robot, who eats; the middle drum is the
child, who sings; the touches are the mice. Each stanza tells one tale:

| Section | Stanza | Tale | What the drums study |
|---|---|---|---|
| intro | 1 | the giant walks alone, and the mice come out | the metre stated; pickups appear one at a time |
| | 2 | the robot and the child join the walk | a phrase that grows by a word each line, then a silence |
| groove | 1 | dactyls: everyone lands on the giant's foot | strokes on the beat |
| | 2 | anapests: everyone runs up behind him | strokes leading into the beat |
| | 3 | the child counts in twos while the giant counts in threes | hemiola, three against two; the kick joins it |
| | 4 | three wishes in a bar of four | three against four; the kick takes it for one bar |
| lift | 1 | the child learns the bell's song | the timeline on the middle drum: half, half, whole |
| | 2 | three notes late for school, a step later every day | one figure displaced a step per line |
| | 3 | the child asks, the mice answer | a rhythm stated by one drum and echoed by another |
| | 4 | a house built a stroke at a time | additive: each line keeps the last and adds to it |
| turn | 1 | the giant falls asleep, a different step each line | caesura: a different beat of the kick left out |
| | 2 | sentences that will not stop at the end of the line | enjambment: figures that cross the barline |
| | 3 | the giant dances | the kick syncopated |
| | 4 | mirrors: the child's lines read the same backwards | palindromes on the middle drum and the touches |
| gunrun | 1 | each of them takes a line | each drum leads one bar |
| | 2 | three against four, a step round the circle each line | the cross-rhythm rotated |
| | 3 | the bell shared out | the timeline split between drums, then on the kick alone |
| | 4 | the walk home | three lines, and the close |

The tones are written the same way (`TONES`): a line a bar for the keys, the
bass and the chime, 71 bars of each, following the same tales. Where the child
counts in twos, the keys and the bass count in twos with it; the three wishes
are three chords; the chime learns the bell's song with the child, arrives a
step later each day with the late notes, runs over the barline with the
sentences that will not stop, and reads the same backwards in the mirrors,
where the keys and the bass do too. In the last section each tone takes a line
as each drum does. The bell, the bowls, the sustained chords and the sung lines
are as they were.

In the groove, every even line but the last ends with the slap's pickup on the last step:
the rhyme.

A cathedral stands behind the room: 65 ms of pre-delay, four sparse early
reflections and an 8.5 s tail, dark from 2.2 kHz. The robot cries, bites, bowls,
chime, call, keys and drinks are sent to it (never the low drum or the bass):
fully in the breaks and on the last chord, most of it in the intro, a third in
the grooves, where the tail ducks under each kick.

Measured: -11 LUFS integrated at -1.5 dBTP (the mp3 is cut 1 dB
lower). Every recording but the low drum is 6 to 11 dB down from the first
mix (guns, bites, cries, drinks) and the knee is driven at 1.15 (was 1.6).
The loudness loop adds 1.1 dB to reach −11 (`GUNDRUM_LUFS`) and the limiter
takes off 0.27 dB on average (was 0.75), more than 3 dB for 0.5% of the track.

The grand also plays two lines, after the two-part inventions (`invent` in
the script; @jeffrey 2026-11-28: "more bachian counterpoint in its piano
playing, its a little chorded rn"). A bar of a line runs (a chord tone on each
beat and two notes between that lead to the next), goes in twos against the
beat's threes, walks a note a beat, or rests; its beats draw the subject (up
the chord and a step back), the subject upside down, or a zigzag. One hand
states the subject alone, the other answers a bar later while the first goes
on in twos, and both run in contrary motion into the cadence; where the hands
would move in parallel fifths or octaves the left takes the chord tone below.
Under the lines a chord is a shell (root, third, top). The lines are played
with dynamics: each four bars swell, the running hand is forward, a line is
louder as it climbs, and the sections are terraced. The left hand lies from
C2 to D4 and doubles its beats an octave lower in the fuller stanzas, and at
stanza ends and through the last section the chord's root (D1 to C2) and its
octave are struck by turns twelve times a second, swelling through the bar.
`GUNDRUM_INVENT=0` renders the chords alone.

The chords are on the AC grand (the Salamander Grand Piano anchors in
`fedac/native/samples/piano`, CC0), 1.5 dB up, and in the last bar of every
four the next chord rolls upward from the middle of the bar (120 rolled
notes). `GUNDRUM_KEYS=epiano` plays the synthesized electric piano instead.
The drums leave room: the slap, the middle drum and the touches stop halfway
through every fourth bar, the low drum's pickups and the soft touches take
alternate bars, and a soft slap brings no bite. The last middle-drum note of a
bar falls in pitch and every other soft slap rises (72 slides); the slap is a
fourth higher, with a bubble pop on the chord's third under each full one.

Chips and drinks are CC0 from Freesound; authors are in
[`assets/snacks/SOURCES.json`](assets/snacks/SOURCES.json). The script still
carries the engine's unused layers (rock kit, animals, mid synth, shotgun),
which stay silent.

### The release (2026-12-07)

@jeffrey 2026-12-07, on the print above: "lets work on the final master",
"maybe we can do a nicer pop mix / arrangement of that", "not this fully loud
thing the whole time", "more evolving musicality / melody maybe a few more
section", "and better introduction of instruments / samples etc", and "we
need aesthetic dot computer audio stamps in there too". On the first candidate:
"i dislike the aetshetioc dot computer stamp in gundrum micro it should come
later and be more like in the mix deeploy".

```bash
GUNDRUM_RELEASE=1 GUNDRUM_STEMS=1 node pop/gundrum/bin/gunrunmicro.mjs   # out/gunrunmicro-release.* and out/stems-gunrunmicro-release/
node pop/bin/spatial-master.mjs --stems=pop/gundrum/out/stems-gunrunmicro-release --out=pop/gundrum/out/gunrunmicro-release-v3 --place=pop/gundrum/gunrunmicro-release-spatial.json --bar=1.9355 --lufs=-11.5 --ceiling=-2 --polish="equalizer=f=3000:t=q:w=0.9:g=2,highshelf=f=7500:g=3"
python3 pop/gundrum/bin/gunrunmicro-release.py out/gunrunmicro-release-v3.flac   # the packet, in ~/Documents/Shelf/gunrunmicro-DISTROKID/
```

Without `GUNDRUM_RELEASE=1` the script plays the 11-28 print as it was. The
release has eleven sections where that had seven, and the characters come on
one at a time, each heard on its own before the next arrives. This is v3
(2026-12-09); what changed from v2 is under the table.

| Section | From | Bars | Chords | What enters or leaves | Melody |
|---|---|---|---|---|---|
| i · bell | 0:00 | 2 | C G | the bell alone; the deep bowl in the second bar | none: the timeline |
| ii · walk | 0:04 | 8 | C G Am F ×2 | the giant (low drum) 1, his shaker 2, the mice 3, the bag of chips opened 3, two chips eaten alone, each with a robot's cry 4, the robot at the slap and the child at the middle drum 5, the bass 6, the grand 7 | the music box's first notes |
| iii · verse | 0:19 | 16 | C G Am F ×4 | the band, a can opened on the downbeat; the lead drum first as the answer (7); a stop on bar 8's last beat (0:34); the grand's two lines from 9, quieter | the call stated alone (1, 5), answered (7); then the hook on the mid synth (9, 13), the second time ending home |
| iv · rise | 0:50 | 4 | F Em Dm C | drums and bass line out; the roll, the pour, the cork | A5 G5 F5 E5, a bar a note |
| v · lift | 0:58 | 16 | F G C C · F G Am G ×2 | the first drop: implosion, rocket, can cracked; keys on every beat; a stop for bar 8's second half (1:13), a shotgun racked, the lead drum running up alone | the new strain that climbs, an octave over itself the second time, and under it the hook's first bar walked up the chords on the mid synth |
| vi · break | 1:29 | 4 | (C G Am F) | the drummers alone: no chords, bass or keys; the giant and the robot in a broken beat, the bell and shaker on | the child plays the hook on the middle drum, an octave down; the music box on its beats |
| vii · sleep | 1:37 | 8 | Am Dm G C · F Dm G G | the band softer, the giant missing steps, no lead drum but its run out | a second strain, soft: E5 F5 G5 D5 E5 · A5 F5 A5 G5 B5 |
| viii · turn | 1:52 | 8 | Am Dm G C · F Dm G G | the band back, the giant dancing, the lead drum every other bar | the second strain with an octave over it |
| ix · hush | 2:08 | 8 | F Em Dm C · F Em Ab Bb | the quiet middle: drums and bass line out; the stamp for the first time, far back, ending on bar 5; the grand's lines for six bars; Ab and Bb borrowed from C minor (2:19); the roll, pour and cork into the last drop | the call slowed to a bar a note: E5 G5 A5 G5 · D5 G5, then C6 · D6 C6 over Ab Bb |
| x · gunrun | 2:23 | 16 | C G Am F ×4 | everything; a stop for bar 8's second half under the answer's last note (2:38); the stamp far back under the groove, ending on bar 13; the last bar is every drum on the bell's rhythm, the mid synth climbing with them | call and answer over everything; from bar 9 the hook under the call, which is an octave over itself |
| xi · home | 2:54 | 4 + chord | C G Am F, C | the hit on C takes the lead drum, slap and child; the giant walks two bars and goes; the mice and shaker a bar later; the bell alone; the stamp, far back, ends on the last chord, which rings to about 3:15 | the call's two halves on the music box |

**v3 (2026-12-09).** @jeffrey on v2: "can we make it more melodiclly interesting
with breaks and stuff". Four things:

- **The hook**, a second theme, on the mid synth (two saws and a square through a
  filter that pumps on the beat, the notes sliding into each other), which the
  release had not used. Four bars over C G Am F, running where the call holds:
  G4 C5 E5 G5 E5 D5 C5 D5 · B4 B4 D5 B4 G4 A4 B4 C5 · E4 A4 C5 E5 C5 B4 A4 C5 ·
  F5 E5 F5 A5 G5 (or, home, F5 E5 D5 C5 C5). It takes the verse's second half,
  is walked up the lift's chords (its first bar as a shape in the scale), is
  sung by the child's drum in the break, and plays under the call in the last
  drop. Its turns flick up C major's scale, and the synth's chord voices (written
  for D minor) are left out of the release. It sits at −17.5, with the sung line.
- **Stops.** Three times the band leaves for the end of a bar: everything but the
  bell's strokes, the lead drum, the sung line, the mid synth, the reloads, the
  drinks and the runs, with held chords, bass and drone cut where the stop
  begins (`STOPS`, applied after the drone and the pops). The verse's last beat
  before the hook; the lift's bar 8, second half, the lead drum running up alone;
  the last drop's bar 8, second half, under the answer's last note.
- **The break** (vi), four bars of the drummers alone after the first drop.
- **Ab Bb.** The hush's second time down ends on two chords borrowed from C minor,
  so the last drop's C comes from a whole step under (bVI bVII I). The drone's C
  and G sit in both. The grand's two lines, which walk the white notes, stop after
  six bars there; the bubble pops now take only the pentatonic's notes in the
  bar's chord.

The stamp in the last drop ends on bar 13 now (it was bar 9, which would have
put it in the stop).

The order the characters arrive in: bell 0:00 · deep bowl 0:02 · giant 0:04 ·
shaker 0:06 · mice 0:08 · chip bag 0:09 · chips and robot cries 0:10 ·
child 0:12 · robot (slap) and its bubble pops 0:12 · bass 0:14 · grand 0:15 ·
the call and a can 0:19 · the lead drum 0:31 · the hook 0:35 ·
the first explosion 0:58 · the break 1:29 · the stamp 2:15.

The stamp ("aesthetic dot computer": the deeper print,
`pop/marimba/assets/ac-stamp-deep.wav`, of the stamp jeffrey made with AC
`/api/say` in his voice) is texture, not a feature: three times, all in the
second half, after tombomb but further back. Each is low-passed at 2 kHz, set
7 m back with more room than voice, sent whole to the cathedral, put behind
the head by the spatial master, and left under the groove (nothing dips for
it). Each ends on its step, and its speed is chosen to land it on the bar's
chord: ending on the second half of the hush (2:15.5, faster, on C), under
the last drop into its last stanza (2:46.5, on F), and on the last chord
(3:01.9, on F). The times, speeds and chords are in the render's json
(`stamps`). The first candidate had it close and alone at 0:18, which he
disliked.

The dynamics are in the parts first: the walk and the hush have no bass line
and little drum, the sleep drops steps and the lead drum. A level curve leans
on that at full depth (the 11-28 print kept 45 % of its curve and then a
leveller drew every passage back toward the loud parts, which is what held it
to a loudness range of 2.7 LU): bell −3 dB, walk −3 to −1, verse −2.5 to −1,
rise −3.5 to 0, lift 0, break −1, sleep −3 to −2.5, turn −1.5 to −0.5, hush −4 to −0.5,
last drop +1, home +0.5 down to −2.5 on the last chord. The release has no
leveller. (The first candidate leaned about twice as far on the quiet
sections: 10 LU of range in the print, 8.1 in the master.)

The mix: the lead drum 2 dB up and the sung lines 1.5 dB up and nearer (they
are the tune), the sine chords 1 dB down, the bell and music box nearer and
half a dB up, the sub 1 dB down and ducked deeper under the kick (85 %, was
75 %). The spatial places (`gunrunmicro-release-spatial.json`) keep the tones
lower and less in the head than the 11-28 ones, and the stamp is its own stem,
behind the head. The spatial master adds 2 dB at 3 kHz and a 3 dB shelf
from 7.5 kHz (`--polish`) and masters to −11.5 LUFS, −2 dBTP.

v3 measures −11.6 LUFS, −2.0 dBTP, LRA 7.2, PLR 9.6, presence −8.9 dB (the
mid synth; v2 −11.4), air −23.1, mono loss 3.9 dB; through AAC 256 k, −1.7 dBTP.
Measured (`pop/bin/master-audit.mjs`), the second candidate against the 11-28
spatial print: −11.7 LUFS against −10.2, a loudness range of 7.2 LU against
2.7, −1.9 dBTP against −1.9, PLR 9.8 against 8.3, presence −11.4 dB against
−14.4 and air −22.0 against −24.6. Short-term loudness by section (median,
LUFS): bell −24.4, walk −16.0, verse −12.2, rise −14.0, lift −10.6, sleep
−14.3, turn −11.0, hush −14.9, last drop −9.5, home −18.1. The stamp's own
stem sits about 15 dB under the print where it speaks in the hush and the last
drop, and about 10 dB under on the last chord.

## Samples

All CC0 1.0, from `pop/wattajetta/assets/guns/`; authors and sources are in
[`SOURCES.json`](../wattajetta/assets/guns/SOURCES.json) there. `rpg-launch-02`
and `ricochet-02` are not used. The suite adds `sniper-shot-01`,
`pistol-9mm-dry-fire-02` and `grenade-explosion-01`.

## The spatial master (gunrunmicro)

```bash
GUNDRUM_STEMS=1 node pop/gundrum/bin/gunrunmicro.mjs    # also writes out/stems-gunrunmicro/
node pop/bin/spatial-master.mjs --stems=pop/gundrum/out/stems-gunrunmicro --out=pop/gundrum/out/gunrunmicro-spatial --place=pop/gundrum/gunrunmicro-spatial.json --bar=1.9355
```

Each stem is played on a pair of virtual speakers through the measured KEMAR
head and blended with the dry stem, then mastered to −10 LUFS, −2 dBTP
(`pop/bin/spatial-master.mjs`). The places are in `gunrunmicro-spatial.json`:
the kit and the low end stay dry and centred. The stems leave out the stereo
mix's last soft knee and limiter.
