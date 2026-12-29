# Mechanics

The catalogue. Part 1 is one button. Part 2 is everything else AC's games use,
more briefly. "Used by" is the code as read on 2026-12-28; the 22 games are in
[`onebut-games.csv`](onebut-games.csv). Source ids are in
[`sources.json`](sources.json).

## 0. Input classes

Pick the class first. It decides what can be judged.

| Class | What the game receives | One-button? |
|---|---|---|
| **button** | down and up, and when | yes: `down(e)` and `up(e)` in `lib/onebut.mjs` |
| **pointer** | a place on the screen, and a path through it | no: swipe, slice, draw and trace all need where |
| **keys** | which key | no: typing, letters, digits |
| **pad** | sticks and many buttons | no |
| **hand, tilt, voice** | a tracked body or a level | no |

A one-button game ignores where the screen was touched. That is why it works
from a keyboard, a pad or a thumb without looking. A swipe, a slice, a drawing
or a trace-along reads the touch's position over time, so it belongs to the
pointer class even when it is played with one finger. Section 6 lists pointer
mechanics and the one-button stand-in for each.

## 1. What one button can measure

Five things, after `aversa-2016-single-button-controls`:

| Measure | What it is | Used as |
|---|---|---|
| **press** | the moment it goes down | timing a tap |
| **release** | the moment it comes up | timing a let-go; faster than a press |
| **hold** | how long it stays down | an amount, or a state |
| **idle** | how long it stays up | holding back |
| **rhythm** | the gaps between presses | rate, count, pattern |

`breyer-2011-single-button-patterns` crosses effort, duration and context into
eight patterns: press, rhythm multipress, hold, hold and release, precision
press, quick-time event, time-limited hold, pump. `green-2005-one-button-games`
lists what the avatar can do with them: jump, step to the next place, be at B
while held and A while not, move while released and stop while held, rise while
held and sink while not, turn one way held and the other way not, and act on
release with strength from the hold.

## 2. The catalogue

Verb groups: **P** one press timed, **C** presses counted or paced, **I** idle,
**T** a press that flips a state, **H** hold as a state, **R** a hold measured
at its release, **M** memory. An id is stable; add rows, do not renumber.

### P: one press, timed

| id | Mechanic | Read | Decision | Fairness notes | Used by |
|---|---|---|---|---|---|
| P1 | **Beat tap after a count-in.** Three ticks, press on the fourth. | An even count, heard and seen | when | Give two chances. ±0.45 beat is kind; ±0.3 is a test. | ringer |
| P2 | **Coincidence tap.** Press while a mover is over a mark. | A mover and a mark | when | A sweeping mover returns, so the player picks the pass. Check that the first frame is not already a hit. | pearl |
| P3 | **Lead tap.** Press ahead of an arrival: a jump has air time. | An obstacle sliding in | when, early | The window is the air time less the obstacle. Check that steady mashing does not clear it. | leap; 1but (endless) |
| P4 | **Match and tap.** A sample is shown; press on the one that matches, let the others go. | A sample and a stream | which, then when | Vary where the right one comes, or it turns into P1. | potion |
| P5 | **Cued go with a false-start trap.** Wait for it; an early press costs. | A tell, then the cue | when, not before | Forgive one early press. A press after the cue has gone should cost the same as an early one. | peek |
| P6 | **Drop onto a stack.** Press to drop from a moving carrier; where it lands is where the next must land. | A carrier and the pile | when, with a memory of the last | A score mechanic: the pile is the record. | purrfait (by its header); stack (taprax) |
| P7 | **Release on the beat.** Begin held; the let-go is the timed act. | As P1 | when | Release is quicker than press; windows can be a little tighter. | unused |
| P8 | **Occluded tap.** The mover goes behind something; press when it would arrive. | Speed before it hides | when, by guess | Two speeds at least, or it is P1. | tunnel (taprax) |
| P9 | **Sweeping aim.** A pointer swings by itself; press to fire where it points. | A swinging pointer and a target | when, as a direction | Kin of P2. Different only if the shot then flies and can be led. | aim (taprax) |
| P10 | **Cycling selector.** A highlight steps through choices; press to take one. | The choices and the highlight | which | The step rate is the difficulty. One beat a step is readable. | align (taprax) |

### C: presses counted or paced

| id | Mechanic | Read | Decision | Fairness notes | Used by |
|---|---|---|---|---|---|
| C1 | **Mash to a quota.** | A thing filling | how many, at least | Tiring past 6 presses a second; 150 to 200 ms a tap is the finger's limit. No way to lose but stopping. | puff |
| C2 | **Exact count, then stop.** | A number of things | how many, exactly | Needs a quiet span to confirm the stop: 1.5 beats. | count |
| C3 | **Pulse to hover.** Each press is a push against a steady pull. | A thing sinking in a band | how often | Mashing must overshoot; idling must sink. Allow a beat outside. | hover |
| C4 | **Rate band.** Press at a steady rate, not faster, not slower. | A gauge of the rate | how often | Kin of C3. Different only with no position to watch. | unused |
| C5 | **Walk the beat.** A press on every beat, for a bar or two. | The pulse | when, each time | Players tap tens of ms early; do not centre a tight window on the beat. | unused |
| C6 | **Rhythm echo.** Hear a pattern, give it back. | A pattern, then silence | when, from memory | Forgive one slip. Two to four notes in a bar. | knock |
| C7 | **Changing tempo.** Presses on bounces that close up, or open out. | A bouncing thing | when, each time sooner | Three or four bounces before the gaps pass the finger's limit. | unused |
| C8 | **One tap or two.** The number of quick taps picks the act. | Two kinds of thing | which | Needs a gap of half a beat to tell one from two, so every act is late by that. | unused |

### I: idle

| id | Mechanic | Read | Decision | Fairness notes | Used by |
|---|---|---|---|---|---|
| I1 | **Abstain.** Any press loses. | A temptation | whether | Do not put it after a mash game without a pause. | dont |

### T: a press flips a state

| id | Mechanic | Read | Decision | Fairness notes | Used by |
|---|---|---|---|---|---|
| T1 | **Side toggle.** Two places; a press changes place. Things come to one side or the other. | Which side is next | which | Judge at one instant, not over a span, or mashing wins. Check that the start side is not the answer. Catching and dodging are the same game. | catch |
| T2 | **Heading toggle.** The avatar moves by itself; a press turns it round. | Its place between two ends | when | Needs a reason to go to the ends, or tapping in place wins. | moonwalk |
| T3 | **Attribute toggle.** A press changes colour, charge or size. | What is coming and what you are | which | T1 with a costume unless there are three states. | unused |

### H: hold as a state

| id | Mechanic | Read | Decision | Fairness notes | Used by |
|---|---|---|---|---|---|
| H1 | **Hold to go, stop for the watcher.** | A watcher with a tell | when to stop | A tell one beat ahead and a quarter beat of grace. The distance must need at least one stop. | shy |
| H2 | **Hold as a shield.** Be held while a danger passes. | A danger coming | when to hide | Needs a reason to come out, or one long hold wins. H1 with the hold inverted. | duck |
| H3 | **Hold note.** Press as a thing arrives and hold until it has gone; both ends judged. | A thing with a length | when, twice | A short one and a long one. | comet |
| H4 | **Hold to rise.** Up while held, down while not; pass gates. | Gates at heights | when to hold, when to let go | Smooth the speed. Gates far enough apart to change over. | float |
| H5 | **Balance.** Held leans one way, released the other; it will not stay still. | A lean and how fast it grows | how often | Slow at first. Kin of C3. | unused |
| H6 | **Soft landing.** It falls by itself; hold to brake. Judged on speed at the ground. | Speed and distance left | when to brake | Braking all the way must run out of time; half braking must still be too fast. | web |
| H7 | **Follow.** Hold to rise and release to sink, to stay on a wandering target. | The target | all the time | Judged on time on target, so it forgives. Kin of H4. | focus (taprax) |

### R: a hold measured at its release

| id | Mechanic | Read | Decision | Fairness notes | Used by |
|---|---|---|---|---|---|
| R1 | **Fill to a band.** The fill adds up over presses; let go between two marks. | A meter and its marks | how long | Small taps creep into the band and cannot overshoot it. Judge the first release, or make the band narrower than a tap. | brim |
| R2 | **Charge and launch.** One hold sets the strength; the let-go throws. | A shown landing, or the start of an arc | how long | The less of the path is shown, the more it is a new game. The result comes a beat late: leave room for a second try. | hoop |
| R3 | **Blind hold.** The meter is hidden; hold by count or by ear. | Nothing, or sound | how long, by guess | Give a sound that steps with the hold, and a beat to count. | unused |
| R4 | **Copy a length.** A length is shown or sounded; hold that long. | A length | how long, from memory | Lengths of one, two and three beats are easy to tell apart. | unused |
| R5 | **Short or long.** A tap does one thing, a hold another. | Which is called for | which | Put the line at 0.4 beat and show the hold filling. | creak |
| R6 | **Rowing.** Hold on the off beat, let go on the beat, over and over. | A swell or a swing | when, twice a cycle | Two beats a cycle. A good stroke and a poor one should both move. | squirt |
| R7 | **Push your luck.** The longer the hold, the more is won, until it breaks. | A sign of strain | how much to dare | Needs a score. With only a win or a loss it is R1. | unused |
| R8 | **Stretch and hook.** A line grows while held and catches what it meets. | The line's tip and a target | how long, and when to start | Two things to judge at once: hard for six seconds. | unused |

### M: memory

| id | Mechanic | Read | Decision | Fairness notes | Used by |
|---|---|---|---|---|---|
| M1 | **Side recall.** A short row of lefts and rights is shown, then played blind. | A row, then the dark | which, from memory | Three items. Pair each with a low or a high note. | dodge |
| M2 | **Count what passed.** Things flash by; give their number in taps. | A burst of things | how many, from memory | C2 with the number hidden. | unused |

## 3. Windows

One beat is 500 ms. The round's beat 0 is the first even beat at least 300 ms
after the piece loads (`round()` in `lib/onebut.mjs`).

| What | Size | Source |
|---|---|---|
| The one-button games' tap windows, lap 1 | ±0.45 to ±0.6 beat: ±225 to ±300 ms | the code |
| The same, at their floor on later laps | ±0.32 to ±0.45 beat: ±160 to ±225 ms | the code |
| Rhythm games, best grade | about ±45 to ±50 ms | `griff-rhythm-docs`, `mikorhythm-how-to-play`, `sonolus-note-input` |
| Rhythm games, last grade that counts | about ±135 to ±200 ms | the same, and `milthm-judgment-windows` |
| Reacting to something unexpected | 200 to 250 ms, more with a slow screen | `aversa-2016-single-button-controls` |
| See, think, act, one cycle | about 240 ms | `swink-2009-game-feel` |
| A response that feels instant | under 100 ms | `swink-2009-game-feel` |
| Fastest steady tapping with one finger | 150 to 200 ms a tap | `repp-2005-sms-review` |
| Tapping ahead of a metronome | tens of ms early, for most people | `repp-2005-sms-review` |
| Slowest beat that can be predicted | about 1.8 s; past it, presses become reactions | `repp-2005-sms-review` |
| Fastest beat followed by eye alone | about 460 ms; by ear about 120 ms | `repp-2006-rate-limits` |

What follows from the table:

- The kind windows are two to four times a rhythm game's last grade. Keep them.
  A microgame is read once and judged once.
- A flash on every beat is at the eye's limit at 120 BPM. Every beat that
  matters wants a sound. The games already do this with `cue()`.
- A tell one beat ahead (500 ms) is twice the reaction time. Half a beat is a
  reaction test.
- A device adds its own lateness, most of all with wireless sound. The rhythm
  games measure it by having the player tap along. The one-button games do not.

## 4. Fairness tests

Run these on a rule before it is drawn, and on the code after.

| Test | Do this | It must | Found failing, 2026-12-28 |
|---|---|---|---|
| **idle** | never press | lose (except I1) | catch, on one of its four orders |
| **mash** | press six times a second from the start | lose (except C1) | catch, moonwalk, brim, web; leap on lap 1 by arithmetic |
| **hold on** | press once and never let go | lose | passes everywhere |
| **one long hold** | hold from the start, let go once near the end | lose, unless that is the game | duck |
| **creep** | many small taps | not reach what one judged act should | brim, web |
| **first frame** | press at beat 0 | not win | pearl, when the clam is on the left |
| **fixed answer** | play lap 1 twice | not have the same answer by rote | potion (always beat 4), dodge (always two taps) |
| **dead state** | make the one mistake that cannot be mended | end the game then, not at the bell | brim, on a release between 0.9 and full |
| **short slot** | set `r.beats` to 8 and to 4 | still be winnable, and still end | ringer, peek, leap ignore `r.beats`; safe at the slots `1buts` gives |
| **edge of the slot** | let the result come in the last two beats | still be judged | hoop lets a shot fly two beats past `r.beats` |

Mended the same day: every row but the last two. A bot then played the tour
of `1buts` four ways. Played as meant, each of the thirteen changed games was
won. Never pressing won only `dont`; pressing seven times a second won only
`puff`; one press held to the end won nothing. The hold-on run found one more
on the way: `catch` was won by a single press on three of its four orders,
because each order sent three starfish to one side. The orders are two and
two now. The short-slot and edge-of-the-slot rows stand.

## 5. A microgame, from the makers

- Three things are left when a game is five seconds long: a fiction, a goal,
  and one thing the button does (`gingold-2005-warioware-review`).
- The player has five seconds at most to grasp how to play
  (`iwata-asks-2006-smooth-moves`). The call and the first frame must say the
  verb.
- A good one can be beaten on the second or third try, even if not on the
  first (`mcwhertor-2023-abe-interview`).
- The makers cull: about a thousand ideas for about two hundred kept, and they
  found pairs that played the same. Making two too different left the player
  unsure what to do (`iwata-asks-2006-smooth-moves`). The answer to a
  duplicate is a different verb, not a stranger picture.
- An instruction that names a press the game ignores before the moment lets
  mashing win (`wellplayed-warioware-instructions`). See the mash test.

## 6. The pointer class

Not one-button. Listed because slice, swipe, drawing and trace-along games
were asked for on 2026-12-28 (heard second-hand). Each needs `pen` or `pens()` and a judged
path; none can be played from the space bar.

| Mechanic | What is judged | One-button stand-in |
|---|---|---|
| **Tap at a place.** Touch the thing. | where, and when | P4, with the things coming to one spot |
| **Flick shot.** The swipe's direction and speed throw the ball. | the swipe's vector | R2 (strength only) or P9 (direction only) |
| **Slice.** The swipe's path must cross what flies by. | the path against moving targets | P2, as a tap when the thing crosses a fixed line |
| **Draw.** A stroke must match a shape or join marks. | the path against a model | none |
| **Trace along.** Keep the finger on a moving thing. | time on target | H7, in one dimension |
| **Drag to a place.** Carry a thing and drop it. | where it ends | P10 |

A shot with physics is one-button when the hold or the tap sets it off and the
ball does the rest: hoop is R2. A new ball, court or target does not make a new
mechanic. These do, each with a ball: a flipper (P2 against a falling ball), a
keep-up (P2 again and again, as the ball comes down), a skipping stone (C7), a
drop from a swinging carrier (P2, or P6 with a pile), a catapult let go from a
turning arm (P7), a roll steered by holding (H4), a putt that must stop on a
spot (H6 on its side).

## 7. Beyond one button: what AC's other games use

From the roll (`lib/games.mjs`) and each piece's header comment. The pieces
were not read through.

| Game | `ends` | Input | Mechanic, in this platter's words |
|---|---|---|---|
| 1but | score | button | P3 without end: jump the walls until one is hit |
| purrfait | score, ladder | button | P6: drop onto a pile; a clean stack scores more |
| flower-eater | score | button | one minute, one button; not read |
| kokazo | score, ladder | pointer | tap at a place to drop food; the catcher runs by itself |
| numrank | score, ladder | keys | answer by typing, against a clock; a streak for clean answers |
| words, and the nom family | score, ladder | pointer or keys | move on a grid and take the squares that fit a rule, on a beat, with chasers |
| scawy-snake | score | not read | steer; grow by what is eaten |
| brick-breaker | score | not read | move a paddle under a ball |
| staka | score | hand | move a plate under falling colours |
| tremory | score | not read | memory in time |
| run&gun | score | not read | run and shoot |
| squash | match | not read | jump on the other player; rounds |
| 1v1 | match | not read | first-person aim and move |
| fight | match | pad | attacks in three strengths, block by holding away, throws, dashes by a quick second tap; the same sim on both ends |
| dumduel | match | not read | move and shoot from above; the server owns the state |
| sno | match | not read | snowballs |
| oskiewar | match | not read | named matches, judged where they are played, with replays |
| rax schemes | match | not read | games inside a world, judged by rax |

Mechanics these add that one button cannot carry: steering in two dimensions,
aiming, typing an answer, choosing a square on a grid, reading an opponent,
blocking against a named attack, and a second player.
