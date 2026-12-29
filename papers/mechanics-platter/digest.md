# Digest

Opened 2026-12-28. The question that opened it: are the one-button games in
`1buts` different games, or one game in several costumes?

## 1. A button measures five things

- `aversa-2016-single-button-controls`: press, release, hold, idle, rhythm.
  Idle is called uninteresting and release is called a trigger after a hold.
  Three schemes are left: press, hold, rhythm.
- `breyer-2011-single-button-patterns` and `breyer-2014-isomorphic-patterns`:
  eight patterns from effort, duration and context. Press, rhythm multipress,
  hold, hold and release, precision press, quick-time event, time-limited hold,
  pump.
- `green-2005-one-button-games`: the same button loaded with two acts. A at
  the press and B at the release; A under N seconds of hold and B over; A in
  one situation and B in another. A charged shot "has invested in it time and
  risk", so the player treats it as worth more.
- `abagames-one-button-possibilities`: a maker's sorting of their own
  one-button games. Unusual acts (teleport, split, choose at a fork, flip an
  attribute), holds (angle or distance, stretch, shield), a turning aim, and
  the same act meaning something else on other ground. Its warning: test for
  mashing and for holding on, since either can become endless points.

AC reading. The 22 games use press, hold, idle and rhythm. Idle, which Aversa
drops, is a whole game here (`dont`) and the confirming half of another
(`count`). Release is judged only as the end of a hold; no game times a let-go
against the beat. Nothing uses a short press against a long one, or one tap
against two.

tools:
- Name the measure before the picture: press, release, hold, idle or rhythm.
- Before adding a game, find its row in `mechanics.md`. If the row has a game
  in it, pick another row.

## 2. A mechanic is a verb

- `sicart-2008-defining-game-mechanics`: "game mechanics are methods invoked
  by agents, designed for interaction with the game state", best written as
  verbs. Rules are the space the verb acts in.
- `jarvinen-2008-games-without-frontiers`, as Sicart reports it: "game
  mechanics are best described with verbs".
- `hunicke-2004-mda`: mechanics are what the maker writes, dynamics are what
  happens in play, aesthetics are what the player feels. The player meets them
  in the other order.
- `swink-2009-game-feel`: a mechanic is "one complete loop of interaction",
  and again a verb.

AC reading. The audit's test follows from these. Two games with one verb and
one decision are one mechanic. The announcer's call is the verb said aloud, so
two calls that mean the same thing are a warning: *sneak* and *tiptoe*, *catch
a comet* and *ring the bell*.

tools:
- Write the rule as one sentence with one verb. If it reads the same as
  another game's sentence with the nouns changed, it is the same game.

## 3. Five seconds

- `gingold-2005-warioware-review`: about five seconds a game. What is left at
  that size is a fiction, a goal and one act. The fiction is what lets the
  player guess the goal. The loud boundary between games is what makes the
  change bearable.
- `iwata-asks-2006-smooth-moves`: "people have five seconds at most to grasp
  the way they have to play." Over a thousand ideas were drawn for about two
  hundred kept. "Some of them had near identical gameplay"; changed too far,
  they left the player "confused as to what to do next."
- `mcwhertor-2023-abe-interview`: controls and rules that any player grasps at
  once, and a game that can be beaten "on the second or third try". One person
  picks what is kept, from memory of what has been made.
- `wellplayed-warioware-instructions`: where a press before the moment costs
  nothing, mashing is a way to win. Where the call says to act and the answer
  is to stand still, the call is the puzzle.
- `tallmove-microgames`: the pool's size matters. A small pool turns reading
  into remembering.

AC reading. A set here is five to seven games and laps, so by the second lap
it is remembered, not read. That raises the cost of a duplicate: the player
meets the same act twice in two minutes. `r.level` is the answer the games
already have; two of them (`potion`, `dodge`) keep a fixed answer on lap 1.

tools:
- One call, one verb, one first frame that shows what the button does.
- Play lap 1 twice. If the second play needs no reading, vary it.
- When two games play the same, change the verb of one.

## 4. How wide a window

- `griff-rhythm-docs`, `mikorhythm-how-to-play`, `sonolus-note-input`,
  `milthm-judgment-windows`: published grades run from about ±45 ms for the
  best to ±135 to ±200 ms for the last that counts. A press farther off than
  that hits nothing and costs nothing.
- `repp-2005-sms-review`: most people tap a few tens of ms before a metronome
  and do not know it. One finger manages a tap every 150 to 200 ms at most.
  Past about 1.8 s between beats, taps stop predicting and start reacting.
- `repp-2006-rate-limits`: by ear a beat can be followed down to about 120 ms
  apart; by eye, flashes only down to about 460 ms.
- `repp-su-2013-sms-review`: a tap later than the beat can still be a
  prediction, if it comes sooner than a reaction could.
- `swink-2009-game-feel`: a response inside 100 ms feels like the player's own
  act; one cycle of seeing, thinking and acting is about 240 ms.

AC reading. The games' windows (±160 to ±300 ms) sit at and past the loosest
rhythm-game grade. That suits a game seen for six seconds. At 120 BPM a beat
is 500 ms, which is about the fastest the eye follows alone, so the sound on
each beat is doing real work. A phone with wireless sound plays the cue late
and nothing here corrects for it.

tools:
- Tap windows: ±0.45 beat on lap 1, no tighter than ±0.3 on any lap.
- Every beat the player must act on gets a sound a half beat ahead (`cue`).
- A tell comes a whole beat before the danger.
- Do not ask for more than five presses a second.

## 5. Arriving, and holding back

- `shea-1981-coincident-timing`: pressing as a moving thing arrives is more
  accurate when its speed is known ahead; how long it is in view matters more
  than how fast it goes.
- `millslagle-2008-intratrial-speed`: a mover that changes speed on the way
  pulls the press off, most when it slows.
- `berchicci-2015-go-nogo-cue`: when a cue shows exactly when the go or no-go
  sign will come, people answer faster with the same number of slips.

AC reading. A mover at an even speed with a count beside it (`comet`,
`leap`) is the easy case, and it is nearly the beat tap with a picture on it.
A mover that sways (`pearl`) is harder to read and is a different skill for
that reason. A cue for *when* does not spoil a game about *which* (`potion`).

tools:
- Keep a mover in view for two beats or more before it must be met.
- To make a timing game its own, change the mover's law: sway, bounce, hide.
- Give *which* games a count for *when*.

## 6. What the audit found (2026-12-28)

Twenty-two games on seventeen rows of the catalogue, in twelve families. Rows
in [`onebut-games.csv`](onebut-games.csv).

- Same game twice: `comet` is `ringer`; `web` is `brim`; `creak` is `shy`;
  `dodge` is `catch` with the side inverted; `squirt` is `hoop`.
- Close: `duck` is `shy` with the hold inverted. `pearl`, `leap` and `potion`
  are timed taps with a real twist each.
- Won without playing: see the fairness table in `mechanics.md`.
- Unused: every row marked so in `mechanics.md`. The nearest to hand are
  H3 hold note, R5 short or long, H6 soft landing, R6 rowing, M1 side recall
  and R3 blind hold.

tools:
- Run the fairness tests in `mechanics.md` on every one-button game before it
  joins a set.
- Keep `onebut-games.csv` true: change the row when the game changes.
