# Mechanics — platter

A working reference of **game mechanics** for the people and agents who make
AC games. A sub-platter within the [papers platter](../SCORE.md), opened
2026-12-28 for an audit of the 22 one-button games in `1buts`. Read against
[`GAMES.md`](../../GAMES.md), which says what a game is here; this says what a
game can ask of a player.

It is for picking from. Before a new game or a new set, open
[`mechanics.md`](mechanics.md), find a row marked **unused**, and run the
fairness tests at the bottom of that file on the rule before drawing anything.

## Posture

**Index and citation only.** No source text or page image is reproduced in this
repo. Quote briefly and name the source. Mechanics are described generically;
no entry is a recipe for a specific commercial game.

| File | What it holds |
|---|---|
| [`mechanics.md`](mechanics.md) | The catalogue: one-button mechanics by verb, each marked with the AC games that use it or **unused**; timing windows; fairness tests; then, more briefly, the mechanics AC's other games use. |
| [`onebut-games.csv`](onebut-games.csv) | The 22 one-button games of `1buts` and the five of `taprax`, as coded on 2026-12-28: verb, what is read, win test, cluster. An observation, not a spec. It goes stale when a game changes. |
| [`digest.md`](digest.md) | Readings of the sources, each ending in what to do. |
| [`sources.json`](sources.json) | Bibliography with URLs and verification status. |

## Words

The house words for games are in `GAMES.md`: play, run, result, record, ladder,
roll, and `ends` (`win`, `score`, `match`). This platter adds four for a
mechanic:

| Word | Meaning |
|---|---|
| **verb** | What the finger does: press, release, hold, leave alone, or a rhythm of these. |
| **read** | What the player looks at or listens to in order to decide. |
| **decision** | The one question the player answers: when, how long, how many, which, whether. |
| **window** | How far off a press may be and still count, in beats. One beat is 500 ms at 120 BPM. |

Two games are **the same mechanic** when the same verb and the same decision
win both, whatever the art. A change of read alone is a weak difference: it
counts only when the player would describe the game differently with the
picture taken away.

## Shelves

| Shelf | What it holds |
|---|---|
| **one-button** | Taxonomies of what a single button can measure and the interaction patterns built on it. |
| **microgame** | Writing by and about makers of games a few seconds long: instruction, legibility, culling duplicates. |
| **definition** | What game studies means by a mechanic. |
| **feel** | Response thresholds for real-time control. |
| **timing** | Judgment windows that rhythm games publish, in milliseconds. |
| **motor** | Laboratory work on tapping to a beat, pressing as a mover arrives, and holding back. |

## House sources

Read before the web: [`GAMES.md`](../../GAMES.md),
`system/public/aesthetic.computer/lib/games.mjs` (the roll),
`system/public/aesthetic.computer/lib/onebut.mjs` (the round, the beat, the
press), `system/public/aesthetic.computer/disks/1buts.mjs` (the sets), and the
game papers: [`arxiv-nom`](../arxiv-nom/), [`arxiv-oskiewar`](../arxiv-oskiewar/),
[`arxiv-rax-naming-play`](../arxiv-rax-naming-play/),
[`arxiv-rax-enemies`](../arxiv-rax-enemies/),
[`arxiv-gaming-education`](../arxiv-gaming-education/).

## Queries (2026-12-28)

Run through the AC search service. Design questions only; no project names.

- one-button game design taxonomy of input mechanics: tap, hold, release, timing, rhythm
- microgame design principles: five-second game, instruction verb, difficulty scaling
- rhythm game timing windows in milliseconds, judgment window design
- definitions of game mechanics (verbs), the MDA framework, game feel response thresholds
- sensorimotor synchronization review: tapping, negative mean asynchrony
- developer interview on microgames: one-word instruction, five seconds to understand
- coincidence anticipation timing; go/no-go with a cued onset

## Not done

- No source is mirrored, so there is no `fetch-sources.mjs` and no `sources/`.
- Entries marked `"checked": false` in `sources.json` want a pass against the
  primary page before a paper cites them.
- The second part of `mechanics.md` describes AC's other games from the roll
  and each piece's header comment. Those pieces were not read through.
- No person's playtest stands behind any window in this platter. The numbers
  for the 22 games come from reading the code; a scripted bot has played them
  (see the fairness tests in `mechanics.md`), which shows a rule can be met
  and cannot be cheated, not that it feels good.
