# The Game — a genre of piece

companion to `HAND.md` (how code reads), `SCREEN.md` (how a piece draws) and `SCORE.md`. this governs **what a game is on Aesthetic Computer, and the names, addresses and tables every game keeps.**

## genre

everything on AC is a piece. a **genre** is an interface a kind of piece keeps: the names it uses in code, the address it answers at, and the tables its plays are written to. a piece joins a genre by keeping that interface, not by being filed under a heading. `game` is the first genre written down; a brush, an instrument or a toy could get its own page the same way.

## what a game is

**a piece is a game when a playing of it ends in a result.** a result is one of three things:

| `ends` | a playing closes with | who says so |
| --- | --- | --- |
| `win` | won, or lost | the player's device reports it |
| `score` | a run with a number | the player's device reports it, to a ladder |
| `match` | one side over another | the players' server judges it |

no result, no game: a piece you can only poke at is a toy, and one you perform is an instrument.

**games hold games.** `1buts` is a set of sets of games. `rax` is a world, and its schemes (`raxball`, `rocket-fight`) are games inside it; rax is on the roll for that reason. `oskie` is a console for published `.oskie` games. a game that holds others has no `ends` of its own. a held game names its holder with `in`.

**a game can be played somewhere else.** the Roblox titles (`roblox/titles/`) are on the roll with `out`, their address there, and `judge: "roblox"`: they have no piece here, report nothing here, and keep their own runs. each has a picture at `assets/games/<name>.png`.

## the words

- **play**: one start of a game. the system counts it; a game does nothing (see telemetry).
- **run**: one playing through to its result (rax says run, or match).
- **result**: how a run ended.
- **record**: one player's wins and losses in one game.
- **ladder**: the best runs of a game, ranked.
- **board**: the players of a game that holds games: how many there are, and the handles with the most wins across the games it holds.
- **roll**: the list of every game, `lib/games.mjs`.

## names in code

1. **`meta()` says it.** `return { title, desc, genre: "game" }`.
2. **the roll has it.** one line in `games` (`lib/games.mjs`): `name`, how it `ends`, what it is `in`, and `at` when its address is not its name. `system/tests/games.test.mjs` fails when a piece says `genre: "game"` and the roll lacks it, or the roll names a reported game whose piece does not say so.
3. **a `win` game reports.** `result($, name, won)` from `lib/games.mjs`, once, when the run ends. one-button games get this from `end()` in `lib/onebut.mjs`. inside a judged merry the same moment also calls `system.merry.report("win" | "lose")`, which is what moves the run on.
4. **a `score` game ranks its runs** on a ladder it names (`ladder: "nom-scores"`).
5. **a `match` game is judged where it is played**, and names the judge (`judge: "rax"`).

## the look of a result

**a win flashes green and a loss flashes red, in every game.** one language across the genre: a player who has learned it in one game reads it in the next, before any word. the flash is a wash over the whole screen that fades in half a second, inside a rim that lingers a second more. it is one fade, never a strobe.

- `result($, name, won)` marks the moment. a game with no record to keep (`score`, `match`) calls `mark(won)` for the player in front of this screen.
- `glow($)` paints it, from `paint`, over the scene and under the words. the one-button games get it from `frame()` in `lib/onebut-art.mjs`.
- the colours are `green` and `red` in `lib/games.mjs`. a game does not pick its own.

## addresses

every game starts from one prompt line, and that line is its address: `ringer`, `1buts sea`, `rax raxball`, `oskie letter-thief`. words, not `?query` strings (`SCORE.md`). `games` shows the roll as shelves of pictures, a shelf a holder, and starts whichever is tapped. a game with `out` opens its address there instead.

## tables

| table | what a row is | written by |
| --- | --- | --- |
| `piece-hits` | plays of a piece | the system, on every load (`/api/piece-hit`) |
| `game-results` | `{ game, user, handle, won, lost, when }`: one row a game for everyone (`user: "*"`), one a game for each player with an @handle | `/api/game-results`, from `result()` |
| `nom-scores` | a player's best run in a `score` game | `/api/nom-scores` |
| `game-events` | `{ game, in, kind, from, won, how, ms, user, verification, when }`: one row for every play and every result, with the time it happened | `/api/game-events`, from `play()` and `mark()`; `/api/game-results`, with each result; the rax server, for its schemes |

a board is read from `game-results`, never stored: `/api/game-results?of=sea` adds up each player's rows in the games `sea` holds (`held("sea")`), and `board("sea")` in `lib/games.mjs` fetches it. a set of games shows its board where the set ends, with a QR code to `games`, so that whoever is watching can join: `tally` does this for the one-button sets.
| `games:record` in the device's `store` | `{ name: { won, lost } }`, this player on this device | `result()` |

rax keeps its own verified standings, and oskiewar its own leaderboard and replays. they are the judges of their games and the roll points at them.

## telemetry

`game-results` says how a game stands; `game-events` says when it was played, so one week reads against another. **a game does nothing for it.**

- **a play** is counted by the system when a game's piece loads (`lib/disk.mjs`), and by a set for each game it holds (`round()` in `lib/onebut.mjs`). both call `play($, name)`.
- **a play that goes out** is counted by `games` as it leaves, since no piece loads to count it.
- **a door** is the way a play came: `door(name, from)` is called just before the jump, and the play that follows carries `from`. the doors are `prompt` (the prompt's games button) and `games` (a row of the list). a play with no door came by its address, a link, or a set moving on.
- **a result** closes its play and says how long the run took (`ms`). `result()` sends it with the win or loss; a `score` or `match` game's `mark(won)` sends it alone.
- **rax tells its own.** every run a judge starts and every way one ends (`verified`, `practice`, `ended`, `interrupted`) is written by the rax server (`rax/game-events.mjs`, called from `rax/fair-play.mjs`), signed with the secret it shares with lith. a page cannot write a scheme's result.
- **`games` is counted too**, as the way in: its plays with `from: "prompt"` are the prompt's button being used.
- read it with `games_report` on the analytics MCP (`toolchain/analytics/games-report.mjs`). there is no public read.

## trust

- a row says how it was made. `game-results` and `nom-scores` are **player-reported**: the server saw no input, and each answer carries `verification: "player-reported"`. a `match` judged by a server is **verified**.
- **the roll is closed.** `/api/game-results` counts only a name on the roll that `ends: "win"`. an open `game` field would let anyone mint tables.
- a player with no @handle still counts in a game's totals, and has no row of their own.

## adding a game

1. write the piece. decide how a playing of it ends.
2. put `genre: "game"` in its `meta()`.
3. add its line to the roll.
4. if it is won or lost, call `result($, name, won)` when a run ends.
5. `node --test system/tests/games.test.mjs`.

## not yet

- the pieces on the roll that predate this page do not say `genre: "game"` yet, and do not flash a result; do both as each is next touched.
- `games` does not read rax's standings, oskiewar's leaderboard or the list of published `.oskie` games.
- `score` games outside the nom ladder have nowhere to rank a run.
