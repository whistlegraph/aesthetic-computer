// Games, 26.12.29
// The games genre's telemetry (GAMES.md, `game-events`), folded for a window:
// how many plays each game on the roll had, through which door, how its runs
// ended, and how many signed-in accounts were behind them. `games` is the
// piece that lists the roll: its plays from the prompt are the prompt's games
// button being used.
import { createHash } from "node:crypto";
import { LIST, named } from "../../system/public/aesthetic.computer/lib/games.mjs";

const MOST = 50000;
const middle = (list) => (list.length ? list.sort((a, b) => a - b)[list.length >> 1] : null);

// Rows of `game-events` → the report. Pure, so it can be checked without a database.
export function foldGameEvents(rows, { limit = 100 } = {}) {
  const games = new Map(), days = new Map(), everyone = new Set();
  const of = (name) => games.get(name) || games.set(name, {
    game: name, in: named(name)?.in, plays: 0, again: 0, doors: { prompt: 0, games: 0, direct: 0 }, anonymousPlays: 0,
    results: 0, won: 0, lost: 0, how: {}, accounts: new Set(), lengths: [], days: {},
  }).get(name);
  for (const row of rows) {
    const game = of(row.game), day = row.when.toISOString().slice(0, 10);
    if (row.user) { game.accounts.add(row.user); everyone.add(row.user); }
    if (row.kind === "play") {
      game.plays++;
      if (row.again) game.again++;
      game.doors[row.from || "direct"]++;
      if (!row.user && row.verification !== "server-verified") game.anonymousPlays++;
      game.days[day] = (game.days[day] || 0) + 1;
      if (row.game !== LIST) days.set(day, (days.get(day) || 0) + 1);
    } else {
      game.results++;
      if (row.won === true) game.won++;
      if (row.won === false) game.lost++;
      if (row.how) game.how[row.how] = (game.how[row.how] || 0) + 1;
      if (Number.isFinite(row.ms)) game.lengths.push(row.ms);
    }
  }
  const shown = ({ accounts, lengths, ...game }) => ({ ...game, accounts: accounts.size, medianSeconds: lengths.length ? Math.round(middle(lengths) / 100) / 10 : null });
  const list = games.get(LIST), played = [...games.values()].filter((game) => game.game !== LIST).sort((a, b) => b.plays - a.plays || b.results - a.results);
  return {
    totals: {
      plays: played.reduce((sum, game) => sum + game.plays, 0), results: played.reduce((sum, game) => sum + game.results, 0),
      gamesPlayed: played.filter((game) => game.plays).length, accounts: everyone.size,
    },
    // The way in: the list of games, and how many reached it from the prompt's button.
    list: list ? { opens: list.plays, fromPrompt: list.doors.prompt, direct: list.doors.direct, anonymousOpens: list.anonymousPlays, accounts: list.accounts.size, days: list.days } : null,
    days: Object.fromEntries([...days].sort()),
    games: played.slice(0, limit).map(shown), truncated: played.length > limit,
  };
}

export async function gamesReport(db, { start, end, limit }) {
  const rows = await db.collection("game-events").find({ when: { $gte: start, $lt: end } }, {
    projection: { _id: 0, game: 1, kind: 1, from: 1, again: 1, won: 1, how: 1, ms: 1, user: 1, verification: 1, when: 1 }, maxTimeMS: 15000,
  }).sort({ when: -1 }).limit(MOST + 1).toArray();
  const folded = foldGameEvents(rows.slice(0, MOST), { limit });
  // Who opened the list from the prompt: the public handles, for reading against a MIME week.
  const users = [...new Set(rows.filter((row) => row.game === LIST && row.from === "prompt" && row.user).map((row) => row.user))].slice(0, 200);
  const names = new Map((await db.collection("@handles").find({ _id: { $in: users } }, { projection: { handle: 1 } }).toArray()).map((row) => [String(row._id), row.handle]));
  const account = (user) => (names.get(String(user)) ? `@${names.get(String(user))}` : `account-${createHash("sha256").update(String(user)).digest("hex").slice(0, 12)}`);
  return { start, end,
    note: "Counted from the telemetry rollout of 2026-12-29 onward; pick a window after it. A play is one start of a game, anonymous or signed in; accounts are signed-in accounts, not people. doors: prompt = the prompt's games button, games = a row of the games list, direct = an address, a link or a set moving to its next game. A set's game is played once for each run inside the set. Results of won-or-lost games are player-reported; a rax scheme's rows are written by the rax server (how: verified, practice, ended, interrupted) and carry no account. again = a run restarted inside a piece, with no length known.",
    ...folded, promptAccounts: users.map(account), eventsTruncated: rows.length > MOST,
  };
}
