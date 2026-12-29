// game-results, 26.12.28
// Wins and losses of the games on the roll (GAMES.md): one row a game for
// everyone's totals, and one row a game for each player with an @handle.
// GET reads every game's totals and its top winners; `?of=sea` reads the
// board of a game that holds games, its players' wins added up across them.
// POST counts one result.

import { authorize, getHandleOrEmail } from "../../backend/authorization.mjs";
import { connect } from "../../backend/database.mjs";
import { respond } from "../../backend/http.mjs";
import { looksAutomated } from "../../backend/piece-hits.mjs";
import { held, reported } from "../../public/aesthetic.computer/lib/games.mjs";
import { keep, row } from "./game-events.mjs";

// The player says how it ended; the server saw no input. Every row says so.
const verification = "player-reported";
const EVERYONE = "*"; // The `user` of a game's totals row.
const TOP = 3, BOARD = 5;

let indexed = null;
function ensureIndexes(results) {
  indexed ??= Promise.all([
    results.createIndex({ game: 1, user: 1 }, { unique: true }),
    results.createIndex({ game: 1, won: -1, lost: 1, when: 1 }),
  ]).catch(() => { indexed = null; });
  return indexed;
}

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return respond(204, "");
  if (event.httpMethod !== "GET" && event.httpMethod !== "POST")
    return respond(405, { message: "Method Not Allowed" });

  let body = {};
  if (event.httpMethod === "POST") {
    try {
      body = JSON.parse(event.body || "{}");
    } catch {
      return respond(400, { message: "Bad JSON." });
    }
    // The roll is closed on purpose: an open `game` would let anyone mint rows.
    if (typeof body.game !== "string" || !reported(body.game) || typeof body.won !== "boolean")
      return respond(400, { message: "Need { game, won } for a game on the roll that is won or lost." });
  }

  const database = await connect();
  try {
    const results = database.db.collection("game-results");
    await ensureIndexes(results);

    const of = event.queryStringParameters?.of;
    if (event.httpMethod === "GET" && of) {
      const names = held(of);
      if (!names.length) return respond(400, { message: "No games on the roll are held there." });
      const sum = { won: { $sum: "$won" }, lost: { $sum: "$lost" } };
      const [found] = await results.aggregate([
        { $match: { game: { $in: names } } },
        { $facet: {
          all: [{ $match: { user: EVERYONE } }, { $group: { _id: null, ...sum } }],
          players: [{ $match: { user: { $ne: EVERYONE } } }, { $group: { _id: "$user" } }, { $count: "n" }],
          top: [
            { $match: { user: { $ne: EVERYONE } } },
            { $group: { _id: "$user", handle: { $last: "$handle" }, ...sum } },
            { $sort: { won: -1, lost: 1, handle: 1 } },
            { $limit: BOARD },
            { $project: { _id: 0, handle: 1, won: 1, lost: 1 } },
          ],
        } },
      ]).toArray();
      const all = found?.all?.[0];
      return respond(200, { verification, board: {
        of, games: names.length, won: all?.won || 0, lost: all?.lost || 0,
        players: found?.players?.[0]?.n || 0, top: found?.top || [],
      } });
    }

    if (event.httpMethod === "GET") {
      const rows = await results.find({}, { projection: { _id: 0, game: 1, user: 1, handle: 1, won: 1, lost: 1 } })
        .sort({ won: -1, lost: 1, when: 1 }).limit(5000).toArray();
      const games = {};
      for (const row of rows) {
        const game = (games[row.game] ||= { won: 0, lost: 0, top: [] });
        if (row.user === EVERYONE) { game.won = row.won || 0; game.lost = row.lost || 0; }
        else if (game.top.length < TOP) game.top.push({ handle: row.handle, won: row.won || 0, lost: row.lost || 0 });
      }
      return respond(200, { verification, games });
    }

    let user = null;
    try {
      user = await authorize(event.headers);
    } catch { /* A player with no account still counts in the totals. */ }
    // An anonymous machine is not a player. Answer 200, so it has nothing to retry.
    if (!user?.sub && looksAutomated(event.headers)) return respond(200, { ok: true, counted: false });

    const { game, won } = body, when = new Date(), step = { $inc: { [won ? "won" : "lost"]: 1 }, $set: { when } };
    await results.updateOne({ game, user: EVERYONE }, step, { upsert: true });
    if (user?.sub) {
      const handle = await getHandleOrEmail(user.sub);
      if (handle?.startsWith("@"))
        await results.updateOne({ game, user: user.sub }, { ...step, $set: { when, handle } }, { upsert: true });
    }
    // 📡 And one row for when it happened (game-events.mjs). The totals above never wait on it.
    const made = row({ game, kind: "result", won, ms: body.ms }, { reporting: true });
    if (made) await keep(database.db, made, { user: user?.sub || null, verification }).catch(() => {});
    return respond(200, { ok: true, counted: true, verification });
  } finally {
    await database.disconnect();
  }
}
