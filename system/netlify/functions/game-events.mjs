// game-events, 26.12.29
// Telemetry of the games genre (GAMES.md): one row for every play and every
// result of a game on the roll, with the time it happened, so one week reads
// against another. `game-results` keeps the standing totals; this keeps when.
// POST only. A page writes plays, and the results of games it reports itself;
// rax writes the plays and results of its schemes, signed with the secret it
// shares with lith. Read with the private `games_report`.

import { authorize } from "../../backend/authorization.mjs";
import { connect } from "../../backend/database.mjs";
import { respond } from "../../backend/http.mjs";
import { looksAutomated } from "../../backend/piece-hits.mjs";
import { LIST, counted, named, reported } from "../../public/aesthetic.computer/lib/games.mjs";
import { cleanHandle, trusted } from "./rax-deaths.mjs";

const DOORS = ["prompt", "games"]; // Where a play can say it came from.
const HOWS = ["verified", "practice", "ended", "interrupted"]; // How rax says a run closed.
const whole = (n, most) => (Number.isFinite(n) && n >= 0 && n <= most ? Math.round(n) : undefined);

let indexed = null;
function ensureIndexes(events) {
  indexed ??= Promise.all([
    events.createIndex({ when: 1 }),
    events.createIndex({ game: 1, when: 1 }),
  ]).catch(() => { indexed = null; });
  return indexed;
}

// One row from a request's body, or null when it may not be written. The roll
// is closed, as it is for `game-results`: an open `game` would mint tables.
// `judge`: the request is signed by rax. `reporting`: it came through `game-results`.
export function row(body, { judge = false, reporting = false } = {}) {
  const { game, kind } = body || {}, on = named(game);
  if (typeof game !== "string" || !counted(game) || (kind !== "play" && kind !== "result")) return null;
  // A judge reports its own games and no other, and only it says how one ended.
  if ((judge && !on?.judge) || (!judge && on?.judge && kind === "result")) return null;
  const made = { game, kind, ...(on?.in ? { in: on.in } : {}) };
  if (kind === "play") {
    if (DOORS.includes(body.from)) made.from = body.from;
    if (body.again === true) made.again = true;
  } else {
    // A game that is won or lost reports to `/api/game-results`, which writes its row here.
    if (game === LIST || !on.ends || (!reporting && reported(game))) return null;
    if (typeof body.won === "boolean") made.won = body.won;
    if (judge && HOWS.includes(body.how)) made.how = body.how;
    const ms = whole(body.ms, 6 * 3600000), score = whole(body.score, 1e9);
    if (ms !== undefined) made.ms = ms;
    if (score !== undefined) made.score = score;
  }
  if (judge) {
    const players = whole(body.players, 64), handles = (Array.isArray(body.handles) ? body.handles : []).map(cleanHandle).filter(Boolean).slice(0, 8);
    if (players !== undefined) made.players = players;
    if (handles.length) made.handles = handles;
  }
  return made;
}

// Write one row. `db` is an open handle: the caller owns the connection.
export async function keep(db, made, { user = null, verification = "player-reported" } = {}) {
  const events = db.collection("game-events");
  await ensureIndexes(events);
  await events.insertOne({ ...made, user, verification, when: new Date() });
}

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return respond(204, "");
  if (event.httpMethod !== "POST") return respond(405, { message: "Method Not Allowed" });
  let body;
  try {
    body = JSON.parse(event.body || "{}");
  } catch {
    return respond(400, { message: "Bad JSON." });
  }
  const judge = trusted(event.headers), made = row(body, { judge });
  if (!made) return respond(400, { message: "Need { game, kind } for a game on the roll, from whoever reports it." });

  let user = null;
  if (!judge) {
    try {
      user = await authorize(event.headers);
    } catch { /* A player with no account still counts. */ }
    // An anonymous machine is not a player. Answer 200, so it has nothing to retry.
    if (!user?.sub && looksAutomated(event.headers)) return respond(200, { ok: true, counted: false });
  }

  const database = await connect();
  try {
    await keep(database.db, made, { user: user?.sub || null, verification: judge ? "server-verified" : "player-reported" });
    return respond(200, { ok: true, counted: true });
  } finally {
    await database.disconnect();
  }
}
