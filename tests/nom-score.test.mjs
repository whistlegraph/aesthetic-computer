import assert from "node:assert/strict";
import { registerHooks } from "node:module";
import test from "node:test";

import {
  clearPoints,
  compareNomRuns,
  munchPoints,
  normalizeNomRun,
} from "../system/public/aesthetic.computer/lib/nom-score.mjs";

test("Nom correct-munch points reward a combo", () => {
  assert.equal(munchPoints(1), 100);
  assert.equal(munchPoints(4), 175);
});

test("Nom level-clear points reward level and remaining beats", () => {
  assert.equal(clearPoints(1, 0), 250);
  assert.equal(clearPoints(3, 7), 820);
});

test("Nom run validation accepts bounded integers only", () => {
  assert.deepEqual(normalizeNomRun({ score: "425", level: 2, correct: 3 }), {
    score: 425,
    level: 2,
    correct: 3,
  });
  assert.equal(normalizeNomRun({ score: -1, level: 2, correct: 3 }), null);
  assert.equal(normalizeNomRun({ score: 10, level: 0, correct: 3 }), null);
  for (const field of ["score", "level", "correct"]) {
    for (const value of [false, true, "", " ", "1e6", "3.0", "0x12", 7.2, [12], {}, Infinity]) {
      assert.equal(normalizeNomRun({ score: 1, [field]: value }), null);
    }
  }
  assert.equal(normalizeNomRun({ score: null }), null);
  assert.deepEqual(normalizeNomRun({ score: 42, verification: "verified", rank: 1 }),
    { score: 42, level: 1, correct: 0 });
});

// Exercise the HTTP handler offline. Only its two backend imports use
// these fixtures, so an invalid submission must never open a database.
const stored = new Map();
let connections = 0;
export const authorize = async headers => headers?.account ? { sub: headers.account } : null;
export const getHandleOrEmail = async sub => sub === "visitor" ? null : "@ice";
export async function connect() {
  connections++;
  const scores = {
    async createIndex() {},
    async findOne({ game }) { return stored.get(game); },
    async updateOne({ game, user }, { $set }) {
      assert.equal(user, "ice");
      stored.set(game, $set);
    },
    find({ game }) {
      return { sort() { return this; }, limit() { return this; }, toArray: async () => [stored.get(game)] };
    },
  };
  return { db: { collection: name => name === "nom-scores" ? scores : { findOne: async () => null } },
    async disconnect() {} };
}

test("Nom assigns the rank and result label on both reads and writes for every game", async () => {
  const url = new URL("../system/netlify/functions/nom-scores.mjs", import.meta.url).href;
  const hooks = registerHooks({ resolve(specifier, context, next) {
    if (context.parentURL === url && ["../../backend/authorization.mjs", "../../backend/database.mjs"].includes(specifier))
      return next(import.meta.url, context);
    return next(specifier, context);
  } });
  const { handler } = await import(url).finally(() => hooks.deregister());
  for (const invalid of [null, [], { score: null }, { score: 3, game: ["dannom"] }, { score: 7.4 }, { score: 5, game: "rocket" }]) {
    const response = await handler({ httpMethod: "POST", body: JSON.stringify(invalid) });
    assert.equal(response.statusCode, 400);
  }
  const post = (body, account) => handler({ httpMethod: "POST", body: JSON.stringify(body), headers: { account } });
  const parfait = { game: "purrfait", level: 20, correct: 14 };
  for (const score of [33, 126])
    assert.equal((await post({ ...parfait, score }, "ice")).statusCode, 400);
  assert.equal((await post({ ...parfait, score: 50, correct: 21 }, "ice")).statusCode, 400);
  assert.equal(connections, 0);
  assert.equal((await post({ score: 5 })).statusCode, 401);
  assert.equal((await post({ score: 5 }, "visitor")).statusCode, 403);
  for (const game of ["numbnom", "engnom", "mexinom", "dannom", "rusnom", "catnom", "notenom", "artnom", "numrank", "kokazo", "purrfait"]) {
    const run = game === "purrfait" ? { level: 19, correct: 15 } : {};
    const response = await post({ game, ...run, score: "125", user: "guest", handle: "@a", rank: 3, verification: "server-verified" }, "ice");
    assert.equal(response.statusCode, 200);
    const saved = JSON.parse(response.body);
    assert.equal(saved.verification, "player-reported");
    assert.equal(saved.run.verification, saved.verification);
    assert.equal(saved.run.rank, 1);
    assert.equal(saved.run.handle, "@ice");
    assert.equal(saved.run.score, 125);
    assert.ok(!("user" in saved.run));
    assert.equal(stored.get(game).user, "ice");
    assert.ok(!("verification" in stored.get(game)));
    stored.get(game).verification = "server-verified"; // Even a mislabeled older row.
    const best = JSON.parse((await post({ game, level: 5, score: 5 }, "ice")).body);
    assert.equal(best.improved, false);
    assert.deepEqual(best.run, saved.run);
    const board = await handler({ httpMethod: "GET", queryStringParameters: { game } });
    assert.deepEqual(JSON.parse(board.body), { game, verification: "player-reported", scores: [saved.run] });
  }
  const tied = { ...parfait, score: 125 };
  assert.equal((await post(tied)).statusCode, 401);
  assert.equal((await post(tied, "visitor")).statusCode, 403);
  const higher = JSON.parse((await post(tied, "ice")).body);
  assert.equal(higher.improved, true);
  assert.equal(higher.run.level, 20);
  assert.equal(higher.run.correct, 14);
  assert.equal(stored.get("kokazo").level, 1);
});

test("Nom run ordering resolves score, level, correct, then first achievement", () => {
  const base = { score: 1000, level: 3, correct: 12, when: "2026-08-07T01:00:00Z" };
  assert.ok(compareNomRuns({ ...base, score: 1001 }, base) > 0);
  assert.ok(compareNomRuns({ ...base, level: 4 }, base) > 0);
  assert.ok(compareNomRuns({ ...base, correct: 13 }, base) > 0);
  assert.ok(compareNomRuns({ ...base, when: "2026-08-07T00:00:00Z" }, base) > 0);
});

// A catching game, a survival run — anything whose whole result is a number —
// ranks on the same ladder without inventing a level or a correct count.
test("a score-only run ranks without levels or correct answers", () => {
  assert.deepEqual(normalizeNomRun({ score: 42 }), { score: 42, level: 1, correct: 0 });
  assert.deepEqual(normalizeNomRun({ score: 0 }), { score: 0, level: 1, correct: 0 });

  // A field that is actually sent is still checked, so the old errors stand.
  assert.equal(normalizeNomRun({ score: 10, level: 0 }), null);
  assert.equal(normalizeNomRun({ score: 10, correct: -1 }), null);
  assert.equal(normalizeNomRun({ score: "nope" }), null);

  // And such runs still order against each other by score alone.
  const a = normalizeNomRun({ score: 12 });
  const b = normalizeNomRun({ score: 9 });
  assert.ok(compareNomRuns(a, b) > 0);
  assert.ok(compareNomRuns(a, null) > 0, "a first run always beats no run");
});
