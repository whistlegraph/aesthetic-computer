// The roll of games (lib/games.mjs) and the pieces that say they are games
// agree with each other, as GAMES.md asks.
import assert from "node:assert/strict";
import { readdirSync, readFileSync, existsSync } from "node:fs";
import { test } from "node:test";
import { at, depth, games, held, named, reported } from "../public/aesthetic.computer/lib/games.mjs";

const disks = new URL("../public/aesthetic.computer/disks/", import.meta.url);
const says = (name) => /genre:\s*"game"/.test(readFileSync(new URL(`${name}.mjs`, disks), "utf8"));

test("the roll is one line a game, each held by a game on the roll", () => {
  assert.equal(new Set(games.map((g) => g.name)).size, games.length, "a name is on the roll twice");
  for (const game of games) {
    if (game.in) assert.ok(named(game.in), `${game.name} is in ${game.in}, which is not on the roll`);
    assert.ok(game.ends || games.some((g) => g.in === game.name), `${game.name} neither ends nor holds a game`);
    assert.ok(["win", "score", "match", undefined].includes(game.ends), `${game.name} ends in ${game.ends}`);
  }
  assert.equal(depth(named("pearl")), 2);
  assert.equal(at(named("raxball")), "rax raxball");
});

test("a piece that says it is a game is on the roll", () => {
  for (const file of readdirSync(disks).filter((f) => f.endsWith(".mjs"))) {
    const name = file.slice(0, -4);
    if (name !== "games" && says(name)) assert.ok(named(name), `${name} says genre "game" and is not on the roll`);
  }
});

test("a game whose results the player reports is a piece that says so", () => {
  for (const game of games.filter((g) => reported(g.name))) {
    assert.ok(existsSync(new URL(`${game.name}.mjs`, disks)), `${game.name} has no piece`);
    assert.ok(says(game.name), `${game.name} reports results and does not say genre "game"`);
  }
  assert.equal(reported("rax"), false);
  assert.equal(reported("no-such-game"), false);
});

test("a game on the roll that starts at its own name has a piece", () => {
  for (const game of games.filter((g) => !g.at && !g.out))
    assert.ok(existsSync(new URL(`${game.name}.mjs`, disks)), `${game.name} is on the roll and has no piece`);
});

test("a game played elsewhere has an address there, a judge there, a picture here, and no report here", () => {
  const away = games.filter((g) => g.out && g.ends);
  assert.ok(away.length, "none on the roll");
  for (const game of away) {
    assert.match(game.out, /^https:\/\//, `${game.name} goes out to ${game.out}`);
    assert.ok(game.judge && game.ends, `${game.name} names no judge, or no end`);
    assert.equal(reported(game.name), false, `${game.name} would be reported from a page`);
    assert.ok(existsSync(new URL(`../assets/games/${game.name}.png`, disks)), `${game.name} has no picture`);
  }
});

test("a game that holds games names the ones a board adds up", () => {
  assert.deepEqual(held("sea"), ["pearl", "float", "squirt", "catch", "shy"]);
  for (const set of ["meadow", "sea", "space", "spooky"]) assert.ok(held(set).every((name) => held("1buts").includes(name)), `${set} is inside 1buts`);
  assert.ok(held("1buts").every(reported), "only games whose results are kept");
  assert.deepEqual(held("ringer"), [], "a game that holds none");
  assert.deepEqual(held("no-such-game"), []);
});

test("telemetry keeps a closed roll, and a judged game's result is its judge's to tell", async () => {
  const { row } = await import("../netlify/functions/game-events.mjs");
  assert.deepEqual(row({ game: "games", kind: "play", from: "prompt" }), { game: "games", kind: "play", from: "prompt" });
  assert.deepEqual(row({ game: "ringer", kind: "play", from: "elsewhere" }), { game: "ringer", kind: "play", in: "meadow" });
  assert.equal(row({ game: "no-such-game", kind: "play" }), null);
  assert.equal(row({ game: "ringer", kind: "result", won: true }), null, "a won-or-lost game reports through game-results");
  assert.equal(row({ game: "ringer", kind: "result", won: true, ms: 5000 }, { reporting: true }).ms, 5000);
  assert.equal(row({ game: "raxball", kind: "result", how: "verified" }), null, "a page cannot end a scheme");
  assert.equal(row({ game: "raxball", kind: "result", how: "verified", players: 2 }, { judge: true }).how, "verified");
  assert.equal(row({ game: "ringer", kind: "play" }, { judge: true }), null, "a judge tells only its own games");
  assert.equal(row({ game: "games", kind: "result", won: true }), null, "the list has no result");
});

test("every game a rax judge names is on the roll", async () => {
  const { ROLL } = await import("../../rax/game-events.mjs");
  const { games: judged } = await import("../../rax/fair-play.mjs");
  for (const game of Object.keys(judged)) assert.equal(named(ROLL[game])?.judge, "rax", `${game} has no line on the roll`);
});
