import test from "node:test";
import assert from "node:assert/strict";
import { due, playUrl, soundReserve } from "./roblox-camera.mjs";

test("the play address takes only a place number", () => {
  assert.equal(playUrl("114111220391730"), "https://play.roblox.com/games/start?placeId=114111220391730");
  assert.match(playUrl(""), /placeId=\d+$/); // the raX place, from its title file
  assert.throws(() => playUrl("1&launchData=x"));
});

test("a late page gets silence and sound keeps its order", () => {
  const sound = soundReserve();
  sound.push(Buffer.from([1, 2, 3, 4, 5, 6, 7, 8]));
  assert.deepEqual([...sound.take(4)], [1, 2, 3, 4]);
  assert.deepEqual([...sound.take(8)], [5, 6, 7, 8, 0, 0, 0, 0]);
  assert.equal(sound.size, 0);
});

test("a page that ran ahead loses its oldest sound, in whole pieces", () => {
  const sound = soundReserve(8);
  for (const n of [1, 2, 3]) sound.push(Buffer.alloc(4, n));
  assert.equal(sound.size, 8);
  assert.deepEqual([...sound.take(8)], [2, 2, 2, 2, 3, 3, 3, 3]);
});

test("pictures and samples follow the clock", () => {
  assert.equal(due(1000, 30, 0), 30);
  assert.equal(due(1000, 30, 29), 1);
  assert.equal(due(10, 30, 0), 0);
  assert.equal(due(500, 48000, 30000), 0);
});
