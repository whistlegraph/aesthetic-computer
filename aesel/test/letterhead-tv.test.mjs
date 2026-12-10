// The welcome letterhead moves: the easel is a television playing a KidLisp
// piece, and the donkey's ears, tail and legs keep the same clock.
import assert from "node:assert/strict";
import test from "node:test";
import { LETTERHEAD_FRAME_MS, TILE, TV_SCREEN, tilePixels } from "../src/mascot.mjs";
import { TV_CHANNEL } from "../src/tv-channel.mjs";
import { cleanText, renderFrame } from "../src/render.mjs";

const at = (tick) => tilePixels(tick * LETTERHEAD_FRAME_MS);
const screen = (grid) => grid.slice(TV_SCREEN.y, TV_SCREEN.y + TV_SCREEN.height).map((row) => JSON.stringify(row.slice(TV_SCREEN.x, TV_SCREEN.x + TV_SCREEN.width))).join("");

test("the television plays the channel's frames inside a frame that stays pink", () => {
  assert.equal(TV_CHANNEL.frames.length >= 2, true);
  assert.ok(TV_CHANNEL.frames.every((frame) => frame.length === TV_SCREEN.width * TV_SCREEN.height * 6 && /^[0-9a-f]+$/.test(frame)));
  const shown = new Set(Array.from({ length: TV_CHANNEL.frames.length }, (_, tick) => screen(at(tick))));
  assert.ok(shown.size > TV_CHANNEL.frames.length / 2, "the picture changes from frame to frame");
  assert.deepEqual(screen(at(0)), screen(at(TV_CHANNEL.frames.length)), "and loops");
  for (const tick of [0, 7, 20]) {
    const grid = at(tick);
    for (let y = TV_SCREEN.y - 1; y <= TV_SCREEN.y + TV_SCREEN.height; y++) {
      assert.equal(grid[y][TV_SCREEN.x - 1], "K");
      assert.equal(grid[y][TV_SCREEN.x + TV_SCREEN.width], "K");
    }
    assert.ok(grid[TV_SCREEN.y].slice(TV_SCREEN.x, TV_SCREEN.x + TV_SCREEN.width).every((p) => Array.isArray(p) && p.length === 3));
  }
});

test("his ears flap, his tail wags and his legs step", () => {
  const ears = (grid) => grid[0].slice(12, 18).join("");
  assert.notEqual(ears(at(0)), ears(at(1)), "ears back, then up");
  assert.equal(ears(at(1)), TILE[0].slice(12, 18), "up is how he stands at rest");
  const tail = (grid) => [4, 5, 6].map((y) => grid[y][2]).join("");
  assert.equal(new Set([0, 1, 2, 3].map((tick) => tail(at(tick)))).size, 3, "the tail sweeps through three places");
  const feet = (grid) => grid[8].slice(0, 20).join("");
  assert.notEqual(feet(at(0)), feet(at(3)), "a step every three frames");
  assert.equal(feet(at(0)), TILE[8].slice(0, 20));
});

test("the letterhead stands at rest until its clock ticks, then plays in colour", () => {
  const state = { entries: [{ kind: "user", text: "hi" }], input: "", aeselVersion: "1.2.3", modelLabel: "m", workspace: "/tmp", status: "ready" };
  const rest = renderFrame({ ...state }, 80, 24, true);
  assert.equal(rest, renderFrame({ ...state }, 80, 24, true), "the first frame is the same every time");
  const playing = renderFrame({ ...state, letterheadMs: 5 * LETTERHEAD_FRAME_MS }, 80, 24, true);
  assert.notEqual(playing, rest);
  const view = { ...state, letterheadMs: 0 };
  renderFrame(view, 80, 24, true);
  assert.ok(view.letterhead?.length, "the renderer says the letterhead is in view, so the tick keeps going");
});

test("the wordmark drifts at rest and responds to the thread's activity", () => {
  const state = { entries: [{ kind: "user", text: "hi" }], input: "", status: "ready" };
  for (const useColor of [false, true]) {
    const title = extra => cleanText(renderFrame({ ...state, ...extra }, 80, 24, useColor));
    for (const [i, glyph] of [..."5sSs5"].entries()) {
      assert.ok(title({letterheadMs: i * 24000}).includes(`Ae${glyph}eltui`));
    }
    assert.ok(title({busy: true, letterheadMs: 24000}).includes("Ae5eltui"));
    assert.ok(title({busy: true, turnActivity: {feed: [{}]}}).includes("AeSeltui"));
  }
});
