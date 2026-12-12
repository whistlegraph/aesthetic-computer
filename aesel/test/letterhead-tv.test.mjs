// The welcome letterhead moves: the aesel is a television playing a KidLisp
// piece, and the donkey's ears, tail and legs keep the same clock.
import assert from "node:assert/strict";
import test from "node:test";
import { LETTERHEAD_FRAME_MS, LETTERHEAD_PACE, TILE, TV_SCREEN, tileThought, tilePixels } from "../src/mascot.mjs";
import { TV_CHANNEL } from "../src/tv-channel.mjs";
import { cleanText, letterheadMood, renderFrame } from "../src/render.mjs";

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

test("he sleeps while nothing is asked, thinks once a prompt is sent, and the set comes on with the work", () => {
  const idle = { busy: false, entries: [{ kind: "user", text: "hi" }] };
  assert.equal(letterheadMood(idle), "sleep");
  assert.equal(letterheadMood({ ...idle, busy: true, turnActivity: { feed: [], tools: new Set() } }), "think");
  assert.equal(letterheadMood({ ...idle, busy: true, turnActivity: { feed: [{}], tools: new Set() } }), "tv", "a tool running");
  assert.equal(letterheadMood({ busy: true, entries: [{ kind: "user", text: "hi" }, { kind: "assistant", text: "Sure" }] }), "tv", "the reply arriving");
  const asleep = tilePixels(0, "sleep");
  assert.equal(asleep[3][15], "X", "eye shut");
  assert.ok(screen(asleep) === screen(tilePixels(LETTERHEAD_PACE.sleep * 5, "sleep")), "the set stays off");
  assert.deepEqual([tileThought(0, "sleep"), tileThought(LETTERHEAD_PACE.sleep, "sleep")], [["z", " "], [" ", "Z"]], "a z bobbing");
  assert.equal(tilePixels(0, "think")[3][15], "E", "awake while thinking");
  assert.equal(tileThought(0, "tv"), null, "nothing over his head while the set is on");
  const state = { entries: [{ kind: "user", text: "hi" }], input: "", aeselVersion: "1.2.3", modelLabel: "m", workspace: "/tmp", status: "ready", letterheadMs: 0 };
  assert.match(cleanText(renderFrame({ ...state }, 80, 24, false)), /z/, "the z is on screen while he sleeps");
});

test("the wordmark drifts at rest and responds to the thread's activity", () => {
  const state = { entries: [{ kind: "user", text: "hi" }], input: "", status: "ready" };
  for (const useColor of [false, true]) {
    const title = extra => cleanText(renderFrame({ ...state, ...extra }, 80, 24, useColor));
    for (const [i, glyph] of [..."5S5S5"].entries()) {
      assert.ok(title({letterheadMs: i * 2400}).includes(`✦ AE${glyph}EL · Terminal User Interface`));
    }
    assert.ok(title({busy: true, letterheadMs: 2400}).includes("✦ AE5EL · Terminal User Interface"));
    assert.ok(title({busy: true, turnActivity: {feed: [{}]}}).includes("✦ AESEL · Terminal User Interface"));
  }
});

test("the door plays him while it waits, over his own rows and nowhere else", async () => {
  const { requireAccountEntry } = await import("../src/account-entry.mjs");
  const writes = [];
  const output = { isTTY: true, columns: 100, rows: 40, write: (text) => { writes.push(String(text)); return true; } };
  const session = { requireAccount: async () => { throw Object.assign(new Error("signed out"), { code: "signed-out" }); } };
  const done = await requireAccountEntry(session, { output, env: { COLORTERM: "truecolor" }, version: "1.2.3", question: () => new Promise((resolve) => setTimeout(() => resolve("q"), 3 * LETTERHEAD_FRAME_MS + 60)) });
  assert.equal(done, false);
  // A terminal small enough to follow: lines, the cursor, save and restore, up and down.
  const screen = [[]];
  let y = 0, x = 0, saved = [0, 0];
  for (const text of writes) {
    for (const [, esc, ch] of text.matchAll(/(\x1b(?:\[[0-9;]*[A-Za-z]|[78]))|([^\x1b])/gsu)) {
      if (esc === "\x1b7") saved = [y, x];
      else if (esc === "\x1b8") [y, x] = saved;
      else if (esc && /A$/.test(esc)) y -= Number(esc.slice(2, -1) || 1);
      else if (esc && /B$/.test(esc)) y += Number(esc.slice(2, -1) || 1);
      else if (esc) continue;
      else if (ch === "\n") { y += 1; x = 0; }
      else if (ch === "\r") x = 0;
      else { (screen[y] ||= [])[x] = ch; x += 1; }
      assert.ok(y >= 0, "never above the screen");
    }
  }
  const frames = writes.filter((text) => text.startsWith("\x1b7"));
  assert.ok(frames.length >= 2, `it played (${frames.length} frames)`);
  const lines = screen.map((row) => (row || []).map((ch) => ch ?? " ").join(""));
  const top = lines.findIndex((line) => /AE5EL/.test(line)) - 1;
  assert.ok(top >= 0);
  assert.match(lines[top + 1], /✦ AE5EL · Terminal User Interface/, "the words beside him are untouched");
  assert.match(lines.slice(top + 5).join("\n"), /Enter/, "the keys are still under him");
  assert.equal(lines.slice(0, top).join("").trim(), "", "nothing drawn above him");
});
