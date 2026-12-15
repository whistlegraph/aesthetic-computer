import assert from "node:assert/strict";
import { existsSync, readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import { CELL, TICK_MS, createBuildTicker } from "../src/build-ticker.mjs";
import { renderFrame, headerAction } from "../src/render.mjs";

const here = dirname(fileURLToPath(import.meta.url));
const note = { hash: "6a24e31", date: new Date(Date.now() - 3600e3).toISOString(), author: "Jeffrey Alan Scudder", message: "aesel 0.8.117: 💬 stands right", today: 19 };
const words = (cells) => cells.map((cell) => cell?.ch || " ").join("");

test("the vendored release badge is the site's own, byte for byte", (t) => {
  const lib = join(here, "../../system/public/aesthetic.computer/lib");
  if (!existsSync(lib)) return t.skip("no site library beside this aesel");
  for (const name of ["release-badge.mjs", "chunky-font.mjs"])
    assert.equal(readFileSync(join(here, "../src/shared", name), "utf8"), readFileSync(join(lib, name), "utf8"), `${name}: copy it over again`);
});

test("the ticker rests on the hash, then scrolls the commit's words through the hash's width", () => {
  const cells = createBuildTicker();
  const rest = cells("6a24e31", note, 1000);
  assert.equal(words(rest), "6a24e31");
  assert.equal(new Set(rest.map((cell) => cell.rgb.join())).size > 1, true, "the hash is shaded letter by letter");
  assert.equal(words(cells("6a24e31", note, 1000 + 1700)), "6a24e31", "it holds still through the pause");
  const seen = new Set();
  for (let time = 1000 + 1800; time < 1000 + 60000; time += TICK_MS) {
    const row = cells("6a24e31", note, time);
    assert.equal(row.length, 7);
    seen.add(words(row));
  }
  const all = [...seen].join("|");
  for (const part of ["19 toda", "1h ago", "@jeffre", "0.8.117", "6a24e31"]) assert.match(all, new RegExp(part.replace(".", "\\.")), part);
  assert.equal(CELL * 75, TICK_MS);
});

test("with no words for this hash the hash stands still", () => {
  const cells = createBuildTicker();
  for (const time of [0, 5000, 50000]) assert.equal(words(cells("6a24e31", { ...note, hash: "0000000" }, time)), "6a24e31");
  for (const time of [0, 5000, 50000]) assert.equal(words(cells("abc1234", null, time)), "abc1234");
});

test("the status bar wears the ticker at the hash's width, with 💬 to its left", () => {
  const chat = { open: false, messages: [], draft: "", room: "clock", notice: "" };
  const state = { chat, eggName: "finch", entries: [], input: "", account: "@me", model: "glm", profile: { name: "pro" }, buildCommit: "6a24e31", buildNote: note, nowMs: 5_000_000 };
  const bar = () => renderFrame(state, 80, 16, false).split("\n")[15];
  assert.match(bar(), /^ @me · glm · ♪\s+📬 Mail  💬 Laer-Klokken 6a24e31 $/);
  assert.equal(state.buildTicking, true);
  const at = bar().indexOf("💬") + 1;
  assert.equal(headerAction(state, 80, 16, at + 1, 16), "messages");
  state.nowMs += 1800 + TICK_MS * 30;
  const later = bar();
  assert.equal(later.length, bar().length);
  assert.doesNotMatch(later, /6a24e31 $/, "the words have scrolled in");
  assert.match(later, /💬 Laer-Klokken .{7} $/u);
  // A wide glyph in the subject never widens the slot.
  for (let step = 0; step < 200; step++) { state.nowMs += TICK_MS; assert.doesNotMatch(bar().slice(-9), /💬/); }
  // No words (an older install): the hash and its age, as before.
  const plain = { ...state, buildNote: undefined, buildUpdatedAt: new Date(Date.now() - 120e3).toISOString() };
  assert.match(renderFrame(plain, 80, 16, false).split("\n")[15], /6a24e31 · updated 2m ago $/);
  assert.equal(plain.buildTicking, false);
});
