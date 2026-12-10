// 🛸 The RAX cockpit (src/rax-cockpit.mjs): what a typed line means, and the screen it draws.
import assert from "node:assert/strict";
import test from "node:test";
import { parseCommand, compassTape, cockpitRows } from "../src/rax-cockpit.mjs";

test("all in-world requests go to inference with the original words", () => {
  for (const ask of ["go to the trampoline", "turn left", "jump", "say Hello!", "scan", "find me something to ride"]) {
    assert.deepEqual(parseCommand(ask), { kind: "pilot", ask });
  }
  assert.equal(parseCommand("bye").kind, "exit");
  assert.equal(parseCommand("help").kind, "help");
  assert.equal(parseCommand("   "), null);
});

test("the compass tape puts north under the marker when facing north", () => {
  const tape = compassTape(0, 41);
  assert.equal(tape.length, 41);
  assert.equal(tape[20], "N");
  assert.ok(tape.includes("E") && tape.includes("W"));
  assert.equal(compassTape(90, 41)[20], "E");
});

test("the cockpit fills the screen exactly, at any size, flying or not", () => {
  const strip = (s) => s.replace(/\x1b\[[0-9;]*m/g, "");
  const views = [
    { status: "connecting", log: [] },
    { status: "flying", handle: "amy", place: "the plaza", room: "origin", busy: "pilot ▸ walk to",
      you: { x: 3.14, y: 1, z: -4, yaw: 45, health: 100, holding: null },
      nearby: [{ name: "trampoline", kind: "thing", distance: 12.04, where: "ahead to the left", compass: "north" }, { name: "@bo", kind: "person", distance: 3, where: "behind", compass: "south" }],
      log: Array.from({ length: 50 }, (_, i) => ({ text: `line ${i}`, tone: "ink" })), input: "go tram" },
  ];
  for (const view of views) for (const [w, h] of [[40, 12], [80, 24], [132, 40]]) {
    const rows = cockpitRows(view, w, h, true);
    assert.equal(rows.length, h, `${view.status} ${w}×${h}`);
    for (const row of rows) assert.equal([...strip(row)].length, w, `${view.status} ${w}×${h}: ${strip(row)}`);
  }
  const flying = cockpitRows(views[1], 80, 24, false).join("\n");
  assert.match(flying, /FLYING/);
  assert.match(flying, /HDG NE 045°/);
  assert.match(flying, /trampoline +12\.0 m/);
  assert.match(flying, /line 49/);
  assert.match(flying, /▸ go tram█/);
});
