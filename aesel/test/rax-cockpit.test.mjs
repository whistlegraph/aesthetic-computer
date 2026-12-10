// 🛸 The RAX cockpit (src/rax-cockpit.mjs): what a typed line means, and the screen it draws.
import assert from "node:assert/strict";
import test from "node:test";
import { parseCommand, compassTape, cockpitRows } from "../src/rax-cockpit.mjs";

test("a few words are calls made at once; anything else goes to the pilot", () => {
  assert.deepEqual(parseCommand("go to the trampoline"), { kind: "call", verb: "walkTo", args: ["trampoline", { within: 1.5, seconds: 30 }], words: "go trampoline" });
  assert.deepEqual(parseCommand("walk north side").args[0], "north");
  assert.deepEqual(parseCommand("look north"), { kind: "call", verb: "look", args: [{ yaw: 0 }], words: "look north" });
  assert.deepEqual(parseCommand("look at the bike").args, ["bike"]);
  assert.deepEqual(parseCommand("say hello there").args, ["hello there"]);
  assert.deepEqual(parseCommand('"gg').args, ["gg"]);
  assert.equal(parseCommand("jump").verb, "jump");
  assert.equal(parseCommand("scan").verb, "describe");
  assert.deepEqual(parseCommand("forward 3").args, [{ fwd: 1, right: 0, seconds: 3 }]);
  assert.deepEqual(parseCommand("strafe left").args, [{ fwd: 0, right: -1, seconds: 1 }]);
  assert.deepEqual(parseCommand("turn left", { yaw: 10 }).args, [{ yaw: -80 }]);
  assert.deepEqual(parseCommand("look back", { yaw: 90 }).args, [{ yaw: -90 }]);
  assert.equal(parseCommand("turn left").kind, "pilot", "no heading yet: the pilot works it out");
  assert.deepEqual(parseCommand("find someone to talk to and wave"), { kind: "pilot", ask: "find someone to talk to and wave" });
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
