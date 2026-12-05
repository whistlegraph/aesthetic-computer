import { test } from "node:test";
import assert from "node:assert/strict";
import { parseSource, sourceFrame } from "../../../rax/object-language.mjs";
import { geometry } from "../../../rax/objects.mjs";
import {
  drawDraft,
  kinds,
  objectSource,
  parseDraft,
  starter,
} from "./rax-assets.mjs";

test("both native drafts open in Rax and fit within a widescreen preview", () => {
  for (const kind of kinds) {
    const draft = parseDraft(JSON.stringify(starter(kind)));
    const exported = parseSource(objectSource(draft));
    assert.equal(exported.name, draft.name);
    assert.equal(sourceFrame(exported).boxes.length, draft.boxes.length);
    assert.equal(geometry(draft).boxes.length, draft.boxes.length);
    let spans = 0;
    drawDraft(
      {
        ink() {},
        line(x, y, right, bottom) {
          assert.ok(
            x >= 0 &&
              x <= right &&
              right < 160 &&
              y === bottom &&
              y >= 0 &&
              y < 90,
          );
          spans++;
        },
      },
      draft,
      160,
      90,
    );
    assert.ok(spans > 50);
  }
});

test("an unusable shape cannot replace a draft or select another Rax object format", () => {
  const d = starter("enemy");
  assert.deepEqual(
    parseDraft(
      JSON.stringify({
        ...d,
        format: "unexpected",
        motion: { type: "invalid" },
      }),
    ),
    d,
  );
  for (const bad of [
    { ...d, name: "🔥" },
    { ...d, boxes: [] },
    { ...d, boxes: [{ ...d.boxes[0], w: 0 }] },
  ]) {
    assert.throws(() => parseDraft(JSON.stringify(bad)));
  }
});

test("Origin combines seat handles and current spectator drone positions without keeping departed actors", async () => {
  const { originState, hearOrigin, originActors } =
    await import("./rax-origin.mjs");
  const state = originState();
  const feed = (message, at = 1000) =>
    hearOrigin(state, JSON.stringify(message), at);
  feed({ type: "snapshot", tick: 5, players: [{ x: 0, z: 0, alive: true }] });
  feed({ type: "presence", members: [{ seat: 0, handle: "pilot" }] });
  feed({
    type: "beyond",
    drones: [["eye", "wisp @pilot", 2, 3, -1, 90, null, 0, "origin"]],
  });
  assert.deepEqual(
    originActors(state, 1200).map((a) => [a.name, a.x, a.z]),
    [
      ["@pilot", 0, 0],
      ["wisp @pilot", 2, -1],
    ],
  );
  feed({ type: "beyond", drones: [] }, 1300);
  assert.deepEqual(
    originActors(state, 1300).map((a) => a.name),
    ["@pilot"],
  );
  assert.deepEqual(originActors(state, 4000), []);
});

test("native room draws shared symbols and switches its colour-coded coordinates to the drone", async () => {
  const viewer = await import("../pieces/rax.mjs");
  const { AXIS, SYMBOL_INKS } = await import("../../../rax/symbols.mjs");
  const messages = [
    { type: "snapshot", tick: 77, players: [{ x: 1, y: 1.7, z: 2 }] },
    { type: "presence", members: [{ seat: 0, handle: "pilot" }] },
    {
      type: "beyond",
      drones: [["eye", "wisp", 3, 6, 7, 0, null, 0, "origin"]],
    },
  ].map((m) => JSON.stringify(m));
  let color,
    closed = false;
  const text = [],
    inks = [];
  const ws = {
    connect() {},
    close() {
      closed = true;
    },
    connected: true,
    messages,
  };
  const api = {
    system: {
      ws,
      readFile() {
        return null;
      },
      deleteFile() {},
      writeFile() {},
      fetchBinary() {},
    },
    screen: { width: 640, height: 360 },
    wipe() {},
    box() {},
    line() {},
    ink(r, g, b) {
      color = r * 65536 + g * 256 + b;
      inks.push(color);
    },
    write(word, options) {
      text.push([word, color, options.y]);
    },
  };
  viewer.boot(api);
  viewer.paint(api);
  assert.ok(text.some(([v, c, y]) => v === "1.7" && c === AXIS.y && y === 6));
  assert.ok(inks.includes(SYMBOL_INKS.t));
  viewer.act({ ...api, event: { is: () => true, key: "tab" } });
  text.length = 0;
  ws.messages = [];
  viewer.paint(api);
  for (const [word, ink] of [
    ["3.0", AXIS.x],
    ["6.0", AXIS.y],
    ["7.0", AXIS.z],
  ]) {
    assert.ok(text.some(([v, c, y]) => v === word && c === ink && y === 6));
  }
  viewer.leave();
  assert.ok(closed);
});
