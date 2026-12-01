import assert from "node:assert/strict";
import test from "node:test";
import { setImmediate } from "node:timers/promises";
import { act, boot, leave, meta, paint, receive } from "../system/public/aesthetic.computer/disks/video.mjs";
import { parse } from "../system/public/aesthetic.computer/lib/parse.mjs";

test("a late tape lookup cannot replace the tape that opened after it", async t => {
  const location = new URL("https://aesthetic.computer");
  const originalLocation = globalThis.location;
  globalThis.location = location;
  t.after(() => {
    if (originalLocation === undefined) delete globalThis.location;
    else globalThis.location = originalLocation;
  });

  const playback = [];
  const api = {
    gizmo: { EllipsisTicker: class {} },
    rec: {},
    wipe() {},
    notice: assert.fail,
    send(message) {
      if (message.type === "tape:play-mp4") playback.push(message.content.code);
    },
  };
  let finishFirst;
  const first = new Promise(resolve => { finishFirst = resolve; });
  t.mock.method(globalThis, "fetch", async url => ({
    ok: true,
    json: () => url.endsWith("=3nm") ? first : { kind: "mp4" },
  }));

  const open = slug => boot({ ...api, ...parse(slug, location) });
  t.after(() => leave(api));
  open("!3nm");
  await setImmediate();
  leave(api);
  open("!hso");
  await setImmediate();
  finishFirst({ kind: "mp4" });
  await setImmediate();
  assert.deepEqual(playback, ["hso"]);
});

test("direct and prompt tape addresses put the code in the tab title", () => {
  const location = new URL("https://aesthetic.computer");
  for (const slug of ["!hso", "video~!hso"]) {
    assert.equal(meta(parse(slug, location)).title, "!hso");
  }
  assert.equal(meta(parse("video", location)), undefined);
});

test("MP4 drags seek and taps toggle playback", t => {
  const sent = [];
  const api = { screen: { width: 101, height: 100 }, rec: {}, sound: {}, send: m => sent.push(m) };
  const event = (type, x, y, pointer = 1) => ({ type, x, y, pointer, is: name => type === name });
  const input = (...args) => act({ ...api, event: event(...args) });
  receive(event("tape:mp4-ready"));
  t.after(() => leave(api));

  input("touch", 20, 30);
  input("draw", 75, 30);
  input("lift", 10, 30, 2); // A second finger cannot end the drag.
  input("draw", 25, 30);
  input("lift", 24, 30);
  assert.deepEqual(sent.splice(0).map(m => [m.type, m.content.progress, m.content.scrubEnd]), [
    ["recorder:present:seek", 0.75, false],
    ["recorder:present:seek", 0.25, false],
    ["recorder:present:seek", 0.24, true],
  ]);

  let track;
  paint({
    ...api, wipe() {},
    ink: color => ({ box(x, y, w) { if (color === 100) track = { x, y, w }; } }),
    ui: { TextButton: class { width = 25; height = 14; paint() {} reposition() {} act() {} } },
  });
  input("touch", track.x + (track.w - 1) / 2, track.y + 4); // The hit area extends past the ink.
  input("ui:cancel-interactions");
  assert.deepEqual(sent.splice(0).map(m => [m.content.progress, m.content.scrubEnd]), [
    [0.5, false], [0.5, true],
  ]);
  input("touch", 20, 30);
  input("draw", 21, 30);
  input("lift", 21, 30);
  assert.deepEqual(sent, [{ type: "tape:toggle-play-mp4" }]);
});
