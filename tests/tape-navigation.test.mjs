import assert from "node:assert/strict";
import test from "node:test";
import { setImmediate } from "node:timers/promises";
import { act, boot, leave, meta, paint, receive, sim } from "../system/public/aesthetic.computer/disks/video.mjs";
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

for (const params of [["!hso"], ["scrub", "sine"]]) {
  test(`${params.join(" ")} uses relative picture scratching and an absolute timeline`, async t => {
    const sent = [];
    const rec = {
      presenting: true, playing: true, presentProgress: 0.55,
      pause() { this.playing = false; },
      play() { this.playing = true; },
    };
    const ui = {
      TextButton: class { width = 25; height = 14; paint() {} reposition() {} act() {} },
      Button: class {
        box = {};
        act(event, handlers) {
          if (event.is("touch")) { this.down = true; handlers.down(); }
          if (event.is("draw") && this.down) handlers.scrub();
          if (event.is("lift") && this.down) { this.down = false; handlers.up(); }
        }
      },
    };
    const api = {
      params, rec, ui, screen: { width: 201, height: 100 }, sound: {},
      gizmo: { EllipsisTicker: class { sim() {} } }, wipe() {}, send: m => sent.push(m),
    };
    const location = globalThis.location;
    globalThis.location = new URL("https://aesthetic.computer");
    t.after(() => {
      leave(api);
      if (location === undefined) delete globalThis.location;
      else globalThis.location = location;
    });
    t.mock.method(globalThis, "fetch", async () => ({ ok: true, json: async () => ({ kind: "mp4" }) }));
    boot(api);
    await setImmediate();
    receive({ is: name => name === "tape:info-reply", content: { totalDuration: 8 } });
    let track;
    paint({
      ...api, api: { ui, text: { width: s => s.length * 5 } },
      ink: color => ({ write() {}, box(x, y, width) { if (color === 100) track = { x, y, width }; } }),
    });
    const input = (type, x, y, pointer = 1) =>
      act({ ...api, event: { type, x, y, pointer, is: name => type === name } });
    const seeks = () => sent.filter(m => m.type === "recorder:present:seek").map(m => m.content);
    input("touch", 90, 30);
    for (const x of [160, 60]) {
      input("draw", x, 30);
      sim(api);
      const last = seeks().at(-1);
      assert.equal(last.speedScrub, true);
      assert.ok(Math.abs(last.progress - (0.55 + (x - 90) / 201 * 1.75 / 8)) < 1e-9);
    }
    input("lift", 60, 30);
    sent.length = 0;
    const middle = track.x + (track.width - 1) / 2;
    input("touch", middle, track.y + 4);
    assert.equal(rec.playing, false);
    input("lift", track.x, track.y, 2);
    input("ui:cancel-interactions");
    assert.deepEqual(seeks(), [
      { progress: 0.5, scrubbing: true, scrubEnd: false },
      { progress: 0.5, scrubbing: false, scrubEnd: true },
    ]);
    assert.equal(rec.playing, true);
    rec.pause();
    input("touch", middle, track.y);
    input("lift", track.x, track.y);
    assert.equal(seeks().at(-1).progress, 0);
    assert.equal(rec.playing, false);
  });
}
