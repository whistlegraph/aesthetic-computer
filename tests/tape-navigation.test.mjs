import assert from "node:assert/strict";
import test from "node:test";
import { setImmediate } from "node:timers/promises";
import { boot, leave, meta } from "../system/public/aesthetic.computer/disks/video.mjs";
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
