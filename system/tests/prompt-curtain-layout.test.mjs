import assert from "node:assert/strict";
import test from "node:test";
import { createPack, placeMarker } from "../public/aesthetic.computer/lib/hud-pack.mjs";
import * as angel from "../public/aesthetic.computer/lib/december-baby.mjs";

test("the angel follows current guide tags and keeps its moving letters and shadows clear", t => {
  let now = 0;
  t.mock.method(performance, "now", () => now);
  for (const [width, height] of [[108, 120], [248, 207], [192, 360], [640, 560]]) {
    const pack = createPack(width, height);
    const badge = { x: width - 42, y: 6, w: 36, h: 11 };
    pack.claim("badge", badge, "release notes");
    pack.claim("meter", { x: width - 54, y: 20, w: 50, h: 53 });
    pack.claim("fold", { x: width - 32, y: height - 32, w: 32, h: 32 });
    pack.claim("profile", { x: 4, y: height - 22, w: 62, h: 16 }, "your handle");
    let text = "";
    const pen = {
      box() { return pen; },
      write(ch, { x, y }) {
        assert.ok(x >= 0 && y >= 0 && x + 4 <= width && y + 7 <= height);
        for (const r of pack.taken) {
          assert.ok(x + 4 <= r.x || x >= r.x + r.w || y + 7 <= r.y || y >= r.y + r.h, r.id);
        }
        text += ch;
      },
    };
    const api = { screen: { width, height }, ink: () => pen, box() {}, send() {},
      text: { box: () => ({ box: { width: 4 } }) } };
    function frame() { text = ""; angel.paint(api, pack.taken, badge); }
    angel.rest(api);
    frame();
    for (let step = 0; step < 25; step++) { now += 100; frame(); }
    assert.equal(text, "rreelleeaasseennootteess"); // Each glyph and its shadow.
    pack.taken.shift(); // The badge disappeared; the meter is only an obstacle.
    frame();
    now += 2400;
    frame();
    assert.equal(text, "yyoouurrhhaannddllee");
    assert.ok(placeMarker(width, height, { ...badge, y: height - 12 }, pack.taken));
  }
});
