import { test } from "node:test";
import assert from "node:assert/strict";
import * as apps from "../public/aesthetic.computer/disks/apps.mjs";

function directory(width, height) {
  apps.boot();
  const jumps = [], labels = [];
  const pen = {
    box() { return this; },
    write(label, { x, y }) { labels.push({ label, x, y }); },
  };
  function paint() {
    labels.length = 0;
    apps.paint({ screen: { width, height }, ink: () => pen, wipe() {} });
  }
  function send(type, x, y) {
    apps.act({ event: { is: name => name === type, x, y }, jump: link => jumps.push(link), needsPaint: paint });
  }
  function tap({ x, y }) {
    send("touch", x, y);
    send("lift", x, y);
  }
  paint();
  return { jumps, labels, send, tap };
}

test("all 16 app options and the back button have distinct destinations", () => {
  const { jumps, labels, tap } = directory(400, 255);
  assert.equal(labels.length, 17);
  for (const label of [...labels]) tap(label);
  assert.equal(new Set(jumps).size, 17);
  assert.equal(jumps[0], "desktop");
  assert.match(jumps[1], /tree\/main\/apple$/);
  assert.match(jumps[2], /apps.apple.com\/app\/id6450940883$/);
  assert.equal(jumps[4], "os");
  assert.match(jumps[6], /app=aesel&latest=mac$/);
  assert.match(jumps[7], /app=aesel&latest=windows$/);
  assert.equal(jumps[8], "out:https://aesel.app/#install");
  assert.match(jumps[9], /apple\/aesel$/);
  assert.equal(jumps.at(-1), "prompt");
});

test("dragging a phone list never activates the app under the finger", () => {
  const { send, jumps, tap, labels } = directory(160, 220);
  send("touch", 60, 188);
  send("draw", 60, 20);
  send("lift", 60, 20);
  assert.deepEqual(jumps, []);
  send("scroll", 0, 1000);
  tap(labels.find(({ label }) => label === "Choir"));
  assert.match(jumps[0], /id6822165424$/);
  tap(labels.at(-1));
  assert.equal(jumps[1], "prompt");
});

test("arrow navigation reveals offscreen apps and Enter follows the selection", () => {
  const { send, jumps } = directory(190, 100);
  for (let i = 0; i < 7; i++) send("keyboard:down:arrowdown");
  send("keyboard:down:enter");
  send("keyboard:down:escape");
  assert.match(jumps[0], /latest=mac$/);
  assert.equal(jumps[1], "prompt");
});
