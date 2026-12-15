import { test } from "node:test";
import assert from "node:assert/strict";
import * as apps from "../public/aesthetic.computer/disks/apps.mjs";

function directory(width, height, display) {
  apps.boot();
  const jumps = [], labels = [];
  const pen = {
    box() { return this; },
    write(label, { x, y }) { labels.push({ label, x, y }); },
  };
  function paint() {
    labels.length = 0;
    apps.paint({ screen: { width, height }, display, ink: () => pen, wipe() {} });
  }
  function send(type, x, y) {
    apps.act({ event: { is: name => name === type, x, y }, jump: link => jumps.push(link), needsPaint: paint });
  }
  function tap({ x, y }) {
    send("touch", x, y);
    send("lift", x, y);
  }
  paint();
  function resize(w, h) {
    width = w;
    height = h;
    send("reframed");
  }
  return { jumps, labels, send, tap, resize };
}

test("the 16 apps have distinct destinations and the runtime owns the HUD", () => {
  const { jumps, labels, tap } = directory(400, 255);
  assert.ok(!apps.nohud);
  assert.equal(labels.length, 16);
  assert.ok(labels.every(({ label, y }) => label !== "apps" && y >= 33));
  for (const label of [...labels]) tap(label);
  assert.equal(new Set(jumps).size, 16);
  assert.equal(jumps[0], "desktop");
  assert.match(jumps[1], /tree\/main\/apple$/);
  assert.match(jumps[2], /apps.apple.com\/app\/id6450940883$/);
  assert.equal(jumps[4], "os");
  assert.match(jumps[6], /app=aesel&latest=mac$/);
  assert.match(jumps[7], /app=aesel&latest=windows$/);
  assert.equal(jumps[8], "out:https://aesel.app/#install");
  assert.match(jumps[9], /apple\/aesel$/);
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
  tap({ x: 12, y: 10 });
  assert.equal(jumps.length, 1);
});

test("arrow navigation reveals offscreen apps and Enter follows the selection", () => {
  const { send, jumps } = directory(190, 100);
  for (let i = 0; i < 7; i++) send("keyboard:down:arrowdown");
  send("keyboard:down:enter");
  send("keyboard:down:escape");
  assert.match(jumps[0], /latest=mac$/);
  assert.equal(jumps[1], "prompt");
});

test("the grid reflows with the viewport and leaves the HUD and safe areas free", () => {
  const { labels, resize, tap, jumps } = directory(195, 422);
  assert.equal(labels.length, 16);
  assert.equal(new Set(labels.map(label => label.x)).size, 1);
  resize(400, 255);
  assert.equal(new Set(labels.map(label => label.x)).size, 2);
  resize(600, 375);
  assert.equal(new Set(labels.map(label => label.y)).size, 4);
  tap(labels[6]);
  assert.match(jumps[0], /latest=mac$/);
  resize(720, 450);
  tap({ x: 90, y: 80 });
  tap({ x: 630, y: 380 });
  assert.equal(jumps[1], "desktop");
  assert.match(jumps[2], /id6822165424$/);
  const phone = directory(180, 360, { safeTop: 20, safeBottom: 12 });
  phone.tap({ x: 25, y: 40 });
  phone.tap({ x: 25, y: 350 });
  assert.deepEqual(phone.jumps, []);
  phone.tap(phone.labels[0]);
  assert.deepEqual(phone.jumps, ["desktop"]);
});
