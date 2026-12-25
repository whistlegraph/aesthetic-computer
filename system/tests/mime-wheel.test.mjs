import assert from "node:assert/strict";
import test, { mock } from "node:test";
import { mimeWheel } from "../public/aesthetic.computer/lib/mime-wheel.mjs";

mock.timers.enable({ apis: ["setTimeout"] });
function rig() {
  const on = {}, log = [];
  globalThis.innerHeight = 800;
  globalThis.addEventListener = (type, f) => { on[type] = f; };
  // No document here: the module must not touch the page at all.
  const enable = mimeWheel(px => log.push(px), cancel => log.push(cancel ? "cancel" : "end"));
  const wheel = o => on.wheel({ deltaX: 0, deltaY: 0, deltaMode: 0, ...o });
  return { on, log, enable, wheel, wait: ms => mock.timers.tick(ms) };
}

test("deltas are travel, and a silence ends the gesture once", () => {
  const { log, enable, wheel, wait } = rig();
  wheel({ deltaY: 5 });
  assert.deepEqual(log, [], "off until enabled");
  enable(true);
  wheel({ deltaY: 32 }); wait(100); wheel({ deltaY: 42 }); wait(100);
  assert.deepEqual(log, [32, 42]);
  wait(100);
  assert.deepEqual(log, [32, 42, "end"]);
  wait(1000);
  assert.equal(log.length, 3);
});

test("lines and pages become pixels", () => {
  const { log, enable, wheel } = rig();
  enable(true);
  wheel({ deltaY: 3, deltaMode: 1 }); wheel({ deltaY: -1, deltaMode: 2 });
  assert.deepEqual(log, [48, -800]);
  enable(false);
});

test("pinch and sideways scrolls belong to someone else", () => {
  const { log, enable, wheel, wait } = rig();
  enable(true);
  wheel({ deltaY: 9, ctrlKey: true }); wheel({ deltaX: 20, deltaY: 3 }); wait(500);
  assert.deepEqual(log, []);
});

test("the coast after a lift ends the gesture and moves nothing", () => {
  const { log, enable, wheel, wait } = rig();
  enable(true);
  wheel({ deltaY: 10 }); wheel({ deltaY: 8, momentum: true }); wheel({ deltaY: 6, momentum: true }); wait(500);
  assert.deepEqual(log, [10, "end"]);
});

test("switching off or leaving the page cancels a held gesture, never an idle one", () => {
  const { on, log, enable, wheel, wait } = rig();
  enable(true);
  on.pagehide();
  wheel({ deltaY: 10 }); enable(false); wait(500);
  enable(true); wheel({ deltaY: 4 }); on.pagehide(); wait(500);
  assert.deepEqual(log, [10, "cancel", 4, "cancel"]);
});
