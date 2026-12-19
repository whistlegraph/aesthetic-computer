import test from "node:test";
import assert from "node:assert/strict";
import { cameraRoute, stageRecovery, hideCameraNotice } from "./live-recovery.mjs";

test("camera hides both streaks and multiline release notices without dropping neighboring fields", () => {
  for (const value of ["sheetOpen && !down ? streakNote : null", "release.note(now, ready)\n      ?? (ready ? streakNote : null)"]) {
    const source = `    wire: ${value},\n    cursor: sight,`;
    assert.equal(hideCameraNotice(source), `    offAirWire: ${value},\n    cursor: sight,`);
  }
  assert.throws(() => hideCameraNotice("cursor: sight,"));
  assert.throws(() => hideCameraNotice("wire: a,\nwire: b,"));
});

test("a reload needs stable stage state and fresh video before returning", () => {
  const r = stageRecovery(0);
  r.lose(10);
  r.sample(100, true, 1);
  r.sample(400, true, 18);
  assert.ok(r.missing);
  r.sample(430, false, 19);
  r.sample(500, true, 20);
  r.sample(900, true, 26);
  assert.ok(r.missing);
  r.sample(1000, true, 30);
  assert.ok(!r.missing);
  assert.ok(!r.retry(12000));
});
test("stalled browser or video goes to standby and retries for multiple outages", () => {
  const r = stageRecovery(0);
  r.tick(700, 700);
  assert.ok(r.missing);
  for (const elapsed of [7999, 8000, 12001, 23000, 53000, 83000]) {
    r.sample(700 + elapsed, false, 0);
    assert.equal(
      r.retry(700 + elapsed),
      [8000, 23000, 53000, 83000].includes(elapsed),
    );
  }
  r.sample(84000, true, 100);
  r.sample(84400, true, 120);
  assert.ok(!r.missing);
  r.sample(85100, true, 120);
  r.tick(85100, 84400);
  assert.ok(r.missing);
  assert.ok(r.retry(93100));
});
for (const fps of [30, 60])
  test("standby keeps moving at " + fps + " fps past 12 seconds", () => {
    const r = stageRecovery(0);
    r.lose(200);
    let last = 0;
    for (let n = 1; n <= 120 * fps; n++) {
      const i = r.index(n, 210);
      assert.ok(i >= 0 && i < 210);
      assert.equal(Math.abs(i - last), 1);
      last = i;
    }
  });

test("a failed module request aborts only that document", async () => {
  let aborts = 0;
  const page = {
    route: async (_, run) =>
      run({
        abort: async () => {
          aborts++;
        },
      }),
  };
  await cameraRoute(page, "fixture", async () => {
    throw Error("deploy");
  });
  assert.equal(aborts, 1);
});
