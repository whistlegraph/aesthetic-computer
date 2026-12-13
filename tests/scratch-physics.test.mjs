import test from "node:test";
import assert from "node:assert/strict";
import {
  directionalCruiseTarget,
  elasticScrubRate,
  easeRateToward,
  scratchProgressDelta,
  scratchRateFromMotion,
  smoothScratchRate,
  stampleRateShift,
  tapeRateShift,
} from "../system/public/aesthetic.computer/lib/scratch-physics.mjs";

test("scratch travel represents a physical time span, not the whole tape", () => {
  assert.equal(scratchProgressDelta(200, 200, 10), 0.175);
  assert.equal(scratchProgressDelta(-200, 200, 10), -0.175);
});

test("equal flicks produce the same release speed at different input rates", () => {
  function flick(hz) {
    let rate = 0;
    for (let i = 0; i < hz / 5; i++) rate = smoothScratchRate(rate, -4, 1 / hz);
    return rate;
  }
  assert.ok(Math.abs(flick(30) - flick(120)) < 1e-9);
  assert.ok(flick(60) < -3.9);
});

test("a released platter approaches signed cruise without crossing direction", () => {
  let reverse = -8;
  let forward = 8;
  for (let i = 0; i < 120; i += 1) {
    reverse = easeRateToward(reverse, -1, 0.94);
    forward = easeRateToward(forward, 1, 0.94);
    assert.ok(reverse <= -1);
    assert.ok(forward >= 1);
  }
  assert.ok(Math.abs(reverse + 1) < 0.01);
  assert.ok(Math.abs(forward - 1) < 0.01);
});

test("scratch velocity has stable direction and event-rate-independent units", () => {
  assert.equal(scratchRateFromMotion(20, 0.1, 200), 1.75);
  assert.equal(scratchRateFromMotion(-10, 0.05, 200), -1.75);
});

test("release cruise preserves the direction of the throw", () => {
  assert.equal(directionalCruiseTarget(4, -2), -1);
  assert.equal(directionalCruiseTarget(-4, 2), 1);
  assert.equal(directionalCruiseTarget(-0.2, 0), -1);
  assert.equal(directionalCruiseTarget(0.2, 0), 1);
});


test("horizontal stretch holds a signed tempo at the same fraction of any pane", () => {
  for (const width of [160, 320, 640]) {
    assert.equal(elasticScrubRate(1, 0, width), 1);
    assert.equal(elasticScrubRate(1, width / 8, width), 1.3875);
    assert.equal(elasticScrubRate(1, -width / 4, width), 0);
    assert.equal(elasticScrubRate(1, -width / 2, width), -1);
    assert.equal(elasticScrubRate(-1, width / 2, width), 1);
    assert.equal(elasticScrubRate(0, width / 8, width), .3875);
    assert.equal(elasticScrubRate(1, 2 * width, width), 4);
  }
});

test("tape has a fine center, both axes retain their signed full-throw response", () => {
  assert.equal(stampleRateShift(1), -.03);
  assert.ok(Math.abs(stampleRateShift(-44) - 1.32) < 1e-12);
  assert.ok(tapeRateShift(1) > 0 && tapeRateShift(1) < .006);
  assert.equal(tapeRateShift(-12), -tapeRateShift(12));
  const turn = 1 / .03;
  for (const sign of [-1, 1]) {
    assert.equal(tapeRateShift(sign * turn), sign);
    assert.equal(tapeRateShift(sign * 44), stampleRateShift(-sign * 44));
    const slope = (tapeRateShift(sign * (turn + .001)) - tapeRateShift(sign * (turn - .001))) / (sign * .002);
    assert.ok(Math.abs(slope - .03) < .00001);
  }
  for (const width of [160, 320]) {
    const fine = elasticScrubRate(1, .01 * width, width);
    assert.ok(fine > 1 && fine < 1.008);
    assert.equal(elasticScrubRate(1, -.25 * width, width), 0);
    assert.equal(elasticScrubRate(1, -.5 * width, width), -1);
    assert.equal(elasticScrubRate(1, .5 * width, width), 3);
  }
});
