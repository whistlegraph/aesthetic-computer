import test from "node:test";
import assert from "node:assert/strict";
import {
  directionalCruiseTarget,
  easeRateToward,
  scratchProgressDelta,
  scratchRateFromMotion,
  smoothScratchRate,
  stampleRateShift,
  tapeTransportRate,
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


test("the middle of every tape pane stops and both sides select signed speeds", () => {
  for (const width of [160, 319, 640]) {
    const at = x => tapeTransportRate(2 * x / width - 1);
    assert.equal(at(0), -3);
    assert.equal(at(width/4), -1.5);
    assert.equal(at(width/2), 0);
    assert.equal(at(3*width/4), 1.5);
    assert.equal(at(width), 3);
    assert.ok(at(width/2 - .02) < 0 && at(width/2 + .02) > 0);
  }
});

test("fine control is symmetric around stopped tape while Stample retains its vertical gain", () => {
  assert.equal(stampleRateShift(1), -.03);
  assert.ok(tapeTransportRate(.005) > 0 && tapeTransportRate(.005) < .003);
  assert.equal(tapeTransportRate(-.25), -tapeTransportRate(.25));
  assert.equal(tapeTransportRate(1/3), 1);
  assert.equal(tapeTransportRate(-1/3), -1);
  assert.equal(tapeTransportRate(10), 24);
  assert.equal(tapeTransportRate(-10), -24);
});
