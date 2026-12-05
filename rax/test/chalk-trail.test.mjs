import test from "node:test";
import assert from "node:assert/strict";
import { ChalkTrail } from "../chalk-trail.mjs";

test("fast strokes keep their corners and a gap starts a fresh stroke", () => {
  const trail = new ChalkTrail();
  const points = [
    { x: 0, z: 0 },
    { x: 2, z: 0 },
    { x: 2, z: 2 },
    null,
    { x: -4, z: 1 },
  ];
  for (const point of points) trail.add(point);
  let breaks = 0;
  const marks = [];
  while (trail.points.length) {
    const body = { ...trail.points[0] };
    const step = trail.step(body, 90, 0, (point) => ({ ...point }));
    if (step.mark) marks.push(step.mark);
    else breaks++;
  }
  assert.equal(breaks, 2);
  assert(marks.every((p) => p.z === 0 || p.x === 2 || p.x === -4));
  assert.deepEqual(marks.at(-1), { x: -4, z: 1 });
});
test("distant points steer in camera coordinates and a blocked player stops without drawing", () => {
  const trail = new ChalkTrail(),
    body = { x: 0, z: 0 };
  trail.add({ x: 0, z: 10 });
  const noMark = () => assert.fail("out of reach");
  trail.step(body, 90, 0, noMark);
  const step = trail.step(body, 90, 10, noMark);
  assert(Math.abs(step.fwd) < 1e-9 && step.right > 0.99);
  assert.equal(step.mark, null);
  assert.equal(trail.step(body, 90, 1100, noMark), null);
  assert.equal(trail.points.length, 0);
});
