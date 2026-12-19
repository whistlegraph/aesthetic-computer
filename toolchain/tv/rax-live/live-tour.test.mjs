import test from "node:test";
import assert from "node:assert/strict";
import { runInNewContext } from "node:vm";
import { installArtTour } from "./live-tour.mjs";
import { bowlHeight } from "../../../rax/skate-bowl.mjs";
import { voyage, waterSurface, seaEye } from "../../../rax/bowl-ship.mjs";

function camera(paint) {
  const world = {};
  runInNewContext(`(${installArtTour})()`, world);
  return (t, course) =>
    world.liveTour(
      t,
      14,
      bowlHeight,
      paint,
      course,
      course ? waterSurface : () => -1,
    );
}
function tile(alpha) {
  const bytes = new Uint8Array(4096);
  for (let i = 0; i < 4096; i += 4) bytes.set([240, 25, 50, alpha], i);
  return { bytes };
}
const spot = ({ lx, lz }) => [lx, lz];
const point = (x, z) => [((x - 15.5) * 14) / 16, ((z - 15.5) * 14) / 16];

test("three distinct painted regions, no walk, mirror, transparent or adjacent tiles", () => {
  const tiles = new Map([
    [1024, tile(255)],
    [30 * 32 + 16, tile(254)],
    [3, tile(0)],
    [10 * 32 + 19, tile(230)],
    [11 * 32 + 19, tile(220)],
    [10 * 32 + 8, tile(190)],
    [19 * 32 + 29, tile(120)],
  ]);
  const shot = camera({ tiles });
  const first = point(19, 10);
  assert.deepEqual(spot(shot(0)), first);
  tiles.clear();
  const stops = [];
  for (let i = 1; i <= 80; i++) {
    const s = shot(i);
    if (i % 8 === 0) stops.push(spot(s));
    if (i < 8) assert.deepEqual(spot(s), first);
  }
  assert.deepEqual(stops[4], point(8, 10));
  assert.deepEqual(stops[7], point(29, 19));
  assert.ok(stops[3][1] < -12 && stops[8][1] > 12);
  assert.deepEqual(stops[5], [0, 0]);
  assert.notDeepEqual(stops[9], first);
});

test("empty and painted tours move, clear the bank and focus through four wash cycles", () => {
  for (const paint of [
    null,
    {
      tiles: new Map([
        [18 * 32 + 30, tile(255)],
        [12 * 32 + 16, tile(100)],
      ]),
    },
  ]) {
    const shot = camera(paint);
    let previous;
    for (let frame = 0; frame < 240 * 30; frame++) {
      const t = frame / 30;
      const course = voyage(Date.UTC(2026, 11, 13) / 1000 + t);
      const s = shot(t, course);
      assert.ok(Object.values(s).every(Number.isFinite));
      assert.ok(s.y > bowlHeight(s.x, s.z, 14) + 1);
      const r = Math.hypot(s.x, s.z);
      const eye = seaEye(course, s, Math.max(0, Math.min(1, (r - 16.4) / 12)));
      assert.ok(
        eye.y > waterSurface(course, eye.x, eye.z) + 1,
        `clearance at ${t}`,
      );
      const marine = t % 80 >= 8 && t % 80 < 32;
      assert.ok(s.pitch < (marine ? 0 : -30) && s.pitch > -89);
      assert.equal(
        s.focusDistance,
        Math.hypot(s.lx - s.x, s.ly - s.y, s.lz - s.z),
      );
      if (frame % 240 !== 0) {
        const travel = Math.hypot(
          s.x - previous.x,
          s.y - previous.y,
          s.z - previous.z,
        );
        assert.ok(travel > 0 && travel < 0.55, `at ${t} travelled ${travel}`);
      }
      previous = s;
    }
  }
});

test("continuous pullback to the horizon, wave pass and aerial change heading each lap", () => {
  const shot = camera(null);
  let last, bearing;
  for (let frame = 0; frame < 160 * 30; frame++) {
    const s = shot(frame / 30),
      phase = frame % 2400;
    const r = Math.hypot(s.x, s.z);
    if (phase > 8 * 30 && phase < 24 * 30) {
      assert.ok(r > Math.hypot(last.x, last.z));
      const turn = ((s.yaw - last.yaw) * Math.PI) / 180;
      assert.ok(Math.cos(turn) > Math.cos(Math.PI / 180));
    }
    if (phase === 23 * 30) {
      assert.ok(r > 85 && Math.abs(s.pitch) < 9 && s.focusDistance > 200);
      if (bearing !== undefined) assert.ok(Math.abs(bearing - s.yaw) > 30);
      bearing = s.yaw;
    }
    if (phase === 24 * 30) assert.ok(s.y < 5 && r > 60);
    if (phase === 60 * 30) assert.ok(s.y >= 60 && s.pitch < -70);
    last = s;
  }
});
