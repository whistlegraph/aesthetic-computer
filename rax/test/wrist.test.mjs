import test from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { WRIST, DECK_IN, wristPose, wristEye, wristZoom, wristDetail, paintWrist, wristPixels, tapeDots } from '../wrist.mjs';
import { SCREEN_TIERS, screenRows } from '../screen-lod.mjs';

// A model's own point, turned as project.mjs draw turns it (pitch, then yaw).
const turned = ([lx, ly, lz], yaw, pitch) => {
  const py = ly * Math.cos(pitch) - lz * Math.sin(pitch), pz = ly * Math.sin(pitch) + lz * Math.cos(pitch);
  return [lx * Math.cos(yaw) + pz * Math.sin(yaw), py, -lx * Math.sin(yaw) + pz * Math.cos(yaw)];
};
const near = (a, b, why) => a.forEach((v, k) => assert.ok(Math.abs(v - b[k]) < 1e-9, `${why}: ${a} is not ${b}`));
const arm = { elbow: [-0.3, 1.0, 0.1], wrist: [-0.3, 0.74, 0.05], head: [0, 1.7, 0.2], left: [-1, 0, 0] };

test('a wrist screen sharpens by steps as the eye comes to it', () => {
  const walk = [6, 1, 0.5, 0.2, 0.08, 0.03].map((d) => wristDetail(d).cols);
  for (let i = 1; i < walk.length; i++) assert.ok(walk[i] > walk[i - 1], `finer nearer: ${walk}`);
  assert.equal(walk[0], SCREEN_TIERS.at(-1).cols, 'across a room it is the coarsest grid');
  assert.equal(walk.at(-1), SCREEN_TIERS[0].cols, 'against the eye it is the finest');
  assert.equal(wristDetail(1, 5).cols, wristDetail(0.2).cols, 'a lens closed five times is the eye five times nearer');
  assert.equal(wristDetail(0.7, 1, 64).cols, 64, 'a grid is held a little past its edge');
  assert.equal(wristDetail(0.7).cols, 32);
});

test('gone in to, the face takes as much of the picture as a tape does and is read on a fine grid', () => {
  for (const aspect of [16 / 9, 4 / 3, 1, 9 / 16]) {
    const tan = aspect < 1 ? Math.min(Math.sqrt(3), 1 / aspect) : 1, sx = 1 / (tan * aspect), sy = 1 / tan, zoom = wristZoom(sx, sy);
    const wide = ((WRIST.w / 2) * sx * zoom) / WRIST.eye, tall = ((WRIST.h / 2) * sy * zoom) / WRIST.eye;
    assert.ok(Math.abs(Math.max(wide, tall) - WRIST.fill) < 1e-9, `the longer way is ${WRIST.fill} of the picture at ${aspect}`);
    assert.ok(Math.min(wide, tall) <= WRIST.fill + 1e-9);
    assert.ok(wristDetail(WRIST.eye, zoom).cols >= 128, `read on at least 128 columns at ${aspect}`);
  }
  assert.ok(DECK_IN >= 400 && DECK_IN <= 2000, 'the way in is seen, and is not a wait');
});

test('hanging, the screen looks out from the left side; raised, at its wearer', () => {
  const down = wristPose({ ...arm, raise: 0 });
  near(down.n, [-1, 0, 0], 'out to the left');
  const up = wristPose({ ...arm, raise: 1 });
  const to = [arm.head[0] - up.on[0], arm.head[1] - up.on[1], arm.head[2] - up.on[2]], far = Math.hypot(...to);
  near(up.n, to.map((v) => v / far), 'at the head');
  for (const pose of [down, up, wristPose({ ...arm, raise: 0.5 })]) {
    near(turned([0, 0, -1], pose.yaw, pose.pitch), pose.n, 'a face that looks along -z is turned to look along n');
    assert.ok(Math.abs(turned([1, 0, 0], pose.yaw, pose.pitch)[1]) < 1e-9, 'its top edge is level');
    assert.ok(turned([0, 1, 0], pose.yaw, pose.pitch)[1] > 0, 'and it is the right way up');
    assert.ok(Math.abs(Math.hypot(pose.x - pose.on[0], pose.y - pose.on[1], pose.z - pose.on[2]) - WRIST.proud) < 1e-9, 'it stands off the forearm');
    assert.ok(Math.abs(Math.hypot(pose.on[0] - arm.wrist[0], pose.on[1] - arm.wrist[1], pose.on[2] - arm.wrist[2]) - WRIST.back) < 1e-9, 'a little above the wrist');
    const eye = wristEye(pose);
    assert.ok(Math.abs(Math.hypot(eye.x - pose.x, eye.y - pose.y, eye.z - pose.z) - WRIST.eye) < 1e-9, 'the eye stands straight out from it');
  }
});

test('a face straight under the eye still has a level edge', () => {
  const pose = wristPose({ elbow: [0, 1, 0.3], wrist: [0, 1, 0], head: [0, 1.7, 0.09], left: [-1, 0, 0], raise: 1 });
  assert.ok(Math.hypot(pose.n[0], pose.n[2]) > 0.15);
  assert.ok([pose.yaw, pose.pitch, pose.x, pose.y, pose.z].every(Number.isFinite));
});

test('the face is never dark, tells the time on any grid, and is the same face finer', () => {
  const lit = (p) => { let n = 0; for (let k = 0; k < p.length; k += 4) if (p[k] + p[k + 1] + p[k + 2] > 40) n++; return n / (p.length / 4); };
  const ink = (p) => { let n = 0; for (let k = 0; k < p.length; k += 4) if (p[k] > 200 && p[k + 2] > 200) n++; return n / (p.length / 4); };
  for (const { cols } of SCREEN_TIERS) {
    const a = wristPixels(cols, { kind: 'clock', h: 12, m: 34, s: 30 });
    assert.equal(a.rows, screenRows(cols));
    assert.equal(a.pixels.length, cols * a.rows * 4);
    assert.equal(lit(a.pixels), 1, `no dark square at ${cols}`);
    assert.ok(ink(a.pixels) > 0.08 && ink(a.pixels) < 0.5, `digits at ${cols}: ${ink(a.pixels)}`);
    assert.equal(lit(wristPixels(cols, {}).pixels), 1, 'a face with nothing on it is lit too');
  }
  const one = wristPixels(128, { kind: 'clock', h: 12, m: 34, s: 0 }), other = wristPixels(128, { kind: 'clock', h: 12, m: 35, s: 0 });
  assert.notDeepEqual(one.pixels, other.pixels, 'a minute is seen');
  assert.notDeepEqual(wristPixels(128, { kind: 'clock', h: 1, m: 1, s: 0 }).pixels, wristPixels(128, { kind: 'clock', h: 1, m: 1, s: 30 }).pixels, 'and the seconds, on the bar');
  assert.ok(Math.abs(ink(wristPixels(64, { kind: 'clock', h: 8, m: 8 }).pixels) - ink(wristPixels(256, { kind: 'clock', h: 8, m: 8 }).pixels)) < 0.03, 'as much ink on a coarse grid as a fine one');
  const same = new Uint8ClampedArray(16 * 9 * 4);
  assert.equal(paintWrist(same, 16, 9, { kind: 'clock', h: 9, m: 41 }), same, 'painted where it is given');
});

test('a tape is a map from above: who stood where, and the heads', () => {
  const snap = { players: [{ x: 2, z: 3, alive: true }, null, { x: -40, z: 0, alive: true }, { x: 0, z: 0, alive: false }], heads: [[7, -8, 5, 4, 0]] };
  const dots = tapeDots(snap, { x: 2, z: 3 }, { span: 16, colorOf: (i) => 0x100 + i, seat: 0 });
  assert.equal(dots.length, 2, 'the head and the one body near and alive (the far one is off the map, the fallen one is not on it)');
  assert.deepEqual(dots.find((d) => d.big), { x: 0, y: 0, ink: 0x100, big: true }, 'the wearer is the middle, and the larger');
  assert.deepEqual(dots.find((d) => !d.big), { x: -10 / 16, y: 1 / 16, ink: 0xff3b3b });
  assert.deepEqual(tapeDots(null, null), []);
  const count = (p, r, g, b) => { let n = 0; for (let k = 0; k < p.length; k += 4) if (p[k] === r && p[k + 1] === g && p[k + 2] === b) n++; return n; };
  for (const cols of [16, 64, 192]) {
    const p = wristPixels(cols, { kind: 'tape', dots: [{ x: 0, y: 0, ink: 0x00ff00, big: true }, { x: -0.6, y: 0.5, ink: 0xff3b3b }], progress: 0.5 }).pixels;
    assert.ok(count(p, 0, 255, 0) >= 1, `the body is on the map at ${cols}`);
    assert.ok(count(p, 255, 59, 59) >= 2, `the head and the bar at ${cols}`);
  }
  const left = wristPixels(64, { kind: 'tape', dots: [{ x: -0.8, y: 0, ink: 0x00ff00 }] }), at = (p) => { for (let k = 0; k < p.pixels.length; k += 4) if (p.pixels[k + 1] === 255 && !p.pixels[k]) return (k / 4) % p.cols; return -1; };
  assert.ok(at(left) >= 0 && at(left) < 32, 'west is the left of the face');
});

test('the page is served wrist.mjs', async () => {
  const server = await readFile(new URL('../server.mjs', import.meta.url), 'utf8');
  assert.match(server, /'wrist',/);
  for (const file of ['view.mjs', 'client.mjs']) assert.match(await readFile(new URL(`../${file}`, import.meta.url), 'utf8'), /from '\.\/wrist\.mjs'/);
});
