import test from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { WRIST, TAPE_COLS, wristCorners, tapeCamera, insetTriangles, tapePlan, fallenPose, wristPath, escapeStep, wristPose, wristEye, wristZoom, wristDetail, paintWrist, wristPixels, tapeDots, HAND, wristHand, readingArm, carried } from '../wrist.mjs';
import { jointOf } from '../gait.mjs';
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

test('gone in to, the face takes most of the picture and is read on a fine grid', () => {
  for (const aspect of [16 / 9, 4 / 3, 1, 9 / 16]) {
    const tan = aspect < 1 ? Math.min(Math.sqrt(3), 1 / aspect) : 1, sx = 1 / (tan * aspect), sy = 1 / tan, zoom = wristZoom(sx, sy);
    const wide = ((WRIST.w / 2) * sx * zoom) / WRIST.eye, tall = ((WRIST.h / 2) * sy * zoom) / WRIST.eye;
    assert.ok(Math.abs(Math.max(wide, tall) - WRIST.fill) < 1e-9, `the longer way is ${WRIST.fill} of the picture at ${aspect}`);
    assert.ok(Math.min(wide, tall) <= WRIST.fill + 1e-9);
    assert.ok(wristDetail(WRIST.eye, zoom).cols >= 128, `read on at least 128 columns at ${aspect}`);
  }
  assert.ok(WRIST.fill >= 0.7 && WRIST.fill < 0.95, 'most of the picture, and the room still round it');
  assert.ok(wristDetail(0.5).cols >= TAPE_COLS && wristDetail(1.5).cols < TAPE_COLS, 'raised to the eye the tape is the room; across a room it is the map');
});

test('hanging, the screen looks out from the left side; raised, at its wearer', () => {
  const down = wristPose({ ...arm, raise: 0 });
  near(down.n, [-1, 0, 0], 'out to the left');
  const up = wristPose({ ...arm, raise: 1 });
  const to = [arm.head[0] - up.on[0], arm.head[1] - up.on[1], arm.head[2] - up.on[2]], far = Math.hypot(...to);
  // (Square off the forearm, and of all such ways the one nearest the head: wrist.mjs wristPose.)
  const bone = [arm.elbow[0] - arm.wrist[0], arm.elbow[1] - arm.wrist[1], arm.elbow[2] - arm.wrist[2]], long = Math.hypot(...bone), lean = (to[0] * bone[0] + to[1] * bone[1] + to[2] * bone[2]) / long / long;
  const square = to.map((v, k) => v - bone[k] * lean), sl = Math.hypot(...square);
  near(up.n.map((v) => +v.toFixed(9)), square.map((v) => +(v / sl).toFixed(9)), 'toward the head, square off the bone');
  assert.ok(up.n[0] * to[0] + up.n[1] * to[1] + up.n[2] * to[2] > 0 && far > 0, 'on the head\'s side of the arm');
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
  assert.deepEqual(dots.find((d) => !d.big), { x: -10 / 16, y: 1 / 16, icon: 'head', ink: 0xff3b3b });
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

const tri = (...corners) => corners.flatMap(([x, y, z, r = 1, g = 0.5, b = 0.25]) => [x, y, z, r, g, b]);
const listOf = (tris, room = 64) => { const v = new Float32Array(room * 18); v.set(tris.flat()); return v; };
const facing = { x: 2, y: 1.2, z: 3, n: [0, 0, -1], yaw: 0, pitch: 0 };

test('the face has four corners, in the order they are seen from in front', () => {
  const [TL, TR, BR, BL] = wristCorners(facing, 0);
  // (It faces -z: whoever looks at it stands at -z looking along +z, and their right is -x.)
  assert.ok(TL[0] > TR[0] && BL[0] > BR[0], 'left of the viewer is +x');
  assert.ok(TL[1] > BL[1] && TR[1] > BR[1]);
  assert.ok(Math.abs(TL[0] - TR[0] - WRIST.w) < 1e-9 && Math.abs(TL[1] - BL[1] - WRIST.h) < 1e-9);
  for (const c of wristCorners(facing)) assert.ok(c[2] < facing.z, 'a hair proud of the glass, toward the viewer');
  const up = wristPose({ ...arm, raise: 1 }), four = wristCorners(up, 0), mid = [0, 1, 2].map((k) => (four[0][k] + four[1][k] + four[2][k] + four[3][k]) / 4);
  near(mid, [up.x, up.y, up.z], 'turned, they are still about the face');
  assert.ok(Math.abs(four[0][1] - four[1][1]) < 1e-9, 'and its top edge is level');
});

test('a tape\'s camera stands behind the body it follows, and swung round looks at it', () => {
  const me = { x: 1, y: 1.7, z: 2, yaw: 0, pitch: 0 };
  const behind = tapeCamera(me, { boom: 4 });
  assert.ok(behind.eye.z < me.z - 3 && Math.abs(behind.eye.x - me.x) < 1e-9 && behind.eye.y > me.y, 'behind and a little over');
  assert.ok(behind.aim.z > me.z + 3, 'looking where it looks');
  const side = tapeCamera(me, { boom: 4, orbit: 90 });
  assert.ok(Math.abs(side.eye.x - me.x) > 3 && Math.abs(side.eye.z - me.z) < 0.5, 'a quarter round');
  assert.ok(Math.hypot(side.aim.x - me.x, side.aim.z - me.z) < 1e-9, 'looking at the body');
  assert.ok(Math.abs(Math.hypot(behind.eye.x - me.x, behind.eye.y - me.y, behind.eye.z - me.z) - 4) < 1e-9);
});

test('a tape is cut to the face and laid inside its corners, with the room left alone', () => {
  const quad = [{ x: 0.1, y: 0.4 }, { x: 0.5, y: 0.4 }, { x: 0.5, y: 0.2 }, { x: 0.1, y: 0.2 }].map((c) => ({ ...c, near: 0.30, far: 0.31 }));
  const room = tri([-1, -1, 0.5], [1, -1, 0.5], [0, 1, 0.5]); // the room's own, before the tape
  const inside = tri([-0.5, -0.5, 0.9], [0.5, -0.5, 0.9], [0, 0.5, 0.9]), across = tri([0, 0, 0.99], [3, 0, 0.99], [0, 3, 0.99]), off = tri([2, 2, 0.5], [3, 2, 0.5], [2, 3, 0.5]);
  const v = listOf([room, inside, across, off]);
  const count = insetTriangles(v, 1, 4, 64, quad, { ground: [0.1, 0.2, 0.3], lift: 4 });
  assert.deepEqual([...v.slice(0, 18)], room.map(Math.fround), 'what was drawn before it is as it was');
  assert.ok(count > 1 + 2 + 2, 'the ground, the cut one and the whole one');
  assert.ok(count <= 1 + 2 + 3 + 1, 'and nothing of the one that was off the picture');
  for (let t = 1; t < count; t++) for (let c = 0; c < 3; c++) {
    const at = t * 18 + c * 6;
    assert.ok(v[at] >= 0.1 - 1e-6 && v[at] <= 0.5 + 1e-6 && v[at + 1] >= 0.2 - 1e-6 && v[at + 1] <= 0.4 + 1e-6, 'every corner is on the face');
    assert.ok(v[at + 2] >= 0.30 - 1e-6 && v[at + 2] <= 0.31 + 1e-6, 'and in the layer before it');
    assert.ok(v[at + 4] > 3.5, 'and marked as a screen\'s');
  }
  // (The ground is first and farthest; then the far triangle, then the near.)
  assert.deepEqual([...v.slice(18 + 3, 18 + 6)].map((x) => Math.round(x * 10) / 10), [0.1, 4.2, 0.3]);
  assert.ok(Math.abs(v[18 + 2] - 0.31) < 1e-6);
  const depthOf = (t) => v[t * 18 + 2];
  assert.ok(depthOf(3) > depthOf(count - 1), 'far ones are written first');
  // The whole one's corners: the middle of its picture is the middle of the face.
  const last = count - 1, cx = (v[last * 18] + v[last * 18 + 6] + v[last * 18 + 12]) / 3;
  assert.ok(Math.abs(cx - 0.3) < 1e-6);
  // Its left is the face's left: x = -0.5 of the picture is a quarter of the way across.
  assert.ok(Math.abs(Math.min(v[last * 18], v[last * 18 + 6], v[last * 18 + 12]) - 0.2) < 1e-6);
});

test('a tape never takes more of the frame than there is', () => {
  const quad = [{ x: -1, y: 1 }, { x: 1, y: 1 }, { x: 1, y: -1 }, { x: -1, y: -1 }].map((c) => ({ ...c, near: 0, far: 1 }));
  const many = Array.from({ length: 10 }, (_, k) => tri([-0.5, -0.5, 0.5 + k / 100], [0.5, -0.5, 0.5 + k / 100], [0, 0.5, 0.5 + k / 100]));
  const v = listOf(many, 12);
  assert.equal(insetTriangles(v, 0, 10, 6, quad, { ground: [0, 0, 0] }), 6);
  assert.equal(insetTriangles(listOf(many, 12), 0, 10, 12, quad, { most: 3 }), 3, 'nor more of the tape than it is let');
  assert.equal(insetTriangles(listOf(many, 12), 4, 4, 12, quad), 4, 'a tape of nothing is nothing');
  // Depths keep their order: a nearer thing of the tape is nearer on the face.
  const two = listOf([tri([-0.5, -0.5, 1 - 0.05 / 5], [0.5, -0.5, 1 - 0.05 / 5], [0, 0.5, 1 - 0.05 / 5]), tri([-0.5, -0.5, 1 - 0.05 / 50], [0.5, -0.5, 1 - 0.05 / 50], [0, 0.5, 1 - 0.05 / 50])], 8);
  assert.equal(insetTriangles(two, 0, 2, 8, quad, { a: 1, b: 0.05 }), 2);
  assert.ok(two[2] > two[18 + 2], 'the one fifty metres off is written first and lies behind the one five metres off');
  assert.ok(two[18 + 2] > 0 && two[2] < 1);
});

// The left arm brought up to be read, as view.mjs raises it: 0.42 m ahead of the neck, 0.38 m under the eye, a little left of the middle.
const wearer = (yawDeg) => {
  const y = (yawDeg * Math.PI) / 180, ahead = [Math.sin(y), Math.cos(y)], left = [Math.cos(y), -Math.sin(y)], me = { x: 3, y: 1.7, z: -2, yaw: yawDeg, alive: true };
  const wrist = [me.x + ahead[0] * 0.42 + left[0] * 0.05, me.y - 0.38, me.z + ahead[1] * 0.42 + left[1] * 0.05], elbow = [wrist[0] + left[0] * 0.26, wrist[1] - 0.1, wrist[2] + left[1] * 0.26];
  return { me, pose: wristPose({ elbow, wrist, head: [me.x, me.y, me.z], left: [left[0], 0, left[1]], raise: 1 }) };
};

test('no tape puts the room away: by hand or a death\'s own, the page hands the view the room', async () => {
  for (const held of [true, false]) for (const again of [null, 0, 1234.5]) {
    const plan = tapePlan(again, held, false);
    assert.equal(plan.replaying, false, 'the room is never changed for a tape\'s');
    assert.equal(plan.worn, again !== null, 'a tape that plays is worn');
    assert.equal(plan.deckIn, held || again !== null, 'and the eye goes in to it');
  }
  assert.equal(tapePlan(null, false, true).deckIn, true, 'a wrist with no tape is gone in to as well');
  assert.deepEqual(tapePlan(null), { replaying: false, worn: false, deckIn: false });
  // The page uses that plan and nothing else for these, and no code is left that could draw the dark set.
  const client = await readFile(new URL('../client.mjs', import.meta.url), 'utf8'), view = await readFile(new URL('../view.mjs', import.meta.url), 'utf8');
  assert.match(client, /replaying: plan\.replaying,/);
  // (Only a death seen from heaven shows its tape as the room: death-show.mjs. Everything else stays on the wrist.)
  assert.match(client, /const shown = deathShow && again !== null \? again : null;/, 'a tape is shown as the room only while a death is watched');
  assert.match(client, /deckIn: plan\.deckIn/);
  assert.doesNotMatch(client, /replaying: (again|shown) !== null/);
  for (const gone of ['tapeOut', 'tapeHeld', 'tapeK', 'television in the dark', 'dark = 0x05060a']) assert.ok(!view.includes(gone), `view.mjs has no ${gone}`);
});

test('in first person and in third there is a wrist to go in to, and the way in is one move with the room in it', () => {
  for (const yaw of [0, 73, 200]) for (const third of [false, true]) {
    const { me, pose } = wearer(yaw), y = (yaw * Math.PI) / 180;
    assert.ok([pose.x, pose.y, pose.z, pose.yaw, pose.pitch].every(Number.isFinite), 'a pose');
    const to = wristEye(pose);
    assert.ok(Math.hypot(to.x - pose.x, to.y - pose.y, to.z - pose.z) > 0.25, 'the eye ends off the face, not in it');
    const from = third ? { x: me.x - Math.sin(y) * 3.2, y: me.y + 0.7, z: me.z - Math.cos(y) * 3.2 } : { x: me.x, y: me.y, z: me.z };
    const at = (k) => wristPath(from, pose, k, { me, third });
    near([at(0).x, at(0).y, at(0).z], [from.x, from.y, from.z], 'it begins where the eye was');
    near([at(1).x, at(1).y, at(1).z], [to.x, to.y, to.z], 'and ends standing off the face');
    let far = 0, step = 0;
    for (let n = 1; n <= 100; n++) { const a = at((n - 1) / 100), b = at(n / 100); step = Math.max(step, Math.hypot(b.x - a.x, b.y - a.y, b.z - a.z)); far = Math.max(far, Math.hypot(b.x - me.x, b.y - me.y, b.z - me.z)); }
    assert.ok(step < 0.08, `no cut in it (${step})`);
    if (!third) {
      assert.ok(far > 0.8, `out of its own eye the body is seen on the way: the eye stands ${far.toFixed(2)} m off it`);
      const mid = at(0.5), back = (mid.x - me.x) * Math.sin(y) + (mid.z - me.z) * Math.cos(y), side = (mid.x - me.x) * Math.cos(y) - (mid.z - me.z) * Math.sin(y);
      assert.ok(back < -0.4 && side > 0.2 && mid.y > me.y, 'from behind its left shoulder, over it');
    }
  }
});

test('down, the screen hangs where the body fell and is gone in to there', () => {
  const me = { x: 4, y: 1.7, z: 9, yaw: 30, alive: false }, pose = fallenPose(me, 1.7, 0), y = (30 * Math.PI) / 180;
  assert.ok(Math.abs(pose.x - 4) < 1e-9 && Math.abs(pose.z - 9) < 1e-9 && pose.y > 0.9 && pose.y < 1.4, 'at a chest\'s height over the place');
  assert.ok(pose.n[0] * Math.sin(y) + pose.n[2] * Math.cos(y) < -0.8 && pose.n[1] > 0, 'turned back the way the eye comes from, and a little up');
  near(turned([0, 0, -1], pose.yaw, pose.pitch), pose.n, 'its face looks along n');
  assert.ok(Math.abs(fallenPose(me, 1.7, 500).y - pose.y) < 0.02, 'it hardly moves');
  const eye = wristEye(pose), behind = { x: me.x - Math.sin(y) * 3.2, y: 2.4, z: me.z - Math.cos(y) * 3.2 }, half = wristPath(behind, pose, 0.5, { me, third: true });
  near([half.x, half.y, half.z], [(behind.x + eye.x) / 2, (behind.y + eye.y) / 2, (behind.z + eye.z) / 2], 'straight in from behind');
  assert.equal(wristCorners(pose).length, 4);
});

test('Escape is in layers: the first only comes out of the wrist', () => {
  assert.equal(escapeStep({ deckOut: true, now: 1000 }), 'wrist');
  assert.equal(escapeStep({ deckOut: false, now: 1100, stowedAt: 1000 }), 'spent', 'the same press, heard again, is not Escape');
  assert.equal(escapeStep({ deckOut: false, now: 1600, stowedAt: 1000 }), 'pass', 'the next press is');
  assert.equal(escapeStep({ deckOut: false, now: 5 }), 'pass');
  assert.equal(escapeStep(), 'pass');
});

test('the page spends Escape and B on the wrist before anything else hears them', async () => {
  const client = await readFile(new URL('../client.mjs', import.meta.url), 'utf8');
  const key = client.indexOf('escapeStep({ deckOut: deckOut()'), leave = client.indexOf('> 250) leave();'), unlock = client.lastIndexOf("if (locked()) document.exitPointerLock();", leave);
  assert.ok(key > 0 && unlock > key && leave > key, 'the wrist\'s line stands before the lines that let the mouse go and leave');
  assert.match(client.slice(key, key + 400), /step !== 'pass'\) \{ e\.preventDefault\(\); e\.stopPropagation\(\);[^\n]*return; \}/, 'and returns: one press does one thing');
  const b = client.indexOf('if (deckOut() && gamepad.cancel) { stowDeck(true);');
  assert.ok(b > 0 && /gamepad\.cancel = false; \}/.test(client.slice(b, b + 120)), 'B is taken and let go of');
  for (const later of ['const lockedOn = !!lockOn && seat >= 0']) assert.ok(client.indexOf(later) > b, 'before B\'s other meanings');
  assert.ok(!/LEAVES_TAPE = new Set\(\[[^\]]*'Escape'/.test(client), 'Escape is not also a step');
});

test('the page is served wrist.mjs', async () => {
  const server = await readFile(new URL('../server.mjs', import.meta.url), 'utf8');
  assert.match(server, /'wrist',/);
  for (const file of ['view.mjs', 'client.mjs']) assert.match(await readFile(new URL(`../${file}`, import.meta.url), 'utf8'), /from '\.\/wrist\.mjs'/);
});

// 💪 A body as view.mjs draws its left arm brought up to be read: the shoulder on the trunk, the hand's place and the elbow's way from readingArm, the joint by gait.mjs. `sway`: how far the trunk is off its rest (running), metres each way.
const ARM = [0.3, 0.28];
const raisedArm = (yawDeg, at = { x: 3, y: 1.7, z: -2 }, sway = [0, 0, 0]) => {
  const y = (yawDeg * Math.PI) / 180, ahead = { x: Math.sin(y), z: Math.cos(y) }, right = { x: Math.cos(y), z: -Math.sin(y) }, base = at.y - 1.7;
  const S = [at.x - right.x * 0.27 + sway[0], base + 1.27 + sway[1], at.z - right.z * 0.27 + sway[2]];
  const { to, pole } = readingArm({ x: at.x, z: at.z, base, eyeHeight: 1.7, ahead, right });
  const [elbow, wrist] = jointOf(S, to, ARM[0], ARM[1], pole);
  const pose = wristPose({ elbow, wrist, head: [at.x + ahead.x * 0.2, at.y, at.z + ahead.z * 0.2], left: [-right.x, 0, -right.z], raise: 1 });
  return { me: { ...at, yaw: yawDeg, alive: true }, elbow, wrist, pose, ahead, right };
};
const SWAYS = [[0, 0, 0], [0.04, 0.03, 0], [-0.04, -0.03, 0.03], [0, 0.05, -0.04], [0.03, -0.04, 0.04]];

test('each empty hand joins the wrist at its cuff and points along the forearm', () => {
  const wrist = [1, 1.3, -2];
  for (const x of [-1, 0, 1]) for (const y of [-1, 0, 1]) for (const z of [-1, 0, 1]) {
    const length = Math.hypot(x, y, z);
    if (!length) continue;
    const along = [x, y, z].map(v => v / length);
    const elbow = wrist.map((v, i) => v - 0.28 * along[i]);
    const hand = wristHand({ elbow, wrist });
    const cuff = turned([0, -0.14, -0.035], hand.yaw, hand.pitch);
    near(cuff.map((v, i) => v + [hand.x, hand.y, hand.z][i]), wrist, 'cuff meets sleeve');
    near(turned([0, 1, 0], hand.yaw, hand.pitch), along, 'knuckles follow the forearm');
  }
});

test('raised, the hand is never between the eye and the face, however the body stands or sways', () => {
  let least = Infinity;
  for (const yaw of [0, 37, 90, 151, 180, 233, 270, 322]) for (const sway of SWAYS) {
    const { elbow, wrist, pose } = raisedArm(yaw, undefined, sway), eye = wristEye(pose);
    const hand = wristHand({ elbow, wrist });
    const across = turned([1, 0, 0], pose.yaw, pose.pitch), up = turned([0, 1, 0], pose.yaw, pose.pitch), n = pose.n;
    near(turned([0, 0, -1], pose.yaw, pose.pitch), n, 'the face looks the way its pose says');
    // 💪 The forearm under it: the face lies along the bone, and stands off it by more than the sleeve is thick, so no part of the arm comes up through the face.
    const bone = [wrist[0] - elbow[0], wrist[1] - elbow[1], wrist[2] - elbow[2]], long = Math.hypot(...bone);
    assert.ok(Math.abs((bone[0] * n[0] + bone[1] * n[1] + bone[2] * n[2]) / long) < 0.06, `yaw ${yaw}: the face lies along the forearm`);
    assert.ok(WRIST.proud > Math.hypot(0.118, 0.124) / 2 + 0.004 && WRIST.proud > 0.06 + 0.02, 'and stands clear of the band and the sleeve whichever way they are turned about the bone (the band is square in section, so its corners reach farthest; the sleeve is round, 6 cm from the bone at most: view.mjs SOFT.forearm)');
    // Every point of the hand's block, on a grid through it: seen from the eye, where on the face's own plane it falls.
    const N = 6, E = Math.hypot(eye.x - pose.x, eye.y - pose.y, eye.z - pose.z);
    for (let a = 0; a <= N; a++) for (let b = 0; b <= N; b++) for (let c = 0; c <= N; c++) {
      const local = [HAND.x[0] + (HAND.x[1] - HAND.x[0]) * a / N, HAND.y[0] + (HAND.y[1] - HAND.y[0]) * b / N, HAND.z[0] + (HAND.z[1] - HAND.z[0]) * c / N];
      const w = turned(local, hand.yaw, hand.pitch), d = [hand.x + w[0] - pose.x, hand.y + w[1] - pose.y, hand.z + w[2] - pose.z];
      const high = d[0] * n[0] + d[1] * n[1] + d[2] * n[2];
      if (high <= 0) continue; // (behind the face's plane: it cannot be in front of the face)
      assert.ok(high < E - 0.02, `yaw ${yaw}: the hand is not up at the eye (${high.toFixed(3)} of ${E})`);
      const k = E / (E - high), u = (d[0] * across[0] + d[1] * across[1] + d[2] * across[2]) * k, v = (d[0] * up[0] + d[1] * up[1] + d[2] * up[2]) * k;
      const clear = Math.max(Math.abs(u) - WRIST.w / 2, Math.abs(v) - WRIST.h / 2);
      least = Math.min(least, clear);
      assert.ok(clear > 0, `yaw ${yaw}, sway ${sway}: a point of the hand lies ${(-clear * 1000).toFixed(0)} mm inside the face as the eye sees it`);
    }
  }
  assert.ok(least > 0.004, `and by a clear margin (${(least * 1000).toFixed(1)} mm on the face's plane)`);
});

test('the face stands level and square before the eye, and all of it is in the picture', () => {
  for (const yaw of [0, 73, 200, 301]) for (const sway of SWAYS) {
    const { pose } = raisedArm(yaw, undefined, sway), eye = wristEye(pose);
    const fwd = [pose.x - eye.x, pose.y - eye.y, pose.z - eye.z], far = Math.hypot(...fwd), f = fwd.map((v) => v / far);
    near(f, pose.n.map((v) => -v), 'the eye looks straight down the face\'s own line');
    // The eye's own right and up, with the sky up (no roll): the face's edges lie along them.
    const r0 = [f[2], 0, -f[0]], rl = Math.hypot(...r0), right = r0.map((v) => v / rl), up = [f[1] * right[2] - f[2] * right[1], f[2] * right[0] - f[0] * right[2], f[0] * right[1] - f[1] * right[0]].map((v) => -v);
    const seen = wristCorners(pose).map((c) => { const d = [c[0] - eye.x, c[1] - eye.y, c[2] - eye.z]; const z = d[0] * f[0] + d[1] * f[1] + d[2] * f[2]; return [(d[0] * right[0] + d[1] * right[1] + d[2] * right[2]) / z, (d[0] * up[0] + d[1] * up[1] + d[2] * up[2]) / z]; });
    assert.ok(Math.abs(Math.abs(seen[0][1]) - Math.abs(seen[1][1])) < 1e-9 && Math.abs(seen[0][1] - seen[1][1]) < 1e-9, `yaw ${yaw}: its top edge is level in the picture`);
    assert.ok(Math.abs(seen[1][0] - seen[2][0]) < 1e-9, 'and its side edge upright');
    for (const [wide, tall] of [[16, 9], [16, 10], [4, 3], [9, 16]]) {
      const tan = Math.tan((70 * Math.PI) / 360), sx = 1 / (tan * (wide / tall)), sy = 1 / tan, zoom = wristZoom(sx, sy);
      for (const [x, y] of seen) assert.ok(Math.abs(x * sx * zoom) <= WRIST.fill + 0.01 && Math.abs(y * sy * zoom) <= WRIST.fill + 0.01, `${wide}:${tall}: a corner at ${(x * sx * zoom).toFixed(2)}, ${(y * sy * zoom).toFixed(2)} is in the picture`);
    }
  }
});

test('the wrist is carried with its body: a frame on, running and turning, the eye is still over the face', () => {
  for (const yaw of [0, 80, 190]) for (const [dx, dy, dz, turn] of [[0.09, 0, 0.02, 0], [0, 0.06, 0, 0], [0.05, 0.02, -0.08, 6], [-0.4, 0, 0.3, -25]]) {
    const then = raisedArm(yaw), now = raisedArm(yaw + turn, { x: 3 + dx, y: 1.7 + dy, z: -2 + dz });
    const kept = carried(then.pose, then.me, now.me);
    near([kept.x, kept.y, kept.z].map((v) => +v.toFixed(9)), [now.pose.x, now.pose.y, now.pose.z].map((v) => +v.toFixed(9)), 'it is where the wrist is now');
    assert.ok(Math.abs(kept.yaw - now.pose.yaw) < 1e-9 || Math.abs(Math.abs(kept.yaw - now.pose.yaw) - 2 * Math.PI) < 1e-9, 'turned as it is now');
    assert.ok(Math.abs(kept.pitch - now.pose.pitch) < 1e-9, 'and tipped as it is now');
    const stale = Math.hypot(then.pose.x - now.pose.x, then.pose.y - now.pose.y, then.pose.z - now.pose.z);
    if (stale > 0.05) assert.ok(stale > WRIST.h / 2, 'which, uncarried, was off the face by more than half its height');
  }
  const alone = raisedArm(0).pose;
  assert.equal(carried(alone, null, null), alone, 'with nothing to carry it by it is itself');
});
