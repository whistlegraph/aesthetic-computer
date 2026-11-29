import test from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { WRIST, TAPE_COLS, wristCorners, tapeCamera, insetTriangles, tapePlan, fallenPose, wristPath, escapeStep, wristPose, wristEye, wristZoom, wristDetail, paintWrist, wristPixels, tapeDots } from '../wrist.mjs';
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
  assert.match(client, /shown = null;/, 'no moment of a tape is ever shown as the room');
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
  for (const later of ['if (lockOn && seat >= 0 && gamepad.cancel']) assert.ok(client.indexOf(later) > b, 'before B\'s other meanings');
  assert.ok(!/LEAVES_TAPE = new Set\(\[[^\]]*'Escape'/.test(client), 'Escape is not also a step');
});

test('the page is served wrist.mjs', async () => {
  const server = await readFile(new URL('../server.mjs', import.meta.url), 'utf8');
  assert.match(server, /'wrist',/);
  for (const file of ['view.mjs', 'client.mjs']) assert.match(await readFile(new URL(`../${file}`, import.meta.url), 'utf8'), /from '\.\/wrist\.mjs'/);
});
