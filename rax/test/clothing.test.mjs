import test from 'node:test';
import assert from 'node:assert/strict';
import { avatarParts, createSwathe } from '../../system/public/aesthetic.computer/lib/rax-avatar.mjs';
import { outfitFor, bodyPattern, wearOutfit, swingHem, fitHem, drapeHem } from '../clothing.mjs';
import { model, tint } from '../paint.mjs';
import { skinOf, wearAll, SKIN_FLOATS, SMOOTH_SURFACE } from '../skin.mjs';

const body = avatarParts(), outfit = outfitFor('jeffrey');
const plain = bodyPattern(body.torso, null, 10), dressed = bodyPattern(body.torso, outfit, 10);

test('only the bare member handle selects the outfit', () => {
  assert.ok(outfit);
  assert.equal(outfitFor('JeFfReY'), outfit);
  for (const handle of [null, undefined, '', '@jeffrey', 'guest:jeffrey', 'jeffrey2', 'jeffrey ', 'cheese'])
    assert.equal(outfitFor(handle), null);
});

test('the tee hangs away from the waist and the cuffs turn in above the joints', () => {
  const width = torso => Math.max(...torso.flat().filter(q => q.p[1] < 1).map(q => q.p[0]));
  assert.ok(width(outfit.torso) > width(body.torso) + .05);
  for (const [k, limb] of dressed.limbs.entries()) {
    const open = limb.rings.filter(([section,,,fabric]) => section === 1 && fabric);
    const radius = Math.max(...open.map(r => r[2]));
    assert.ok(open.every(([,t]) => t < 1));
    assert.ok(radius > open.at(-1)[2] + .02);
    const end = rings => rings.slice(rings.findIndex(([s,t]) => s === 1 && t === 1));
    assert.deepEqual(end(limb.rings), end(plain.limbs[k].rings));
    const [root, upper, lower] = limb.shadowRanges;
    assert.ok(root[1] > upper[0] && upper[1] > lower[0]);
    assert.equal(limb.at + lower[1], dressed.limbs[k+1]?.at ?? dressed.fabric.length*3);
  }
  const paint = outfit.paint(() => 0x0088ff);
  assert.equal(paint(outfit.torso.at(-1)[0].p), 0x0088ff, 'the neck keeps the palette');
  for (const part of [outfit.torso, outfit.upperArm(.30), outfit.thigh(.37)]) {
    const mesh = model(({tri}) => createSwathe(tint)(tri, part, paint));
    assert.ok(mesh.length && mesh.every(Number.isFinite));
    assert.ok(part.flat().every(q => paint(q.p) === (q.fabric?.ink ?? 0x0088ff)));
  }
});

test('full, distant and rigid bodies keep both prints on the correct faces', () => {
  const prints = { front: 42, back: 43 };
  function check(mesh, ids) {
    wearAll(mesh, 8);
    wearOutfit(mesh, dressed, prints, ids);
    const skin = skinOf(mesh), printed = [];
    for (let i = 0; i < skin.length; i += SKIN_FLOATS) {
      const key = skin[i];
      if (key !== prints.front && key !== prints.back) continue;
      printed.push(...skin.subarray(i, i + SKIN_FLOATS));
      for (let j = 0; j < 3; j++) {
        const at = i/SKIN_FLOATS*18 + j*6;
        const [u,v] = skin.subarray(i+1+2*j, i+3+2*j);
        assert.ok(u > 0 && u < 1 && v > 0 && v < 1);
        assert.ok((key === prints.front ? 1 : -1) * mesh[at+2] >= -1e-5);
      }
    }
    assert.ok(printed.includes(prints.front) && printed.includes(prints.back));
    assert.ok(skin.includes(SMOOTH_SURFACE), 'the shorts keep their matte surface');
    return printed;
  }
  function live(map) {
    assert.ok(map.length <= 12000, 'fits the reel topology');
    assert.ok(map.every((id, i) => i < 6 ? id === -1 : id >= 0 && id < dressed.fabric.length));
    const mesh = new Float32Array(map.length*6);
    for (let i = 6; i < map.length && map[i]*3 < dressed.trunk.length; i++)
      mesh.set(dressed.trunk.subarray(map[i]*3, map[i]*3+3), i*6);
    return check(mesh, map);
  }
  const torso = model(({tri}) => createSwathe(tint)(tri, outfit.torso, outfit.paint(0)));
  const full = live(dressed.map);
  assert.deepEqual(check(torso), full);
  assert.ok(live(dressed.low).length < full.length);
});

test('the hem trails a run, settles, and resets if the wearer leaves the view', () => {
  for (const hz of [30, 60, 144]) {
    const hem = {}, running = { vf: 6, vs: 1.5 };
    for (let i = 0; i <= hz/2; i++) swingHem(hem, running, 1000*i/hz);
    assert.ok(Math.abs(hem.x - .0073) < .001 && Math.abs(hem.z + .0227) < .001);
    for (let i = hz/2+1; i <= 2*hz; i++) swingHem(hem, {}, 1000*i/hz);
    assert.ok(Math.hypot(hem.x, hem.z) < .0001);
    swingHem(hem, running, 2016);
    swingHem(hem, running, 3000);
    assert.deepEqual([hem.x, hem.z, hem.vx, hem.vz], [0,0,0,0]);
  }
});

test('the hem lags a turn across the yaw seam and ignores duplicate frames', () => {
  const hem = {};
  swingHem(hem, {yaw: Math.PI-.02}, 0);
  swingHem(hem, {yaw: -Math.PI+.02}, 16);
  assert.ok(hem.turn < 0 && hem.turn > -.01);
  const once = { ...hem };
  swingHem(hem, {yaw: -Math.PI+.02}, 16);
  assert.deepEqual(hem, once);
  swingHem(hem, {}, 500);
  assert.deepEqual([hem.turn, hem.spin], [0,0]);
});

test('a knee or a sleeve lifts its side of the tee in the leaning torso frame', () => {
  const cr = Math.cos(.35), sr = Math.sin(.35), cp = Math.cos(.4), sp = Math.sin(.4);
  const joints = new Float64Array(48), hem = {};
  swingHem(hem, {}, 0);
  const fl = { cr, sr, cp, sp, joints, hem, on:[0,0,1,1], gut:0, twist:0 };
  const turn = (x,y,z) => [x*cr-y*sr, (x*sr+y*cr)*cp-z*sp, (x*sr+y*cr)*sp+z*cp];
  joints.set(turn(-.125,.74,0), 27);
  joints.set(turn(-.125,.74,.37), 30);
  joints.set(turn(.125,.74,0), 39);
  joints.set(turn(.125,.37,0), 42);
  fitHem(fl);
  const raised = [-.18,.75,.16], planted = [.18,.75,.16];
  drapeHem(fl, 1, raised);
  drapeHem(fl, 1, planted);
  assert.ok(raised[1] > .86 && raised[1] < .9 && raised[2] > .16);
  assert.deepEqual(planted, [.18,.75,.16]);
  fl.on[2] = 0;
  fl.on[0] = 1;
  joints.set(turn(.27,1.27,0), 3);
  joints.set(turn(.48,1.49,0), 6);
  fitHem(fl);
  assert.equal(hem.right, 0, 'a hidden leg cannot hold the fabric up');
  const back = [.18,.75,-.16];
  drapeHem(fl, 1, back);
  assert.ok(back[1] > .78 && back[1] < .8);
});
