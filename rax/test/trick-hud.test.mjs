import test from 'node:test';
import assert from 'node:assert/strict';
import { Projector } from '../project.mjs';
import { direction, rayBox } from '../world.mjs';
import { backflipPose, headUp, firstPersonFlip, unbankSight, movementHints, touchTricks, trickHints, trickResult, TRICK_SHOWN_MS } from '../trick-hud.mjs';
import { FOOTWORK } from '../footwork.mjs';

const player = { life: 1, alive: true, onGround: true, vx: 0, vz: 0 };
test('each seat gets bindings for its movement context and input device', () => {
  assert.deepEqual(trickHints({ ...player, vx: 8 }, 'keys'), ['hold {shift} to slide']);
  assert.deepEqual(trickHints({ ...player, vx: 8 }, 'pad'), ['hold [B] to slide']);
  assert.doesNotMatch(trickHints({ ...player, vx: 8 }, 'pad', null, true).join(), /slide/);
  if (FOOTWORK.hopChain >= 3) assert.match(trickHints({ ...player, hopChain: 2, hopWindow: 4 }, 'pad').join(), /\[A\].*triple/);
  else assert.deepEqual(trickHints(player, 'keys'), []);
  assert.match(trickHints({ ...player, crouchT: 1 }, 'keys').join(), /space.*jump.*in air:.*c.*w.*a.*s.*d.*flip/);
  assert.deepEqual(trickHints({ ...player, footTrick: 'wall run' }, 'keys'), ['{space} kick off wall']);
  assert.deepEqual(trickHints(player, 'touch', 'tap'), []);
  const bike = { ...player, bike: true };
  assert.deepEqual(trickHints(bike, 'touch', 'tap'), []);
  assert.deepEqual(trickHints(bike, 'touch', 'sticks'), []);
  assert.deepEqual(trickHints(bike, 'pad'), []);
});
test('confirmed trick names belong to one seat and life and expire without replaying', () => {
  const state = {};
  const see = (p, t, seat = 0) => trickResult(state, p, seat, t);
  assert.equal(see({ ...player, footAward: { seq: 3, name: 'slide' } }, 0), null);
  const current = { ...player, footAward: { seq: 5, name: 'wall jump' } };
  assert.equal(see(current, 100), 'wall jump');
  assert.equal(see(current, 100 + TRICK_SHOWN_MS + 100), null);
  const next = { ...current, bikeAward: { seq: 7, name: '360' } };
  assert.equal(see(next, 100 + TRICK_SHOWN_MS + 400), '360');
  const reconnected = { ...player, inputEpoch: 1 };
  assert.equal(see(reconnected, 1620), null);
  assert.equal(see({ ...reconnected, bikeAward: { seq: 2, name: '180' } }, 1640), '180');
  assert.equal(see(next, 1700, 1), null);
  assert.equal(see({ ...next, life: 2 }, 1800, 1), null);
});
test('a backflip turns the full rig about its hips and ends at its normal orientation', () => {
  const p = { ...player, x: 2, y: 4, z: 3, yaw: 0, footTrick: 'backflip', footFrames: FOOTWORK.backflipTicks / 2 };
  const pose = backflipPose(p, 1.2);
  const feet = pose(2, 1.2, 3), hip = pose(2, 2.1, 3), left = pose(2.2, 2.1, 3);
  assert.ok(Math.abs(feet[1] - 3) < 1e-6);
  assert.deepEqual(hip.slice(0, 3), [2, 2.1, 3]);
  assert.deepEqual(left.slice(0, 3), [2.2, 2.1, 3]);
  assert.equal(backflipPose({ ...p, footFrames: FOOTWORK.backflipTicks }, 1.2), null);
});
test('a sideflip turns the body over its front, its top going the way it leaps', () => {
  const p = { ...player, x: 0, y: 4, z: 0, yaw: 0, footTrick: 'sideflip', flipSide: 1, footFrames: FOOTWORK.backflipTicks / 2 };
  const pose = backflipPose(p, 1.2);
  const head = pose(0, 3, 0), feet = pose(0, 1.2, 0);
  assert.ok(head[1] < feet[1], 'upside down halfway');
  const quarter = backflipPose({ ...p, footFrames: Math.round(FOOTWORK.backflipTicks * 0.35) }, 1.2)(0, 3, 0);
  assert.ok(quarter[0] < 0, 'its top goes to its right, (-cos, sin) of its yaw');
});

test('left and right side flips bank toward travel and preserve the centre and free-aim hit rays', () => {
  const dot = (a, b) => a.reduce((v, n, i) => v + n * b[i], 0);
  const eye = { x: 0, y: 2, z: 0 };
  for (const yaw of [0, 75, 178, 248]) for (const side of [-1, 1]) {
    const base = { ...player, footTrick: 'sideflip', flipSide: side };
    const dir = direction(yaw, 22), to = { x: dir.x, y: eye.y + dir.y, z: dir.z };
    const camera = new Projector({});
    camera.camera(eye, to, 1.6);
    const right = camera.right, up = camera.up, forward = camera.forward;
    for (const step of [0, .25, .5, .75, 1]) {
      const result = firstPersonFlip({ ...base, footFrames: step * FOOTWORK.backflipTicks });
      camera.camera(eye, to, 1.6, result.bank);
      if (step === .25) assert(dot(camera.up, right) * side > .6, 'head tips toward strafe');
      if (step === 0 || step === 1) assert.equal(result.spread, 0);
      if (step === .5) assert.equal(result.spread, 2);
      assert.deepEqual(camera.forward, forward);
      for (const [x, y] of [[0, 0], [.18, -.11]]) {
        const [dx, dy] = unbankSight(x, y, result.bank);
        const ray = forward.map((v,i) => v + dx * camera.right[i] + dy * camera.up[i]);
        const want = forward.map((v,i) => v + x * right[i] + y * up[i]);
        assert(ray.every((v,i) => Math.abs(v - want[i]) < 1e-12));
        const box = {};
        for (const [i, axis] of ['x', 'y', 'z'].entries()) {
          box[axis + 'Min'] = eye[axis] + 15 * want[i] - .1;
          box[axis + 'Max'] = eye[axis] + 15 * want[i] + .1;
        }
        assert(rayBox(eye, {x:ray[0],y:ray[1],z:ray[2]}, box, 25) < 16);
      }
    }
  }
});

test('layout and diagonals share the same head orientation in the rig and landing math', () => {
  for(const yaw of [0,70,180]) for(const direction of [-135,-45,45,135]) for(const layoutT of [0,.5,1]) {
    const axis=direction*Math.PI/180, p={x:0,y:3,z:0,yaw,footTrick:'sideflip',flipSide:Math.sign(axis),
      flipAngle:axis,flipHeading:yaw*Math.PI/180-axis,flipTicks:30,footFrames:9,layoutT};
    const rotate=backflipPose(p,0), head=rotate(0,1.9,0), hip=rotate(0,.9,0);
    assert.ok(Math.abs(head[1]-hip[1]-headUp(p))<1e-10);
    assert.ok(Math.abs(Math.hypot(...head.slice(0,3).map((v,i)=>v-hip[i]))-1)<1e-10);
    const view=firstPersonFlip(p);
    assert.ok(Math.abs(view.pitch)>.3 && Math.abs(view.bank)>.3 && Number.isFinite(view.yaw));
  }
  assert.equal(headUp({}),1);
  assert.ok(Math.abs(headUp({yaw:55,layoutT:1}))<1e-10);
  assert.ok(Math.abs(headUp({footTrick:'frontflip',footFrames:15,flipTicks:30})+1)<1e-10);
});

// 👁️ (2026-12-04) Looking down in a sideflip the view turns with the body about its front, not round the picture's middle.
test('a first-person flip turns the eye as the body turns', async () => {
  const { flipEye } = await import('../trick-hud.mjs');
  const { FOOTWORK } = await import('../footwork.mjs').catch(() => ({ FOOTWORK: { backflipTicks: 40 } }));
  const ticks = FOOTWORK?.backflipTicks || 40, c = Math.cos(80 * Math.PI / 180), s = Math.sin(80 * Math.PI / 180);
  const basis = { forward: [0, -s, c], right: [-1, 0, 0], up: [0, c, s] }; // looking down, facing +z
  const p = { x: 0, y: 10, z: 0, yaw: 0, footTrick: 'sideflip', footFrames: ticks * 0.3264, flipTicks: ticks, flipSide: 1 }; // (eased to a quarter turn)
  const quarter = flipEye(p, { x: 0, y: 10, z: 0 }, 9.2, basis);
  assert.ok(Math.abs(quarter.up[2] - s) < 1e-6, 'the picture keeps its top along the flip');
  assert.ok(quarter.forward[1] > -0.2 && Math.abs(quarter.forward[0]) > 0.9, 'a downward look sweeps to the side');
  const off = flipEye({ ...p, footTrick: null }, { x: 0, y: 10, z: 0 }, 9.2, basis);
  assert.equal(off, null);
});

test('idle movement survives onboarding and flips repeat the current movement binding',()=>{
  const swim={...player,onGround:false,swimming:true};
  for (const [input,move,combo] of [['keys','{w}{a}{s}{d}','{c} + {w}{a}{s}{d}'],['pad','[LS]','[B] + [LS]']]) {
    assert.deepEqual(movementHints(player,input,{still:true,learning:false}),[move+' move']);
    assert.deepEqual(movementHints(swim,input,{still:true}),[move+' swim']);
    assert.deepEqual(trickHints(swim,input),[combo+' flip']);
    assert.deepEqual(trickHints({...swim,footTrick:'frontflip'},input),['hold '+combo+' to link']);
    for (const key of ['boat','frozen','seaTicks','limp','balloon']) {
      assert.deepEqual(trickHints({...swim,[key]:true},input),[]);
      assert.deepEqual(movementHints({...swim,[key]:true},input,{still:true}),[]);
    }
  }
  assert.deepEqual(trickHints(swim,'pad',null,true),[]);
  assert.deepEqual(trickHints(swim,'touch'),[]);
  assert.deepEqual(movementHints(player,'pad',{still:true,stickless:true}),['[DV] / [L] / [R] move']);
  assert.deepEqual(trickHints(swim,'pad',null,false,true,true),['[B] + [DV] / [L] / [R] flip']);
});

test('a Campfire rider gets steering and docking directions instead of a jump tip',()=>{
  const p={...player,obbyRide:[2],fireLift:{n:2,along:.56}};
  const opts={learning:true,campfire:{song:'fire'}};
  for (const [input,keys] of [['keys','{w}{a}{s}{d}'],['pad','[LS]'],['touch','Drag to']]) {
    assert.deepEqual(movementHints(p,input,opts),[keys+' steer to pad 3']);
    assert.deepEqual(trickHints(p,input),[]);
  }
  assert.deepEqual(movementHints(p,'touch',{...opts,touchScheme:'tap'}),['Hold to steer to pad 3']);
  assert.deepEqual(touchTricks(p,'duck'),[]);
  p.fireLift.along=1;
  opts.campfire.lifts={3:{back:42}};
  assert.deepEqual(movementHints(p,'keys',opts),['Waiting for pad 3']);
  assert.deepEqual(movementHints({...p,fireLift:null},'keys',opts),['Passenger on pad 2']);
  assert.deepEqual(movementHints({...p,fireLift:null},'keys',{campfire:{song:'fire',summitAt:42}}),[]);
  assert.deepEqual(movementHints(player,'keys',opts),['{w}{a}{s}{d} move']);
  assert.deepEqual(movementHints(player,'keys',{learning:true}),['{space} jump']);
});

test('idle players learn the pocket camera and the way back on their own controls', () => {
  const kite = {still:true, learning:true, povkite:true, touchScheme:'sticks'};
  for (const [input, control] of [['keys','wheel'], ['pad','hold [Y] + [LS]'], ['touch','pinch on right']]) {
    const lines = options => movementHints(player, input, {...kite, ...options});
    assert.ok(lines().at(-1).startsWith(control));
    assert.match(lines().at(-1), /POVkite/);
    assert.match(movementHints({...player,swimming:true},input,kite).at(-1), /POVkite/);
    assert.match(lines({third:true}).at(-1), /reel in/);
    for (const muted of [{learning:false}, {locked:true}, {povkite:false}, {still:false}])
      assert.doesNotMatch(lines(muted).join(' '), /POVkite/);
  }
});

test('touch tips follow the Duck combo and the current ride', () => {
  assert.deepEqual(touchTricks(player,null),[]);
  assert.deepEqual(touchTricks(player,'duck'),['Double-tap Duck to go prone','Triple-tap Duck to go limp']);
  assert.match(touchTricks({...player,onGround:false},'duck')[0],/lay out/);
  assert.deepEqual(touchTricks({...player,prone:true,postureWindow:8},'duck'),['Tap Duck again to go limp']);
  assert.deepEqual(touchTricks({...player,prone:true},null),['Tap Duck to stand']);
  assert.deepEqual(touchTricks({...player,limp:true},null),['Tap Duck to stand']);
  assert.deepEqual(touchTricks({...player,bike:true,monowheel:{type:'skateboard'}},'duck'),['Hold Duck for a higher ollie']);
  assert.deepEqual(touchTricks({...player,swimming:true},'duck'),[]);
  assert.match(touchTricks({...player,onGround:false,airJump:true},'jump')[0],/anytime in the air/);
  assert.deepEqual(touchTricks({...player,onGround:false,airJump:false},'jump'),[]);
  assert.deepEqual(touchTricks(player,'jump'),[]);
  assert.match(touchTricks({...player,wings:2},'jump')[0],/glide/);
});
