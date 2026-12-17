import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, HZ, move, spawn } from '../world.mjs';
import { FOOTWORK, clearFootwork } from '../footwork.mjs';
import { command, reconcile } from '../net.mjs';
import { Match } from '../match.mjs';

const start = () => ({ ...spawn(0), x: 0, z: 0, yaw: 0, onGround: true });
const step = (p, input = {}, walls = []) => move(p, { yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, ...input }, [], 0, walls, false, null, 128);
const wait = (p, ticks, input = {}) => {
  for (let i = 0; i < ticks; i++) p = step(p, input);
  return p;
};
const dodge = input => step(step(step(start(), input)), input);
const press = { buttons: 1, jumpPressed: true };

test('double taps dodge in all four camera-relative directions without changing aim', () => {
  for (const [fwd, right, yaw, x, z] of [
    [1,0,0,0,1], [-1,0,0,0,-1], [0,1,0,-1,0], [0,-1,0,1,0],
    [1,0,90,1,0], [0,1,90,0,1],
  ]) {
    const p = dodge({ fwd, right, yaw });
    assert.ok(!p.onGround && p.vy > 0 && p.vy < CFG.jumpVelocity);
    assert.ok(p.vx*x + p.vz*z > CFG.runSpeed);
    assert.equal(p.yaw, yaw);
    assert.equal(p.dashTap, undefined);
  }
});

test('holding, opposite taps, packet gaps and expired taps cannot dodge', () => {
  const input = { right: 1 };
  const first = step(start(), input);
  assert.ok(wait(first, 20, input).onGround);
  assert.ok(step(step(first), { right: -1 }).onGround);
  assert.ok(step(step(first, { noInput: true }), input).onGround);
  const expired = wait(first, FOOTWORK.dashTicks + 1);
  assert.equal(expired.dashTap, undefined);
  assert.equal(expired.dashHeld, undefined);
  assert.ok(step(expired, input).onGround);
  assert.ok(step(step(first), { right: 1, buttons: 2 }).onGround);
  const cleared = clearFootwork({ ...first });
  assert.equal(cleared.dashTap, undefined);
  assert.equal(cleared.dashHeld, undefined);
});

test('holding through landing requires two fresh ground taps to dodge', () => {
  const input = { fwd: 1 };
  for (const launch of [step(start(), { ...input, ...press }), dodge(input)]) {
    let p = launch;
    assert.ok(!p.onGround);
    for (let i = 0; i < HZ * 2 && !p.onGround; i++) p = step(p, input);
    assert.ok(p.onGround);
    p = step(p, input);
    assert.equal(p.dashTap, undefined);
    p = step(step(p), input);
    assert.ok(p.onGround, 'first fresh press after landing only arms the dodge');
    p = step(step(p), input);
    assert.ok(!p.onGround && p.vz > CFG.runSpeed);
  }
});

test('holding through crouch release never creates a direction press', () => {
  const input = { right: -1 };
  for (const initial of [start(), step(start(), input)]) {
    let p = step(initial, { ...input, buttons: 2 });
    assert.equal(p.dashTap, undefined);
    p = step(p, input);
    assert.equal(p.dashTap, undefined);
    p = step(step(p), input);
    assert.ok(p.onGround, 'first fresh press after uncrouching only arms the dodge');
    p = step(step(p), input);
    assert.ok(!p.onGround && p.vx > CFG.runSpeed);
  }
});

test('a dodge respects walls and permits a single jump during its rise', () => {
  const wall = { type: 'box', xMin: -4, xMax: 4, yMin: 0, yMax: 8, zMin: 1, zMax: 2 };
  let p = dodge({ fwd: 1 });
  const boosted = step(step(p), press);
  assert.ok(boosted.vy > p.vy && boosted.vz > CFG.runSpeed);
  assert.equal(boosted.airJump, false);
  for (let i = 0; i < 12; i++) p = step(p, { fwd: 1 }, [wall]);
  assert.ok(p.z <= wall.zMin - CFG.playerRadius + 1e-8);
});

test('every airborne tick after a jump or dodge accepts one full second jump', () => {
  for (const launch of [step(start(), press), dodge({ fwd: 1 })]) {
    let p = launch, rising = 0, falling = 0;
    for (let tick = 1; !p.onGround && tick <= HZ; tick++) {
      if (p.vy > 0) rising++;
      if (p.vy < 0) falling++;
      const second = step(p, press);
      assert.equal(second.vy, CFG.jumpVelocity - CFG.gravity / HZ, `lift on tick ${tick}`);
      assert.equal(second.airJump, false);
      assert.equal(second.footBuffer, undefined);
      assert.equal(step(second, press).vy, step(second).vy, 'no third jump');
      p = step(p);
    }
    assert.ok(p.onGround && rising && falling);
    assert.equal(p.airJump, undefined);
    assert.equal(step(p, press).airJump, true);
  }
});

test('tucking or flipping does not spend the second jump', () => {
  for (const fwd of [0, 1]) {
    const takeoff = step(start(), { ...press, buttons: 3, fwd });
    const tucked = wait(takeoff, 6, { buttons: 2, fwd });
    assert.equal(tucked.footTrick, fwd ? 'frontflip' : undefined);
    const second = step(tucked, { ...press, buttons: 3, fwd });
    assert.equal(second.vy, CFG.jumpVelocity - CFG.gravity / HZ);
    assert.equal(second.airJump, false);
  }
});

test('holding never spends a jump, even through the peak, a packet gap or landing', () => {
  const launch = step(start(), press);
  const held = wait(launch, 24, { buttons: 1, jumpPressed: false });
  assert.ok(held.vy < 0 && held.airJump);
  const gap = step(held, { noInput: true });
  assert.equal(step(gap, { buttons: 1 }).vy, step(gap).vy);
  assert.ok(wait(gap, HZ, { buttons: 1 }).onGround);
  assert.equal(clearFootwork({ ...launch }).airJump, undefined);
});

test('a long fall off a high platform does not weaken the second jump', () => {
  const ledge = { type: 'box', platform: true, xMin: -3, xMax: 3, zMin: -3, zMax: 3, yMin: 98, yMax: 100 };
  let falling = step({ ...start(), y: 100 + CFG.eyeHeight, z: 2, vz: 8 }, press, [ledge]);
  for (let i = 0; i < 2 * HZ; i++) falling = step(falling, {}, [ledge]);
  assert.ok(falling.vy < -20);
  assert.equal(step(falling, press, [ledge]).vy, CFG.jumpVelocity - CFG.gravity / HZ);
});

test('a falling snapshot keeps the second jump for prediction and the server', () => {
  const match = new Match(), seat = match.join(), slot = match.seats[seat];
  match.half = 128;
  slot.player = { ...start(), seat };
  const inputs = Array.from({ length: 40 }, (_, i) => command({
    seq: i + 1, yaw: 0, pitch: 0, fwd: 0, right: 0,
    buttons: i === 0 || i >= 36 ? 1 : 0, jumpPressed: i === 0 || i === 36,
  }));
  let snapshot;
  for (const input of inputs) {
    match.input(seat, [input]);
    match.step();
    if (input.seq === 34) snapshot = structuredClone(match.snapshot().players[seat]);
  }
  assert.ok(snapshot.vy < 0 && snapshot.airJump);
  const predicted = reconcile(snapshot, inputs, 34, [], 34, [], false, null, match.half).player;
  assert.ok(slot.player.vy > 0);
  assert.equal(slot.player.airJump, false);
  for (const key of ['y', 'vy', 'airJump', 'footBuffer'])
    assert.equal(predicted[key], slot.player[key], key);
});

test('server and prediction replay the same dodge jump from a snapshot between taps', () => {
  const match = new Match(), seat = match.join(), slot = match.seats[seat];
  match.half = 128;
  slot.player = { ...start(), seat };
  const inputs = Array.from({ length: 14 }, (_, i) => command({
    seq: i + 1, yaw: 0, pitch: 0, fwd: 0, right: i === 0 || i === 3 ? 1 : 0,
    buttons: i === 9 ? 1 : 0, jumpPressed: i === 9,
  }));
  let snapshot;
  for (const input of inputs) {
    match.input(seat, [input]);
    match.step();
    if (input.seq === 2) snapshot = structuredClone(match.snapshot().players[seat]);
  }
  const predicted = reconcile(snapshot, inputs, 2, [], 2, [], false, null, match.half).player;
  assert.ok(slot.player.vx < -CFG.runSpeed && slot.player.vy > 0);
  for (const key of ['x', 'y', 'z', 'vx', 'vy', 'vz', 'airJump', 'dashTap', 'dashHeld'])
    assert.deepEqual(predicted[key], slot.player[key], key);
});

test('a directed stick click uses the WASD dash, without a centre or midair launch', () => {
  const click = { dashPressed: true };
  for (const axis of [{fwd:1}, {fwd:-1}, {right:1}, {right:-1}]) {
    const p = step(start(), {...axis,...click}), tapped = dodge(axis);
    for (const key of ['vx','vy','vz','airJump','dashTap']) assert.equal(p[key], tapped[key], key);
    const again = step(p, {...axis,...click});
    assert.equal(again.vy, step(p, axis).vy);
  }
  for (const input of [click, {...click,fwd:1,buttons:2}, {...click,fwd:1,noInput:true}])
    assert.ok(step(start(), input).onGround);
  const raw = {seq:1,yaw:0,pitch:0,right:.7,fwd:.7};
  assert.equal(command({...raw,dashPressed:1}).dashPressed, undefined);
  const diagonal = step(start(), command({...raw,...click}));
  assert.ok(diagonal.vz > 0 && Math.abs(diagonal.vx + diagonal.vz) < 1e-6);
  assert.ok(Math.abs(Math.hypot(diagonal.vx,diagonal.vz) - step(start(),{...click,fwd:1}).vz) < .01);
});

test('a held direction plus L3 and an apex jump agree on client and server', () => {
  const match = new Match(), seat = match.join(), slot = match.seats[seat];
  match.half = 128;
  slot.player = { ...start(), seat };
  const inputs = Array.from({ length: 12 }, (_, i) => command({
    seq:i+1, yaw:90, pitch:0, fwd:1, right:0, dashPressed:i===3, jumpPressed:i===8, buttons:i===8 ? 1 : 0,
  }));
  let snapshot;
  for (const input of inputs) {
    match.input(seat,[input]);
    match.step();
    if (input.seq === 2) snapshot = structuredClone(match.snapshot().players[seat]);
  }
  const predicted = reconcile(snapshot, inputs, 2, [], 2, [], false, null, match.half).player;
  assert.ok(slot.player.vx > CFG.runSpeed && slot.player.vy > FOOTWORK.dashLift);
  for (const key of ['x','y','z','vx','vy','vz','airJump','dashTap','dashHeld'])
    assert.deepEqual(predicted[key], slot.player[key], key);
});
