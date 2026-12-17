import test from 'node:test';
import assert from 'node:assert/strict';
import { spawn, move, CFG, HZ } from '../world.mjs';
import { FOOTWORK } from '../footwork.mjs';
import { command, interpolate, reconcile } from '../net.mjs';
import { Match } from '../match.mjs';

const body = overrides => ({ ...spawn(0), x: 0, z: 0, yaw: 0, ...overrides });
const wall = { type: 'box', xMin: -1, xMax: 0, yMin: 0, yMax: 20, zMin: -50, zMax: 50 };
const walk = (p, cmd = {}, walls = []) => move(p, { yaw: 0, fwd: 1, right: 0, buttons: 0, ...cmd }, [], 0, walls, false, null, 128);
const repeat = (p, n, cmd, walls) => { for (let i = 0; i < n; i++) p = walk(p, cmd, walls); return p; };
const land = (p, cmd, walls) => {
  let n = 0;
  while (!p.onGround && n++ < HZ * 3) p = walk(p, cmd, walls);
  assert.ok(p.onGround, 'lands');
  return p;
};

test('with the chain off, a jump at each landing is the same plain jump and awards nothing', { skip: FOOTWORK.hopChain > 1 }, () => {
  let p = repeat(body(), 16);
  const lift = [];
  for (let hop = 1; hop <= 3; hop++) {
    p = walk(p, { buttons: 1, seq: 60 * hop });
    assert.equal(p.hopChain, 1);
    lift.push(p.vy);
    p = land(p, { seq: 60 * hop + 59 });
    assert.equal(p.footAward, undefined);
  }
  assert.equal(lift[1], lift[0]);
  assert.equal(lift[2], lift[0]);
});

test('landing taps give three different jump heights, then reset; waiting clears the chain', { skip: FOOTWORK.hopChain < 3 }, () => {
  let p = repeat(body(), 16);
  const lift = [], awarded = [];
  for (let hop = 1; hop <= 4; hop++) {
    p = walk(p, { buttons: 1, seq: 60 * hop });
    assert.equal(p.hopChain, hop === 4 ? 1 : hop);
    lift.push(p.vy);
    p = land(p, { seq: 60 * hop + 59 });
    awarded.push(p.footAward?.name);
    assert.equal(p.footTrick, undefined);
  }
  assert.ok(lift[1] > lift[0] && lift[2] > lift[1]);
  assert.equal(lift[3], lift[0]);
  assert.deepEqual(awarded.slice(0, 3), [undefined, 'double jump', 'triple jump']);
  p = repeat(p, FOOTWORK.landingWindow + 1);
  assert.equal(walk(p, { buttons: 1 }).hopChain, 1);
});

test('after a double jump a fresh tap just before landing buffers the next hop; holding cannot', () => {
  let p = walk(body({ vz: 8 }), { buttons: 1 });
  p = walk(walk(p), { buttons: 1, jumpPressed: true });
  while (!(p.vy < 0 && p.y < CFG.eyeHeight + .35)) p = walk(p);
  const waiting = walk(p, { buttons: 1, jumpPressed: true });
  assert.equal(waiting.footBuffer, FOOTWORK.jumpBuffer);
  const landed = land(waiting);
  assert.equal(walk(landed).hopChain, Math.min(2, FOOTWORK.hopChain));
  const held = walk(p, { buttons: 1, jumpPressed: false });
  assert.equal(held.footBuffer, undefined);
  const still = walk(land(held, { buttons: 1, jumpPressed: false }), { buttons: 1, jumpPressed: false });
  assert.ok(still.onGround);
});

test('crouch at running speed slides and slows, stops against solids and stays crouched on release of the slide', () => {
  const sprint = repeat(body(), 16);
  const slide = walk(sprint, { buttons: 2 });
  assert.equal(slide.footTrick, 'slide');
  assert.ok(slide.vz < sprint.vz && slide.vz > 9);
  const coast = repeat(slide, 12, { buttons: 2, fwd: 0 });
  assert.ok(coast.vz < slide.vz && coast.vz > 5);
  const stop = { type:'box', xMin:-5, xMax:5, zMin:coast.z + 1, zMax:coast.z + 2, yMin:0, yMax:3 };
  const stopped = repeat(coast, 45, { buttons: 2 }, [stop]);
  assert.ok(stopped.z <= stop.zMin - CFG.playerRadius + 1e-8);
  assert.equal(stopped.footTrick, undefined);
  assert.equal(stopped.footAward.name, 'slide');
  assert.ok(stopped.crouchT > .99);
  assert.equal(walk(body(), { buttons: 2, fwd: 0, sit: true }).sitting, true);
  assert.equal(walk(body(), { buttons: 2, fwd: .4 }).footTrick, undefined);
});

test('a directional crouched takeoff uses the ordinary jump, then begins rotating once airborne', () => {
  const crouched = repeat(body(), 25, { buttons: 2, fwd: 0 });
  for (const [fwd,right,name] of [[-1,0,'backflip'],[0,1,'sideflip']]) {
    const cmd = { buttons: 3, fwd, right, yaw: 90 };
    const jump = walk(crouched, cmd);
    assert.equal(jump.footTrick, undefined);
    assert.equal(jump.vy, CFG.jumpVelocity - CFG.gravity/HZ);
    const flip = walk(jump, { ...cmd, buttons:2 });
    assert.equal(flip.footTrick,name);
    assert.equal(land(flip,{fwd:0}).footAward?.name,name);
  }
});

test('holding forward along a solid wall gives one short run; a fresh jump kicks away', () => {
  const airborne = walk(body({ x:.4, vz:8 }), { buttons: 1 }, [wall]);
  const run = repeat(airborne, 3, { buttons: 1, jumpPressed:false }, [wall]);
  assert.equal(run.footTrick, 'wall run');
  const held = walk(run, { buttons: 1, jumpPressed:false }, [wall]);
  assert.equal(held.footTrick, 'wall run');
  const kicked = walk(held, { buttons:1, jumpPressed:true }, [wall]);
  assert.equal(kicked.footTrick, 'wall jump');
  assert.equal(kicked.airJump, undefined);
  assert.ok(kicked.vx > 4 && kicked.vy > 7 && kicked.x > held.x);
  assert.equal(land(kicked, {}, [wall]).footAward.name, 'wall jump');
  const expired = repeat(run, FOOTWORK.wallTicks + 2, {}, [wall]);
  assert.equal(expired.footTrick, undefined);
  assert.equal(expired.wallSpent, true);
  assert.equal(walk({ ...airborne, x:2 }, {}, [wall]).footTrick, undefined);
  assert.equal(walk(airborne, {}, [{ ...wall, platform:true }]).footTrick, undefined);
});

test('the authority and pending command replay agree across a running slide and a backflip', () => {
  const m = new Match(), seat = m.join();
  const initial = body({ seat });
  m.seats[seat].player = { ...initial };
  m.half = 128;
  const commands = Array.from({ length: 64 }, (_,i) => command({
    seq:i+1, yaw:0,pitch:0,right:0,fwd:i<25 ? 1 : -1,
    buttons:i<19 ? 0 : i===36 ? 3 : 2,
  }));
  let authoritative = null;
  for (const c of commands) {
    m.input(seat,[c]);
    m.step();
    if (c.seq === 24) authoritative = JSON.parse(JSON.stringify(m.snapshot().players[seat]));
  }
  const local = reconcile(authoritative, commands, 24, [], 24, [], false, null, m.half).player;
  assert.equal(local.footTrick,'backflip');
  const server = m.seats[seat].player;
  for (const k of ['x','y','z','vx','vy','vz','footTrick','footFrames','footAward'])
    assert.deepEqual(local[k], server[k], k);
});

test('flat arenas retain their original crouch and jump mechanics', () => {
  const p = move(body({ vx:8 }), { fwd:-1, right:0, yaw:90, buttons:3 }, [], 0, [], true);
  assert.equal(p.footTrick, undefined);
  assert.equal(p.vy, CFG.jumpVelocity - CFG.gravity / HZ);
});

test('a backflip landed during a network stall retains its launch sequence and held buttons', () => {
  const m = new Match(), seat = m.join(), slot = m.seats[seat];
  slot.player = body({ seat, y: CFG.crouchEyeHeight, crouchT: 1, footAward: { name: 'slide', seq: 10 } });
  const held = { fwd:-1, right:0, yaw:0, pitch:0, buttons:3 };
  m.input(seat, [{ ...held, seq:11 }]);
  m.step();
  assert.equal(slot.player.footTrick, undefined);
  m.input(seat,[{...held,seq:12}]); m.step();
  assert.equal(slot.player.footTrick, 'backflip');
  for (let i = 0; i < HZ * 6 && !slot.player.onGround; i++) m.step();
  assert.ok(slot.player.onGround);
  assert.deepEqual(slot.player.footAward, { name:'backflip', seq:12 });
  // An older client resumes with the same held levels and no jumpPressed edge.
  m.input(seat, [{ ...held, seq:13 }]);
  m.step();
  assert.ok(slot.player.onGround);
  assert.equal(slot.player.footTrick, undefined);
  m.input(seat, [{ ...held, buttons:2, seq:14 }, { ...held, seq:15 }]);
  m.step();
  if (slot.ack < 15) m.step();
  assert.equal(slot.player.footTrick,undefined);
  m.input(seat,[{...held,seq:16}]); m.step();
  assert.equal(slot.player.footTrick, 'backflip');
  assert.equal(slot.player.footStartSeq, 16);
});

test('connection handover resets both gesture histories while keeping the physical rider and match', () => {
  const m = new Match(), seat = m.join(), slot = m.seats[seat];
  Object.assign(slot, { ack: 95, queue: [{ seq: 96 }], last: { seq: 95 } });
  const pose = { bike: true, x: 3, y: 12, z: -8, yaw: 15, bikeTurn: 130, vx: 2, vy: -1, vz: 4, score: 2 };
  Object.assign(slot.player, pose, {
    footTrick: 'backflip', footStartSeq: 90, footButtons: 3, footAward: { seq: 80, name: 'slide' },
    bikeGesture: { tap: 8 }, bikeSpinLeft: 50, bikeSpinSide: 1, bikeAward: { seq: 94, name: '180' },
  });
  m.handover(seat);
  assert.equal(slot.ack, 0);
  assert.deepEqual(slot.queue, []);
  assert.deepEqual(slot.last, {});
  for (const [key, value] of Object.entries(pose)) assert.equal(slot.player[key], value, key);
  for (const key of ['footTrick', 'footStartSeq', 'footButtons', 'footAward', 'bikeGesture', 'bikeSpinLeft', 'bikeSpinSide', 'bikeAward'])
    assert.equal(slot.player[key], undefined, key);
  assert.equal(m.snapshot().players[seat].inputEpoch, 1);
});

test('pressing crouch in the air flips once toward the input without a second jump impulse', () => {
  for (const [fwd, right, name, side] of [[1,0,'frontflip'], [-1,0,'backflip'], [0,-1,'sideflip',-1], [0,1,'sideflip',1]]) {
    const airborne = walk(body(), { buttons: 1, fwd: 0 });
    const flip = walk(airborne, { buttons: 2, fwd, right, seq: 21 });
    assert.equal(flip.footTrick, name);
    assert.equal(flip.flipSide, side);
    assert.equal(flip.vy, walk(airborne, { buttons: 0, fwd, right }).vy);
    assert.ok(flip.flipTicks > 0 && flip.flipTicks <= FOOTWORK.backflipTicks);
    const pressedAgain = walk(walk(flip, { buttons: 0 }), { buttons: 2, fwd, right, seq: 23 });
    assert.equal(pressedAgain.footStartSeq, 21);
    assert.equal(land(pressedAgain, { buttons: 0 }).footAward?.name, name);
  }
});

test('neutral midair duck tucks without spinning, then either input order can start a turn', () => {
  const air = body({y:12,vy:10,onGround:false});
  const tuck = repeat(air,4,{buttons:2,fwd:.12,right:.12});
  assert.equal(tuck.footButtons,2);
  assert.equal(tuck.footTrick,undefined);
  for(const from of [tuck,walk(air,{fwd:-1,buttons:0})]) {
    const flip=walk(from,{fwd:-1,right:1,buttons:2,seq:9});
    assert.equal(flip.footTrick,'backflip');
    assert.equal(flip.flipAngle,3*Math.PI/4);
    const straight=repeat(flip,35,{fwd:0,buttons:2});
    assert.equal(straight.footStartSeq,9);
    assert.equal(straight.flipSeries,undefined);
  }
  assert.equal(walk({...tuck,layout:true},{fwd:1,buttons:2}).footTrick,undefined);
});

test('a high launch sustains three tucked turns with no extra lift, and releases after one', () => {
  const initial = body({y:2.45, vy:25, onGround:false});
  for (const [release, mixed, award] of [[false,false,'triple frontflip'],[true,false,'frontflip'],[false,true,'triple flip']]) {
    let p = initial, turns = 0;
    for (let seq=1; seq<=180; seq++) {
      const sideways = mixed && turns >= 1;
      const input = {fwd:sideways ? 0 : 1, right:Number(sideways), buttons:release && seq>2 ? 0 : 2, seq};
      const before = p;
      p = walk(p,input);
      if (p.footTrick && p.footStartSeq !== before.footStartSeq) turns++;
      if (p.onGround) break;
      assert.ok(p.vy <= before.vy, 'rotation never supplies extra lift');
    }
    assert.equal(p.onGround,true);
    assert.equal(turns,release ? 1 : 3);
    assert.equal(p.footAward.name,award);
    assert.equal(p.flipSeries,undefined);
  }
});

test('spectator interpolation never spins a completed rotation backwards into the next', () => {
  const player = body({footTrick:'frontflip',footStartSeq:2,footFrames:32});
  const history=[{tick:50,players:[player]}, {tick:53,players:[{...player,footFrames:2,footStartSeq:51}]}];
  const pose=interpolate(history,52,0);
  assert.ok(pose.footFrames<=2 || pose.footFrames>=32);
});

test('a held tuck let go mid-flip opens into a layout that turns slower; a direction held as it opens twists it once; thrown backwards going forwards it is a gainer', async () => {
  const { flipTurn, flipTwist } = await import('../trick-hud.mjs');
  const launch = body({ y: 2.45, vy: 25, onGround: false, vz: 6 });
  // Tucked a few ticks: a quick tap keeps the tucked flip it always was.
  let tap = walk(launch, { fwd: 1, buttons: 2, seq: 1 });
  tap = repeat(tap, 3, { fwd: 1, buttons: 2, seq: 2 });
  tap = walk(tap, { fwd: 1, buttons: 0, seq: 3 });
  assert.equal(tap.flipOpen, undefined);
  // Held, then let go with the stick to the side: opened, slower, twisting.
  let p = walk(launch, { fwd: 1, buttons: 2, seq: 1 });
  p = repeat(p, 14, { fwd: 0, buttons: 2, seq: 2 });
  const tucked = p.flipTicks, turned = flipTurn(p).pitch;
  p = walk(p, { fwd: 0, right: 1, buttons: 0, seq: 3 });
  assert.equal(p.flipOpen?.twist, 1);
  assert.ok(p.flipTicks > tucked, `the rest of the turn is stretched (${tucked} → ${p.flipTicks} ticks)`);
  assert.ok(Math.abs(flipTurn(p).pitch - turned) < 0.5, 'no jump in the turn as it opens');
  p = repeat(p, 8, { fwd: 0, buttons: 0, seq: 4 });
  assert.ok(Math.abs(flipTwist(p)) > 0, 'twisting');
  p = land(p, { fwd: 0, buttons: 0, seq: 5 });
  assert.equal(p.footAward.name, 'frontflip full twist');
  // Let go with no direction: a layout, no twist.
  let q = walk(launch, { fwd: 1, buttons: 2, seq: 1 });
  q = repeat(q, 14, { fwd: 0, buttons: 2, seq: 2 });
  q = walk(q, { fwd: 0, buttons: 0, seq: 3 });
  assert.equal(q.flipOpen?.twist, 0);
  assert.equal(land(q, { fwd: 0, buttons: 0, seq: 4 }).footAward.name, 'frontflip layout');
  // A backflip thrown while still going forward is a gainer.
  let g = walk(launch, { fwd: -0.3, buttons: 2, seq: 1 });
  assert.equal(g.flipGainer, true);
  g = repeat(g, 3, { fwd: 0.2, buttons: 0, seq: 2 });
  assert.equal(land(g, { fwd: 0.2, buttons: 0, seq: 3 }).footAward.name, 'gainer');
});
