import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { reconcile } from '../net.mjs';
import { callLine, trickWatch } from '../trick-calls.mjs';
import { bowlDome } from '../skate-bowl.mjs';
import { CFG, HZ, STAGE_HALF, domeContact, move, spawn } from '../world.mjs';

const idle = {yaw:0, pitch:0, fwd:0, right:0, buttons:0};
const wall = (fwd, right) => ({type:'box', xMin:-right*3-1, xMax:-right*3+1,
  zMin:fwd*3-1, zMax:fwd*3+1, yMin:0, yMax:8});
const roof = {type:'box', ceiling:true, xMin:-4, xMax:4, zMin:-4, zMax:4, yMin:3.1, yMax:3.3};
const jump = (surface, fwd, right, tuck = surface === 'floor' ? 40 : 1, trial = false) => {
  const match = new Match(), seat = match.join(), s = match.seats[seat], watch = trickWatch();
  match.setWalls(surface === 'wall' ? [wall(fwd,right)] : surface === 'ceiling' ? [roof] : []);
  s.trial = trial;
  s.player = {...spawn(seat), x:0, z:0, yaw:0};
  if (surface === 'wall') Object.assign(s.player, {vx:-right*8, vz:fwd*8});
  const calls = [];
  let hit, height = 0;
  for (let i = 0; i < 2*HZ; i++) {
    match.input(seat, [{...idle, seq:i+1, fwd, right, buttons:i===0 ? 1 : i>=tuck ? 2 : 0}]);
    match.step();
    calls.push(...watch(match.seats).flatMap(call => call.keys));
    if (s.player.flipBop && !hit) hit = {...s.player};
    if (hit) height = Math.max(height, s.player.y - hit.y);
    if (i && s.player.onGround) break;
  }
  assert.ok(s.player.onGround);
  assert.equal(s.player.flipBop, undefined);
  return {s, hit, height, calls, bops:match.events.filter(e => e.type === 'bop')};
};

for (const surface of ['floor', 'wall', 'ceiling']) {
  for (const [name,fwd,right] of [['frontflip',1,0], ['backflip',-1,0], ['sideflip',0,-1], ['sideflip',0,1]]) {
    test(`${name} ${right ? right < 0 ? 'left ' : 'right ' : ''}into the ${surface} rebounds, pays and calls once`, () => {
      const {s, hit, height, calls, bops} = jump(surface,fwd,right);
      assert.equal(hit?.footTrick, name);
      assert.equal(hit.flipBop, surface);
      assert.equal(hit.onGround, false);
      assert.ok(surface === 'ceiling' ? hit.vy < 0 : hit.vy > 0);
      if (surface === 'wall') assert.ok(hit.vz*fwd - hit.vx*right < 0);
      if (surface === 'floor') assert.ok(height > .3 && height < .6);
      assert.deepEqual(s.player.footAward, {name:'self bop', seq:hit.footStartSeq});
      assert.equal(s.bops, 1);
      assert.equal(s.earnedBops, 1);
      assert.equal(bops.length, 1);
      const [e] = bops;
      assert.ok(e.self && e.surface === surface && e.attacker === 0 && e.seat === undefined);
      assert.equal(e.seq, hit.footStartSeq);
      assert.deepEqual(calls, ['t-self-bop']);
      assert.equal(callLine(calls[0]).text, 'Self bop!');
    });
  }
}

test('ordinary jumps, finished flips and pushing against a wall do not self bop', () => {
  for (const surface of ['wall','ceiling','floor']) assert.deepEqual(jump(surface,1,0,Infinity).bops, []);
  const early = jump('floor',1,0,1);
  assert.deepEqual(early.bops, []);
  assert.equal(early.s.player.footAward.name, 'frontflip');
  const against = {...spawn(0), x:0, y:3, z:2-CFG.playerRadius, onGround:false,
    footTrick:'frontflip', footFrames:8, flipTicks:30};
  const p = move(against, {...idle, fwd:1, buttons:2}, [], 0, [wall(1,0)]);
  assert.equal(p.flipBop, undefined);
});

test('a guest feels and hears the self bop without banking it', () => {
  const {s, hit, calls, bops} = jump('wall',1,0,1,true);
  assert.ok(hit.vy > 0);
  assert.equal(bops[0].points, 0);
  assert.equal(s.bops || 0, 0);
  assert.equal(s.earnedBops || 0, 0);
  assert.deepEqual(calls, ['t-self-bop']);
});

test('successive turns each pay and call once, and a fatal fall still ends the run', () => {
  const match = new Match(), s = match.seats[match.join()], watch = trickWatch();
  watch(match.seats);
  let seq = 0;
  for (let turn = 1; turn <= 3; turn++) {
    const health = turn < 3 ? 100 : 10;
    Object.assign(s.player, {x:0, z:0, y:CFG.eyeHeight+.04, vy:-11, onGround:false, health,
      footTrick:'frontflip', flipTicks:30, footFrames:14, footStartSeq:++seq});
    match.input(0,[{...idle,seq:++seq}]);
    match.step();
    const calls = watch(match.seats).flatMap(c => c.keys);
    assert.ok(s.player.health < health);
    assert.equal(s.player.alive, turn < 3);
    assert.deepEqual(calls, turn < 3 ? ['t-self-bop'] : []);
    assert.equal(s.earnedBops,Math.min(2,turn));
    if (!s.player.alive) break;
    for (let i=0; i<HZ && !s.player.onGround; i++) {
      match.input(0,[{...idle,seq:++seq}]);
      match.step();
      assert.deepEqual(watch(match.seats),[]);
    }
    assert.ok(s.player.onGround);
  }
});

test('a late packet and prediction agree on the rebound, without spending a head combo', () => {
  const match = new Match(), seat = match.join(), s = match.seats[seat];
  match.setWalls([wall(1,0)]);
  match.onPlayerBop = () => assert.fail('a self bop cannot decide a match against another player');
  match.chain(s);
  const start = s.player = {...spawn(seat), x:0, y:3, z:1.5, vz:8, onGround:false,
    footTrick:'frontflip', footFrames:7, flipTicks:30, footStartSeq:1};
  const pending = [2,3,4,5].map(seq => ({...idle, seq, fwd:1, buttons:2}));
  const predicted = reconcile(start,pending,1,[],0,match.walls).player;
  match.owe(seat,pending.length);
  match.input(seat,pending);
  match.step();
  assert.equal(s.ack, 5);
  assert.equal(predicted.flipBop,'wall');
  for (const key of ['x','y','z','vx','vy','vz','flipBop','footAward'])
    assert.deepEqual(s.player[key],predicted[key],key);
  assert.equal(s.pending,1);
  assert.equal(s.combo,1);
  assert.equal(s.bops,1);
  match.input(seat,pending);
  match.step();
  assert.equal(s.earnedBops,1);
});

test('self bopping the last turn keeps a linked landing and its rank', () => {
  const match = new Match(), s = match.seats[match.join()], calls = [], placed = [];
  const watch = trickWatch((...args) => { placed.push(args); });
  match.setWalls([wall(1,0)]);
  s.player = {...spawn(0), x:0, z:1.5, y:3, vz:8, onGround:false,
    footTrick:'frontflip', footFrames:17, flipTicks:30, footStartSeq:10,
    flipSeries:{kind:'frontflip', count:1}};
  watch(match.seats);
  for (let seq = 20; seq < 20+HZ && !s.player.onGround; seq++) {
    match.input(0,[{...idle,seq}]);
    match.step();
    calls.push(...watch(match.seats).flatMap(c => c.keys));
  }
  assert.deepEqual(calls, ['t-self-bop','n-2','t-2x-frontflip']);
  assert.deepEqual(placed, [[0,'flip',2]]);
  assert.equal(s.bops,1);
});

test('the Raxball glass rebounds a moving flip, never a placement as the dome closes', () => {
  const cap = bowlDome(STAGE_HALF);
  const turn = {...spawn(0), x:0, z:0, onGround:false, raxball:true,
    footTrick:'sideflip', footFrames:9, flipTicks:30, footStartSeq:1};
  const hit = pose => move({...turn,...pose},idle,[],0,[],false,null,STAGE_HALF);
  const roof = cap.y + cap.radius;
  const under = hit({y:roof-.32, vy:22});
  assert.equal(under.flipBop,'ceiling');
  assert.ok(under.vy < 0);
  const edge = hit({x:cap.radius-CFG.playerRadius-.04, y:cap.y+.2, vx:10});
  assert.equal(edge.flipBop,'wall');
  assert.ok(edge.vx < 0);
  const above = hit({raxball:false, y:roof+CFG.eyeHeight+.06, vy:-8});
  assert.equal(above.flipBop,'floor');
  assert.ok(above.vy > 0);
  assert.equal(domeContact({...turn, y:roof, vy:10}).flipBop, undefined);
});
