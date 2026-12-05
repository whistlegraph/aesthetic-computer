import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { command } from '../net.mjs';
import { BalloonDispenser } from '../balloons.mjs';
import { HZ } from '../world.mjs';

function fixture(z = .93) {
  const m = new Match();
  m.join(); m.join(); m.phase = 'playing';
  for (const [i, seat] of m.seats.entries()) if (seat)
    Object.assign(seat.player, {x:0, y:1.7, z:i ? z : 0, yaw:0, pitch:0, onGround:true});
  return m;
}
function press(m, punch, fields = {}) {
  m.input(0, [{seq:m.seats[0].ack + 1, fwd:0, right:0, yaw:0, pitch:0, punch, ...fields}]);
  m.step();
}
function advance(m, ticks = Math.round(HZ * .1)) { for (let i = 0; i < ticks; i++) m.step(); }

test('each hand has its own contact, cooldown and replicated start tick', () => {
  const m = fixture();
  press(m, 1);
  assert.equal(m.snapshot().players[0].punchL, m.tick);
  press(m, 3, {use:true});
  assert.equal(m.snapshot().players[0].punchR, m.tick);
  assert.deepEqual(m.events.filter(e=>e.type === 'punch').map(e=>e.hand), ['left','right']);
  assert.equal(m.seats[1].player.health, 100);
  advance(m);
  assert.equal(m.seats[1].player.health, 76);
  advance(m, HZ);
  assert.equal(m.seats[0].player.punchL, undefined);
  assert.equal(m.events.filter(e=>e.type === 'punchHit').length, 2);
});

test('distant targets and targets behind a solid remain untouched', () => {
  for (const m of [fixture(2.1), fixture()]) {
    if (m.seats[1].player.z < 1) m.walls = [{xMin:-.5,xMax:.5,yMin:0,yMax:3,zMin:.47,zMax:.51}];
    press(m, 2, {use:true});
    advance(m);
    assert.equal(m.seats[1].player.health, 100);
  }
});

test('RT prioritizes an aimed pickup and stale punch intent cannot discharge it', () => {
  const m = fixture(4);
  m.balloons = new BalloonDispenser();
  m.setObjects([{id:'g', x:0,z:1.65,item:'shoot', geometry:{name:'gun', boxes:[{x:0,y:.2,z:0,w:.1,h:.2,d:.3}]}}]);
  const gun = m.items.get('g');
  gun.y = 1.34;
  press(m, 2, {use:true});
  assert.equal(m.seats[0].grab, 'g');
  assert.equal(m.seats[0].player.punchR, undefined);
  advance(m, 30);
  assert.equal(gun.holder, 0);
  const ammo = gun.ammo;
  press(m, 2, {use:true});
  assert.equal(gun.ammo, ammo);
  press(m, undefined, {use:true});
  assert.equal(gun.ammo, ammo - 1);
});

test('the wire accepts only hand bits and contact is canceled on death', () => {
  for (const punch of [0, 4, .5, '1', true, {}])
    assert.equal(command({seq:1, fwd:0, right:0, yaw:0, pitch:0, punch}).punch, undefined);
  const m = fixture();
  press(m, 1);
  m.damage(0, 100, 1);
  advance(m);
  assert.equal(m.seats[1].player.health,100);
});

test('a legacy kick command alternates the replicated foot only on an accepted kick, with one hit at full extension', () => {
  const m = fixture(1.4);
  press(m, undefined, {kick:true});
  assert.equal(m.snapshot().players[0].kickSide,-1);
  press(m, undefined, {kick:true});
  assert.equal(m.snapshot().players[0].kickSide,-1);
  advance(m,Math.round(HZ*.2)-2);
  assert.equal(m.seats[1].player.health,100);
  advance(m,1);
  assert.equal(m.seats[1].player.health,80);
  advance(m,HZ);
  assert.equal(m.snapshot().players[0].kickTick,undefined);
  assert.equal(m.events.filter(e=>e.type==='kickHit').length,1);
  for (const side of [1,-1]) {
    press(m,undefined,{kick:true});
    assert.equal(m.snapshot().players[0].kickSide,side);
    advance(m,HZ);
  }
});

test('a kick stops at cover and cancels if the kicker picks something up', () => {
  const blocked = fixture();
  blocked.walls = [{xMin:-.5,xMax:.5,yMin:0,yMax:3,zMin:.47,zMax:.51}];
  press(blocked,undefined,{kick:true});
  advance(blocked,HZ);
  assert.equal(blocked.seats[1].player.health,100);

  const armed = fixture();
  press(armed,undefined,{kick:true});
  armed.setObjects([{id:'gun',item:'shoot',geometry:{boxes:[]},x:0,z:0}]);
  armed.items.get('gun').holder=0;
  advance(armed,HZ);
  press(armed,undefined,{kick:true});
  assert.equal(armed.snapshot().players[0].kickTick,undefined);
  assert.equal(armed.seats[1].player.health,100);
  for (const kick of [1,'true',{},false]) {
    assert.equal(command({seq:1,fwd:0,right:0,yaw:0,pitch:0,kick}).kick,undefined);
  }
});
