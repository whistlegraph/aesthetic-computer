import test from 'node:test';
import assert from 'node:assert/strict';
import { Match, ROCKET_CLIP, ROCKET_SECONDS } from '../match.mjs';
import { HZ, CFG, muzzleOf } from '../world.mjs';
import { houseRox, HOUSE_SOURCES } from '../armory.mjs';
import { PAD_ITEMS } from '../bowl-walk.mjs';
import { sightLine, aimedGrip, gripContact, gripPoint, reachGrip } from '../sights.mjs';
import { roxGrip } from '../rox-model.mjs';
import { sourceFrame } from '../object-language.mjs';

// One body alone in a room, a rox in its hand.
const armed = () => {
  const m = new Match(), seat = m.join(), s = m.seats[seat];
  const gun = houseRox({ id: 'house-rox-stage', x: 0, z: 0 });
  m.setObjects([gun]);
  const held = m.items.get(gun.id);
  held.holder = seat;
  Object.assign(s.player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  return { m, seat, s, gun, held };
};

test('the rox is a gun of its own: a rocket launcher with a barrel and sights', () => {
  const { m, gun, held } = armed();
  assert.equal(gun.first, '$rox');
  assert.equal(held.ammo, ROCKET_CLIP);
  assert.equal(m.snapshot().items.find(i => i.id === gun.id).rocket, 1);
  assert.deepEqual(muzzleOf(gun.geometry),{y:.4,z:.627},'the new sleeve preserves the launch point');
  const {vertices,boxes}=sourceFrame(gun.geometry,0);
  assert.ok(Number.isFinite(sightLine(vertices)), 'something stands on its centre line to aim by');
  const barrel=boxes.find(b=>b.d>.8);
  assert.ok(barrel.y-barrel.h/2<=.33 && barrel.y+barrel.h/2>=.47, 'the tube joins the grips to the sights');
});

// (generate-short-code.mjs, strategy 3: a program of two to six lines is named by its lines' first letters.)
test('its program is written so the KidLisp store can name it rox', () => {
  const lines = HOUSE_SOURCES.rox.toLowerCase().split('\n').map(l => l.trim()).filter(Boolean);
  assert.ok(lines.length >= 2 && lines.length <= 6);
  assert.equal(lines.map(l => l.match(/[a-z]+/)[0][0]).join('').slice(0, 3), 'rox');
});

test('both gloves stay on the swept Rox grips through aim and sleeve recoil', () => {
  const {gun} = armed();
  const eye = {x:4,y:1.7,z:-2};
  for (const forward of [[0,0,1],[.6,.8,0],[0,-.8,-.6]]) {
    const {vertices,boxes} = sourceFrame(gun.geometry,0);
    const at = aimedGrip(vertices,eye,forward,gun);
    const rear = gripContact(at,boxes,roxGrip);
    const front = gripContact(at,boxes,roxGrip.support);
    const handle = boxes[roxGrip.part], trigger = boxes[4];
    assert.deepEqual([rear.pose.x,rear.pose.y,rear.pose.z],gripPoint(at,[handle.x,handle.y,handle.z]));
    const fingertip = gripPoint(rear.pose,roxGrip.fingers[0]);
    const button = gripPoint(at,[trigger.x,trigger.y,trigger.z]);
    assert.ok(Math.hypot(...button.map((x,i)=>x-fingertip[i])) < .015);
    assert.ok(roxGrip.palm[0]<0 && roxGrip.support.palm[0]>0);
    assert.ok(Math.hypot(...rear.wrist.map((x,i)=>front.wrist[i]-x))>.18);
    const grip = {...rear,reach:1,raise:.75,support:front.wrist,supportHand:{...front,reach:1}};
    for (const [side,hand] of [[1,rear],[-1,front]]) {
      const to = [0,0,0];
      reachGrip(to,grip,side);
      assert.deepEqual(to,hand.wrist);
      const moving = sourceFrame(gun.geometry,.12);
      assert.deepEqual(gripContact(at,moving.boxes,hand.socket).wrist,to);
    }
    const free = [0,0,0];
    reachGrip(free,grip,-1,0);
    assert.deepEqual(free,[0,0,0],'the watch can still take the left hand');
    grip.supportHand.reach = .5;
    reachGrip(free,grip,-1);
    assert.deepEqual(free,front.wrist.map(x=>x/2),'the forearm follows the lift');
  }
});

test('one pull sends one rocket, alone in the room and all, and the next waits', () => {
  const { m, seat, s, held } = armed();
  assert.ok(m.gunSafeFor(seat), 'nobody to shoot: any other gun only clicks');
  m.useItem(s, { use: true });
  assert.equal(m.rockets.length, 1);
  assert.equal(m.rockets[0].owner, seat);
  assert.ok(m.events.some(e => e.type === 'launch' && e.rox));
  assert.equal(held.ammo, ROCKET_CLIP - 1);
  m.useItem(s, { use: true });
  assert.equal(m.rockets.length, 1, 'not ready again yet');
  m.tick += Math.round(HZ * ROCKET_SECONDS);
  m.useItem(s, { use: true });
  assert.equal(m.rockets.length, 2);
});

test('a rocket at the feet throws its shooter up and costs less than half its health', () => {
  const { m, seat, s } = armed();
  const p = s.player;
  p.pitch = -89;
  const floor = p.y;
  m.useItem(s, { use: true });
  let top = floor, burst = false;
  for (let k = 0; k < HZ * 3; k++) {
    m.step();
    burst ||= m.events.some(e => e.type === 'blast');
    top = Math.max(top, m.seats[seat].player.y);
  }
  const after = m.seats[seat].player;
  assert.ok(burst, 'it burst on the floor');
  assert.ok(after.alive);
  assert.ok(after.health < 100 && after.health > 50, `hurt, by under half (${after.health})`);
  const plain = CFG.jumpVelocity ** 2 / (2 * CFG.gravity);
  assert.ok(top - floor > plain, `higher than a jump: ${(top - floor).toFixed(2)} m over ${plain.toFixed(2)} m`);
});

test('a rocket bursts on another body and ends it', () => {
  const { m, seat, s } = armed();
  const other = m.join(), q = m.seats[other].player;
  Object.assign(q, { x: 0, z: 8, y: s.player.y });
  m.useItem(s, { use: true, sight: { x: 0, y: q.y - 0.6, z: 8 } });
  for (let k = 0; k < HZ && m.seats[other].player.alive; k++) m.stepRockets(), m.tick++;
  assert.equal(m.seats[other].player.alive, false);
  assert.ok(m.seats[seat].player.alive);
});
