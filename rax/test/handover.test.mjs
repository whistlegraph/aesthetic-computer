// 🪑 A seat handed to a newer connection of the same person (a reload, a
// second window, the app beside the browser) must answer the newcomer's
// commands at once, though they count from one again.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Room } from '../room.mjs';

test('a palette arriving after the avatar is parked reaches its body, spectator and public roster', () => {
  const messages = [], room = new Room((ws, message) => messages.push(message));
  const member = room.add({});
  member.handle = 'ColorTest';
  member.welcomed = true;
  room.assign(member.handle);
  const seat = member.seat;
  member.drone = true;
  room.park(member);
  room.assign(member.handle);
  const colors = [{ r: 222, g: 16, b: 87 }];
  room.setHandleColors('colortest', colors);
  assert.deepEqual(room.members[seat].colors, colors);
  assert.deepEqual(messages.at(-1).self.colors, colors);
  assert.deepEqual(messages.at(-1).members.find(m => m.seat === seat).colors, colors);
});

const walk = (seq, yaw) => ({ seq, yaw, pitch: 0, fwd: 1, right: 0, buttons: 0 });
// A signed-in page joins unseated and is seated once its handle is verified.
function signIn(room, handle) {
  const member = room.add({}, true);
  member.handle = handle;
  member.ready = true;
  room.assign();
  return member;
}

test('a second window takes the seat without inheriting the first window’s AC screen', () => {
  const messages = [];
  const room = new Room((ws, message) => messages.push(message));
  const first = signIn(room, 'walker');
  first.welcomed = true;
  room.setACView(first, 'piece');
  room.broadcast();
  assert.equal(messages.at(-1).members[0].acView, 'piece');
  const second = signIn(room, 'walker');
  const roster = messages.at(-1).members;
  assert.equal(roster.length, 1);
  assert.equal(roster[0].seat, second.seat);
  assert.equal(roster[0].acView, undefined);
  room.setACView(first, 'prompt');
  room.broadcast();
  assert.equal(messages.at(-1).members[0].acView, undefined);
});

test('a body handed to a second window walks for it at once', () => {
  const room = new Room(() => {});
  const first = signIn(room, 'jeffrey');
  for (let seq = 1; seq <= 600; seq++) {
    room.match.input(first.seat, [walk(seq, 0)]);
    room.match.step();
  }
  const seat = first.seat, stood = { ...room.match.seats[seat].player };
  const second = signIn(room, 'jeffrey');
  assert.equal(second.seat, seat, 'the newer window holds the seat');
  assert.equal(first.seat, -1, 'the older one looks on');
  const body = room.match.seats[seat].player;
  assert.deepEqual([body.x, body.z], [stood.x, stood.z], 'the body stays where it stood');
  for (let seq = 1; seq <= 60; seq++) {
    room.match.input(second.seat, [walk(seq, 180)]);
    room.match.step();
  }
  const moved = Math.hypot(room.match.seats[seat].player.x - stood.x, room.match.seats[seat].player.z - stood.z);
  assert.ok(moved > 3, `a second of walking moved the body ${moved.toFixed(2)} m`);
  assert.equal(room.match.seats[seat].ack, 60);
});

test('an idle player loses the seat at 180 seconds while their other drone stays connected', () => {
  const messages = [];
  const room = new Room((ws, message) => messages.push({ws, message}));
  const drone = signIn(room, 'same');
  const player = signIn(room, 'same');
  const active = signIn(room, 'active');
  player.welcomed = true;
  const start = player.lastSeatInputAt;
  active.lastSeatInputAt = start + 90000;
  room.expireIdleSeats(start + 179999);
  assert.ok(player.seat >= 0);
  room.expireIdleSeats(start + 180000);
  assert.equal(player.seat, -1);
  assert.equal(drone.seat, -1);
  assert.ok(active.seat >= 0);
  assert.ok(room.sessions.has(drone.ws));
  assert.ok(messages.some(e => e.ws === player.ws && e.message.type === 'seat-idle'));
  assert.equal(room.stand(drone), false);
  room.assign();
  assert.equal(player.seat, -1);
});

test('an unattended parked body expires even while its drone keeps reporting a position', () => {
  const room = new Room(() => {});
  const drone = signIn(room, 'parked');
  assert.ok(room.park(drone));
  drone.drone = true;
  room.assign();
  const start = room.parked.get('parked').lastInputAt;
  drone.look = {at:start + 180000};
  room.expireIdleSeats(start + 180000);
  assert.equal(room.parked.size, 0);
  assert.equal(room.stand(drone), false);
});

test('standalone guest seats expire; neutral, rejected and duplicate commands do not count as input', () => {
  const room = new Room(() => {});
  const guest = room.add({});
  const seat = guest.seat;
  assert.ok(seat >= 0);
  assert.equal(room.match.input(seat, [{...walk(1, 0), fwd:0}]), false);
  assert.equal(room.match.input(seat, [walk(1, 20)]), false);
  assert.equal(room.match.input(seat, [walk(2, 20)]), true);
  room.expireIdleSeats(guest.lastSeatInputAt + 180000);
  assert.equal(guest.seat,-1);
  room.assign();
  assert.equal(guest.seat,-1);
});
