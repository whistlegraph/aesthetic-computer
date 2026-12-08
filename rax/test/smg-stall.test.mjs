import assert from 'node:assert/strict';
import test from 'node:test';
import { houseSmg } from '../armory.mjs';
import { AUTO_CLIP, AUTO_SECONDS, Match } from '../match.mjs';
import { MovementInput } from '../movement-input.mjs';
import { HZ } from '../world.mjs';

const interval = Math.round(AUTO_SECONDS * HZ);

function replay({ stall = false, release = 90, drop = 0, interrupt } = {}) {
  const match = new Match(), seat = match.join(), lane = new MovementInput();
  match.nearOpponent = true;
  const gun = houseSmg({ id: 'test-smg', x: 0, z: 0 });
  match.setObjects([gun]);
  Object.assign(match.seats[seat].player, { x: 0, z: 0 });
  for (let i = 0; i < 16; i++) match.step();
  const item = match.held(seat), packets = [], shots = [];
  for (let seq = 1; seq <= 150; seq++) {
    packets.push({ seq, use: seq <= release, repeatUse: seq > 1 && seq <= release,
      yaw: 0, pitch: 65, fwd: 0, right: 0, buttons: 0, drop: seq === drop });
    if (!stall || seq < 46 || seq >= 70) {
      while (packets.length) {
        const batch = packets.splice(0, 12);
        lane.receive(match, seat, 1, batch, true);
        lane.receive(match, seat, 1, batch, false);
      }
    }
    if (seq === 71) interrupt?.(match, seat);
    match.step();
    for (const event of match.events) if (event.tick === match.tick && event.type === 'shot') shots.push(seq);
  }
  assert.equal(match.seats[seat].ack, 150);
  assert.equal(AUTO_CLIP - item.ammo, shots.length);
  assert.ok(shots.every((at, i) => !i || at - shots[i-1] >= interval), 'world firing cadence');
  return shots;
}

test('400 ms without either input lane preserves confirmed SMG rounds at the normal firing rate', () => {
  const clean = replay(), late = replay({ stall: true });
  assert.equal(clean.length, Math.ceil(90 / interval));
  assert.equal(late.length, clean.length);
  assert.ok(late.every(at => at < 46 || at >= 70), 'silence alone never authorizes a shot');
});

test('a release during the outage counts only commands with the trigger down', () => {
  assert.equal(replay({ stall: true, release: 53 }).length, replay({ release: 53 }).length);
});

test('dropping the SMG cancels outstanding rounds', () => {
  assert.ok(replay({ stall: true, drop: 72, release: 70 }).every(at => at < 72));
});

test('death or gun safety during recovery cancels waiting rounds', () => {
  const die = (match, seat) => Object.assign(match.seats[seat].player, { alive: false, respawnAt: Infinity });
  const safe = match => { match.nearOpponent = false; };
  for (const interrupt of [die, safe]) {
    const shots = replay({ stall: true, release: 70, interrupt });
    assert.ok(shots.includes(70), 'the first confirmed round left the gun on recovery');
    assert.ok(shots.every(at => at <= 70));
  }
});

test('a clumped first packet runs every accepted command within the seat time budget', () => {
  const match = new Match(), seat = match.join();
  const commands = Array.from({ length: 12 }, (_, i) =>
    ({ seq: i+1, fwd: 0, right: 0, yaw: i+1, pitch: 0, buttons: 0 }));
  match.input(seat, commands);
  for (const command of commands) {
    match.step();
    assert.equal(match.seats[seat].ack, command.seq);
    assert.equal(match.seats[seat].player.yaw, command.yaw);
  }
});
