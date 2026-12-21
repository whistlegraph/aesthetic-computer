// 🎮 The FF1's split screen, the parts that are sums: what the strip writes beside a pad, the idle seat's one rule, and the flight every view shares when a half is added.
import test from 'node:test';
import assert from 'node:assert/strict';
import { padLabel } from '../controller.mjs';
import { SEAT_IDLE_MS, SEAT_WARN_MS, commandActive, seatIdleSeconds, command } from '../net.mjs';
import { seatForPad, splitFlightAt } from '../pair-desk.mjs';
import { Match } from '../match.mjs';

const XBOX_BT = 'Xbox Wireless Controller (STANDARD GAMEPAD Vendor: 045e Product: 0b13)';

test('a split screen says whose pad it is and nothing of its maker or wire', () => {
  assert.equal(padLabel(0, { split: true, level: 80, id: XBOX_BT }), 'P1');
  assert.equal(padLabel(1, { split: true, id: XBOX_BT }), 'P2');
  assert.equal(padLabel(1, { split: true, level: 15, id: XBOX_BT }), 'P2 15%'); // (a low charge is said)
});

test('one view writes the charge only, and nothing where it is not known', () => {
  assert.equal(padLabel(0, { level: 80, id: XBOX_BT }), '80%');
  assert.equal(padLabel(0, { id: XBOX_BT }), '');
});

test('?debug writes the pad in full, as it was', () => {
  assert.equal(padLabel(0, { split: true, level: 80, id: XBOX_BT, debug: true }), 'P1 Xbox Bluetooth 80%');
  assert.equal(padLabel(1, { id: 'Xbox Wireless Controller', debug: true }), 'P2 Xbox');
});

test('the countdown is the last ten seconds before the room lets the seat go', () => {
  const at = 1000000;
  assert.equal(seatIdleSeconds(at, at), 0);
  assert.equal(seatIdleSeconds(at, at + 30000), 0); // (the FF1's old thirty seconds mean nothing now)
  assert.equal(seatIdleSeconds(at, at + SEAT_IDLE_MS - SEAT_WARN_MS - 1), 0);
  assert.equal(seatIdleSeconds(at, at + SEAT_IDLE_MS - SEAT_WARN_MS), 10);
  assert.equal(seatIdleSeconds(at, at + SEAT_IDLE_MS - 1), 1);
  assert.equal(seatIdleSeconds(at, at + SEAT_IDLE_MS), 0);
  assert.equal(seatIdleSeconds(null, at), 0); // (no seat: the room has no rule for a view that looks on)
  assert.equal(seatIdleSeconds(undefined, at), 0);
});

test('the page and the room agree on what a hand on the seat is', () => {
  const base = { seq: 1, fwd: 0, right: 0, yaw: 10, pitch: 0 };
  const cases = [[base, false], [{ ...base, yaw: 200, pitch: -20 }, false], [{ ...base, duck: true }, false],
    [{ ...base, fwd: 0.3 }, true], [{ ...base, right: -1 }, true], [{ ...base, buttons: 1 }, true],
    [{ ...base, fire: true }, true], [{ ...base, use: true }, true], [{ ...base, drop: true }, true],
    [{ ...base, punch: 2 }, true], [{ ...base, kick: true }, true], [{ ...base, bike: true }, true]];
  for (const [raw, active] of cases) {
    assert.equal(commandActive(command(raw)), active, JSON.stringify(raw));
    const match = new Match(), seat = match.join();
    assert.equal(!!match.input(seat, [raw]), active, 'match: ' + JSON.stringify(raw));
  }
  assert.equal(commandActive(null), false);
});

test('every view flies from the moment a half is added and lands on its first picture', () => {
  const arrival = { seat: 1, at: 5000, landed: 0 };
  assert.equal(splitFlightAt(null, 5000), 0);
  assert.equal(splitFlightAt(arrival, 5000), 0);
  assert.equal(splitFlightAt(arrival, 5230), 1);
  assert.equal(splitFlightAt(arrival, 7000), 1); // (held while the new half loads)
  arrival.landed = 7100;
  assert.equal(splitFlightAt(arrival, 7100), 1);
  assert.ok(splitFlightAt(arrival, 7310) > 0 && splitFlightAt(arrival, 7310) < 1);
  assert.equal(splitFlightAt(arrival, 7520), 0);
  // A half that never lands does not keep the others flying.
  const stuck = { seat: 1, at: 0, landed: 0 };
  assert.equal(splitFlightAt(stuck, 5999), 1);
  assert.equal(splitFlightAt(stuck, 6420), 0);
});

test('a pad comes back to its own seat after a restart, whoever presses first', () => {
  const none = [null, null, null, null], names = ['8BitDo', 'Xbox', null, null];
  assert.equal(seatForPad(1, 'Xbox', { slots: none, preferred: none, names }), 1);
  assert.equal(seatForPad(0, '8BitDo', { slots: [null, 1, null, null], preferred: [null, 1, null, null], names }), 0);
  assert.equal(seatForPad(2, 'M30', { slots: none, preferred: none, names }), 0, 'a pad not seen before takes the first free seat');
  assert.equal(seatForPad(5, 'Xbox', { slots: none, preferred: [null, null, 5, null], names }), 2, 'the number holds while the browser is open');
  const twins = ['Xbox', 'Xbox', null, null];
  assert.equal(seatForPad(0, 'Xbox', { slots: none, preferred: none, names: twins }), 0);
  assert.equal(seatForPad(1, 'Xbox', { slots: [0, null, null, null], preferred: [0, null, null, null], names: twins }), 1);
});
