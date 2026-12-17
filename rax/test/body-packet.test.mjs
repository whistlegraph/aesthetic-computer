import test from 'node:test';
import assert from 'node:assert/strict';
import { encodeBodyPacket, decodeBodyPacket } from '../body-packet.mjs';
import { BODY_ROWS, bodyRows, bodyRowsFor, BodyTracks } from '../net.mjs';

const row = [3, 10, 1.234, -2.5, 0, -1.23, 2.45, 0, 721.7, -8, 0.75, 3, 42];
const fixture = Buffer.from('01040302010c000000017201030a000000d20400003cf6ffff0000000085fff5000000311c0000b0ff4b032a000000', 'hex');

test('v1 matches the little-endian fixture, including a view at a nonzero byte offset', () => {
  const expected = { epoch: 0x01020304, room: 'r', tick: 12, bodies: [row] };
  const bytes = encodeBodyPacket(expected.epoch, 'r', 12, [row]);
  assert.deepEqual(Buffer.from(bytes), fixture);
  assert.deepEqual(decodeBodyPacket(bytes), expected);
  const padded = Buffer.concat([Buffer.alloc(13), fixture, Buffer.alloc(20)]);
  assert.deepEqual(decodeBodyPacket(padded.subarray(13, 13 + fixture.length)), expected);
});

test('one through eight nearby bodies retain JSON precision and fit in one datagram', () => {
  const players = Array.from({length: BODY_ROWS + 1}, (_, i) => ({
    x: i + 0.0048, y: -0.00003, z: i * 0.99955, vx: 1.1348, vy: -3.93415, vz: 1.01,
    yaw: 4234.21 * i, pitch: -17.35, crouchT: i / BODY_ROWS, onGround: i & 1, alive: i & 2, life: i,
  }));
  const rows = bodyRows({ players, moves: players.map((_, i) => i * 100) });
  for (let n = 1; n <= BODY_ROWS; n++) {
    const bodies = bodyRowsFor(rows.slice(0, n + 1), 0, players[0]);
    const room = n === 2 ? 'origin' : 'bøwl🛹';
    const bytes = encodeBodyPacket(5, room, 22, bodies);
    assert.equal(bytes.byteLength, 11 + Buffer.byteLength(room) + n * 35);
    if (n === 2) assert.equal(bytes.byteLength, 87);
    assert.deepEqual(decodeBodyPacket(bytes), JSON.parse(JSON.stringify({epoch: 5, room, tick: 22, bodies})));
  }
});

test('field boundaries round-trip and unrepresentable frames fall back without wrapping', () => {
  const max = 0xffffffff;
  const edge = [63, max, -2147483.648, 2147483.647, 0, -327.68, 327.67, 0, 214748364.7, -3276.8, 1, 3, max];
  const room = 'a'.repeat(255);
  assert.deepEqual(decodeBodyPacket(encodeBodyPacket(max, room, max, [edge])),
    { epoch: max, room, tick: max, bodies: [edge] });
  for (const [field, value] of [[0,64],[1,-1],[2,2147483.648],[3,0.0001],[4,NaN],[5,327.68],[6,-327.69],
    [7,Infinity],[8,214748364.8],[9,-3276.9],[10,1.01],[11,4],[12,max + 1]]) {
    assert.equal(encodeBodyPacket(1, 'r', 2, [row, row.with(field, value)]), null);
  }
  assert.equal(encodeBodyPacket(1, '\ud800', 2, [row]), null);
  assert.equal(encodeBodyPacket(1, '🌎'.repeat(64), 2, [row]), null);
  assert.equal(encodeBodyPacket(1, 'r', max + 1, [row]), null);
  assert.equal(encodeBodyPacket(0, 'r', 2, [row]), null);
  assert.equal(encodeBodyPacket(1, 'r', 2, Array(9).fill(row)), null);
});

test('a corrupt or unsupported packet is discarded as a whole', () => {
  for (let n = 0; n < fixture.length; n++) assert.equal(decodeBodyPacket(fixture.subarray(0, n)), null);
  for (const [at, byte] of [[0,2],[9,255],[10,255],[11,0],[11,9],[12,64],[41,101],[42,4]]) {
    const copy = Buffer.from(fixture);
    copy[at] = byte;
    assert.equal(decodeBodyPacket(copy), null);
  }
  assert.equal(decodeBodyPacket(Buffer.concat([fixture, Buffer.alloc(1)])), null);
  assert.equal(decodeBodyPacket({}), null);
});

test('loss, reordering and duplicates need no baseline, and the same-tick snapshot wins', () => {
  const tracks = new BodyTracks();
  const snapshot = tick => tracks.snapshot({ tick, players: [null, null, null, {x: 7}] }, 0);
  snapshot(1);
  const receive = tick => {
    const packet = decodeBodyPacket(encodeBodyPacket(1, 'origin', tick, [row]));
    return tracks.datagram(packet.tick, packet.bodies, 0);
  };
  assert.deepEqual(receive(5), [[3,10]]);
  assert.deepEqual(receive(3), []);
  assert.deepEqual(receive(5), []);
  assert.equal(tracks.track(3).at(-1).players[3].x, row[2]);
  snapshot(5);
  assert.deepEqual(receive(5), []);
  assert.equal(tracks.track(3).at(-1).players[3].x, 7);
});
