import test from 'node:test';
import assert from 'node:assert/strict';
import { movementChannel } from '../movement-channel.mjs';
import { MovementInput } from '../movement-input.mjs';
import { Match } from '../match.mjs';
import { WireWatch, wireRow, wireSummary } from '../wire.mjs';

const command = seq => ({ seq, fwd: 1, right: 0, yaw: 20, pitch: 0,
  ...(seq === 7 ? { buttons: 1, jumpPressed: true } : {}) });
const batch = (start, length) => Array.from({length}, (_, i) => command(start + i));

async function connect(t, Socket = null) {
  const signals = [], packets = [], states = [];
  const socket = { readyState: 1, bufferedAmount: 65536, url: 'wss://example.test/rax/play?room=a&passage=private',
    send: text => signals.push(JSON.parse(text)) };
  let peer;
  class Peer {
    constructor() { peer = this; }
    async setRemoteDescription() {}
    async createAnswer() { return { sdp: 'ok' }; }
    async setLocalDescription(data) { this.localDescription = data; }
    close() {}
  }
  const lane = movementChannel(socket, p => states.push(p), Peer, { Socket });
  t.after(() => lane.close());
  lane.start(true, 1);
  await lane.offer('test', 1);
  const dc = { readyState: 'open', bufferedAmount: 0, ordered: false, label: 'rax-movement', maxRetransmits: 0,
    send(text) {
      assert.ok(Buffer.byteLength(text) <= 1200);
      const { commands } = JSON.parse(text);
      assert.ok(commands.length <= 12);
      packets.push(commands);
    } };
  peer.ondatachannel({channel: dc});
  return { lane, packets, signals, dc, states, socket,
    ack: data => dc.onmessage({ data: JSON.stringify({ epoch: 1, room: 'origin', ...data }) }) };
}

for (const loss of [5, 55]) test(`blocked socket and ${loss} successive UDP losses still produce one walk and jump`, async t => {
  const { lane, packets, ack, states } = await connect(t);
  const match = new Match(), direct = new Match(), seat = match.join(), receiver = new MovementInput();
  assert.equal(direct.join(), seat);
  let peak = 0;
  const pending = [];
  for (let tick = 1; tick <= 153; tick++) {
    pending.push(command(tick));
    direct.input(seat, [command(tick)]);
    lane.flush(1, 'origin', pending, 0);
    for (const commands of packets.splice(0)) {
      if (tick >= 6 && tick < 6 + loss) continue;
      receiver.receive(match, seat, 1, commands, true);
      const reply = receiver.receipt(match, seat, commands, tick * 1000 / 60);
      if (reply) ack(reply);
    }
    assert.ok(receiver.waiting.size <= 32);
    direct.step();
    match.step();
    assert.ok(match.seats[seat].ack <= tick);
    peak = Math.max(peak, tick - match.seats[seat].ack);
  }
  assert.equal(peak, loss + 1);
  assert.equal(match.seats[seat].ack, 153);
  assert.equal(lane.status().repairs, 1);
  assert.equal(receiver.waiting.size, 0);
  assert.equal(states.length, 0, 'a receipt never enters the prediction path');
  assert.equal(pending.length, 153, 'only authoritative state retires input');
  assert.deepEqual(match.seats[seat].player, direct.seats[seat].player);
  for (let i = 0; i < pending.length; i += 12) receiver.receive(match, seat, 1, pending.slice(i, i + 12), false);
  assert.deepEqual(match.seats[seat].queue, []);
});

test('repairs survive lost requests and ignore stale rooms, epochs, and acknowledgements', async t => {
  const { lane, packets, ack } = await connect(t);
  const match = new Match(), seat = match.join(), receiver = new MovementInput();
  const pending = batch(1, 20);
  lane.flush(1, 'origin', pending, 0);
  assert.equal(packets.length, 2);
  const last = packets.at(-1);
  receiver.receive(match, seat, 1, last, true);
  const gap = receiver.receipt(match, seat, last, 0);
  assert.deepEqual(gap, { movementAck: 0, missing: true });
  assert.equal(receiver.receipt(match, seat, last, 74), undefined);
  assert.deepEqual(receiver.receipt(match, seat, last, 75), gap);
  ack({ ...gap, room: 'next' });
  ack({ ...gap, epoch: 2 });
  ack({ ...gap, movementAck: 999 });
  lane.flush(1, 'origin', pending, 0);
  assert.equal(packets.length, 2);
  ack(gap);
  lane.flush(1, 'origin', pending, 0);
  assert.equal(packets[2][0].seq, 1);
  ack({ movementAck: 20, missing: false });
  ack(gap);
  lane.flush(1, 'origin', pending, 0);
  assert.equal(lane.status().repairs, 1);
  lane.start(true, 2);
  ack(gap);
  lane.flush(2, 'other', batch(1, 1), 0);
  assert.deepEqual(packets.at(-1), [command(1)]);
});

test('a blocked data channel resumes from the oldest command, with UTF-8 payload limits', async t => {
  const { lane, packets, dc } = await connect(t);
  const pending = batch(1, 27).map(c => ({ ...c, use: true, stageScheme: '🌊'.repeat(32), chalk: { x: 1, y: 2, z: 3 } }));
  dc.bufferedAmount = 4097;
  lane.flush(1, 'origin', pending, 0);
  assert.equal(packets.length, 0);
  dc.bufferedAmount = 0;
  for (let i = 0; i < 10; i++) lane.flush(1, 'origin', pending, 0);
  assert.deepEqual([...new Set(packets.flat().map(c => c.seq))], pending.map(c => c.seq));
});

test('awaiting simulation of already delivered input does not time out UDP', async t => {
  let now = 0;
  t.mock.method(performance, 'now', () => now);
  const { lane, packets, ack } = await connect(t);
  const pending = batch(1, 3);
  lane.flush(1, 'origin', pending, 0);
  ack({ movementAck: 3, missing: false });
  // Receipts confirm delivery. Only a simulation snapshot clears pending.
  for (now = 50; now <= 3000; now += 50) lane.flush(1, 'origin', pending, 0);
  assert.equal(packets.length, 1);
  assert.equal(lane.status().rtcState, 'open');
  lane.flush(1, 'origin', [...pending, command(4)], 0);
  assert.equal(packets.at(-1).at(-1).seq, 4);
  assert.equal(lane.status().rtcAttempts, 1);
});

test('unanswered movement probes still time out while the input queue is stalled', async t => {
  let now = 0;
  t.mock.method(performance, 'now', () => now);
  const { lane, packets } = await connect(t);
  const pending = batch(1, 8);
  for (; now <= 3000; now += 50) lane.flush(1, 'origin', pending, 0);
  assert.ok(packets.length > 1);
  assert.equal(lane.status().rtcReason, 'no-feedback');
});

test('a silent open channel fails over only during active play, then a network change rearms bounded retries', async t => {
  t.mock.timers.enable({ apis: ['setTimeout'] });
  let now = 0;
  t.mock.method(performance, 'now', () => now);
  const { lane, signals, ack, dc } = await connect(t);
  const step = ms => { now += ms; t.mock.timers.tick(ms); };
  lane.flush(1, 'origin', batch(1, 1), 0);
  ack({ movementAck: 1, missing: false });
  step(9000);
  dc.bufferedAmount = 8192;
  for (let i = 0; i <= 25; i++) {
    lane.flush(1, 'origin', batch(2, 1), 0);
    assert.ok(lane.status().open);
    step(100);
  }
  lane.flush(1, 'origin', batch(2, 1), 0);
  assert.equal(lane.status().rtcReason, 'no-feedback');
  assert.equal(lane.status().rtcState, 'retry');
  for (const ms of [3000, 8000, 20000, 60000]) { step(ms); step(15000); }
  assert.equal(lane.status().rtcState, 'fallback');
  lane.networkChanged();
  assert.equal(lane.status().rtcAttempts, 6);
  lane.unavailable(6, 'server');
  lane.networkChanged();
  assert.equal(lane.status().rtcAttempts, 6);
  lane.close();
  step(90000);
  lane.networkChanged();
  assert.equal(signals.filter(s => s.type === 'movement-open').length, 6);
});

test('wire rows separate backup traffic, repairs and packed poses from UDP corrections', () => {
  const watch = new WireWatch(() => 0);
  const status = { rtcState: 'retry', rtcReason: 'no-feedback', open: false, backup: true,
    repairs: 2, backupSent: 14, backupReceived: 9, packedIn: 10 };
  watch.lane(status);
  watch.lane(status);
  const row = wireRow(watch.tick(5000), {at: 1});
  assert.deepEqual([row.backup, row.backupSent, row.backupReceived, row.repairs, row.packedIn], [1, 14, 9, 2, 10]);
  assert.equal(row.rtcReason, 'no-feedback');
  assert.equal(row.fixIn + row.up + row.udp, 0);
  watch.lane({...status, repairs: 3, backupReceived: 10});
  const next = wireRow(watch.tick(10000), {at: 2});
  assert.deepEqual([next.repairs, next.backupReceived, next.backupSent, next.packedIn], [1, 1, 0, 0]);
  const [summary] = wireSummary([row, next]);
  assert.deepEqual([summary.repairs, summary.backupReceived, summary.packedIn], [3, 10, 10]);
});

test('a steady 300 ms RTT keeps the backup idle until the stream stalls', async t => {
  t.mock.timers.enable({ apis: ['setTimeout'] });
  t.mock.method(performance, 'now', () => 5000);
  let backup;
  const { lane, socket, dc, signals } = await connect(t, class {
    constructor() { backup = this; this.readyState = 1; this.bufferedAmount = 0; }
    send() {}
    close() { this.readyState = 3; this.onclose(); }
  });
  t.mock.timers.tick(2000);
  assert.equal(signals.at(-1).type, 'movement-backup');
  lane.ticket({ epoch: 1, ticket: 't'.repeat(36) });
  backup.onopen();
  backup.onmessage({ data: '{"ready":1}' });
  assert.equal(lane.status().backup, true);
  dc.onclose();
  socket.bufferedAmount = 0;
  const pending = batch(1, 20);
  lane.flush(1, 'origin', pending, 0, { rtt: 300, lastSnapshot: 4990 });
  assert.equal(lane.status().backupSent, 0);
  lane.flush(1, 'origin', pending, 0, { rtt: 300, lastSnapshot: 4800 });
  assert.equal(lane.status().backupSent, 2);
  lane.close();
  assert.equal(backup.readyState, 3);
});

test('each datagram carries its own stamp and a receipt that hands it back reaches the clock', async t => {
  // An immediate echo can arrive before the nearest tenth of a millisecond.
  t.mock.method(performance, 'now', () => 5000.08);
  const signals = [], sent = [], echoes = [];
  const socket = { readyState: 1, bufferedAmount: 0, url: 'wss://example.test/rax/play?room=a', send: text => signals.push(JSON.parse(text)) };
  let peer;
  class Peer {
    constructor() { peer = this; }
    async setRemoteDescription() {}
    async createAnswer() { return { sdp: 'ok' }; }
    async setLocalDescription(data) { this.localDescription = data; }
    close() {}
  }
  const lane = movementChannel(socket, () => false, Peer, { Socket: null, onEcho: (packet, at) => echoes.push([packet.at, packet.utc, packet.tick, at]) });
  t.after(() => lane.close());
  lane.start(true, 1);
  await lane.offer('test', 1);
  const dc = { readyState: 'open', bufferedAmount: 0, ordered: false, label: 'rax-movement', maxRetransmits: 0, send: text => sent.push(JSON.parse(text)) };
  peer.ondatachannel({channel: dc});
  const before = performance.now();
  lane.flush(1, 'origin', batch(1, 3), 0);
  assert.equal(sent.length, 1);
  assert.ok(sent[0].at >= before - .1 && sent[0].at <= performance.now());
  dc.onmessage({ data: JSON.stringify({ epoch: 1, room: 'origin', movementAck: 3, missing: false, at: sent[0].at, utc: 1797737000000, tick: 99 }) });
  dc.onmessage({ data: JSON.stringify({ epoch: 1, room: 'origin', movementAck: 3, missing: false }) }); // (an older server: a receipt alone)
  assert.equal(echoes.length, 1);
  assert.deepEqual(echoes[0].slice(0, 3), [sent[0].at, 1797737000000, 99]);
  assert.ok(echoes[0][3] >= sent[0].at);
});
