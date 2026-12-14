import test from 'node:test';
import assert from 'node:assert/strict';
import { movementChannel } from '../movement-channel.mjs';
import { WireWatch, wireRow, wireSummary } from '../wire.mjs';

function setup(t) {
  t.mock.timers.enable({ apis: ['setTimeout'] });
  const sent = [], peers = [];
  const socket = { readyState: 1, send: s => sent.push(JSON.parse(s)) };
  class Peer {
    constructor() { peers.push(this); }
    async setRemoteDescription() {}
    async createAnswer() { return { sdp: 'test' }; }
    async setLocalDescription(a) { this.localDescription = a; }
    close() { this.closed = true; }
    connect() {
      const dc = { label: 'rax-movement', ordered: false, maxRetransmits: 0, readyState: 'open',
        close() { this.readyState = 'closed'; }, send() {} };
      this.ondatachannel({ channel: dc });
      return dc;
    }
  }
  const lane = movementChannel(socket, () => true, Peer);
  t.after(() => lane.close());
  return { lane, peers, socket, sent, tick: ms => t.mock.timers.tick(ms) };
}

test('a silent server gets four spaced retries, then WebSocket alone', t => {
  const { lane, sent, tick } = setup(t);
  lane.start(true);
  for (const delay of [3000, 8000, 20000, 60000]) {
    const before = sent.length;
    tick(15000);
    assert.equal(lane.status().rtcReason, 'no-offer');
    lane.start(true);
    tick(delay - 1);
    assert.equal(sent.length, before);
    tick(1);
    assert.equal(sent.length, before + 1);
  }
  tick(15000);
  tick(300000);
  assert.equal(lane.status().rtcState, 'fallback');
  assert.deepEqual(sent.map(m => m.attempt), [1, 2, 3, 4, 5]);
});

test('a spectator denial waits for a seat, unsupported browsers never signal', t => {
  const { lane, socket, sent, tick } = setup(t);
  lane.start(false);
  lane.unavailable(1, 'ineligible');
  tick(60000);
  lane.start(false);
  assert.equal(sent.length, 1);
  lane.start(true);
  assert.equal(sent.length, 2);
  const unsupported = movementChannel(socket, () => false, null);
  unsupported.start(true);
  assert.equal(unsupported.status().rtcState, 'unsupported');
  assert.equal(sent.length, 2);
});

test('late signaling and callbacks cannot affect the replacement peer', async t => {
  const { lane, peers, sent, tick } = setup(t);
  lane.start(true);
  const late = lane.offer('one', 1);
  lane.unavailable(1, 'server');
  tick(3000);
  await late;
  await lane.offer('stale', 1);
  await lane.offer('two', 2);
  assert.equal(peers.length, 2);
  assert.equal(peers[0].closed, true);
  assert.equal(peers[0].connect().readyState, 'closed');
  const dc = peers[1].connect();
  lane.unavailable(1, 'timeout');
  assert.equal(lane.status().open, true);
  assert.deepEqual(sent.filter(m => m.type === 'movement-answer').map(m => m.attempt), [2]);
  peers[1].iceConnectionState = 'disconnected';
  peers[1].oniceconnectionstatechange();
  tick(4000);
  peers[1].iceConnectionState = 'connected';
  peers[1].oniceconnectionstatechange();
  tick(2000);
  assert.equal(lane.status().open, true);
  dc.onclose();
  dc.onerror();
  tick(7999);
  assert.equal(lane.status().rtcAttempts, 2);
  tick(1);
  assert.equal(lane.status().rtcAttempts, 3);
  lane.close();
  tick(90000);
  assert.equal(lane.status().rtcState, 'closed');
  assert.equal(lane.status().rtcAttempts, 3);
});

test('RTC timeout, failed ICE and persistent disconnects all recover', async t => {
  const { lane, peers, tick } = setup(t);
  lane.start(true);
  await lane.offer('one', 1);
  tick(15000);
  assert.equal(lane.status().rtcReason, 'timeout');
  tick(3000);
  await lane.offer('two', 2);
  peers[1].iceConnectionState = 'failed';
  peers[1].oniceconnectionstatechange();
  assert.equal(lane.status().rtcReason, 'ice-failed');
  tick(8000);
  await lane.offer('three', 3);
  peers[2].connect();
  tick(30000);
  peers[2].connectionState = 'disconnected';
  peers[2].onconnectionstatechange();
  tick(5000);
  assert.equal(lane.status().rtcReason, 'disconnected');
  tick(3000);
  assert.equal(lane.status().rtcAttempts, 4);
});

test('wire diagnostics allow only known states and reasons, and keep the last failure after recovery', () => {
  const wire = new WireWatch(() => 0);
  wire.lane({ open: true, rtcState: 'open', rtcReason: 'timeout', rtcAttempts: 2, rtcOpens: 1 });
  wire.socket(1, 100, 60, false);
  const row = wireRow(wire.tick(5000), { at: 2 });
  const [s] = wireSummary([row, { ...row, at: 1, rtcState: 'retry' }]);
  assert.deepEqual([s.rtcState, s.rtcReason, s.rtcAttempts, s.rtcOpens], ['open', 'timeout', 2, 1]);
  wire.reset();
  wire.socket(1, 100, 60, false);
  assert.equal(wire.tick(5000).rtcState, undefined);
  const bad = wireRow({ ms: 5000, rtcState: 'unknown', rtcReason: 'private', rtcAttempts: -1, rtcOpens: 'text', sdp: 'private' });
  assert.deepEqual(Object.keys(bad), ['at', 'session', 'revision', 'ms']);
});
