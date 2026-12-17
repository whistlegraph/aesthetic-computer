import test from 'node:test';
import assert from 'node:assert/strict';
import { compactCommand, movementChannel } from '../movement-channel.mjs';
import { encodeBodyPacket } from '../body-packet.mjs';
import { command } from '../net.mjs';
import { WireWatch, wireRow, wireSummary } from '../wire.mjs';

function setup(t, onState = () => true, options) {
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
  const lane = movementChannel(socket, onState, Peer, options);
  t.after(() => lane.close());
  return { lane, peers, socket, sent, tick: ms => t.mock.timers.tick(ms) };
}

test('one channel accepts binary poses and JSON together, then ignores late packets', async t => {
  const seen = [];
  const { lane, peers, sent } = setup(t, packet => seen.push(packet));
  lane.start(true);
  assert.equal(sent[0].bodyPacket, 1);
  await lane.offer('one', 1);
  const dc = peers[0].connect();
  assert.equal(dc.binaryType, 'arraybuffer');
  const bodies = [[1, 4, 2, 3, 4, 0, 0, 0, 0, 0, 0, 3, 1]];
  const data = encodeBodyPacket(1, 'origin', 9, bodies);
  dc.onmessage({ data });
  dc.onmessage({ data: data.slice(0, -1) });
  dc.onmessage({ data: 'bad' });
  dc.onmessage({ data: JSON.stringify({ epoch: 1, room: 'origin', tick: 10, bodies }) });
  dc.onmessage({ data: '{"epoch":1,"tick":11,"acks":[4]}' });
  dc.onclose();
  dc.onmessage({ data });
  assert.deepEqual(seen, [{ epoch: 1, room: 'origin', tick: 9, bodies },
    { epoch: 1, room: 'origin', tick: 10, bodies }, { epoch: 1, tick: 11, acks: [4] }]);
});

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

test('an artwork with no UDP path stops after the first ICE timeout', async t => {
  const { lane, sent, tick, peers } = setup(t, undefined, { singleProbe: true });
  lane.start(true);
  await lane.offer('one', 1);
  tick(15000);
  lane.waitForSeat();
  lane.start(true);
  lane.networkChanged();
  tick(180000);
  assert.equal(lane.status().rtcState, 'fallback');
  assert.equal(lane.status().rtcReason, 'timeout');
  assert.equal(peers[0].closed, true);
  assert.equal(sent.filter(m => m.type === 'movement-open').length, 1);
});

test('an artwork retries signaling and recovers a previously working UDP path', async t => {
  const { lane, peers, tick } = setup(t, undefined, { singleProbe: true });
  lane.start(false);
  lane.unavailable(1, 'not-ready');
  lane.start(true);
  await lane.offer('two', 2);
  peers[0].connect();
  assert.equal(lane.status().rtcReason, undefined);
  peers[0].iceConnectionState = 'failed';
  peers[0].oniceconnectionstatechange();
  tick(3000);
  await lane.offer('three', 3);
  peers[1].connect();
  assert.equal(lane.status().rtcOpens, 2);
  assert.equal(lane.status().rtcReason, 'ice-failed');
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

test('compact inputs preserve explicit releases and paint on both paths', () => {
  const base = {seq:1, fwd:1, right:0, yaw:5, pitch:0, buttons:0, use:false, drop:false, duck:false, bike:false, fire:false, chalk:null};
  for (const extra of [{}, {buttons:1,jumpPressed:false,loud:0,raxRadio:0}, {bike:true,duck:true},
    {drop:true, use:true, chalk:{x:0,y:1,z:2,pressure:0}}, {outside:true,focusZoom:2}]) {
    const input = {...base, ...extra};
    const packed = JSON.stringify(compactCommand(input));
    assert.deepEqual(command(JSON.parse(packed)), command(input));
    assert.ok(packed.length < JSON.stringify(input).length);
  }
});

test('recover a whole lost 30 FPS packet without crossing a new seat, room or packet limit', async t => {
  const {lane, peers} = setup(t);
  lane.start(true);
  await lane.offer('one', 1);
  const dc = peers[0].connect(), packets = [];
  dc.send = text => {
    assert.ok(Buffer.byteLength(text) <= 1200);
    const {commands} = JSON.parse(text);
    assert.ok(commands.length <= 12);
    packets.push(commands.map(c => c.seq));
  };
  const batch = (from, n, pad=0) => Array.from({length:n}, (_,i) =>
    ({seq:from+i, fwd:1, right:0, yaw:0, pitch:0, ...(pad && {extra:'x'.repeat(pad)})}));
  lane.input(1, 'a', batch(1,2), 0);
  lane.input(1, 'a', batch(3,2), 1);
  lane.input(1, 'a', batch(5,2), 2);
  assert.deepEqual(packets[2], [3,4,5,6]);
  lane.input(2, 'a', batch(7,2), 3);
  assert.deepEqual(packets.at(-1), [7,8]);
  lane.input(2, 'b', batch(9,2), 4);
  assert.deepEqual(packets.at(-1), [9,10]);
  lane.input(2, 'b', batch(11,8), 5);
  lane.input(2, 'b', batch(19,8), 6);
  assert.deepEqual(packets.at(-1), Array.from({length:12}, (_,i) => 15+i));
  lane.input(2, 'b', batch(27,2,390), 7);
  lane.input(2, 'b', batch(29,2,390), 8);
  assert.deepEqual(packets.at(-1), [29,30]);
});

test('the first datagram includes bounded, contiguous commands from negotiation', async t => {
  const {lane, peers} = setup(t);
  lane.start(true);
  const send = seq => lane.input(1, 'a', [{seq, fwd:1, right:0, yaw:0, pitch:0}], 0);
  for (let i=1; i<=15; i++) send(i);
  await lane.offer('one', 1);
  send(16);
  const dc = peers[0].connect(), packets = [];
  dc.send = text => packets.push(JSON.parse(text).commands.map(c=>c.seq));
  send(17);
  send(18);
  assert.deepEqual(packets, [Array.from({length:12}, (_,i)=>i+6), [17,18]]);
});
