// 📡 The datagram lane end to end, with a real peer on each side (werift, as
// lith runs it; skipped where werift is not installed): one guest walks, one
// watches with the lane open and hears the walker's body by datagram, ahead of
// or beside the socket; the watcher's wire row reaches GET /wire with the
// server's own side of the lane.
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { Connection } from '../connection.mjs';
import { movementChannel } from '../movement-channel.mjs';
import { decodeBodyPacket } from '../body-packet.mjs';
import { BodyTracks } from '../net.mjs';
import { WireWatch } from '../wire.mjs';

import { createRequire } from 'node:module';
import { pathToFileURL } from 'node:url';

// (werift is lith's: found from there, as the server's own peer finds it.)
const werift = await (async () => {
  try { return await import(pathToFileURL(createRequire(new URL('../../lith/package.json', import.meta.url)).resolve('werift')).href); }
  catch { return null; }
})();

test('a watcher hears another body by datagram, and its wire row reaches /wire', { skip: !werift && 'werift is not installed here' }, async () => {
  const app = createRaxServer({ guests: true, movementRTC: true, listHandles: async () => [] });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const port = app.server.address().port, url = `ws://127.0.0.1:${port}/play?room=wirelane&protocol=${PROTOCOL}`;
  const join = () => {
    const ws = new WebSocket(url), seen = { welcome: null, snaps: [] };
    ws.on('message', (raw) => {
      const data = JSON.parse(raw);
      if (data.type === 'welcome' || data.type === 'role') seen.welcome = data;
      if (data.type === 'snapshot') seen.snaps.push(data);
      seen.last = data;
      ws.emit('word', data);
    });
    return { ws, seen };
  };
  const until = async (fn, ms = 10000) => { const end = Date.now() + ms; while (Date.now() < end) { const v = fn(); if (v) return v; await new Promise((r) => setTimeout(r, 20)); } throw Error('timed out'); };
  const walker = join(), watcher = join();
  try {
    await until(() => walker.seen.welcome?.seat >= 0 && watcher.seen.welcome?.seat >= 0);
    const ownSeat = watcher.seen.welcome.seat, walkSeat = walker.seen.welcome.seat;
    assert.ok(watcher.seen.welcome.movementEpoch, 'the server offers the lane');
    // The watcher opens its lane as the page does (client.mjs), and keeps its tracks and its wire as the page does.
    const tracks = new BodyTracks(), wire = new WireWatch();
    let heard = 0, carried = 0;
    const echoes = [];
    // First present an older page, then advertise binary support on reconnect.
    const signaling = {
      get readyState() { return watcher.ws.readyState; },
      send(text) {
        const data = JSON.parse(text);
        if (data.type === 'movement-open' && data.attempt === 1) delete data.bodyPacket;
        watcher.ws.send(JSON.stringify(data));
      },
    };
    const lane = movementChannel(signaling, (state) => {
      if (!state.bodies) return false;
      assert.equal(state.room, 'wirelane');
      assert.ok(state.bodies.every((row) => row[0] !== ownSeat), 'never the watcher\'s own body');
      heard++;
      carried += tracks.datagram(state.tick, state.bodies, ownSeat).length;
      wire.datagram('bodies', state.tick, performance.now());
      return false;
    }, werift.RTCPeerConnection, { onEcho: (echo, at) => echoes.push({ ...echo, heardAt: at }) });
    watcher.ws.on('word', (data) => {
      if (data.type === 'movement-offer') {
        const lines = data.sdp.split(/\r?\n/);
        assert.equal(lines.filter(line => line === 'a=ice-lite').length, 1);
        assert.ok(lines.indexOf('a=ice-lite') < lines.findIndex(line => line.startsWith('m=')),
          'Firefox requires ice-lite at session scope');
        void lane.offer(data.sdp, data.attempt);
      }
      if (data.type === 'movement-unavailable') lane.unavailable(data.attempt, data.reason);
      if (data.type === 'snapshot') {
        wire.lane(lane.status());
        tracks.snapshot(data, ownSeat);
        wire.socket(data.tick, performance.now(), 60, data.players.some((p, i) => p && i !== ownSeat));
      }
    });
    lane.start(true);
    await until(() => lane.status().open, 12000);
    // Lose the server peer while keeping the authoritative socket open.
    const room = [...app.rooms.values()].find(r => [...r.clients.values()].includes(ownSeat));
    const socket = [...room.clients].find(([, seat]) => seat === ownSeat)[0];
    const original = socket.movementPeer;
    let legacy = 0;
    const originalSend = original.send.bind(original);
    original.send = text => {
      if (typeof text === 'string' && JSON.parse(text).bodies) legacy++;
      return originalSend(text);
    };
    await until(() => legacy > 2 && heard > 2);
    original.close();
    await until(() => lane.status().rtcState === 'retry');
    const before = watcher.seen.snaps.length;
    await until(() => watcher.seen.snaps.length >= before + 3);
    assert.equal(watcher.ws.readyState, WebSocket.OPEN);
    assert.equal(lane.status().open, false);
    await until(() => lane.status().open, 18000);
    assert.notEqual(socket.movementPeer, original);
    assert.equal(lane.status().rtcAttempts, 2);
    assert.equal(lane.status().rtcOpens, 2);
    // Compare server dispatch order independently of local network timing.
    const peer = socket.movementPeer, sendFast = peer.send.bind(peer), sendOrdered = socket.send.bind(socket);
    // A low-priority packet cannot consume credit reserved for urgent
    // movement. Asking to reserve a full burst forces this case on loopback.
    peer.take();
    peer.send('{}',7000);
    assert.deepEqual(peer.take(),{sent:0,dropped:1,bytes:0});
    let lastSnapshot = -1, lastBody = -1, paired = 0, outOfOrder = 0;
    let packed = 0;
    peer.send = text => {
      const data = Buffer.isBuffer(text) ? decodeBodyPacket(text) : JSON.parse(text);
      if (data.bodies) {
        assert.ok(Buffer.isBuffer(text));
        assert.equal(text.length, 11 + 'wirelane'.length + 35);
        packed++;
        if (lastSnapshot >= data.tick) outOfOrder++;
        lastBody = data.tick;
      }
      return sendFast(text);
    };
    socket.send = (text, ...args) => {
      if (typeof text === 'string') {
        const data = JSON.parse(text);
        if (data.type === 'snapshot') {
          lastSnapshot = data.tick;
          if (lastBody === data.tick) paired++;
        }
      }
      return sendOrdered(text, ...args);
    };
    const beforeWalk = heard;
    // The walker walks.
    const epoch = walker.seen.welcome.movementEpoch;
    let seq = 0;
    const walking = setInterval(() => {
      const commands = [{ seq: ++seq, fwd: 1, right: 0, yaw: 45, pitch: 0, buttons: 0 }];
      walker.ws.send(JSON.stringify({ type: 'input', commands, epoch, in: 'wirelane' }));
    }, 1000 / 60);
    try { await until(() => heard > beforeWalk + 60, 8000); }
    finally {
      clearInterval(walking);
      peer.send = sendFast;
      socket.send = sendOrdered;
    }
    assert.ok(packed > 0, 'the replacement peer received binary poses');
    assert.ok(paired > 0, 'ordered snapshots continue alongside body datagrams');
    assert.equal(outOfOrder, 0, 'movement is queued before its ordered snapshot');
    // (Over loopback the socket often wins: a datagram for a tick it already brought is dropped, and counted stale.)
    const track = tracks.track(walkSeat);
    assert.ok(track.at(-1).players[walkSeat].x !== track[0].players[walkSeat].x, 'the walker moved in the watcher\'s track');
    assert.equal(tracks.track(ownSeat), undefined);
    // 🕰️ The watcher's own datagram comes back on its receipt with the room's clock: the lane's round trip, and the clock set by it.
    const sentAt = Date.now();
    assert.equal(lane.input(watcher.seen.welcome.movementEpoch, 'wirelane', [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, buttons: 0 }], 0), 1);
    const echo = await until(() => echoes[0], 4000);
    const clock = new Connection();
    assert.equal(clock.echo(echo.at, echo.heardAt, echo.utc), true);
    assert.ok(clock.udpRtt >= 0 && clock.udpRtt < 1000, 'a loopback trip: ' + clock.udpRtt);
    assert.ok(echo.utc >= sentAt && echo.utc <= Date.now() && Number.isSafeInteger(echo.tick));
    assert.ok(Math.abs(performance.now() + clock.utcOffset - Date.now()) < 1000, 'the room clock read off the lane agrees with this machine\'s');
    // Five seconds of the wire, sent up as the page does, and read back.
    wire.lane(lane.status());
    const row = wire.tick(performance.now() + 5000);
    row.ms = Math.max(1000, row.ms);
    watcher.ws.send(JSON.stringify({ type: 'wire-pace', ...row, agent: 'other', rttUdp: clock.udpRtt }));
    const got = await until(async () => null, 300).catch(() => null);
    const res = await fetch(`http://127.0.0.1:${port}/wire`), wireData = await res.json();
    assert.equal(res.status, 200);
    assert.equal(wireData.rows.length, 1);
    const [r] = wireData.rows;
    assert.ok(r.bodiesIn > 0 && r.ws > 0, JSON.stringify(r));
    assert.ok(r.srvSent > 0, 'the server counted what it sent down the lane');
    assert.equal(wireData.pages[0].lane, 'open');
    assert.equal(wireData.pages[0].rttUdp, Math.round(clock.udpRtt));
    assert.equal(wireData.lanes, 1);
    assert.equal(wireData.pages[0].rtcState, 'open');
    assert.equal(wireData.pages[0].rtcAttempts, 2);
    assert.equal(wireData.pages[0].rtcOpens, 2);
    assert.ok(['peer-closed', 'channel-closed', 'ice-failed'].includes(r.rtcReason));
    assert.equal(r.first + r.stale + r.wsFirst >= r.bodiesIn - 1, true, 'every datagram was first, stale, or beaten');
    console.log('wire row', JSON.stringify({ ws: r.ws, bodiesIn: r.bodiesIn, carried, first: r.first, wsFirst: r.wsFirst, lead: r.lead, stale: r.stale, srvSent: r.srvSent, srvDropped: r.srvDropped }));
    void got;
    lane.close();
  } finally {
    walker.ws.close(); watcher.ws.close();
    await app.close?.();
    app.server.close();
  }
});

test('the lane is made ready before the first join: a lane opened after the warming is quick', { skip: !werift && 'werift is not installed here' }, async () => {
  const { movementPeer, warmMovementPeer } = await import('../../lith/rax-movement-peer.mjs');
  const took = await warmMovementPeer();
  assert.ok(Number.isFinite(took) && took >= 0);
  // The library, the certificate and a first peer are behind it: an offer now is the cheap, later kind.
  const began = performance.now();
  let sdp = null;
  const peer = await movementPeer({ offer: (text) => { sdp = text; }, input() {}, closed: () => false });
  const lane = performance.now() - began;
  assert.match(sdp, /^a=ice-lite\r?\nm=application/m);
  assert.ok(lane < Math.max(60, took), `a lane after warming (${lane.toFixed(1)} ms) costs less than the warming did (${took.toFixed(1)} ms)`);
  peer.close?.();
});
