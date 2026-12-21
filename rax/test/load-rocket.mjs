// Isolated, ephemeral Origin. Two players fire rockets and two more watch.
// Run directly (outside node --test) to use the production bowl geometry.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { CFG, PROTOCOL, STAGE } from '../world.mjs';
import { rackApproach } from '../raxette.mjs';

process.env.NODE_TEST_CONTEXT = 'load'; // disable weather polling after loading the geometry
const quantiles = (values) => {
  values.sort((a, b) => a - b);
  return [0.5, 0.95, 0.99, 1].map((p) => +values[Math.ceil(values.length * p) - 1]?.toFixed(2));
};
for (const streaming of [true, false]) {
  const app = createRaxServer({
    guests: true,
    oneRoom: true,
    listHandles: async () => [],
    movementRTC: false,
    stateDir: undefined,
  });
  const clients = [],
    rtt = [],
    gaps = [],
    sizes = [];
  let ping,
    flights = 0;
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    for (let i = 0; i < 4; i++) {
      const ws = new WebSocket(
        `ws://127.0.0.1:${app.server.address().port}/play?room=${STAGE}&protocol=${PROTOCOL}&watch=${+(i >= 2)}`,
      );
      const c = { ws, seq: 0, ack: 0, seat: -1, frames: 0 };
      clients.push(c);
      ws.on('message', (raw) => {
        const d = JSON.parse(raw),
          at = performance.now();
        if (d.type === 'welcome' || d.type === 'role') c.seat = d.seat;
        if (d.type === 'pong') rtt.push(at - d.at);
        if (d.type !== 'snapshot' || !c.start) return;
        if (c.last) gaps.push(at - c.last);
        c.last = at;
        c.frames++;
        if (i === 0) {
          sizes.push(raw.length);
          if (d.rockets?.length) flights++;
        }
        if (c.seat < 0) return;
        c.ack = d.acks[c.seat];
        const seq = ++c.seq;
        ws.send(
          JSON.stringify({
            type: 'input',
            in: STAGE,
            commands: [
              {
                seq,
                fwd: Math.sin(seq / 40),
                right: Math.cos(seq / 55),
                yaw: (seq + i * 180) % 360,
                pitch: 12,
                buttons: 0,
                use: seq % 50 === 1,
                fire: seq % 50 === 1,
              },
            ],
          }),
        );
      });
      await once(ws, 'open');
    }
    await delay(300);
    const room = app.rooms.get(STAGE),
      m = room.match;
    assert.deepEqual(
      clients.map((c) => c.seat),
      [0, 1, -1, -1],
    );
    for (const i of [0, 1]) {
      Object.assign(m.seats[i].player, {
        ...rackApproach(i, 'rocket'),
        y: CFG.eyeHeight,
        onGround: true,
        skyEntry: false,
        vx: 0,
        vy: 0,
        vz: 0,
      });
      assert.ok(m.pressStone('rocket', i, m.bowlTurn));
    }
    if (streaming)
      for (const ws of room.clients.keys()) {
        const send = ws.send.bind(ws);
        ws.send = (text, options) =>
          send(
            text,
            typeof text === 'string' && /^\{"type":"(snapshot|ball)"/.test(text) ? { compress: true } : options,
          );
      }
    const began = performance.now();
    for (const c of clients) c.start = c.ws._socket.bytesRead;
    ping = setInterval(() => {
      for (const c of clients) c.ws.send(JSON.stringify({ type: 'ping', at: performance.now() }));
    }, 250);
    await delay(15000);
    const seconds = (performance.now() - began) / 1000;
    console.log(
      JSON.stringify({
        streaming,
        flights,
        snapshotBytes: quantiles(sizes),
        gapMs: quantiles(gaps),
        rttMs: quantiles(rtt),
        fps: clients.map((c) => +(c.frames / seconds).toFixed(1)),
        kbps: clients.map((c) => Math.round(((c.ws._socket.bytesRead - c.start) * 8) / seconds / 1000)),
        behind: clients.slice(0, 2).map((c) => c.seq - c.ack),
      }),
    );
    assert.ok(flights > 0);
    for (const c of clients) assert.ok(c.frames / seconds > 45 && c.seq - c.ack < 15);
  } finally {
    clearInterval(ping);
    for (const c of clients) c.ws.terminate();
    await app.close();
  }
}
