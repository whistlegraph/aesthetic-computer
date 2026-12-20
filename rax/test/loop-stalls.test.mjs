// 🧊 The server's own late clock (GET /stalls, `loop`): a row says how much of
// the wait was the loop's own last turn, so the world's step can be told from
// everything else that shares the thread.
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { stallCause } from '../wire.mjs';

test('a late loop says whether its own turn or something else held the thread', async () => {
  const app = createRaxServer({ guests: true, listHandles: async () => [] });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const port = app.server.address().port;
  const ws = new WebSocket(`ws://127.0.0.1:${port}/play?room=loopstalls&protocol=${PROTOCOL}`);
  const loop = async () => (await (await fetch(`http://127.0.0.1:${port}/stalls`)).json()).loop;
  const wait = (ms) => new Promise((r) => setTimeout(r, ms));
  try {
    await new Promise((resolve, reject) => {
      ws.on('error', reject);
      ws.on('message', (raw) => { if (JSON.parse(raw).type === 'welcome') resolve(); });
    });
    await wait(100);
    // (A loop on time keeps no rows. On a busy machine the join and the first cold ticks can run past the mark: those rows are set aside.)
    const before = await loop();
    // Something that is not the loop holds the thread: the wait is long, the loop's own turn was not.
    const until = performance.now() + 180;
    while (performance.now() < until);
    await wait(50);
    const other = (await loop())[before.length];
    assert.ok(other.gap >= 150, `the wait is counted (${other.gap} ms)`);
    assert.ok(other.own < 50, `and is not the loop's own (${other.own} ms)`);
    // The loop's own turn is long (many ticks owed at once): the next row's wait is its own.
    const turn = app.clock.step(120000);
    await turn;
    await wait(50);
    const rows = await loop(), own = rows.findLast((row) => row.ticks > 100); // (the turn that ran the owed ticks, whatever else a busy machine added)
    assert.ok(own && rows.length >= before.length + 2);
    assert.ok(own.own >= 100 && own.own <= own.gap + 1, `a long turn is its own (${own.own} of ${own.gap} ms)`);
    // …and it says what that turn was made of: the ticks it ran, their steps, and their snapshots and sends.
    for (const key of ['at', 'clients', 'gap', 'own', 'rooms', 'ticks', 'step', 'send']) assert.ok(Number.isFinite(own[key]), key);
    assert.ok(own.ticks > 1 && own.step + own.send <= own.own + 2, `the parts are within the turn (${own.ticks} ticks, ${own.step} + ${own.send} of ${own.own} ms)`);
    assert.ok(Number.isFinite(own.cpu), 'with the processor time the process had');
    // (a machine busy with other work may give this process little of the turn: then the row says so)
    assert.ok(['the world’s step', 'snapshots and sends', 'starved'].includes(stallCause(own)), stallCause(own));
  } finally {
    ws.terminate();
    await app.close?.();
    app.server.close();
    app.server.closeAllConnections?.();
  }
});
