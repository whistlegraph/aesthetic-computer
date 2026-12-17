// Run directly with node for the pool, or RAX_FULL_STAGE=1 for the rooftop.
import assert from 'node:assert/strict';
import { on, once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { BARE_STAGE, PROTOCOL, STAGE } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-radio-'));
const other = BARE_STAGE ? 'towerStation' : 'poolStation';
async function visit(expected, tune) {
  const app = createRaxServer({stateDir, guests:true, listHandles:async () => []});
  try {
    await app.ready;
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
    if (tune === 'r8dio') await app.store.transact(data => { data[other] = 'kpbj'; });
    const url = `ws://127.0.0.1:${app.server.address().port}/play?room=${STAGE}&protocol=${PROTOCOL}`;
    async function joinRoom(station, change) {
      // The client can close before the server has removed its last member.
      const disconnected = once(app.server, 'upgrade').then(([,socket]) => once(socket,'close'));
      const ws = new WebSocket(url);
      const signal = AbortSignal.timeout(5000);
      ws.on('open', () => ws.send(JSON.stringify({type:'identity'})));
      let panels = false, seated = false, sent = false;
      try {
        for await (const [raw] of on(ws,'message',{signal})) {
          const msg = JSON.parse(raw);
          if (msg.type === 'panels') {
            assert.equal(msg.towerStation,station);
            panels = true;
          }
          if (msg.type === 'welcome') seated = msg.seat >= 0;
          if (msg.type === 'tower-station') {
            assert.equal(msg.towerStation,change);
            break;
          }
          if (seated && panels && !sent) {
            if (!change) break;
            ws.send(JSON.stringify({type:'tower-station',station:change}));
            sent = true;
          }
        }
      } finally {
        ws.close();
        await disconnected;
      }
    }
    await joinRoom(expected,tune);
    assert.equal(app.rooms.has(STAGE),false);
    await joinRoom(tune || expected);
    assert.equal(app.store.data[other],'kpbj');
  } finally {
    await app.close();
  }
}
try {
  await visit(BARE_STAGE ? 'off' : 'ac','r8dio');
  await visit('r8dio','off');
  await visit('off');
  console.log((BARE_STAGE ? 'Pool' : 'Rooftop') + ' station and Off survived room recreation and server restarts.');
} finally {
  await rm(stateDir,{recursive:true,force:true});
}
