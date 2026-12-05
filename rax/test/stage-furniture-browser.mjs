// Fly the browser drone into the rack. A second connection observes the result.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { STAGE, STAGE_RACK, PROTOCOL } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-furniture-'));
const app = createRaxServer({ stateDir: dir, guests: false, listHandles: async () => [] });
const sockets = [];
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  async function observe(room) {
    const ws = new WebSocket(`ws://${host}/play?room=${room}&protocol=${PROTOCOL}&watch=1`);
    sockets.push(ws);
    const events = [];
    ws.on('message', raw => {
      const msg = JSON.parse(raw);
      if (msg.type === 'snapshot') events.push(...msg.events);
    });
    await once(ws, 'open');
    return events;
  }
  const events = await observe(STAGE);
  await observe('studio');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {});
  const page = await browser.newPage({ viewport: { width: 680, height: 420 } });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.goto(`http://${host}/?room=${STAGE}&debug`);
  await page.waitForFunction(() => window.raxDebug?.().seat === -1 && window.raxDebug().tick > 5);
  const geometry = await page.evaluate(async (stage) => {
    const { halfOf, roofBoxes } = await import('./world.mjs');
    return Object.fromEntries([stage, 'studio'].map(room => [room, roofBoxes(halfOf(room), room).filter(b => b.fixture)]));
  }, STAGE);
  for (const [room, clientBoxes] of Object.entries(geometry))
    assert.deepEqual(app.rooms.get(room).match.walls.filter(b => b.fixture), clientBoxes);
  assert.deepEqual([...new Set(geometry[STAGE].map(b => b.fixture))].sort(),
    ['dispenser', 'flagpole', 'gearTable', 'nadeTable', 'rack', 'radio', 'schemeSwitch']);
  assert.deepEqual(geometry.studio, []);

  const pose = { x: 0, y: STAGE_RACK.height - 0.10, z: STAGE_RACK.z - 3, yaw: 0, pitch: 0 };
  await page.evaluate(at => window.raxLook(at), pose);
  await page.keyboard.down('w');
  const deadline = Date.now() + 6000;
  const atRack = e => e.type === 'downed' && e.crash && e.solid && Math.abs(e.at.x) < 0.3 &&
    Math.abs(e.at.y - pose.y) < 0.18 && e.at.z > STAGE_RACK.z - 0.85 && e.at.z < STAGE_RACK.z - 0.20;
  while (!events.some(atRack) && Date.now() < deadline) await new Promise(resolve => setTimeout(resolve, 30));
  await page.keyboard.up('w');
  const crash = events.find(atRack);
  assert(crash?.eye, 'the other socket saw the drone go down on the approach side of the rack');
  assert(events.some(e => e.type === 'blast' && e.tick === crash.tick && e.at.z === crash.at.z));
  assert.deepEqual(errors, []);
  console.log('Stage fixtures matched on both peers. Flying into the rack broadcast a solid collision, blast and downed drone.');
} finally {
  await browser?.close();
  for (const ws of sockets) ws.terminate();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
