// Real pictures of rax's things for the poster: a local rax, one body, a look at each thing.
//   node papers/rax/posters/figures/capture.mjs <out-dir>
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../../../../rax/server.mjs';
import { STAGE } from '../../../../rax/world.mjs';

const out = process.argv[2];
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-poster-'));
const app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
  const page = await browser.newPage({ viewport: { width: 1200, height: 800 }, deviceScaleFactor: 2 });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player && window.rax?.state().nearby.length, null, { timeout: 30000 });
  await page.mouse.click(600, 400);
  const nearby = await page.evaluate(() => rax.state().nearby);
  await writeFile(join(out, 'nearby.json'), JSON.stringify(nearby, null, 1));
  const seat = await page.evaluate(() => raxDebug().seat);
  const body = () => app.rooms.get(STAGE).match.seats[seat].player;
  const want = (process.env.SHOTS || '').split(',').filter(Boolean);
  for (const o of nearby) {
    if (want.length ? !want.includes(o.id) : o.kind !== 'vehicle') continue;
    const [dx, dz] = (process.env.FROM || '1.7,0').split(',').map(Number);
    Object.assign(body(), { x: o.x + dx, z: o.z + dz, y: Number(process.env.EYE || 1.7), yaw: 0, pitch: 0 });
    body().life++;
    await delay(900);
    await page.evaluate((id) => rax.look(id), o.id).catch(() => {});
    await delay(1600);
    await page.screenshot({ path: join(out, o.id.replace(/[^a-z0-9-]/gi, '_') + '.png') });
  }
  console.log(JSON.stringify({ errors: [...new Set(errors)].slice(0, 6), kinds: [...new Set(nearby.map((o) => o.kind))], n: nearby.length }));
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
