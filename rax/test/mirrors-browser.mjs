// 🪞 A look at the hall of mirrors (mirrors.mjs) in a browser: set down in it, on the pavilion in the main room; look
// down the hall and at a wall, take the pistol off the plinth, shoot the glass,
// and pictures of the shards falling. RAX_BOUNCES=n sets how deep it reflects.
// node test/mirrors-browser.mjs <out-dir>
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { HALL } from '../mirrors.mjs';

const out = process.argv[2];
if (!out) { console.error('mirrors-browser.mjs <out-dir>'); process.exit(1); }
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-mirrors-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
  verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 } })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('console', (m) => { if (m.type() === 'error') errors.push(m.text().slice(0, 600)); });
  await page.addInitScript((bounces) => { window.acTOKEN = 'jeffrey'; if (bounces) window.raxHallBounces = Number(bounces); }, process.env.RAX_BOUNCES || '');
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?debug`);
  const state = () => page.evaluate(() => window.rax?.state());
  for (const end = Date.now() + 20000; Date.now() < end; await delay(100)) { const s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  await page.mouse.click(480, 300);
  // Set down in the hall, by its door, facing down its length (south).
  const body = app.rooms.get(STAGE).match.seats.find(Boolean).player;
  Object.assign(body, { x: HALL.x, y: HALL.y + 1.7, z: HALL.z + 3.5, vx: 0, vy: 0, vz: 0 });
  await page.evaluate(() => window.rax.look({ yaw: 180, pitch: 0 }));
  const shot = (name) => page.screenshot({ path: join(out, `${name}.png`) });
  const fps = () => page.evaluate(() => window.raxDebug?.()?.fps ?? null).catch(() => null);
  await delay(1500); await shot('01-down-the-hall');
  await page.evaluate(() => window.rax.look({ yaw: 90, pitch: 0 })); await delay(700); await shot('02-east-wall');
  await page.evaluate(() => window.rax.look({ yaw: 45, pitch: -15 })); await delay(700); await shot('03-corner');
  await page.evaluate(() => window.rax.look({ yaw: 0, pitch: 0 })); await delay(700); await shot('04-the-door');
  // The pistol off the plinth, then a few rounds into the north wall and the east.
  const s = await state();
  const pistol = s.nearby.find((t) => t.kind === 'thing' && /pistol|gun|m6e/i.test(t.name || ''));
  if (pistol) {
    for (let k = 0; k < 3; k++) { Object.assign(app.rooms.get(STAGE).match.seats.find(Boolean).player, { x: HALL.x, y: HALL.y + 1.7, z: HALL.z + 0.8, vx: 0, vy: 0, vz: 0 }); await delay(120); }
    await page.evaluate((id) => { window.rax.look(id); window.rax.use(); }, pistol.id);
  }
  await delay(900);
  { const it = app.rooms.get(STAGE).match.items.get('house-gun-mirrors'); console.log('AFTER-PICK', (await state())?.you?.holding, it && JSON.stringify({ x: it.x, y: it.y, z: it.z, holder: it.holder })); }
  await page.evaluate(() => window.rax.look({ yaw: 20, pitch: 8 })); await delay(500); await shot('05-armed');
  for (const [yaw, pitch] of [[20, 8], [-15, 14], [70, 4]]) {
    await page.evaluate(([y, p]) => window.rax.look({ yaw: y, pitch: p }), [yaw, pitch]); await delay(250);
    await page.evaluate(() => window.rax.use()); await delay(450);
  }
  console.log('GLASS', JSON.stringify([...(app.rooms.get(STAGE).match.glass?.keys() || [])]), 'SAFE', app.rooms.get(STAGE).match.gunSafeFor(0));
  for (let n = 6; n <= 9; n++) { await delay(220); await shot(`0${n}-glass`); }
  await page.evaluate(() => window.rax.look({ yaw: 20, pitch: -35 })); await delay(1500); await shot('10-shards-down'); await page.evaluate(() => window.rax.look({ yaw: 30, pitch: -85 })); await delay(1200); await shot('10b-at-my-feet');
  await page.evaluate(() => window.rax.look({ yaw: 0, pitch: 0 })); await delay(500); await shot('11-broken-panes');
  // Out of the door, and the hall from the bowl's side.
  for (let k = 0; k < 5; k++) { Object.assign(app.rooms.get(STAGE).match.seats.find(Boolean).player, { x: HALL.x, y: HALL.y + 1.7, z: HALL.z + HALL.long / 2 + 1.4, vx: 0, vy: 0, vz: 0 }); await delay(100); }
  await page.evaluate(() => window.rax.look({ yaw: 180, pitch: -5 })); await delay(1200); await shot('12-outside');
  { const it = app.rooms.get(STAGE).match.items.get("house-gun-mirrors"); console.log("PISTOL", it && JSON.stringify({ x: it.x, y: it.y, z: it.z, holder: it.holder, shelf: it.shelf })); }
  console.log(JSON.stringify({ errors: [...new Set(errors)].slice(0, 8), room: (await state())?.room, you: (await state())?.you, held: (await state())?.you?.holding ?? null, pistol: pistol?.name ?? null, fps: await fps() }, null, 1));
} finally {
  await browser.close();
  await app.close();
  await rm(dir, { recursive: true, force: true }).catch(() => {});
}
