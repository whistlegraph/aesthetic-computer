// 🦷 A look at a boss, in pictures: a local rax, one signed-in body with the gun, the boss let out of the tower at once, and a screenshot each second while its stages are broken by the room's own hand.
//   node rax/test/boss-browser.mjs <out-dir> [seconds]
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { BOSSES } from '../enemies.mjs';

const out = process.argv[2], seconds = Number(process.argv[3] || 14);
if (!out) { console.error('boss-browser.mjs <out-dir> [seconds]'); process.exit(1); }
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-boss-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'], verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu'] });
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 } })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('console', (m) => { if (m.type() === 'error') errors.push(m.text().slice(0, 300)); });
  await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?debug`);
  const state = () => page.evaluate(() => window.rax?.state());
  for (const end = Date.now() + 20000; Date.now() < end; await delay(100)) { const s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  await page.mouse.click(480, 300);
  await page.evaluate(() => window.rax.walkTo({ x: 0, z: 0 }, { within: 0.4, seconds: 6 })).catch(() => {});
  await page.evaluate(() => window.rax.look({ yaw: 0, pitch: 28 }));
  const match = app.rooms.get(STAGE).match;
  // (Nothing else in the air, and the boss owed now: it comes out on the next step.)
  Object.assign(match, { balloons: null, waves: true, heads: [], headsOwed: 0, headAt: 0, wave: 3, bossOwed: BOSSES[0] });
  for (let s = 1; s <= seconds; s++) {
    await delay(1000);
    const boss = match.heads.find((h) => h.boss);
    // (Held off the body, in front of the eye, and its rounds spent a few a second: every stage is seen.)
    if (boss) { Object.assign(boss, { x: 0, y: 6.5, z: 9, vx: 0, vy: 0, vz: 0 }); if (s % 4 === 0) { boss.guard = 0; for (let k = 0; k < boss.max; k++) match.hurtBoss(boss, { x: boss.x, y: boss.y, z: boss.z - boss.r, owner: 0, tally: { n: 0 } }, { x: 0, y: 0, z: 1 }); } else if (s % 4 === 2) match.hurtBoss(boss, { x: boss.x, y: boss.y, z: boss.z - boss.r, owner: 0, tally: { n: 0 } }, { x: 0, y: 0, z: 1 }); }
    await page.screenshot({ path: join(out, `${String(s).padStart(2, '0')}-${boss ? `stage${boss.stage}` : 'none'}.png`) });
  }
  console.log(JSON.stringify({ errors: [...new Set(errors)].slice(0, 8) }, null, 1));
} finally { await browser.close(); await app.close(); await rm(dir, { recursive: true, force: true }); }
process.exit(0);
