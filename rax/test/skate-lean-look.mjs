// 🛹 A look at a skateboard on the bowl's bank in a real page: the body is kept on the wall, heading along it and then up it, and photographed from behind.
//   RAX_HEADLESS=1 RAX_CHROME=/usr/bin/google-chrome node rax/test/skate-lean-look.mjs [dir]
import { scrollCamera } from './camera-wheel.mjs';
import { once } from 'node:events';
import { mkdir } from 'node:fs/promises';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { CFG, STAGE_HALF } from '../world.mjs';

const out = process.argv[2] || new URL('../../tmp/rax/', import.meta.url).pathname;
await mkdir(out, { recursive: true });
process.env.RAX_BOWL_WRIST = 'attached';
const app = createRaxServer({ guests: true, prefix: '/rax' });
app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
const browser = await chromium.launch({ headless: process.env.RAX_HEADLESS === '1', ...(process.env.RAX_CHROME ? { executablePath: process.env.RAX_CHROME } : {}), args: ['--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--use-gl=swiftshader', '--enable-unsafe-swiftshader'] });
const errors = [];
let snap = null;
try {
  const page = await (await browser.newContext({ viewport: { width: 480, height: 320 } })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('websocket', (socket) => socket.on('framereceived', ({ payload }) => { try { const data = JSON.parse(payload.toString()); if (data.type === 'snapshot') snap = data; } catch {} }));
  await page.goto(`http://127.0.0.1:${app.server.address().port}/rax/`);
  await page.locator('canvas#game').waitFor({ state: 'visible' });
  for (let k = 0; k < 400 && !snap?.players?.some(Boolean); k++) await delay(50);
  await delay(3000);
  await page.locator('canvas#game').click();
  await scrollCamera(page);
  const room = [...app.rooms.values()].find((r) => r.match.seats.some((s) => s?.player));
  const rider = room.match.seats.find((s) => s?.player);
  // (The page rides the board itself once it is on it: the body is set rolling at the bank on a slant, and photographed as it goes up and comes round.)
  await delay(1500);
  Object.assign(rider.player, { x: 7, z: -1, y: CFG.eyeHeight, vx: 0, vy: 0, vz: 7, onGround: true, bike: true, monowheel: { type: 'skateboard', speed: 7, lean: 0, slope: 0, roll: 0 } });
  for (let k = 0; k < 12; k++) {
    await page.screenshot({ path: `${out}/skate-${k}.png` });
    const me = rider.player, r = Math.hypot(me.x, me.z);
    console.log(k, 'r', r.toFixed(1), 'on the bank', r > 10.3 && r < 13.6 && bowlHeight(me.x, me.z, STAGE_HALF) > .2, 'slope', (me.monowheel?.slope || 0).toFixed(2), 'speed', (me.monowheel?.speed || 0).toFixed(1));
  }
} finally {
  await browser.close(); app.server.close(); for (const r of app.rooms.values()) r.match?.stop?.();
}
console.log(errors.length ? errors.join('\n') : 'no page errors');
process.exit(errors.length ? 1 : 0);
