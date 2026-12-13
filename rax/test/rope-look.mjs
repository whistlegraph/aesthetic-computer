// Fall from above the rail and return without pressing a key.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir } from 'node:fs/promises';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { HZ, SWIM_TICKS, SINK_TICKS } from '../world.mjs';

const out = process.argv[2] || new URL('../../tmp/rax/', import.meta.url).pathname;
await mkdir(out, { recursive: true });
const app = createRaxServer({ guests: true, prefix: '/rax' });
app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
const browser = await chromium.launch({ headless: process.env.RAX_HEADLESS === '1', ...(process.env.RAX_CHROME ? { executablePath: process.env.RAX_CHROME } : {}), args: ['--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--enable-unsafe-webgpu', '--use-angle=gl', '--ignore-gpu-blocklist', '--enable-unsafe-swiftshader'] });
const errors = [];
let snap = null, failed = false;
try {
  const page = await (await browser.newContext({ viewport: { width: 480, height: 300 } })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('websocket', (socket) => socket.on('framereceived', ({ payload }) => { try { const data = JSON.parse(payload.toString()); if (data.type === 'snapshot') snap = data; } catch {} }));
  await page.goto(`http://127.0.0.1:${app.server.address().port}/rax/`);
  await page.locator('canvas#game').waitFor({ state: 'visible' });
  for (let k = 0; k < 400 && !snap?.players?.some(Boolean); k++) await delay(50);
  await delay(3000);
  await page.locator('canvas#game').click();
  const room = [...app.rooms.values()].find((r) => r.match.seats.some((s) => s?.player));
  // Keep an overtopping wave out of this run.
  const calm = Date.UTC(2026, 11, 13) + 30000;
  room.match.now = () => calm;
  const portrait = async name => {
    const {width, height, data} = PNG.sync.read(await page.screenshot({path: `${out}/${name}.png`}));
    const colors = new Map();
    for (let y=height-52; y<height-24; y++) for (let x=0; x<32; x++) {
      const color = data.readUIntBE((y*width+x)*4, 3);
      colors.set(color, (colors.get(color) || 0) + 1);
    }
    return colors;
  };
  const body = room.match.seats.find((s) => s?.player).player;
  Object.assign(body, { x: 0, z: -21, y: 8, vx: 0, vy: 0, vz: 0, onGround: false, skyEntry:false, pitch:0 });
  const first = body.life;
  const me = () => snap.players.find(Boolean);
  for (let i=0;i<100 && !(me()?.z < -20 && me().y < 4);i++) await delay(10);
  const falling = await portrait('fall');
  assert.ok(falling.get(0xffe066) > 80, 'yellow scream face');
  for (let i=0;i<200 && !me()?.swimming;i++) await delay(50);
  assert.ok(me().swimming && !me().rope);
  console.log('in the sea:', 'swimming', !!me().swimming, 'rope', JSON.stringify(me().rope));
  const drowning = await portrait('swim');
  assert.ok(drowning.get(0x83faff) > 80 && drowning.get(0xffffff) >= 16, 'cyan scream and bubbles');
  const glow = page.locator('[data-rax-sea-light]');
  await page.waitForFunction(() => {
    const light = document.querySelector('[data-rax-sea-light]');
    const y = light?.style.background.match(/vmax(?: at 50% ([\d.]+)%)?,/);
    return y && Number(y[1] ?? 50) <= 90 && Number(light.style.opacity) >= .75;
  }, null, {timeout:5000});
  assert.ok(me().seaTicks >= SWIM_TICKS && me().seaTicks < SWIM_TICKS + SINK_TICKS && !me().climb);
  console.log('light visible after', me().seaTicks/HZ, 'seconds in the sea');
  await page.screenshot({ path: `${out}/sink.png` });
  for (let i=0;i<400 && me().life===first;i++) await delay(50);
  await glow.waitFor({state:'detached', timeout:5000});
  assert.ok(me().life===first+1 && me().skyEntry);
  console.log('returned above the bowl at', me().y.toFixed(2));
  const back = await portrait('return');
  assert.ok(!back.has(0x052344) && !back.has(0x380c28), 'live portrait returns');
  let approach = me().vy;
  for (let i=0; i<300 && !me().onGround; i++) {
    approach = me().vy;
    await delay(20);
  }
  assert.ok(me().onGround && me().life === first+1 && !me().reborn);
  assert.ok(approach < 0 && approach > -4, `soft approach: ${approach}`);
  console.log('last downward speed before landing', (-approach).toFixed(2), 'm/s');
  await page.screenshot({ path: `${out}/land.png` });
} catch (e) { failed = true; console.error(e); }
finally { await browser.close(); app.server.close(); }
console.log(errors.length ? 'page errors:\n' + [...new Set(errors)].join('\n') : 'no page errors');
process.exit(failed || errors.length ? 1 : 0);
