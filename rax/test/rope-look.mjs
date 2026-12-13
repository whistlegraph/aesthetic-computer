// 🪢 A look at the drone's string in a real page (rope.mjs): the body is put in the sea, photographed with the string down, then X is held and it is photographed on the climb.
//   RAX_HEADLESS=1 RAX_CHROME=/usr/bin/google-chrome node rax/test/rope-look.mjs [dir]
import { once } from 'node:events';
import { mkdir } from 'node:fs/promises';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const out = process.argv[2] || new URL('../../tmp/rax/', import.meta.url).pathname;
await mkdir(out, { recursive: true });
const app = createRaxServer({ guests: true, prefix: '/rax' });
app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
const browser = await chromium.launch({ headless: process.env.RAX_HEADLESS === '1', ...(process.env.RAX_CHROME ? { executablePath: process.env.RAX_CHROME } : {}), args: ['--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--use-gl=swiftshader', '--enable-unsafe-swiftshader'] });
const errors = [];
let snap = null, failed = false;
try {
  const page = await (await browser.newContext({ viewport: { width: 1280, height: 800 } })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('websocket', (socket) => socket.on('framereceived', ({ payload }) => { try { const data = JSON.parse(payload.toString()); if (data.type === 'snapshot') snap = data; } catch {} }));
  await page.goto(`http://127.0.0.1:${app.server.address().port}/rax/`);
  await page.locator('canvas#game').waitFor({ state: 'visible' });
  for (let k = 0; k < 400 && !snap?.players?.some(Boolean); k++) await delay(50);
  await delay(3000);
  const room = [...app.rooms.values()].find((r) => r.match.seats.some((s) => s?.player));
  const body = room.match.seats.find((s) => s?.player).player;
  Object.assign(body, { x: 0, z: -21, y: 0, vx: 0, vy: 0, vz: 0, onGround: false });
  await delay(6000);
  const me = () => snap.players.find(Boolean);
  console.log('in the sea:', 'swimming', !!me().swimming, 'rope', JSON.stringify(me().rope));
  await page.screenshot({ path: `${out}/rope-0-down.png` });
  await page.locator('canvas#game').click();
  await page.dispatchEvent('canvas#game', 'mousemove', { movementX: 0, movementY: -260, bubbles: true }); // (look up at the drone)
  await page.keyboard.down('KeyX');
  await delay(7000);
  console.log('held X:', 'climb', !!me().climb, 'y', me().y.toFixed(2));
  await page.screenshot({ path: `${out}/rope-1-climb.png` });
  await page.keyboard.up('KeyX');
  await delay(5000);
  console.log('let go:', 'onGround', me().onGround, 'y', me().y.toFixed(2), 'rope', JSON.stringify(me().rope));
  await page.screenshot({ path: `${out}/rope-2-back.png` });
} catch (e) { failed = true; console.error(e); }
finally { await browser.close(); app.server.close(); }
console.log(errors.length ? 'page errors:\n' + [...new Set(errors)].join('\n') : 'no page errors');
process.exit(failed || errors.length ? 1 : 0);
