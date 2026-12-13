// ✂️ A look at a cut in a real page (cuts.mjs): a room is opened, a box beside the body is cut, and the page is photographed whole, warned and cut.
//   RAX_HEADLESS=1 node rax/test/cut-look.mjs [dir]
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
  const me = snap.players.find(Boolean), rad = (me.yaw || 0) * Math.PI / 180;
  const ahead = { x: me.x + Math.sin(rad) * 5, z: me.z + Math.cos(rad) * 5 };
  console.log('body', me.x.toFixed(1), me.y.toFixed(1), me.z.toFixed(1), 'yaw', me.yaw);
  await page.screenshot({ path: `${out}/cut-0-whole.png` });
  const room = [...app.rooms.values()].find((r) => r.match.seats.some((s) => s?.player));
  const box = { x: 0, y: 2, z: 9, w: 8, h: 12, d: 6 };
  console.log('cut', JSON.stringify(room.match.cut(box, 30)));
  await delay(9000);
  await page.screenshot({ path: `${out}/cut-1-warned.png` });
  console.log('warned: coming', snap.cuts?.some((c) => c.at > snap.tick));
  room.match.uncut();
  room.match.cut(box, 0.5);
  room.match.add({ x: -5, y: 1.5, z: 5, w: 3, h: 3, d: 3, color: 0x4f7fb5 }, 0.5);
  room.match.add({ x: 5, y: 2, z: 4, w: 3, h: 0.4, d: 3 }, 60);
  await delay(9000);
  await page.screenshot({ path: `${out}/cut-3-cut.png` });
  console.log('cut: done', snap.cuts?.every((c) => c.at <= snap.tick));
  room.match.uncut();
  await delay(800);
  await page.screenshot({ path: `${out}/cut-4-back.png` });
  console.log('back: snapshot cuts', snap.cuts);
} catch (e) { failed = true; console.error(e); }
finally { await browser.close(); app.server.close(); }
console.log(errors.length ? 'page errors:\n' + [...new Set(errors)].join('\n') : 'no page errors');
process.exit(failed || errors.length ? 1 : 0);
