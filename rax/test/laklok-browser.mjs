// 🔔 The laklok room in a real page (laklok.mjs): both screens stand in it and nowhere else, the board hears AC's public endpoint with no credentials, what is typed in the window is typed in its own page, and on a page that cannot read AC the window is a card.
// (The window's page is a stand-in served beside rax: the real one is only on aesthetic.computer. The board asks the real endpoint.)
// Not on a desk Mac: on poorslice or panda, with Chrome and puppeteer. node rax/test/laklok-browser.mjs [dir for the pictures]
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import puppeteer from 'puppeteer';
import { createRaxServer } from '../server.mjs';
import { LAKLOK, LAKLOK_WINDOW, LAKLOK_BOARD } from '../laklok.mjs';
const LAKLOK_KEY = LAKLOK;
const out = process.argv[2] || '.';
const STANDIN = `<!doctype html><meta charset="utf-8"><title>stand-in</title>
<style>html,body{margin:0;overflow:hidden;background:#123}canvas{position:fixed;inset:0;width:100%;height:100%}textarea{position:fixed;left:0;top:0;opacity:0}</style>
<canvas id="c" width="320" height="200"></canvas><textarea id="t"></textarea>
<script>
  const c = document.getElementById('c'), g = c.getContext('2d'), t = document.getElementById('t');
  addEventListener('keydown', () => { if (document.activeElement !== t) t.focus(); });
  t.focus();
  (function draw() {
    g.fillStyle = '#16304f'; g.fillRect(0, 0, 320, 200);
    g.fillStyle = '#fff'; g.font = '20px monospace'; g.fillText('stand-in for /laklok', 12, 40);
    g.fillStyle = '#ffe678'; g.fillText('typed: ' + t.value, 12, 90);
    requestAnimationFrame(draw);
  })();
</script>`;
const app = createRaxServer({ guests: true, stateDir: await mkdtemp(join(tmpdir(), 'rax-laklok-look-')), listHandles: async () => ['jeffrey'],
  verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
const [rax] = app.server.listeners('request');
app.server.removeAllListeners('request');
app.server.on('request', (req, res) => (req.url.startsWith('/standin')
  ? res.writeHead(200, { 'Content-Type': 'text/html', 'Cache-Control': 'no-store' }).end(STANDIN) : rax(req, res)));
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const base = `http://127.0.0.1:${app.server.address().port}`;
const browser = await puppeteer.launch({ executablePath: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome', headless: true, args: ['--enable-unsafe-webgpu'] });
const errors = [], asked = [];
const report = {};
try {
  const open = async (path, standin) => {
    const context = await browser.createBrowserContext();
    const page = await context.newPage();
    await page.setViewport({ width: 1280, height: 800 });
    page.setDefaultTimeout(30000);
    page.on('pageerror', (e) => errors.push(e.message));
    page.on('request', (r) => { if (/chat-messages/.test(r.url())) asked.push({ url: r.url(), method: r.method(), cookie: r.headers().cookie || null, auth: r.headers().authorization || null }); });
    await page.evaluateOnNewDocument((standin) => {
      window.acTOKEN = 'jeffrey';
      if (standin) window.raxWindowURL = (piece) => `/standin?piece=${piece}`;
      window.opened = [];
      window.open = (url) => { window.opened.push(url); return null; };
    }, standin);
    await page.goto(base + path);
    await page.waitForFunction(() => window.raxDebug?.().player && window.raxLaklok);
    return page;
  };
  // 1. The room by its own word, with a page that can read the window.
  const page = await open(`/?room=${LAKLOK}&debug`, true);
  const d = await page.evaluate(() => raxDebug());
  report.room = d.room; report.panels = d.panels; report.player = d.player;
  assert.equal(d.room, LAKLOK);
  for (const id of [LAKLOK_WINDOW.id, LAKLOK_BOARD.id]) assert.ok(d.panels.includes(id), `${id} stands in the room`);
  assert.ok(!d.panels.includes('ac-prompt') && !d.panels.includes('ac-laer-klokken'), 'the studio\'s windows are not here');
  await page.waitForFunction(() => ['heard', 'quiet', 'unreached'].includes(raxLaklok.status()));
  report.board = await page.evaluate(() => ({ status: raxLaklok.status(), lines: raxLaklok.lines().length, last: raxLaklok.lines().at(-1), writesHere: raxLaklok.writesHere() }));
  await page.evaluate(() => raxLook({ yaw: 0, pitch: 4 }));
  await page.waitForFunction((id) => raxWindows.all.find((w) => w.def.id === id).seen, {}, LAKLOK_WINDOW.id);
  report.frames = await page.evaluate(() => [...document.querySelectorAll('iframe[data-rax-window]')].map((f) => [f.dataset.raxWindow, f.src]));
  await new Promise((r) => setTimeout(r, 1500));
  await page.screenshot({ path: join(out, 'laklok-room.png') });
  // 2. Stepped in to the window, what is typed is typed in the page's own frame.
  const body = () => app.rooms.get(LAKLOK).match.seats.find(Boolean).player;
  Object.assign(body(), { x: LAKLOK_WINDOW.x, z: LAKLOK_WINDOW.z - 3, y: 1.7, yaw: 0, pitch: 0 }); body().life++;
  await page.waitForFunction(([x, z]) => { const p = raxDebug().player; return Math.hypot(p.x - x, p.z - z) < 0.5; }, {}, [LAKLOK_WINDOW.x, LAKLOK_WINDOW.z - 3]);
  await page.evaluate(() => raxLook({ yaw: 0, pitch: 0 }));
  await page.waitForFunction((id) => raxDebug().focus === `panel:${id}`, {}, LAKLOK_WINDOW.id);
  await page.keyboard.press('ShiftLeft');
  await page.keyboard.press('KeyF');
  await page.waitForFunction((id) => raxDebug().dock?.id === `panel:${id}` && raxDebug().dock.t === 1, {}, LAKLOK_WINDOW.id);
  await page.waitForFunction(() => document.activeElement?.dataset?.raxWindow);
  await page.keyboard.type('hej');
  report.typedInFrame = await page.evaluate((id) => document.querySelector(`iframe[data-rax-window="${id}"]`).contentWindow.document.getElementById('t').value, LAKLOK_WINDOW.id);
  assert.equal(report.typedInFrame, 'hej');
  await new Promise((r) => setTimeout(r, 600));
  await page.screenshot({ path: join(out, 'laklok-window-in.png') });
  // 3. The board close up.
  await page.keyboard.press('Escape');
  report.left = await page.waitForFunction(() => !raxDebug().dock, { timeout: 5000 }).then(() => 'escape', async () => {
    report.dockAfterEscape = await page.evaluate(() => ({ dock: raxDebug().dock && { id: raxDebug().dock.id, t: raxDebug().dock.t, way: raxDebug().dock.way }, active: document.activeElement?.tagName, raxWindow: document.activeElement?.dataset?.raxWindow || null, focus: document.hasFocus() }));
    await page.evaluate(() => window.focus());
    await page.keyboard.press('Escape');
    return page.waitForFunction(() => !raxDebug().dock, { timeout: 5000 }).then(() => 'second escape', () => 'still in');
  });
  Object.assign(body(), { x: LAKLOK_BOARD.x, z: LAKLOK_BOARD.z - 2.6, y: 1.7, yaw: 0, pitch: 0 }); body().life++;
  await page.waitForFunction(([x, z]) => { const p = raxDebug().player; return Math.hypot(p.x - x, p.z - z) < 0.5; }, {}, [LAKLOK_BOARD.x, LAKLOK_BOARD.z - 2.6]);
  await page.evaluate(() => raxLook({ yaw: 0, pitch: 3 }));
  await new Promise((r) => setTimeout(r, 1200));
  report.boardFocus = await page.evaluate(() => raxDebug().focus);
  await page.screenshot({ path: join(out, 'laklok-board.png') });
  // 4. By its other word, on a page that cannot read AC (as rax.ac): the window is a card, the board still reads.
  const away = await open('/~laer-klokken?debug', false);
  report.awayAddress = await away.evaluate(() => location.pathname);
  assert.equal(report.awayAddress, '/~4,0,0', 'the address is the cube\'s numbers');
  report.away = await away.evaluate(() => ({ room: raxDebug().room, panels: raxDebug().panels }));
  assert.equal(report.away.room, LAKLOK);
  await away.waitForFunction(() => ['heard', 'quiet', 'unreached'].includes(raxLaklok.status()));
  await away.evaluate(() => raxLook({ yaw: 0, pitch: 4 }));
  await new Promise((r) => setTimeout(r, 2500));
  report.awayFrames = await away.evaluate(() => document.querySelectorAll('iframe[data-rax-window]').length);
  assert.equal(report.awayFrames, 0, 'no AC page is framed where it cannot be read');
  await away.screenshot({ path: join(out, 'laklok-away.png') });
  // 4b. By its numbers, and seen from the air by a drone (a second server that seats no guests): the whole tower top.
  const app2 = createRaxServer({ guests: false, stateDir: await mkdtemp(join(tmpdir(), 'rax-laklok-air-')), listHandles: async () => [] });
  await app2.ready; app2.server.listen(0, '127.0.0.1'); await once(app2.server, 'listening');
  {
    const context = await browser.createBrowserContext(), air = await context.newPage();
    await air.setViewport({ width: 1280, height: 800 });
    air.setDefaultTimeout(30000);
    air.on('pageerror', (e) => errors.push(e.message));
    await air.goto(`http://127.0.0.1:${app2.server.address().port}/~4,0,0?debug`);
    await air.waitForFunction(() => window.raxDebug?.().room && window.raxLaklok);
    report.air = await air.evaluate(() => ({ room: raxDebug().room, seat: raxDebug().seat, panels: raxDebug().panels }));
    assert.equal(report.air.room, LAKLOK_KEY);
    assert.equal(report.air.panels.filter((p) => p.startsWith('laklok-clock')).length, 5);
    for (const [name, at] of [['laklok-air-south', { x: 6, y: 13, z: -34, yaw: 8, pitch: 4 }], ['laklok-air-corner', { x: -24, y: 20, z: -24, yaw: -45, pitch: 12 }], ['laklok-belfry', { x: 0, y: 2.2, z: -6.2, yaw: 0, pitch: -14 }], ['laklok-air-far', { x: 30, y: -6, z: -60, yaw: 26, pitch: -16 }]]) {
      await air.evaluate((at) => raxLook(at), at);
      await new Promise((r) => setTimeout(r, 1800));
      await air.screenshot({ path: join(out, `${name}.png`) });
    }
    await app2.close().catch(() => {});
  }
  // 5. Home has neither.
  const home = await open('/?debug', true);
  report.home = await home.evaluate(() => ({ room: raxDebug().room, panels: raxDebug().panels }));
  assert.ok(!report.home.panels.includes(LAKLOK_BOARD.id) && !report.home.panels.includes(LAKLOK_WINDOW.id));
  await new Promise((r) => setTimeout(r, 1500));
  report.asked = asked;
  assert.ok(asked.length >= 2 && asked.every((a) => a.method === 'GET' && !a.cookie && !a.auth), 'only credential-less reads');
  assert.ok(asked.length <= 3, 'home asks nothing');
  report.errors = errors;
  assert.deepEqual(errors, []);
  console.log(JSON.stringify(report, null, 1));
  console.log('OK');
} catch (e) {
  console.log(JSON.stringify({ ...report, errors, asked }, null, 1));
  console.error('FAILED', e);
  process.exitCode = 1;
} finally {
  await browser.close();
  await app.close().catch(() => {});
  process.exit(process.exitCode || 0);
}
