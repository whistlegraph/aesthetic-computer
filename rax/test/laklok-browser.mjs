// 🔔 Laklok in a real page (laklok.mjs, partition-chat.mjs): the partition opens by its word and its numbers, bodies arrive on the clock tower's top, no screen stands there, AC's room is heard in rax's chat buffer, and a line said there is said on with the body's place in the lattice.
// (AC's chat server is a stand-in here: the page's socket to it is replaced, so nothing is ever said in the real room.)
// Not on a desk Mac: on poorslice or panda, with Chrome and puppeteer. node rax/test/laklok-browser.mjs [dir for the pictures]
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import puppeteer from 'puppeteer';
import { createRaxServer } from '../server.mjs';
import { LAKLOK } from '../laklok.mjs';
const out = process.argv[2] || '.';
const TOKEN = `x.${Buffer.from(JSON.stringify({ sub: 'auth0|test-jeffrey' })).toString('base64url')}.y`;
const serve = async (guests) => {
  const app = createRaxServer({ guests, stateDir: await mkdtemp(join(tmpdir(), 'rax-laklok-look-')), listHandles: async () => ['jeffrey'], verifyIdentity: async () => ({ handle: 'jeffrey', sub: 'auth0|test-jeffrey' }) });
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  return { app, base: `http://127.0.0.1:${app.server.address().port}` };
};
const browser = await puppeteer.launch({ executablePath: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome', headless: true, args: ['--enable-unsafe-webgpu'] });
const errors = [], report = {}, real = [];
const nap = (ms) => new Promise((r) => setTimeout(r, ms));
const open = async (url, token) => {
  const context = await browser.createBrowserContext(), page = await context.newPage();
  await page.setViewport({ width: 1280, height: 800 });
  page.setDefaultTimeout(30000);
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('request', (r) => { if (/chat-clock|chat-system/.test(r.url())) real.push(r.url()); });
  await page.evaluateOnNewDocument((token) => {
    if (token) window.acTOKEN = token;
    // The chat server's stand-in: a socket to AC's chat is never opened.
    const Real = window.WebSocket; window.fakeChat = [];
    window.WebSocket = function (url, ...rest) {
      if (!/chat(-[a-z]+)?\.aesthetic\.computer/.test(url)) return new Real(url, ...rest);
      const s = { url, sent: [], closed: false, send(d) { s.sent.push(JSON.parse(d)); }, close() { s.closed = true; },
        hear(type, content) { s.onmessage?.({ data: JSON.stringify({ type, content: JSON.stringify(content) }) }); } };
      window.fakeChat.push(s);
      setTimeout(() => s.onopen?.(), 50);
      return s;
    };
    Object.assign(window.WebSocket, { OPEN: Real.OPEN, CLOSED: Real.CLOSED, CONNECTING: Real.CONNECTING, CLOSING: Real.CLOSING });
  }, token);
  await page.goto(url);
  await page.waitForFunction(() => window.raxDebug?.().room && window.raxPartitionChat);
  return page;
};
try {
  const { app, base } = await serve(true);
  // 1. By its word, signed in: on the tower's top, at the cube's address, with no screen.
  const page = await open(`${base}/~laklok?debug`, TOKEN);
  await page.waitForFunction(() => raxDebug().player);
  const d = await page.evaluate(() => ({ room: raxDebug().room, panels: raxDebug().panels, player: raxDebug().player, path: location.pathname }));
  report.arrive = d;
  assert.equal(d.room, LAKLOK); assert.equal(d.path, '/~4,0,0'); assert.deepEqual(d.panels, []);
  assert.ok(Math.abs(d.player.y - 1.7) < 0.1 && d.player.z < 0, 'stood on the top');
  // 2. The partition's chat: heard in rax's buffer.
  await page.waitForFunction(() => raxPartitionChat.open && fakeChat.length === 1);
  report.chatURL = await page.evaluate(() => fakeChat[0].url);
  assert.equal(report.chatURL, 'wss://chat-clock.aesthetic.computer');
  await page.evaluate(() => { fakeChat[0].hear('connected', { messages: [{ from: '@alki', text: 'snarest!' }, { from: '@snakes', text: 'go fulde vi ses måske imorgen' }] }); fakeChat[0].hear('message', { from: '@snakes', text: 'hej tårn' }); fakeChat[0].hear('message', { from: '@other', text: 'from another tower rax 1,2,3' }); });
  report.heard = await page.evaluate(() => rax.state().said.map((s) => `${s.name}: ${s.text}`));
  assert.deepEqual(report.heard, ['@alki: snarest!', '@snakes: go fulde vi ses maaske imorgen', '@snakes: hej taarn']);
  // 3. …and a line said here is said there, as this page's own account, with where the body stands.
  await page.evaluate(() => rax.say('hej fra taarnet'));
  await page.waitForFunction(() => fakeChat[0].sent.length === 1);
  report.sent = await page.evaluate(() => fakeChat[0].sent[0]);
  assert.equal(report.sent.type, 'chat:message');
  assert.match(report.sent.content.text, /^hej fra taarnet rax 6[34](\.\d)?,1\.7,-\d(\.\d)?$/);
  assert.equal(report.sent.content.sub, 'auth0|test-jeffrey'); assert.equal(report.sent.content.token, TOKEN);
  report.buffer = await page.evaluate(() => rax.state().said.map((s) => `${s.name}: ${s.text}`));
  assert.equal(report.buffer.filter((l) => /hej fra taarnet/.test(l)).length, 1, 'said once in the buffer');
  await page.evaluate(() => raxLook({ yaw: 0, pitch: 6 }));
  await nap(1200);
  await page.screenshot({ path: join(out, 'laklok-top.png') });
  // 4. Home: no join.
  const home = await open(`${base}/?debug`, TOKEN);
  await nap(1500);
  report.home = await home.evaluate(() => ({ room: raxDebug().room, chats: fakeChat.length, open: raxPartitionChat.open }));
  assert.deepEqual(report.home, { room: 'origin', chats: 0, open: false });
  await app.close().catch(() => {});
  // 5. Through the air, as a drone with no sign-in (a server that seats no guests): from home the tower is seen 64 m east; flown into its cube the eye is in laklok, where it was in the lattice; flown out, home again.
  const airy = await serve(false);
  const air = await open(`${airy.base}/?debug`, null);
  await air.waitForFunction(() => raxDebug().room === 'origin' && raxDebug().seat === -1);
  const shot = async (name, at) => { await air.evaluate((at) => raxLook(at), at); await nap(1800); await air.screenshot({ path: join(out, `${name}.png`) }); };
  await shot('travel-1-from-origin', { x: -6, y: 7, z: -24, yaw: 68, pitch: 4 });
  await shot('travel-2-halfway', { x: 30, y: 10, z: -14, yaw: 66, pitch: 6 });
  assert.equal(await air.evaluate(() => raxDebug().room), 'origin', 'still home, short of the cube');
  await air.evaluate(() => raxLook({ x: 57.5, y: 2.5, z: -4, yaw: 60, pitch: -4 }));
  await air.waitForFunction((k) => raxDebug().room === k && raxPartitionChat.open, {}, LAKLOK);
  await nap(1500);
  report.flownIn = await air.evaluate(() => ({ room: raxDebug().room, path: location.pathname, at: rax.state().position, said: (fakeChat[0].hear('message', { from: '@alki', text: 'hej drone' }), rax.state().said.map((s) => s.text)), sent: fakeChat[0].sent.length }));
  assert.equal(report.flownIn.path, '/~4,0,0'); assert.deepEqual(report.flownIn.said, ['hej drone']); assert.equal(report.flownIn.sent, 0);
  await air.screenshot({ path: join(out, 'travel-3-arrived.png') });
  await shot('travel-4-looking-back', { x: -9, y: 5, z: -3, yaw: -86, pitch: -4 });
  await shot('laklok-belfry', { x: 0, y: 2.2, z: -6.5, yaw: 0, pitch: -16 });
  await air.evaluate(() => raxLook({ x: -12, y: 6, z: -6, yaw: 60, pitch: 6 }));
  await air.waitForFunction(() => raxDebug().room === 'origin');
  await nap(1500);
  report.flownOut = await air.evaluate(() => ({ room: raxDebug().room, chats: fakeChat.filter((c) => !c.closed).length, open: raxPartitionChat.open }));
  assert.deepEqual(report.flownOut, { room: 'origin', chats: 0, open: false });
  await air.screenshot({ path: join(out, 'travel-5-home-again.png') });
  await airy.app.close().catch(() => {});
  report.realChatRequests = real; report.errors = errors;
  assert.deepEqual(real, [], 'AC\'s chat server was never asked');
  assert.deepEqual(errors, []);
  console.log(JSON.stringify(report, null, 1)); console.log('OK');
} catch (e) {
  console.log(JSON.stringify({ ...report, errors, real }, null, 1)); console.error('FAILED', e); process.exitCode = 1;
} finally { await browser.close(); process.exit(process.exitCode || 0); }
