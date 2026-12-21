// Two people signed in on one television are still themselves after the browser is closed and opened, whichever pad is pressed first.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { createServer, connect } from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: false, oneRoom: true, listHandles: async () => [] });
const profile = await mkdtemp(join(tmpdir(), 'rax-seats-'));
let context, next;
try {
  await app.ready;
  app.server.listen(20000 + 2 * Math.floor(Math.random() * 10000), '127.0.0.1');
  await once(app.server, 'listening');
  const { port } = app.server.address();
  next = createServer((from) => { // (the second view's own address: the same server on the next port)
    const to = connect(port, '127.0.0.1').on('error', () => from.destroy());
    from.on('error', () => to.destroy()).on('close', () => to.destroy()); from.pipe(to).pipe(from);
  });
  next.listen(port + 1, '127.0.0.1');
  const people = [];
  for (const handle of ['tv_one', 'tv_two']) {
    const { owner, token } = await app.store.identity();
    people.push({ handle, token, grant: await app.store.rememberTV(owner, { sub: 'test-' + handle, handle }) });
  }
  const PADS = ['8BitDo Ultimate 2 Wireless Controller', 'Xbox Wireless Controller'];
  const open = async (first, seed) => {
    context = await chromium.launchPersistentContext(profile, { channel: process.env.RAX_CHROME_CHANNEL, viewport: { width: 960, height: 540 } });
    await context.addInitScript(({ first, names, seed, port }) => {
      const nativeURL = Object.getOwnPropertyDescriptor(WebSocket.prototype, 'url').get;
      Object.defineProperty(WebSocket.prototype, 'url', { get() { const url = new URL(nativeURL.call(this)); return url.host === location.host ? 'wss://rax.ac' + url.pathname : url.href; } });
      const pad = (index) => ({ connected: true, id: names[index], index, mapping: 'standard', axes: [0, 0, 0, 0], buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })) });
      window.pads = [null, null]; window.pads[first] = pad(first);
      window.press = (i) => { window.pads[i] = pad(i); };
      Object.defineProperty(navigator, 'getGamepads', { value: () => window.pads });
      // (Both sign-ins start on the first view's address: the second's has to be handed over whole.)
      if (seed && Number(location.port) === port) seed.forEach((p, i) => { const at = i ? 'rax:player2:' : ''; localStorage.setItem(at + 'rax-owner', p.token); localStorage.setItem(at + 'rax:tv-grant', p.grant); });
    }, { first, names: PADS, seed, port });
    const page = context.pages()[0] || await context.newPage();
    await page.goto(`http://127.0.0.1:${port}/?console=ff1&views=apart`);
    return page;
  };
  const is = (view, handle) => view.waitForFunction((h) => window.rax?.state().you.handle === h, handle, { timeout: 15000 });
  const second = async (page) => (await (await page.waitForSelector('iframe[data-rax-apart]', { state: 'attached' })).contentFrame());

  let page = await open(0, people);
  await is(page, 'tv_one');
  await page.evaluate(() => window.press(1));
  await is(await second(page), 'tv_two');
  // What the first view keeps for the second seat is heard from that seat, not only seeded.
  await page.evaluate(() => { localStorage.removeItem('rax:player2:rax-owner'); localStorage.removeItem('rax:player2:rax:tv-grant'); });
  await page.reload();
  await page.evaluate(() => window.press(1));
  await is(await second(page), 'tv_two');
  await page.waitForFunction((g) => localStorage.getItem('rax:player2:rax:tv-grant') === g, people[1].grant);
  await page.waitForFunction(() => JSON.parse(localStorage.getItem('rax:seat-pads') || '[]')[1]?.startsWith('Xbox'));
  await context.close();

  // Opened again, and the Xbox pad is pressed first: it is still the second player's.
  page = await open(1);
  await is(await second(page), 'tv_two');
  await page.evaluate(() => window.press(0));
  await is(page, 'tv_one');
  await is(await second(page), 'tv_two');
  console.log('FF1 seats kept their sign-ins and pads over a restart.');
} finally {
  await context?.close().catch(() => {});
  next?.close();
  await app.close();
  await rm(profile, { recursive: true, force: true });
}
