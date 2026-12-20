// node rax/test/bowl-stream-browser.mjs
// Keep Playwright routing off so Chromium uses its real HTTP cache.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { HOME_ROOM, PROTOCOL } from '../world.mjs';
import { pageOf } from '../bowl-stream.mjs';
import { PAINT_TILE, keyOf } from '../bowl-paint.mjs';

const app = createRaxServer({prefix:'/rax', guests:true, listHandles:async () => []});
const pages = [], held = [], errors = [], replies = [], patches = [], requests = [];
let browser, watcher, hold = true, previews = 0, webp = 0, corrupt = false, decoder;
try {
  await app.ready;
  // The server measures request time in a wrapper around app.handle.
  // Intercept that listener so each download has only one response.
  const [serve]=app.server.listeners('request');
  app.server.removeListener('request',serve);
  app.server.on('request', (req, res) => {
    const page = /\/bowl-paint\/.*\/page\/(\d+)\//.exec(req.url);
    if (req.url.includes('/preview/')) previews++;
    if (req.url.endsWith('.webp')) {
      webp++;
      if (corrupt) return res.writeHead(200, {'Content-Type':'image/webp'}).end('short');
    }
    if (page) {
      pages.push(Number(page[1]));
      if (req.url.includes('/since/')) patches.push(req.url.split('/since/')[1]);
      if (hold) {
        held.push(() => serve(req, res));
        return;
      }
    }
    void serve(req, res);
  });
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port + '/rax/';
  watcher = new WebSocket('ws://' + host + 'play?room=' + HOME_ROOM + '&protocol=' + PROTOCOL + '&watch=1');
  await once(watcher, 'message');
  const match = app.rooms.get(HOME_ROOM).match, paint = match.bowlPaint;
  match.now = () => Date.UTC(2026, 11, 13, 0, 0, 45);
  // A strip of regions through the centre and a mark on the walkway.
  for (let y = 12 * PAINT_TILE; y < 18 * PAINT_TILE; y++)
    for (let x = 0; x < 32 * PAINT_TILE; x++)
      paint.pixel(x, y, (x * 331 + y * 731) & 0xffffff, 200);
  paint.pixel(-8, 512, 0xff7720, 255);
  paint.finish();
  const groups = new Set([...paint.tiles.keys()].map(pageOf));

  browser = await chromium.launch({args:['--disable-webgl']});
  const page = await browser.newPage({viewport:{width:640, height:400}});
  await page.addInitScript(() => Object.defineProperty(navigator, 'gpu', {value:undefined}));
  // Count calls into the HTTP cache as well as trips to the server.
  page.on('request', request => {
    if (!request.url().includes('/bowl-paint/')) return;
    requests.push(request.url());
    if (request.url().endsWith('.webp')) decoder = request.resourceType();
  });
  page.on('pageerror', error => errors.push(error.message));
  page.on('websocket', socket => socket.on('framesent', ({payload}) => {
    if (typeof payload !== 'string' || !payload.includes('"bowl-')) return;
    const msg = JSON.parse(payload);
    if (msg.type === 'bowl-restored' || msg.type === 'bowl-resume') replies.push(msg);
  }));
  async function restored() {
    const deadline = Date.now() + 20000;
    while (!replies.length && Date.now() < deadline) await delay(25);
    const message = replies.shift();
    assert.equal(message?.type, 'bowl-restored', JSON.stringify({pages, errors, message}));
    assert.equal(message.revision, paint.revision);
    assert.deepEqual(errors, []);
  }

  await page.goto('http://' + host + '?film&grain=0', {waitUntil:'domcontentloaded'});
  await page.waitForFunction(n => document.querySelector('#game')?.raxStats?.pigment === n, paint.tiles.size);
  assert.deepEqual([previews, webp, decoder], [1, 1, 'image'], 'the browser loads one native WebP image');
  assert.equal(replies.length, 0, 'the full surface appears before any of the detail requests can finish');
  hold = false;
  for (const answer of held) void answer();
  await restored();
  assert.deepEqual(new Set(pages), groups);
  assert.equal(pages.length, groups.size);

  requests.length = pages.length = previews = 0;
  await page.reload({waitUntil:'domcontentloaded'});
  await restored();
  assert.deepEqual(requests, [], 'a warm join skips both the preview and the individual HTTP cache reads');
  assert.deepEqual([previews, ...pages], [0]);

  paint.pixel(512, 512, 0xaabbcc, 235);
  paint.finish();
  await page.reload({waitUntil:'domcontentloaded'});
  await restored();
  assert.deepEqual([previews, ...pages], [0, pageOf(keyOf(512,512))]);
  assert.equal(requests.length, 1);
  assert.match(requests[0], /\/since\/1\/2$/);
  assert.deepEqual(patches,['1/2'],'the original region stayed in the cache');
  requests.length = pages.length = previews = webp = 0;
  await page.reload({waitUntil:'domcontentloaded'});
  await restored();
  assert.deepEqual(requests, [], 'the cumulative patch became part of the saved region');

  // Denied storage falls back to ordinary immutable HTTP entries.
  await page.addInitScript(() => Object.defineProperty(window, 'indexedDB', {
    get() { throw new DOMException('Storage disabled', 'SecurityError'); },
  }));
  corrupt = hold = true;
  held.length = 0;
  paint.pixel(512, 512, 0xff55ee, 235);
  paint.finish();
  await page.reload({waitUntil:'domcontentloaded'});
  await page.waitForFunction(n => document.querySelector('#game')?.raxStats?.pigment === n, paint.tiles.size);
  assert.deepEqual([previews, webp], [2, 1], 'a broken WebP falls back to the raw preview');
  hold = false;
  for (const answer of held) void answer();
  await restored();
  assert.deepEqual(pages, [pageOf(keyOf(512,512))]);
  assert.deepEqual(patches,['1/2','1/3'],'the updated patch still has a single base');
  assert.ok(requests.length >= groups.size + 2, 'a cache miss still uses the ordinary HTTP loader');
  console.log('WebP preview, exact regions, warm restore, patch, denied storage and raw fallback passed in Chromium.');
} finally {
  watcher?.terminate();
  await browser?.close();
  await app.close();
}
