// Leave a paired FF1 page open through Wi-Fi loss. All sockets stay on
// loopback. Simulate a route that silently stops delivering game messages.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests:false, oneRoom:true, listHandles:async () => [] });
let browser, stalledUpgrade;
try {
  await app.ready;
  let network = true, ac = true, upgrades = 0, stallNext = false;
  const handlers = app.server.listeners('upgrade');
  app.server.removeAllListeners('upgrade');
  app.server.on('upgrade', (req, socket, head) => {
    if (!network) return socket.destroy();
    upgrades++;
    if (stallNext) {
      stallNext = false;
      stalledUpgrade = socket;
      socket.on('error', () => {});
      return;
    }
    for (const upgrade of handlers) upgrade.call(app.server, req, socket, head);
  });
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const address = 'http://127.0.0.1:' + app.server.address().port;
  const { owner, token } = await app.store.identity();
  const grant = await app.store.rememberTV(owner, { sub:'test-wifi', handle:'tv_test' });
  browser = await chromium.launch({ args:['--disable-3d-apis','--mute-audio'] });
  const page = await browser.newPage({ viewport:{width:960,height:540} });
  const errors = [];
  let loads = 0, probes = 0;
  page.on('pageerror', error => errors.push(error.message));
  page.on('request', req => { if (req.isNavigationRequest() && req.frame() === page.mainFrame()) loads++; });
  await page.route(/^https:\/\//, route => {
    const url = new URL(route.request().url());
    if (!network) return route.abort();
    if (url.href === 'https://aesthetic.computer/api/health') {
      probes++;
      return ac ? route.fulfill({ json:{ service:'lith' }, headers:{'access-control-allow-origin':'*'} }) : route.abort();
    }
    if (url.hostname === 'assets.aesthetic.computer' && route.request().method() === 'HEAD')
      return route.fulfill({ status:200, headers:{'access-control-allow-origin':'*'} });
    return route.abort();
  });
  await page.route(address+'/health', route => network ? route.continue() : route.abort());
  await page.addInitScript(({ token, grant }) => {
    localStorage.setItem('rax-owner', token);
    localStorage.setItem('rax:tv-grant', grant);
    const Native = WebSocket;
    window.WebSocket = class extends Native {
      constructor(...args) {
        super(...args);
        if (new URL(super.url).pathname !== '/play') return;
        window.roomSocket = this;
        this.silent = window.silenceNext;
        window.silenceNext = false;
        this.addEventListener('message', e => { if (this.silent) e.stopImmediatePropagation(); });
        this.addEventListener('close', e => { if (this.silent) e.stopImmediatePropagation(); });
      }
      // Exercise the same secure TV identity path as ff1-refresh-browser.
      get url() {
        const url = new URL(super.url);
        return url.host === location.host ? 'wss://rax.ac'+url.pathname : url.href;
      }
    };
  }, { token, grant });
  const shot = async name => {
    if (process.env.RAX_RECONNECT_CAPTURE)
      await page.screenshot({ path:process.env.RAX_RECONNECT_CAPTURE + '-' + name + '.png' });
  };
  const seated = () => page.waitForFunction(() => {
    const state = window.rax?.state();
    return state?.connected && state.you.seated && state.you.handle === 'tv_test'
      && document.querySelector('#game').raxStats?.connection?.samples > 0;
  });
  const status = text => page.waitForFunction(text => {
    const state = window.rax?.state();
    return state && !state.connected && state.notice?.includes(text);
  }, text);
  await page.goto(address+'/?console=ff1');
  await seated();
  assert.equal(upgrades, 1);
  const initialProbes = probes; // Slow machines can exceed the cold-start grace.
  await delay(1000);
  assert.equal(probes, initialProbes, 'healthy play has no connectivity checks');

  // No close event, browser still online, and the server is reachable.
  await page.evaluate(() => { roomSocket.silent = true; });
  await status('Internet online. AC online.');
  await shot('silent');
  await seated();
  assert.equal(upgrades, 2);
  console.log('Replaced a silent OPEN socket without a browser network event.');

  // The TV switches networks, and the first replacement opens but never
  // delivers even its welcome. The held picture must not disable the timeout.
  network = false;
  await page.evaluate(() => { roomSocket.silent = true; });
  await page.context().setOffline(true);
  await status('Internet offline.');
  await shot('offline');
  const outageMs = Math.max(12000, Number(process.env.RAX_OUTAGE_MS) || 12000);
  console.log('Keeping the FF1 page open offline for ' + outageMs/1000 + ' seconds.');
  await delay(outageMs);
  assert.equal(await page.evaluate(() => rax.state().connected), false);
  assert.equal(upgrades, 2);
  await page.evaluate(() => { window.silenceNext = true; });
  network = true;
  ac = false;
  await page.context().setOffline(false);
  await status('Internet online. AC no reply.');
  await page.waitForFunction(() => {
    const strip = document.querySelector('#rax-tv-status-description');
    return strip && !/\boffline\b/i.test(strip.textContent);
  });
  await shot('ac-unreachable');
  await seated();
  assert.equal(upgrades, 4, 'a first-snapshot timeout led to another connection');
  assert.equal(loads, 1);
  await shot('back');
  console.log('Recovered the same paired player through a long outage and a silent new socket.');

  // A deliberate server refusal must stay closed even after an online event.
  const room = [...app.rooms.values()].find(r => r.clients.size);
  assert.equal(room.clients.size, 1);
  for (const ws of room.clients.keys()) ws.close(4005, 'retired');
  await page.waitForFunction(() => document.title === 'rax · closed');
  await page.evaluate(() => window.dispatchEvent(new Event('online')));
  await delay(1600);
  assert.equal(upgrades, 4);
  assert.deepEqual(errors, []);
  console.log('No duplicate sockets, navigation, page errors or automatic return after removal.');

  // A deliberate fresh visit gets no WebSocket handshake at all. The
  // no-signal screen must report both links and clear on a real picture.
  stallNext = ac = true;
  await page.goto(address+'/?console=ff1');
  await status('Internet online. AC online.');
  await page.waitForFunction(() => document.querySelector('#game').dataset.signal === 'none'
    && window.roomSocket.readyState === WebSocket.CONNECTING
    && document.querySelector('#rax-words').textContent.includes('Internet online. AC online.'));
  await shot('cold');
  await seated();
  await page.waitForFunction(() => document.querySelector('#game').dataset.signal === 'found');
  assert.equal(upgrades, 6);
  assert.equal(loads, 2);
  assert.deepEqual(errors, []);
  console.log('Recovered from a stalled first handshake and cleared the no-signal screen.');
} finally {
  stalledUpgrade?.destroy();
  await browser?.close();
  await app.close();
}
