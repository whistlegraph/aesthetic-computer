// The FF1 artwork player embeds Rax across origins and can restrict gamepad input.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createServer } from 'node:http';
import { mkdtemp, rm } from 'node:fs/promises';
import { existsSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { raxMarkTiny } from '../rax-mark.mjs';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-ff1-test-'));
// A spectator-only room keeps the desktop QR available without a controller.
const app = createRaxServer({ stateDir: dir, guests:false, guestPlay:false });
await app.ready;
const player = createServer((_req, res) => {
  res.setHeader('Content-Type', 'text/html');
  res.setHeader('Permissions-Policy', 'gamepad=()');
  res.end(`<iframe width="960" height="540" sandbox="allow-scripts allow-same-origin" src="http://127.0.0.1:${app.server.address().port}/"></iframe>`);
});
let browser;
try {
  for (const server of [app.server, player]) {
    server.listen(0, '127.0.0.1');
    await once(server, 'listening');
  }
  browser = await chromium.launch({
    ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}),
    args: [`--host-resolver-rules=MAP 127.0.0.1:8080 127.0.0.1:${player.address().port}`],
  });
  const page = await browser.newPage();
  const errors = [], micRequests = [];
  page.on('request', request => { if (new URL(request.url()).pathname === '/mic/events') micRequests.push(true); });
  page.on('pageerror', error => errors.push(error.message));
  await page.addInitScript(() => {
    localStorage.setItem('ac:fps-hud', '1');
    localStorage.setItem('rax:ff1-mixer', '1');
    window.EventSource = class extends EventTarget {
      constructor(url) {
        super();
        if (new URL(url, location.href).pathname === '/mic/events') window.testMicCaption = () => {
          this.dispatchEvent(new MessageEvent('caption', {data: JSON.stringify({text: 'checking the microphone'})}));
        };
      }
    };
  });
  await page.goto('http://127.0.0.1:8080/');
  const artwork = page.frames().find(frame => frame.parentFrame());
  const blocked = await artwork.evaluate(() => {
    try { navigator.getGamepads(); } catch (error) { return error.name; }
  });
  assert.equal(blocked, 'SecurityError');
  await artwork.waitForFunction(() => window.rax?.state().connected && document.querySelector('#game')?.raxStats?.backend).catch(error => { throw new Error([error.message,...errors].join(' | ')); });
  await artwork.waitForFunction(() => document.querySelector('#game').raxStats?.hudRegions?.some(r => r.id === 'pair'));
  assert.match(await artwork.locator('#rax-tv-status-description').textContent(), /Gamepad input unavailable/);
  assert.equal(await artwork.locator('[data-rax-status]').count(), 0);
  assert.equal(await artwork.locator('#rax-tv-status-description').evaluate(el => getComputedStyle(el).clipPath), 'inset(50%)');
  // Before pairing an account, neither the local recorder nor native captions may turn on a meter.
  assert.deepEqual(micRequests, []);
  assert.equal(await artwork.evaluate(() => typeof window.testMicCaption), 'undefined');
  await artwork.evaluate(() => dispatchEvent(new CustomEvent('ac:caption',{detail:{text:'blocked'}})));
  assert.equal(await artwork.evaluate(() => document.querySelector('#game')?.raxStats?.hudRegions?.some(r=>r.id==='profile-mic')), false);
  const title = await artwork.evaluate(()=>{
    const {grid, hudRegions, tvMode} = document.querySelector('#game').raxStats;
    return {grid, tvMode, code:hudRegions.find(r=>r.id==='pair')};
  });
  assert.equal(title.tvMode,true);
  assert.equal(title.code.parent,'guest-title');
  assert.ok(Math.abs(title.code.x+title.code.w/2-title.grid.width/2)<=1);
  await artwork.locator('#game').press('Backspace');
  await artwork.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve))));
  const layout = await artwork.evaluate(() => {
    const {grid, hudRegions} = document.querySelector('#game').raxStats;
    const pair = hudRegions.find(r => r.id === 'pair');
    return { grid, pair, strip: hudRegions.find(r => r.id === 'ff1-status') };
  });
  // Four edge pixels plus the fullscreen curve on the shorter axis (hudLayout).
  const safeRight = 4 + Math.max(4, Math.ceil(Math.min(layout.grid.width,layout.grid.height)*.025));
  await artwork.waitForFunction(()=>getComputedStyle(document.documentElement,'::after').opacity==='0' ||
    !document.documentElement.classList.contains('rax-boot'));
  assert.equal(layout.pair.parent, 'guest-title');
  assert.ok(Math.abs(layout.pair.x+layout.pair.w/2-layout.grid.width/2)<=1);
  assert.ok(layout.pair.y >= layout.strip.y + layout.strip.h);
  assert.ok(Math.abs(layout.grid.width - layout.strip.x - layout.strip.w - safeRight) <= 3, JSON.stringify(layout));
  const game = await artwork.locator('#game').boundingBox();
  if (process.env.RAX_FF1_HUD_CAPTURE) await page.screenshot({path: process.env.RAX_FF1_HUD_CAPTURE, clip: game});
  const scale = game.width / layout.grid.width;
  // Sample the actual display framebuffer. White lettering casts solid Rax ink exactly one grid pixel diagonally.
  const strip = PNG.sync.read(await page.screenshot({clip: {
    x: game.x + layout.strip.x * scale, y: game.y + layout.strip.y * scale,
    width: layout.strip.w * scale, height: layout.strip.h * scale,
  }}));
  const matches = (x, y, shade) => {
    const offset = 4 * (Math.floor(y) * strip.width + Math.floor(x));
    return [0, 1, 2].every(k => Math.abs(strip.data[offset + k] - shade) <= 2);
  };
  let shadows = 0;
  for (let y = scale / 2; y < strip.height - scale; y += scale)
    for (let x = scale / 2; x < strip.width - scale; x += scale)
      if (matches(x, y, 255) && matches(x + scale, y + scale, 24)) shadows++;
  assert(shadows >= 14, 'the rendered status glyphs have one-pixel shadows: ' + shadows);
  const people = new URL('/people', artwork.url()).href;
  const ff1 = async () => (await (await fetch(people)).json()).ff1Sessions;
  await artwork.waitForFunction(() => window.rax?.state().you?.name && localStorage.getItem('rax-owner'));
  const [first] = await ff1();
  assert.match(first.drone, /^(?:[bcdfghjklmnprstvwxyz][aeiou]){2,}$/);
  assert.equal(first.handle, null);
  await page.reload();
  const reopened = page.frames().find(frame => frame.parentFrame());
  await reopened.waitForFunction(name => window.rax?.state().you?.name === name, first.drone);
  assert.deepEqual(await ff1(), [first]);
  const tv = await browser.newPage();
  tv.on('pageerror', error => errors.push(error.message));
  const mixerRequests = [];
  tv.on('request', req => { if (new URL(req.url()).port === '18789') mixerRequests.push(req.url()); });
  await tv.addInitScript(() => {
    localStorage.setItem('ac:fps-hud', '1');
    window.testPads = [];
    Object.defineProperty(navigator, 'getGamepads', {value: () => window.testPads});
  });
  await tv.goto('http://127.0.0.1:' + app.server.address().port + '/?console=ff1');
  const statusIncludes = text => document.querySelector('#rax-tv-status-description')?.textContent.includes(text);
  await tv.waitForFunction(statusIncludes, 'add a pad to splitscreen');
  const started = await tv.evaluate(()=>performance.timeOrigin);
  await tv.evaluate(() => window.testPads.push({
    id: 'Xbox Wireless Controller (STANDARD GAMEPAD Vendor: 045e Product: 0b13)', index: 0, connected: true, mapping: 'standard',
    axes: [0, 0, 0, 0], buttons: Array.from({length: 17}, () => ({pressed: false, value: 0})),
  }));
  await tv.waitForFunction(statusIncludes, 'P1 Xbox');
  await tv.waitForFunction(statusIncludes, 'add a pad to splitscreen');
  await tv.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='guest-title'));
  assert.equal(await tv.evaluate(()=>document.querySelector('#game').raxStats.hudRegions.some(r=>r.id==='guest-start')),false);
  await tv.evaluate(async()=>{
    for (const pressed of [true,false]) {
      window.testPads[0].buttons[9]={pressed,value:Number(pressed)};
      await new Promise(done=>requestAnimationFrame(()=>requestAnimationFrame(done)));
    }
  });
  assert.equal(await tv.evaluate(()=>window.rax.state().you.seated),false);
  await tv.evaluate(() => window.testPads.length = 0);
  await tv.waitForFunction(() => !document.querySelector('#rax-tv-status-description')?.textContent.includes('P1 Xbox'));
  await tv.waitForFunction(statusIncludes, 'add a pad to splitscreen');
  assert.equal(await tv.evaluate(()=>performance.timeOrigin),started,'the page stays mounted through a controller change');
  assert.deepEqual(mixerRequests, []);
  // The same browser outside the kiosk keeps the small code until a pad appears.
  await tv.goto('http://127.0.0.1:'+app.server.address().port+'/');
  await tv.waitForFunction(()=>document.querySelector('#game')?.raxStats?.tvMode===false);
  await tv.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='pair') &&
    !document.documentElement.classList.contains('rax-boot')).catch(error => { throw new Error([error.message,...new Set(errors)].join(' | ')); });
  const {grid,pair} = await tv.evaluate(()=>{
    const {grid,hudRegions} = document.querySelector('#game').raxStats;
    return {grid,pair:hudRegions.find(r=>r.id==='pair')};
  });
  assert.ok(pair.y < grid.height / 4 && pair.x > grid.width / 2);
  const desktop = await tv.locator('#game').boundingBox();
  const pixel = desktop.width / grid.width;
  const badge = PNG.sync.read(await tv.screenshot({clip: {
    x: desktop.x + pair.x * pixel, y: desktop.y + pair.y * pixel,
    width: pair.w * pixel, height: pair.h * pixel,
  }}));
  // The address changes all three inks together at sunrise and sunset.
  const night = inkBounds(badge, [255, 131, 198]);
  const slash = night ?? inkBounds(badge, [212, 38, 127]);
  const digits = inkBounds(badge, night ? [128, 244, 207] : [12, 143, 108]);
  const lastDigits = inkBounds(badge, night ? [169, 223, 255] : [44, 111, 214]);
  assert(slash && digits && lastDigits, 'the address palette is visible under the QR');
  assert(lastDigits.left > digits.right, 'the second pair has its own space and color');
  const mark = raxMarkTiny({suffix:'.ac'});
  assert(Math.abs((lastDigits.right + 1 - slash.left)/pixel - mark.w) <= 1, 'the address spans the rax.ac mark');
  assert(digits.left - slash.right >= 2 * pixel, 'the slash stands apart from the digits');
  assert(digits.top > badge.width && digits.bottom < badge.height, 'the full address sits under the QR');
  await tv.evaluate(()=>window.testPads.push({
    id:'Xbox Wireless Controller',index:0,connected:true,mapping:'standard',
    axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0})),
  }));
  await tv.waitForFunction(()=>document.querySelector('#game').raxStats.tvMode);
  await tv.evaluate(()=>window.testPads.length=0);
  await tv.waitForFunction(()=>!document.querySelector('#game').raxStats.tvMode);
  assert.deepEqual(errors, []);
  console.log('Cross-origin Rax connects and draws with gamepads blocked.');
} finally {
  await browser?.close();
  player.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}

function inkBounds(image, color) {
  const bounds = { left: image.width, right: -1, top: image.height, bottom: -1 };
  for (let y = image.width; y < image.height; y++) for (let x = 0; x < image.width; x++) {
    const offset = 4 * (y * image.width + x);
    if (!color.every((channel, i) => Math.abs(image.data[offset + i] - channel) <= 3)) continue;
    bounds.left = Math.min(bounds.left, x);
    bounds.right = Math.max(bounds.right, x);
    bounds.top = Math.min(bounds.top, y);
    bounds.bottom = Math.max(bounds.bottom, y);
  }
  return bounds.right >= 0 ? bounds : null;
}
