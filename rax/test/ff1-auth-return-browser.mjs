// Run with node. Both the callback and the SDK fixture stay inside Chromium.
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { chromium } from 'playwright';

const origin = 'https://rax.ac';
const root = new URL('../', import.meta.url);
const browser = await chromium.launch({ channel: 'chrome' });
try {
  const page = await browser.newPage();
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.route('**/*', async route => {
    const url = new URL(route.request().url());
    if (url.origin === 'https://aesthetic.computer' && url.pathname === '/prompt:noglaze')
      return route.fulfill({contentType:'text/html', body:'<title>Prompt</title>'});
    assert.equal(url.origin, origin);
    const path = url.pathname;
    if (path === '/seed') return route.fulfill({contentType:'text/html', body:'<title>Entry fixture</title>'});
    if (path === '/client.mjs') return route.fulfill({contentType:'text/javascript', body:`
      import { ff1Player, ff1Artwork } from './pair-desk.mjs';
      import './account.mjs';
      window.result = { ff1Player, ff1Artwork, entry: window.initialEntry, callback: window.checked };
    `});
    if (path === '/auth0.js') return route.fulfill({contentType:'text/javascript', body:`
      window.auth0 = { Auth0Client: class {
        loginWithRedirect() { window.loginRequested = true; }
        handleRedirectCallback() {
          const q = new URLSearchParams(location.search);
          window.checked = [q.get('code'), q.get('state')];
          return {};
        }
      }};
    `});
    const html = path === '/' || path === '/~origin' || path === '/~nopaint';
    const file = html ? 'index.html'
      : path.startsWith('/ac/lib/') ? '../system/public/aesthetic.computer' + path.slice(3)
      : ['/gamepad.mjs', '/pmove.mjs'].includes(path) ? '../system/public/aesthetic.computer/lib' + path
      : path.startsWith('/system/public/') || path.startsWith('/xbox/live/') ? '..' + path
      : path.slice(1);
    if (!html && !file.endsWith('.mjs')) return route.abort();
    let source = await readFile(new URL(file, root), 'utf8');
    if (path === '/pair-desk.mjs') source += '\nwindow.initialEntry = location.pathname + location.search + location.hash;';
    return route.fulfill({contentType:html ? 'text/html' : 'text/javascript', body:source});
  });
  for (const [callback, saved] of [
    ['error=login_required&state=anonymous', '/?console=ff1&gl#spot'],
    ['code=fixture&state=signed', '/~origin?console=ff1&gl#spot'],
  ]) {
    await page.goto(origin + '/seed');
    await page.evaluate(back => sessionStorage.setItem('rax-asked-hi-back', back), saved);
    await page.goto(origin + '/?' + callback, {waitUntil:'commit'});
    await page.waitForFunction(() => window.result);
    const result = await page.evaluate(() => window.result);
    assert.equal(result.ff1Player, true);
    assert.equal(result.ff1Artwork, true);
    const entry = new URL(result.entry, origin);
    assert.equal(entry.searchParams.get('console'), 'ff1');
    assert(entry.searchParams.has('gl'));
    assert.equal(entry.hash, '#spot');
    assert.equal(page.url(), origin + saved);
    assert.equal(await page.evaluate(() => sessionStorage.getItem('rax-asked-hi-back')), null);
    assert.deepEqual(result.callback, callback.startsWith('code') ? ['fixture','signed'] : undefined);
  }
  // A spectator who signs in with the QR badge should return to the painting.
  await page.goto(origin + '/~nopaint');
  await page.evaluate(async () => (await import('/account.mjs')).askAccount('account', 'login'));
  assert.equal(await page.evaluate(() => window.loginRequested), true);
  assert.equal(await page.evaluate(() => sessionStorage.getItem('rax-asked-hi-back')), '/~nopaint');
  await page.goto(origin + '/?code=fixture&state=paint', {waitUntil:'commit'});
  await page.waitForFunction(() => window.result);
  assert.equal(page.url(), origin + '/~nopaint');
  assert.deepEqual(await page.evaluate(() => window.checked), ['fixture','paint']);
  const chrome = await page.context().newCDPSession(page);
  const ua = await page.evaluate(() => navigator.userAgent);
  for (const [agent, path, expected, warm] of [
    [ua, '/', false, true],
    [ua + ' RaxFF1/1', '/', true, false],
    [ua + ' RaxFF1/1', '/~origin', true, false],
    [ua + ' RaxFF1/1', '/?console=0', false, true],
    [ua, '/?film', false, false],
    [ua, '/?console=1', false, false],
  ]) {
    await chrome.send('Network.setUserAgentOverride', {userAgent:agent});
    await page.goto(origin + path);
    await page.waitForFunction(() => window.result);
    assert.equal(await page.evaluate(() => window.result.ff1Player), expected, path);
    const prompt = page.locator('iframe[name=rax-prompt]');
    if (warm) await prompt.waitFor({state:'attached'});
    assert.equal(await prompt.count(), Number(warm), path);
    assert.equal(await page.evaluate(() => window.result.ff1Artwork), false, path);
  }
  await page.addInitScript(() => { window.raxSteam = true; });
  await page.goto(origin + '/');
  await page.waitForFunction(() => window.result);
  assert.equal(await page.locator('iframe[name=rax-prompt]').count(), 0, 'Steam owns its menu');
  assert.deepEqual(errors, []);
  console.log('FF1 layout and entry flags survive anonymous and successful auth callbacks.');
} finally { await browser.close(); }
