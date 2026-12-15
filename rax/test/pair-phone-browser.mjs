// Run with node. Route both origins to fixtures so the SDK can perform a real
// PKCE redirect without entering credentials or spending a live pairing code.
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { chromium } from 'playwright';
import { glyphRows } from '../handle-font.mjs';
import { guestEyeSprite } from '../guest-eye.mjs';

const base = 'https://rax.ac', hi = 'https://hi.aesthetic.computer';
const JO = [{ r: 255, g: 89, b: 59 }, { r: 105, g: 191, b: 255 }, { r: 90, g: 209, b: 122 }];
const browser = await chromium.launch({ channel: 'chrome', headless: true });
try {
  const page = await browser.newPage({ viewport: { width: 390, height: 844 } });
  const errors = [];
  page.on('pageerror', err => errors.push(err.message));
  let approvals = 0, mode = 'browser', authorization;
  await page.route('**/*', async route => {
    const req = route.request(), url = new URL(req.url());
    if (url.origin === hi) {
      if (url.pathname === '/authorize') authorization = url.searchParams;
      if (url.pathname === '/oauth/token') {
        const now = Math.floor(Date.now() / 1000);
        const part = value => Buffer.from(JSON.stringify(value)).toString('base64url');
        const claims = { iss: hi + '/', aud: authorization.get('client_id'), sub: 'test|jo',
          nonce: authorization.get('nonce'), iat: now, exp: now + 3600 };
        return route.fulfill({ json: { access_token: 'fixture', token_type: 'Bearer', expires_in: 3600,
          id_token: [part({ alg: 'RS256' }), part(claims), 'fixture'].join('.') } });
      }
      return route.fulfill({ contentType: 'text/html', body: '<title>Hosted login fixture</title>' });
    }
    if (['image', 'font'].includes(req.resourceType())) return route.abort();
    assert.equal(url.origin, base);
    if (req.method() === 'POST') {
      if (url.pathname === '/pair/locate') return route.fulfill({ json: mode === 'device' ? { url: hi + '/activate' } : req.postDataJSON().check === '1234' ? { code: 'testQR7' } : { check: true } });
      if (url.pathname === '/pair/scan') return route.fulfill({ json: { screen: 'FF1 · nori', drone: 'nori' } });
      if (url.pathname === '/pair/device') return route.fulfill({ json: mode === 'device'
        ? { url: hi + '/activate?user_code=ABCD-EFGH' } : { mode } });
      if (url.pathname === '/pair') approvals++;
      return route.fulfill({ json: { ok: true, handle: 'jo', colors: JO } });
    }
    const path = url.pathname.slice(1);
    if (path === 'client.mjs') return route.fulfill({ body: '', contentType: 'text/javascript' });
    if (path === 'auth0/handle.css') return route.fulfill({ contentType: 'text/css',
      body: await readFile(new URL('../../system/public/auth0/handle.css', import.meta.url)) });
    const file = path.startsWith('system/public/') ? '../../' + path
      : path === 'handle-font.mjs' ? '../../system/public/aesthetic.computer/lib/pixel-font-data.mjs'
      : path === 'auth0.js' ? '../../system/public/aesthetic.computer/dep/auth0-spa-js.production.js'
      : '../' + ({ pair: 'pair.html', '': 'index.html' }[path] || path);
    // (A module the page imports from outside rax/, xbox/live or system/public, is read from the repository root.)
    const body = await readFile(new URL(file, import.meta.url)).catch(() => readFile(new URL('../../' + path, import.meta.url)));
    return route.fulfill({ contentType: file.endsWith('.html') ? 'text/html' : 'text/javascript', body });
  });

  await page.goto(base + '/pair');
  await page.getByText('Open the current address', { exact: false }).waitFor();
  assert.equal(await page.locator('button:visible').count(), 0);
  await page.goto(base + '/pair#9411');
  await page.getByLabel('Code on your Rax screen').fill('1234');
  await page.getByRole('button', { name: 'Continue' }).click();
  // Hash-only navigation on an already open page should also accept a rescan.
  await page.waitForURL(hi + '/authorize**');
  assert.equal(authorization.get('code_challenge_method'), 'S256');
  assert.equal(authorization.get('ext-rax'), 'pair');
  assert.equal(authorization.get('ext-rax-drone'), 'nori');
  assert.ok(!authorization.toString().includes('testQR7'));

  await page.goto(base + '/?state=wrong&code=invalid');
  await page.getByText('Pairing was interrupted.', { exact: false }).waitFor();
  assert.equal(new URL(page.url()).search, '');
  assert.equal(approvals, 0);
  await page.goto(base + '/pair#testQR7');
  await page.waitForURL(hi + '/authorize**');
  await page.goto(base + '/?code=local-fixture&state=' + encodeURIComponent(authorization.get('state')));
  const button = page.getByRole('button', { name: 'Pair this screen' });
  await button.waitFor();
  assert.equal(page.url(), base + '/pair');
  assert.equal(await page.locator('#number').isVisible(), false);
  await page.getByText('Pair @jo with FF1?').waitFor();
  async function checkHandle() {
    assert.equal(await page.locator('.ac-handle').evaluate(e => getComputedStyle(e).fontSize),
      await page.locator('#say').evaluate(e => getComputedStyle(e).fontSize));
    assert.deepEqual(await page.locator('#say span span').evaluateAll(l => l.map(e => getComputedStyle(e).color)),
      JO.map(({ r, g, b }) => `rgb(${r}, ${g}, ${b})`));
  }
  await checkHandle();
  const badge = page.getByRole('img', { name: 'Drone nori' });
  await badge.waitFor();
  assert.ok((await badge.boundingBox()).height <= 36);
  const rows = await badge.evaluate(c => {
    const ctx = c.getContext('2d'), cell = 4;
    const { data } = ctx.getImageData(0, 0, c.width, c.height);
    return Array.from({ length: c.height / cell }, (_, y) => Array.from({ length: c.width / cell }, (_, x) => {
      const i = ((y * cell + 1) * c.width + x * cell + 1) * 4;
      return [data[i] << 16 | data[i + 1] << 8 | data[i + 2], data[i + 3]];
    }));
  });
  // The golden eye, as the room draws it, with nothing behind the badge: the
  // name is in the page's text colour and every other square is clear.
  const ink = await badge.evaluate(c => getComputedStyle(c).color.match(/\d+/g).slice(0, 3).reduce((v, n) => v << 8 | +n, 0));
  const eye = guestEyeSprite(), side = Math.max(...eye.map(([x, y]) => Math.max(x, y) + 1));
  const height = Math.max(side, 12), drop = (height - side) / 2, top = Math.round((height - 10) / 2);
  assert.equal(rows.length, height);
  for (const [x, y, color] of eye) assert.deepEqual(rows[drop + y][x], [color, 255]);
  for (const [i, letter] of Array.from('nori').entries()) for (const [y, bits] of glyphRows[letter].entries())
    for (let x = 0; x < 6; x++) {
      const [color, alpha] = rows[top + y][side + 3 + 6 * i + x];
      if (bits & (1 << x)) assert.deepEqual([color, alpha], [ink, 255]);
      else assert.equal(alpha, 0);
    }
  if (process.env.RAX_PAIR_CAPTURE) await page.screenshot({ path: process.env.RAX_PAIR_CAPTURE });
  assert.equal(approvals, 0);
  await button.click();
  await page.getByText('Paired as @jo.', { exact: false }).waitFor();
  // Just the pairing, its handle in the owner's colours, a letter each.
  assert.equal(await page.locator('#say').textContent(), 'Paired as @jo.');
  assert.ok(await page.locator('.ac-handle span').evaluateAll(letters => letters.every(e =>
    getComputedStyle(e).textShadow !== 'none' && parseFloat(getComputedStyle(e).webkitTextStrokeWidth) >= 2)));
  await checkHandle();
  assert.equal(approvals, 1);
  assert.equal(await badge.count(), 0);
  mode = 'device';
  await page.goto(base + '/pair#9411');
  await page.waitForURL(hi + '/activate**');
  assert.equal(approvals, 1);
  assert.deepEqual(errors, []);
  console.log('Phone pairing passed: bare page, PKCE redirect, rejected and successful SDK callbacks, explicit match and hosted device handoff.');
} finally { await browser.close(); }
