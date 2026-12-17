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
    if (url.hostname === 'assets.aesthetic.computer' && decodeURIComponent(url.pathname) === '/type/webfonts/ywft-processing-bold.woff')
      return route.fulfill({ contentType: 'font/woff', headers: { 'Access-Control-Allow-Origin': '*' },
        body: await readFile(new URL('../../system/public/type/webfonts/ywft-processing-bold.woff', import.meta.url)) });
    if (['image', 'font'].includes(req.resourceType())) return route.abort();
    assert.equal(url.origin, base);
    if (req.method() === 'POST') {
      if (url.pathname === '/pair/locate') return route.fulfill({ json: mode === 'device' ? { url: hi + '/activate' } : req.postDataJSON().check === '1234' ? { code: 'testQR7' } : { check: true } });
      if (url.pathname === '/pair/scan' && ['slow', 'gone', 'handle'].includes(mode))
        return route.fulfill({ json: { error: mode } });
      if (url.pathname === '/pair/scan') return route.fulfill({ json: { screen: 'FF1 · nori', drone: 'nori' } });
      if (url.pathname === '/pair/device') return route.fulfill({ json: mode === 'device'
        ? { url: hi + '/activate?user_code=ABCD-EFGH' } : { mode } });
      if (url.pathname === '/pair') approvals++;
      return route.fulfill({ json: { ok: true, handle: 'jo', colors: JO } });
    }
    const path = url.pathname.slice(1);
    if (path === 'client.mjs') return route.fulfill({ body: '', contentType: 'text/javascript' });
    if (path === 'auth0/handle.css' || path === 'auth0/card.css') return route.fulfill({ contentType: 'text/css',
      body: await readFile(new URL('../../system/public/' + path, import.meta.url)) });
    const file = path.startsWith('system/public/') ? '../../' + path
      : path === 'handle-font.mjs' ? '../../system/public/aesthetic.computer/lib/pixel-font-data.mjs'
      : path === 'auth0.js' ? '../../system/public/aesthetic.computer/dep/auth0-spa-js.production.js'
      : '../' + ({ pair: 'pair.html', '': 'index.html' }[path] || path);
    // (A module the page imports from outside rax/, xbox/live or system/public, is read from the repository root.)
    const body = await readFile(new URL(file, import.meta.url)).catch(() => readFile(new URL('../../' + path, import.meta.url)));
    return route.fulfill({ contentType: file.endsWith('.html') ? 'text/html' : 'text/javascript', body });
  });

  await page.goto(base + '/pair');
  await page.getByText('Scan the QR code', { exact: false }).waitFor();
  assert.equal(await page.locator('button:visible').count(), 0);
  // Exercise the actual pixel font. Its word gaps and line breaks differ from system-ui.
  assert.ok(await page.evaluate(async () => (await document.fonts.load('16px Processing')).length));
  const footer = page.locator('footer');
  assert.equal((await footer.textContent()).trim().replace(/\s+/g, ' '), 'Random Access XYZ is part of A.C');
  assert.equal(await footer.getByRole('link', { name: 'Aesthetic.Computer' }).getAttribute('href'), 'https://aesthetic.computer/');
  const accents = () => footer.locator('span span').evaluateAll(letters => letters.map(e => [e.textContent, getComputedStyle(e).color]));
  await page.emulateMedia({ colorScheme: 'dark' });
  assert.deepEqual(await accents(), [
    ['R', 'rgb(255, 95, 240)'], ['A', 'rgb(255, 230, 0)'], ['X', 'rgb(255, 58, 58)'],
    ['Y', 'rgb(70, 255, 70)'], ['Z', 'rgb(91, 140, 255)'], ['.', 'rgb(255, 63, 164)'],
  ]);
  for (const [width, height] of [[280, 520], [320, 568], [375, 667], [844, 390], [390, 844]]) {
    await page.setViewportSize({ width, height });
    const layout = await footer.evaluate(e => {
      const rect = e.getBoundingClientRect();
      const [name, attribution] = e.children;
      const text = attribution.firstChild, gap = document.createRange();
      gap.setStart(text, text.data.indexOf('part') + 4);
      gap.setEnd(text, text.data.indexOf('of'));
      return { fits: rect.left >= 16 && rect.right <= innerWidth - 16 && rect.bottom <= innerHeight - 24 && e.scrollWidth <= e.clientWidth,
        wrapped: attribution.offsetTop > name.offsetTop, gap: gap.getBoundingClientRect().width };
    });
    assert.ok(layout.fits, `footer clear of screen edges at ${width}×${height}`);
    assert.equal(layout.wrapped, width === 280);
    assert.ok(layout.gap >= 5, 'visible space between part and of');
  }
  await page.goto(base + '/pair#9411');
  const code = page.getByLabel('Four-digit code on your screen');
  await code.fill('1234');
  // Changing the phone's appearance mid-pairing preserves the entered code.
  const background = selector => page.locator(selector).evaluate(e => getComputedStyle(e).backgroundColor);
  assert.equal(await background('main'), 'rgb(29, 21, 34)');
  assert.equal(await background('input'), 'rgb(18, 13, 22)');
  assert.equal(await background('footer'), 'rgba(22, 25, 46, 0.97)');
  const bounds = await footer.boundingBox();
  await page.emulateMedia({ colorScheme: 'light' });
  assert.equal(await background('main'), 'rgb(253, 238, 245)');
  assert.equal(await background('input'), 'rgb(255, 250, 252)');
  assert.equal(await background('footer'), 'rgba(244, 252, 255, 0.97)');
  assert.deepEqual(await accents(), [
    ['R', 'rgb(171, 22, 142)'], ['A', 'rgb(134, 94, 0)'], ['X', 'rgb(195, 32, 50)'],
    ['Y', 'rgb(0, 113, 67)'], ['Z', 'rgb(40, 79, 197)'], ['.', 'rgb(207, 12, 112)'],
  ]);
  assert.deepEqual(await footer.boundingBox(), bounds);
  assert.equal(await code.inputValue(), '1234');
  await page.getByRole('button', { name: 'Continue' }).click();
  // Hash-only navigation on an already open page should also accept a rescan.
  await page.waitForURL(hi + '/authorize**');
  assert.equal(authorization.get('code_challenge_method'), 'S256');
  assert.equal(authorization.get('ext-rax'), 'pair');
  assert.equal(authorization.has('ext-rax-drone'), false);
  assert.ok(!authorization.toString().includes('testQR7'));

  await page.goto(base + '/?state=wrong&code=invalid');
  await page.getByText('Pairing was interrupted.', { exact: false }).waitFor();
  assert.equal(new URL(page.url()).search, '');
  assert.equal(approvals, 0);
  await page.goto(base + '/pair#testQR7');
  await page.waitForURL(hi + '/authorize**');
  await page.goto(base + '/?code=local-fixture&state=' + encodeURIComponent(authorization.get('state')));
  const button = page.getByRole('button', { name: 'Pair with nori', exact: true });
  await button.waitFor();
  assert.equal(page.url(), base + '/pair');
  assert.equal(await page.locator('#number').isVisible(), false);
  await page.getByText('@jo ↔ FF1 Art Computer').waitFor();
  async function checkHandle() {
    assert.equal(await page.locator('.ac-handle').evaluate(e => getComputedStyle(e).fontSize),
      await page.locator('#say').evaluate(e => getComputedStyle(e).fontSize));
    assert.deepEqual(await page.locator('#say .ac-handle > span').evaluateAll(l => l.map(e => getComputedStyle(e).color)),
      JO.map(({ r, g, b }) => `rgb(${r}, ${g}, ${b})`));
  }
  await checkHandle();
  const badge = button.locator('#drone');
  await badge.waitFor();
  assert.equal(await page.locator('h1 .rax-mark').getAttribute('aria-label'), 'raX.ac');
  assert.ok(await page.locator('#say').evaluate(line => line.offsetHeight < 40), 'handle and screen share a line');
  assert.equal(await page.locator('h1').innerText(), '');
  assert.equal(await page.locator('footer a').innerText(), 'A.C');
  assert.equal(await footer.locator('a').evaluate(link => getComputedStyle(link).textDecorationLine), 'none');
  // The letters end on pixel row 8 of 12, leaving three rows for descenders and padding.
  for (const width of [320, 390]) {
    await page.setViewportSize({ width, height: 844 });
    assert.ok(await page.locator('footer').evaluate(e => e.clientHeight < 2 * parseFloat(getComputedStyle(e).lineHeight) && e.scrollWidth <= e.clientWidth));
    assert.equal(await button.locator('span canvas').textContent(), 'Pair with');
    assert.equal(await button.locator('span canvas').evaluate(e => e.getBoundingClientRect().top),
      await badge.evaluate(e => e.getBoundingClientRect().top));
    assert.equal(await badge.evaluate(c => getComputedStyle(c).color), 'rgb(52, 19, 44)');
    assert.ok(await button.evaluate(b => b.clientHeight >= 44 && b.scrollWidth <= b.clientWidth));
    assert.ok(await page.locator('h1').evaluate(e => e.scrollWidth <= e.clientWidth));
    const delta = await badge.evaluate(canvas => {
      const marker = document.createElement('i');
      marker.style.display = 'inline-block';
      canvas.before(marker);
      const baseline = marker.getBoundingClientRect().bottom;
      marker.remove();
      const box = canvas.getBoundingClientRect();
      return box.top + box.height * 9 / 12 - baseline;
    });
    assert.ok(Math.abs(delta) < 1, 'TV name sits on the Pair with baseline');
  }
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
  await page.getByText('Paired as @jo', { exact: false }).waitFor();
  // Just the pairing, its handle in the owner's colours, a letter each.
  assert.equal(await page.locator('#say').textContent(), 'Paired as @jo');
  assert.ok(await page.locator('.ac-handle span').evaluateAll(letters => letters.every(e =>
    getComputedStyle(e).textShadow !== 'none' && parseFloat(getComputedStyle(e).webkitTextStrokeWidth) >= 2)));
  await checkHandle();
  assert.equal(approvals, 1);
  assert.equal(await page.locator('#drone').isVisible(), false);
  for (const reason of ['slow', 'gone', 'handle']) {
    mode = reason;
    await page.goto(base + '/pair#scan' + reason);
    await page.locator('#say .next').waitFor();
    assert.equal(await page.locator('#say .next').evaluate(e => getComputedStyle(e).display), 'block');
    assert.doesNotMatch(await page.locator('#say').innerText(), /aesthetic/i);
    assert.ok(await page.locator('footer').evaluate(e => e.getBoundingClientRect().top > document.querySelector('main').getBoundingClientRect().bottom));
  }
  mode = 'device';
  await page.goto(base + '/pair#9411');
  await page.waitForURL(hi + '/activate**');
  assert.equal(approvals, 1);
  assert.deepEqual(errors, []);
  console.log('Phone pairing passed: bare page, PKCE redirect, rejected and successful SDK callbacks, explicit match and hosted device handoff.');
} finally { await browser.close(); }
