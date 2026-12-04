// Run with node. Route both origins to fixtures so the SDK can perform a real
// PKCE redirect without entering credentials or spending a live pairing code.
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { chromium } from 'playwright';

const base = 'https://rax.ac', hi = 'https://hi.aesthetic.computer';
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
      if (url.pathname === '/pair/scan') return route.fulfill({ json: { screen: 'FF1 · nori' } });
      if (url.pathname === '/pair/device') return route.fulfill({ json: mode === 'device'
        ? { url: hi + '/activate?user_code=ABCD-EFGH' } : { mode } });
      if (url.pathname === '/pair') approvals++;
      return route.fulfill({ json: { ok: true, handle: 'jo' } });
    }
    const path = url.pathname.slice(1);
    if (path === 'client.mjs') return route.fulfill({ body: '', contentType: 'text/javascript' });
    const file = path === 'system/public/aesthetic.computer/lib/gamepad.mjs' ? '../../' + path
      : path === 'auth0.js' ? '../../system/public/aesthetic.computer/dep/auth0-spa-js.production.js'
      : '../' + ({ pair: 'pair.html', '': 'index.html' }[path] || path);
    return route.fulfill({ contentType: file.endsWith('.html') ? 'text/html' : 'text/javascript',
      body: await readFile(new URL(file, import.meta.url)) });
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
  await page.getByText('Pair @jo with FF1 · nori?').waitFor();
  assert.equal(approvals, 0);
  await button.click();
  await page.getByText('Paired as @jo.', { exact: false }).waitFor();
  assert.equal(approvals, 1);
  mode = 'device';
  await page.goto(base + '/pair#9411');
  await page.waitForURL(hi + '/activate**');
  assert.equal(approvals, 1);
  assert.deepEqual(errors, []);
  console.log('Phone pairing passed: bare page, PKCE redirect, rejected and successful SDK callbacks, explicit match and hosted device handoff.');
} finally { await browser.close(); }
