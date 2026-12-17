import { loginCSS } from './styles.mjs';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { chromium } from 'playwright';
const here = new URL('./', import.meta.url);
const css = await loginCSS();
const js = await readFile(new URL('fit.js', here), 'utf8');
const source = await readFile(new URL('template.html', here), 'utf8');
// Keep the login stats out of the pairing fixture.
const statsBlock = /{% if application\.id == '[^']+' and rax_pair == false %}\s*{% if prompt\.screen\.name == 'login-id' %}([\s\S]*?){% endif %}\s*{% endif %}/;
const [, statsScript] = source.match(statsBlock);
const template = source.replace(statsBlock, '');
assert.ok(template.includes(css));
assert.ok(template.includes(js));
// Structural fixture, not a replica of Turnstile: the real challenge is an
// opaque iframe whose container may grow after validation or interaction.
const widget = `<main><section class="_prompt-box-outer"><header id="screen-header"><h1>Aesthetic.Computer</h1></header>
<form><label>Email <input name="email" type="email"></label><button data-action-button-primary>Continue</button></form>
<p><a href="/u/signup/identifier">Create account</a></p><p>OR</p><button data-provider="google">Continue with Google</button>
<button data-provider="apple">Continue with Apple</button><div id="challenge"></div></section></main>`;
// Auth0 resolves the Liquid branch before delivering HTML. Exercise the
// taller Rax variant here, including its heading inside the measured stage.
const deviceClass = /{% if prompt.screen.name == 'device-code-activation' or prompt.screen.name == 'device-code-confirmation' %} ac-tv-code{% elsif prompt.screen.name == 'device-code-activation-allowed' %} ac-tv-paired{% endif %}/;
assert.match(template, deviceClass);
const rendered = template.replace(deviceClass, '')
  .replace(/{% if rax_pair %}([\s\S]*?){% endif %}/, '$1')
  .replace(/{%- assign rax_pair = false -%}[\s\S]*?{%- endif -%}/, '')
  .replace(/{% if rax_pair or prompt.name == 'device-flow' %}([\s\S]*?){% endif %}/g, '$1');
const html = rendered.replace('{%- auth0:head -%}', `<style>
body{margin:0}main{display:flex;justify-content:center}.\_prompt-box-outer{box-sizing:border-box;padding:40px;background:white}
form,label{display:block}input,button{box-sizing:border-box;width:100%;margin:10px 0}button{height:56px}p{text-align:center}
</style>`).replace('{%- auth0:widget -%}', widget);
const browser = await chromium.launch({ channel: 'chrome', headless: true });
try {
  const page = await browser.newPage();
  await page.route('**/*', (r) => r.abort());
  await page.route('**/handle?for=all&colors=true', (r) => r.fulfill({ json: {
    handles: ['@jo', '@ida', '@bean', '@piano', '@map', '@bird', '@rose', '@fern'],
    colors: { '@jo': [{ r: 14, g: 15, b: 16 }, { r: 250, g: 0, b: 7 }] },
  } }));
  await page.setContent(html);
  const crowd = page.locator('.ac-signup-crowd');
  await crowd.locator(':scope > span > span:nth-child(2)').first().waitFor({state:'attached'});
  assert.equal(await crowd.getAttribute('aria-hidden'), 'true');
  assert.deepEqual(await crowd.locator(':scope > span:first-child > span:first-child > span').evaluateAll(
    letters => letters.map(el => getComputedStyle(el).color)
  ), ['rgb(14, 15, 16)', 'rgb(250, 0, 7)', 'rgb(255, 255, 255)']);
  for (const colorScheme of ['light', 'dark']) {
    await page.emulateMedia({ colorScheme });
    assert.deepEqual(await crowd.locator(':scope > span:nth-child(2) > span:first-child > span').evaluateAll(
      letters => letters.map(el => getComputedStyle(el).color)
    ), ['rgb(255, 63, 164)', ...Array(3).fill('rgb(255, 255, 255)')]);
  }
  assert.match(await crowd.locator(':scope > span > span > span').first().evaluate(e => getComputedStyle(e).textShadow), /0.35.*1px 1px 0px/);
  await page.emulateMedia({ reducedMotion: 'reduce' });
  assert.equal(await crowd.evaluate(e => e.getAnimations({subtree:true}).length), 0);
  assert.equal(await page.locator('#rax-pair-mark svg').getAttribute('aria-label'), 'raX.ac');
  assert.ok(!template.includes('ext-rax-drone'));
  await page.locator('input').fill('test@example.invalid');
  for (const [width, height] of [[900,700], [495,400], [300,250], [220,160], [390,844]]) {
    await page.setViewportSize({ width, height });
    await page.waitForFunction(() => {
      const r = document.querySelector('._prompt-box-outer').getBoundingClientRect();
      return Math.abs(document.querySelector('#ac-login-fit').getBoundingClientRect().height - innerHeight) < 1 &&
        r.x >= 11 && r.y >= 11 && r.right <= innerWidth - 11 && r.bottom <= innerHeight - 11;
    });
    assert.equal(await page.locator('input').inputValue(), 'test@example.invalid');
    assert.ok(await page.evaluate(() => document.documentElement.scrollHeight <= innerHeight));
    assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
  }
  await page.setViewportSize({ width: 495, height: 400 });
  await page.evaluate(() => {
    const e = document.createElement('p'); e.textContent = 'Please check your email address.';
    document.querySelector('form').append(e);
    const frame = document.createElement('iframe'); frame.title = 'Challenge fixture'; frame.width = 300; frame.height = 300;
    document.querySelector('#challenge').append(frame);
  });
  await page.waitForFunction(() => {
    const r = document.querySelector('iframe').getBoundingClientRect();
    return r.bottom <= innerHeight - 11 && r.right <= innerWidth - 11;
  });
  assert.equal(await page.locator('input').inputValue(), 'test@example.invalid');
  await page.locator('button[data-action-button-primary]').focus();
  assert.equal(await page.evaluate(() => document.activeElement.hasAttribute('data-action-button-primary')), true);
  for (const title of ['Confirm your device', "You’re all set"]) {
    await page.setContent(html.replace(widget, '<main><section class="_prompt-box-outer"><header id="screen-header"><h1>' + title + '</h1></header><button>Continue</button></section></main>'));
    await page.waitForFunction(() => {
      const r=document.querySelector('#ac-login-stage').getBoundingClientRect();
      return document.body.classList.contains('ac-device') && Math.abs(r.top+r.height/2-innerHeight/2)<2 && Math.abs(r.left+r.width/2-innerWidth/2)<2;
    });
  }
  // User zoom takes precedence over fitting, restoring the scrollable layout.
  await page.evaluate(() => { Object.defineProperty(window, 'devicePixelRatio', { value: 2 }); window.dispatchEvent(new Event('resize')); });
  await page.waitForFunction(() => !document.documentElement.classList.contains('ac-fit-ready'));
  // Ordinary identifier screen, without the pairing header.
  const settings = JSON.parse(await readFile(new URL('settings.json', here), 'utf8'));
  assert.equal(settings.text['login-id']['login-id'].buttonText, 'Log In');
  const login = html.replace(' ac-device', '')
    .replace(/(<div id="ac-login-stage">)[\s\S]*?<main>/, '$1<main>')
    .replace(/<p>[\s\S]*?<div id="challenge">/, `<div><p><a href="/u/signup/identifier">Create account</a></p></div>
      <div>OR</div><div><form data-provider="google"><button>Google</button></form>
      <form data-provider="apple"><button>Apple</button></form></div><div id="challenge">`)
    .replace('</main>', '</main>' + statsScript);
  const signIn = await browser.newPage({ locale: 'en-US', viewport: { width: 390, height: 844 } });
  await signIn.route('**/*', r => r.abort());
  const endpoint = 'https://aesthetic.computer/api/gives?summary=subscribers';
  const handles = 'https://aesthetic.computer/handle?count=true&tenant=aesthetic';
  let subscribers, names;
  await signIn.route(endpoint, r => r.fulfill({ json: { activeSubscribers: subscribers } }));
  await signIn.route(handles, r => r.fulfill({ status: names === null ? 503 : 200, json: { handles: names } }));
  const stats = signIn.locator('#ac-stats');
  for (const [count, total, expected] of [[6, 3194, '6 subscribers / 3,194 handles'],
    [1, 1, '1 subscriber / 1 handle'], [0, 0, '0 subscribers / 0 handles'],
    [-1, 50, null], [6, null, null]]) {
    subscribers = count;
    names = total;
    const requested = Promise.all([endpoint, handles].map(url => signIn.waitForResponse(url)));
    await signIn.setContent(login);
    for (const response of await requested) {
      assert.equal(response.request().headers().referer, undefined);
      await response.finished();
    }
    if (expected) assert.equal(await stats.textContent(), expected);
    else assert.equal(await stats.count(), 0);
    assert.equal(await signIn.locator('a[href*="give.aesthetic.computer"]').count(), 0);
  }
  await signIn.locator('input').fill('test@example.invalid');
  for (const selector of ['[data-action-button-primary]', '[data-provider=google] button',
    '[data-provider=apple] button', 'a[href*="/u/signup"]']) {
    await signIn.keyboard.press('Tab');
    assert.ok(await signIn.locator(selector).evaluate(el => el === document.activeElement), selector);
  }
  assert.equal(await signIn.locator('input').inputValue(), 'test@example.invalid');
  // The password step has its own secondary POST. Hiding the adjacent signup
  // row must leave password reset, validation and connection switching intact.
  const password = settings.text['login-password']['login-password'];
  const switchForm = settings.partials['login-password']['login-password']['form-footer-start'];
  const passwordPage = html.replace(' ac-device', '').replace('{{ prompt.screen.name | escape }}', 'login-password')
    .replace(/(<div id="ac-login-stage">)[\s\S]*?<main>/, '$1<main>')
    .replace(widget, `<main><section class="_prompt-box-outer">
      <header id="screen-header"><h1>${password.title}</h1></header>
      <form data-form-primary method="post"><a href="/u/login/identifier">Edit</a>
        <label>Password<input type="password" name="password" required></label>
        <p><a href="/u/login/password-reset-start">Reset password</a></p>
        <button data-action-button-primary type="submit">${password.buttonText}</button></form>
      <div id="ulp-container-form-footer-start">${switchForm}</div>
      <div><p>New here? <a href="/u/signup/identifier">Create account</a></p></div>
      <div id="ulp-container-form-footer-end"></div></section></main>`);
  let samples = 0;
  await signIn.route('**/handle?for=all&colors=true', r => { samples++; return r.abort(); });
  await signIn.setContent(passwordPage);
  assert.equal(await signIn.getByRole('heading', { name: 'Aesthetic.Computer' }).count(), 1);
  assert.equal(await signIn.locator('a[href*="/u/signup"]').isVisible(), false);
  assert.equal(await signIn.locator('.ac-signup-crowd').count(), 0);
  assert.equal(await signIn.getByRole('button', { name: 'Log In', exact: true }).count(), 1);
  const switchButton = signIn.getByRole('button', { name: 'Email me a code instead' });
  assert.equal(await switchButton.evaluate(el => getComputedStyle(el).boxShadow), 'none');
  await signIn.locator('a[href="/u/login/identifier"]').focus();
  for (const selector of ['input[type=password]', 'a[href*="password-reset"]', '[data-action-button-primary]', '.ac-switch']) {
    await signIn.keyboard.press('Tab');
    assert.ok(await signIn.locator(selector).evaluate(el => el === document.activeElement), selector);
  }
  await signIn.evaluate(() => document.addEventListener('submit', event => {
    event.preventDefault();
    const data = new FormData(event.target);
    window.submitted = [event.target.method, data.get('connection'), data.get('state'), data.has('password')];
  }));
  await signIn.keyboard.press('Enter');
  assert.deepEqual(await signIn.evaluate(() => window.submitted), ['post', 'email', '{{state}}', false]);
  await signIn.locator('input[type=password]').fill('test');
  await signIn.keyboard.press('Enter');
  assert.deepEqual(await signIn.evaluate(() => window.submitted), ['post', null, null, true]);
  assert.equal(samples, 0);
  console.log('Password login, keyboard order, reset link and independent email code form passed.');
  const { text } = JSON.parse(await readFile(new URL('settings.json', here), 'utf8'));
  const flow = text['device-flow'];
  const confirmation = flow['device-code-confirmation'];
  assert.ok(confirmation.description.includes('${clientName}'));
  assert.match(confirmation.confirmationText, /Cancel/);
  const tv = await browser.newPage({ viewport: { width: 390, height: 844 } });
  await tv.route('**/*', r => r.abort());
  const event = '<main><div data-event-id=""><div><span class="event-icon"></span></div><section><h1>Result</h1><p>Message</p></section></div></main>';
  for (const paired of [true, false]) {
    await tv.setContent(html.replace(widget, event).replace(' ac-device"', paired ? ' ac-device ac-tv-paired"' : ' ac-device"'));
    assert.equal(await tv.locator('.event-icon').evaluate(el => getComputedStyle(el.parentElement).display === 'none'), paired);
    assert.equal(await tv.locator('main h1').evaluate(el => getComputedStyle(el, '::before').backgroundImage.includes('purple-pals.svg')), paired);
    assert.ok(await tv.locator('main p').isVisible());
  }
  console.log('Device success artwork and denial fallback passed.');
  console.log('Subscriber and AC handle totals, failure fallback and tab order passed.');
  console.log('Login fitting passed: five window sizes, retained input, focus, growing challenge, and zoom fallback.');
} finally { await browser.close(); }
