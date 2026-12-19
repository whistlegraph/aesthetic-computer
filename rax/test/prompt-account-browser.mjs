// node rax/test/prompt-account-browser.mjs
// Real Chrome origins, Prompt, and Rax account code. No live rooms or logins.
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { extname } from 'node:path';
import { chromium } from 'playwright';

const rax = 'https://rax.ac', ac = 'https://aesthetic.computer';
const root = new URL('../../', import.meta.url);
const browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || 'chrome',
  args:['--window-size=940,680'] });
try {
  // Chrome clips input into a cross-origin frame to the native window.
  // Use that actual height for the handle button at the foot of Prompt.
  const page = await browser.newPage({ viewport:null });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  page.setDefaultTimeout(15000);
  let releaseGame, handleName = 'fixture';
  const game = new Promise(resolve => { releaseGame = resolve; });
  await page.addInitScript(() => {
    if (window !== top) return;
    window.logins = [];
    window.subject = 'fixture-user';
    window.access = 'fixture-access';
    if (sessionStorage.slow) window.refresh = new Promise(resolve => window.finishRefresh = resolve);
  });
  await page.routeWebSocket('**/*', ws => ws.close());
  await page.route('**/*', async route => {
    const url = new URL(route.request().url()), path = decodeURIComponent(url.pathname);
    const html = body => route.fulfill({ contentType: 'text/html', body });
    const js = body => route.fulfill({ contentType: 'text/javascript', body });
    if (url.origin === rax) {
      if (path === '/' || path === '/prompt') return html(await readFile(new URL('rax/index.html', root)));
      if (path.startsWith('/ac/lib/')) return js(await readFile(new URL('system/public/aesthetic.computer' + path.slice(3), root)));
      if (path === '/pair-desk.mjs') return js('export const secondPlayer = false;');
      if (path === '/auth0.js') return js(`
        window.auth0 = { Auth0Client: class {
          constructor({clientId}) { this.key = '@@auth0spajs@@::' + clientId; }
          async handleRedirectCallback() {
            localStorage.setItem(this.key, 'fixture');
            return {appState: JSON.parse(sessionStorage.getItem('appState') || '{}')};
          }
          loginWithRedirect(options) { window.logins.push(options); }
          async getTokenSilently() { await window.refresh; return window.access; }
          getUser() { return {sub: window.subject, email_verified: true}; }
          logout() { window.loggedOut = true; }
        }};
      `);
      if (path === '/client.mjs') {
        await game;
        return js(`
          import {promptLayer} from './prompt-layer.mjs';
          import {askAccount,takeHandleRequest} from './account.mjs';
          window.signup = () => askAccount('account','signup',true);
          addEventListener('message', e => {
            if (e.data?.type === 'rax:prompt' && e.data.action === 'login') window.gotLogin = true;
          });
          const paper = promptLayer({density: () => 2,
            resume(){}, cover(){}, enter(){}, grid(){}, toggleChart(){}});
          addEventListener('keydown', e => { if (e.key === 'Escape') paper.show(); });
          if (takeHandleRequest()) paper.show();
          else if (!paper.restore()) paper.warm();
          window.attached = true;
        `);
      }
      if (['/account.mjs', '/prompt-layer.mjs', '/favicon.mjs'].includes(path)) return js(await readFile(new URL('rax' + path, root)));
      return route.abort();
    }
    if (url.origin === ac) {
      if (path === '/prompt:noglaze') return html(`<!doctype html>
        <link rel="stylesheet" href="/aesthetic.computer/style.css">
        <body class="native-cursor nogap embed"><div id="console" class="hidden"></div>
        <script>window.acAutomation = true;</script>
        <script type="module" src="/aesthetic.computer/boot.mjs"></script>`);
      if (path === '/mime-reel' || path === '/other') return html('<body></body>');
      if (path === '/handle') return route.fulfill(handleName
        ? {json:{handle:handleName}} : {status:404,json:{message:'not found'}});
      const local = path.replace(/^\/aesthetic\.computer\//, '/');
      if (!local.includes('..') && /^\/(lib\/|dep\/|disks\/|systems\/|cursors\/|boot\.mjs|bios\.mjs|style\.css)/.test(local)) {
        const contentType = {'.json':'application/json', '.css':'text/css', '.wasm':'application/wasm', '.svg':'image/svg+xml'}[extname(local)] || 'text/javascript';
        const file = new URL('system/public/aesthetic.computer' + local, root);
        return route.fulfill({contentType, body: await readFile(file)});
      }
    }
    return route.fulfill({json: {}});
  });

  const overlay = page.locator('iframe[name=rax-prompt]');
  const prompt = () => page.frame({name: 'rax-prompt'});
  const button = name => prompt().getByRole('button', {name, exact: true});
  const opened = async () => {
    await overlay.contentFrame().locator('#console').waitFor({state: 'attached'});
    await prompt().waitForFunction(() => window.acBOOTED && !window.__acLoopPaused);
  };
  await page.goto(rax + '/?smooth=0', {waitUntil: 'commit'});
  await overlay.waitFor({state: 'attached'});
  // Poll the host. Chrome suspends requestAnimationFrame in the hidden guest.
  await page.waitForFunction(() => document.querySelector('iframe[name=rax-prompt]')?.style.visibility === 'hidden');
  await prompt().waitForFunction(() => window.acBOOTED && window.__acLoopPaused, null, {polling: 25});
  assert.equal(await overlay.evaluate(f => f.inert && document.elementFromPoint(10, 10) !== f), true);
  const early = prompt();
  releaseGame();
  await page.waitForFunction(() => window.attached);
  assert.equal(await overlay.count(), 1);
  assert.equal(prompt(), early, 'the game reuses the ready document');
  await prompt().evaluate(() => window.acLOGIN());
  await page.waitForFunction(() => window.gotLogin);
  await page.keyboard.press('Escape');
  await opened();
  await prompt().waitForFunction(() => document.hasFocus());
  assert.equal(page.url(), rax + '/prompt?smooth=0');
  assert.deepEqual(await page.evaluate(() => logins), [], 'a parked prompt cannot redirect the game');
  await button('Log in').waitFor();
  // Wait for the paper's clip path to uncover the center of the canvas.
  await overlay.evaluate(f => Promise.all(f.getAnimations().map(a => a.finished)).then(() => true));
  await page.mouse.click(...await page.evaluate(()=>[innerWidth/2,innerHeight/2]));
  await page.waitForFunction(() => logins.length === 1);
  assert.equal(await page.evaluate(() => sessionStorage.getItem('rax-asked-hi-back')), '/prompt?smooth=0');

  await page.goto(rax + '/?code=fixture&state=fixture', {waitUntil: 'commit'});
  await page.waitForURL(rax + '/prompt?smooth=0');
  await overlay.waitFor({state: 'attached'});
  await opened();
  await button('@fixture').waitFor();
  assert.equal(await button('Log in').count(), 0);
  const access = () => prompt().evaluate(() => window.auth0Client.getTokenSilently());
  assert.equal(await access(), 'fixture-access');
  assert.equal(await prompt().evaluate(() => Object.keys(localStorage).some(k =>
    k.startsWith('@@auth0spajs@@') || k === 'session-aesthetic')), false);
  await page.evaluate(() => { window.access = 'renewed'; });
  assert.equal(await access(), 'renewed');
  await page.evaluate(() => { window.subject = 'someone-else'; });
  assert.equal(await access(), null, 'never authorize a different account');

  // A different document on the very same origin is not the prompt.
  await page.evaluate(() => {
    const other = document.createElement('iframe');
    other.name = 'other';
    other.src = 'https://aesthetic.computer/other';
    document.body.append(other);
  });
  await page.frameLocator('iframe[name=other]').locator('body').waitFor({state:'attached'});
  await page.frame({name:'other'}).evaluate(() => parent.postMessage({type:'login'}, 'https://rax.ac'));
  await prompt().evaluate(() => window.acLOGIN('signup'));
  await page.waitForFunction(() => logins.length > 0);
  assert.deepEqual(await page.evaluate(() => logins), [{authorizationParams: {screen_hint: 'signup'}}]);

  await page.evaluate(() => { sessionStorage.slow = '1'; });
  await page.reload();
  await overlay.waitFor({state: 'attached'});
  await opened();
  await button('Log in').waitFor();
  // Let the first tap unlock the keyboard before sending text. A
  // navigation can leave the cross-origin frame without keyboard focus.
  await overlay.evaluate(f=>Promise.all(f.getAnimations().map(a=>a.finished)).then(()=>true));
  await page.mouse.click(480,243);
  await button('Log in').waitFor({state:'hidden'});
  await prompt().waitForFunction(() => document.hasFocus() && document.activeElement?.tagName==='INPUT');
  await page.keyboard.type('ink');
  await prompt().waitForFunction(() => document.activeElement?.value === 'ink');
  const handle = page.waitForResponse(r => {
    const url = new URL(r.url());
    return url.origin === ac && url.pathname === '/handle' && url.searchParams.get('for') === 'fixture-user';
  });
  await page.evaluate(() => finishRefresh());
  assert.equal((await handle).status(), 200);
  assert.equal(await access(), 'fixture-access');
  assert.equal(await prompt().evaluate(() => document.activeElement.value), 'ink');
  await prompt().evaluate(() => window.acLOGOUT());
  await page.waitForFunction(() => window.loggedOut);

  // The explicit game signup carries the choice to the return page.
  handleName='';
  await page.evaluate(()=>sessionStorage.removeItem('slow'));
  await page.goto(rax+'/',{waitUntil:'commit'});
  await page.waitForFunction(()=>window.attached);
  await page.evaluate(async () => {
    await window.signup();
    sessionStorage.setItem('appState',JSON.stringify(logins.at(-1).appState));
  });
  assert.deepEqual(await page.evaluate(()=>logins.at(-1)),
    {appState:{getHandle:true},authorizationParams:{screen_hint:'signup'}});
  await page.goto(rax+'/?code=fixture&state=fixture',{waitUntil:'commit'});
  await page.waitForURL(rax+'/prompt');
  await opened();
  assert.equal(new URL(prompt().url()).pathname,'/prompt:noglaze');
  await button('Create handle').waitFor();
  assert.equal(await access(),'fixture-access');
  // Touch the painted button, which is above its accessibility proxy.
  await overlay.evaluate(f=>Promise.all(f.getAnimations().map(a=>a.finished)).then(()=>true));
  const y=await page.evaluate(()=>innerHeight-30);
  await page.mouse.move(84,y,{steps:8});
  await page.mouse.click(84,y,{delay:90});
  await prompt().waitForFunction(()=>document.getElementById('software-keyboard-input')?.value?.trim()==='handle');

  // The user and the missing handle can both arrive after the guest UI.
  await page.evaluate(()=>{sessionStorage.slow='1';});
  await page.reload();
  await opened();
  await button('Log in').waitFor();
  await page.evaluate(()=>finishRefresh());
  await button('Create handle').waitFor();
  assert.equal(await button('Log in').count(),0);
  assert.deepEqual(errors, []);
  console.log('Prompt restored login, preserved typing and offered handle creation for fast and late sessions.');
} finally { await browser.close(); }
