// Use a real room and a fake Codex login. No provider or production requests.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { askWorker } from '../bin/ask-worker.mjs';

const app = createRaxServer({guests:true, listHandles:async () => [],
  verifyIdentity:async token => token === 'fixture' && {sub:'test:keeper',handle:'jeffrey'}});
let browser, worker, running;
const login = Promise.withResolvers();
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host = '127.0.0.1:'+app.server.address().port;
  const connected = Promise.withResolvers();
  worker = askWorker({machine:'fixture',token:async () => 'fixture',
    connect:() => new WebSocket('ws://'+host+'/agent'),
    log:event => { if (event === 'listening') connected.resolve(); },
    codexAccount:async ({show} = {}) => {
      if (!show) return false;
      show('TEST-12345');
      return login.promise;
    }});
  running = worker.start();
  await connected.promise;
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--disable-webgl','--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:800,height:640}});
  const errors = [];
  page.on('pageerror',e => errors.push(e.message));
  await page.addInitScript(() => {
    if (window !== top) return;
    window.acTOKEN = 'fixture'; sessionStorage.setItem('ac-density','2');
    window.open = (...args) => { window.attempt = args; return null; };
    Object.defineProperty(navigator,'clipboard',{value:{writeText:async text => { window.copied = text; }}});
  });
  await page.goto('http://'+host+'/?debug&gl=1');
  await page.waitForFunction(() => window.rax?.state().you?.handle?.replace(/^@/,'') === 'jeffrey');
  await page.keyboard.press('t');
  await page.keyboard.type('aesel login');
  await page.keyboard.press('Enter');
  const dialog = page.locator('#codex-login');
  await dialog.waitFor({state:'visible',timeout:5000});
  const device = 'https://auth.openai.com/codex/device';
  assert.deepEqual(await page.evaluate(() => window.attempt),[device,'_blank','noopener,noreferrer']);
  assert.equal(await dialog.locator('a').getAttribute('href'),device);
  assert.equal(await dialog.locator('code').innerText(),'TEST-12345');
  assert.doesNotMatch(await page.evaluate(() => rax.describe()+JSON.stringify(rax.state())+JSON.stringify(sessionStorage)),/TEST-12345/);
  if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+'.desktop.png'});
  await page.setViewportSize({width:360,height:640});
  if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+'.phone.png'});
  await dialog.getByText('Copy code').click();
  assert.equal(await page.evaluate(() => window.copied),'TEST-12345');
  login.resolve(true);
  await dialog.waitFor({state:'hidden'});
  assert.equal(await dialog.locator('code').textContent(),'');
  assert.deepEqual(errors,[]);
  console.log('Private sign-in, popup fallback, copy and cleanup passed.');
} finally {
  login.resolve(false);
  await browser?.close();
  worker?.close();
  await running;
  await app.close();
}
