// Synthetic TV pairing on loopback. No account or controller required.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({guests:false,oneRoom:true,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const {owner,token} = await app.store.identity();
  const grant = await app.store.rememberTV(owner,{sub:'test-refresh',handle:'tv_test'});
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL,args:['--enable-unsafe-swiftshader']});
  const page = await browser.newPage({viewport:{width:480,height:270}});
  await page.addInitScript(({token,grant})=>{
    const nativeURL = Object.getOwnPropertyDescriptor(WebSocket.prototype,'url').get;
    Object.defineProperty(WebSocket.prototype,'url',{get(){
      const url = new URL(nativeURL.call(this));
      return url.host===location.host ? 'wss://rax.ac'+url.pathname : url.href;
    }});
    if (sessionStorage.seeded) return;
    sessionStorage.seeded='yes';
    localStorage.setItem('rax-owner',token);
    localStorage.setItem('rax:tv-grant',grant);
  },{token,grant});
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?console=ff1&debug');
  const seated = ()=>page.waitForFunction(()=>window.rax?.state().you.handle==='tv_test' && window.rax.state().you.seated);
  await seated();
  await page.reload();
  await seated();
  await page.evaluate(()=>localStorage.clear());
  await page.reload();
  await seated();
  await app.store.forgetTV(owner,grant);
  await page.reload();
  await page.waitForFunction(()=>window.raxDebug?.().guestCodeReady && !sessionStorage.getItem('rax:tv-profile'));
  assert.equal(await page.evaluate(()=>localStorage.getItem('rax:tv-grant')),null);
  console.log('FF1 refresh, tab recovery and revocation passed.');
} finally {
  await browser?.close();
  await app.close();
}
