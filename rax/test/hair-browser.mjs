// node rax/test/hair-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({guests:true, listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({args:['--enable-unsafe-webgpu','--enable-unsafe-swiftshader']});
  const page = await browser.newPage();
  page.on('console', m => console.log(m.text()));
  await page.route('**/hair-test', route=>route.fulfill({contentType:'text/html', body:'<body></body>'}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/hair-test');
  const result = await page.evaluate(async () => {
    const {PalHair,hairStyle} = await import('./hair.mjs');
    const adapter = await navigator.gpu.requestAdapter();
    const device = await adapter.requestDevice();
    const errors = [];
    device.onuncapturederror = e => errors.push(e.error.message);
    async function exercise(handle) {
      const h = new PalHair(device, hairStyle(handle));
      await h.ready;
      if (!h.gpu) throw Error('Hair compute pipeline unavailable');
      const p = {x:0,y:1.7,z:0};
      let now = 0;
      async function step(yaw) {
        h.pose(now+=1000/60,1,p,yaw,0,0);
        await h.pending;
        if (!h.gpu || !h.offsets.every(Number.isFinite)) throw Error('Invalid GPU result');
        return h.offsets.slice();
      }
      let rest;
      for(let n=0;n<45;n++) rest = await step(0);
      let turn;
      for(let n=1;n<=9;n++) turn = await step(n*.16);
      let settled;
      for(let n=0;n<90;n++) settled = await step(1.44);
      const max = a => Math.max(...a.map((v,i)=>Math.abs(v-rest[i])));
      const pinned = turn.every((v,i)=>i%(7*4)>=4 || v===0);
      h.destroy();
      return {handle, pinned, bend:max(turn), residual:max(settled)};
    }
    const styles = await Promise.all(['Lenko','fifi','jeffrey'].map(exercise));
    device.destroy();
    return {errors, styles};
  });
  console.log(result);
  assert.deepEqual(result.errors,[]);
  for (const style of result.styles) {
    assert.ok(style.pinned,style.handle);
    assert.ok(style.bend > .015 && style.bend < .15,style.handle);
    assert.ok(style.residual < .004,style.handle);
  }
} finally {
  await browser?.close();
  await app.close();
}
