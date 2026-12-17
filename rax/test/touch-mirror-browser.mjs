// Same account on two screens, with the phone inside the iOS app's prompt.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium, devices } from 'playwright';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { STAGE, PROTOCOL } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-touch-mirror-'));
const app = createRaxServer({stateDir, prefix:'/rax', guests:true, oneRoom:true,
  listHandles:async()=>['jeffrey'], verifyIdentity:async handle=>({handle,sub:'test:'+handle})});
let browser, other;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({args:['--enable-unsafe-swiftshader']});
  const page = await browser.newPage({...devices['iPhone 13'],userAgent:'Aesthetic'});
  const errors = [];
  page.on('pageerror',e=>{ errors.push(e.message); console.error(e); });
  await page.route('http://' + host + '/prompt', route=>route.fulfill({contentType:'text/html',body:`
    <meta name="viewport" content="width=device-width,initial-scale=1">
    <style>body { margin:0 } iframe { width:100%; height:100vh; border:0; display:block }</style>
    <script>
      window.acTOKEN='jeffrey';
      localStorage.setItem('rax-hands','pad');
      window.webkit={messageHandlers:{iOSApp:{postMessage(){}}}};
      onmessage=({data})=>{
        if (data.type==='rax:sheet:hello') frames[0].postMessage({type:'rax:sheet',open:true,phase:'opened',
          grid:{pixel:2,left:0,top:0,width:innerWidth/2,height:innerHeight/2}},location.origin);
      };
    </script>
    <iframe src="/rax/?debug&embed=prompt"></iframe>`}));
  await page.goto('http://' + host + '/prompt');
  const game = page.frames().find(f=>f.url().includes('embed=prompt'));
  const ready = () => game.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().touchButtons.some(b=>b.name==='jump'));
  await ready();
  await game.evaluate(()=>raxStatsPanel(true));
  const seat = await game.evaluate(()=>raxDebug().seat);
  other = new WebSocket('ws://'+host+'/rax/play?room='+STAGE+'&protocol='+PROTOCOL,{headers:{authorization:'Bearer jeffrey'}});
  await once(other,'open');
  await game.waitForFunction(()=>document.body.classList.contains('body-mirror') &&
    document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='mirror-view'));
  const capture = async name=>{
    if (process.env.RAX_TOUCH_CAPTURE) await page.screenshot({path:join(process.env.RAX_TOUCH_CAPTURE,name+'.png'),scale:'css'});
  };
  const state = await game.evaluate(()=>{
    const {zoomStage,hudRegions}=document.querySelector('#game').raxStats;
    return {filter:getComputedStyle(document.body).filter,buttons:raxDebug().touchButtons,zoomStage,
      mic:hudRegions.some(r=>r.id==='profile-mic')};
  });
  assert.equal(state.filter,'none');
  assert.equal(state.zoomStage,undefined);
  assert.equal(state.mic,false);
  assert.deepEqual(state.buttons.map(b=>b.name),['play here']);
  await game.evaluate(()=>raxStatsPanel(false));
  await game.waitForFunction(()=>!document.querySelector('#game').raxStats.hudRegions);
  await capture('mirror');
  const [b] = state.buttons;
  const x = b.x+b.w/2, y = b.y+b.h/2;
  const cdp = await page.context().newCDPSession(page);
  await cdp.send('Input.dispatchTouchEvent',{type:'touchStart',touchPoints:[{x,y}]});
  await cdp.send('Input.dispatchTouchEvent',{type:'touchCancel',touchPoints:[]});
  await game.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(()=>resolve()))));
  assert.equal(await game.evaluate(()=>raxDebug().seat),-1);
  await page.touchscreen.tap(x,y);
  await ready();
  await game.waitForFunction(()=>!document.body.classList.contains('body-mirror'));
  assert.equal(await game.evaluate(()=>raxDebug().seat),seat);
  assert.ok(await game.evaluate(()=>raxDebug().touchButtons.some(b=>b.name==='duck')));
  await capture('playing');
  const yaw = await game.evaluate(()=>raxDebug().yaw);
  await cdp.send('Input.dispatchTouchEvent',{type:'touchStart',touchPoints:[{x:90,y:400}]});
  await cdp.send('Input.dispatchTouchEvent',{type:'touchMove',touchPoints:[{x:290,y:400}]});
  await game.waitForFunction(start=>Math.abs((raxDebug().yaw-start+540)%360-180)>60,yaw,{timeout:5000});
  assert.equal(await game.locator('#rax-touch-look').count(),0);
  await capture('looking');
  await cdp.send('Input.dispatchTouchEvent',{type:'touchEnd',touchPoints:[]});
  assert.deepEqual(errors,[]);
  console.log('The iPhone mirror showed Play here and returned the same player with Jump and Duck.');
} finally {
  other?.terminate();
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
