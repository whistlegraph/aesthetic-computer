// A real console guest using one standard controller and a local pairing code.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({guests:false,oneRoom:true,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({channel:existsSync('/Applications/Google Chrome.app')?'chrome':undefined,
    args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:640,height:360}});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  await page.addInitScript(()=>{
    window.pad={connected:true,id:'Xbox Wireless Controller',index:0,mapping:'standard',
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
  });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?console=ff1&debug&grain=0');
  const waitFor = mode=>page.waitForFunction(mode=>{
    const d = window.raxDebug?.();
    return d?.watchOnly && d.guestLogin===mode && d.guestCodeReady;
  },mode,{timeout:15000});
  await waitFor('title');
  for(const [mode,b] of [['title',-1],['scan',0],['title',1],['watch',1],['scan',0]]) {
    if (b>=0) {
      await page.evaluate(i=>Object.assign(pad.buttons[i],{pressed:true,value:1}),b);
      await waitFor(mode);
      await page.evaluate(i=>Object.assign(pad.buttons[i],{pressed:false,value:0}),b);
      await page.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve))));
    }
    if(process.env.RAX_TITLE_CAPTURE) await page.screenshot({path:process.env.RAX_TITLE_CAPTURE+mode+'.png'});
    assert.equal(await page.evaluate(()=>raxDebug().seat),-1);
  }
  await page.route('**/prompt*',route=>route.fulfill({contentType:'text/html',body:'<body>Prompt</body>'}));
  await page.evaluate(()=>{
    window.dings=0;
    window.pans=[];
    const pan=AudioContext.prototype.createStereoPanner;
    AudioContext.prototype.createStereoPanner=function(){
      const node=pan.call(this);
      pans.push(node);
      return node;
    };
    const ding=raxSfx.promptDing.bind(raxSfx);
    raxSfx.promptDing=()=>{ dings++; ding(); };
    Object.assign(pad.buttons[9],{pressed:true,value:1});
  });
  await page.waitForFunction(()=>raxDebug().startProgress>.18 && raxDebug().startProgress<1);
  if(process.env.RAX_TITLE_CAPTURE) await page.screenshot({path:process.env.RAX_TITLE_CAPTURE+'hold.png'});
  await page.waitForFunction(()=>history.state?.raxPrompt);
  assert.equal(await page.evaluate(()=>dings),1);
  assert.ok(await page.evaluate(()=>pans.some(node=>node.pan.value<-.8)));
  await page.evaluate(()=>Object.assign(pad.buttons[9],{pressed:false,value:0}));
  assert.deepEqual(errors,[]);
  console.log('Golden eye title, scan, back, watch and reopen passed.');
} finally {
  await browser?.close();
  await app.close();
}
