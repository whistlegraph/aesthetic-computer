// A real console guest using one standard controller and a local pairing code.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync, writeFileSync } from 'node:fs';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { joinCode } from '../hud.mjs';
import { ErrorCorrectLevel } from '../qr.mjs';
import { PAIR_URL } from '../pair-desk.mjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({guests:false,oneRoom:true,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({channel:existsSync('/Applications/Google Chrome.app')?'chrome':undefined,
    args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',
      ...(process.env.RAX_TITLE_GPU ? ['--enable-unsafe-webgpu','--use-angle=vulkan','--enable-features=Vulkan','--disable-vulkan-surface','--use-vulkan=swiftshader'] : [])]});
  const page = await browser.newPage({viewport:{width:640,height:360}});
  const errors=[];
  let cells;
  page.on('websocket', socket => socket.on('framereceived', ({payload}) => {
    if (typeof payload !== 'string' || !payload.includes('"pair"')) return;
    const message = JSON.parse(payload);
    if (message.type === 'pair' && message.code) cells = joinCode(PAIR_URL + message.code, ErrorCorrectLevel.L);
  }));
  page.on('pageerror',e=>errors.push(e.message));
  if (process.env.RAX_TITLE_CAPTURE) page.on('console',m=>{
    if (/rax frame|validation error|invalid shader|invalid render|invalid texture|invalid commandbuffer/i.test(m.text())) errors.push(m.text().slice(0,600));
  });
  // Let the headless software adapter exercise the FF1 WebGPU path.
  if (process.env.RAX_TITLE_GPU) await page.addInitScript(()=>{
    Object.defineProperties(GPUAdapter.prototype,{
      info:{get:()=>({})},isFallbackAdapter:{get:()=>false},
    });
  });
  await page.addInitScript(()=>{
    if (window !== top) return;
    localStorage.setItem('rax:pad-lock','on');
    window.pad={connected:false,id:'Xbox Wireless Controller',index:0,mapping:'standard',
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>pad.connected?[pad]:[]});
  });
  // Hold the game module so even a fast browser shows its loading surface.
  const entry = 'http://127.0.0.1:'+app.server.address().port+'/?console=ff1&debug&grain=0';
  const cdp = await page.context().newCDPSession(page);
  const firstPaint = async reload=>{
    let resume;
    const held = new Promise(resolve=>{ resume=resolve; });
    await page.route('**/client.mjs*',async route=>{ await held; await route.continue(); },{times:1});
    if (reload) await page.reload({waitUntil:'commit'});
    else await page.goto(entry,{waitUntil:'commit'});
    try {
      await page.waitForSelector('html.rax-boot #game');
      // Playwright waits for fonts, which need the blocked module to finish.
      const {data} = await cdp.send('Page.captureScreenshot',{format:'png'});
      const boot = PNG.sync.read(Buffer.from(data,'base64'));
      assert.ok(boot.data.every((value,i)=>i%4===3 || value<40),'dark loading frame');
    } finally { resume(); }
  };
  await firstPaint(false);
  const waitFor = mode=>page.waitForFunction(mode=>{
    const d = window.raxDebug?.();
    return d?.watchOnly && d.guestLogin===mode && d.guestCodeReady;
  },mode,{timeout:15000});
  await waitFor('title');
  await page.waitForFunction(()=>document.documentElement.classList.contains('rax-ready'));
  // FF1 identifies the screen even before the browser reports a pad.
  assert.equal(await page.evaluate(()=>document.querySelector('#game').raxStats.tvMode),true);
  await page.waitForFunction(()=>document.querySelector('#rax-tv-status-description')?.textContent.includes('TV mode'));
  await firstPaint(true);
  await page.evaluate(()=>{pad.connected=true;});
  await waitFor('title');
  await page.waitForFunction(()=>document.documentElement.classList.contains('rax-ready'));
  // A display shortcut still works over the guest title without entering the room.
  const engine = await page.evaluate(()=>document.querySelector('#game').raxStats.backend);
  console.log('Guest title renderer:',engine);
  if (process.env.RAX_TITLE_GPU) assert.equal(engine,'webgpu');
  if (engine==='webgpu') {
    // Software WebGPU can take longer than the double-tap interval per frame.
    if (process.env.RAX_TITLE_GPU) await page.keyboard.press('Shift+p');
    else await page.evaluate(async()=>{
      for (const pressed of [true,false,true,false]) {
        Object.assign(pad.buttons[8],{pressed,value:Number(pressed)});
        await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
      }
    });
    const glass = on=>page.waitForFunction(on=>document.querySelector('#game').raxStats?.worldGlass===on,on);
    await glass(false);
    await page.keyboard.press('Shift+p');
    await glass(true);
    await waitFor('title');
  }
  const checkCode = async mode => {
    const {grid, hudRegions} = await page.evaluate(() => {
      const {grid, hudRegions} = document.querySelector('#game').raxStats;
      return {grid, hudRegions};
    });
    const codes = hudRegions.filter(r=>r.id === 'pair');
    assert.equal(codes.length,1, 'one sign-in code per view');
    const sign = hudRegions.find(r=>r.id === 'guest-title');
    assert.equal(!!sign,mode==='title');
    if (mode !== 'title') return;
    assert.match(await page.locator('#game').getAttribute('aria-label'), /Scan the code under RAX.*Press Enter to enlarge/);
    const qr = codes[0];
    assert.equal(qr.parent,sign.id);
    assert.ok(qr.y > sign.y + sign.h*.2 && qr.y + qr.h < sign.y + sign.h);
    assert.ok(Math.abs(qr.x+qr.w/2-grid.width/2)<=1 && qr.w===qr.h && qr.w>grid.height/3);
    assert.ok(!hudRegions.some(r=>r.id==='guest-title-hint' || r.id==='invite'));
    assert.ok(cells, 'the local room sent the code being drawn');
    const pitch = qr.w / (cells.length + 8);
    assert.ok(Number.isInteger(pitch));
    const box = await page.locator('#game').boundingBox();
    const capture = process.env.RAX_TITLE_CAPTURE;
    // In headless Chromium a software WebGPU adapter can present a black
    // compositor frame. Read the FF1 display canvas on the same animation frame.
    const pixels = process.env.RAX_TITLE_GPU ? Buffer.from(await page.evaluate(()=>new Promise(resolve=>{
      requestAnimationFrame(()=>{
        const source=document.querySelector('canvas[data-rax-display]');
        const copy=document.createElement('canvas');
        copy.width=innerWidth; copy.height=innerHeight;
        const ctx=copy.getContext('2d');
        ctx.imageSmoothingEnabled=false;
        ctx.drawImage(source,0,0,copy.width,copy.height);
        resolve(copy.toDataURL().split(',')[1]);
      });
    })),'base64') : await page.screenshot();
    if (capture) writeFileSync(capture+'title.png',pixels);
    const shot = PNG.sync.read(pixels);
    for (let row=-4;row<cells.length+4;row++) for (let col=-4;col<cells.length+4;col++) {
      const x = Math.floor(box.x+(qr.x+(col+4.5)*pitch)*box.width/grid.width);
      const y = Math.floor(box.y+(qr.y+(row+4.5)*pitch)*box.height/grid.height);
      const i = 4*(y*shot.width+x);
      const light = (shot.data[i]+shot.data[i+1]+shot.data[i+2])/3;
      assert.ok(cells[row]?.[col] ? light<40 : light>215, 'fixed QR or quiet zone at '+[col,row]);
    }
  };
  const checkTitle = async mode=>{
    await page.evaluate(async()=>{
      raxStatsPanel(true);
      for (const b of [3,4,5,7,14,15]) Object.assign(pad.buttons[b],{pressed:true,value:1});
      pad.axes[2]=.85;
      await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
      for (const b of pad.buttons) Object.assign(b,{pressed:false,value:0});
      pad.axes[2]=0;
    });
    await page.keyboard.press('BracketRight');
    await page.keyboard.press('v');
    await page.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve))));
    const state=await page.evaluate(()=>{
      const {lock,dock,guestLogin}=raxDebug();
      const regions=document.querySelector('#game').raxStats.hudRegions;
      return [guestLogin,lock,dock,localStorage.getItem('rax:pad-lock'),
        regions.filter(r=>['target-hint','target-navigation','controls','guest-view'].includes(r.id)).length];
    });
    assert.deepEqual(state,[mode,null,null,'on',0]);
    await checkCode(mode);
    await page.evaluate(()=>raxStatsPanel(false));
    await page.waitForFunction(()=>!document.querySelector('#game').raxStats.hudRegions);
  };
  // Wait for the pad to be polled before checking the title, including on release.
  for (const pressed of [true,false]) {
    const mode = await page.evaluate(async pressed=>{
      Object.assign(pad.buttons[0],{pressed,value:Number(pressed)});
      await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
      return raxDebug().guestLogin;
    },pressed);
    assert.equal(mode,'title');
  }
  await checkTitle('title');
  for(const [mode,b] of [['scan','Enter'],['title',1],['watch',1],['scan',0]]) {
    if (b==='Enter') {
      await page.keyboard.press(b);
      await waitFor(mode);
    } else {
      await page.evaluate(i=>Object.assign(pad.buttons[i],{pressed:true,value:1}),b);
      await waitFor(mode);
      await page.evaluate(i=>Object.assign(pad.buttons[i],{pressed:false,value:0}),b);
      await page.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve))));
    }
    if (mode!=='watch') await checkTitle(mode);
    else {
      await page.evaluate(()=>raxStatsPanel(true));
      await page.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='guest-view'));
      await page.evaluate(()=>raxStatsPanel(false));
      await page.evaluate(async()=>{
        for (const pressed of [true,false]) {
          Object.assign(pad.buttons[3],{pressed,value:Number(pressed)});
          await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
        }
      });
      await page.waitForFunction(()=>raxDebug().guestMode==='overview' && !raxDebug().locked);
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
