// A real console guest using one standard controller and a local pairing code.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync, writeFileSync } from 'node:fs';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import WebSocket from 'ws';
import { CFG, PROTOCOL, STAGE, spawn } from '../world.mjs';
import { joinCode } from '../hud.mjs';
import { ErrorCorrectLevel } from '../qr.mjs';
import { PAIR_URL } from '../pair-desk.mjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({guests:false,guestPlay:true,oneRoom:true,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const channel = process.env.RAX_CHROME_CHANNEL;
  browser = await chromium.launch({channel:channel || (existsSync('/Applications/Google Chrome.app')?'chrome':undefined),
    args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',
      ...(channel && process.platform==='linux' && !process.env.RAX_TITLE_GPU ? ['--enable-gpu','--use-angle=gl'] : []),
      ...(process.env.RAX_TITLE_GPU ? ['--enable-unsafe-webgpu','--use-angle=vulkan','--enable-features=Vulkan','--disable-vulkan-surface','--use-vulkan=swiftshader'] : [])]});
  const page = await browser.newPage({viewport:{width:640,height:360}});
  // Reading every module of both codes on a software adapter can take
  // several laps. Exercise the steady title first, then the moving one.
  await page.emulateMedia({reducedMotion:'reduce'});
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
    window.pad={connected:sessionStorage.getItem('test-pad')==='on',id:'Xbox Wireless Controller',index:0,mapping:'standard',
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
      // Give Chrome a painted loading frame before asking the compositor for it.
      await page.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve))));
      const {data} = await cdp.send('Page.captureScreenshot',{format:'png'});
      const boot = PNG.sync.read(Buffer.from(data,'base64'));
      assert.ok(boot.data.every((value,i)=>i%4===3 || value<40),'dark loading frame');
    } finally { resume(); }
  };
  await firstPaint(false);
  const waitForTitle = ()=>page.waitForFunction(()=>{
    const d = window.raxDebug?.();
    return d?.watchOnly && d.guestLogin==='title' && d.guestCodeReady;
  },null,{timeout:45000});
  await waitForTitle();
  await page.waitForFunction(()=>document.documentElement.classList.contains('rax-ready'));
  // FF1 identifies the screen even before the browser reports a pad.
  assert.equal(await page.evaluate(()=>document.querySelector('#game').raxStats.tvMode),true);
  await page.waitForFunction(()=>document.querySelector('#rax-tv-status-description')?.textContent.includes('TV mode'));
  const steamSwitch = page.locator('#steam-switch');
  await steamSwitch.waitFor({state:'visible'});
  const withoutPad = await steamSwitch.boundingBox();
  assert.ok(withoutPad);
  await firstPaint(true);
  await page.evaluate(()=>{pad.connected=true;});
  await waitForTitle();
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
    await waitForTitle();
  }
  let footer;
  const checkCode = async (name='title',steam=false,following=false) => {
    const expected = steam ? joinCode('https://rax.ac/steam',ErrorCorrectLevel.L) : cells;
    const {grid, hudRegions, hudInset} = await page.evaluate(() => {
      const {grid, hudRegions, hudInset} = document.querySelector('#game').raxStats;
      return {grid, hudRegions, hudInset};
    });
    const codes = hudRegions.filter(r=>r.id === 'pair' || r.id === 'steam-qr');
    assert.equal(codes.length,1, 'one scannable code per view');
    assert.equal(codes[0].id,steam?'steam-qr':'pair');
    const control = hudRegions.find(r=>r.id === 'steam-link');
    const handle = hudRegions.find(r=>r.id === 'handle');
    assert.equal(control.x + control.w,grid.width - hudInset.x);
    assert.equal(control.y + control.h,grid.height - hudInset.y);
    assert.equal(handle.x + 4,hudInset.x);
    assert.equal(handle.y + handle.h,grid.height - hudInset.y);
    assert.deepEqual(await steamSwitch.boundingBox(),withoutPad,'the hit target stays put as a pad connects');
    assert.equal(await steamSwitch.getAttribute('aria-label'),steam ? 'Back to sign-in' : 'Show the raX Steam QR code');
    assert.ok(await page.locator('#steam-link').isHidden());
    const sign = hudRegions.find(r=>r.id === 'guest-title');
    assert.ok(sign, 'the QR stays on the raX title');
    assert.equal(await page.locator('#game').getAttribute('aria-label'), steam ?
      'Scan for raX on Steam. Press B to return to sign-in.' : 'Rax gold eye. Tap Start to play as a guest or scan the code under raX to log in.');
    assert.equal(hudRegions.some(r=>r.id==='guest-start'),!steam);
    const qr = codes[0];
    assert.equal(qr.parent,sign.id);
    const pad = hudRegions.find(r=>r.id==='title-pad');
    assert.ok(pad && pad.x>qr.x+qr.w && pad.y>grid.height/2);
    assert.ok(pad.y+pad.h < control.y);
    footer ??= {handle,control,pad};
    assert.deepEqual({handle,control,pad},footer,'switching codes and pressing buttons leave the footer fixed');
    assert.ok(qr.y > sign.y + sign.h*.2 && qr.y + qr.h < sign.y + sign.h);
    assert.equal(qr.w,qr.h);
    if (following) {
      assert.equal(sign.x,hudInset.x);
      assert.ok(sign.y<grid.height/5 && sign.x+sign.w<grid.width/3);
      assert.ok(qr.w>=grid.height/4 && qr.w<grid.height/3);
      const tag = hudRegions.find(r=>r.id==='player-name');
      assert.ok(tag && tag.x>sign.x+sign.w && tag.x<grid.width/2 && tag.x+tag.w>grid.width/2);
    } else assert.ok(Math.abs(qr.x+qr.w/2-grid.width/2)<=1 && qr.w>grid.height/3);
    assert.ok(!hudRegions.some(r=>r.id==='guest-title-hint' || r.id==='invite'));
    assert.ok(cells, 'the local room sent the code being drawn');
    const pitch = qr.w / (expected.length + 8);
    assert.ok(Number.isInteger(pitch));
    const box = await page.locator('#game').boundingBox();
    const capture = process.env.RAX_TITLE_CAPTURE;
    // In headless Chromium a software WebGPU adapter can present a black
    // compositor frame. Read the FF1 display canvas on the same animation frame.
    const pixels = engine==='webgpu' ? Buffer.from(await page.evaluate(()=>new Promise(resolve=>{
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
    if (capture) writeFileSync(capture+name+'.png',pixels);
    const shot = PNG.sync.read(pixels);
    // On a slow software renderer the socket can renew the pairing code
    // during capture. The entire frame must match one complete issued code.
    const candidates = new Set([expected]);
    if (!steam) candidates.add(cells);
    for (let row=-4;row<expected.length+4;row++) for (let col=-4;col<expected.length+4;col++) {
      const x = Math.floor(box.x+(qr.x+(col+4.5)*pitch)*box.width/grid.width);
      const y = Math.floor(box.y+(qr.y+(row+4.5)*pitch)*box.height/grid.height);
      const i = 4*(y*shot.width+x);
      const light = (shot.data[i]+shot.data[i+1]+shot.data[i+2])/3;
      for (const code of candidates) if (!(code[row]?.[col] ? light<40 : light>215)) candidates.delete(code);
      assert.ok(candidates.size, 'fixed QR or quiet zone at '+[col,row]);
    }
  };
  const checkTitle = async ()=>{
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
    assert.deepEqual(state,['title',null,null,'on',0]);
    await checkCode();
    await page.evaluate(()=>raxStatsPanel(false));
    await page.waitForFunction(()=>!document.querySelector('#game').raxStats.hudRegions);
  };
  // Wait for the pad to be polled before checking the title, including on release.
  const pressTitleButton = async button=>{
    for (const pressed of [true,false]) {
      const mode = await page.evaluate(async ({button,pressed})=>{
        Object.assign(pad.buttons[button],{pressed,value:Number(pressed)});
        await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
        return raxDebug().guestLogin;
      },{button,pressed});
      assert.equal(mode,'title');
    }
  };
  await page.evaluate(()=>{
    window.bumps=0;
    const bump=raxSfx.titleBump.bind(raxSfx);
    raxSfx.titleBump=()=>{bumps++; bump();};
  });
  await pressTitleButton(1);
  await pressTitleButton(0);
  await pressTitleButton(11);
  assert.equal(await page.evaluate(()=>bumps),3);
  await page.evaluate(()=>raxStatsPanel(true));
  await pressTitleButton(2);
  await page.waitForFunction(()=>document.querySelector('#game').ariaLabel.startsWith('Scan for raX'));
  await checkCode('steam',true);
  await pressTitleButton(9);
  await pressTitleButton(1);
  await checkCode('restored');
  // A real trial guest in the first seat should get the middle of the TV.
  const match = app.rooms.get(STAGE).match, clock = match.now;
  const params = new URLSearchParams({room:STAGE,protocol:PROTOCOL,stay:'1',trial:'1'});
  const walker = new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?'+params);
  try {
    await once(walker,'open');
    await page.waitForFunction(()=>raxDebug().ghostOf===0);
    match.now = ()=>Date.UTC(2026,11,13);
    const guest = match.seats[0];
    guest.player = {...spawn(0,guest.player.life+1,match.half),x:3.5,y:CFG.eyeHeight,z:-6.5,onGround:true,skyEntry:false};
    walker.send(JSON.stringify({type:'input',in:STAGE,commands:[{seq:1,fwd:.5,right:0,yaw:0,pitch:0,buttons:0}]}));
    await page.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions.some(r=>r.id==='player-name'));
    await checkCode('walking',false,true);
    await pressTitleButton(2);
    await checkCode('walking-steam',true);
    await pressTitleButton(1);
    await checkCode('walking-restored',false,true);
    if (process.env.RAX_TITLE_ATTRACT) {
      await page.emulateMedia({reducedMotion:'no-preference'});
      for (const kind of ['follow','pov']) {
        await page.waitForFunction(kind=>raxDebug().attract===kind,kind);
        const watching = await page.evaluate(()=>{
          const {watchOnly,seat,guestLogin,ghostOf}=raxDebug();
          const regions=document.querySelector('#game').raxStats.hudRegions;
          return [watchOnly,seat,guestLogin,ghostOf,regions.some(r=>['guest-title','pair','title-pad','steam-link'].includes(r.id))];
        });
        assert.deepEqual(watching,[true,-1,null,0,false]);
        assert.ok(await steamSwitch.isHidden());
      }
      await page.evaluate(()=>{pad.axes[0]=.7;});
      await waitForTitle();
      await page.evaluate(()=>{pad.axes[0]=0;});
      await checkCode('awake',false,true);
      await page.emulateMedia({reducedMotion:'reduce'});
    }
  } finally {
    walker.terminate();
    match.now = clock;
  }
  await page.waitForFunction(()=>raxDebug().ghostOf===-1);
  await checkCode('alone');
  await page.locator('#steam-switch').click();
  await page.waitForFunction(()=>document.querySelector('#game').ariaLabel.startsWith('Scan for raX'));
  await page.keyboard.press('x');
  await page.waitForFunction(()=>document.querySelector('#game').ariaLabel.startsWith('Rax gold eye'));
  assert.equal(page.context().pages().length,1, 'TV stays on the same page');
  await checkTitle();
  await page.evaluate(()=>{
    for (const b of [10,11]) Object.assign(pad.buttons[b],{pressed:true,value:1});
  });
  await page.waitForFunction(()=>localStorage.getItem('ac:fps-hud')==='1');
  await page.evaluate(()=>{
    for (const b of [10,11]) Object.assign(pad.buttons[b],{pressed:false,value:0});
    pad.axes=[.7,-.7,-.7,.7];
    for (const b of [0,4,7,13]) Object.assign(pad.buttons[b],{pressed:true,value:1});
  });
  await page.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve))));
  await checkCode('pressed');
  await page.evaluate(()=>{
    pad.axes.fill(0);
    for (const b of pad.buttons) Object.assign(b,{pressed:false,value:0});
    raxStatsPanel(false);
  });
  // Remotes can send Enter for the same button as gamepad A.
  for (const key of ['Enter','NumpadEnter','Backspace']) {
    await page.keyboard.press(key);
    await pressTitleButton(0);
  }
  await pressTitleButton(1);
  await pressTitleButton(0);
  await checkTitle();
  assert.equal(await page.evaluate(()=>raxDebug().seat),-1);
  const origin=app.rooms.get(STAGE);
  const screen=[...origin.sessions.values()].find(m=>m.ff1);
  const buttons = (down,...indices)=>page.evaluate(async ({down,indices})=>{
    for (const index of indices) Object.assign(pad.buttons[index],{pressed:down,value:Number(down)});
    await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
  },{down,indices});
  for (let round=0;round<2;round++) {
    if (!round) {
      await buttons(true,9);
      assert.equal(await page.evaluate(()=>raxDebug().seat),-1,'Start waits for release');
      await buttons(false,9);
    } else {
      // A browser may first expose a controller on the Start press itself.
      await page.evaluate(async()=>{
        pad.connected=false;
        await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
        pad.connected=true;
        Object.assign(pad.buttons[9],{pressed:true,value:1});
        await new Promise(resolve=>requestAnimationFrame(resolve));
        Object.assign(pad.buttons[9],{pressed:false,value:0});
      });
    }
    await page.waitForFunction(()=>raxDebug().seat>=0 && raxDebug().trial && raxDebug().alive && !raxDebug().watchOnly);
    assert.ok(screen.trial && origin.match.trialGuest(screen.seat));
    assert.equal(await page.evaluate(()=>raxDebug().guestCodeReady),false);
    assert.ok(await steamSwitch.isHidden());
    assert.match(await page.locator('#game').getAttribute('aria-label'),/Hold Back and Start/);
    if (!round && process.env.RAX_TITLE_CAPTURE) await page.screenshot({path:process.env.RAX_TITLE_CAPTURE+'playing.png'});
    const from=await page.evaluate(()=>{pad.axes[1]=-.85; return raxDebug().player;});
    await page.waitForFunction(({x,z})=>Math.hypot(raxDebug().player.x-x,raxDebug().player.z-z)>.1,from);
    await page.evaluate(()=>{pad.axes[1]=0;});
    if (!round) {
      await buttons(true,8,9);
      await buttons(false,9,8);
      assert.ok(screen.trial && screen.seat>=0,'a short chord keeps the body');
    }
    await buttons(true,8,9);
    if (!round && process.env.RAX_TITLE_CAPTURE) {
      await page.waitForTimeout(600);
      await page.screenshot({path:process.env.RAX_TITLE_CAPTURE+'leaving.png'});
    }
    await page.waitForFunction(()=>raxDebug().watchOnly && raxDebug().seat<0 && !raxDebug().trial);
    // Let go of Back first, leaving Start down. Neither release can join again.
    await buttons(false,8);
    await buttons(false,9);
    await waitForTitle();
    assert.ok(origin.sessions.has(screen.ws) && !screen.trial && screen.seat<0);
    assert.equal(origin.match.count,0);
    assert.equal(await page.evaluate(()=>raxDebug().guestMode),'orbit');
    assert.ok(!await page.evaluate(()=>history.state?.raxPrompt));
  }
  await page.route('**/prompt*',route=>route.fulfill({contentType:'text/html',body:'<body>Prompt</body>'}));
  await page.evaluate(()=>{
    window.dings=0;
    window.startDown=performance.now();
    window.pans=[];
    const pan=AudioContext.prototype.createStereoPanner;
    AudioContext.prototype.createStereoPanner=function(){
      const node=pan.call(this);
      pans.push(node);
      return node;
    };
    const ding=raxSfx.promptDing.bind(raxSfx);
    raxSfx.promptDing=()=>{ dings++; window.holdMs=performance.now()-startDown; ding(); };
    Object.assign(pad.buttons[9],{pressed:true,value:1});
  });
  // A software renderer can span the entire hold in one frame.
  await page.waitForFunction(()=>window.dings || (raxDebug().startProgress>.18 && raxDebug().startProgress<1));
  if(process.env.RAX_TITLE_CAPTURE) await page.screenshot({path:process.env.RAX_TITLE_CAPTURE+'hold.png'});
  await page.waitForFunction(()=>history.state?.raxPrompt);
  assert.equal(await page.evaluate(()=>dings),1);
  assert.ok(await page.evaluate(()=>holdMs>=650));
  assert.ok(await page.evaluate(()=>pans.some(node=>node.pan.value<-.8)));
  await page.evaluate(()=>{
    Object.assign(pad.buttons[9],{pressed:false,value:0});
    sessionStorage.setItem('test-pad','on');
  });
  await page.unroute('**/prompt*');
  // A controller present at ordinary web startup also selects the TV title.
  await page.goto(entry.replace('console=ff1&',''));
  await waitForTitle();
  assert.equal(await page.evaluate(()=>raxDebug().seat),-1);
  await buttons(true,9);
  await buttons(false,9);
  await page.waitForFunction(()=>raxDebug().trial && raxDebug().seat>=0);
  await page.evaluate(()=>sessionStorage.removeItem('test-pad'));
  await page.reload();
  await page.waitForFunction(()=>window.raxDebug?.().trial && raxDebug().seat>=0);
  assert.equal(await page.evaluate(()=>document.querySelector('#game').raxStats.tvMode),false);
  assert.deepEqual(errors,[]);
  console.log('Start plays a guest, Back + Start restores the gold eye, and holding Start alone opens Prompt.');
} finally {
  await browser?.close();
  await app.close();
}
