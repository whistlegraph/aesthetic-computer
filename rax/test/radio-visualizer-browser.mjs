// node rax/test/radio-visualizer-browser.mjs
// Serve a stereo MP3 through Rax's actual station relay and Web Audio graph.
// RAX_LIVE_RADIO_TEST=1 uses the public stations instead of the test tones.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { createServer } from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { POOL_PANEL } from '../bowl-walk.mjs';
import { panelAxes } from '../panel.mjs';

const live = process.env.RAX_LIVE_RADIO_TEST === '1';
const capture = process.env.ART_CAPTURE;
let source;
if (live) process.env.AC_RADIO_ORIGIN = 'https://aesthetic.computer';
else {
  // At 128 kbps, 48 kHz, 80 MPEG frames of 384 bytes last 1.92 s. A pulsing low note on the left
  // and a louder, higher one on the right make swapping channels visible.
  const tones = execFileSync('ffmpeg', ['-loglevel','error','-f','lavfi','-i',
    'aevalsrc=(0.12+0.08*sin(2*PI*2*t))*sin(2*PI*150*t)|(0.44+0.16*sin(2*PI*0.7*t))*sin(2*PI*870*t):s=48000',
    '-frames:a','80','-c:a','libmp3lame','-b:a','128k','-id3v2_version','0','-write_xing','0','-f','mp3','-']).subarray(0, 80*384);
  source = createServer((req,res) => {
    if (!req.url.startsWith('/api/radio-live/')) return res.writeHead(404).end();
    res.writeHead(200, {'Content-Type':'audio/mpeg'});
    res.write(tones);
    const timer = setInterval(()=>res.write(tones),1920);
    res.on('close',()=>clearInterval(timer));
  });
  source.listen(0,'127.0.0.1');
  await once(source,'listening');
  process.env.AC_RADIO_ORIGIN = 'http://127.0.0.1:'+source.address().port;
}
delete process.env.OPENAI_API_KEY; // no translation service or delayed feed
const stateDir = await mkdtemp(join(tmpdir(),'rax-viz-'));
const app = createRaxServer({stateDir, guests:false, listHandles:async()=>[]});
const errors = [], requests = [];
let browser, page;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  // Software GL can miss the live MP3 deadlines. Use Rax's canvas path
  // in headless Chromium, or set RAX_CHROME_CHANNEL=chrome for GPU rendering.
  const channel = process.env.RAX_CHROME_CHANNEL || undefined;
  const args = channel ? ['--use-angle=gl','--ignore-gpu-blocklist'] : ['--disable-webgl'];
  browser = await chromium.launch({channel,args:[...args,'--autoplay-policy=no-user-gesture-required']});
  page = await browser.newPage({viewport:{width:720,height:480}, reducedMotion:'no-preference'});
  await page.addInitScript(()=>{
    window.micRequests = 0;
    if (navigator.mediaDevices) navigator.mediaDevices.getUserMedia = async constraints=>{
      if (constraints.audio) window.micRequests++;
      throw new DOMException('No microphone in this test', 'NotAllowedError');
    };
  });
  page.on('pageerror', e=>errors.push(e.message));
  page.on('request', r=>{
    if (/kidlisp-source|store-kidlisp/.test(r.url())) requests.push(r.url());
  });
  await page.route('**/film/stage.mjs*', route=>route.fulfill({
    contentType:'application/javascript', body:'export const stage = () => ({camera(){return window.testEye},frame(){}});'
  }));
  await page.route('**/radio-now/*', route=>route.fulfill({json:{title:'Radio test'}}));
  await page.route('**/api/mime?*', route=>route.abort());
  await page.route(/\/prompt:noglaze(\?[^/]*)?$/, route=>route.fulfill({contentType:'text/html',body:'<body>Prompt</body>'}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&film&room='+STAGE);
  await page.waitForFunction(()=>window.raxDebug?.().tick > 5 && raxDebug().poolSurface === 'stone');
  await page.evaluate(()=>raxSfx.wake());
  const preference = () => page.evaluate(async()=>{
    const {radioVisualizer} = await import('/radio-visualizer.mjs');
    return radioVisualizer().enabled;
  });
  await page.emulateMedia({reducedMotion:'reduce'});
  assert.equal(await preference(),false);
  await page.emulateMedia({reducedMotion:'no-preference'});
  assert.equal(await preference(),true);
  const {x,y,z,cols,rows,w,h} = POOL_PANEL, {across,up} = panelAxes(POOL_PANEL);
  async function aim(col,row) {
    const [px,py,pz] = [x,y,z].map((v,i)=>v+(.5-col/cols)*w*across[i]+(.5-row/rows)*h*up[i]);
    const point = {x:px-2,y:py,z:pz,yaw:90,pitch:0};
    await page.evaluate(point=>{
      window.testEye = point;
      raxLook(point);
    },point);
    await page.waitForFunction(([col,row])=>{
      const s = raxDebug();
      return s.focus === 'panel:pool-panel' && Math.abs(s.poolCursor?.x-col)<2 && Math.abs(s.poolCursor?.y-row)<2;
    },[col,row]);
    // A film camera starts reporting its position after the join timeout.
    const near = () => [...app.rooms.get(STAGE).sessions.values()].some(m =>
      m.look && Math.abs(m.look.x-point.x)<.15 && Math.abs(m.look.z-point.z)<.15);
    for (let i=0; !near() && i<160; i++) await page.waitForTimeout(100);
    assert(near(), 'the server received the drone position at the panel');
  }
  const shot = async name=>{ if (capture) await page.screenshot({path:capture+'.'+name+'.png'}); };
  async function toggle(state) {
    await aim(166,164);
    await page.keyboard.press('Enter');
    await page.waitForFunction(state=>localStorage.getItem('rax:pool-visualizer') === state,state);
    assert.equal(await preference(),state === 'on');
  }
  const stations = [[86,98,'kpbj'],[86,128,'r8dio'],[86,68,'ac']];
  for (const [col,row,id] of stations) {
    await aim(col,row);
    if (await page.evaluate(()=>raxDebug().poolSurface === 'stone')) await page.keyboard.press('Enter');
    await page.waitForFunction(()=>raxDebug().poolSurface === 'radio');
    await page.keyboard.press('Enter');
    await page.waitForFunction(id=>{
      const on = raxSfx.radios?.get('tower');
      return on?.channel.id === id && on.scope?.audible;
    }, id);
    if (id === 'ac') {
      await page.keyboard.press('f');
      await page.evaluate(()=>{ window.testEye = null; });
      await page.waitForFunction(()=>raxDebug().dock?.t === 1);
      await shot('controls');
    }
    assert.equal(await page.evaluate(()=>raxDebug().poolSurface),'radio');
    await page.waitForFunction(()=>raxDebug().poolSurface === 'visualizer');
    const first = await page.evaluate(()=>raxDebug().poolFrame);
    await page.waitForFunction(first=>raxDebug().poolFrame >= first+32, first);
    await page.waitForTimeout(1050);
    await page.waitForFunction(()=>raxSfx.radios.get('tower')?.scope?.audible);
    assert.equal(await page.evaluate(()=>raxDebug().poolSurface),'visualizer');
    await shot(id);
    const levels = await page.evaluate(async()=>{
      const {radioAnalyzer} = await import('/radio-visualizer.mjs');
      const {createKidLispScreen} = await import('/ac/lib/kidlisp-screen.mjs');
      const on = raxSfx.radios.get('tower');
      const data = radioAnalyzer(on.meter)(on.scope, performance.now());
      // @jeffrey's $2rv as published, https://aesthetic.computer/$2rv
      const screen = await createKidLispScreen('c0, ink c3, box 0 0 4 (* amp h)\nscroll 1',
        {width:64,height:64,logical:64});
      screen.sim(data);
      const pixels = screen.step();
      let height = 0;
      for (let y=0; y<64; y++) if (pixels[y*64*4+1]) height++;
      return {...data,height};
    });
    console.log(id, 'amp', levels.amp.toFixed(3), '→', levels.height, 'pixels');
    assert(levels.amp > 0 && Math.abs(levels.height-levels.amp*64) <= 1);
    if (!live) assert(levels.rightAmp > levels.leftAmp && levels.bass > levels.treble);
    await page.keyboard.press('Enter');
    await page.waitForFunction(()=>raxDebug().poolSurface === 'radio');
    if (id === 'kpbj') {
      await toggle('off');
      await shot('off');
      await page.waitForTimeout(9300);
      assert.equal(await page.evaluate(()=>raxDebug().poolSurface),'radio');
      await toggle('on');
      await page.waitForFunction(()=>raxDebug().poolSurface === 'visualizer',null,{timeout:4000});
      // Cross the panel to a different station. Only the press may wake it.
      await aim(86,128);
      const frame = await page.evaluate(()=>raxDebug().poolFrame);
      await page.waitForFunction(n=>raxDebug().poolFrame >= n+3,frame);
      assert.equal(await page.evaluate(()=>raxDebug().poolSurface),'visualizer');
      await page.keyboard.press('Enter');
      await page.waitForFunction(()=>raxDebug().poolSurface === 'radio');
    }
    assert.equal(await page.evaluate(()=>raxSfx.radios.get('tower')?.channel.id),id,'wake without tuning');
  }
  await page.keyboard.press('Escape');
  await page.waitForFunction(()=>!raxDebug().dock);
  await aim(86,98);
  await page.waitForFunction(()=>raxDebug().poolSurface === 'stone',null,{timeout:13000});
  const asleep = await page.evaluate(()=>raxDebug().poolFrame);
  await page.waitForFunction(frame=>raxDebug().poolFrame >= frame+3,asleep);
  await shot('asleep');
  assert.equal(await page.evaluate(()=>raxSfx.radios.get('tower')?.channel.id),'ac');
  assert.ok(await page.evaluate(()=>raxSfx.radios.get('tower')?.scope?.audible),'music continues behind the stone');
  await page.emulateMedia({reducedMotion:'reduce'});
  await page.waitForTimeout(300);
  const still = await page.evaluate(()=>raxDebug().poolFrame);
  await page.waitForTimeout(480);
  assert.equal(await page.evaluate(()=>raxDebug().poolFrame),still,'reduced motion holds the stone still');
  await page.emulateMedia({reducedMotion:'no-preference'});
  await page.waitForFunction(frame=>raxDebug().poolFrame > frame,still);
  assert.equal(await page.evaluate(()=>window.micRequests),0);
  assert.deepEqual(requests,[]);
  assert.deepEqual(errors,[]);
  console.log('All three stations drove KidLisp and woke without retuning. The sleeping radio stayed audible and respected reduced motion.');
} catch (error) {
  console.error(errors, await page?.evaluate(()=>{
    const s = window.raxDebug?.(), on = window.raxSfx?.radios?.get('tower');
    return {focus:s?.focus,eye:s?.origin,surface:s?.poolSurface,station:on?.channel.id,playing:on?.playing,audible:on?.scope?.audible};
  }).catch(()=>{}));
  if (capture) await page?.screenshot({path:capture+'.failed.png'}).catch(()=>{});
  throw error;
} finally {
  await browser?.close();
  await app.close();
  source?.close();
  source?.closeAllConnections();
  await rm(stateDir,{recursive:true,force:true});
}
