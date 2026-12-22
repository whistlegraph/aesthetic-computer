// RAX_CHROME_CHANNEL=chrome node rax/test/handle-alert-browser.mjs
// RAX_XVFB=1 RAX_CHROME_CHANNEL=chrome xvfb-run -a node rax/test/handle-alert-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { faceStone } from './stone-player.mjs';
import { OSKIE_PANEL, POOL_PANEL } from '../bowl-walk.mjs';
import { paintScreen } from '../no-paint.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-handle-'));
const app = createRaxServer({stateDir,guests:false,guestPlay:true,oneRoom:true,
  listHandles:async()=>['walker'], resolveHandleColors:async()=>null,
  verifyIdentity:async token=>({sub:'fixture:'+token,handle:token==='walker' ? token : ''})});
const errors = [];
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:'+app.server.address().port;
  const native=process.env.RAX_XVFB==='1';
  const gpu=native ? ['--ozone-platform=x11','--enable-gpu','--enable-features=Vulkan','--use-vulkan=native',
    '--use-angle=vulkan','--enable-unsafe-webgpu','--ignore-gpu-blocklist'] :
    process.env.RAX_CHROME_CHANNEL && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [];
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,headless:!native,
    args:['--enable-unsafe-swiftshader',...gpu,
      '--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  async function visit(token, phone=false) {
    const page=await browser.newPage(phone ? {viewport:{width:390,height:844},isMobile:true,...phoneInput} :
      {viewport:{width:960,height:600}});
    page.on('pageerror',e=>errors.push(e.message));
    await page.route('**/prompt:noglaze*',r=>r.fulfill({contentType:'text/html',body:'<button>Return</button>'}));
    await page.route('https://aesthetic.computer/**',r=>r.fulfill({body:'signup fixture'}));
    await page.addInitScript(token=>{
      if (window!==top) return;
      if (token) window.acTOKEN=token;
      window.RTCPeerConnection=undefined;
      window.sent=[];
      const send=WebSocket.prototype.send;
      WebSocket.prototype.send=function(data) {
        if (typeof data==='string') {
          const {type}=JSON.parse(data);
          if (['screen-focus','tower-station','no-paint-press'].includes(type)) sent.push(type);
        }
        return send.call(this,data);
      };
    },token);
    await page.goto(base+'/?debug&sun=0.42'+(native ? '' : '&gl'));
    await page.waitForFunction(()=>window.raxDebug?.().player && raxDebug().seat>=0 && !raxDebug().orbitMix);
    await page.evaluate(()=>{
      document.querySelector('#game').setAttribute('data-inspect-hud','');
      window.takes=[];
      const speech=raxSfx.speech.bind(raxSfx);
      raxSfx.speech=(buffer, point, options)=>{
        if (!point && options?.spatial===false) takes.push(buffer.duration);
        return speech(buffer,point,options);
      };
    });
    return page;
  }
  const frame = page=>page.evaluate(()=>document.querySelector('#game').raxStats.screenFrame);
  async function aim(page,face) {
    await faceStone(app,page,face);
    const id = face===POOL_PANEL ? 'panel:pool-panel' : face===paintScreen ? 'panel:no-paint' : null;
    await page.waitForFunction(id=>id ? raxDebug().focus===id :
      /^panel:(oskie-panel|rail-|drift-carts-)/.test(raxDebug().focus),id);
  }
  async function centered(page,why) {
    const button=page.getByRole('button',{name:'Get a handle '+why,exact:true});
    await button.waitFor({state:'visible'});
    const {x,y,width,height}=await button.boundingBox();
    const size=page.viewportSize();
    assert.ok(Math.abs(x+width/2-size.width/2)<=1 && Math.abs(y+height/2-size.height/2)<=1);
    assert.ok(height>=44);
    return button;
  }
  const keys=await visit('new-user');
  // A HUD draw after the last shadow turns the bowl's shadow volumes
  // into solid black triangles across the controls.
  await keys.evaluate(async native=>{
    const Host=native ? (await import('./lens-host.mjs')).LensScene3D : (await import('./lens-host-gl.mjs')).LensScene3DGL;
    const present=Host.prototype.present;
    window.shadows={checked:0,invalid:0};
    Host.prototype.present=function(options) {
      if (this.canvas?.id==='game' && options?.shadow?.count && !document.querySelector('#trial-handle').hidden) {
        shadows.checked++;
        const {first,count}=options.shadow;
        if (first+count!==this.scene.triangleCount) shadows.invalid++;
      }
      return present.call(this,options);
    };
  },native);
  await aim(keys,OSKIE_PANEL);
  await keys.mouse.click(480,300);
  await centered(keys,'to play this game');
  await keys.keyboard.press('f');
  await keys.keyboard.press('Enter');
  await keys.waitForFunction(()=>takes.length);
  assert.ok(await keys.evaluate(()=>!raxDebug().dock && !raxDebug().locked && !sent.length &&
    takes.length===1 && takes[0]>.8 && takes[0]<1));
  await keys.keyboard.press('h');
  await keys.locator('#trial-handle[data-opening]').waitFor({state:'visible'});
  await keys.keyboard.press('Escape');
  await keys.waitForTimeout(600);
  assert.ok(await keys.evaluate(()=>raxDebug().sheetOpen && !document.querySelector('#trial-handle[data-opening]')));

  await aim(keys,POOL_PANEL);
  await keys.keyboard.press('f');
  await keys.waitForFunction(()=>raxDebug().dock?.id==='panel:pool-panel' && raxDebug().dock.t===1);
  const before=await frame(keys);
  // The station row is live, even when zoomed in without mouse capture.
  const [x,y]=await keys.evaluate(f=>{
    const c=document.querySelector('#game'), r=c.getBoundingClientRect(), g=c.raxStats.grid;
    return [r.left+(f.x+.35*f.w)*r.width/g.width, r.top+(f.y+.38*f.h)*r.height/g.height];
  },before);
  await keys.mouse.click(x,y);
  await centered(keys,'to tune the radio');
  await keys.waitForTimeout(250);
  assert.deepEqual(await frame(keys),before,'the alert moved the radio');
  assert.deepEqual(await keys.evaluate(()=>sent),[]);
  // H should release a captured mouse once, without interpreting the
  // browser's unlock event as a second Escape.
  await keys.locator('#game').evaluate(canvas=>canvas.requestPointerLock());
  await keys.waitForFunction(()=>raxDebug().locked);
  const start=await keys.evaluate(()=>performance.now());
  await keys.keyboard.press('h');
  await keys.locator('#trial-handle[data-opening]').waitFor({state:'visible'});
  assert.ok(await keys.evaluate(()=>raxDebug().sheetOpen));
  await keys.keyboard.press('h');
  await keys.waitForFunction(()=>!raxDebug().locked && !raxDebug().sheetOpen);
  assert.ok(await keys.evaluate(()=>performance.now())-start>=500);
  assert.ok(await keys.evaluate(()=>shadows.checked>0 && !shadows.invalid),'the HUD drew over the shadow pass');
  await keys.frameLocator('iframe[name=rax-prompt]').getByText('Return').waitFor({state:'visible'});
  await keys.close();

  const phone=await visit('',true);
  await aim(phone,paintScreen);
  await phone.touchscreen.tap(195,422);
  const handle=await centered(phone,'to paint');
  await phone.waitForFunction(()=>takes.length===1);
  assert.ok(await phone.evaluate(()=>!raxDebug().dock && !sent.length));
  await handle.tap();
  await phone.locator('#trial-handle[data-opening]').waitFor({state:'visible'});
  await phone.waitForURL('https://aesthetic.computer/?signup');
  await phone.close();

  for (const mobile of [false,true]) {
    const player=await visit('walker',mobile);
    await aim(player,OSKIE_PANEL);
    if (mobile) await player.touchscreen.tap(195,422);
    else await player.mouse.click(480,300);
    await player.waitForFunction(()=>raxDebug().dock?.t===1 && raxDebug().inside && sent.includes('screen-focus'));
    assert.ok(await player.locator('#trial-handle').isHidden());
    await player.close();
  }
  assert.deepEqual(errors,[]);
  console.log('Centred alarm, spoken call, H, cancellation, touch signup, radio and cabinet controls passed.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
