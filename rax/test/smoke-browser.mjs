// Render a plume on the stage, then place it on each side of an opaque cabinet.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-smoke-'));
const app = createRaxServer({ stateDir:dir, guests:true, listHandles:async () => [] });
let browser;
try {
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  const native=process.env.RAX_XVFB==='1';
  const gpu=native ? ['--ozone-platform=x11','--enable-gpu','--enable-features=Vulkan','--use-vulkan=native','--use-angle=vulkan']
    : process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [];
  browser = await chromium.launch({channel:'chrome',headless:!native,
    args:['--enable-unsafe-webgpu','--ignore-gpu-blocklist','--enable-unsafe-swiftshader',...gpu]});
  for (const engine of ['webgpu','webgl2','canvas2d']) {
    const page = await browser.newPage({viewport:{width:640,height:400}});
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    page.on('console', message => {
      if (/validation error|error while parsing WGSL|INVALID_OPERATION/i.test(message.text())) errors.push(message.text().slice(0,320));
    });
    await page.route('**/smoke-fixture?*', route => route.fulfill({contentType:'text/html', body:`<style>*{margin:0}canvas{width:100vw;height:100vh;display:block;image-rendering:pixelated}</style><canvas></canvas>
      <script type="importmap">{"imports":{"/system/public/aesthetic.computer/lib/pmove.mjs":"./pmove.mjs","/system/public/aesthetic.computer/lib/gamepad.mjs":"./gamepad.mjs","/system/public/aesthetic.computer/lib/note-colors.mjs":"./note-colors.mjs"}}</script>`}));
    await page.goto(base + '/smoke-fixture?grain=0&lens=0&fovea=0&planet=0&sun=.42');
    await page.evaluate(async engine => {
      if (engine !== 'webgpu') Object.defineProperty(navigator,'gpu',{value:undefined});
      if (engine === 'canvas2d') {
        const get = HTMLCanvasElement.prototype.getContext;
        HTMLCanvasElement.prototype.getContext = function(kind,...args) { return kind.startsWith('webgl') ? null : get.call(this,kind,...args); };
      }
      localStorage.setItem('rax:glaze','off');
      const { createView } = await import('./view.mjs'), { STAGE, STAGE_HALF, slabOf, HZ } = await import('./world.mjs');
      const canvas = document.querySelector('canvas'), view = await createView(canvas);
      const {model} = await import('./paint.mjs'), {voyage, SEA_PERIOD, oilFront, incomingWave} = await import('./bowl-ship.mjs');
      const windSeconds = Date.UTC(2026,11,14)/1000+40;
      // The bare bowl no longer includes the radio. Stage a fixed occluder instead.
      view.stage([{model:model(({box})=>box(0,0,0,.5,1.2,1.2,0x395481,0x2a364b,0x7182a2)),x:7.8,y:1.1,z:1.5}]);
      performance.now = () => 2000;
      // Hold the camera and lighting still. Inspect the same rocket from
      // the side, from ignition through the last smoke in its replay.
      window.impact = (age,covered=false) => {
        const at=covered ? {x:11.5,y:1.1,z:1.5} : {x:0,y:1.3,z:2};
        const camera=covered ? {x:5.25,y:1.1,z:1.5,yaw:90,pitch:0} :
          {x:0,y:2.1,z:-4,yaw:0,pitch:2};
        const dir=covered ? {x:0,y:0,z:1} : {x:1,y:0,z:0}, id=13, born=HZ;
        const rockets=age===-1 ? [{...at,id,dir,born,weaponId:'rocket-fight-0'}] : [];
        const replayBursts=age>=0 ? [{at,tick:1.5*HZ,age,rocket:{id,born,dir,hits:[]}}] : [];
        view.render({camera,roomKey:STAGE,roof:true,bare:true,shadows:false,
          trainingTick:1.5*HZ,windSeconds,rockets,replayBursts});
      };
      window.fire = (sunAt) => {
        const {right,up,forward,drift,heave} = voyage(windSeconds);
        const [x,y,z] = forward.map((v,i)=>v*(490-drift[1])-right[i]*drift[0]+up[i]*43);
        const camera = {x:0,y:18,z:0,yaw:Math.atan2(x,z)*180/Math.PI,
          pitch:Math.atan2(y-18+heave,Math.hypot(x,z))*180/Math.PI,focalLength:64};
        view.render({camera,roof:true,roomKey:STAGE,bare:true,shadows:false,windSeconds,sunAt});
      };
      window.breakerFire = (age,sunAt) => {
        const seconds=Date.UTC(2026,11,13)/1000+2*SEA_PERIOD+age;
        const {angle}=incomingWave(voyage(seconds).wash);
        const d=age<0 ? 0 : oilFront(age)-7;
        const camera={x:d*Math.sin(angle),y:age<0 ? 6 : 2.4,z:d*Math.cos(angle),
          yaw:angle*180/Math.PI,pitch:age<0 ? 4 : -5};
        view.render({windSeconds:seconds,camera,roomKey:STAGE,half:STAGE_HALF,roof:true,
          shotSlab:{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true},bare:true,stageScheme:'practice',shadows:false,sunAt});
      };
      window.frame = (age, pos, close = false) => {
        const at = close ? {x:pos,y:.75,z:1.5} : {x:3,y:.2,z:1};
        const fx = {effect:'smoke', start:60, end:60 + HZ * 4.5, at, wind: close ? {x:0,y:0,z:0} : {x:.7,y:0,z:0}};
        const camera = close ? {x:5.25,y:1.1,z:1.5,yaw:90,pitch:0} : {x:3,y:1.8,z:-4,yaw:0,pitch:-3};
        view.render({camera, roof:true, roomKey:STAGE, bare:true, shadows:false,
          windSeconds,worldTime:1 + Math.max(0, age), nadeEffects:age > 0 ? [fx] : []});
      };
    },engine);
    assert.equal(await page.locator('canvas').first().getAttribute('data-engine'),engine);
    async function shot(age, pos, close, path) {
      await page.evaluate(([age,pos,close]) => frame(age,pos,close),[age,pos,close]);
      return PNG.sync.read(await page.screenshot({path}));
    }
    const absent = await shot(0), active = await shot(1.65,0,false,process.env.RAX_SMOKE_PREVIEW && engine==='webgpu' ? process.env.RAX_SMOKE_PREVIEW : undefined);
    const later = await shot(2.35);
    const baseCover = await shot(0,9,true), behind = await shot(.7,9.65,true), front = await shot(.7,6.7,true);
    const inside = await shot(.7,5.18,true);
    function delta(a,b,x0=0,y0=0,x1=a.width,y1=a.height) {
      let pixels=0; const shades=new Set();
      for(let y=y0;y<y1;y++) for(let x=x0;x<x1;x++) {
        const i=(y*a.width+x)*4;
        if(Math.max(...[0,1,2].map(c=>Math.abs(a.data[i+c]-b.data[i+c])))>8) { pixels++; shades.add(b.data[i]); }
      }
      return {pixels,shades:shades.size};
    }
    const plume = delta(absent,active), evolution = delta(active,later);
    const cabinet = a => delta(baseCover,a,302,184,338,214).pixels;
    const cover = cabinet(behind), exposed = cabinet(front);
    console.log(engine, plume, evolution, {cover,exposed});
    assert(plume.pixels > 900 && plume.shades > 28 && evolution.pixels > 700);
    assert(exposed > 500 && cover < exposed * .1, 'foreground cabinet retains its pixels');
    assert(cabinet(inside) > 500, 'the cloud remains visible while flying through its center');
    async function impact(age,covered=false) {
      await page.evaluate(([t,cover])=>window.impact(t,cover),[age,covered]);
      const path=process.env.ROCKET_PREVIEW && !covered ?
        join(process.env.ROCKET_PREVIEW,engine+'-'+age+'.png') : undefined;
      return PNG.sync.read(await page.screenshot({path}));
    }
    const blank=await impact(-2);
    const jet=delta(blank,await impact(-1));
    const burning=await impact(.22), hot=delta(blank,burning);
    const cooled=await impact(.88), haze=delta(blank,cooled);
    const faded=delta(blank,await impact(2.3));
    const blocked=delta(await impact(-2,true),await impact(.22,true),302,184,338,214);
    console.log(engine,'rocket',{jet,hot,haze,faded,blocked});
    assert(jet.pixels>150 && jet.shades>10,'motor leaves a shaded exhaust trail');
    assert(hot.pixels>7500 && hot.shades>60,'rocket blast has a textured fireball');
    assert(haze.pixels>4000 && delta(burning,cooled).pixels>7000,'fire subsides into moving smoke');
    // Ambient animation elsewhere in the stage can still change a few pixels.
    assert(faded.pixels<hot.pixels*.02,'the last embers clear');
    assert(blocked.pixels<50,'a blast behind cover does not shine through the cabinet');
    for (const sun of [.34,.84]) {
      await page.evaluate(sun=>window.fire(sun),sun);
      const {data}=PNG.sync.read(await page.screenshot());
      let flame=0;
      for(let i=0;i<data.length;i+=4) if (data[i]>200 && data[i]-data[i+2]>110) flame++;
      assert.ok(flame>300,engine+' visible offshore fire at sun '+sun+' ('+flame+' pixels)');
    }
    // On the approach, in daylight and after the Canvas water turns translucent.
    for (const [age,sun] of [[-12,.84],[6.75,.43],[8.15,.84]]) {
      await page.evaluate(([t,s])=>window.breakerFire(t,s),[age,sun]);
      const {data,width}=PNG.sync.read(await page.screenshot());
      const hot=new Set(), amber=new Set();
      for (let i=0;i<data.length;i+=4) {
        const r=data[i],g=data[i+1],b=data[i+2];
        if (r<210 || r-b<80 || g-b<14) continue;
        if (g>180) hot.add((i/4)%width);
        if (g<145) amber.add((i/4)%width);
      }
      assert.ok(hot.size>width*.28 && amber.size>width*.28,
        `${engine} fire at ${age}s spans ${hot.size} hot and ${amber.size} orange columns`);
    }
    assert.deepEqual(errors,[]);
    await page.close();
  }
} finally {
  await browser?.close(); await app.close(); await rm(dir, {recursive:true, force:true});
}
