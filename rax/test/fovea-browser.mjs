// Run with a GPU available to Chrome. On Linux, use xvfb-run -a.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({guests:true,listHandles:async()=>[]});
const linux = process.platform==='linux';
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',headless:!linux,
    args:['--enable-unsafe-webgpu',...(linux ? ['--enable-gpu','--ignore-gpu-blocklist',
      '--enable-features=Vulkan','--use-vulkan=native','--use-angle=vulkan'] : [])]});
  const errors = [];
  for (const gl of [false,true]) {
    const page = await browser.newPage();
    page.on('pageerror',e=>errors.push(e.message));
    page.on('console',m=>{if (/validation error|invalid shader|invalid render/i.test(m.text())) errors.push(m.text());});
    await page.route('**/test-lens',r=>r.fulfill({contentType:'text/html',body:'<canvas></canvas>'}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/test-lens');
    const result = await page.evaluate(async gl=>{
      const Renderer=gl ? (await import('./lens-host-gl.mjs')).LensScene3DGL
        : (await import('./lens-host.mjs')).LensScene3D;
      const host=await Renderer.create(document.querySelector('canvas'));
      const w=320,h=200;
      host.resize(w,h);
      const read=document.createElement('canvas');
      read.width=w; read.height=h;
      const ctx=read.getContext('2d',{willReadFrequently:true});
      function draw(core,pan=0,hud=false,lights) {
        host.beginFrame();
        let n=0;
        function quad(left,right,z,color) {
          const x=2*left/w-1, end=2*right/w-1;
          for(const [a,b] of [[x,-1],[end,-1],[end,1],[x,-1],[end,1],[x,1]]) {
            host.scene.vertices.set([a,b,z,...color],n*6);
            host.scene.uvs.set([0,0,1/3,-1],n*4);
            n++;
          }
        }
        if (lights) {
          // Grey world, screen, rival and ball carry the projector's tags.
          quad(10,62,.5,[.5,.5,.5]);
          quad(70,100,.5,[.5,4.5,.5]);
          quad(114,137,.5,[.5,.5,16.5]);
          quad(150,170,.5,[.5,.5,20.5]);
        } else {
          // Alternating two-pixel bars on a surface outside the focus plane.
          for(let x=0;x<w;x+=4) quad(x,x+2,.5,[.85,.85,.85]);
        }
        const world=n/3;
        if (hud) quad(0,w,-1,[17/255,101/255,192/255]);
        host.scene.triangleCount=n/3;
        const lens={sx:h/w,sy:1,wide:1,over:1,smooth:true,fovea:.36,core,firstPerson:true,
          focus:20,dof:1,glaze:0,mist:0,blur:[pan,0],time:1};
        if (lights) Object.assign(lens,{dof:0,ring:[1,1,1,1]});
        host.present({lens,lights,clear:[.15,.15,.15,1],hudRuns:hud?[world,n/3]:[]});
        ctx.drawImage(host.canvas,0,0);
        const row=ctx.getImageData(0,h/2,w,1).data;
        if (lights) {
          const at=x=>[...row.slice(4*x,4*x+3)];
          const edge=x=>Array.from({length:7},(_,i)=>at(x-4+i));
          return {world:at(30),display:at(84),ball:at(160),pink:edge(114),mint:edge(150)};
        }
        const contrast=(from,to)=>{
          let total=0;
          for (let x=from;x<to;x++) total+=row[x*4]*(x%4<2?1:-1);
          return Math.round(2*total/(to-from));
        };
        return {center:contrast(140,180),rim:contrast(8,48),size:host.worldPixels.middle,
          hud:[...row.slice(8,11),...row.slice(w*2,w*2+3)]};
      }
      const scene=(night,hit)=>draw(true,0,false,[night,1,0,20,1,2,hit]);
      const frames={normal:draw(false),focused:draw(true),turn:draw(true,.021),hud:draw(true,.021,true).hud,
        day:scene(0,1),night:scene(1,1),impact:scene(1,2)};
      host.destroy();
      return frames;
    },gl);
    const {normal,focused,turn,hud,day,night,impact}=result;
    console.log(gl?'WebGL 2':'WebGPU',{normal,focused,turn,hud,world:night.world,impact:impact.ball});
    assert.ok(focused.size[0] > normal.size[0]*1.75);
    assert.ok(focused.center > normal.center+20,'more detail at the sightline');
    assert.ok(focused.center>125 && Math.abs(focused.rim)<focused.center*.55);
    assert.ok(turn.center>focused.center*.85 && Math.abs(turn.rim)<turn.center*.55);
    assert.deepEqual(hud,[17,101,192,17,101,192]);
    assert.ok(night.world[0]<day.world[0]*.8 && night.world[2]>night.world[0]);
    assert.deepEqual(day.display,night.display,'night leaves screens alone');
    assert.ok(night.pink.some(([r,g,b])=>r>225 && g<100 && b>90));
    assert.ok(night.mint.some(([r,g,b])=>r<130 && g>225 && b>180));
    assert.ok(impact.ball[0]>night.ball[0]+30 && Math.min(...impact.ball)>210);
    await page.close();
  }
  assert.deepEqual(errors,[]);
} finally {
  await browser?.close();
  await app.close();
}
