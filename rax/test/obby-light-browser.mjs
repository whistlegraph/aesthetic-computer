// Draw the same filament through both layers of each Rax lens. Test the
// rendered pixels so the shader, packed mask and framebuffer state all count.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app=createRaxServer({guests:true,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const native=process.env.RAX_XVFB==='1';
  const gpu=native ? ['--ozone-platform=x11','--enable-gpu','--enable-features=Vulkan','--use-vulkan=native','--use-angle=vulkan']
    : process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [];
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || 'chrome',headless:!native,
    args:['--enable-unsafe-webgpu','--ignore-gpu-blocklist','--enable-unsafe-swiftshader',...gpu]});
  for (const backend of ['WebGPU','WebGL']) {
    const page=await browser.newPage();
    const errors=[];
    page.on('pageerror',e=>errors.push(e.message));
    page.on('console',m=>{
      if (/validation error|error while parsing WGSL|INVALID_OPERATION/i.test(m.text())) errors.push(m.text().slice(0,360));
    });
    await page.route('**/light-test',r=>r.fulfill({contentType:'text/html',body:'<canvas></canvas>'}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/light-test');
    const results=await page.evaluate(async backend=>{
      const {LightVolumes}=await import('./light-volume.mjs');
      const {eyeCones}=await import('./binocular.mjs');
      const canvas=document.querySelector('canvas');
      let host;
      if (backend==='WebGPU') {
        const {LensScene3D}=await import('./lens-host.mjs');
        const adapter=await navigator.gpu.requestAdapter();
        host=new LensScene3D(canvas,await adapter.requestDevice(),{});
        await host.ready;
      } else host=await (await import('./lens-host-gl.mjs')).LensScene3DGL.create(canvas);
      const camera={eye:{x:0,y:0,z:0},right:[1,0,0],up:[0,1,0],forward:[0,0,1],sx:1,sy:1};
      const volumes=new LightVolumes();
      const ctx=document.createElement('canvas').getContext('2d',{willReadFrequently:true});
      const checks=[];
      for (const [width,height,fovea] of [[128,96,.45],[160,120,0]]) for (const stereo of [false,true]) {
        host.resize(width,height);
        ctx.canvas.width=width;
        ctx.canvas.height=height;
        function render(depth,lit) {
          host.beginFrame();
          volumes.begin(camera,0,false,0);
          if (lit==='lamp') volumes.point([0,0,5.75],2,[1,.36,.05],.6);
          else if (lit==='blob') volumes.blob([0,0,4],.7,[1,.3,.02],.5);
          else if (lit) volumes.line([-3,0,4],[3,0,4],.66,[1,.11,.45],.75);
          const tri=(x,y,u,v,s,t)=>host.scene.triangle(x,y,0,u,v,0,s,t,0,28,28,28,width,height);
          tri(0,0,width,0,0,height);
          tri(0,height,width,0,width,height);
          for (let i=2;i<24;i+=4) {
            host.scene.uvs[i]=1/depth;
            host.scene.uvs[i+1]=-1;
          }
          const lens={firstPerson:stereo,cones:stereo ? eyeCones(6) : null,
            sx:1,sy:1,wide:1,lens:0,fovea,over:2,glaze:0,dof:0,mist:0,time:1,unit:1/width};
          host.present({volumes,lens,clear:[0,0,0,1]});
          ctx.drawImage(canvas,0,0);
          return ctx.getImageData(0,0,width,height).data;
        }
        const near=render(2,false), hidden=render(2,true);
        const plain=render(6,false), on=render(6,true), off=render(6,false);
        const red=(x,y)=>4*(height/2*width+y*width+x);
        const dx=i=>on[i]-plain[i];
        const mid=red(width/2,0);
        const lamp=render(6,'lamp'), fire=render(6,'blob');
        checks.push({fovea,stereo,lamp:lamp[mid]-plain[mid],fire:fire[mid]-plain[mid],
          lampHidden:render(2,'lamp').every((v,i)=>v===near[i]),
          fireHidden:render(2,'blob').every((v,i)=>v===near[i]),occluded:near.every((v,i)=>v===hidden[i]),reset:plain.every((v,i)=>v===off[i]),
          center:dx(mid),green:dx(mid+1),blue:dx(mid+2),wide:dx(red(width/5|0,0)),
          halo:dx(red(width/2,3)),outside:dx(red(width/2,15)),gl:host.gl?.getError() || 0});
      }
      if (host.device) await host.device.queue.onSubmittedWorkDone();
      return checks;
    },backend);
    assert.deepEqual(errors,[]);
    for (const r of results) {
      const details=backend+' '+JSON.stringify(r);
      assert.ok(r.lamp>30 && r.fire>30 && r.lampHidden && r.fireHidden,details);
      assert.ok(r.occluded && r.reset && !r.gl && !r.outside,details);
      assert.ok(r.center>65 && r.wide>65 && r.green<r.blue && r.blue<r.center,details);
      assert.ok(r.halo>1 && r.halo<r.center,details);
    }
    console.log(backend,'passed occlusion, two-layer glow, resize and release');
    await page.close();
  }
} finally {
  await browser?.close();
  await app.close();
}
