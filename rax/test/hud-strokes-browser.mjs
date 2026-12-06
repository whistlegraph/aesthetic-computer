// Read the final camera pixels. An item behind the center rectangle should
// have a one-HUD-pixel stroke on either side, at both world resolutions.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const server=createRaxServer({guests:false,listHandles:async()=>[]});
let browser;
try {
  await server.ready; server.server.listen(0,'127.0.0.1'); await once(server.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  for (const backend of ['webgpu','webgl2']) {
    const page=await browser.newPage({viewport:{width:128,height:96}});
    await page.route('**/fixture*',r=>r.fulfill({contentType:'text/html',body:'<style>*{margin:0}</style><canvas width="128" height="96"></canvas>'}));
    await page.goto('http://127.0.0.1:'+server.server.address().port+'/fixture?resident=0');
    await page.evaluate(async backend=>{
      const {LensScene3D}=await import('/lens-host.mjs');
      const {LensScene3DGL}=await import('/lens-host-gl.mjs');
      const {HudStrokes}=await import('/hud-strokes.mjs');
      const host=await (backend==='webgpu'?LensScene3D:LensScene3DGL).create(document.querySelector('canvas'),{maxTriangles:128,shadows:false});
      host.resize(128,96);
      const strokes=new HudStrokes();
      const camera={eye:{x:0,y:0,z:0},right:[1,0,0],up:[0,1,0],forward:[0,0,1],sx:1,sy:1,stretch:1,squeeze:()=>1};
      strokes.project([[-3,0,4,3,0,4,0xffe066]],camera,64,48);
      window.scale=1;
      const render=()=>{
        host.beginFrame();
        const scene=host.scene;
        const corners=[[-.25,-.5],[.25,-.5],[-.25,.5],[-.25,.5],[.25,-.5],[.25,.5]];
        corners.forEach(([x,y],i)=>{
          scene.vertices.set([x,y,.5,.3,.3,4.3],i*6);
          scene.uvs.set([0,0,.5,-1],i*4);
        });
        scene.triangleCount=2;
        host.present({hudRuns:[],strokes,clear:[0,0,0,1],lens:{sx:1,sy:1,wide:1,lens:0,over:1,
          hudWidth:64,baseWidth:128,fovea:0,worldScale:window.scale,ring:[1,0,1,1],glaze:0}});
        window.geometry=host.frameGeometry;
        requestAnimationFrame(render);
      };
      render();
    },backend);
    for(const scale of [1,.5]){
      await page.evaluate(async scale=>{window.scale=scale;await new Promise(r=>requestAnimationFrame(()=>requestAnimationFrame(r)))},scale);
      const img=PNG.sync.read(await page.screenshot());
      const rgb=(x,y)=>Array.from(img.data.subarray(4*(y*128+x),4*(y*128+x)+3));
      const gold=(x,y)=>{const [r,g,b]=rgb(x,y);return r>245&&g>208&&g<240&&b<116};
      const pink=(x,y)=>{const [r,g,b]=rgb(x,y);return r>245&&g<12&&b>245};
      const msg=backend+' at '+scale;
      assert(gold(32,48)&&gold(32,49)&&!gold(32,47)&&!gold(32,50),msg+' HUD pixel width');
      assert(!gold(64,48),msg+' occluded stroke');
      assert(pink(46,40)&&pink(47,40)&&!pink(45,40)&&!pink(48,40),msg+' HUD stencil width');
      assert.deepEqual(await page.evaluate(()=>window.geometry),{world:2,hud:0,strokes:1});
      console.log(msg+' passed');
    }
    await page.close();
  }
} finally {await browser?.close();await server.close();}
