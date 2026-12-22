// Read thin and wide strokes on either side of a depth occluder at both world resolutions.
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
    await page.goto('http://127.0.0.1:'+server.server.address().port+'/fixture?resident=0&lit=0');
    await page.evaluate(async backend=>{
      const {LensScene3D}=await import('/lens-host.mjs');
      const {LensScene3DGL}=await import('/lens-host-gl.mjs');
      const {HudStrokes}=await import('/hud-strokes.mjs');
      const {eyeCones}=await import('/binocular.mjs');
      const canvas=document.querySelector('canvas'), options={maxTriangles:128,shadows:false};
      // Exercise the actual WebGPU pipeline on software adapters in headless CI.
      const device=backend==='webgpu'?await (await navigator.gpu.requestAdapter()).requestDevice():null;
      const host=backend==='webgpu'
        ? new LensScene3D(canvas,device,options)
        : await LensScene3DGL.create(canvas,options);
      await host.ready;
      host.resize(128,96);
      const strokes=new HudStrokes();
      const camera={eye:{x:0,y:0,z:0},right:[1,0,0],up:[0,1,0],forward:[0,0,1],sx:1,sy:1,stretch:1,squeeze:()=>1};
      strokes.project([[-3,0,4,3,0,4,0xffe066]],camera,64,48);
      strokes.project([[-3,1,4,3,1,4,0xffe066]],camera,64,48,1.5);
      // A headless software adapter can render to a texture without a compositor.
      const target=device?.createTexture({size:[128,96],format:host.format,
        usage:GPUTextureUsage.RENDER_ATTACHMENT|GPUTextureUsage.COPY_SRC});
      if(target) host.outputView=target.createView();
      window.render=async (scale, edge=null, stereo=false)=>{
        // The edge check below measures the unlit, nearest/cubic sampler.
        // Leave normal play optics on for the actual HUD and eye tests.
        if (edge && host.optics) host.optics.worldGlass=false;
        host.beginFrame();
        const scene=host.scene;
        const corners=[[-.25,-.5],[.25,-.5],[-.25,.5],[-.25,.5],[.25,-.5],[.25,.5]];
        corners.forEach(([x,y],i)=>{
          scene.vertices.set([x,y,.5,.3,.3,edge ? .3 : 4.3],i*6);
          scene.uvs.set([0,0,.5,-1],i*4);
        });
        scene.triangleCount=2;
        host.present({hudRuns:[],strokes:edge ? null : strokes,clear:[0,0,0,1],lens:{sx:1,sy:1,wide:1,lens:0,over:1,
          firstPerson:stereo, cones:stereo ? eyeCones(2) : null,
          hudWidth:64,baseWidth:128,fovea:0,worldScale:scale,ring:edge ? null : [1,0,1,1],
          qualityLevel:edge ? 3 : 0,glaze:0,...edge}});
        window.geometry=host.frameGeometry;
        if (!device) return canvas.toDataURL();
        const read=device.createBuffer({size:128*96*4,usage:GPUBufferUsage.MAP_READ|GPUBufferUsage.COPY_DST});
        const cmd=device.createCommandEncoder();
        cmd.copyTextureToBuffer({texture:target},{buffer:read,bytesPerRow:512},[128,96]);
        device.queue.submit([cmd.finish()]);
        await read.mapAsync(GPUMapMode.READ);
        const pixels=new Uint8Array(read.getMappedRange()).slice();
        read.destroy();
        if(host.format==='bgra8unorm') for(let i=0;i<pixels.length;i+=4)
          [pixels[i],pixels[i+2]]=[pixels[i+2],pixels[i]];
        return Array.from(pixels);
      };
    },backend);
    for(const scale of [1,.5]) for (const stereo of [false,true]) {
      const frame=await page.evaluate(([s,pair])=>window.render(s,null,pair),[scale,stereo]);
      const img=typeof frame==='string' ? PNG.sync.read(Buffer.from(frame.split(',')[1],'base64')) : {data:Buffer.from(frame)};
      const rgb=(x,y)=>Array.from(img.data.subarray(4*(y*128+x),4*(y*128+x)+3));
      const gold=(x,y)=>{const [r,g,b]=rgb(x,y);return r>210&&g>184&&g<231&&b<116};
      const pink=(x,y)=>{const [r,g,b]=rgb(x,y);return r>245&&g<12&&b>245};
      const msg=backend+' at '+scale+(stereo ? ' with two eyes' : '');
      assert(gold(32,48)&&gold(32,49)&&!gold(32,47)&&!gold(32,50),msg+' HUD pixel width');
      assert(!gold(64,48),msg+' occluded stroke');
      assert(rgb(32,36)[0]>rgb(32,48)[0],msg+' brighter trajectory');
      for(let y=34;y<=39;y++) assert(gold(32,y)&&!gold(64,y),msg+' thick stroke and occlusion');
      assert(!gold(32,33)&&!gold(32,40)&&gold(14,36)&&!gold(13,36),msg+' thick stroke bounds and cap');
      assert(pink(46,40)&&pink(47,40)&&!pink(45,40)&&!pink(48,40),msg+' HUD stencil width');
      assert.deepEqual(await page.evaluate(()=>{const {world,hud,strokes}=window.geometry;return {world,hud,strokes}}),{world:2,hud:0,strokes:2});
      console.log(msg+' passed');
    }
    // Remove the strokes and stencil mark to sample the world edge itself.
    // At 2x enlargement plain bilinear gives 25% and 75% coverage.
    for (const [scale,edge] of [[.5,{smooth:true}],[1,{smooth:true}],[.5,{}],[.5,{blur:[-.03,0]}]]) {
      const frame=await page.evaluate(args=>window.render(...args),[scale,edge]);
      const pixels=typeof frame==='string' ? PNG.sync.read(Buffer.from(frame.split(',')[1],'base64')).data : frame;
      const red=x=>pixels[4*(48*128+x)], step=red(52);
      assert(step>70 && step<80 && red(44)===0,backend+' flat colors');
      if (edge.blur) {
        assert(red(48)>0 && red(48)<step && red(50)===step,backend+' short motion trail on a small grid');
      } else if (edge.smooth && scale<1) {
        assert(red(47)>0 && red(47)<step*.2 && red(48)>step*.8 && red(48)<step,backend+' sharper blended edge');
      } else {
        assert(red(47)===0 && red(48)===step,backend+' native and nearest edges');
      }
    }
    await page.close();
  }
} finally {await browser?.close();await server.close();}
