import assert from 'node:assert/strict';
import { once } from 'node:events';
import { launchChrome, finishRenderPage } from './render-fixture.mjs';
import { createRaxServer } from '../server.mjs';

const app=createRaxServer({guests:true});
let browser;
try {
  await app.ready;app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await launchChrome();
  for(const gl of [false,true]){
    const page=await browser.newPage();
    await page.route('**/mirror-resolution*',r=>r.fulfill({contentType:'text/html',body:'<canvas></canvas>'}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/mirror-resolution'+(gl?'?console=ff1':''));
    const samples=await page.evaluate(async gl=>{
      const {LensScene3D,TEXTURE_SIZE,TEXTURE_LAYERS}=await import('./lens-host.mjs');
      const Renderer=gl?(await import('./lens-host-gl.mjs')).LensScene3DGL:LensScene3D;
      const host=await Renderer.create(document.querySelector('canvas'));
      const mirror=host.replayTarget({mirror:true}), wrist=host.replayTarget();
      // Read the actual sampled 2D texture, without extending its production usage flags.
      async function row(width,height) {
        if(gl){
          const g=host.gl, fbo=g.createFramebuffer(), pixels=new Uint8Array(width*4);
          g.bindFramebuffer(g.FRAMEBUFFER,fbo);
          g.framebufferTexture2D(g.FRAMEBUFFER,g.COLOR_ATTACHMENT0,g.TEXTURE_2D,host.mirrorTexture,0);
          g.readPixels(0,height>>1,width,1,g.RGBA,g.UNSIGNED_BYTE,pixels);
          g.deleteFramebuffer(fbo);
          return Array.from({length:width},(_,x)=>pixels[x*4]>pixels[x*4+2]);
        }
        const dev=host.device,size=width*4;
        const pipeline=dev.createComputePipeline({layout:'auto',compute:{entryPoint:'main',module:dev.createShaderModule({code:
          '@group(0) @binding(0) var img:texture_2d<f32>; @group(0) @binding(1) var<storage,read_write> out:array<u32>; @compute @workgroup_size(64) fn main(@builtin(global_invocation_id) p:vec3u){let d=textureDimensions(img); if(p.x<d.x){let c=textureLoad(img,vec2i(i32(p.x),i32(d.y/2u)),0);out[p.x]=select(0u,1u,c.r>c.b);}}'})}});
        const raw=dev.createBuffer({size,usage:GPUBufferUsage.STORAGE|GPUBufferUsage.COPY_SRC});
        const read=dev.createBuffer({size,usage:GPUBufferUsage.MAP_READ|GPUBufferUsage.COPY_DST});
        const group=dev.createBindGroup({layout:pipeline.getBindGroupLayout(0),entries:[
          {binding:0,resource:host.mirrorTexture.createView()},{binding:1,resource:{buffer:raw}}]});
        const enc=dev.createCommandEncoder(), pass=enc.beginComputePass();
        pass.setPipeline(pipeline);pass.setBindGroup(0,group);pass.dispatchWorkgroups(Math.ceil(width/64));pass.end();
        enc.copyBufferToBuffer(raw,0,read,0,size);dev.queue.submit([enc.finish()]);
        await read.mapAsync(GPUMapMode.READ);
        const result=Array.from(new Uint32Array(read.getMappedRange()));
        read.unmap();read.destroy();raw.destroy();return result;
      }
      const samples=[];
      for(const [w,h] of [[430,320],[850,500]]){
        host.resize(w,h);
        await host.residentReady;
        const resident = mirror.beginFrame();
        if (!resident || resident === host.resident || resident.scene !== mirror.scene || wrist.beginFrame())
          throw new Error('the mirror must own its camera data independently of the eye and wrist');
        const count=384;
        for(let i=0;i<count;i++){
          const rgb=i%2?[236,36,22]:[24,36,236],x=i/count,y=(i+1)/count;
          mirror.scene.triangle(x,0,0,y,0,0,x,1,0,...rgb,1,1);
          mirror.scene.triangle(x,1,0,y,0,0,y,1,0,...rgb,1,1);
        }
        mirror.present({clear:[0,0,0,1],lens:{sx:1,sy:1,wide:1,lens:0,aa:1,over:1,fovea:0}});
        const {width,height}=mirror.size, colors=await row(width,height);
        samples.push({width,height,transitions:colors.slice(1).filter((v,i)=>v!==colors[i]).length,
          atlas:TEXTURE_SIZE,layers:TEXTURE_LAYERS,wrist:wrist.size.width});
      }
      mirror.destroy();wrist.destroy();host.destroy();
      return samples;
    },gl);
    assert.deepEqual(samples.map(s=>[s.width,s.height]),[[512,512],[1024,576]]);
    for(const s of samples) assert.ok(s.transitions>=379 && s.atlas===256 && s.layers===64 && s.wrist===256,JSON.stringify(s));
    console.log((gl?'FF1 WebGL2':'WebGPU')+' resolved '+samples.map(s=>s.transitions).join('/')+' adjacent color changes at 512 and 1024 pixels.');
    await finishRenderPage(page);
  }
} finally {await browser?.close();await app.close();}
