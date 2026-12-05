import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const app=createRaxServer({guests:true});
let browser;
try {
  await app.ready; app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  for (const engine of ['WebGPU','FF1 WebGL2','Canvas2D']) {
    const page=await browser.newPage();
    await page.route('**/portal-test*', r=>r.fulfill({contentType:'text/html',body:'<canvas></canvas>'}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/portal-test'+(engine==='FF1 WebGL2'?'?console=ff1':''));
    await page.evaluate(async engine=>{
      const {Projector}=await import('./project.mjs'), {model}=await import('./paint.mjs');
      const canvas=document.querySelector('canvas');
      const software=engine==='Canvas2D';
      const host=software ? new (await import('./scene-canvas.mjs')).CanvasScene(canvas)
        : engine==='FF1 WebGL2' ? await (await import('./lens-host-gl.mjs')).LensScene3DGL.create(canvas)
        : await (await import('./lens-host.mjs')).LensScene3D.create(canvas);
      const p=new Projector(host.scene);
      host.resize(320,240); p.card=!software;
      if(software) p.lens=.4;
      p.camera({x:0,y:0,z:0},{x:0,y:0,z:1},4/3,0,65);
      const face=(x,y,w,h,z,ink)=>model(({quad})=>quad([x-w,y-h,z],[x+w,y-h,z],[x+w,y+h,z],[x-w,y+h,z],ink));
      const wall=face(0,.3,2,1.25,2,0xd02631);
      const back=face(0,0,5,4,5,0xffb12a);
      const actor=face(0,0,.14,.5,4,0x20df60);
      const floor=model(({quad})=>quad([-5,-1.05,1],[5,-1.05,1],[5,-1.05,9],[-5,-1.05,9],0x3049dc));
      const buddy=face(-1,0,.16,.4,1.95,0xa343e2);
      const hand=face(.02,.03,.035,.045,1.95,0xa343e2);
      window.portalFrame=(open,near=false)=>{
        host.beginFrame();
        p.look(open?[{x:0,y:.56,z:4},{x:0,y:0,z:4},{x:0,y:-.54,z:4}]:null);
        p.draw(back); p.draw(floor); p.draw(wall);
        const submitted=host.scene.triangleCount;
        const aperture=p.portalUniforms(), cut=p.cut;
        p.cut=null;
        p.draw(actor); p.draw(buddy); if(near) p.draw(hand);
        p.cut=cut;
        host.present({clear:[.02,.02,.02,1],portal:aperture,portalLens:p.lens,lens:software?null:{sx:1,sy:1,wide:1,lens:0,fovea:.65,detailCenter:[.05,.05],over:2,glaze:0,dof:0,mist:0,blur:[0,0]}});
        return {submitted, image:host.canvas.toDataURL()};
      };
    },engine);
    const read=async (on,hand=false)=>{
      const frame=await page.evaluate(args=>portalFrame(...args),[on,hand]);
      return {...frame,png:PNG.sync.read(Buffer.from(frame.image.split(',')[1],'base64'))};
    };
    const a=await read(false), b=await read(true), c=await read(true,true), repeat=await read(true);
    const {width,height}=a.png, original=a.png.data, image=b.png.data;
    assert.equal(a.submitted,b.submitted,'hardware receives both complete wall triangles');
    assert.deepEqual(image,repeat.png.data,'a stationary camera keeps its dither still');
    let changed=0,green=0,back=0,floor=0,buddy=0,outer=0,hand=0;
    for(let y=0;y<height;y++) for(let x=0;x<width;x++){
      const i=4*(y*width+x);
      const delta=Math.abs(original[i]-image[i])+Math.abs(original[i+1]-image[i+1])+Math.abs(original[i+2]-image[i+2]);
      if(delta>9){ changed++; if(Math.abs(x-width/2)>width*.10 || Math.abs(y-height/2)>height*.24) outer++; }
      if(image[i+1]>image[i]+60 && image[i+1]>image[i+2]+50) green++;
      if(delta>20 && image[i]>image[i+2]+90 && image[i+1]>image[i+2]+50) back++;
      if(image[i+2]>image[i]+60 && image[i+1]<image[i+2]-40 && y>height*.8) floor++;
      if(image[i+2]>image[i]+15 && image[i]>image[i+1]+30 && x>width*.65) buddy++;
      if(Math.abs(c.png.data[i+2]-image[i+2])>65 && x>width*.4 && x<width*.6) hand++;
    }
    assert.ok(changed>180 && green>90 && back>25 && floor>100 && buddy>50 && hand>8 && outer===0,
      JSON.stringify({engine,changed,green,back,floor,buddy,hand,outer}));
    await page.close();
    console.log(engine+' preserved the wall outside the character aperture, floor, adjacent actor and foreground hand.');
  }
} finally { await browser?.close(); await app.close(); }
