import assert from 'node:assert/strict';
import { once } from 'node:events';
import { writeFile } from 'node:fs/promises';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const app=createRaxServer({guests:true});
let browser;
try {
  await app.ready; app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  for (const gl of [false,true]) {
    const page=await browser.newPage();
    await page.route('**/balloon-test', route=>route.fulfill({contentType:'text/html', body:'<canvas></canvas>'}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/balloon-test');
    await page.evaluate(async gl=>{
      const {Projector}=await import('./project.mjs'), {drawBalloons}=await import('./balloon-props.mjs');
      const {model}=await import('./paint.mjs');
      const Renderer=gl?(await import('./lens-host-gl.mjs')).LensScene3DGL:(await import('./lens-host.mjs')).LensScene3D;
      const host=await Renderer.create(document.querySelector('canvas')), p=new Projector(host.scene);
      host.resize(384,256); p.card=true;
      p.camera({x:0,y:0,z:0},{x:0,y:0,z:1},1.5);
      const hard=model(({box})=>box(0,0,0,.9,1.1,.4,0xd3967c));
      window.frame=(asleep,squash)=>{
        host.beginFrame();
        drawBalloons((mesh,x,y,z,yaw,pitch,scale)=>{ if(scale===1) p.draw(mesh,x,y,z); },
          [{id:0,x:.9,y:0,z:2.9,r:1,rope:[],squash}],90);
        p.draw(hard,-1.25,0,2.9);
        host.present({clear:[.05,.055,.075,1],lens:{sx:1,sy:1,wide:1,lens:0,fovea:.5,over:2,glaze:0,dof:1,mist:0,blur:[0,0],asleep}});
        return host.canvas.toDataURL();
      };
    },gl);
    for (const squash of [0,.375]) {
      const frames=[];
      for (const asleep of [false,true]) {
        const url=await page.evaluate(args=>frame(...args),[asleep,squash]);
        const bytes=Buffer.from(url.split(',')[1],'base64');
        frames.push(PNG.sync.read(bytes));
        if (!asleep && process.env.RAX_BALLOON_SCREENSHOT && !gl) await writeFile(process.env.RAX_BALLOON_SCREENSHOT+'-'+squash+'.png',bytes);
      }
      let shell=0, shellEdges=0, hardEdges=0;
      const [a,b]=frames;
      for(let y=20;y<a.height*.64;y++) for(let x=8;x<a.width-8;x++){
        const i=4*(y*a.width+x);
        if(a.data[i]<80) continue;
        const diff=Math.abs(a.data[i]-b.data[i])+Math.abs(a.data[i+1]-b.data[i+1]);
        if(x<a.width*.5){ shell++; if(diff>3) shellEdges++; }
        if(x>a.width*.57 && diff>3) hardEdges++;
      }
      assert.ok(shell>900 && shellEdges===0 && hardEdges>30,JSON.stringify({gl,squash,shell,shellEdges,hardEdges}));
    }
    await page.close();
    console.log((gl?'WebGL 2':'WebGPU')+' preserves smooth round and compressed skin and the bevel on its neighbor.');
  }
} finally { await browser?.close(); await app.close(); }
