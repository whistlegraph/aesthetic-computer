// A ledge with a two-pixel opening, a diagonal top and a coplanar triangle seam.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { writeFile } from 'node:fs/promises';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({guests:true});
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({channel:'chrome', args:['--enable-unsafe-webgpu']});
try {
  for (const backend of ['Canvas', 'WebGPU', 'WebGL']) {
    const page = await browser.newPage({viewport:{width:192,height:120}});
    await page.route('**/edge-test', r => r.fulfill({contentType:'text/html',body:'<style>*{margin:0}canvas{display:block}</style><canvas></canvas>'}));
    await page.goto('http://127.0.0.1:' + app.server.address().port + '/edge-test');
    await page.evaluate(async backend => {
      const canvas = document.querySelector('canvas'), w = 192, h = 120;
      const host = backend === 'Canvas' ? new (await import('./scene-canvas.mjs')).CanvasScene(canvas)
        : await (backend === 'WebGPU' ? (await import('./lens-host.mjs')).LensScene3D : (await import('./lens-host-gl.mjs')).LensScene3DGL).create(canvas);
      host.resize(w,h);
      window.edgeFrame = (enabled, dark, offset) => {
        host.beginFrame();
        function panel(left, right, top, slope, bottom, depth, color) {
          const A=[left,top], B=[right,top+(right-left)*slope], C=[right,bottom], D=[left,bottom];
          for (const points of [[A,B,C],[A,C,D]]) {
            const n=host.scene.triangleCount++;
            points.forEach(([x,y],i)=>{
              host.scene.vertices.set([2*x/w-1,1-2*y/h,1-depth,...color],18*n+6*i);
              host.scene.uvs.set([0,0,depth,-1],12*n+4*i);
            });
          }
        }
        panel(0,w,0,0,h,.15,[.45,.46,.47]);
        panel(24+offset,91+offset,24,.2,100,.6,[.9,.25,.20]);
        panel(93+offset,158+offset,35,-.19,100,.6,[.22,.52,.85]);
        const lens={sx:1,sy:1,wide:1,lens:0,fovea:0,over:1,aa:1,baseWidth:w,glaze:0,mist:0,daylight:enabled,darkOutline:dark};
        host.present({clear:[0,0,0,1],daylight:enabled,darkOutline:dark,lens:backend==='Canvas'?null:lens});
      };
    },backend);
    const frame=async(enabled,dark,offset)=>{
      await page.evaluate(([e,d,o])=>window.edgeFrame(e,d,o),[enabled,dark,offset]);
      return PNG.sync.read(await page.locator('canvas').screenshot());
    };
    const pixel=(img,x,y)=>Array.from(img.data.subarray(4*(img.width*y+x),4*(img.width*y+x)+3));
    const normal=await frame(false,false,0);
    for (const dark of [false,true]) for (const offset of [0,.35]) {
      const img=await frame(true,dark,offset);
      if(process.env.RAX_OUTLINE_CAPTURE) await writeFile(process.env.RAX_OUTLINE_CAPTURE+'/'+[backend,dark?'dark':'light',offset].join('-')+'.png',PNG.sync.write(img));
      const bg=pixel(img,5,65), left=pixel(img,90,65), right=pixel(img,93,65);
      for (const x of [91,92]) assert.deepEqual(pixel(img,x,65),bg,backend+' open slit at '+x);
      assert.deepEqual(pixel(img,50,65),pixel(img,60,65),backend+' coplanar face');
      assert(left[0]>left[2]+35 && right[2]>right[0]+35,backend+' red and blue edge inks');
      assert(dark ? bg[0]<105 : bg[0]>150,backend+' surface polarity');
      const shades=new Set();
      for(let x=33;x<83;x++) for(let y=24;y<40;y++) shades.add(pixel(img,x,y).join(','));
      assert(shades.size>=4,backend+' diagonal has partial ink coverage');
    }
    assert.deepEqual((await frame(false,true,0)).data,normal.data,backend+' mode off');
    console.log(backend+' passed gaps, ledges, diagonal coverage, theme and toggle-off');
    await page.close();
  }
  const player=await browser.newPage({viewport:{width:800,height:500}, colorScheme:'light'});
  player.setDefaultTimeout(90000);
  const errors=[];
  player.on('pageerror',e=>errors.push(e.message));
  await player.goto('http://127.0.0.1:'+app.server.address().port+'/?debug',{waitUntil:'domcontentloaded'});
  await player.waitForFunction(()=>window.rax?.state()?.connected && window.raxLens?.daylight===false);
  await player.keyboard.press('Backslash');
  for (const theme of ['light','dark','light']) {
    await player.emulateMedia({colorScheme:theme});
    await player.waitForFunction(dark=>window.raxLens?.daylight && window.raxLens.darkOutline===dark,theme==='dark');
    const shot=await player.screenshot();
    if(process.env.RAX_OUTLINE_CAPTURE) await writeFile(process.env.RAX_OUTLINE_CAPTURE+'/world-'+theme+'.png',shot);
    // Read the coordinate label at the upper left, including its backing.
    const {data,width}=PNG.sync.read(shot);
    let paper=0, ink=0;
    for(let y=5;y<15;y++) for(let x=6;x<95;x++){
      const i=4*(y*width+x);
      if(Math.min(data[i],data[i+1],data[i+2])>240) paper++;
      if(Math.max(data[i],data[i+1],data[i+2])<25) ink++;
    }
    assert(paper>15 && ink>15 && (theme==='dark' ? ink>paper : paper>ink),theme+' HUD foreground and backing: '+[ink,paper]);
  }
  await player.keyboard.press('Backslash');
  await player.waitForFunction(()=>window.raxLens?.daylight===false);
  assert.deepEqual(errors,[]);
  console.log('Live system theme changes switch outline mode in both directions with a single toggle.');
  await player.close();
} finally { await browser.close(); await app.close(); }
