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
      for (const [inside, edge, face] of [[89,90,80],[94,93,107]]) {
        const dist = (a,b) => a.reduce((n,v,c)=>n+Math.abs(v-b[c]),0);
        assert(dist(pixel(img,inside,65),pixel(img,face,65))>28,backend+' second outline pixel');
        assert(dist(pixel(img,edge,65),pixel(img,face,65))>28,backend+' inner outline pixel');
      }
      const red=pixel(img,60,65), blue=pixel(img,108,65);
      assert(red[0]-red[2]>90 && blue[2]-blue[0]>85,backend+' material hue retained');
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
    // Ink and its opposite shadow sit directly over the colored scene.
    const {data,width}=PNG.sync.read(shot);
    let paper=0, ink=0, scenery=0;
    for(let y=5;y<15;y++) for(let x=6;x<95;x++){
      const i=4*(y*width+x);
      if(Math.max(data[i],data[i+1],data[i+2])-Math.min(data[i],data[i+1],data[i+2])>6) scenery++;
      if(Math.min(data[i],data[i+1],data[i+2])>240) paper++;
      if(Math.max(data[i],data[i+1],data[i+2])<25) ink++;
    }
    assert(paper>15 && ink>15 && scenery>20,theme+' HUD ink, shadow and visible scene: '+[ink,paper,scenery]);
  }
  await player.keyboard.press('Backslash');
  await player.waitForFunction(()=>window.raxLens?.daylight===false);
  assert.deepEqual(errors,[]);
  console.log('Live system theme changes switch outline mode in both directions with a single toggle.');
  await player.close();
  const hudPage = await browser.newPage({viewport:{width:960,height:540}});
  await hudPage.route('**/client.mjs*', route => route.fulfill({contentType:'application/javascript',body:`
    import {createView} from './view.mjs';
    import {joinCode,joinPatchQr} from './hud.mjs';
    import {ErrorCorrectLevel} from './qr.mjs';
    const canvas=document.querySelector('#game'), view=await createView(canvas);
    view.toggleDaylight();
    window.hudFrame=async health=>{
      const url='https://rax.ac/pair#sample7', guest=health===null;
      const self={handle:'pilot',owner:'fixture',seat:-1};
      for(let i=0;i<3;i++) {
        view.render({stats:true,self,owner:'fixture',members:[self],seat:-1,spectator:true,
          camera:{x:0,y:3,z:0,yaw:90,pitch:0},shadows:false,
          face:guest?null:{health,seat:0,alive:true,pitch:0,turn:0,hurtAt:-10000,grinAt:-10000},
          pair:guest?{url,address:'1954',number:'6382'}:null});
        await new Promise(requestAnimationFrame);
      }
      const {grid,hudRegions}=canvas.raxStats, matrix=joinCode(url,ErrorCorrectLevel.L);
      return {grid,box:hudRegions.findLast(b=>b.id===(guest?'pair':'avatar')),matrix,qr:joinPatchQr(matrix)};
    };`}));
  await hudPage.goto('http://127.0.0.1:'+app.server.address().port+'/');
  await hudPage.waitForFunction(()=>window.hudFrame);
  for (const theme of ['light','dark']) {
    await hudPage.emulateMedia({colorScheme:theme});
    for (const health of [null,38]) {
      const {grid,box,matrix,qr}=await hudPage.evaluate(h=>window.hudFrame(h),health);
      assert(box,health===null?'join patch':'avatar');
      const canvas=hudPage.locator('#game'), shot=await canvas.screenshot(), img=PNG.sync.read(shot);
      if(process.env.RAX_OUTLINE_CAPTURE) await writeFile(process.env.RAX_OUTLINE_CAPTURE+'/'+theme+'-'+(health===null?'qr':'hearts')+'.png',shot);
      const at=(x,y)=>{
        const col=Math.floor((box.x+x+.5)*img.width/grid.width);
        const row=Math.floor((box.y+y+.5)*img.height/grid.height);
        return img.data.readUIntBE((row*img.width+col)*4,3);
      };
      if (health===null) {
        const left=(box.w-(qr.width??qr.size))/2, marginX=qr.marginX??qr.margin;
        for(let y=-qr.margin;y<matrix.length+qr.margin;y++) for(let x=-marginX;x<matrix.length+marginX;x++)
          assert.equal(at(left+marginX+x,1+qr.margin+y),matrix[y]?.[x]?0:0xffffff,theme+' code module and quiet zone');
      } else {
        const ink=theme==='dark'?0xffffff:0;
        for (const [x,filled] of [[2,true],[8,true],[11,false],[14,false],[20,false]])
          assert.equal(at(x,28),filled?ink:0x8f8f8f,theme+' heart column '+x);
        const tones=new Set();
        for(let y=1;y<24;y++) for(let x=1;x<24;x++){
          const c=at(x,y); assert.equal(c&255,c>>>16); assert.equal(c&255,(c>>8)&255); tones.add(c);
        }
        assert(tones.size>=3,theme+' portrait retains shading');
      }
    }
  }
  await hudPage.close();
  console.log('Both themes preserve QR modules, portrait tones, and partial heart fills.');

} finally { await browser.close(); await app.close(); }
