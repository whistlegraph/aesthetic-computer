import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const probe=`
import {createView} from './view.mjs';
import {Projector} from './project.mjs';
import {STAGE,STAGE_HALF,seatColor} from './world.mjs';
import {bowlHeight} from './skate-bowl.mjs';
import {blend} from './sky.mjs';
const canvas=document.querySelector('#game'), view=await createView(canvas);
const pigment=blend(seatColor(0),0xfffae5,.36);
const firstRed=((pigment>>16)&255)/255, firstGreen=((pigment>>8)&255)/255;
const draw=Projector.prototype.draw;
let projector=null;
Projector.prototype.draw=function(mesh,...args){
  if(this.eye.y>0 && Math.abs(mesh[3]-firstRed)<.00001 && Math.abs(mesh[4]-firstGreen)<.00001) projector=this;
  return draw.call(this,mesh,...args);
};
const line=(x0,x1,z)=>[{x:x0,z},{x:x1,z}];
const curve=Array.from({length:25},(_,i)=>({x:10.2+i*.11,z:.82+.32*Math.sin(i*Math.PI/12)}));
const paint=[[line(10,11.3,-.60),line(12.15,13.35,-.60)],[curve]];
const live=line(10.1,11.0,-1.55);
window.paintFrame=async near=>{
  const camera=near?{x:11,y:.24,z:-.75,yaw:90,pitch:-8}:{x:11.7,y:5.1,z:-.10,yaw:0,pitch:-88};
  const props={roomKey:STAGE,half:STAGE_HALF,seat:0,camera,roof:true,bare:true,stageScheme:'practice',
    chalk:paint, chalkLocal:live,shadows:false,sunAt:.34};
  for(let i=0;i<3;i++){view.render(props);await new Promise(requestAnimationFrame);}
  if(!projector) throw Error('stage did not draw chalk pigment');
  const xy=(x,z)=>{const p=projector.project(x,bowlHeight(x,z,STAGE_HALF)+.023,z,.03);return p&&[p.x,p.y];};
  const sample=(a,b,z,count)=>Array.from({length:count},(_,i)=>xy(a+(b-a)*(i+.5)/count,z));
  return {engine:canvas.dataset.engine, straight:[...sample(10.10,11.2,-.60,17),...sample(12.25,13.21,-.60,17)],
    curve:curve.slice(1,-1).map(p=>xy(p.x,p.z)), gaps:[...sample(11.54,11.9,-.60,5),xy(11.6,-1.1)], near:sample(11.04,11.29,-.60,9)};
};
`;
const app=createRaxServer({guests:true});
let browser;
try {
  await app.ready; app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  for(const gl of [false,true]){
    const page=await browser.newPage({viewport:{width:gl?440:740,height:gl?320:520}});
    if(gl) await page.addInitScript(()=>Object.defineProperty(navigator,'gpu',{value:undefined}));
    await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:probe}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/?lens=0&grain=0&fovea=0'+(gl?'&console=ff1':''));
    for(const near of [false,true]){
      await page.waitForFunction(()=>window.paintFrame);
      const s=await page.evaluate(n=>paintFrame(n),near), image=PNG.sync.read(await page.screenshot());
      assert.equal(s.engine,gl?'webgl2':'webgpu');
      const match=(p,side)=>{
        if(!p || p.some(v=>Math.abs(v)>=1)) return false;
        const x=Math.round((1+p[0])*image.width/2),y=Math.round((1-p[1])*image.height/2);
        for(let dy=-2;dy<=2;dy++) for(let dx=-2;dx<=2;dx++){
          const i=4*((y+dy)*image.width+x+dx), red=image.data[i],green=image.data[i+1],blue=image.data[i+2];
          if(side==='red'?red-green>36 && red-blue>45:blue-red>39 && green-red>20) return true;
        }
        return false;
      };
      if(!near){
        assert.ok(s.straight.every(p=>match(p,'red')),'continuous red straight sections');
        assert.ok(s.curve.every(p=>match(p,'blue')),'continuous blue curve up bank');
        assert.ok(!s.gaps.some(p=>match(p,'red')),'no connector between remote strokes or local press');
      } else {
        assert.ok(s.near.filter(p=>match(p,'red')).length>=2,'chalk crosses the near view without disappearing');
      }
    }
    await page.close();console.log((gl?'FF1 WebGL2':'WebGPU')+' drew connected chalk pixels across the bank, with clean breaks between strokes.');
  }
} finally {await browser?.close();await app.close();}
