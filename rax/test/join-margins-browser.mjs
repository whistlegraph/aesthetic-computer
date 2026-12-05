// Measure the join patch on the canvas, including every module and the quiet border.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { joinCode, joinPatchQr } from '../hud.mjs';
import { ErrorCorrectLevel } from '../qr.mjs';
import { createRaxServer } from '../server.mjs';

const fixture = `
import { createView } from './view.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
window.frame = async (host,login) => {
  view.grid(host ? {pixel:2,left:32,top:0,width:(innerWidth-64)/2,height:innerHeight/2} : null);
  const self = {handle:'pilot',owner:'local',seat:0};
  for(let i=0;i<3;i++) {
    view.render({ self,members:[self],seat:0,players:[],stats:true,shadows:false,
      camera:{x:0,y:1.7,z:0,yaw:0,pitch:0},pair:login?{url:'https://rax.ac/1234',address:'1234'}:null });
    await new Promise(requestAnimationFrame);
  }
  return { grid:canvas.raxStats.grid, regions:canvas.raxStats.hudRegions, backing:canvas.width };
};`;
const app=createRaxServer({guests:false,listHandles:async()=>[]}); let browser;
try {
  await app.ready; app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  for(const [name,width,height,dpr,density,host] of [
    ['retina',1404,390,2,2.5,false],['laptop',1280,800,1,2,false],['embedded',1152,680,2,2,true]]) {
    const page=await browser.newPage({ viewport:{width,height},deviceScaleFactor:dpr });
    await page.addInitScript(v=>localStorage.setItem('ac-density',String(v)),density);
    await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:fixture}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/?grain=0&lens=0');
    await page.waitForFunction(()=>window.frame);
    for(const login of [false,true]){
      const {grid,regions,backing}=await page.evaluate(([g,l])=>frame(g,l),[host,login]);
      const region=id=>regions.find(r=>r.id===id);
      const badge=region(login?'pair':'invite'), face=region('portrait'), clock=region('clock');
      const chart=region('debug-chart');
      assert(badge && face && clock && chart);
      const right=r=>grid.width-r.x-r.w;
      assert(Math.abs(face.x-right(clock))<.01 && Math.abs(face.x-right(badge))<.01 && Math.abs(face.x-right(chart))<1.01,
        'portrait, status and QR share safe edges '+name+' '+JSON.stringify([face,clock,badge]));
      const bounds=await page.locator('#game').boundingBox(), scale=bounds.width/grid.width;
      const cells=joinCode(login?'https://rax.ac/1234':'https://rax.ac/',ErrorCorrectLevel.L);
      const m=joinPatchQr(cells,scale,dpr,grid.width,grid.height,Math.max(1,Math.floor(backing/grid.width)));
      const frameUnit=Math.min(1,m.module);
      const old=joinPatchQr(cells,scale,dpr,grid.width,grid.height);
      if(!host) assert(m.size<=old.size*.8,'desktop QR shrank '+name+' '+JSON.stringify([m,old]));
      assert(badge.h<badge.w*(login?1.72:1.42),'compact caption '+name);
      const tag=name+'-'+(login?'pair':'join');
      const shot=await page.screenshot(process.env.RAX_JOIN_CAPTURE ? {path:process.env.RAX_JOIN_CAPTURE+'-'+tag+'.png'} : {});
      const img=PNG.sync.read(shot);
      const left=bounds.x+(badge.x+frameUnit)*scale, top=bounds.y+(badge.y+frameUnit)*scale;
      for(let y=-4;y<cells.length+4;y++) for(let x=-4;x<cells.length+4;x++){
        const px=Math.floor((left+(x+4.5)*m.module*scale)*dpr);
        const py=Math.floor((top+(y+4.5)*m.module*scale)*dpr);
        const i=4*(py*img.width+px), shade=(img.data[i]+img.data[i+1]+img.data[i+2])/3;
        assert(cells[y]?.[x] ? shade<120 : shade>135,tag+' module '+[x,y,shade,px,py]);
      }
      console.log(tag+' '+Math.round(badge.w*scale)+' × '+Math.round(badge.h*scale)+' CSS px, '+face.x+' grid pixels at both edges');
    }
    await page.close();
  }
} finally { await browser?.close(); await app.close(); }
