// Measure the join patch on the canvas, including every module and the quiet border.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { PNG } from 'pngjs';
import { raxMarkTiny } from '../rax-mark.mjs';
import { joinCode, joinPatchQr } from '../hud.mjs';
import { ErrorCorrectLevel } from '../qr.mjs';
import { createRaxServer } from '../server.mjs';

const fixture = `
import { createView } from './view.mjs';
import { spawn } from './world.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
window.frame = async (host,login) => {
  view.grid(host ? {pixel:2,left:32,top:0,width:(innerWidth-64)/2,height:innerHeight/2} : null);
  const self = {handle:'pilot',owner:'local',seat:0};
  for(let i=0;i<3;i++) {
    view.render({ corner:host,self,members:[self],seat:0,players:[],stats:true,sunAt:0,shadows:false, spectator:true, gauge:{mph:4,rpm:5710,feet:25},
      camera:{x:0,y:1.7,z:0,yaw:0,pitch:0},pair:login?{url:'https://rax.ac/1234',address:'1234'}:null });
    await new Promise(requestAnimationFrame);
  }
  return { grid:canvas.raxStats.grid, regions:canvas.raxStats.hudRegions, plates:canvas.raxStats.debugTextPlates };
};
window.labels = (yaw, stats, plainTags = false, crowded = false) => {
  const self = { handle: 'pilot', seat: -1, owner: 'local' };
  const peer = { handle: 'guestpilot', seat: 0, owner: 'peer' };
  view.render({ self, members: [self, peer], seat: -1, half: 64, stats, plainTags, spectator: true, shadows: false,
    camera: { x: 0, y: 8, z: 0, yaw, pitch: 0 },
    players: [{ ...spawn(0), x: 3, y: 8, z: 11, alive: true }],
    eyes: (crowded ? ['orbit','second','third'] : ['orbit']).map(name =>
      ({ name, country: 'US', x: -1, y: 9, z: 9, yaw: 0, pitch: 0 })) });
  return canvas.raxStats.debugTextPlates;
};`;
const app=createRaxServer({guests:false,listHandles:async()=>[]}); let browser;
try {
  await app.ready; app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  for(const [name,width,height,dpr,density,host] of [
    ['retina',1404,390,2,2.5,false],['laptop',1280,800,1,2,false],['embedded',1152,680,2,2,true],['touch',720,560,1,1,false]]) {
    const page=await browser.newPage({ viewport:{width,height},deviceScaleFactor:dpr,...(name==='touch' && phoneInput) });
    await page.addInitScript(v=>sessionStorage.setItem('ac-density',String(v)),density);
    await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:fixture}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/?invite&grain=0&lens=0');
    await page.waitForFunction(()=>window.frame);
    for(const login of [false,true]){
      const {grid,regions,plates}=await page.evaluate(([g,l])=>frame(g,l),[host,login]);
      const region=id=>regions.find(r=>r.id===id);
      const badge=region(login?'pair':'invite'), face=region('portrait'), clock=region('clock');
      const chart=region('debug-chart');
      assert(badge && face && clock && chart);
      const dash = region('drone-gauges');
      assert(dash && Math.abs(dash.x + dash.w / 2 - grid.width / 2) <= 1, name+' centered flight dash');
      assert.equal(region('identity-space'), undefined);
      assert(plates.some(r => r.id === 'clock'));
      assert.equal(plates.filter(r => r.id === 'handle').length, 1);
      const meets = (a,b) => a.x < b.x+b.w && b.x < a.x+a.w && a.y < b.y+b.h && b.y < a.y+a.h;
      for (const plate of plates) {
        assert(plate.x >= 4 && plate.y >= 4 && plate.x+plate.w <= grid.width-4 && plate.y+plate.h <= grid.height-4);
        for (const widget of [badge, chart, dash]) assert(!meets(plate,widget), name+' '+plate.id+' overlaps '+widget.id);
      }
      const right=r=>grid.width-r.x-r.w;
      assert(Math.abs(right(clock)-right(badge))<.01 && Math.abs(right(clock)-right(chart))<1.01,
        'status, chart and QR share the right edge '+name);
      const bounds=await page.locator('#game').boundingBox(), scale=bounds.width/grid.width;
      const cells=joinCode(login?'https://rax.ac/1234':'https://rax.ac/',ErrorCorrectLevel.L);
      const m=joinPatchQr(cells);
      assert.deepEqual([face.x, grid.height-face.y-face.h, clock.y, right(badge)],
        host ? [16+10,24,6,16+6] : [4,18,4,4], name);
      if (host) {
        const handle=region('handle');
        assert.equal(handle.x+4,16+10,'profile text follows the inset paper');
        assert.equal(handle.y+3,grid.height-20,'profile glyphs start at the Prompt button text row');
      }
      const frameUnit=1;
      assert.equal(m.module,1);
      assert.equal(badge.w,cells.length+2*m.marginX+2*frameUnit);
      assert.equal(badge.y-(clock.y+clock.h),4);
      assert(chart.y>=badge.y+badge.h+4);
      assert(badge.h<badge.w*(login?1.8:1.5),'compact caption '+name);
      const tag=name+'-'+(login?'pair':'join');
      const shot=await page.screenshot(process.env.RAX_JOIN_CAPTURE ? {path:process.env.RAX_JOIN_CAPTURE+'-'+tag+'.png'} : {});
      const img=PNG.sync.read(shot);
      if (host) {
        const cursorPixel=(x,y)=>{
          const i=4*(Math.floor((bounds.y+(y+.5)*scale)*dpr)*img.width+Math.floor((bounds.x+(x+.5)*scale)*dpr));
          return img.data[i]<50 && img.data[i+1]>200 && img.data[i+2]>200;
        };
        for(let y=6;y<16;y++) for(let x=22;x<28;x++) assert(cursorPixel(x,y),'caret at Prompt origin');
      }
      const left=bounds.x+(badge.x+frameUnit)*scale, top=bounds.y+(badge.y+frameUnit)*scale;
      for(let y=-m.margin;y<cells.length+m.margin;y++) for(let x=-m.marginX;x<cells.length+m.marginX;x++){
        const px=Math.floor((left+(x+m.marginX+.5)*m.module*scale)*dpr);
        const py=Math.floor((top+(y+m.margin+.5)*m.module*scale)*dpr);
        const i=4*(py*img.width+px), shade=(img.data[i]+img.data[i+1]+img.data[i+2])/3;
        assert(cells[y]?.[x] ? shade<120 : shade>135,tag+' module '+[x,y,shade,px,py]);
      }
      const luminanceAt = (x, y) => {
        const px = Math.floor((bounds.x + (x + 0.5) * scale) * dpr);
        const py = Math.floor((bounds.y + (y + 0.5) * scale) * dpr);
        const i = 4 * (py * img.width + px);
        const linear = byte => {
          const c = byte / 255;
          return c <= 0.04045 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4;
        };
        return 0.2126 * linear(img.data[i]) + 0.7152 * linear(img.data[i+1]) + 0.0722 * linear(img.data[i+2]);
      };
      const mark = raxMarkTiny({ suffix: '.ac' });
      const markX = badge.x + Math.round((badge.w - mark.w) / 2);
      const markY = badge.y + m.size + 7 * frameUnit; // QR frame, gap and caption padding.
      // A single pixel can land on animated flecks. Sample the plate
      // across the clear row above the letters.
      const plateSamples = Array.from({length:badge.w-2},(_,x)=>luminanceAt(badge.x+1+x,markY-1)).sort((a,b)=>a-b);
      const backing = plateSamples[Math.floor(plateSamples.length/2)];
      for (const pixel of mark.pixels) {
        const y = markY + pixel.y;
        const face = luminanceAt(markX + pixel.x, y);
        const contrast = (face + 0.05) / (backing + 0.05);
        assert(contrast >= 4.5, tag+' '+pixel.role+' caption contrast '+contrast.toFixed(2));
      }
      console.log(tag+' '+Math.round(badge.w*scale)+' × '+Math.round(badge.h*scale)+' CSS px, '+face.x+' grid pixels from left');
    }
    if (name === 'laptop') {
      const read = (yaw, stats = true, plain = false) => page.evaluate(args => labels(...args), [yaw, stats, plain]);
      const full = await read(0), moved = await read(8), plain = await read(0, true, true);
      const plate = (rows, id) => rows.find(row => row.id === id);
      for (const id of ['peers', 'player-name', 'drone-name']) {
        assert.equal(full.filter(row => row.id === id).length, 1, id);
        assert(plate(full, id).h < 20 && plate(full, id).w > 10, id + ' fits one label');
      }
      const row = plate(full, 'handle'), peers = plate(full, 'peers');
      assert.equal(row.y, peers.y);
      assert.equal(row.h, peers.h);
      assert.deepEqual(plate(moved, 'peers'), peers);
      const crowd = await page.evaluate(() => labels(0,true,false,true));
      const names = crowd.filter(r => r.id === 'drone-name');
      assert.equal(names.length,3);
      for (const [i,a] of names.entries()) for (const b of names.slice(i+1))
        assert(a.x+a.w<=b.x || b.x+b.w<=a.x || a.y+a.h<=b.y || b.y+b.h<=a.y, 'separate world labels');
      for (const id of ['player-name', 'drone-name']) {
        assert(Math.abs(plate(moved, id).x - plate(full, id).x) > 5, id + ' follows camera');
        assert(plate(plain, id).w < plate(full, id).w, id + ' measures visible coordinates');
      }
      const behind = await read(180);
      assert(plate(behind, 'peers') && !plate(behind, 'drone-name') && !plate(behind, 'player-name'));
      assert.equal(await read(0, false), undefined);
    }
    if (!host) {
      for (const next of [{width:720,height:560},{width:1130,height:420}]) {
        await page.setViewportSize(next);
        const result = await page.evaluate(() => frame(false,false));
        const b = await page.locator('#game').boundingBox();
        assert(Math.abs(b.width - next.width) < 4 && Math.abs(b.height - next.height) < 4,
          'the game canvas follows each tile size');
        const badge = result.regions.find(r => r.id === 'invite');
        const portrait = result.regions.find(r => r.id === 'portrait');
        assert.equal(result.grid.width - badge.x - badge.w, portrait.x);
      }
    }
    await page.close();
  }
} finally { await browser?.close(); await app.close(); }
