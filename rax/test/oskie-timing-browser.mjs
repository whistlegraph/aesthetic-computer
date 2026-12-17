// Drive a real sandbox at controlled refresh rates, independent of CI's GPU.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { starterGame } from '../../system/public/oskie/format.mjs';
import { probeGarden } from './oskie-probe.mjs';

const app=createRaxServer({guests:false,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch();
  const page=await browser.newPage();
  await page.addInitScript(probeGarden);
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/health');
  const game=starterGame('timing-test','Timing test');
  game.files['game.mjs'].text=`
    let ticks=0, hits=0;
    export function sim(a) {
      ticks++;
      if (a.keys().includes('KeyJ') && a.pad(0).down.includes('A') && a.pointer().down) {
        hits++;
        a.tone(440,.1);
      }
    }
    export function paint(a, alpha) { a.wipe(ticks%256, Math.round(alpha*200), hits); }
  `;
  await page.evaluate(async game=>{
    const {oskiePiece}=await import('/pieces/oskie-panel.mjs');
    window.sent=[]; window.sentCues=[];
    window.openWire=false;
    window.stone=oskiePiece({face:{cols:256,rows:256},sound:()=>({ready:false}),
      writable:()=>openWire,send:m=>{sent.push(m.type);if (m.sounds) sentCues.push(...m.sounds);return true;}});
    await stone.load(new File([JSON.stringify(game)],'test.oskie'));
    window.key=name=>stone.act({event:{code:'KeyJ',is:k=>k==='keyboard:'+name}});
    window.draw=(now,down=false,focused=true)=>stone.tick(now,true,focused,{x:128,y:128,down},{down:down?['A']:[]});
    window.until=async n=>{
      const start=performance.now();
      while (gameFrames<n) {
        if (performance.now()-start>5000) throw Error('Missing frame '+n);
        await new Promise(resolve=>setTimeout(resolve,0));
      }
    };
    draw(0);
  },game);
  await page.waitForFunction(()=>{if(!gameSteps) draw(0);return gameFrames>0;});
  // One press begins and ends on a display frame with no simulation step.
  const result=await page.evaluate(async()=>{
    const rates=[];
    let now=0;
    for (const hz of [144,120,60,30]) {
      const before=gameFrames, ticks=gameTicks;
      const colours=new Set();
      for(let i=0;i<hz;i++) {
        const press=!now;
        if (press) key('down');
        now+=1000/hz;
        draw(now,press);
        await until(before+i+1);
        if (press) key('up');
        colours.add(gamePixels[0]*256+gamePixels[1]);
      }
      rates.push([hz,gameTicks-ticks,colours.size]);
    }
    const hits=gamePixels[2], paused=gameTicks;
    draw(now+5,false,false);
    const before=gameFrames;
    draw(now+=8000);
    await until(before+1);
    const resumed=gameTicks;
    // Five more requests while the worker is busy must coalesce into one.
    const requests=gameSteps;
    for(let i=0;i<6;i++) draw(now+=1000/60);
    const inFlight=gameSteps-requests;
    await until(before+3);
    const coalesced=gameSteps-requests, ticks=gameTicks-resumed;
    const blocked=sent.includes('oskie-frame');
    window.openWire=true;
    draw(now+=1000/60);
    await until(before+4);
    stone.pause();
    stone.leave();
    return {rates,hits,paused,resumed,inFlight,coalesced,ticks,blocked,sent};
  });
  for (const [hz,ticks,colours] of result.rates) {
    assert.equal(ticks,60,'simulation ticks at '+hz+' Hz');
    assert.equal(colours,hz,'distinct pictures at '+hz+' Hz');
  }
  assert.equal(result.hits,1);
  assert.equal(result.paused,result.resumed);
  assert.equal(result.inFlight,1);
  assert.equal(result.coalesced,2);
  assert.equal(result.ticks,6);
  assert.equal(result.blocked,false);
  assert.deepEqual(await page.evaluate(()=>sentCues),[],'a blocked socket never catches up on old notes');
  assert.deepEqual(result.sent.slice(-3),['oskie-frame','oskie-watch','oskie-end']);
  console.log('30, 60, 120 and 144 Hz draws, 60 Hz simulation, short presses, pause and backpressure passed.');

  // Two packets can arrive before the viewer has loaded its instruments.
  await page.route('**/oskie/engine/oskiewar-sfx.mjs',route=>route.fulfill({
    contentType:'text/javascript',body:`
      export const createOskiewarSfx=({destination})=>({
        unlock:async()=>true, drum:(...cue)=>window.heard.push([destination,...cue]), destroy(){}
      });
    `,
  }));
  await page.evaluate(async()=>{
    const {oskiePiece}=await import('/pieces/oskie-panel.mjs');
    const {packPicture}=await import('/oskie-stream.mjs');
    window.heard=[];
    const face={cols:256,rows:256,x:13};
    window.viewer=oskiePiece({face,sound:()=>({ready:true,positionedOutput:p=>p.x})});
    const screen={pixels:new Uint8ClampedArray(256*256*4)};
    const frame=(name,r)=>{
      screen.pixels[0]=r;
      viewer.receive({type:'oskie-frame',picture:packPicture(screen.pixels),sounds:[['drum',name,.5,.25]]});
    };
    frame('ding',0);
    frame('gong',255);
    screen.pixels.fill(0);
    viewer.paint({screen});
    window.red=screen.pixels[0];
  });
  await page.waitForFunction(()=>heard.length>=2,null,{timeout:3000});
  assert.equal(await page.evaluate(()=>red),255);
  assert.deepEqual(await page.evaluate(()=>{viewer.leave();return heard;}),[[13,'ding',.5,.25],[13,'gong',.5,.25]]);
  console.log('The viewer showed the newest picture and played both spatial notes once.');

  const paced=await page.evaluate(async()=>{
    const {oskiePiece}=await import('/pieces/oskie-panel.mjs');
    const {packPicture}=await import('/oskie-stream.mjs');
    const face={cols:256,rows:256}, screen={pixels:new Uint8ClampedArray(256*256*4)};
    const eye=oskiePiece({face,sound:()=>({ready:false}),send:()=>true});
    const grid=new Uint16Array(65536), samples=[];
    let at=1000;
    const receive=(ms,red)=>{
      at=ms;
      screen.pixels[0]=red;
      eye.receive({type:'oskie-frame',picture:packPicture(screen.pixels,grid)});
    };
    const draw=ms=>{
      at=ms;
      if (eye.paint({screen})!==false) samples.push(screen.pixels[0]);
    };
    const clock=performance.now;
    performance.now=()=>at;
    try {
      eye.tick(at,true,false,{x:-1,y:-1},null,true);
      receive(1001,1); receive(1017,2);
      draw(1018); draw(1034); draw(1050);
      receive(1060,3); receive(1060,4); // a burst
      draw(1067);
      receive(1080,5); receive(1097,6); // a stalled viewer
      draw(1200); draw(1217);
      return samples;
    } finally {
      performance.now=clock;
      eye.leave();
    }
  });
  assert.deepEqual(paced,[1,2,4,6]);
  console.log('The viewer paced two timely pictures and skipped stale and burst frames.');
} finally {
  await browser?.close();
  await app.close();
}
